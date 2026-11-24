//! Convert native NanoZinc calls and values to an owned FZnSO model.
use ::fznso::{DecisionIdx, LayeredModel, Model as _, OwnedAnnotation, OwnedValue, Type, TypeBase};
use rangelist::IntervalIterator;
use rustc_hash::FxHashMap;
use shackle_runtime::{
	DataView, IntVal, Value,
	nanozinc::{Constraint, DefiningConstraints, Item, NanoZinc, Solve},
};

use super::{Capabilities, dispatch, error};
use crate::Result;

const I: Type = Type::new(TypeBase::FznsoTypeBaseInt);
const B: Type = Type::new(TypeBase::FznsoTypeBaseBool);
const VI: Type = I.decision(true);
const VB: Type = B.decision(true);

pub(super) struct Adapter {
	pub model: LayeredModel,
	pub solution_variables: Vec<SolutionVariable>,
	ids: FxHashMap<u64, DecisionIdx>,
	proxies: FxHashMap<DecisionIdx, DecisionIdx>,
}

/// One requested solution assignment, indexed in the complete solver model.
/// Auxiliary decisions can occur between these indices.
pub(super) struct SolutionVariable {
	pub decision: DecisionIdx,
	pub variable: Value,
}

impl Adapter {
	pub fn new(nanozinc: &NanoZinc, ir: &shackle_ir::Program, caps: &Capabilities) -> Result<Self> {
		let mut adapter = Self {
			model: LayeredModel::default(),
			solution_variables: Vec::new(),
			ids: FxHashMap::default(),
			proxies: FxHashMap::default(),
		};
		let mut groups = Vec::<DefiningConstraints>::new();
		let mut constraints = Vec::new();
		// Discover and retain all decisions before conversion can add proxies.
		for item in nanozinc.items() {
			match item {
				Item::Variable(weak) => {
					if let Some(value) = weak.upgrade() {
						adapter.discover(&value, &mut groups, &mut constraints)?;
					}
				}
				Item::Constraint(c) => {
					adapter.discover_constraint(c, &mut groups, &mut constraints)?;
					constraints.push(c.clone());
				}
			}
		}
		let objective = match nanozinc.solve() {
			Solve::Satisfy { .. } => None,
			Solve::Minimize { objective, .. } => Some(("int_minimize", objective)),
			Solve::Maximize { objective, .. } => Some(("int_maximize", objective)),
		};
		if !nanozinc.solve().annotations().is_empty() {
			return Err(error("FZnSO solve annotations are not yet supported"));
		}
		if let Some((_, value)) = objective {
			adapter.discover(value, &mut groups, &mut constraints)?;
		}
		for constraint in constraints {
			adapter.post_constraint(&constraint, ir, caps)?;
		}
		if let Some((name, value)) = objective {
			let objective = adapter.value(value, VI)?;
			adapter.model.set_objective(Some(name), objective, vec![]);
		}
		Ok(adapter)
	}

	fn discover_constraint(
		&mut self,
		constraint: &Constraint,
		groups: &mut Vec<DefiningConstraints>,
		constraints: &mut Vec<Constraint>,
	) -> Result<()> {
		for value in constraint.arguments.iter().chain(&constraint.annotations) {
			self.discover(value, groups, constraints)?;
		}
		Ok(())
	}

	fn discover(
		&mut self,
		value: &Value,
		groups: &mut Vec<DefiningConstraints>,
		constraints: &mut Vec<Constraint>,
	) -> Result<()> {
		// Extract variable data under its guard, then release it before visiting
		// its definition: materialisation may lock this same variable again.
		let descriptor = match value.deref() {
			DataView::BoolVar(v) => {
				if self.ids.contains_key(&v.ident()) {
					return Ok(());
				}
				Some((
					v.ident(),
					VB,
					v.domain().map_or(OwnedValue::None, OwnedValue::Bool),
					v.in_solution(),
				))
			}
			DataView::IntVar(v) => {
				// Most calls revisit existing decisions. Avoid copying/converting
				// their domains again while traversing constraint arguments.
				if self.ids.contains_key(&v.ident()) {
					return Ok(());
				}
				let domain = match v.domain() {
					Some(domain) => {
						let set = domain.as_int_set();
						if set.is_contiguous()
							&& set.lower_bound() == IntVal::InfNeg
							&& set.upper_bound() == IntVal::InfPos
						{
							OwnedValue::None
						} else {
							int_set(&domain)?
						}
					}
					None => OwnedValue::None,
				};
				Some((v.ident(), VI, domain, v.in_solution()))
			}
			DataView::FloatVar(_) | DataView::IntSetVar(_) => {
				return Err(error(
					"FZnSO initially supports only Boolean and integer decisions",
				));
			}
			DataView::Seq(seq) => {
				for member in seq.iter() {
					self.discover(member, groups, constraints)?;
				}
				None
			}
			DataView::Annotation(annotation) => {
				for member in annotation.arguments {
					self.discover(member, groups, constraints)?;
				}
				None
			}
			_ => None,
		};
		let Some((id, ty, domain, in_solution)) = descriptor else {
			return Ok(());
		};
		let index = self.model.add_decision(
			ty,
			domain,
			Some(format!("_X_INTRODUCED_{id}")),
			false,
			in_solution,
			vec![],
		);
		self.ids.insert(id, index);
		if in_solution {
			self.solution_variables.push(SolutionVariable {
				decision: index,
				variable: value.clone(),
			});
		}
		if let Some(group) = value.defining_constraints()
			&& !groups.iter().any(|seen| seen.same_group(&group))
		{
			groups.push(group.clone());
			for c in group.constraints() {
				self.discover_constraint(&c, groups, constraints)?;
				constraints.push(c);
			}
		}
		Ok(())
	}

	fn value(&mut self, value: &Value, ty: Type) -> Result<OwnedValue> {
		if ty.list_of {
			let DataView::Seq(seq) = value.deref() else {
				return Err(error("expected an FZnSO list argument"));
			};
			return seq
				.iter()
				.map(|member| self.value(member, ty.list(false)))
				.collect::<Result<Vec<_>>>()
				.map(OwnedValue::List);
		}
		if ty.set_of {
			return int_set(value);
		}
		let (index, actual) = match value.deref() {
			DataView::BoolVar(v) => (self.ids[&v.ident()], VB),
			DataView::IntVar(v) => (self.ids[&v.ident()], VI),
			DataView::Int(IntVal::Int(i)) => {
				return match ty.base {
					TypeBase::FznsoTypeBaseBool if i == 0 || i == 1 => Ok(OwnedValue::Bool(i == 1)),
					TypeBase::FznsoTypeBaseInt => Ok(OwnedValue::Int(i)),
					_ => Err(error("invalid scalar type in FZnSO constraint")),
				};
			}
			_ => return Err(error("unsupported value in FZnSO constraint")),
		};
		if !ty.decision {
			return Err(error(
				"FZnSO constraint requires a parameter, received a decision",
			));
		}
		if actual.base == ty.base {
			return Ok(OwnedValue::Decision(index));
		}
		if actual == VB && ty.base == I.base {
			if let Some(proxy) = self.proxies.get(&index) {
				return Ok(OwnedValue::Decision(*proxy));
			}
			let domain = OwnedValue::IntSet((0..=1).into());
			let proxy = self
				.model
				.add_decision(VI, domain, None, false, false, vec![]);
			self.proxies.insert(index, proxy);
			self.model.add_constraint(
				"bool_to_int",
				vec![OwnedValue::Decision(index), OwnedValue::Decision(proxy)],
				None,
				vec![],
			);
			return Ok(OwnedValue::Decision(proxy));
		}
		Err(error("incompatible decision type in FZnSO constraint"))
	}

	fn post(
		&mut self,
		name: &str,
		values: &[Value],
		types: &[Type],
		annotations: &[OwnedAnnotation],
	) -> Result<()> {
		if values.len() != types.len() {
			return Err(error(format!(
				"unsupported FZnSO signature for `{name}`: expected {} arguments, got {}",
				types.len(),
				values.len()
			)));
		}
		let args: Vec<_> = values
			.iter()
			.zip(types)
			.map(|(value, ty)| self.value(value, *ty))
			.collect::<Result<_>>()?;
		if (name.starts_with("int_lin_") || name.starts_with("bool_lin_"))
			&& let [OwnedValue::List(coeffs), OwnedValue::List(values), ..] = args.as_slice()
			&& coeffs.len() != values.len()
		{
			return Err(error(
				"linear coefficient and variable arrays have different lengths",
			));
		}
		self.model
			.add_constraint(name, args, None, annotations.to_vec());
		Ok(())
	}

	fn post_constraint(
		&mut self,
		constraint: &Constraint,
		ir: &shackle_ir::Program,
		caps: &Capabilities,
	) -> Result<()> {
		if constraint.is_delayed {
			return Err(error(
				"cannot post an incomplete delayed constraint to FZnSO",
			));
		}
		// Optimisation metadata is not needed to preserve the relation. Other
		// annotations require an explicit translation rather than being ignored.
		for annotation in &constraint.annotations {
			let DataView::Annotation(a) = annotation.deref() else {
				return Err(error("invalid constraint annotation"));
			};
			let ident = &ir.strings[ir.annotations[a.annotation].name];
			if !matches!(
				ident.as_str(),
				"defines_var" | "is_defined_var" | "promise_total" | "empty_annotation"
			) {
				return Err(error(format!(
					"unsupported FZnSO constraint annotation `{ident}`"
				)));
			}
		}
		let (name, types) = dispatch::signature(caps, ir, constraint).ok_or_else(|| {
			let name = &ir.strings[ir.functions[constraint.function].name];
			error(format!(
				"FZnSO solver does not support native constraint `{name}` with the supplied argument types"
			))
		})?;
		self.post(name, &constraint.arguments, types, &[])
	}

	pub fn validate(&self, caps: &Capabilities) -> Result<()> {
		for decision in self.model.decisions() {
			if !caps.decisions.contains(&decision.ty()) {
				return Err(error(format!(
					"FZnSO solver does not support decision type {}",
					decision.ty()
				)));
			}
		}
		for constraint in self.model.constraints() {
			let accepted = caps.constraints.iter().any(|(name, types)| {
				name == constraint.ident()
					&& types.len() == constraint.argument_len()
					&& types
						.iter()
						.zip(constraint.arguments())
						.all(|(ty, value)| accepts(&self.model, &OwnedValue::from(value), *ty))
			});
			if !accepted {
				return Err(error(format!(
					"FZnSO solver does not support native constraint `{}` with the supplied argument types",
					constraint.ident()
				)));
			}
		}
		let objective = self.model.objective();
		if !objective.is_satisfy()
			&& !caps.objectives.iter().any(|(name, ty)| {
				name == objective.ident()
					&& accepts(&self.model, &OwnedValue::from(objective.arg()), *ty)
			}) {
			return Err(error(format!(
				"FZnSO solver does not support objective `{}`",
				objective.ident()
			)));
		}
		Ok(())
	}
}

fn accepts(model: &LayeredModel, value: &OwnedValue, ty: Type) -> bool {
	match value {
		OwnedValue::List(values) => {
			ty.list_of && values.iter().all(|v| accepts(model, v, ty.list(false)))
		}
		OwnedValue::Decision(index) => {
			let actual = model.decision_type(*index);
			ty.decision && !ty.list_of && actual.base == ty.base && actual.set_of == ty.set_of
		}
		OwnedValue::Int(_) => !ty.list_of && !ty.set_of && ty.base == I.base,
		OwnedValue::Bool(_) => !ty.list_of && !ty.set_of && ty.base == B.base,
		OwnedValue::IntSet(_) => !ty.list_of && ty.set_of && ty.base == I.base,
		_ => false,
	}
}

fn int_set(value: &Value) -> Result<OwnedValue> {
	let DataView::IntSet(set) = value.deref() else {
		return Err(error("expected an integer range set"));
	};
	let ranges = set
		.intervals()
		.map(|range| {
			// FZnSO integers are signed 64-bit values. Infinite range endpoints
			// cover all representable integers on that side; this preserves
			// one-sided restrictions and holes without inferring new bounds.
			let lb = match *range.start() {
				IntVal::Int(value) => value,
				IntVal::InfNeg => i64::MIN,
				IntVal::InfPos => {
					return Err(error("FZnSO cannot represent an infinite integer value"));
				}
			};
			let ub = match *range.end() {
				IntVal::Int(value) => value,
				IntVal::InfPos => i64::MAX,
				IntVal::InfNeg => {
					return Err(error("FZnSO cannot represent an infinite integer value"));
				}
			};
			Ok(lb..=ub)
		})
		.collect::<Result<Vec<_>>>()?;
	Ok(OwnedValue::IntSet(ranges.into_iter().collect()))
}

pub(super) fn decode_assignment(variable: &Value, value: &OwnedValue) -> Result<Value> {
	match (variable.deref(), value) {
		(DataView::BoolVar(v), OwnedValue::Bool(b))
			if v.domain().is_none_or(|fixed| fixed == *b) =>
		{
			Ok((*b).into())
		}
		(DataView::IntVar(v), OwnedValue::Int(i)) => {
			if v.domain().is_none_or(|domain| {
				domain
					.as_int_set()
					.intervals()
					.any(|range| range.contains(&IntVal::Int(*i)))
			}) {
				Ok((*i).into())
			} else {
				Err(error(format!(
					"FZnSO solution integer {i} is outside its decision domain"
				)))
			}
		}
		_ => Err(error(
			"FZnSO solution has a missing, incorrectly typed, or out-of-domain decision value",
		)),
	}
}

#[cfg(test)]
mod tests {
	use super::*;

	const AI: Type = I.list(true);
	const AVI: Type = VI.list(true);

	fn capabilities() -> Capabilities {
		Capabilities {
			decisions: vec![VB, VI],
			constraints: vec![
				("int_lin_eq".into(), vec![AI, AVI, I]),
				("int_lin_eq_reif".into(), vec![AI, AVI, I, VB]),
				("int_abs".into(), vec![VI, VI]),
				("bool_to_int".into(), vec![VB, VI]),
				("int_array_element".into(), vec![AVI, I, VI, VI]),
			],
			..Default::default()
		}
	}

	fn ir(name: &str) -> shackle_ir::Program {
		let entry = shackle_ir::FunctionId::new(1);
		let mut program = shackle_ir::Program {
			global_slot_count: 0,
			inputs: vec![],
			outputs: vec![],
			functions: Default::default(),
			annotations: Default::default(),
			main_entry_point: entry,
			output_entry_point: entry,
			strings: Default::default(),
		};
		let name = program.strings.insert(name);
		program.functions.insert(shackle_ir::Function {
			boolean_parameters: vec![],
			name,
			slot_count: 0,
			promise_total: false,
			body: Default::default(),
			origins: Default::default(),
		});
		program
	}

	fn constraint(arguments: Vec<Value>) -> Constraint {
		Constraint {
			function: shackle_ir::FunctionId::new(1),
			arguments,
			annotations: vec![],
			is_delayed: false,
		}
	}

	#[test]
	fn solution_variables_have_explicit_sparse_indices_and_exclude_channels() {
		let ir = ir("int_abs");
		let mut nano = NanoZinc::default();
		let first_auxiliary = nano.add_var_bool(false);
		let required_int = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), false);
		let second_auxiliary = nano.add_var_bool(false);
		let required_bool = nano.add_var_bool(false);
		Value::from_iter([
			required_int.clone(),
			Value::from_iter([required_bool.clone(), required_int.clone()]),
		])
		.mark_in_solution();
		nano.add_constraint(
			ir.main_entry_point,
			[required_bool.clone(), required_int.clone()],
			[],
			false,
		);
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(
			adapter.model.decision_len(),
			5,
			"four runtime decisions plus one channel"
		);
		assert_eq!(
			adapter
				.solution_variables
				.iter()
				.map(|v| v.decision.0)
				.collect::<Vec<_>>(),
			[1, 3]
		);
		assert_eq!(adapter.solution_variables[0].variable, required_int);
		assert_eq!(adapter.solution_variables[1].variable, required_bool);
		assert_eq!(
			adapter
				.model
				.decisions()
				.map(|d| d.in_solution())
				.collect::<Vec<_>>(),
			[false, true, false, true, false]
		);
		assert_eq!(
			adapter.model.constraint_len(),
			2,
			"the channel remains posted"
		);
		drop((first_auxiliary, second_auxiliary));
	}

	#[test]
	fn no_requested_assignments_still_preserves_constraints_and_domains() {
		let ir = ir("int_abs");
		let mut nano = NanoZinc::default();
		let x = nano.add_var_int(
			[IntVal::Int(-3)..=IntVal::Int(-1)].into_iter().collect(),
			false,
		);
		nano.retain_domain(&x);
		nano.add_constraint(ir.main_entry_point, [x, 2.into()], [], false);
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert!(adapter.solution_variables.is_empty());
		assert_eq!(adapter.model.decision_len(), 1);
		assert!(!adapter.model.decisions().next().unwrap().in_solution());
		assert_eq!(adapter.model.constraint_len(), 1);
	}

	#[test]
	fn objective_is_requested_without_a_named_output() {
		let ir = ir("int_abs");
		for minimize in [true, false] {
			let mut nano = NanoZinc::default();
			let objective = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), false);
			nano.set_solve(if minimize {
				Solve::Minimize {
					objective: objective.clone(),
					annotations: vec![],
				}
			} else {
				Solve::Maximize {
					objective: objective.clone(),
					annotations: vec![],
				}
			});
			let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
			assert_eq!(adapter.solution_variables.len(), 1);
			assert_eq!(adapter.solution_variables[0].variable, objective);
			assert!(adapter.model.decisions().next().unwrap().in_solution());
		}
	}

	#[test]
	fn no_value_is_not_an_optional_constraint_argument() {
		let ir = ir("int_lin_eq");
		let mut adapter = Adapter::new(&NanoZinc::default(), &ir, &capabilities()).unwrap();
		adapter.model.add_constraint(
			"int_lin_eq",
			vec![
				OwnedValue::List(vec![OwnedValue::Int(1)]),
				OwnedValue::List(vec![OwnedValue::None]),
				OwnedValue::Int(0),
			],
			None,
			vec![],
		);
		let caps = Capabilities {
			constraints: vec![("int_lin_eq".into(), vec![AI, AVI, I])],
			..Default::default()
		};
		assert!(
			adapter
				.validate(&caps)
				.unwrap_err()
				.to_string()
				.contains("supplied argument types")
		);
	}

	#[test]
	fn boolean_integer_channels_are_shared_and_capabilities_check_narrowing() {
		let ir = ir("int_abs");
		let mut nano = NanoZinc::default();
		let b = nano.add_var_bool(false);
		b.mark_in_solution();
		nano.add_constraint(ir.main_entry_point, [b.clone(), 1.into()], [], false);
		nano.add_constraint(ir.main_entry_point, [b, 0.into()], [], false);
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(adapter.solution_variables.len(), 1);
		assert_eq!(adapter.model.decision_len(), 2);
		assert_eq!(
			adapter
				.model
				.constraints()
				.filter(|c| c.ident() == "bool_to_int")
				.count(),
			1
		);
		let mut caps = Capabilities {
			decisions: vec![VB, VI],
			constraints: vec![
				("bool_to_int".into(), vec![VB, VI]),
				("int_abs".into(), vec![VI, VI]),
			],
			..Default::default()
		};
		adapter.validate(&caps).unwrap();
		caps.constraints[1].1[0] = I;
		assert!(
			adapter
				.validate(&caps)
				.unwrap_err()
				.to_string()
				.contains("supplied argument types")
		);
	}

	#[test]
	fn shared_definitions_retain_dormant_outputs_and_skip_dead_ids() {
		let ir = ir("int_lin_eq");
		let mut nano = NanoZinc::default();
		drop(nano.add_var_bool(false));
		nano.push_pending();
		let domain: Value = [IntVal::Int(1)..=IntVal::Int(3)].into_iter().collect();
		let a = nano.add_var_int(domain.clone(), true);
		let b = nano.add_var_int(domain, true);
		a.mark_in_solution();
		nano.add_constraint(
			ir.main_entry_point,
			[
				Value::from_iter([Value::from(1), Value::from(-1)]),
				Value::from_iter([a.clone(), b.clone()]),
				0.into(),
			],
			[],
			false,
		);
		nano.pop_pending();
		drop(b);
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(adapter.solution_variables.len(), 1);
		assert_eq!(adapter.model.decision_len(), 2);
		assert!(adapter.model.decision_in_solution(adapter.ids[&1]));
		assert!(!adapter.model.decision_in_solution(adapter.ids[&2]));
		assert_eq!(adapter.model.constraint_len(), 1);
		assert!(adapter.ids.contains_key(&1));
		assert!(adapter.ids.contains_key(&2));
		drop((nano, a));
		assert_eq!(
			decode_assignment(&adapter.solution_variables[0].variable, &OwnedValue::Int(2))
				.unwrap(),
			Value::from(2)
		);
		assert!(
			decode_assignment(&adapter.solution_variables[0].variable, &OwnedValue::Int(4))
				.is_err()
		);
		assert!(
			decode_assignment(
				&adapter.solution_variables[0].variable,
				&OwnedValue::Bool(true)
			)
			.is_err()
		);
		assert!(
			decode_assignment(&adapter.solution_variables[0].variable, &OwnedValue::None).is_err()
		);
	}

	#[test]
	fn native_elements_preserve_the_library_argument_order_and_offsets() {
		let ir = ir("fzn_int_array_element");
		let values = Value::from_iter([Value::from(4), Value::from(8)]).with_dim([(-2, -1)]);
		let mut nano = NanoZinc::default();
		nano.add_constraint(
			ir.main_entry_point,
			[values, Value::from(-2), Value::from(-1), 8.into()],
			[],
			false,
		);
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		let c = adapter.model.constraints().next().unwrap();
		assert_eq!(c.ident(), "int_array_element");
		assert_eq!(OwnedValue::from(c.argument(1)), OwnedValue::Int(-2));
		assert_eq!(OwnedValue::from(c.argument(2)), OwnedValue::Int(-1));
	}

	#[test]
	fn unsupported_builtins_and_parameter_requirements_are_errors() {
		let ir = ir("not_a_builtin");
		let mut adapter = Adapter::new(&NanoZinc::default(), &ir, &capabilities()).unwrap();
		assert!(
			adapter
				.post_constraint(&constraint(vec![]), &ir, &capabilities())
				.unwrap_err()
				.to_string()
				.contains("not_a_builtin")
		);
		let mut nano = NanoZinc::default();
		let b = nano.add_var_bool(false);
		let ir = self::ir("bool_to_int");
		b.mark_in_solution();
		nano.add_constraint(ir.main_entry_point, [b.clone(), 1.into()], [], false);
		let mut adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert!(
			adapter
				.value(&b, I)
				.unwrap_err()
				.to_string()
				.contains("requires a parameter")
		);
	}

	#[test]
	fn integer_domains_preserve_unrestricted_ranges_and_holes() {
		let ir = ir("int_eq");
		let mut nano = NanoZinc::default();
		let domains: Vec<Value> = vec![
			shackle_runtime::value::INT_SET_INF.clone(),
			[IntVal::InfNeg..=IntVal::Int(17)].into_iter().collect(),
			[IntVal::Int(42)..=IntVal::InfPos].into_iter().collect(),
			[
				IntVal::InfNeg..=IntVal::Int(-1),
				IntVal::Int(1)..=IntVal::InfPos,
			]
			.into_iter()
			.collect(),
			[IntVal::Int(i64::MIN)..=IntVal::Int(i64::MAX)]
				.into_iter()
				.collect(),
		];
		let variables: Vec<_> = domains
			.iter()
			.map(|domain| nano.add_var_int(domain.clone(), false))
			.collect();
		let without_domain = nano.add_var_int(domains[0].clone(), false);
		if let DataView::IntVar(mut v) = without_domain.deref() {
			v.clear_domain();
		}
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		let actual: Vec<_> = adapter
			.model
			.decisions()
			.map(|d| OwnedValue::from(d.domain()))
			.collect();
		assert_eq!(
			actual,
			vec![
				OwnedValue::None,
				OwnedValue::IntSet((i64::MIN..=17).into()),
				OwnedValue::IntSet((42..=i64::MAX).into()),
				OwnedValue::IntSet([i64::MIN..=-1, 1..=i64::MAX].into_iter().collect()),
				OwnedValue::IntSet((i64::MIN..=i64::MAX).into()),
				OwnedValue::None,
			]
		);
		assert_eq!(adapter.model.constraint_len(), 0);
		assert_eq!(
			decode_assignment(&variables[0], &OwnedValue::Int(i64::MIN)).unwrap(),
			Value::from(i64::MIN)
		);
		assert_eq!(
			decode_assignment(&without_domain, &OwnedValue::Int(i64::MAX)).unwrap(),
			Value::from(i64::MAX)
		);
		assert!(decode_assignment(&variables[1], &OwnedValue::Int(18)).is_err());
		assert!(decode_assignment(&variables[2], &OwnedValue::Int(41)).is_err());
		assert!(decode_assignment(&variables[3], &OwnedValue::Int(0)).is_err());
	}

	#[test]
	fn integer_constants_are_not_restricted_to_a_portable_subset() {
		let ir = ir("int_eq");
		let mut adapter = Adapter::new(&NanoZinc::default(), &ir, &capabilities()).unwrap();
		for value in [i64::MIN, -2_147_483_647, 2_147_483_647, i64::MAX] {
			assert_eq!(
				adapter.value(&Value::from(value), I).unwrap(),
				OwnedValue::Int(value)
			);
		}
	}

	#[test]
	fn equalities_do_not_infer_domains() {
		for name in ["int_lin_eq", "int_lin_eq_reif"] {
			let ir = ir(name);
			let mut nano = NanoZinc::default();
			let x = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), false);
			let mut args = vec![
				Value::from_iter([Value::from(1), Value::from(-1)]),
				Value::from_iter([x, Value::from(1)]),
				0.into(),
			];
			if name.ends_with("_reif") {
				args.push(false.into());
			}
			nano.add_constraint(ir.main_entry_point, args, [], false);
			let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
			assert_eq!(
				OwnedValue::from(adapter.model.decision_domain(0.into())),
				OwnedValue::None
			);
			assert_eq!(adapter.model.constraint_len(), 1);
		}
	}
}
