//! Convert native NanoZinc calls and values to an owned FZnSO model.
use ::fznso::{DecisionIdx, LayeredModel, Model as _, OwnedAnnotation, OwnedValue, Type, TypeBase};
use rangelist::IntervalIterator;
use rustc_hash::FxHashMap;
use shackle_runtime::{
	DataView, FloatVal, IntVal, Value,
	nanozinc::{Constraint, DefiningConstraints, NanoZinc, Solve},
	value::FloatSetView,
};

use super::{Capabilities, dispatch, error};
use crate::Result;

const I: Type = Type::new(TypeBase::FznsoTypeBaseInt);
const B: Type = Type::new(TypeBase::FznsoTypeBaseBool);
const F: Type = Type::new(TypeBase::FznsoTypeBaseFloat);
const VI: Type = I.decision(true);
const VB: Type = B.decision(true);
const VF: Type = F.decision(true);
const VS: Type = VI.set(true);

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
		let mut groups = Vec::new();
		let mut constraints = Vec::new();
		// Discover and retain all decisions before conversion can add proxies.
		for weak in nanozinc.declarations() {
			if let Some(value) = weak.upgrade() {
				adapter.discover(&value, false, &mut groups, &mut constraints)?;
			}
		}
		let objective = match nanozinc.solve() {
			Solve::Satisfy { .. } => None,
			Solve::Minimize { objective, .. } => Some(objective_argument(
				objective,
				"int_minimize",
				"float_minimize",
			)),
			Solve::Maximize { objective, .. } => Some(objective_argument(
				objective,
				"int_maximize",
				"float_maximize",
			)),
		};
		for annotation in nanozinc.solve().annotations() {
			adapter.discover(annotation, true, &mut groups, &mut constraints)?;
		}
		if let Some((_, _, value)) = objective {
			adapter.discover(value, true, &mut groups, &mut constraints)?;
		}
		for constraint in constraints {
			adapter.post_constraint(&constraint, ir, caps)?;
		}
		let mut annotations = Vec::new();
		for annotation in nanozinc.solve().annotations() {
			adapter.append_solve_annotation(annotation, ir, &mut annotations)?;
		}
		let (ident, argument) = match objective {
			Some((name, ty, value)) => (Some(name), adapter.value(value, ty)?),
			None => (None, OwnedValue::None),
		};
		adapter.model.set_objective(ident, argument, annotations);
		Ok(adapter)
	}

	/// FZnSO has a flat objective annotation list. Sequential compositions are
	/// equivalent to appending their members in order, including warm starts.
	fn append_solve_annotation(
		&mut self,
		value: &Value,
		ir: &shackle_ir::Program,
		result: &mut Vec<OwnedAnnotation>,
	) -> Result<()> {
		let DataView::Annotation(call) = value.deref() else {
			return Err(error("expected a solve annotation"));
		};
		let declaration = &ir.annotations[call.annotation];
		let name = &ir.strings[declaration.name];
		if call.arguments.len() != declaration.boolean_parameters.len() {
			return Err(error(format!(
				"invalid argument count for annotation `{name}`"
			)));
		}
		match name.as_str() {
			"empty_annotation" if call.arguments.is_empty() => {}
			"seq_search" | "warm_start_array" => {
				let [members] = call.arguments else {
					return Err(error(format!("`{name}` requires one array of annotations")));
				};
				let DataView::Seq(members) = members.deref() else {
					return Err(error(format!("`{name}` requires one array of annotations")));
				};
				for member in members.iter() {
					self.append_solve_annotation(member, ir, result)?;
				}
			}
			_ => {
				let arguments = call
					.arguments
					.iter()
					.zip(&declaration.boolean_parameters)
					.map(|(value, boolean)| self.annotation_value(value, *boolean, ir))
					.collect::<Result<Vec<_>>>()?;
				result.push(OwnedAnnotation::new(name.clone(), arguments));
			}
		}
		Ok(())
	}

	/// Boolean constants share the integer representation in the runtime. Use
	/// declaration metadata for every argument, including unknown annotations.
	fn annotation_value(
		&mut self,
		value: &Value,
		boolean: bool,
		ir: &shackle_ir::Program,
	) -> Result<OwnedValue> {
		let decision_type = match value.deref() {
			DataView::BoolVar(_) | DataView::IntVar(_) => {
				if boolean {
					VB
				} else {
					VI
				}
			}
			DataView::FloatVar(_) if !boolean => VF,
			DataView::IntSetVar(_) if !boolean => VS,
			DataView::Int(IntVal::Int(n)) => {
				return match (boolean, n) {
					(true, 0 | 1) => Ok(OwnedValue::Bool(n == 1)),
					(false, _) => Ok(OwnedValue::Int(n)),
					_ => Err(error("invalid Boolean annotation argument")),
				};
			}
			DataView::Float(n) if !boolean && n.is_finite() => {
				return Ok(OwnedValue::Float(n.into()));
			}
			DataView::Str(s) if !boolean => return Ok(OwnedValue::String(s.to_owned())),
			DataView::Seq(values) => {
				return values
					.iter()
					.map(|v| self.annotation_value(v, boolean, ir))
					.collect::<Result<Vec<_>>>()
					.map(OwnedValue::List);
			}
			DataView::IntSet(_) if !boolean => return int_set(value),
			DataView::FloatSet(values) if !boolean => return Ok(float_set(values)),
			DataView::Annotation(call) if !boolean => {
				let declaration = &ir.annotations[call.annotation];
				let name = &ir.strings[declaration.name];
				if !call.arguments.is_empty() || !declaration.boolean_parameters.is_empty() {
					return Err(error(format!(
						"FZnSO cannot represent nested annotation `{name}` with arguments; only top-level seq_search and warm_start_array compositions can be expanded"
					)));
				}
				return Ok(OwnedValue::String(name.clone()));
			}
			_ => return Err(error("unsupported value in FZnSO annotation")),
		};
		// Release the variable view above before value() locks the variable.
		// bool2int is a runtime no-op; an integer argument may need a proxy.
		self.value(value, decision_type)
	}

	fn discover_constraint(
		&mut self,
		constraint: &Constraint,
		groups: &mut Vec<DefiningConstraints>,
		constraints: &mut Vec<Constraint>,
	) -> Result<()> {
		for value in constraint.arguments.iter().chain(&constraint.annotations) {
			self.discover(value, true, groups, constraints)?;
		}
		Ok(())
	}

	fn discover(
		&mut self,
		value: &Value,
		referenced: bool,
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
					v.is_fixed(),
				))
			}
			DataView::IntVar(v) => {
				// Most calls revisit existing decisions. Avoid copying/converting
				// their domains again while traversing constraint arguments.
				if self.ids.contains_key(&v.ident()) {
					return Ok(());
				}
				let domain = v.domain();
				let fixed = domain.as_ref().is_some_and(|domain| {
					let domain = domain.as_int_set();
					domain.lower_bound().is_finite() && domain.lower_bound() == domain.upper_bound()
				});
				Some((v.ident(), VI, int_domain(domain)?, v.in_solution(), fixed))
			}
			DataView::FloatVar(v) => {
				if self.ids.contains_key(&v.ident()) {
					return Ok(());
				}
				let domain = v.domain().map_or(OwnedValue::None, |domain| {
					let set = domain.as_float_set();
					if set.intervals().next().is_some_and(|r| {
						*r.start() == FloatVal::NEG_INFINITY && *r.end() == FloatVal::INFINITY
					}) {
						return OwnedValue::None;
					}
					// Limit infinite endpoints to the finite scalar values FZnSO can assign.
					OwnedValue::FloatSet(
						set.intervals()
							.filter_map(|r| {
								let start = f64::from(*r.start()).max(f64::MIN);
								let end = f64::from(*r.end()).min(f64::MAX);
								(start <= end).then_some(start..=end)
							})
							.collect(),
					)
				});
				Some((v.ident(), VF, domain, v.in_solution(), v.is_fixed()))
			}
			DataView::IntSetVar(v) => {
				if self.ids.contains_key(&v.ident()) {
					return Ok(());
				}
				// The domain is the upper bound on set membership.
				let domain = v.domain();
				let fixed = fixed_set(domain.as_ref(), v.card().as_ref());
				Some((v.ident(), VS, int_domain(domain)?, v.in_solution(), fixed))
			}
			DataView::Seq(seq) => {
				for member in seq.iter() {
					self.discover(member, referenced, groups, constraints)?;
				}
				None
			}
			DataView::Annotation(annotation) => {
				for member in annotation.arguments {
					self.discover(member, referenced, groups, constraints)?;
				}
				None
			}
			_ => None,
		};
		let Some((id, ty, domain, in_solution, fixed)) = descriptor else {
			return Ok(());
		};
		if referenced || in_solution || !fixed {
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
		}
		// A fixed variable can still own constraints. Follow its group even if
		// it has no decision, and allocate one later if a reference is found.
		if let Some(group) = value.defining_constraints()
			&& !groups.iter().any(|seen| seen.same_group(&group))
		{
			groups.push(group.clone());
			for c in group.constraints() {
				self.discover_constraint(&c, groups, constraints)?;
				constraints.push(c);
			}
			for value in group.outputs().into_iter().chain(group.retained_inputs()) {
				self.discover(&value, false, groups, constraints)?;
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
		let (index, actual) = match value.deref() {
			DataView::BoolVar(v) => (self.ids[&v.ident()], VB),
			DataView::IntVar(v) => (self.ids[&v.ident()], VI),
			DataView::FloatVar(v) => (self.ids[&v.ident()], VF),
			DataView::IntSetVar(v) => (self.ids[&v.ident()], VS),
			DataView::IntSet(_) if ty.set_of && ty.base == I.base => return int_set(value),
			DataView::FloatSet(set) if ty.set_of && ty.base == F.base => {
				return Ok(float_set(set));
			}
			DataView::Float(n) if !ty.set_of && ty.base == F.base && n.is_finite() => {
				return Ok(OwnedValue::Float(n.into()));
			}
			DataView::Int(IntVal::Int(i)) if !ty.set_of => {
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
		if actual.base == ty.base && actual.set_of == ty.set_of {
			return Ok(OwnedValue::Decision(index));
		}
		if actual == VB && !ty.set_of && ty.base == I.base {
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
		if (name.starts_with("int_lin_")
			|| name.starts_with("bool_lin_")
			|| name.starts_with("float_lin_"))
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

fn objective_argument<'a>(
	value: &'a Value,
	integer: &'static str,
	float: &'static str,
) -> (&'static str, Type, &'a Value) {
	match value.deref() {
		DataView::Float(_) | DataView::FloatVar(_) => (float, VF, value),
		_ => (integer, VI, value),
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
		OwnedValue::Float(n) => !ty.list_of && !ty.set_of && ty.base == F.base && n.is_finite(),
		OwnedValue::IntSet(_) => !ty.list_of && ty.set_of && ty.base == I.base,
		OwnedValue::FloatSet(_) => !ty.list_of && ty.set_of && ty.base == F.base,
		_ => false,
	}
}

fn int_domain(domain: Option<Value>) -> Result<OwnedValue> {
	let Some(domain) = domain else {
		return Ok(OwnedValue::None);
	};
	let set = domain.as_int_set();
	if set.is_contiguous()
		&& set.lower_bound() == IntVal::InfNeg
		&& set.upper_bound() == IntVal::InfPos
	{
		return Ok(OwnedValue::None);
	}
	int_set(&domain)
}

fn fixed_set(domain: Option<&Value>, cardinality: Option<&Value>) -> bool {
	let (Some(domain), Some(cardinality)) = (domain, cardinality) else {
		return false;
	};
	let domain = domain.as_int_set();
	let cardinality = cardinality.as_int_set();
	let IntVal::Int(required) = cardinality.lower_bound() else {
		return false;
	};
	if cardinality.upper_bound() != required.into() || !domain.is_finite() {
		return false;
	}
	// A finite integer range can still contain more than i64::MAX elements.
	let size: i128 = domain
		.intervals()
		.map(|range| {
			let (IntVal::Int(lower), IntVal::Int(upper)) = range.into_inner() else {
				unreachable!("the domain has finite bounds");
			};
			i128::from(upper) - i128::from(lower) + 1
		})
		.sum();
	size == i128::from(required)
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

fn float_set(set: FloatSetView<'_>) -> OwnedValue {
	OwnedValue::FloatSet(
		set.intervals()
			.map(|r| f64::from(*r.start())..=f64::from(*r.end()))
			.collect(),
	)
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
		(DataView::FloatVar(v), OwnedValue::Float(n)) if n.is_finite() => {
			let n = FloatVal::from(*n);
			if v.domain().is_none_or(|domain| {
				domain
					.as_float_set()
					.intervals()
					.any(|range| range.contains(&n))
			}) {
				Ok(n.into())
			} else {
				Err(error(format!(
					"FZnSO solution float {n} is outside its decision domain"
				)))
			}
		}
		(DataView::IntSetVar(v), OwnedValue::IntSet(ranges)) => {
			let set: Value = ranges
				.into_iter()
				.map(|r| {
					let (&start, &end) = r.into_inner();
					IntVal::Int(start)..=IntVal::Int(end)
				})
				.collect();
			if v.domain()
				.is_none_or(|domain| set.as_int_set().subset(&domain.as_int_set()))
			{
				Ok(set)
			} else {
				Err(error(
					"FZnSO solution set has members outside its decision domain",
				))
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

	#[test]
	fn integer_set_domains_bound_membership() {
		let ir = ir("unused");
		let mut nano = NanoZinc::default();
		let bounded = nano.add_var_set_of_int(
			[
				IntVal::Int(-3)..=IntVal::Int(1),
				IntVal::Int(3)..=IntVal::Int(5),
			]
			.into_iter()
			.collect(),
			false,
		);
		let empty_domain =
			nano.add_var_set_of_int(shackle_runtime::value::INT_SET_EMPTY.clone(), false);
		let unrestricted =
			nano.add_var_set_of_int(shackle_runtime::value::INT_SET_INF.clone(), false);
		let caps = Capabilities {
			decisions: vec![VS],
			..Default::default()
		};
		let adapter = Adapter::new(&nano, &ir, &caps).unwrap();
		adapter.validate(&caps).unwrap();
		let domains: Vec<_> = adapter
			.model
			.decisions()
			.map(|d| OwnedValue::from(d.domain()))
			.collect();
		let full_domain = OwnedValue::IntSet([-3..=1, 3..=5].into_iter().collect());
		let empty = OwnedValue::IntSet(Default::default());
		assert_eq!(domains, [full_domain, empty.clone(), OwnedValue::None]);

		let members = OwnedValue::IntSet([0..=1, 3..=4].into_iter().collect());
		let decoded = decode_assignment(&bounded, &members).unwrap();
		assert_eq!(int_set(&decoded).unwrap(), members);
		assert!(decode_assignment(&bounded, &empty).is_ok());
		assert!(decode_assignment(&empty_domain, &empty).is_ok());
		assert!(decode_assignment(&empty_domain, &members).is_err());
		for value in [
			OwnedValue::IntSet((1..=3).into()),
			OwnedValue::IntSet((5..=6).into()),
			OwnedValue::Int(3),
			OwnedValue::None,
		] {
			assert!(decode_assignment(&bounded, &value).is_err());
		}
		let full_width = OwnedValue::IntSet((i64::MIN..=i64::MAX).into());
		let decoded = decode_assignment(&unrestricted, &full_width).unwrap();
		assert_eq!(int_set(&decoded).unwrap(), full_width);
	}

	#[test]
	fn float_domains_preserve_ranges_and_validate_assignments() {
		let ir = ir("unused");
		let mut nano = NanoZinc::default();
		let bounded = nano.add_var_float(
			[
				FloatVal::from(0.0)..=1.0.into(),
				FloatVal::from(3.0)..=4.0.into(),
			]
			.into_iter()
			.collect(),
			false,
		);
		let one_sided = nano.add_var_float(
			[FloatVal::NEG_INFINITY..=5.0.into()].into_iter().collect(),
			false,
		);
		let unrestricted = nano.add_var_float(shackle_runtime::value::FLOAT_SET_INF.clone(), false);
		let empty = nano.add_var_float(shackle_runtime::value::FLOAT_SET_EMPTY.clone(), false);
		let caps = Capabilities {
			decisions: vec![VF],
			..Default::default()
		};
		let adapter = Adapter::new(&nano, &ir, &caps).unwrap();
		adapter.validate(&caps).unwrap();
		let domains: Vec<_> = adapter
			.model
			.decisions()
			.map(|d| OwnedValue::from(d.domain()))
			.collect();
		assert_eq!(
			domains,
			[
				OwnedValue::FloatSet([0.0..=1.0, 3.0..=4.0].into_iter().collect()),
				OwnedValue::FloatSet((f64::MIN..=5.0).into()),
				OwnedValue::None,
				OwnedValue::FloatSet(Default::default()),
			]
		);
		for n in [0.0, 1.0, 3.0, 4.0] {
			assert_eq!(
				decode_assignment(&bounded, &OwnedValue::Float(n))
					.unwrap()
					.as_float(),
				n.into()
			);
		}
		for value in [
			OwnedValue::Float(2.0),
			OwnedValue::Float(f64::INFINITY),
			OwnedValue::Float(f64::NAN),
			OwnedValue::Int(3),
			OwnedValue::None,
		] {
			assert!(decode_assignment(&bounded, &value).is_err());
		}
		assert!(decode_assignment(&one_sided, &OwnedValue::Float(6.0)).is_err());
		assert!(decode_assignment(&unrestricted, &OwnedValue::Float(f64::MAX)).is_ok());
		assert!(decode_assignment(&empty, &OwnedValue::Float(0.0)).is_err());
	}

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

	fn annotation(
		ir: &mut shackle_ir::Program,
		name: &str,
		booleans: Vec<bool>,
		arguments: Vec<Value>,
	) -> Value {
		let name = ir.strings.insert(name.to_owned());
		let annotation = ir.annotations.insert(shackle_ir::Annotation {
			name,
			boolean_parameters: booleans,
		});
		Value::new_annotation(annotation, arguments)
	}

	fn annotations(model: &LayeredModel) -> Vec<OwnedAnnotation> {
		model
			.objective()
			.annotations()
			.map(|ann| {
				OwnedAnnotation::new(
					ann.ident(),
					(0..ann.argument_len())
						.map(|i| OwnedValue::from(ann.argument(i)))
						.collect(),
				)
			})
			.collect()
	}

	#[test]
	fn unknown_solve_annotations_use_boolean_metadata_and_preserve_native_values() {
		let mut ir = ir("unused");
		let mut nano = NanoZinc::default();
		let b = nano.add_var_bool(false);
		let x = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), false);
		let atom = annotation(&mut ir, "input_order", vec![], vec![]);
		let call = annotation(
			&mut ir,
			"backend_custom",
			vec![
				true, true, false, false, false, false, false, true, false, false, false,
			],
			vec![
				true.into(),
				Value::from_iter([Value::from(false), Value::from(true)]),
				1.into(),
				Value::from_iter([Value::from(0), Value::from(1)]),
				0.125.into(),
				"text".into(),
				atom,
				b.clone(),
				x.clone(),
				b,
				[IntVal::Int(-2)..=IntVal::Int(3)].into_iter().collect(),
			],
		);
		nano.set_solve(Solve::Satisfy {
			annotations: vec![call],
		});
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert!(adapter.model.objective().is_satisfy());
		assert!(
			adapter.solution_variables.is_empty(),
			"search-only decisions are not solution variables"
		);
		assert_eq!(
			adapter.model.decision_len(),
			3,
			"two decisions and one cached bool2int proxy"
		);
		assert_eq!(
			annotations(&adapter.model),
			[OwnedAnnotation::new(
				"backend_custom",
				vec![
					OwnedValue::Bool(true),
					OwnedValue::List(vec![OwnedValue::Bool(false), OwnedValue::Bool(true)]),
					OwnedValue::Int(1),
					OwnedValue::List(vec![OwnedValue::Int(0), OwnedValue::Int(1)]),
					OwnedValue::Float(0.125),
					OwnedValue::String("text".into()),
					OwnedValue::String("input_order".into()),
					OwnedValue::Decision(0.into()),
					OwnedValue::Decision(1.into()),
					OwnedValue::Decision(2.into()),
					OwnedValue::IntSet((-2..=3).into()),
				]
			)]
		);
		assert_eq!(
			adapter.model.constraints().next().unwrap().ident(),
			"bool_to_int"
		);
		adapter.validate(&capabilities()).unwrap();
	}

	#[test]
	fn sequential_search_and_warm_start_compositions_keep_their_order() {
		let mut ir = ir("unused");
		let first = annotation(&mut ir, "first", vec![], vec![]);
		let second = annotation(&mut ir, "second", vec![], vec![]);
		let third = annotation(&mut ir, "third", vec![], vec![]);
		let empty = annotation(&mut ir, "empty_annotation", vec![], vec![]);
		let warm = annotation(
			&mut ir,
			"warm_start_array",
			vec![false],
			vec![Value::from_iter([first, empty])],
		);
		let nested = annotation(
			&mut ir,
			"seq_search",
			vec![false],
			vec![Value::from_iter([second])],
		);
		let root = annotation(
			&mut ir,
			"seq_search",
			vec![false],
			vec![Value::from_iter([warm, nested])],
		);
		let mut nano = NanoZinc::default();
		nano.set_solve(Solve::Satisfy {
			annotations: vec![root, third],
		});
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(
			annotations(&adapter.model),
			["first", "second", "third"].map(|n| OwnedAnnotation::new(n, vec![]))
		);
	}

	#[test]
	fn objective_annotations_retain_search_only_defining_constraints() {
		let mut ir = ir("int_abs");
		let mut nano = NanoZinc::default();
		nano.push_pending();
		let hidden = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), true);
		nano.add_constraint(ir.main_entry_point, [hidden.clone(), 1.into()], [], false);
		nano.pop_pending();
		let search = annotation(&mut ir, "backend_search", vec![false], vec![hidden]);
		let objective = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), false);
		nano.set_solve(Solve::Minimize {
			objective,
			annotations: vec![search],
		});
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(adapter.model.objective_ident(), "int_minimize");
		assert_eq!(adapter.model.constraint_len(), 1);
		assert_eq!(adapter.solution_variables.len(), 1);
		assert_eq!(annotations(&adapter.model).len(), 1);
		assert!(!adapter.model.decisions().next().unwrap().in_solution());
	}

	#[test]
	fn unsupported_nested_annotations_and_malformed_arguments_report_errors() {
		for case in 0..4 {
			let mut ir = ir("unused");
			let inner = annotation(&mut ir, "nested_call", vec![true], vec![true.into()]);
			let call = match case {
				0 => annotation(&mut ir, "wrapper", vec![false], vec![inner]),
				1 => annotation(&mut ir, "bad_boolean", vec![true], vec![2.into()]),
				2 => annotation(&mut ir, "bad_arity", vec![], vec![1.into()]),
				_ => annotation(&mut ir, "seq_search", vec![false], vec![1.into()]),
			};
			let mut nano = NanoZinc::default();
			nano.set_solve(Solve::Satisfy {
				annotations: vec![call],
			});
			let err = Adapter::new(&nano, &ir, &capabilities())
				.err()
				.unwrap()
				.to_string();
			let expected = [
				"nested annotation `nested_call`",
				"Boolean annotation",
				"argument count",
				"array of annotations",
			][case];
			assert!(err.contains(expected), "{err}");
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
		nano.push_root_scope();
		nano.add_constraint(
			ir.main_entry_point,
			[required_bool.clone(), required_int.clone()],
			[],
			false,
		);
		nano.pop_pending();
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
		nano.push_root_scope();
		nano.add_constraint(ir.main_entry_point, [x, 2.into()], [], false);
		nano.pop_pending();
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert!(adapter.solution_variables.is_empty());
		assert_eq!(adapter.model.decision_len(), 1);
		assert!(!adapter.model.decisions().next().unwrap().in_solution());
		assert_eq!(adapter.model.constraint_len(), 1);
	}

	#[test]
	fn literal_root_constraint_needs_no_decisions() {
		let mut ir = ir("int_eq");
		ir.functions[ir.main_entry_point].boolean_parameters = vec![false, false];
		let mut nano = NanoZinc::default();
		let caps = Capabilities {
			constraints: vec![("int_eq".to_owned(), vec![I, I])],
			..Default::default()
		};
		nano.push_root_scope();
		nano.add_constraint(ir.main_entry_point, [2.into(), 3.into()], [], false);
		nano.pop_pending();
		let printed = nano.print(&ir);
		assert_eq!(
			printed.trim(),
			concat!(
				"var true: _X_INTRODUCED_0; % defined by group 1\n\n",
				"% defining group 1\nconstraint int_eq(2, 3);\n\nsolve satisfy;"
			)
		);
		let adapter = Adapter::new(&nano, &ir, &caps).unwrap();
		adapter.validate(&caps).unwrap();
		assert_eq!(adapter.model.decision_len(), 0);
		assert_eq!(adapter.model.constraint_len(), 1);
		assert_eq!(
			adapter.model.constraints().next().unwrap().ident(),
			"int_eq"
		);
		assert!(adapter.solution_variables.is_empty());
	}

	#[test]
	fn fixed_variables_keep_decisions_only_when_needed() {
		let mut ir = ir("int_abs");
		let mut nano = NanoZinc::default();
		let int_domain: Value = [IntVal::Int(2)..=IntVal::Int(2)].into_iter().collect();
		let unused_int = nano.add_var_int(int_domain.clone(), false);
		let unused_float = nano.add_var_float(
			[FloatVal::from(1.0)..=1.0.into()].into_iter().collect(),
			false,
		);
		let unused_set = nano.add_var_set_of_int(int_domain.clone(), false);
		if let DataView::IntSetVar(mut var) = unused_set.deref() {
			var.set_card([IntVal::Int(1)..=IntVal::Int(1)].into_iter().collect());
		}
		let in_constraint = nano.add_var_int(int_domain.clone(), false);
		let objective = nano.add_var_int(int_domain, false);
		let in_output = nano.add_var_bool(false);
		let in_annotation = nano.add_var_bool(false);
		for value in [&in_output, &in_annotation] {
			let DataView::BoolVar(mut var) = value.deref() else {
				unreachable!()
			};
			var.set_domain(false);
		}
		in_output.mark_in_solution();
		let search = annotation(
			&mut ir,
			"backend_search",
			vec![true],
			vec![Value::from_iter([in_annotation.clone()])],
		);
		nano.set_solve(Solve::Minimize {
			objective: objective.clone(),
			annotations: vec![search],
		});
		nano.push_root_scope();
		nano.add_constraint(
			ir.main_entry_point,
			[in_constraint.clone(), 2.into()],
			[],
			false,
		);
		nano.pop_pending();

		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(adapter.model.decision_len(), 4);
		assert_eq!(adapter.model.constraint_len(), 1);
		assert_eq!(adapter.solution_variables.len(), 2);
		assert!(
			adapter
				.solution_variables
				.iter()
				.any(|binding| binding.variable == in_output)
		);
		assert!(
			adapter
				.solution_variables
				.iter()
				.any(|binding| binding.variable == objective)
		);
		assert!(matches!(
			OwnedValue::from(adapter.model.constraints().next().unwrap().argument(0)),
			OwnedValue::Decision(_)
		));
		assert!(matches!(
			OwnedValue::from(adapter.model.objective().arg()),
			OwnedValue::Decision(_)
		));
		let DataView::BoolVar(var) = in_annotation.deref() else {
			unreachable!()
		};
		assert_eq!(
			annotations(&adapter.model),
			[OwnedAnnotation::new(
				"backend_search",
				vec![OwnedValue::List(vec![OwnedValue::Decision(
					adapter.ids[&var.ident()]
				)])]
			)]
		);
		drop((unused_int, unused_float, unused_set));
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
		nano.push_root_scope();
		nano.add_constraint(ir.main_entry_point, [b.clone(), 1.into()], [], false);
		nano.add_constraint(ir.main_entry_point, [b, 0.into()], [], false);
		nano.pop_pending();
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
		let intervening = nano.add_var_int(domain.clone(), false);
		let b = nano.add_var_int(domain.clone(), true);
		let unused = nano.add_var_int(domain, true);
		a.mark_in_solution();
		intervening.mark_in_solution();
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
		drop((b, unused));
		let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
		assert_eq!(adapter.solution_variables.len(), 2);
		assert_eq!(adapter.model.decision_len(), 4);
		assert!(adapter.model.decision_in_solution(adapter.ids[&1]));
		assert!(adapter.model.decision_in_solution(adapter.ids[&2]));
		assert!(!adapter.model.decision_in_solution(adapter.ids[&3]));
		assert!(!adapter.model.decision_in_solution(adapter.ids[&4]));
		assert_eq!(adapter.model.constraint_len(), 1);
		let mut solver_values = vec![OwnedValue::None; adapter.model.decision_len()];
		solver_values[adapter.ids[&1].0] = OwnedValue::Int(2);
		solver_values[adapter.ids[&2].0] = OwnedValue::Int(3);
		let values = adapter
			.solution_variables
			.iter()
			.map(|binding| solver_values[binding.decision.0].clone())
			.collect::<Vec<_>>();
		super::super::apply_assignments(&adapter.solution_variables, &values).unwrap();
		assert_eq!(a.fix().unwrap(), Value::from(2));
		assert_eq!(intervening.fix().unwrap(), Value::from(3));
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
		nano.push_root_scope();
		nano.add_constraint(
			ir.main_entry_point,
			[values, Value::from(-2), Value::from(-1), 8.into()],
			[],
			false,
		);
		nano.pop_pending();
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
		nano.push_root_scope();
		nano.add_constraint(ir.main_entry_point, [b.clone(), 1.into()], [], false);
		nano.pop_pending();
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
			nano.push_root_scope();
			nano.add_constraint(ir.main_entry_point, args, [], false);
			nano.pop_pending();
			let adapter = Adapter::new(&nano, &ir, &capabilities()).unwrap();
			assert_eq!(
				OwnedValue::from(adapter.model.decision_domain(0.into())),
				OwnedValue::None
			);
			assert_eq!(adapter.model.constraint_len(), 1);
		}
	}
}
