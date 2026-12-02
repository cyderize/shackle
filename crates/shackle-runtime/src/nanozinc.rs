//! NanoZinc model
//!
//! Represents the state of the instance

use std::{
	fmt::Write,
	sync::{
		Arc, Mutex, Weak,
		atomic::{AtomicU64, Ordering},
	},
};

use rustc_hash::{FxHashMap, FxHashSet};

use crate::{DataView, Value, value::WeakValue};

/// A NanoZinc model, which consists of a list of items (variables and constraints).
#[derive(Debug, Default)]
pub struct NanoZinc {
	items: Vec<Item>,
	// A domain can represent a subsumed non-defining constraint. Keep that
	// variable alive until the restriction is known to be redundant.
	domain_roots: Vec<Value>,
	next_id: AtomicU64,
	pending: Vec<PendingNanoZinc>,
	solve: Solve,
}

impl NanoZinc {
	/// Retain a variable whose domain represents a removed constraint.
	///
	/// Register the root before removing the constraint. Repeated registrations
	/// of the same variable are idempotent.
	pub fn retain_domain(&mut self, variable: &Value) {
		let weak = variable.downgrade();
		assert!(
			self.items
				.iter()
				.any(|item| matches!(item, Item::Variable(v) if *v == weak)),
			"domain root must be a variable in this model"
		);
		if !self
			.domain_roots
			.iter()
			.any(|root| root.same_identity(variable))
		{
			self.domain_roots.push(variable.clone());
		}
	}

	/// Release a domain root once the restrictions it represents are redundant.
	///
	/// The caller is responsible for proving redundancy without relying on the
	/// restrictions being removed. Returns whether a root was present.
	pub fn release_domain(&mut self, variable: &Value) -> bool {
		if let Some(index) = self
			.domain_roots
			.iter()
			.position(|root| root.same_identity(variable))
		{
			let _ = self.domain_roots.swap_remove(index);
			true
		} else {
			false
		}
	}

	/// Add a fresh boolean variable to the NanoZinc
	pub fn add_var_bool(&mut self, is_defined: bool) -> Value {
		let var = Value::new_bool_var(self.next_id.fetch_add(1, Ordering::Relaxed));
		self.items.push(Item::Variable(var.downgrade()));
		if is_defined {
			let _ = self
				.pending
				.last_mut()
				.unwrap()
				.variables_defined
				.insert(var.clone());
		}
		var
	}

	/// Add a fresh integer variable to the NanoZinc
	pub fn add_var_int(&mut self, domain: Value, is_defined: bool) -> Value {
		let var = Value::new_int_var(self.next_id.fetch_add(1, Ordering::Relaxed), domain);
		self.items.push(Item::Variable(var.downgrade()));
		if is_defined {
			let _ = self
				.pending
				.last_mut()
				.unwrap()
				.variables_defined
				.insert(var.clone());
		}
		var
	}

	/// Add a fresh float variable to the NanoZinc
	pub fn add_var_float(&mut self, domain: Value, is_defined: bool) -> Value {
		let var = Value::new_float_var(self.next_id.fetch_add(1, Ordering::Relaxed), domain);
		self.items.push(Item::Variable(var.downgrade()));

		if is_defined {
			let _ = self
				.pending
				.last_mut()
				.unwrap()
				.variables_defined
				.insert(var.clone());
		}
		var
	}

	/// Add a fresh int set variable to the NanoZinc
	pub fn add_var_set_of_int(&mut self, domain: Value, is_defined: bool) -> Value {
		let var = Value::new_int_set_var(self.next_id.fetch_add(1, Ordering::Relaxed), domain);
		self.items.push(Item::Variable(var.downgrade()));
		if is_defined {
			let _ = self
				.pending
				.last_mut()
				.unwrap()
				.variables_defined
				.insert(var.clone());
		}
		var
	}

	/// Add a constraint to the NanoZinc
	pub fn add_constraint(
		&mut self,
		function: shackle_ir::FunctionId,
		arguments: impl IntoIterator<Item = Value>,
		annotations: impl IntoIterator<Item = Value>,
		is_delayed: bool,
	) {
		let arguments = arguments.into_iter().collect();
		let annotations = annotations.into_iter().collect();
		let constraint = Constraint {
			function,
			arguments,
			annotations,
			is_delayed,
		};

		if let Some(pending) = self.pending.last_mut() {
			pending.constraints.push(constraint);
		} else {
			self.items.push(Item::Constraint(constraint));
		}
	}

	/// Push a new pending NanoZinc context onto the stack
	pub fn push_pending(&mut self) {
		self.pending.push(PendingNanoZinc::default());
	}

	/// Pop the top pending NanoZinc context off the stack and apply it to the model
	pub fn pop_pending(&mut self) {
		let pending = self.pending.pop().unwrap();
		let defining = DefiningConstraints::new(&pending.variables_defined, &pending.constraints);
		for v in &pending.variables_defined {
			v.install_definitions(&defining);
		}
	}

	/// Iterate over the items in the model.
	pub fn items(&self) -> impl Iterator<Item = &Item> {
		self.items.iter()
	}

	/// Iterate over the items in the model mutably.
	pub fn items_mut(&mut self) -> impl Iterator<Item = &mut Item> {
		self.items.iter_mut()
	}

	/// Get the top-level delayed constraints (excluding shared definitions).
	pub fn delayed_constraints(&self) -> impl Iterator<Item = &Constraint> {
		self.items.iter().filter_map(|item| match item {
			Item::Constraint(constraint) if constraint.is_delayed => Some(constraint),
			_ => None,
		})
	}

	/// Get mutable references to top-level delayed constraints only.
	pub fn delayed_constraints_mut(&mut self) -> impl Iterator<Item = &mut Constraint> {
		self.items.iter_mut().filter_map(|item| match item {
			Item::Constraint(constraint) if constraint.is_delayed => Some(constraint),
			_ => None,
		})
	}

	/// Remove and return top-level delayed constraints only.
	pub fn take_delayed_constraints(&mut self) -> Vec<Constraint> {
		let mut delayed = Vec::new();
		self.items.retain(|item| match item {
			Item::Variable(_) => true,
			Item::Constraint(constraint) => {
				if constraint.is_delayed {
					delayed.push(constraint.clone());
					false
				} else {
					true
				}
			}
		});
		delayed
	}

	/// Snapshot all reachable delayed calls, including shared definitions.
	///
	/// The returned calls own their arguments. Mutating a snapshot does not
	/// change the model. No definition or variable locks are held by the result.
	pub fn delayed_constraints_snapshot(&self) -> Vec<Constraint> {
		self.delayed_owners()
			.into_iter()
			.flat_map(|owner| owner.constraints.into_iter().filter(|c| c.is_delayed))
			.collect()
	}

	/// Mark selected delayed calls complete, retaining them as model constraints.
	///
	/// Visits each delayed occurrence in the starting model, including reachable
	/// shared definitions, exactly once. The predicate sees owned snapshots with
	/// no variable or group locks held. Decisions are applied after all callbacks
	/// return, so a panic leaves the completion flags unchanged. Returns the number
	/// completed; subsequent calls skip those occurrences.
	pub fn complete_delayed_constraints(
		&mut self,
		mut predicate: impl FnMut(&Constraint) -> bool,
	) -> usize {
		let decisions: Vec<_> = self
			.delayed_owners()
			.into_iter()
			.map(|owner| {
				let selected: Vec<_> = owner
					.constraints
					.iter()
					.enumerate()
					.filter_map(|(index, call)| {
						(call.is_delayed && predicate(call)).then_some(index)
					})
					.collect();
				(owner, selected)
			})
			.collect();
		let mut completed = 0;
		for (owner, selected) in decisions {
			completed += selected.len();
			if let Some(group) = owner.group {
				let mut state = group.constraints.as_ref().unwrap().state.lock().unwrap();
				for index in selected {
					state.constraints[index].is_delayed = false;
				}
			} else {
				for index in selected {
					let Item::Constraint(call) = &mut self.items[owner.indices[index]] else {
						unreachable!()
					};
					call.is_delayed = false;
				}
			}
		}
		completed
	}

	pub(crate) fn delayed_owners(&self) -> Vec<DelayedOwner> {
		let mut owners = Vec::new();
		let mut top = DelayedOwner {
			group: None,
			constraints: Vec::new(),
			indices: Vec::new(),
			outputs: FxHashSet::default(),
		};
		let mut todo = Vec::new();
		for (index, item) in self.items.iter().enumerate() {
			match item {
				Item::Variable(weak) => todo.extend(weak.upgrade()),
				Item::Constraint(c) => {
					todo.extend(c.arguments.iter().chain(&c.annotations).cloned());
					top.constraints.push(c.clone());
					top.indices.push(index);
				}
			}
		}
		todo.extend(self.solve.annotations().iter().cloned());
		match &self.solve {
			Solve::Satisfy { .. } => {}
			Solve::Minimize { objective, .. } | Solve::Maximize { objective, .. } => {
				todo.push(objective.clone())
			}
		}
		owners.push(top);
		let mut variables = FxHashSet::default();
		let mut groups = FxHashSet::default();
		while let Some(value) = todo.pop() {
			let id = match value.deref() {
				DataView::BoolVar(v) => Some(v.ident()),
				DataView::IntVar(v) => Some(v.ident()),
				DataView::FloatVar(v) => Some(v.ident()),
				DataView::IntSetVar(v) => Some(v.ident()),
				DataView::Seq(seq) => {
					todo.extend(seq.iter().cloned());
					None
				}
				DataView::Annotation(a) => {
					todo.extend(a.arguments.iter().cloned());
					None
				}
				_ => None,
			};
			let Some(id) = id else {
				continue;
			};
			if !variables.insert(id) {
				continue;
			}
			let Some(group) = value.defining_constraints() else {
				continue;
			};
			let ptr = Arc::as_ptr(group.constraints.as_ref().unwrap());
			if !groups.insert(ptr) {
				continue;
			}
			let outputs: FxHashSet<_> = group.outputs().into_iter().collect();
			let constraints: Vec<_> = group.constraints().collect();
			todo.extend(outputs.iter().cloned());
			for c in &constraints {
				todo.extend(c.arguments.iter().chain(&c.annotations).cloned());
			}
			owners.push(DelayedOwner {
				group: Some(group),
				constraints,
				indices: Vec::new(),
				outputs,
			});
		}
		owners.retain(|owner| owner.constraints.iter().any(|c| c.is_delayed));
		owners
	}

	pub(crate) fn begin_delayed_capture(&mut self) {
		assert!(self.pending.is_empty());
		self.push_pending();
	}

	pub(crate) fn finish_delayed_capture(&mut self) -> PendingNanoZinc {
		assert_eq!(self.pending.len(), 1);
		self.pending.pop().unwrap()
	}

	pub(crate) fn discard_delayed_capture(&mut self) {
		self.pending.clear();
	}

	pub(crate) fn has_pending(&self) -> bool {
		!self.pending.is_empty()
	}

	pub(crate) fn commit_delayed_owner(
		&mut self,
		owner: DelayedOwner,
		replacements: Vec<Vec<Constraint>>,
		outputs: FxHashSet<Value>,
	) {
		if let Some(group) = owner.group {
			group.replace(
				&outputs,
				&replacements.into_iter().flatten().collect::<Vec<_>>(),
			);
		} else {
			// New variable declarations were appended during evaluation; old item
			// indices remain valid when constraint replacements run in reverse.
			for (index, constraints) in owner.indices.into_iter().zip(replacements).rev() {
				let _ = self
					.items
					.splice(index..=index, constraints.into_iter().map(Item::Constraint))
					.collect::<Vec<_>>();
			}
		}
	}

	/// Get the solve item
	pub fn solve(&self) -> &Solve {
		&self.solve
	}

	/// Set the solve item, including its objective variable in solver solutions.
	pub fn set_solve(&mut self, solve: Solve) {
		match &solve {
			Solve::Minimize { objective, .. } | Solve::Maximize { objective, .. } => {
				objective.mark_in_solution();
			}
			Solve::Satisfy { .. } => {}
		}
		self.solve = solve;
	}

	/// Print the NanoZinc model as a string
	pub fn print(&mut self, program: &shackle_ir::Program) -> String {
		let mut s = String::new();
		let mut constraints = String::new();
		let mut seen_groups = FxHashMap::default();
		let mut held_groups = Vec::new();
		for item in self.items() {
			match item {
				Item::Variable(var) => {
					let Some(value) = var.upgrade() else {
						continue;
					};

					let defining_constraints = match value.deref() {
						DataView::BoolVar(v) => {
							write!(
								&mut s,
								"var {}: _X_INTRODUCED_{}{};",
								v.domain()
									.map(|b| format!("{:?}", b))
									.unwrap_or_else(|| "bool".to_owned()),
								v.ident(),
								if v.in_solution() {
									" :: output_var"
								} else {
									""
								}
							)
							.unwrap();
							v.defining_constraints().clone()
						}
						DataView::IntVar(v) => {
							write!(
								&mut s,
								"var {}: _X_INTRODUCED_{}{};",
								v.domain()
									.map(|d| format!("{}", d.as_int_set()))
									.unwrap_or_else(|| "int".to_owned()),
								v.ident(),
								if v.in_solution() {
									" :: output_var"
								} else {
									""
								}
							)
							.unwrap();
							v.defining_constraints().clone()
						}
						DataView::FloatVar(v) => {
							write!(
								&mut s,
								"var {}: _X_INTRODUCED_{}{};",
								v.domain()
									.map(|d| format!("{}", d.as_float_set()))
									.unwrap_or_else(|| "float".to_owned()),
								v.ident(),
								if v.in_solution() {
									" :: output_var"
								} else {
									""
								}
							)
							.unwrap();
							v.defining_constraints().clone()
						}
						DataView::IntSetVar(v) => {
							write!(
								&mut s,
								"var set of {}: _X_INTRODUCED_{}{};",
								v.domain()
									.map(|d| format!("{}", d.as_int_set()))
									.unwrap_or_else(|| "int".to_owned()),
								v.ident(),
								if v.in_solution() {
									" :: output_var"
								} else {
									""
								}
							)
							.unwrap();
							v.defining_constraints().clone()
						}
						_ => unreachable!(),
					};

					let Some(group) = defining_constraints.constraints.as_ref() else {
						writeln!(&mut s).unwrap();
						continue;
					};
					let group_ptr = Arc::as_ptr(group);
					let (group_id, is_new) = match seen_groups.get(&group_ptr) {
						Some(&id) => (id, false),
						None => {
							let id = seen_groups.len() + 1;
							let _ = seen_groups.insert(group_ptr, id);
							(id, true)
						}
					};
					writeln!(&mut s, " % defined by group {group_id}").unwrap();
					if !is_new {
						continue;
					}
					if !constraints.is_empty() {
						writeln!(&mut constraints).unwrap();
					}
					writeln!(&mut constraints, "% defining group {group_id}").unwrap();
					for constraint in defining_constraints.constraints() {
						writeln!(
							&mut constraints,
							"constraint {}({}){};",
							program.strings[program.functions[constraint.function].name],
							self.print_arguments(
								program,
								&constraint.arguments,
								&program.functions[constraint.function].boolean_parameters
							),
							constraint
								.annotations
								.iter()
								.map(|ann| format!(
									" :: {}",
									self.print_value(program, ann.clone())
								))
								.collect::<Vec<_>>()
								.join("")
						)
						.unwrap();
					}
					held_groups.push(defining_constraints);
				}
				Item::Constraint(constraint) => {
					if !constraints.is_empty() {
						writeln!(&mut constraints).unwrap();
					}
					writeln!(
						&mut constraints,
						"constraint {}({}){};",
						program.strings[program.functions[constraint.function].name],
						self.print_arguments(
							program,
							&constraint.arguments,
							&program.functions[constraint.function].boolean_parameters
						),
						constraint
							.annotations
							.iter()
							.map(|ann| format!(" :: {}", self.print_value(program, ann.clone())))
							.collect::<String>()
					)
					.unwrap();
				}
			}
		}
		if !constraints.is_empty() {
			writeln!(&mut s).unwrap();
			s.push_str(&constraints);
		}

		if !s.is_empty() {
			writeln!(&mut s).unwrap();
		}
		writeln!(
			&mut s,
			"solve{} {};",
			self.solve
				.annotations()
				.iter()
				.map(|ann| format!(" :: {}", self.print_value(program, ann.clone())))
				.collect::<Vec<_>>()
				.join(""),
			match &self.solve {
				Solve::Maximize { objective, .. } =>
					format!("maximize {}", self.print_value(program, objective.clone())),
				Solve::Minimize { objective, .. } =>
					format!("minimize {}", self.print_value(program, objective.clone())),
				Solve::Satisfy { .. } => "satisfy".to_owned(),
			}
		)
		.unwrap();

		s
	}

	fn print_arguments(
		&self,
		program: &shackle_ir::Program,
		arguments: &[Value],
		booleans: &[bool],
	) -> String {
		assert_eq!(
			arguments.len(),
			booleans.len(),
			"IR parameter metadata must match call arity"
		);
		arguments
			.iter()
			.zip(booleans)
			.map(|(arg, boolean)| self.print_typed_value(program, arg.clone(), *boolean))
			.collect::<Vec<_>>()
			.join(", ")
	}

	fn print_value(&self, program: &shackle_ir::Program, value: Value) -> String {
		self.print_typed_value(program, value, false)
	}

	fn print_typed_value(
		&self,
		program: &shackle_ir::Program,
		value: Value,
		boolean: bool,
	) -> String {
		match value.deref() {
			DataView::BoolVar(v) => format!("_X_INTRODUCED_{}", v.ident()),
			DataView::IntVar(v) => format!("_X_INTRODUCED_{}", v.ident()),
			DataView::FloatVar(v) => format!("_X_INTRODUCED_{}", v.ident()),
			DataView::IntSetVar(v) => format!("_X_INTRODUCED_{}", v.ident()),
			DataView::Annotation(a) => format!(
				"{}{}",
				program.strings[program.annotations[a.annotation].name],
				if a.arguments.is_empty() {
					"".to_owned()
				} else {
					format!(
						"({})",
						self.print_arguments(
							program,
							a.arguments,
							&program.annotations[a.annotation].boolean_parameters
						)
					)
				}
			),
			DataView::Int(int_val) if boolean => {
				assert!(
					int_val == 0.into() || int_val == 1.into(),
					"invalid Boolean argument"
				);
				(int_val == 1.into()).to_string()
			}
			DataView::Int(int_val) => format!("{}", int_val),
			DataView::Float(float_val) => format!("{}", float_val),
			DataView::Seq(seq_view) => format!(
				"[{}]",
				seq_view
					.iter()
					.map(|v| self.print_typed_value(program, v.clone(), boolean))
					.collect::<Vec<_>>()
					.join(", ")
			),
			DataView::Set(set) => format!(
				"{{{}}}",
				set.values()
					.map(|v| self.print_typed_value(program, v.clone(), boolean))
					.collect::<Vec<_>>()
					.join(", ")
			),
			DataView::Str(s) => format!("{:?}", s),
			DataView::IntSet(int_set_view) => format!("{}", int_set_view),
			DataView::FloatSet(float_set_view) => format!("{}", float_set_view),
		}
	}
}

/// A NanoZinc item, which can be either a variable or a constraint.
#[derive(Debug, Clone, PartialEq)]
pub enum Item {
	/// A variable
	Variable(WeakValue),
	/// A top-level constraint
	Constraint(Constraint),
}

/// A constraint
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Constraint<T = Value> {
	/// The function
	pub function: shackle_ir::FunctionId,
	/// The arguments
	pub arguments: Vec<T>,
	/// Annotations on this constraint
	pub annotations: Vec<Value>,
	/// Whether this constraint requires further evaluation
	pub is_delayed: bool,
}

/// A constraint which defines a variable (or variables)
#[derive(Debug, Clone, PartialEq)]
struct DefiningConstraint {
	function: shackle_ir::FunctionId,
	arguments: Vec<DefiningConstraintArgument>,
	annotations: Vec<DefiningConstraintArgument>,
	is_delayed: bool,
}

impl DefiningConstraint {
	fn new(c: &Constraint, outputs: &FxHashSet<Value>) -> Self {
		Self {
			function: c.function,
			arguments: c
				.arguments
				.iter()
				.map(|v| DefiningConstraintArgument::new(v, outputs))
				.collect(),
			annotations: c
				.annotations
				.iter()
				.map(|v| DefiningConstraintArgument::new(v, outputs))
				.collect(),
			is_delayed: c.is_delayed,
		}
	}
}

/// The constraints shared by a set of defined variables.
pub(crate) struct DefinitionGroup {
	state: Mutex<DefinitionState>,
}

#[derive(Clone, Default)]
struct DefinitionState {
	constraints: Vec<DefiningConstraint>,
	// Membership survives removal of the last argument mentioning an output.
	outputs: Vec<WeakValue>,
}

impl std::fmt::Debug for DefinitionGroup {
	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
		// Formatting values can lock variables: never do it under the group lock.
		let state = self.state.lock().unwrap().clone();
		f.debug_struct("DefinitionGroup")
			.field("constraints", &state.constraints)
			.field("outputs", &state.outputs)
			.finish()
	}
}

impl Drop for DefinitionGroup {
	fn drop(&mut self) {
		// No owners remain, so exclusive access needs no lock. Cleanup may lock
		// variables and release other groups; keep it outside any group lock.
		let outputs = self.state.get_mut().unwrap().outputs.clone();
		for output in outputs {
			output.cleanup_dead_definition(self);
		}
	}
}

/// Defining constraints for a variable (or variables).
#[derive(Clone, Debug, Default)]
pub struct DefiningConstraints {
	constraints: Option<Arc<DefinitionGroup>>,
	weak: Option<Weak<DefinitionGroup>>,
}

impl PartialEq for DefiningConstraints {
	fn eq(&self, other: &Self) -> bool {
		match (&self.constraints, &other.constraints) {
			(Some(a), Some(b)) => {
				if Arc::ptr_eq(a, b) {
					return true;
				}
				let a = a.state.lock().unwrap().constraints.clone();
				let b = b.state.lock().unwrap().constraints.clone();
				a == b
			}
			(None, None) => match (&self.weak, &other.weak) {
				(Some(a), Some(b)) => Weak::ptr_eq(a, b),
				(None, None) => true,
				_ => false,
			},
			_ => false,
		}
	}
}

impl DefiningConstraints {
	/// Materialise the constraints in this shared definition group.
	///
	/// Each constraint owns its arguments and annotations, including strong
	/// references to defined variables, and can outlive this handle. The handle
	/// retains the group while iterating, so dormant outputs can be revived.
	/// A default handle yields no constraints.
	///
	/// Release variable guards before iterating: materialising an argument may
	/// lock the same variable to upgrade a weak reference.
	pub fn constraints(&self) -> impl Iterator<Item = Constraint<Value>> + '_ {
		self.snapshot().into_iter().map(|constraint| Constraint {
			function: constraint.function,
			arguments: constraint
				.arguments
				.iter()
				.map(DefiningConstraintArgument::to_value)
				.collect(),
			annotations: constraint
				.annotations
				.iter()
				.map(DefiningConstraintArgument::to_value)
				.collect(),
			is_delayed: constraint.is_delayed,
		})
	}

	/// Whether both handles refer to the same allocated definition group.
	///
	/// Unlike structural equality, this distinguishes separately allocated groups
	/// with identical constraints. Returns false if either handle has no group.
	pub fn same_group(&self, other: &Self) -> bool {
		let identity = |handle: &Self| {
			handle
				.constraints
				.as_ref()
				.map(Arc::as_ptr)
				.or_else(|| handle.weak.as_ref().map(Weak::as_ptr))
		};
		matches!((identity(self), identity(other)), (Some(a), Some(b)) if std::ptr::eq(a, b))
	}

	pub(crate) fn downgrade(&mut self) -> Option<Self> {
		let strong = self.constraints.take()?;
		self.weak = Some(Arc::downgrade(&strong));
		Some(Self {
			constraints: Some(strong),
			weak: None,
		})
	}

	pub(crate) fn restore(&mut self) -> bool {
		if self.constraints.is_some() {
			return true;
		}
		if let Some(strong) = self.weak.as_ref().and_then(Weak::upgrade) {
			self.constraints = Some(strong);
			self.weak = None;
			true
		} else {
			false
		}
	}

	pub(crate) fn is_weak_for(&self, group: *const DefinitionGroup) -> bool {
		self.weak
			.as_ref()
			.is_some_and(|weak| std::ptr::eq(weak.as_ptr(), group))
	}

	fn new(outputs: &FxHashSet<Value>, constraints: &[Constraint]) -> Self {
		Self {
			constraints: Some(Arc::new(DefinitionGroup {
				state: Mutex::new(DefinitionState {
					constraints: constraints
						.iter()
						.map(|c| DefiningConstraint::new(c, outputs))
						.collect(),
					outputs: outputs.iter().map(Value::downgrade).collect(),
				}),
			})),
			weak: None,
		}
	}

	fn snapshot(&self) -> Vec<DefiningConstraint> {
		self.constraints
			.as_ref()
			.map(|group| group.state.lock().unwrap().constraints.clone())
			.unwrap_or_default()
	}

	fn outputs(&self) -> Vec<Value> {
		let outputs = self
			.constraints
			.as_ref()
			.map(|group| group.state.lock().unwrap().outputs.clone())
			.unwrap_or_default();
		outputs
			.iter()
			.map(|v| v.upgrade().expect("live group retains its outputs"))
			.collect()
	}

	fn replace(&self, outputs: &FxHashSet<Value>, constraints: &[Constraint]) {
		let next = DefinitionState {
			constraints: constraints
				.iter()
				.map(|c| DefiningConstraint::new(c, outputs))
				.collect(),
			outputs: outputs.iter().map(Value::downgrade).collect(),
		};
		let old = {
			let mut state = self.constraints.as_ref().unwrap().state.lock().unwrap();
			std::mem::replace(&mut *state, next)
		};
		for output in outputs {
			output.install_definitions(self);
		}
		drop(old);
	}
}

impl Value {
	fn install_definitions(&self, definitions: &DefiningConstraints) {
		// Move the old handle out before dropping it: destruction can relock us.
		let old = match self.deref() {
			DataView::BoolVar(mut v) => {
				std::mem::replace(v.defining_constraints_mut(), definitions.clone())
			}
			DataView::IntVar(mut v) => {
				std::mem::replace(v.defining_constraints_mut(), definitions.clone())
			}
			DataView::FloatVar(mut v) => {
				std::mem::replace(v.defining_constraints_mut(), definitions.clone())
			}
			DataView::IntSetVar(mut v) => {
				std::mem::replace(v.defining_constraints_mut(), definitions.clone())
			}
			_ => unreachable!("defined output must be a variable"),
		};
		drop(old);
	}

	/// Retain this variable's shared defining constraints, releasing its lock
	/// before returning. Returns none for non-variables or variables without a
	/// definition group (including definitions that are still pending).
	///
	/// The handle keeps the group alive even after this value is dropped. Its
	/// constraints can be traversed without holding a variable guard.
	pub fn defining_constraints(&self) -> Option<DefiningConstraints> {
		let definitions = match self.deref() {
			DataView::BoolVar(v) => v.defining_constraints().clone(),
			DataView::IntVar(v) => v.defining_constraints().clone(),
			DataView::FloatVar(v) => v.defining_constraints().clone(),
			DataView::IntSetVar(v) => v.defining_constraints().clone(),
			_ => return None,
		};
		definitions.constraints.is_some().then_some(definitions)
	}
}

/// A structured constraint value whose defined outputs are weak references.
#[derive(Debug, Clone, PartialEq)]
enum DefiningConstraintArgument {
	Input(Value),
	DefinedVariable(WeakValue),
	Seq(Vec<Self>),
	Annotation {
		annotation: shackle_ir::AnnotationId,
		arguments: Vec<Self>,
	},
}

impl DefiningConstraintArgument {
	fn new(value: &Value, outputs: &FxHashSet<Value>) -> Self {
		if outputs.iter().any(|output| output.same_identity(value)) {
			return Self::DefinedVariable(value.downgrade());
		}
		match value.deref() {
			DataView::Seq(seq) => Self::Seq(seq.iter().map(|v| Self::new(v, outputs)).collect()),
			DataView::Set(_) => panic!("discrete sets are not supported in NanoZinc"),
			DataView::Annotation(annotation) => Self::Annotation {
				annotation: annotation.annotation,
				arguments: annotation
					.arguments
					.iter()
					.map(|v| Self::new(v, outputs))
					.collect(),
			},
			_ => Self::Input(value.clone()),
		}
	}

	fn to_value(&self) -> Value {
		match self {
			Self::Input(value) => value.clone(),
			Self::DefinedVariable(value) => value
				.upgrade()
				.expect("live definition retains its outputs"),
			Self::Seq(values) => values.iter().map(Self::to_value).collect(),
			Self::Annotation {
				annotation,
				arguments,
			} => Value::new_annotation(*annotation, arguments.iter().map(Self::to_value)),
		}
	}
}

/// Solve item
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Solve {
	/// Maximization
	Maximize {
		/// Search annotations
		annotations: Vec<Value>,
		/// Objective
		objective: Value,
	},
	/// Minimization
	Minimize {
		/// Search annotations
		annotations: Vec<Value>,
		/// Objective
		objective: Value,
	},
	/// Satisfaction
	Satisfy {
		/// Search annotations
		annotations: Vec<Value>,
	},
}

impl Solve {
	/// Get the annotations
	pub fn annotations(&self) -> &[Value] {
		match self {
			Solve::Maximize { annotations, .. } => annotations,
			Solve::Minimize { annotations, .. } => annotations,
			Solve::Satisfy { annotations } => annotations,
		}
	}
}

impl Default for Solve {
	fn default() -> Self {
		Solve::Satisfy {
			annotations: Vec::new(),
		}
	}
}

#[derive(Debug, Clone, PartialEq, Default)]
pub(crate) struct PendingNanoZinc {
	pub(crate) variables_defined: FxHashSet<Value>,
	pub(crate) constraints: Vec<Constraint>,
}

/// A retained snapshot of one owner for one delayed-evaluation round.
pub(crate) struct DelayedOwner {
	pub(crate) group: Option<DefiningConstraints>,
	pub(crate) constraints: Vec<Constraint>,
	indices: Vec<usize>,
	pub(crate) outputs: FxHashSet<Value>,
}

impl PendingNanoZinc {
	pub(crate) fn install(self) -> Vec<Constraint> {
		if self.variables_defined.is_empty() {
			return self.constraints;
		}
		let group = DefiningConstraints::new(&self.variables_defined, &self.constraints);
		for output in &self.variables_defined {
			output.install_definitions(&group);
		}
		Vec::new()
	}
}

#[cfg(test)]
mod tests {
	use crate::IntVal;
	use expect_test::expect;

	use super::*;

	#[test]
	fn completion_updates_shared_definitions_once_and_keeps_occurrences() {
		let mut model = NanoZinc::default();
		let native = shackle_ir::FunctionId::new(1);
		let fallback = shackle_ir::FunctionId::new(2);
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		model.add_constraint(native, [a.clone(), b.clone()], [], true);
		model.add_constraint(fallback, [a.clone()], [], true);
		model.pop_pending();
		let group = a.defining_constraints().unwrap();
		model.add_constraint(native, [a.clone()], [], true);
		model.add_constraint(native, [a.clone()], [], true);
		model.add_constraint(native, [b.clone()], [], false);
		let mut visits = 0;
		assert_eq!(
			model.complete_delayed_constraints(|call| {
				visits += 1;
				// Both operations would deadlock if completion held these locks.
				let _ = a.defining_constraints();
				assert_eq!(group.constraints().count(), 2);
				call.function == native
			}),
			3
		);
		assert_eq!(visits, 4);
		assert!(group.same_group(&b.defining_constraints().unwrap()));
		let calls: Vec<_> = group.constraints().collect();
		assert!(!calls[0].is_delayed);
		assert!(calls[1].is_delayed);
		assert_eq!(model.delayed_constraints_snapshot().len(), 1);
		assert_eq!(
			model
				.items()
				.filter(|item| matches!(item, Item::Constraint(_)))
				.count(),
			3
		);
		assert_eq!(
			model.complete_delayed_constraints(|call| call.function == native),
			0
		);
	}

	#[test]
	fn completion_panic_does_not_partially_complete_the_model() {
		let mut model = NanoZinc::default();
		for _ in 0..2 {
			model.add_constraint(shackle_ir::FunctionId::new(1), [], [], true);
		}
		let mut calls = 0;
		let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
			model.complete_delayed_constraints(|_| {
				calls += 1;
				assert!(calls < 2);
				true
			})
		}));
		assert!(result.is_err());
		assert_eq!(model.delayed_constraints_snapshot().len(), 2);
	}

	#[test]
	fn delayed_discovery_terminates_on_cyclic_input_groups() {
		let mut model = NanoZinc::default();
		let function = shackle_ir::FunctionId::new(1);
		model.push_pending();
		let a = model.add_var_bool(true);
		model.push_pending();
		let b = model.add_var_bool(true);
		model.add_constraint(function, [a.clone(), b.clone()], [], true);
		model.pop_pending();
		model.add_constraint(function, [a.clone(), b.clone()], [], true);
		model.pop_pending();
		assert_eq!(model.delayed_constraints_snapshot().len(), 2);
		// Arbitrary cycles still need explicit breaking; discovery is not a GC.
		a.defining_constraints()
			.unwrap()
			.replace(&[a.clone()].into_iter().collect(), &[]);
		b.defining_constraints()
			.unwrap()
			.replace(&[b.clone()].into_iter().collect(), &[]);
	}

	#[test]
	fn replacement_membership_retains_all_kinds_and_cleans_removed_outputs() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let domain: Value = [IntVal::Int(1)..=IntVal::Int(3)].into_iter().collect();
		let domain_weak = domain.downgrade();
		let vars = vec![
			model.add_var_bool(true),
			model.add_var_int(domain.clone(), true),
			model.add_var_float(crate::value::FLOAT_SET_INF.clone(), true),
			model.add_var_set_of_int(domain.clone(), true),
		];
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			vars.iter().cloned(),
			[],
			true,
		);
		model.pop_pending();
		let weak: Vec<_> = vars.iter().map(Value::downgrade).collect();
		let group = vars[0].defining_constraints().unwrap();
		let outputs = vars.into_iter().collect();
		group.replace(&outputs, &[]);
		drop((domain, outputs));
		assert!(weak.iter().all(|v| v.is_alive()));
		assert_eq!(group.constraints().count(), 0);
		drop(group);
		assert!(weak.iter().all(|v| !v.is_alive()));
		assert!(!domain_weak.is_alive());
	}

	#[test]
	fn group_replacement_coexists_with_concurrent_revival() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[a.clone(), b.clone()],
			[],
			true,
		);
		model.pop_pending();
		let group = a.defining_constraints().unwrap();
		let weak = b.downgrade();
		drop(b);
		std::thread::scope(|scope| {
			let _ = scope.spawn(|| {
				for _ in 0..1000 {
					drop(weak.upgrade().unwrap());
				}
			});
			for _ in 0..100 {
				let outputs = group.outputs().into_iter().collect();
				group.replace(&outputs, &[]);
			}
		});
		drop((a, group));
		assert!(!weak.is_alive());
	}

	#[test]
	fn definition_handles_preserve_group_identity() {
		let mut model = NanoZinc::default();
		let undefined = model.add_var_bool(false);
		assert!(undefined.defining_constraints().is_none());
		assert!(Value::from(1).defining_constraints().is_none());
		let empty = DefiningConstraints::default();
		assert_eq!(empty.constraints().count(), 0);
		assert!(!empty.same_group(&empty));

		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		assert!(a.defining_constraints().is_none());
		model.pop_pending();
		let group = a.defining_constraints().unwrap();
		assert!(group.same_group(&b.defining_constraints().unwrap()));
		assert!(group.same_group(&group.clone()));
		assert!(!group.same_group(&empty));

		model.push_pending();
		let c = model.add_var_bool(true);
		model.pop_pending();
		let other = c.defining_constraints().unwrap();
		assert_eq!(group, other, "empty groups have identical contents");
		assert!(!group.same_group(&other));
	}

	#[test]
	fn definition_handles_retain_all_variable_types_and_release_their_group() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let values = [
			model.add_var_bool(true),
			model.add_var_int(crate::value::INT_SET_INF.clone(), true),
			model.add_var_float(crate::value::FLOAT_SET_INF.clone(), true),
			model.add_var_set_of_int(crate::value::INT_SET_INF.clone(), true),
		];
		let weak: Vec<_> = values.iter().map(Value::downgrade).collect();
		let function = shackle_ir::FunctionId::new(1);
		model.add_constraint(function, values.iter().cloned(), [], false);
		model.pop_pending();
		assert!(model.items().all(|item| matches!(item, Item::Variable(_))));
		let handles: Vec<_> = values
			.iter()
			.map(|value| value.defining_constraints().unwrap())
			.collect();
		assert!(handles.iter().all(|group| group.same_group(&handles[0])));
		drop((values, model));
		let constraints: Vec<_> = handles[0].constraints().collect();
		assert_eq!(constraints.len(), 1);
		assert_eq!(constraints[0].function, function);
		for (argument, weak) in constraints[0].arguments.iter().zip(&weak) {
			assert!(argument.same_identity(&weak.upgrade().unwrap()));
		}
		drop(constraints);
		assert!(weak.iter().all(WeakValue::is_alive));
		drop(handles);
		assert!(weak.iter().all(|value| !value.is_alive()));
	}

	#[test]
	fn materialised_definitions_own_nested_arguments_and_annotations() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		let weak_a = a.downgrade();
		let weak_b = b.downgrade();
		let annotation_id = shackle_ir::AnnotationId::new(1);
		let nested: Value = [Value::from_iter([b.clone()])].into_iter().collect();
		let annotation = Value::new_annotation(annotation_id, [a.clone(), b.clone()]);
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[nested],
			[annotation],
			false,
		);
		model.pop_pending();
		let definitions = a.defining_constraints().unwrap();
		drop((a, b, model));
		let constraints: Vec<_> = definitions.constraints().collect();
		drop(definitions);
		let outer = constraints[0].arguments[0].as_seq();
		let inner = outer.iter().next().unwrap().as_seq();
		let nested_b = inner.iter().next().unwrap();
		assert!(nested_b.same_identity(&weak_b.upgrade().unwrap()));
		let DataView::Annotation(annotation) = constraints[0].annotations[0].deref() else {
			panic!("expected annotation");
		};
		assert_eq!(annotation.annotation, annotation_id);
		assert!(annotation.arguments[0].same_identity(&weak_a.upgrade().unwrap()));
		assert!(annotation.arguments[1].same_identity(nested_b));
		drop(constraints);
		assert!(!weak_a.is_alive());
		assert!(!weak_b.is_alive());
	}

	#[test]
	fn defining_constraint_sequences_are_one_based_and_one_dimensional() {
		let sequence: Value = (1..=4).map(Value::from).collect();
		let sequence = sequence.with_dim([(0, 1), (3, 4)]);
		let argument = DefiningConstraintArgument::new(&sequence, &FxHashSet::default());
		let reconstructed = argument.to_value();
		let DataView::Seq(seq) = reconstructed.deref() else {
			panic!("expected a sequence");
		};
		assert_eq!(seq.dims(), 1);
		assert_eq!(seq.dim(1), (1, 4));
		assert_eq!(
			seq.iter().cloned().collect::<Vec<_>>(),
			vec![1.into(), 2.into(), 3.into(), 4.into()]
		);
	}

	#[test]
	#[should_panic(expected = "discrete sets are not supported in NanoZinc")]
	fn defining_constraints_reject_discrete_sets() {
		let set = Value::new_discrete_set([Value::from("element")]);
		let _ = DefiningConstraintArgument::new(&set, &FxHashSet::default());
	}

	#[test]
	fn domain_roots_are_model_owned_and_idempotent() {
		let mut model = NanoZinc::default();
		let variable = model.add_var_bool(false);
		let weak = variable.downgrade();
		model.retain_domain(&variable);
		model.retain_domain(&variable);
		drop(variable);
		let value = weak.upgrade().expect("domain root retains the variable");
		assert!(model.release_domain(&value));
		assert!(!model.release_domain(&value));
		drop(value);
		assert!(weak.upgrade().is_none());
	}

	#[test]
	fn shared_definition_revives_outputs_and_releases_contents() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let domain = Value::from("domain");
		let weak_domain = domain.downgrade();
		let values = [
			model.add_var_bool(true),
			model.add_var_int(domain.clone(), true),
			model.add_var_float(domain.clone(), true),
			model.add_var_set_of_int(domain.clone(), true),
		];
		let weak: Vec<_> = values.iter().map(Value::downgrade).collect();
		let input = Value::from("input");
		let weak_input = input.downgrade();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			values.iter().cloned().chain([input.clone()]),
			[],
			false,
		);
		model.pop_pending();
		drop(input);
		drop(domain);
		let [survivor, a, b, c] = values;
		drop((a, b, c));
		for value in &weak[1..] {
			assert!(value.is_alive());
			let revived = value.upgrade().expect("live group retains its output");
			assert!(matches!(
				revived.deref(),
				DataView::IntVar(_) | DataView::FloatVar(_) | DataView::IntSetVar(_)
			));
		}
		assert!(weak_domain.is_alive());
		assert!(weak_input.is_alive());
		drop(survivor);
		assert!(weak.iter().all(|value| !value.is_alive()));
		assert!(!weak_input.is_alive());
		assert!(
			!weak_domain.is_alive(),
			"dead outputs release their domains despite model weak references"
		);
	}

	#[test]
	fn nested_outputs_and_annotations_do_not_form_cycles() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		let weak_a = a.downgrade();
		let weak_b = b.downgrade();
		let inner: Value = [b.clone()].into_iter().collect();
		let outer: Value = [inner].into_iter().collect();
		let annotation =
			Value::new_annotation(shackle_ir::AnnotationId::new(1), [a.clone(), b.clone()]);
		model.add_constraint(shackle_ir::FunctionId::new(1), [outer], [annotation], false);
		model.pop_pending();
		drop(b);
		assert!(weak_b.upgrade().is_some());
		drop(a);
		assert!(!weak_a.is_alive());
		assert!(!weak_b.is_alive());
	}

	#[test]
	#[ignore = "definition groups with cyclic input dependencies are not yet collected"]
	fn cyclic_definition_groups_are_released() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let outer = model.add_var_bool(true);
		model.push_pending();
		let inner = model.add_var_bool(true);
		let weak_outer = outer.downgrade();
		let weak_inner = inner.downgrade();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[outer.clone(), inner.clone()],
			[],
			false,
		);
		model.pop_pending();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[outer.clone(), inner.clone()],
			[],
			false,
		);
		model.pop_pending();
		drop((outer, inner, model));
		assert!(!weak_outer.is_alive());
		assert!(!weak_inner.is_alive());
	}

	#[test]
	fn model_drop_releases_domain_roots_but_not_external_handles() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		let weak_a = a.downgrade();
		let weak_b = b.downgrade();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[a.clone(), b.clone()],
			[],
			false,
		);
		model.pop_pending();
		model.retain_domain(&a);
		drop(a);
		drop(model);
		assert!(weak_a.is_alive(), "external sibling retains the group");
		drop(b);
		assert!(!weak_a.is_alive());
		assert!(!weak_b.is_alive());
	}

	#[test]
	fn domain_root_keeps_shared_definition_and_can_be_removed() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		let weak_a = a.downgrade();
		let weak_b = b.downgrade();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[a.clone(), b.clone()],
			[],
			false,
		);
		model.pop_pending();
		model.retain_domain(&a);
		drop((a, b));
		assert!(weak_b.is_alive());
		let rooted = weak_a.upgrade().unwrap();
		assert!(model.release_domain(&rooted));
		drop(rooted);
		assert!(!weak_a.is_alive());
		assert!(!weak_b.is_alive());
	}

	#[test]
	fn dropping_a_clone_under_variable_guard_does_not_deadlock() {
		let mut model = NanoZinc::default();
		let variable = model.add_var_bool(false);
		let clone = variable.clone();
		let guard = variable.as_bool_var();
		drop(clone);
		drop(guard);
	}

	#[test]
	fn concurrent_last_release_and_revival() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		let weak = b.downgrade();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[a.clone(), b.clone()],
			[],
			false,
		);
		model.pop_pending();
		std::thread::scope(|scope| {
			for _ in 0..4 {
				let weak = weak.clone();
				let _ = scope.spawn(move || {
					for _ in 0..5_000 {
						drop(weak.upgrade().expect("live group retains output"));
					}
				});
			}
			drop(b);
		});
		drop(a);
		assert!(!weak.is_alive());
	}

	#[test]
	fn concurrent_group_destruction_and_weak_upgrades() {
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		let weak = b.downgrade();
		model.add_constraint(
			shackle_ir::FunctionId::new(1),
			[a.clone(), b.clone()],
			[],
			false,
		);
		model.pop_pending();
		drop(b);
		std::thread::scope(|scope| {
			for _ in 0..4 {
				let weak = weak.clone();
				let _ = scope.spawn(move || {
					for _ in 0..5_000 {
						drop(weak.upgrade());
					}
				});
			}
			drop(a);
		});
		assert!(!weak.is_alive());
	}

	#[test]
	fn printing_declares_dormant_outputs_and_emits_group_once() {
		let function_id = shackle_ir::FunctionId::new(1);
		let mut program = shackle_ir::Program {
			global_slot_count: 0,
			inputs: Vec::new(),
			outputs: Vec::new(),
			functions: Default::default(),
			annotations: Default::default(),
			main_entry_point: function_id,
			output_entry_point: function_id,
			strings: Default::default(),
		};
		let name = program.strings.insert("f".to_owned());
		let _ = program.functions.insert(shackle_ir::Function {
			boolean_parameters: vec![],
			name,
			slot_count: 0,
			promise_total: false,
			body: Default::default(),
			origins: Default::default(),
		});
		let mut model = NanoZinc::default();
		model.push_pending();
		let a = model.add_var_bool(true);
		let b = model.add_var_bool(true);
		model.add_constraint(function_id, [a.clone(), b.clone()], [], false);
		model.pop_pending();
		model.push_pending();
		let c = model.add_var_bool(true);
		program.functions[function_id].boolean_parameters = vec![true, true];
		let mut unary = program.functions[function_id].clone();
		unary.boolean_parameters = vec![true];
		let unary_id = program.functions.insert(unary);
		model.add_constraint(unary_id, [c.clone()], [], false);
		model.pop_pending();
		drop(b);
		let expected = expect![[r#"
    var bool: _X_INTRODUCED_0; % defined by group 1
    var bool: _X_INTRODUCED_1; % defined by group 1
    var bool: _X_INTRODUCED_2; % defined by group 2

    % defining group 1
    constraint f(_X_INTRODUCED_0, _X_INTRODUCED_1);

    % defining group 2
    constraint f(_X_INTRODUCED_2);

    solve satisfy;
"#]];
		let actual = model.print(&program);
		expected.assert_eq(&actual);
		drop(a);
		drop(c);
	}
}
