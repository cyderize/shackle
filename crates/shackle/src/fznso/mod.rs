//! Native, solver-independent NanoZinc execution through FZnSO.
mod dispatch;
mod model;
mod output;
mod prepare;
mod statistics;

use std::sync::{
	Arc,
	atomic::{AtomicBool, Ordering},
	mpsc,
};

use ::fznso::{Library, Model as _, OwnedValue, Solution, Solver as _};
use shackle_runtime::{Interpreter, Value as RuntimeValue};

use crate::{Message, Program, Result, Status};
use model::{Adapter, SolutionVariable};

fn error(message: impl Into<String>) -> crate::Error {
	crate::Error::Solver {
		message: message.into(),
	}
}

fn runtime_error(err: shackle_runtime::RuntimeError) -> crate::Error {
	let mut message = err.to_string();
	for location in err.stack_trace {
		message.push_str(&format!("\n  at {location}"));
	}
	error(message)
}

/// Owned capability information; no references into a dynamically loaded library.
#[derive(Default)]
struct Capabilities {
	decisions: Vec<::fznso::Type>,
	constraints: Vec<(String, Vec<::fznso::Type>)>,
	objectives: Vec<(String, ::fznso::Type)>,
	options: Vec<String>,
	statistics: Vec<statistics::Statistic>,
}

impl Capabilities {
	fn read(library: &Library) -> Result<Self> {
		let mut caps = Self::default();
		// SAFETY: Solver::from_fznso_library requires a valid ABI implementation.
		// Each descriptor and its strings/arrays borrow from the live library;
		// copy them here, without constructing slices from possibly null empty lists.
		unsafe {
			let list = library.decision_types();
			for i in 0..list.len {
				caps.decisions.push(*list.types.add(i));
			}
			let list = library.constraint_types();
			for i in 0..list.len {
				let c = &*list.constraints.add(i);
				let name = c
					.ident
					.as_str()
					.ok_or_else(|| error("invalid UTF-8 in FZnSO capability identifier"))?
					.to_owned();
				let args = (0..c.arg_len).map(|j| *c.arg_types.add(j)).collect();
				caps.constraints.push((name, args));
			}
			let list = library.objective_list();
			for i in 0..list.len {
				let o = &*list.objectives.add(i);
				caps.objectives.push((
					o.ident
						.as_str()
						.ok_or_else(|| error("invalid UTF-8 in FZnSO capability identifier"))?
						.to_owned(),
					o.arg_type,
				));
			}
			let list = library.option_list();
			for i in 0..list.len {
				caps.options.push(
					(*list.options.add(i))
						.ident
						.as_str()
						.ok_or_else(|| error("invalid UTF-8 in FZnSO capability identifier"))?
						.to_owned(),
				);
			}
			let list = library.statistic_list();
			for i in 0..list.len {
				let stat = &*list.stats.add(i);
				caps.statistics.push(statistics::Statistic {
					name: stat
						.ident
						.as_str()
						.ok_or_else(|| error("invalid UTF-8 in FZnSO statistic identifier"))?
						.to_owned(),
					ty: stat.ty,
					solution: stat.solution,
					solver: stat.solver,
				});
			}
		}
		Ok(caps)
	}
}

enum Event {
	Solution(Vec<OwnedValue>),
	Message(String, OwnedValue),
	Statistics(std::result::Result<statistics::Statistics, String>),
	Done(::fznso::Status),
}

struct CancelOnDrop(Arc<AtomicBool>);

impl Drop for CancelOnDrop {
	fn drop(&mut self) {
		self.0.store(true, Ordering::Relaxed);
	}
}

impl Program {
	pub(crate) fn run_fznso<F: Fn(&Message) -> Result<()>>(&self, callback: F) -> Result<Status> {
		let library = self.slv.library.as_ref().ok_or_else(|| {
			error(
				"NanoZinc solving requires an FZnSO library; use Solver::from_fznso_library or --fznso-library",
			)
		})?;
		if !self.minizinc_args.is_empty() {
			return Err(error(
				"MiniZinc command arguments are not supported by the FZnSO backend",
			));
		}
		let caps = Capabilities::read(library)?;
		let ir = shackle_ir::Program::lower_from_mir(&self.db);
		for (_, function) in ir.functions.iter() {
			for (_, instruction) in function.body.iter() {
				let expression = match instruction {
					shackle_ir::Instruction::Assign { expression, .. }
					| shackle_ir::Instruction::Constraint { expression }
					| shackle_ir::Instruction::Return { expression } => expression,
					_ => continue,
				};
				if matches!(
					expression,
					shackle_ir::Expression::Builtin(
						shackle_ir::Builtin::OutputToSection { .. }
							| shackle_ir::Builtin::OutputToJsonSection { .. }
					)
				) {
					return Err(error(
						"output sections are not supported by NanoZinc solving; use named output variables",
					));
				}
			}
		}
		let mut interpreter = Interpreter::new(&ir);
		if self.nanozinc_propagation {
			interpreter.enable_propagation();
		}
		self.bind_runtime_inputs(&ir, &mut interpreter)
			.map_err(|e| match e {
				crate::WriteError::Data(err) => err,
				other => error(other.to_string()),
			})?;
		if let Err(err) = interpreter.eval(ir.main_entry_point, &[]) {
			if matches!(err.kind, shackle_runtime::RuntimeErrorKind::ConstraintFalse) {
				return Ok(Status::Infeasible);
			}
			return Err(runtime_error(err));
		}
		let Some(adapter) = prepare::prepare(&mut interpreter, &ir, &caps)? else {
			return Ok(Status::Infeasible);
		};
		interpreter.disable_propagation();
		let optimising = !adapter.model.objective_ident().is_empty();
		let mut options = Vec::new();
		if self.free_search || adapter.model.objective_annotation_len() > 0 {
			options.push(("fixed_search", OwnedValue::Bool(!self.free_search)));
		}
		if self.all_solutions {
			options.push(("all_solutions", OwnedValue::Bool(true)));
		}
		if let Some(limit) = self.time_limit {
			let millis = i64::try_from(limit.as_millis().max(1))
				.map_err(|_| error("time limit is too large"))?;
			options.push(("time_limit", OwnedValue::Int(millis)));
		}
		// Report improving incumbents when the solver offers them. Otherwise its
		// final incumbent still follows the same solution path.
		if optimising && caps.options.iter().any(|name| name == "intermediate") {
			options.push(("intermediate", OwnedValue::Bool(true)));
		}
		for (name, _) in &options {
			if !caps.options.iter().any(|supported| supported == name) {
				return Err(error(format!(
					"FZnSO solver does not support option `{name}`"
				)));
			}
		}
		let Adapter {
			model,
			solution_variables,
			..
		} = adapter;
		let solution_indices: Vec<_> = solution_variables.iter().map(|v| v.decision.0).collect();
		let stop = Arc::new(AtomicBool::new(false));
		let (sender, receiver) = mpsc::sync_channel(1);
		let library = Arc::clone(library);
		let enable_stats = self.enable_stats;
		let statistics = caps.statistics;
		std::thread::scope(|scope| -> Result<Status> {
			// These locals also cancel and release backpressure if the user's
			// callback unwinds, before the scope automatically joins its worker.
			let _cancel = CancelOnDrop(Arc::clone(&stop));
			let receiver = receiver;
			let worker_stop = Arc::clone(&stop);
			let worker = scope.spawn(move || {
				let mut solver = library.create_solver();
				for (name, value) in options {
					if let Err(e) = solver.option_set(name, (&value).into()) {
						let _ = sender.send(Event::Done(::fznso::Status::Error(e)));
						return;
					}
				}
				let mut solution = |solution: &::fznso::DynSolution<'_>| {
					if enable_stats {
						let stats = statistics::collect(
							&statistics,
							statistics::Source::Solution,
							|name| solution.statistic(name),
						);
						let failed = stats.is_err();
						if sender.send(Event::Statistics(stats)).is_err() || failed {
							worker_stop.store(true, Ordering::Relaxed);
							return;
						}
					}
					let values = solution_indices
						.iter()
						.map(|&i| OwnedValue::from(solution.value(i)))
						.collect();
					if sender.send(Event::Solution(values)).is_err() {
						worker_stop.store(true, Ordering::Relaxed);
					}
				};
				let mut message = |scope: &str, value: ::fznso::Value<'_>| {
					if sender
						.send(Event::Message(scope.to_owned(), OwnedValue::from(value)))
						.is_err()
					{
						worker_stop.store(true, Ordering::Relaxed);
					}
				};
				let should_stop = || worker_stop.load(Ordering::Relaxed);
				let status = solver.run(
					&model,
					&mut solution,
					Some(&mut message),
					Some(&should_stop),
				);
				if enable_stats && !matches!(status, ::fznso::Status::Error(_)) {
					let stats =
						statistics::collect(&statistics, statistics::Source::Solver, |name| {
							solver.statistic(name)
						});
					let _ = sender.send(Event::Statistics(stats));
				}
				let _ = sender.send(Event::Done(status));
			});
			let result = (|| {
				let mut solutions = 0;
				while let Ok(event) = receiver.recv() {
					match event {
						Event::Solution(values) => {
							apply_assignments(&solution_variables, &values)?;
							evaluate_output(&mut interpreter)?;
							let mut assignments = rustc_hash::FxHashMap::default();
							for (name, ty) in &self.output_types {
								let value = interpreter
									.get_output(name)
									.map_err(|e| error(format!("output `{name}`: {e}")))?;
								assignments.insert(name.as_ref(), output::convert(&value, ty)?);
							}
							callback(&Message::Solution {
								assignments,
								sections: Vec::new(),
							})?;
							solutions += 1;
						}
						Event::Message(scope, value) => {
							let text = match value {
								OwnedValue::String(text) => text,
								other => format!("{other:?}"),
							};
							let message = format!("{scope}: {text}");
							if scope == "warn" || scope.starts_with("warn.") {
								callback(&Message::Warning(message))?;
							} else {
								callback(&Message::Trace(&message))?;
							}
						}
						Event::Statistics(stats) => {
							let stats = stats.map_err(error)?;
							if !stats.is_empty() {
								callback(&Message::Statistic(
									stats
										.iter()
										.map(|(name, value)| (name.as_str(), value.clone()))
										.collect(),
								))?;
							}
						}
						Event::Done(status) => {
							return completion_status(status, solutions, optimising);
						}
					}
				}
				Err(error("FZnSO solver worker exited without a result"))
			})();
			stop.store(true, Ordering::Relaxed);
			// Wake a sender blocked by backpressure before joining the worker.
			drop(receiver);
			if worker.join().is_err() && result.is_ok() {
				return Err(error("FZnSO solver worker panicked"));
			}
			result
		})
	}
}

fn clear_assignment(value: &RuntimeValue) {
	match value.deref() {
		shackle_runtime::DataView::BoolVar(mut v) => v.clear_solution_value(),
		shackle_runtime::DataView::IntVar(mut v) => v.clear_solution_value(),
		shackle_runtime::DataView::FloatVar(mut v) => v.clear_solution_value(),
		shackle_runtime::DataView::IntSetVar(mut v) => v.clear_solution_value(),
		_ => unreachable!("validated decision type"),
	}
}

fn install_assignment(value: &RuntimeValue, solution: RuntimeValue) {
	match value.deref() {
		shackle_runtime::DataView::BoolVar(mut v) => {
			v.set_solution_value(solution.as_int() == 1.into())
		}
		shackle_runtime::DataView::IntVar(mut v) => v.set_solution_value(solution),
		shackle_runtime::DataView::FloatVar(mut v) => v.set_solution_value(solution),
		shackle_runtime::DataView::IntSetVar(mut v) => v.set_solution_value(solution),
		_ => unreachable!("validated decision type"),
	}
}

fn apply_assignments(bindings: &[SolutionVariable], values: &[OwnedValue]) -> Result<()> {
	if bindings.len() != values.len() {
		return Err(error("FZnSO solution assignment count mismatch"));
	}
	// Decode and validate the complete assignment before changing any variable.
	let values = bindings
		.iter()
		.zip(values)
		.map(|(binding, value)| model::decode_assignment(&binding.variable, value))
		.collect::<Result<Vec<_>>>()?;
	for binding in bindings {
		clear_assignment(&binding.variable);
	}
	for (binding, value) in bindings.iter().zip(values) {
		install_assignment(&binding.variable, value);
	}
	Ok(())
}

fn evaluate_output(interpreter: &mut Interpreter<'_>) -> Result<()> {
	let declaration_count = interpreter.nanozinc().declarations().len();
	interpreter
		.eval(interpreter.program().output_entry_point, &[])
		.map_err(runtime_error)?;
	// Committing a nonempty root scope also registers its Boolean.
	if interpreter.nanozinc().declarations().len() != declaration_count {
		return Err(error("output evaluation added solver model items"));
	}
	Ok(())
}

fn completion_status(
	status: ::fznso::Status,
	solutions: usize,
	optimising: bool,
) -> Result<Status> {
	match status {
		::fznso::Status::Error(message) => Err(error(format!("FZnSO solver failed: {message}"))),
		::fznso::Status::Complete if solutions == 0 => Ok(Status::Infeasible),
		::fznso::Status::Complete if optimising => Ok(Status::Optimal),
		::fznso::Status::Complete => Ok(Status::AllSolutions),
		::fznso::Status::Incomplete if solutions == 0 => Ok(Status::Unknown),
		::fznso::Status::Incomplete => Ok(Status::Satisfied),
	}
}

#[cfg(test)]
mod tests {
	use super::*;

	#[test]
	fn output_evaluation_rejects_root_constraints_and_expired_declarations() {
		use shackle_ir::{
			Call, CallType, Expression, FreshVariable, Function, FunctionId, Instruction, SlotId,
		};

		let predicate = FunctionId::new(1);
		let mut ir = shackle_ir::Program {
			global_slot_count: 0,
			inputs: vec![],
			outputs: vec![],
			functions: Default::default(),
			annotations: Default::default(),
			main_entry_point: predicate,
			output_entry_point: predicate,
			strings: Default::default(),
		};
		let name = ir.strings.insert("test");
		let mut function = Function {
			name,
			boolean_parameters: vec![],
			slot_count: 1,
			promise_total: false,
			body: Default::default(),
			origins: Default::default(),
		};
		assert_eq!(ir.functions.insert(function.clone()), predicate);
		let _ = function.body.insert(Instruction::ReturnRoot);
		ir.main_entry_point = ir.functions.insert(function.clone());
		for (instruction, (expired, constraints)) in [
			(
				Instruction::Assign {
					slot: SlotId::Relative(1.try_into().unwrap()),
					expression: Expression::FreshVariable(FreshVariable::VarBool {
						is_defined: false,
					}),
					in_solution: false,
				},
				(true, 0),
			),
			(
				Instruction::Constraint {
					expression: Expression::Call(Call {
						function: predicate,
						kind: CallType::Predicate,
						arguments: vec![],
						annotations: vec![],
						forward_annotations: false,
					}),
				},
				(false, 1),
			),
		] {
			function.body = Default::default();
			let _ = function.body.insert(instruction);
			let _ = function.body.insert(Instruction::ReturnRoot);
			ir.output_entry_point = ir.functions.insert(function.clone());
			let mut interpreter = Interpreter::new(&ir);
			let err = evaluate_output(&mut interpreter).unwrap_err();
			assert!(
				err.to_string()
					.contains("output evaluation added solver model items")
			);
			let declarations = interpreter.nanozinc().declarations();
			assert_eq!(declarations.len(), 1);
			let value = declarations[0].upgrade();
			assert_eq!(value.is_none(), expired);
			let group = value.and_then(|value| value.defining_constraints());
			assert_eq!(
				group.map_or(0, |group| group.constraints().count()),
				constraints
			);
		}
	}

	#[test]
	fn completion_distinguishes_feasibility_from_exhaustion() {
		use ::fznso::Status::{Complete, Error, Incomplete};
		for optimising in [false, true] {
			assert_eq!(
				completion_status(Complete, 0, optimising).unwrap(),
				Status::Infeasible
			);
			assert_eq!(
				completion_status(Incomplete, 0, optimising).unwrap(),
				Status::Unknown
			);
			assert_eq!(
				completion_status(Incomplete, 1, optimising).unwrap(),
				Status::Satisfied
			);
			assert_eq!(
				completion_status(Complete, 1, optimising).unwrap(),
				if optimising {
					Status::Optimal
				} else {
					Status::AllSolutions
				}
			);
			assert!(completion_status(Error("failed".into()), 1, optimising).is_err());
		}
	}

	#[test]
	fn invalid_assignment_does_not_partially_replace_the_previous_solution() {
		use shackle_runtime::{IntVal, nanozinc::NanoZinc};
		let mut nano = NanoZinc::default();
		let domain = [IntVal::Int(1)..=IntVal::Int(3)].into_iter().collect();
		let variables = [nano.add_var_bool(false), nano.add_var_int(domain, false)];
		let bindings = variables
			.clone()
			.into_iter()
			.enumerate()
			.map(|(i, variable)| SolutionVariable {
				decision: ::fznso::DecisionIdx::from(i * 2 + 1),
				variable,
			})
			.collect::<Vec<_>>();
		apply_assignments(&bindings, &[OwnedValue::Bool(false), OwnedValue::Int(1)]).unwrap();
		assert!(
			apply_assignments(&bindings, &[OwnedValue::Bool(true), OwnedValue::Int(4)]).is_err()
		);
		assert_eq!(variables[0].fix().unwrap(), RuntimeValue::from(false));
		assert_eq!(variables[1].fix().unwrap(), RuntimeValue::from(1));
		assert!(apply_assignments(&bindings, &[OwnedValue::Bool(true)]).is_err());
		apply_assignments(&bindings, &[OwnedValue::Bool(true), OwnedValue::Int(3)]).unwrap();
		assert_eq!(variables[0].fix().unwrap(), RuntimeValue::from(true));
		assert_eq!(variables[1].fix().unwrap(), RuntimeValue::from(3));
	}
}
