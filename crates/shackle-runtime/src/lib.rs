//! Shackle runtime
pub mod builtin;
pub mod comprehension;
pub mod error;
pub mod nanozinc;
mod propagation;
pub mod stack;
pub mod value;
use std::{
	io::{self, Write},
	num::NonZeroU32,
};

pub use error::{InputBindingError, RuntimeError, RuntimeErrorKind, RuntimeLocation};
use shackle_ir::{FreshVariable, FunctionId, Instruction, InstructionId, Program};
pub use value::{AnnotationView, DataView, FloatVal, IntVal, Value};

use crate::{
	comprehension::ComprehensionState,
	error::OutputBindingError,
	nanozinc::NanoZinc,
	stack::{CallFrame, SlotIndex, Stack},
	value::{FLOAT_SET_INF, INT_SET_INF},
};

/// The state of the interpreter
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum InterpreterState {
	/// Running state
	Running,
	/// Paused state
	Paused,
	/// Aborted state
	Aborted,
}

/// The address of an instruction
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct Address {
	/// The function that the address is in
	pub function: FunctionId,
	/// The instruction that the address points to
	pub instruction: InstructionId,
}

impl Address {
	/// Get the next instruction after this one
	pub fn next(&self) -> Self {
		Self {
			function: self.function,
			instruction: self.instruction.next(),
		}
	}
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PropagationMode {
	Disabled,
	Roots,
	All,
}

/// The interpreter for the Shackle IR
#[derive(Debug)]
pub struct Interpreter<'a> {
	program: &'a Program,
	pc: Address,
	state: InterpreterState,
	stack: Stack,
	comprehensions: ComprehensionState,
	nanozinc: NanoZinc,
	propagation: PropagationMode,
	output: Box<dyn IoStreams + 'a>,
	bound_inputs: Vec<bool>,
	started: bool,
}

/// Trait for IO streams
pub trait IoStreams: std::fmt::Debug {
	/// Get a mutable reference to the standard output stream
	fn stdout(&mut self) -> &mut dyn Write;
	/// Get a mutable reference to the standard error stream
	fn stderr(&mut self) -> &mut dyn Write;
}

#[derive(Debug)]
struct StdIoStreams {
	stdout: io::Stdout,
	stderr: io::Stderr,
}

impl IoStreams for StdIoStreams {
	fn stdout(&mut self) -> &mut dyn Write {
		&mut self.stdout
	}

	fn stderr(&mut self) -> &mut dyn Write {
		&mut self.stderr
	}
}

impl Default for StdIoStreams {
	fn default() -> Self {
		Self {
			stdout: io::stdout(),
			stderr: io::stderr(),
		}
	}
}

impl<'a> Interpreter<'a> {
	/// Create a new interpreter for the given program
	pub fn new(program: &'a Program) -> Self {
		Self::with_output(program, StdIoStreams::default())
	}

	/// Create an interpreter with custom output streams.
	///
	/// The streams can be borrowed buffers, allowing callers to inspect output
	/// after the interpreter is dropped. Write failures panic, as with `println!`.
	pub fn with_output(program: &'a Program, outputs: impl IoStreams + 'a) -> Self {
		Self {
			program,
			pc: Address {
				function: program.main_entry_point,
				instruction: program.functions[program.main_entry_point]
					.body
					.keys()
					.next()
					.unwrap(),
			},
			state: InterpreterState::Paused,
			stack: Stack::new(program.global_slot_count),
			comprehensions: ComprehensionState::default(),
			nanozinc: NanoZinc::default(),
			propagation: PropagationMode::Disabled,
			output: Box::new(outputs),
			bound_inputs: vec![false; program.inputs.len()],
			started: false,
		}
	}

	/// Bind an input before execution. Rebinding replaces its previous value.
	/// Callers must provide values in the lowered runtime representation; values
	/// are not validated. After optional-type erasure, an absent optional value
	/// is a sequence containing `false` and a dummy value of the erased type.
	pub fn set_input(&mut self, name: &str, value: Value) -> Result<(), InputBindingError> {
		if self.started || self.state == InterpreterState::Aborted {
			return Err(InputBindingError::ExecutionStarted);
		}
		let index = self
			.program
			.inputs
			.iter()
			.position(|input| input.name == name)
			.ok_or_else(|| InputBindingError::UnknownInput(name.to_owned()))?;
		self.stack[self.program.inputs[index].slot] = value;
		self.bound_inputs[index] = true;
		Ok(())
	}

	/// Get the value of a named MiniZinc output after output evaluation.
	pub fn get_output(&mut self, name: &str) -> Result<Value, OutputBindingError> {
		let index = self
			.program
			.outputs
			.iter()
			.position(|input| input.name == name)
			.ok_or_else(|| OutputBindingError::UnknownOutput(name.to_owned()))?;
		let value = self.stack[self.program.outputs[index].slot].fix()?;
		Ok(value)
	}

	fn start_execution(&mut self) -> Result<(), RuntimeError> {
		if !self.started {
			let missing: Vec<_> = self
				.program
				.inputs
				.iter()
				.zip(&self.bound_inputs)
				.filter(|(_, bound)| !**bound)
				.map(|(input, _)| input.name.clone())
				.collect();
			if !missing.is_empty() {
				return Err(RuntimeError {
					kind: RuntimeErrorKind::MissingInputs(missing),
					stack_trace: Vec::new(),
				});
			}
			self.started = true;
		}
		Ok(())
	}

	/// Get a reference to the program
	pub fn program(&self) -> &Program {
		self.program
	}

	/// Get a reference to the NanoZinc model
	pub fn nanozinc(&self) -> &NanoZinc {
		&self.nanozinc
	}

	/// Get a mutable reference to the NanoZinc model
	pub fn nanozinc_mut(&mut self) -> &mut NanoZinc {
		&mut self.nanozinc
	}

	/// Enable direct propagation for supported root constraints.
	///
	/// Call this during model construction. Finalise the model explicitly with
	/// [`Self::finalise_root_propagation`] before handing it to a solver.
	pub fn enable_root_propagation(&mut self) {
		self.propagation = PropagationMode::Roots;
	}

	/// Propagate supported root constraints to a fixpoint after evaluation.
	///
	/// Remove entailed occurrences after retaining their domain restrictions.
	pub fn finalise_root_propagation(&mut self) -> Result<(), RuntimeError> {
		self.finalise_propagation_mode(false, None)
	}

	/// Enable immediate propagation of supported constraints in all posting scopes.
	///
	/// Each supported post runs only its own propagator. Call [`Self::finalise_propagation`]
	/// after evaluation to process transitive deductions.
	pub fn enable_propagation(&mut self) {
		self.propagation = PropagationMode::All;
	}

	/// Suspend propagation at posting, for example during solution output evaluation.
	pub fn disable_propagation(&mut self) {
		self.propagation = PropagationMode::Disabled;
	}

	/// Finalise the current propagation mode between evaluations.
	///
	/// Model handoff limits the total number of visits so slowly converging
	/// propagation can leave the remaining constraints to the solver.
	pub fn finalise_enabled_propagation(&mut self) -> Result<(), RuntimeError> {
		const HANDOFF_VISITS_PER_RULE: usize = 64;
		if self.propagation == PropagationMode::Disabled {
			return Ok(());
		}
		self.finalise_propagation_mode(
			self.propagation == PropagationMode::All,
			Some(HANDOFF_VISITS_PER_RULE),
		)
	}

	/// Propagate supported constraints in root and shared definition groups.
	///
	/// Call between evaluations or delayed batches. Shared defining constraints
	/// with external proof inputs are retained.
	pub fn finalise_propagation(&mut self) -> Result<(), RuntimeError> {
		self.finalise_propagation_mode(true, None)
	}

	fn finalise_propagation_mode(
		&mut self,
		include_definitions: bool,
		visits_per_rule: Option<usize>,
	) -> Result<(), RuntimeError> {
		if self.state == InterpreterState::Aborted {
			return Err(RuntimeError::already_aborted());
		}
		if self.call_frame_count() != 0 || self.nanozinc.has_pending() {
			return Err(RuntimeError {
				kind: RuntimeErrorKind::PropagationWhileEvaluating,
				stack_trace: Vec::new(),
			});
		}
		if let Err(kind) =
			self.nanozinc
				.finalise_propagation(self.program, include_definitions, visits_per_rule)
		{
			self.state = InterpreterState::Aborted;
			return Err(RuntimeError {
				kind,
				stack_trace: Vec::new(),
			});
		}
		Ok(())
	}

	/// Get the number of call frames on the call stack
	pub fn call_frame_count(&self) -> usize {
		self.stack.call_frame_count()
	}

	/// Whether the current call frame an entry point of the program
	pub fn is_entry_point(&self) -> bool {
		self.pc.function == self.program.main_entry_point
			|| self.pc.function == self.program.output_entry_point
	}

	/// Run the interpreter until it halts. Missing inputs can be bound and retried;
	/// an error during execution permanently aborts this interpreter.
	/// Root constraints commit on successful return.
	pub fn run(&mut self) -> Result<(), RuntimeError> {
		if self.state == InterpreterState::Aborted {
			return Err(RuntimeError::already_aborted());
		}
		self.start_execution()?;
		if self.stack.call_frame_count() == 0 {
			let pending_count =
				self.begin_call_scope(self.program.functions[self.pc.function].promise_total);
			self.stack.push_call_frame(
				CallFrame {
					return_address: self.pc,
					return_slot: SlotIndex::first(),
					in_solution_slot: false,
					halt_on_return: true,
					annotations: Vec::new(),
					nanozinc_pending_count: pending_count,
				},
				self.program.functions[self.pc.function].slot_count,
			);
		}
		if self.state == InterpreterState::Paused {
			self.state = InterpreterState::Running;
		}
		while self.state == InterpreterState::Running {
			self.step()?;
		}
		Ok(())
	}

	/// Evaluate a function. Missing inputs can be bound and retried;
	/// an error during execution permanently aborts this interpreter.
	/// Root constraints commit on successful return.
	pub fn eval(
		&mut self,
		function: FunctionId,
		arguments: &[Value],
	) -> Result<Value, RuntimeError> {
		self.eval_with_annotations(function, arguments, Vec::new(), false)
	}

	fn eval_with_annotations(
		&mut self,
		function: FunctionId,
		arguments: &[Value],
		annotations: Vec<Value>,
		constraint: bool,
	) -> Result<Value, RuntimeError> {
		if self.state == InterpreterState::Aborted {
			return Err(RuntimeError::already_aborted());
		}
		self.start_execution()?;
		let Some(entry) = self.program.functions[function].body.keys().next() else {
			self.state = InterpreterState::Aborted;
			return Err(RuntimeError {
				kind: RuntimeErrorKind::DelayedCall("cannot evaluate a bodyless predicate".into()),
				stack_trace: Vec::new(),
			});
		};
		let old_state = self.state;
		self.state = InterpreterState::Running;
		let old_pc = self.pc;
		let return_slot = SlotIndex::first();
		// Delayed constraint evaluation has already opened its capture.
		let pending_count = if constraint {
			0
		} else {
			self.begin_call_scope(self.program.functions[function].promise_total)
		};
		self.stack.push_call_frame(
			CallFrame {
				return_address: old_pc,
				return_slot,
				in_solution_slot: false,
				halt_on_return: true,
				annotations,
				nanozinc_pending_count: pending_count,
			},
			self.program.functions[function].slot_count,
		);
		for (i, arg) in arguments.iter().enumerate() {
			let slot = shackle_ir::SlotId::Relative(NonZeroU32::new((i + 1) as u32).unwrap());
			self.stack[slot] = arg.clone();
		}
		self.pc = Address {
			function,
			instruction: entry,
		};
		self.state = InterpreterState::Running;
		let mut last_address = self.pc;
		while self.state == InterpreterState::Running {
			last_address = self.pc;
			self.step()?;
		}
		if constraint && self.stack[return_slot] != Value::from(true) {
			let stack_trace = self.stack.trace(self.program, last_address);
			self.state = InterpreterState::Aborted;
			return Err(RuntimeError {
				kind: RuntimeErrorKind::ConstraintFalse,
				stack_trace,
			});
		}
		assert_eq!(self.pc, old_pc);
		self.state = old_state;
		Ok(self.stack[return_slot].clone())
	}

	fn begin_call_scope(&mut self, promise_total: bool) -> usize {
		if promise_total {
			self.nanozinc.push_pending();
		} else if self.stack.call_frame_count() == 0 && !self.nanozinc.has_pending() {
			self.nanozinc.push_root_scope();
		} else {
			return 0;
		}
		1
	}

	/// Step forward one instruction in an active call frame.
	/// Without a call frame, return an error before starting execution.
	/// An error during execution permanently aborts this interpreter.
	pub fn step(&mut self) -> Result<(), RuntimeError> {
		if self.state == InterpreterState::Aborted {
			return Err(RuntimeError::already_aborted());
		}
		if self.call_frame_count() == 0 {
			return Err(RuntimeError {
				kind: RuntimeErrorKind::NoActiveCallFrame,
				stack_trace: Vec::new(),
			});
		}
		let address = self.pc;
		match self.execute_step() {
			Ok(()) => Ok(()),
			Err(kind) => {
				let stack_trace = self.stack.trace(self.program, address);
				self.state = InterpreterState::Aborted;
				Err(RuntimeError { kind, stack_trace })
			}
		}
	}

	fn execute_step(&mut self) -> Result<(), RuntimeErrorKind> {
		let instruction = &self.program.functions[self.pc.function].body[self.pc.instruction];
		self.pc = self.pc.next();
		match instruction {
			Instruction::Assign {
				slot,
				expression: shackle_ir::Expression::AnnotationCall(c),
				in_solution,
			} => {
				let ident = c.annotation;
				let value = Value::new_annotation(
					ident,
					c.arguments.iter().map(|arg| self.eval_value(arg)),
				);
				if *in_solution {
					value.mark_in_solution();
				}
				self.stack[*slot] = value;
			}
			Instruction::Assign {
				slot,
				expression: shackle_ir::Expression::Builtin(b),
				in_solution,
			} => {
				let value = self.eval_builtin(b)?;
				if *in_solution {
					value.mark_in_solution();
				}
				self.stack[*slot] = value;
			}
			Instruction::Assign {
				slot,
				expression: shackle_ir::Expression::FreshVariable(fv),
				in_solution,
			} => {
				let value = self.eval_fresh_variable(fv);
				if *in_solution {
					value.mark_in_solution();
				}
				self.stack[*slot] = value;
			}
			Instruction::Assign {
				slot,
				expression: shackle_ir::Expression::Call(c),
				in_solution,
			} => {
				assert!(
					!self.program.functions[c.function].body.is_empty(),
					"Call assigned to slot must have a body"
				);
				let mut annotations = c
					.annotations
					.iter()
					.map(|ann| match ann {
						shackle_ir::Identifier::Annotation(idx) => {
							Value::new_annotation(*idx, Vec::new())
						}
						shackle_ir::Identifier::Slot(slot) => self.stack[*slot].clone(),
					})
					.collect::<Vec<_>>();
				if c.forward_annotations {
					annotations.extend(self.stack.annotations().iter().cloned());
				}
				let arguments: Vec<_> =
					c.arguments.iter().map(|arg| self.eval_value(arg)).collect();
				let pending_count =
					self.begin_call_scope(self.program.functions[c.function].promise_total);
				self.stack.push_call_frame(
					CallFrame {
						return_address: self.pc,
						return_slot: *slot,
						in_solution_slot: *in_solution,
						halt_on_return: false,
						annotations,
						nanozinc_pending_count: pending_count,
					},
					self.program.functions[c.function].slot_count,
				);
				for (i, value) in arguments.into_iter().enumerate() {
					let slot =
						shackle_ir::SlotId::Relative(NonZeroU32::new((i + 1) as u32).unwrap());
					self.stack[slot] = value;
				}
				self.pc = Address {
					function: c.function,
					instruction: self.program.functions[c.function]
						.body
						.keys()
						.next()
						.unwrap(),
				};
			}
			Instruction::Assign {
				slot,
				expression: shackle_ir::Expression::Value(value),
				in_solution,
			} => {
				let value = self.eval_value(value);
				if *in_solution {
					value.mark_in_solution();
				}
				self.stack[*slot] = value;
			}
			Instruction::Constraint {
				expression: shackle_ir::Expression::Call(c),
			} => {
				let mut annotations = c
					.annotations
					.iter()
					.map(|ann| match ann {
						shackle_ir::Identifier::Annotation(idx) => {
							Value::new_annotation(*idx, Vec::new())
						}
						shackle_ir::Identifier::Slot(slot) => self.stack[*slot].clone(),
					})
					.collect::<Vec<_>>();
				if c.forward_annotations {
					annotations.extend(self.stack.annotations().iter().cloned());
				}
				match c.kind {
					shackle_ir::CallType::Predicate | shackle_ir::CallType::Delayed => {
						let args = c
							.arguments
							.iter()
							.map(|arg| self.eval_value(arg))
							.collect::<Vec<_>>();
						self.nanozinc_mut().add_constraint(
							c.function,
							args,
							annotations,
							c.kind == shackle_ir::CallType::Delayed,
						);
						if self.propagation != PropagationMode::Disabled {
							self.nanozinc.propagate_pending(
								self.program,
								self.propagation == PropagationMode::All,
							)?;
						}
					}
					shackle_ir::CallType::Function => {
						let arguments: Vec<_> =
							c.arguments.iter().map(|arg| self.eval_value(arg)).collect();
						self.stack.push_call_frame(
							CallFrame {
								return_address: self.pc,
								return_slot: SlotIndex::first(),
								in_solution_slot: false,
								halt_on_return: false,
								annotations,
								nanozinc_pending_count: 0,
							},
							self.program.functions[c.function].slot_count,
						);
						for (i, value) in arguments.into_iter().enumerate() {
							let slot = shackle_ir::SlotId::Relative(
								NonZeroU32::new((i + 1) as u32).unwrap(),
							);
							self.stack[slot] = value;
						}
						self.pc = Address {
							function: c.function,
							instruction: self.program.functions[c.function]
								.body
								.keys()
								.next()
								.unwrap(),
						};
					}
				}
			}
			Instruction::Constraint {
				expression: shackle_ir::Expression::Builtin(b),
			} => {
				let result = self.eval_builtin(b)?;
				if result != 1.into() {
					return Err(RuntimeErrorKind::ConstraintFalse);
				}
			}
			Instruction::Constraint {
				expression: shackle_ir::Expression::Value(value),
			} => {
				if self.eval_value(value) != true.into() {
					return Err(RuntimeErrorKind::ConstraintFalse);
				}
			}
			Instruction::Constraint {
				expression: shackle_ir::Expression::AnnotationCall(_),
			}
			| Instruction::Constraint {
				expression: shackle_ir::Expression::FreshVariable(_),
			} => {
				unreachable!("Invalid constraint expression");
			}
			Instruction::Jump { target } => {
				self.pc.instruction = *target;
			}
			Instruction::JumpIfFalse { condition, target } => {
				let value = self.eval_value(condition);
				if value.as_int() == 0.into() {
					self.pc.instruction = *target;
				}
			}
			Instruction::IteratorStart { value } => {
				let value = self.eval_value(value);
				self.comprehensions.start_generator(value)?;
			}
			Instruction::IteratorNext { slot, done } => {
				let next = self.comprehensions.next_generator_value();
				if let Some(value) = next {
					self.stack[*slot] = value;
				} else {
					self.pc.instruction = *done;
				}
			}
			Instruction::ComprehensionStart => {
				self.comprehensions.start_comprehension();
			}
			Instruction::ComprehensionAppend { value } => {
				let value = self.eval_value(value);
				self.comprehensions.append_comprehension_value(value);
			}
			Instruction::ComprehensionEnd { slot } => {
				let value = self.comprehensions.end_comprehension();
				self.stack[*slot] = value;
			}
			Instruction::Return {
				expression: shackle_ir::Expression::AnnotationCall(c),
			} => {
				let ident = c.annotation;
				let value = Value::new_annotation(
					ident,
					c.arguments.iter().map(|arg| self.eval_value(arg)),
				);
				let frame = self.stack.pop_call_frame();
				self.pc = frame.return_address;
				if frame.in_solution_slot {
					value.mark_in_solution();
				}
				self.stack[frame.return_slot] = value;
				for _ in 0..frame.nanozinc_pending_count {
					self.nanozinc_mut().pop_pending();
				}
				if frame.halt_on_return {
					self.state = InterpreterState::Paused;
				}
			}
			Instruction::Return {
				expression: shackle_ir::Expression::Builtin(b),
			} => {
				let value = self.eval_builtin(b)?;
				let frame = self.stack.pop_call_frame();
				self.pc = frame.return_address;
				if frame.in_solution_slot {
					value.mark_in_solution();
				}
				self.stack[frame.return_slot] = value;
				for _ in 0..frame.nanozinc_pending_count {
					self.nanozinc_mut().pop_pending();
				}
				if frame.halt_on_return {
					self.state = InterpreterState::Paused;
				}
			}
			Instruction::Return {
				expression: shackle_ir::Expression::FreshVariable(fv),
			} => {
				let value = self.eval_fresh_variable(fv);
				let frame = self.stack.pop_call_frame();
				self.pc = frame.return_address;
				if frame.in_solution_slot {
					value.mark_in_solution();
				}
				self.stack[frame.return_slot] = value;
				for _ in 0..frame.nanozinc_pending_count {
					self.nanozinc_mut().pop_pending();
				}
				if frame.halt_on_return {
					self.state = InterpreterState::Paused;
				}
			}
			Instruction::Return {
				expression: shackle_ir::Expression::Call(c),
			} => {
				let annotations = c
					.annotations
					.iter()
					.map(|ann| match ann {
						shackle_ir::Identifier::Annotation(idx) => {
							Value::new_annotation(*idx, Vec::new())
						}
						shackle_ir::Identifier::Slot(slot) => self.stack[*slot].clone(),
					})
					.collect::<Vec<_>>();
				let arguments: Vec<_> =
					c.arguments.iter().map(|arg| self.eval_value(arg)).collect();
				let promise_total = self.program.functions[c.function].promise_total;
				if promise_total {
					self.nanozinc_mut().push_pending();
				}
				self.stack.tail_call(
					self.program.functions[c.function].slot_count,
					promise_total,
					!c.forward_annotations,
					annotations,
				);
				for (i, value) in arguments.into_iter().enumerate() {
					let slot =
						shackle_ir::SlotId::Relative(NonZeroU32::new((i + 1) as u32).unwrap());
					self.stack[slot] = value;
				}
				self.pc = Address {
					function: c.function,
					instruction: self.program.functions[c.function]
						.body
						.keys()
						.next()
						.unwrap(),
				};
			}
			Instruction::Return {
				expression: shackle_ir::Expression::Value(value),
			} => {
				let value = self.eval_value(value);
				let frame = self.stack.pop_call_frame();
				self.pc = frame.return_address;
				if frame.in_solution_slot {
					value.mark_in_solution();
				}
				self.stack[frame.return_slot] = value;
				for _ in 0..frame.nanozinc_pending_count {
					self.nanozinc_mut().pop_pending();
				}
				if frame.halt_on_return {
					self.state = InterpreterState::Paused;
				}
			}
			Instruction::ReturnRoot => {
				let frame = self.stack.pop_call_frame();
				self.pc = frame.return_address;
				self.stack[frame.return_slot] = true.into();
				for _ in 0..frame.nanozinc_pending_count {
					self.nanozinc_mut().pop_pending();
				}
				if frame.halt_on_return {
					self.state = InterpreterState::Paused;
				}
			}
			Instruction::NoOp => (),
		}
		Ok(())
	}

	fn eval_value(&self, value: &shackle_ir::Value) -> Value {
		match value {
			shackle_ir::Value::Literal(literal) => self.eval_literal(literal),
			shackle_ir::Value::Tuple(tuple) => {
				Value::from_iter(tuple.members.iter().map(|l| self.eval_literal(l)))
			}
			shackle_ir::Value::Set(set) => match set.kind {
				shackle_ir::SetType::Integer => Value::from_iter(set.members.iter().map(|l| {
					let v = self.eval_literal(l).as_int();
					v..=v
				})),
				shackle_ir::SetType::Float => Value::from_iter(set.members.iter().map(|l| {
					let v = self.eval_literal(l).as_float();
					v..=v
				})),
				shackle_ir::SetType::Discrete => {
					Value::new_discrete_set(set.members.iter().map(|l| self.eval_literal(l)))
				}
			},
			shackle_ir::Value::Array(array) => {
				Value::from_iter(array.members.iter().map(|l| self.eval_literal(l)))
			}
			shackle_ir::Value::TupleAccess(tuple_access) => {
				let shackle_ir::Identifier::Slot(s) = &tuple_access.tuple else {
					unreachable!()
				};
				let tuple = &self.stack[*s];
				let view = tuple.as_seq();
				view[&[tuple_access.field.0]].clone()
			}
		}
	}

	fn eval_literal(&self, literal: &shackle_ir::Literal) -> Value {
		match literal {
			shackle_ir::Literal::Boolean(boolean_literal) => Value::from(boolean_literal.0),
			shackle_ir::Literal::Integer(integer_literal) => Value::from(integer_literal.0),
			shackle_ir::Literal::Float(float_literal) => Value::from(float_literal.value()),
			shackle_ir::Literal::String(s) => Value::from(&self.program.strings[*s][..]),
			shackle_ir::Literal::Infinity => Value::from(IntVal::InfPos),
			shackle_ir::Literal::InfiniteIntSet => INT_SET_INF.clone(),
			shackle_ir::Literal::InfiniteFloatSet => FLOAT_SET_INF.clone(),
			shackle_ir::Literal::Identifier(shackle_ir::Identifier::Slot(s)) => {
				self.stack[*s].clone()
			}
			shackle_ir::Literal::Identifier(shackle_ir::Identifier::Annotation(a)) => {
				Value::new_annotation(*a, [])
			}
		}
	}

	fn eval_builtin(&mut self, builtin: &shackle_ir::Builtin) -> Result<Value, RuntimeErrorKind> {
		builtin::eval_builtin(self, builtin.map(|value| self.eval_value(value)))
	}

	fn eval_fresh_variable(&mut self, fv: &FreshVariable<shackle_ir::Value>) -> Value {
		match fv {
			FreshVariable::VarBool { is_defined } => self.nanozinc_mut().add_var_bool(*is_defined),
			FreshVariable::VarInt { domain, is_defined } => {
				let domain = self.eval_value(domain);
				self.nanozinc_mut().add_var_int(domain, *is_defined)
			}
			FreshVariable::VarFloat { domain, is_defined } => {
				let domain = self.eval_value(domain);
				self.nanozinc_mut().add_var_float(domain, *is_defined)
			}
			FreshVariable::VarSetOfInt { domain, is_defined } => {
				let domain = self.eval_value(domain);
				self.nanozinc_mut().add_var_set_of_int(domain, *is_defined)
			}
		}
	}

	/// Get the output streams
	pub fn output(&mut self) -> &mut dyn IoStreams {
		self.output.as_mut()
	}

	/// Evaluate one batch of delayed calls, including shared defining constraints.
	///
	/// Calls emitted during this batch wait for the next invocation. Replacements
	/// retain their original owner and annotations. Execution errors permanently
	/// abort the interpreter, as with ordinary evaluation.
	pub fn evaluate_delayed_constraints(&mut self) -> Result<(), RuntimeError> {
		if self.state == InterpreterState::Aborted {
			return Err(RuntimeError::already_aborted());
		}
		if self.call_frame_count() != 0 || self.nanozinc.has_pending() {
			return Err(RuntimeError {
				kind: RuntimeErrorKind::DelayedCall(
					"evaluation requires no active calls or pending definitions".into(),
				),
				stack_trace: Vec::new(),
			});
		}
		self.start_execution()?;
		let owners = self.nanozinc.delayed_owners();
		for owner in owners {
			let mut outputs = owner.outputs.clone();
			let mut replacements = Vec::new();
			for entry in &owner.constraints {
				let call = &entry.call;
				if !call.is_delayed {
					replacements.push(entry.clone());
					continue;
				}
				self.nanozinc.begin_delayed_capture();
				let _ = self.eval_with_annotations(
					call.function,
					&call.arguments,
					call.annotations.clone(),
					true,
				)?;
				let captured = self.nanozinc.finish_delayed_capture();
				outputs.extend(captured.variables_defined);
				replacements.extend(captured.constraints);
			}
			self.nanozinc
				.commit_delayed_owner(owner, &replacements, &outputs);
		}
		Ok(())
	}
}

#[cfg(test)]
mod tests {
	use expect_test::expect;
	use shackle_hir::{
		CompilerDatabase,
		db::Setter,
		input::{CompilerSettings, InlineModelFile, InputFiles, InputLang},
	};

	use crate::{DataView, Interpreter, InterpreterState, IoStreams, RuntimeErrorKind, Value};

	#[derive(Default)]
	struct MemoryStreams {
		stdout: Vec<u8>,
		stderr: Vec<u8>,
	}

	impl IoStreams for MemoryStreams {
		fn stdout(&mut self) -> &mut dyn std::io::prelude::Write {
			&mut self.stdout
		}

		fn stderr(&mut self) -> &mut dyn std::io::prelude::Write {
			&mut self.stderr
		}
	}

	impl std::fmt::Debug for MemoryStreams {
		fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
			f.debug_struct("MemoryStreams")
				.field("stdout", &String::from_utf8(self.stdout.clone()).unwrap())
				.field("stderr", &String::from_utf8(self.stderr.clone()).unwrap())
				.finish()
		}
	}

	fn value_test_program() -> shackle_ir::Program {
		use shackle_utils::arena::Arena;

		let mut strings = Arena::default();
		let name = strings.insert(String::from("main"));
		let mut body = Arena::default();
		let _ = body.insert(shackle_ir::Instruction::ReturnRoot);
		let mut functions = Arena::default();
		let main = functions.insert(shackle_ir::Function {
			boolean_parameters: vec![],
			name,
			slot_count: 0,
			promise_total: false,
			body,
			origins: Default::default(),
		});
		shackle_ir::Program {
			global_slot_count: 2,
			inputs: Vec::new(),
			outputs: Vec::new(),
			functions,
			annotations: Default::default(),
			main_entry_point: main,
			output_entry_point: main,
			strings,
		}
	}

	#[test]
	fn boolean_parameter_metadata_formats_predicates_and_unknown_annotations() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"
			annotation output; annotation promise_total; annotation mzn_forward_annotations; bool: mzn_root = true;
			test abort(string);
			annotation custom(bool: b, array[int] of bool: bs, int: n, array[int] of int: ns);
			annotation wrapper(ann: nested);
			predicate p(var bool: x, bool: b, array[int] of bool: bs, int: n, array[int] of int: ns);
			function var bool: make() :: promise_total = let {
				var bool: x;
				constraint p(x, false, [true, false], 0, [0, 1]);
			} in x;
			var bool: x :: output = make();
			constraint p(true, true, [false, true], 1, [1, 0]) :: custom(false, [true, false], 0, [1, 0]);
			solve :: wrapper(custom(true, [false, true], 1, [0, 1])) satisfy;
		"#;
		let file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![file]);
		let ir = shackle_ir::Program::lower_from_mir(&db);
		let p = ir
			.functions
			.iter()
			.find(|(_, f)| ir.strings[f.name] == "p")
			.unwrap()
			.1;
		assert_eq!(p.boolean_parameters, [true, true, true, false, false]);
		let custom = ir
			.annotations
			.iter()
			.find(|(_, a)| ir.strings[a.name] == "custom")
			.unwrap()
			.1;
		assert_eq!(custom.boolean_parameters, [true, true, false, false]);
		let mut interpreter = Interpreter::new(&ir);
		interpreter.run().unwrap();
		let printed = interpreter.nanozinc_mut().print(&ir);
		assert!(
			printed.contains("p(_X_INTRODUCED_0, false, [true, false], 0, [0, 1])"),
			"{printed}"
		);
		assert!(
			printed.contains("p(true, true, [false, true], 1, [1, 0])"),
			"{printed}"
		);
		assert!(
			printed.contains(":: custom(false, [true, false], 0, [1, 0])"),
			"{printed}"
		);
		assert!(
			printed.contains("wrapper(custom(true, [false, true], 1, [0, 1]))"),
			"{printed}"
		);
	}

	#[test]
	fn input_binding_and_execution() {
		use shackle_hir::{
			CompilerDatabase,
			db::Setter,
			input::{CompilerSettings, InlineModelFile, InputFiles, InputLang},
		};

		use crate::{InputBindingError, Value};

		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = "annotation output; test abort(string); int: capacity; predicate limit(var int: x, int: n); var int: x; constraint limit(x, capacity); solve satisfy;";
		let file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		assert_eq!(
			program
				.inputs()
				.map(|i| i.name.as_str())
				.collect::<Vec<_>>(),
			["capacity"]
		);
		assert!(program.input("capacity").is_some());
		for use_eval in [false, true] {
			let mut interpreter = Interpreter::new(&program);
			let error = if use_eval {
				interpreter.eval(program.main_entry_point, &[]).unwrap_err()
			} else {
				interpreter.run().unwrap_err()
			};
			assert_eq!(
				error.kind,
				RuntimeErrorKind::MissingInputs(vec!["capacity".into()])
			);
			assert_eq!(interpreter.call_frame_count(), 0);
			assert_eq!(
				interpreter.set_input("missing", Value::from(1)),
				Err(InputBindingError::UnknownInput("missing".into()))
			);
			interpreter.set_input("capacity", Value::from(1)).unwrap();
			interpreter.set_input("capacity", Value::from(7)).unwrap();
			interpreter.run().unwrap();
			assert!(
				interpreter
					.nanozinc_mut()
					.print(&program)
					.contains("constraint limit(_X_INTRODUCED_0, 7);")
			);
			assert_eq!(
				interpreter.set_input("capacity", Value::from(2)),
				Err(InputBindingError::ExecutionStarted)
			);
		}
		let mut second = Interpreter::new(&program);
		second.set_input("capacity", Value::from(9)).unwrap();
		second.run().unwrap();
		assert!(
			second
				.nanozinc_mut()
				.print(&program)
				.contains("constraint limit(_X_INTRODUCED_0, 9);")
		);
	}

	#[test]
	fn optional_input_is_explicitly_bound() {
		use shackle_hir::{
			CompilerDatabase,
			db::Setter,
			input::{CompilerSettings, InlineModelFile, InputFiles, InputLang},
		};
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = "annotation output; test abort(string); opt int: maybe; predicate use(opt int: x); constraint use(maybe); solve satisfy;";
		let file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		assert_eq!(
			program
				.inputs()
				.map(|input| input.name())
				.collect::<Vec<_>>(),
			["maybe"]
		);
		let mut interpreter = Interpreter::new(&program);
		let error = interpreter.run().unwrap_err();
		assert!(
			matches!(error.kind, RuntimeErrorKind::MissingInputs(ref names) if names.contains(&"maybe".to_owned()))
		);
		let absent = [Value::from(false), Value::from(0)].into_iter().collect();
		interpreter.set_input("maybe", absent).unwrap();
		interpreter.run().unwrap();
	}

	#[test]
	fn input_binding_freezes_only_after_execution_starts() {
		use std::num::NonZeroU32;

		use shackle_ir::{Input, SlotId};

		use crate::{InputBindingError, Value};
		let mut program = value_test_program();
		program.inputs.push(Input {
			name: "n".into(),
			slot: SlotId::Absolute(NonZeroU32::new(1).unwrap()),
		});
		let mut step = Interpreter::new(&program);
		let error = step.step().unwrap_err();
		assert_eq!(error.kind, RuntimeErrorKind::NoActiveCallFrame);
		assert_eq!(step.call_frame_count(), 0);
		assert!(!step.nanozinc().has_pending());
		step.set_input("n", Value::from(1)).unwrap();
		step.run().unwrap();
		assert_eq!(
			step.step().unwrap_err().kind,
			RuntimeErrorKind::NoActiveCallFrame
		);

		let mut eval = Interpreter::new(&program);
		eval.set_input("n", Value::from(1)).unwrap();
		let _ = eval.eval(program.main_entry_point, &[]).unwrap();
		assert_eq!(
			eval.set_input("n", Value::from(2)),
			Err(InputBindingError::ExecutionStarted)
		);
	}

	#[test]
	fn call_arguments_are_evaluated_in_the_caller_frame() {
		use std::num::NonZeroU32;

		use shackle_hir::IntegerLiteral;
		use shackle_ir::{
			Call, CallType, Expression, Function, Identifier, Instruction, Literal, SlotId,
			TupleAccess, Value as IrValue,
		};

		let relative = |index| SlotId::Relative(NonZeroU32::new(index).unwrap());
		let slot = |index| IrValue::Literal(Literal::Identifier(Identifier::Slot(relative(index))));
		let mut program = value_test_program();
		let name = program.strings.insert("callee");
		let mut body: shackle_utils::arena::Arena<Instruction> = Default::default();
		let _ = body.insert(Instruction::Return {
			expression: Expression::Value(slot(2)),
		});
		let callee = program.functions.insert(Function {
			boolean_parameters: vec![],
			name,
			slot_count: 2,
			promise_total: false,
			body,
			origins: Default::default(),
		});
		let call = Call {
			function: callee,
			kind: CallType::Function,
			arguments: vec![slot(2), slot(1)],
			annotations: vec![],
			forward_annotations: false,
		};
		let name = program.strings.insert("caller");
		for tail in [false, true] {
			let mut body: shackle_utils::arena::Arena<Instruction> = Default::default();
			if tail {
				let _ = body.insert(Instruction::Return {
					expression: Expression::Call(call.clone()),
				});
			} else {
				let _ = body.insert(Instruction::Assign {
					slot: relative(3),
					expression: Expression::Call(call.clone()),
					in_solution: false,
				});
				let _ = body.insert(Instruction::Return {
					expression: Expression::Value(slot(3)),
				});
			}
			let caller = program.functions.insert(Function {
				boolean_parameters: vec![],
				name,
				slot_count: 3,
				promise_total: false,
				body,
				origins: Default::default(),
			});
			let mut interpreter = Interpreter::new(&program);
			assert_eq!(
				interpreter
					.eval(caller, &[Value::from(11), Value::from(22)])
					.unwrap(),
				Value::from(11)
			);
		}
		let mut body: shackle_utils::arena::Arena<Instruction> = Default::default();
		let result_slot = SlotId::Absolute(NonZeroU32::new(2).unwrap());
		let _ = body.insert(Instruction::Assign {
			slot: result_slot,
			expression: Expression::Value(slot(1)),
			in_solution: false,
		});
		let _ = body.insert(Instruction::ReturnRoot);
		let predicate = program.functions.insert(Function {
			boolean_parameters: vec![],
			name,
			slot_count: 1,
			promise_total: false,
			body,
			origins: Default::default(),
		});
		let argument = IrValue::TupleAccess(TupleAccess {
			tuple: Identifier::Slot(relative(1)),
			field: IntegerLiteral(1),
		});
		let mut body: shackle_utils::arena::Arena<Instruction> = Default::default();
		let _ = body.insert(Instruction::Constraint {
			expression: Expression::Call(Call {
				function: predicate,
				kind: CallType::Function,
				arguments: vec![argument],
				annotations: vec![],
				forward_annotations: false,
			}),
		});
		let _ = body.insert(Instruction::Return {
			expression: Expression::Value(slot(1)),
		});
		let caller = program.functions.insert(Function {
			boolean_parameters: vec![],
			name,
			slot_count: 1,
			promise_total: false,
			body,
			origins: Default::default(),
		});
		let tuple = Value::from_iter([Value::from(true), Value::from(99)]);
		let mut interpreter = Interpreter::new(&program);
		assert_eq!(interpreter.eval(caller, &[tuple.clone()]).unwrap(), tuple);
		assert_eq!(interpreter.stack[result_slot], Value::from(true));
	}

	#[test]
	fn eval_value_literals_and_identifiers() {
		use std::num::NonZeroU32;

		use shackle_hir::{BooleanLiteral, FloatLiteral, IntegerLiteral};
		use shackle_ir::{Identifier, Literal, SlotId};

		let mut program = value_test_program();
		let string = program.strings.insert(String::from("hello"));
		let annotation = program.annotations.insert(shackle_ir::Annotation {
			name: string,
			boolean_parameters: vec![],
		});
		let mut interpreter = Interpreter::new(&program);
		let slot = SlotId::Absolute(NonZeroU32::new(1).unwrap());
		interpreter.stack[slot] = Value::from(37);
		let cases = [
			(Literal::Boolean(BooleanLiteral(true)), Value::from(true)),
			(Literal::Integer(IntegerLiteral(-12)), Value::from(-12)),
			(Literal::Float(FloatLiteral::new(1.5)), Value::from(1.5)),
			(Literal::String(string), Value::from("hello")),
			(Literal::Infinity, Value::from(crate::IntVal::InfPos)),
			(Literal::InfiniteIntSet, crate::value::INT_SET_INF.clone()),
			(
				Literal::InfiniteFloatSet,
				crate::value::FLOAT_SET_INF.clone(),
			),
			(Literal::Identifier(Identifier::Slot(slot)), Value::from(37)),
			(
				Literal::Identifier(Identifier::Annotation(annotation)),
				Value::new_annotation(annotation.into(), []),
			),
		];
		for (literal, expected) in cases {
			assert_eq!(
				interpreter.eval_value(&literal.clone().into()),
				expected,
				"{literal:?}"
			);
		}
	}

	#[test]
	fn eval_value_collections_and_tuple_access() {
		use std::num::NonZeroU32;

		use shackle_hir::{FloatLiteral, IntegerLiteral};
		use shackle_ir::{Identifier, Literal, SetType, SlotId};

		let program = value_test_program();
		let mut interpreter = Interpreter::new(&program);
		let slot = SlotId::Absolute(NonZeroU32::new(1).unwrap());
		interpreter.stack[slot] = Value::from(7);
		let int = |n| Literal::Integer(IntegerLiteral(n));
		let slot_literal = Literal::Identifier(Identifier::Slot(slot));
		let members = vec![int(3), slot_literal.clone(), int(3)];
		let sequence = Value::from_iter([3, 7, 3].map(Value::from));
		for value in [
			shackle_ir::Value::Tuple(shackle_ir::Tuple {
				members: members.clone(),
			}),
			shackle_ir::Value::Array(shackle_ir::Array {
				members: members.clone(),
			}),
		] {
			assert_eq!(interpreter.eval_value(&value), sequence);
		}
		let set = shackle_ir::Value::Set(shackle_ir::Set {
			kind: SetType::Integer,
			members: vec![int(3), slot_literal.clone()],
		});
		let expected = Value::from_iter([
			crate::IntVal::from(3)..=crate::IntVal::from(3),
			crate::IntVal::from(7)..=crate::IntVal::from(7),
		]);
		assert_eq!(interpreter.eval_value(&set), expected);
		let set = shackle_ir::Value::Set(shackle_ir::Set {
			kind: SetType::Float,
			members: vec![
				Literal::Float(FloatLiteral::new(-1.0)),
				Literal::Float(FloatLiteral::new(2.5)),
			],
		});
		let expected = Value::from_iter([
			crate::FloatVal::from(-1.0)..=crate::FloatVal::from(-1.0),
			crate::FloatVal::from(2.5)..=crate::FloatVal::from(2.5),
		]);
		assert_eq!(interpreter.eval_value(&set), expected);
		let set = shackle_ir::Value::Set(shackle_ir::Set {
			kind: SetType::Discrete,
			members: vec![int(3), slot_literal, int(3)],
		});
		assert_eq!(
			interpreter.eval_value(&set),
			Value::new_discrete_set([Value::from(3), Value::from(7)])
		);
		interpreter.stack[slot] = sequence;
		let access = shackle_ir::Value::TupleAccess(shackle_ir::TupleAccess {
			tuple: Identifier::Slot(slot),
			field: IntegerLiteral(2),
		});
		assert_eq!(interpreter.eval_value(&access), Value::from(7));
	}

	#[test]
	fn test_interpreter_1() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"
			annotation mzn_forward_annotations;
			annotation output;
			function int: '+'(int: a, int: b);
			function int: foo() = 123 + 456;
			int: x :: output = foo();
			"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let function = program.functions.keys().next().unwrap();
		let mut interpreter = Interpreter::new(&program);
		let result = interpreter.eval(function, &[]).unwrap();
		let DataView::Int(x) = result.deref() else {
			panic!("expected result to be an integer");
		};
		assert_eq!(x, 579.into());
	}

	#[test]
	fn test_interpreter_2() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"
			predicate foo(var int: x);
			test abort(string);
			annotation output;
			var {1, 3, 5}: x;
			constraint foo(x);
			"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let mut interpreter = Interpreter::new(&program);
		interpreter.run().unwrap();
		expect![[r#"
    var 1..1 ∪ 3..3 ∪ 5..5: _X_INTRODUCED_0 :: output_var;
    var true: _X_INTRODUCED_1; % defined by group 1

    % defining group 1
    constraint foo(_X_INTRODUCED_0);

    solve satisfy;
"#]]
		.assert_eq(&interpreter.nanozinc_mut().print(&program));
	}

	#[test]
	fn test_interpreter_3() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"
			annotation mzn_forward_annotations;
			predicate foo(var int: x, var int: y);
			function var int: foo_t(var int: x) :: promise_total = let {
				var int: y;
				constraint foo(x, y);
			} in y;
			test abort(string);
			annotation promise_total;
			annotation output;
			annotation my_ann;
			var {1, 3, 5}: x;
			var int: y :: output = foo_t(x) :: my_ann;
			"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let mut interpreter = Interpreter::new(&program);
		interpreter.run().unwrap();
		expect![[r#"
    var 1..1 ∪ 3..3 ∪ 5..5: _X_INTRODUCED_0 :: output_var;
    var int: _X_INTRODUCED_1 :: output_var; % defined by group 1

    % defining group 1
    constraint foo(_X_INTRODUCED_0, _X_INTRODUCED_1) :: my_ann;

    solve satisfy;
"#]]
		.assert_eq(&interpreter.nanozinc_mut().print(&program));
	}

	#[test]
	fn tail_call_to_total_function() {
		use std::num::NonZeroU32;

		use shackle_ir::{
			Call, CallType, Expression, FreshVariable, Function, Identifier, Instruction, Literal,
			SlotId,
		};
		use shackle_utils::arena::Arena;

		for outer_total in [false, true] {
			let mut program = value_test_program();
			let slot = SlotId::Relative(NonZeroU32::new(1).unwrap());
			let value = shackle_ir::Value::Literal(Literal::Identifier(Identifier::Slot(slot)));
			let name = program.strings.insert("define");
			let predicate = program.functions.insert(Function {
				boolean_parameters: vec![true],
				name,
				slot_count: 1,
				promise_total: false,
				body: Arena::default(),
				origins: Default::default(),
			});
			let call = |function, arguments| Call {
				function,
				kind: CallType::Function,
				arguments,
				annotations: vec![],
				forward_annotations: false,
			};
			let mut body = Arena::default();
			let _ = body.insert(Instruction::Assign {
				slot,
				expression: Expression::FreshVariable(FreshVariable::VarBool { is_defined: true }),
				in_solution: false,
			});
			let mut definition = call(predicate, vec![value.clone()]);
			definition.kind = CallType::Predicate;
			let _ = body.insert(Instruction::Constraint {
				expression: Expression::Call(definition),
			});
			let _ = body.insert(Instruction::Return {
				expression: Expression::Value(value),
			});
			let name = program.strings.insert("total");
			let total = program.functions.insert(Function {
				boolean_parameters: vec![],
				name,
				slot_count: 1,
				promise_total: true,
				body,
				origins: Default::default(),
			});
			let mut body = Arena::default();
			let _ = body.insert(Instruction::Return {
				expression: Expression::Call(call(total, vec![])),
			});
			let name = program.strings.insert("wrapper");
			let wrapper = program.functions.insert(Function {
				boolean_parameters: vec![],
				name,
				slot_count: 0,
				promise_total: outer_total,
				body,
				origins: Default::default(),
			});
			let main = &mut program.functions[program.main_entry_point];
			main.body = Arena::default();
			let _ = main.body.insert(Instruction::Assign {
				slot: SlotId::Absolute(NonZeroU32::new(1).unwrap()),
				expression: Expression::Call(call(wrapper, vec![])),
				in_solution: false,
			});
			let _ = main.body.insert(Instruction::ReturnRoot);
			let mut interpreter = Interpreter::new(&program);
			interpreter.run().unwrap();
			expect![[r#"
    var bool: _X_INTRODUCED_0; % defined by group 1

    % defining group 1
    constraint define(_X_INTRODUCED_0);

    solve satisfy;
"#]]
			.assert_eq(&interpreter.nanozinc_mut().print(&program));
			drop(interpreter);

			if !outer_total {
				let mut body = Arena::default();
				let literal =
					shackle_ir::Value::Literal(Literal::Boolean(shackle_hir::BooleanLiteral(true)));
				let mut root_call = call(predicate, vec![literal]);
				root_call.kind = CallType::Predicate;
				let _ = body.insert(Instruction::Constraint {
					expression: Expression::Call(root_call),
				});
				let _ = body.insert(Instruction::Return {
					expression: Expression::Call(call(total, vec![])),
				});
				program.functions[wrapper].body = body;
			}
			let mut interpreter = Interpreter::new(&program);
			let variable = interpreter.eval(wrapper, &[]).unwrap();
			assert_eq!(
				variable
					.defining_constraints()
					.unwrap()
					.constraints()
					.count(),
				1
			);
			let declarations = interpreter.nanozinc().declarations();
			let declaration_count = declarations.len();
			assert_eq!(declaration_count, 1 + usize::from(!outer_total));
			let root = declarations
				.get(1)
				.map(|root| root.upgrade().unwrap().defining_constraints().unwrap());
			let committed: Vec<_> = root.iter().flat_map(|group| group.constraints()).collect();
			if root.is_some() {
				assert_eq!(committed.len(), 1);
				assert_eq!(committed[0].arguments, [Value::from(true)]);
			}
			assert!(!interpreter.nanozinc().has_pending());
			let variable = interpreter.eval(total, &[]).unwrap();
			assert_eq!(
				variable
					.defining_constraints()
					.unwrap()
					.constraints()
					.count(),
				1
			);
			assert_eq!(
				interpreter.nanozinc().declarations().len(),
				declaration_count + 1
			);
			if let Some(root) = root {
				assert_eq!(root.constraints().collect::<Vec<_>>(), committed);
			}
			assert!(!interpreter.nanozinc().has_pending());
		}
	}

	#[test]
	fn test_interpreter_4() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"
			annotation mzn_forward_annotations;
			predicate foo(var int: x, array [int] of var int: y);
			function array [int] of var int: mzn_array_kd(tuple(set of int): d, array [int] of var int: x);
			function array [int] of var int: foo_t(var int: x) :: promise_total = let {
				array [{1, 2, 3}] of var int: y;
				constraint foo(x, y);
			} in y;
			test abort(string);
			annotation promise_total;
			annotation output;
			var {1, 3, 5}: x;
			any: y :: output = foo_t(x);
			"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let mut interpreter = Interpreter::new(&program);
		interpreter.run().unwrap();
		expect![[r#"
    var 1..1 ∪ 3..3 ∪ 5..5: _X_INTRODUCED_0 :: output_var;
    var int: _X_INTRODUCED_1 :: output_var; % defined by group 1
    var int: _X_INTRODUCED_2 :: output_var; % defined by group 1
    var int: _X_INTRODUCED_3 :: output_var; % defined by group 1

    % defining group 1
    constraint foo(_X_INTRODUCED_0, [_X_INTRODUCED_1, _X_INTRODUCED_2, _X_INTRODUCED_3]);

    solve satisfy;
"#]]
		.assert_eq(&interpreter.nanozinc_mut().print(&program));
	}

	#[test]
	fn test_abort() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"annotation mzn_forward_annotations;
test abort(string: msg);
function int: foo() = let {
  constraint abort("This is an abort message");
} in 1;
any: x = foo();
			"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let mut interpreter = Interpreter::with_output(&program, MemoryStreams::default());
		let error = interpreter.run().unwrap_err();
		assert_eq!(
			error.kind,
			RuntimeErrorKind::Abort("This is an abort message".into())
		);
		assert_eq!(interpreter.state, InterpreterState::Aborted);
		assert_eq!(
			interpreter.set_input("anything", Value::from(1)),
			Err(crate::InputBindingError::ExecutionStarted)
		);
		assert_eq!(
			error
				.stack_trace
				.iter()
				.map(ToString::to_string)
				.collect::<Vec<_>>(),
			vec!["<unnamed file>:4.14-47", "<unnamed file>:6.10-15"]
		);
		assert_eq!(
			interpreter.run().unwrap_err().kind,
			RuntimeErrorKind::AlreadyAborted
		);
		assert_eq!(
			interpreter.step().unwrap_err().kind,
			RuntimeErrorKind::AlreadyAborted
		);
		assert_eq!(
			interpreter
				.eval(program.main_entry_point, &[])
				.unwrap_err()
				.kind,
			RuntimeErrorKind::AlreadyAborted
		);
		expect![[r#"
    MemoryStreams {
        stdout: "",
        stderr: "",
    }
"#]]
		.assert_debug_eq(&interpreter.output());
	}

	#[test]
	fn eval_failure_aborts_interpreter() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"annotation mzn_forward_annotations;
 test abort(string: msg);
 function int: foo() = let { constraint abort("failed"); } in 1;
 any: x = foo();"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let function = program
			.functions
			.iter()
			.find(|(_, f)| program.strings[f.name] == "foo")
			.unwrap()
			.0;
		let mut interpreter = Interpreter::with_output(&program, MemoryStreams::default());
		let error = interpreter.eval(function, &[]).unwrap_err();
		assert_eq!(error.kind, RuntimeErrorKind::Abort("failed".into()));
		assert_eq!(interpreter.state, InterpreterState::Aborted);
		assert_eq!(
			interpreter.eval(function, &[]).unwrap_err().kind,
			RuntimeErrorKind::AlreadyAborted
		);
	}

	#[test]
	fn builtin_errors_preserve_kind() {
		let program = value_test_program();
		let mut interpreter = Interpreter::new(&program);
		let error = crate::builtin::eval_builtin(
			&mut interpreter,
			shackle_ir::Builtin::DivInt {
				dividend: 1.into(),
				divisor: 0.into(),
			},
		)
		.unwrap_err();
		assert!(matches!(error, RuntimeErrorKind::Arithmetic(_)));
		let error = crate::builtin::eval_builtin(
			&mut interpreter,
			shackle_ir::Builtin::UniformInt {
				lower: 2.into(),
				upper: 1.into(),
			},
		)
		.unwrap_err();
		assert!(matches!(error, RuntimeErrorKind::InvalidDistribution(_)));
	}

	#[test]
	fn warning_uses_diagnostic_stream() {
		let program = value_test_program();
		let mut interpreter = Interpreter::with_output(&program, MemoryStreams::default());
		let result = crate::builtin::eval_builtin(
			&mut interpreter,
			shackle_ir::Builtin::Warn {
				kind: Value::from("warning"),
				message: Value::from("careful"),
			},
		);
		assert_eq!(result.unwrap(), true.into());
		expect![[r#"
    MemoryStreams {
        stdout: "",
        stderr: "Warning: careful\n",
    }
"#]]
		.assert_debug_eq(&interpreter.output());
	}

	#[test]
	fn test_interpreter_solve_item() {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = r#"
			annotation 'output';
			annotation foo(var int: x);
			var int: x;
			solve :: foo(x) minimize x;
			"#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let mut interpreter = Interpreter::new(&program);
		interpreter.run().unwrap();
		expect![[r#"
    var int: _X_INTRODUCED_0 :: output_var;

    solve :: foo(_X_INTRODUCED_0) minimize _X_INTRODUCED_0;
"#]]
		.assert_eq(&interpreter.nanozinc_mut().print(&program));
	}

	#[test]
	fn test_interpreter_5() {
		let mut db = CompilerDatabase::default();
		let source = r#""#;
		let model_file = InlineModelFile::new(&db, source.to_owned(), InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![model_file]);
		let program = shackle_ir::Program::lower_from_mir(&db);
		let mut interpreter = Interpreter::new(&program);
		let absent = Value::from_iter([Value::from(0), Value::from(0)]);
		let opt_inputs = [
			"mzn_absent_zero",
			"mzn_min_version_required",
			"mzn_max_version_required",
			"mzn_opt_only_range_domains",
			"mzn_opt_annotate_defines_var",
			"mzn_opt_annotate_computed_domains",
			"mzn_ignore_symmetry_breaking_constraints",
			"mzn_ignore_redundant_constraints",
			"mzn_half_reify_clause",
			"mzn_opt_eager_linear_aggregation",
		];
		for input in opt_inputs {
			interpreter.set_input(input, absent.clone()).unwrap();
		}
		interpreter.run().unwrap();
		expect![[r#"
    solve satisfy;
"#]]
		.assert_eq(&interpreter.nanozinc_mut().print(&program));
	}
}

#[cfg(test)]
mod delayed_tests;

#[cfg(test)]
mod fznso_library_tests;
