//! Complete native calls and expand unsupported decompositions before posting.
use rustc_hash::FxHashSet;
use shackle_runtime::{Interpreter, RuntimeErrorKind};

use super::{Capabilities, dispatch, error, model::Adapter, runtime_error};
use crate::Result;

/// Returns no adapter when a decomposition proves the model inconsistent.
pub(super) fn prepare(
	interpreter: &mut Interpreter<'_>,
	ir: &shackle_ir::Program,
	caps: &Capabilities,
) -> Result<Option<Adapter>> {
	let mut seen = FxHashSet::default();
	loop {
		if let Err(err) = interpreter.finalise_enabled_propagation() {
			if matches!(err.kind, RuntimeErrorKind::ConstraintFalse) {
				return Ok(None);
			}
			return Err(runtime_error(err));
		}
		interpreter
			.nanozinc_mut()
			.complete_delayed_constraints(|call| dispatch::signature(caps, ir, call).is_some());
		if interpreter
			.nanozinc()
			.delayed_constraints_snapshot()
			.is_empty()
		{
			break;
		}
		// Keep owned text, not historical Values that would retain obsolete
		// variable/definition roots. Compare whole models, including domains and
		// completed leaves: equal constraint counts alone do not show a loop.
		let state = interpreter.nanozinc_mut().print(ir);
		if !seen.insert(state) {
			return Err(error(
				"FZnSO decomposition repeated the same NanoZinc model; check for a recursive fallback",
			));
		}
		if let Err(err) = interpreter.evaluate_delayed_constraints() {
			if matches!(err.kind, RuntimeErrorKind::ConstraintFalse) {
				return Ok(None);
			}
			return Err(runtime_error(err));
		}
	}
	let adapter = Adapter::new(interpreter.nanozinc(), ir, caps)?;
	adapter.validate(caps)?;
	Ok(Some(adapter))
}

#[cfg(test)]
mod tests {
	use super::*;
	use fznso::{Model as _, Type, TypeBase};
	use shackle_hir::{
		CompilerDatabase,
		db::Setter,
		input::{CompilerSettings, InlineModelFile, InputFiles, InputLang},
	};

	fn program(source: &str) -> shackle_ir::Program {
		let mut db = CompilerDatabase::default();
		let _ = CompilerSettings::get(&db)
			.set_ignore_stdlib(&mut db)
			.to(true);
		let source = format!(
			"annotation output; annotation promise_total; annotation mzn_delayed; annotation mzn_forward_annotations; bool: mzn_root = true; test abort(string); {source}"
		);
		let file = InlineModelFile::new(&db, source, InputLang::MiniZinc).into();
		let _ = InputFiles::get(&db).set_files(&mut db).to(vec![file]);
		assert!(shackle_hir::all_errors(&db).is_empty());
		shackle_ir::Program::lower_from_mir(&db)
	}

	fn caps(native_global: bool) -> Capabilities {
		let vb = Type::new(TypeBase::FznsoTypeBaseBool).decision(true);
		let mut caps = Capabilities {
			decisions: vec![vb],
			constraints: vec![("leaf".into(), vec![vb])],
			..Default::default()
		};
		if native_global {
			caps.constraints.push(("global".into(), vec![vb]));
		}
		caps
	}

	#[test]
	fn propagation_disposes_of_an_entailed_call_emitted_by_a_delayed_body() {
		let ir = program(
			r#"
			predicate fzn_int_lin_le(list of int: a, list of var int: xs, int: b)
				:: mzn_delayed = abort("missing native linear inequality");
			predicate limit(var int: x) :: mzn_delayed = fzn_int_lin_le([1], [x], 4);
			var {1, 2, 3, 4, 5}: x :: output;
			constraint limit(x);
			"#,
		);
		let caps = Capabilities {
			decisions: vec![Type::new(TypeBase::FznsoTypeBaseInt).decision(true)],
			..Default::default()
		};

		let mut unoptimised = Interpreter::new(&ir);
		unoptimised.run().unwrap();
		let error = prepare(&mut unoptimised, &ir, &caps).err().unwrap();
		assert!(
			error
				.to_string()
				.contains("missing native linear inequality")
		);

		let mut optimised = Interpreter::new(&ir);
		optimised.enable_propagation();
		optimised.run().unwrap();
		let adapter = prepare(&mut optimised, &ir, &caps).unwrap().unwrap();
		assert_eq!(adapter.model.constraint_len(), 0);
		assert_eq!(adapter.model.decision_len(), 1);
		let x = &adapter.solution_variables[0].variable;
		let shackle_runtime::DataView::IntVar(x) = x.deref() else {
			panic!("expected an integer solution variable");
		};
		assert_eq!(x.domain().unwrap().as_int_set().upper_bound(), 4.into());
	}

	#[test]
	fn same_ir_selects_native_or_multiple_rounds_of_shared_fallback() {
		let ir = program(
			r#"
			predicate fzn_leaf(var bool: x) :: mzn_delayed = abort("leaf unsupported");
			predicate fzn_second(var bool: x) :: mzn_delayed = fzn_leaf(x);
			predicate fzn_global(var bool: x) :: mzn_delayed = fzn_second(x);
			function var bool: make() :: promise_total = let {
				var bool: x; constraint fzn_global(x);
			} in x;
			var bool: x :: output = make();
		"#,
		);
		for native in [false, true] {
			let mut i = Interpreter::new(&ir);
			i.run().unwrap();
			let adapter = prepare(&mut i, &ir, &caps(native)).unwrap().unwrap();
			assert!(i.nanozinc().delayed_constraints_snapshot().is_empty());
			assert_eq!(adapter.solution_variables.len(), 1);
			let names: Vec<_> = adapter
				.model
				.constraints()
				.map(|c| c.ident().to_owned())
				.collect();
			assert_eq!(names, [if native { "global" } else { "leaf" }]);
		}
	}

	#[test]
	fn root_fallback_posts_each_constraint_once_and_exposes_only_model_decisions() {
		use shackle_ir::{Expression, FreshVariable, Instruction};

		let mut ir = program(
			r#"
			function var bool: forall(array[int] of var bool: xs);
			predicate fzn_leaf(var bool: x);
			predicate fzn_expand(var bool: x) :: mzn_delayed = let {
				var bool: y; constraint fzn_leaf(x); constraint fzn_leaf(y);
			} in true;
			var bool: x :: output;
			constraint fzn_expand(x);
		"#,
		);
		let (_, expand) = ir
			.functions
			.iter_mut()
			.find(|(_, f)| ir.strings[f.name] == "fzn_expand_root")
			.unwrap();
		let is_defined = expand
			.body
			.iter_mut()
			.find_map(|(_, instruction)| match instruction {
				Instruction::Assign {
					expression: Expression::FreshVariable(FreshVariable::VarBool { is_defined }),
					..
				} => Some(is_defined),
				_ => None,
			})
			.unwrap();
		*is_defined = true;

		let mut i = Interpreter::new(&ir);
		i.run().unwrap();
		let adapter = prepare(&mut i, &ir, &caps(false)).unwrap().unwrap();
		assert_eq!(adapter.model.constraint_len(), 2);
		assert_eq!(adapter.model.decision_len(), 2);
		assert_eq!(adapter.solution_variables.len(), 1);
	}

	#[test]
	fn false_and_unsupported_primitive_decompositions_preserve_their_meaning() {
		for (body, infeasible) in [("false", true), ("abort(\"primitive unsupported\")", false)] {
			let ir = program(&format!(
				"predicate fzn_failure(var bool: x) :: mzn_delayed = {body}; var bool: x :: output; constraint fzn_failure(x);"
			));
			let mut i = Interpreter::new(&ir);
			i.run().unwrap();
			if infeasible {
				assert!(prepare(&mut i, &ir, &caps(false)).unwrap().is_none());
			} else {
				let err = prepare(&mut i, &ir, &caps(false))
					.err()
					.unwrap()
					.to_string();
				assert!(err.contains("primitive unsupported"), "{err}");
				assert!(err.contains("at <unnamed file>"), "{err}");
			}
		}
	}

	#[test]
	fn exact_model_repetition_reports_a_recursive_fallback() {
		use shackle_ir::{Call, CallType, Expression, Identifier, Instruction, Literal, SlotId};
		let mut ir = program(
			"predicate fzn_repeat(var bool: x) :: mzn_delayed = false; var bool: x :: output; constraint fzn_repeat(x);",
		);
		let id = ir
			.functions
			.iter()
			.find(|(_, f)| ir.strings[f.name] == "fzn_repeat_root")
			.unwrap()
			.0;
		let first = ir.functions[id].body.keys().next().unwrap();
		ir.functions[id].body[first] = Instruction::Constraint {
			expression: Expression::Call(Call {
				function: id,
				kind: CallType::Delayed,
				arguments: vec![shackle_ir::Value::Literal(Literal::Identifier(
					Identifier::Slot(SlotId::Relative(std::num::NonZeroU32::new(1).unwrap())),
				))],
				annotations: vec![],
				forward_annotations: false,
			}),
		};
		let mut i = Interpreter::new(&ir);
		i.run().unwrap();
		let err = prepare(&mut i, &ir, &caps(false))
			.err()
			.unwrap()
			.to_string();
		assert!(err.contains("recursive fallback"), "{err}");
	}
}

#[cfg(test)]
mod native_tests {
	use crate::{
		CompileTarget, Model, Solver,
		fznso::{Capabilities, apply_assignments},
	};
	use fznso::{Model as _, OwnedValue, Solution as _, Solver as _};
	use shackle_runtime::Interpreter;
	use std::path::PathBuf;

	#[test]
	#[ignore = "requires trusted SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
	fn native_and_withheld_global_solve_the_same_compiled_ir() {
		let path = PathBuf::from(
			std::env::var_os("SHACKLE_FZNSO_LIBRARY").expect("set SHACKLE_FZNSO_LIBRARY"),
		);
		// SAFETY: the integration-test environment selects a trusted local solver.
		let solver = unsafe { Solver::from_fznso_library(path) }.unwrap();
		let library = solver.library.as_ref().unwrap();
		let mut model = Model::from_string(
			r#"
			include "all_different.mzn";
			array[1..3] of var 1..3: xs;
			constraint all_different(xs);
			constraint xs[1] = 3;
			constraint xs[2] = 1;
			solve satisfy;
		"#
			.into(),
			shackle_syntax::InputLang::MiniZinc,
		);
		model.set_target(CompileTarget::NanoZinc);
		model.set_globals_directory(std::env::var_os("SHACKLE_FZNSO_MZNLIB").map(PathBuf::from));
		let program = model.compile(&solver).unwrap();
		let ir = shackle_ir::Program::lower_from_mir(&program.db);
		for native in [true, false] {
			let mut caps = Capabilities::read(library).unwrap();
			assert!(
				caps.constraints
					.iter()
					.any(|(name, _)| name == "int_all_different")
			);
			if !native {
				caps.constraints
					.retain(|(name, _)| name != "int_all_different");
			}
			let mut interpreter = Interpreter::new(&ir);
			program.bind_runtime_inputs(&ir, &mut interpreter).unwrap();
			interpreter.eval(ir.main_entry_point, &[]).unwrap();
			let adapter = super::prepare(&mut interpreter, &ir, &caps)
				.unwrap()
				.unwrap();
			assert_eq!(
				adapter
					.model
					.constraints()
					.any(|c| c.ident() == "int_all_different"),
				native
			);
			let indices: Vec<_> = adapter
				.solution_variables
				.iter()
				.map(|v| v.decision.0)
				.collect();
			let mut assignments = Vec::new();
			let mut solution = |s: &fznso::DynSolution<'_>| {
				assignments.push(
					indices
						.iter()
						.map(|&index| OwnedValue::from(s.value(index)))
						.collect::<Vec<_>>(),
				);
			};
			let mut message = |_: &str, _: fznso::Value<'_>| {};
			let stop = || false;
			let status = library.create_solver().run(
				&adapter.model,
				&mut solution,
				Some(&mut message),
				Some(&stop),
			);
			assert!(!matches!(status, fznso::Status::Error(_)), "{status:?}");
			assert_eq!(assignments.len(), 1);
			apply_assignments(&adapter.solution_variables, &assignments[0]).unwrap();
			interpreter.eval(ir.output_entry_point, &[]).unwrap();
			let values = interpreter.get_output("xs").unwrap();
			let xs: Vec<i64> = values
				.as_seq()
				.iter()
				.map(|v| v.try_into().unwrap())
				.collect();
			assert_eq!(xs, [3, 1, 2]);
		}
	}
}
