//! Explicitly enabled end-to-end tests against a real native solver.
#![cfg(all(feature = "fznso", not(target_family = "wasm")))]
use shackle::{CompileTarget, Message, Model, Solver, Status, Value};
use shackle_syntax::InputLang;
use std::{cell::RefCell, path::PathBuf};

fn solver() -> Solver {
	let path = std::env::var_os("SHACKLE_FZNSO_LIBRARY")
		.expect("set SHACKLE_FZNSO_LIBRARY to a trusted FZnSO library path");
	// SAFETY: the explicit integration-test environment selects our trusted solver.
	unsafe { Solver::from_fznso_library(PathBuf::from(path)) }.unwrap()
}

fn program(source: &str) -> shackle::Program {
	let mut model = Model::from_string(source.into(), InputLang::MiniZinc);
	model.set_target(CompileTarget::NanoZinc);
	if let Some(directory) = std::env::var_os("SHACKLE_FZNSO_MZNLIB") {
		model.set_globals_directory(Some(PathBuf::from(directory)));
	}
	model.compile(&solver()).unwrap()
}

fn solutions(source: &str) -> (Status, Vec<std::collections::BTreeMap<String, Value>>) {
	let solutions = RefCell::new(Vec::new());
	let status = program(source)
		.run(|message| {
			if let Message::Solution {
				assignments,
				sections,
			} = message
			{
				assert!(sections.is_empty());
				solutions.borrow_mut().push(
					assignments
						.iter()
						.map(|(name, value)| (name.to_string(), value.clone()))
						.collect(),
				);
			}
			Ok(())
		})
		.unwrap();
	(status, solutions.into_inner())
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn scalar_reification_and_repeated_runs() {
	let mut p =
		program("var 1..5: x; var bool: b; constraint b <-> (x = 3); constraint b; solve satisfy;");
	for _ in 0..2 {
		let seen = RefCell::new(0);
		assert_eq!(
			p.run(|message| {
				if let Message::Solution { assignments, .. } = message {
					assert_eq!(assignments["x"], Value::Integer(3));
					assert_eq!(assignments["b"], Value::Boolean(true));
					*seen.borrow_mut() += 1;
				}
				Ok(())
			})
			.unwrap(),
			Status::Satisfied
		);
		assert_eq!(*seen.borrow(), 1);
	}
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn optimisation_and_unsatisfiability() {
	let (status, results) = solutions(
		"var 1..5: x; constraint x >= 2; int: derived :: output :: output_only = fix(x) + 1; solve maximize x;",
	);
	assert_eq!(status, Status::Optimal);
	assert_eq!(results.last().unwrap()["x"], Value::Integer(5));
	for solution in &results {
		let Value::Integer(x) = solution["x"] else {
			panic!("expected integer");
		};
		assert_eq!(solution["derived"], Value::Integer(x + 1));
	}
	for source in [
		"var 1..2: x; constraint x = 1; constraint x = 2; solve satisfy;",
		"constraint false; solve satisfy;",
	] {
		let (status, results) = solutions(source);
		assert_eq!(status, Status::Infeasible);
		assert!(results.is_empty());
	}
	let (_, results) = solutions("solve satisfy;");
	assert_eq!(results.len(), 1);
	assert!(results[0].is_empty());
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn arrays_elements_bool_channels_and_globals() {
	let (_, results) = solutions(
		"include \"all_different.mzn\"; array[0..2] of var 1..3: xs; var 0..2: i; var bool: b; constraint all_different(xs); constraint xs[0] = 3; constraint xs[i] = 3; constraint bool2int(b) = i; solve satisfy;",
	);
	let last = results.last().unwrap();
	assert_eq!(last["i"], Value::Integer(0));
	assert_eq!(last["b"], Value::Boolean(false));
	let Value::Array(array) = &last["xs"] else {
		panic!("expected array");
	};
	assert_eq!(array.iter().next().unwrap().0, vec![Value::Integer(0)]);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn structured_output_and_output_entrypoint() {
	let (_, results) = solutions(
		"enum E = {red, blue}; var E: colour; var 1..3: x; constraint colour = blue; constraint x = 2; int: derived :: output :: output_only = fix(x) + 1; solve satisfy;",
	);
	let last = results.last().unwrap();
	assert_eq!(last["x"], Value::Integer(2));
	assert_eq!(last["colour"].to_string(), "blue");
	assert_eq!(last["derived"], Value::Integer(3));
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn returned_values_and_hidden_output_dependencies_receive_solutions() {
	let (_, results) = solutions(
		r#"
		var 1..4: hidden :: no_output;
		var 1..4: visible :: output = let {
			var -4..-1: auxiliary;
			constraint auxiliary = -hidden;
		} in -auxiliary;
		function int: read_hidden() = fix(hidden);
		int: derived :: output :: output_only = read_hidden() + 7;
		constraint hidden = 3;
		solve satisfy;
	"#,
	);
	let last = results.last().unwrap();
	assert_eq!(last.len(), 2);
	assert_eq!(last["visible"], Value::Integer(3));
	assert_eq!(last["derived"], Value::Integer(10));
	assert!(!last.contains_key("hidden"));
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn a_model_without_requested_solution_variables_can_still_solve() {
	let (_, results) =
		solutions("var 1..4: hidden :: no_output; constraint hidden = 3; solve satisfy;");
	assert_eq!(results.len(), 1);
	assert!(results[0].is_empty());
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn callback_error_cancels_and_preserves_error() {
	let error = program("var 1..100: x; solve maximize x;")
		.run(|_| {
			Err(shackle::Error::Solver {
				message: "callback stopped".into(),
			})
		})
		.unwrap_err();
	assert!(error.to_string().contains("callback stopped"));
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn unsupported_models_report_errors() {
	let error = program("var float: x; solve satisfy;")
		.run(|_| Ok(()))
		.unwrap_err();
	assert!(
		error.to_string().contains("only Boolean and integer"),
		"{error}"
	);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn binds_both_data_formats_and_reports_output_errors() {
	let dir = tempfile::tempdir().unwrap();
	for (file, data, expected) in [
		("input.dzn", "n = 2;", 3),
		("input.json", r#"{"n": 2, "o": 3}"#, 5),
	] {
		let path = dir.path().join(file);
		std::fs::write(&path, data).unwrap();
		let mut p = program(
			"int: n; opt int: o; var 1..5: x; constraint x = n; int: derived :: output :: output_only = fix(x) + if occurs(o) then deopt(o) else 1 endif; solve satisfy;",
		);
		p.add_data_files([path.as_path()].into_iter()).unwrap();
		let seen = RefCell::new(0);
		p.run(|message| {
			if let Message::Solution { assignments, .. } = message {
				assert_eq!(assignments["derived"], Value::Integer(expected));
				*seen.borrow_mut() += 1;
			}
			Ok(())
		})
		.unwrap();
		assert_eq!(*seen.borrow(), 1);
	}
	let error = program("var 1..3: x; constraint x = 2; int: broken :: output :: output_only = 1 div (fix(x) - 2); solve satisfy;").run(|_| Ok(())).unwrap_err();
	let message = error.to_string();
	assert!(
		message.contains("Constraint evaluated to false"),
		"{message}"
	);
	assert!(message.contains("at <unnamed file>"), "{message}");
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn callback_unwind_cancels_the_solver() {
	let mut p = program("var 1..100: x; solve maximize x;");
	let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
		let _ = p.run(|_| panic!("callback panicked"));
	}));
	assert!(result.is_err());
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn unrestricted_integer_domains_are_passed_to_the_solver() {
	let (status, results) = solutions("var int: x; solve satisfy;");
	assert_eq!(status, Status::Satisfied);
	assert_eq!(results.len(), 1);
	assert!(matches!(results[0]["x"], Value::Integer(_)));
}
