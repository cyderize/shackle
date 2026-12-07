//! Explicitly enabled end-to-end tests against a real native solver.
#![cfg(all(feature = "fznso", not(target_family = "wasm")))]
use shackle::{CompileTarget, Message, Model, Solver, Status, Value};
use shackle_syntax::InputLang;
use std::{cell::RefCell, path::PathBuf};

fn library_path() -> PathBuf {
	std::env::var_os("SHACKLE_FZNSO_LIBRARY")
		.expect("set SHACKLE_FZNSO_LIBRARY to a trusted FZnSO library path")
		.into()
}

fn solver() -> Solver {
	// SAFETY: the explicit integration-test environment selects our trusted solver.
	unsafe { Solver::from_fznso_library(library_path()) }.unwrap()
}

fn supports_decision(ty: fznso::Type) -> bool {
	// SAFETY: the explicit integration-test environment selects a trusted solver
	// that provides the decision type array for the lifetime of the library.
	unsafe {
		let library = fznso::Library::new(library_path()).unwrap();
		let types = library.decision_types();
		(0..types.len).any(|i| *types.types.add(i) == ty)
	}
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
	program_solutions(program(source))
}

fn program_solutions(
	mut program: shackle::Program,
) -> (Status, Vec<std::collections::BTreeMap<String, Value>>) {
	let solutions = RefCell::new(Vec::new());
	let status = program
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
fn integer_search_respects_variable_and_value_order() {
	for (choice, expected) in [("indomain_min", [3, 2, 1]), ("indomain_max", [1, 2, 3])] {
		let source = format!(
			"array[0..1] of var 1..3: xs; constraint xs[0] + xs[1] = 4; solve :: int_search([xs[1], xs[0]], input_order, {choice}, complete) satisfy;"
		);
		let (status, results) = program_solutions(program(&source).with_all_solutions(true));
		assert_eq!(status, Status::AllSolutions);
		let actual: Vec<_> = results
			.iter()
			.map(|result| {
				let Value::Array(xs) = &result["xs"] else {
					panic!("expected array")
				};
				xs.iter().next().unwrap().1.clone()
			})
			.collect();
		assert_eq!(actual, expected.map(Value::Integer));
	}
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn nested_sequential_search_preserves_mixed_brancher_order() {
	let (status, results) = program_solutions(
		program(
			r#"
		var bool: b;
		var 1..2: x;
		solve :: seq_search([
			bool_search([b], input_order, indomain_max, complete),
			seq_search([int_search([x], input_order, indomain_min, complete)])
		]) satisfy;
	"#,
		)
		.with_all_solutions(true),
	);
	assert_eq!(status, Status::AllSolutions);
	let actual: Vec<_> = results
		.iter()
		.map(|r| (r["b"].clone(), r["x"].clone()))
		.collect();
	assert_eq!(
		actual,
		[(true, 1), (true, 2), (false, 1), (false, 2)]
			.map(|(b, x)| (Value::Boolean(b), Value::Integer(x)))
	);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn typed_boolean_and_integer_warm_starts_are_posted_as_advice() {
	let (_, results) = solutions(
		r#"
		var bool: b;
		var 1..3: x;
		solve :: seq_search([
			warm_start_array([warm_start([b], [true]), warm_start([x], [2])]),
			bool_search([b], input_order, indomain_min, complete),
			int_search([x], input_order, indomain_min, complete)
		]) satisfy;
	"#,
	);
	assert_eq!(results.len(), 1);
	assert!(matches!(results[0]["b"], Value::Boolean(_)));
	assert!(matches!(results[0]["x"], Value::Integer(1..=3)));
	// Annotations are advice and have no capability descriptors. Opt into
	// preference assertions for a backend that implements these annotations.
	if std::env::var_os("SHACKLE_FZNSO_EXPECT_WARM_START").is_some() {
		assert_eq!(results[0]["b"], Value::Boolean(true));
		assert_eq!(results[0]["x"], Value::Integer(2));
	}
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn optimisation_accepts_unknown_annotations_and_search_only_decisions() {
	let (status, results) = solutions(
		r#"
		annotation shackle_backend_hint(bool: enabled, array[int] of bool: mask, int: n);
		var bool: hidden :: no_output;
		var 1..3: x;
		solve :: shackle_backend_hint(true, [false, true], 1) :: seq_search([
			bool_search([hidden], input_order, indomain_max, complete),
			int_search([x], input_order, indomain_min, complete)
		]) maximize x;
	"#,
	);
	assert_eq!(status, Status::Optimal);
	assert_eq!(results.last().unwrap()["x"], Value::Integer(3));
	assert!(
		results
			.iter()
			.all(|r| r.len() == 1 && !r.contains_key("hidden"))
	);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn free_search_keeps_annotations_as_advice_and_can_enumerate() {
	let (status, results) = program_solutions(
		program(
			"var 1..3: x; solve :: int_search([x], input_order, indomain_max, complete) satisfy;",
		)
		.with_free_search(true)
		.with_all_solutions(true),
	);
	assert_eq!(status, Status::AllSolutions);
	let mut xs: Vec<_> = results.iter().map(|r| r["x"].to_string()).collect();
	xs.sort();
	assert_eq!(xs, ["1", "2", "3"]);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn all_solutions_enumerates_satisfaction_and_optimal_ties() {
	let values = RefCell::new(Vec::new());
	let status = program(
		"var 1..3: x; constraint let { var 1..2: auxiliary; } in auxiliary >= 1; solve satisfy;",
	)
	.with_all_solutions(true)
	.run(|message| {
		match message {
			Message::Solution { assignments, .. } => {
				values.borrow_mut().push(assignments["x"].clone())
			}
			Message::Statistic(_) => panic!("statistics were not requested"),
			_ => {}
		}
		Ok(())
	})
	.unwrap();
	assert_eq!(status, Status::AllSolutions);
	let mut values = values.into_inner();
	values.sort_by_key(|v| v.to_string());
	assert_eq!(
		values,
		[Value::Integer(1), Value::Integer(2), Value::Integer(3)]
	);

	let best = RefCell::new(std::collections::BTreeSet::new());
	let status = program("var 1..2: x; var 1..2: y; solve maximize x;")
		.with_all_solutions(true)
		.run(|message| {
			if let Message::Solution { assignments, .. } = message {
				if assignments["x"] == Value::Integer(2) {
					best.borrow_mut().insert(assignments["y"].to_string());
				}
			}
			Ok(())
		})
		.unwrap();
	assert_eq!(status, Status::Optimal);
	assert_eq!(
		best.into_inner(),
		["1".to_owned(), "2".to_owned()].into_iter().collect()
	);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn statistics_surround_solutions_and_include_final_solver_counters() {
	let events = RefCell::new(Vec::new());
	let final_stats = RefCell::new(std::collections::BTreeMap::new());
	let status = program("var 1..3: x; solve satisfy;")
		.with_all_solutions(true)
		.with_statistics(true)
		.run(|message| {
			match message {
				Message::Statistic(stats) => {
					events.borrow_mut().push('T');
					*final_stats.borrow_mut() = stats
						.iter()
						.map(|(n, v)| (n.to_string(), v.clone()))
						.collect();
				}
				Message::Solution { .. } => events.borrow_mut().push('S'),
				_ => {}
			}
			Ok(())
		})
		.unwrap();
	assert_eq!(status, Status::AllSolutions);
	assert_eq!(*events.borrow(), ['T', 'S', 'T', 'S', 'T', 'S', 'T']);
	let stats = final_stats.borrow();
	assert_eq!(stats["solutions"].as_i64(), Some(3));
	assert!(stats["solve_time"].as_f64().unwrap() >= 0.0);
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn infeasible_and_interrupted_searches_still_report_final_statistics() {
	for (source, interrupted) in [
		(
			"var 1..2: x; var 1..2: y; constraint x < y; constraint y < x; solve satisfy;",
			false,
		),
		("var 1..1000000: x; solve satisfy;", true),
	] {
		let mut p = program(source)
			.with_statistics(true)
			.with_all_solutions(true);
		if interrupted {
			p = p.with_time_limit(std::time::Duration::from_millis(1));
		}
		let final_stats = RefCell::new(Vec::new());
		let status = p
			.run(|message| {
				if let Message::Statistic(stats) = message {
					*final_stats.borrow_mut() = stats
						.iter()
						.map(|(n, v)| (n.to_string(), v.clone()))
						.collect();
				}
				Ok(())
			})
			.unwrap();
		if interrupted {
			assert!(matches!(status, Status::Satisfied | Status::Unknown));
		} else {
			assert_eq!(status, Status::Infeasible);
		}
		assert!(
			final_stats
				.borrow()
				.iter()
				.any(|(name, _)| name == "solve_time")
		);
	}
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn statistics_callback_errors_cancel_the_worker() {
	let err = program("var 1..1000000: x; solve satisfy;")
		.with_all_solutions(true)
		.with_statistics(true)
		.run(|message| {
			if matches!(message, Message::Statistic(_)) {
				return Err(shackle::Error::Solver {
					message: "statistics callback stopped".into(),
				});
			}
			Ok(())
		})
		.unwrap_err();
	assert!(err.to_string().contains("statistics callback stopped"));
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
fn float_decisions_follow_solver_capabilities() {
	let float = fznso::Type::new(fznso::TypeBase::FznsoTypeBaseFloat).decision(true);
	if !supports_decision(float) {
		let error = program("var 0.0..1.0: x; solve satisfy;")
			.run(|_| Ok(()))
			.unwrap_err();
		assert!(
			error
				.to_string()
				.contains("does not support decision type var float"),
			"{error}"
		);
		return;
	}

	let (status, results) = solutions(
		"array[1..2] of var 0.0..4.0: xs;
		constraint xs[1] = 0.5;
		constraint float_lin_le([-1.0, -2.0], xs, -3.0);
		solve :: float_search(xs, 0.000001, input_order, indomain_split, complete) minimize xs[2];",
	);
	assert_eq!(status, Status::Optimal);
	let Value::Array(xs) = &results.last().unwrap()["xs"] else {
		panic!("expected a float array");
	};
	for ((_, value), expected) in xs.iter().zip([0.5, 1.25]) {
		let Value::Float(actual) = value else {
			panic!("expected a float");
		};
		assert!((actual - expected).abs() < 1e-6, "{actual} != {expected}");
	}
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn disjoint_float_domains_are_enforced_by_the_solver() {
	let float = fznso::Type::new(fznso::TypeBase::FznsoTypeBaseFloat).decision(true);
	if !supports_decision(float) {
		return;
	}

	for (target, feasible) in [(3.0, true), (2.0, false)] {
		let source = format!(
			"set of float: allowed_values = 0.0..1.0 union 3.0..4.0;
			var allowed_values: x;
			constraint float_lin_eq([1.0], [x], {target:.1});
			solve satisfy;"
		);
		let (status, results) = solutions(&source);
		if feasible {
			assert_eq!(results[0]["x"], Value::Float(target));
		} else {
			assert_eq!(status, Status::Infeasible);
			assert!(results.is_empty());
		}
	}
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn unrestricted_and_one_sided_float_domains_can_be_constrained() {
	let float = fznso::Type::new(fznso::TypeBase::FznsoTypeBaseFloat).decision(true);
	if !supports_decision(float) {
		return;
	}

	let (_, results) = solutions(
		"var float: x;
		var -infinity..1.0: y;
		var 0.0..infinity: z;
		constraint float_lin_eq([1.0], [x], -1.5);
		constraint float_lin_eq([1.0], [y], -0.5);
		constraint float_lin_eq([1.0], [z], 2.5);
		solve satisfy;",
	);
	assert_eq!(results[0]["x"], Value::Float(-1.5));
	assert_eq!(results[0]["y"], Value::Float(-0.5));
	assert_eq!(results[0]["z"], Value::Float(2.5));
}

#[test]
#[ignore = "requires SHACKLE_FZNSO_LIBRARY and MZN_STDLIB_DIR"]
fn integer_set_decisions_follow_solver_capabilities() {
	let set = fznso::Type::new(fznso::TypeBase::FznsoTypeBaseInt)
		.decision(true)
		.set(true);
	if !supports_decision(set) {
		let error = program("var set of 1..5: s; solve satisfy;")
			.run(|_| Ok(()))
			.unwrap_err();
		assert!(
			error
				.to_string()
				.contains("does not support decision type var set of int"),
			"{error}"
		);
		return;
	}

	let (_, results) = solutions(
		"set of int: allowed = {1, 3, 5};
		var set of allowed: s;
		var 3..4: member;
		constraint member in s;
		constraint s subset {1, 3, 4};
		constraint card(s) = 2;
		solve :: set_search([s], input_order, indomain_min, complete) satisfy;",
	);
	assert_eq!(
		results[0]["s"],
		Value::Set([1..=1, 3..=3].into_iter().collect())
	);
	assert_eq!(results[0]["member"], Value::Integer(3));

	let (_, results) =
		solutions("set of int: allowed = {}; var set of allowed: empty; solve satisfy;");
	assert_eq!(
		results[0]["empty"],
		Value::Set(std::iter::empty::<std::ops::RangeInclusive<i64>>().collect())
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
