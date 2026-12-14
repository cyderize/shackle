//! Compiler/runtime checks of the solver-independent FZnSO MiniZinc library.
use std::{fs, path::PathBuf};

use shackle_hir::{
	CompilerDatabase,
	db::Setter,
	input::{CompilerSettings, InlineModelFile, InputFiles, InputLang},
};

use crate::{Interpreter, Value};

fn share() -> PathBuf {
	PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../share/minizinc")
}

fn database(source: String) -> CompilerDatabase {
	let mut db = CompilerDatabase::default();
	let settings = CompilerSettings::get(&db);
	let _ = settings.set_stdlib_directory(&mut db).to(Some(share()));
	let _ = settings.set_use_fznso_libraries(&mut db).to(true);
	let file = InlineModelFile::new(&db, source, InputLang::MiniZinc).into();
	let _ = InputFiles::get(&db).set_files(&mut db).to(vec![file]);
	let errors = shackle_hir::all_errors(&db);
	assert!(errors.is_empty(), "{errors:#?}");
	db
}

fn interpreter(ir: &shackle_ir::Program) -> Interpreter<'_> {
	let mut i = Interpreter::new(ir);
	// The stdlib's optional compiler switches use their defaults when absent.
	for input in ir.inputs() {
		assert!(input.name.starts_with("mzn_"));
		i.set_input(
			&input.name,
			Value::from_iter([Value::from(false), Value::from(0)]),
		)
		.unwrap();
	}
	i
}

fn optional_files(directory: &str) -> Vec<PathBuf> {
	let mut paths: Vec<_> = fs::read_dir(share().join(directory))
		.unwrap()
		.map(|entry| entry.unwrap().path())
		.filter(|path| {
			path.extension().is_some_and(|extension| extension == "mzn")
				&& path.file_stem().unwrap().to_str().unwrap().contains("_opt")
		})
		.collect();
	paths.sort();
	paths
}

#[test]
fn search_wrappers_emit_standard_annotations_and_preserve_float_precision() {
	let source = r#"
		array[0..1, 2..3] of var 1..3: xs;
		array[0..1, 2..3] of var bool: bs;
		array[0..1, 2..3] of var 0.0..1.0: fs;
		solve :: seq_search([
			int_search(xs, input_order, indomain_min, complete),
			bool_search(bs, input_order, indomain_max, complete),
			float_search(fs, 0.125, input_order, indomain_split, complete)
		]) satisfy;
	"#;
	let db = database(source.to_owned());
	let ir = shackle_ir::Program::lower_from_mir(&db);
	let mut interpreter = interpreter(&ir);
	interpreter.run().unwrap();
	let text = interpreter.nanozinc_mut().print(&ir);
	assert!(text.contains("int_search(["), "{text}");
	assert!(text.contains("bool_search(["), "{text}");
	assert!(text.contains("float_search(["), "{text}");
	assert!(
		text.contains("], 0.125, input_order, indomain_split, complete)"),
		"{text}"
	);
	assert!(!text.contains("search_internal"), "{text}");
}

#[test]
fn all_optional_registry_declarations_and_stdlib_rewrites_typecheck() {
	let constraints = optional_files("fznso_constraints");
	assert_eq!(constraints.len(), 52); // 34 entries and 18 non-functional reifications.
	let rewrites = optional_files("fznso_rewrite");
	assert_eq!(rewrites.len(), 48);
	let source = constraints
		.iter()
		.chain(&rewrites)
		.map(|path| format!("include {:?};\n", path.file_name().unwrap()))
		.collect::<String>();
	let _ = database(source);
}

#[test]
fn optional_rewrite_preserves_absent_payload_and_passes_separate_flags() {
	let db = database(r#"
		include "fzn_all_different_int_opt.mzn";
		constraint fzn_all_different_int_opt([mzn_construct_opt((false, 7)), mzn_construct_opt((true, 3))]);
	"#.into());
	let ir = shackle_ir::Program::lower_from_mir(&db);
	let mut i = interpreter(&ir);
	i.run().unwrap();
	let calls = i.nanozinc().delayed_constraints_snapshot();
	let call = calls
		.iter()
		.find(|c| {
			ir.strings[ir.functions[c.function].name].starts_with("fzn_int_all_different_opt")
		})
		.unwrap();
	assert_eq!(call.arguments.len(), 2);
	assert_eq!(
		call.arguments[0],
		Value::from_iter([Value::from(7), Value::from(3)])
	);
	assert_eq!(
		call.arguments[1],
		Value::from_iter([Value::from(false), Value::from(true)])
	);
}

#[test]
fn optional_decompositions_match_upstream_reference_cases() {
	// Specialise the actual formulae to parameter arguments so the runtime can
	// check them without a solver. A separate test checks the original var
	// declarations and rewrites. Circuit delegates to a var subcircuit fallback,
	// so it is covered by declaration/IR tests rather than this specialisation.
	let mut source = String::new();
	for path in optional_files("fznso_constraints") {
		if path
			.file_name()
			.unwrap()
			.to_str()
			.unwrap()
			.contains("circuit")
		{
			continue;
		}
		let text = fs::read_to_string(path).unwrap();
		source.push_str(
			&text
				.replace("predicate fzn_", "test check_")
				.replace("var ", "")
				.replace(":: mzn_delayed", ""),
		);
	}
	source.push_str(include_str!("../tests/fznso-opt-cases.mzn"));
	// Float forms have the same definitions, but are absent from upstream's
	// integer/Boolean conformance cases. Include type-specific edge checks.
	source.push_str(
		r#"
		constraint check_float_increasing_opt([2.5, -99.0, 1.5], [true, false, true]) = false;
		constraint check_float_strictly_increasing_opt([2.5, -99.0, 2.5], [true, false, true]) = false;
		constraint check_float_array_arg_max_opt([9.5, 2.5, 2.5], [false, true, true], -2, -1);
		constraint check_float_array_arg_min_opt([9.5, 2.5, 2.5], [false, false, false], -2, -2);
		constraint check_float_array_arg_val_opt([9.5, 2.5], [false, true], 0, -7.0, false, 0);
		constraint check_float_if_then_else_opt([true, true], [9.5, 2.5], [false, true], -7.0, false);
		constraint check_int_cumulative_opt([99], [false], [-5], [-10], -1) = false;
		constraint check_int_cumulative_opt([0, 0], [true, true], [3, 1], [2, -2], 1) = false;
		constraint check_int_disjunctive_opt([0, 1], [true, true], [3, 0]);
		constraint check_int_disjunctive_strict_opt([0, 1], [true, true], [3, 0]) = false;
	"#,
	);
	let db = database(source);
	let ir = shackle_ir::Program::lower_from_mir(&db);
	let mut i = interpreter(&ir);
	i.run().unwrap();
	assert!(
		i.nanozinc()
			.declarations()
			.iter()
			.filter_map(|declaration| declaration.upgrade())
			.filter_map(|value| value.defining_constraints())
			.all(|group| group.constraints().next().is_none()),
		"parameter checks must not defer work to a solver"
	);
}

#[test]
fn all_stdlib_optional_rewrites_reach_their_registry_calls() {
	let mut source = String::new();
	let mut expected = std::collections::BTreeMap::new();
	for line in include_str!("../tests/fznso-opt-rewrites.txt")
		.lines()
		.filter(|line| !line.starts_with('#'))
	{
		let fields: Vec<_> = line.split('|').collect();
		assert_eq!(fields.len(), 3);
		source.push_str(&format!(
			"include {:?};\nconstraint {};\n",
			fields[0], fields[2]
		));
		*expected.entry(format!("fzn_{}", fields[1])).or_insert(0) += 1;
	}
	let db = database(source);
	let ir = shackle_ir::Program::lower_from_mir(&db);
	let mut i = interpreter(&ir);
	i.run().unwrap();
	let mut actual = std::collections::BTreeMap::new();
	for call in i.nanozinc().delayed_constraints_snapshot() {
		let name = &ir.strings[ir.functions[call.function].name];
		let name = name.strip_suffix("_root").unwrap_or(name);
		// Optional Boolean increasing uses the integer propagator, with a
		// Boolean-to-integer channel for its raw payload.
		if name == "fzn_bool_to_int" || name == "fzn_bool_clause" {
			continue;
		}
		*actual.entry(name.to_owned()).or_insert(0) += 1;
	}
	assert_eq!(actual, expected);
}

#[test]
fn optional_base_include_makes_its_reified_registry_form_available() {
	let db = database(
		r#"
		include "fzn_all_different_int_opt.mzn";
		var bool: b;
		constraint fzn_int_all_different_opt_reif([7, 3], [false, true], b);
	"#
		.into(),
	);
	let ir = shackle_ir::Program::lower_from_mir(&db);
	let mut i = interpreter(&ir);
	i.run().unwrap();
	assert!(i.nanozinc().delayed_constraints_snapshot().iter().any(|c| {
		ir.strings[ir.functions[c.function].name].starts_with("fzn_int_all_different_opt_reif")
	}));
}

#[test]
fn boolean_equality_reaches_registry_clauses_without_bridge_translation() {
	let db = database("var bool: x; var bool: y; constraint x = y;".into());
	let ir = shackle_ir::Program::lower_from_mir(&db);
	let mut i = interpreter(&ir);
	i.run().unwrap();
	let text = i.nanozinc_mut().print(&ir);
	assert!(!text.contains("constraint bool_eq"), "{text}");
	assert!(
		i.nanozinc()
			.delayed_constraints_snapshot()
			.iter()
			.filter(|call| ir.strings[ir.functions[call.function].name]
				.starts_with("fzn_bool_clause_root"))
			.count()
			>= 2
	);
}

fn root_propagation_program(constraints: &str) -> shackle_ir::Program {
	let db = database(format!(
		r#"
		include "fzn_int_lin_le.mzn";
		include "fzn_int_lin_eq.mzn";
		include "fzn_int_in.mzn";
		include "fzn_bool_clause.mzn";
		{constraints}
		"#
	));
	shackle_ir::Program::lower_from_mir(&db)
}

#[test]
fn root_propagation_narrows_at_posting_and_retains_the_domain_on_removal() {
	let ir = root_propagation_program(
		"var 1..10: x; constraint fzn_int_lin_le([1, -1], [x, 5], -1); solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_root_propagation();
	interpreter.run().unwrap();

	let declaration = interpreter.nanozinc().declarations()[0].clone();
	let x = declaration.upgrade().unwrap();
	assert_eq!(
		crate::builtin::eval_builtin(&mut interpreter, shackle_ir::Builtin::UpperBound(x)).unwrap(),
		Value::from(4)
	);

	interpreter.finalise_root_propagation().unwrap();
	assert!(declaration.is_alive());
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert!(printed.contains("var 1..4: _X_INTRODUCED_0"), "{printed}");
	assert!(!printed.contains("constraint fzn_int_lin_le"), "{printed}");
}

#[test]
fn root_propagation_preserves_holes_and_signed_bounds() {
	let ir = root_propagation_program(
		"var -8..8: x; constraint fzn_int_in(x, {-7, -5, -3, -1, 1});
		constraint fzn_int_lin_le([2], [x], -3);
		constraint fzn_int_lin_le([-2], [x], 9); solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.run().unwrap();
	interpreter.finalise_root_propagation().unwrap();
	let x = interpreter.nanozinc().declarations()[0].upgrade().unwrap();
	assert_eq!(x.fix().unwrap(), Value::from(-3));
}

#[test]
fn root_propagation_detects_non_divisible_unary_equality() {
	let ir = root_propagation_program(
		"var 1..10: x; constraint fzn_int_lin_eq([2], [x], 3); solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_root_propagation();
	assert_eq!(
		interpreter.run().unwrap_err().kind,
		crate::RuntimeErrorKind::ConstraintFalse
	);
	let x = interpreter.nanozinc().declarations()[0].upgrade().unwrap();
	assert_eq!(
		crate::builtin::eval_builtin(&mut interpreter, shackle_ir::Builtin::UpperBound(x)).unwrap(),
		Value::from(10)
	);
}

#[test]
fn root_propagation_combines_repeated_variables_and_keeps_relational_calls() {
	let ir = root_propagation_program(
		"var 1..10: x; var 1..10: y;
		constraint fzn_int_lin_le([1, 1], [x, y], 11);
		constraint fzn_int_lin_le([1, -1, 1], [y, y, x], 4); solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.run().unwrap();
	interpreter.finalise_root_propagation().unwrap();
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert!(printed.contains("var 1..4:"), "{printed}");
	assert!(printed.contains("var 1..10:"), "{printed}");
	assert_eq!(
		printed.matches("constraint fzn_int_lin_le").count(),
		1,
		"{printed}"
	);
}

#[test]
fn root_propagation_defers_transitive_wakeups_until_finalisation() {
	let ir = root_propagation_program(
		"var 1..10: x; var 1..10: y;
		constraint fzn_int_lin_le([1, -1], [x, y], 0);
		constraint fzn_int_lin_le([1], [y], 4); solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_root_propagation();
	interpreter.run().unwrap();
	let variables = interpreter.nanozinc().declarations();
	let before: Vec<_> = variables[..2]
		.iter()
		.map(|value| {
			value
				.upgrade()
				.unwrap()
				.as_int_var()
				.domain()
				.unwrap()
				.as_int_set()
				.upper_bound()
		})
		.collect();
	assert_eq!(before, [10.into(), 4.into()]);
	interpreter.finalise_root_propagation().unwrap();
	let after: Vec<_> = interpreter.nanozinc().declarations()[..2]
		.iter()
		.map(|value| {
			value
				.upgrade()
				.unwrap()
				.as_int_var()
				.domain()
				.unwrap()
				.as_int_set()
				.upper_bound()
		})
		.collect();
	assert_eq!(after, [4.into(), 4.into()]);
}

#[test]
fn root_propagation_uses_finite_residuals_with_an_unbounded_variable() {
	let ir = root_propagation_program(
		"var int: x; var 2..4: y;
		constraint fzn_int_lin_le([1, 1], [x, y], 5); solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.run().unwrap();
	interpreter.finalise_root_propagation().unwrap();
	let x = interpreter.nanozinc().declarations()[0].upgrade().unwrap();
	let domain = x.as_int_var().domain().unwrap();
	let set = domain.as_int_set();
	assert_eq!(set.lower_bound(), crate::IntVal::InfNeg);
	assert_eq!(set.upper_bound(), 3.into());
}

#[test]
fn shared_propagation_follows_caller_bounds_back_to_inputs() {
	let ir = root_propagation_program(
		r#"
		function var int: increment(var int: x) :: promise_total = let {
			var 2..11: y;
			constraint fzn_int_lin_eq([1, -1], [y, x], 1);
		} in y;
		var 1..10: x;
		var int: y = increment(x);
		constraint fzn_int_lin_le([1], [y], 5);
		solve satisfy;
		"#,
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	let x = interpreter.nanozinc().declarations()[0].upgrade().unwrap();
	assert_eq!(
		x.as_int_var().domain().unwrap().as_int_set().upper_bound(),
		10.into()
	);

	interpreter.finalise_propagation().unwrap();
	assert_eq!(
		x.as_int_var().domain().unwrap().as_int_set().upper_bound(),
		4.into()
	);
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert!(printed.contains("constraint fzn_int_lin_eq"), "{printed}");
	assert!(!printed.contains("constraint fzn_int_lin_le"), "{printed}");
}

#[test]
fn shared_propagation_removes_entailed_constraints_on_group_members() {
	let ir = root_propagation_program(
		r#"
		function var int: make() :: promise_total = let {
			var 1..5: a;
			constraint fzn_int_lin_le([1], [a], 2);
		} in a;
		var int: x :: output = make();
		solve satisfy;
		"#,
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	let x = interpreter.nanozinc().declarations()[0].upgrade().unwrap();
	let group = x.defining_constraints().unwrap();
	assert_eq!(group.constraints().count(), 1);
	assert_eq!(
		x.as_int_var().domain().unwrap().as_int_set().upper_bound(),
		2.into()
	);

	interpreter.finalise_propagation().unwrap();
	assert_eq!(group.constraints().count(), 0);
	assert_eq!(group.outputs().len(), 1);
}

#[test]
fn shared_propagation_keeps_entailed_constraints_with_external_proof_inputs() {
	let ir = root_propagation_program(
		r#"
		function var int: sum_of(var int: x, var int: z) :: promise_total = let {
			var 0..4: a;
			constraint fzn_int_lin_eq([1, -1, -1], [a, x, z], 0);
		} in a;
		function var int: increment(var int: x) :: promise_total = let {
			var 1..5: y;
			constraint fzn_int_lin_eq([1, -1], [y, x], 1);
		} in y;
		var 0..2: x;
		var 0..2: z;
		var int: a = sum_of(x, z);
		var int: r = increment(a);
		constraint fzn_int_lin_eq([1], [r], 3);
		solve satisfy;
		"#,
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	interpreter.finalise_propagation().unwrap();
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert!(printed.contains("var 2..2:"), "{printed}");
	assert_eq!(
		printed.matches("constraint fzn_int_lin_eq").count(),
		2,
		"{printed}"
	);
}

#[test]
fn shared_propagation_in_delayed_captures_is_visible_to_later_bodies() {
	let ir = root_propagation_program(
		r#"
		predicate observed(int: value);
		predicate narrow(var int: x) :: mzn_delayed = fzn_int_lin_le([1], [x], 4);
		predicate observe(var int: x) :: mzn_delayed = observed(ub(x));
		var 1..10: x;
		constraint narrow(x);
		constraint observe(x);
		solve satisfy;
		"#,
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	interpreter.evaluate_delayed_constraints().unwrap();
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert!(printed.contains("constraint observed(4)"), "{printed}");
}

#[test]
fn boolean_clause_propagation_wakes_a_clause_and_fixes_the_last_literal() {
	let ir = root_propagation_program(
		r#"
		var bool: a;
		var bool: b;
		constraint fzn_bool_clause([a, b, b], []);
		constraint fzn_bool_clause([], [a]);
		constraint fzn_bool_clause([b], [b]);
		solve satisfy;
		"#,
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	let b = interpreter.nanozinc().declarations()[1].upgrade().unwrap();
	assert!(!b.as_bool_var().is_fixed());
	interpreter.finalise_propagation().unwrap();
	assert_eq!(b.fix().unwrap(), Value::from(true));
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert!(!printed.contains("constraint fzn_bool_clause"), "{printed}");
}

#[test]
fn boolean_clause_propagation_rejects_an_empty_clause() {
	let ir = root_propagation_program("constraint fzn_bool_clause([], []); solve satisfy;");
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	assert_eq!(
		interpreter.run().unwrap_err().kind,
		crate::RuntimeErrorKind::ConstraintFalse
	);
}

#[test]
fn root_release_uses_declared_domains_instead_of_back_propagated_bounds() {
	for (input_max, expect_root) in [(4, false), (10, true)] {
		let ir = root_propagation_program(&format!(
			r#"
			function var int: increment(var int: x) :: promise_total = let {{
				var 2..11: y;
				constraint fzn_int_lin_eq([1, -1], [y, x], 1);
			}} in y;
			var 1..{input_max}: x;
			var int: y = increment(x);
			constraint fzn_int_lin_le([1], [y], 5);
			solve satisfy;
			"#
		));
		let mut interpreter = interpreter(&ir);
		interpreter.enable_propagation();
		interpreter.run().unwrap();
		let output = interpreter.nanozinc().declarations()[1].clone();
		interpreter.finalise_propagation().unwrap();
		if !expect_root {
			assert!(
				!output.is_alive(),
				"redundant root kept the unused definition alive"
			);
			continue;
		}
		let declarations = interpreter.nanozinc().declarations();
		let x = declarations[0].upgrade().unwrap();
		let y = output
			.upgrade()
			.expect("circular proof must retain the output");
		assert_eq!(
			x.as_int_var().domain().unwrap().as_int_set().upper_bound(),
			4.into()
		);
		assert_eq!(
			y.as_int_var().domain().unwrap().as_int_set().upper_bound(),
			5.into()
		);
		assert!(interpreter.nanozinc_mut().release_domain(&y));
	}
}

#[test]
fn root_release_checks_holes_in_the_retained_domain() {
	let ir = root_propagation_program(
		r#"
		function var int: increment(var int: x) :: promise_total = let {
			var 2..4: y;
			constraint fzn_int_lin_eq([1, -1], [y, x], 1);
		} in y;
		var 1..3: x;
		var int: y = increment(x);
		constraint fzn_int_in(y, {2, 4});
		solve satisfy;
		"#,
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	interpreter.finalise_propagation().unwrap();
	let y = interpreter.nanozinc().declarations()[1].upgrade().unwrap();
	assert!(interpreter.nanozinc_mut().release_domain(&y));
}

#[test]
fn handoff_bounds_work_and_keeps_constraints_on_a_slow_propagation_cycle() {
	let ir = root_propagation_program(
		"var 0..4096: x; var 0..4096: y;
		constraint fzn_int_lin_le([1, -1], [x, y], 0);
		constraint fzn_int_lin_le([1, -1], [y, x], -1);
		solve satisfy;",
	);
	let mut interpreter = interpreter(&ir);
	interpreter.enable_propagation();
	interpreter.run().unwrap();
	interpreter.finalise_enabled_propagation().unwrap();
	let printed = interpreter.nanozinc_mut().print(&ir);
	assert_eq!(
		printed.matches("constraint fzn_int_lin_le").count(),
		2,
		"{printed}"
	);
}
