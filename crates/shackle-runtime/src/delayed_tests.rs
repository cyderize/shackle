//! Runtime-only delayed-call tests: no solver or FZnSO rewriting library.
use shackle_hir::{
	CompilerDatabase,
	db::Setter,
	input::{CompilerSettings, InlineModelFile, InputFiles, InputLang},
};

use crate::{
	DataView, Interpreter, InterpreterState, RuntimeErrorKind, Value, nanozinc::Constraint,
};

fn program(source: &str) -> shackle_ir::Program {
	let mut db = CompilerDatabase::default();
	let _ = CompilerSettings::get(&db)
		.set_ignore_stdlib(&mut db)
		.to(true);
	let source = format!(
		"bool: mzn_root = true; function var bool: forall(array[int] of var bool: xs); annotation output; annotation promise_total; annotation mzn_delayed; annotation mzn_forward_annotations; test abort(string); {source}"
	);
	let file = InlineModelFile::new(&db, source, InputLang::MiniZinc).into();
	let _ = InputFiles::get(&db).set_files(&mut db).to(vec![file]);
	shackle_ir::Program::lower_from_mir(&db)
}

fn names(
	ir: &shackle_ir::Program,
	constraints: impl IntoIterator<Item = Constraint>,
) -> Vec<String> {
	constraints
		.into_iter()
		.map(|c| {
			let name = &ir.strings[ir.functions[c.function].name];
			name.strip_suffix("_root").unwrap_or(name).to_owned()
		})
		.collect()
}

fn variables(i: &Interpreter<'_>) -> Vec<Value> {
	i.nanozinc()
		.declarations()
		.iter()
		.filter_map(|variable| variable.upgrade())
		.collect()
}

#[test]
fn rounds_include_definitions_and_preserve_shared_identity() {
	let ir = program(
		r#"
		predicate leaf(var bool: x);
		predicate second(var bool: x) :: mzn_delayed = leaf(x);
		predicate first(var bool: x) :: mzn_delayed = second(x);
		function var bool: make() :: promise_total = let {
			var bool: y; constraint first(y);
		} in y;
		var bool: x :: output = make();
	"#,
	);
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	let vars = variables(&i);
	let group = vars[0].defining_constraints().unwrap();
	assert_eq!(
		names(&ir, i.nanozinc().delayed_constraints_snapshot()),
		["first"]
	);
	i.evaluate_delayed_constraints().unwrap();
	assert!(group.same_group(&vars[0].defining_constraints().unwrap()));
	assert_eq!(names(&ir, group.constraints()), ["second"]);
	assert_eq!(
		names(&ir, i.nanozinc().delayed_constraints_snapshot()),
		["second"]
	);
	i.evaluate_delayed_constraints().unwrap();
	assert_eq!(names(&ir, group.constraints()), ["leaf"]);
	assert!(i.nanozinc().delayed_constraints_snapshot().is_empty());
	let printed = i.nanozinc_mut().print(&ir);
	i.evaluate_delayed_constraints().unwrap();
	assert_eq!(i.nanozinc_mut().print(&ir), printed);
	assert!(i.nanozinc().root_constraints().is_empty());
}

#[test]
fn top_level_replacements_preserve_order_and_duplicate_occurrences() {
	let ir = program(
		r#"
		predicate before(var bool: x); predicate after(var bool: x);
		predicate leaf(var bool: x);
		predicate later(var bool: x) :: mzn_delayed = leaf(x);
		predicate expand(var bool: x) :: mzn_delayed = later(x);
		var bool: x :: output;
		constraint before(x); constraint expand(x); constraint expand(x); constraint after(x);
	"#,
	);
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	i.evaluate_delayed_constraints().unwrap();
	assert_eq!(
		names(&ir, i.nanozinc().root_constraints()),
		["before", "later", "later", "after"]
	);
	i.evaluate_delayed_constraints().unwrap();
	assert_eq!(
		names(&ir, i.nanozinc().root_constraints()),
		["before", "leaf", "leaf", "after"]
	);
}

#[test]
fn captured_outputs_follow_the_destination_groups_ownership() {
	let mut ir = program(
		r#"
		predicate use_aux(var bool: x, var bool: y);
		predicate expand(var bool: x) :: mzn_delayed = let {
			var bool: y; constraint use_aux(x, y);
		} in true;
		function var bool: make() :: promise_total = let {
			var bool: x; constraint expand(x);
		} in x;
		var bool: root :: output;
		var bool: defined :: output = make();
		constraint expand(root);
	"#,
	);
	// Exercise captures whose direct emissions contain a defined variable.
	let (_, expand) = ir
		.functions
		.iter_mut()
		.find(|(_, f)| ir.strings[f.name] == "expand_root")
		.unwrap();
	let (_, fresh) = expand
		.body
		.iter_mut()
		.find(|(_, instruction)| {
			matches!(
				instruction,
				shackle_ir::Instruction::Assign {
					expression: shackle_ir::Expression::FreshVariable(_),
					..
				}
			)
		})
		.unwrap();
	let shackle_ir::Instruction::Assign { expression, .. } = fresh else {
		unreachable!()
	};
	*expression = shackle_ir::Expression::FreshVariable(shackle_ir::FreshVariable::VarBool {
		is_defined: true,
	});

	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	let group = variables(&i)
		.iter()
		.find_map(Value::defining_constraints)
		.unwrap();
	assert_eq!(i.nanozinc().declarations().len(), 2);
	i.evaluate_delayed_constraints().unwrap();

	assert!(i.nanozinc().root_constraints().is_empty());
	assert!(i.nanozinc().declarations()[2].upgrade().is_none());
	let auxiliary = i.nanozinc().declarations()[3].upgrade().unwrap();
	assert!(group.same_group(&auxiliary.defining_constraints().unwrap()));
	assert_eq!(names(&ir, group.constraints()), ["use_aux"]);
	assert_eq!(group.outputs().len(), 2);
}

#[test]
fn annotations_are_forwarded_by_the_body() {
	let mut ir = program(
		r#"
		annotation marker;
		predicate forwarded(var bool: x); predicate plain(var bool: x);
		predicate expand(var bool: x) :: mzn_delayed = let {
			constraint forwarded(x) :: mzn_forward_annotations;
			constraint plain(x);
		} in true;
		var bool: x :: output; constraint expand(x) :: marker;
	"#,
	);
	// Root predicate lowering forwards annotations by default. Exercise the
	// IR's explicit non-forwarding path as well.
	let plain = ir
		.functions
		.iter()
		.find(|(_, f)| ir.strings[f.name] == "plain")
		.unwrap()
		.0;
	for (_, f) in ir.functions.iter_mut() {
		for (_, instruction) in f.body.iter_mut() {
			if let shackle_ir::Instruction::Constraint {
				expression: shackle_ir::Expression::Call(call),
			} = instruction
				&& call.function == plain
			{
				call.forward_annotations = false;
			}
		}
	}
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	i.evaluate_delayed_constraints().unwrap();
	let constraints = i.nanozinc().root_constraints();
	assert_eq!(constraints.len(), 2);
	assert_eq!(constraints[0].annotations.len(), 1);
	let DataView::Annotation(a) = constraints[0].annotations[0].deref() else {
		panic!()
	};
	assert_eq!(
		ir.strings[ir.annotations[a.annotation].name].as_str(),
		"marker"
	);
	assert!(constraints[1].annotations.is_empty());
}

#[test]
fn nested_total_auxiliaries_keep_their_own_definition_group() {
	let ir = program(
		r#"
		predicate leaf(var bool: x, var bool: y);
		function var bool: auxiliary(var bool: x) :: promise_total = let {
			var bool: y; constraint leaf(x, y);
		} in y;
		predicate use_aux(var bool: x, var bool: y);
		predicate expand(var bool: x) :: mzn_delayed = let {
			var bool: y = auxiliary(x); constraint use_aux(x, y);
		} in true;
		function var bool: make() :: promise_total = let {
			var bool: x; constraint expand(x);
		} in x;
		var bool: x :: output = make();
	"#,
	);
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	let x = variables(&i).remove(0);
	let group = x.defining_constraints().unwrap();
	i.evaluate_delayed_constraints().unwrap();
	let vars = variables(&i);
	assert_eq!(vars.len(), 2);
	let auxiliary_group = vars[1].defining_constraints().unwrap();
	assert!(group.same_group(&vars[0].defining_constraints().unwrap()));
	assert!(!group.same_group(&auxiliary_group));
	assert_eq!(names(&ir, group.constraints()), ["use_aux"]);
	assert_eq!(names(&ir, auxiliary_group.constraints()), ["leaf"]);
	let weak: Vec<_> = vars.iter().map(Value::downgrade).collect();
	// These ordinary nested definitions form the same ownership cycle as
	// non-delayed evaluation. Break it explicitly for test cleanup; collection
	// of such cycles is outside delayed evaluation's responsibilities.
	for value in &vars {
		let DataView::BoolVar(mut v) = value.deref() else {
			panic!()
		};
		v.set_defining_constraints(Default::default());
	}
	drop((vars, x, group, auxiliary_group, i));
	assert!(weak.iter().all(|v| !v.is_alive()));
}

#[test]
fn removed_definition_retains_dormant_output_until_group_dies() {
	let ir = program(
		r#"
		predicate vanish(var bool: a, var bool: b) :: mzn_delayed = true;
		var bool: a :: output; var bool: b :: output; constraint vanish(a, b);
	"#,
	);
	let mut i = Interpreter::new(&ir);
	let function = ir
		.functions
		.iter()
		.find(|(_, f)| ir.strings[f.name] == "vanish_root")
		.unwrap()
		.0;
	i.nanozinc_mut().push_pending();
	let a = i.nanozinc_mut().add_var_bool(true);
	let b = i.nanozinc_mut().add_var_bool(true);
	let weak = b.downgrade();
	i.nanozinc_mut()
		.add_constraint(function, [a.clone(), b.clone()], [], true);
	i.nanozinc_mut().pop_pending();
	let group = a.defining_constraints().unwrap();
	drop(b);
	i.evaluate_delayed_constraints().unwrap();
	assert_eq!(group.constraints().count(), 0);
	assert!(weak.upgrade().is_some());
	drop((a, group));
	assert!(!weak.is_alive());
}

#[test]
fn decomposition_errors_abort_and_discard_pending_scopes() {
	for body in ["false", "abort(\"delayed failure\")"] {
		let ir = program(&format!(
			r#"
			predicate fail(var bool: x) :: mzn_delayed = {body};
			var bool: x :: output; constraint fail(x);
		"#
		));
		let mut i = Interpreter::new(&ir);
		i.run().unwrap();
		let error = i.evaluate_delayed_constraints().unwrap_err();
		assert!(matches!(
			error.kind,
			RuntimeErrorKind::ConstraintFalse | RuntimeErrorKind::Abort(_)
		));
		assert!(!error.stack_trace.is_empty());
		assert_eq!(i.state, InterpreterState::Aborted);
		assert_eq!(i.call_frame_count(), 0);
		assert!(!i.nanozinc().has_pending());
		assert_eq!(
			i.evaluate_delayed_constraints().unwrap_err().kind,
			RuntimeErrorKind::AlreadyAborted
		);
	}
}

#[test]
fn bodyless_delayed_call_is_an_error() {
	let ir = program("predicate leaf(var bool: x); var bool: x :: output; constraint leaf(x);");
	let mut i = Interpreter::new(&ir);
	let function = ir
		.functions
		.iter()
		.find(|(_, f)| ir.strings[f.name] == "leaf")
		.unwrap()
		.0;
	let variable = i.nanozinc_mut().add_var_bool(false);
	i.nanozinc_mut()
		.add_constraint(function, [variable], [], true);
	assert!(matches!(
		i.evaluate_delayed_constraints().unwrap_err().kind,
		RuntimeErrorKind::DelayedCall(_)
	));
	assert!(!i.nanozinc().has_pending());
}

#[test]
fn new_groups_and_top_level_calls_wait_for_the_next_round() {
	let ir = program(
		r#"
		predicate leaf(var bool: x);
		predicate later(var bool: x) :: mzn_delayed = leaf(x);
		function var bool: make() :: promise_total = let {
			var bool: y; constraint later(y);
		} in y;
		predicate use_aux(var bool: x, var bool: y);
		predicate expand(var bool: x) :: mzn_delayed = let {
			var bool: y = make(); constraint use_aux(x, y);
			constraint later(x);
		} in true;
		var bool: x :: output; constraint expand(x);
	"#,
	);
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	i.evaluate_delayed_constraints().unwrap();
	assert_eq!(
		names(&ir, i.nanozinc().delayed_constraints_snapshot()),
		["later", "later"]
	);
	i.evaluate_delayed_constraints().unwrap();
	assert!(i.nanozinc().delayed_constraints_snapshot().is_empty());
	let vars = variables(&i);
	assert_eq!(vars.len(), 2);
	let group = vars.iter().find_map(Value::defining_constraints).unwrap();
	assert_eq!(names(&ir, group.constraints()), ["leaf"]);
}

#[test]
fn missing_inputs_and_active_frames_do_not_consume_delayed_calls() {
	let ir = program(
		"int: n; predicate leaf(var bool: x, int: n); var bool: x :: output; constraint leaf(x, n);",
	);
	let mut i = Interpreter::new(&ir);
	assert!(matches!(
		i.evaluate_delayed_constraints().unwrap_err().kind,
		RuntimeErrorKind::MissingInputs(_)
	));
	i.set_input("n", 1.into()).unwrap();
	i.stack.push_call_frame(
		crate::stack::CallFrame {
			return_address: i.pc,
			return_slot: crate::stack::SlotIndex::first(),
			in_solution_slot: false,
			halt_on_return: true,
			annotations: Vec::new(),
			nanozinc_pending_count: 0,
		},
		ir.functions[ir.main_entry_point].slot_count,
	);
	assert!(matches!(
		i.evaluate_delayed_constraints().unwrap_err().kind,
		RuntimeErrorKind::DelayedCall(_)
	));
	i.run().unwrap();
	assert_eq!(i.state, InterpreterState::Paused);
}

#[test]
fn failure_inside_nested_total_call_discards_all_capture_scopes() {
	let ir = program(
		r#"
		predicate leaf(var bool: x);
		function var bool: bad() :: promise_total = let {
			var bool: y; constraint abort("nested failure");
		} in y;
		predicate expand(var bool: x) :: mzn_delayed = let {
			var bool: y = bad(); constraint leaf(y);
		} in true;
		function var bool: make() :: promise_total = let {
			var bool: x; constraint expand(x);
		} in x;
		var bool: x :: output = make();
	"#,
	);
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	let old_count = variables(&i).len();
	let error = i.evaluate_delayed_constraints().unwrap_err();
	assert_eq!(error.kind, RuntimeErrorKind::Abort("nested failure".into()));
	assert!(error.stack_trace.len() >= 2);
	assert!(!i.nanozinc().has_pending());
	assert_eq!(i.call_frame_count(), 0);
	assert_eq!(variables(&i).len(), old_count);
}

#[test]
fn arithmetic_failure_in_a_delayed_body_retains_its_location() {
	use shackle_ir::{Builtin, Expression, Instruction, Literal};
	let mut ir = program(
		"predicate fail(var bool: x) :: mzn_delayed = false; var bool: x :: output; constraint fail(x);",
	);
	let name = ir
		.functions
		.iter()
		.find(|(_, f)| ir.strings[f.name].starts_with("fail"))
		.unwrap()
		.0;
	let f = &mut ir.functions[name];
	let entry = f.body.keys().next().unwrap();
	f.body[entry] = Instruction::Constraint {
		expression: Expression::Builtin(Builtin::DivInt {
			dividend: Box::new(shackle_ir::Value::Literal(Literal::Integer(
				shackle_hir::IntegerLiteral(1),
			))),
			divisor: Box::new(shackle_ir::Value::Literal(Literal::Integer(
				shackle_hir::IntegerLiteral(0),
			))),
		}),
	};
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	let error = i.evaluate_delayed_constraints().unwrap_err();
	assert!(matches!(error.kind, RuntimeErrorKind::Arithmetic(_)));
	assert!(!error.stack_trace.is_empty());
	assert_eq!(i.state, InterpreterState::Aborted);
	assert!(!i.nanozinc().has_pending());
}

#[test]
fn completed_calls_survive_evaluation_of_remaining_decompositions() {
	let ir = program(
		r#"
		predicate leaf(var bool: x);
		predicate native(var bool: x) :: mzn_delayed = abort("native body must not run");
		predicate fallback(var bool: x) :: mzn_delayed = leaf(x);
		function var bool: make() :: promise_total = let {
			var bool: x; constraint native(x); constraint fallback(x);
		} in x;
		var bool: x :: output = make();
	"#,
	);
	let mut i = Interpreter::new(&ir);
	i.run().unwrap();
	assert_eq!(
		i.nanozinc_mut()
			.complete_delayed_constraints(
				|call| ir.strings[ir.functions[call.function].name].starts_with("native")
			),
		1
	);
	i.evaluate_delayed_constraints().unwrap();
	assert!(i.nanozinc().delayed_constraints_snapshot().is_empty());
	let group = variables(&i)[0].defining_constraints().unwrap();
	assert_eq!(names(&ir, group.constraints()), ["native", "leaf"]);
}
