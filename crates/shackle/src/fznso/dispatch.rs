//! Match posted NanoZinc calls to native signatures without changing the model.
use fznso::{Type, TypeBase};
use shackle_runtime::{DataView, IntVal, Value, nanozinc::Constraint};

use super::Capabilities;

const I: Type = Type::new(TypeBase::FznsoTypeBaseInt);
const B: Type = Type::new(TypeBase::FznsoTypeBaseBool);
const F: Type = Type::new(TypeBase::FznsoTypeBaseFloat);
const VI: Type = I.decision(true);
const VB: Type = B.decision(true);

/// Recover the external identifier of a posted call.
///
/// Bodied NanoZinc calls are explicitly delayed predicates. Their compiler-
/// generated root versions end in ReturnRoot; only those lose one `_root`
/// suffix. A source identifier ending in `_root` therefore keeps its own
/// suffix, and bodyless backend helpers keep their exact external names.
/// Ordinary user predicates are evaluated normally, not intercepted by name.
pub(super) fn identifier(
	ir: &shackle_ir::Program,
	function: shackle_ir::FunctionId,
) -> Option<&str> {
	let f = &ir.functions[function];
	let name = &ir.strings[f.name];
	let name = name.split_once('<').map_or(name.as_str(), |(base, _)| base);
	if f.body.is_empty() {
		return Some(name.strip_prefix("fzn_").unwrap_or(name));
	}
	let name = name.strip_prefix("fzn_")?;
	if matches!(
		f.body.iter().last(),
		Some((_, shackle_ir::Instruction::ReturnRoot))
	) {
		name.strip_suffix("_root")
	} else {
		None
	}
}

pub(super) fn signature<'a>(
	caps: &'a Capabilities,
	ir: &shackle_ir::Program,
	call: &Constraint,
) -> Option<(&'a str, &'a [Type])> {
	let ident = identifier(ir, call.function)?;
	caps.constraints
		.iter()
		.find(|(name, types)| {
			name == ident
				&& types.len() == call.arguments.len()
				&& types
					.iter()
					.zip(&call.arguments)
					.all(|(ty, value)| accepts(caps, value, *ty))
		})
		.map(|(name, types)| (name.as_str(), types.as_slice()))
}

/// The conversion supported by the adapter, checked before allocating proxies.
fn accepts(caps: &Capabilities, value: &Value, ty: Type) -> bool {
	if ty.list_of {
		return match value.deref() {
			DataView::Seq(seq) => seq.iter().all(|v| accepts(caps, v, ty.list(false))),
			_ => false,
		};
	}
	match value.deref() {
		DataView::IntSet(_) => ty.set_of && ty.base == I.base,
		DataView::FloatSet(_) => ty.set_of && ty.base == F.base,
		DataView::Float(n) => !ty.set_of && ty.base == F.base && n.is_finite(),
		DataView::Int(IntVal::Int(n)) if !ty.set_of => {
			ty.base == I.base || (ty.base == B.base && (n == 0 || n == 1))
		}
		DataView::BoolVar(_) if !ty.set_of && ty.decision => {
			ty.base == B.base
				|| (ty.base == I.base
					&& caps.decisions.contains(&VI)
					&& caps
						.constraints
						.iter()
						.any(|(name, types)| name == "bool_to_int" && types.as_slice() == [VB, VI]))
		}
		DataView::IntVar(_) => !ty.set_of && ty.decision && ty.base == I.base,
		DataView::FloatVar(_) => !ty.set_of && ty.decision && ty.base == F.base,
		DataView::IntSetVar(_) => ty.set_of && ty.decision && ty.base == I.base,
		_ => false,
	}
}

#[cfg(test)]
mod tests {
	use super::*;
	use shackle_runtime::nanozinc::NanoZinc;

	fn ir(name: &str, body: bool) -> shackle_ir::Program {
		let id = shackle_ir::FunctionId::new(1);
		let mut ir = shackle_ir::Program {
			global_slot_count: 0,
			inputs: vec![],
			outputs: vec![],
			functions: Default::default(),
			annotations: Default::default(),
			main_entry_point: id,
			output_entry_point: id,
			strings: Default::default(),
		};
		let name = ir.strings.insert(name);
		let mut instructions = Default::default();
		if body {
			let _ = shackle_utils::arena::Arena::insert(
				&mut instructions,
				shackle_ir::Instruction::ReturnRoot,
			);
		}
		ir.functions.insert(shackle_ir::Function {
			boolean_parameters: vec![],
			name,
			slot_count: 0,
			promise_total: false,
			body: instructions,
			origins: Default::default(),
		});
		ir
	}

	fn call(arguments: Vec<Value>) -> Constraint {
		Constraint {
			function: shackle_ir::FunctionId::new(1),
			arguments,
			annotations: vec![],
			is_delayed: true,
		}
	}

	#[test]
	fn identifiers_preserve_backend_and_source_root_suffixes() {
		for (name, body, expected) in [
			(
				"fzn_int_all_different_root",
				true,
				Some("int_all_different"),
			),
			("fzn_custom_root_root<var int>", true, Some("custom_root")),
			("gecode_int_element2d", false, Some("gecode_int_element2d")),
			("helper_root", false, Some("helper_root")),
			("int_all_different_root", true, None),
		] {
			assert_eq!(
				identifier(&ir(name, body), shackle_ir::FunctionId::new(1)),
				expected
			);
		}
	}

	#[test]
	fn signatures_check_narrowing_shapes_and_distinct_optional_forms() {
		let mut nano = NanoZinc::default();
		let x = nano.add_var_int(shackle_runtime::value::INT_SET_INF.clone(), false);
		let caps = Capabilities {
			constraints: vec![("int_pow".into(), vec![VI, I, VI])],
			..Default::default()
		};
		let ir = ir("fzn_int_pow_root", true);
		assert!(signature(&caps, &ir, &call(vec![x.clone(), 2.into(), x.clone()])).is_some());
		assert!(signature(&caps, &ir, &call(vec![x.clone(), x.clone(), x])).is_none());
		assert!(
			signature(
				&caps,
				&ir,
				&call(vec![1.into(), Value::from_iter([Value::from(2)]), 1.into()])
			)
			.is_none()
		);
		for name in [
			"fzn_int_pow_opt_root",
			"fzn_int_pow_reif_root",
			"fzn_int_pow_imp_root",
		] {
			assert!(
				signature(
					&caps,
					&self::ir(name, true),
					&call(vec![1.into(), 2.into(), 1.into()])
				)
				.is_none()
			);
		}
	}

	#[test]
	fn boolean_channels_must_be_supported_before_selection() {
		let mut nano = NanoZinc::default();
		let b = nano.add_var_bool(false);
		let ir = ir("fzn_int_abs_root", true);
		let call = call(vec![b, 1.into()]);
		let mut caps = Capabilities {
			decisions: vec![VB, VI],
			constraints: vec![("int_abs".into(), vec![VI, VI])],
			..Default::default()
		};
		assert!(signature(&caps, &ir, &call).is_none());
		caps.constraints.push(("bool_to_int".into(), vec![VB, VI]));
		assert!(signature(&caps, &ir, &call).is_some());
		assert_eq!(
			nano.declarations().len(),
			1,
			"probing must not allocate channels"
		);
	}
}
