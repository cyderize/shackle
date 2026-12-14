//! Initial propagation rules for unconditional integer constraints on one variable.

use std::iter::once;

use rangelist::IntervalIterator;
use rustc_hash::FxHashMap;
use shackle_ir::Program;

use crate::{DataView, IntVal, Value, nanozinc::Constraint};

pub(crate) enum Restriction {
	True,
	False,
	Domain { variable: Value, allowed: Value },
}

pub(crate) fn restriction(program: &Program, call: &Constraint) -> Option<Restriction> {
	match (
		program.constraint_identifier(call.function)?,
		call.arguments.as_slice(),
	) {
		(name @ ("int_lin_le" | "int_lin_eq"), [coefficients, terms, bound]) => {
			linear(coefficients, terms, bound, name == "int_lin_eq")
		}
		("int_in", [value, set]) => {
			let DataView::IntSet(set_view) = set.deref() else {
				return None;
			};
			match value.deref() {
				DataView::IntVar(_) => Some(Restriction::Domain {
					variable: value.clone(),
					allowed: set.clone(),
				}),
				DataView::Int(value @ IntVal::Int(_)) => Some(truth(
					set_view
						.intervals()
						.any(|interval| interval.contains(&value)),
				)),
				_ => None,
			}
		}
		_ => None,
	}
}

fn linear(
	coefficients: &Value,
	terms: &Value,
	bound: &Value,
	equality: bool,
) -> Option<Restriction> {
	let (DataView::Seq(coefficients), DataView::Seq(terms), DataView::Int(IntVal::Int(bound))) =
		(coefficients.deref(), terms.deref(), bound.deref())
	else {
		return None;
	};
	if coefficients.len() != terms.len() {
		return None;
	}

	let mut residual = i128::from(bound);
	let mut variables = FxHashMap::default();
	for (coefficient, term) in coefficients.iter().zip(terms.iter()) {
		let DataView::Int(IntVal::Int(coefficient)) = coefficient.deref() else {
			return None;
		};
		let coefficient = i128::from(coefficient);
		match term.deref() {
			DataView::Int(IntVal::Int(value)) => {
				residual = residual.checked_sub(coefficient.checked_mul(i128::from(value))?)?;
			}
			DataView::IntVar(_) => {
				let (_, sum) = variables
					.entry(term.identity_key())
					.or_insert_with(|| (term.clone(), 0_i128));
				*sum = sum.checked_add(coefficient)?;
			}
			_ => return None,
		}
	}

	let mut variables = variables
		.into_values()
		.filter(|(_, coefficient)| *coefficient != 0);
	let Some((variable, coefficient)) = variables.next() else {
		return Some(truth(if equality {
			residual == 0
		} else {
			residual >= 0
		}));
	};
	if variables.next().is_some() {
		return None;
	}

	let quotient = residual.checked_div(coefficient)?;
	let remainder = residual.checked_rem(coefficient)?;
	// Division truncates toward zero. A negative remainder needs a floor
	// adjustment for positive coefficients or a ceiling adjustment for negative ones.
	let interval = if equality {
		if remainder != 0 {
			return Some(Restriction::False);
		}
		let value = IntVal::from(i64::try_from(quotient).ok()?);
		value..=value
	} else if coefficient > 0 {
		let upper = quotient.checked_sub(i128::from(remainder < 0))?;
		IntVal::InfNeg..=IntVal::from(i64::try_from(upper).ok()?)
	} else {
		let lower = quotient.checked_add(i128::from(remainder < 0))?;
		IntVal::from(i64::try_from(lower).ok()?)..=IntVal::InfPos
	};
	Some(Restriction::Domain {
		variable,
		allowed: once(interval).collect(),
	})
}

fn truth(value: bool) -> Restriction {
	if value {
		Restriction::True
	} else {
		Restriction::False
	}
}
