//! Propagation rules for unconditional integer and Boolean constraints.

use std::{collections::VecDeque, iter::once};

use rangelist::IntervalIterator;
use rustc_hash::FxHashMap;
use shackle_ir::Program;

use crate::{DataView, IntVal, RuntimeErrorKind, Value, nanozinc::Constraint, value::INT_SET_INF};

pub(crate) struct Rule {
	variables: Vec<Value>,
	relation: Relation,
}

enum Relation {
	Linear {
		coefficients: Vec<i128>,
		bound: i128,
		equality: bool,
	},
	Membership(Value),
	Clause(Vec<bool>),
	Constant(bool),
}

pub(crate) struct Visit {
	reductions: Vec<(usize, Value)>,
	entailed: bool,
}

impl Rule {
	pub(crate) fn new(program: &Program, call: &Constraint) -> Option<Self> {
		match (
			program.constraint_identifier(call.function)?,
			call.arguments.as_slice(),
		) {
			(name @ ("int_lin_le" | "int_lin_eq"), [coefficients, terms, bound]) => {
				Self::linear(coefficients, terms, bound, name == "int_lin_eq")
			}
			("int_in", [value, set]) => {
				let DataView::IntSet(set_view) = set.deref() else {
					return None;
				};
				match value.deref() {
					DataView::IntVar(_) => Some(Self {
						variables: vec![value.clone()],
						relation: Relation::Membership(set.clone()),
					}),
					DataView::Int(value @ IntVal::Int(_)) => Some(Self {
						variables: Vec::new(),
						relation: Relation::Constant(
							set_view
								.intervals()
								.any(|interval| interval.contains(&value)),
						),
					}),
					_ => None,
				}
			}
			("bool_clause", [positive, negative]) => Self::clause(positive, negative),
			_ => None,
		}
	}

	fn linear(coefficients: &Value, terms: &Value, bound: &Value, equality: bool) -> Option<Self> {
		let (DataView::Seq(coefficients), DataView::Seq(terms), DataView::Int(IntVal::Int(bound))) =
			(coefficients.deref(), terms.deref(), bound.deref())
		else {
			return None;
		};
		if coefficients.len() != terms.len() {
			return None;
		}

		let mut bound = i128::from(bound);
		let mut indices = FxHashMap::default();
		let mut entries: Vec<(Value, i128)> = Vec::new();
		for (coefficient, term) in coefficients.iter().zip(terms.iter()) {
			let DataView::Int(IntVal::Int(coefficient)) = coefficient.deref() else {
				return None;
			};
			let coefficient = i128::from(coefficient);
			match term.deref() {
				DataView::Int(IntVal::Int(value)) => {
					bound = bound.checked_sub(coefficient.checked_mul(i128::from(value))?)?;
				}
				DataView::IntVar(_) if coefficient != 0 => {
					let index = *indices.entry(term.identity_key()).or_insert_with(|| {
						let index = entries.len();
						entries.push((term.clone(), 0));
						index
					});
					entries[index].1 = entries[index].1.checked_add(coefficient)?;
				}
				DataView::IntVar(_) => {}
				_ => return None,
			}
		}
		let (variables, coefficients) = entries.into_iter().filter(|(_, a)| *a != 0).unzip();
		Some(Self {
			variables,
			relation: Relation::Linear {
				coefficients,
				bound,
				equality,
			},
		})
	}

	pub(crate) fn variables(&self) -> &[Value] {
		&self.variables
	}

	fn clause(positive: &Value, negative: &Value) -> Option<Self> {
		let (DataView::Seq(positive), DataView::Seq(negative)) =
			(positive.deref(), negative.deref())
		else {
			return None;
		};
		let mut variables = Vec::new();
		let mut polarities = Vec::new();
		let mut seen = FxHashMap::default();
		let mut tautology = false;
		for (literals, polarity) in [(positive, true), (negative, false)] {
			for literal in literals.iter() {
				match literal.deref() {
					DataView::Int(IntVal::Int(value @ (0 | 1))) => {
						tautology |= value == i64::from(polarity);
					}
					DataView::BoolVar(_) => {
						let identity = literal.identity_key();
						if let Some(previous) = seen.get(&identity) {
							tautology |= *previous != polarity;
						} else {
							let _ = seen.insert(identity, polarity);
							variables.push(literal.clone());
							polarities.push(polarity);
						}
					}
					_ => return None,
				}
			}
		}
		if tautology {
			return Some(Self {
				variables: Vec::new(),
				relation: Relation::Constant(true),
			});
		}
		Some(Self {
			variables,
			relation: Relation::Clause(polarities),
		})
	}

	pub(crate) fn visit(&self) -> Result<Visit, RuntimeErrorKind> {
		match &self.relation {
			Relation::Constant(true) => Ok(Visit {
				reductions: Vec::new(),
				entailed: true,
			}),
			Relation::Constant(false) => Err(RuntimeErrorKind::ConstraintFalse),
			Relation::Membership(allowed) => Ok(Visit {
				reductions: vec![(0, allowed.clone())],
				// The intersection establishes membership if it succeeds.
				entailed: true,
			}),
			Relation::Clause(polarities) => self.visit_clause(polarities),
			Relation::Linear {
				coefficients,
				bound,
				equality,
			} => {
				let domains = self
					.variables
					.iter()
					.map(|variable| variable.as_int_var().domain());
				Self::visit_linear(coefficients, *bound, *equality, domains)
			}
		}
	}

	/// Prove the retained domain from one functional constraint and declarations alone.
	pub(crate) fn independently_limits(&self, variable: &Value, retained: &Value) -> bool {
		let Relation::Linear {
			coefficients,
			bound,
			equality: true,
		} = &self.relation
		else {
			return false;
		};
		let Some(index) = self
			.variables
			.iter()
			.position(|arg| arg.same_identity(variable))
		else {
			return false;
		};
		let domains = self
			.variables
			.iter()
			.map(|variable| variable.as_int_var().declared_domain());
		let Ok(visit) = Self::visit_linear(coefficients, *bound, true, domains) else {
			return false;
		};
		let declared = variable.as_int_var().declared_domain();
		let declared = declared.as_ref().unwrap_or(&INT_SET_INF);
		let implied: Value = match visit.reductions.iter().find(|(target, _)| *target == index) {
			Some((_, bound)) => declared.as_int_set().intersect(&bound.as_int_set()),
			None => declared.clone(),
		};
		let implied = implied.as_int_set();
		implied.intervals().next().is_some() && implied.subset(&retained.as_int_set())
	}

	fn visit_clause(&self, polarities: &[bool]) -> Result<Visit, RuntimeErrorKind> {
		let mut unresolved = 0;
		let mut remaining = (0, false);
		for (index, (variable, &polarity)) in self.variables.iter().zip(polarities).enumerate() {
			match variable.as_bool_var().domain() {
				Some(value) if value == polarity => {
					return Ok(Visit {
						reductions: Vec::new(),
						entailed: true,
					});
				}
				Some(_) => {}
				None => {
					unresolved += 1;
					remaining = (index, polarity);
				}
			}
		}
		match unresolved {
			0 => Err(RuntimeErrorKind::ConstraintFalse),
			1 => Ok(Visit {
				reductions: vec![(remaining.0, Value::from(remaining.1))],
				entailed: true,
			}),
			_ => Ok(Visit {
				reductions: Vec::new(),
				entailed: false,
			}),
		}
	}

	fn visit_linear(
		coefficients: &[i128],
		bound: i128,
		equality: bool,
		domains: impl Iterator<Item = Option<Value>>,
	) -> Result<Visit, RuntimeErrorKind> {
		let mut bounds = Vec::with_capacity(coefficients.len());
		for domain in domains {
			let set = domain.as_ref().unwrap_or(&INT_SET_INF).as_int_set();
			if set.intervals().next().is_none() {
				return Err(RuntimeErrorKind::ConstraintFalse);
			}
			bounds.push((set.lower_bound(), set.upper_bound()));
		}

		let forward = LinearDirection::new(coefficients, &bounds, bound, false);
		let reverse = bound
			.checked_neg()
			.and_then(|bound| LinearDirection::new(coefficients, &bounds, bound, true));
		let minimum = forward.as_ref().and_then(LinearDirection::minimum);
		let negated_maximum = reverse.as_ref().and_then(LinearDirection::minimum);
		let negated_bound = bound.checked_neg();
		if minimum.is_some_and(|sum| sum > bound)
			|| (equality
				&& negated_maximum
					.zip(negated_bound)
					.is_some_and(|(sum, b)| sum > b))
		{
			return Err(RuntimeErrorKind::ConstraintFalse);
		}
		let entailed = negated_maximum
			.zip(negated_bound)
			.is_some_and(|(sum, b)| sum >= b)
			&& (!equality || minimum.is_some_and(|sum| sum >= bound));

		let mut reductions = Vec::new();
		for (index, &(old_low, old_high)) in bounds.iter().enumerate() {
			let (mut low, mut high) = (old_low, old_high);
			for direction in forward.iter().chain(reverse.iter().filter(|_| equality)) {
				match direction.limit(index) {
					Some(Limit::Lower(bound)) => low = low.max(bound),
					Some(Limit::Upper(bound)) => high = high.min(bound),
					None => {}
				}
			}
			if low > high {
				return Err(RuntimeErrorKind::ConstraintFalse);
			}
			if (low, high) != (old_low, old_high) {
				reductions.push((index, once(low..=high).collect()));
			}
		}
		Ok(Visit {
			reductions,
			entailed,
		})
	}
}

struct LinearDirection {
	terms: Vec<(i128, Option<i128>)>,
	finite_sum: i128,
	unbounded_count: usize,
	bound: i128,
}

enum Limit {
	Lower(IntVal),
	Upper(IntVal),
}

impl LinearDirection {
	fn new(
		coefficients: &[i128],
		domains: &[(IntVal, IntVal)],
		bound: i128,
		negate: bool,
	) -> Option<Self> {
		let mut direction = Self {
			terms: Vec::with_capacity(coefficients.len()),
			finite_sum: 0,
			unbounded_count: 0,
			bound,
		};
		for (&a, &(low, high)) in coefficients.iter().zip(domains) {
			let a = if negate { a.checked_neg()? } else { a };
			let endpoint = if a > 0 { low } else { high };
			let contribution = match endpoint {
				IntVal::Int(value) => {
					let product = a.checked_mul(i128::from(value))?;
					direction.finite_sum = direction.finite_sum.checked_add(product)?;
					Some(product)
				}
				IntVal::InfNeg if a > 0 => {
					direction.unbounded_count += 1;
					None
				}
				IntVal::InfPos if a < 0 => {
					direction.unbounded_count += 1;
					None
				}
				_ => return None,
			};
			direction.terms.push((a, contribution));
		}
		Some(direction)
	}

	fn minimum(&self) -> Option<i128> {
		(self.unbounded_count == 0).then_some(self.finite_sum)
	}

	fn limit(&self, index: usize) -> Option<Limit> {
		let (coefficient, contribution) = self.terms[index];
		let other_terms = match (self.unbounded_count, contribution) {
			(0, Some(value)) => self.finite_sum.checked_sub(value)?,
			(1, None) => self.finite_sum,
			_ => return None,
		};
		let residual = self.bound.checked_sub(other_terms)?;
		let quotient = residual.checked_div(coefficient)?;
		// Division truncates toward zero. Round toward the allowed side of the bound.
		let adjust = i128::from(residual.checked_rem(coefficient)? < 0);
		if coefficient > 0 {
			let bound = i64::try_from(quotient.checked_sub(adjust)?).ok()?;
			Some(Limit::Upper(bound.into()))
		} else {
			let bound = i64::try_from(quotient.checked_add(adjust)?).ok()?;
			Some(Limit::Lower(bound.into()))
		}
	}
}

pub(crate) fn apply(
	rule: &Rule,
	visit: Visit,
	mut intersect: impl FnMut(&Value, &Value) -> Result<(), RuntimeErrorKind>,
) -> Result<(), RuntimeErrorKind> {
	for (index, allowed) in visit.reductions {
		intersect(&rule.variables[index], &allowed)?;
	}
	Ok(())
}

pub(crate) fn drain(
	rules: &[Rule],
	visit_limit: Option<usize>,
	mut intersect: impl FnMut(&Value, &Value) -> Result<bool, RuntimeErrorKind>,
) -> Result<Vec<bool>, RuntimeErrorKind> {
	let mut watchers = FxHashMap::<_, Vec<usize>>::default();
	for (index, rule) in rules.iter().enumerate() {
		for variable in rule.variables() {
			watchers
				.entry(variable.identity_key())
				.or_default()
				.push(index);
		}
	}
	let mut ready: VecDeque<_> = (0..rules.len()).collect();
	let mut queued = vec![true; rules.len()];
	let mut entailed = vec![false; rules.len()];
	for _ in 0..visit_limit.unwrap_or(usize::MAX) {
		let Some(index) = ready.pop_front() else {
			break;
		};
		queued[index] = false;
		let rule = &rules[index];
		let visit = rule.visit()?;
		entailed[index] = visit.entailed;
		apply(rule, visit, |variable, allowed| {
			if intersect(variable, allowed)? {
				for &watcher in &watchers[&variable.identity_key()] {
					if !queued[watcher] && !entailed[watcher] {
						queued[watcher] = true;
						ready.push_back(watcher);
					}
				}
			}
			Ok(())
		})?;
	}
	Ok(entailed)
}
