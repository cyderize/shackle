//! Copy advertised statistics while their solution or solver handle is valid.
use fznso::{OwnedValue, Type, TypeBase};
use serde_json::Value as Json;

#[derive(Clone)]
pub(super) struct Statistic {
	pub name: String,
	pub ty: Type,
	pub solution: bool,
	pub solver: bool,
}

#[derive(Clone, Copy)]
pub(super) enum Source {
	Solution,
	Solver,
}

pub(super) type Statistics = Vec<(String, Json)>;

pub(super) fn collect<'a>(
	descriptors: &[Statistic],
	source: Source,
	mut read: impl FnMut(&str) -> fznso::Value<'a>,
) -> Result<Statistics, String> {
	let mut result = Vec::new();
	for stat in descriptors {
		let available = match source {
			Source::Solution => stat.solution,
			Source::Solver => stat.solver,
		};
		if !available {
			continue;
		}
		let value = OwnedValue::from(read(&stat.name));
		if value == OwnedValue::None {
			continue;
		}
		let json = convert(value, stat.ty).ok_or_else(|| {
			format!(
				"invalid FZnSO statistic `{}`: expected {} with finite JSON values",
				stat.name, stat.ty
			)
		})?;
		result.push((stat.name.clone(), json));
	}
	Ok(result)
}

fn convert(value: OwnedValue, ty: Type) -> Option<Json> {
	if ty.decision {
		return None;
	}
	if ty.list_of {
		let OwnedValue::List(values) = value else {
			return None;
		};
		return values
			.into_iter()
			.map(|v| convert(v, ty.list(false)))
			.collect::<Option<Vec<_>>>()
			.map(Json::Array);
	}
	if ty.set_of {
		return match value {
			OwnedValue::IntSet(set) if ty.base == TypeBase::FznsoTypeBaseInt => Some(Json::Array(
				set.into_iter()
					.map(|r| serde_json::json!([r.start(), r.end()]))
					.collect(),
			)),
			OwnedValue::FloatSet(set) if ty.base == TypeBase::FznsoTypeBaseFloat => set
				.into_iter()
				.map(|r| {
					Some(Json::Array(vec![
						Json::Number(serde_json::Number::from_f64(*r.start())?),
						Json::Number(serde_json::Number::from_f64(*r.end())?),
					]))
				})
				.collect::<Option<Vec<_>>>()
				.map(Json::Array),
			_ => None,
		};
	}
	match value {
		OwnedValue::Bool(v) if ty.base == TypeBase::FznsoTypeBaseBool => Some(v.into()),
		OwnedValue::Int(v) if ty.base == TypeBase::FznsoTypeBaseInt => Some(v.into()),
		OwnedValue::Float(v) if ty.base == TypeBase::FznsoTypeBaseFloat => {
			serde_json::Number::from_f64(v).map(Json::Number)
		}
		OwnedValue::String(v) if ty.base == TypeBase::FznsoTypeBaseString => Some(v.into()),
		_ => None,
	}
}

#[cfg(test)]
mod tests {
	use super::*;
	const I: Type = Type::new(TypeBase::FznsoTypeBaseInt);

	#[test]
	fn reads_only_the_advertised_source_and_omits_unavailable_values() {
		let descriptors = [
			Statistic {
				name: "solution_only".into(),
				ty: I,
				solution: true,
				solver: false,
			},
			Statistic {
				name: "solver_only".into(),
				ty: I,
				solution: false,
				solver: true,
			},
			Statistic {
				name: "both".into(),
				ty: I,
				solution: true,
				solver: true,
			},
			Statistic {
				name: "unavailable".into(),
				ty: I,
				solution: true,
				solver: true,
			},
		];
		let value = OwnedValue::Int(i64::MAX);
		for (source, expected) in [
			(Source::Solution, "solution_only"),
			(Source::Solver, "solver_only"),
		] {
			let result = collect(&descriptors, source, |name| {
				assert!(name == expected || name == "both" || name == "unavailable");
				if name == "unavailable" {
					fznso::Value::none()
				} else {
					(&value).into()
				}
			})
			.unwrap();
			assert_eq!(
				result,
				[
					(expected.into(), i64::MAX.into()),
					("both".into(), i64::MAX.into())
				]
			);
		}
	}

	#[test]
	fn preserves_types_and_rejects_malformed_or_nonfinite_statistics() {
		assert_eq!(
			convert(
				OwnedValue::Bool(true),
				Type::new(TypeBase::FznsoTypeBaseBool)
			),
			Some(Json::Bool(true))
		);
		assert_eq!(
			convert(
				OwnedValue::List(vec![OwnedValue::Int(0), OwnedValue::Int(1)]),
				I.list(true)
			),
			Some(serde_json::json!([0, 1]))
		);
		assert!(convert(OwnedValue::Bool(true), I).is_none());
		assert!(
			convert(
				OwnedValue::Float(f64::INFINITY),
				Type::new(TypeBase::FznsoTypeBaseFloat)
			)
			.is_none()
		);
		let descriptor = Statistic {
			name: "broken".into(),
			ty: I,
			solution: false,
			solver: true,
		};
		let value = OwnedValue::Bool(true);
		assert!(
			collect(&[descriptor], Source::Solver, |_| (&value).into())
				.unwrap_err()
				.contains("broken")
		);
	}
}
