//! Reconstruction of public, typed values from fixed interpreter outputs.
use rangelist::IntervalIterator;
use shackle_runtime::{DataView, IntVal, Value as RuntimeValue};

use super::error;
use crate::{
	Result, Type, Value,
	value::{Array, EnumRangeInclusive, EnumValue, Index, Polarity, Set},
};

pub(super) fn convert(value: &RuntimeValue, ty: &Type) -> Result<Value> {
	if ty.is_opt() {
		let DataView::Seq(seq) = value.deref() else {
			return Err(error("invalid optional output representation"));
		};
		let members: Vec<_> = seq.iter().collect();
		if members.len() != 2 {
			return Err(error("invalid optional output arity"));
		}
		return match integer(members[0])? {
			0 => Ok(Value::Absent),
			1 => nonopt(members[1], ty),
			_ => Err(error("invalid optional output presence flag")),
		};
	}
	nonopt(value, ty)
}

fn integer(value: &RuntimeValue) -> Result<i64> {
	match value.deref() {
		DataView::Int(IntVal::Int(value)) => Ok(value),
		_ => Err(error("expected a finite integer in runtime output")),
	}
}

fn enum_value(ty: &std::sync::Arc<crate::Enum>, value: i64) -> Result<EnumValue> {
	let pos = usize::try_from(value).map_err(|_| error("invalid enum ordinal in output"))?;
	if pos == 0 || pos > ty.len() {
		return Err(error("enum ordinal outside output type"));
	}
	Ok(EnumValue::from_enum_and_pos(ty.clone(), pos))
}

fn nonopt(value: &RuntimeValue, ty: &Type) -> Result<Value> {
	Ok(match (value.deref(), ty) {
		(DataView::Int(IntVal::Int(i)), Type::Boolean(_)) if i == 0 || i == 1 => {
			Value::Boolean(i == 1)
		}
		(DataView::Int(IntVal::Int(i)), Type::Integer(_)) => Value::Integer(i),
		(DataView::Int(IntVal::InfPos), Type::Integer(_)) => Value::Infinity(Polarity::Pos),
		(DataView::Int(IntVal::InfNeg), Type::Integer(_)) => Value::Infinity(Polarity::Neg),
		(DataView::Float(f), Type::Float(_)) => Value::Float(f.into()),
		(DataView::Str(s), Type::String(_)) => Value::String(s.into()),
		(DataView::Int(IntVal::Int(i)), Type::Enum(_, e)) => Value::Enum(enum_value(e, i)?),
		(DataView::Seq(seq), Type::Tuple(_, fields)) => {
			if seq.len() != fields.len() {
				return Err(error("tuple output arity mismatch"));
			}
			Value::Tuple(
				seq.iter()
					.zip(fields.iter())
					.map(|(v, t)| convert(v, t))
					.collect::<Result<_>>()?,
			)
		}
		(DataView::Seq(seq), Type::Record(_, fields)) => {
			if seq.len() != fields.len() {
				return Err(error("record output arity mismatch"));
			}
			Value::Record(
				seq.iter()
					.zip(fields.iter())
					.map(|(v, (name, t))| Ok((name.clone(), convert(v, t)?)))
					.collect::<Result<_>>()?,
			)
		}
		(DataView::Seq(seq), Type::Array { dim, element, .. }) => {
			if seq.dims() != dim.len() {
				return Err(error("array output rank mismatch"));
			}
			let indices = seq
				.dims_iter()
				.zip(dim)
				.map(|((lb, ub), ty)| {
					Ok(match ty {
						Type::Integer(_) => Index::Integer(lb..=ub),
						Type::Enum(_, e) if lb <= ub => Index::Enum(EnumRangeInclusive::new(
							enum_value(e, lb)?,
							enum_value(e, ub)?,
						)),
						Type::Enum(_, e) => Index::Enum(
							EnumRangeInclusive::from_enum_and_positions(e.clone(), 1, 0),
						),
						_ => return Err(error("unsupported output array index type")),
					})
				})
				.collect::<Result<_>>()?;
			let members = seq
				.iter()
				.map(|v| convert(v, element))
				.collect::<Result<_>>()?;
			Value::Array(Array::new(indices, members))
		}
		(DataView::FloatSet(set), Type::Set(_, element))
			if matches!(&**element, Type::Float(_)) =>
		{
			Value::Set(Set::Float(
				set.intervals()
					.map(|r| f64::from(*r.start())..=f64::from(*r.end()))
					.collect(),
			))
		}
		(DataView::IntSet(set), Type::Set(_, element)) => {
			let ranges = set
				.intervals()
				.map(|r| {
					let (IntVal::Int(lb), IntVal::Int(ub)) = (*r.start(), *r.end()) else {
						return Err(error("unbounded output sets are unsupported"));
					};
					Ok(lb..=ub)
				})
				.collect::<Result<Vec<_>>>()?;
			Value::Set(match &**element {
				Type::Integer(_) => Set::Int(ranges),
				Type::Enum(_, e) => Set::Enum(
					ranges
						.into_iter()
						.map(|r| {
							Ok(EnumRangeInclusive::new(
								enum_value(e, *r.start())?,
								enum_value(e, *r.end())?,
							))
						})
						.collect::<Result<_>>()?,
				),
				_ => return Err(error("unsupported output set element type")),
			})
		}
		_ => {
			return Err(error(format!(
				"unsupported runtime output representation for {ty}"
			)));
		}
	})
}

#[cfg(test)]
mod tests {
	use super::*;
	use crate::OptType;

	#[test]
	fn reconstructs_float_range_sets() {
		let ranges = [0.25..=0.5, 2.0..=3.0];
		let parameter: RuntimeValue = ranges
			.iter()
			.map(|r| shackle_runtime::FloatVal::from(*r.start())..=(*r.end()).into())
			.collect();
		let ty = Type::Set(OptType::NonOpt, Box::new(Type::Float(OptType::NonOpt)));
		assert_eq!(
			convert(&parameter, &ty).unwrap(),
			Value::Set(Set::Float(ranges.into()))
		);
	}

	#[test]
	fn reconstructs_nested_optional_records_and_indexed_arrays() {
		let array = RuntimeValue::from_iter([RuntimeValue::from(2), RuntimeValue::from(3)])
			.with_dim([(-1, 0)]);
		let tuple = RuntimeValue::from_iter([RuntimeValue::from(true), array]);
		let record = RuntimeValue::from_iter([tuple]);
		let ty = Type::Record(
			OptType::NonOpt,
			vec![(
				"values".into(),
				Type::Array {
					opt: OptType::Opt,
					dim: vec![Type::Integer(OptType::NonOpt)].into(),
					element: Box::new(Type::Integer(OptType::NonOpt)),
				},
			)]
			.into(),
		);
		let Value::Record(record) = convert(&record, &ty).unwrap() else {
			panic!()
		};
		let Value::Array(array) = &record["values"] else {
			panic!()
		};
		assert_eq!(array.iter().next().unwrap().0, vec![Value::Integer(-1)]);
		assert_eq!(array.iter().last().unwrap().1, &Value::Integer(3));
		let absent = RuntimeValue::from_iter([RuntimeValue::from(false), RuntimeValue::from(0)]);
		assert_eq!(
			convert(&absent, &Type::Integer(OptType::Opt)).unwrap(),
			Value::Absent
		);
	}
}
