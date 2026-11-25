% The constraint `int_array_arg_val_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_array_arg_val_opt(
	list of var int: xs,
	list of var bool: xs_occurs,
	int: offset,
	var int: value,
	var bool: value_occurs,
	var int: index,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_array_arg_val_opt: inconsistent argument lengths",
		exists (i in index_set(xs)) (
			index = offset + i - 1 /\
				(xs_occurs[i] = value_occurs) /\
				(value_occurs -> xs[i] = value) /\
				forall (j in index_set(xs) where j < i) (
					not (xs_occurs[j] = value_occurs /\ (value_occurs -> xs[j] = value))
				)
		),
	);
