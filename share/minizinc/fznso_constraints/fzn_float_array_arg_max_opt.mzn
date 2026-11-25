% The constraint `float_array_arg_max_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_float_array_arg_max_opt(
	list of var float: xs,
	list of var bool: xs_occurs,
	int: offset,
	var int: index,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"float_array_arg_max_opt: inconsistent argument lengths",
		(not exists(xs_occurs) /\ index = offset) \/
			exists (i in index_set(xs)) (
				xs_occurs[i] /\
					index = offset + i - 1 /\
					forall (j in index_set(xs)) (
						xs_occurs[j] -> (xs[j] <= xs[i] /\ (j < i -> xs[j] < xs[i]))
					)
			),
	);
