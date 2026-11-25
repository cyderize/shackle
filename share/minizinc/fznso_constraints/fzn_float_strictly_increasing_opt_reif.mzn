% The constraint `float_strictly_increasing_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_float_strictly_increasing_opt_reif(
	list of var float: xs,
	list of var bool: xs_occurs,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"float_strictly_increasing_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (i, j in index_set(xs) where i < j) (
					xs_occurs[i] /\ xs_occurs[j] -> xs[i] < xs[j]
				)
			),
	);
