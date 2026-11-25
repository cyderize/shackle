% The constraint `int_value_precede_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_value_precede_opt_reif(
	int: s,
	int: t,
	list of var int: xs,
	list of var bool: xs_occurs,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_value_precede_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (j in index_set(xs)) (
					xs_occurs[j] /\ xs[j] = t ->
						exists (i in index_set(xs) where i < j) (xs_occurs[i] /\ xs[i] = s)
				)
			),
	);
