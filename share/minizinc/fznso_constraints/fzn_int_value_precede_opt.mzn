% The constraint `int_value_precede_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

include "fzn_int_value_precede_opt_reif.mzn";

predicate fzn_int_value_precede_opt(
	int: s,
	int: t,
	list of var int: xs,
	list of var bool: xs_occurs,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_value_precede_opt: inconsistent argument lengths",
		forall (j in index_set(xs)) (
			xs_occurs[j] /\ xs[j] = t ->
				exists (i in index_set(xs) where i < j) (xs_occurs[i] /\ xs[i] = s)
		),
	);
