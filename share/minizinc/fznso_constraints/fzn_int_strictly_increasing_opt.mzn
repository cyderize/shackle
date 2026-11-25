% The constraint `int_strictly_increasing_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

include "fzn_int_strictly_increasing_opt_reif.mzn";

predicate fzn_int_strictly_increasing_opt(list of var int: xs, list of var bool: xs_occurs)
	:: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_strictly_increasing_opt: inconsistent argument lengths",
		forall (i, j in index_set(xs) where i < j) (xs_occurs[i] /\ xs_occurs[j] -> xs[i] < xs[j]),
	);
