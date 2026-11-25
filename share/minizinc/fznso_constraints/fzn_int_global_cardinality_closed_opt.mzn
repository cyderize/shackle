% The constraint `int_global_cardinality_closed_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

include "fzn_int_global_cardinality_closed_opt_reif.mzn";

predicate fzn_int_global_cardinality_closed_opt(
	list of var int: xs,
	list of var bool: xs_occurs,
	list of int: cover,
	list of var int: count,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)) /\ (length(cover) = length(count)),
		"int_global_cardinality_closed_opt: inconsistent argument lengths",
		forall (k in index_set(cover)) (
			count[k] = sum (i in index_set(xs)) (bool2int(xs_occurs[i] /\ xs[i] = cover[k]))
		) /\
			forall (i in index_set(xs)) (xs_occurs[i] -> xs[i] in {c | c in cover}),
	);
