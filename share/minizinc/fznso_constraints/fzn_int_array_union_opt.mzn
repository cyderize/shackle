% The constraint `int_array_union_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_array_union_opt(
	list of var int: xs,
	list of var bool: xs_occurs,
	var set of int: result,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_array_union_opt: inconsistent argument lengths",
		result = {xs[i] | i in index_set(xs) where xs_occurs[i]},
	);
