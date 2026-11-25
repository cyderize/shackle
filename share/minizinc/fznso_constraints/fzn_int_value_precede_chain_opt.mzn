% The constraint `int_value_precede_chain_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

include "fzn_int_value_precede_chain_opt_reif.mzn";

predicate fzn_int_value_precede_chain_opt(
	list of int: values,
	list of var int: xs,
	list of var bool: xs_occurs,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_value_precede_chain_opt: inconsistent argument lengths",
		forall (k in 1..length(values) - 1, j in index_set(xs)) (
			xs_occurs[j] /\ xs[j] = values[k + 1] ->
				exists (i in index_set(xs) where i < j) (xs_occurs[i] /\ xs[i] = values[k])
		),
	);
