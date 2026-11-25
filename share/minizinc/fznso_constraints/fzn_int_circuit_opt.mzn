% The constraint `int_circuit_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

include "fzn_int_subcircuit.mzn";

include "fzn_int_circuit_opt_reif.mzn";

predicate fzn_int_circuit_opt(list of var int: xs, list of var bool: xs_occurs, int: offset)
	:: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)),
		"int_circuit_opt: inconsistent argument lengths",
		fzn_int_subcircuit(
			[if xs_occurs[i] then xs[i] else offset + i - 1 endif | i in index_set(xs)],
			offset,
		) /\
			forall (i in index_set(xs)) (xs_occurs[i] -> xs[i] != offset + i - 1),
	);
