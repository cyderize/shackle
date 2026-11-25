% The constraint `int_table_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_table_opt_reif(
	list of var int: xs,
	list of var bool: xs_occurs,
	list of int: tuples,
	list of bool: tuples_occurs,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)) /\
			(length(tuples) = length(tuples_occurs)) /\
			(if length(xs) = 0 then true else length(tuples) mod length(xs) = 0 endif),
		"int_table_opt_reif: inconsistent argument lengths",
		b <->
			(
				if length(xs) = 0 then
					true
				else
					exists (row in 1..length(tuples) div length(xs)) (
						forall (j in index_set(xs)) (
							xs_occurs[j] /\ tuples_occurs[(row - 1) * length(xs) + j] ->
								xs[j] = tuples[(row - 1) * length(xs) + j]
						)
					)
				endif
			),
	);
