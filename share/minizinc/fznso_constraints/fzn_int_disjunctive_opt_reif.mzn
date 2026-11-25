% The constraint `int_disjunctive_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_disjunctive_opt_reif(
	list of var int: start,
	list of var bool: start_occurs,
	list of var int: duration,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(start) = length(start_occurs)) /\ (length(start) = length(duration)),
		"int_disjunctive_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (i, j in index_set(start) where i < j) (
					start_occurs[i] /\ start_occurs[j] ->
						duration[i] = 0 \/
							duration[j] = 0 \/
							start[i] + duration[i] <= start[j] \/
							start[j] + duration[j] <= start[i]
				)
			),
	);
