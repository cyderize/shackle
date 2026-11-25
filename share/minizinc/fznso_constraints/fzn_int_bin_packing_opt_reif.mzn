% The constraint `int_bin_packing_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_bin_packing_opt_reif(
	list of var int: bin,
	list of var bool: bin_occurs,
	list of int: weight,
	list of int: capacity,
	int: offset,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(bin) = length(bin_occurs)) /\ (length(bin) = length(weight)),
		"int_bin_packing_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (i in index_set(bin)) (
					bin_occurs[i] -> bin[i] in offset..offset + length(capacity) - 1
				) /\
					forall (k in index_set(capacity)) (
						sum (i in index_set(bin)) (
							weight[i] * bool2int(bin_occurs[i] /\ bin[i] = offset + k - 1)
						) <=
							capacity[k]
					)
			),
	);
