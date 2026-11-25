% The constraint `int_bin_packing_load_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_bin_packing_load_opt(
	list of var int: bin,
	list of var bool: bin_occurs,
	list of int: weight,
	list of var int: load,
	int: offset,
) :: mzn_delayed =
	assert(
		(length(bin) = length(bin_occurs)) /\ (length(bin) = length(weight)),
		"int_bin_packing_load_opt: inconsistent argument lengths",
		forall (i in index_set(bin)) (
			bin_occurs[i] -> bin[i] in offset..offset + length(load) - 1
		) /\
			forall (k in index_set(load)) (
				load[k] =
					sum (i in index_set(bin)) (
						weight[i] * bool2int(bin_occurs[i] /\ bin[i] = offset + k - 1)
					)
			),
	);
