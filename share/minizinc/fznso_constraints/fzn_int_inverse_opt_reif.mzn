% The constraint `int_inverse_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_inverse_opt_reif(
	list of var int: f,
	list of var bool: f_occurs,
	int: f_offset,
	list of var int: invf,
	list of var bool: invf_occurs,
	int: invf_offset,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(f) = length(f_occurs)) /\ (length(invf) = length(invf_occurs)),
		"int_inverse_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (i in index_set(f)) (
					f_occurs[i] -> f[i] in invf_offset..invf_offset + length(invf) - 1
				) /\
					forall (j in index_set(invf)) (
						invf_occurs[j] -> invf[j] in f_offset..f_offset + length(f) - 1
					) /\
					forall (i in index_set(f), j in index_set(invf)) (
						(f_occurs[i] /\ f[i] = invf_offset + j - 1) <->
							(invf_occurs[j] /\ invf[j] = f_offset + i - 1)
					)
			),
	);
