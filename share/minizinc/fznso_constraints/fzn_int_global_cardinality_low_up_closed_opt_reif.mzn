% The constraint `int_global_cardinality_low_up_closed_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_global_cardinality_low_up_closed_opt_reif(
	list of var int: xs,
	list of var bool: xs_occurs,
	list of int: cover,
	list of int: lower_bound,
	list of int: upper_bound,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(xs) = length(xs_occurs)) /\
			(length(cover) = length(lower_bound)) /\
			(length(cover) = length(upper_bound)),
		"int_global_cardinality_low_up_closed_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (k in index_set(cover)) (
					lower_bound[k] <=
						sum (i in index_set(xs)) (bool2int(xs_occurs[i] /\ xs[i] = cover[k])) /\
						sum (i in index_set(xs)) (bool2int(xs_occurs[i] /\ xs[i] = cover[k])) <=
							upper_bound[k]
				) /\
					forall (i in index_set(xs)) (xs_occurs[i] -> xs[i] in {c | c in cover})
			),
	);
