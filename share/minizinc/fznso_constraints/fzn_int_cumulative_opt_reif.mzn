% The constraint `int_cumulative_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_cumulative_opt_reif(
	list of var int: start,
	list of var bool: start_occurs,
	list of var int: duration,
	list of var int: resource,
	var int: capacity,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(start) = length(start_occurs)) /\
			(length(start) = length(duration)) /\
			(length(start) = length(resource)),
		"int_cumulative_opt_reif: inconsistent argument lengths",
		b <->
			(
				capacity >= 0 /\
					forall (j in index_set(start), endpoint in 0..1) (
						start_occurs[j] ->
							(
								let {
									var int: at = start[j] + endpoint * duration[j];
								} in sum (i in index_set(start)) (
									resource[i] *
										bool2int(
											start_occurs[i] /\
												start[i] <= at /\
												at < start[i] + duration[i],
										)
								) <=
									capacity
							)
					)
			),
	);
