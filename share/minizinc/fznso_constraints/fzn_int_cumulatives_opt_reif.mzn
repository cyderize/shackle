% The constraint `int_cumulatives_opt_reif`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_int_cumulatives_opt_reif(
	list of var int: start,
	list of var bool: start_occurs,
	list of var int: duration,
	list of var int: resource,
	list of var int: machine,
	list of var int: capacity,
	int: capacity_offset,
	bool: is_upper_bound,
	var bool: b,
) :: mzn_delayed =
	assert(
		(length(start) = length(start_occurs)) /\
			(length(start) = length(duration)) /\
			(length(start) = length(resource)) /\
			(length(start) = length(machine)),
		"int_cumulatives_opt_reif: inconsistent argument lengths",
		b <->
			(
				forall (i in index_set(start)) (
					start_occurs[i] ->
						machine[i] in capacity_offset..capacity_offset + length(capacity) - 1
				) /\
					forall (k in index_set(capacity), j in index_set(start), endpoint in 0..1) (
						start_occurs[
							j,
						] ->
							(
								let {
									var int: at = start[j] + endpoint * duration[j];
									array [int] of var bool: running = [
										start_occurs[i] /\
											machine[i] = capacity_offset + k - 1 /\
											start[i] <= at /\
											at < start[i] + duration[i] |
											i in index_set(start),
									];
									var int: load =
										sum (i in index_set(start)) (
											resource[i] * bool2int(running[i])
										);
								} in exists(running) ->
									if is_upper_bound then
										load <= capacity[k]
									else
										load >= capacity[k]
									endif
							)
					)
			),
	);
