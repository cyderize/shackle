% The constraint `float_if_then_else_opt`, with explicit values and occurrence flags.
% Registry snapshot: FZnSO 0ad6561 (2026-11-30).
% Absent payloads are unconstrained; no optional values cross the interface.

predicate fzn_float_if_then_else_opt(
	list of var bool: conditions,
	list of var float: values,
	list of var bool: values_occurs,
	var float: result,
	var bool: result_occurs,
) :: mzn_delayed =
	assert(
		(length(values) = length(values_occurs)) /\ (length(conditions) = length(values)),
		"float_if_then_else_opt: inconsistent argument lengths",
		forall (i in index_set(conditions)) (
			conditions[i] /\ forall (j in index_set(conditions) where j < i) (not conditions[j]) ->
				(result_occurs = values_occurs[i] /\ (result_occurs -> result = values[i]))
		),
	);
