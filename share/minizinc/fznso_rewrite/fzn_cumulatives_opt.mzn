% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_cumulatives_opt.mzn";

predicate fzn_cumulatives_opt(
	array [int] of var opt int: start,
	array [int] of var int: duration,
	array [int] of var int: resource,
	array [int] of var int: machine,
	array [int] of var int: bound,
	bool: is_upper_bound,
	int: min_machine,
) =
	fzn_int_cumulatives_opt(
		[mzn_destruct_opt(v).2 | v in start],
		[occurs(v) | v in start],
		array1d(duration),
		array1d(resource),
		array1d(machine),
		array1d(bound),
		min_machine,
		is_upper_bound,
	);
