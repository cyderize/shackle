% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_cumulative_opt.mzn";

predicate fzn_cumulative_opt(
	array [int] of var opt int: start,
	array [int] of var int: duration,
	array [int] of var int: resource,
	var int: capacity,
) =
	fzn_int_cumulative_opt(
		[mzn_destruct_opt(v).2 | v in start],
		[occurs(v) | v in start],
		array1d(duration),
		array1d(resource),
		capacity,
	);
