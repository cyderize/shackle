% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_float_array_arg_min_opt.mzn";

predicate fzn_minimum_arg_float_opt(array [int] of var opt float: xs, var int: idx) =
	fzn_float_array_arg_min_opt(
		[mzn_destruct_opt(v).2 | v in xs],
		[occurs(v) | v in xs],
		(min(index_set(xs)) default 1),
		idx,
	);
