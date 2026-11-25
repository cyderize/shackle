% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_bool_array_arg_val_opt.mzn";

predicate fzn_arg_val_bool_opt(array [int] of var opt bool: xs, var opt bool: value, var int: idx) =
	fzn_bool_array_arg_val_opt(
		[mzn_destruct_opt(v).2 | v in xs],
		[occurs(v) | v in xs],
		(min(index_set(xs)) default 1),
		mzn_destruct_opt(value).2,
		occurs(value),
		idx,
	);
