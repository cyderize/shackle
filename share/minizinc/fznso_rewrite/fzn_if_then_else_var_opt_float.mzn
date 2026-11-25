% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_float_if_then_else_opt.mzn";

predicate fzn_if_then_else_var_opt_float(
	array [int] of var bool: c,
	array [int] of var opt float: x,
	var opt float: y,
) =
	fzn_float_if_then_else_opt(
		array1d(c),
		[mzn_destruct_opt(v).2 | v in x],
		[occurs(v) | v in x],
		mzn_destruct_opt(y).2,
		occurs(y),
	);
