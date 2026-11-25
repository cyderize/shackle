% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_float_strictly_increasing_opt.mzn";

predicate fzn_strictly_increasing_float_opt(array [int] of var opt float: xs) =
	fzn_float_strictly_increasing_opt([mzn_destruct_opt(v).2 | v in xs], [occurs(v) | v in xs]);
