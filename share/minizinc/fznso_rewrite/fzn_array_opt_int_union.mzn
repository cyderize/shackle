% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_array_union_opt.mzn";

predicate fzn_array_opt_int_union(array [int] of var opt int: x, var set of int: y) =
	fzn_int_array_union_opt([mzn_destruct_opt(v).2 | v in x], [occurs(v) | v in x], y);
