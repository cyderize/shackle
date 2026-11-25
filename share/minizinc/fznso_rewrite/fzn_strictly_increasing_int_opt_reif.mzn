% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_strictly_increasing_opt_reif.mzn";

predicate fzn_strictly_increasing_int_opt_reif(array [int] of var opt int: xs, var bool: b) =
	fzn_int_strictly_increasing_opt_reif(
		[mzn_destruct_opt(v).2 | v in xs],
		[occurs(v) | v in xs],
		b,
	);
