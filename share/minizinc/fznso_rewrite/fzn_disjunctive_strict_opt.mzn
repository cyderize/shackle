% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_disjunctive_strict_opt.mzn";

predicate fzn_disjunctive_strict_opt(
	array [int] of var opt int: start,
	array [int] of var int: duration,
) =
	fzn_int_disjunctive_strict_opt(
		[mzn_destruct_opt(v).2 | v in start],
		[occurs(v) | v in start],
		array1d(duration),
	);
