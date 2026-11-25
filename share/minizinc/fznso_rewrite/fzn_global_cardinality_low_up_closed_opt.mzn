% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_global_cardinality_low_up_closed_opt.mzn";

predicate fzn_global_cardinality_low_up_closed_opt(
	array [int] of var opt int: xs,
	array [int] of int: cover,
	array [int] of int: lower_bound,
	array [int] of int: upper_bound,
) =
	fzn_int_global_cardinality_low_up_closed_opt(
		[mzn_destruct_opt(v).2 | v in xs],
		[occurs(v) | v in xs],
		array1d(cover),
		array1d(lower_bound),
		array1d(upper_bound),
	);
