% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_table_opt.mzn";

predicate fzn_table_int_opt(array [int] of var opt int: xs, array [int, int] of opt int: tuples) =
	fzn_int_table_opt(
		[mzn_destruct_opt(v).2 | v in xs],
		[occurs(v) | v in xs],
		[mzn_destruct_opt(v).2 | v in array1d(tuples)],
		[occurs(v) | v in array1d(tuples)],
	);
