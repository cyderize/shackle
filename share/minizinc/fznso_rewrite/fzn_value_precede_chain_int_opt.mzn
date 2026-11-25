% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_value_precede_chain_opt.mzn";

predicate fzn_value_precede_chain_int_opt(
	array [int] of int: order,
	array [int] of var opt int: xs,
) =
	fzn_int_value_precede_chain_opt(
		array1d(order),
		[mzn_destruct_opt(v).2 | v in xs],
		[occurs(v) | v in xs],
	);
