% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_inverse_opt.mzn";

predicate fzn_inverse_opt(array [int] of var opt int: f, array [int] of var opt int: invf) =
	fzn_int_inverse_opt(
		[mzn_destruct_opt(v).2 | v in f],
		[occurs(v) | v in f],
		(min(index_set(f)) default 1),
		[mzn_destruct_opt(v).2 | v in invf],
		[occurs(v) | v in invf],
		(min(index_set(invf)) default 1),
	);
