% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_bin_packing_opt.mzn";

predicate fzn_bin_packing_capa_opt(
	array [int] of int: capacity,
	array [int] of var opt int: bin,
	array [int] of int: weight,
) =
	fzn_int_bin_packing_opt(
		[mzn_destruct_opt(v).2 | v in bin],
		[occurs(v) | v in bin],
		array1d(weight),
		array1d(capacity),
		(min(index_set(capacity)) default 1),
	);
