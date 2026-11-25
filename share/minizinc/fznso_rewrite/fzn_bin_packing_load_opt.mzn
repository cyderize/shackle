% Split MiniZinc options into raw values and occurrence flags.
% mzn_destruct_opt(v).2 deliberately avoids the occurrence requirement of deopt(v).

include "fzn_int_bin_packing_load_opt.mzn";

predicate fzn_bin_packing_load_opt(
	array [int] of var int: load,
	array [int] of var opt int: bin,
	array [int] of int: weight,
) =
	fzn_int_bin_packing_load_opt(
		[mzn_destruct_opt(v).2 | v in bin],
		[occurs(v) | v in bin],
		array1d(weight),
		array1d(load),
		(min(index_set(load)) default 1),
	);
