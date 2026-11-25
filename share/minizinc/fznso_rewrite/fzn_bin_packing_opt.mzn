% Uniform-capacity optional bin packing, over the payloads' possible bins.
include "fzn_int_bin_packing_opt.mzn";

predicate fzn_bin_packing_opt(
	int: capacity,
	array [int] of var opt int: bin,
	array [int] of int: weight,
) =
	if length(bin) = 0 then
		true
	else
		let {
			array [int] of var int: values = [mzn_destruct_opt(v).2 | v in bin];
			int: first = lb_array(values);
			int: last = ub_array(values);
		} in fzn_int_bin_packing_opt(
			values,
			[occurs(v) | v in bin],
			array1d(weight),
			[capacity | k in first..last],
			first,
		)
	endif;
