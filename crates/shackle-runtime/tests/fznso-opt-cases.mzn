% MIT License
%
% Copyright (c) 2026 Jip J. Dekker
%
% Permission is hereby granted, free of charge, to any person obtaining a copy
% of this software and associated documentation files (the "Software"), to deal
% in the Software without restriction, including without limitation the rights
% to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
% copies of the Software, and to permit persons to whom the Software is
% furnished to do so, subject to the following conditions:
%
% The above copyright notice and this permission notice shall be included in all
% copies or substantial portions of the Software.
%
% THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
% IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
% FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
% AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
% LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
% OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
% SOFTWARE.
%
% Reference cases sampled from FZnSO bbb49c3 optional.py (MIT licensed).
% Expected results come from its independent Python definitions.
% check_* denotes a parameter-only instantiation of the actual decomposition.
% int_all_different_opt: two values for three elements, so one has to be left out
constraint (check_int_all_different_opt([2, 1, 2], [false, false, false])) = true;
constraint (check_int_all_different_opt([1, 2, 2], [true, true, true])) = false;
constraint (check_int_all_different_opt([1, 1, 1], [false, false, false])) = true;
constraint (check_int_all_different_opt([2, 2, 2], [false, false, false])) = true;
% int_all_different_opt_reif: reified: two values for three elements, so one has to be left out
constraint (check_int_all_different_opt_reif([1, 2, 2], [false, true, false], false)) = false;
constraint (check_int_all_different_opt_reif([1, 2, 1], [false, false, true], true)) = true;
constraint (check_int_all_different_opt_reif([1, 1, 1], [false, false, false], true)) = true;
constraint (check_int_all_different_opt_reif([2, 2, 2], [false, false, false], false)) = false;
% int_all_different_opt: implied: two values for three elements, so one has to be left out
constraint (true -> check_int_all_different_opt([2, 2, 1], [true, false, false])) = true;
constraint (true -> check_int_all_different_opt([1, 1, 2], [true, true, true])) = false;
constraint (true -> check_int_all_different_opt([1, 1, 1], [false, false, false])) = true;
constraint (false -> check_int_all_different_opt([2, 2, 2], [false, false, false])) = true;
% int_global_cardinality_opt: an element that does not occur counts for no value
constraint (check_int_global_cardinality_opt([2, 1], [false, false], [1, 2], [2, 1])) = false;
constraint (check_int_global_cardinality_opt([2, 1], [true, false], [1, 2], [0, 1])) = true;
constraint (check_int_global_cardinality_opt([1, 1], [false, false], [1, 2], [0, 0])) = true;
constraint (check_int_global_cardinality_opt([3, 3], [false, false], [1, 2], [2, 2])) = false;
% int_global_cardinality_opt: zero is covered, so the value given to a missing element must avoid it
constraint (check_int_global_cardinality_opt([0, 1], [false, true], [0, 1], [0, 1])) = true;
constraint (check_int_global_cardinality_opt([1, 1], [false, true], [0, 1], [1, 0])) = false;
constraint (check_int_global_cardinality_opt([0, 0], [false, false], [0, 1], [0, 0])) = true;
constraint (check_int_global_cardinality_opt([1, 1], [false, false], [0, 1], [2, 2])) = false;
% int_global_cardinality_closed_opt: only an element that occurs has to take a covered value
constraint (check_int_global_cardinality_closed_opt([3, 3], [true, true], [1, 2], [0, 1])) = false;
constraint (check_int_global_cardinality_closed_opt([1, 2], [false, true], [1, 2], [0, 1])) = true;
constraint (check_int_global_cardinality_closed_opt([1, 1], [false, false], [1, 2], [0, 0])) = true;
constraint (check_int_global_cardinality_closed_opt([3, 3], [false, false], [1, 2], [2, 2])) = false;
% int_global_cardinality_closed_opt_reif: reified: only an element that occurs has to take a covered value
constraint (check_int_global_cardinality_closed_opt_reif([2, 2], [true, true], [1, 2], [2, 2], false)) = true;
constraint (check_int_global_cardinality_closed_opt_reif([1, 2], [true, true], [1, 2], [0, 0], true)) = false;
constraint (check_int_global_cardinality_closed_opt_reif([1, 1], [false, false], [1, 2], [0, 0], true)) = true;
constraint (check_int_global_cardinality_closed_opt_reif([3, 3], [false, false], [1, 2], [2, 2], false)) = true;
% int_global_cardinality_closed_opt: implied: only an element that occurs has to take a covered value
constraint (true -> check_int_global_cardinality_closed_opt([3, 3], [false, false], [1, 2], [1, 2])) = false;
constraint (false -> check_int_global_cardinality_closed_opt([3, 3], [false, false], [1, 2], [2, 1])) = true;
constraint (true -> check_int_global_cardinality_closed_opt([1, 1], [false, false], [1, 2], [0, 0])) = true;
constraint (false -> check_int_global_cardinality_closed_opt([3, 3], [false, false], [1, 2], [2, 2])) = true;
% int_global_cardinality_low_up_opt: a lower bound of one, which a missing element cannot meet
constraint (check_int_global_cardinality_low_up_opt([3, 1, 3], [true, false, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (check_int_global_cardinality_low_up_opt([2, 2, 1], [true, true, false], [1, 2], [0, 1], [1, 2])) = true;
constraint (check_int_global_cardinality_low_up_opt([1, 1, 1], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (check_int_global_cardinality_low_up_opt([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
% int_global_cardinality_low_up_opt_reif: reified: a lower bound of one, which a missing element cannot meet
constraint (check_int_global_cardinality_low_up_opt_reif([1, 3, 2], [true, false, false], [1, 2], [0, 1], [1, 2], true)) = false;
constraint (check_int_global_cardinality_low_up_opt_reif([2, 2, 1], [true, true, false], [1, 2], [0, 1], [1, 2], true)) = true;
constraint (check_int_global_cardinality_low_up_opt_reif([1, 1, 1], [false, false, false], [1, 2], [0, 1], [1, 2], true)) = false;
constraint (check_int_global_cardinality_low_up_opt_reif([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2], false)) = true;
% int_global_cardinality_low_up_opt: implied: a lower bound of one, which a missing element cannot meet
constraint (false -> check_int_global_cardinality_low_up_opt([3, 2, 2], [true, false, false], [1, 2], [0, 1], [1, 2])) = true;
constraint (true -> check_int_global_cardinality_low_up_opt([1, 3, 1], [true, true, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (true -> check_int_global_cardinality_low_up_opt([1, 1, 1], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (false -> check_int_global_cardinality_low_up_opt([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2])) = true;
% int_global_cardinality_low_up_closed_opt: bounds and closure together, over the elements that occur
constraint (check_int_global_cardinality_low_up_closed_opt([1, 3, 2], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (check_int_global_cardinality_low_up_closed_opt([2, 1, 1], [true, false, false], [1, 2], [0, 1], [1, 2])) = true;
constraint (check_int_global_cardinality_low_up_closed_opt([1, 1, 1], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (check_int_global_cardinality_low_up_closed_opt([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
% int_global_cardinality_low_up_closed_opt_reif: reified: bounds and closure together, over the elements that occur
constraint (check_int_global_cardinality_low_up_closed_opt_reif([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2], false)) = true;
constraint (check_int_global_cardinality_low_up_closed_opt_reif([3, 3, 1], [false, false, true], [1, 2], [0, 1], [1, 2], true)) = false;
constraint (check_int_global_cardinality_low_up_closed_opt_reif([1, 1, 1], [false, false, false], [1, 2], [0, 1], [1, 2], true)) = false;
constraint (check_int_global_cardinality_low_up_closed_opt_reif([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2], false)) = true;
% int_global_cardinality_low_up_closed_opt: implied: bounds and closure together, over the elements that occur
constraint (false -> check_int_global_cardinality_low_up_closed_opt([1, 1, 2], [true, true, true], [1, 2], [0, 1], [1, 2])) = true;
constraint (true -> check_int_global_cardinality_low_up_closed_opt([3, 3, 3], [true, true, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (true -> check_int_global_cardinality_low_up_closed_opt([1, 1, 1], [false, false, false], [1, 2], [0, 1], [1, 2])) = false;
constraint (false -> check_int_global_cardinality_low_up_closed_opt([3, 3, 3], [false, false, false], [1, 2], [0, 1], [1, 2])) = true;
% int_increasing_opt: a missing middle element, whose neighbours are still compared
constraint (check_int_increasing_opt([2, 2, 1], [false, false, true])) = true;
constraint (check_int_increasing_opt([1, 2, 1], [false, true, true])) = false;
constraint (check_int_increasing_opt([1, 1, 1], [false, false, false])) = true;
constraint (check_int_increasing_opt([2, 2, 2], [false, false, false])) = true;
% int_increasing_opt_reif: reified: a missing middle element, whose neighbours are still compared
constraint (check_int_increasing_opt_reif([2, 1, 1], [false, true, true], false)) = false;
constraint (check_int_increasing_opt_reif([2, 1, 2], [true, false, true], true)) = true;
constraint (check_int_increasing_opt_reif([1, 1, 1], [false, false, false], true)) = true;
constraint (check_int_increasing_opt_reif([2, 2, 2], [false, false, false], false)) = false;
% int_increasing_opt: implied: a missing middle element, whose neighbours are still compared
constraint (false -> check_int_increasing_opt([2, 1, 1], [true, false, true])) = true;
constraint (true -> check_int_increasing_opt([2, 2, 1], [false, true, true])) = false;
constraint (true -> check_int_increasing_opt([1, 1, 1], [false, false, false])) = true;
constraint (false -> check_int_increasing_opt([2, 2, 2], [false, false, false])) = true;
% int_strictly_increasing_opt: equal neighbours across a missing element are still rejected
constraint (check_int_strictly_increasing_opt([2, 3, 1], [false, false, false])) = true;
constraint (check_int_strictly_increasing_opt([3, 2, 3], [true, false, true])) = false;
constraint (check_int_strictly_increasing_opt([1, 1, 1], [false, false, false])) = true;
constraint (check_int_strictly_increasing_opt([3, 3, 3], [false, false, false])) = true;
% int_strictly_increasing_opt_reif: reified: equal neighbours across a missing element are still rejected
constraint (check_int_strictly_increasing_opt_reif([1, 1, 2], [false, true, false], false)) = false;
constraint (check_int_strictly_increasing_opt_reif([2, 2, 3], [true, false, false], true)) = true;
constraint (check_int_strictly_increasing_opt_reif([1, 1, 1], [false, false, false], true)) = true;
constraint (check_int_strictly_increasing_opt_reif([3, 3, 3], [false, false, false], false)) = false;
% int_strictly_increasing_opt: implied: equal neighbours across a missing element are still rejected
constraint (true -> check_int_strictly_increasing_opt([2, 3, 1], [true, false, true])) = false;
constraint (true -> check_int_strictly_increasing_opt([2, 2, 2], [false, false, false])) = true;
constraint (true -> check_int_strictly_increasing_opt([1, 1, 1], [false, false, false])) = true;
constraint (false -> check_int_strictly_increasing_opt([3, 3, 3], [false, false, false])) = true;
% int_value_precede_opt: an earlier value that does not occur precedes nothing
constraint (check_int_value_precede_opt(1, 2, [0, 0, 1], [false, true, true])) = true;
constraint (check_int_value_precede_opt(1, 2, [0, 2, 2], [false, true, false])) = false;
constraint (check_int_value_precede_opt(1, 2, [0, 0, 0], [false, false, false])) = true;
constraint (check_int_value_precede_opt(1, 2, [2, 2, 2], [false, false, false])) = true;
% int_value_precede_opt_reif: reified: an earlier value that does not occur precedes nothing
constraint (check_int_value_precede_opt_reif(1, 2, [1, 1, 2], [false, true, false], false)) = false;
constraint (check_int_value_precede_opt_reif(1, 2, [2, 0, 1], [true, true, true], false)) = true;
constraint (check_int_value_precede_opt_reif(1, 2, [0, 0, 0], [false, false, false], true)) = true;
constraint (check_int_value_precede_opt_reif(1, 2, [2, 2, 2], [false, false, false], false)) = false;
% int_value_precede_opt: implied: an earlier value that does not occur precedes nothing
constraint (true -> check_int_value_precede_opt(1, 2, [2, 1, 1], [true, true, true])) = false;
constraint (true -> check_int_value_precede_opt(1, 2, [1, 2, 1], [false, false, false])) = true;
constraint (true -> check_int_value_precede_opt(1, 2, [0, 0, 0], [false, false, false])) = true;
constraint (false -> check_int_value_precede_opt(1, 2, [2, 2, 2], [false, false, false])) = true;
% int_value_precede_chain_opt: a chain of three, broken where a link does not occur
constraint (check_int_value_precede_chain_opt([1, 2, 3], [3, 1, 1], [true, false, true])) = false;
constraint (check_int_value_precede_chain_opt([1, 2, 3], [3, 1, 2], [false, true, false])) = true;
constraint (check_int_value_precede_chain_opt([1, 2, 3], [1, 1, 1], [false, false, false])) = true;
constraint (check_int_value_precede_chain_opt([1, 2, 3], [3, 3, 3], [false, false, false])) = true;
% int_value_precede_chain_opt_reif: reified: a chain of three, broken where a link does not occur
constraint (check_int_value_precede_chain_opt_reif([1, 2, 3], [2, 2, 2], [false, false, true], true)) = false;
constraint (check_int_value_precede_chain_opt_reif([1, 2, 3], [2, 2, 1], [false, false, true], true)) = true;
constraint (check_int_value_precede_chain_opt_reif([1, 2, 3], [1, 1, 1], [false, false, false], true)) = true;
constraint (check_int_value_precede_chain_opt_reif([1, 2, 3], [3, 3, 3], [false, false, false], false)) = false;
% int_value_precede_chain_opt: implied: a chain of three, broken where a link does not occur
constraint (true -> check_int_value_precede_chain_opt([1, 2, 3], [1, 1, 1], [true, false, false])) = true;
constraint (true -> check_int_value_precede_chain_opt([1, 2, 3], [2, 1, 3], [true, true, true])) = false;
constraint (true -> check_int_value_precede_chain_opt([1, 2, 3], [1, 1, 1], [false, false, false])) = true;
constraint (false -> check_int_value_precede_chain_opt([1, 2, 3], [3, 3, 3], [false, false, false])) = true;
% int_inverse_opt: an element occurs exactly when its image points back at it
constraint (check_int_inverse_opt([2, 1], [true, false], 1, [1, 1], [false, true], 1)) = true;
constraint (check_int_inverse_opt([2, 1], [false, false], 1, [1, 1], [false, true], 1)) = false;
constraint (check_int_inverse_opt([1, 1], [false, false], 1, [1, 1], [false, false], 1)) = true;
constraint (check_int_inverse_opt([2, 2], [false, false], 1, [2, 2], [false, false], 1)) = true;
% int_inverse_opt_reif: reified: an element occurs exactly when its image points back at it
constraint (check_int_inverse_opt_reif([1, 2], [false, true], 1, [2, 2], [false, true], 1, true)) = true;
constraint (check_int_inverse_opt_reif([1, 2], [false, true], 1, [1, 1], [false, true], 1, true)) = false;
constraint (check_int_inverse_opt_reif([1, 1], [false, false], 1, [1, 1], [false, false], 1, true)) = true;
constraint (check_int_inverse_opt_reif([2, 2], [false, false], 1, [2, 2], [false, false], 1, false)) = false;
% int_inverse_opt: implied: an element occurs exactly when its image points back at it
constraint (false -> check_int_inverse_opt([1, 2], [true, true], 1, [1, 1], [true, false], 1)) = true;
constraint (true -> check_int_inverse_opt([1, 1], [false, true], 1, [2, 2], [false, false], 1)) = false;
constraint (true -> check_int_inverse_opt([1, 1], [false, false], 1, [1, 1], [false, false], 1)) = true;
constraint (false -> check_int_inverse_opt([2, 2], [false, false], 1, [2, 2], [false, false], 1)) = true;
% int_inverse_opt: the two arrays numbered from different offsets
constraint (check_int_inverse_opt([5, 6], [true, false], 0, [1, 1], [true, true], 5)) = false;
constraint (check_int_inverse_opt([5, 6], [false, true], 0, [0, 1], [false, true], 5)) = true;
constraint (check_int_inverse_opt([5, 5], [false, false], 0, [0, 0], [false, false], 5)) = true;
constraint (check_int_inverse_opt([6, 6], [false, false], 0, [1, 1], [false, false], 5)) = true;
% int_cumulative_opt: a capacity of one, met only by leaving tasks out or apart
constraint (check_int_cumulative_opt([1, 0, 2], [false, false, false], [2, 1, 1], [1, 1, 1], 1)) = true;
constraint (check_int_cumulative_opt([0, 1, 0], [true, false, true], [2, 1, 1], [1, 1, 1], 1)) = false;
constraint (check_int_cumulative_opt([0, 0, 0], [false, false, false], [2, 1, 1], [1, 1, 1], 1)) = true;
constraint (check_int_cumulative_opt([2, 2, 2], [false, false, false], [2, 1, 1], [1, 1, 1], 1)) = true;
% int_cumulative_opt_reif: reified: a capacity of one, met only by leaving tasks out or apart
constraint (check_int_cumulative_opt_reif([2, 2, 0], [true, true, false], [2, 1, 1], [1, 1, 1], 1, true)) = false;
constraint (check_int_cumulative_opt_reif([0, 1, 1], [false, true, true], [2, 1, 1], [1, 1, 1], 1, false)) = true;
constraint (check_int_cumulative_opt_reif([0, 0, 0], [false, false, false], [2, 1, 1], [1, 1, 1], 1, true)) = true;
constraint (check_int_cumulative_opt_reif([2, 2, 2], [false, false, false], [2, 1, 1], [1, 1, 1], 1, false)) = false;
% int_cumulative_opt: implied: a capacity of one, met only by leaving tasks out or apart
constraint (true -> check_int_cumulative_opt([0, 1, 1], [false, false, false], [2, 1, 1], [1, 1, 1], 1)) = true;
constraint (true -> check_int_cumulative_opt([0, 1, 1], [true, true, false], [2, 1, 1], [1, 1, 1], 1)) = false;
constraint (true -> check_int_cumulative_opt([0, 0, 0], [false, false, false], [2, 1, 1], [1, 1, 1], 1)) = true;
constraint (false -> check_int_cumulative_opt([2, 2, 2], [false, false, false], [2, 1, 1], [1, 1, 1], 1)) = true;
% int_cumulatives_opt: an upper bound, which a task that does not occur cannot break
constraint (check_int_cumulatives_opt([1, 1], [false, true], [1, 1], [1, 1], [1, 2], [1, 1], 1, true)) = true;
constraint (check_int_cumulatives_opt([1, 1], [true, true], [1, 1], [1, 1], [2, 2], [1, 1], 1, true)) = false;
constraint (check_int_cumulatives_opt([0, 0], [false, false], [1, 1], [1, 1], [1, 1], [1, 1], 1, true)) = true;
constraint (check_int_cumulatives_opt([1, 1], [false, false], [1, 1], [1, 1], [2, 2], [1, 1], 1, true)) = true;
% int_cumulatives_opt_reif: reified: an upper bound, which a task that does not occur cannot break
constraint (check_int_cumulatives_opt_reif([0, 1], [false, true], [1, 1], [1, 1], [1, 2], [1, 1], 1, true, false)) = false;
constraint (check_int_cumulatives_opt_reif([0, 0], [true, true], [1, 1], [1, 1], [2, 1], [1, 1], 1, true, true)) = true;
constraint (check_int_cumulatives_opt_reif([0, 0], [false, false], [1, 1], [1, 1], [1, 1], [1, 1], 1, true, true)) = true;
constraint (check_int_cumulatives_opt_reif([1, 1], [false, false], [1, 1], [1, 1], [2, 2], [1, 1], 1, true, false)) = false;
% int_cumulatives_opt: implied: an upper bound, which a task that does not occur cannot break
constraint (false -> check_int_cumulatives_opt([1, 1], [true, true], [1, 1], [1, 1], [1, 1], [1, 1], 1, true)) = true;
constraint (true -> check_int_cumulatives_opt([1, 1], [true, true], [1, 1], [1, 1], [2, 2], [1, 1], 1, true)) = false;
constraint (true -> check_int_cumulatives_opt([0, 0], [false, false], [1, 1], [1, 1], [1, 1], [1, 1], 1, true)) = true;
constraint (false -> check_int_cumulatives_opt([1, 1], [false, false], [1, 1], [1, 1], [2, 2], [1, 1], 1, true)) = true;
% int_cumulatives_opt: a lower bound, which binds only where a task that occurs is running
constraint (check_int_cumulatives_opt([0, 1], [true, true], [1, 1], [1, 1], [2, 2], [2, 2], 1, false)) = false;
constraint (check_int_cumulatives_opt([1, 0], [false, false], [1, 1], [1, 1], [2, 1], [2, 2], 1, false)) = true;
constraint (check_int_cumulatives_opt([0, 0], [false, false], [1, 1], [1, 1], [1, 1], [2, 2], 1, false)) = true;
constraint (check_int_cumulatives_opt([1, 1], [false, false], [1, 1], [1, 1], [2, 2], [2, 2], 1, false)) = true;
% int_disjunctive_opt: a zero-duration task that occurs may coincide with anything
constraint (check_int_disjunctive_opt([0, 0, 1], [false, false, false], [1, 0, 1])) = true;
constraint (check_int_disjunctive_opt([0, 2, 0], [true, false, true], [1, 0, 1])) = false;
constraint (check_int_disjunctive_opt([0, 0, 0], [false, false, false], [1, 0, 1])) = true;
constraint (check_int_disjunctive_opt([2, 2, 2], [false, false, false], [1, 0, 1])) = true;
% int_disjunctive_opt_reif: reified: a zero-duration task that occurs may coincide with anything
constraint (check_int_disjunctive_opt_reif([1, 1, 2], [false, true, true], [1, 0, 1], false)) = false;
constraint (check_int_disjunctive_opt_reif([2, 0, 0], [true, true, true], [1, 0, 1], true)) = true;
constraint (check_int_disjunctive_opt_reif([0, 0, 0], [false, false, false], [1, 0, 1], true)) = true;
constraint (check_int_disjunctive_opt_reif([2, 2, 2], [false, false, false], [1, 0, 1], false)) = false;
% int_disjunctive_opt: implied: a zero-duration task that occurs may coincide with anything
constraint (false -> check_int_disjunctive_opt([0, 1, 2], [true, false, false], [1, 0, 1])) = true;
constraint (true -> check_int_disjunctive_opt([2, 0, 2], [true, true, true], [1, 0, 1])) = false;
constraint (true -> check_int_disjunctive_opt([0, 0, 0], [false, false, false], [1, 0, 1])) = true;
constraint (false -> check_int_disjunctive_opt([2, 2, 2], [false, false, false], [1, 0, 1])) = true;
% int_disjunctive_strict_opt: a zero-duration task that occurs must still be separated
constraint (check_int_disjunctive_strict_opt([2, 1, 1], [true, true, true], [1, 0, 1])) = true;
constraint (check_int_disjunctive_strict_opt([1, 2, 1], [true, false, true], [1, 0, 1])) = false;
constraint (check_int_disjunctive_strict_opt([0, 0, 0], [false, false, false], [1, 0, 1])) = true;
constraint (check_int_disjunctive_strict_opt([2, 2, 2], [false, false, false], [1, 0, 1])) = true;
% int_disjunctive_strict_opt_reif: reified: a zero-duration task that occurs must still be separated
constraint (check_int_disjunctive_strict_opt_reif([2, 0, 2], [false, false, true], [1, 0, 1], false)) = false;
constraint (check_int_disjunctive_strict_opt_reif([2, 2, 1], [false, false, false], [1, 0, 1], true)) = true;
constraint (check_int_disjunctive_strict_opt_reif([0, 0, 0], [false, false, false], [1, 0, 1], true)) = true;
constraint (check_int_disjunctive_strict_opt_reif([2, 2, 2], [false, false, false], [1, 0, 1], false)) = false;
% int_disjunctive_strict_opt: implied: a zero-duration task that occurs must still be separated
constraint (false -> check_int_disjunctive_strict_opt([0, 0, 2], [false, false, true], [1, 0, 1])) = true;
constraint (true -> check_int_disjunctive_strict_opt([0, 2, 0], [true, false, true], [1, 0, 1])) = false;
constraint (true -> check_int_disjunctive_strict_opt([0, 0, 0], [false, false, false], [1, 0, 1])) = true;
constraint (false -> check_int_disjunctive_strict_opt([2, 2, 2], [false, false, false], [1, 0, 1])) = true;
% int_bin_packing_opt: an item too heavy for either bin, which can only be left out
constraint (check_int_bin_packing_opt([1, 1, 1], [false, true, true], [1, 1, 3], [2, 1], 1)) = false;
constraint (check_int_bin_packing_opt([1, 1, 2], [true, false, false], [1, 1, 3], [2, 1], 1)) = true;
constraint (check_int_bin_packing_opt([1, 1, 1], [false, false, false], [1, 1, 3], [2, 1], 1)) = true;
constraint (check_int_bin_packing_opt([2, 2, 2], [false, false, false], [1, 1, 3], [2, 1], 1)) = true;
% int_bin_packing_opt_reif: reified: an item too heavy for either bin, which can only be left out
constraint (check_int_bin_packing_opt_reif([1, 1, 1], [false, false, false], [1, 1, 3], [2, 1], 1, true)) = true;
constraint (check_int_bin_packing_opt_reif([2, 1, 1], [false, false, false], [1, 1, 3], [2, 1], 1, false)) = false;
constraint (check_int_bin_packing_opt_reif([1, 1, 1], [false, false, false], [1, 1, 3], [2, 1], 1, true)) = true;
constraint (check_int_bin_packing_opt_reif([2, 2, 2], [false, false, false], [1, 1, 3], [2, 1], 1, false)) = false;
% int_bin_packing_opt: implied: an item too heavy for either bin, which can only be left out
constraint (false -> check_int_bin_packing_opt([2, 1, 2], [true, false, false], [1, 1, 3], [2, 1], 1)) = true;
constraint (true -> check_int_bin_packing_opt([1, 1, 1], [true, false, true], [1, 1, 3], [2, 1], 1)) = false;
constraint (true -> check_int_bin_packing_opt([1, 1, 1], [false, false, false], [1, 1, 3], [2, 1], 1)) = true;
constraint (false -> check_int_bin_packing_opt([2, 2, 2], [false, false, false], [1, 1, 3], [2, 1], 1)) = true;
% int_bin_packing_opt: bins numbered from five
constraint (check_int_bin_packing_opt([6, 6, 6], [true, true, false], [1, 1, 2], [2, 1], 5)) = false;
constraint (check_int_bin_packing_opt([5, 6, 5], [false, true, false], [1, 1, 2], [2, 1], 5)) = true;
constraint (check_int_bin_packing_opt([5, 5, 5], [false, false, false], [1, 1, 2], [2, 1], 5)) = true;
constraint (check_int_bin_packing_opt([6, 6, 6], [false, false, false], [1, 1, 2], [2, 1], 5)) = true;
% int_bin_packing_load_opt: an item that does not occur adds to no load
constraint (check_int_bin_packing_load_opt([1, 1, 1], [false, false, false], [1, 1, 2], [1, 4], 1)) = false;
constraint (check_int_bin_packing_load_opt([2, 2, 1], [false, false, false], [1, 1, 2], [0, 0], 1)) = true;
constraint (check_int_bin_packing_load_opt([1, 1, 1], [false, false, false], [1, 1, 2], [0, 0], 1)) = true;
constraint (check_int_bin_packing_load_opt([2, 2, 2], [false, false, false], [1, 1, 2], [4, 4], 1)) = false;
% int_array_arg_max_opt: ties, missing elements, and no element at all
constraint (check_int_array_arg_max_opt([1, 2, 1], [true, false, false], 1, 1)) = true;
constraint (check_int_array_arg_max_opt([2, 1, 1], [true, false, false], 1, 3)) = false;
constraint (check_int_array_arg_max_opt([1, 1, 1], [false, false, false], 1, 1)) = true;
constraint (check_int_array_arg_max_opt([2, 2, 2], [false, false, false], 1, 3)) = false;
% bool_array_arg_max_opt: a missing element is neither false nor true
constraint (check_bool_array_arg_max_opt([true, true, true], [true, false, true], 1, 3)) = false;
constraint (check_bool_array_arg_max_opt([false, true, true], [false, false, true], 1, 3)) = true;
constraint (check_bool_array_arg_max_opt([true, true, true], [false, false, false], 1, 1)) = true;
constraint (check_bool_array_arg_max_opt([false, false, false], [false, false, false], 1, 3)) = false;
% int_array_arg_min_opt: ties, missing elements, and no element at all
constraint (check_int_array_arg_min_opt([1, 2, 1], [true, false, false], 1, 2)) = false;
constraint (check_int_array_arg_min_opt([2, 2, 1], [true, true, true], 1, 3)) = true;
constraint (check_int_array_arg_min_opt([1, 1, 1], [false, false, false], 1, 1)) = true;
constraint (check_int_array_arg_min_opt([2, 2, 2], [false, false, false], 1, 3)) = false;
% bool_array_arg_min_opt: a missing element is neither false nor true
constraint (check_bool_array_arg_min_opt([true, true, false], [true, false, false], 1, 1)) = true;
constraint (check_bool_array_arg_min_opt([false, true, true], [true, false, false], 1, 2)) = false;
constraint (check_bool_array_arg_min_opt([true, true, true], [false, false, false], 1, 1)) = true;
constraint (check_bool_array_arg_min_opt([false, false, false], [false, false, false], 1, 3)) = false;
% int_array_arg_max_opt: positions numbered from zero
constraint (check_int_array_arg_max_opt([2, 2, 1], [true, true, true], 0, 2)) = false;
constraint (check_int_array_arg_max_opt([1, 2, 2], [true, false, false], 0, 0)) = true;
constraint (check_int_array_arg_max_opt([1, 1, 1], [false, false, false], 0, 0)) = true;
constraint (check_int_array_arg_max_opt([2, 2, 2], [false, false, false], 0, 2)) = false;
% int_array_arg_val_opt: a value that does not occur is found at the first missing element
constraint (check_int_array_arg_val_opt([2, 1, 1], [true, true, false], 1, 1, true, 3)) = false;
constraint (check_int_array_arg_val_opt([2, 2, 2], [true, false, false], 1, 2, true, 1)) = true;
constraint (check_int_array_arg_val_opt([1, 1, 1], [false, false, false], 1, 1, false, 1)) = true;
constraint (check_int_array_arg_val_opt([2, 2, 2], [false, false, false], 1, 2, false, 3)) = false;
% bool_array_arg_val_opt: a value that does not occur is found at the first missing element
constraint (check_bool_array_arg_val_opt([false, false, false], [false, false, false], 1, true, true, 1)) = false;
constraint (check_bool_array_arg_val_opt([true, false, false], [true, true, false], 1, true, false, 3)) = true;
constraint (check_bool_array_arg_val_opt([true, true, true], [false, false, false], 1, true, false, 1)) = true;
constraint (check_bool_array_arg_val_opt([false, false, false], [false, false, false], 1, false, false, 3)) = false;
% int_if_then_else_opt: the branch taken may not occur, and no branch may be taken
constraint (check_int_if_then_else_opt([true, false], [1, 2], [true, true], 1, false)) = false;
constraint (check_int_if_then_else_opt([false, false], [2, 2], [true, false], 2, true)) = true;
constraint (check_int_if_then_else_opt([true, true], [1, 1], [false, false], 1, false)) = true;
constraint (check_int_if_then_else_opt([false, false], [2, 2], [false, false], 2, false)) = true;
% bool_if_then_else_opt: the branch taken may not occur, and no branch may be taken
constraint (check_bool_if_then_else_opt([true, true], [true, false], [true, true], false, false)) = false;
constraint (check_bool_if_then_else_opt([false, false], [false, true], [false, true], true, false)) = true;
constraint (check_bool_if_then_else_opt([true, true], [true, true], [false, false], true, false)) = true;
constraint (check_bool_if_then_else_opt([false, false], [false, false], [false, false], false, false)) = true;
% set_of_int_if_then_else_opt: the branch taken may not occur, and no branch may be taken
constraint (check_set_of_int_if_then_else_opt([true, false], [{1}, {1}], [false, false], {1}, true)) = false;
constraint (check_set_of_int_if_then_else_opt([true, true], [{}, {1}], [true, true], {}, true)) = true;
constraint (check_set_of_int_if_then_else_opt([true, true], [{}, {}], [false, false], {}, false)) = true;
constraint (check_set_of_int_if_then_else_opt([false, false], [{1}, {1}], [false, false], {1}, false)) = true;
% int_array_union_opt: only the elements that occur are in the result
constraint (check_int_array_union_opt([1, 2, 2], [true, true, true], {1})) = false;
constraint (check_int_array_union_opt([2, 1, 1], [false, true, true], {1})) = true;
constraint (check_int_array_union_opt([1, 1, 1], [false, false, false], {})) = true;
constraint (check_int_array_union_opt([2, 2, 2], [false, false, false], {1, 2})) = false;
% int_table_opt: a wildcard entry, and an element that matches every entry
constraint (check_int_table_opt([1, 2], [false, false], [1, 0, 2, 2], [true, false, true, true])) = true;
constraint (check_int_table_opt([2, 1], [true, true], [1, 0, 2, 2], [true, false, true, true])) = false;
constraint (check_int_table_opt([1, 1], [false, false], [1, 0, 2, 2], [true, false, true, true])) = true;
constraint (check_int_table_opt([2, 2], [false, false], [1, 0, 2, 2], [true, false, true, true])) = true;
% int_table_opt_reif: reified: a wildcard entry, and an element that matches every entry
constraint (check_int_table_opt_reif([2, 2], [false, false], [1, 0, 2, 2], [true, false, true, true], true)) = true;
constraint (check_int_table_opt_reif([1, 1], [true, true], [1, 0, 2, 2], [true, false, true, true], false)) = false;
constraint (check_int_table_opt_reif([1, 1], [false, false], [1, 0, 2, 2], [true, false, true, true], true)) = true;
constraint (check_int_table_opt_reif([2, 2], [false, false], [1, 0, 2, 2], [true, false, true, true], false)) = false;
% int_table_opt: implied: a wildcard entry, and an element that matches every entry
constraint (true -> check_int_table_opt([2, 1], [true, true], [1, 0, 2, 2], [true, false, true, true])) = false;
constraint (false -> check_int_table_opt([1, 2], [false, false], [1, 0, 2, 2], [true, false, true, true])) = true;
constraint (true -> check_int_table_opt([1, 1], [false, false], [1, 0, 2, 2], [true, false, true, true])) = true;
constraint (false -> check_int_table_opt([2, 2], [false, false], [1, 0, 2, 2], [true, false, true, true])) = true;
