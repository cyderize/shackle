# Rewriting the standard library onto the registry

Nothing here is a solver's concern. Every file exists to turn a name MiniZinc
uses into the name the FZnSO registry gives the same constraint; the constraints
themselves are in `fznso_constraints/`.

Two kinds of file:

- **At `std`'s filenames.** `fzn_all_different_int.mzn` keeps the predicate
  `std`'s `all_different` calls, and forwards it to `fzn_int_all_different`.
  The filename has to be `std`'s, because that is what its `include` resolves.
  These also reshape what a solver receives: flat one-based arrays and explicit
  index offsets, in place of the `index_set` a solver never sees.
- **`redefinitions*.mzn`.** The FlatZinc builtins. MiniZinc emits a builtin
  whatever a solver declares, so each one is rewritten onto its registry name —
  `array_bool_and` to `bool_array_and`, `set_eq` to `set_of_int_eq`, `bool2int`
  to `bool_to_int`. A solver behind this interface ships no `redefinitions*.mzn`
  of its own: two libraries defining one builtin is a duplicate definition
  rather than an override.

## Optional globals

The optional stdlib filenames forward to the registry's explicit `_opt` forms.
These 48 rewrites cover optional ordering, cardinality, scheduling, packing,
lookup, conditionals, inverse, circuit, table, and array union. Constant and
variable optional branches share the same registry conditional. Optional
Boolean increasing uses `int_increasing_opt` with Boolean-to-integer channels;
the registry has no separate `bool_increasing_opt` entry.

Use `mzn_destruct_opt(v).2` for the raw payload and `occurs(v)` for the flag.
Do not forward `deopt(v)` as the payload: it requires `v` to occur, which would
remove the absent cases before the registry constraint receives them. Keep
payloads and flags in the same order when flattening arrays and tables. Preserve
source index offsets separately, including for inverse and packing arrays.

## Reified, but not half-reified

Each builtin is rewritten together with its reified form, so `set_eq_reif` lands
on `set_of_int_eq_reif` the same way `set_eq` lands on `set_of_int_eq`.

There is no `_imp` rewrite. `flatzinc_builtins.mzn` declares no `_imp` at all,
and declaring one here would stop MiniZinc falling back to the reified builtin —
which is the thing a solver is most likely to implement natively. See
`fznso_constraints/README.md`.

## Primitive normalization

The registry expresses two-term comparisons and addition through linear
constraints, and Boolean relations through clauses and parity constraints.
`redefinitions.mzn` performs those rewrites explicitly. Boolean equality uses
two clause constraints until the runtime has alias elimination; placing them
in a `let` constraint block preserves their root context and delayed posting.
The bridge only converts values and posts the resulting native identifiers.

## `nosets.mzn`

Shadowed here, and it redefines no builtin. Whether set variables get decomposed
is not a model's decision behind this interface — the solver says whether it has
them, and one that does not gets `fznso_nosets/` ahead of `fznso_constraints/`
on the include path. What the shadow keeps is the machinery a model may use
directly: `set2bools`, `setarray2bools`, `reverse_map_ab2si`.

## A note on overloading

`list of T` and `array [int] of T` are one type to the overload resolver, so the
two forms of a predicate can only coexist when they differ in arity, in the
dimension of some argument, or in the position and name of one. That is why
`fzn_cumulatives` takes its machine offset in the middle and calls its bound
array `capacity`.

A rewritten builtin must also keep the parameter *names*
`flatzinc_builtins.mzn` gives it. MiniZinc cannot tell apart two declarations of
one name that differ only there, and reports an internal error rather than a
type error when it tries.
