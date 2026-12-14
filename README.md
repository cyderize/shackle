<p align="center">
  <img
    src="https://raw.githubusercontent.com/shackle-rs/shackle/develop/assets/logo.svg"
    alt="shackle logo"
    height="250px">
</p>

Shackle is a constraint modelling and rewriting library and compiler framework written in rust.
Shackle is still in the early stages of development.
Its components are not yet stable and might drastically change.

## Development

The compiler tests and the `shackle compile` command require the upstream
[MiniZinc standard library](https://github.com/MiniZinc/libminizinc/tree/develop/share/minizinc) from develop branch.
Set `MZN_STDLIB_DIR` to MiniZinc's `share/minizinc` (not the `std` subdirectory).

The compiler test suite can then be run with:

```sh
MZN_STDLIB_DIR=/path/to/share/minizinc cargo test --all-features
```

To compile and solve, use

```sh
MZN_STDLIB_DIR=/path/to/share/minizinc cargo run -p shackle-cli -- solve path/to/model.mzn
```

Or compile a MiniZinc model to MicroZinc (suffixed with `.shackle.mzn`):

```sh
MZN_STDLIB_DIR=/path/to/share/minizinc cargo run -p shackle-cli -- compile path/to/model.mzn
```

To execute the Shackle runtime and write NanoZinc to `model.shackle.nzn`,
select the NanoZinc target. It accepts DZN or JSON data files:

```sh
MZN_STDLIB_DIR=/path/to/share/minizinc cargo run -p shackle-cli -- compile --target nzn path/to/model.mzn path/to/data.dzn
```

Domain propagation is enabled by default for the NanoZinc target, including `solve --target nzn` with FZnSO
and the language server's View NanoZinc command. Use `--no-propagate` to disable it on the CLI or
`Program::with_nanozinc_propagation(false)` from the library. If the propagation work limit is reached,
the model retains its remaining constraints for the solver.

The FZnSO Cargo dependency tracks `main` while the interface is being developed.
Run `cargo update -p fznso` to refresh it, and use solver libraries built for the
same interface. We will pin a revision once the interface is finalised.

To solve through a native [FZnSO](https://fznso.minizinc.org/) library, enable the
`fznso` feature and select a trusted solver library explicitly:

```sh
MZN_STDLIB_DIR=/path/to/share/minizinc cargo run -p shackle-cli --features fznso -- solve --target nzn --fznso-library '/path/to/lib/fznso/libgecode.so' path/to/model.mzn path/to/data.dzn
```

The library API provides `unsafe Solver::from_fznso_library(path)` for the same
purpose. The library must implement the current FZnSO ABI; loading checks its ABI
version. The model library rewrites FlatZinc builtins into registry predicates.
After main evaluation, the bridge retains delayed calls matching the solver's
native signatures and repeatedly expands unsupported calls through their library
fallbacks. Native preservation in Boolean value contexts still needs compiler
work. Select backend decompositions using `-G /path/to/backend/mznlib` or
`Model::set_globals_directory`; selecting a `.so` alone does not select an overlay.

This first implementation supports Boolean and integer decisions, satisfaction,
and integer optimisation with improving solutions when supported by the solver.
Integer constants and range endpoints use FZnSO's signed 64-bit representation.
Unrestricted integer domains are passed as absent, leaving the default integer
range to the solver. One-sided domains and holes are preserved in explicit range
sets; the bridge performs no bound inference or backend-independent narrowing.
Float decisions, float objectives, and integer-set decisions require a solver
that advertises them. Float domains preserve disjoint ranges. An integer-set
decision domain specifies the allowed members. Unrestricted domains use the
solver default, and each solver's numeric limits still apply. Output sections
and arbitrary MiniZinc command arguments are not yet supported.
Solutions expose named MiniZinc outputs. Solver decisions needed for
those outputs, deferred output evaluation, and the objective are marked
`in_solution`; auxiliary decisions remain in the model without being requested
in solutions. NanoZinc printing retains the FlatZinc `:: output_var` spelling.
Some enum constructors, runtime operations, and data expressions also remain
unsupported.

Use `-a` / `--all-solutions` to enumerate satisfying solutions or all optimal
solutions, and `--statistics` for per-solution and final solver statistics.
The library equivalents are `Program::with_all_solutions(true)` and
`Program::with_statistics(true)`. FZnSO statistic names are preserved; unavailable
values are omitted. Improving optimisation solutions remain enabled when the
backend supports them, independently of optimal-solution enumeration.

Solve annotations are posted through FZnSO for satisfaction and optimisation.
The bridge preserves declared Boolean argument types, unknown annotation names,
and the order of nested `seq_search` / `warm_start_array` compositions. Atomic
selection annotations become strings. Other nested annotation calls carrying
arguments cannot be represented by the current FZnSO value interface and produce
an unsupported diagnostic. Search-only variables remain outside `in_solution`.

Runs carrying solve annotations request `fixed_search = true` by default. Use
`-f` / `--free-search` or `Program::with_free_search(true)` to allow solver-directed
search while retaining the annotations as advice. These settings require the
backend's `fixed_search` option. Solver support for individual annotations varies:
the local Huub honors Boolean/integer warm starts, while the local Gecode ignores
them; both follow integer/Boolean search ordering.

Native solver tests are opt-in so ordinary tests do not depend on an installed
solver. Set the stdlib and trusted native library paths, optionally select an
overlay with `SHACKLE_FZNSO_MZNLIB`, and run the ignored integration suite:

```sh
MZN_STDLIB_DIR=/path/to/share/minizinc \
SHACKLE_FZNSO_LIBRARY='/path/to/lib/fznso/libgecode.so' \
SHACKLE_FZNSO_MZNLIB=/path/to/backend/mznlib \
  cargo test -p shackle --features fznso --test fznso -- --ignored
```

MiniZinc and MicroZinc compilation are data independent and reject data files.

## Acknowledgements

This research was partially funded by the Australian Government through the Australian Research Council Industrial Transformation Training Centre in Optimisation Technologies, Integrated Methodologies, and Applications ([OPTIMA](https://optima.org.au)), Project ID IC200100009.
