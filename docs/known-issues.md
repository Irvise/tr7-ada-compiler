# Known issues and unsupported behaviour

This is the list of known gaps that are *not* silently accepted. The
authoritative feature matrix is `docs/compiler.md`.

## Correctness / diagnostics

- `--check` performs parsing plus structural validation, not full static
  name/type resolution. A typo in an unexecuted branch is not caught until
  that branch runs.
- Arithmetic overflow is not checked on intermediate results. Bounds are
  checked when a value is assigned/returned through a bounded type.
- Integer literals/arithmetic are limited to TR7's 62-bit fixnum range;
  larger Ada literals are outside the supported subset.
- `Character` values above 127 are emitted as TR7 UTF-8 characters, while
  GNAT emits Latin-1 bytes for `Character'Image`. ASCII behaviour matches.
- `'Address`, `'Size`, `'Alignment`, `'Position`, `'First_Bit` and
  `'Last_Bit` are approximations, not a real target layout.
- Fixed-point values are represented as bounded floats; exact fixed-point
  scaling for multiplication/division is not modelled.

## Language / runtime

- Tasking support is synchronous and limited to simple task/entry/accept
  rendezvous; concurrency, select alternatives, entry queues/families,
  delays, abort and protected objects are not implemented.
- Generic support is limited to formal scalar/enumeration types plus generic
  subprogram and package instantiation; formal objects/subprograms/packages
  and full generic contract checking are not implemented.
- Basic access types, allocators, discriminated records, tagged records,
  type extensions, class-wide parameter matching and basic package-level
  controlled initialization/adjust/finalization, allocation and per-scope
  finalization are implemented. Some advanced controlled semantics remain
  missing; full controlled semantics,
  interfaces and full tagged dispatch are not.
- `separate` package and subprogram bodies are supported, but there is no
  true separate compilation; passing several source files in one invocation
  is supported as a convenience.
- Package `private` declarations are hidden from imports and qualified
  package names; full Ada visibility/legality rules are still approximated.
- Visibility rules for `use` are approximated (overloads are selected by
  argument count only, with no full ambiguity/type-based resolution, and no
  `use type`).
- Array aggregates support integer and enumeration indexes, choices, ranges
  and box/default components; some advanced dynamic-bound cases remain.
- Named multi-dimensional aggregate associations are not implemented;
  positional/nested aggregates and `others` are.
- `Ada.Calendar` covers `Time`, `Time_Of`, `Clock`, `Year`, `Month`, `Day`,
  `Seconds` and simple arithmetic. `Ada.Tags` covers `Tag`, `External_Tag`,
  `Expanded_Name`, `Internal_Tag` and `Tag_Error`. `Ada.Strings.Fixed` covers
  `Index`, `Count`, `Trim`, `Replace_Slice` and the string constructor
  operator, with basic `Direction`, `Trim_End` and identity mapping support.
  `Ada.Text_IO` input/files and most of the predefined library are absent.
- Extensions to `return` values, aggregates and numeric conversions can be
  more permissive than GNAT (for example mixed integer/float arithmetic).
- Runtime errors that are not a range/index/division check are reported as
  interpreter diagnostics rather than catchable Ada exceptions.

## ACATS

One hundred thirteen tests pass today (see `tests/acats/passing.txt`). Many tests still
fail at unsupported declarations such as fixed-point subtype syntax, nested
packages, advanced tasking and controlled types. The harness is
honest about this: `make acats` runs only the currently passing list.
