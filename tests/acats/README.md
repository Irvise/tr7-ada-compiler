# ACATS

The [Ada Conformity Assessment Test Suite](https://www.adaic.org/ada-resources/acats/)
is the reference conformance suite for Ada compilers. Passing ACATS is the
long-term target for `tr7-ada`. The current bootstrap implements a broad
Ada subset (packages, generics, access types, exceptions, tagged/protected
types and cooperative tasking) but remains far from ACATS-complete, especially
in the predefined library and in full legality checking.

## Current state

ACATS is vendored as the `third_party/acats` submodule, using the
GCC-customised mirror <https://github.com/simonjwright/ACATS>. The official
ACAA baseline is linked from `docs/references.md`.

`tools/run-acats.sh` copies the recognised source/support files (`.ada`,
`.a`, `.ads`, `.adb`, `.am` plus `Report` and the foundation packages used by
the passing set) for a test prefix into a temporary directory and runs
`tr7-ada` on them. Pass `--guile` to run the same tests through Guile instead;
Guile is a second host for this pure-R7RS source, and no TR7 build is needed in
that mode (`GUILE` selects the Guile executable). It does not use GNAT to
execute the test; GNAT may be used separately to confirm expected behaviour.

```sh
make acats                       # run tests/acats/passing.txt
make acats-guile                 # run tests/acats/passing.txt through Guile
make acats-ada83                 # legacy Ada 83 subset (tests/acats/ada83.txt)
make acats-ada83-guile           # same subset through Guile
tools/run-acats.sh c32001a       # run one test prefix
tools/run-acats.sh --guile c32001a  # run one test prefix through Guile
ACATS_DIR=/path/to/acats tools/run-acats.sh c3a0010
```

A minimal `Report` support package and selected ACATS foundation packages are
provided under `tests/acats/support/`. Many
ACATS tests still use features outside the supported subset, so expect early
failures. A test is only meaningful once `docs/compiler.md` lists the features it needs.

Known passes are tracked in `tests/acats/passing.txt` (1113 tests currently).

## Roadmap to ACATS

1. Static name/type resolution and legality checking (`--check` beyond
   structure).
2. True separate compilation and library-file dependency management.
3. Remaining controlled/tagged dispatch edge cases.
4. Generic formal objects/subprograms/packages.
5. Genuinely concurrent tasking and protected objects.
6. The full predefined environment (`Ada.*` library), including host
   filesystem I/O.
7. Continue triaging ACATS failures beyond the curated passing list.
