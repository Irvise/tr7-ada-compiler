# ACATS

The [Ada Conformity Assessment Test Suite](https://www.adaic.org/ada-resources/acats/)
is the reference conformance suite for Ada compilers. Passing ACATS is the
long-term target for `tr7-ada`, but the current bootstrap subset is far from
ACATS-complete (no tasking, generics, access types, exceptions, or the full
predefined library).

## Current state

ACATS is **not vendored** in this repository: it is large, and running it
before the prerequisite language features exist would produce noise rather
than actionable results. The differential tests under `tests/` are the
day-to-day regression suite.

When ACATS is available locally, `tools/run-acats.sh` gives a starting point.
It copies a test's Ada sources into a temporary directory and runs `tr7-ada`
on them. It does not use GNAT to execute the test; GNAT may be used separately
to confirm the test's expected behaviour.

```sh
# Obtain ACATS separately, then:
ACATS_DIR=/path/to/acats tools/run-acats.sh c3a0010 c3a0020
```

The ACATS `Report` package and many tests use features outside the supported
subset, so expect early failures. A test is only meaningful once
`docs/compiler.md` lists the features it needs.

## Roadmap to ACATS

1. Static name/type resolution (`--check` beyond structure).
2. Packages, child units and separate compilation.
3. Access types, allocators, controlled types.
4. Exceptions (`raise`, handlers, propagated exceptions).
5. Generics and formal packages.
6. Tasking and protected objects.
7. The full predefined environment (`Ada.*` library).
8. Then run ACATS by category and triage failures.
