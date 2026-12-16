# Tests

`tools/run-tests.sh` runs the complete differential suite. Unless GNAT is
unavailable, every Ada program is also compiled with GNAT and its stdout and
exit status are compared with `tr7-ada`.

- `cases/` — single-file Ada programs covering language and library features.
  Optional `<name>.stdin` files provide standard input.
- `regressions/` — small single-file programs guarding previously fixed bugs.
- `errors/` — programs that must be rejected with a parse, check or runtime
  error.
- `packages/` — multi-unit package tests; each directory has a `main.adb` plus
  supporting `.ads`/`.adb` units.
- `acats/` — curated ACATS passing list, workflow notes, and small support
  packages used by the ACATS runner.

Examples under `examples/` are also executed as part of the differential suite.
