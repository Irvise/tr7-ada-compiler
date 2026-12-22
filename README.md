# tr7-ada

An Ada 2022 compiler and interpreter written in pure R7RS Scheme, hosted on
[TR7](https://gitlab.com/jobol/tr7).

`tr7-ada` takes Ada 2022 source code, lexes and parses it, performs semantic
analysis, and executes it. The whole pipeline is Scheme: GNAT is used only as
an oracle/checker in the test suite, never by the compiler itself.

> **Status:** partial Ada 2022 implementation. The lexer, parser, semantic
> environment and interpreter cover a substantial subset: packages, generics,
  access/tagged/protected types, cooperative tasking, exceptions, strings,
> UTF encoding, editing, host-backed `Ada.Text_IO`, scalar/complex
> elementary functions and random generators. See
> [`docs/compiler.md`](docs/compiler.md) for the supported subset and
> [`docs/known-issues.md`](docs/known-issues.md) for remaining gaps.

## Usage

```sh
make host                       # build build/tr7i from the TR7 submodule
make test                       # differential suite against GNAT
make acats                      # run the currently passing ACATS subset
make acats-guile                # run the ACATS subset through Guile
make acats-ada83               # legacy Ada 83 ACATS subset
make acats-ada83-guile         # legacy Ada 83 ACATS subset through Guile
make guile-smoke                # run the differential corpus through Guile
tools/tr7-ada examples/hello.adb
tools/tr7-ada --check file.adb  # parse + static legality checks
tools/tr7-ada --ast file.adb    # dump the parsed AST
tools/tr7-ada --tokens file.adb # dump the token stream
tools/tr7-ada --trace file.adb  # trace subprogram calls
```

The test harnesses accept environment knobs (also usable on the `make`
command line, e.g. `make test JOBS=4`):

- `JOBS=N` - parallel workers for `make test`, `make acats` and
  `make guile-smoke` (default: `nproc`, capped at 8).
- `TIMEOUT=seconds` - per-test limit, using `timeout` when the host provides
  it; `0` disables it. Defaults: 120 for the differential suite, 300 for
  ACATS in both TR7 and `--guile` modes, and 10 for Guile smoke single-file
  tests.
- `PACKAGE_TIMEOUT=seconds` - Guile smoke limit for multi-unit package tests
  (default 20).
- `WARMUP_TIMEOUT=seconds` - Guile smoke limit for the one-time module cache
  warm-up that keeps a cold checkout from tripping the per-test timeouts
  (default 180).
- `CHECK_OUTPUT=0` - Guile smoke only: skip the default stdout comparison
  with the TR7 host (the comparison is also skipped automatically when
  `build/tr7i` is absent).

A timed-out test is reported separately from a failure (`TIMEOUT` instead of
`FAIL`) and still makes the runner exit non-zero.

Example:

```ada
with Ada.Text_IO; use Ada.Text_IO;

procedure Hello is
begin
   Put_Line ("Hello, Ada 2022 from Scheme!");
end Hello;
```

```sh
$ tools/tr7-ada examples/hello.adb
Hello, Ada 2022 from Scheme!
```

## Design

- **Implementation language:** portable R7RS-small Scheme. Only standard
  `(scheme base)`, `(scheme char)`, `(scheme write)`, `(scheme file)`,
  `(scheme inexact)`, `(scheme load)`, `(scheme process-context)` and
  `(srfi 69)` libraries are used. The libraries also load under
  `guile --r7rs -L src -s "$PWD/src/ada.scm"` (absolute script path).
- **Host:** TR7, vendored in `third_party/tr7`.
- **Front end:** hand-written lexer and recursive-descent parser producing an
  s-expression AST; identifiers are case-insensitive as required by Ada.
- **Semantic analysis:** lexical scopes, object/type/subprogram bindings, type
  descriptors, subtype range checks. The interpreter builds these
  environments as declarations are elaborated.
- **Execution:** a direct AST interpreter with explicit environments and
  assignable locations. Ada subprograms are closures over their declaration
  environment, so recursion, nested subprograms and `in out` aliasing work.
- **Diagnostics:** parse errors include a source line and caret; runtime
  failures print a subprogram call chain; `--trace` logs calls and returns.
- **Verification:** every test program is also compiled with GNAT and the
  outputs are compared. GNAT is a checker only.

## Repository layout

| Path               | Purpose                                       |
| ------------------ | --------------------------------------------- |
| `third_party/tr7/` | TR7 submodule (Scheme host)                   |
| `src/ada.scm`      | CLI dispatcher (pure Scheme)                  |
| `src/ada-run.scm`  | Full driver with semantic interpreter          |
| `src/ada-syntax.scm` | Front-end-only driver (`--check`/`--ast`/`--tokens`) |
| `src/tr7-ada/`     | Compiler Scheme libraries; see `docs/architecture.md` for the module map |
| `examples/`        | Ada source examples (also included in the differential suite) |
| `tests/`           | Differential tests; see `tests/README.md` for fixture layout (`cases/`, `regressions/`, `packages/`, `errors/`) |
| `tests/acats/`     | ACATS harness support and workflow notes      |
| `tools/tr7-ada`    | Shell launcher for `tr7i -1 src/ada.scm`      |
| `tools/common.sh`  | Shared job-runner helpers for the test scripts |
| `docs/`            | Architecture, supported subset, known issues  |

## Requirements

- A C compiler and `make` to build TR7.
- GNAT (optional) only to run the differential test suite.
- No Ada code generator: the compiler executes Ada directly.

## Roadmap

- [x] Lexer with Ada comments, based literals, strings, chars, attributes
- [x] Recursive-descent parser for procedures/functions, statements, types
- [x] Interpreter for scalar types, arrays, records, strings, control flow
- [x] Built-in `Ada.Text_IO`, `Ada.Integer_Text_IO`, `Ada.Float_Text_IO`
- [x] Differential test harness against GNAT
- [x] Standard-library modules (`.sld`) for lexer, parser and interpreter
- [x] Package specs/bodies and multi-file compilation
- [x] Basic exceptions (`raise`, handlers, re-raise)
- [x] Generics, access types, tagged/protected types and cooperative tasking
- [ ] True separate compilation and real concurrency
- [ ] Static type checker pass before execution
- [x] Run and triage ACATS by category (see `tests/acats/README.md`)
- [ ] Constant folding and an internal "compiled" instruction form
- [ ] Better diagnostics with source spans

## License

`tr7-ada` is distributed under the same ISC-style / 0-clause BSD-style
license as TR7. See [LICENSE](LICENSE).
see `third_party/tr7/COPYING`.
