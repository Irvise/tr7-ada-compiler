# Session handoff (2026-12-23)

## Snapshot

- Repository: `/home/fernando/Build/tr7-ada-compiler`
- Branch: `main`
- HEAD: current `main` head (Ada 83 extended ACATS subset complete)
- Working tree: clean at the time of writing.

Verified on this revision:

```
differential: 400 passed, 0 failed, 0 skipped, 0 timed out
Guile smoke:  400 passed, 0 failed, 0 timed out
ACATS-TR7:    1113 passed, 0 failed, 0 skipped, 0 timed out
ACATS-Guile:  1113 passed, 0 failed, 0 skipped, 0 timed out

Legacy Ada 83 ACATS subset: 71 passed, 0 failed, 0 skipped, 0 timed out
Extended Ada 83 subset:     586 passed, 0 failed, 0 skipped, 0 timed out
```

The two hosts are TR7 (primary) and Guile (`guile --r7rs`).

## What was completed in this session

Ada 83 language support was extended and verified against the legacy ACATS
`a*` suite and a growing curated subset:

- Ada 83 lexical alternatives: `%` string brackets (with `%%` escape) and
  `:` based-literal delimiters.
- `!` as a synonym for `|` in choices (case alternatives, aggregates,
  exception handlers, discriminant and index constraints).
- Multi-choice variant-part matching (and the empty-choice base case fix).
- Exception renaming, package/object renaming, and subprogram renaming with
  operator-symbol targets.
- Expanded names through block labels and package renames.
- `Standard.ASCII` and Latin-1 names via the shared
  `src/tr7-ada/character-names.sld`.
- `System.Name`, `System.System_Name`, `System.Memory_Size`.
- Text_IO `Mode`, `Name`, `Form`, `Type_Set`, and unqualified `Integer_IO`.
- Separate task bodies (`task body T is separate;`) and separate task bodies
  as implicit declarations.
- Entry-family accept arguments for both `T.F (Index, Param)` and
  `T.F (Index) (Param)`.
- `Direct_IO` and `Sequential_IO` (`src/tr7-ada/element-io.sld`) with real
  in-memory element storage, file management, and out-parameter `Read`.
- Expanded record names in type marks, lvalues and expressions.
- Renamed task entries bound inside task bodies.
- Attribute fixes: base-range `'Val`/`'Succ`/`'Pred`, `'Width` for null
  Boolean/Character ranges, space-only `'Value` trimming, graphic `'Image`
  quoting, case-sensitive character-literal matching, enum-literal
  resolution for `'Succ`/`'Pred`, fixed-point `'Fore`/`'Aft`, and null-range
  enum subtypes.

Harness work:

- Per-test `TIMEOUT` for the differential and ACATS runners, in TR7 and
  `--guile` modes.
- Parallel Guile smoke runs with per-test directories and optional
  TR7-vs-Guile stdout comparison.
- `wait_for_slot` now waits for **any** finished worker (completion-token
  fifo) instead of the oldest pid, removing head-of-line blocking.
- `make acats-ada83` / `make acats-ada83-guile` run the curated Ada 83
  subset in `tests/acats/ada83.txt`.

## Known remaining gaps

The broader ACATS `c*` set mixes Ada 83, Ada 95, 2005, 2012 and 2022 tests.
A `gcc -gnat83` applicability pass on 93 unlisted failures classified
**49 as Ada 83-applicable**, 29 as definitively Ada 95+, and 15 inconclusive.
A wider `gcc -gnat83` applicability pass over all 810 unlisted `c*` tests
classified 583 as Ada 83-applicable, 6 as Ada 95+, and 221 as other/incomplete
triage (mostly multi-unit/missing-support files that need follow-up). Of the
583 applicable tests, 227 currently pass and were added to
`tests/acats/ada83.txt` (the extended subset is now 71 legacy `a*` tests plus
586 `c*` Ada 83 tests, 657 total). Recent additions cover:

- Discriminant/per-object expression evaluation and deferred component
  constraint checks (`c37010b`, `c371001`, `c371002`, `c371003`, `c37211c`,
  `c37211d`, `c37213b`, `c37213d`, `c37213f`, `c37213h`, `c37217b`,
  `c37405a`).
- Generic formal scoping/defaults and unelaborated generic bodies
  (`c35102a`, `c38102e`, `c39006d`, `c39007a/b`).
- Task activation ordering and entry-family/homograph attributes
  (`c34008a`, `c35507k/m`, `c39008a/b/c`).
- Parser/record/array edge cases (`c34006d`, `c36104a/b`, `c36204b`,
  `c37002a`, `c37209b`).
- Caller-side task entry argument binding/default checks (`c95065*`,
  `c95085*`), IN access accept-parameter components (`c95071a`), generic
  package body visibility/formal subprogram parameter names (`cc3016c`),
  select open-delay evaluation (`c97113a`, `c97114a`), labeled-block task
  masters, and newly verified `c38108d`, `c39006c`, `c74211b`, `c83022g`,
  `c83f01d`, `c83f03d`, `ca1012a`, `ca1014a`, `ca2001h`, `ca2003a`,
  `ca2007a`, `ca2008a`, `ca2009c`, `cb4013a`, `cc1226b`, `cc1311a`,
  `cc3606a`, and exception identity/scoping tests `cb1004a`, `cb1005a`,
  `cb3004a`, `cb4009a`; array index literal context `cd3014a`, `cd3014d`,
  `cd3015a`, `cd3015g`, `cd3015i`; representation inheritance `cd1c03c`,
  `cd1c03f`, `cd2b16a`, `cd2a31e`, `cd2a22i`, `cd2a24i`, `cd2a24j`; fixed-point
  `Small` representation quantization `cd2a53a`, `cd2a53e`, `cd2d11a`;
  accept-body exception propagation `cb5001a`, `cb5001b`, `cb5002a`,
  `c95072b`; environment entry blocking/rendezvous `c95034a`, `c95034b`,
  `c94002g`; and nominal overloaded-entry scalar type matching `c95095c`.

The wider triage still leaves ~265 failures and 13 timeouts among the
Ada 83-applicable unlisted tests (largely Text_IO formatting/file edge cases,
tasking/select timing, nested expanded names, and representation/derived-type
edge cases). The latest focused batch fixed:

- Package body context `use` clauses leaking into the package specification
  view (also fixing wrong overload selection for `Create`/`Read`/`Write`).
- Expanded names using the main program name resolving against the outermost
  program frame instead of a local homograph.
- Static checker recognition of Ada 83 Text_IO/Direct_IO/Sequential_IO
  identifiers (`Read`, `Write`, `Size`, `Set_Index`, `InOut_File`,
  `End_Of_Line`, `Flush`, `Tick`).
- Text_IO input position tracking, `Get(Character)` skipping line/page
  terminators, `End_Of_Line`, `Flush`, `Unbounded`, and constrained `String`
  element types for Direct_IO/Sequential_IO.
- Text_IO default-file overloads (no-argument `New_Line`, `Skip_Line`,
  `Skip_Page`, `Set_Line`/`Set_Col`/`Set_Line_Length`, `Line`/`Col`/`Page`,
  optional `Create` mode), closed-file `Status_Error` checks, `Skip_Page`
  input mode/position handling, range checks for line/page lengths, default
  output restoration on close, and the legacy `Calendar` package alias.
- Numeric/enumeration child IO overload selection by argument type, `Field`
  predefined subtype, numeric `Get`/`Put` parameter/range/status checks,
  exact-rational float formatting, and enumeration `Get`/`Put` lexical,
  subtype and range handling.
- Guarded selective-wait alternatives and conditional/timed entry calls in
  the parser, checkers and tasking runtime; select waiting/timeout scheduling,
  nested accept pending-call matching, entry-family bounds for select calls,
  and delay-expression evaluation.

## Experiments not integrated

These were developed in `/tmp` copies and are **not** in the main tree; they
may not survive the session:

- `/tmp/opencode/disc`: an attempt to freeze discriminant-independent
  constraint expressions at type elaboration with a `frozen-value` AST form.
  It did not fix the `c37213*` cluster and was not merged.
- `/tmp/opencode/a87b`: profile-aware generic actual resolution for enum
  literals, operator symbols and task entries. It passes the targeted tests
  but has not been fully integrated/verified.
- `/tmp/opencode/cfix`: an attribute-fix workspace; most of its changes were
  integrated, but the `'Pos`-only literal resolution was deliberately
  reverted.

## Useful commands

```sh
make host                 # build build/tr7i
make test                 # differential suite (GNAT oracle)
make guile-smoke          # differential corpus through Guile
make acats                # curated ACATS (tests/acats/passing.txt)
make acats-guile          # same through Guile
make acats-ada83          # legacy Ada 83 subset
make acats-ada83-guile    # same through Guile
tools/run-acats.sh --guile c35505e   # one ACATS test through Guile
```

For arbitrary ACATS prefixes, `tools/run-acats.sh` copies the test and the
matching foundation support files. `JOBS=N`, `TIMEOUT=seconds`,
`PACKAGE_TIMEOUT`, `WARMUP_TIMEOUT` and `CHECK_OUTPUT=0` tune the harnesses.

## Gotchas and lessons

- TR7's `dynamic-wind` returns the value of the **after** thunk, not the body.
  Capture body results explicitly in a variable when code must be portable.
- Mutating an imported binding is not R7RS. Guile's optimizer can constant-fold
  a module's view of it; the checker now mutates its state through setters in
  the owning module.
- Enumeration literals are homographs across enum types. Resolution must use
  the expected type or the nearest declaration, not simply the last object
  bound in the environment.
- A recursive choice matcher must return `#f` on an exhausted choice list;
  `#t` silently selects non-matching variant alternatives.
- `eq?` on numbers is not portable; use `assv`/`memv` for integer/character
  association lists.
- In `tools/run-acats.sh --guile`, Guile is a second host for the same
  pure-R7RS source; GNAT support files are still copied for the tests.
- `docs/review-findings.md` was intentionally removed from the tree (the full
  review history remains in git history).

## Suggested next steps

1. Re-run `make acats-ada83-guile` and all four full suites to confirm the
   snapshot.
2. Continue fixing the remaining Ada 83-applicable unlisted failures
   and review the 221 `other` triage entries for multi-unit support gaps.
3. Tasking remains cooperative (not concurrent), and full Ada legality
   checks/visibility rules remain approximated as documented in
   `docs/known-issues.md`.
