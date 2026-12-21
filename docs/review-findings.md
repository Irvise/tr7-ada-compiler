# Review findings and remediation log (2026-12-21)

Baseline reviewed: `main` at `b5db921` (plus working tree at start of review).
Scope: correctness and clarity of the recent legality/refactor work, R7RS Scheme
portability, hot-path data structures, harness isolation, and documentation.

Status values: `OPEN`, `IN PROGRESS`, `FIXED`, `VERIFIED`, `WON'T FIX` (with
rationale). Every finding includes observed evidence, impact, and the intended
fix so future work can resume from this file.

## Summary

| ID | Area | Severity | Status |
| -- | ---- | -------- | ------ |
| R-001 | Missing-return check mishandles `for-of` body | High | OPEN |
| R-002 | Private-type initialization check has false reject/accept | High | OPEN |
| R-003 | Case discreteness misses user float/fixed types | High | OPEN |
| R-004 | Static category check conflates integer and real | High | OPEN |
| R-005 | `use type` checking has table and name-kind errors | High | OPEN |
| R-006 | `(tr7-ada numerics)` fails to import under Guile | Critical | OPEN |
| R-007 | Guile smoke harness races, leaks files, and skips suites | Medium | OPEN |
| R-008 | Map operations are quadratic; hashed lookup is linear | Medium | OPEN |
| R-009 | Tree operations copy storage and traversals quadratically | Medium | OPEN |
| R-010 | Queue enqueue/wake paths append quadratically | Medium | OPEN |
| R-011 | Container state is not reset between interpreter runs | Medium | OPEN |
| R-012 | Checker global state is not reset and grows linearly | Medium | OPEN |
| R-013 | Status, compiler, and known-issue docs are stale | Medium | OPEN |

## Findings

### R-001 — Missing-return check uses the wrong `for-of` AST field

- **Location:** `src/tr7-ada/checks-legality.sld:40-50`
  (`contains-return-statement?`).
- **Evidence:** `for-of` AST shape is
  `(for-of var reverse? sequence body)` (`parser-statements.sld:274`), so the
  body is index 4. The checker reads `(list-ref stmt 3)` (the sequence) for
  `for-of`. A valid function that returns only inside a `for-of` loop is
  rejected with `missing return statement in function`.
- **Impact:** False legality rejection of valid Ada.
- **Fix:** Read index 4 for `for-of`; add a differential regression test with a
  function returning from inside `for of ... loop`.

### R-002 — Private-type initialization check rejects legal code and misses aliases

- **Location:** `src/tr7-ada/checks-scope-walkers.sld:457-470` (private-type
  object initialization), `:431-443` (private-type tracking).
- **Evidence:**
  - `C : P.T := P.Make;` (where `P.Make` is a visible function returning
    `P.T`) is legal (GNAT accepts) but `tr7-ada --check` rejects it with
    `invalid initialization of private type 'p.t'`.
  - `subtype S is P.T; D : S := 1;` is illegal (GNAT rejects) but
    `tr7-ada --check` accepts it because the checker tests only the literal
    type-ref symbol against `*private-type-names*` and does not resolve the
    subtype alias or user type kinds.
- **Impact:** Both false rejections and false acceptances of core Ada legality.
- **Fix:** Resolve type/subtype categories and private aliases through lexical
  scope metadata; allow expressions whose visible type is the private type
  (including calls/object names of that type), reject incompatible literals
  through subtype aliases, and avoid a growing `memq` list. Add both error and
  valid regression tests.

### R-003 — Case discreteness check misses user-defined float/fixed types

- **Location:** `src/tr7-ada/checks-scope-walkers.sld:622-634`.
- **Evidence:** GNAT rejects case statements on `type F is new Float;`,
  `type F is digits 6;`, and fixed-point types. `tr7-ada --check` accepts all
  three because the check only recognizes literal `real` expressions and
  hard-coded predefined float type names.
- **Impact:** Illegal case statements pass static checking.
- **Fix:** Use resolved lexical type categories so derived/floating/fixed/
  subtype aliases of real types are recognized as non-discrete. Add error
  tests for user floating and fixed types.

### R-004 — Static category check conflates integer and real types

- **Location:** `src/tr7-ada/checks-scope-core.sld:452-493` and callers in
  `checks-scope-walkers.sld`.
- **Evidence:** Both integer and real literals are classified as `numeric`, so
  `X : Integer := 1.0;` passes `--check` while GNAT rejects it. User-defined
  `type F is new Float; X : F := 1;` and `type FD is delta ...; X : FD := 1;`
  also pass while GNAT rejects. Conversely `Float := 1.0` must remain legal.
- **Impact:** Common literal/type mismatches escape checking.
- **Fix:** Split categories into at least integer, real (float/fixed), discrete,
  and non-scalar/unknown; track type/subtype categories in lexical scope and
  through qualified package names; compare category compatibility explicitly
  (no implicit integer-to-real conversion). Add positive and negative tests.

### R-005 — `use type` checking has incomplete tables and ignores simple names

- **Location:** `src/tr7-ada/checks-scope-core.sld:115-140`,
  `*predefined-package-types*` at `:270-320`, `*predefined-type-names*` at
  `:142-172`.
- **Evidence:**
  - Legal `use type Ada.Text_IO.Field;` and
    `use type System.Storage_Elements.Integer_Address;` are rejected.
  - Bogus `use type Ada.Containers.Storage_Element;` is accepted (GNAT:
    `"Storage_Element" not declared in "Containers"`).
  - Simple `use type X;`, `use type Unknown;`, `use type P;` (package), and
    `use type P.O;` (object) are not/insufficiently checked. Only dotted names
    with a parent are validated.
- **Impact:** False accept/reject around visibility and namespace legality;
  manual package-type tables drift from runtime declarations.
- **Fix:** Correct the predefined package/type data, validate simple names as
  well as qualified names against visible types/packages/objects, distinguish
  types from objects/packages, and centralize or cross-check the table data to
  prevent drift. Add error tests for object/package/unknown use-type names and
  positive tests for the missing predefined types.

### R-006 — `(tr7-ada numerics)` is invalid under Guile

- **Location:** `src/tr7-ada/numerics.sld:125-131`.
- **Evidence:** The facade imports only submodules and ends with an empty
  `(begin)` without importing `(scheme base)`. Guile's R7RS loader expands the
  body in the library environment and fails with
  `ice-9/r7rs-libraries.scm:86:35: Unbound variable: begin` (or import fails).
  This breaks Guile runs wherever the numerics module is loaded.
- **Impact:** Pure-R7RS portability regression under Guile; Guile smoke tests
  fail broadly.
- **Fix:** Import `(scheme base)` in the facade (or make the empty body valid
  without relying on an unimported `begin`) and verify a fresh Guile import of
  every library and the hello/numerics tests.

### R-007 — Guile smoke harness shares `/tmp` files, leaves artifacts, and skips suites

- **Location:** `tools/run-guile-smoke.sh:13-25`, `Makefile:29-30`, and tests
  with relative file outputs such as `tests/cases/file_mode_errors.adb:7`.
- **Evidence:**
  - Every test redirects to fixed `/tmp/guile-smoke.out` and `.err`, so
    concurrent runs clobber each other and failure diagnostics are discarded.
  - The script runs in the repository cwd, causing `file_mode_errors.adb` to
    leave untracked `tr7_mode_errors.tmp`.
  - Only `examples/*.adb` and `tests/cases/*.adb` (245 tests) run; 19
    regressions, 48 expected-error tests, and 7 package tests are skipped.
  - `guile-smoke: host` builds the TR7 host even though the script uses only
    Guile.
- **Impact:** Flaky/noisy harness, workspace pollution, and incomplete
  portability coverage.
- **Fix:** Use `mktemp -d` with trap cleanup, run each test in its own temp
  working directory, capture and print stdout/stderr on failure, include
  regressions/errors/packages with appropriate expected-failure handling, and
  remove the unnecessary `host` prerequisite (and `.PHONY` entry).

### R-008 — Map operations are quadratic and hashed lookup is linear

- **Location:** `src/tr7-ada/container-maps.sld:125-190` (`map-lower-bound`,
  `map-find-index-by-key`, `map-insert-node!`, `map-delete-range!`) and callers
  at `:442-568`.
- **Evidence:** Every insert/delete copies the full storage vector into a new
  vector (O(n) per operation, O(n²) for growing/clearing); hashed map lookup
  scans all elements linearly and `map-lower-bound` also scans linearly.
- **Impact:** Container-heavy programs are unnecessarily quadratic.
- **Fix:** Keep mutable/growable storage with length/capacity and shift in
  place or use a representation that supports efficient insertion/deletion;
  implement hashed lookup with a hash index keyed by key/value and maintain it
  on insert/delete/clear/assignment; keep exact cursor/index semantics. Add
  targeted container tests (including hashed maps, tampering, bounded capacity,
  and reference preservation).

### R-009 — Tree append and traversal paths copy data quadratically

- **Location:** `src/tr7-ada/container-trees.sld:230-263` and `:359-403`.
- **Evidence:** `tree-append-node!` copies the entire node vector on every
  append; `tree-preorder`/`tree-descendant-ids` repeatedly `append`/`reverse`
  child results; `tree-op-append-child` appends to child lists with
  `(append children (list node-id))`; insert-child similarly rebuilds lists.
- **Impact:** Building or traversing realistic trees becomes O(n²).
- **Fix:** Use growable node storage or in-place capacity extension (preserving
  cursor indices and storage identity), use prepend/tail pointers or a
  representation with efficient child insertion, and build preorder/descendant
  traversals with a single accumulator/list reversal instead of repeated
  `append`/`reverse`. Preserve cursor, tampering, bounded-capacity, and
  reference semantics; add tree tests.

### R-010 — Queue enqueue/wake paths append quadratically

- **Location:** `src/tr7-ada/container-queues.sld:98-108`, `:147-173`,
  `:175-210`.
- **Evidence:** `queue-wake!` does `(append *container-pending-wakes*
  (reverse tasks))` and `queue-op-enqueue` does `(append entries (list ...))`;
  each append copies the full list. `queue-remove-index` also re-copies via
  `append` and `reverse`.
- **Impact:** Repeated enqueue/wake operations are quadratic; pending wakes can
  retain large lists across calls.
- **Fix:** Accumulate pending wakes by consing and reverse only when draining;
  store queue entries in a representation with O(1) amortized append/dequeue
  (or use head/tail pointers) while preserving priority/bounded semantics;
  avoid unnecessary reverse/append in remove. Add queue tests.

### R-011 — Container module state is not reset between `interpret-units` runs

- **Location:** `src/tr7-ada/interpreter.sld:198-275` reset block;
  `container-holders.sld:21-49`, `container-maps.sld:28-45`,
  `container-trees.sld:33-60`, `container-queues.sld:23-24,98-108`.
- **Evidence:** Per-run container registries, tamper lists, and
  `*container-pending-wakes*` are module globals never cleared by
  `interpret-units`. Tamper lists retain old storage objects; pending wakes are
  only drained in the normal call path and can survive an exception or a later
  run in the same process.
- **Impact:** Cross-run state retention (memory/identity leaks and potential
  false tamper/blocking behavior in long-lived hosts).
- **Fix:** Export explicit container reset hooks and invoke them from
  `interpret-units` at the start of each run (clear all registries, tamper
  lists, and pending wakes). Add a same-process two-run regression test.

### R-012 — Checker global state is not reset and uses linear membership

- **Location:** `src/tr7-ada/checks-scope-core.sld:324`,
  `src/tr7-ada/checks-scope-walkers.sld:431-443`, `checks-scope.sld:219-282`.
- **Evidence:** `*private-type-names*` is initialized once at load, never reset
  by `run-scope-pass!`, and appended across walks/runs; membership uses
  `memq` over a growing list. Other checker tables are explicitly reset, so
  this one is inconsistent and can make declarations from a previous run
  affect a later run in the same process.
- **Impact:** Cross-run legality false positives/negatives in embedded use;
  avoidable linear lookup for each checked object/type declaration.
- **Fix:** Reset the private-type table at the start of `run-scope-pass!` and
  use a hash table (or scope-owned structure) for O(1) membership. Ensure
  package/context state is restored with `guard` on errors if needed.

### R-013 — Documentation is stale after the recent legality/refactor work

- **Location:** `docs/status.md:21` (`313 passed` vs current 319),
  `docs/status.md:270-280` error coverage, `docs/compiler.md:123-144`,
  `docs/known-issues.md:8-21` and `:130-132`.
- **Evidence:** Six new error tests and legality checks (missing return, case
  discreteness, private type initialization, use-type existence/kinds) are not
  reflected accurately; the documented differential count is stale. The test
  matrix also lacks the newly added fixtures.
- **Impact:** Misleads maintainers/users about verified coverage and known
  limitations.
- **Fix:** After fixing and rerunning the suites, update the counts, feature
  descriptions, error-test coverage, and remaining-limitations notes. Record
  final verification commands/results in this file.

## Verification log

- Baseline branch: `main` at `b5db921`.
- Pending remediation; see status updates below as each finding is completed.
