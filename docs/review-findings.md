# Review findings and remediation log (2026-12-21)

Baseline reviewed: `main` at `b5db921` (plus working tree at start of review).
Scope: correctness and clarity of the recent legality/refactor work, R7RS Scheme
portability, hot-path data structures, harness isolation, and documentation.

Status values: `OPEN`, `IN PROGRESS`, `FIXED`, `VERIFIED`, `PARTIAL` (some
sub-case fixed, remaining work described), `WON'T FIX` (with rationale). Every
finding includes observed evidence, impact, and the intended fix so future work
can resume from this file.

## Summary

| ID | Area | Severity | Status |
| -- | ---- | -------- | ------ |
| R-001 | Missing-return check mishandles `for-of` body | High | FIXED |
| R-002 | Private-type initialization check has false reject/accept | High | FIXED |
| R-003 | Case discreteness misses user float/fixed types | High | FIXED |
| R-004 | Static category check conflates integer and real | High | FIXED |
| R-005 | `use type` checking has table and name-kind errors | High | FIXED |
| R-006 | `(tr7-ada numerics)` fails to import under Guile | Critical | FIXED |
| R-007 | Guile smoke harness races, leaks files, and skips suites | Medium | FIXED |
| R-008 | Map entry storage and lookup performance | Medium | FIXED |
| R-009 | Tree operations copy storage and traversals quadratically | Medium | FIXED |
| R-010 | Queue enqueue/wake paths append quadratically | Medium | FIXED |
| R-011 | Container state is not reset between interpreter runs | Medium | FIXED |
| R-012 | Checker global state is not reset and grows linearly | Medium | FIXED |
| R-013 | Status, compiler, and known-issue docs are stale | Medium | FIXED |
| R-014 | Checker state mutated across module boundaries (Guile miscompiles it) | High | FIXED |
| R-015 | Missing parentheses around `not` call in index scoring | High | FIXED |
| R-016 | Parser `let` bindings rely on left-to-right evaluation | High | FIXED |
| R-017 | Zero-argument continuation call `((*task-return*) 'done)` | High | FIXED |
| R-018 | Overloaded array indexing mishandled enum/index/result types | High | FIXED |
| R-019 | Index type lost when only a qualified bound names it | Medium | FIXED |
| R-020 | Guile segfaults building a concatenated array value | High | FIXED |
| R-021 | Expanded names of generic units recurse into the unit itself | High | FIXED |
| R-022 | Scope walker assumes proper lists (aspect dotted pairs) | Medium | FIXED |
| R-023 | Surrogate code points crash mapping domain/range | Medium | FIXED |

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

### R-008 — Map entry storage and lookup performance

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

### R-014 — Checker state is mutated across module boundaries

- **Location:** `src/tr7-ada/checks-scope.sld:220-286` mutating globals owned by
  `checks-scope-core.sld` and `checks-scope-walkers.sld` with `set!`.
- **Evidence:** R7RS forbids mutating imported bindings, and Guile's optimizer
  constant-folds references in the owning module. Reproduced with
  `(set! *known-package-names* '(p))` from a client module: a direct `memq`
  from the client sees `(p)`, but `static-check-use 'p` inside
  `checks-scope-core` still fails with `use of undeclared package 'p'`.
  This made 37 Guile smoke tests fail (local packages, local types, generic
  formal packages) while TR7 passed the same sources.
- **Impact:** Behavior depends on the host's optimizer; Guile runs diverge
  from TR7 for legal programs.
- **Fix:** Keep mutation in the owning module: add setter/getter procedures in
  `checks-scope-core`/`checks-scope-walkers` and call them from
  `checks-scope`; never rebind an imported variable. (Same principle applies to
  `state.sld` globals mutated from other modules, which currently happen to
  work under Guile but remain non-portable; tracked separately as a larger
  cleanup.)

### R-015 — Missing parentheses around a `not` call

- **Location:** `src/tr7-ada/evaluator-overloads.sld:182`.
- **Evidence:** `(if (not index-expr-type-compatible? expr index-type env) ...)`
  calls `not` with four arguments instead of calling the predicate. Under
  Guile this raises `Wrong number of arguments to #<procedure not (_)>` for
  any overloaded function result used in an indexed context (reproduced with
  two `F` overloads returning 1-D and 2-D arrays and `X : Integer := F (2);`).
  Under TR7 it silently made the compatibility test always false.
- **Impact:** Wrong overload scoring and a hard Guile failure.
- **Fix:** `(not (index-expr-type-compatible? expr index-type env))`.

### R-016 — Parser `let` bindings rely on left-to-right evaluation

- **Location:** `src/tr7-ada/parser-declaration-types.sld` (record
  representation components and several declaration parsers),
  `parser-statements.sld`, `parser-declaration-core.sld`,
  `parser-declaration-generics.sld`, `parser-declaration-tasking.sld`.
- **Evidence:** R7RS leaves the order of `let` initializer evaluation
  unspecified. Several bindings consume tokens and must run in order, e.g.
  `(let ((names ...) (_at (expect-keyword! 'at)) (offset (parse-expression)) ...))`.
  Guile evaluates them in a different order than TR7, so it parsed `at` as an
  expression: `error: 8:13: expected an expression` for record representation
  clauses. Reproduced with a two-component record and GNAT-valid source.
- **Impact:** Legal programs fail under Guile; behavior depends on host
  evaluation order.
- **Fix:** Use `let*` wherever bindings consume parser input (done for all
  parser `let` forms with two or more side-effecting initializers).

### R-017 — Zero-argument continuation call

- **Location:** `src/tr7-ada/evaluator-tasking.sld:188` and `:408`
  (`((*task-return*) 'done)`).
- **Evidence:** In Scheme `((*task-return*) 'done)` first calls
  `*task-return*` with **zero** arguments and then calls its result with
  `'done`. `*task-return*` is a continuation, so this invokes it with zero
  values. Guile raises `Zero values returned to single-valued continuation`
  for a minimal task with a body; TR7 tolerated it. Instrumenting the
  continuation confirmed `CONT ARGS=()`.
- **Impact:** Any task activation could fail under Guile.
- **Fix:** Call the continuation directly: `(*task-return* 'done)`. Also made
  `register-task-owner!` return an explicit `#t`/`#f` instead of the result of
  a trailing `when`, avoiding zero-value leakage into `for-each`.

### R-018 — Overloaded array indexing mishandled enum/index/result types

- **Location:** `src/tr7-ada/evaluator-overloads.sld`
  (`index-value-compatible-with-type?`, `result-index-score`) and
  `src/tr7-ada/checks-scope-core.sld` (`type-def-category`).
- **Evidence (ACATS C87B23A, after R-015 made index compatibility
  effective):**
  - A `case` on a user enumeration type was rejected because the category
    check compared the enum literal `'C'` with the type category; enums are
    now their own category and are accepted as discrete (C41320A/C42006A).
  - A private type's full view in its own package body was not used, so a
    case/assignment on `P.T`/`P.LT` saw only the private view (C54A04A).
  - Derived types written as `new Integer range 0 .. 1` carry a `range-type`
    wrapper and a bare type name inside it; `type-def-category` did not
    unwrap either, so the full view was lost.
  - `index-value-compatible-with-type?` required identical enum base names,
    but overloaded literals (`C`, `TRUE`) are resolved by context; equal
    positions in the declared index type are acceptable. Boolean index types
    also need to accept enum literals named `true`/`false`.
  - `result-index-score` treated all floating types as equally compatible,
    so an array of `NUM4` could be chosen over an array of `FLOAT` for a
    `FLOAT` target. Exact type matches now receive a large score bonus.
- **Impact:** Valid ACATS tests failed or selected the wrong overload.
- **Fix:** Enum category handling, full private views for the defining
  package body, `range-type` unwrapping, contextual enum compatibility, and
  exact-result-type preference in index scoring.

### R-019 — Index type lost when only a qualified bound names it

- **Location:** `src/tr7-ada/evaluator-types.sld`
  (`resolve-index-definition`, `index-range`).
- **Evidence:** For `A : array (NOTE'(A) .. D) of ...`, the AST stores `#f` in
  the index type slot; the type name only appears inside the qualified low
  bound. The resolver defaulted to `Integer`, so dimension metadata said
  `integer` while the bounds were `NOTE` enum values. Overload scoring then
  compared `C` against `integer` and failed (ACATS C87B23A).
- **Impact:** Wrong index metadata for qualified ranges; latent runtime bound
  mismatches.
- **Fix:** Recover the declared type name from `T'(...)` when the slot is
  empty, and re-home enum bounds onto the declared index type by position.

### R-020 — Guile segfaults building a concatenated array value

- **Location:** `src/tr7-ada/evaluator-operators.sld` (`concat-arrays`).
- **Evidence:** ACATS C34005A segfaulted under Guile. Reduced to
  `B := (X & 1.0) /= (1.0, 2.0, 3.0, 1.0);` where `X` is a three-element
  `Float` array. The crash occurred in the loop copying the scalar operand
  into the result vector, even with `(vector-set! target 3 0)`, although
  `target` was a four-element vector. gdb showed the Guile VM reading from an
  invalid object address; valgrind reported an invalid read in the VM. This
  appears to be a Guile VM/compiler issue with that `vector-set!` loop shape,
  not a TR7-visible bug.
- **Impact:** Full ACATS could not run under Guile.
- **Fix:** Replace the manual copy loops with `vector-copy!` and
  `vector-fill!`, which are portable R7RS and avoid the miscompiled path.
  Regression test `tests/regressions/concat_array_scalar.adb`.

### R-021 — Expanded names of generic units recurse into the unit itself

- **Location:** `src/tr7-ada/evaluator-expression-names.sld`
  (`own-expanded-name`), `src/tr7-ada/evaluator-calls.sld`
  (`subprogram-instance-from-formals`), `src/tr7-ada/state.sld`.
- **Evidence:** ACATS C41307D was killed by OOM under Guile. A capped trace
  showed an unbounded `CALL m` recursion. Inside a generic unit `M`, `M.S` /
  `M.T` was looked up as `m.s` / `m.t`; when that failed, the evaluator
  evaluated the prefix `M`, which is a nullary function, and called it again.
  The formal object binding was only present under the simple name `S`.
- **Impact:** Legal expanded names in generic units could recurse forever
  (host-dependent; TR7 happened to terminate).
- **Fix:** Bind `M.<formal>` aliases for generic type/object actuals at
  instantiation, record subprogram instance origins, and resolve `M.X` as a
  declaration of unit `M` only when `M` is on the call stack. (A wider
  heuristic for package elaboration broke ACATS C37102B and was removed.)

### R-022 — Scope walker assumes proper lists

- **Location:** `src/tr7-ada/checks-scope-walkers.sld` (`walk-scope-mode`).
- **Evidence:** ACATS CxA3005/CxA3007 failed under Guile with
  `Not a list: (pack . #t)` from `for-each`. Aspect associations are dotted
  pairs like `(pack . #t)`; the generic AST walker iterated them as lists.
  TR7's `for-each` tolerates improper lists, Guile's does not.
- **Impact:** Legal aspect specifications could fail static traversal.
- **Fix:** Walk pairs and their tails explicitly instead of assuming a proper
  list.

### R-023 — Surrogate code points crash mapping domain/range

- **Location:** `src/tr7-ada/strings-core.sld` (`mapping-selected-chars`).
- **Evidence:** ACATS CxA4025 failed under Guile with
  `integer->char: Argument 1 out of range: 55296` while scanning a
  `Wide_Character` mapping. Guile rejects surrogate code points; TR7 accepts
  them. The scan called `integer->char` for every mapping position.
- **Impact:** `To_Domain`/`To_Range` on wide mappings could abort.
- **Fix:** Only convert positions that the host can represent, and skip
  unrepresentable positions.

## Remediation log

Fixes were made as small commits on `main`:

| Finding | Commit(s) | Resolution |
| ------- | --------- | ---------- |
| R-001 | `8e75412` | `for-of` body read from AST index 4; regression test `tests/regressions/for_of_return.adb`. |
| R-002 | `ca176f7` | Private type initialization now flows through resolved type categories (removed the ad-hoc private check). Legal `C : P.T := P.Make;` is accepted; `subtype S is P.T; D : S := 1;` is rejected. |
| R-003 | `ca176f7` | Case discreteness uses resolved type categories, so derived float, floating-point `digits`, and fixed-point selectors are rejected. Error tests `case_user_float.adb`, `case_user_fixed.adb`. |
| R-004 | `ca176f7` | Categories split into integer/real (plus discrete/boolean/character/private); declarations, subtypes, derived types and qualified package types are tracked in scope. Error tests `real_to_integer.adb`, `integer_to_float.adb`. |
| R-005 | `ca176f7` | `Ada.Text_IO.Field` and `System.Storage_Elements.Integer_Address` accepted; bogus `Ada.Containers.Storage_Element` rejected; simple names checked as type/subtype marks and objects/packages rejected. Error tests `use_type_object.adb`, `use_type_package.adb`, `use_type_unknown_simple.adb`. |
| R-006 | `8242017` | `(scheme base)` imported by the numerics facade; fresh Guile import of every library succeeds. |
| R-007 | `c2b5dc0` | Harness uses per-run `mktemp -d` with trap cleanup, per-test working directories, captured diagnostics, covers cases/regressions/examples/errors/packages, and no longer requires the TR7 host. |
| R-008 | `a495d71`, `7859107` | Live-length storage, then an order-statistic treap with a maintained hash index; priority queues use a binary heap. Independent review fixes included a hashed-set Replace_Element regression, a fixnum-safe priority generator, store-aware set rebuilds and the Capacity >= Length invariant. |
| R-009 | `66c4511` | PARTIAL: preorder/descendant traversals are iterative and linear. Appending a tree node still copies the node vector and child lists still append. |
| R-010 | `66c4511` | PARTIAL: pending wakes are kept in resume order and woken tasks are prepended (O(k), no backlog copy). Enqueue and index removal still append/rebuild lists. |
| R-011 | `4220ec2` | Container registries, tamper lists and pending wakes reset at the start of `interpret-units`. |
| R-012 | `ca176f7` | Private-type names are a per-run hash table reset by the scope pass. |
| R-013 | this document + docs update | Reworked status/compiler/known-issues text and counts. |
| R-014 | `cab4507` | Checker state is mutated only through setters/getters owned by `checks-scope-core`/`checks-scope-walkers`. |
| R-015 | `f8edb87` | Parenthesized the index compatibility predicate. |
| R-016 | `3990766` | Parser `let` forms that consume input converted to `let*`. |
| R-017 | `2fe0117` | `(*task-return* 'done)`; `register-task-owner!` returns an explicit boolean. |
| R-018 | `2e6db8d`, `1f696cd` | Enum category handling, private full views for the defining package, `range-type` unwrapping, contextual enum compatibility, and exact-result-type preference in index scoring. Verified with ACATS C41320A, C42006A, C54A04A, C87B23A. |
| R-019 | `2e6db8d` | Index type recovered from a qualified bound and enum bounds re-homed on the declared index type. Verified with ACATS C87B23A. |
| R-020 | `32e0107` | Replaced the miscompiled copy loop with `vector-copy!`/`vector-fill!`; regression test `concat_array_scalar.adb`. |
| R-021 | `9e4cb1d` | Generic formal expanded-name aliases + subprogram origin tracking; regression test `generic_expanded_formal.adb`. Verified with ACATS C41307D on TR7 and Guile. |
| R-022 | `3b97fb0` | Pair-wise AST traversal instead of `for-each` on possibly dotted lists. Verified with ACATS CxA3005/CxA3007 under Guile. |
| R-023 | `17daf88` | Guard unrepresentable code points in mapping domain/range scans. Verified with ACATS CxA4025 under Guile. |

### Remaining work (R-008)

Resolved by `7859107`: map/set entries are stored in an order-statistic treap
(O(log n) expected insert/delete/reference), hashed containers use a
maintained hash index (O(1) expected bucket lookup plus O(log n) rank), and
priority queues use a binary heap. Measured on TR7: hashed-map lookup
23.24 s (was 90.11 s treap-only and 22.76 s with the old position index),
ordered-map lookup 18.10 s (was 18.99 s), and mixed stress scaling
5.09/11.55/22.18 s for N=1000/2000/4000.

Residual approximations: `Generic_Keys` Find/Floor/Ceiling still scan linearly
because the user key function need not match container order; bulk rebuilds
(Copy/Assign/set algebra) are O(n log n); treap balance is expected rather than
worst-case; and a pathological hash function degrades hashed lookup toward
O(k log n) for an equal-hash bucket. Differential (336), Guile smoke (336) and
ACATS-Guile (1113) pass on the committed tree, as does ACATS-TR7
(1113 passed, 0 failed, 0 skipped, 0 timed out).

## Verification log

- Baseline branch: `main` at `b5db921`.
- After remediation: differential suite `332 passed, 0 failed, 0 skipped`.
- Guile smoke suite: `332 passed, 0 failed, 0 hung` (was 214/31 before the
  portability fixes).
- Full curated ACATS on TR7: `1113 passed, 0 failed, 0 skipped`.
- Full curated ACATS through Guile (`tools/run-acats.sh --guile`, added in
  `4f10ce7`): `1113 passed, 0 failed, 0 skipped`.
- Final source commits: `2e6db8d` (index resolution/scoring), `1f696cd`
  (static categories), `f678489` (subtype-chain test).
- Checker/container/R7RS integration: `b3bd274`, `9407359`, `30eca83`,
  `9087de6`, `5f614c2`; precise statement context: `a1ac96a`.
  Re-verified after `a1ac96a`: differential `334`, Guile smoke `334`,
  ACATS `1113` on TR7 and `1113` through Guile, all with zero failures,
  skips or timeouts.
- Performance/documentation integration round: `a495d71` (container live
  lengths and hot paths), `b0ff931` (parser/checker accumulation), `5d03c9a`
  (string/Text_IO accumulation), `25a83af` (frame updates and trace cap),
  `4bbb4c4` (runtime registry resets).
- Container entry store (R-008): `7859107` (order-statistic treap plus
  maintained hash index; priority-queue heap). Re-verified on the final tree:
  differential `336`, Guile smoke `336`, ACATS `1113` on TR7 and `1113`
  through Guile, all with zero failures, skips or timeouts.

## Second review pass (2026-12-22)

Scope: all changes from 2026-12-15 to 2026-12-22 at `3197651`. All four suites
were green at review time, so these are latent gaps rather than active suite
failures. All entries are now fixed or carry a documented partial status.

| ID | Area | Severity | Status |
| -- | ---- | -------- | ------ |
| R-024 | Tree argument evaluation swallows user exceptions | High | FIXED |
| R-025 | `Ada.Tags.External_Tag` function ignores representation clauses | High | FIXED |
| R-026 | Per-run state retained in registries and tasking globals | High | FIXED |
| R-027 | `assq` used with integer keys | Medium | FIXED |
| R-028 | `display` used without importing `(scheme write)` | Medium | FIXED |
| R-029 | `Wide_Character` surrogate positions are host-dependent | Medium | FIXED (documented) |
| R-030 | `concat-arrays` loses enum/boolean index bounds | Medium | FIXED |
| R-031 | Container `Next` silently ignores non-variable actuals | Medium | FIXED |
| R-032 | `use type` checked against global instead of lexical visibility | Medium | FIXED |
| R-033 | `case` selector checks miss private composite and call results | Medium | FIXED |
| R-034 | Private-view handling in the checker is context-insensitive | High | FIXED |
| R-035 | `run-scope-pass!` cannot see its own export additions | Medium | FIXED |
| R-036 | Guile smoke harness checks exit status only | Medium | FIXED |
| R-037 | ACATS Guile mode has no per-test timeout | Medium | FIXED |
| R-038 | `text-file-lines` returns the live lines list | Low | FIXED |
| R-039 | `append-reverse` duplicated in five modules | Low | FIXED |
| R-040 | `define-in-frame!` assumes namespace < 3 | Low | FIXED |
| R-041 | Container registry index can drop a valid type name | Low | FIXED |
| R-042 | `tree-node-children` exposes internal child state | Low | FIXED |
| R-043 | Child unit does not see its parent package's private view | High | FIXED |

- **R-024** `container-trees.sld:342-357`: positional arguments are evaluated
  under `(guard (e (#t 'skip)) ...)`, so a real `Constraint_Error` in
  `New_Item` is skipped. Verified: `Append_Child (T, R, 1 / Z)` reports no error
  under tr7-ada; GNAT raises `Constraint_Error`. Fixed by selecting
  `New_Item` from its formal position (2 for Append/Prepend_Child, 3 for
  Insert_Child) instead of probing values; the repro now raises
  `Constraint_Error` and Cxai007 still passes.
- **R-025** `packages-tasking-meta.sld:226-232,253-271,336-342`: the
  `Ada.Tags.External_Tag` function returns the internal type name instead of
  the `'External_Tag` representation. Verified: GNAT prints `Foo`, tr7-ada
  prints `TAGEQ2.T1`. Tag `=`/`/=` use `string-ci=?`; external tags are
  case-sensitive.
- **R-026** `interpret-units` does not reset `*primitive-procedures*` or
  `*derived-procedures*`, the list/vector container registries, or
  `*current-task*`/`*task-return*`/`*current-task-entry*`. Verified in one
  Guile process: two runs grew primitives `7 → 14` and derived procedures
  `3 → 6`.
- **R-027** `env.sld:94-105` looks up integer namespace keys with `assq`;
  `strings-core.sld:262-280` caches identity templates with `(assq size ...)`.
  R7RS leaves `eq?` on numbers unspecified; use `assv` or a hash table.
- **R-028** `types.sld:781-790` uses `display`, but `types.sld` does not import
  `(scheme write)`; a fresh Guile import warns `possibly unbound variable
  display`.
- **R-029** `Wide_Character'Val (55296)` succeeds on TR7 but raises under
  Guile, whose `integer->char` rejects surrogates. Host-character limitation;
  document it.
- **R-030** `evaluator-operators.sld:1188-1190`: the concat upper bound falls
  back to the integer `total` when the index low bound is an enum or boolean.
  `advance-dimension-bound` already handles those cases.
- **R-031** `container-lists.sld:250-252` (and the analogous sequence/tree
  code) catches lvalue errors and writes only when mutable. Verified:
  `Next (C)` with a constant cursor was accepted; GNAT rejects it. Statement
  context is now a one-shot claim token: only the outermost call of a call
  statement performs in-out write-back, and nested argument/default/callback
  calls do not. List, sequence and tree sibling operations all use it.
- **R-032** `use type T;` outside a local `T`'s scope is accepted,
  `use type Ada.Text_IO.Field;` is accepted without `with Ada.Text_IO;`, and
  `use type Ada.Text_IO;` (a package) is accepted; GNAT rejects all three.
  `package-visible?` treats all known/predefined names as globally visible.
- **R-033** `case` on a private type whose full view is an array passed, as
  did `case F is` where `F` returns `Float`; GNAT rejects both. Fixed by
  categorizing function-call results (including parameterized calls and
  generic formal subprograms), while object indexing/slicing is treated
  separately (`String` index -> `Character`, slice -> `String`). Category
  `#f` remains "unknown" and is permissive.

- **R-034** `checks-scope-core.sld:572-582,629-660`: private-view handling
  is context-insensitive. Verified false rejection: with
  `type T is private; subtype S is T;` in a package spec and `T` completed
  in the private part, `V : S := 1;` in the package body is rejected by
  tr7-ada while GNAT accepts it. Verified false acceptance: `X : T := 1;`
  in the package's public part is accepted because the full-view table
  already contains the private-part completion, while GNAT rejects it. Track
  view visibility at the use site and recompute subtype categories after the
  full view is known.
- **R-035** `checks-scope.sld:227-247`: `exports` is local, but
  `find-package-exports-by-name` reads the module-global `*package-exports*`,
  which is only updated after the loop. Chained instantiations/renames
  (`Q1 is new G; Q2 renames Q1; Q3 renames Q2;`) cannot resolve the earlier
  additions. Currently masked by permissive fallbacks. Pass `exports`
  explicitly or update the global incrementally.
- **R-036** `tools/run-guile-smoke.sh`: a test passes when its exit status is
  zero; stdout is never compared with the expected GNAT/TR7 result. A test
  printing incorrect output would still be reported as passing. Compare the
  captured output or diff both hosts.
- **R-037** `tools/run-acats.sh`: the `--guile` mode has no per-test timeout.
  A hanging test can block the suite indefinitely; during this work a hang
  only ended when the OOM killer terminated it. Add a configurable timeout
  and report it separately from a wrong result.
- **R-038** `text-io-model.sld:153,171-186`: `text-file-lines` now returns the
  live line list, which `New_Line` extends in place. A retained snapshot
  would observe later appends. Current callers do not retain it; return a
  copy or document the restriction. `text-file-buffer` is O(pieces) per call
  and should not be used per character.
- **R-039** `append-reverse` is defined identically in
  `checks-scope-core.sld:83`, `parser-declaration-core.sld:24`,
  `parser-declaration-generics.sld:19`, `parser-declaration-types.sld:25`
  and `parser-unit.sld:16`. Move it to a shared list helper in
  `(tr7-ada util)`.
- **R-040** `env.sld:273-277`: `define-in-frame!` unconditionally reads
  `(vector-ref frame (+ 4 namespace))`; the old `frame-set-slot!` guarded
  `index < 3`. All current callers use namespaces 0-2, but a future call
  with 3 would be out of range. Guard or assert.
- **R-041** `container-support.sld:192-211`: when an entry's type name
  changes, the old type name is deleted from the hash index even if another
  entry still uses it. Type names are currently unique per package instance;
  reference counting or an index rebuild would make this robust.
- **R-042** `container-trees.sld:119-124`: when the back child list is empty,
  `tree-node-children` returns the stored front list directly. A caller
  mutating it would corrupt the tree state. Document it as read-only or
  return a copy.

- **R-043** `checks-scope-core.sld` (`select-type-category`): a child unit
  body is walked with only its own package name on the private-view stack.
  Verified: `package body P.Q is X : P.T := 1; end P.Q;` where `P.T`'s full
  view is `range 1 .. 10` is rejected with `incompatible expression type for
  object 'x' (expected private, found integer)`, while GNAT accepts it (a
  child unit has visibility on its parent's private part). Fix: treat an
  enclosing private view of `P.Q` as exposing `P` (ancestor containment),
  verified in a tree copy; a regression package test was added.

Performance observations from the same pass (beyond R-008/R-009/R-010):

Addressed in `a495d71`, `b0ff931`, `5d03c9a`, `25a83af`, `4bbb4c4`:

- Maps no longer copy the whole entry vector on insert/delete; they shift in
  place with amortized backing growth (`container-maps.sld`). Hashed lookup
  now uses a maintained hash index (O(1) expected), and priority queues use a
  binary heap (O(log n)). Sorting-array shift remains O(n) per mutation
  (PARTIAL).
- Tree capacity no longer rescans all nodes per insert, child append is O(1),
  and `tree-forest-node-count` is linear (`container-trees.sld`).
- Queue FIFO enqueue/dequeue is O(1) amortized; priority dequeue still scans
  (`container-queues.sld`).
- Parser and checker accumulators were converted to cons/reverse or segment
  concatenation (`parser-*.sld`, `checks-scope-core.sld`).
- `define-in-frame!` no longer rebuilds the slot list for new names and keeps
  the frame hash index up to date (`env.sld`).
- Repeated `string-append` accumulators were replaced with output string
  ports (`utf-encoding.sld`, `strings-fixed.sld`, `strings-unbounded.sld`,
  `formatting-bounded.sld`, `evaluator-operators.sld`, `util.sld`).
- Text_IO buffers use piece lists and O(1) line appends
  (`text-io-model.sld`).
- `trace-line` indentation is capped (`interpreter-support.sld`).
- The unused `left-keys`/`left-keys-vec` computation was removed while
  updating set live lengths.
- Container registries are hash-indexed and all family registries reset per
  run; runtime registries and tasking continuation globals also reset
  (`state.sld`, `interpreter.sld`).
