# Follow-up code review — 2026-12-24 (afternoon)

Scope: changes in the last day around the previous review, focusing on the
commits after the 2026-12-24 00:39 review snapshot (`6e92caf` through
`a2727b6`): the R-01..R-16 resolution commits `2bcbe2a`, `e8e6d0c`,
`def5e97`, and the subsequent work through `a2727b6` (tasking, exceptions,
indexing, representations, Text_IO, generic template scoping). One issue
from `6eb98f3` (from the 2026-12-23 tasking work just outside the strict
24-hour cutoff, missed by the earlier review) is also recorded below. Findings
from the previous review that are still only partially resolved are called out
explicitly.

Method: read the diffs and the current touched modules, checked the
documentation against the tree, and ran focused probes against TR7 with
GNAT as an oracle only. No compiler or runtime sources were modified for
this review. Probes are in `/tmp/opencode/review2_probes/` and referenced
by name below.

Severity labels: **H** = wrong semantics / illegal code accepted or legal
code rejected, **M** = significant correctness, portability, memory/speed
or documentation problem, **L** = cleanup/gap.

## Summary of findings

| ID | Sev | Finding | Area |
|---|---|---|---|
| R2-01 | H | Entry profile matching treats all scalar types with the same base as compatible, so overloaded entries select the wrong entry | tasking/overloads |
| R2-02 | H | Static task entry/discriminant map still collides for nested task types inside the same package (legal program rejected) | static checker |
| R2-03 | H | Exception cache identity is not qualified by enclosing generic instance; nested-package exceptions are shared across separate generic instantiations | exceptions/generics |
| R2-04 | M | `*exception-decl-cache*` is an unreset module global with linear lookup and unbounded retention | state/performance |
| R2-05 | M | Generic package templates are still registered in a global simple-name list on every elaboration; library body lookup ignores lexical scope | generics/state |
| R2-06 | H | Timed/conditional entry-call select evaluates entry actual expressions twice | tasking/correctness |
| R2-07 | H | Timed entry-call select evaluates the delay expression up to twice and bypasses open-select guard/delay handling | tasking/correctness |
| R2-08 | M | Silent 32-attempt cap changes valid timed entry calls into timeout branches | tasking/scheduling |
| R2-09 | M | R-10 scheduler work is incomplete: linear alist/list state, repeated scans, unpruned masters/pending calls | tasking/performance |
| R2-10 | M | `make-task-value-like` ignores the target type and returns the source object unchanged | types/conversions |
| R2-11 | H | `--check` still accepts assignment to predefined exceptions and selected predefined literals/types | static checker |
| R2-12 | H | Qualified-expression check still accepts wrong types for floating types, overloaded callees and aggregates | expressions/checker |
| R2-13 | M | Text_IO "lazy" input is defeated by End_Of_Line/End_Of_File/Skip_Line/Set_Line/Skip_Page/End_Of_Page | Text_IO/performance |
| R2-14 | M | Text_IO flush still rewrites the whole host file on every flush, so frequent Flush is quadratic | Text_IO/performance |
| R2-15 | L | Text_IO line store mutates `*text-files*` list pairs in place and does not invalidate per-file line caches | Text_IO/state |
| R2-16 | L | Scope-frame layout gained a 6th slot but `make-category-scope` still constructs 5-slot frames; `frame-replace` silently drops out-of-range slots | static checker |
| R2-17 | H/L | Expanded subprogram names (`Sub.use_visible_decl`) are accepted for use-visible declaration, which GNAT rejects | visibility |
| R2-18 | M | Resolution addendum/known-issues overstate R-09/R-10/R-11/R-15 evidence; referenced regression tests are not in the repository | documentation/tests |

## Detailed findings

### R2-01 (H) Overloaded entry profile matching conflates distinct scalar types

Location: `src/tr7-ada/evaluator-tasking.sld:109-115` (`type-profile-compatible?`),
used by `accept-profile-matches?` (`117-137`), `accept-profile-tag-matches?`
(`139-150`), `entry-decl-profile-matches?` (`984-1003`) and `call-task-entry`
(`1005-1074`). Introduced/widened by `cfd51c5` and `9f371e9`.

`type-profile-compatible?` accepts a formal and actual scalar type as soon as
`(eq? (scalar-base formal) (scalar-base actual))`. That makes `Integer` and
`NewInt` (a derived integer type), or two unrelated enumeration types with the
same literal count, indistinguishable when matching overloaded entries.

Probe `rev_entry_overload2.adb` has overloaded entries `E (NewInt)` and
`E (Integer)` with a selective accept loop; the first call passes `NewInt'(1)`
and the second `Integer'(2)`:

```text
TR7:  A2
GNAT: AB
```

TR7 selected the wrong accept for the second call (the first accept ran twice).
The corresponding ACATS test `c95095c` still fails with:

```text
FAILED ENTRIES DIFFERING ONLY BY THE BASE TYPE OF A PARAMETER CAUSED CONFUSION
```

This is an incomplete resolution of earlier R-05/cfd51c5's "matched overloaded
entry profiles". The tasking module also duplicates profile compatibility logic
that exists in `evaluator-calls.sld`/generic formal matching; the copies should
not diverge.

Proposed fix:
- Use nominal type identity (with explicit subtype/universal-parameter handling)
  for overload profile matching, not scalar-base equality. Compare resolved
  type descriptors/declaration identities, including enumeration base identity.
- Reuse a single profile-matching helper across direct entry calls, pending
  calls, selective accepts and generic formal subprogram matching.
- Add `rev_entry_overload2.adb`/`c95095c` style regression tests and ensure
  entry family index is part of the compared profile.

### R2-02 (H) Static task map still collides across nested scopes in one package

Location: `src/tr7-ada/checks-scope-walkers.sld:556-679`
(`task-qualified-name`, `task-map-key`, `task-map-entry`,
`collect-task-entry-map`, `collect-task-discriminant-map`,
`initialize-task-maps!`).

The R-05 fix keys tasks by `*current-package*` + simple task name, and
`initialize-task-maps!` only tracks `package-spec`/`package-body` prefixes while
walking the whole unit tree. Two task type declarations named `T` in different
procedures/blocks of the same package, or a nested task type inside a procedure,
both get key `P.T`; the later record shadows the earlier one. The same applies
to generic instance scopes and task types nested inside task bodies.

Probe `rev_task_scope.adb` is legal Ada:

```ada
package Rev_Task_Scope is
   task type T is entry A; end T;
   procedure Q;
end Rev_Task_Scope;
package body Rev_Task_Scope is
   task body T is begin accept A; end T; end T;
   procedure Q is
      task type T is entry B; end T;
      task body T is begin accept B; end T; end T;
   begin null; end Q;
end Rev_Task_Scope;
```

TR7 rejects it in `--check`:

```text
error: undeclared entry 'a' in task body
```

GNAT accepts it. The nested task `T` in `Q` overwrote entry map `Rev_Task_Scope.T`
used for the outer package task body.

Also, `initialize-task-maps!` and `walk-scope-decls` still mutate module globals
`*task-entry-map*`/`*task-discriminant-map*` with `set!` and `dynamic-wind`
instead of a per-check context value, and the declaration records are all
collected before scope walking.

Proposed fix:
- Key entries/discriminants by lexical scope path or declaration identity
  (package → subprogram/procedure/block/task → task name), or resolve them by
  walking from the enclosing declaration scope instead of pre-seeding a global
  simple-name map.
- Pair task bodies with the spec declaration in the same declarative region
  (including expanded/qualified names), and keep the maps immutable for the
  duration of scope walking.
- Add regression tests for nested task types with the same name in one package
  (both legal spec/body pairing and an illegal entry name mismatch).

### R2-03 (H) Nested-package exception identity leaks across generic instantiations

Location: `src/tr7-ada/evaluator-declarations.sld:236-254,327-337`
(`*exception-decl-cache*`, `cached-exception-object`), with markers installed at
`src/tr7-ada/interpreter.sld:79-80` and
`src/tr7-ada/evaluator-declaration-generics.sld:1190-1191,1458-1459`.

The cache key is `(marker decl name)`, where `marker` comes from `$scope-instance`
in scope. For a package declaration, `$scope-instance` is the *static declaration
AST* `decl`. For a generic package instantiation the instantiation handler sets
`$scope-instance` to the instantiation declaration AST (distinct per instantiation
site), so exceptions declared directly in the generic package spec are distinct
per instantiation. However, a nested package spec inside the generic package
replaces `$scope-instance` with its own static `decl` AST, which is identical in
every instance of the outer generic package. Exceptions declared in that nested
package then share one object across distinct instantiations.

Probe `rev_generic_nested_exc.adb`:

```text
TR7:  WRONG-SHARED
GNAT: OK-DISTINCT
```

and the variant with a procedure in the generic package body raising the nested
package exception (`rev_generic_nested_exc2.adb`) also prints `WRONG-SHARED` on
TR7. A plain non-generic nested package pair correctly prints `OK-PLAIN` on TR7.

Proposed fix:
- Represent `$scope-instance` as an instance identity chain, e.g. parent scope
  identity + declaration identity, so recursive elaboration of the same static
  declaration (CB1004A/CB1005A) still shares identity while distinct generic
  instantiations produce distinct nested-package identities. Alternatively
  allocate an instance id when a generic package is instantiated and include it
  in markers for all declarations elaborated inside that instance.
- Add both probe programs as regression tests (including the recursive generic
  instantiation cases that must remain shared).

### R2-04 (M) Exception declaration cache is unreset global state with linear scans

Location: `src/tr7-ada/evaluator-declarations.sld:236-254`.

`*exception-decl-cache*` is a module-level list that is never cleared by
`reset-runtime-state!`/`reset-runtime-registries!` (`interpreter.sld:220-300`,
`state.sld:262-292`). Every exception declaration lookup walks the list
linearly; every new declaration conses a record retaining the marker, AST,
name and exception object for the whole process. Repeated interpreter runs in
one host reuse a stale cache and grow memory; even a single program with many
dynamic generic/local declarations can retain obsolete objects.

Proposed fix:
- Move the cache into `state.sld` with a state setter and reset it in
  `reset-runtime-registries!`, or store cached objects on the declaration's
  scope/declaration record rather than a process-global list.
- Use an SRFI-69 `eq?` hash table keyed by the instance marker plus declaration
  site (or a per-scope map) instead of a linear alist. Keep the marker chain fix
  from R2-03.

### R2-05 (M) Generic package template lexical scoping is incomplete and leaks globally

Location: `src/tr7-ada/evaluator-declaration-generics.sld:177-200,274-283,951-955,1464-1468`;
`src/tr7-ada/interpreter.sld:56-63,84-93`.

`a2727b6` added a hidden environment object `$generic-package-template:NAME` and
prefers it in `find-generic-package-template-resolved`, which fixes the simple
shadowing test. However:
- `register-generic-package-template!` still conses a new template onto the
  global `*generic-package-templates*` on **every elaboration** of a local generic
  declaration. A generic declaration inside a recursive procedure or loop grows
  the global list without bound; stale templates remain reachable and can be
  returned by the global fallback.
- `run-package-body!` in `interpreter.sld:89` still uses the global simple-name
  `find-generic-package-template` rather than the lexical environment, so a
  local generic template with a colliding name registered earlier can be matched
  to a later library generic package body.
- The hidden key is stored in the Ada object environment alongside user names;
  any tooling/environment dump sees implementation names, and `define-object!`
  redefinition/mirroring behavior for that key is not documented.

Proposed fix:
- Keep templates only in lexical environment objects (or a dedicated
  environment/scope table), not in a global simple-name list; for top-level
  library generic units, key by canonical unit name and pass the unit context to
  `run-package-body!`.
- Avoid recomputing/registering new templates on recursive elaboration when the
  same declaration is re-elaborated, or reset the template cache with runtime
  state and verify lifetime boundaries for local generics.
- Add a regression test with a local generic declaration called repeatedly and a
  colliding name across scopes.

### R2-06 (H) Entry actuals are evaluated twice in a timed/conditional entry call select

Location: `src/tr7-ada/evaluator-tasking.sld:1738-1747` (`pre-evaluate-entry-args`),
`1765-1782` (`attempt-entry-call`), `1815-1897` (`execute-entry-call-select`).

`attempt-entry-call` evaluates every actual parameter expression once with
`pre-evaluate-entry-args`, then, when the target is waiting for the entry, calls
`call-task-entry`, which calls `bind-arguments!` and evaluates the same actual
expressions again. An entry actual with side effects runs twice; an actual that
raises may also behave differently between the pre-evaluation and the binding.

Probe `rev_select_eval_once.adb` uses `Inc` (increments a counter and returns 5)
as the actual in `select T.E (Inc); or delay 1.0; end select;`:

```text
TR7:  X= 5
      COUNT= 2
GNAT: X= 5
      COUNT= 1
```

The issue was introduced by `6eb98f3` (2026-12-23) and was missed by the
earlier review.

Proposed fix:
- Evaluate entry actuals exactly once when the entry-call statement is entered
  (for timed/conditional entry calls, actuals are evaluated before choosing the
  alternative). Pass the evaluated values (and locations/copy-out plan) into the
  rendezvous rather than re-evaluating ASTs.
- Make `call-task-entry` accept prepared actuals, or restructure
  `attempt-entry-call` so pre-evaluation and binding are a single operation; the
  timeout/else path must still evaluate actuals once (and handle side effects per
  Ada semantics).
- Add a differential test with a side-effecting actual and both accepted and
  timed-out paths.

### R2-07 (H) Timed entry-call delay expression double-evaluated and guards bypassed

Location: `src/tr7-ada/evaluator-tasking.sld:1815-1897` and `1899-1903`.

`execute-select-stmt` sends any select containing `entry-call-alt` directly to
`execute-entry-call-select raw-alts env`, bypassing `open-select-alts` (guard
filtering) and `evaluate-open-delay-alts` (delay evaluation once on entry). In
`execute-entry-call-select`:
- the `deferred?` branch evaluates the delay expression at line 1862 to compute
  `delay-value`, passes it to `defer-timed-entry-call!`, and after the timeout
  outcome evaluates the same AST again at line 1878;
- the `resumable?`/fallback branches evaluate it at line 1888 only when taken,
  not on select entry;
- guards on alternatives (if the parser permits them for this form) are not
  evaluated at all in this path.

A delay expression with side effects or a call to a function changing state will
run twice (or zero/once depending on branch). `838213e` fixed this only for the
non-entry-call select path, and its test `select_open_delay_eval.adb` exercises
that path only.

Proposed fix:
- Normalize all select alternatives (guards and delay expressions) once on entry
  in `execute-select-stmt` before dispatching to the entry-call branch; pass the
  evaluated delay value into `execute-entry-call-select`.
- Ensure every delay/guard/actual expression in a select statement is evaluated
  exactly once on entry regardless of which branch wins.
- Add tests for side-effecting delay expressions in both `select accept ... or
  delay ...` and `select T.E; or delay ...` forms.

### R2-08 (M) Silent 32-attempt cap in timed entry-call select

Location: `src/tr7-ada/evaluator-tasking.sld:1810-1814,1850-1856`.

`max-select-resume-attempts` is 32. After 32 `resume-task-now!` attempts that do
not reach a matching accept, `resumable?` becomes false and the code silently
takes the timeout branch, even for a valid target that would reach its accept on
attempt 33 (e.g. a task performing more than 32 zero-delay yields before its
accept). The comment calls this a scheduler fairness bound, but the behaviour is
observable Ada semantics and the limit is not documented in
`docs/known-issues.md` (only in the previous review note). `cfd51c5` resolution
text says fixed rounds caps were removed "except this bound"; the documentation
caveat is missing.

Proposed fix:
- Replace the bounded polling loop with an explicit scheduler work queue/fair
  clock so progress of other tasks is guaranteed without misclassifying a valid
  entry call. If a temporary bound is retained, make it configurable/diagnostic
  and document the semantic limitation in `known-issues.md`.

### R2-09 (M) R-10 scheduler/state performance work is only partial

Location: `src/tr7-ada/evaluator-tasking.sld:68-81,249-280,380-410,593-623,1275-1347`.

The earlier R-10 resolution claims "ordered work-queue passes" and hash-table
replacement, but the implementation still uses:
- `update-alist-entry` rebuilding the entire alist on every wait/pending/owner
  update, and `assoc-entry` linear scans (`*task-waits*`, `*task-pending-calls*`,
  `*task-owner-frames*`, `*task-exception-handlers*`, `*deferred-task-activations*`);
- `append` in `task-dependent-tasks`/`frame-dependent-tasks` and `append` per
  pending-call insertion, plus repeated `frame-dependent-tasks` scans in
  `await-tasks-in-frame!` → O(T²) or worse for task trees/many pending calls;
- `*suspended-tasks*` list operations (`remove-eq`/`append`/`reverse`) on every
  scheduling step, and `drain-runnable-tasks!` repeatedly copies/appends lists;
- `*completed-masters*` never pruned after master exit (frames stay referenced
  for the whole run); `cleanup-task-references!` removes waits/owners/etc. but
  never removes entries from `*task-pending-calls*` for the terminating task or
  callers waiting in timed pending calls;
- `max-select-resume-attempts` still present (see R2-08).

Proposed fix:
- Use SRFI-69 identity hash tables for task-keyed maps (wait, pending, owner,
  exception handlers, deferred activity, completed masters set) or explicit
  queues with O(1) push/pop; keep a single reverse-order dependency accumulation.
- Clear master entries when the master frame completes and resolve/abort
  pending calls targeting a completed task so callers receive Tasking_Error
  rather than hanging or retaining stale references.
- Add committed stress tests (the resolution note mentions `many_tasks.adb`,
  `many_select.adb`, `multi_entry_queue`; only `multi_entry_queue.adb` exists in
  the repository).

### R2-10 (M) Task conversion discards the target type

Location: `src/tr7-ada/types.sld:314-319` (`make-task-value-like`) and
`src/tr7-ada/evaluator-conversions.sld:236`.

`make-task-value-like` now returns `value` unchanged for any conversion. The
comment says this preserves active task entity identity, but the returned value
still carries the *source* type descriptor (`task-value-type`), not the target
derived task type. Any later use that depends on the static/dynamic type view
(entry profiles resolved from the value's type, task attributes, future derived
task discriminants/constraints) sees the wrong type. It also means the function
no longer matches its name/API contract.

Proposed fix:
- Separate task *entity identity* from *view type*: keep the canonical state
  object keyed by identity, but return a lightweight view carrying the target
  type and referencing the same state (or make all maps keyed by an entity id
  field rather than object identity).
- Add a regression for conversion between a derived task type and parent that
  checks identity, entry calls and type-dependent attributes.

### R2-11 (H) `--check` still accepts assignment to predefined exceptions and qualified literals

Location: `src/tr7-ada/checks-legality.sld:515-535`.

The R-06 fix rejects `True`/`False` and bare predefined type names when not
shadowed, but:
- `*predefined-value-names*` still exempts predefined exceptions and constants
  from the undeclared-target check (`Constraint_Error := Program_Error;` passes);
- selected assignment targets (`Standard.True := False;`, `Pkg.Constant := ...;`)
  are not checked at all because the new code only inspects `(name ...)` targets;
- local/predefined package names and enumeration literals other than
  `true`/`false` remain accepted if they are in `*predefined-value-names*`.

Probes (`rev_assign_exc.adb`, `rev_assign_std.adb`):

```text
TR7 --check: OK: /tmp/opencode/rev_assign_exc.adb
TR7 --check: OK: /tmp/opencode/rev_assign_std.adb
GNAT: error: left hand side of assignment must be a variable (both)
```

Proposed fix:
- Resolve assignment targets to their declaration category (variable vs
  constant vs exception vs type/package/literal) using the scope/value tables,
  including `select` names and expanded names; do not use
  `*predefined-value-names*` as a blanket exemption. Keep mutable predefined
  library objects writable by checking their declaration kind explicitly.
- Add negative tests for predefined exception, selected literal, selected
  constant, and package name assignments.

### R2-12 (H) Qualified-expression check still accepts wrong types

Location: `src/tr7-ada/evaluator-expressions.sld:330-370`
(`overloaded-callee-expression?`, `qualification-operand-compatible?`) and
`src/tr7-ada/checks-scope-walkers.sld:249-270`
(`check-qualified-expression`).

The R-02 resolution is explicitly incomplete:
- `qualification-operand-compatible?` unconditionally returns `#t` for any
  scalar type whose `scalar-base` is `float`;
- any callee that is overloaded with differing return type names is accepted
  without checking that an overload actually matches the qualification mark;
- strings, character literals and all aggregate forms are exempt;
- the static `check-qualified-expression` only checks categories `integer`,
  `boolean`, `character`, `enum` and ignores dotted names, so float/real,
  derived record/array/access and many selected names pass.

Probe `rev_qual_float.adb` (`type F1 is new Float; type F2 is new Float;
function G return F2; X : F1 := F1'(G);`):

```text
TR7 --check: OK
TR7 run:    2.00000E+00
GNAT:       error: expected type "F1", found type "F2"
```

Proposed fix:
- Remove the blanket float exemption; distinguish universal real expressions
  (already handled by `universal-numeric-expression?`) from typed float
  expressions, and check base/nominal identity for derived float types.
- For overloaded callees, require at least one resolved candidate whose return
  type matches the qualification target (or resolve the operand against the
  target type and report ambiguity/error rather than skipping the check).
- Extend static qualification checking to derive the actual expression type from
  declarations/overloads, covering real types and non-scalar categories; add
  focused tests for float, derived record/array and overloaded callee cases.

### R2-13 (M) Text_IO lazy input is still forced to a full string by common operations

Location: `src/tr7-ada/text-io-model.sld:138-150` (`text-file-input-text`),
and callers in `src/tr7-ada/text-io-packages.sld`:
`set-input-line!` (59), `skip_line` (466), `end_of_line` (537),
`end_of_file` (563-567), `skip_page` (755-761), `end_of_page` (803).

`text-file-input-text` joins the entire line list into a string and stores it in
vector slot 7. Any call to End_Of_Line, End_Of_File, Skip_Line, Set_Line,
Skip_Page or End_Of_Page forces that join, so a program calling End_Of_File or
End_Of_Line while reading a large file still allocates and retains the whole
file string in addition to the line cache (and the line list). This undermines
the R-11 "lazy full-file join" claim for common Text_IO usage. `End_Of_File`
also computes `(length lines)` per call and scans from offset each time.

Proposed fix:
- Implement End_Of_Line/End_Of_File/Skip_Line/Set_Line/Skip_Page/End_Of_Page on
  the cached line/start vector (`text-file-ensure-input-line-cache!`,
  `text-file-char-at-offset`, line index) instead of `text-file-input-text`.
- Keep the joined string path only for operations that truly need a contiguous
  string; consider dropping slot 7 caching for input files once all callers use
  the line model.
- Add a committed differential test that opens a large input file and calls
  End_Of_Line/End_Of_File (and check both TR7 and Guile).

### R2-14 (M) Text_IO flush still rewrites the whole file each time

Location: `src/tr7-ada/text-io-model.sld:370-391` (`host-write-text-file`,
`text-file-flush!`).

Dirty tracking avoids rewriting when nothing changed, but every dirty flush
rewrites the complete file from all lines plus buffer. A program that flushes
after each line (`Put_Line; Flush`) performs O(N²) output and repeated full
memory/file copies. Open()` in `text-io-packages.sld` also flushes every matching
open output file before opening the same name. There is no streaming append/seek
output model.

Proposed fix:
- Track written prefix/bytes and append only new lines/buffer on flush for
  append/write files (with truncate only on Create/Reset Out_File), or use a
  host port kept open for output with buffered writes and explicit flush/close.
- Add a large-output performance smoke test (not just correctness) to catch
  quadratic flush behaviour.

### R2-15 (L) Text_IO line store mutates global list entries in place without cache invalidation

Location: `src/tr7-ada/text-io-model.sld:230-275`,
`text-file-ensure-input-line-cache!` at 434-470 and cache slots 19-24.

`text-file-set-lines!`/`text-file-append-line!` mutate the `*text-files*` alist
entry with `set-car!`/`set-cdr!` instead of using a state setter; this bypasses
the project convention that runtime state mutation goes through `state.sld` and
is not continuation-reentry safe. The line cache validates only the head
pointer (`eq?`), so appending to a line list in place keeps the same head pointer
and can leave a stale line-index/char cache in another open file object with the
same external name. A reader/writer pair for the same external file (or a
future append-then-read optimization) can therefore observe stale content.
`set-type-representation!` in `representations.sld:40-51` has the same in-place
`set-cdr!` pattern on `*type-representations*`.

Proposed fix:
- Either make line storage a persistent/immutable structure updated through
  `state-set-text-files!`, or add explicit generation counters/version invalidation
  on every in-place append and clear per-file line caches for all matching file
  views. At minimum document the single-view/read-only assumptions and check
  the same external-name multiple-open cases.
- Keep `*type-representations*` updates through `state-set-type-representations!`
  to avoid hidden mutation of state snapshots.

### R2-16 (L) Scope frame representation is inconsistent after adding metadata slot

Location: `src/tr7-ada/checks-scope-core.sld:563-575,658-670,914-915`.

The R-03/R-04 fix extended scope frames from 5 to 6 slots (`values types packages
bindings categories meta`) in `make-scope`, `scope-push-value-frame` and
`scope-add-meta`. `make-category-scope` still constructs a 5-slot frame:
`(list '() '() '() '() entries)`. `frame-meta` defensively returns `'()` for
short frames, and `frame-replace` silently returns the original 5-element frame
when asked to replace index 5, so calling `scope-add-meta` on a category scope
would drop the new metadata; future callers will hit this. The slot index
constants are also repeated across many functions.

Proposed fix:
- Update `make-category-scope` to include the 6th slot and centralize frame
  construction/access in named helpers (or use a small vector/record type) so
  adding fields cannot silently truncate.
- Add a unit assertion/check that all scope frames have the same length.

### R2-17 (H/L) Expanded subprogram names accept use-visible declarations

Location: `src/tr7-ada/evaluator-expression-names.sld:519-565`
(`subprogram-frame-lookup`, `own-expanded-name`), introduced/rewritten by
`14a8b67`.

Probe `rev_expanded_use.adb`:

```ada
package A is Z : Integer := 5; end A;
procedure P is
   use A;
   procedure Q is
   begin
      Put_Line (Integer'Image (P.Z));
   end Q;
begin Q; end P;
```

GNAT rejects `"Z" not declared in "P"`; TR7 prints `5`. `P.Z` is resolving a
use-visible declaration from `P`'s scope as if it were declared directly in
`P` (or falling back through the enclosing environment). The new frame lookup
still sees the use-imported binding in P's frame. Ada expanded names denote a
declaration in the named declarative region (not a use-visible declaration from
another package). This may predate the commit, but it is in the changed
expanded-name path and should be corrected or documented as a visibility
approximation.

Proposed fix:
- Track which bindings are declared directly in each frame versus imported
  through use clauses, and have `own-expanded-name`/frame lookup consider only
  direct declarations (plus nested package members via expanded lookup).
- Add a negative test for expanded name naming a use-visible declaration.

### R2-18 (M) Resolution documentation and regression evidence do not match the tree

Location: `docs/notes/review-2026-12-24.md:492-520`,
`docs/known-issues.md:84-100`; commits `2bcbe2a`, `e8e6d0c`.

- The R-09 resolution row still describes "indirect subprogram yield analysis,
  and guarded task resumption for unhandled Ada exceptions after suspension"
  and references `task_unhandled.adb`, `task_indirect_*` tests. Those pieces were
  removed by `c10310b` in favour of the TR7 guard-stack patch and task-root
  exception dispatch. The row should be updated (the tests referenced are also
  not present in `tests/cases/`).
- The R-10/R-11/R-13 rows cite `many_tasks.adb`, `many_select.adb`,
  `r11_r13_probes` (`formfeed_unread2`, `lines_only`, `nums_only`, `io_misc`),
  `numeric_bounds.adb`, and `huge_digits.adb` as regression evidence. None of
  these are in the repository (only `multi_entry_queue.adb` exists); they were
  temporary `/tmp` probes. `2bcbe2a` and `e8e6d0c` added no test files at all,
  despite changing ~1000 lines of runtime/checker code.
- `docs/known-issues.md:98-100` still says unusual indirect yields through
  unresolved entry-call targets are "conservatively approximated"; verify
  whether this caveat still applies after `c10310b` and update if stale.
- Positive: the current docs counts are consistent with the tree: 635 entries
  in `tests/acats/ada83.txt` (564 `c*`), 372 differential tests, and the
  known-issues/compiler/status/handoff counts agree. Keep the counts updated in
  one place when adding R2 regression tests.

Proposed fix:
- Commit real differential tests for the Text_IO/scheduler/exception fixes
  (including the R2 probes above), update the R-09 resolution row and known-issues
  caveat, and avoid citing temporary probe names as repository evidence.
- Add a short section to known-issues for the remaining semantic gaps found
  here (nested generic exception identity, static task scope collisions, entry
  actual/delay double evaluation, timed-select attempt cap, console generic
  template registry) until fixed.

## Lower-priority improvement notes

- `src/tr7-ada/checks-scope-walkers.sld:164-239` implements ambiguity and
  category checks with ad-hoc scope metadata and multiple `guard`/silent `#f`
  fallbacks. It handles direct nullary names/apply calls but misses selected
  functions, defaulted-parameter edge cases and some non-scalar categories; the
  logic should eventually move into the same expression resolver used at runtime
  rather than duplicating overload inference in the static checker.
- Profile-compatibility helpers are duplicated between `evaluator-tasking.sld`,
  `evaluator-calls.sld` and generic formal matching. Centralizing them would
  prevent the R2-01 divergence from recurring.
- `max-numeric-digit-length`/`max-numeric-exponent`/`max-numeric-token-length`
  are magic implementation limits in `text-io-model.sld`; document them in
  known-issues and consider making limits shared/clearly named constants in both
  decimal and based parsing paths.
- `c10310b`'s Makefile patch step is clean and self-contained, but
  `make clean`/documentation should mention `build/tr7-src` and the patch
  dependency so stale patched builds are not confused with `third_party/tr7`.
- `representations.sld` and `evaluator-attributes.sld` duplicate parent-chain
  traversal (one via `derived-type-parent`, one via `*derived-type-parents*`)
  with a 64-depth cycle guard. A shared `type-representation-inherited`
  helper would remove duplication and make subtype/derived timing semantics
  explicit.

## Suggested follow-up order

1. Fix R2-01, R2-02, R2-03, R2-06, R2-07, R2-11 and R2-12 with committed
   differential/negative tests; these are wrong-code/illegal-acceptance issues.
2. Fix R2-04/R2-05 and R2-10 to stabilize state, generic template lookup and
   task value identity; update R2-09 scheduler data structures and add
   performance/many-task stress tests.
3. Finish Text_IO R2-13/R2-14/R2-15 streaming/lazy paths and commit the
   Text_IO probes as regression cases.
4. Clean up R2-16/R2-17/R2-18 and lower-priority shared helpers; update
   `docs/known-issues.md`, `docs/status.md`, `docs/compiler.md`,
   `docs/notes/session-handoff.md` and `docs/design-log.md` in the same commits
   as the fixes.

## Verification notes

- Reviewed HEAD: `a2727b6`; working tree was clean before writing this note.
- Probes created under `/tmp/opencode/review2_probes/`:
  `rev_entry_overload2.adb`, `rev_task_scope.adb`, `rev_task_scope_bad.adb`,
  `rev_generic_nested_exc.adb`, `rev_generic_nested_exc2.adb`,
  `rev_select_eval_once.adb`, `rev_assign_exc.adb`, `rev_assign_std.adb`,
  `rev_qual_float.adb`, `rev_expanded_use.adb`, `rev_bool_stmt.adb`,
  `rev_index_enum.adb`, `rev_task_terminate.adb`, `rev_timed_delay_once.adb`,
  `rev_entry_term.adb`, `rev_overload_entry.adb`.
- GNAT was used only to confirm expected Ada semantics; no ACATS test was run
  through GNAT as an implementation. Targeted TR7 probes and the existing
  `c95095c` ACATS failure were run against the current working tree.
- No compiler/runtime sources were changed for this review; only this note is
  added. Full TR7/Guile test suites were not rerun as part of review-only work;
  the tree's documented baseline is 635 Ada 83 tests and 372 differential
  tests, with the known remaining `c*` failures still present.

## Resolution addendum (2026-12-24 afternoon)

All R2 findings were addressed in the following commits on `main`:

- `beb2aad` — restrict expanded subprogram names to direct declarations (R2-17).
- `34ed1db` — scope exception identities per generic instance and bound the
  generic template registry (R2-03, R2-04, R2-05).
- `ad1e028` + `612866f` — tighten assignment-target legality and validate the
  six-slot scope-frame layout (R2-11, R2-16).
- `549ed4b` — check qualified-expression types for floats, overloaded callees
  and subtypes, including runtime nominal compatibility (R2-12).
- `767c056` — key static task entry/discriminant maps by lexical scope (R2-02).
- `234903b`, `d29e6f5`, `39267b8`, `7ca620e` — versioned Text_IO line records
  and cache invalidation, indexed positioning/page operations, streaming output
  flushes, and fixes for page-break output and `Set_Line` ordering (R2-13,
  R2-14, R2-15).
- `e8a246e`, `97397cc`, `686a770`, `e8093b5`, `34e1e30` — nominal scalar
  profile matching (including OUT actuals in `8b45ddf`), single evaluation of
  entry-call select actuals/guards/delays, removal of the timed-select attempt
  cap, identity-hash/queue scheduler state with pending-call cleanup, and task
  conversion views over shared canonical state (R2-01, R2-06, R2-07, R2-08,
  R2-09, R2-10). Follow-up commits `b598238`, `3a73f23`, `8b45ddf`, `289b15a`
  and `29709e2` isolate task-handler re-raises, include OUT actual types in
  entry matching, keep environment entry calls blocked across target yields,
  and preserve Ada timed-entry-call queue/evaluation semantics when targets
  are suspended or the caller is a task/environment. `3e28799` keeps
  contextual qualified expressions (operators/private views) compatible while
  retaining nominal checks for typed scalar/derived mismatches.
- `c95095c` was added to the curated Ada 83 subset; documentation and counts
  were updated across `status.md`, `compiler.md`, `known-issues.md`,
  `session-handoff.md`, `design-log.md` and the earlier review's R-09 row
  (R2-18).

Verification on the integrated tree:

```text
make test JOBS=8 TIMEOUT=60              -> 398 passed, 0 failed, 0 skipped, 0 timed out
make guile-smoke JOBS=8 TIMEOUT=60       -> 398 passed, 0 failed, 0 timed out (398 total)
make acats-ada83 JOBS=4 TIMEOUT=120      -> 636 passed, 0 failed, 0 skipped, 0 timed out
make acats-ada83-guile JOBS=4 TIMEOUT=120 -> 636 passed, 0 failed, 0 skipped, 0 timed out
make acats-guile JOBS=4 TIMEOUT=120     -> 1113 passed, 0 failed, 0 skipped, 0 timed out
make acats JOBS=2 TIMEOUT=120           -> 1113 passed, 0 failed, 0 skipped, 0 timed out
```

New differential/error/package regressions include:
`expanded_name_direct_member.adb`, `expanded_use_visible_member.adb`,
`generic_nested_exception_identity.adb`, `qualification_subtype_compatible.adb`,
`qualification_float_mismatch.adb`, `assign_predefined_exception.adb`,
`assign_selected_literal.adb`, `assign_predefined_package.adb`,
`task_scope_collision/` package test, Text_IO page/large-input/flush/append
tests, `entry_overload_scalar_types.adb`, `entry_overload_out_scalar_types.adb`,
`select_entry_eval_once.adb`, `select_delay_eval_once.adb`,
`select_many_yields.adb`, `task_pending_termination.adb`,
`task_many_pending.adb`, `derived_task_conversion.adb`,
`task_handler_reraise.adb` and `text_io_page_length_breaks.adb`.
