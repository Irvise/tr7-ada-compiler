# Design log

This file records decisions and their reasons so future work does not
re-litigate them without context.

## 2026-12-13 -- direction

The project is an **Ada 2022 compiler/interpreter implemented in R7RS
Scheme**, running on TR7. It consumes Ada source and executes it. An earlier
scaffold explored the opposite direction (a Scheme-to-Ada compiler); that
code was removed because the user clarified the requirement.

GNAT is only an oracle/checker in the test suite. No generated Ada is part of
the product.

## Implementation strategy

- A direct AST interpreter was chosen for the bootstrap instead of native code
  generation. This keeps the whole product in Scheme and makes it possible to
  validate language semantics quickly against GNAT.
- The front end is still a real compiler front end: tokens carry source
  positions, the parser builds an AST, and semantic environments model Ada's
  three namespaces (objects, types, subprograms), scopes, subtypes, and
  assignable locations.
- Standard Scheme libraries (`.sld`) separate concerns:
  `(tr7-ada util)`, `(tr7-ada lexer)`, `(tr7-ada parser)`,
  `(tr7-ada interpreter)`. TR7 loads them from `src/` via `TR7_LIB_PATH`.

## Representation choices

- **Locations, not just cells.** Every object, record component, array element
  and string element is a location with a getter and setter. This makes
  assignment, `out`/`in out` aliasing and component updates share one path.
- **Values:** exact Scheme integers and inexact reals; tagged vectors for
  enumerations, arrays and records. Ada's default `Integer` is modelled as
  32-bit to match GNAT.
- **Closures for subprograms.** A subprogram captures its declaration frame.
  Because frames are mutable, recursion and forward declarations work.
- **Nominal types.** Arrays and records compare by declared type name, while
  scalar subtyping carries inherited bounds and range checks.

## Packages

Package specs and bodies are elaborated into a dedicated frame. Their members
are also mirrored into the global environment under qualified names
(`pkg.item`), which lets other units and the main program use qualified names.
`use Pkg;` copies the package frame's bindings into the current scope frame.
Mirroring/importing walks entries oldest-first so that newer declarations
win. A body that completes a forward declaration mutates the existing closure
object, so every scope that imported the forward declaration sees the body.

## Known trade-offs

- Execution-time elaboration means some errors that GNAT diagnoses statically
  (for example an undeclared name in an unexecuted branch) are only reported
  when execution reaches them. The roadmap includes a static checking pass.
- No garbage collector; the host TR7 manages Scheme memory.
- Early bootstrap; tasking, generics, access types and exceptions were added later.
- Source positions are attached to tokens but not yet carried on every AST
  node, so many interpreter errors lack a line/column.

## 2026-12-15 -- architecture review and module extraction plan

A read-only review found that `interpreter.sld` is 12.5k of ~26.9k Scheme
lines. Extracted libraries otherwise depend downward cleanly; only
`ada-run.scm` imports the interpreter facade. The immediate low-risk cleanup
removed verified dead helpers and centralized missing per-run state resets.

Recommended staged extraction:

1. Move remaining per-run globals and `reset-runtime-state!` into `state.sld`;
   move numeric helpers into `exact-numbers.sld`/`util.sld` and pure AST
   helpers into `names.sld` or a package-graph library.
2. Extract side-effect-free attribute/discrete helpers into a new attributes
   library, leaving evaluator-dependent code in `interpreter.sld`.
3. Introduce a small evaluator API/callback layer before extracting cyclic
   evaluator sections: attributes, operators/equality, tasking/protected,
   declarations, then statements. Keep `interpreter.sld` as the public facade.

The guiding constraint is to peel acyclic leaves first and avoid a risky
"big bang" split of mutually recursive evaluator sections.

## 2026-12-16 -- second structure review

Follow-up cleanup shared CLI/source/diagnostic helpers in `(tr7-ada cli)`,
centralized structural checking in `checks.sld`, removed dead checker/parser
code, and factored shell harness job control into `tools/common.sh`. Further
cleanup should continue peeling low-risk leaf helpers out of `interpreter.sld`
and consolidating duplicated container registries/tamper/vector-splicing
helpers while preserving the 294 differential and 1083 ACATS baseline.


## 2026-12-16 -- third structure review and extraction pass

Completed a staged structural refactor without changing the public entry
points:

- Extracted representation-clause storage, record/array layout, component
  layout, size and alignment helpers into `(tr7-ada representations)`.
- Extracted pure discrete-domain, numeric `'Value` parsing, range and floating
  attribute helpers into `(tr7-ada attributes)`.
- Extracted controlled-type tree operations, finalization ordering, master
  unwinding and finalization hooks into `(tr7-ada controlled)`, using a
  callback hook to avoid an import cycle with primitive operation dispatch.
- Extracted shared container evaluator callbacks, metadata/registry accessors,
  capacity helpers and initial tamper helpers into `(tr7-ada container-support)`.
- Kept `(tr7-ada interpreter)` as the public facade and evaluator core; the
  remaining large subsystems are expression/operator dispatch, predefined
  package instantiation dispatch, declarations and statements.

Verification after the extraction: 312 differential tests, 13 focused ACATS
checks, and a full rerun of the 1106-entry curated ACATS passing list all pass
with zero failures or skips.


## 2026-12-16 -- fourth structure review and leanup pass

Completed a second low-risk extraction/cleanup pass:

- Extracted `Ada.Unchecked_Conversion` and representation bit-pattern helpers
  into `(tr7-ada unchecked)`, using a small default-value callback hook to keep
  the library acyclic.
- Factored duplicated generic formal-package actual resolution/validation into
  one interpreter helper shared by package and subprogram instantiations.
- Removed the unused `map-info?` helper from `(tr7-ada containers)` and cleaned
  up dead conditionals in task deferral logic.
- Remaining large modules are the evaluator/package core in `interpreter.sld`
  and the container implementations in `containers.sld`; further splitting
  those requires evaluator callback APIs or a staged container-family split.


## 2026-12-16 -- generic formal-package actuals, child templates, and library instantiations

- Preserved top-level package instantiations and renames as proper
  compilation units instead of mis-parsing them as package bodies.
- Elaborated generic template bodies before instantiations, resolved child
  generic template names through parent instance origins, and exposed generic
  formal types as instance declarations.
- Applied generic-formal-part use clauses at package instantiation, resolved
  formal-package template aliases, and propagated package origins through
  formal bindings and package renames.
- Added a GNAT-differential multi-unit test for formal-package actual parts,
  use clauses in generic formal parts, and library-level instantiations.
- ACATS `cc70b02`, `cc70c01`, `cc70001`, and `cc70002` now pass.


## 2026-12-16 -- fifth cleanup pass

- Centralized dotted package-name helpers (`package-parent-name`,
  `package-first-name`, `replace-dotted-first-component`) in `util.sld`,
  removing duplicated copies from the checker, environment and evaluator.
- Simplified package-origin lookup to a single-argument iterative helper and
  removed duplicated top-level unit-context and package-export lookup logic
  from the checker.
- Removed a redundant package-export lookup in top-level instantiation export
  propagation.
- Re-verified the full differential suite at 314 passing tests and the full
  1,113-test curated ACATS list with zero failures or skips.


## 2026-12-16 -- sixth cleanup pass

- Split the multiway-tree subsystem out of `containers.sld` into
  `(tr7-ada container-trees)`, moving tree-specific assignment preservation
  and dispatch there. Shared callbacks, broad operation profiles,
  out-parameter writes and comparator sorting helpers now live in
  `(tr7-ada container-support)`.
- Split synchronized/priority queues and indefinite holders into
  `(tr7-ada container-queues)` and `(tr7-ada container-holders)`, keeping
  `containers.sld` as the signed-container family facade and dispatcher.
- Extracted predefined-package handlers/installers (Complex_IO, calendar and
  real-time split operations, STC, environment iteration, wide Text_IO and
  extra modular packages) plus shared argument/out helpers into
  `(tr7-ada package-runtime)` with an explicit evaluator callback hook.
- Moved `frame-lookup-type` into the environment library.
- `containers.sld` dropped from about 5.4k lines to about 3.8k; the
  interpreter dropped by about 800 lines. Verification passed the full
  differential suite (314 tests) and the full 1,113-test curated ACATS list
  with zero failures or skips.


## 2026-12-17 -- modular package splitting and uniform hooks

- Finished splitting `containers.sld`: it is now a small facade plus cross-family
  index/iteration helpers and dispatch over `container-sequences`,
  `container-maps`, `container-sets`, `container-keys`, `container-trees`,
  `container-queues` and `container-holders`. Shared sequence infrastructure
  moved into `container-support`.
- Split `simple-packages.sld` into a re-exporting facade over
  `packages-time`, `packages-system` and `packages-tasking-meta`.
- Added `(tr7-ada hooks)` with uniform hook objects, setters and invocation
  helpers, and converted controlled, unchecked, runtime-values,
  container-support and package-runtime callbacks to it. Removed dead
  container queue yield/wake callback plumbing.
- Documented the rules for module boundaries, shared cores, family splitting
  and hook contracts in `docs/modularity.md`.
- Verification: full differential suite 314 passed, full curated ACATS 1,113
  passed, zero failures or skips.


## 2026-12-17 -- checker package split

- Split `checks.sld` into a small static-check facade over:
  - `checks-core.sld` -- shared error/declaration helpers and mutable
    analysis-table accessors
  - `checks-scope.sld` -- lexical/package-use scope and export-resolution pass
  - `checks-legality.sld` -- declaration/type/statement legality checks
- Removed direct cross-module mutation of raw analysis globals by exposing
  explicit accessors/setters in the checker core.
- Verified with the full differential suite (314 tests) and the full curated
  ACATS suite (1,113 tests).


## 2026-12-17 -- string package split

- Split `strings.sld` into a facade over:
  - `strings-core.sld` -- shared string utilities, character sets, mappings,
    trimming/scanning and comparison helpers
  - `strings-characters.sld` -- wide string/wide-wide/Latin-1/character
    handling and editing helpers/installers
  - `strings-unbounded.sld` -- unbounded-string package installation
  - `strings-fixed.sld` -- fixed/maps/bounded strings package installation
- Preserved the complete exported surface through `strings.sld`.


## 2026-12-17 -- evaluator core split, first stage

- Extracted three major evaluator components from `interpreter.sld` using the
  standard `(tr7-ada hooks)` contract:
  - `evaluator-types.sld` -- type/subtype resolution, constraints, access
    ownership and static predicates
  - `evaluator-attributes.sld` -- evaluator-facing attribute evaluation
  - `evaluator-lvalues.sld` -- lvalue resolution and implicit dereference
- Added explicit boundary hook installation in the interpreter for each
  extracted component, keeping dependency direction acyclic.
- `interpreter.sld` dropped from about 14.1k to about 12.1k lines.
- Verified with the full differential suite (314 tests), Guile smoke test,
  focused ACATS checks, and the full curated ACATS suite (1,113 tests) with
  zero failures or skips.


## 2026-12-18 -- evaluator core split, second stage

- Continued extracting evaluator components behind the standard hook contract:
  - `evaluator-defaults.sld` -- defaulting and aggregate construction
  - `evaluator-operators.sld` -- operators and equality semantics
  - `evaluator-calls.sld` -- subprogram binding/calls and generic subprogram
    instantiation (including the mapping-function state hook)
  - `evaluator-statements.sld` -- statements and control-flow mechanics
- `interpreter.sld` dropped from about 12.1k to about 7.9k lines.
- Re-verified the full differential suite (314 tests), Guile smoke test,
  focused ACATS checks, and the full curated ACATS suite (1,113 tests) with
  zero failures or skips.


## 2026-12-18 -- evaluator core split, third stage

- Extracted the two largest remaining evaluator sections:
  - `evaluator-expressions.sld` -- expression evaluation, overload dispatch,
    builtin-call handling, conversions and expression type inference
  - `evaluator-declarations.sld` -- declaration elaboration, representation
    clauses, protected/task helpers and generic instantiation
- Restored top-level hook installation side effects that belonged to extracted
  sections (unchecked default-value hook, controlled-operation hook, and
  mapping-function dispatch hook) inside their owning modules.
- `interpreter.sld` dropped from about 7.9k to about 1.35k lines, leaving a
  small orchestration core (helpers, global-environment setup, numeric/text
  handlers and multi-unit execution).
- Re-verified the full differential suite (314 tests), Guile smoke test and
  the full curated ACATS suite (1,113 tests) with zero failures or skips.


## 2026-12-18 -- split remaining large parser/checker/data/interpreter units

- Split `evaluator-expressions.sld` (about 4.1k lines) into a facade plus
  focused modules: expression bounds, overloads, aggregates, membership,
  indexing, conversions, tasking, names and builtins. Upward references to
  the facade core use the standard hook contract installed by the facade;
  `set-controlled-hooks!` now lives in the owning tasking module.
- Split `evaluator-declarations.sld` (about 2.5k lines) into a facade plus
  tasking, type/representation and generic/package declaration family modules.
  Public declaration hook and origin/template APIs are preserved by forwarding
  through the facade.
- Split `container-sequences.sld` into a shared sequence core, list and vector
  family modules behind the existing facade and dispatch.
- Split `parser-unit.sld` into declaration and statement parsers with a small
  compilation-unit facade; statement parsing requires declaration-block parsing
  through an explicit hook installed by the declaration module.
- Split `checks-scope.sld` into scope model/export collection helpers, AST
  walkers and the resolution-pass facade.
- Split `text-io.sld` into file model, package installers and numeric IO
  modules; `formatting.sld` into decimal-output and bounded-string modules;
  `strings-characters.sld` into editing, wide and Latin-1 modules. Existing
  public facades re-export the complete prior surfaces.
- Split `interpreter.sld` into support helpers, global-environment setup and
  I/O handlers, leaving program orchestration and subsystem hook wiring in the
  facade.
- Verification: full differential suite 314 passed, zero failures or skips;
  curated ACATS suite 1,113 passed, zero failures or skips; Guile front-end
  smoke check (`--check examples/hello.adb`) passed.


## 2026-12-19/22 -- numerics and parser declaration family splits

- Split `numerics.sld` into a facade over `numerics-random.sld`,
  `numerics-elementary.sld` and `numerics-complex.sld`. The facade re-exports
  the complete prior helper/installer surface, so predefined Numerics package
  installation and evaluator callers are unchanged.
- Split `parser-declarations.sld` into a facade over
  `parser-declaration-core.sld`, `parser-declaration-types.sld`,
  `parser-declaration-generics.sld` and `parser-declaration-tasking.sld`.
  The facade keeps the public declaration entry points and installs the
  statement-parser hooks, so `parser-unit.sld` and the statement parser see no
  interface change.
- Facades preserve the public surface and hook wiring; family modules depend
  inward and do not import the facade.
- Verification (2026-12-22): 332 differential tests passed; 1,113 curated
  ACATS tests passed on both TR7 and Guile; Guile smoke corpus 332 passed,
  0 failed, 0 hung.

## 2026-12-23 -- Ada 83 legacy ACATS subset complete

- Legacy Ada 83 ACATS `a*` subset: all 71 tests pass.
- Completed in this round: choice `!` separators, variant aggregate matching,
  exception/operator/package renames, block-label expanded names,
  `Standard.ASCII`, System/Text_IO predefined names, separate task bodies,
  `Direct_IO`/`Sequential_IO`, and expanded record names in type marks,
  lvalues and expressions.
- The harness slot allocator now waits for any finished worker rather than the
  oldest pid, removing head-of-line blocking on slow tests.

## 2026-12-23 -- Ada 83 ACATS extended subset complete

- Fixed all 29 remaining Ada 83-applicable ACATS failures from the initial
  `-gnat83` triage and added them to `tests/acats/ada83.txt` (130 entries:
  71 legacy `a*` plus 59 `c*` tests).
- Covered derived task/record operations, generic formal scoping and
  defaults, task activation/elaboration ordering, deferred private/access
  constraints, enumeration homograph attributes, discrete array slices and
  discriminant-dependent record component constraints.
- Verified 351 differential tests on TR7 and Guile, 1,113 curated ACATS tests
  on both hosts, and all 130 Ada 83 subset tests on both hosts.

## 2026-12-23 -- wider Ada 83 ACATS c* triage and fix batch

- Ran a `gcc -gnat83` applicability triage over all 810 unlisted ACATS `c*`
  tests: 583 Ada 83-applicable, 6 not Ada 83, 221 other/incomplete.
- Fixed 81 additional Ada 83-applicable tests and expanded the verified
  `tests/acats/ada83.txt` subset from 130 to 317 tests on both TR7 and Guile.
- Key fixes: package body `use` clauses no longer leak into package specs;
  main-program expanded names resolve against the program frame; static
  checker supports Ada 83 Text_IO/Direct_IO/Sequential_IO identifiers;
  Text_IO input position/Get/End_Of_Line/Flush/Unbounded support; constrained
  String element types for Direct_IO/Sequential_IO.
- Verification: 351 differential and 351 Guile smoke tests, 1,113 curated
  ACATS tests on both hosts, and 317 Ada 83 subset tests on both hosts pass.

## 2026-12-23 -- Ada 83 Text_IO default-file and Calendar follow-up

- Expanded the verified Ada 83 ACATS subset to 357 entries (71 legacy `a*`
  plus 286 `c*` tests), adding the 40 newly passing tests from the wider
  triage run.
- Fixed Text_IO default-file overloads, optional temporary `Create` mode,
  closed-file status checks, `Skip_Page`, line/page length range checks,
  current-output restoration on close, and added the legacy `Calendar`
  package alias.
- Verified 351 differential + 351 Guile smoke, 1,113 curated ACATS on both
  hosts, and 357 Ada 83 subset tests on both hosts.

## 2026-12-23 -- Ada 83 numeric and enumeration Text_IO batch

- Expanded the verified Ada 83 ACATS subset from 357 to 397 entries on both
  TR7 and Guile.
- Numeric child IO overloads (`Integer_IO`, `Float_IO`, `Fixed_IO`,
  `Modular_IO`, `Enumeration_IO`) are selected by argument type/category
  rather than being shadowed by `Text_IO` procedures.
- Added missing `Field` predefined subtype, numeric `Get`/`Put` width/base/
  fore/aft/exp validation and range checks, status checks for closed files,
  exact-rational float formatting via `asan-flonum`, and enumeration
  `Get`/`Put` token/lexical handling and subtype checks.
- Verified 351 differential + 351 Guile smoke, 1,113 curated ACATS on both
  hosts, and 397 Ada 83 subset tests on both hosts.

## 2026-12-23 -- Ada 83 select guards and conditional/timed entry calls

- Expanded the verified Ada 83 ACATS subset from 397 to 433 entries on both
  TR7 and Guile.
- Parser/checker support for guarded selective-wait alternatives
  (`when condition => ...`) and conditional/timed entry calls
  (`select Entry_Call; else/delay ... end select`).
- Tasking runtime now evaluates select guards once per select, waits on open
  accept/terminate alternatives instead of taking delay branches immediately,
  handles pending-call matching for nested accepts, delays select timeouts
  until runnable tasks drain, checks entry-family bounds for select entry
  calls, evaluates delay expressions, and supports timed calls that let a
  delayed target reach its accept.
- Verified 351 differential + 351 Guile smoke tests and 433 Ada 83 subset
  tests on both TR7 and Guile.

## 2026-12-23 -- Generic formal subprogram defaults

- Generic package/subprogram instantiation now honors missing actuals that
  have formal subprogram defaults (`IS <>` or `IS Name`), including operator
  symbol defaults.
- Added `cc1310a`, `cc3602a`, and `cc3607b` to the verified Ada 83 ACATS
  subset (436 entries on both TR7 and Guile).

## 2026-12-23 -- Numeric Text_IO lexical and width handling

- Reworked numeric Text_IO input scanning: Width now limits characters and
  counts leading blanks/tabs, page/line terminators are handled correctly,
  fixed-width fields stop at terminators, and invalid input leaves the
  offending character unread for continued reading.
- Added a strict Ada numeric literal parser with underscores, based literals
  using `#` or `:`, based fractions/exponents, decimal fractions/exponents,
  and validation of integer results; integer Get now treats values outside
  the instantiated type range as Data_Error and item-subtype overflows as
  Constraint_Error.
- Enumeration_IO Put is left-justified (padded on the right) for files and
  strings, and assignments to predefined library objects such as
  Default_Width are accepted by the static checker.
- Expanded the verified Ada 83 subset from 436 to 448 tests on TR7 and Guile.

## 2026-12-23 -- Text_IO mode and status validation

- Added open/status and input/output mode checks across Text_IO operations:
  Set_Input/Set_Output/Set_Error, New_Line, Skip_Line, End_Of_Line/Page/File,
  line/page length getters/setters, New_Page/Skip_Page, Line/Col/Page and
  Reset restrictions on current default files.
- Implemented Set_Line repositioning for input files, skipping page
  terminators and treating a page terminator plus its model newline as one
  page break; End_Of_Page now recognizes file termination.
- Implemented implicit file-terminator handling in Skip_Line, page terminators
  in input positioning and Set_Line, and file/page termination checks for
  End_Of_File/End_Of_Page.
- Implemented Set_Col input/output semantics: Layout_Error validation against
  line lengths, backward column movement starting a new line on output, and
  input repositioning that skips line/page terminators and raises End_Error
  at file termination; Set_Line validates page length with Layout_Error.
- Implemented Text_IO Get status/mode validation and atomic string reads
  preserving slice bounds; reworked Get_Line to read from the live input
  position with correct Last/remainder handling, null-item behavior, and
  end-of-file/file-terminator semantics; added Get/Put/Put_Line open checks.
- Fixed Text_IO shared-external-file behavior by flushing matching open output
  files before an In_File open, and corrected End_Of_Page/Skip_Page page and
  file terminator handling for input files.
- Re-enabled eager accept-family index validation in selective waits
  (including Boolean false indices), and moved block-exit task draining inside
  the block handler so task exception handlers remain effective after yields
  and at block exit. Added a differential regression test for task exceptions
  at block exit.
- Implemented automatic page breaks for Page_Length on Text_IO output,
  added the Text_IO Number_Base subtype, corrected Direct_IO default Create
  mode to Inout_File, and made Sequential/Direct_IO Write a typed procedure
  so aggregate actuals inherit Element_Type.
- Type definitions and subtypes now evaluate DIGITS expressions with expected
  predefined integer type and DELTA/real range bounds with expected float
  type, fixing overloaded operator resolution in floating/fixed point type
  declarations and subtype indications.
- Subtype range bounds use the explicit base subtype as expected type so
  overloaded expressions resolve to the subtype's typemark; included c87b04b.
- Allow character and enumeration literals to be renamed as functions
  (`c85019a`).
- Avoided side-effecting nullary function evaluation while probing lvalue
  locations for renamed access designators (`c85005f`).
- Fixed generic-package self-name visibility and formal-procedure
  overloads inside generic bodies (`c94008d`).
- Used expected prefix types for attribute operands/results, restored
  user-defined operator renames in overload dispatch, and typed enum
  equality literals (`c87b07a`-`c87b07e`, `c87b32a`, `c87b14d`, `c87b44a`).
- Preserved predefined universal operator resolution and used subtype base
  types for qualified-expression operands (`c87b09c`, `c87b38a`).
- Restricted unary universal-expression operator resolution to predefined
  arithmetic and explicit renames (`c87b40a`).
- Fixed Fixed_IO zero-fraction formatting and explicit Fore/Aft precision
  layout checks (`ce3810b`).
- Supported entry-family member renames with formal-constraint substitution
  and Boolean-false family indices (`c85018a`, `c85018b`).
- Stopped draining unrelated delayed selects at block exit so task masters
  retain dependent tasks (`c94006a`).
- Typed membership expressions as predefined Boolean for overload resolution
  (`c87b34a`); added verified passing `c85006a`-`c85006e`, `c87b35c`.
- Resolved bare package aliases and nested package renames inside generic
  and nongeneric package specs (`c85011a`).
- Used renamed subprogram formal types/defaults correctly so constraints come
  from the renamed entity (`c85013a`).
- Bound operator renames without a user homograph to the predefined
  standard operator, avoiding recursive user-operator dispatch (`c85017a`).
- Deferred nested task activation in timed/conditional entry-call scopes and
  drove remaining tasks for blocking environment entry calls (`c97203c`, `c97303c`).
- Evaluated untyped universal numeric initializers with predefined operators
  (`c87b03a`) and added verified `c85005a`-`c85005e`.
- Typed integer range-definition bounds as integral so overloaded bounds
  select predefined operators (`c87b05a`).
- Preferred matching overloaded functions over incompatible enumeration-
  literal homographs in expected-type contexts (`c87b31a`).
- Mirrored block-label qualified declarations after each declaration so they
  are visible during block declarative elaboration (`c83022a`).
- Added task-master waiting, recursive abort, task-exception isolation, and
  STC wait marking so dependent tasks finish before block/function/task exit (`c94001a`).
- Distinguished overload homographs by formal parameter names so named
  associations select the correct use-visible subprogram (`c84005a`).
- Resolved `STANDARD.*` qualified predefined names, honoring local `STANDARD`
  packages, and added verified `c86006i`, `c83024a`, `c83027a`, and `c86003a`.
- Queued busy-task and timed entry calls, delivered tasking errors to pending
  callers and task exception handlers, expired timed calls on typed delays,
  deferred completion during rendezvous abort, and implemented open terminate
  alternatives with master/descendant completion rules (`c97301b`, `c9a011b`,
  `c94008c`, `c9a007a`).
- Resolved overloaded conditions, short-circuit forms, and Boolean operators
  against the common Boolean result type (`c87b33a`, `c87b42a`).
- Resolved user-defined unary `NOT` overloads and operator-named generic
  actuals (`c67002a`, `c67002b`, `c67002c`, `c67002d`, `c67002e`).
- Resolved generic formal subprogram qualification/visibility and scalar
  equality redefinition rules (`c67005b`, `c67005d`).
- Raised `TASKING_ERROR` when an entry call cannot be accepted because the
  target completes or is aborted (`c95040a`, `c95040b`).
- Resolved a task type identifier within its own task body to the executing
  task value for membership tests and task attributes (`c91004b`).
- Used predefined equality for generic formal types instead of capturing outer
  user-defined equality operators (`c74409b`).
- Applied package specification use clauses inside nested package bodies during
  scope checking, and added newly passing `c84008a` and `c91004c`.
- Disambiguated nested package-spec exports by qualified scope path so nested
  package bodies resolve their own declarations (`c83051a`).
- Preserved generic subprogram template identities across homographic outer
  subprograms and bound instantiated self-names in generic bodies (`c83030a`); also added newly passing `c9a011a`.
- Parsed expression-based generic subprogram defaults, including operator
  symbols and character literals (`cc1307a`, `cc1307b`).
- Supported attribute-function defaults for generic formal subprograms and
  allowed overloaded subprogram declarations in declaration legality checks
  (`cc1302a`).
- Expanded the verified Ada 83 subset from 448 to 563 tests on TR7 and Guile.
- Restored TR7 continuation guard stacks with a tracked host patch and simplified task guards (`c10310b`).
- Allowed component modification through IN access accept parameters (`540139b`), fixed generic package body visibility/formal subprogram parameter-name binding (`3cdac70`), bound task entry actuals in the caller context with per-task body environments (`9f371e9`), evaluated open select delay expressions on entry (`838213e`), and awaited tasks in labeled blocks (`5fe6ef8`).
- Expanded the verified Ada 83 subset from 563 to 605 tests on TR7 and Guile, adding 364 differential tests.
- Preserved exception declaration identity across recursive activations and generic instantiations, fixed expanded names in nested subprogram exception scopes, and made `STANDARD.*` bypass local homographs (`14a8b67`); expanded the verified Ada 83 subset to 609 tests and differential suite to 367.
- Resolved array index expressions with their declared index type context, including lvalue targets (`b495e04`, `74cbef7`), and inherited representation attributes across derived types/subtypes (`b815925`); expanded the verified Ada 83 subset to 621 tests and differential suite to 369.
- Applied fixed-point `Small` representation overrides during quantization, including inherited representation clauses (`429c65a`); expanded the verified Ada 83 subset to 624 tests and differential suite to 370.
- Added newly verified `c64005c` and `c93008a`, bringing the curated Ada 83 subset to 626 tests.
- Propagated exceptions raised in accept bodies to both the calling and called tasks, including pending entry calls (`8f9060d`); expanded the verified Ada 83 subset to 630 tests and differential suite to 371.
- Blocked environment entry calls through pending rendezvous and drove delayed/selecting tasks until completion, fixing task suspension before calls and non-master task exceptions (`ef84ba3`); expanded the verified Ada 83 subset to 634 tests and differential suite to 372.
- Hardened environment entry-call rendezvous driving, preserved abort of callers during rendezvous, and matched overloaded entry profiles/family indices; removed timing-sensitive `c95035a` from the Guile-verified subset (curated subset: 633).
- Added aggregate-with-scalar concatenation context inference and lexical scoping of generic package templates, fixing `cc3224a` and `cc3225a`; expanded the verified Ada 83 subset to 635 tests and differential suite to 374.
- Addressed the follow-up review findings: nominal scalar/profile matching for overloaded entries (`c95095c`), scoped exception identities and template ownership for generic instances, lexical-scope task maps, stricter assignment/qualified-expression checks, direct-declaration expanded names, identity-hash/queue tasking scheduler with pending-call cleanup, task handler re-raise isolation, single-evaluation timed select actuals/delays in Ada order, converted task type views, Text_IO line-cache/versioning and streaming output. Expanded the verified Ada 83 subset to 636 tests and differential suite to 398.
- Completed an additional Ada 83 support pass: multi-target pragma elaborate parsing, library subprogram context frames and elaboration ordering/recompilation, nested separate-subunit static metadata, FIFO task entry queue discipline, task activation failure conversion with composite/package/return-object task activation, exact rational `Ada.Calendar.Time` arithmetic and simulated clock progression on delays, typed Unchecked_Conversion instances, and lexical enclosing-task entry resolution. Expanded the verified Ada 83 subset to 660 tests (589 `c*`) and differential suite to 400.
