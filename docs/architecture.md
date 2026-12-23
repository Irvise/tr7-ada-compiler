# Architecture

`tr7-ada` is an Ada 2022 compiler/interpreter written in pure R7RS Scheme and
hosted on TR7. GNAT is not part of the product; it is used only to check the
interpreter's behaviour in tests.

## Pipeline

```
Ada source (.adb/.ads)
      |
      v
   lexer  ->  parser  ->  AST  ->  semantic environment  ->  interpreter
                                                            |
                                                            v
                                                      program output
```

The pipeline lives in standard Scheme libraries under `src/tr7-ada/`:

- `util.sld` -- diagnostics and portable helpers
- `hooks.sld` -- uniform optional callback-hook objects and invocation helpers
  used to break dependency cycles between leaf libraries and the evaluator
- `cli.sld` -- shared driver command-line parsing, source loading and diagnostics
- `exact-numbers.sld` -- arbitrary-precision universal-real arithmetic
- `numeric-support.sld` -- shared numeric conversion helpers
- `lexer.sld` -- Ada tokens
- `parser-core.sld` -- parser cursor, token helpers, names and diagnostics
- `parser-expr.sld` -- expressions, aggregates and type specifications
- `parser-statements.sld` -- statements, exception handlers, accept/select
  statements, using hooks for declaration-block parsing
- `parser-declarations.sld` -- declarations facade preserving the public
  declaration entry points and statement-parser hook wiring, over:
  - `parser-declaration-core.sld` -- declaration orchestration, subprogram/
    object/pragma declarations and package units
  - `parser-declaration-types.sld` -- type/subtype declarations,
    representation clauses, aspects, discriminants and record fields
  - `parser-declaration-generics.sld` -- generic formal/actual declarations,
    parameter lists and generic object declarations
  - `parser-declaration-tasking.sld` -- task/protected units, entries and
    protected operation/entry bodies
- `parser-unit.sld` -- compilation-unit and source entry points (facade)
- `parser.sld` -- public parser facade
- `character-names.sld` -- Latin-1 character-name table shared by the
  runtime string packages and the static checker
- `state.sld` -- mutable per-run runtime state shared by interpreter modules;
  modules mutate it only through the exported `state-set-*!` procedures so
  imported state bindings remain R7RS-immutable
- `values.sld` -- core predicates, exception helpers, locations,
  procedure/builtin descriptors, overload sets and type-name accessors
- `types.sld` -- type and value descriptors, constructors/accessors, enum/
  array/access/record helpers and discrete-position utilities
- `representations.sld` -- type representation-clause storage, record/array
  layout calculation, size/alignment queries and representation inheritance
- `attributes.sld` -- pure discrete-domain iteration, numeric `'Value`
  parsing, range normalization and floating-attribute helpers
- `controlled.sld` -- controlled tree initialization/adjustment/finalization,
  finalization ordering and master-unwind cleanup, using an evaluator callback
  hook for primitive operation dispatch
- `unchecked.sld` -- `Ada.Unchecked_Conversion` scalar/enumeration/record/
  array bit-pattern conversion helpers, with a default-value callback hook
- `container-support.sld` -- shared container hooks, metadata accessors,
  registry lookup, tamper-tracking, broad operation profiles,
  callback/out-parameter and comparator helpers
- `package-runtime.sld` -- predefined-package runtime handlers and installers
  for Complex_IO, Calendar/Real_Time split operations, Synchronous_Task_Control,
  Environment_Variables iteration, wide Text_IO and extra modular packages,
  using evaluator callbacks to stay acyclic with the evaluator core
- `env.sld` -- frames, namespaces, lookup, visibility helpers, package frames/
  aliases/mirroring, `use` import logic and definition helpers
- `checks.sld` -- static-check facade preserving the checker API
- `checks-core.sld` -- shared checker helpers and mutable analysis tables
- `checks-scope-core.sld` -- scope data model, name/export collection,
  package visibility and import/use resolution helpers
- `checks-scope-walkers.sld` -- AST walkers for declarations, statements,
  expressions and generic formals
- `checks-scope.sld` -- lexical/package-use scope and export-resolution pass
  facade
- `checks-legality.sld` -- declaration, type, statement and control-flow
  legality checks (duplicates, constants, labels/`goto`, case/exception
  choices, visibility, assignment targets and return forms)
- `simple-packages.sld` -- facade preserving the lightweight predefined-package
  exports, composed from family libraries:
  - `packages-time.sld` -- `Ada.Calendar` family and `Ada.Real_Time`
  - `packages-system.sld` -- `Assertions`, `Command_Line`, `Directories`,
    `Environment_Variables`
  - `packages-tasking-meta.sld` -- `Synchronous_Task_Control`,
    `Dynamic_Priorities`, `Exceptions`, `Task_Identification`, `Tags`
- `numerics.sld` -- numerics facade preserving the public helper/installer
  exports, composed from family libraries:
  - `numerics-random.sld` -- random generators/states and
    `Ada.Numerics.Float_Random`/`Discrete_Random` installation
  - `numerics-elementary.sld` -- `Ada.Numerics` constants, elementary-function
    helpers and package installation
  - `numerics-complex.sld` -- complex/imaginary types and values, complex
    arithmetic/elementary helpers and package installation
- `text-io.sld` -- Text_IO facade preserving the public helper/installer exports
  - `text-io-model.sld` -- host-backed file model, buffers, line/character
    input and token/number parsing
  - `text-io-packages.sld` -- `Ada.Text_IO` and child package installers
  - `text-io-numeric.sld` -- numeric Text_IO formatting helpers and package
    installer
- `element-io.sld` -- `Direct_IO` and `Sequential_IO` generic package
  installers, in-memory per-run element file registry and typed file
  operations
- `utf-encoding.sld` -- UTF-8/UTF-16 encoding, decoding and
  `Ada.Strings.UTF_Encoding` package installation
- `strings.sld` -- string-library facade preserving the public helper/installer
  exports, composed from family libraries:
  - `strings-core.sld` -- shared bounds, character sets, mappings, trimming,
    scans and value/comparison helpers
  - `strings-characters.sld` -- facade over wide/editing/Latin-1 helpers:
    - `strings-wide.sld` -- wide/wide-wide string packages and classification
    - `strings-editing.sld` -- `Ada.Text_IO.Editing` picture helpers/installer
    - `strings-latin1.sld` -- Latin-1 helpers and `Characters.Handling`
  - `strings-unbounded.sld` -- `Ada.Strings.Unbounded` package installer
  - `strings-fixed.sld` -- `Ada.Strings` fixed/maps/bounded package installer
- `formatting.sld` -- formatting facade over:
  - `formatting-decimal.sld` -- `Decimal_Output` picture rendering/installer
  - `formatting-bounded.sld` -- bounded/unbounded string formatting and IO
    package installers
- `runtime-values.sld` -- type compatibility/coercion, copying, value
  equality/ordering, controlled/tagged-type coverage helpers
- `tasking.sld` -- task/protected-object metadata and AST-wait helpers
- `names.sld` -- dotted-name, generic instantiation AST/actual helpers and
  type-substitution helpers
- `containers.sld` -- `Ada.Containers` facade, cross-family index/iteration
  helpers and operation dispatch across family modules
- `container-sequences.sld` -- sequence facade and cross-family dispatch over:
  - `container-sequence-core.sld` -- generic sequence/vector operations,
    cursor helpers and sorting primitives
  - `container-lists.sld` -- doubly-linked list operations and installers
  - `container-vectors.sld` -- vector package installers
- `container-maps.sld` -- ordered, hashed and bounded map support
- `container-sets.sld` -- ordered, hashed and bounded set support
- `container-keys.sld` -- `Generic_Keys` child-package support
- `container-queues.sld` -- synchronized/priority queue interfaces and
  packages, including cooperative wait/wake handling
- `container-holders.sld` -- indefinite holder operations and assignment
  tampering checks
- `container-trees.sld` -- multiway-tree nodes, operations, equality,
  assignment preservation, package installation and tree dispatch
- `evaluator-types.sld` -- type/subtype resolution, constraints, access-type
  ownership and static-predicate helpers behind an explicit evaluator hook set
- `evaluator-attributes.sld` -- evaluator-facing Ada attribute evaluation
  (layout, representation, bounds, names and predicate loops) using hooks
- `evaluator-lvalues.sld` -- lvalue resolution and implicit-dereference helpers
  using evaluator hooks and the extracted attribute module
- `evaluator-defaults.sld` -- default-value construction and array/record
  aggregate evaluation/subtype inference using evaluator hooks
- `evaluator-operators.sld` -- operator evaluation, arithmetic/concat helpers
  and predefined/user-defined equality semantics
- `evaluator-calls.sld` -- subprogram binding/call mechanics, closures,
  argument copying and generic subprogram instantiation
- `evaluator-statements.sld` -- statement execution and control-flow mechanics
- `evaluator-expressions.sld` -- expression-evaluation facade preserving the
  public surface, composing focused expression family modules behind hooks:
  - `evaluator-expression-bounds.sld` -- array bound validation, index-subtype
    checks and array offset helpers
  - `evaluator-overloads.sld` -- overload candidate matching, scoring and
    operator-call resolution
  - `evaluator-expression-aggregates.sld` -- extension/delta aggregates and
    fixed-point binary helpers
  - `evaluator-membership.sld` -- case-choice matching and membership tests
  - `evaluator-expression-indexing.sld` -- positional arguments and array/string
    indexing evaluation
  - `evaluator-conversions.sld` -- value/type conversions and array conversion
    checks
  - `evaluator-tasking.sld` -- task scheduling, protected operations, entry
    calls, accept and select statement execution
  - `evaluator-expression-names.sld` -- name lookup, nullary calls, prefixed
    views, implicit dereference and selected-name evaluation
  - `evaluator-builtins.sld` -- builtin overload selection and predefined
    string/token/text-IO dispatch helpers
- `evaluator-declarations.sld` -- declaration-elaboration facade composing:
  - `evaluator-declaration-tasking.sld` -- protected/task declaration handlers
  - `evaluator-declaration-types.sld` -- type/subtype/representation-clause
    handlers
  - `evaluator-declaration-generics.sld` -- generic package/subprogram
    instantiation and package declaration handlers
- `interpreter.sld` -- execution facade and multi-unit orchestration, composing:
  - `interpreter-support.sld` -- protected-object/record/generic helper support
    and runtime tracing state
  - `interpreter-environment.sld` -- predefined global environment setup and
    numeric/complex package handlers
  - `interpreter-io.sld` -- numeric and text I/O builtin handlers
  (representation, attribute, controlled-runtime, container-support,
  package-runtime, checker and evaluator subsystems remain in their own
  libraries listed above)

`src/ada.scm` is the thin CLI dispatcher. The full and front-end-only drivers
share `cli.sld` for option parsing, source loading and error formatting while
keeping parser/checker startup independent of the interpreter. `tools/tr7-ada`
sets `TR7_LIB_PATH` and runs:

```sh
build/tr7i -1 src/ada.scm program.adb
```

Front-end-only modes (`--check`, `--ast`, `--tokens`) are dispatched to
`src/ada-syntax.scm`, which avoids compiling the interpreter library; full
run mode uses `src/ada-run.scm`.

TR7 only passes extra arguments to `(command-line)` in `-1` mode; see
`docs/notes/tr7-findings.md`.


Structural rules for adding modules, splitting package families and using
shared cores and hooks are documented in `docs/modularity.md`.

## Language-generation priorities

The compiler accepts a mixed contemporary Ada superset while bootstrapping, but
feature work is prioritized by Ada generation:

1. **Ada 83 baseline** -- complete core language and runtime semantics first:
   exact fixed-point semantics, tasking/rendezvous, generic formal
   objects/subprograms/packages, and fuller static visibility/legality
   checks (labels/`goto` and basic legality checks are implemented).
2. **Ada 95** -- tagged types, child units, protected objects, access-to-
   subprogram, controlled types, and the Ada 95 predefined library.
3. **Ada 2005** -- interfaces, interface inheritance/task interfaces, and
   related predefined-library additions.
4. **Ada 2012/2022** -- conditional/case/raise expressions, membership
   choices, aspects/default values, `for ... of`, quantified expressions,
   delta aggregates, target names and later library packages.

Later-generation constructs already implemented are kept working as part of
the tested superset, while the priorities above guide new feature work.

## Lexer

- Case-insensitive identifiers, normalised to lower case.
- Ada comments (`--` to end of line).
- Decimal and based integer literals, underscores, real literals/exponents.
- String literals with doubled-quote escapes, character literals, attribute
  ticks.
- Compound delimiters: `:=`, `=>`, `..`, `**`, `/=`, `<=`, `>=`, `<<`, `>>`.
- Every token carries line and column for diagnostics.

## Parser

The recursive-descent parser is split into shared cursor helpers, expression
and type-specification parsing, and declaration/statement/unit parsing. The
public `(tr7-ada parser)` library remains a thin facade. Parsing produces
tagged s-expression nodes:

- compilation units with context clauses, package specs/bodies, child units,
  separate bodies and library-level subprograms;
- object/constant, type/subtype, exception, generic, task and protected
  declarations, nested subprograms and package instantiations;
- statements: assignment, call, `if`/`elsif`/`else`, `case`, loop forms,
  `accept`/`select`, `raise`, `return`, `null`, `declare` blocks;
- expressions: literals, names, calls, indexing, field selection, attributes,
  case/if/raise expressions, unary/binary operators, aggregates and ranges.

## Semantic model

Environments are lists of mutable frames. For implementation convenience a
frame keeps separate tables for objects, types and subprograms, keyed by the
normalised identifier. (Ada itself forbids most same-name declarations in one
region; this separation is a simplification, not a claim about Ada's rules.)

- Type descriptors are tagged values: scalar, subtype, enumeration, array,
  record, access, tagged/interface, protected and task types.
- Objects are cells, so assignments, `in out` parameters and record
  components mutate in place.
- Subprograms are closures over their declaration frame; because frames are
  mutable, recursion and forward references within a declarative part work.
- Assignment and parameter passing perform range and type checks against the
  declared type.

## Execution

The interpreter walks the AST directly. Control flow is propagated with
explicit signals (`return`, `exit`) so loops and subprogram calls do not need
continuations.

Built-in packages are resolved by dotted name (`ada.text_io.put_line`) and are
available unqualified after `use Ada.Text_IO`, mirroring Ada visibility for
the package subset.

## Verification

`tools/run-tests.sh` compiles each test with GNAT, runs the native binary,
runs the Scheme interpreter, and diffs stdout and exit status. This makes GNAT
a differential oracle rather than a dependency of the compiler.

## Deliberate limitations

- No code generation to machine code; "compiled/run" is implemented as an
  interpreted internal AST, with semantic checking before execution.
- The Ada subset is documented in `docs/compiler.md`. Unsupported constructs
  produce a clear error rather than silently misbehaving.
- Generics, access types, tagged types, protected objects and cooperative
  tasking are implemented with the limitations listed in
  `docs/compiler.md`; real concurrency and some advanced contracts remain
  unimplemented.
- ACATS is vendored and a growing subset passes; the harness and Report
  support are in `tests/acats/` and `tools/run-acats.sh`.
