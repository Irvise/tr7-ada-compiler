# Known issues and unsupported behaviour

This is the list of known gaps and deliberate approximations. The
authoritative feature matrix is `docs/compiler.md`.

## Correctness / diagnostics

- `--check` performs parsing, structural validation, and basic legality
  checks (duplicate declarations/parameters/enum literals/record components,
  constant assignment, undeclared bare-name assignment targets, undeclared
  `use` packages, undeclared bare type references, `others` placement,
  labels/goto resolution, loop `exit` validity, procedure/function `return`
  forms and missing returns in functions, `in` parameter/formal-object
  immutability, duplicate/overlapping case choices or duplicate exception
  choices, case-selector discreteness for predefined and user float/fixed
  types, private-type initialization, undeclared/out-of-scope bare value
  names and type references, simple package-qualified value/type member
  references with local lexical and package-use scopes, `use type` naming of
  known predefined/user types versus objects/packages, and obvious
  literal-category declaration/assignment type mismatches with integer and
  real kept distinct, Boolean/short-circuit operand category checks, simple
  qualified-expression nominal type checks (including derived/float types
  and subtypes), assignment to predefined exceptions/selected literals,
  and duplicate generic formal subprogram profiles), but not full
  overload/ambiguity/type resolution or
  flow analysis.
  Predefined library identifiers remain globally visible, inherited primitive
  visibility is approximated by importing derived parent package exports, and
  generic actuals retain relaxed name checking.
- Arithmetic overflow is not checked on intermediate results. Bounds are
  checked when a value is assigned/returned through a bounded type.
- Integer literals/arithmetic are limited to TR7's 62-bit fixnum range;
  larger Ada integer literals are outside the supported subset. Integer
  `'Value` accepts Ada decimal/based literals, underscores and exponents and
  rejects malformed literals with `Constraint_Error`. Universal-real
  literals and expressions use a separate exact arbitrary-precision rational
  implementation, including based real literals; conversion to predefined
  floating types uses TR7 double precision, and nonstatic universal-real
  expressions remain exact rather than being explicitly rounded to
  `System.Max_Digits`.
- `Character` covers all 256 positions with Ada's non-graphic names and
  `'Value` round-tripping; graphic values above 127 are still emitted as TR7
  UTF-8 characters while GNAT emits Latin-1 bytes for `Character'Image`.
- Host character representation differs between hosts: Guile's
  `integer->char` rejects surrogate code points, so values such as
  `Wide_Character'Val (55296)` cannot be represented under Guile (TR7 accepts
  them); wide-character scans skip positions the host cannot represent.
- Source files are read as bytes and mapped to Latin-1 characters rather than
  decoded as UTF-8, so UTF-8 source text is not interpreted as UTF-8. This
  keeps non-UTF-8 ACATS sources readable, but non-ASCII literals and comments
  are not decoded.
- `'Address`, `'Size`, `'Alignment`, `'Position`, `'First_Bit` and
  `'Last_Bit` are approximations, not a complete target layout. Unknown or
  otherwise unsupported `'Address` prefixes currently yield address 0 for
  legacy compatibility rather than a diagnostic. Representation
  attribute clauses and `pragma Pack` are parsed and influence Size/Alignment/
  Storage_Size/Component_Size and packed array component layout. Explicit and
  default record field layouts now drive component Position/First_Bit/Last_Bit,
  record Size, and record/array Unchecked_Conversion bit-pattern packing and
  unpacking; floating/access bit encodings and some target-layout edge cases
  remain approximate. Default floating
  type bounds and `Duration`'s range use bounded surrogate values rather than
  a specific target floating/fixed representation.
- Fixed-point conversion/assignment, typed arithmetic in
  assignment/initialisation/parameter/return contexts, and comparisons
  between matching fixed expressions quantize to `Small` (inherited from the
  base type for subtype delta constraints) and enforce `Delta`/decimal
  `Digits` bounds. Context-free fixed expressions use their floating
  universal-real value, and complete static resolution of mixed
  fixed/universal-real contexts remains approximate.

## Ada 83

- The legacy ACATS `a*` suite (71 tests) plus the extended curated Ada 83
  subset (636 entries total in `tests/acats/ada83.txt`, 565 `c*` entries) is
  the Ada 83 compatibility check; all 636 tests pass on TR7 and Guile
  (`make acats-ada83`, `make acats-ada83-guile`).
- `Direct_IO` and `Sequential_IO` are implemented with in-memory per-run file
  storage. Element types must be definite; writing past a direct file's size
  fills the gap with the element default rather than undefined values.
- Enumeration-literal, operator-symbol and task-entry generic actuals are
  resolved through the formal profile.

## Language / runtime

- Tasking/protected support is cooperative rather than truly concurrent:
  entries, families, select/else/terminate/delay alternatives with trailing
  statements, asynchronous `select ... then abort` behavior, entry `'Count`,
  delay statements, abort, protected objects, pending multi-caller entry-call
  queueing with caller resumption, queued calls matched by selective accepts,
  task activation in procedures/blocks, deferred nested task activation,
  task-master completion/termination, task-local and protected-component
  controlled finalization, completed-but-unterminated Tasking_Error handling,
  and draining runnable task tails on master completion exist, but timing,
  preemption, preemptive asynchronous abort transfer, and many complex
  entry-queue/select scheduling edge cases remain simulated or incomplete.
  Task entry actuals and default expressions are bound and checked in the
  caller context before rendezvous, open delay alternatives are evaluated on
  select entry, timed entry calls preserve index/actual/delay evaluation order
  and queue suspended calls while respecting entry `'Count`, and labeled blocks
  participate in task activation and master completion.  TR7 continuation
  save/restore includes the guard stack through the tracked host patch, and
  task handler re-raises are isolated at the task root.
- Array default allocation rejects more than 5,000,000 components with
  `Storage_Error` instead of attempting unbounded allocation; the large-array
  ACATS tests accept this implementation limit.
- Generic support includes formal scalar/enumeration types, formal objects,
  generic package formal subprograms with basic runtime profile conformance
  checks, formal packages with visible declaration/use-clause propagation,
  generic-formal-part `use` clauses, formal-package actual parts with
  explicit formal type/object/subprogram actual syntax, generic
  subprogram/package instantiation, child generic templates/instances,
  library-level package instantiations and renames, top-level generic
  subprogram specs, and formal subprogram defaults bounded by `is <>`;
  full semantic checking of generic formal-package actual-parameter
  contracts, full formal subprogram default resolution and complete generic
  contract checking are not implemented.
- Elaboration order follows package spec/body context dependencies and honors
  basic `pragma Elaborate`/`Elaborate_All` context clauses in topological
  dependency order; more complex circular elaboration dependencies and
  full elaboration-order determinism rules are not fully modeled.
- Basic access types, allocators, discriminated records, tagged records,
  type extensions, class-wide parameter matching and basic package-level
  controlled initialization/adjust/finalization, allocation and per-scope
  finalization are implemented. Class-wide conversions and tagged record
  conversions enforce runtime tag coverage, class-wide view conversions and
  view-conversion assignment lvalues preserve extensions and check tags;
  more advanced class-wide view/access edge cases remain partial. Controlled
  finalization order, exception-unwinding finalization, aggregate/copy
  initialization semantics, and named access-type allocator master
  finalization are covered by differential tests, but anonymous temporary
  controlled results, anonymous-access allocation edge cases, and some
  advanced controlled/tagged edge cases remain partial. Interfaces, multiple inheritance and dispatching calls are
  implemented; edge-case tagged dispatch remains.
- Floating `'Succ`/`'Pred` use IEEE-style adjacent representable steps based on
  the TR7 double exponent; ordinary fixed `'Small`/`'Delta` and conversion
  rounding retain the documented predefined-target approximations. Negative
  zero is preserved through unary negation and complex `Sqrt` branch selection,
  though some formatted numeric images still print positive zero formatting.
- Conditional and case expressions in overloaded call arguments are resolved
  against all branch literals when an enumeration literal is ambiguous across
  candidate types; broader dependent-expression overload/legality rules remain
  partial.
- Record types with `Implicit_Dereference` redirect selected components and
  generalized-reference assignments through their access discriminant, and
  access equality compares canonical component location identities. General
  access conversions track runtime accessibility levels for block/subprogram
  masters, allocators, `'Access` of aliased objects, and access parameters,
  raising `Program_Error` on incompatible conversions; broader
  access-type accessibility/visibility rules, including all anonymous/generic
  and named-access-object edge cases, remain partial.
- Static and dynamic predicate expressions are enforced for membership tests,
  for-loop iteration, assignment, parameter passing, returns, conversions and
  qualified expressions with subtype predicates and inherited range
  constraints, and `T'Base` removes subtype constraints. `pragma
  Assertion_Policy` (including separate static/dynamic predicate entries) is
  tracked in elaboration order rather than with full lexical-region scoping;
  broader static-predicate legality remains partial.
- `separate` package and subprogram bodies are supported, but there is no
  true separate compilation; passing several source files in one invocation
  is supported as a convenience.
- Package `private` declarations are hidden from imports and qualified
  package names in static checking while package bodies and child units keep
  private visibility; private subprogram names remain externally visible as a
  conservative approximation for overriding primitives. Full Ada
  visibility/legality rules are still approximated.
- Visibility rules for `use` are approximated (overloads are selected by
  argument count and by checking actual argument types; full ambiguity and
  legality checks and complete `use type` semantics remain partial). Predefined
  package type tables are maintained by hand and cover the implemented
  packages only; generic instances keep permissive checking.
- Array and string aggregates support integer and enumeration indexes,
  choices, ranges, box/default components, inferred bounds for unconstrained
  types and null slices/ranges; some advanced dynamic-bound cases remain.
  Array component iterators support reverse order, writable component views,
  and `Convention => Fortran` column-major traversal; generalized container
  iterators over sparse/container packages remain incomplete.
- Named multi-dimensional aggregate associations are not implemented;
  positional/nested aggregates and `others` are.
- The predefined library is still partial. Implemented areas include
  `Ada.Calendar`/`Ada.Calendar.Formatting` (`Split`, `Time_Zones` and
  `Arithmetic` are supported with a fixed UTC local offset and zero
  leap-second accounting; the host timezone database and leap-second table
  remain partial),
  `Ada.Real_Time`, `Ada.Synchronous_Task_Control`,
  `Ada.Dynamic_Priorities`, `Ada.Directories.Hierarchical_File_Names`
  (pure path-string operations), `Ada.Command_Line`,
  `Ada.Environment_Variables`, `Ada.Tags`,
  `Ada.Characters.Latin_1`,
  `Ada.Characters.Handling`, `Ada.Strings.Fixed/Maps/Bounded/Unbounded`,
  wide/wide-wide string packages, `Ada.Text_IO.Editing` and basic
  host-backed `Ada.Text_IO` files, `Ada.Strings.Wide_Fixed`,
  `Ada.Strings.Wide_Bounded`, `Ada.Strings.Wide_Unbounded` (partial), and
  Character/Wide_Character handling. Basic standard input/output/error
  streams, numeric Get, Integer_IO/Modular_IO/Float_IO/Fixed_IO/Decimal_IO/
  Enumeration_IO formatting and input, `Ada.Text_IO.Unbounded_IO` and
  generic `Ada.Text_IO.Bounded_IO` line/file operations, Float_Random/Discrete_Random,
  scalar elementary functions with long/long-long instances, floating
  model/machine and function attributes, Complex_Types/Complex_Elementary_Functions,
  and `Ada.Text_IO.Complex_IO` complex file/string I/O are implemented.
  An `Ada.Containers.Vectors` package supports vectors, cursors, mutation,
  search, resizing, move/swap/assign, references and constant references,
  container indexing, iterators and callback forms, for-of loops,
  `Generic_Sorting` (`Is_Sorted`, `Sort`, `Merge`), and `&` concatenation,
  with coarse tampering checks; `Ada.Containers.Indefinite_Vectors` provides
  the corresponding indefinite-element vector package with `String`
  elements, references, iterators, `To_Vector`, and sorting.
  `Ada.Containers.Doubly_Linked_Lists` supports list operations,
  cursor-stable splicing/swapping, callbacks and `Generic_Sorting`;
  `Ada.Containers.Indefinite_Doubly_Linked_Lists` provides the corresponding
  indefinite-element list package with `String` elements, references,
  iterators, swapping/splicing, and sorting. `Ada.Containers.Ordered_Maps` supports ordered keyed
  maps, floor/ceiling/find, references/indexing, iteration/callbacks/for-of,
  copy/move/assign and tampering checks; `Ada.Containers.Indefinite_Ordered_Maps`
  provides the corresponding indefinite-element ordered map package. `Ada.Containers.Hashed_Maps`
  supports the keyed map operations, capacity/reserve, references/indexing,
  iteration/for-of, copy/move/assign and equivalent-key forms;
  `Ada.Containers.Indefinite_Hashed_Maps` provides the corresponding
  indefinite-element hashed map package, invoking the actual `Hash` and
  `Equivalent_Keys` callbacks and maintaining entries in
  hash-ordered storage with collision/equivalence lookup; its capacity
  bookkeeping and concrete bucket layout are implementation-defined rather
  than an open-addressed hash table. `Ada.Containers.Ordered_Sets` and its `Generic_Keys` child
  support ordered sets, set algebra and operators, indexing/references,
  key-preserving updates and tampering checks. `Ada.Containers.Bounded_Vectors`,
  `Ada.Containers.Bounded_Doubly_Linked_Lists`,
  `Ada.Containers.Bounded_Ordered_Maps`,
  `Ada.Containers.Bounded_Ordered_Sets`,
  `Ada.Containers.Bounded_Hashed_Sets`,
  `Ada.Containers.Bounded_Hashed_Maps`, and
  `Ada.Containers.Bounded_Multiway_Trees` support bounded storage limits,
  capacity-aware copy/merge/splice and set algebra, hash/equivalence
  callbacks, references, and `Capacity_Error` when growth exceeds capacity;
  `Ada.Containers.Hashed_Sets` provides the corresponding unbounded hashed set
  operations and `Generic_Keys` child; `Ada.Containers.Indefinite_Ordered_Sets`
  and `Ada.Containers.Indefinite_Hashed_Sets` provide the corresponding
  indefinite-element set packages with `Generic_Keys`.
  `Ada.Containers.Synchronized_Queue_Interfaces` and the unbounded/bounded
  synchronized and priority queue packages provide cooperative blocking
  enqueue/dequeue, priority ordering, and `Dequeue_Only_High_Priority`.
  `Ada.Containers.Indefinite_Holders` supports indefinite element storage,
  element replacement/update/query, references, copy/assign/move and
  tampering checks. `Ada.Containers.Multiway_Trees`,
  `Ada.Containers.Bounded_Multiway_Trees`, and
  `Ada.Containers.Indefinite_Multiway_Trees` support rooted multiway trees,
  subtree/sibling operations, copy/splice/delete, references, iterators,
  indefinite elements, and bounded capacities. Other container packages
  (such as remaining indefinite containers), full
  tampering finalization semantics, remaining Text_IO child packages, complex arrays, matrices/vectors
  and other library packages remain absent. The random generator sequence and state encoding are
  implementation defined and do not match GNAT's Mersenne Twister
  byte-for-byte. Scalar and complex elementary functions delegate to host
  floating-point math operations, with Ada-compatible argument checks and
  named-parameter defaults.
- Extensions to `return` values, aggregates and numeric conversions can be
  more permissive than GNAT (for example mixed integer/float arithmetic).
- Runtime errors that are not a range/index/division check are reported as
  interpreter diagnostics rather than catchable Ada exceptions.

## ACATS

One thousand one hundred thirteen tests are listed as passing (see `tests/acats/passing.txt`). Many tests still
fail at unsupported declarations such as advanced generic contracts,
asynchronous tasking and remaining library packages. The harness is
honest about this: `make acats` runs only the currently passing list.
