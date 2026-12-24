# Implemented Ada subset

`tr7-ada` is an Ada 2022 compiler/interpreter written in R7RS Scheme. It is a
bootstrap implementation: the front end is real (lexer, parser, semantic
environments), and execution walks the checked AST directly.

This page is the authoritative support matrix. Anything not listed should be
assumed unsupported. Unsupported constructs should produce an error rather
than silently doing something different; known deliberate approximations are
documented below and in `docs/known-issues.md`.

## Compilation units

- A library-level `procedure` or `function` body is the main unit.
- Context clauses `with` and `use` are accepted. `use` imports names into
  the current scope; `with` is currently informational because qualified
  names are always visible.
- Context clauses on package specs and bodies are applied, as are `use`
  clauses in nested declarative parts.
- Nested subprograms are supported, including forward declarations.
- Package specs and bodies are supported. Pass all source files to the
  compiler; specs are elaborated before bodies, then the main subprogram runs.
  Members are reachable through qualified names (`Pkg.Item`).
- All passed files share one compilation environment. If several top-level
  parameterless procedures are supplied, earlier ones are elaborated as
  library subprograms and the last one is selected as the main program.
- `use Pkg;` imports package members into the current scope; qualified names
  always work.

## Declarations

- Object declarations with one or more names: `X, Y : Integer := 0;`
- Constants: `X : constant Integer := 1;`
- Subtypes with ranges: `subtype Small is Integer range 1 .. 10;`
- Scalar types:
  - `type T is range L .. R;`
  - `type T is mod N;`
  - enumeration types `type Color is (Red, Green, Blue);`, including
    character literals as enumeration literals.
  - floating point `type T is digits D [range L .. R];`
  - fixed point `type T is delta D [range L .. R];` (fixed-point scaling
    and quantization on assignment/conversion).
- Array types with one or more indexes:
  - constrained: `type Matrix is array (1 .. 5, 1 .. 3) of Integer;`
  - unconstrained: `type Matrix is array (Natural range <>, Natural range <>) of Integer;`
  - nominal index types and `Positive range ...`;
  - array subtype/object constraints:
    `subtype Small is Vec (2 .. 4);`, `V : Vec (1 .. 2) := ...`,
    `M : Matrix (1 .. 2, 1 .. 3)`, and `T'Range`/`V'Range` constraints;
  - nested and `others` aggregates, row-major indexing, per-dimension
    attributes (`'First (N)`, `'Last (N)`, `'Length (N)`, `'Range (N)`);
  - anonymous `array (...)` types in object declarations.
- Floating and fixed-point attributes: `'Machine`, `'Truncation`,
  `'Succ`/`'Pred`, `'Small`, `'Delta`, and `'Machine_Rounds` (false for
  ordinary fixed point and true for floating point).
- Subtype static and dynamic predicates (`with Static_Predicate => ...`,
  `with Dynamic_Predicate => ...`) with inherited predicates through subtypes;
  runtime predicate checks on assignment, initialization, parameter passing,
  returns, conversions and qualified expressions raising `Assertion_Error`;
  predicate-aware membership tests and forward/reverse `for` loop iteration;
  `T'Base` base-type specifications. Declarative `pragma Assertion_Policy`
  (`Check`/`Ignore`, and specific `Static_Predicate`/`Dynamic_Predicate`/
  `Assert` policies) is honored in elaboration order with independent
  static/dynamic predicate policies; the default policy is `Ignore`.
  Predicate checks are not performed on implicit default initialization.
  `'Modulus` is supported for modular types, and
  `Ada.Assertions.Assertion_Error`, `Assert` and statement `pragma Assert`
  (including preserving its optional message expression) are supported. Basic `Ada.Unchecked_Deallocation` instantiations set the
  access object to null.
- `Ada.System`-style package constants (`Min_Int`, `Max_Int`, `Storage_Unit`,
  modular maxima) and width/length attributes over derived/constrained/null
  ranges and string subtypes. Scalar `'Min`/`'Max` attributes are supported,
  and `'First`/`'Last`/`'Range` report bounded surrogate values for floating
  types without explicit ranges.
- Record types (including `limited record` and `limited null record`) and
  record components (including `aliased` components), including per-component default
  expressions.
- Derived scalar, enumeration, array, record and access types via
  `type T is new Base;`.
- Record types with `Implicit_Dereference` access discriminants, including
  implicit component selection, generalized-reference assignment, and
  canonical access-to-component equality.
- Access types (`type P is access Integer;`), including constrained access
  subtypes, `null`, allocators (`new T'(...)`), `.all`, implicit
  dereference for record components/array indexing, and access equality.
  General access conversions and access parameters enforce runtime
  accessibility levels across nested subprogram/block masters, allocators and
  `'Access` of aliased objects, raising `Program_Error` on incompatible
  conversions; full accessibility/visibility coverage remains partial.
- Discriminated records with defaults and variant parts, including
  `when others => null` alternatives:
  `type T (K : Kind := A; N : Natural := 1) is record ... case K is ...`;
  constrained subtypes and allocators such as `T (A, 3)` and
  `new T'(A, 3, ...)`; discriminant-dependent component types.
- Private and limited-private type declarations with full record, scalar
  and array views in package private parts; deferred constant completion.
- Tagged records, abstract tagged types, record extensions
  (`new Parent with record`), null extensions, private/abstract private
  extensions (`new Parent with private`), class-wide types (`T'Class`),
  extension aggregates including `(Ancestor with null record)`,
  `others => <>` defaults, class-wide conversion tag checks and
  `Default_Value` aspects.
- Abstract primitive subprogram declarations and overriding in derived
  tagged types.
- Interfaces: limited and nonlimited interface declarations, task
  interfaces, interface inheritance (`and` progenitors), concrete
  implementations, class-wide interface parameters and dispatching
  primitive calls.
- Child package units (`Parent.Child`), parent-frame visibility, private
  child overrides participating in dispatching calls, package renaming,
  access-to-subprogram types, `'Access`, and modular range normalization on
  assignment.
- Separate package and subprogram bodies (`is separate`), including multiple
  subunits sharing a parent, and elaboration-time `Program_Error` when an
  unelaborated subprogram is called. Subprogram renamings may denote
  qualified operator names such as `P."="`.
- Tagged-aware overload selection and primitive dispatch for record values.
- Array aggregate defaults with `<>`, `others => <>`, multiple index choices
  (`2 | 3 =>`), `Default_Value` and `Default_Component_Value`, including
  nested multi-dimensional and enum-indexed arrays.
- Ada 83 statement labels (`<<Label>>` and identifier labels) and `goto`
  statements across nested statements, loops and blocks, including forward
  and backward jumps. Unreachable labels do not disturb control flow.
- Static legality pass over parsed units: rejects duplicate declarations in
  a declarative region, duplicate subprogram profiles (while allowing a
  forward declaration to be completed by a body in the same declarative
  part), duplicate subprogram/entry/accept parameters,
  duplicate enumeration literals, duplicate record components/discriminants,
  duplicate labels in a statement list, unresolved `goto` targets, `exit`
  outside a loop or naming a label that is not an enclosing loop, `return`
  with/without a value mismatching procedure/function context, extended
  return outside a function, assignment to bare-name constants, `in`
  parameters, generic `in` formal objects, undeclared bare-name assignment
  targets, undeclared or out-of-scope bare value-name/type-name references
  and package-qualified value/type member references checked with lexical
  block/subprogram/package scopes, package `use` visibility, private spec
  parts hidden from clients while package bodies/child units retain private
  visibility, package renames and inherited primitive visibility from derived
  parent packages, static category checking of obvious literal/named
  initializers and assignments against predefined and locally declared
  integer, real, boolean, character and string types (integer and real are
  distinct categories), case-selector discreteness (including user-derived
  floating and fixed types), initialization of private types through visible
  functions/objects of the private type, duplicate or overlapping case
  choices, duplicate exception choices, misplaced/multiple `others` choices
  in case alternatives and exception handlers, `use`/`use type` clauses naming
  undeclared packages or selecting non-type names (objects/packages), and bare
  type references that name no declared/predefined type. Functions must also
  contain a return statement in their body, including inside nested loops,
  branches and blocks. Runs for both `--check` and execution. Named loop
  labels are also honoured at runtime so `exit Label` unwinds to the labeled
  loop.
- Expression functions (`function F return T is (Expr);`) and extended
  returns (including `aliased`/`constant` result objects) with or without a
  `do` part.
- Controlled-type support: `Ada.Finalization.Controlled`, derived controlled
  records, recursive controlled-component initialization/finalization,
  `Initialize` on default initialization, `Adjust` on copy/non-aggregate
  initializers and assignment (without adding an extra adjustment when an
  aggregate initializes a controlled object or a function result is already
  adjusted), `Finalize` before assignment, and per-scope finalization at
  block/subprogram exit. Finalization runs the enclosing controlled object
  before its components, visits records/components and array elements in
  reverse order, and occurs while unwinding blocks/procedures on exceptions.
  Controlled function results are copied and adjusted before local
  blocks/frames are finalized, and constant controlled objects may be updated
  by their `Finalize` operation. Controlled objects allocated through named
  access types are tracked against the access type's declaration master and
  finalized at master exit (unless already freed with
  `Ada.Unchecked_Deallocation`), including on exception unwinding. Exceptions
  raised by `Initialize` propagate normally, exceptions raised during
  `Adjust`/`Finalize` are mapped to `Program_Error`, and remaining components
  continue finalizing after a component finalization failure.
- Composite `out`/`in out` parameters alias actual storage through a formal
  subtype view and are checked against the actual subtype constraints and
  predicates on return. Explicit conversions and qualified expressions perform
  subtype predicate checks on composite, access, array and enumeration
  results.
- A focused `Ada.Strings.Fixed` subset: `Index`, `Index_Non_Blank`,
  `Find_Token`, `Count`, `Trim`, `Head`, `Tail`, `Move`, `Overwrite`,
  `Translate`, `Replace_Slice`, operator `"*"` string construction,
  `Direction`, `Trim_End`, membership and padding support, plus lower-bound
  tracking for string slices.
- Host-file-backed `Ada.Text_IO`: `File_Type`, `Create`, `Open`, `Close`,
  `Delete`, `Is_Open`, `Put`, `Put_Line`, `New_Line`, `Get`, `Get_Line`,
  `Skip_Line`, `End_Of_File`, `End_Of_Page`, `Page`, `Line`, `Col`,
  `Set_Line`, `Set_Col`, `New_Page`, `Skip_Page`, `Line_Length`,
  `Page_Length`, `Set_Line_Length`, `Set_Page_Length`, and `Reset`,
  including host `Append_File` behavior and bounded line wrapping.
- `Ada.Text_IO.Editing` picture validation and conversion: `Picture`,
  `Valid`, `To_Picture`, `Pic_String`, `Blank_When_Zero`, `Picture_Error`
  and `Max_Picture_Length`. Generic `Decimal_Output` instances provide
  `Length`, `Valid`, numeric `Image`, and `Put` to the console or an
  `out String`, including currency/fill/separator/radix options and
  `Layout_Error` checks.
- `Ada.Characters.Latin_1` constants and `Ada.Characters.Handling`
  classification, case conversion, basic-letter mapping and ISO-646
  conversion for Character/String and Wide_Character/Wide_String.
- `Ada.Numerics` constants (`Pi`, `e`) and `Argument_Error`; `Pi` and `e` retain exact universal-real named-number values until converted to a floating type.
- `Ada.Numerics.Elementary_Functions` and generic
  `Ada.Numerics.Generic_Elementary_Functions`: `Sqrt`, `Log` (natural and
  explicit base), `Exp`, `"**"`, `Sin`, `Cos`, `Tan`, `Cot`, `Arcsin`,
  `Arccos`, `Arctan`, `Arccot`, `Sinh`, `Cosh`, `Tanh`, `Coth`,
  `Arcsinh`, `Arccosh`, `Arctanh`, and `Arccoth`, including named
  parameters, default arguments, cycle scaling, and `Argument_Error` /
  `Constraint_Error` argument checks.
- `Ada.Numerics.Complex_Types` and generic
  `Ada.Numerics.Generic_Complex_Types`: `Complex` record and `Imaginary`
  types, `i`/`j`, component accessors and setters, Cartesian/polar
  construction, modulus/argument, conjugate, mixed real/imaginary/complex
  arithmetic, comparisons, `"**"` with integer, real, and complex exponents
  (including named `Left`/`Right` arguments), and `"abs"`.
- `Ada.Numerics.Complex_Elementary_Functions` and generic
  `Ada.Numerics.Generic_Complex_Elementary_Functions`: complex `Sqrt`,
  `Log`, `Exp` (including `Imaginary`), `"**"`, trigonometric, inverse
  trigonometric, hyperbolic and inverse hyperbolic functions.
- `Ada.Numerics.Float_Random` and generic
  `Ada.Numerics.Discrete_Random`: `Generator`/`State`, `Random` and
  `Uniform` generation, bounded `Random (Gen, First, Last)` for discrete
  types, `Reset` with/without initiator or saved state, `Save`, `Restore`,
  and state `Image`/`Value` round-tripping, plus `Max_Image_Width`. The
  generator is a deterministic Scheme implementation; its sequence is
  implementation-defined and not GNAT-compatible.
- Source files are read as byte-oriented Latin-1 text so ACATS ISO-8859
  comment data is preserved.
- Wide-wide character/string support: `Wide_Wide_Character`,
  `Wide_Wide_String`, `Ada.Strings.Wide_Wide_Maps`,
  `Ada.Strings.Wide_Wide_Fixed`, and `Ada.Wide_Wide_Characters.Handling`.
- Wide-character and wide-string support: `Wide_Character`, `Wide_String`,
  `Ada.Strings.Wide_Maps` sets/mappings/operators, and
  `Ada.Strings.Wide_Fixed` index/count/trim/replace-slice operations.
- `Ada.Strings.Bounded.Generic_Bounded_Length` instances: `Bounded_String`,
  truncation, append, index/count, head/tail, insert, overwrite,
  replace-slice, delete, trim with sets, translate and find-token.
- `Ada.Strings.Unbounded` strings: `Unbounded_String`, `To_Unbounded_String`,
  `To_String`, `Length`, `Slice`, `Head`, `Tail`, `Insert`, `Overwrite`,
  `Replace_Slice`, `Index`, `Index_Non_Blank`, `"*"`, concatenation and
  relational operators.
- `Ada.Strings.Maps` character sets and sequences: `Character_Set`,
  `Character_Sequence`, `Character_Mapping`, `To_Set`, `To_Sequence`,
  `To_Mapping`, `Value`, `Is_In`, `Is_Subset`, `Null_Set`, `Identity`, and
  set `and`/`or`/`xor`/`not`/subset operators.
- A minimal `Ada.Tags` package: `Tag`, `External_Tag`, `Expanded_Name`,
  `Internal_Tag`, tag equality and `Tag_Error`, with `'Tag` and
  `'External_Tag` attributes for tagged types and values.
- `Ada.Calendar` and `Ada.Calendar.Formatting`: `Time`, `Time_Of`, `Clock`,
  `Year`, `Month`, `Day`, `Seconds`, calendar `"+"`/`"-"` (with date rollover
  and named argument reordering), `Year_Number`/`Month_Number`/`Day_Number`/
  `Day_Duration`/`Time_Error`, and formatting support for `Day_Name`/
  `Day_Of_Week`, `Hour`/`Minute`/`Second`/`Sub_Second`, `Seconds_Of`,
  formatted `Time_Of`, Time/Duration `Image` and `Value`, `Local_Image`,
  time-zone offsets, `Ada.Calendar.Split` and all `Ada.Calendar.Formatting.Split`
  overloads (including day-duration and day-seconds forms), and
  `Constraint_Error`/`Time_Error` range checks. `Ada.Calendar.Time_Zones`
  provides `Time_Offset`, `Local_Time_Offset` and `UTC_Time_Offset` with a
  fixed UTC (zero-offset) model and no host timezone database.
  `Ada.Calendar.Arithmetic` provides `Day_Count`/`Leap_Seconds_Count`,
  `Difference`, and Time/Day_Count `"+"`/`"-"` operators; leap-second
  accounting is fixed at zero and no leap-second table is maintained.
- Tagged record equality compares components shared by the operand views,
  allowing parent-view equality of type extensions.
- Labeled statements and labeled block/loop endings.
- Protected types and single protected objects: discriminants, constrained
  and defaulted protected objects, per-object component elaboration,
  procedures, functions, entries, `when` barriers, protected component state,
  internal calls between protected operations, external calls through
  objects, arrays and access values, and allocators for protected types.
  Entry barriers block and retry through cooperative task suspension.
- Tasking support: task/task type declarations and bodies, entries and
  entry families, task activation running to the first blocking point,
  `accept` statements, activation-time and rendezvous active-priority
  inheritance, protected ceiling checks, `select` alternatives with
  `else`/`terminate`/delay branches (accept/delay alternatives may carry
  trailing statements and `goto` out of the select), parsing of
  asynchronous `select ... then abort` syntax and abort/termination behavior,
  entry `'Count`, resumable cooperative task execution via continuations,
  accept parameters in a child scope that shadows without clobbering
  task-local objects, entry-family index Constraint_Error checks, catchable
  Tasking_Error on calls to terminated or completed-but-unterminated tasks,
  task activation in procedures/blocks, deferred nested task activation,
  task master completion/termination, task-local and protected-component
  controlled finalization (with task finalization exceptions ignored), nested
  task entry calls from within accept bodies with saved/restored task context,
  pending multi-caller entry-call queueing when targets are blocked at
  different accepts or selective waits with later caller resumption, and
  draining runnable task continuations at program/master completion before
  controlled finalization. Entry calls are still simulated cooperatively
  rather than on true parallel threads.
- Derived subprograms are inherited with substituted profiles, including
  their original default expressions.
- Subprogram parameters with `in`, `out`, `in out`, optional `aliased`
  qualifiers, and defaults; calls may omit trailing defaulted parameters.
  Renaming declarations are supported for subprograms and objects, including
  renames of scalar variables and array elements.
- Expanded names may denote entities inside packages, generic packages,
  subprograms, tasks, accept bodies, named blocks and loops, including
  expanded operator names such as `P."AND"` and derived Boolean literals.
  Assignment and `out`/`in out` lvalues work through array-of-record field
  selections and chained string-slice indexing. Operator-symbol calls and
  parameterless function results can be indexed or sliced, including string
  literal operators such as `"&" ("AB", "CD") (3)`. Null access prefixes on
  task and array attributes raise catchable `Constraint_Error`, as do
  indexing or slicing null access values and parameterless functions returning
  null access values. Assignment through access-parameter components is
  permitted in static checks.
- Generic subprogram specs and bodies may appear at library level, generic
  formal subprograms accept `is <>` defaults resolved by profile among
  visible overloads, formal-subprogram profiles are checked on generic
  subprogram instantiation using nominal base-type/subtype conformance
  (allowing differing constraints and parameter names), generic function renaming declarations are
  supported, and named type actuals are resolved in generic package
  instantiations. Generic object formals may carry default
  expressions, including array and string aggregates. Array aggregates over unconstrained array types with
  constrained index subtypes use the index subtype's lower bound, and string
  literals are accepted as rows of multidimensional character arrays,
  including unconstrained function result types. Unary `not` is parsed at
  factor precedence and overloaded relational/additive/multiplicative
  operators may return Boolean false without falling back to predefined
  arithmetic.
- Type conversions and qualified expressions enforce enumeration, float,
  record-constraint, access-constraint and array-bound checks; conversions to
  constrained array subtypes re-bound results and reject length mismatches.
  Qualified expressions propagate expected types during overload resolution,
  including Boolean literals shadowed by local enumeration literals.
  Discriminant constraints on subtypes of private records are deferred until
  the private full view completes, type extensions retain their declared or
  inherited discriminants, package-local derived types that reuse a parent
  type's bare name avoid tagged-parent cycles, and derived task types retain
  distinct task type identities. Representation attribute clauses (`Size`, `Alignment`,
  `Storage_Size`, `Component_Size`), `pragma Pack`, and enum/record
  representation clauses are parsed; Size/Alignment/Storage_Size/Component_Size,
  record component Position/First_Bit/Last_Bit, fixed-point Small,
  External_Tag, and packed/component-size array layout are reflected in
  attribute queries; derived record types inherit parent representation
  layouts, packing, and size information, and length-clause expressions use
  integer/real overload categories. Enumeration representation codes are used by
  `Ada.Unchecked_Conversion`, which is implemented for scalar, enumeration,
  modular, record, and packed array bit-pattern conversions. Default and
  explicit record layouts drive component attributes, record Size, and
  bit-pattern packing/unpacking; floating/access bit representations and
  unchecked bit-order/representation edge cases remain approximate. Unary adding operators follow Ada simple-expression
  precedence, user-defined unary `not` operators are selected in typed
  contexts, and universal numeric literals convert to expected scalar
  subtypes during overload resolution. `'Access` also forms access values for
  aliased objects, `not null` access exclusions are accepted and enforced on
  access parameters (with tagged controlling access parameters automatically
  null-excluding), and `System.Max_Digits` and `System.Max_Mantissa` are
  provided and may be referenced unqualified after `use System`. Integer
  exponentiation with a negative exponent raises `Constraint_Error`;
  floating-point exponentiation accepts negative bases with integer
  exponents. Predefined operator symbols including `/` are recognized in
  string-literal operator calls. Allocators without an initializer initialize
  unconstrained discriminated records using discriminant defaults, and
  access-to-string subtypes may carry index constraints. Named discriminant
  constraints are supported in subtype marks and allocators, record aggregate
  fields skip eager default evaluation when supplied explicitly, and
  constrained array subtype/allocator checks validate bounds against the
  array index subtype. Package specs/bodies are elaborated in topological
  context-dependency order, with basic `pragma Elaborate`/`Elaborate_All`
  clauses running the named package body before dependent specs. Array
  assignments slide source bounds to the target bounds when dimension lengths
  match and reject source bounds outside the target index subtype; aggregates
  without `others` and with named/choice bounds determine and validate their
  own bounds before assignment conversion, including against constrained
  target subtypes, while qualified aggregates require exact target bounds and
  record-component default aggregates enforce component subtype constraints;
  assigning a
  different discriminant value through an access record raises
  `Constraint_Error` without modifying the target while unconstrained
  variables and out parameters can change discriminants. Allocator qualified
  expressions over unconstrained arrays infer and validate aggregate bounds
  against the index subtype, slide to constrained access designated subtypes,
  and distinguish constrained access-subtype initialization; null range bounds
  need not belong to an index subtype unless a non-null choice does. Positional
  unconstrained array aggregates start at the index subtype lower bound.
  Named/choice/others aggregate component expressions are evaluated once per
  covered component, multidimensional subaggregates are evaluated per row and
  checked for matching bounds, constrained string components receive subtype
  bounds in aggregates, enum index bounds are inferred without numeric
  coercion, and assignments to unconstrained array/string variables retain
  their object bounds. Access-to-subprogram types support default null,
  dereference and implicit calls, null checks, and protected operation
  `'Access`; task types support discriminants through constrained subtypes,
  task objects, array/record components, and function returns. Package-selected
  character literals resolve against the expected enumeration type, record
  aggregate `others` can supply discriminants, and concatenation operands
  respect expected array/string result types without forcing unrelated
  overloaded calls. Prefixed views are supported for tagged objects and access
  values, including inherited/class-wide/access parameters, renames, and
  generic subprogram actuals; modular types support bitwise and boolean-style
  logical operators, wrapping arithmetic, and full-range loops. Derived
  primitive subprogram profiles recognize access and class-wide parameter
  types structurally. Box array aggregate components are default-initialized
  individually (including controlled initialization) rather than sharing one
  default value; overloaded calls may omit trailing or named-defaulted
  parameters, and defaulted formal parameters are bound per call.
  User-defined equality primitives are registered per type and used for direct
  equality and for record components in predefined composite equality;
  array components use predefined equality (except when the element is a
  record with primitive equality), private full record/array views dispatch
  accordingly, and derived tagged types inherit completed equality primitives.
  Membership tests evaluate the simple expression before choices and
  short-circuit choice evaluation in order; choice-expression equality uses
  primitive equality for record and limited tested types and predefined
  equality otherwise. `use all type` imports enumeration literals and matching
  primitive operators, `System.Fine_Delta`/`System.Tick` are provided, and
  expanded `Standard."op"` calls bypass user-defined operator overloads.
  Boolean-indexed array dimensions distinguish bounded False bounds from
  unconstrained dimensions across subtype constraints, aggregates, and
  assignments; top-level generic package specs and generic actual function
  calls are supported. `Ada.Exceptions.Exception_Id` with `'Identity`,
  `System.Address` stable object addresses, `Ada.Task_Identification`
  (`Task_Id`, `Null_Task_Id`, task `'Identity`), `Ada.Strings.Wide_Maps` /
  `Wide_Wide_Maps` range types and sets, and wide/wide-wide bounded and
  unbounded string helper packages are implemented. Conditional expressions
  support `elsif` chains and else-less Boolean defaults; unary `not` preserves
  Boolean-array bounds; catenation computes result bounds from left/right
  operand emptiness, scalar elements, and array-of-array element types;
  string literal conversion checks component subtype bounds including
  character-enumeration components and rejects null strings with modular
  index subtypes; generic formal modular types no longer evaluate a box
  modulus; package `ASCII` aliases Latin-1 constants. Typed discrete ranges
  (`T RANGE L .. R`) preserve their subtype mark, resolve overloaded
  enumeration/character literals (including derived Boolean types), validate
  non-null bounds before loops enter their body, and allow null ranges with
  out-of-subtype bounds; case
  statements/expressions resolve choices against the selector type and its
  base type (including out-of-subtype choices for nonstatic subtypes),
  support subtype-mark and typed-range choices, null choice ranges, and
  duplicate null subtype choices, and enum-literal membership ranges infer
  the tested type. Return expressions are converted to the function result
  subtype inside the function's exception-handling scope so local handlers
  catch result Constraint_Error. Overload resolution for indexing and slicing
  nullary function results uses result dimension, array index type and
  component/expected type, including nested indexing context. Record aggregates support mixed
  positional/named associations, field choices `A | C => ...` with the
  expression evaluated once per covered component, and `others` defaults.
  Record assignment validates nested constrained record components against
  their discriminant constraints, including discriminant-dependent component
  subtypes. Constrained array subtypes used by discriminant-dependent
  components accept null index ranges whose bounds lie outside the index
  subtype. Lvalue field selection on overloaded function results and
  overloaded allocator arguments use assignment/expected-type context to
  select the compatible primitive or access type. Reaching the end of a
  function body without executing a return statement raises catchable
  `Program_Error` at the point of call. Scalar, enumeration and access
  parameters use copy-in/copy-out semantics with formal and actual subtype
  checks before and after the call, subtype view conversions are assignable
  lvalues, and copy-out is skipped when exceptions propagate. Scalar `'Value`
  parsing trims surrounding whitespace; derived task types inherit their
  parent task body, and procedures can rename task entries. Generic
  subprogram instantiations find package-qualified templates including
  declarations with empty formal parts; renamed subprogram calls and generic
  formal subprogram calls bind through their declaration's own parameter
  defaults. OUT and IN OUT composite parameters check constrained array bounds
  and record discriminant/component constraints before the call; array type
  and access type conversion views are assignable lvalues with exact
  designated bounds/discriminant checks before and after calls. Components
  accessed through `.all`, indexing, or record selection on an `IN` access
  parameter remain assignable. Array-slice actual parameters write through to
  their enclosing array for `IN OUT` and `OUT` formals. String-named operator
  call results support postfix component selection such as `.all`. String and
  character literals participate in overload type inference, and array
  aggregate components enforce constrained scalar/enumeration component
  subtypes (including within default expressions). Labeled declare blocks
  expose their local declarations through expanded names rooted at the block
  label. Nested generic package bodies retain their declaration environment
  and package-qualified templates are found by suffix when instantiated.
  Null array dimensions with bounds outside their index subtype are accepted
  during array assignment/conversion checks. Discriminated record aggregates
  resolve discriminant and field subtypes in their record declaration
  environment, including for package-qualified record types. Positional extension aggregate associations fill extension components
  after inherited ancestor components. Selected allocator, access-type and
  numeric package conformance tests are verified against GNAT.
- Derived primitive subprograms are inherited for scalar, enumeration,
  array and record types, including nested-package and derived-array
  expanded names. Selecting an absent variant record component raises a
  catchable `Constraint_Error`.
- Operator-symbol subprogram names (`function "+" ...`), unary and binary
  operator calls, and operator renaming.
- Enumeration types may contain character literals; subtype ranges over
  character literals and `'Succ`/`'Pred` base-bound Constraint_Error checks
  are supported. Overloaded enumeration literals in typed contexts resolve
  against the expected enumeration type while respecting lexical shadowing by
  local objects.
- Generic support: formal scalar/enumeration types, formal objects with
  `in`/`out`/`in out` modes, generic package formal subprograms (including
  omitted `is <>` defaults resolved from matching visible subprograms)
  (`with function`/`with procedure` with named or positional actuals and
  runtime profile conformance checking), generic subprogram instantiations
  with ordered/named type and object actuals, basic generic formal packages
  (`with package P is new G (<>);` with qualified access to the actual
  package, visible declarations exported from formal packages, package/use
  clause resolution inside generic bodies, `use` clauses in generic formal
  parts, formal-package visibility in generic subprogram specs/bodies,
  formal-package actual parts with explicit actual expressions, generic
  child template/instance resolution, library-level package instantiations
  and renames, and runtime checking that the actual is an instance of the
  named generic), generic subprograms
  (`function "+" is new G (T);`) and generic packages
  (`package P is new G (T);`). Formal `in` objects are immutable at run time.
- Overloads are resolved by argument count and by checking actual argument
  types against parameter types where they can be evaluated.
- `pragma` clauses other than assertion policy, `Elaborate`/`Elaborate_All`
  and statement `Assert` are parsed and skipped.

- Multiple object declarations re-elaborate the subtype indication and
  initialization expression once for each named object (RM 3.3.1).
- Array aggregate choice bounds and record aggregate discriminant expressions
  with side effects are evaluated once per aggregate elaboration, even when
  bound inference precedes component evaluation.
- A local object or type declaration hides an outer package of the same name
  during selected-component and expanded-name checking.
- Allocators for constrained string subtypes keep their declared bounds rather
  than being replaced by an unconstrained designated subtype.

## Statements

- Assignment to variables, array elements, array slices, record components
  and string elements/slices. Multi-dimensional elements use `A (I, J)`.
  The Ada 2022 target name `@` may be used in an assignment's right-hand side
  to denote the current value of the assignment target; it is not visible in
  called subprograms. Ada 2022 record,
  one-dimensional array and string delta aggregates
  (`(Value with delta Component => Expr, ... , others => Expr)`) update
  selected components while preserving the base value and bounds.
- Logical operators on Boolean arrays (`and`, `or`, `xor`, `not`) and
  lexicographic array comparisons.
- Character arrays are compatible with string literals in contextual
  positions (assignment, parameters, comparisons).
- Procedure calls (with and without parentheses).
- `if` / `elsif` / `else`.
- `case` with choices, ranges, `|`, and `others`.
- `for ... in [reverse] L .. R loop`, including enumeration types and
  `T'Range` (`for C in Color loop`) and type-qualified ranges
  (`for C in Character range 'a' .. 'z'`). The loop parameter is constant,
  as in Ada.
- `for E of Array_or_String loop` (Ada 2012 array iteration).
- Membership tests `X in T`, `X not in T`, `X in L .. R`.
- `while ... loop`, plain `loop`, and `exit [when ...]`.
- `return` with or without a value (bare `return;` in procedures), and
  extended return statements (`return X : T do ... end return;`).
- `null;`.
- `declare ... begin ... end;` blocks.
- Exception declarations (`E : exception;`), `raise E [with message];`,
  re-raise (`raise;`) and `exception when ... => ...` handlers in
  subprograms, declare blocks and package bodies.

## Expressions

- Quantified expressions `(for all|some I in [reverse] range => P)` and
  `(for all|some V of [reverse] array => P)` with short-circuit evaluation,
  source-order traversal, empty-domain identities, and normal exception
  propagation.
- Integer, real, string, character, and Boolean literals. Real/universal-real
  literals, including based real literals, are parsed into exact
  arbitrary-precision rationals and evaluated with exact rational arithmetic
  (`+ - * / **`, unary `-`, `abs`, comparisons, and membership ranges).
- Names, indexing, record selection, and dotted package names.
- Function calls, type conversions (`Integer (X)`, `Float (X)`, ...) and
  qualified expressions (`T'(X)`, `T'(...)`).
- Arithmetic `+ - * / **`, `mod`, `rem`, unary `-`, `abs`.
- Conditional and case expressions used as overloaded call arguments resolve
  ambiguous enumeration-literal branches against the candidate parameter type.
- Overloaded membership tests resolve values and choices to a consistent
  enumeration type; qualified expressions, select `.all` and access-string
  calls participate in lvalue/name and expected-type overload resolution.
- Comparisons `= /= < <= > >=`, and membership tests `X in T`,
  `X not in T`, `X in L .. R`.
- Boolean `and`, `or`, `xor`, `and then`, `or else`, `not`.
- String/character concatenation with `&`.
- Conditional expressions `(if Cond then A else B)`.
- Array and record aggregates, including named components/indexes, choices,
  ranges, `others`, inferred bounds for unconstrained array types, null
  ranges/slices, and preserved string bounds through slicing, concatenation
  and aggregates. Aggregates are accepted as subprogram actual parameters,
  object initialisers and function results.
- Ranges `L .. R` in loops, slices, and case choices, plus `A'Range`
  index definitions/constraints for anonymous and named array types. Null
  string/array slices with bounds outside the target index range are accepted
  as zero-length slices when assigned or read.
  Array component iterators `for E of [reverse] A loop` bind a writable view
  of each component; `Convention => Fortran` on array types selects
  column-major canonical component traversal.
- Default_Value/Default_Component_Value aspects propagate to constrained
  subtypes and invalid scalar/composite default components raise
  Constraint_Error during object/record/aggregate initialization.
- Attributes:
  - `'Image`, `'Length`, `'First`, `'Last`, `'Range`
  - `'Pos`, `'Val`, `'Succ`, `'Pred`, `'Base`, `'Min`, `'Max`
  - `'Size`, `'Alignment`, `'Component_Size`, `'Address`,
    `'Position`, `'First_Bit`, `'Last_Bit` (approximate values)
  - `'Digits`, `'Machine_Emax`, `'Machine_Emin`, `'Machine_Mantissa`,
    `'Machine_Overflows`, `'Machine_Radix`, `'Machine_Rounds`,
    `'Machine_Rounding`, `'Signed_Zeros` (reported as false because the
    numeric model does not preserve signed-zero distinctions)
  - `'Tag`, `'External_Tag`, `'Access`, `'Value`, `'Width`
  - Real-to-integer conversions round to nearest with ties away from zero
    and raise catchable `Constraint_Error` when the operand is outside the
    target range. Case statements/expressions with no matching alternative
    and no `others` choice raise catchable `Constraint_Error`.
- `Character` and `Wide_Character` `'Image`, `'Wide_Image`, `'Value` and
  `'Wide_Value` support Ada control-character names, `RESERVED_n`/`DEL`
  names, quoted graphic characters and `Hex_XXXXXXXX` wide-character forms.
  Wide-character images use `Hex_XXXXXXXX` only above 255 with range-checked
  values, and `Character'Value` rejects wide hexadecimal forms.
- Predefined exceptions: `Constraint_Error`, `Program_Error`,
  `Storage_Error`, `Tasking_Error`, `Status_Error`, `Mode_Error`,
  `Name_Error`, `Use_Error`, `Device_Error`, `End_Error`, `Data_Error`,
  `Layout_Error`.

## Predefined environment

- Types: `Integer` (32-bit range like GNAT's default), `Natural`, `Positive`,
  `Short_Integer`, `Long_Integer` (limited to TR7's 62-bit fixnum range),
  `Float`, `Short_Float`, `Long_Float`,
  `Boolean`, `Character`, `String`, `System.Address`.
- `System.Null_Address`.
- Boolean literals `True`, `False`.
- `Ada.Text_IO`: `Create`, `Open`, `Close`, `Delete`, `Is_Open`,
  `Put_Line`, `Put`, `New_Line`, `Get`, `Skip_Line`, `Get_Line`,
  `End_Of_File`, `End_Of_Page`, `Reset`, `Page`, `Line`, `Col`, `Set_Line`,
  `Set_Col`, `New_Page`, `Skip_Page`, `Line_Length`, `Page_Length`,
  `Set_Line_Length`, `Set_Page_Length`, `Set_Output`, `Set_Error`,
  `Set_Input`, standard input/output/error stream files with file modes
  including `Append_File`, catchable `Mode_Error` enforcement for reading
  non-In_File files or writing In_File files, and Text_IO exception names
  visible through qualified package names.
- `Ada.Text_IO.Unbounded_IO` and generic `Ada.Text_IO.Bounded_IO`: file and
  default-stream `Put`/`Put_Line` and `Get_Line` return/out-parameter forms,
  named arguments, and bounded-string `Length_Error` on overflow.
- `Ada.Integer_Text_IO` and `Ada.Float_Text_IO` `Put`/`Get`, plus generic
  `Integer_IO`, `Modular_IO`, `Float_IO`, `Fixed_IO`, `Decimal_IO`, and
  `Enumeration_IO` instantiation. Formatted Put supports width/base,
  Fore/Aft/Exp, and output to strings; numeric Get reads from a file, a
  source string, or the current input stream (`Set_Input`). Modular Get
  raises `Data_Error` outside the modular base range and input tokenization
  stops before a trailing sign.
- Floating model/machine attributes: `'Digits`, `'Mantissa`, `'Model_Mantissa`,
  `'Machine_Mantissa`, `'Machine_Radix`, `'Machine_Rounds`,
  `'Machine_Overflows`, `'Model_Epsilon`, `'Model_Small`, `'Model_Emin`,
  `'Machine_EMin`/`'Machine_EMax`, `'Safe_First`/`'Safe_Last`, `'Denorm`,
  `'Signed_Zeros`, plus floating function attributes `'Exponent`,
  `'Fraction`, `'Compose`, `'Scaling`, `'Floor`, `'Ceiling`, `'Rounding`,
  `'Unbiased_Rounding`, `'Remainder`, `'Adjacent`, `'Leading_Part`,
  `'Copy_Sign`, and `'Machine`. Numeric attribute values reflect the host
  IEEE binary64 runtime (with declared decimal digits clamped to 15).
- `Ada.Numerics.Long_Elementary_Functions` and
  `Ada.Numerics.Long_Long_Elementary_Functions` instances provide the scalar
  elementary functions for long floating types.
- `Ada.Real_Time`: `Time`, `Time_Span`, `Seconds_Count`, `Time_First`/`Last`,
  `Time_Span_First`/`Last`/`Zero`/`Unit`, comparisons and arithmetic,
  `Clock` (monotonic simulated ticks), `Time_Of`, `Split`, `To_Duration`,
  `To_Time_Span`, `Nanoseconds`, `Microseconds`, and `Milliseconds`.
- `Ada.Containers.Vectors`, `Indefinite_Vectors`, and child
  `Generic_Sorting`: generic `Vector`/`Cursor` types (including indefinite
  element types such as `String`), `Empty_Vector`, `No_Element`, `No_Index`,
  `Append`/`Append_Vector`, `Prepend`, `Length`, `Is_Empty`,
  `Capacity`/`Reserve_Capacity`, `First_Index`/`Last_Index`,
  `First`/`Last`, `First_Element`/`Last_Element`, `Element`,
  `Replace_Element`, `Insert`/`Insert_Vector`/`Insert_Space`,
  `Delete`/`Delete_First`/`Delete_Last`, `Clear`, `Reverse_Elements`,
  `Swap`, `Contains`, `Find`/`Reverse_Find`,
  `Find_Index`/`Reverse_Find_Index`, `To_Cursor`/`To_Index`,
  `Next`/`Previous` function and procedure forms, `Has_Element`,
  `Reference`/`Constant_Reference` with
  `Reference_Type`/`Constant_Reference_Type`, `Copy`/`Assign`/`Move`,
  `Set_Length`, `To_Vector`, `&` concatenation,
  `Query_Element`/`Update_Element`, `Iterate`/`Reverse_Iterate` iterator and
  callback forms, container indexing, and `for ... of` loops over vectors,
  plus `Generic_Sorting` (`Is_Sorted`, `Sort`, `Merge`). Ada prefixed method
  calls are supported. Tampering checks are coarse and reset by `Clear`;
  full tampering finalization semantics remain partial.
- `Ada.Synchronous_Task_Control`: `Suspension_Object`, `Set_True`,
  `Set_False`, `Current_State`, and `Suspend_Until_True`, including
  cooperative suspension and wakeup of a waiting task.
- `Ada.Dynamic_Priorities`: `Get_Priority` and `Set_Priority` for the
  current or supplied task, with `System.Priority`,
  `System.Interrupt_Priority`, and `System.Default_Priority` using a
  0..30 priority range centered at 15. `pragma Priority` and
  `pragma Interrupt_Priority` are accepted on declarations, task
  specifications, and protected specifications; they set base/ceiling
  priorities. Newly activated tasks inherit their activator's active
  priority (boosted by their own base priority), rendezvous participants
  inherit the caller's active priority, and protected calls above the
  object's ceiling raise `Program_Error`.
- `Ada.Containers.Doubly_Linked_Lists`, `Indefinite_Doubly_Linked_Lists`,
  and child `Generic_Sorting`: generic `List`/`Cursor` types (including
  indefinite element types such as `String`), `Empty_List`, `No_Element`,
  `Append`, `Prepend`,
  `Length`, `Is_Empty`, `First`/`Last`, `First_Element`/`Last_Element`,
  `Element`, `Next`/`Previous` function and procedure forms, `Has_Element`,
  `Clear`, `Insert`/`Delete`/`Delete_First`/`Delete_Last`,
  `Reverse_Elements`, `Swap`/`Swap_Links`, `Find`/`Reverse_Find`,
  `Contains`, `Splice` forms, `Replace_Element`,
  `Query_Element`/`Update_Element`, `Iterate`/`Reverse_Iterate`,
  `Copy`/`Assign`/`Move`, and `Generic_Sorting` (`Is_Sorted`, `Sort`,
  `Merge`), including Ada prefixed calls and coarse tampering checks.
- `Ada.Containers.Ordered_Maps` and `Indefinite_Ordered_Maps`: generic
  `Map`/`Cursor` types (including indefinite element types such as `String`)
  with default
  `<`/`=` key comparisons (and explicit operator actuals), `Empty_Map`,
  `No_Element`, `Insert`/`Include`/`Replace`/`Replace_Element`, `Length`,
  `Is_Empty`, `First`/`Last`, `First_Element`/`Last_Element`,
  `First_Key`/`Last_Key`, `Element`/`Key`/`Equivalent_Keys`,
  `Find`/`Floor`/`Ceiling`/`Contains`, `Delete`/`Delete_First`/`Delete_Last`/
  `Exclude`, `Clear`, `Next`/`Previous`/`Has_Element`, `Reference`/
  `Constant_Reference` with `Reference_Type`/`Constant_Reference_Type`,
  indexing by key or cursor, `Query_Element`/`Update_Element`,
  `Iterate`/`Reverse_Iterate` callback and iterator forms, `for ... of`,
  `Assign`/`Move`/`Copy`, cursor comparisons, and structural tampering
  checks during iteration/queries.
- `Ada.Containers.Hashed_Maps` and `Indefinite_Hashed_Maps`: generic
  `Map`/`Cursor` types (including indefinite element types such as `String`),
  `Empty_Map`, `No_Element`, `Insert`/`Include`/`Replace`/`Replace_Element`,
  `Length`/`Capacity`/`Reserve_Capacity`/`Is_Empty`,
  `First`/`Element`/`Key`/`Equivalent_Keys` (including cursor/cursor and
  cursor/key forms), `Find`/`Contains`, `Delete`/`Exclude`/`Clear`,
  `Next`/`Has_Element`, `Reference`/`Constant_Reference`,
  `Query_Element`/`Update_Element`, `Iterate`/`for ... of`,
  `Assign`/`Move`/`Copy`, and tampering checks. The generic `Hash` and
  `Equivalent_Keys` actual functions are invoked for storage ordering and
  key lookup, including collisions and non-default equivalence relations.
- `Ada.Containers.Ordered_Sets`, `Indefinite_Ordered_Sets`, and child
  `Generic_Keys`: generic `Set`/`Cursor` types (including indefinite element
  types such as `String`), `Empty_Set`, `No_Element`, `Insert`/`Include`/`Replace`/
  `Replace_Element`, `Length`/`Is_Empty`, `First`/`Last`,
  `First_Element`/`Last_Element`, `Element`, `Equivalent_Elements`,
  `Find`/`Floor`/`Ceiling`/`Contains`, `Delete`/`Delete_First`/`Delete_Last`/
  `Exclude`, `Clear`, `Next`/`Previous`/`Has_Element`,
  `Query_Element`/`Update_Element`, `Constant_Reference`,
  `Iterate`/`Reverse_Iterate`, `for ... of`, `Assign`/`Move`/`Copy`,
  `Union`/`Intersection`/`Difference`/`Symmetric_Difference` procedural and
  functional forms, set operators `and`/`or`/`xor`/`-`, `Equivalent_Sets`,
  `Overlap`, `Is_Subset`, and `Generic_Keys` key lookup/replace/delete/
  exclude/find/floor/ceiling/contains/equivalent-keys,
  `Constant_Reference`, `Reference_Preserving_Key`, and
  `Update_Element_Preserving_Key` with key-change detection.
- `Ada.Containers.Bounded_Vectors`, `Bounded_Doubly_Linked_Lists`,
  `Bounded_Ordered_Sets`, `Bounded_Hashed_Sets`, `Bounded_Ordered_Maps`,
  `Bounded_Hashed_Maps`, and `Bounded_Multiway_Trees`: generic bounded
  containers whose
  `Vector`/`List`/`Set`/`Map` objects accept the `Capacity` (and hash
  `Modulus`) discriminant constraints, preallocate bounded storage, raise
  `Ada.Containers.Capacity_Error` on growth beyond capacity, and support the
  corresponding container operations including references, indexing,
  iterators/for-of, generic sorting/merge/splice, set algebra,
  `Generic_Keys`, hash/equivalence callbacks, `Default_Modulus`, copy, and
  capacity reservation. `Ada.Containers.Hashed_Sets` provides the unbounded
  hashed set package with `Generic_Keys`, hash/equivalence callbacks,
  references, indexing, iteration/for-of, set algebra and capacity queries;
  `Ada.Containers.Indefinite_Hashed_Sets` provides the corresponding
  indefinite-element hashed set package with `Generic_Keys`.
- `Ada.Containers.Multiway_Trees`, `Bounded_Multiway_Trees`, and
  `Indefinite_Multiway_Trees`: generic rooted multiway trees (including
  indefinite element types such as `String` and unconstrained records) with
  root/child/sibling cursors, `Append_Child`,
  `Prepend_Child`, `Insert_Child`, `Delete_Leaf`/`Delete_Subtree`/
  `Delete_Children`, `Copy_Subtree`, `Splice_Subtree`/`Splice_Children`,
  depth/subtree/find queries, `Swap`, references/indexing, iterators/for-of,
  `Assign`/`Move`/`Copy`, tampering checks, and bounded
  capacities/`Capacity_Error`.
- `Ada.Containers.Indefinite_Holders`: generic `Holder` for indefinite
  element types, `Empty_Holder`, `To_Holder`, `Element`, `Is_Empty`, `Clear`,
  `Replace_Element`, `Query_Element`/`Update_Element`, `Assign`/`Move`/`Copy`,
  `Reference`/`Constant_Reference`, generalized indexing, and tampering
  checks.
- `Ada.Containers.Synchronized_Queue_Interfaces` and
  `Unbounded_Synchronized_Queues`/`Bounded_Synchronized_Queues` plus
  `Unbounded_Priority_Queues`/`Bounded_Priority_Queues`: generic queue
  interfaces, cooperative blocking on empty dequeue/full enqueue with task
  wakeup, stable FIFO and priority-ordered dequeue, `Get_Priority`/`Before`
  callbacks, `Dequeue_Only_High_Priority`, bounded capacities, and
  `Current_Use`/`Peak_Use` accounting.
- `Ada.Wide_Text_IO`: host-backed wide-character/wide-string file I/O by
  sharing the `Ada.Text_IO` file model, with wide-character `Get` and
  wide-string `Get`/`Put`/`Get_Line`/`Put_Line` operations.
- `Ada.Directories` and `Ada.Directories.Hierarchical_File_Names`:
  POSIX-style `Is_Simple_Name`, `Is_Root_Directory_Name`,
  `Is_Parent_Directory_Name`, `Is_Current_Directory_Name`, `Is_Full_Name`,
  `Is_Relative_Name`, `Simple_Name`, `Containing_Directory`,
  `Initial_Directory`, `Relative_Name`, and `Compose`, plus `Full_Name`,
  `Delete_File`, `Name_Case_Kind`, and `Name_Case_Equivalence` (reporting
  case-sensitive host names). `Current_Directory` is a simulated `/tmp`
  path; host directory creation, directory iteration, copying and directory
  changes are not implemented.
- `Ada.Command_Line`: `Argument_Count` (currently zero arguments from the
  host invocation), `Argument` with range checks, `Command_Name`,
  `Exit_Status` (`Success`/`Failure`) and `Set_Exit_Status`.
- `Ada.Environment_Variables`: `Exists`, one- and two-parameter `Value`
  (raising `Constraint_Error` for missing variables unless a default is
  supplied), `Set`, `Clear` (named and all variables), and `Iterate` calling
  an Ada access-to-procedure callback; the environment is initialized from
  the host `(scheme process-context)` view and mutated in-process.
- `Ada.Numerics`: `Pi`, `e` (exact named-number values), and `Argument_Error`.
- `Ada.Numerics.Elementary_Functions` and generic
  `Ada.Numerics.Generic_Elementary_Functions`: `Sqrt`, `Log`, `Exp`, `"**"`,
  `Sin`, `Cos`, `Tan`, `Cot`, `Arcsin`, `Arccos`, `Arctan`, `Arccot`,
  `Sinh`, `Cosh`, `Tanh`, `Coth`, `Arcsinh`, `Arccosh`, `Arctanh`, and
  `Arccoth`.
- `Ada.Numerics.Complex_Types` and generic
  `Ada.Numerics.Generic_Complex_Types`: `Complex`, `Imaginary`, `i`, `j`,
  `Re`, `Im`, `Set_Re`, `Set_Im`, `Compose_From_Cartesian`,
  `Compose_From_Polar`, `Modulus`, `"abs"`, `Argument`, `Conjugate`, and
  the complex/real/imaginary arithmetic and comparison operators.
- `Ada.Numerics.Complex_Elementary_Functions` and generic
  `Ada.Numerics.Generic_Complex_Elementary_Functions`: complex `Sqrt`,
  `Log`, `Exp`, `"**"`, `Sin`, `Cos`, `Tan`, `Cot`, `Arcsin`, `Arccos`,
  `Arctan`, `Arccot`, `Sinh`, `Cosh`, `Tanh`, `Coth`, `Arcsinh`,
  `Arccosh`, `Arctanh`, and `Arccoth`.
- Generic `Ada.Text_IO.Complex_IO`: complex `Put` to files/strings and
  `Get` from files/strings, including relaxed numeric forms, line-spanning
  parenthesized input, width/last-position outputs, `Data_Error` and
  `Layout_Error`.
- `Ada.Numerics.Float_Random`: `Generator`, `State`,
  `Uniformly_Distributed`, `Max_Image_Width`, `Random`, `Uniform`, `Reset`,
  `Save`, `Restore`, `Image`, and `Value`.
- Generic `Ada.Numerics.Discrete_Random (Result_Subtype)`: `Generator`,
  `State`, `Result_Subtype`, `Max_Image_Width`, `Random` (default and
  explicit range), `Uniform`, `Reset`, `Save`, `Restore`, `Image`, and
  `Value`, including enumeration, integer, modular, character and Boolean
  result subtypes.
- Qualified and unqualified names both resolve after `use Ada.Text_IO`.

## Semantics

- Identifiers are case-insensitive and normalised to lower case.
- Objects are mutable locations. Record components, array elements and string
  elements are assignable locations, including as `in out` arguments.
  Components and elements of a `constant` are immutable, except objects
  designated by a constant access-to-variable value can be modified through
  `.all`, implicit dereference, or designated component selection.
- Assignment and parameter passing check the declared type and subtype range,
  including integer, float, character and enumeration subtypes.
- Parameters of mode `in` are copied for scalars; arrays/records use value
  semantics through the interpreter's copy helper. Unconstrained array
  formals accept any bounds; constrained targets check bounds.
- Array equality compares lengths and components, not the index bounds.
- `out`/`in out` parameters alias the caller's location, so array elements can
  be passed directly.
- Integer literals and arithmetic are limited to TR7's 62-bit fixnum range;
  larger Ada integer literals are outside the supported subset. Universal-real
  literals and expressions (including cascaded named-number expressions and
  based fractions) use exact arbitrary-precision rational arithmetic;
  conversion to `Float`/floating types uses TR7 double precision, and
  nonstatic universal-real expressions are not explicitly rounded to
  `System.Max_Digits`.
- Integer `Integer` is 32-bit; arithmetic uses Scheme's exact integers
  internally, and assignment range checks reject values outside the declared
  range. Intermediate overflow is therefore not detected until a value is
  assigned or returned through a bounded type.
- Objects declared without an initialiser receive a default (`0`, `0.0`,
  `False`, `NUL`, empty string, first enumeration literal) instead of Ada's
  undefined-value semantics.
- `Float` is IEEE `Long_Float` in Scheme; `'Image` formats output in the same
  scientific form GNAT uses (` 1.50000E+00`).
- Modular types are modelled as scalar types with bounds `0 .. N-1` and
  wrapping operations in supported typed contexts. Some mixed or untyped
  intermediate expressions may still be promoted to ordinary integers.
- Fixed-point types track `Delta`, `Small`, decimal `Digits` and default
  decimal bounds. Conversion and assignment quantize to `Small` using
  truncation toward zero and enforce range checks; ordinary fixed types use
  the largest power of two not exceeding `Delta` for `Small`, while decimal
  fixed types use `Delta`. In typed contexts (assignments, initialisations,
  parameters and returns), fixed-point `+ - * /` expressions are evaluated
  and quantized with the target fixed type's `Small`, including nested
  expressions. Comparisons are evaluated with fixed context when both sides
  resolve to the same fixed type; context-free expressions retain their
  floating universal-real value (for example `Float (X * Y)`).
- `Integer'Image` includes the leading space for non-negative values, matching
  GNAT. `Character'Image` uses Ada names for control characters (`NUL`, `HT`,
  `DEL`, `RESERVED_128`, ...).
- A `String` object initialised from a literal is constrained to that
  literal's length; later whole-string assignments must keep the same length.
  Uninitialised `String` objects and `String` parameters remain unconstrained.
- The main subprogram may not have parameters, and exactly one main unit must
  be present.

## Ada 83 compatibility

Legacy Ada 83 forms supported in addition to the Ada 2022 subset above:

- `!` as a synonym for `|` in choices: case alternatives, aggregate
  associations, exception handlers, discriminant constraints and index
  constraints.
- Exception renaming (`E2 : exception renames E1;`), package/object renaming,
  and subprogram renaming with operator-symbol targets
  (`function Addi (X, Y : Integer) return Integer renames "+";`).
- Expanded names through block labels (`DD.P1`) and package renames
  (`AS.Maps.Character_Set`, where `AS` renames another package).
- `Standard.ASCII` plus the Latin-1 character names, `System.Name`,
  `System.System_Name`, `System.Memory_Size`, Text_IO `Mode`, `Name`, `Form`
  and `Type_Set`, and unqualified `Integer_IO`.
- Variant record aggregates with multi-choice alternatives
  (`when E1 | E2 => ...`).
- Separate task bodies (`task body T is separate;`) and separate bodies as
  implicit declarations of their subprograms.
- The predefined generic packages `Direct_IO` and `Sequential_IO`, including
  element read/write, indexed direct files and the standard file-management
  operations.

The legacy ACATS `a*` suite (71 tests) plus the extended curated Ada 83
subset (635 entries total in `tests/acats/ada83.txt`, 564 `c*` entries) is
the compatibility check for these forms (`make acats-ada83`); all 635 tests
pass on TR7 and Guile.

## Not implemented

- True separate compilation and library-file dependency management;
  `separate` subunits and child packages are supported within the combined
  multiple-file compilation model.
- Full visibility rules for `use` (ambiguity detection, local hiding,
  `use type`) are approximated by last-import-wins.
- Package `private` sections are parsed; private declarations are hidden from
  `use` and package qualification, though full Ada visibility legality is not
  checked.
- Full generic formal-package actual contracts/defaults, formal subprogram
  defaults/contracts, generic child units and full generic contract checking.
- Genuinely concurrent tasking and protected-object execution; current
  tasking/protected semantics are cooperative and simulated.
- Full controlled-type semantics (anonymous/temporary controlled results in
  expressions, aggregate/component edge cases) and remaining
  class-wide/interface dispatch edge cases.
- True concurrent tasking: scheduling preemption, timing/delay accuracy,
  and remaining task activation/termination edge cases beyond the cooperative
  model.
- Some remaining run-time checks and arithmetic overflow are ordinary
  interpreter diagnostics rather than catchable Ada exceptions. Subtype
  range, division by zero and index/slice bounds are catchable.
- Exception handlers support named occurrence parameters
  (`when E : others =>`) and `Ada.Exceptions` name/message/information
  queries. Exception propagation across tasking or abort is still partial.
- Other newer Ada 2022 expression forms beyond conditional/case expressions,
  quantified expressions, target names and delta aggregates. Array delta
  aggregates follow RM 4.3.4 and are restricted to one-dimensional arrays.
- Other Text_IO child packages beyond the numeric, complex, and bounded/unbounded string instances,
  complex arrays, matrices/vectors, and other numerics beyond scalar/complex
  elementary functions and random generators, and other remaining
  predefined library packages.
- Full Unicode tables for wide/wide-wide case conversion; classification and
  conversion cover ASCII, Latin-1, Greek, Cyrillic and common punctuation.
  Source is read as byte-oriented Latin-1 text.
- Character images above 127 follow TR7's UTF-8 output rather than GNAT's
  Latin-1 byte output.
- `'Address`, `'Size` and `'Alignment` are approximations intended for
  programs that only inspect/compare them loosely, not for memory access.
- Some named multi-dimensional aggregate associations and advanced
  dynamic-bound aggregate cases. Positional/nested aggregates and `others`
  are supported.
- The full runtime library. Basic host-backed `Ada.Text_IO` files, input and
  output are implemented.

These are tracked in the roadmap. The guiding rule is that an unsupported
construct must fail clearly, not be approximated silently.
