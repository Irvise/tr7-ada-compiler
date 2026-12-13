# Implemented Ada subset

`tr7-ada` is an Ada 2022 compiler/interpreter written in R7RS Scheme. It is a
bootstrap implementation: the front end is real (lexer, parser, semantic
environments), and execution walks the checked AST directly.

This page is the authoritative support matrix. Anything not listed should be
assumed unsupported; unsupported constructs must produce an error rather than
silently doing something different.

## Compilation units

- A library-level `procedure` or `function` body is the main unit.
- Context clauses `with` and `use` are accepted (currently informational).
- Nested subprograms are supported, including forward declarations.
- Package specs and bodies are supported. Pass all source files to the
  compiler; specs are elaborated before bodies, then the main subprogram runs.
  Members are reachable through qualified names (`Pkg.Item`).
- All passed files share one compilation environment. Multiple main units are
  not supported.
- `use Pkg;` imports package members into the current scope; qualified names
  always work.

## Declarations

- Object declarations with one or more names: `X, Y : Integer := 0;`
- Constants: `X : constant Integer := 1;`
- Subtypes with ranges: `subtype Small is Integer range 1 .. 10;`
- Scalar types:
  - `type T is range L .. R;`
  - `type T is mod N;`
  - enumeration types `type Color is (Red, Green, Blue);`
- Array types with one index:
  - `type Vec is array (1 .. 5) of Integer;`
  - `type Vec is array (Positive range 1 .. 5) of Integer;`
  - anonymous `array (...)` types in object declarations.
- Record types and record components.
- Derived scalar/enumeration/array/record types via `type T is new Base;`.
- Subprogram parameters with `in`, `out`, `in out`, and defaults.
- `pragma` is skipped.

## Statements

- Assignment to variables, array elements, record components and string
  elements.
- Procedure calls (with and without parentheses).
- `if` / `elsif` / `else`.
- `case` with choices, ranges, `|`, and `others`.
- `for ... in [reverse] L .. R loop`, including enumeration types and
  `T'Range` (`for C in Color loop`).
- `while ... loop`, plain `loop`, and `exit [when ...]`.
- `return` with or without a value.
- `null;`.
- `declare ... begin ... end;` blocks.
- `raise` is parsed but raises an explicit "exceptions are not implemented"
  error instead of silently continuing.

## Expressions

- Integer, real, string, character, and Boolean literals.
- Names, indexing, record selection, and dotted package names.
- Function calls and type conversions (`Integer (X)`, `Float (X)`, ...).
- Arithmetic `+ - * / **`, `mod`, `rem`, unary `-`, `abs`.
- Comparisons `= /= < <= > >=`.
- Boolean `and`, `or`, `xor`, `and then`, `or else`, `not`.
- String/character concatenation with `&`.
- Conditional expressions `(if Cond then A else B)`.
- Array and record aggregates, including named components and `others`.
- Ranges `L .. R` in loops, slices, and case choices.
- Attributes:
  - `'Image`, `'Length`, `'First`, `'Last`, `'Range`
  - `'Pos`, `'Val`, `'Succ`, `'Pred`

## Predefined environment

- Types: `Integer` (32-bit range like GNAT's default), `Natural`, `Positive`,
  `Short_Integer`, `Long_Integer` (limited to TR7's 62-bit fixnum range),
  `Float`, `Short_Float`, `Long_Float`,
  `Boolean`, `Character`, `String`.
- Boolean literals `True`, `False`.
- `Ada.Text_IO`: `Put_Line`, `Put`, `New_Line`, `Skip_Line`.
- `Ada.Integer_Text_IO.Put` (default width 11) and `Ada.Float_Text_IO.Put`.
- Qualified and unqualified names both resolve after `use Ada.Text_IO`.

## Semantics

- Identifiers are case-insensitive and normalised to lower case.
- Objects are mutable locations. Record components and array elements are
  assignable locations, including as `in out` arguments.
- Assignment and parameter passing check the declared type and subtype range.
- Parameters of mode `in` are copied for scalars; arrays/records use value
  semantics through the interpreter's copy helper.
- `out`/`in out` parameters alias the caller's location, so array elements can
  be passed directly.
- Integer literals and arithmetic are limited to TR7's 62-bit fixnum range;
  larger Ada literals are outside the supported subset.
- Integer `Integer` is 32-bit; arithmetic uses Scheme's exact integers
  internally, and assignment range checks reject values outside the declared
  range. Intermediate overflow is therefore not detected until a value is
  assigned or returned through a bounded type.
- Objects declared without an initialiser receive a default (`0`, `0.0`,
  `False`, `NUL`, empty string, first enumeration literal) instead of Ada's
  undefined-value semantics.
- `Float` is IEEE `Long_Float` in Scheme; `'Image` formats output in the same
  scientific form GNAT uses (` 1.50000E+00`).
- Modular types are modelled as scalar types with bounds `0 .. N-1`. Range
  checks happen on assignment; intermediate modular arithmetic does not wrap
  automatically yet.
- `Integer'Image` includes the leading space for non-negative values, matching
  GNAT.

## Not implemented

- Child units and separate library compilation (multiple files in one
  invocation are supported as a convenience; standard Ada separate
  compilation is not modelled).
- Full visibility rules for `use` (ambiguity detection, local hiding,
  `use type`) are approximated by last-import-wins.
- Package `private` sections are parsed but their visibility is not enforced.
- Generic units and formal packages.
- Tasking, protected objects, rendezvous.
- Access types, allocators, controlled types.
- Tagged types, interfaces, class-wide programming.
- Exceptions, `raise`, `begin ... exception ... end`.
- Full Ada 2022 expression syntax (conditional expressions, quantified
  expressions, delta aggregates, target names `@`).
- Wide/wide-wide characters and strings; source is treated as byte strings.
- Named array aggregate choices such as `(2 => X, others => Y)`; record named
  aggregates and positional aggregates are supported.
- `Ada.Text_IO` input, files, and the full runtime library.

These are tracked in the roadmap. The guiding rule is that an unsupported
construct must fail clearly, not be approximated silently.
