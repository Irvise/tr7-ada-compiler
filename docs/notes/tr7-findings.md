# Findings, tips and fixes

This file records practical findings about TR7, GNAT and Ada parsing so future
work does not repeat the same mistakes.

## TR7 invocation and `command-line`

- `tr7i file.scm arg1 arg2` does **not** expose extra arguments to
  `(command-line)`; it only reports the script path (and exits with status 1 in
  that mode).
- Use `-1` to pass arguments:

  ```sh
  build/tr7i -1 src/ada.scm input.adb
  ```

  `(command-line)` then returns `(src/ada.scm input.adb)`.
- `tr7i -c '<expressions>' args...` puts the raw command text and extra
  arguments into `(command-line)`; it is not suitable as a compiler driver.

## TR7 library environment

- Library resolution uses `TR7_LIB_PATH`. `tools/tr7-ada` sets it to
  `src:third_party/tr7/tr7libs` so local `.sld` modules and TR7's bundled
  libraries are both visible.
- SRFI library names in this TR7 version are **not** the usual numeric names.
  SRFI 1 is `(srfi lists-1)` and SRFI 69 is
  `(srfi basic-hash-tables-69)`. Check `third_party/tr7/tr7libs/srfi/*.sld`
  before importing a SRFI.
- `(scheme base)` lacks several common R7RS/SRFI procedures:
  - `filter`, `fold`, `fold-left` are not provided; use SRFI 1 or local loops.
  - Only two-level selectors are built in (`caar`, `cadr`, `cdar`, `cddr`).
    `caddr`, `cadddr`, `cdddr` and `cddddr` are **not** bound, which is easy to
    forget. `src/tr7-ada/util.sld` defines and exports them.
  - `exact->inexact` is unbound; use `inexact` instead.
  - `char-alphanumeric?` is unbound. Use
    `(or (char-alphabetic? c) (digit-char? c))`.
  - `with-output-to-string` is missing; use `open-output-string` /
    `get-output-string`.
- `call-with-input-file` returns an undefined value in TR7 2.0.20. Do not use
  its return value; open the port explicitly and close it yourself.

## Performance notes

- TR7 strings are UTF-8 and `string-ref`/`substring` locate the character
  offset by scanning from the start of the string, so indexing a string in a
  loop is quadratic. The lexer converts the source to a character vector once
  and uses `vector-ref`/`vector->string` for fast linear-time scanning.
- Compiling the interpreter library is the dominant cost of run-mode startup;
  keeping the parser-only driver free of that import makes `--check`/`--ast`/
  `--tokens` start in milliseconds.
- Predefined character sets and mappings are large (up to 65,536 entries);
  building them with range fills and copying a cached identity-mapping
  template avoids tens of megabytes of temporary allocation per run.

## Error reporting

- TR7 `guard` gives an error object. `(error-object-message e)` is concise;
  printing the raw error record can include whole environments and produced
  multi-megabyte messages (and a crash) during development.
- `src/tr7-ada/cli.sld` prints a short message for TR7 errors and a
  `line:column: message` form for our own `ada-error` objects.

## Semantic environment pitfalls

- Frames are alists that grow by prepending. When mirroring a package frame
  into the global environment, or importing members for `use Pkg;`, iterate
  the source alist **oldest first** (i.e. `reverse`), otherwise a spec's
  forward declaration is prepended after the body and shadows it.
- Function results need their declared type when evaluating `return`, because
  record/array aggregates have no type of their own. The interpreter keeps
  `*return-type*` dynamically around each call; it must be saved and restored
  for nested calls.
- `symbol-append` must accept both symbols and strings: type names are symbols
  but dotted package names are built with a `"."` string separator.
- Package tests must pass every source file to the compiler; specs are
  elaborated before bodies regardless of argument order.
- Forward declarations are completed by mutating the existing procedure
  object, not by shadowing it. This is what makes a package body visible
  through another package's `use` import, which captured the forward closure
  earlier.

## Lexer pitfalls

- Character literals and attribute ticks collide. Correct rule: at `'`, look
  two characters ahead; if the character two positions ahead is `'`, the
  token is a character literal (`'A'`, and `'''` for apostrophe); otherwise it
  is an attribute tick (`Integer'Image`). An earlier version compared the
  *next* character to `'`, so all character literals became ticks.
- Attribute names can be reserved words: `'Range`, `'Length`, `'First` and
  `'Last` are keys in Ada's keyword set. The parser must accept keywords after
  the tick, not only `ident` tokens.
- Ada string literals escape quotes by doubling them (`"a""b"`), unlike Ada
  character literals which have no escapes.
- Numeric literals need to strip underscores and support based forms such as
  `16#FF#` and `2#1010#e3`.

## Parser pitfalls

- Record aggregates begin with `Name => Value`. The first association must be
  parsed specially; treating the first expression as positional and expecting
  a comma produces "expected ',' or ')' in aggregate".
- Argument lists contain ranges for slices (`S (1 .. 3)`), so the argument
  association parser must parse range expressions, not only ordinary
  expressions.
- A bare procedure call statement (`New_Line;`) is syntactically just a name;
  wrap name/select call statements in a zero-argument application.
- `for I in reverse 1 .. 3` iterates from 3 down to 1. The range is still valid
  when `low <= high`; only the starting point and step change. An early version
  incorrectly rejected reversed loops.
- Subtype AST accessors are easy to get wrong: with
  `(subtype-decl name base low high)`, low is `(cadddr decl)` and high is
  `(car (cddddr decl))`.
- Type names are scoped separately from objects and subprograms in Ada; the
  interpreter keeps three namespaces per frame.

## Ada/GNAT details

- GNAT's default `Integer` is 32-bit:
  `Integer'First = -2147483648`, `Integer'Last = 2147483647`. The interpreter
  uses those bounds even though Scheme integers are wider.
- `Integer'Image (5)` is `" 5"` (leading space); negative values have no
  leading space. `Boolean'Image` is `TRUE`/`FALSE`, enumeration images are
  upper-case, and `Float'Image (1.5)` is `" 1.50000E+00"` (six significant
  digits).
- `Ada.Integer_Text_IO` has `Put`, not `Put_Line`; `Put_Line` belongs to
  `Ada.Text_IO` (for strings).
- `gprbuild` is not installed in this environment; `gnatmake -gnat2022` is.
  The test runner uses `gnatmake` as a differential oracle only.
- Ada is case-insensitive. The interpreter never maps Scheme identifiers
  directly to Ada identifiers, so this only matters for source-level lookup.

## Bugs found in review and their lessons

- **Case ranges** were parsed with `parse-range-expression` but then checked
  for a second `..`, so the range was stored as an ordinary choice. Parse a
  range once and classify it immediately.
- **Duplicate `**`/unary precedence:** unary minus must apply to the result of
  exponentiation (`-2 ** 2` is `-4`). Parse unary operands through the
  exponentiation level, not vice versa.
- **Based literals:** the exponent byte position was referenced as `(pos)`
  instead of `pos`, and an added closing parenthesis closed the `cond` early,
  so the ordinary-decimal branch ran after the based branch. Keep the `cond`
  clause depth balanced; a stray close is hard to see in a large `cond`.
- **Package lvalues:** reads used `eval-select`'s dotted lookup but writes did
  not. Reuse the same dotted-object lookup for lvalues.
- **Constant components:** component locations were always mutable. Mutability
  must be inherited from the base object's location.
- **`others` aggregates:** record `others` filled every component, not only the
  unused ones. Track used positions explicitly.
- **String bounds:** a string type's lower bound is an index bound, not a
  minimum length. Initialised string objects are constrained to their initial
  length; type checks must compare the exact length.
- **TR7 selectors:** `list-ref` does **not** accept vectors in TR7; use
  `vector-ref`. This bit the character-name table.
- **Test runner:** using `set --` inside a loop over test arguments clobbers
  the loop's positional parameters; use `find`/variables instead.

## Testing

- Always compare against GNAT when adding a feature: GNAT catches semantic
  mistakes in the test itself, and output differences (images, leading spaces)
  are easy to miss.
- `tools/run-tests.sh` runs each program under GNAT and under `tr7-ada`, then
  compares stdout and exit status. `make test` covers `tests/cases`,
  `tests/regressions`, `examples`, negative `tests/errors`, and multi-unit
  `tests/packages` tests.
