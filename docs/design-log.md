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
