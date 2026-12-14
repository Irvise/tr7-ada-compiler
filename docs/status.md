# Status and verification

As of the current commit, the product is a working bootstrap Ada
2022 compiler/interpreter in pure R7RS Scheme on TR7.

## Reproduce

```sh
make host
make test
```

`make test` runs every program under GNAT and under `tr7-ada`, comparing
stdout and exit status. GNAT is used only as an oracle.

Latest result:

```
62 passed, 0 failed, 0 skipped
```

Covered by the differential suite:

| Test | Exercises |
| ---- | --------- |
| `hello` | context clauses, `Put_Line` |
| `factorial` | recursion, functions, `if`, `for`, `'Image` |
| `features` | arrays, records, enums, strings, slices, `case`, reverse loops, `in out`, nested calls |
| `numeric` | floats, conversions, `mod`/`rem`, booleans, chars, `'Pos`/`'Val`/`'Succ`/`'Pred`, defaults, named arguments, subtype attributes |
| `loops` | `while`, plain `loop`/`exit`, `declare` blocks, constants, array element assignment |
| `nested` | nested functions, captured variables, mutual recursion, forward declarations |
| `alias` | `in out` aliasing of an array element |
| `control` | `elsif`, `and then`/`or else`, `New_Line`, array updates |
| `literals` | based literals, doubled-quote strings, apostrophe character |
| `aggregates` | `others` array and record aggregates |
| `enumloop` | enumeration ranges with and without `reverse` |
| `strmut` | string element assignment |
| `text_io_put` | `Ada.Integer_Text_IO.Put` width matching GNAT |
| `if_expression` | Ada conditional expressions |
| `pkg-demo` | package spec/body, package state, qualified names, package subprograms |
| `pkg-use` | `use Pkg;` unqualified visibility |
| `pkg-multi` | two dependent packages, body completion through a forward declaration |
| `pkg-var` | assignment to a package-qualified variable |
| `pkg-contextuse` | `with`/`use` context clauses on a package body |
| `pkg-nesteduse` | `use` inside a `declare` block |
| `regressions/*` | case ranges, based literals, bare return, record `others`, aggregate arguments, empty strings, enum subtypes, Boolean/Character ranges, exponent precedence |
| `exceptions`, `exception_reraise`, `catch_constraint`, `catch_index` | user exceptions, messages, handlers, re-raise, nested blocks, catchable constraint/index errors |
| `for_of`, `record_defaults`, `character_enum`, `character_enum_compare`, `qualified_expression`, `membership`, `derived_enum_conversion` | Ada 2012 array iteration, record defaults, character enums, qualified expressions, membership tests, derived enum conversions |
| ACATS `c34005a` | unconstrained array types, array subtype/object constraints, slices, array concatenation, package-local arrays |
| `access_discriminants` | access types, allocators, implicit dereference, discriminated records with variant parts, private full views |
| `derived_returns` | derived subprogram defaults, subprogram renaming, extended return statements |
| `operator_names` | operator-symbol declarations, unary/binary operator calls, generic scalar instantiation |
| `generic_package` | generic package spec instantiation, formal scalar/enumeration types, dependent subtypes |
| `tagged_dispatch` | tagged records, type extensions, extension aggregates, class-wide values |
| `array_defaults` | Default_Value/Default_Component_Value, box defaults and choice aggregates |
| `task_entry` | task declarations/bodies, entries, accept statements and in-out parameters |
| `select_family` | select alternatives, entry families, accept/terminate, task coroutine resumption |
| `controlled_finalize` | Ada.Finalization, controlled package objects and finalization |
| `controlled_assignment` | controlled Initialize/Adjust/Finalize on declaration and assignment |
| `controlled_scope` | per-scope controlled finalization at block exit |
| `abstract_dispatch` | abstract tagged types, abstract primitives, overrides and derived dispatch |
| `interface_dispatch` | interface declarations, multiple inheritance and class-wide interface dispatch |
| `task_interface` | task interfaces, interface-derived tasks, Callable/Terminated and abort |
| Child units | child package specs/bodies, parent visibility, package renaming, access-to-subprogram |
| `errors/*` | constant components, character/float subtype violations, string length changes, uncaught `raise`, loop-variable assignment, undeclared names must fail |

## Not yet verified

Full tasking/rendezvous semantics, advanced generic contracts, child units,
controlled types, full tagged dispatch and most of the predefined library
are not implemented. See `docs/compiler.md`.

ACATS is vendored as `third_party/acats`. The current bootstrap passes a
first small set of official tests (run `make acats`):

```
c34001a  c34001c  c34001d  c34001f  c34002a  c34002c
c34003a  c34003c  c34004a  c34004c  c34005a  c34005c
c34005d  c34005f  c34005g  c34005i  c34005j  c34005l
c34005m  c34005o  c34005p  c34005r  c34005s  c34005u
c34005v  c34006a  c34007a  c34007d  c34007f  c34007g
c34007i  c34007j  c34007m  c34007p  c34007r  c34007s
c34007u  c34007v  c34009d  c34009f  c34009g  c34009j
c34009l  c34012a  c34014a  c34014c  c34014e  c34014g
c34014h  c34014n  c34014p  c34014r  c34014t  c34014u
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c392005  c393007  c394001  c394002  c394003
c3a0011  c431001  c431002  c433002  c433003  c433004
c433005  c433006  c760002  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c393007  c394001  c394002  c394003  c3a0011
c431001  c431002  c433002  c433003  c433004  c433005
c433006  c760002  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c393007  c394001  c394002  c394003  c3a0011
c431001  c431002  c433002  c433003  c433004  c433005
c433006  c760002  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c393007  c394001  c394002  c394003  c431001
c431002  c433002  c433003  c433004  c433005  c433006
c760002  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c393007  c394002  c394003  c431001  c431002
c433002  c433003  c433004  c433005  c433006  c760002
c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c393007  c431001  c431002  c433002  c433003
c433004  c433005  c433006  c760002  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c431001  c431002  c433002  c433003  c433004
c433005  c433006  c760002  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c431001  c431002  c433002  c433003  c433004
c433005  c433006  c761001
c34018a  c35003a  c35003b  c35003d  c37402a  c37403a
c38102d  c431001  c431002  c433002  c433003  c433004
c433005  c433006
c35003a  c35003b  c35003d  c37402a  c37403a  c38102d
c431001  c431002  c433002  c433003  c433004  c433005
c433006
c35003a  c35003b  c35003d  c431001  c431002  c433002
c433003  c433004  c433005  c433006
c35003a  c35003b  c35003d  c431001  c431002  c433002
c433002  c433003  c433003  c433004  c433004  c433005
c433005  c433006  c433006
c35003a  c35003b  c35003d  c431001  c431002  c433002
c433003  c433004  c433005  c433006
c35003a  c35003b  c35003d  c431001  c431002
c35003a  c35003b  c35003d
```

These cover derived enumeration/Boolean/integer types, base-type ranges,
`'First`/`'Last`/`'Base`/`'Val`/`'Value`/`'Width`, qualification and
membership. `tests/acats/passing.txt` is the expected-pass list; see
`tests/acats/README.md` for the workflow.
