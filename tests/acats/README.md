# ACATS

The [Ada Conformity Assessment Test Suite](https://www.adaic.org/ada-resources/acats/)
is the reference conformance suite for Ada compilers. Passing ACATS is the
long-term target for `tr7-ada`, but the current bootstrap subset is far from
ACATS-complete (no tasking, generics, access types, exceptions, or the full
predefined library).

## Current state

ACATS is vendored as the `third_party/acats` submodule, using the
GCC-customised mirror <https://github.com/simonjwright/ACATS>. The official
ACAA baseline is linked from `docs/references.md`.

`tools/run-acats.sh` copies all files for a test prefix into a temporary
directory and runs `tr7-ada` on them. It does not use GNAT to execute the
test; GNAT may be used separately to confirm expected behaviour.

```sh
make acats                       # run tests/acats/passing.txt
tools/run-acats.sh c32001a       # run one test prefix
ACATS_DIR=/path/to/acats tools/run-acats.sh c3a0010
```

A minimal `Report` support package is provided under
`tests/acats/support/`; the runner copies it into each test directory. Many
ACATS tests still use features outside the supported subset, so expect early
failures. A test is only meaningful once `docs/compiler.md` lists the features
it needs. For example, `tools/run-acats.sh c32001a` currently stops at a
constrained enumeration object initialisation.

Known passes are tracked in `tests/acats/passing.txt`:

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

## Roadmap to ACATS

1. Static name/type resolution (`--check` beyond structure).
2. Packages, child units and separate compilation.
3. Discriminated records, controlled and tagged types.
4. Exceptions (`raise`, handlers, propagated exceptions).
5. Generics and formal packages.
6. Tasking and protected objects.
7. The full predefined environment (`Ada.*` library).
8. Then run ACATS by category and triage failures.
