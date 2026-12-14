# ACATS

The [Ada Conformity Assessment Test Suite](https://www.adaic.org/ada-resources/acats/)
is the reference conformance suite for Ada compilers. Passing ACATS is the
long-term target for `tr7-ada`. The current bootstrap implements a broad
Ada subset (packages, generics, access types, exceptions, tagged/protected
types and cooperative tasking) but remains far from ACATS-complete, especially
in the predefined library and in full legality checking.

## Current state

ACATS is vendored as the `third_party/acats` submodule, using the
GCC-customised mirror <https://github.com/simonjwright/ACATS>. The official
ACAA baseline is linked from `docs/references.md`.

`tools/run-acats.sh` copies the recognised source/support files (`.ada`,
`.a`, `.ads`, `.adb`, `.am` plus `Report` and the foundation packages used by
the passing set) for a test prefix into a temporary directory and runs
`tr7-ada` on them. It does not use GNAT to execute the
test; GNAT may be used separately to confirm expected behaviour.

```sh
make acats                       # run tests/acats/passing.txt
tools/run-acats.sh c32001a       # run one test prefix
ACATS_DIR=/path/to/acats tools/run-acats.sh c3a0010
```

A minimal `Report` support package and selected ACATS foundation packages are
provided under `tests/acats/support/`. Many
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
c38102d  c38108d  c390001  c390002  c390003  c39006c
c392005  c392d02  c392d03  c393007  c394001  c394002
c394003  c3a0011  c3a0012  c431001  c431002  c433002
c433003  c433004  c433005  c433006  c760002  c761001
c940002  c940006  c940011  c940012  c940015  cxa3001
cxa3002  cxa3003  cxa3004  cxa3005  cxa3006  cxa3007
cxa3008  cxa4001  cxa4002  cxa4003  cxa4004  cxa4005
cxa4006  cxa4007  cxa4008  cxa4009  cxa4010  cxa4011
cxa4012  cxa4013  cxa4014  cxa4015  cxa4016  cxa4017
cxa4018  cxa4019  cxa4020  cxa4021  cxa4022  cxa4023
cxa4024  cxa4025  cxa4026  cxa4027  cxa4028  cxa4029
cxa4030  cxa4031  cxa4032  cxa4033  cxa4035  cxa4036
cxa4037  cxa4038  cxa4039  cxa5016  cxaa001  cxaa002
cxaa003  cxaa004  cxaa005  cxaa006  cxaa007  cxaa008
cxaa009  cxaa010  cxf3a01  cxf3a02  cxf3a03  cxf3a04
cxf3a05  cxf3a06  cxf3a07  cxf3a08  cxg1001  cxg1004
```

## Roadmap to ACATS

1. Static name/type resolution and legality checking (`--check` beyond
   structure).
2. True separate compilation and library-file dependency management.
3. Remaining controlled/tagged dispatch edge cases.
4. Generic formal objects/subprograms/packages.
5. Genuinely concurrent tasking and protected objects.
6. The full predefined environment (`Ada.*` library), including host
   filesystem I/O.
7. Run ACATS by category and triage remaining failures.
