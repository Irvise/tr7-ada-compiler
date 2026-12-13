# Architecture

This document describes the intended design of `tr7-ada`: an R7RS-small
Scheme compiler that emits Ada source code buildable with GNAT.

## Constraints

1. **The compiler is written in pure R7RS-small Scheme.** Only standard
   libraries (`scheme base`, `scheme read`, `scheme write`, `scheme file`,
   `scheme process-context`, ...) may be used, so the compiler can run on
   TR7 and on any other conforming R7RS implementation.
2. **TR7 is the reference host.** `third_party/tr7` provides the `tr7i`
   interpreter used to run the compiler and the reference semantics used by
   the test suite.
3. **The target is Ada + GNAT.** Generated code must compile with a recent
   GNAT (Ada 2012 or later) without implementation-specific extensions.

## Proposed pipeline

```
 Scheme source (.sld/.scm)
        |
        v
   read (datum)  ->  syntax expansion  ->  core forms
        |                                     |
        |                                     v
        |                          simplification / assignment conversion
        |                                     |
        |                                     v
        |                          closure conversion / CPS or ANF
        |                                     |
        |                                     v
        |                          Ada code generation + runtime calls
        v
 Ada packages (.ads/.adb) + runtime library -> gprbuild -> executable
```

### Front end

- **Reader:** initially delegate to the host's `read`; later a standalone
  reader may be added for precise source locations.
- **Expansion:** implement R7RS `define-syntax`, `syntax-rules`, `let-syntax`,
  and `letrec-syntax` with hygiene. The expander produces a small core
  language rather than expanding directly to Ada.
- **Core language:** a minimal set of forms (lambda, quote, if, set!, begin,
  application, define, and library/import forms) plus derived forms lowered
  during expansion.

### Middle end

- **Assignment conversion:** rewrite mutable variables into boxes where
  needed to keep closures correct.
- **Closure conversion:** make lexical environments explicit (flat closures
  or linked frames).
- **Simplification:** constant folding, dead-code elimination, and inlining
  of primitives, as needed before code generation.
- **Representation choice:** ANF or CPS as the intermediate representation;
  decide after the first end-to-end prototype.

### Back end

- Emit one Ada package per Scheme library, with `.ads` specs for exported
  bindings and `.adb` bodies for definitions.
- Map Scheme procedures to Ada subprograms or closure records, depending on
  whether they capture an environment.
- Map tail calls to loops or explicit trampolines where the Ada profile
  permits; document the limits of proper tail recursion.
- Provide a runtime package (`Tr7_Ada.Runtime`) that generated code links
  against.

## Runtime model

The runtime is the largest part of the project. A first cut can be simple
and correct, then optimized:

- **Values:** a tagged variant record or a class-wide hierarchy for
  booleans, numbers, characters, pairs, strings, vectors, symbols,
  procedures, ports, and records.
- **Numbers:** start with fixnums and flonums; add exact rationals and
  bignums later if full R7RS numeric-tower conformance is required.
- **Memory:** arena allocation per compilation unit or a mark-and-sweep
  collector. Final choice depends on whether generated programs need
  long-running interactive behavior.
- **Multiple values:** `values`/`call-with-values` need an explicit
  representation in the runtime.
- **Dynamic features:** `eval`, `dynamic-wind`, `call/cc`, and ports may be
  deferred; document which R7RS features are supported in each milestone.
- **Exceptions:** map `raise`/`guard` onto Ada exceptions where practical,
  with a Scheme condition object carried in the exception occurrence.

## Testing strategy

1. **Differential testing:** run a test program on `tr7i` and on its
   GNAT-compiled Ada translation; compare output and exit status.
2. **Golden tests:** stable generated Ada output for small inputs, to catch
   unintended codegen changes.
3. **R7RS-small conformance:** adapt the standard test suites and record
   unsupported features explicitly.
4. **Bootstrap checks:** the compiler must keep running on TR7 after each
   change; a second R7RS host can be used to guard against accidental TR7
   dependencies.

## Open questions

- Exact numeric-tower coverage and the resulting runtime size.
- Whether to target Ada 2012 only or require Ada 2022 features.
- Full continuations: CPS translation, heap-allocated stacks, or a limited
  `call/cc` (escaping continuations only).
- Library/import resolution and separate compilation model for `.sld` files.
- Garbage collection strategy and its interaction with Ada tasking.
