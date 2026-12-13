# tr7-ada

A pure R7RS-small Scheme compiler targeting Ada.

The compiler is written in portable R7RS Scheme and runs on
[TR7](https://gitlab.com/jobol/tr7), a tiny embeddable R7RS interpreter.
It translates Scheme programs into Ada 2012 source code plus a small runtime
library, both of which build with GNAT.

> **Status:** early scaffolding. The repository currently contains the TR7
> host and the design notes; the compiler itself is not implemented yet.

## Goal

- **Input:** R7RS-small programs (`.sld` libraries and `.scm` programs).
- **Host:** TR7, vendored under `third_party/tr7`, used to run the compiler.
- **Output:** portable Ada packages that compile with GNAT and link against
  the generated runtime support library.
- **Portability:** the compiler sources use only R7RS-small standard
  libraries, so they are not tied to TR7 internals.

See [`docs/architecture.md`](docs/architecture.md) for the proposed compiler
pipeline, runtime model, and roadmap.

## Repository layout

| Path                | Purpose                                              |
| ------------------- | ---------------------------------------------------- |
| `third_party/tr7/`  | TR7 submodule (Scheme host interpreter)              |
| `docs/`             | Architecture and design notes                        |
| `src/`              | Compiler sources (planned, R7RS Scheme)              |
| `tests/`            | Conformance and golden tests (planned)               |

## Getting the sources

```sh
git clone --recurse-submodules <repository-url> tr7-ada
cd tr7-ada
```

If you already cloned without submodules:

```sh
git submodule update --init --recursive
```

The submodule tracks TR7's `v2` branch, which is the upstream default branch.
TR7 has no `master` branch.

## Building the host

Requirements: a C compiler, `make`, and GNAT (for the compiler output).

```sh
make host        # builds build/tr7i from the TR7 submodule
make check-host  # smoke-tests the host
```

Run a Scheme file with the host:

```sh
build/tr7i path/to/program.scm
```

## Roadmap

- [ ] Bootstrap the compiler pipeline in R7RS Scheme
- [ ] Reader and syntax expansion (`syntax-rules` hygiene)
- [ ] Core language and middle-end passes
- [ ] Ada code generator
- [ ] Ada runtime support library (values, pairs, strings, closures, GC)
- [ ] R7RS-small test suite executed through both TR7 and GNAT-built binaries
- [ ] Self-hosting checks and documentation

## License

Not yet chosen. TR7 itself is distributed under a BSD-0-Clause-style license;
see `third_party/tr7/COPYING`.
