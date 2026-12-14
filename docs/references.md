# References

These are the specifications and sources used to design the compiler. The
repository keeps notes here so the rationale is available later.

## R7RS-small

- R7RS-small specification: <https://small.r7rs.org/attachment/r7rs.pdf>
- A copy ships with TR7: `third_party/tr7/r7rs.pdf`
- Standard libraries used while bootstrapping:
  - `(scheme base)`, `(scheme read)`, `(scheme write)`, `(scheme file)`,
    `(scheme process-context)`

## Ada 2022

- Annotated Ada Reference Manual (AARM), Ada 2022 edition:
  <https://www.adaic.org/resources/add_content/standards/22rm/html/RM-TOC.html>
- Ada 2022 rationale:
  <https://www.adaic.org/resources/add_content/standards/22rm/html/RATOC.html>
- GNAT documentation: <https://gcc.gnu.org/onlinedocs/gnat_ugn/>
- Ada 2022 `declare` expressions are used to compile Scheme `begin` sequences
  into a single Ada expression.

## ACATS

- Ada Conformity Assessment Test Suite:
  <https://www.adaic.org/ada-resources/acats/>
- The suite is vendored under `third_party/acats`; `tests/acats/README.md` documents the
  intended partial-run workflow.

## TR7

- Source: <https://gitlab.com/jobol/tr7>
- Documentation: <https://jobol.gitlab.io/tr7/>
- Vendored at `third_party/tr7`; see `docs/notes/tr7-findings.md` for the
  behaviours the compiler depends on.

## Design notes

- `docs/architecture.md` describes the intended pipeline.
- `docs/compiler.md` describes the implemented subset and code generation.
