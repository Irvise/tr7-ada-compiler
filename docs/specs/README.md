# Specifications

The compiler is developed against these documents. This index records where
to find them and which parts have been consulted.

## R7RS-small (implementation language)

- The specification ships with TR7: `third_party/tr7/r7rs.pdf`.
- Online: <https://small.r7rs.org/attachment/r7rs.pdf>
- Libraries used by the compiler: `(scheme base)`, `(scheme char)`,
  `(scheme write)`, `(scheme file)`, `(scheme inexact)`, `(scheme load)`,
  `(scheme process-context)`, and `(srfi 69)`.
- TR7's bundled SRFIs live in `third_party/tr7/tr7libs/srfi/`; see
  `docs/references.md` and `docs/notes/tr7-findings.md` for the versions used.

## Ada 2022 (compiled language)

- Annotated Ada Reference Manual, Ada 2022:
  <https://www.adaic.org/resources/add_content/standards/22rm/html/RM-TOC.html>
- Ada 2022 rationale:
  <https://www.adaic.org/resources/add_content/standards/22rm/html/RATOC.html>
- Sections consulted so far:
  - names, lexical elements, and source encoding;
  - declarations and types (scalar, array, record, subtype);
  - expressions, statements, subprograms;
  - packages and compilation units;
  - predefined environment and `Ada.Text_IO` image formats.
- GNAT 16.2.1 is the reference implementation used by the differential tests.

## TR7

- Source: <https://gitlab.com/jobol/tr7> (vendored under `third_party/tr7`).
- Documentation: <https://jobol.gitlab.io/tr7/>
- Practical notes: `docs/notes/tr7-findings.md`.

## Repository documentation

- `docs/architecture.md` -- pipeline and components.
- `docs/compiler.md` -- supported Ada subset and limitations.
- `docs/design-log.md` -- decisions and trade-offs.
- `docs/references.md` -- external links.
