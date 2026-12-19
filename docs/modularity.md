# Modularity and package-splitting rules

These rules keep the pure-Scheme compiler maintainable as the supported Ada
subset grows. They apply to runtime/helper libraries under `src/tr7-ada/`.

## 1. Depend downward, compose upward

- Leaf libraries own one cohesive concern and must not import the evaluator
  facade or a higher-level library that would create a cycle.
- Public facades (`interpreter`, `containers`, `simple-packages`, `parser`)
  compose leaf/family libraries and preserve the existing public exports.
- Existing import sites should keep working through the facade when modules are
  split internally.

## 2. Split major packages by Ada package family

- Large libraries are divided by Ada package family or implementation family,
  not by arbitrary source line count. Examples:
  - `simple-packages` facade over `packages-time`, `packages-system`, and
    `packages-tasking-meta`;
  - `containers` facade over `container-sequences`, `container-maps`,
    `container-sets`, `container-keys`, `container-trees`, `container-queues`,
    and `container-holders`;
  - `checks` facade over `checks-core`, `checks-scope`, and
    `checks-legality`;
  - `strings` facade over `strings-core`, `strings-characters`,
    `strings-unbounded`, and `strings-fixed`.
- A family module owns its registry, AST operations, installer and operation
  dispatch (`try-execute-<family>-...-op`). The facade composes dispatchers and
  handles only cross-family coordination.
- Family modules should export the smallest surface needed by sibling modules,
  the facade, and documented callers. Do not export internals merely because
  they are defined in the same file.

## 3. Keep a shared core when there is a real shared contract

- Extract shared infrastructure only when at least two independent consumers
  use the same contract and no single family owns it. Good shared cores are
  `util`, `state`, `values`, `types`, `env`, `runtime-values`,
  `container-support`, and `hooks`.
- Shared cores contain callbacks, metadata accessors, registries lookup,
  comparisons, tamper checks and packaging helpers. They must not accumulate
  family-specific operations just to avoid imports.
- Family-specific rules stay in the family module. If a helper needs symbols
  from two families, keep it in the facade or introduce an explicit minimal
  callback hook rather than creating a dependency cycle.

## 4. Standard callback/hook contract

Leaf modules that need evaluator services use `(tr7-ada hooks)`:

- Create private hook objects with `(make-hook "<module> <purpose>")`.
- Keep hook objects private (`*<module>-<name>-hook*`).
- Export one setter for the module's hook group, named
  `set-<module>-hooks!` (or `set-<purpose>-hook!` for a single independent
  callback that must be installed separately). Setters call `hook-set!`.
- Invoke callbacks only through `hook-invoke`; use `hook-installed?` for
  genuinely optional callbacks. A required missing hook raises an explicit
  internal error.
- The interpreter installs hooks once at the boundary between the evaluator
  and leaf libraries. Leaf libraries must not capture evaluator internals
  directly or call GNAT.
- Facades must import a hook owner before any module that installs hooks into
  it during load. A module that calls `set-...-hooks!` must not be imported
  before the module that defines those hooks.

## 5. Cross-family dispatch and shared surface

- Each family dispatcher returns `#f` when an operation is not owned by that
  family and `(cons #t result)` when handled. The facade tries dispatchers in
  order and raises the unsupported-operation diagnostic only if none matches.
- Shared container indices, iteration tokens, metadata helpers and reference
  accessors live in `container-support`; family modules keep their own type
  constructors, operations and installers.
- Prefer a small number of explicit utility functions in the shared core over
  duplicated helper copies in each family.

## 6. Verification rule

Any structural change must preserve behavior:

- Run the full GNAT-differential suite (`tools/run-tests.sh`).
- Run focused ACATS covering the touched subsystem, then the full curated
  ACATS list before committing.
- Keep the working tree clean and document structural moves in
  `docs/design-log.md` and `docs/architecture.md`.
