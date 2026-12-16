# Performance review

Checkpoint reviewed: `b59743c` (Text_IO Unbounded_IO/Bounded_IO support,
301 differential tests and 1092 curated ACATS tests passing before the
performance pass).

## Measurements

Measurements were taken on the project Linux host with `/usr/bin/time -f
'%e s %M KB'` and `tools/tr7-ada`.  They include TR7 startup.

| Workload | Before pass | After pass |
|---|---:|---:|
| `examples/hello.adb` | ~3.74 s, 231 MB | ~3.02 s, 234 MB |
| 200k-iteration arithmetic loop | ~8.4 s, 1.23 GB | ~5.7 s, 1.21 GB |
| 100k-iteration `null` loop | ~3.8 s, 364 MB | ~3.2 s, 336 MB |
| Interpreter library load only | ~3.5 s, 105 MB | ~2.7 s, 105 MB |
| Front-end `--check` only | ~0.09 s, 42 MB | ~0.07 s, 44 MB |

Timings vary with parallel test load and host caching.  Peak RSS is dominated
by TR7's arena/segment high-water behavior and does not shrink after garbage
collection.

## Findings

1. **Startup cost is dominated by interpreting the Scheme libraries.**
   Loading `(tr7-ada interpreter)` accounts for most of the ~3 s process
   startup.  The front-end-only path (`--check`/`--ast`) avoids the interpreter
   and stays under 0.1 s.  `make-global-environment` then adds roughly 120 MB
   by constructing package frames and mirrored qualified bindings.
2. **Name lookup scanned large alists repeatedly.**  Every identifier/operator
   resolution in the global environment and package frames used linear `assq`
   scans.  Large frames also accumulated duplicate bindings when overloaded
   procedures were combined.
3. **Hot-path type inference ran for every arithmetic expression.**  Calendar
   operator dispatch inferred operand types for all `+`/`-` expressions, and
   modular wrapping inferred operand types even when the expected type was a
   plain non-modular scalar.
4. **Loop/assignment execution had avoidable allocation and call overhead.**
   `execute-statements` allocated a recursive closure per invocation, scalar
   assignments ran the full record/array/container/discriminant pipeline, and
   every integer `for` loop iterated through helper closures.
5. **Several list-building loops were quadratic.**  Procedure lookup and
   `all-procedures-named` repeatedly appended to the end of an accumulated list,
   and frame updates rebuilt slots through append/filter loops.
6. **TR7 high-water memory scales with temporary allocation rate.**  Small hot
   loops allocate enough transient Scheme objects to grow the TR7 arena to its
   segment cap even though live data is small.

## Improvements applied

- Added lazy per-frame hash indexes (SRFI 69) for frames larger than 12 entries,
  with incremental count maintenance and cache invalidation on every frame-slot
  update.  Small frames keep the low-overhead alist representation.
- Fixed overload combination to replace the existing frame entry instead of
  leaving duplicate names; hash-index construction also preserves first/newest
  binding semantics for legacy duplicates.
- Eliminated repeated quadratic `append` accumulation in `lookup-proc`,
  `all-procedures-named`, and frame-slot rebuilding.
- Replaced hot `assq` frame lookups in interpreter name/operator paths with
  `frame-lookup-entry`.
- Skipped calendar operator type inference for plain scalar expected results and
  skipped modular inference when the expected scalar type is non-modular.
- Specialized simple integer `for` loops over fixed integer bounds and replaced
  `execute-statements`' per-call closure with a direct tail-recursive loop.
- Added a scalar assignment fast path that avoids record/array/container
  machinery and target-name guards when the RHS contains no `@`.

## Remaining opportunities

- Avoid eagerly mirroring every predefined package member into the global
  environment; resolve qualified names through package frames on demand or keep
  a shared index.  This is the largest startup-memory opportunity (~120 MB).
- Split rarely used predefined packages into lazily loaded modules so small
  programs do not interpret all ~36k lines of runtime Scheme.
- Cache type-inference results for expression ASTs and add fast paths for
  simple scalar binary expressions/loop variable updates.
- Reduce per-expression `guard` and location-wrapper allocations in the hottest
  statement/expression paths; measure with TR7 GC counters and per-phase timers.
- Add a benchmark driver that reports wall time, live cell count, and GC count
  separately from process RSS so allocations are distinguished from TR7 arena
  high-water growth.
