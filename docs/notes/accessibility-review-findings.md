# Accessibility review findings

Reviewed commit: `addfe43` (`Enforce runtime accessibility checks on general
access conversions`).

Baseline at the time of review: working tree clean, `make host`, `make JOBS=8
test` (242 passed), and `make JOBS=8 acats` (1005 passed) all succeed. The
issues below are not covered by the current differential or ACATS tests.

Each reproducer was compiled with `gnatmake -q -gnat2022 <file>.adb` and run
under both GNAT and `tools/tr7-ada`; the observed stdout differs. These are
conformance bugs in the new accessibility machinery, not merely unimplemented
syntax.

## 1. `'Access` loses accessibility for derived object locations

Severity: high. A required runtime `Program_Error` check is skipped for common
`Component'Access` and `Array_Element'Access` cases.

Relevant code:

- `src/tr7-ada/interpreter.sld`: active `'Access` attribute handling around
  `eval-attribute` (`make-access-value #f object-location
  (location-accessibility object-location)`).
- `src/tr7-ada/interpreter.sld`: `location-of-object` creates synthetic
  locations for record fields and indexed/sliced/string elements with only an
  identity argument; `array-lvalue`, `string-lvalue`, and related paths also
  create locations without accessibility metadata.
- `src/tr7-ada/values.sld`: `make-location` takes identity as the first optional
  argument and accessibility as the second; `location-accessibility` returns
  `#f` when the second optional argument is absent.

Because these derived locations have accessibility `#f`, the conversion check
sees `operand-level = #f` and never raises `Program_Error`.

Reproducer:

```ada
with Ada.Text_IO; use Ada.Text_IO;
procedure Acc_Review_Probe3 is
   type T is record C : aliased Integer; end record;
   type Arr is array (1 .. 2) of aliased Integer;
   type Acc is access all Integer;
   G : Acc;
   procedure P (X : access Integer; Tag : String) is
   begin
      G := Acc (X);
      Put_Line (Tag & "-ok");
   exception
      when Program_Error =>
         Put_Line (Tag & "-pe");
   end P;
begin
   declare
      R : T;
      A : Arr;
   begin
      P (R.C'Access, "component");
      P (A (1)'Access, "element");
   end;
end Acc_Review_Probe3;
```

Expected under GNAT:

```text
component-pe
element-pe
```

Actual under `tools/tr7-ada`:

```text
component-ok
element-ok
```

Suggested fix: propagate the base object's accessibility through every derived
location (`make-location` identity plus accessibility), including record fields,
array elements/slices, string elements/slices, and any other lvalue wrapper used
by `location-of-object`. Add a differential regression covering component and
array-element `'Access` conversions to a shallower general access type.

## 2. Named access expressions use pointer origin instead of named type level

Severity: high. Accessibility of an expression of a named access type must be
determined by that named access type, not by the level of the object initially
pointed to.

Relevant code:

- `src/tr7-ada/interpreter.sld`: `convert-value` access-type branch around
  lines 6202-6217 compares `(access-value-level value)` directly with
  `(access-type-accessibility-level type)`.
- Access values inherit their level from their `'Access` origin or allocator
  and preserve that level through conversions.

Reproducer:

```ada
with Ada.Text_IO; use Ada.Text_IO;
procedure Acc_Review_Probe2 is
   type T is array (1 .. 2) of Integer;
   type Outer is access all T;
   G : Outer;
   Global_T : aliased T;
   procedure P (X : access T; Tag : String) is
   begin
      G := Outer (X);
      Put_Line (Tag & "-ok");
   exception
      when Program_Error =>
         Put_Line (Tag & "-pe");
   end P;
begin
   declare
      type Inner is access all T;
      Y : Inner := Global_T'Access;
   begin
      P (Y, "named-outer-origin");
   end;
end Acc_Review_Probe2;
```

GNAT prints `named-outer-origin-pe`: `Y` is an expression of named type
`Inner`, whose accessibility level is deeper than `Outer`, even though the
designated object `Global_T` is outer-level. `tools/tr7-ada` prints
`named-outer-origin-ok` because the stored level came from `Global_T'Access`.

Suggested fix: track expression/type accessibility separately from the
designated object's origin. When evaluating an object/component whose declared
type is a named access type, use that access type's accessibility level for
conversion checks; preserve the actual's level only for anonymous access
parameters that forward a caller's actual. Add a regression where a deeper
named access type is initialized from an outer object and then passed to a
subprogram that converts its access parameter to a shallower general access
type. Re-run `c460001` and `c460002` after changing the representation.

## 3. Access subtype declarations use the scope level instead of the base type level

Severity: medium. The language rule is that a subtype of an access type retains
the accessibility level of the base access type. Declaring the subtype in a
nested scope does not create a new local access type.

Relevant code:

- `src/tr7-ada/interpreter.sld`: `subtype-decl` for `(access-type? base)`
  creates a fresh access descriptor with the same type name and then calls
  `register-access-type-level! desc` at the current declaration level (around
  lines 10766-10776).
- `src/tr7-ada/interpreter.sld`: `register-access-type-level!` /
  `access-type-accessibility-level` around lines 1301-1320. The fallback by
  bare `type-name` can also resolve the wrong descriptor when shadowed access
  types share a symbol name.

Reproducer:

```ada
with Ada.Text_IO; use Ada.Text_IO;
procedure Acc_Review_Probe6 is
   type T is array (1 .. 2) of Integer;
   type Outer is access all T;
   G : Outer;
begin
   declare
      subtype S is Outer;
      X : aliased T;
      procedure P (Y : access T) is
         Z : S;
      begin
         Z := S (Y);
         Put_Line ("subtype-ok");
      exception
         when Program_Error =>
            Put_Line ("subtype-pe");
      end P;
   begin
      P (X'Access);
   end;
end Acc_Review_Probe6;
```

GNAT prints `subtype-pe`; `tools/tr7-ada` prints `subtype-ok` because `S` was
registered at the inner block level rather than inheriting `Outer`'s level.

Suggested fix: when creating an access subtype descriptor, assign it the
accessibility level of its base access type (look up the base entry before
defining the subtype) rather than registering it at the current level. Replace
or constrain the `access-type-accessibility-level` name-only fallback so
constrained/access subtype descriptors resolve to their actual base type instead
of the newest descriptor with the same bare name. Add a regression using a
subtype of an outer general access type declared inside a nested block.

## 4. Formal parameter locations receive the caller's accessibility level

Severity: medium. `bind-arguments!` runs before `call-closure` increments the
accessibility level, so parameter cells created with `make-cell` are stamped
with the caller's level instead of the callee's level.

Relevant code:

- `src/tr7-ada/interpreter.sld`: `call-closure` calls `bind-arguments!` before
  entering the `saved-accessibility`/`(+ saved-accessibility 1)` scope around
  lines 9970-9973.
- `src/tr7-ada/interpreter.sld`: `bind-arguments!` creates formal cells for
  defaults, scalar/enum/access `out`/`in out` parameters, and copied `in`
  parameters around lines 9812-9865.
- `src/tr7-ada/values.sld`: `make-cell` records `(current-accessibility-level)`.

Reproducer:

```ada
with Ada.Text_IO; use Ada.Text_IO;
procedure Acc_Review_Probe5 is
   type Acc is access all Integer;
   G : Acc;
   procedure Q (Y : access Integer) is
   begin
      G := Acc (Y);
      Put_Line ("param-ok");
   exception
      when Program_Error =>
         Put_Line ("param-pe");
   end Q;
   procedure P (X : aliased in out Integer) is
   begin
      Q (X'Access);
   end P;
   V : aliased Integer := 1;
begin
   P (V);
end Acc_Review_Probe5;
```

GNAT prints `param-pe`: `X` is an object local to `P`'s execution, deeper than
the main-level `Acc`. `tools/tr7-ada` prints `param-ok` because `X`'s formal
cell was created while the caller's level was still active.

Suggested fix: evaluate actual arguments in the caller's context, but create
formal parameter locations with the callee's accessibility level. If moving the
level increment before `bind-arguments!`, also revisit the anonymous-access
allocator fallback around lines 3682-3690: it currently adds one to
`current-accessibility-level` to compensate for binding before the increment and
would otherwise double-count. Add a differential test that takes `'Access` of an
aliased formal parameter and passes it to another access-parameter conversion.

## Verification checklist for the next increment

1. Fix the four cases above and add focused differential regressions under
   `tests/cases/`.
2. Run `make host`.
3. Run `make JOBS=8 test` and confirm the new tests match GNAT.
4. Run `make JOBS=8 acats` to ensure `c460001`, `c460002`, constrained access
   conversion tests (`c452006`, `c46054a`, `c470001`, `c47009a`, `c64103e`,
   `c64103f`), and the full expected-pass list still pass.
5. Update `docs/status.md`, `docs/compiler.md`, `docs/known-issues.md`,
   `tests/acats/README.md`, and `tests/acats/passing.txt` if additional ACATS
   tests are enabled by the fixes.
