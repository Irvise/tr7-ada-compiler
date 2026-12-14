#!/bin/sh
# Differential test runner: GNAT is the oracle, tr7-ada is the subject.
set -u
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
TR7ADA="$ROOT/tools/tr7-ada"
TMP=${TMPDIR:-/tmp}/tr7-ada-tests.$$
mkdir -p "$TMP"
trap 'rm -rf "$TMP"' EXIT

pass=0
fail=0
skip=0
have_gnat=no
command -v gnatmake >/dev/null 2>&1 && have_gnat=yes

report() {
  printf '%-28s %s\n' "$1" "$2"
}

for src in "$ROOT"/tests/cases/*.adb "$ROOT"/tests/regressions/*.adb "$ROOT"/examples/*.adb; do
  [ -f "$src" ] || continue
  name=$(basename "$src" .adb)

  if ! "$TR7ADA" --check "$src" >"$TMP/$name.check" 2>&1; then
    report "$name" "FAIL (parse)"
    cat "$TMP/$name.check"
    fail=$((fail + 1))
    continue
  fi

  stdin_file="$ROOT/tests/cases/$name.stdin"
  if [ -f "$stdin_file" ]; then
    (cd "$TMP" && "$TR7ADA" "$src" <"$stdin_file" >"$TMP/$name.scheme" 2>&1)
  else
    (cd "$TMP" && "$TR7ADA" "$src" >"$TMP/$name.scheme" 2>&1)
  fi
  scheme_status=$?

  if [ "$have_gnat" = no ]; then
    if [ "$scheme_status" -ne 0 ]; then
      report "$name" "FAIL (exit $scheme_status; no GNAT oracle)"
      fail=$((fail + 1))
    else
      report "$name" "PASS (no GNAT oracle)"
      pass=$((pass + 1))
    fi
    continue
  fi

  if ! (cd "$TMP" && gnatmake -q -gnat2022 "$src" -o "$name.bin" \
        >"$TMP/$name.ada-build" 2>&1); then
    report "$name" "SKIP (GNAT cannot build the test)"
    skip=$((skip + 1))
    continue
  fi

  if [ -f "$stdin_file" ]; then
    (cd "$TMP" && "./$name.bin" <"$stdin_file" >"$TMP/$name.gnat" 2>&1)
  else
    (cd "$TMP" && "./$name.bin" >"$TMP/$name.gnat" 2>&1)
  fi
  gnat_status=$?

  if [ "$scheme_status" -ne "$gnat_status" ]; then
    report "$name" "FAIL (exit $scheme_status, GNAT $gnat_status)"
    fail=$((fail + 1))
  elif ! diff -u "$TMP/$name.gnat" "$TMP/$name.scheme" >"$TMP/$name.diff"; then
    report "$name" "FAIL (output differs)"
    cat "$TMP/$name.diff"
    fail=$((fail + 1))
  else
    report "$name" "PASS"
    pass=$((pass + 1))
  fi
done

# Negative tests: these must be rejected (parse, check or execution error).
for src in "$ROOT"/tests/errors/*.adb; do
  [ -f "$src" ] || continue
  name="err-$(basename "$src" .adb)"
  if (cd "$TMP" && "$TR7ADA" "$src" >"$TMP/$name.out" 2>&1); then
    report "$name" "FAIL (expected an error)"
    fail=$((fail + 1))
  else
    report "$name" "PASS"
    pass=$((pass + 1))
  fi
done

# Multi-unit package tests: each directory has main.adb plus supporting units.
for main in "$ROOT"/tests/packages/*/main.adb; do
  [ -f "$main" ] || continue
  dir=$(dirname "$main")
  name="pkg-$(basename "$dir")"
  mkdir -p "$TMP/$name"
  cp "$dir"/*.ads "$dir"/*.adb "$TMP/$name/" 2>/dev/null || true

  files="$main"
  for f in "$dir"/*.ads "$dir"/*.adb; do
    [ -f "$f" ] || continue
    [ "$f" = "$main" ] && continue
    files="$files $f"
  done

  if ! "$TR7ADA" --check $files >"$TMP/$name.check" 2>&1; then
    report "$name" "FAIL (parse)"
    cat "$TMP/$name.check"
    fail=$((fail + 1))
    continue
  fi

  (cd "$TMP/$name" && "$TR7ADA" $files >"$TMP/$name.scheme" 2>&1)
  scheme_status=$?

  if [ "$have_gnat" = no ]; then
    if [ "$scheme_status" -ne 0 ]; then
      report "$name" "FAIL (exit $scheme_status; no GNAT oracle)"
      fail=$((fail + 1))
    else
      report "$name" "PASS (no GNAT oracle)"
      pass=$((pass + 1))
    fi
    continue
  fi

  if ! (cd "$TMP/$name" && gnatmake -q -gnat2022 main.adb -o main.bin         >"$TMP/$name.ada-build" 2>&1); then
    report "$name" "SKIP (GNAT cannot build the test)"
    skip=$((skip + 1))
    continue
  fi

  (cd "$TMP/$name" && ./main.bin >"$TMP/$name.gnat" 2>&1)
  gnat_status=$?

  if [ "$scheme_status" -ne "$gnat_status" ]; then
    report "$name" "FAIL (exit $scheme_status, GNAT $gnat_status)"
    fail=$((fail + 1))
  elif ! diff -u "$TMP/$name.gnat" "$TMP/$name.scheme" >"$TMP/$name.diff"; then
    report "$name" "FAIL (output differs)"
    cat "$TMP/$name.diff"
    fail=$((fail + 1))
  else
    report "$name" "PASS"
    pass=$((pass + 1))
  fi
done

printf '\n%d passed, %d failed, %d skipped\n' "$pass" "$fail" "$skip"
[ "$fail" -eq 0 ]
