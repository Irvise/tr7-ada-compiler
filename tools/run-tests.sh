#!/bin/sh
# Differential test runner: GNAT is the oracle, tr7-ada is the subject.
set -u
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
TR7ADA="$ROOT/tools/tr7-ada"
TMP=$(mktemp -d "${TMPDIR:-/tmp}/tr7-ada-tests.XXXXXX")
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
  srcdir=$(dirname "$src")
  work="$TMP/$name"
  sdir="$work/scheme"
  gdir="$work/gnat"
  mkdir -p "$sdir" "$gdir"
  stdin_file="$srcdir/$name.stdin"

  if ! (cd "$sdir" && "$TR7ADA" --check "$src" >"$work/$name.check" 2>&1); then
    report "$name" "FAIL (parse)"
    cat "$work/$name.check"
    fail=$((fail + 1))
    continue
  fi

  if [ -f "$stdin_file" ]; then
    (cd "$sdir" && "$TR7ADA" "$src" <"$stdin_file" >"$work/$name.scheme" 2>&1)
  else
    (cd "$sdir" && "$TR7ADA" "$src" >"$work/$name.scheme" 2>&1)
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

  cp "$src" "$gdir/"
  if ! (cd "$gdir" && gnatmake -q -gnat2022 "$(basename "$src")" -o "$name.bin" \
        >"$work/$name.ada-build" 2>&1); then
    report "$name" "SKIP (GNAT cannot build the test)"
    skip=$((skip + 1))
    continue
  fi

  if [ -f "$stdin_file" ]; then
    (cd "$gdir" && "./$name.bin" <"$stdin_file" >"$work/$name.gnat" 2>&1)
  else
    (cd "$gdir" && "./$name.bin" >"$work/$name.gnat" 2>&1)
  fi
  gnat_status=$?

  if [ "$scheme_status" -ne "$gnat_status" ]; then
    report "$name" "FAIL (exit $scheme_status, GNAT $gnat_status)"
    fail=$((fail + 1))
  elif ! diff -u "$work/$name.gnat" "$work/$name.scheme" >"$work/$name.diff"; then
    report "$name" "FAIL (output differs)"
    cat "$work/$name.diff"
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
  work="$TMP/$name"
  mkdir -p "$work/scheme"
  if (cd "$work/scheme" && "$TR7ADA" "$src" >"$work/$name.out" 2>&1); then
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
  work="$TMP/$name"
  sdir="$work/scheme"
  gdir="$work/gnat"
  mkdir -p "$sdir" "$gdir"
  cp "$dir"/*.ads "$dir"/*.adb "$sdir/" 2>/dev/null || true
  cp "$dir"/*.ads "$dir"/*.adb "$gdir/" 2>/dev/null || true

  set --
  for f in "$sdir"/*.ads "$sdir"/*.adb; do
    [ -f "$f" ] || continue
    set -- "$@" "$f"
  done

  if ! (cd "$sdir" && "$TR7ADA" --check "$@" >"$work/$name.check" 2>&1); then
    report "$name" "FAIL (parse)"
    cat "$work/$name.check"
    fail=$((fail + 1))
    continue
  fi

  (cd "$sdir" && "$TR7ADA" "$@" >"$work/$name.scheme" 2>&1)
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

  if ! (cd "$gdir" && gnatmake -q -gnat2022 main.adb -o main.bin \
        >"$work/$name.ada-build" 2>&1); then
    report "$name" "SKIP (GNAT cannot build the test)"
    skip=$((skip + 1))
    continue
  fi

  (cd "$gdir" && ./main.bin >"$work/$name.gnat" 2>&1)
  gnat_status=$?

  if [ "$scheme_status" -ne "$gnat_status" ]; then
    report "$name" "FAIL (exit $scheme_status, GNAT $gnat_status)"
    fail=$((fail + 1))
  elif ! diff -u "$work/$name.gnat" "$work/$name.scheme" >"$work/$name.diff"; then
    report "$name" "FAIL (output differs)"
    cat "$work/$name.diff"
    fail=$((fail + 1))
  else
    report "$name" "PASS"
    pass=$((pass + 1))
  fi
done

printf '\n%d passed, %d failed, %d skipped\n' "$pass" "$fail" "$skip"
[ "$fail" -eq 0 ] && [ "$skip" -eq 0 ]
