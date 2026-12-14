#!/bin/sh
# Run selected ACATS test directories with tr7-ada.
#
# ACATS is vendored under third_party/acats. Point ACATS_DIR at another
# checkout if desired, then pass one or more test prefixes (for example
# c3a0010).
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
ACATS_DIR=${ACATS_DIR:-$ROOT/third_party/acats}
[ -d "$ACATS_DIR" ] || { echo "ACATS not found; set ACATS_DIR" >&2; exit 2; }
if [ $# -eq 0 ]; then
  [ -f "$ROOT/tests/acats/passing.txt" ] || {
    echo "usage: ACATS_DIR=... tools/run-acats.sh TEST..." >&2; exit 2; }
  set -- $(grep -v '^#' "$ROOT/tests/acats/passing.txt" | grep -v '^$')
fi

TMP=${TMPDIR:-/tmp}/tr7-ada-acats.$$
mkdir -p "$TMP"
trap 'rm -rf "$TMP"' EXIT

pass=0
fail=0
skip=0
for test in "$@"; do
  out="$TMP/$test"
  mkdir -p "$out"
  # Minimal Report support package shipped with this repository.
  cp "$ROOT"/tests/acats/support/report.ads "$out/" 2>/dev/null || true
  cp "$ROOT"/tests/acats/support/report.adb "$out/" 2>/dev/null || true
  case "$test" in
    c392d*) cp "$ROOT"/tests/acats/support/f392d00.a "$out/" 2>/dev/null || true ;;
    cxf3a*) cp "$ROOT"/tests/acats/support/fxf3a00.a "$out/" 2>/dev/null || true ;;
  esac
  case "$test" in
    c760*|c431a*|c433a*|c393*)
      cp "$ROOT"/tests/acats/support/tctouch.ada "$out/" 2>/dev/null || true
      ;;
  esac
  # ACATS sources are .ada/.ads/.adb. TEST is a test prefix such as c32001a;
  # all files beginning with that prefix are copied (multi-file tests).
  find "$ACATS_DIR/tests" -type f -iname "$test*" \
    \( -name '*.ada' -o -name '*.a' -o -name '*.ads' -o -name '*.adb' -o -name '*.am' \) \
    -exec cp {} "$out/" \; 2>/dev/null || true

  files=$(find "$out" -maxdepth 1 -type f \
    \( -name '*.ada' -o -name '*.a' -o -name '*.ads' -o -name '*.adb' -o -name '*.am' \) \
    -print | grep -v '/report\.\(ads\|adb\)$' | sort)
  if [ -z "$files" ]; then
    echo "$test: SKIP (no test sources found)"
    skip=$((skip + 1))
    continue
  fi
  files="$files $out/report.ads $out/report.adb"

  # shellcheck disable=SC2086
  if (cd "$out" && "$ROOT/tools/tr7-ada" $files >"$TMP/$test.out" 2>&1); then
    if grep -q '^FAILED' "$TMP/$test.out"; then
      echo "$test: FAIL (test reported FAILED)"
      sed -n '1,8p' "$TMP/$test.out" | sed 's/^/  /'
      fail=$((fail + 1))
    elif grep -q '^PASSED' "$TMP/$test.out"; then
      echo "$test: PASS"
      pass=$((pass + 1))
    elif grep -q '^NOT APPLICABLE' "$TMP/$test.out"; then
      echo "$test: PASS (not applicable)"
      pass=$((pass + 1))
    else
      echo "$test: FAIL (no PASSED/FAILED verdict)"
      sed -n '1,8p' "$TMP/$test.out" | sed 's/^/  /'
      fail=$((fail + 1))
    fi
  else
    echo "$test: FAIL"
    sed -n '1,5p' "$TMP/$test.out" | sed 's/^/  /'
    fail=$((fail + 1))
  fi
done

echo
echo "$pass passed, $fail failed, $skip skipped"
[ "$fail" -eq 0 ] && [ "$skip" -eq 0 ]
