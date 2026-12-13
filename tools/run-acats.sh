#!/bin/sh
# Run selected ACATS test directories with tr7-ada.
#
# ACATS is not vendored. Point ACATS_DIR at a local checkout, then pass one
# or more test directory names (for example c3a0010).
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
ACATS_DIR=${ACATS_DIR:-}
[ -n "$ACATS_DIR" ] || { echo "set ACATS_DIR to an ACATS checkout" >&2; exit 2; }
[ $# -gt 0 ] || { echo "usage: ACATS_DIR=... tools/run-acats.sh TEST..." >&2; exit 2; }

TMP=${TMPDIR:-/tmp}/tr7-ada-acats.$$
mkdir -p "$TMP"
trap 'rm -rf "$TMP"' EXIT

pass=0
fail=0
for test in "$@"; do
  dir="$ACATS_DIR/$test"
  if [ ! -d "$dir" ]; then
    echo "$test: SKIP (not found under $ACATS_DIR)"
    continue
  fi
  out="$TMP/$test"
  mkdir -p "$out"
  # ACATS sources are .ada/.ads/.adb, often accompanied by data files.
  find "$dir" -maxdepth 1 -type f \( -name '*.ada' -o -name '*.ads' -o -name '*.adb' \) \
    -exec cp {} "$out/" \;

  files=$(find "$out" -maxdepth 1 -type f \
    \( -name '*.ada' -o -name '*.ads' -o -name '*.adb' \) -print | sort)
  if [ -z "$files" ]; then
    echo "$test: SKIP (no Ada sources)"
    continue
  fi

  # shellcheck disable=SC2086
  if "$ROOT/tools/tr7-ada" $files >"$TMP/$test.out" 2>&1; then
    echo "$test: PASS"
    pass=$((pass + 1))
  else
    echo "$test: FAIL"
    sed -n '1,5p' "$TMP/$test.out" | sed 's/^/  /'
    fail=$((fail + 1))
  fi
done

echo
echo "$pass passed, $fail failed"
[ "$fail" -eq 0 ]
