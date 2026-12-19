#!/bin/sh
# Smoke-test the pure-Scheme compiler under Guile.
set -u
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
GUILE=${GUILE:-guile}
if ! command -v "$GUILE" >/dev/null 2>&1; then
  echo "run-guile-smoke: $GUILE not found" >&2
  exit 2
fi
pass=0
fail=0
hang=0
for f in "$ROOT"/examples/*.adb "$ROOT"/tests/cases/*.adb; do
  if timeout 10s "$GUILE" --r7rs -L "$ROOT/src" -s "$ROOT/src/ada-run.scm" "$f" >/tmp/guile-smoke.out 2>/tmp/guile-smoke.err; then
    pass=$((pass + 1))
  else
    rc=$?
    if [ "$rc" -eq 124 ]; then
      hang=$((hang + 1))
      echo "HANG: $f"
    else
      fail=$((fail + 1))
      echo "FAIL: $f"
    fi
  fi
done
echo "guile smoke: $pass passed, $fail failed, $hang hung"
[ "$fail" -eq 0 ] && [ "$hang" -eq 0 ]
