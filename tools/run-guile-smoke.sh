#!/bin/sh
# Smoke-test the pure-Scheme compiler under Guile across all differential tests.
set -u
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
GUILE=${GUILE:-guile}
if ! command -v "$GUILE" >/dev/null 2>&1; then
  echo "run-guile-smoke: $GUILE not found" >&2
  exit 2
fi

TMP=$(mktemp -d /tmp/guile-smoke.XXXXXX)
trap 'rm -rf "$TMP"' EXIT HUP INT TERM
mkdir -p "$TMP/jobs"

pass=0
fail=0
hang=0
test_count=0

run_single() {
  src=$1
  name=$(basename "$src" .adb)
  srcdir=$(dirname "$src")
  work="$TMP/jobs/$test_count-$name"
  sdir="$work/scheme"
  mkdir -p "$sdir"
  stdin_file="$srcdir/$name.stdin"
  out="$work/$name.out"

  if [ -f "$stdin_file" ]; then
    (cd "$sdir" && timeout 10s "$GUILE" --r7rs -L "$ROOT/src" \
      -s "$ROOT/src/ada-run.scm" "$src" <"$stdin_file" >"$out" 2>&1)
  else
    (cd "$sdir" && timeout 10s "$GUILE" --r7rs -L "$ROOT/src" \
      -s "$ROOT/src/ada-run.scm" "$src" >"$out" 2>&1)
  fi
  rc=$?
  if [ "$rc" -eq 124 ]; then
    hang=$((hang + 1))
    echo "HANG: $src"
    cat "$out"
  elif [ "$rc" -ne 0 ]; then
    fail=$((fail + 1))
    echo "FAIL: $src"
    cat "$out"
  else
    pass=$((pass + 1))
  fi
}

run_error() {
  src=$1
  name="err-$(basename "$src" .adb)"
  work="$TMP/jobs/$test_count-$name"
  sdir="$work/scheme"
  mkdir -p "$sdir"
  out="$work/$name.out"

  (cd "$sdir" && timeout 10s "$GUILE" --r7rs -L "$ROOT/src" \
    -s "$ROOT/src/ada-run.scm" "$src" >"$out" 2>&1)
  rc=$?
  if [ "$rc" -eq 124 ]; then
    hang=$((hang + 1))
    echo "HANG: $src"
    cat "$out"
  elif [ "$rc" -eq 0 ]; then
    fail=$((fail + 1))
    echo "FAIL (expected an error): $src"
    cat "$out"
  else
    pass=$((pass + 1))
  fi
}

run_package() {
  main=$1
  dir=$(dirname "$main")
  name="pkg-$(basename "$dir")"
  work="$TMP/jobs/$test_count-$name"
  sdir="$work/scheme"
  mkdir -p "$sdir"
  cp "$dir"/*.ads "$dir"/*.adb "$sdir/" 2>/dev/null || true
  out="$work/$name.out"

  set --
  for f in "$sdir"/*.ads "$sdir"/*.adb; do
    [ -f "$f" ] || continue
    set -- "$@" "$f"
  done

  (cd "$sdir" && timeout 20s "$GUILE" --r7rs -L "$ROOT/src" \
    -s "$ROOT/src/ada-run.scm" "$@" >"$out" 2>&1)
  rc=$?
  if [ "$rc" -eq 124 ]; then
    hang=$((hang + 1))
    echo "HANG: $main"
    cat "$out"
  elif [ "$rc" -ne 0 ]; then
    fail=$((fail + 1))
    echo "FAIL: $main"
    cat "$out"
  else
    pass=$((pass + 1))
  fi
}

for src in "$ROOT"/tests/cases/*.adb "$ROOT"/tests/regressions/*.adb \
           "$ROOT"/examples/*.adb; do
  [ -f "$src" ] || continue
  test_count=$((test_count + 1))
  run_single "$src"
done

for src in "$ROOT"/tests/errors/*.adb; do
  [ -f "$src" ] || continue
  test_count=$((test_count + 1))
  run_error "$src"
done

for main in "$ROOT"/tests/packages/*/main.adb; do
  [ -f "$main" ] || continue
  test_count=$((test_count + 1))
  run_package "$main"
done

echo "guile smoke: $pass passed, $fail failed, $hang hung ($test_count total)"
[ "$fail" -eq 0 ] && [ "$hang" -eq 0 ]
