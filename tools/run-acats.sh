#!/bin/sh
# Run selected ACATS test directories with tr7-ada.
#
# ACATS is vendored under third_party/acats. Point ACATS_DIR at another
# checkout if desired, then pass one or more test prefixes (for example
# c3a0010). Use --guile to run the tests through Guile instead of the TR7 host.
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
ACATS_DIR=${ACATS_DIR:-$ROOT/third_party/acats}
GUILE=${GUILE:-guile}
# Per-test limit in seconds, shared by the TR7 and --guile runners;
# TIMEOUT=0 disables it. A generous default keeps slow conformance tests
# working while bounding a hang.
TIMEOUT=${TIMEOUT:-300}
RUNNER=tr7
while [ $# -gt 0 ]; do
  case "$1" in
    --guile) RUNNER=guile; shift ;;
    --tr7) RUNNER=tr7; shift ;;
    --) shift; break ;;
    -*) echo "run-acats: unknown option '$1'" >&2; exit 2 ;;
    *) break ;;
  esac
done
[ -d "$ACATS_DIR" ] || { echo "ACATS not found; set ACATS_DIR" >&2; exit 2; }
if [ $# -eq 0 ]; then
  [ -f "$ROOT/tests/acats/passing.txt" ] || {
    echo "usage: ACATS_DIR=... tools/run-acats.sh TEST..." >&2; exit 2; }
  set -- $(awk '!/^[[:space:]]*#/ && NF { print $1 }'     "$ROOT/tests/acats/passing.txt")
fi

. "$ROOT/tools/common.sh"
check_timeout "$TIMEOUT" "$(basename "$0")"
if [ "$RUNNER" = tr7 ]; then
  require_tr7_host
else
  if ! command -v "$GUILE" >/dev/null 2>&1; then
    echo "run-acats: $GUILE not found" >&2
    exit 2
  fi
fi
init_job_runner "$(basename "$0")" "tr7-ada-acats-$RUNNER"

mkdir -p "$TMP/res" "$TMP/jobs"

for support in report.ads report.adb impdef.ada impdef.adb; do
  if [ ! -f "$ROOT/tests/acats/support/$support" ]; then
    echo "missing ACATS support file: tests/acats/support/$support" >&2
    exit 2
  fi
done

run_compiler() {
  if [ "$RUNNER" = guile ]; then
    run_with_timeout "$TIMEOUT" "$GUILE" --r7rs -L "$ROOT/src" \
      -s "$ROOT/src/ada-run.scm" "$@"
  else
    run_with_timeout "$TIMEOUT" "$ROOT/tools/tr7-ada" "$@"
  fi
}

run_acats_test() {
  idx=$1
  test=$2
  base="$TMP/jobs/$idx"
  out="$base/$test"
  mkdir -p "$out"
  # Minimal Report support package shipped with this repository.
  cp "$ROOT"/tests/acats/support/report.ads "$out/"
  cp "$ROOT"/tests/acats/support/report.adb "$out/"
  cp "$ROOT"/tests/acats/support/impdef.ada "$out/"
  cp "$ROOT"/tests/acats/support/impdef.adb "$out/"
  # Additional foundation packages selected by test prefix. Other entries
  # support arbitrary-prefix runs outside the curated passing list.
  case "$test" in
    c392d*) cp "$ROOT"/tests/acats/support/f392d00.a "$out/" 2>/dev/null || true ;;
    cxg*) cp "$ACATS_DIR"/support/impdefg.a "$out/" 2>/dev/null || true ;;
    cc70a*) cp "$ACATS_DIR"/support/fc70a00.a "$out/" 2>/dev/null || true ;;
    cc70b*) cp "$ACATS_DIR"/support/fc70b00.a "$out/" 2>/dev/null || true ;;
    cc70c*) cp "$ACATS_DIR"/support/fc70c00.a "$out/" 2>/dev/null || true ;;
    cxaia*) cp "$ACATS_DIR"/support/fxaia00.a "$out/" 2>/dev/null || true ;;
    c433a*) cp "$ACATS_DIR"/support/f433a00.a "$out/" 2>/dev/null || true ;;
    c452a*) cp "$ACATS_DIR"/support/f452a00.a "$out/" 2>/dev/null || true ;;
    c416a*) cp "$ACATS_DIR"/support/f416a00.a "$out/" 2>/dev/null || true ;;
    c431a*) cp "$ACATS_DIR"/support/f431a00.a "$out/" 2>/dev/null || true ;;
    c458a*) cp "$ACATS_DIR"/support/f458a00.a "$out/" 2>/dev/null || true ;;
    c460a*) cp "$ACATS_DIR"/support/f460a00.a "$out/" 2>/dev/null || true ;;
    c552a*) cp "$ACATS_DIR"/support/f552a00.a "$out/" 2>/dev/null || true ;;
    cxf3a*) cp "$ROOT"/tests/acats/support/fxf3a00.a "$out/" 2>/dev/null || true ;;
    c350a*) cp "$ACATS_DIR"/support/f350a00.a "$out/" 2>/dev/null || true ;;
    c350b*) cp "$ACATS_DIR"/support/f350b00.a "$out/" 2>/dev/null || true ;;
    c360a*) cp "$ACATS_DIR"/support/f360a00.a "$out/" 2>/dev/null || true ;;
    c360b*) cp "$ACATS_DIR"/support/f360b00.a "$out/" 2>/dev/null || true ;;
  esac
  case "$test" in
    c760*|c761*|c431a*|c433a*|c393*|c410*|c450*|c452004*|c490*|cd20001*)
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
    printf '%s\n' "$test: SKIP (no test sources found)" > "$TMP/res/$idx.out"
    printf '%s\n' skip > "$TMP/res/$idx.status"
    return 0
  fi
  files="$files $out/report.ads $out/report.adb"

  rc=0
  # shellcheck disable=SC2086
  (cd "$out" && run_compiler $files >"$base.out" 2>&1) || rc=$?

  if is_timeout_status "$rc"; then
    {
      echo "$test: TIMEOUT (limit ${TIMEOUT}s)"
      sed -n '1,8p' "$base.out" | sed 's/^/  /'
    } > "$TMP/res/$idx.out"
    printf '%s\n' timeout > "$TMP/res/$idx.status"
  elif [ "$rc" -eq 0 ]; then
    if grep -q '^FAILED' "$base.out"; then
      {
        echo "$test: FAIL (test reported FAILED)"
        sed -n '1,8p' "$base.out" | sed 's/^/  /'
      } > "$TMP/res/$idx.out"
      printf '%s\n' fail > "$TMP/res/$idx.status"
    elif grep -q '^PASSED' "$base.out"; then
      printf '%s\n' "$test: PASS" > "$TMP/res/$idx.out"
      printf '%s\n' pass > "$TMP/res/$idx.status"
    elif grep -q '^NOT APPLICABLE' "$base.out"; then
      printf '%s\n' "$test: PASS (not applicable)" > "$TMP/res/$idx.out"
      printf '%s\n' pass > "$TMP/res/$idx.status"
    else
      {
        echo "$test: FAIL (no PASSED/FAILED verdict)"
        sed -n '1,8p' "$base.out" | sed 's/^/  /'
      } > "$TMP/res/$idx.out"
      printf '%s\n' fail > "$TMP/res/$idx.status"
    fi
  else
    {
      echo "$test: FAIL"
      sed -n '1,5p' "$base.out" | sed 's/^/  /'
    } > "$TMP/res/$idx.out"
    printf '%s\n' fail > "$TMP/res/$idx.status"
  fi
}

pass=0
fail=0
skip=0
timedout=0
idx=0
for test in "$@"; do
  idx=$((idx + 1))
  wait_for_slot
  ( trap - EXIT INT TERM HUP; run_acats_test "$idx" "$test" ) &
  active_pids="${active_pids:+$active_pids }$!"
  running=$((running + 1))
done

total=$idx
for pid in $active_pids; do
  wait "$pid" 2>/dev/null || :
done
active_pids=""
running=0

i=1
while [ "$i" -le "$total" ]; do
  status=$(cat "$TMP/res/$i.status" 2>/dev/null || :)
  case "$status" in
    pass)
      pass=$((pass + 1))
      cat "$TMP/res/$i.out"
      ;;
    skip)
      skip=$((skip + 1))
      cat "$TMP/res/$i.out"
      ;;
    fail)
      fail=$((fail + 1))
      cat "$TMP/res/$i.out"
      ;;
    timeout)
      timedout=$((timedout + 1))
      cat "$TMP/res/$i.out"
      ;;
    *)
      fail=$((fail + 1))
      printf '%s: %s\n' "test-$i" "FAIL (runner error)"
      ;;
  esac
  i=$((i + 1))
done

echo
echo "$pass passed, $fail failed, $skip skipped, $timedout timed out"
[ "$fail" -eq 0 ] && [ "$skip" -eq 0 ] && [ "$timedout" -eq 0 ]
