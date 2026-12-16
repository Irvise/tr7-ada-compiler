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

# Run tests in parallel. JOBS overrides auto-detection; the automatic default
# is capped at 8 to avoid oversubscribing memory-bound TR7 processes (and
# hyperthreaded cores).
if [ -n "${JOBS:-}" ]; then
  max_jobs=$JOBS
else
  max_jobs=4
  if command -v nproc >/dev/null 2>&1; then
    detected=$(nproc 2>/dev/null || :)
    case "$detected" in
      ''|*[!0-9]*) ;;
      *) [ "$detected" -gt 0 ] && max_jobs=$detected ;;
    esac
  elif command -v getconf >/dev/null 2>&1; then
    detected=$(getconf _NPROCESSORS_ONLN 2>/dev/null || :)
    case "$detected" in
      ''|*[!0-9]*) ;;
      *) [ "$detected" -gt 0 ] && max_jobs=$detected ;;
    esac
  fi
  [ "$max_jobs" -gt 8 ] && max_jobs=8
fi
case "$max_jobs" in
  ''|*[!0-9]*)
    echo "run-acats.sh: JOBS must be a positive integer" >&2
    exit 2
    ;;
esac
if [ "$max_jobs" -lt 1 ]; then
  echo "run-acats.sh: JOBS must be a positive integer" >&2
  exit 2
fi

TMP=$(mktemp -d "${TMPDIR:-/tmp}/tr7-ada-acats.XXXXXX")
active_pids=""
running=0

kill_active() {
  [ -n "$active_pids" ] || return 0
  # Workers block on foreground tr7/gnatmake children; terminate descendants
  # first so interrupting the runner does not leave processes behind.
  descendants=$(
    ps -e -o pid= -o ppid= 2>/dev/null | awk -v roots="$active_pids" '
      BEGIN {
        n = split(roots, r, " ")
        for (i = 1; i <= n; i++) { root[r[i] + 0] = 1; mark[r[i] + 0] = 1 }
      }
      { pid = $1 + 0; par[pid] = $2 + 0; seen[pid] = 1 }
      END {
        changed = 1
        while (changed) {
          changed = 0
          for (p in seen)
            if (!(p in mark) && (par[p] in mark)) { mark[p] = 1; changed = 1 }
        }
        for (p in mark)
          if (!(p in root)) print p
      }
    ' 2>/dev/null || :
  )
  for dp in $descendants; do
    kill "$dp" 2>/dev/null || :
  done
  for pid in $active_pids; do
    kill "$pid" 2>/dev/null || :
  done
}

cleanup() {
  status=$?
  set +e
  trap - EXIT INT TERM HUP
  kill_active
  for pid in $active_pids; do
    wait "$pid" 2>/dev/null || :
  done
  rm -rf "$TMP"
  exit "$status"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
trap 'exit 129' HUP

wait_for_slot() {
  if [ "$running" -lt "$max_jobs" ]; then
    return 0
  fi
  set -- $active_pids
  first=$1
  shift
  active_pids="$*"
  wait "$first" 2>/dev/null || :
  running=$((running - 1))
}

mkdir -p "$TMP/res" "$TMP/jobs"

run_acats_test() {
  idx=$1
  test=$2
  base="$TMP/jobs/$idx"
  out="$base/$test"
  mkdir -p "$out"
  # Minimal Report support package shipped with this repository.
  cp "$ROOT"/tests/acats/support/report.ads "$out/" 2>/dev/null || true
  cp "$ROOT"/tests/acats/support/report.adb "$out/" 2>/dev/null || true
  cp "$ROOT"/tests/acats/support/impdef.ada "$out/" 2>/dev/null || true
  cp "$ROOT"/tests/acats/support/impdef.adb "$out/" 2>/dev/null || true
  case "$test" in
    c392d*) cp "$ROOT"/tests/acats/support/f392d00.a "$out/" 2>/dev/null || true ;;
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
    c760*|c431a*|c433a*|c393*|c410*|c450*|c452004*|c490*)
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

  # shellcheck disable=SC2086
  if (cd "$out" && "$ROOT/tools/tr7-ada" $files >"$base.out" 2>&1); then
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
    *)
      fail=$((fail + 1))
      printf '%s: %s\n' "test-$i" "FAIL (runner error)"
      ;;
  esac
  i=$((i + 1))
done

echo
echo "$pass passed, $fail failed, $skip skipped"
[ "$fail" -eq 0 ] && [ "$skip" -eq 0 ]
