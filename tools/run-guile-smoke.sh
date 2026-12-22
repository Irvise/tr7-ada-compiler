#!/bin/sh
# Smoke-test the pure-Scheme compiler under Guile across all differential tests.
#
# Tests run as parallel worker jobs (JOBS), each in its own temporary directory
# with a per-test timeout. With CHECK_OUTPUT=1 (the default when the TR7 host is
# built) the Guile stdout is also diffed against the TR7 host's stdout, so a
# test that exits 0 with the wrong output is not silently reported as passing.
# The exit-status verdict and the output comparison stay separate: the TR7
# status never decides whether the Guile run passed, it only provides an oracle.
#
# Knobs (environment):
#   JOBS              parallel workers (default: nproc, capped at 8)
#   TIMEOUT           seconds per single-file/error test (default 10; 0 = off)
#   PACKAGE_TIMEOUT   seconds per multi-unit package test (default 20)
#   WARMUP_TIMEOUT    seconds for the one-time Guile module cache warm-up (180)
#   CHECK_OUTPUT      1 = diff stdout against TR7 (default), 0 = status only
#   GUILE             Guile executable (default: guile)
set -u
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
GUILE=${GUILE:-guile}
TIMEOUT=${TIMEOUT:-10}
PACKAGE_TIMEOUT=${PACKAGE_TIMEOUT:-20}
WARMUP_TIMEOUT=${WARMUP_TIMEOUT:-180}
CHECK_OUTPUT=${CHECK_OUTPUT:-1}

if ! command -v "$GUILE" >/dev/null 2>&1; then
  echo "run-guile-smoke: $GUILE not found" >&2
  exit 2
fi

. "$ROOT/tools/common.sh"
check_timeout "$TIMEOUT" "$(basename "$0")"
check_timeout "$PACKAGE_TIMEOUT" "$(basename "$0")"
check_timeout "$WARMUP_TIMEOUT" "$(basename "$0")"
case "$CHECK_OUTPUT" in
  0|1) ;;
  *)
    echo "run-guile-smoke: CHECK_OUTPUT must be 0 or 1" >&2
    exit 2
    ;;
esac
init_job_runner "$(basename "$0")" guile-smoke
mkdir -p "$TMP/res" "$TMP/jobs"

have_tr7=no
[ -x "$ROOT/build/tr7i" ] && have_tr7=yes
if [ "$CHECK_OUTPUT" = 1 ] && [ "$have_tr7" != yes ]; then
  echo "run-guile-smoke: build/tr7i not found; output comparison disabled (run 'make host' to enable)" >&2
  CHECK_OUTPUT=0
fi

report_result() {
  res_idx=$1
  res_name=$2
  res_verdict=$3
  res_status=$4
  res_extra=${5:-}
  {
    printf '%-28s %s\n' "$res_name" "$res_verdict"
    if [ -n "$res_extra" ] && [ -f "$res_extra" ]; then
      cat "$res_extra"
    fi
  } > "$TMP/res/$res_idx.out"
  printf '%s\n' "$res_status" > "$TMP/res/$res_idx.status"
}

# run_compiler HOST CWD LIMIT STDIN OUT ERR SRC...
run_compiler() {
  rc_host=$1
  rc_cwd=$2
  rc_limit=$3
  rc_stdin=$4
  rc_out=$5
  rc_err=$6
  shift 6
  mkdir -p "$rc_cwd"
  if [ "$rc_host" = tr7 ]; then
    set -- "$ROOT/tools/tr7-ada" "$@"
  else
    set -- "$GUILE" --r7rs -L "$ROOT/src" -s "$ROOT/src/ada-run.scm" "$@"
  fi
  if [ -n "$rc_stdin" ]; then
    (cd "$rc_cwd" && run_with_timeout "$rc_limit" "$@" \
      <"$rc_stdin" >"$rc_out" 2>"$rc_err")
  else
    (cd "$rc_cwd" && run_with_timeout "$rc_limit" "$@" \
      >"$rc_out" 2>"$rc_err")
  fi
}

# Populate Guile's compiled-module cache once before the parallel jobs. A cold
# cache costs ~30s on the first run, which would trip a per-test timeout; after
# the warm-up every test starts in well under a second.
warm_guile_cache() {
  warm_dir=$TMP/warmup
  mkdir -p "$warm_dir"
  cat >"$warm_dir/warmup.adb" <<'EOF'
procedure Warmup is
begin
   null;
end Warmup;
EOF
  (cd "$warm_dir" && run_with_timeout "$WARMUP_TIMEOUT" \
    "$GUILE" --r7rs -L "$ROOT/src" -s "$ROOT/src/ada-run.scm" \
    "$warm_dir/warmup.adb" >/dev/null 2>&1) || :
}

# judge IDX NAME EXPECT LIMIT G_STATUS [T_STATUS]
# EXPECT is "ok" or "error". G_STATUS is Guile's exit status; T_STATUS is the
# optional TR7 oracle status, used only to annotate the output comparison.
judge() {
  j_idx=$1
  j_name=$2
  j_expect=$3
  j_limit=$4
  j_gstatus=$5
  j_tstatus=${6:-}
  j_work=$TMP/jobs/$j_idx

  if is_timeout_status "$j_gstatus"; then
    report_result "$j_idx" "$j_name" "TIMEOUT (${j_limit}s)" timeout "$j_work/guile.stderr"
    return 0
  fi
  if [ "$j_expect" = ok ] && [ "$j_gstatus" -ne 0 ]; then
    report_result "$j_idx" "$j_name" "FAIL (exit $j_gstatus)" fail "$j_work/guile.stderr"
    return 0
  fi
  if [ "$j_expect" = error ] && [ "$j_gstatus" -eq 0 ]; then
    report_result "$j_idx" "$j_name" "FAIL (expected an error)" fail "$j_work/guile.stdout"
    return 0
  fi

  # Output oracle, a separate check from the exit-status verdict above.
  if [ "$CHECK_OUTPUT" = 1 ] && [ "$j_expect" = ok ]; then
    if is_timeout_status "$j_tstatus"; then
      report_result "$j_idx" "$j_name" "PASS (TR7 oracle timed out)" pass
      return 0
    fi
    if ! diff -u "$j_work/tr7.stdout" "$j_work/guile.stdout" >"$j_work/stdout.diff"; then
      report_result "$j_idx" "$j_name" "FAIL (output differs from TR7)" fail "$j_work/stdout.diff"
      return 0
    fi
    if [ -n "$j_tstatus" ] && [ "$j_tstatus" -ne 0 ]; then
      report_result "$j_idx" "$j_name" "PASS (TR7 oracle exit $j_tstatus)" pass
      return 0
    fi
  fi
  report_result "$j_idx" "$j_name" "PASS" pass
}

run_single() {
  idx=$1
  src=$2
  name=$(basename "$src" .adb)
  srcdir=$(dirname "$src")
  work=$TMP/jobs/$idx
  stdin_file=$srcdir/$name.stdin
  [ -f "$stdin_file" ] || stdin_file=

  run_compiler guile "$work/scheme" "$TIMEOUT" "$stdin_file" \
    "$work/guile.stdout" "$work/guile.stderr" "$src"
  scheme_status=$?

  # The oracle only adds information while the Guile status is acceptable;
  # a failed or timed-out Guile run is judged on its own diagnostics.
  tr7_status=
  if [ "$CHECK_OUTPUT" = 1 ] && [ "$scheme_status" -eq 0 ]; then
    run_compiler tr7 "$work/tr7" "$TIMEOUT" "$stdin_file" \
      "$work/tr7.stdout" "$work/tr7.stderr" "$src"
    tr7_status=$?
  fi

  judge "$idx" "$name" ok "$TIMEOUT" "$scheme_status" "$tr7_status"
}

run_error() {
  idx=$1
  src=$2
  name="err-$(basename "$src" .adb)"
  work=$TMP/jobs/$idx

  run_compiler guile "$work/scheme" "$TIMEOUT" "" \
    "$work/guile.stdout" "$work/guile.stderr" "$src"
  scheme_status=$?
  judge "$idx" "$name" error "$TIMEOUT" "$scheme_status"
}

run_package() {
  idx=$1
  main=$2
  dir=$(dirname "$main")
  name="pkg-$(basename "$dir")"
  work=$TMP/jobs/$idx
  mkdir -p "$work/scheme" "$work/tr7"
  cp "$dir"/*.ads "$dir"/*.adb "$work/scheme/" 2>/dev/null || true
  cp "$dir"/*.ads "$dir"/*.adb "$work/tr7/" 2>/dev/null || true

  set --
  for f in "$work/scheme"/*.ads "$work/scheme"/*.adb; do
    [ -f "$f" ] || continue
    set -- "$@" "$f"
  done
  run_compiler guile "$work/scheme" "$PACKAGE_TIMEOUT" "" \
    "$work/guile.stdout" "$work/guile.stderr" "$@"
  scheme_status=$?

  tr7_status=
  if [ "$CHECK_OUTPUT" = 1 ] && [ "$scheme_status" -eq 0 ]; then
    set --
    for f in "$work/tr7"/*.ads "$work/tr7"/*.adb; do
      [ -f "$f" ] || continue
      set -- "$@" "$f"
    done
    run_compiler tr7 "$work/tr7" "$PACKAGE_TIMEOUT" "" \
      "$work/tr7.stdout" "$work/tr7.stderr" "$@"
    tr7_status=$?
  fi

  judge "$idx" "$name" ok "$PACKAGE_TIMEOUT" "$scheme_status" "$tr7_status"
}

warm_guile_cache

idx=0
for src in "$ROOT"/tests/cases/*.adb "$ROOT"/tests/regressions/*.adb \
           "$ROOT"/examples/*.adb; do
  [ -f "$src" ] || continue
  idx=$((idx + 1))
  wait_for_slot
  ( trap - EXIT INT TERM HUP; run_single "$idx" "$src" ) &
  active_pids="${active_pids:+$active_pids }$!"
  running=$((running + 1))
done

for src in "$ROOT"/tests/errors/*.adb; do
  [ -f "$src" ] || continue
  idx=$((idx + 1))
  wait_for_slot
  ( trap - EXIT INT TERM HUP; run_error "$idx" "$src" ) &
  active_pids="${active_pids:+$active_pids }$!"
  running=$((running + 1))
done

for main in "$ROOT"/tests/packages/*/main.adb; do
  [ -f "$main" ] || continue
  idx=$((idx + 1))
  wait_for_slot
  ( trap - EXIT INT TERM HUP; run_package "$idx" "$main" ) &
  active_pids="${active_pids:+$active_pids }$!"
  running=$((running + 1))
done

total=$idx
for pid in $active_pids; do
  wait "$pid" 2>/dev/null || :
done
active_pids=""
running=0

pass=0
fail=0
timedout=0
i=1
while [ "$i" -le "$total" ]; do
  status=$(cat "$TMP/res/$i.status" 2>/dev/null || :)
  case "$status" in
    pass)
      pass=$((pass + 1))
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
      printf '%-28s %s\n' "test-$i" "FAIL (runner error)"
      ;;
  esac
  i=$((i + 1))
done

echo "guile smoke: $pass passed, $fail failed, $timedout timed out ($total total)"
[ "$fail" -eq 0 ] && [ "$timedout" -eq 0 ]
