#!/bin/sh
# Differential test runner: GNAT is the oracle, tr7-ada is the subject.
set -u
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
TR7ADA="$ROOT/tools/tr7-ada"
# Per-command limit in seconds; TIMEOUT=0 disables it. Generous enough for a
# GNAT build plus run, but bounded so a hanging test cannot block the suite.
TIMEOUT=${TIMEOUT:-120}

. "$ROOT/tools/common.sh"
require_tr7_host
check_timeout "$TIMEOUT" "$(basename "$0")"
init_job_runner "$(basename "$0")" tr7-ada-tests

pass=0
fail=0
skip=0
timedout=0
have_gnat=no
command -v gnatmake >/dev/null 2>&1 && have_gnat=yes

mkdir -p "$TMP/res" "$TMP/jobs"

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

# Verify parse/structural check only when the full run failed. The full run
# parses the same units first, so this preserves the "FAIL (parse)" result
# while avoiding a second TR7 startup for every passing test.
parse_check_failed() {
  pc_idx=$1
  pc_name=$2
  pc_work=$3
  pc_sdir=$4
  shift 4
  (cd "$pc_sdir" && run_with_timeout "$TIMEOUT" "$TR7ADA" --check "$@" >"$pc_work/$pc_name.check" 2>&1)
  pc_status=$?
  if is_timeout_status "$pc_status"; then
    report_result "$pc_idx" "$pc_name" "TIMEOUT (check, ${TIMEOUT}s)" timeout "$pc_work/$pc_name.check"
    return 0
  fi
  if [ "$pc_status" -ne 0 ]; then
    report_result "$pc_idx" "$pc_name" "FAIL (parse)" fail "$pc_work/$pc_name.check"
    return 0
  fi
  return 1
}

run_single() {
  idx=$1
  src=$2
  name=$(basename "$src" .adb)
  srcdir=$(dirname "$src")
  work="$TMP/jobs/$idx/$name"
  sdir="$work/scheme"
  gdir="$work/gnat"
  mkdir -p "$sdir" "$gdir"
  stdin_file="$srcdir/$name.stdin"

  if [ -f "$stdin_file" ]; then
    (cd "$sdir" && run_with_timeout "$TIMEOUT" "$TR7ADA" "$src" <"$stdin_file" >"$work/$name.scheme" 2>&1)
  else
    (cd "$sdir" && run_with_timeout "$TIMEOUT" "$TR7ADA" "$src" >"$work/$name.scheme" 2>&1)
  fi
  scheme_status=$?
  if is_timeout_status "$scheme_status"; then
    report_result "$idx" "$name" "TIMEOUT (${TIMEOUT}s)" timeout "$work/$name.scheme"
    return 0
  fi

  if [ "$scheme_status" -ne 0 ]; then
    if parse_check_failed "$idx" "$name" "$work" "$sdir" "$src"; then
      return 0
    fi
  fi

  if [ "$have_gnat" = no ]; then
    if [ "$scheme_status" -ne 0 ]; then
      report_result "$idx" "$name" "FAIL (exit $scheme_status; no GNAT oracle)" fail
    else
      report_result "$idx" "$name" "PASS (no GNAT oracle)" pass
    fi
    return 0
  fi

  cp "$src" "$gdir/"
  (cd "$gdir" && run_with_timeout "$TIMEOUT" gnatmake -q -gnat2022 "$(basename "$src")" \
     -o "$name.bin" >"$work/$name.ada-build" 2>&1)
  gnat_build_status=$?
  if is_timeout_status "$gnat_build_status"; then
    report_result "$idx" "$name" "TIMEOUT (GNAT build, ${TIMEOUT}s)" timeout "$work/$name.ada-build"
    return 0
  fi
  if [ "$gnat_build_status" -ne 0 ]; then
    report_result "$idx" "$name" "SKIP (GNAT cannot build the test)" skip
    return 0
  fi

  if [ -f "$stdin_file" ]; then
    (cd "$gdir" && run_with_timeout "$TIMEOUT" "./$name.bin" <"$stdin_file" >"$work/$name.gnat" 2>&1)
  else
    (cd "$gdir" && run_with_timeout "$TIMEOUT" "./$name.bin" >"$work/$name.gnat" 2>&1)
  fi
  gnat_status=$?
  if is_timeout_status "$gnat_status"; then
    report_result "$idx" "$name" "TIMEOUT (GNAT run, ${TIMEOUT}s)" timeout "$work/$name.gnat"
    return 0
  fi

  if [ "$scheme_status" -ne "$gnat_status" ]; then
    report_result "$idx" "$name" "FAIL (exit $scheme_status, GNAT $gnat_status)" fail
  elif ! diff -u "$work/$name.gnat" "$work/$name.scheme" >"$work/$name.diff"; then
    report_result "$idx" "$name" "FAIL (output differs)" fail "$work/$name.diff"
  else
    report_result "$idx" "$name" "PASS" pass
  fi
}

run_error() {
  idx=$1
  src=$2
  name="err-$(basename "$src" .adb)"
  work="$TMP/jobs/$idx/$name"
  mkdir -p "$work/scheme"
  (cd "$work/scheme" && run_with_timeout "$TIMEOUT" "$TR7ADA" "$src" >"$work/$name.out" 2>&1)
  error_status=$?
  if is_timeout_status "$error_status"; then
    report_result "$idx" "$name" "TIMEOUT (${TIMEOUT}s)" timeout "$work/$name.out"
  elif [ "$error_status" -eq 0 ]; then
    report_result "$idx" "$name" "FAIL (expected an error)" fail
  else
    report_result "$idx" "$name" "PASS" pass
  fi
}

run_package() {
  idx=$1
  main=$2
  dir=$(dirname "$main")
  name="pkg-$(basename "$dir")"
  work="$TMP/jobs/$idx/$name"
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

  (cd "$sdir" && run_with_timeout "$TIMEOUT" "$TR7ADA" "$@" >"$work/$name.scheme" 2>&1)
  scheme_status=$?
  if is_timeout_status "$scheme_status"; then
    report_result "$idx" "$name" "TIMEOUT (${TIMEOUT}s)" timeout "$work/$name.scheme"
    return 0
  fi

  if [ "$scheme_status" -ne 0 ]; then
    if parse_check_failed "$idx" "$name" "$work" "$sdir" "$@"; then
      return 0
    fi
  fi

  if [ "$have_gnat" = no ]; then
    if [ "$scheme_status" -ne 0 ]; then
      report_result "$idx" "$name" "FAIL (exit $scheme_status; no GNAT oracle)" fail
    else
      report_result "$idx" "$name" "PASS (no GNAT oracle)" pass
    fi
    return 0
  fi

  (cd "$gdir" && run_with_timeout "$TIMEOUT" gnatmake -q -gnat2022 main.adb \
     -o main.bin >"$work/$name.ada-build" 2>&1)
  gnat_build_status=$?
  if is_timeout_status "$gnat_build_status"; then
    report_result "$idx" "$name" "TIMEOUT (GNAT build, ${TIMEOUT}s)" timeout "$work/$name.ada-build"
    return 0
  fi
  if [ "$gnat_build_status" -ne 0 ]; then
    report_result "$idx" "$name" "SKIP (GNAT cannot build the test)" skip
    return 0
  fi

  (cd "$gdir" && run_with_timeout "$TIMEOUT" ./main.bin >"$work/$name.gnat" 2>&1)
  gnat_status=$?
  if is_timeout_status "$gnat_status"; then
    report_result "$idx" "$name" "TIMEOUT (GNAT run, ${TIMEOUT}s)" timeout "$work/$name.gnat"
    return 0
  fi

  if [ "$scheme_status" -ne "$gnat_status" ]; then
    report_result "$idx" "$name" "FAIL (exit $scheme_status, GNAT $gnat_status)" fail
  elif ! diff -u "$work/$name.gnat" "$work/$name.scheme" >"$work/$name.diff"; then
    report_result "$idx" "$name" "FAIL (output differs)" fail "$work/$name.diff"
  else
    report_result "$idx" "$name" "PASS" pass
  fi
}

idx=0
for src in "$ROOT"/tests/cases/*.adb "$ROOT"/tests/regressions/*.adb "$ROOT"/examples/*.adb; do
  [ -f "$src" ] || continue
  idx=$((idx + 1))
  wait_for_slot
  ( trap - EXIT INT TERM HUP; run_single "$idx" "$src" ) &
  active_pids="${active_pids:+$active_pids }$!"
  running=$((running + 1))
done

# Negative tests: these must be rejected (parse, check or execution error).
for src in "$ROOT"/tests/errors/*.adb; do
  [ -f "$src" ] || continue
  idx=$((idx + 1))
  wait_for_slot
  ( trap - EXIT INT TERM HUP; run_error "$idx" "$src" ) &
  active_pids="${active_pids:+$active_pids }$!"
  running=$((running + 1))
done

# Multi-unit package tests: each directory has main.adb plus supporting units.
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
      printf '%-28s %s\n' "test-$i" "FAIL (runner error)"
      ;;
  esac
  i=$((i + 1))
done

printf '\n%d passed, %d failed, %d skipped, %d timed out\n' \
  "$pass" "$fail" "$skip" "$timedout"
[ "$fail" -eq 0 ] && [ "$skip" -eq 0 ] && [ "$timedout" -eq 0 ]
