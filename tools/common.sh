# Shared job-runner helpers for the shell test harnesses.
# Sourced by tools/run-tests.sh, tools/run-acats.sh and tools/run-guile-smoke.sh.

# Exit code used by timeout(1) when the limit expired (128 + TERM), and the
# SIGKILL variant (128 + KILL) some implementations return instead.
is_timeout_status() {
  case "${1:-}" in
    124|137) return 0 ;;
    *) return 1 ;;
  esac
}

# check_timeout SECONDS NAME: fail early on a typo that would disable the limit.
check_timeout() {
  case "${1:-}" in
    ''|*[!0-9]*)
      echo "$2: timeout must be a non-negative integer, got '${1:-}'" >&2
      exit 2
      ;;
  esac
}

# run_with_timeout SECONDS COMMAND [ARG...]: run under timeout(1) when the host
# provides it. Zero or empty SECONDS disables the limit.
run_with_timeout() {
  rwt_seconds=$1
  shift
  case "$rwt_seconds" in
    ''|0|*[!0-9]*) "$@" ;;
    *)
      if command -v timeout >/dev/null 2>&1; then
        timeout "$rwt_seconds" "$@"
      else
        "$@"
      fi
      ;;
  esac
}

require_tr7_host() {
  if [ ! -x "$ROOT/build/tr7i" ]; then
    echo "$(basename "$0"): build/tr7i not found; run 'make host' first" >&2
    exit 2
  fi
}

init_job_runner() {
  RUNNER_NAME=$1
  TMP_PREFIX=$2

  # JOBS overrides auto-detection; cap the detected default to avoid
  # oversubscribing memory-bound TR7 processes on large hosts.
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
      echo "$RUNNER_NAME: JOBS must be a positive integer" >&2
      exit 2
      ;;
  esac
  if [ "$max_jobs" -lt 1 ]; then
    echo "$RUNNER_NAME: JOBS must be a positive integer" >&2
    exit 2
  fi

  TMP=$(mktemp -d "${TMPDIR:-/tmp}/$TMP_PREFIX.XXXXXX")
  active_pids=""
  running=0
  job_seq=0
  # A fifo of completion tokens lets wait_for_slot wait for *any* finished
  # worker instead of the oldest pid, so one slow test cannot stall the pool.
  SLOT_FIFO=""
  if mkfifo "$TMP/slot.fifo" 2>/dev/null && exec 3<>"$TMP/slot.fifo" 2>/dev/null; then
    SLOT_FIFO="$TMP/slot.fifo"
  fi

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

  remove_active_pid() {
    rap_target=$1
    rap_new=""
    for rap_pid in $active_pids; do
      if [ "$rap_pid" != "$rap_target" ]; then
        rap_new="${rap_new:+$rap_new }$rap_pid"
      fi
    done
    active_pids=$rap_new
  }

  start_job() {
    job_seq=$((job_seq + 1))
    sj_seq=$job_seq
    (
      trap - EXIT INT TERM HUP
      if [ -n "$SLOT_FIFO" ]; then
        trap 'printf "%s\n" "'"$sj_seq"'" >&3 2>/dev/null || :' EXIT
      fi
      "$@"
    ) &
    sj_pid=$!
    eval "job_pid_$sj_seq=$sj_pid"
    active_pids="${active_pids:+$active_pids }$sj_pid"
    running=$((running + 1))
  }

  wait_for_slot() {
    if [ "$running" -lt "$max_jobs" ]; then
      return 0
    fi
    if [ -n "$SLOT_FIFO" ]; then
      read -r slot_seq <&3 || slot_seq=
      if [ -n "$slot_seq" ]; then
        eval "slot_pid=\${job_pid_$slot_seq:-}"
        if [ -n "$slot_pid" ]; then
          remove_active_pid "$slot_pid"
          wait "$slot_pid" 2>/dev/null || :
          eval "unset job_pid_$slot_seq" 2>/dev/null || :
        fi
      fi
      running=$((running - 1))
      return 0
    fi
    set -- $active_pids
    first=$1
    shift
    active_pids="$*"
    wait "$first" 2>/dev/null || :
    running=$((running - 1))
  }
}
