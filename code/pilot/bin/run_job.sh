#!/bin/bash
# Launch one pilot R job (breakage 3-6, 16, 19).
#   run_job.sh [--class sim|light] [--step STEP] [--watchdog CAP_CORE_H --record FILE
#              [--arm ARM] [--unit-index K] [--run-id ID]] <job_name> <cpus> <script.R> [script args...]
#
# --watchdog: start pilot/bin/watchdog.sh on this job's systemd scope with the given hard cap
#   (allocated core-hours; the caller computes it from realized spend). The watchdog appends the
#   guard run record to --record; the job is handed PILOT_BREAKDOWN_FILE (results/jobs/<job>.breakdown.csv)
#   and the record carries that file's replicate breakdown.
#
# - explicit environment: the job starts from `env -i`; only the variables listed in
#   JOBENV below reach R (HOME, PATH, R_LIBS = frozen + comparator library,
#   BATON_DISABLE_KSNAP=1, SLURM_CPUS_PER_TASK, R_PARALLEL_PORT, PILOT_*). Every one is
#   echoed in the log header. XDG_RUNTIME_DIR/DBUS_SESSION_BUS_ADDRESS are passed so
#   that tests can launch nested jobs; they do not affect R.
# - R_PARALLEL_PORT comes from the flock-protected registry (port_registry.sh) and is
#   held by this script's pid until the job ends.
# - class sim (default) refuses to start while another sim-class pilot job is live or
#   another R process is running (PILOT_FORCE=1 overrides the R-process check only,
#   after inspection; the header logs the forced flag and the other R processes).
# - cgroup CPU accounting through `systemd-run --user --scope`; one row appended to
#   results/diag_ledger.csv: allocated core-h = wall x cpus; cgroup core-h beside it.
set -euo pipefail
CLASS=sim; STEP=""; WDCAP=""; WDREC=""; WDARM="diag"; WDUIDX="NA"; WDRUN="NA"
while [[ "${1:-}" == --* ]]; do
  case "$1" in
    --class) CLASS=$2; shift 2 ;;
    --step) STEP=$2; shift 2 ;;
    --watchdog) WDCAP=$2; shift 2 ;;
    --record) WDREC=$(readlink -f "$2"); shift 2 ;;
    --arm) WDARM=$2; shift 2 ;;
    --unit-index) WDUIDX=$2; shift 2 ;;
    --run-id) WDRUN=$2; shift 2 ;;
    *) echo "unknown option $1" >&2; exit 2 ;;
  esac
done
[ $# -ge 3 ] || { echo "usage: $0 [--class sim|light] [--step S] <job_name> <cpus> <script.R> [args]" >&2; exit 2; }
NAME=$1; CPUS=$2; SCRIPT=$(readlink -f "$3"); shift 3
[[ "$CPUS" =~ ^[0-9]+$ ]] && [ "$CPUS" -ge 1 ] || { echo "cpus must be a positive integer" >&2; exit 2; }
[[ "$NAME" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "job_name: letters, digits, _ . - only" >&2; exit 2; }
[ -f "$SCRIPT" ] || { echo "no such script $SCRIPT" >&2; exit 2; }
[[ "$CLASS" == sim || "$CLASS" == light ]] || { echo "class must be sim or light" >&2; exit 2; }
if [ -n "$WDCAP" ] && [ -z "$WDREC" ]; then echo "--watchdog needs --record" >&2; exit 2; fi
if [ -n "$WDREC" ]; then
  awk -v c="$WDCAP" 'BEGIN{exit !(c ~ /^[0-9]+([.][0-9]+)?$/ && c+0 > 0)}' || {
    echo "--record requires a positive --watchdog cap" >&2; exit 2;
  }
fi

PILOT_DIR=${PILOT_DIR:-$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)}
RES=$(readlink -f "${PILOT_RESULTS:-$PILOT_DIR/results}")
FROZEN=${PILOT_FROZEN_LIB:-/home/USER/R_libs_frozen/jasa_r1_v040}
COMP=${PILOT_COMP_LIB:-/home/USER/R_libs_frozen/jasa_r1_pilot_comp}
REG="$RES/port_registry"
mkdir -p "$RES/jobs"
LOG="$RES/jobs/$NAME.log"
CGF="$RES/jobs/$NAME.cgroup"
[ ! -e "$LOG" ] || { echo "log $LOG exists; choose a new job_name" >&2; exit 2; }

if [ "$CLASS" = sim ] && [ "${PILOT_FORCE:-0}" != 1 ]; then
  # R interpreter processes (Rscript execs R). Any one of them may be a simulator job;
  # inspect and rerun with PILOT_FORCE=1 only if none is (the decision is logged).
  others=$(pgrep -ax R || true)
  if [ -n "$others" ]; then
    echo "refusing sim job: other R processes are running (PILOT_FORCE=1 after inspection):" >&2
    echo "$others" | cut -c1-200 >&2; exit 4
  fi
fi

PORT=$(PILOT_PORT_REGISTRY="$REG" "$PILOT_DIR/bin/port_registry.sh" alloc $$ "$CLASS" "$NAME")
release() { PILOT_PORT_REGISTRY="$REG" "$PILOT_DIR/bin/port_registry.sh" release $$ || true; }
trap release EXIT

JOBENV=(
  HOME="$HOME"
  PATH=/usr/local/bin:/usr/bin:/bin
  LANG=C.UTF-8
  TZ=America/New_York
  R_LIBS="$FROZEN:$COMP"
  BATON_DISABLE_KSNAP=1
  SLURM_CPUS_PER_TASK="$CPUS"
  R_PARALLEL_PORT="$PORT"
  PILOT_ROOT="$PILOT_DIR"
  PILOT_JOB_PID=$$
  PILOT_JOB_NAME="$NAME"
  PILOT_JOB_CPUS="$CPUS"
  PILOT_JOB_CLASS="$CLASS"
  PILOT_PORT_REGISTRY="$REG"
  XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-}"
  DBUS_SESSION_BUS_ADDRESS="${DBUS_SESSION_BUS_ADDRESS:-}"
)
[ -n "${PILOT_PRODUCTION:-}" ] && JOBENV+=(PILOT_PRODUCTION="$PILOT_PRODUCTION")
[ -n "${PILOT_LIVE_PSA:-}" ] && JOBENV+=(PILOT_LIVE_PSA="$PILOT_LIVE_PSA")
for v in PILOT_FROZEN_LIB PILOT_COMP_LIB PILOT_F0_DIR PILOT_RESULTS; do [ -n "${!v:-}" ] && JOBENV+=("$v=${!v}"); done
BDF="$RES/jobs/$NAME.breakdown.csv"
[ -n "$WDCAP" ] && JOBENV+=(PILOT_BREAKDOWN_FILE="$BDF")

{
  echo "== PILOT JOB HEADER =="
  echo "  job_name   $NAME"
  echo "  class      $CLASS"
  echo "  step       $STEP"
  echo "  script     $SCRIPT $*"
  echo "  cpus       $CPUS"
  echo "  port       $PORT"
  echo "  owner_pid  $$"
  echo "  host       $(hostname)"
  echo "  start      $(date -Is)"
  echo "  loadavg    $(cat /proc/loadavg)"
  echo "  forced     ${PILOT_FORCE:-0}"
  echo "  watchdog   ${WDCAP:-none} record=${WDREC:-none} arm=$WDARM unit=$WDUIDX run_id=$WDRUN"
  echo "  other_R    $(pgrep -ax R | cut -c1-120 | tr '\n' '|')"
  echo "  pilot_git  $(git -C "$PILOT_DIR" rev-parse HEAD 2>/dev/null) dirty=$(git -C "$PILOT_DIR" status --porcelain -- . 2>/dev/null | wc -l)"
  echo "  f0_git     $(git -C "${PILOT_F0_DIR:-/home/USER/Downloads/atbo-f0}" rev-parse HEAD 2>/dev/null)"
  echo "== JOB ENVIRONMENT (complete; env -i) =="
} > "$LOG"

RCF="$RES/jobs/$NAME.rc"
rm -f "$RCF" "$RCF.tmp"
T0=$(date +%s.%N)
SCOPE_UNIT="pilot_${NAME//./_}_$$"
PENDING="$RES/jobs/$NAME.pending"
# Survives a killed launcher/reboot. Any unresolved marker blocks production
# admission until its actual spend and status have been reconciled.
printf 'scope=%s start=%s cpus=%s cap=%s records=%s run_id=%s\n' \
  "$SCOPE_UNIT" "$T0" "$CPUS" "$WDCAP" "$WDREC" "$WDRUN" > "$PENDING"
WDPID=""
if [ -n "$WDCAP" ]; then
  "$PILOT_DIR/bin/watchdog.sh" --unit "$SCOPE_UNIT" --alloc-cpus "$CPUS" --cap-core-h "$WDCAP" \
    --record "$WDREC" --start-epoch "$T0" --arm "$WDARM" --unit-index "$WDUIDX" --run-id "$WDRUN" \
    --breakdown "$BDF" --rc-file "$RCF" >> "$LOG.watchdog" 2>&1 &
  WDPID=$!
fi
set +e
setsid systemd-run --user --scope -q -p CPUAccounting=yes --unit="$SCOPE_UNIT" \
  env -i "${JOBENV[@]}" /bin/bash -c '
    env | sort | sed "s/^/  /"
    echo "== JOB OUTPUT =="
    Rscript "$@"
    rc=$?
    cg=$(sed -n "s/^0:://p" /proc/self/cgroup)
    cat "/sys/fs/cgroup$cg/cpu.stat" > "'"$CGF"'"
    exit $rc' _ "$SCRIPT" "$@" >> "$LOG" 2>&1 &
JOBPID=$!
MONITOR_FAILED=0
while kill -0 "$JOBPID" 2>/dev/null; do
  OVER=0
  if [ -n "$WDCAP" ]; then
    OVER=$(awk -v s="$T0" -v n="$(date +%s.%N)" -v c="$CPUS" -v cap="$WDCAP" \
      'BEGIN{print ((n-s)*c/3600 > cap) ? 1 : 0}')
  fi
  if [ "$OVER" -eq 1 ] || { [ -n "$WDPID" ] && ! kill -0 "$WDPID" 2>/dev/null; }; then
    # Do not leave a live job running after its monitor dies (including D-Bus
    # failures). The separate process group is independent of systemctl.
    MONITOR_FAILED=1
    kill -KILL -- "-$JOBPID" 2>/dev/null || true
    break
  fi
  sleep 0.1
done
wait "$JOBPID"; RC=$?
# Exit code file for the watchdog (written immediately, atomically; read to tell a failed job from a
# completed one). Covers the case where the scope ended under the cap but R exited non-zero.
echo "$RC" > "$RCF.tmp" && mv "$RCF.tmp" "$RCF"
WDRC=NA
if [ -n "$WDPID" ]; then wait "$WDPID"; WDRC=$?; fi
if [ "$MONITOR_FAILED" -ne 0 ] || { [ "$WDRC" != NA ] && [ "$WDRC" -ne 0 ]; }; then
  [ "$RC" -ne 0 ] || RC=5
fi
set -e
T1=$(date +%s.%N)
USAGE=$(awk '$1 == "usage_usec" {print $2}' "$CGF" 2>/dev/null || echo NA)
WALL=$(echo "$T1 - $T0" | bc -l)
ALLOC_H=$(echo "$WALL * $CPUS / 3600" | bc -l)
CG_H=$( [ "$USAGE" != NA ] && echo "$USAGE / 1000000 / 3600" | bc -l || echo NA)
{
  echo "== JOB END =="
  printf "  rc %s wall_s %.1f alloc_core_h %.5f cgroup_core_h %s watchdog_rc %s\n" "$RC" "$WALL" "$ALLOC_H" "$CG_H" "$WDRC"
} >> "$LOG"
(
  flock -w 60 8
  REC_TOKEN=""
  # A command-line --record argument is not evidence that a row was written.
  if [ -s "$WDREC" ] && awk -F, -v id="$SCOPE_UNIT" 'NR>1 && $1==id {n++} END{exit !(n==1)}' "$WDREC"; then
    REC_TOKEN=" recorded=$WDREC:$WDRUN record_id=$SCOPE_UNIT"
  fi
  printf "%s,%s,%s,%s,%.6f,%s,%s\n" "${STEP:-$NAME}" "$(date -d @"${T0%.*}" -Is)" "$(date -d @"${T1%.*}" -Is)" \
    "$CPUS" "$ALLOC_H" "$( [ "$CG_H" != NA ] && printf %.6f "$CG_H" || echo NA)" \
    "job=$NAME class=$CLASS port=$PORT rc=$RC script=$(basename "$SCRIPT")$REC_TOKEN" >> "$RES/diag_ledger.csv"
) 8>"$RES/diag_ledger.csv.lock"
if [ -z "$WDREC" ] || { [ -s "$WDREC" ] && awk -F, -v id="$SCOPE_UNIT" 'NR>1 && $1==id {n++} END{exit !(n==1)}' "$WDREC"; }; then
  rm -f "$PENDING"
fi
echo "$NAME rc=$RC wall_s=$(printf %.1f "$WALL") alloc_core_h=$(printf %.4f "$ALLOC_H") log=$LOG"
exit $RC
