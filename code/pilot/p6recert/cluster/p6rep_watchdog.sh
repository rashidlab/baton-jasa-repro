#!/bin/bash
# Session-independent budget watchdog for the P6 verification array of the 10 reported designs
# (p6-reported-designs-prelaunch-2026-10-20.md Section 5; rulings Sections 22-23). The E2 watchdog
# (budget_watchdog.sh) with this array's thresholds and log path; logic unchanged.
# Spend = sum over the array's top-level task records (sacct -X, so steps are not double-counted) of CPUTimeRAW
# (= AllocCPUS x Elapsed, for running and completed tasks). Hold unstarted tasks at HOLD_AT (85); cancel the array at
# CANCEL_AT (93); ceiling 100 (not guaranteed: residual risk if both monitoring layers are lost). Fail closed: 4
# consecutive failed polls -> hold; 12 -> cancel. On SIGTERM or exit before the array ends -> hold unstarted tasks.
# Each sacct/squeue call is bounded by `timeout QT` (arg 5, default 10 s; a hung call counts as a failed poll), so a
# failed poll lasts at most POLL + 2 x QT and the fail-closed cancel fires within 12 x (POLL + 2 QT) = 7 min.
# Poll interval (arg 4) defaults to 15 s, not E2's 30 s: with the array throttled to 2 concurrent 19-core tasks this keeps
# the worst-case overshoot under the 100 ceiling on both the normal and the fail-closed path (report, watchdog section).
# Spend counts allocation records only (sacct -X): an allocation's CPUTimeRAW = AllocCPUS x Elapsed covers every step
# inside it, and for a RUNNING task Elapsed is computed to the moment of the query.
# Test hooks only: P6REP_WD_LOG (log file); mock sacct/squeue/scontrol/scancel injected through PATH by
# p6rep_watchdog_test.sh. The production command sets neither.
#SBATCH --job-name=p6rep_watchdog
#SBATCH --partition=general
#SBATCH --cpus-per-task=1
#SBATCH --mem=1G
#SBATCH --time=06:00:00
#SBATCH --nice=0
#SBATCH --signal=B:TERM@60
J=${1:?array job id}; HOLD_AT=${2:-85}; CANCEL_AT=${3:-93}; POLL=${4:-15}; QT=${5:-10}
LOG=${P6REP_WD_LOG:-/proj/LAB/USER/e2_ll/harness_p6reported/logs/budget_watchdog_${J}.log}
fails=0; held=0; done_ok=0; cancelling=0
log() { echo "$(date -Is) $*" >> "$LOG"; }
hold() { [ "$held" = 1 ] && return; timeout "$QT" scontrol hold "$J" 2>>"$LOG" && held=1; log "HOLD unstarted tasks: $1"; }
on_exit() { [ "$done_ok" = 1 ] || hold "watchdog exiting before array end (fail closed)"; }
trap on_exit EXIT
trap 'log "SIGTERM"; exit 0' TERM
ge() { awk -v a="$1" -v b="$2" 'BEGIN{exit !(a >= b)}'; }
log "start array=$J hold_at=$HOLD_AT cancel_at=$CANCEL_AT poll=${POLL}s query_timeout=${QT}s host=$(hostname -s) pid=$$"
while :; do
  out=$(timeout "$QT" sacct -j "$J" -X -n -P -o JobID,State,CPUTimeRAW 2>/dev/null); rc1=$?
  q=$(timeout "$QT" squeue -j "$J" -h -r -o "%T" 2>/dev/null); rc2=$?
  if [ $rc1 -ne 0 ] || [ $rc2 -ne 0 ] || [ -z "$out" ]; then
    fails=$((fails + 1)); log "monitor failure $fails (sacct $rc1, squeue $rc2)"
    [ $fails -ge 4 ] && hold "monitoring failed $fails polls"
    if [ $fails -ge 12 ]; then cancelling=1; timeout "$QT" scancel "$J" 2>>"$LOG"; log "CANCEL requested: monitoring failed $fails polls (rc $?)"; fi
    sleep $POLL; continue
  fi
  fails=0
  used=$(echo "$out" | awk -F'|' '$1 ~ /_[0-9]+$/ {s += $3} END {printf "%.2f", s / 3600}')
  pend=$(echo "$q" | grep -c '^PENDING$'); active=$(echo "$q" | grep -c .); run=$((active - pend))
  log "used=$used run=$run pend=$pend held=$held"
  if [ "$cancelling" = 1 ] && [ "$active" = 0 ]; then log "cancel confirmed: no task listed, used=$used"; done_ok=1; exit 3; fi
  if [ "$cancelling" = 1 ] || ge "$used" "$CANCEL_AT"; then cancelling=1; timeout "$QT" scancel "$J" 2>>"$LOG"; log "CANCEL at used=$used (rc $?; retried each poll until no task listed)"; sleep $POLL; continue; fi
  if [ "$pend" -gt 0 ] && ge "$used" "$HOLD_AT"; then hold "used=$used >= $HOLD_AT"; fi
  if [ "$active" = 0 ]; then log "array finished used=$used"; done_ok=1; exit 0; fi
  if [ "$run" = 0 ] && [ "$held" = 1 ]; then log "only held tasks remain used=$used; escalate"; done_ok=1; exit 4; fi
  sleep $POLL
done
