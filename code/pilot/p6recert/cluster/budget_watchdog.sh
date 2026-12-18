#!/bin/bash
# Session-independent budget watchdog for the Option B P6 recertification array (PI rulings Sections 18-22).
# Spend = sum over the array's top-level task records (sacct -X, so steps are not double-counted) of CPUTimeRAW
# (= AllocCPUS x Elapsed, for running and completed tasks). Hold unstarted tasks at HOLD_AT; cancel the array at
# CANCEL_AT. Fail closed: 4 consecutive failed polls -> hold; 12 (6 min) -> cancel. On SIGTERM or exit before the
# array ends -> hold unstarted tasks.
#SBATCH --job-name=p6r_watchdog
#SBATCH --partition=general
#SBATCH --cpus-per-task=1
#SBATCH --mem=1G
#SBATCH --time=06:00:00
#SBATCH --nice=0
#SBATCH --signal=B:TERM@60
J=${1:?array job id}; HOLD_AT=${2:-195}; CANCEL_AT=${3:-215}; POLL=30
LOG=/proj/LAB/USER/e2_ll/harness_p6recert/logs/budget_watchdog_${J}.log
fails=0; held=0; done_ok=0; cancelling=0
log() { echo "$(date -Is) $*" >> "$LOG"; }
hold() { [ "$held" = 1 ] && return; scontrol hold "$J" 2>>"$LOG" && held=1; log "HOLD unstarted tasks: $1"; }
on_exit() { [ "$done_ok" = 1 ] || hold "watchdog exiting before array end (fail closed)"; }
trap on_exit EXIT
trap 'log "SIGTERM"; exit 0' TERM
ge() { awk -v a="$1" -v b="$2" 'BEGIN{exit !(a >= b)}'; }
log "start array=$J hold_at=$HOLD_AT cancel_at=$CANCEL_AT poll=${POLL}s"
while :; do
  out=$(sacct -j "$J" -X -n -P -o JobID,State,CPUTimeRAW 2>/dev/null); rc1=$?
  q=$(squeue -j "$J" -h -r -o "%T" 2>/dev/null); rc2=$?
  if [ $rc1 -ne 0 ] || [ $rc2 -ne 0 ] || [ -z "$out" ]; then
    fails=$((fails + 1)); log "monitor failure $fails (sacct $rc1, squeue $rc2)"
    [ $fails -ge 4 ] && hold "monitoring failed $fails polls"
    if [ $fails -ge 12 ]; then cancelling=1; scancel "$J" 2>>"$LOG"; log "CANCEL requested: monitoring failed $fails polls (rc $?)"; fi
    sleep $POLL; continue
  fi
  fails=0
  used=$(echo "$out" | awk -F'|' '$1 ~ /_[0-9]+$/ {s += $3} END {printf "%.2f", s / 3600}')
  # active = every task squeue still lists (RUNNING, CONFIGURING, COMPLETING, ...); pend = PENDING only
  pend=$(echo "$q" | grep -c '^PENDING$'); active=$(echo "$q" | grep -c .); run=$((active - pend))
  log "used=$used run=$run pend=$pend held=$held"
  if [ "$cancelling" = 1 ] && [ "$active" = 0 ]; then log "cancel confirmed: no task listed, used=$used"; done_ok=1; exit 3; fi
  if [ "$cancelling" = 1 ] || ge "$used" "$CANCEL_AT"; then cancelling=1; scancel "$J" 2>>"$LOG"; log "CANCEL at used=$used (rc $?; retried each poll until no task listed)"; sleep $POLL; continue; fi
  if [ "$pend" -gt 0 ] && ge "$used" "$HOLD_AT"; then hold "used=$used >= $HOLD_AT"; fi
  if [ "$active" = 0 ]; then log "array finished used=$used"; done_ok=1; exit 0; fi
  if [ "$run" = 0 ] && [ "$held" = 1 ]; then log "only held tasks remain used=$used; escalate"; done_ok=1; exit 4; fi
  sleep $POLL
done
