#!/usr/bin/env bash
# watchdog.sh -- per-job hard runtime cap (pilot-manifest.md Section 7, "Hard runtime cap").
#
# Polls one job's systemd user scope and kills the scope when the job's spend crosses its cap.
# The cap is the budget remaining under the 290 line minus the reserve of 10, computed by the
# caller from realized spend:  Rscript -e 'source("pilot/R/budget_guard.R"); cat(guard_job_cap(SPENT))'
# The constants live only in budget_guard.R; this script takes the cap as an argument.
#
# Spend basis: allocated core-hours = wall x allocated CPUs / 3600 (the guard's basis, spec
# breakage 19). The cgroup's busy core-hours (cpu.stat usage_usec) are also polled; the job is
# killed when EITHER crosses the cap (cgroup busy time cannot exceed allocated time unless the
# job oversubscribes its allocation, in which case the cgroup figure is the honest one).
#
# On exit it appends one run record (the guard's run-record columns plus cap and reason) to
# --record. A killed run's partial ledger is never touched here: it stays where the job wrote it,
# and the record charges the run in full (status "killed").
#
# Usage:
#   watchdog.sh --unit UNIT --alloc-cpus N --cap-core-h X --record FILE
#               [--poll SECONDS] [--start-epoch EPOCH] [--arm ARM] [--unit-index K] [--run-id ID]
#               [--wait-start SECONDS] [--breakdown FILE]
# --breakdown: CSV written by the job (pilot/bin/run_pilot_run.R) with header
#   rep_search,rep_selection,rep_certification,rep_tuning_offset,rep_report,rep_total_workflow
#   and one data row (replicates this job spent, by spec Section 6 category). A new record file
#   gets these six columns after `reason`, so the guard's run record carries the cost breakdown
#   and reconciles with the run's simulation ledger. Missing file (killed job) -> NA. Records
#   appended to an existing file without these columns keep the old format.
# UNIT is the scope name without ".scope", as given to `systemd-run --user --scope --unit=UNIT`.
# --start-epoch: launch time (date +%s.%N) recorded by the launcher; default: when the scope is
# first seen (under-counts wall by at most the scope start latency).
# --rc-file: results/jobs/<job>.rc written by run_job.sh right after the job ends. When the scope ends
#   under the cap, the watchdog waits up to --rc-wait seconds (default 30) for it and records
#   status=error (reason "job exit code N") when N != 0, or status=error (reason "no rc file") if it
#   never appears. Without --rc-file the old behavior (complete whenever under cap) is kept. The kill
#   path is unchanged.
# Exit status: 0 job ended under cap, 3 job killed at cap, 2 usage error, 4 scope never appeared,
# 5 job ended under cap but errored (rc != 0 or no rc file).

set -u
POLL=1; START=""; ARM="diag"; UIDX="NA"; RUNID="NA"; WAITSTART=30
UNIT=""; CPUS=""; CAP=""; RECORD=""; BREAKDOWN=""; RCFILE=""; RCWAIT=30
while [ $# -gt 0 ]; do
  case "$1" in
    --unit) UNIT="$2"; shift 2;;
    --alloc-cpus) CPUS="$2"; shift 2;;
    --cap-core-h) CAP="$2"; shift 2;;
    --record) RECORD="$2"; shift 2;;
    --poll) POLL="$2"; shift 2;;
    --start-epoch) START="$2"; shift 2;;
    --arm) ARM="$2"; shift 2;;
    --unit-index) UIDX="$2"; shift 2;;
    --run-id) RUNID="$2"; shift 2;;
    --wait-start) WAITSTART="$2"; shift 2;;
    --breakdown) BREAKDOWN="$2"; shift 2;;
    --rc-file) RCFILE="$2"; shift 2;;
    --rc-wait) RCWAIT="$2"; shift 2;;
    *) echo "watchdog: unknown argument $1" >&2; exit 2;;
  esac
done
for v in UNIT CPUS CAP RECORD; do
  if [ -z "${!v}" ]; then echo "watchdog: --${v,,} is required (no default)" >&2; exit 2; fi
done
awk -v c="$CAP" 'BEGIN{exit !(c+0 > 0)}' || { echo "watchdog: cap must be > 0 core-hours (got $CAP)" >&2; exit 2; }

SCOPE="${UNIT}.scope"
scope_state() { timeout 1 systemctl --user show -p ActiveState --value "$SCOPE" 2>/dev/null; }
is_active() { [ "$(scope_state)" = "active" ]; }

# wait for the scope to appear
t0=$(date +%s)
until is_active; do
  # Very short jobs may finish between polls. They still need a cost record.
  if [ -n "$RCFILE" ] && [ -s "$RCFILE" ]; then break; fi
  if [ $(( $(date +%s) - t0 )) -ge "$WAITSTART" ]; then echo "watchdog: $SCOPE never became active" >&2; exit 4; fi
  sleep 0.1
done
[ -z "$START" ] && START=$(date +%s.%N)
CG=$(timeout 1 systemctl --user show -p ControlGroup --value "$SCOPE")
STAT="/sys/fs/cgroup${CG}/cpu.stat"

usage_usec=0; status="complete"; reason="ended under cap"
while :; do
  state=$(scope_state); state_rc=$?
  # A failed query is not evidence that the scope has ended. The launcher
  # independently kills the job's process group if this monitor exits early.
  if [ "$state_rc" -ne 0 ] || [ -z "$state" ]; then
    # Normal scope teardown may precede the launcher's rc-file write slightly.
    sleep 0.2
    if [ -n "$RCFILE" ] && [ -s "$RCFILE" ]; then break; fi
    timeout 1 systemctl --user kill --signal=SIGKILL "$SCOPE" 2>/dev/null || true
    status="error"; reason="scope state unknown; protection failed closed"
    break
  fi
  [ "$state" = active ] || {
    if [ "$state" = inactive ] || [ "$state" = failed ]; then break; fi
    timeout 1 systemctl --user kill --signal=SIGKILL "$SCOPE" 2>/dev/null || true
    status="error"; reason="unexpected scope state: $state"; break
  }
  if [ -r "$STAT" ]; then
    u=$(awk '$1=="usage_usec"{print $2}' "$STAT" 2>/dev/null); [ -n "$u" ] && usage_usec=$u
  fi
  now=$(date +%s.%N)
  over=$(awk -v n="$now" -v s="$START" -v c="$CPUS" -v u="$usage_usec" -v cap="$CAP" 'BEGIN{
    a=(n-s)*c/3600; g=u/3.6e9;
    if (a > cap) print "allocated " a " > cap " cap; else if (g > cap) print "cgroup " g " > cap " cap; else print "" }')
  if [ -n "$over" ]; then
    timeout 1 systemctl --user kill --signal=SIGKILL "$SCOPE" 2>/dev/null
    status="killed"; reason="killed at cap: $over"
    for _ in $(seq 1 50); do is_active || break; sleep 0.1; done
    break
  fi
  sleep "$POLL"
done
END=$(date +%s.%N)
if [ "$status" = complete ] && awk -v s="$START" -v e="$END" -v c="$CPUS" -v cap="$CAP" \
  'BEGIN{exit !((e-s)*c/3600 > cap)}'; then
  status="killed"; reason="allocated cap crossed at scope termination"
fi

# Ended under the cap: the R exit code decides complete vs error (run_job.sh writes it right after the job).
if [ "$status" = "complete" ] && [ -n "$RCFILE" ]; then
  w0=$(date +%s.%N)
  until [ -s "$RCFILE" ]; do
    if awk -v n="$(date +%s.%N)" -v s="$w0" -v m="$RCWAIT" 'BEGIN{exit !(n-s >= m)}'; then break; fi
    sleep 0.1
  done
  if [ -s "$RCFILE" ]; then
    jrc=$(tr -d '[:space:]' < "$RCFILE")
    if [ "$jrc" != "0" ]; then status="error"; reason="job exit code $jrc"; fi
  else
    status="error"; reason="no rc file"
  fi
fi

BDCOLS="rep_search,rep_selection,rep_certification,rep_tuning_offset,rep_report,rep_total_workflow"
if [ ! -s "$RECORD" ]; then
  echo "record_id,arm,unit,run_id,workers,wall_s,alloc_core_h,cgroup_core_h,status,cap_core_h,start_epoch,end_epoch,reason,$BDCOLS" > "$RECORD"
fi
EXTRA=""
if head -1 "$RECORD" | grep -q "rep_total_workflow"; then
  EXTRA=",NA,NA,NA,NA,NA,NA"
  if [ -n "$BREAKDOWN" ] && [ -s "$BREAKDOWN" ] && [ "$(head -1 "$BREAKDOWN")" = "$BDCOLS" ]; then
    EXTRA=",$(sed -n 2p "$BREAKDOWN")"
  fi
fi
awk -v id="$UNIT" -v arm="$ARM" -v ui="$UIDX" -v rid="$RUNID" -v c="$CPUS" -v s="$START" -v e="$END" \
    -v u="$usage_usec" -v st="$status" -v cap="$CAP" -v rs="$reason" -v ex="$EXTRA" 'BEGIN{
  w=sprintf("%.3f", e-s); printf "%s,%s,%s,%s,%d,%s,%.9f,%.9f,%s,%s,%s,%s,\"%s\"%s\n",
    id, arm, ui, rid, c, w, w*c/3600, u/3.6e9, st, cap, s, e, rs, ex }' >> "$RECORD"
echo "watchdog: $SCOPE $status ($reason)" >&2
[ "$status" = "killed" ] && exit 3
[ "$status" = "error" ] && exit 5
exit 0
