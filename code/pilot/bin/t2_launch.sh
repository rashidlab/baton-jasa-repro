#!/bin/bash
# t2_launch.sh -- T2 smoke launcher (harness-build T2). Computes the watchdog cap as the T2 compute
# cap (4.0 allocated core-hours) minus realized T2 spend in results/diag_ledger.csv, then launches
# one job through run_job.sh under the watchdog with the run record in results/run_records_T2.csv.
#   t2_launch.sh <class> <job_name> <cpus> <run_id> <script> [args...]
set -euo pipefail
PILOT_DIR=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
RES=$(readlink -f "$PILOT_DIR/results")
CLASS=$1; NAME=$2; CPUS=$3; RUNID=$4; SCRIPT=$5; shift 5
SPENT=$(awk -F, 'NR>1 && $1 ~ /^T2/ {s+=$5} END{printf "%.6f", s+0}' "$RES/diag_ledger.csv")
CAP=$(awk -v s="$SPENT" 'BEGIN{printf "%.6f", 4.0 - s}')
awk -v c="$CAP" 'BEGIN{exit !(c > 0.01)}' || { echo "T2 cap exhausted (spent $SPENT)" >&2; exit 5; }
echo "T2 spent so far $SPENT allocated core-h; watchdog cap for $NAME: $CAP"
exec "$PILOT_DIR/bin/run_job.sh" --class "$CLASS" --step "T2-$NAME" --watchdog "$CAP" \
  --record "$RES/run_records_T2.csv" --arm diag --run-id "$RUNID" "$NAME" "$CPUS" "$SCRIPT" "$@"
