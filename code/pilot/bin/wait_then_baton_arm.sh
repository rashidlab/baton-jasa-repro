#!/bin/bash
# wait_then_baton_arm.sh -- resume the BATON arm (seeds 1004-1005) once no other R workload is running
# (PI ruling 2026-10-18: "Resume seeds 1004-1005 after the other compute workload finishes, with existing
# guards unchanged"). Waits for QUIET_MIN consecutive minutes with no R process on the machine, then
# runs run_baton_arm.sh for units 4 and 5 under PILOT_PRODUCTION=1. The launcher's own guards (arm-first
# guard, foreign-R refusal, dry run, watchdog) are unchanged and still decide.
#
#   systemd-run --user --unit=pilot-baton-arm-1004-1005 pilot/bin/wait_then_baton_arm.sh
set -uo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
LOG=pilot/results/production/baton_arm.log
QUIET_MIN=${QUIET_MIN:-5}
quiet=0
echo "$(date -Is) WAITER start: need ${QUIET_MIN} quiet minutes with no R process" >> "$LOG"
while [ "$quiet" -lt "$QUIET_MIN" ]; do
  if pgrep -f '/exec/R |Rscript ' > /dev/null; then quiet=0; else quiet=$((quiet + 1)); fi
  sleep 60
done
echo "$(date -Is) WAITER: machine quiet for ${QUIET_MIN} min; launching units 4 5" >> "$LOG"
PILOT_PRODUCTION=1 exec pilot/bin/run_baton_arm.sh 4 5
