#!/bin/bash
# run_baton_arm.sh -- PRODUCTION: the BATON arm on P-SA (cohortA_admissible_fut), seeds 1001-1005,
# search and selection only (BATON's own run incl. its in-run gate, plus the harness re-screens);
# certification is applied later (plan step 13). BATON-arm-first order per
# docs/reviews/jasa_round1/arm-first-guard-proposal.md.
#
# Running this script IS the pilot launch. Start it yourself:
#   PILOT_PRODUCTION=1 pilot/bin/run_baton_arm.sh
# Safe to re-run after an interruption: completed seeds are skipped; a killed or errored run stops
# the arm (it counts as incomplete) and is not retried.
#
# It refuses to start unless: the arm-first ruling is recorded in the ruling file, the harness tree
# pilot/ is committed and clean, no other simulator job is running, and the production dry run passes.
# Before every run the arm-first guard decides ADMIT or STOP; STOP ends the script for a PI seed-cut
# decision. Each run has a hard watchdog cap of (290 - 10 - spent) allocated core-hours.

set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
RES=pilot/results
PROD=$RES/production
REC=$PROD/run_records.csv
LOG=$PROD/baton_arm.log
RULINGS=docs/reviews/jasa_round1/2026-10-17-pi-ruling-reconciliation.md
mkdir -p "$PROD"

say() { echo "$(date -Is) $*" | tee -a "$LOG"; }
die() { say "REFUSED: $*"; exit 2; }

[ "${PILOT_PRODUCTION:-}" = 1 ] || die "set PILOT_PRODUCTION=1 to launch production"
grep -q "BATON-arm-first" "$RULINGS" || die "arm-first ruling not recorded in $RULINGS"
grep -qx 'Production launch authorization: APPROVED' "$RULINGS" || die "final production authorization remains on hold"
if [ ! -d "$RES/jobs" ]; then die "job accounting directory is missing"; fi
if find "$RES/jobs" -maxdepth 1 -name '*.pending' -print -quit | grep -q .; then
  die "unreconciled job marker in $RES/jobs; recover its status and actual spend first"
fi
git diff --quiet HEAD -- pilot/ && [ -z "$(git ls-files --others --exclude-standard pilot/)" ] \
  || die "pilot/ has uncommitted changes; the harness commit H must be clean"
H=$(git rev-parse HEAD)
if pgrep -f "run_pilot_run.R|t1_time.R|multiseed_sensitivity" > /dev/null; then
  die "another simulator job is running"
fi
say "START BATON arm, harness H=$H, host $(hostname), load $(cut -d' ' -f1-3 /proc/loadavg)"

KS=("${@:-1 2 3 4 5}")
for k in ${KS[@]}; do
  [[ "$k" =~ ^[1-5]$ ]] || die "unit index k must be in 1..5 (got $k)"
  if [ "$k" -gt 1 ] && grep -q "Scope: first BATON production seed 1001 only" "$RULINGS"; then
    die "authorization in $RULINGS is scoped to seed 1001 (k=1) only"
  fi
  if find "$RES/jobs" -maxdepth 1 -name '*.pending' -print -quit | grep -q .; then
    die "unreconciled job marker; stop before further admission"
  fi
  SEED=$((1000 + k))
  RUN=PSA-baton-$SEED
  if [ -f "$REC" ] && grep -q ",$RUN," "$REC"; then
    STATUS=$(grep ",$RUN," "$REC" | tail -1 | cut -d, -f9)
    if [ "$STATUS" = complete ]; then say "skip $RUN (already complete)"; continue; fi
    die "$RUN has status $STATUS; the arm is incomplete, not retried (PI decision)"
  fi

  set +e
  G=$(Rscript pilot/bin/arm_first_guard.R "$REC" "$RES/diag_ledger.csv" "$k")
  GS=$?
  set -e
  say "guard: $G"
  if [ $GS -eq 3 ]; then say "STOP before $RUN: PI seed-cut decision required"; exit 3; fi
  [ $GS -eq 0 ] || die "guard check failed (exit $GS)"
  CAP=$(echo "$G" | sed -n 's/.* cap=\([0-9.]*\).*/\1/p')
  [ -n "$CAP" ] || die "guard returned no runtime cap"

  ARGS="phase=search_select method=baton problem=P-SA seed=$SEED run_id=$RUN workers=16 cert=none"
  pilot/bin/run_job.sh --class light --step pilot-baton-dry dry_$RUN 16 pilot/bin/run_pilot_run.R \
    $ARGS dry_run=1 >> "$LOG" 2>&1 || die "production dry run failed for $RUN"

  say "run $RUN (seed $SEED, 16 workers, watchdog cap $CAP core-h)"
  set +e
  pilot/bin/run_job.sh --class sim --step pilot-baton --watchdog "$CAP" --record "$REC" \
    --arm pair --unit-index "$k" --run-id "$RUN" "$RUN" 16 pilot/bin/run_pilot_run.R $ARGS >> "$LOG" 2>&1
  RC=$?
  set -e
  STATUS=$(grep ",$RUN," "$REC" | tail -1 | cut -d, -f9 || true)
  COST=$(grep ",$RUN," "$REC" | tail -1 | cut -d, -f7 || true)
  say "$RUN finished rc=$RC status=${STATUS:-missing} alloc_core_h=${COST:-NA}"
  [ "$RC" -eq 0 ] && [ "$STATUS" = complete ] || die "$RUN did not complete; stopping the arm"
done

if [ "${KS[*]}" = "1 2 3 4 5" ]; then
  say "BATON arm complete (5 seeds). Next: the coordinator computes and commits B_match before any comparator search."
else
  say "BATON arm requested run(s) (k=${KS[*]}) complete."
fi
