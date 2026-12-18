#!/bin/bash
# Scenario B dominating-design fresh-seed verification (JASA revision; PI ruling 2026-10-18).
# Waits for the machine, then runs the two designs sequentially under the protocol of
# freshseed-simultaneous-verification.md (same run_local_port.sh, frozen library, KSNAP off,
# 19 workers, R = 10,000 per seed, 5 seeds, pooled counts, Clopper-Pearson), then computes bounds.
# Env overrides for testing: DRY_RUN=1 (fake simulator, no R simulation), SERVICE_UNIT, IDLE_SECS,
# POLL_SECS, OUTDIR. Never edits best-design files, BATON, evolveTrial, atbo-r1-fix, or the manuscript.
set -uo pipefail
export PATH=/usr/local/bin:/usr/bin:/bin
REPO=/home/USER/Downloads/adaptive-trial-bo-paper
D=$REPO/docs/reviews/jasa_round1/reconstruct
RUNS=/home/USER/R_libs_frozen/runs
MA=$REPO/results/pipeline_v04_nosnap/cohortB_multiarm
SERVICE_UNIT=${SERVICE_UNIT:-pilot-baton-arm-1004-1005.service}
IDLE_SECS=${IDLE_SECS:-300}; POLL_SECS=${POLL_SECS:-15}
OUTDIR=${OUTDIR:-$D}; DRY_RUN=${DRY_RUN:-0}
[ "${1:-}" = "--dry-run" ] && DRY_RUN=1
UNIT_GLOB=${UNIT_GLOB:-'pilot-baton-arm*'}
R_PATTERN=${R_PATTERN:-'/exec/R |Rscript '}
SEEDS=4025,4026,4027,4028,4029; WORKERS=19
TAG=scenB_dominating_FRESHSEED_2026-10_seeds4025-4029
LOGD=$OUTDIR/scenB_dominating_logs; mkdir -p "$LOGD"
COMBINED=$OUTDIR/$TAG.csv; SUMMARY=$OUTDIR/${TAG}_summary.csv; TIMING=$LOGD/timing.csv
# design:port:expected md5 prefix of the stored best_design.csv (recorded 2026-10-18)
DESIGNS=("doublet_triplet_balanced_fut:11633:882e429f" "doublet_triplet_admissible_N_fut:11644:f36640c7")
log() { echo "[$(date '+%F %T')] $*"; }

busy_reason() {   # prints a reason and returns 0 if the machine is busy
  local st; st=$(systemctl --user is-active "$SERVICE_UNIT" 2>/dev/null || true)
  case "$st" in active|activating|reloading) echo "service $SERVICE_UNIT is $st"; return 0;; esac
  local other; other=$(systemctl --user list-units "$UNIT_GLOB" --state=active,activating --no-legend 2>/dev/null | awk '{print $1}' | head -1)
  [ -n "$other" ] && { echo "unit $other is active"; return 0; }
  # same pattern the pilot waiter uses; exclude kernel threads and this script's own tree
  if pgrep -f "$R_PATTERN" >/dev/null; then echo "R process running (pid $(pgrep -f "$R_PATTERN" | head -1))"; return 0; fi
  return 1
}

log "launcher start DRY_RUN=$DRY_RUN unit=$SERVICE_UNIT idle_secs=$IDLE_SECS outdir=$OUTDIR"
# ---- preflight (no simulation) ----
cmp -s "$RUNS/run_local_port.sh" "$D/freshseed_logs/run_local_port.sh" || { log "ABORT: run_local_port.sh differs from precedent copy"; exit 2; }
for e in "${DESIGNS[@]}"; do
  id=${e%%:*}; want=${e##*:}
  got=$(md5sum "$MA/$id/${id}_best_design.csv" | cut -c1-8)
  [ "$got" = "$want" ] || { log "ABORT: $id best_design md5 $got != $want"; exit 2; }
done
if [ "$DRY_RUN" != 1 ]; then
  [ -e "$COMBINED" ] && { log "ABORT: $COMBINED exists; refusing to overwrite"; exit 2; }
  H=$(cd /home/USER/Downloads/atbo-r1-fix && git rev-parse --short HEAD); dirty=$(cd /home/USER/Downloads/atbo-r1-fix && git status --porcelain | wc -l)
  [ "$H" = e54c5bb1 ] && [ "$dirty" = 0 ] || { log "ABORT: atbo-r1-fix HEAD=$H dirty=$dirty (expected e54c5bb1, 0)"; exit 2; }
fi
log "preflight ok"

# ---- wait: unit inactive AND no R process for IDLE_SECS consecutive seconds ----
idle_since=""; last=""
while :; do
  if r=$(busy_reason); then
    idle_since=""; [ "$r" != "$last" ] && { log "waiting: $r"; last=$r; }
  else
    now=$(date +%s); [ -z "$idle_since" ] && { idle_since=$now; log "machine quiet, idle timer started"; }
    [ $((now - idle_since)) -ge "$IDLE_SECS" ] && break
    last=""
  fi
  sleep "$POLL_SECS"
done
log "machine quiet for >= ${IDLE_SECS}s; starting"

# ---- run the two designs sequentially ----
echo "design,port,start_epoch,end_epoch,wall_s,workers,allocated_core_hours,exit" > "$TIMING"
rc_all=0; T0=$(date +%s)
for e in "${DESIGNS[@]}"; do
  id=${e%%:*}; rest=${e#*:}; port=${rest%%:*}
  out=$LOGD/f6_${id}_FRESHSEED_2026-10_seeds4025-4029.csv
  t0=$(date +%s); log "run $id port=$port"
  if [ "$DRY_RUN" = 1 ]; then
    CMD=(echo "DRY-RUN would run: $RUNS/run_local_port.sh $id $MA $SEEDS $out $port")
    "${CMD[@]}"
    # fabricated per-seed file in the real format (gate values, k/10000 rates), no simulation
    Rscript -e 'a<-commandArgs(TRUE);id<-a[1];th<-list(doublet_triplet_balanced_fut=c(101,4.61631913082441,13,.8033,.0903),doublet_triplet_admissible_N_fut=c(98,10.4794116226281,15,.8043,.0838))[[id]]
      s<-4025:4029;write.csv(data.frame(scenario_id=id,seed=s,total_n=th[1],beat=th[2],K=th[3],EN_null=0,EN_alt=0,power=round(th[4]*1e4)/1e4,type1=round(th[5]*1e4)/1e4,type1_between=NA,var_type1_between=NA,runtime_s=0),a[2],row.names=FALSE)' "$id" "$out"
    rc=$?
  else
    "$RUNS/run_local_port.sh" "$id" "$MA" "$SEEDS" "$out" "$port" > "$LOGD/run_${id}.log" 2>&1; rc=$?
  fi
  t1=$(date +%s); w=$((t1 - t0))
  echo "$id,$port,$t0,$t1,$w,$WORKERS,$(awk -v w=$w -v k=$WORKERS 'BEGIN{printf "%.3f", w*k/3600}'),$rc" >> "$TIMING"
  log "done $id rc=$rc wall=${w}s"
  [ $rc -ne 0 ] && rc_all=$rc
done
log "total wall $(( $(date +%s) - T0 )) s"
[ $rc_all -ne 0 ] && { log "ABORT: a run failed; no bounds computed (see $LOGD)"; exit $rc_all; }

# ---- combine and compute bounds ----
Rscript -e 'a<-commandArgs(TRUE);x<-do.call(rbind,lapply(a[-1],read.csv));write.csv(x,a[1],row.names=FALSE)' \
  "$COMBINED" "$LOGD/f6_doublet_triplet_balanced_fut_FRESHSEED_2026-10_seeds4025-4029.csv" "$LOGD/f6_doublet_triplet_admissible_N_fut_FRESHSEED_2026-10_seeds4025-4029.csv" || exit 3
Rscript "$D/scenB_dominating_bounds.R" "$COMBINED" "$SUMMARY" 2>&1 | tee "$LOGD/bounds.log"
rc=${PIPESTATUS[0]}
log "bounds rc=$rc; outputs: $COMBINED $SUMMARY"
md5sum "$COMBINED" "$SUMMARY" | tee "$LOGD/md5.txt"
exit $rc
