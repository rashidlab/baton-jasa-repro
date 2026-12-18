#!/bin/bash
# run_campaign.sh -- PRODUCTION: the unattended comparator campaign of the JASA pilot (PI authorization
# "Steps 2-6 are approved", coordinator build brief 2026-10-18, rulings 1-4). Survival first:
#   (a) wait: BATON PSA-baton-1001..1005 complete, pilot-baton-arm-1004-1005.service and
#       scenB-dominating-verify.service inactive, no R process for 5 consecutive minutes
#   (b) B_match(P-SA) and n_match written to production/B_match_PSA.json and the log
#   (c) cBO and PSO tuning on P-TUNE-SIM (frozen grid x seeds 8001-8003, n_match evaluations, R 3,000);
#       production/tuning_choice.json written before any evaluation run
#   (d) held-out checks on P-TUNE-SA (seed 8001, round(0.25 x n_match) evaluations; record only)
#   (e) cBO seeds 1001-1005 on P-SA, (f) PSO seeds 1001-1005 on P-SA (n_match evaluations, cert=none)
#   (g) certification of every distinct selected design of every BATON, cBO and PSO run
#       (phase=certify, cert_policy=all, 19 workers, seeds 9001-9005), then analysis (stage 1)
#   (h) Simon lines L2, L3, L4 (GA/SA tuning inside L2), then analysis (stage 2)
#   (i) random search on P-SA only if the frozen guard admits it, its certification, analysis (stage 3)
#
#   PILOT_PRODUCTION is set only on the job launches below. Start it yourself:
#     pilot/bin/run_campaign.sh              production (resumable; completed steps are skipped)
#     pilot/bin/run_campaign.sh --dry-run    walk every step: admission checks and job commands only,
#                                            synthetic records priced by stated ASSUMED costs, no
#                                            simulator call, nothing written to pilot/results
# Exit: 0 done, 2 refused/failed (execution failure, accounting), 3 budget STOP (PI decision).
# Any non-zero job exit, killed run, missing record, ledger-invariant failure or 2% error-rate defect
# stops the campaign; nothing is retried or rerun.

set -euo pipefail
ROOT=$(CDPATH= cd -- "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
DRY=0; [ "${1:-}" = "--dry-run" ] && DRY=1
unset PILOT_PRODUCTION || true
RES=pilot/results
PROD=$RES/production
REC=$PROD/run_records.csv
DIAG=$RES/diag_ledger.csv
RULINGS=docs/reviews/jasa_round1/2026-10-17-pi-ruling-reconciliation.md
GRID=pilot/config/tuning_grids.yml
G=pilot/bin/campaign_guard.R
SEEDS="1001 1002 1003 1004 1005"
TSEEDS="8001 8002 8003"
if [ $DRY -eq 1 ]; then
  WORK=$(mktemp -d "${CAMPAIGN_DRY_DIR:-${TMPDIR:-/tmp}}/campaign_dry.XXXXXX")
  cp "$REC" "$WORK/run_records.csv"
  # The copied records live at a new path, so the diag rows' full-path recorded= tokens no longer
  # match them; pre-filter the diag ledger against the PRODUCTION records file (as production does)
  # so the dry run does not count recorded jobs twice. Test mode only.
  Rscript -e 'source("pilot/R/budget_guard.R"); a <- commandArgs(TRUE); d <- read.csv(a[1], stringsAsFactors = FALSE);
    d <- guard_drop_recorded_diag(d, a[2]); write.csv(d, a[3], row.names = FALSE)' "$DIAG" "$REC" "$WORK/diag_ledger.csv"
  DIAG=$WORK/diag_ledger.csv
  RECG=$WORK/run_records.csv; STATE=$WORK; LOG=$WORK/campaign_dryrun.log
else
  mkdir -p "$PROD"; RECG=$REC; STATE=$PROD; LOG=$PROD/campaign.log
fi

say() { echo "$(date -Is) $*" | tee -a "$LOG"; }
die() { say "CAMPAIGN STOPPED (failure): $*"; exit 2; }
budget_stop() { say "CAMPAIGN STOPPED (budget refusal, PI seed-cut decision): $*"; exit 3; }
jget() { python3 -c 'import json,sys
d=json.load(open(sys.argv[1]))
for k in sys.argv[2].split("."): d=d[k]
print(d)' "$1" "$2"; }
rec_status() { [ -f "$RECG" ] || { echo ""; return; }
  awk -F, -v id="$1" 'NR>1 && $4==id {s=$9} END{print s}' "$RECG"; }
rec_cost() { awk -F, -v id="$1" 'NR>1 && $4==id {s=$7} END{print s}' "$RECG"; }
ids_of() { grep -oE "^  - id: $1-[0-9]+" "$GRID" | awk '{print $3}'; }
max_baton_cost() { awk -F, 'NR>1 && $4 ~ /^PSA-baton-100[1-5]$/ && $9=="complete" {if ($7>m) m=$7} END{printf "%.6f", m+0}' "$RECG"; }

# Dry run: append a synthetic complete record priced at an ASSUMED cost (stated in the log).
synth() { # run_id arm unit workers cost
  awk -v r="$1" -v a="$2" -v u="$3" -v w="$4" -v c="$5" 'BEGIN{ws=c*3600/w;
    printf "dry_%s,%s,%s,%s,%s,%.9f,%.12f,0,complete,0,0,0,\"DRY RUN SYNTHETIC (assumed cost)\",0,0,0,0,0,0\n", r,a,u,r,w,ws,ws*w/3600}' >> "$RECG"
}
assumed_cost() { # step -> core-h used for the dry-run synthetic record
  local B; B=$(max_baton_cost)
  case $1 in
    tune|simon) echo 0.1 ;;
    holdout) awk -v b="$B" 'BEGIN{printf "%.4f", 0.25*b}' ;;
    cbo|pso|random|baton) echo "$B" ;;
    cert) echo 1.53 ;;
  esac
}

flags() { local t=0 h=0
  [ -f "$STATE/tuning_choice.json" ] && t=1
  [ "$(rec_status HOLD-cbo-8001)" = complete ] && [ "$(rec_status HOLD-pso-8001)" = complete ] && h=1
  echo "tuning_done=$t holdout_done=$h"; }

admit() { # step k  -> prints the guard line; returns its exit status
  set +e; local out; out=$(Rscript "$G" admit "$RECG" "$DIAG" "$1" "$2" $(flags) 2>&1); local s=$?; set -e
  echo "$out"; return $s; }

# One production job: skip if complete; refuse a prior incomplete; admission; dry run; job; verify.
run_step() { # run_id arm unit step k cpus driver-args...
  local RID=$1 ARM=$2 UNIT=$3 STEP=$4 K=$5 CPUS=$6; shift 6
  local ARGS="$*" st gl gs cap tag
  st=$(rec_status "$RID")
  if [ "$st" = complete ]; then say "skip $RID (complete)"; return 0; fi
  [ -z "$st" ] || die "$RID has status $st; not retried"
  if [[ "$RID" != CERT-* ]] && [ -e "$RES/$RID/sim_ledger.csv" ]; then
    die "$RES/$RID exists without a run record (interrupted launcher?); reconcile first"
  fi
  if find "$RES/jobs" -maxdepth 1 -name '*.pending' -print -quit 2>/dev/null | grep -q .; then
    [ $DRY -eq 1 ] && say "NOTE (dry run): unreconciled .pending job marker present; production would stop here" \
      || die "unreconciled job marker in $RES/jobs"
  fi
  set +e; gl=$(admit "$STEP" "$K"); gs=$?; set -e
  say "guard $RID: $gl"
  [ $gs -eq 3 ] && budget_stop "before $RID: $gl"
  [ $gs -eq 0 ] || die "guard check failed for $RID (exit $gs): $gl"
  cap=$(echo "$gl" | sed -n 's/.* cap=\([0-9.]*\) .*/\1/p')
  [ -n "$cap" ] || die "guard returned no runtime cap"
  awk -v c="$cap" 'BEGIN{exit !(c > 0)}' || budget_stop "no runtime left under the line for $RID (cap $cap)"
  tag=$(date +%Y%m%dT%H%M%S)$$
  local JOB="c_${RID}_$tag"
  local CMD="PILOT_PRODUCTION=1 pilot/bin/run_job.sh --class sim --step campaign-$STEP --watchdog $cap --record $REC --arm $ARM --unit-index $UNIT --run-id $RID $JOB $CPUS pilot/bin/run_pilot_run.R $ARGS"
  if [ $DRY -eq 1 ]; then
    local c; c=$(assumed_cost "$STEP")
    say "WOULD DRY-RUN: PILOT_PRODUCTION=1 pilot/bin/run_job.sh --class light --step campaign-dry d_${RID}_$tag $CPUS pilot/bin/run_pilot_run.R $ARGS dry_run=1"
    say "WOULD RUN: $CMD"
    say "  (dry run) synthetic record $RID arm=$ARM unit=$UNIT at ASSUMED $c core-h"
    synth "$RID" "$ARM" "$UNIT" "$CPUS" "$c"
    return 0
  fi
  PILOT_PRODUCTION=1 pilot/bin/run_job.sh --class light --step campaign-dry "d_${RID}_$tag" "$CPUS" \
    pilot/bin/run_pilot_run.R $ARGS dry_run=1 >> "$LOG" 2>&1 || die "production dry run failed for $RID"
  say "run $RID: $CMD"
  set +e
  PILOT_PRODUCTION=1 pilot/bin/run_job.sh --class sim --step "campaign-$STEP" --watchdog "$cap" --record "$REC" \
    --arm "$ARM" --unit-index "$UNIT" --run-id "$RID" "$JOB" "$CPUS" pilot/bin/run_pilot_run.R $ARGS >> "$LOG" 2>&1
  local RC=$?; set -e
  st=$(rec_status "$RID")
  say "$RID finished rc=$RC status=${st:-missing} alloc_core_h=$(rec_cost "$RID")"
  [ -n "$st" ] || die "$RID: no run record (missing record)"
  [ "$RC" -eq 0 ] && [ "$st" = complete ] || die "$RID did not complete (rc $RC, status $st)"
  grep -q "T2 RUN DONE" "$RES/jobs/$JOB.log" || die "$RID: driver did not reach its summary (ledger/charge checks)"
}

analysis() { # stage
  local CMD="Rscript pilot/bin/run_analysis.R $RES $STATE docs/reviews/jasa_round1/pilot-results-2026-10.md $PROD/analysis $1"
  if [ $DRY -eq 1 ]; then say "WOULD RUN analysis: $CMD"; return 0; fi
  say "analysis stage $1"; $CMD >> "$LOG" 2>&1 || die "analysis stage $1 failed"
}

# ---------------------------------------------------------------------------------------------
# Preflight
# ---------------------------------------------------------------------------------------------
say "CAMPAIGN START (dry_run=$DRY) host $(hostname) load $(cut -d' ' -f1-3 /proc/loadavg)"
if [ $DRY -eq 0 ]; then
  grep -qx 'Comparator campaign authorization: APPROVED' "$RULINGS" || die "campaign authorization line not recorded in $RULINGS"
  git diff --quiet HEAD -- pilot/ && [ -z "$(git ls-files --others --exclude-standard pilot/)" ] \
    || die "pilot/ has uncommitted changes; the harness commit must be clean"
  grep -q '^status: FROZEN' "$GRID" || die "tuning grid not FROZEN"
fi
say "harness H=$(git rev-parse HEAD 2>/dev/null || echo none) records=$REC"

# (a) wait for the BATON arm and a quiet machine
baton_complete() { local n=0; for s in $SEEDS; do [ "$(rec_status PSA-baton-$s)" = complete ] && n=$((n+1)); done; echo $n; }
for s in $SEEDS; do st=$(rec_status PSA-baton-$s); [ -z "$st" ] || [ "$st" = complete ] || die "PSA-baton-$s has status $st"; done
if [ $DRY -eq 1 ]; then
  say "(a) BATON complete runs: $(baton_complete)/5; services: $(systemctl --user is-active pilot-baton-arm-1004-1005.service 2>/dev/null || true) / $(systemctl --user is-active scenB-dominating-verify.service 2>/dev/null || true)"
  for s in $SEEDS; do
    if [ "$(rec_status PSA-baton-$s)" != complete ]; then
      c=$(max_baton_cost); say "  (dry run) PSA-baton-$s not complete: synthetic record at ASSUMED $c core-h (largest realized BATON run)"
      synth "PSA-baton-$s" pair $((s-1000)) 16 "$c"
    fi
  done
else
  quiet=0
  while :; do
    for s in $SEEDS; do st=$(rec_status PSA-baton-$s); [ -z "$st" ] || [ "$st" = complete ] || die "PSA-baton-$s has status $st"; done
    a1=$(systemctl --user is-active pilot-baton-arm-1004-1005.service 2>/dev/null || true)
    a2=$(systemctl --user is-active scenB-dominating-verify.service 2>/dev/null || true)
    if [ "$(baton_complete)" -eq 5 ] && [ "$a1" != active ] && [ "$a1" != activating ] && [ "$a2" != active ] && [ "$a2" != activating ]; then
      if pgrep -f '/exec/R |Rscript ' > /dev/null; then quiet=0; else quiet=$((quiet + 1)); fi
      [ $quiet -ge 5 ] && break
    else quiet=0; fi
    sleep 60
  done
  say "(a) BATON 5/5 complete, services inactive, 5 quiet minutes"
fi

# (b) B_match(P-SA)
BM=$STATE/B_match_PSA.json
if [ -f "$BM" ]; then say "(b) skip: $BM exists"
else
  if [ $DRY -eq 1 ]; then
    done_runs=""; for s in $SEEDS; do
      [ "$(awk -F, -v id="PSA-baton-$s" 'NR>1 && $4==id {x=$9} END{print x}' "$REC")" = complete ] && done_runs="$done_runs PSA-baton-$s"
    done
    say "(b) PROVISIONAL (dry run) B_match from the completed BATON runs:$done_runs"
  else done_runs="PSA-baton-1001 PSA-baton-1002 PSA-baton-1003 PSA-baton-1004 PSA-baton-1005"; fi
  out=$(Rscript "$G" bmatch "$RES" "$BM" P-SA $done_runs 2>&1) || die "B_match computation failed: $out"
  say "(b) $out"
  { echo "---- $BM ----"; cat "$BM"; echo "----"; } >> "$LOG"
fi
NM=$(jget "$BM" n_match); BMV=$(jget "$BM" B_match)
NH=$(awk -v n="$NM" 'BEGIN{printf "%d", int(0.25*n + 0.5)}')
say "B_match(P-SA)=$BMV n_match=$NM held-out n=$NH (round half up of 0.25 x n_match)"
[ "$NM" -ge 1 ] || die "n_match < 1"

# (c) cBO and PSO tuning on P-TUNE-SIM
for m in cbo pso; do for cfg in $(ids_of $m); do for s in $TSEEDS; do
  RID=TUNE-$m-$cfg-$s
  run_step "$RID" upfront NA tune - 1 phase=search_select method=$m problem=P-TUNE-SIM seed=$s run_id=$RID \
    workers=1 n_evals=$NM cert=all config_id=$cfg
done; done; done
TC=$STATE/tuning_choice.json
if [ -f "$TC" ]; then say "(c) skip: $TC exists"
elif [ $DRY -eq 1 ]; then
  echo '{"PROVISIONAL_DRY_RUN": true, "methods": {"cbo": {"chosen": "cbo-1"}, "pso": {"chosen": "pso-1"}}}' > "$TC"
  say "(c) WOULD RUN: Rscript $G tune-select $RES $TC $NM cbo,pso  (dry run: placeholder cbo-1 / pso-1)"
else
  out=$(Rscript "$G" tune-select "$RES" "$TC" "$NM" cbo,pso 2>&1) || die "tuning selection failed: $out"
  say "(c) $out"; { echo "---- $TC ----"; cat "$TC"; echo "----"; } >> "$LOG"
fi
CBO=$(jget "$TC" methods.cbo.chosen); PSO=$(jget "$TC" methods.pso.chosen)
say "tuning choice: cBO $CBO, PSO $PSO"

# (d) held-out checks (record only; the choice is never revised)
run_step HOLD-cbo-8001 upfront NA holdout - 16 phase=search_select method=cbo problem=P-TUNE-SA seed=8001 \
  run_id=HOLD-cbo-8001 workers=16 n_evals=$NH cert=none config_id=$CBO
run_step HOLD-pso-8001 upfront NA holdout - 16 phase=search_select method=pso problem=P-TUNE-SA seed=8001 \
  run_id=HOLD-pso-8001 workers=16 n_evals=$NH cert=none config_id=$PSO

TO=$STATE/tuning_offsets.json
offset_of() { # method -> offset (dry run: 0 placeholder, printed)
  if [ $DRY -eq 1 ]; then echo 0; return; fi
  local ids="" cfg s
  for cfg in $(ids_of $1); do for s in $TSEEDS; do ids="$ids TUNE-$1-$cfg-$s"; done; done
  case $1 in cbo|pso) ids="$ids HOLD-$1-8001";; esac
  Rscript "$G" offset "$RES" $ids || die "tuning offset failed for $1"
}
if [ ! -f "$TO" ]; then
  OC=$(offset_of cbo); OP=$(offset_of pso)
  printf '{"cbo": %s, "pso": %s, "rule": "total tuning + held-out replicates of the method / 5", "timestamp": "%s"}\n' "$OC" "$OP" "$(date -Is)" > "$TO"
  say "tuning offsets: cBO $OC, PSO $OP replicates per evaluation run$( [ $DRY -eq 1 ] && echo ' (dry run placeholder 0)')"
fi
OC=$(jget "$TO" cbo); OP=$(jget "$TO" pso)

# (e) cBO, (f) PSO on P-SA
for s in $SEEDS; do k=$((s-1000))
  run_step PSA-cbo-$s pair $k cbo $k 16 phase=search_select method=cbo problem=P-SA seed=$s run_id=PSA-cbo-$s \
    workers=16 n_evals=$NM cert=none config_id=$CBO tuning_offset=$OC
done
for s in $SEEDS; do k=$((s-1000))
  run_step PSA-pso-$s pso $k pso $k 16 phase=search_select method=pso problem=P-SA seed=$s run_id=PSA-pso-$s \
    workers=16 n_evals=$NM cert=none config_id=$PSO tuning_offset=$OP
done

# (g) certification of every selected design, every BATON, cBO and PSO run
for m in baton cbo pso; do for s in $SEEDS; do k=$((s-1000)); a=pair; [ $m = pso ] && a=pso
  run_step CERT-PSA-$m-$s $a $k cert - 19 phase=certify run_id=PSA-$m-$s workers=19 cert_policy=all
done; done
analysis 1

# (h) Simon lines (single-shot admission per line, recorded in a marker file)
line_admit() { # L2|L3|L4
  local M=$STATE/line_$1.admitted gl gs
  if [ -f "$M" ]; then say "line $1 already admitted: $(cat "$M")"; return 0; fi
  set +e; gl=$(admit "$1" -); gs=$?; set -e
  say "guard line $1: $gl"
  [ $gs -eq 3 ] && budget_stop "Simon line $1 refused: $gl"
  [ $gs -eq 0 ] || die "guard check failed for line $1: $gl"
  echo "$gl" > "$M"
}
COMPS="cbo random ga pso sa"
cfg_of() { case $1 in cbo) echo "config_id=$CBO";; pso) echo "config_id=$PSO";; ga) echo "config_id=$GA";; sa) echo "config_id=$SAC";; *) echo "";; esac; }
off_of() { case $1 in cbo) echo "tuning_offset=$OC";; pso) echo "tuning_offset=$OP";; ga) echo "tuning_offset=$OG";; sa) echo "tuning_offset=$OS";; *) echo "tuning_offset=0";; esac; }

line_admit L2
for m in ga sa; do for cfg in $(ids_of $m); do for s in $TSEEDS; do
  RID=TUNE-$m-$cfg-$s
  run_step "$RID" L2 1 simon - 1 phase=search_select method=$m problem=P-TUNE-SIM seed=$s run_id=$RID \
    workers=1 n_evals=$NM cert=all config_id=$cfg
done; done; done
TCS=$STATE/tuning_choice_simon.json
if [ -f "$TCS" ]; then say "skip: $TCS exists"
elif [ $DRY -eq 1 ]; then
  echo '{"PROVISIONAL_DRY_RUN": true, "methods": {"ga": {"chosen": "ga-1"}, "sa": {"chosen": "sa-1"}}}' > "$TCS"
  say "WOULD RUN: Rscript $G tune-select $RES $TCS $NM ga,sa  (dry run: placeholder ga-1 / sa-1)"
else
  out=$(Rscript "$G" tune-select "$RES" "$TCS" "$NM" ga,sa 2>&1) || die "GA/SA tuning selection failed: $out"
  say "$out"; { echo "---- $TCS ----"; cat "$TCS"; echo "----"; } >> "$LOG"
fi
GA=$(jget "$TCS" methods.ga.chosen); SAC=$(jget "$TCS" methods.sa.chosen)
TOS=$STATE/tuning_offsets_simon.json
if [ ! -f "$TOS" ]; then
  OG=$(offset_of ga); OS=$(offset_of sa)
  printf '{"ga": %s, "sa": %s, "timestamp": "%s"}\n' "$OG" "$OS" "$(date -Is)" > "$TOS"
fi
OG=$(jget "$TOS" ga); OS=$(jget "$TOS" sa)
say "GA/SA tuning choice: GA $GA, SA $SAC; offsets GA $OG, SA $OS"

simon_match() { # kind(X|MC) scenario -> prints the evaluation count for comparators
  local kind=$1 sc=$2 f ids=""
  for s in $SEEDS; do ids="$ids L${3}-baton-$kind$sc-$s"; done
  if [ "$kind" = X ]; then f=$STATE/E_match_X$sc.json; else f=$STATE/B_match_MC$sc.json; fi
  if [ ! -f "$f" ]; then
    if [ $DRY -eq 1 ]; then
      if [ "$kind" = X ]; then echo '{"E_match": 500, "ASSUMED_DRY_RUN": "F0-SIMON cap 500"}' > "$f"
      else echo '{"B_match": 2500000, "n_match": 800, "ASSUMED_DRY_RUN": "manifest L4 Simon B_match GUESS 2.5M"}' > "$f"; fi
      say "  (dry run) ASSUMED $(cat "$f")" >&2
    elif [ "$kind" = X ]; then out=$(Rscript "$G" ematch "$RES" "$f" $ids 2>&1) || die "E_match failed: $out"; say "$out" >&2
    else out=$(Rscript "$G" bmatch "$RES" "$f" P-SIM-MC-$sc $ids 2>&1) || die "B_match(MC $sc) failed: $out"; say "$out" >&2; fi
    { echo "---- $f ----"; cat "$f"; echo "----"; } >> "$LOG"
  fi
  if [ "$kind" = X ]; then jget "$f" E_match; else jget "$f" n_match; fi
}

for sc in 3 6 11; do
  for s in $SEEDS; do RID=L2-baton-X$sc-$s
    run_step "$RID" L2 1 simon - 1 phase=search_select method=baton problem=P-SIM-X-$sc seed=$s run_id=$RID workers=1 cert=all
  done
  E=$(simon_match X $sc 2); say "E_match(X $sc)=$E"
  for m in $COMPS; do for s in $SEEDS; do RID=L2-$m-X$sc-$s
    run_step "$RID" L2 1 simon - 1 phase=search_select method=$m problem=P-SIM-X-$sc seed=$s run_id=$RID workers=1 \
      n_evals=$E cert=all $(cfg_of $m) $(off_of $m)
  done; done
done

line_admit L3
for sc in 3 6 11; do
  for s in $SEEDS; do RID=L3-baton-MC$sc-$s
    run_step "$RID" L3 1 simon - 1 phase=search_select method=baton problem=P-SIM-MC-$sc seed=$s run_id=$RID workers=1 cert=all
  done
  N=$(simon_match MC $sc 3); say "n_match(MC $sc)=$N"
  for m in $COMPS; do for s in $SEEDS; do RID=L3-$m-MC$sc-$s
    run_step "$RID" L3 1 simon - 1 phase=search_select method=$m problem=P-SIM-MC-$sc seed=$s run_id=$RID workers=1 \
      n_evals=$N cert=all $(cfg_of $m) $(off_of $m)
  done; done
done

line_admit L4
B6=$(jget "$STATE/B_match_MC6.json" B_match)
NX=$(awk -v b="$B6" 'BEGIN{printf "%d", int((5*b - 100000)/3000)}')
say "SIM-MC-EXT: 5 x B_match(6) = 5 x $B6; n = floor((5 x B_match(6) - 100,000) / 3,000) = $NX"
for m in ga pso sa random; do for s in $SEEDS; do RID=L4-$m-MC6-$s
  run_step "$RID" L4 1 simon - 1 phase=search_select method=$m problem=P-SIM-MC-6 seed=$s run_id=$RID workers=1 \
    n_evals=$NX cert=all $(cfg_of $m) $(off_of $m)
done; done
analysis 2

# (i) random search on P-SA: the frozen guard decides (no probe); a first refusal is the expected
# Tier 2 outcome and ends the campaign normally; a refusal after a random run is a budget STOP.
if [ "$(rec_status PSA-random-1001)" != complete ]; then
  set +e; gl=$(admit random 1); gs=$?; set -e
  say "guard random on P-SA: $gl"
  if [ $gs -eq 3 ] && [ -z "$(rec_status PSA-random-1001)" ]; then
    say "random search on P-SA NOT ADMITTED by the frozen guard (Tier 2); campaign complete"
    say "CAMPAIGN DONE"; exit 0
  fi
fi
for s in $SEEDS; do k=$((s-1000))
  run_step PSA-random-$s random $k random $k 16 phase=search_select method=random problem=P-SA seed=$s \
    run_id=PSA-random-$s workers=16 n_evals=$NM cert=none tuning_offset=0
done
for s in $SEEDS; do k=$((s-1000))
  run_step CERT-PSA-random-$s random $k cert - 19 phase=certify run_id=PSA-random-$s workers=19 cert_policy=all
done
analysis 3
say "CAMPAIGN DONE"
