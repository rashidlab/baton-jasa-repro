#!/bin/bash
# job_e2u.sbatch -- E2u copy of pilot/cluster/job.sbatch (PI ruling 2026-10-24; pilot/e2u/E2U_FREEZE.md). Two changes, nothing
# else: (1) the port is the first free TCP port in 11500-11999 (ss check), copied from e2c/certrecovery/job_certrecovery.sbatch
# (E2c PB-sa-1004 and PB-pso-1003 failed on port collisions under the job-id port); (2) PILOT_E2U / PILOT_E2U_FREEZE are
# forwarded when the submitter exports PILOT_E2U=1, which requires PILOT_E2C=1. Submitted only by pilot/e2u/cluster/submit_e2u.sh.
# Original header follows.
# job.sbatch -- ONE job of the shared university cluster replicate (replaces run_job.sh + watchdog.sh + the run_step()
# body of run_campaign.sh; breakage items 4, 5, 6, 10, 11). Submitted only by submit_dag.sh, with
#   sbatch --export=PILOT_LL=..,LL_RES=..,LL_DRY=0|1,LL_PROD=0|1[,LL_FIXTURE=..] job.sbatch <kind> <rid> <arm> <unit> <step> <cpus> [args...]
# kinds
#   run       one run_pilot_run.R job: production dry pass (dry_run=1) then the run; the record row is
#             written after it in the watchdog's run_records.csv schema. LL_DRY=1: dry pass only, then a
#             synthetic record (certify: the job header instead, as no search state exists in a dry DAG)
#   bmatch    campaign_guard.R bmatch -> production/B_match_PSA.json   (dry: labeled placeholder)
#   tuneselect campaign_guard.R tune-select -> production/tuning_choice.json (dry: cbo-1 / pso-1 placeholder)
#   offsets   campaign_guard.R offset per method -> production/tuning_offsets.json (dry: 0 placeholder)
#   bmatchB / tuneselectext / offsetsB  E2 (Scenario B) only, no dry placeholder: B_match_PB.json,
#             tuning_choice_ext.json, tuning_offsets_B.json (offsetsB: campaign_guard.R offsets-b, manifest
#             Section 12 item 1; needs the pilot cBO/PSO tuning import, import_pilot_tuning.sh)
#   analysis  rebuild production/run_records.csv, then run_analysis.R stage 1 (dry: schema check, and the
#             analysis on LL_FIXTURE when given)
#   smoke     any harness script (relative to PILOT_ROOT) with its args, never production; record row written
# Driver args may hold placeholders resolved at run time from the upstream files (missing file = stop):
#   @NM@ n_match, @NH@ round half up of 0.25 x n_match, @CBO@ @PSO@ tuning choice, @OC@ @OP@ offsets;
#   E2: @NMB@ @NHB@ (B_match_PB.json), @GA@ @SA@ (tuning_choice_ext.json), @OB_<m>@ (tuning_offsets_B.json).
set -euo pipefail
. "${PILOT_LL:?PILOT_LL not exported}/harness/pilot/cluster/ll_env.sh"
KIND=$1 RID=$2 ARM=$3 UNIT=$4 STEP=$5 CPUS=$6; shift 6
ARGS=("$@")
RES=${LL_RES:?LL_RES not exported}; DRY=${LL_DRY:-0}; PROD=${LL_PROD:-0}
STATE=$RES/production; JOBS=$RES/jobs; RECD=$STATE/records
mkdir -p "$STATE" "$JOBS" "$RECD"
JID=${SLURM_JOB_ID:?not a Slurm job}
NAME="ll_${RID}_$JID"
LOG=$JOBS/$NAME.log
HDR="record_id,arm,unit,run_id,workers,wall_s,alloc_core_h,cgroup_core_h,status,cap_core_h,start_epoch,end_epoch,reason,rep_search,rep_selection,rep_certification,rep_tuning_offset,rep_report,rep_total_workflow"
BDCOLS="rep_search,rep_selection,rep_certification,rep_tuning_offset,rep_report,rep_total_workflow"
say() { echo "$(date -Is) [$JID $KIND $RID] $*" | tee -a "$LOG"; }
die() { say "STOP: $*"; exit 2; }

ALLOC=${SLURM_CPUS_PER_TASK:-1}
# Item 6: worker counts. Production: the allocation must equal the step's worker count. Dry DAG: the
# allocation is 1 CPU (no simulator call, no worker is started); R sees the production count.
if [ "$DRY" = 1 ]; then [ "$ALLOC" -eq 1 ] || die "dry DAG jobs run on 1 CPU (got $ALLOC)"
else [ "$ALLOC" -eq "$CPUS" ] || die "allocated $ALLOC CPUs != step worker count $CPUS"; fi
case "$STEP" in baton|hold|cbo|pso|ga|sa) [ "$CPUS" -eq 16 ] || die "search step $STEP needs 16 workers";;
  cert) [ "$CPUS" -eq 19 ] || die "certification needs 19 workers";; tune) [ "$CPUS" -eq 1 ] || die "tuning runs use 1 worker";; esac

jget() { python3 -c 'import json,sys
d=json.load(open(sys.argv[1]))
for k in sys.argv[2].split("."): d=d[k]
print(d)' "$1" "$2"; }
need() { [ -s "$1" ] || die "upstream file $1 is absent (no silent fallback; item 10)"; }
resolve() { # one arg -> placeholders replaced
  local a=$1
  if [[ $a == *@NM@* || $a == *@NH@* ]]; then need "$STATE/B_match_PSA.json"; local nm; nm=$(jget "$STATE/B_match_PSA.json" n_match)
    [ "$nm" -ge 1 ] || die "n_match < 1"; a=${a//@NM@/$nm}; a=${a//@NH@/$(awk -v n="$nm" 'BEGIN{printf "%d", int(0.25*n + 0.5)}')}; fi
  if [[ $a == *@CBO@* || $a == *@PSO@* ]]; then need "$STATE/tuning_choice.json"
    a=${a//@CBO@/$(jget "$STATE/tuning_choice.json" methods.cbo.chosen)}; a=${a//@PSO@/$(jget "$STATE/tuning_choice.json" methods.pso.chosen)}; fi
  if [[ $a == *@OC@* || $a == *@OP@* ]]; then need "$STATE/tuning_offsets.json"
    a=${a//@OC@/$(jget "$STATE/tuning_offsets.json" cbo)}; a=${a//@OP@/$(jget "$STATE/tuning_offsets.json" pso)}; fi
  # E2 (Scenario B manifest Sections 4-5): @NMB@ n_match_B, @NHB@ floor(0.25 x n_match_B) (held-out
  # checks; the manifest says floor), @GA@ @SA@ from tuning_choice_ext.json, @OB_<method>@ offsets_B.
  if [[ $a == *@NMB@* || $a == *@NHB@* ]]; then need "$STATE/B_match_PB.json"; local nb; nb=$(jget "$STATE/B_match_PB.json" n_match)
    [ "$nb" -ge 1 ] || die "n_match_B < 1"; a=${a//@NMB@/$nb}; a=${a//@NHB@/$(awk -v n="$nb" 'BEGIN{printf "%d", int(0.25*n)}')}; fi
  if [[ $a == *@GA@* || $a == *@SA@* ]]; then need "$STATE/tuning_choice_ext.json"
    a=${a//@GA@/$(jget "$STATE/tuning_choice_ext.json" methods.ga.chosen)}; a=${a//@SA@/$(jget "$STATE/tuning_choice_ext.json" methods.sa.chosen)}; fi
  if [[ $a == *@OB_* ]]; then need "$STATE/tuning_offsets_B.json"; local m
    for m in cbo pso ga sa; do a=${a//@OB_$m@/$(jget "$STATE/tuning_offsets_B.json" $m)}; done; fi
  printf '%s' "$a"; }

ll_modules
TMPD=$(mktemp -d "/tmp/pilot_ll_${JID}.XXXXXX"); trap 'rm -rf "$TMPD"' EXIT
# E2U CHANGE (1), as e2c/certrecovery/job_certrecovery.sbatch (E2c CERT-PB-sa-1004, PB-pso-1003): first free port (ss) in 11500-11999
PORT=""; for ((i = 0; i < 500; i++)); do p=$((11500 + (JID + i) % 500))
  if [ -z "$(ss -Htan "( sport = :$p )" 2>/dev/null)" ]; then PORT=$p; break; fi; done
[ -n "$PORT" ] || die "no free TCP port in 11500-11999"
REG=$JOBS/$NAME.port_registry
echo "$PORT $$ sim $NAME $(date -Is)" > "$REG"
JOBENV=(HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD"
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null R_LIBS="$LL_FROZEN:$LL_COMP" R_LIBS_USER="$LL_FROZEN"
  BATON_DISABLE_KSNAP=1 SLURM_CPUS_PER_TASK="$CPUS" R_PARALLEL_PORT="$PORT"
  PILOT_ROOT="$LL_PILOT" PILOT_FROZEN_LIB="$LL_FROZEN" PILOT_COMP_LIB="$LL_COMP" PILOT_F0_DIR="$LL_F0" PILOT_RESULTS="$RES"
  PILOT_JOB_PID=$$ PILOT_JOB_NAME="$NAME" PILOT_JOB_CPUS="$CPUS" PILOT_JOB_CLASS=sim PILOT_PORT_REGISTRY="$REG")
[ "$PROD" = 1 ] && JOBENV+=(PILOT_PRODUCTION=1)
# E2c (PI ruling 2026-10-23b): forwarded only when the submitter exports PILOT_E2C=1 (pilot/e2c/cluster/e2c_env.sh).
if [ "${PILOT_E2C:-0}" = 1 ]; then
  JOBENV+=(PILOT_E2C=1 PILOT_E2C_FREEZE="${PILOT_E2C_FREEZE:?}" PILOT_E2C_P6R="${PILOT_E2C_P6R:?}" PILOT_E2C_M4S="${PILOT_E2C_M4S:?}"
    PILOT_E2C_ENGINE_DIR="$JOBS/engine/$NAME")
  [ -n "${PILOT_E2C_TEST_R:-}" ] && JOBENV+=(PILOT_E2C_TEST_R="$PILOT_E2C_TEST_R")
  [ -n "${PILOT_E2C_SMOKE_BATON:-}" ] && JOBENV+=(PILOT_E2C_SMOKE_BATON="$PILOT_E2C_SMOKE_BATON")
  mkdir -p "$JOBS/engine/$NAME"
fi
# E2U CHANGE (2): forwarded only when the submitter exports PILOT_E2U=1 (pilot/e2u/cluster/e2u_env.sh); E2u needs E2c.
if [ "${PILOT_E2U:-0}" = 1 ]; then
  [ "${PILOT_E2C:-0}" = 1 ] || die "PILOT_E2U=1 requires PILOT_E2C=1"
  JOBENV+=(PILOT_E2U=1 PILOT_E2U_FREEZE="${PILOT_E2U_FREEZE:?}")
fi

{
  echo "== CLUSTER PILOT JOB HEADER =="
  echo "  job        $NAME (slurm $JID) kind $KIND step $STEP"
  echo "  run        rid=$RID arm=$ARM unit=$UNIT cpus=$CPUS alloc=$ALLOC dry=$DRY production=$PROD"
  echo "  args       ${ARGS[*]:-}"
  echo "  host       $(hostname)  start $(date -Is)  limit ${SLURM_JOB_END_TIME:-?}"
  echo "  harness    manifest sha256 $(sha256sum "$LL_HARNESS/HARNESS_MANIFEST" | cut -c1-16)  $(grep '^# source HEAD' "$LL_HARNESS/HARNESS_MANIFEST")"
  echo "  f0_git     $(git -C "$LL_F0" rev-parse HEAD)"
  echo "== JOB ENVIRONMENT (complete; env -i) =="; printf '  %s\n' "${JOBENV[@]}" | LC_ALL=C sort
} >> "$LOG"

R_RC=0; KILLED=0; RPID=""
on_limit() { KILLED=1; [ -n "$RPID" ] && { kill -KILL -- "-$RPID" 2>/dev/null || kill -KILL "$RPID" 2>/dev/null || true; }; }
trap on_limit USR1 TERM
rjob() { # Rscript args... (own process group, explicit environment); sets R_RC
  setsid env -i "${JOBENV[@]}" Rscript "$@" >> "$LOG" 2>&1 &
  RPID=$!; set +e; wait "$RPID"; R_RC=$?
  while kill -0 "$RPID" 2>/dev/null; do wait "$RPID"; R_RC=$?; done; set -e; RPID=""; }
cg_usec() { local p; p=$(sed -n 's/^0:://p' /proc/self/cgroup | sed -E 's#(/job_[0-9]+)/.*#\1#')
  awk '$1=="usage_usec"{print $2}' "/sys/fs/cgroup$p/cpu.stat" 2>/dev/null || echo NA; }
write_record() { # status reason t0 t1 u0 u1 [breakdown_file] [record_id]
  local st=$1 rs=$2 t0=$3 t1=$4 u0=$5 u1=$6 bdf=${7:-} rid_rec=${8:-pilot_${RID}_$JID} ex=",NA,NA,NA,NA,NA,NA"
  [ -n "$bdf" ] && [ -s "$bdf" ] && [ "$(head -1 "$bdf")" = "$BDCOLS" ] && ex=",$(sed -n 2p "$bdf")"
  local tl; tl=$(squeue -h -j "$JID" -o %l 2>/dev/null || echo NA)
  local cap; cap=$(awk -v t="$tl" -v c="$ALLOC" 'BEGIN{n=split(t,a,"[-:]"); s=0;
    if (t ~ /-/) s=a[1]*86400+a[2]*3600+a[3]*60+a[4]; else if (n==3) s=a[1]*3600+a[2]*60+a[3]; else if (n==2) s=a[1]*60+a[2];
    printf "%.2f", s*c/3600}')
  local f=$RECD/$RID.csv
  [ ! -e "$f" ] || die "record $f exists (not retried)"
  { echo "$HDR"; awk -v id="$rid_rec" -v arm="$ARM" -v ui="$UNIT" -v rid="$RID" -v c="$ALLOC" -v s="$t0" -v e="$t1" \
      -v u0="$u0" -v u1="$u1" -v st="$st" -v cap="$cap" -v rs="$rs" -v ex="$ex" 'BEGIN{
      w=sprintf("%.3f", e-s); g=(u0=="NA"||u1=="NA") ? "NA" : sprintf("%.9f", (u1-u0)/3.6e9);
      printf "%s,%s,%s,%s,%d,%s,%.9f,%s,%s,%s,%s,%s,\"%s\"%s\n", id, arm, ui, rid, c, w, w*c/3600, g, st, cap, s, e, rs, ex }'; } > "$f.tmp"
  mv "$f.tmp" "$f"
  rebuild_records
  say "record $RID status=$st alloc_core_h=$(awk -F, 'NR==2{print $7}' "$f") reason=$rs"; }
rebuild_records() { # production/run_records.csv = header + every per-job row, ordered by end time (atomic rename)
  ( flock -w 120 9 || true
    { echo "$HDR"; for r in "$RECD"/*.csv; do [ -e "$r" ] && sed -n 2p "$r"; done | LC_ALL=C sort -t, -k12,12g; } > "$STATE/run_records.csv.tmp.$JID"
    mv "$STATE/run_records.csv.tmp.$JID" "$STATE/run_records.csv" ) 9> "$STATE/run_records.lock"; }

refuse_existing() { # local run_step(): a prior record is never retried; a run dir without a record is refused
  [ ! -e "$RECD/$RID.csv" ] || die "$RID already has a record ($(awk -F, 'NR==2{print $9}' "$RECD/$RID.csv")); not retried"
  if [[ "$RID" != CERT-* ]] && [ -e "$RES/$RID/sim_ledger.csv" ]; then die "$RES/$RID exists without a run record"; fi; }

G="$LL_PILOT/bin/campaign_guard.R"
SEEDS="1001 1002 1003 1004 1005"
ids_of() { grep -oE "^  - id: $1-[0-9]+" "$LL_PILOT/config/tuning_grids.yml" | awk '{print $3}'; }

case "$KIND" in
run)
  refuse_existing
  RA=(); for a in "${ARGS[@]}"; do RA+=("$(resolve "$a")"); done
  phase=search_select; for a in "${RA[@]}"; do [[ $a == phase=* ]] && phase=${a#phase=}; done
  for a in "${RA[@]}"; do [[ $a == workers=* ]] && { [ "${a#workers=}" -eq "$CPUS" ] || die "workers=${a#workers=} != $CPUS"; }; done
  say "driver args: ${RA[*]}"
  if [ "$DRY" = 1 ] && [ "$phase" = certify ]; then
    rjob -e 'source(file.path(Sys.getenv("PILOT_ROOT"), "R", "job_header.R")); pilot_job_header()'
    [ "$R_RC" -eq 0 ] || die "job header failed (rc $R_RC)"
    say "DRY (certify): job header passed with SLURM_CPUS_PER_TASK=$CPUS; the certify dry pass needs the search state, which a dry DAG has not got"
  else
    rjob "$LL_PILOT/bin/run_pilot_run.R" "${RA[@]}" dry_run=1
    [ "$R_RC" -eq 0 ] || die "production dry run failed for $RID (rc $R_RC)"
    grep -q "DRY RUN OK" "$LOG" || die "dry pass did not report DRY RUN OK"
  fi
  if [ "$DRY" = 1 ]; then
    t=$(date +%s.%N); write_record complete "DRY RUN SYNTHETIC (dry DAG; actual dry-pass job, 1 CPU)" "$t" "$t" NA NA "" "dry_${RID}_$JID"
    exit 0
  fi
  BDF=$JOBS/$NAME.breakdown.csv; JOBENV+=(PILOT_BREAKDOWN_FILE="$BDF")
  T0=$(date +%s.%N); U0=$(cg_usec)
  rjob "$LL_PILOT/bin/run_pilot_run.R" "${RA[@]}"
  T1=$(date +%s.%N); U1=$(cg_usec)
  if [ $KILLED -eq 1 ]; then write_record killed "killed at Slurm time limit (USR1 120 s before the limit)" "$T0" "$T1" "$U0" "$U1" "$BDF"; exit 3; fi
  if [ "$R_RC" -ne 0 ]; then write_record error "job exit code $R_RC" "$T0" "$T1" "$U0" "$U1" "$BDF"; exit 5; fi
  write_record complete "ended under cap" "$T0" "$T1" "$U0" "$U1" "$BDF"
  grep -q "T2 RUN DONE" "$LOG" || die "$RID: driver did not reach its summary (ledger/charge checks)"
  say "done";;
smoke)
  [ "$PROD" = 0 ] || die "smoke jobs never run in production mode"
  refuse_existing
  BDF=$JOBS/$NAME.breakdown.csv; JOBENV+=(PILOT_BREAKDOWN_FILE="$BDF")
  T0=$(date +%s.%N); U0=$(cg_usec)
  rjob "$LL_PILOT/${ARGS[0]}" "${ARGS[@]:1}"
  T1=$(date +%s.%N); U1=$(cg_usec)
  if [ $KILLED -eq 1 ]; then write_record killed "killed at Slurm time limit" "$T0" "$T1" "$U0" "$U1" "$BDF"; exit 3; fi
  if [ "$R_RC" -ne 0 ]; then write_record error "job exit code $R_RC" "$T0" "$T1" "$U0" "$U1" "$BDF"; exit 5; fi
  write_record complete "ended under cap" "$T0" "$T1" "$U0" "$U1" "$BDF";;
bmatch)
  BM=$STATE/B_match_PSA.json; [ ! -e "$BM" ] || die "$BM exists; B_match is written once"
  if [ "$DRY" = 1 ]; then
    echo '{"PROVISIONAL_DRY_RUN": "dry DAG placeholder, no BATON run exists", "B_match": 300000, "n_match": 100}' > "$BM"
    say "DRY placeholder $(cat "$BM")"
  else
    for s in $SEEDS; do [ "$(awk -F, 'NR==2{print $9}' "$RECD/PSA-baton-$s.csv" 2>/dev/null)" = complete ] || die "PSA-baton-$s is not complete"; done
    rjob "$G" bmatch "$RES" "$BM" P-SA $(for s in $SEEDS; do echo PSA-baton-$s; done)
    [ "$R_RC" -eq 0 ] && [ -s "$BM" ] || die "B_match computation failed (rc $R_RC)"
    { echo "---- $BM ----"; cat "$BM"; } >> "$LOG"
  fi
  say "B_match=$(jget "$BM" B_match) n_match=$(jget "$BM" n_match)";;
tuneselect)
  TC=$STATE/tuning_choice.json; [ ! -e "$TC" ] || die "$TC exists"; need "$STATE/B_match_PSA.json"
  if [ "$DRY" = 1 ]; then
    echo '{"PROVISIONAL_DRY_RUN": true, "methods": {"cbo": {"chosen": "cbo-1"}, "pso": {"chosen": "pso-1"}}}' > "$TC"
  else
    rjob "$G" tune-select "$RES" "$TC" "$(jget "$STATE/B_match_PSA.json" n_match)" cbo,pso
    [ "$R_RC" -eq 0 ] && [ -s "$TC" ] || die "tuning selection failed (rc $R_RC)"
    { echo "---- $TC ----"; cat "$TC"; } >> "$LOG"
  fi
  say "tuning choice: cBO $(jget "$TC" methods.cbo.chosen), PSO $(jget "$TC" methods.pso.chosen)";;
offsets)
  TO=$STATE/tuning_offsets.json; [ ! -e "$TO" ] || die "$TO exists"
  if [ "$DRY" = 1 ]; then OC=0; OP=0
  else
    off() { local m=$1 ids="" cfg s
      for cfg in $(ids_of "$m"); do for s in 8001 8002 8003; do ids="$ids TUNE-$m-$cfg-$s"; done; done
      ids="$ids HOLD-$m-8001"
      env -i "${JOBENV[@]}" Rscript "$G" offset "$RES" $ids; }
    OC=$(off cbo | tr -d ' \n') || die "offset failed for cbo"; OP=$(off pso | tr -d ' \n') || die "offset failed for pso"
    [ -n "$OC" ] && [ -n "$OP" ] || die "empty offset"
  fi
  printf '{"cbo": %s, "pso": %s, "rule": "total tuning + held-out replicates of the method / 5", "timestamp": "%s"%s}\n' \
    "$OC" "$OP" "$(date -Is)" "$( [ "$DRY" = 1 ] && echo ', "PROVISIONAL_DRY_RUN": "placeholder 0"')" > "$TO"
  say "tuning offsets: cBO $OC, PSO $OP";;
bmatchB)   # E2 manifest Section 5: B_match_B from the five P-B BATON runs -> production/B_match_PB.json
  BM=$STATE/B_match_PB.json; [ ! -e "$BM" ] || die "$BM exists; B_match_B is written once"
  [ "$DRY" = 0 ] || die "bmatchB has no dry placeholder (E2 is never dry-run through this kind)"
  for s in $SEEDS; do [ "$(awk -F, 'NR==2{print $9}' "$RECD/PB-baton-$s.csv" 2>/dev/null)" = complete ] || die "PB-baton-$s is not complete"; done
  rjob "$G" bmatch "$RES" "$BM" P-B $(for s in $SEEDS; do echo PB-baton-$s; done)
  [ "$R_RC" -eq 0 ] && [ -s "$BM" ] || die "B_match_B computation failed (rc $R_RC)"
  { echo "---- $BM ----"; cat "$BM"; } >> "$LOG"
  say "B_match_B=$(jget "$BM" B_match) n_match_B=$(jget "$BM" n_match)";;
tuneselectext)   # E2 manifest Section 4: GA and SA choice -> production/tuning_choice_ext.json
  TC=$STATE/tuning_choice_ext.json; [ ! -e "$TC" ] || die "$TC exists"
  rjob "$G" tune-select-ext "$RES" "$TC" n_evals=111
  [ "$R_RC" -eq 0 ] && [ -s "$TC" ] || die "E2 tuning selection failed (rc $R_RC)"
  { echo "---- $TC ----"; cat "$TC"; } >> "$LOG"
  say "E2 tuning choice: GA $(jget "$TC" methods.ga.chosen), SA $(jget "$TC" methods.sa.chosen)";;
offsetsB)   # E2 manifest Section 12 item 1: tuning offsets per comparator -> production/tuning_offsets_B.json
  # (cBO/PSO: the pilot's P-TUNE-SIM tuning ledgers, frozen import under $RES/pilot_tuning_import; GA/SA: the E2
  # TUNE runs in $RES; each + HOLDB-<m>-8001 incl. its certification rows; total / 5, undivided kept beside it)
  TO=$STATE/tuning_offsets_B.json; [ ! -e "$TO" ] || die "$TO exists; tuning offsets B are written once"
  [ "$DRY" = 0 ] || die "offsetsB has no dry placeholder (E2 is never dry-run through this kind)"
  IMP=$RES/pilot_tuning_import; need "$IMP/SHA256SUMS"
  for m in cbo pso ga sa; do for r in HOLDB-$m-8001 CERT-HOLDB-$m-8001; do
    [ "$(awk -F, 'NR==2{print $9}' "$RECD/$r.csv" 2>/dev/null)" = complete ] || die "$r is not complete"; done; done
  rjob "$G" offsets-b "$RES" "$IMP" "$TO"
  [ "$R_RC" -eq 0 ] && [ -s "$TO" ] || die "tuning offsets B computation failed (rc $R_RC)"
  { echo "---- $TO ----"; cat "$TO"; } >> "$LOG"
  for m in cbo pso ga sa; do v=$(jget "$TO" $m)
    [[ $v =~ ^[0-9]+(\.[0-9]+)?$ ]] || die "offset $m '$v' is not a plain decimal (resolve() substitutes it for @OB_$m@)"; done
  say "tuning offsets B (replicates per evaluation run): cBO $(jget "$TO" cbo), PSO $(jget "$TO" pso), GA $(jget "$TO" ga), SA $(jget "$TO" sa)";;
analysis)
  rebuild_records
  [ "$(head -1 "$STATE/run_records.csv")" = "$HDR" ] || die "run_records.csv header differs from the local schema"
  say "run_records.csv: $(($(wc -l < "$STATE/run_records.csv") - 1)) rows, header = local schema ($(head -1 "$STATE/run_records.csv" | tr ',' '\n' | wc -l) columns)"
  if [ "$DRY" = 1 ]; then
    if [ -n "${LL_FIXTURE:-}" ]; then
      rjob "$LL_PILOT/bin/run_analysis.R" "$LL_FIXTURE" "$LL_FIXTURE/production" "$STATE/analysis_fixture/pilot-results-fixture.md" \
        "$STATE/analysis_fixture" 1 "runs=${LL_FIXTURE_RUNS:-.}" label=DRY-FIXTURE
      [ "$R_RC" -eq 0 ] || die "analysis on the fixture failed (rc $R_RC)"
      grep "^ANALYSIS" "$LOG" | tail -1
    else say "DRY: no fixture given; analysis not run"; fi
  else
    rjob "$LL_PILOT/bin/run_analysis.R" "$RES" "$STATE" "$STATE/analysis/pilot-results-cluster.md" "$STATE/analysis" 1
    [ "$R_RC" -eq 0 ] || die "analysis stage 1 failed (rc $R_RC)"
  fi
  say "done";;
*) die "unknown kind $KIND";;
esac
