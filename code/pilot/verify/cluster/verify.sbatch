#!/bin/bash
#SBATCH --job-name=stageV-verify
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --mem=16G
#SBATCH --no-requeue
#SBATCH --hint=nomultithread
# verify.sbatch -- one task of freeze/verify_tasks.tsv (phases equiv, stageA_m4, stageA_m1, stageB_m4, stageB_m1).
# COMPUTE NODE ONLY. Stage B tasks run the Stage A worker scripts with --stage B, which refuse without a valid PI
# release token (verify_policy.R verify_release_check) and apply the Stage B seed lock.
# NOT SUBMITTED. Submitted only by verify_submit.sh (budget admission, ledger, --time and --cpus-per-task from the
# task table). Job name starts with "stageV" on purpose: the pinned budget library's unrecorded-job check
# (stagev_running, review D4) matches ^stageV, so a verification job missing from this program's ledger blocks
# every admission. Output $VERIFY/out/<tag>/<phase>_<task>/ (refuses to reuse it).
#   sbatch ... verify.sbatch <phase> <task> <tag>
set -euo pipefail
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
PHASE=${1:?phase}; T=${2:?task}; TAG=${3:?tag}
JID=${SLURM_JOB_ID:?not a Slurm job}; CPUS=${SLURM_CPUS_PER_TASK:?}
[[ "$TAG" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad tag" >&2; exit 2; }
case "$PHASE" in equiv|stageA_m4|stageA_m1|stageB_m4|stageB_m1) ;; *) echo "bad phase" >&2; exit 2;; esac
ROW=$(awk -F'\t' -v p="$PHASE" -v t="$T" 'NR > 1 && $1 == p && $2 == t' "$VERIFY/freeze/verify_tasks.tsv")
[ -n "$ROW" ] || { echo "no task $PHASE/$T in the frozen task table" >&2; exit 2; }
IFS=$'\t' read -r _ _ MODEL DES SEED R SW INS LIBK WANT_CPUS _ _ <<< "$ROW"
[ "$CPUS" = "$WANT_CPUS" ] && [ "${SLURM_CPUS_ON_NODE:-unset}" = "$WANT_CPUS" ] || { echo "cpus $CPUS / on node ${SLURM_CPUS_ON_NODE:-unset} != frozen $WANT_CPUS (fail closed)" >&2; exit 2; }
grep -q '^GATE-verify-lib: PASS' "$VERIFY/out/GATE-verify-lib.txt" || { echo "library gate not PASS" >&2; exit 2; }
[ "$PHASE" = equiv ] || [ -f "$VERIFY/out/EQUIV-PASS.txt" ] || { echo "the shared university cluster equivalence check not PASS: Stage A refused" >&2; exit 2; }
OUT=$VERIFY/out/$TAG/${PHASE}_$T
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$OUT" "$VERIFY/ports"
p6r_modules
TMPD=$(mktemp -d "/tmp/verify_${JID}.XXXXXX")
BASEENV=(HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD"
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null BATON_DISABLE_KSNAP=1 SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID"
  VERIFY_ROOT="$VERIFY" VERIFY_F0_DIR="$E2_F0" VERIFY_FREEZE="$STAGEV_FREEZE" VERIFY_RELEASE_TOKEN="$VERIFY_RELEASE_TOKEN")
echo "$(date -Is) job $JID host $(hostname -s) cpus $CPUS task $PHASE/$T model $MODEL design $DES seed $SEED R $R switch $SW instrument $INS out $OUT"
rc=0
if [ "$MODEL" = m1 ]; then
  IFS=, read -r -a SWS <<< "$SW"; IFS=, read -r -a LIBS <<< "$LIBK"
  for i in "${!SWS[@]}"; do
    case "${LIBS[$i]}" in frozen) L=$E2_FROZEN_LIB; M=none;; m1) L=$VERIFY_LIB_M1; M=${SWS[$i]};; *) exit 2;; esac
    [ "${SWS[$i]}" = frozen ] && M=none
    # frozen-library reference runs (mode none) are stage "test" for the seed lock: they produce no evidence row,
    # only the bitwise reference; every M1-build run is seed-locked as Stage A.
    ST=A; [ "$M" = none ] && ST=test
    [ "$PHASE" = stageB_m1 ] && ST=B
    # R = 200 equivalence identity runs give no evidence row, only the bitwise check: stage "test" (commit review)
    [ "$PHASE" = equiv ] && [ "$R" != 10000 ] && ST=test
    env -i "${BASEENV[@]}" R_LIBS="$L" R_LIBS_USER="$L" VERIFY_EXPECTED_LIB="$L" \
      Rscript "$VERIFY/R/verify_seamless.R" --stage "$ST" --design "$DES" --seed "$SEED" --R "$R" --mode "$M" \
        --instrument "$INS" --out "$OUT/${SWS[$i]}_${LIBS[$i]}" || rc=$?
    [ "$rc" = 0 ] || break
  done
else
  HOST=$(hostname -s); REG=$VERIFY/ports/$HOST.reg; touch "$REG"; PORT=""
  exec 9>"$REG.lock"; flock 9
  for ((i = 0; i < 500; i++)); do p=$((13500 + (JID + i) % 500))        # 13500-13999: disjoint from E2, p6rep, Stage V
    if [ -z "$(ss -Htan "( sport = :$p )" 2>/dev/null)" ] && ! awk -v p="$p" '$1==p && $3=="active"{f=1} END{exit !f}' "$REG"; then PORT=$p; break; fi; done
  [ -n "$PORT" ] && echo "$PORT $JID active $HOST $(date -Is)" >> "$REG"
  flock -u 9
  [ -n "$PORT" ] || { echo "no free port" >&2; exit 2; }
  trap '( flock 9; sed -i "s/^$PORT $JID active /$PORT $JID released /" "$REG" ) 9>"$REG.lock"; rm -rf "$TMPD"' EXIT
  DSMD5=$(verify_freeze_str VERIFY_DESIGNS_SRC_MD5) || exit 2
  ST=A; [ "$PHASE" = stageB_m4 ] && ST=B
  TA=(); [ "$R" != 10000 ] && TA=(--allow-test-R 1)
  VI=none; [ "$INS" = trial ] && VI=trial
  env -i "${BASEENV[@]}" R_LIBS="$VERIFY_LIB_M4" R_LIBS_USER="$VERIFY_LIB_M4" R_PARALLEL_PORT="$PORT" P6R_PORT_REG="$REG" \
    PILOT_ROOT="$E2_PILOT" PILOT_F0_DIR="$E2_F0" PILOT_RESULTS="$TMPD/pilot_results_unused" \
    P6R_ROOT="$P6REP" P6R_E2_HARNESS="$P6R_E2_HARNESS" P6R_EXPECTED_LIB="$VERIFY_LIB_M4" \
    VERIFY_DESIGNS_SRC="$VERIFY_DESIGNS_SRC" VERIFY_DESIGNS_SRC_MD5="$DSMD5" \
    Rscript "$VERIFY/R/verify_m4_run.R" --stage "$ST" --switch "$SW" --vinstrument "$VI" \
      --designs-file "$OUT/designs_verify.rds" --out "$OUT" --mode p6 --instrument split \
      --designs "$DES" --R "$R" --seeds "$SEED" --row own "${TA[@]}" || rc=$?
fi
exit "$rc"
