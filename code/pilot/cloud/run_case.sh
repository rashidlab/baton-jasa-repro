#!/bin/bash
# run_case.sh -- run ONE task of the frozen verification task table (pilot/verify/freeze/verify_tasks.tsv) inside the
# cloud image, exactly as pilot/verify/cluster/verify.sbatch runs it on the shared university cluster: same worker script, arguments,
# library layout, seed, R and worker count (cpus column; never changed), same clean environment (env -i + BASEENV).
# Slurm-only pieces are emulated: SLURM_JOB_ID = cloud<task>, a private port registry with one active line.
#   run_case.sh <phase equiv|stageA_m4> <task> <tag> [designs_verify.rds of the shared university cluster run, m4 only]
# Output: /out/<tag>/<phase>_<task>/ (refuses to reuse it), log at /out/<tag>/logs/<phase>_<task>.log
set -euo pipefail
PHASE=${1:?phase}; T=${2:?task}; TAG=${3:?tag}; LL_DV=${4:-}
H=/opt/atbo/harness/pilot; VERIFY=$H/verify; F0=/opt/atbo/f0; HERE=$(cd "$(dirname "$0")" && pwd)
LIB_FROZEN=/opt/lib/frozen; LIB_M4=/opt/lib/m4; LIB_M1=/opt/lib/m1
case "$PHASE" in equiv|stageA_m4) ;; *) echo "phase $PHASE not used by the prototype" >&2; exit 2;; esac
ROW=$(awk -F'\t' -v p="$PHASE" -v t="$T" 'NR > 1 && $1 == p && $2 == t' "$VERIFY/freeze/verify_tasks.tsv")
[ -n "$ROW" ] || { echo "no task $PHASE/$T in the frozen task table" >&2; exit 2; }
IFS=$'\t' read -r _ _ MODEL DES SEED R SW INS LIBK CPUS _ _ <<< "$ROW"
OUT=/out/$TAG/${PHASE}_$T
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$OUT" "/out/$TAG/logs"
JID="cloud${PHASE}${T}"
TMPD=$(mktemp -d "/tmp/verify_${JID}.XXXXXX")
BASEENV=(HOME=/root PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD"
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null BATON_DISABLE_KSNAP=1 SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID"
  VERIFY_ROOT="$VERIFY" VERIFY_F0_DIR="$F0" VERIFY_FREEZE="$VERIFY/freeze/VERIFY_FREEZE.md" VERIFY_RELEASE_TOKEN=/nonexistent)
echo "$(date -Is) job $JID host $(hostname -s) nproc $(nproc) cpus $CPUS task $PHASE/$T model $MODEL design $DES seed $SEED R $R switch $SW instrument $INS out $OUT"
t0=$(date +%s.%N); rc=0
if [ "$MODEL" = m1 ]; then
  IFS=, read -r -a SWS <<< "$SW"; IFS=, read -r -a LIBS <<< "$LIBK"
  for i in "${!SWS[@]}"; do
    case "${LIBS[$i]}" in frozen) L=$LIB_FROZEN; M=none;; m1) L=$LIB_M1; M=${SWS[$i]};; *) exit 2;; esac
    [ "${SWS[$i]}" = frozen ] && M=none
    ST=A; [ "$M" = none ] && ST=test
    [ "$PHASE" = equiv ] && [ "$R" != 10000 ] && ST=test
    env -i "${BASEENV[@]}" R_LIBS="$L" R_LIBS_USER="$L" VERIFY_EXPECTED_LIB="$L" \
      Rscript "$VERIFY/R/verify_seamless.R" --stage "$ST" --design "$DES" --seed "$SEED" --R "$R" --mode "$M" \
        --instrument "$INS" --out "$OUT/${SWS[$i]}_${LIBS[$i]}" || rc=$?
    [ "$rc" = 0 ] || break
  done
else
  [ -f "$LL_DV" ] || { echo "m4 task needs the shared university cluster designs_verify.rds" >&2; exit 2; }
  PORT=$((13500 + T)); REG=$TMPD/ports.reg
  echo "$PORT $JID active $(hostname -s) $(date -Is)" > "$REG"
  DSRC=$TMPD/designs_reported.rds
  env -i "${BASEENV[@]}" Rscript "$HERE/prep_designs.R" "$LL_DV" "$DSRC"
  DSMD5=$(cut -c1-32 "$DSRC.md5")
  ST=A; TA=(); [ "$R" != 10000 ] && TA=(--allow-test-R 1)
  VI=none; [ "$INS" = trial ] && VI=trial
  # P6R_E2_HARNESS = the E2 recert harness root (p6r_protocol.R); P6R_ROOT = the P6 reported harness (p6rep.R, staged/)
  env -i "${BASEENV[@]}" R_LIBS="$LIB_M4" R_LIBS_USER="$LIB_M4" R_PARALLEL_PORT="$PORT" P6R_PORT_REG="$REG" \
    PILOT_ROOT="$H" PILOT_F0_DIR="$F0" PILOT_RESULTS="$TMPD/pilot_results_unused" \
    P6R_ROOT="$H/p6recert" P6R_E2_HARNESS="$H/p6recert" P6R_EXPECTED_LIB="$LIB_M4" \
    VERIFY_DESIGNS_SRC="$DSRC" VERIFY_DESIGNS_SRC_MD5="$DSMD5" \
    Rscript "$VERIFY/R/verify_m4_run.R" --stage "$ST" --switch "$SW" --vinstrument "$VI" \
      --designs-file "$OUT/designs_verify.rds" --out "$OUT" --mode p6 --instrument split \
      --designs "$DES" --R "$R" --seeds "$SEED" --row own "${TA[@]}" || rc=$?
fi
t1=$(date +%s.%N)
printf '%s\t%s\t%s\t%s\t%s\t%s\t%.1f\t%s\n' "$PHASE" "$T" "$DES" "$SEED" "$R" "$CPUS" "$(awk -v a="$t0" -v b="$t1" 'BEGIN{print b-a}')" "$rc" >> "/out/$TAG/walls.tsv"
rm -rf "$TMPD"
exit "$rc"
