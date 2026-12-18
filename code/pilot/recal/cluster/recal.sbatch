#!/bin/bash
#SBATCH --job-name=recalII
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --mem=16G
#SBATCH --no-requeue
#SBATCH --hint=nomultithread
# recal.sbatch -- one Stage II task (SEAMLESS-FEASIBILITY-PLAN.md Section 4). COMPUTE NODE ONLY. NOT SUBMITTED.
# Submitted only by recal_submit.sh (admission on $RECAL/ledger.tsv, cap 250.0 core-h; --time and --cpus-per-task
# from RECAL_FREEZE.md). Job name recalII, NOT stageV*: the pinned budget library treats any stageV* job missing from
# its ledger as unrecorded and would block other harnesses.
#   sbatch ... recal.sbatch smoke 1 <tag>                   H0 philosophy, R 200, warm start + 6 BO evaluations
#   sbatch ... recal.sbatch search <1-4> <tag>              1 minimax, 2 H0, 3 balanced, 4 H1 (seeds 50001..53001)
#   sbatch ... recal.sbatch certify <t> <tag> <select tag>  frozen design t: cert_design rows 5(t-1)+1..5t, R 10,000,
#                                                           seeds 48001-48005, via the Stage I driver seamless_screen.R
# Output $RECAL/out/<tag>/<phase>_<t>/; refuses to reuse it.
set -euo pipefail
. "${RECAL_ENV:-/proj/LAB/USER/e2_ll/harness_recal/cluster/recal_env.sh}"
PHASE=${1:?phase}; T=${2:?task}; TAG=${3:?tag}
JID=${SLURM_JOB_ID:?not a Slurm job}; CPUS=${SLURM_CPUS_PER_TASK:?}
[[ "$TAG" =~ ^[A-Za-z0-9_.-]+$ ]] && [[ "$T" =~ ^[0-9]+$ ]] || { echo "bad tag or task" >&2; exit 2; }
verify_budget_lib || exit 2
pm() { stagev_param "$1" || exit 2; }
SIDS=(cohortB_hybrid_minimax_bidir cohortB_hybrid_H0_bidir cohortB_hybrid_balanced_bidir cohortB_hybrid_H1_bidir)
for f in cohortB_hybrid_recal.csv:RECAL_SCEN_MD5 warm_start.csv:RECAL_WARM_MD5; do
  [ "$(md5sum < "$RECAL/staged/${f%%:*}" | cut -c1-32)" = "$(verify_freeze_str "${f##*:}")" ] || { echo "staged ${f%%:*} md5 != frozen (fail closed)" >&2; exit 2; }
done
[ "${SLURM_CPUS_ON_NODE:-unset}" = "$CPUS" ] || { echo "cpus on node ${SLURM_CPUS_ON_NODE:-unset} != $CPUS" >&2; exit 2; }
OUT=$RECAL/out/$TAG/${PHASE}_$T
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$(dirname "$OUT")"
LIBS=$VERIFY_LIB_M1${RECAL_EXTRA_LIBS:+:$RECAL_EXTRA_LIBS}
p6r_modules
TMPD=$(mktemp -d "/tmp/recal_${JID}.XXXXXX"); trap 'rm -rf "$TMPD"' EXIT
run() { env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD" \
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null BATON_DISABLE_KSNAP=1 SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID" \
  R_LIBS="$LIBS" R_LIBS_USER="$VERIFY_LIB_M1" VERIFY_EXPECTED_LIB="$VERIFY_LIB_M1" RECAL_BATON_LIB="$VERIFY_LIB_M1" \
  VERIFY_ROOT="$VERIFY" VERIFY_F0_DIR="$E2_F0" RECAL_ROOT="$RECAL" Rscript "$@"; }
echo "$(date -Is) job $JID host $(hostname -s) cpus $CPUS $PHASE/$T tag $TAG out $OUT libs $LIBS"
case "$PHASE" in
  smoke)   [ "$T" = 1 ] || exit 2
           run "$RECAL/R/recal_search.R" --scenario cohortB_hybrid_H0_bidir --out "$OUT" --smoke-R 200 --smoke-extra 6;;
  search)  [ "$T" -ge 1 ] && [ "$T" -le 4 ] || exit 2
           run "$RECAL/R/recal_search.R" --scenario "${SIDS[$((T - 1))]}" --out "$OUT";;
  certify) ST=${4:?select tag}; [[ "$ST" =~ ^[A-Za-z0-9_.-]+$ ]] || exit 2
           SEL=$RECAL/out/select_$ST; DES=$SEL/cert_design.csv
           [ "$(md5sum < "$DES" | cut -c1-32)" = "$(cut -d' ' -f1 "$SEL/cert_design.md5")" ] || { echo "$DES md5 != frozen (fail closed)" >&2; exit 2; }
           N=$(( $(wc -l < "$DES") - 1 )); A=$(( (T - 1) * 5 + 1 )); B=$(( T * 5 )); [ "$T" -ge 1 ] && [ "$B" -le "$N" ] || exit 2
           run "$FEAS/R/seamless_screen.R" --design "$DES" --rows "$A:$B" --R "$(pm RECAL_CERT_R)" --seed-col cert_seed --out "$OUT";;
  *) echo "bad phase" >&2; exit 2;;
esac
