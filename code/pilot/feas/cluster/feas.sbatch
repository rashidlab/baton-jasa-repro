#!/bin/bash
#SBATCH --job-name=feasI
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --mem=16G
#SBATCH --no-requeue
#SBATCH --hint=nomultithread
# feas.sbatch -- one Stage I task (SEAMLESS-FEASIBILITY-PLAN.md Sections 3.1-3.4). COMPUTE NODE ONLY. NOT SUBMITTED.
# Submitted only by feas_submit.sh (admission on $FEAS/ledger.tsv, cap 55.0 core-h; --time and --cpus-per-task from
# FEAS_FREEZE.md). Job name feasI, NOT stageV*: the pinned budget library treats any stageV* job missing from its
# ledger as unrecorded, so a stageV* name here would block the verification program (and vice versa, see FEAS-BUILD.md).
#   sbatch ... feas.sbatch smoke 1 <tag>                 4 anchors, R 200, smoke_4.csv (seeds 45201-45204)
#   sbatch ... feas.sbatch screen <1-10> <tag>           design_300.csv rows 30(t-1)+1 .. 30t, R 3,000, eval_seed
#   sbatch ... feas.sbatch confirm <1-2> <tag> <screen tag>  candidates rows 5(t-1)+1 .. min(5t, K), R 10,000, confirm_seed
# Output $FEAS/out/<tag>/<phase>_<t>/ (rows.csv, switch_calls.tsv); refuses to reuse it.
set -euo pipefail
. "${FEAS_ENV:-/proj/LAB/USER/e2_ll/harness_feas/cluster/feas_env.sh}"
PHASE=${1:?phase}; T=${2:?task}; TAG=${3:?tag}
JID=${SLURM_JOB_ID:?not a Slurm job}; CPUS=${SLURM_CPUS_PER_TASK:?}
[[ "$TAG" =~ ^[A-Za-z0-9_.-]+$ ]] && [[ "$T" =~ ^[0-9]+$ ]] || { echo "bad tag or task" >&2; exit 2; }
verify_budget_lib || exit 2
pm() { stagev_param "$1" || exit 2; }
case "$PHASE" in
  smoke)   DES=$FEAS/design/smoke_4.csv; WANT=$(verify_freeze_str FEAS_SMOKE_MD5); R=200; SC=smoke_seed; N=4; A=1; B=4
           [ "$T" = 1 ] || exit 2;;
  screen)  DES=$FEAS/design/design_300.csv; WANT=$(verify_freeze_str FEAS_DESIGN_MD5); R=$(pm FEAS_SCREEN_R); SC=eval_seed
           NP=$(pm FEAS_SCREEN_POINTS_PER_TASK); [ "$T" -ge 1 ] && [ "$T" -le "$(pm FEAS_SCREEN_TASKS)" ] || exit 2
           A=$(( (T - 1) * NP + 1 )); B=$(( T * NP ));;
  confirm) ST=${4:?screen tag}; [[ "$ST" =~ ^[A-Za-z0-9_.-]+$ ]] || exit 2
           DES=$FEAS/out/select_$ST/candidates.csv; WANT=$(cut -d' ' -f1 "$FEAS/out/select_$ST/candidates.md5"); R=$(pm FEAS_CONFIRM_R); SC=confirm_seed
           K=$(( $(wc -l < "$DES") - 1 )); A=$(( (T - 1) * 5 + 1 )); B=$(( T * 5 < K ? T * 5 : K )); [ "$A" -le "$B" ] || exit 2;;
  *) echo "bad phase" >&2; exit 2;;
esac
[ "$(md5sum < "$DES" | cut -c1-32)" = "$WANT" ] || { echo "$DES md5 != frozen $WANT (fail closed)" >&2; exit 2; }
[ "${SLURM_CPUS_ON_NODE:-unset}" = "$CPUS" ] || { echo "cpus on node ${SLURM_CPUS_ON_NODE:-unset} != $CPUS" >&2; exit 2; }
OUT=$FEAS/out/$TAG/${PHASE}_$T
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$(dirname "$OUT")"
p6r_modules
TMPD=$(mktemp -d "/tmp/feas_${JID}.XXXXXX"); trap 'rm -rf "$TMPD"' EXIT
echo "$(date -Is) job $JID host $(hostname -s) cpus $CPUS $PHASE/$T rows $A:$B R $R seeds $SC design $DES out $OUT"
env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD" \
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null BATON_DISABLE_KSNAP=1 SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID" \
  R_LIBS="$VERIFY_LIB_M1" R_LIBS_USER="$VERIFY_LIB_M1" VERIFY_EXPECTED_LIB="$VERIFY_LIB_M1" \
  VERIFY_ROOT="$VERIFY" VERIFY_F0_DIR="$E2_F0" \
  Rscript "$FEAS/R/seamless_screen.R" --design "$DES" --rows "$A:$B" --R "$R" --seed-col "$SC" --out "$OUT"
