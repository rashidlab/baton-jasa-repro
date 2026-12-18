#!/bin/bash
#SBATCH --job-name=ms_multiarm
#SBATCH --partition=general
#SBATCH --cpus-per-task=16
#SBATCH --mem=48G
#SBATCH --time=03:00:00
#SBATCH --array=1-35
#SBATCH --output=logs/ms_multiarm_%A_%a.out
#SBATCH --error=logs/ms_multiarm_%A_%a.err
# =============================================================================
# Per-scenario PARALLEL multiseed re-verify for the multiarm cohort.
# =============================================================================
# Replaces the serial cohort loop: one array task per multiarm scenario, all
# concurrent, each writing its OWN part file (no shared-output clobber). Merge
# afterward with merge_multiseed_multiarm.sh. Snap disabled.
# =============================================================================
set -uo pipefail
cd "${SLURM_SUBMIT_DIR:-/proj/LAB/USER/adaptive-trial-bo-paper}"

if command -v module >/dev/null 2>&1; then
  module load gcc/12.2.0 2>/dev/null || true
  module load r/4.5.0   2>/dev/null || true
fi
export R_LIBS_USER="/proj/LAB/${USER:-USER}/R_libs/4.5"
export SLURM_CPUS_PER_TASK="${SLURM_CPUS_PER_TASK:-16}"

RB="results/pipeline_v04_nosnap/cohortB_multiarm"
MANIFEST="scripts/cluster/array_manifest_recal_nosnap.tsv"
SEEDS="2025,2026,2027,2028,2029"
PARTS="results/diagnostics/multiseed_parts/multiarm"
mkdir -p "$PARTS"

# Snap-disable from campaign config (single source of truth), =1 fallback.
if [ -f config/recal_nosnap.yml ] && command -v Rscript >/dev/null 2>&1; then
  eval "$(Rscript scripts/cluster/recal_config_env.R config/recal_nosnap.yml 2>/dev/null)"
fi
: "${BATON_DISABLE_KSNAP:=1}"; export BATON_DISABLE_KSNAP

# Nth multiarm scenario id (array index 1-based over the cohortB_multiarm rows).
SID=$(awk -F'\t' -v k="${SLURM_ARRAY_TASK_ID}" 'NR>1 && $7=="cohortB_multiarm"{c++; if(c==k){print $6; exit}}' "$MANIFEST")
if [ -z "$SID" ]; then echo "[FATAL] no multiarm scenario for array index ${SLURM_ARRAY_TASK_ID}" >&2; exit 1; fi

echo "================================================================"
echo "  multiarm multiseed re-verify  task=${SLURM_ARRAY_TASK_ID}  scenario=${SID}"
echo "  RB=$RB  KSNAP_DISABLED=${BATON_DISABLE_KSNAP}  seeds=${SEEDS}  cpus=${SLURM_CPUS_PER_TASK}"
echo "  $(date)  host=$(hostname)"
echo "================================================================"

Rscript scripts/multiseed_sensitivity.R \
  --scenarios "$SID" \
  --results_base "$RB" \
  --seeds "$SEEDS" \
  --out "${PARTS}/${SID}.csv"
RC=$?

echo "================================================================"
echo "  task ${SLURM_ARRAY_TASK_ID} (${SID}) done $(date) — exit ${RC}"
echo "================================================================"
exit ${RC}
