#!/bin/bash
#SBATCH --job-name=baton_v04_prod
#SBATCH --partition=general
#SBATCH --cpus-per-task=16
#SBATCH --mem=32G
#SBATCH --time=12:00:00
#SBATCH --array=1-14%4
#SBATCH --output=logs/v04_production_%A_%a.out
#SBATCH --error=logs/v04_production_%A_%a.err

# BATON v0.4.0 final production run.
#
# WHY: The bounds-widening campaign (May 2026) surfaced two failure modes that
# previously could ship: (1) BO local-minimum calibrations producing Pareto
# inversions (multi-arm Optimal at E_0[N]=67.19 dominated by Fleming's 66.18),
# resolved at cc36521b via cross-philosophy warmstart; (2) stored-vs-actual
# operating-characteristic gaps (SYMM H1 with stored type-I < 0.10 but multi-
# seed type-I = 0.165), discovered by Phase C v2 multi-seed verification.
# BATON v0.4.0 adds these two safeguards to the package API: warmstart_from
# parameter (Stage 0 cross-philosophy seeds) and multi_seed_verify gate
# (Stage 4 verification of the calibrated design at 5 seeds x R = 10,000).
#
# This submit script runs all 14 production scenario CSVs through the v0.4.0
# pipeline as one Slurm array. Each task processes one CSV (or a filtered
# subset), invokes scripts/run_v04_production.R which orchestrates:
#   Phase 1: 3-stage calibration (existing run_warmstart_scenarios.R)
#   Phase 2: multi-seed verification at 5 seeds x R = 10,000
#   Phase 3: cross-philosophy warmstart recalibration on multi-seed failures
#   Phase 4: aggregation into v04_verdict.csv
#
# Outputs:
#   results/pipeline_v04/<scenario_id>/<scenario_id>_best_design.csv
#   results/pipeline_v04/v04_multiseed_summary_*.csv (per CSV)
#   results/pipeline_v04/v04_verdict.csv (per CSV; consolidated post-job)
#
# Compute estimate: 14 tasks x ~1-3h calibration + ~30 min multi-seed verify
# + (some) recalibration = ~2-4h wall per task with concurrency 4 = ~8-12h
# total. 16 CPUs/task to allow internal parallelism.

set -euo pipefail

if command -v module >/dev/null 2>&1; then
  module load gcc/12.2.0
  module load r/4.5.0
fi

cd "${SLURM_SUBMIT_DIR:-/proj/LAB/USER/adaptive-trial-bo-paper}"
mkdir -p logs results/pipeline_v04

export R_LIBS_USER="/proj/LAB/${USER:-USER}/R_libs/4.5"
export SLURM_CPUS_PER_TASK=16
export TAR_LOCAL=1

# v0.4.0 production fidelity (matches Phase C v2 standard)
export BO_LOW_REPS="${BO_LOW_REPS:-3000}"
export BO_MED_REPS="${BO_MED_REPS:-5000}"
export BO_HIGH_REPS="${BO_HIGH_REPS:-10000}"
export BO_BUDGET_S1="${BO_BUDGET_S1:-700}"
export BO_BUDGET_S2="${BO_BUDGET_S2:-300}"
export BO_BUDGET_S3="${BO_BUDGET_S3:-200}"
export BO_N_INIT="${BO_N_INIT:-90}"
export BO_USE_BUFFER="${BO_USE_BUFFER:-TRUE}"
export BO_CONSTRAINT_BUFFER="${BO_CONSTRAINT_BUFFER:-0.02}"
export BO_VALIDATION_TIER_SIZES="${BO_VALIDATION_TIER_SIZES:-5,5}"
export BO_VALIDATION_MIN_STOP="${BO_VALIDATION_MIN_STOP:-10}"

# Scenario manifest. Each row = one Slurm array task = one CSV to process.
# Format: csv_path | filter_ids (or empty for all) | results_subdir
MANIFEST_FILE="scripts/cluster/array_manifest_v04_production.tsv"
if [ ! -f "$MANIFEST_FILE" ]; then
  echo "[FATAL] Manifest not found at $MANIFEST_FILE" >&2
  echo "  Generate it from scenarios/ before submitting." >&2
  exit 1
fi

LINE=$(awk -v idx="${SLURM_ARRAY_TASK_ID}" 'NR>1 && (NR-1)==idx {print; exit}' "$MANIFEST_FILE")
if [[ -z "$LINE" ]]; then
  echo "[FATAL] No manifest row for array index ${SLURM_ARRAY_TASK_ID}" >&2
  exit 1
fi
CSV_PATH=$(echo "$LINE" | awk -F'\t' '{print $1}')
FILTER_IDS=$(echo "$LINE" | awk -F'\t' '{print $2}')
RESULTS_SUBDIR=$(echo "$LINE" | awk -F'\t' '{print $3}')

RESULTS_BASE="results/pipeline_v04/${RESULTS_SUBDIR}"
mkdir -p "$RESULTS_BASE"

echo "================================================================"
echo "  BATON v0.4.0 production run — task ${SLURM_ARRAY_TASK_ID}"
echo "  $(date)"
echo "  Job:        ${SLURM_JOB_ID:-<no-slurm>} (array ${SLURM_ARRAY_JOB_ID:-?}_${SLURM_ARRAY_TASK_ID:-?})"
echo "  Node:       $(hostname)"
echo "  CSV:        ${CSV_PATH}"
echo "  Filter IDs: ${FILTER_IDS:-<all>}"
echo "  Results:    ${RESULTS_BASE}"
echo "================================================================"

RUNNER_ARGS=(
  --csv "$CSV_PATH"
  --results-base "$RESULTS_BASE"
  --multi-seed-n 5
  --multi-seed-reps 10000
  --enable-cross-phil-warmstart
)
if [[ -n "$FILTER_IDS" ]]; then
  RUNNER_ARGS+=(--filter-ids "$FILTER_IDS")
fi

Rscript scripts/run_v04_production.R "${RUNNER_ARGS[@]}"
RC=$?

echo ""
echo "================================================================"
echo "  Task ${SLURM_ARRAY_TASK_ID} (${RESULTS_SUBDIR}) finished at $(date)"
echo "  Exit code: ${RC}"
echo "================================================================"

exit ${RC}
