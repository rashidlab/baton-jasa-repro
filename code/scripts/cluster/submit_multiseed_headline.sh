#!/bin/bash
#SBATCH --job-name=recal_multiseed
#SBATCH --partition=general
#SBATCH --cpus-per-task=16
#SBATCH --mem=48G
#SBATCH --time=12:00:00
#SBATCH --output=logs/recal_multiseed_%j.out
#SBATCH --error=logs/recal_multiseed_%j.err
# =============================================================================
# Standalone 5-seed x 10k headline re-verification for the no-snap recal.
# =============================================================================
# Extracted verbatim from scripts/aggregate_recal.sh's multiseed loop so the
# critical regression data is produced INDEPENDENT of the (fragile) figure
# steps that precede it in the full aggregation. Re-simulates each calibrated
# best_design with the snap DISABLED. Survives logout.
#
#   sbatch scripts/cluster/submit_multiseed_headline.sh [RESULTS_BASE]
# =============================================================================
set -uo pipefail
cd "${SLURM_SUBMIT_DIR:-/proj/LAB/USER/adaptive-trial-bo-paper}"

if command -v module >/dev/null 2>&1; then
  module load gcc/12.2.0 2>/dev/null || true
  module load r/4.5.0   2>/dev/null || true
fi
export R_LIBS_USER="/proj/LAB/${USER:-USER}/R_libs/4.5"
export SLURM_CPUS_PER_TASK="${SLURM_CPUS_PER_TASK:-16}"

RB="${1:-results/pipeline_v04_nosnap}"
ONLY="${2:-}"   # optional cohort tag filter: singlearm | multiarm | seamless (empty = all)
MANIFEST="scripts/cluster/array_manifest_recal_nosnap.tsv"
SEEDS="2025,2026,2027,2028,2029"

# Snap-disable from the campaign config (single source of truth), =1 fallback.
if [ -f config/recal_nosnap.yml ] && command -v Rscript >/dev/null 2>&1; then
  eval "$(Rscript scripts/cluster/recal_config_env.R config/recal_nosnap.yml 2>/dev/null)"
fi
: "${BATON_DISABLE_KSNAP:=1}"; export BATON_DISABLE_KSNAP

echo "================================================================"
echo "  No-snap multiseed headline re-verify  ($(date))  host=$(hostname)"
echo "  RB=$RB  KSNAP_DISABLED=${BATON_DISABLE_KSNAP}  seeds=${SEEDS}"
echo "================================================================"

scen_for() { awk -F'\t' -v s="$1" 'NR>1 && $7==s {print $6}' "$MANIFEST" | paste -sd, -; }

RC=0
for pair in "cohortB_singlearm:singlearm" "cohortB_multiarm:multiarm" "cohortB_hybrid:seamless"; do
  sub="${pair%%:*}"; tag="${pair##*:}"
  [ -n "$ONLY" ] && [ "$ONLY" != "$tag" ] && continue   # cohort filter
  ids="$(scen_for "$sub")"
  [ -n "$ids" ] || { echo "WARN: no scenarios for $sub in manifest; skipping multiseed_$tag"; continue; }
  echo; echo "---- multiseed_$tag ($sub): $(echo "$ids" | tr ',' ' ' | wc -w) scenarios"
  Rscript scripts/multiseed_sensitivity.R \
    --scenarios "$ids" \
    --results_base "$RB/$sub" \
    --seeds "$SEEDS" \
    --out "results/diagnostics/multiseed_headline_${tag}.csv" || { RC=$?; echo "  multiseed_$tag FAILED (rc=$RC)"; }
done

echo "================================================================"
echo "  Multiseed headline done $(date) — exit ${RC}"
echo "  Next: Rscript scripts/diff_nosnap_vs_snapped.R"
echo "================================================================"
exit ${RC}
