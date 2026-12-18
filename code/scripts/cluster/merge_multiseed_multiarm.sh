#!/bin/bash
# =============================================================================
# Merge per-scenario multiarm multiseed parts (from submit_multiseed_multiarm_array.sh)
# into the cohort-level files the diff/manuscript expect:
#   results/diagnostics/multiseed_headline_multiarm.csv         (raw, per-seed)
#   results/diagnostics/multiseed_headline_multiarm_summary.csv (per-scenario summary)
# Run after the array completes. Idempotent.
# =============================================================================
set -uo pipefail
cd "${SLURM_SUBMIT_DIR:-/proj/LAB/USER/adaptive-trial-bo-paper}"
PARTS="results/diagnostics/multiseed_parts/multiarm"
OUT_RAW="results/diagnostics/multiseed_headline_multiarm.csv"
OUT_SUM="results/diagnostics/multiseed_headline_multiarm_summary.csv"
MANIFEST="scripts/cluster/array_manifest_recal_nosnap.tsv"

n_expected=$(awk -F'\t' 'NR>1 && $7=="cohortB_multiarm"{c++} END{print c}' "$MANIFEST")
n_sum=$(ls "$PARTS"/*_summary.csv 2>/dev/null | wc -l)
echo "parts present: ${n_sum}/${n_expected} summary files"
if [ "$n_sum" -lt "$n_expected" ]; then
  echo "MISSING parts (no _summary.csv):"
  awk -F'\t' 'NR>1 && $7=="cohortB_multiarm"{print $6}' "$MANIFEST" | while read -r sid; do
    [ -f "${PARTS}/${sid}_summary.csv" ] || echo "  $sid"
  done
fi

# concat helper: first file keeps header, rest skip their header line
concat() {  # $1=glob pattern  $2=outfile
  local first=1 out="$2"; : > "$out"
  for f in $1; do
    [ -f "$f" ] || continue
    if [ "$first" -eq 1 ]; then cat "$f" >> "$out"; first=0; else tail -n +2 "$f" >> "$out"; fi
  done
}
concat "${PARTS}/*_summary.csv" "$OUT_SUM"
# raw parts are the non-summary csvs
concat "$(ls ${PARTS}/*.csv | grep -v _summary.csv | tr '\n' ' ')" "$OUT_RAW"

echo "Wrote $OUT_SUM ($(($(wc -l < "$OUT_SUM")-1)) scenario rows)"
echo "Wrote $OUT_RAW ($(($(wc -l < "$OUT_RAW")-1)) raw rows)"
