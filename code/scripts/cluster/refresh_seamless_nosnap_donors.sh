#!/bin/bash
# =============================================================================
# Refresh the no-snap seamless donor/baseline tree with the CONVERGED designs.
# =============================================================================
# The seamless path never snapped (runbook sec 1), so the production
# pipeline_v04 seamless calibration is already a valid no-snap result -- and it
# is the CONVERGED one. The unified no-snap re-run (submit_recal_nosnap.sh) added
# only BO restart variance for the hybrid scenarios and left
# pipeline_v04_nosnap/cohortB_hybrid under-converged on minimax/H1/balanced. A
# cross-philosophy warm-start campaign seeded from that contaminated tree
# collapsed (the under-converged H1 became a low-loss attractor adopted by
# balanced and admissible too), so it could not reproduce the converged set.
#
# This script promotes the converged pipeline_v04 seamless designs into the
# no-snap donor/baseline tree so the seamless campaign runs on a CLEAN donor
# pool -- exactly the situation the single-arm/multi-arm campaigns had (their
# no-snap donors were the correct, snap-removed designs). After this refresh the
# seamless cross-phil warm-start + 5-seed verify + merge pipeline runs in place
# in pipeline_v04_nosnap, identical to how SA/BA were redone.
#
# Idempotent: backs up the existing (under-converged) no-snap dirs to a
# timestamped archive before overwriting.
#
# Run on the shared university cluster from the repo root, BEFORE regenerating the seamless manifest.
# =============================================================================
set -euo pipefail

SRC="results/pipeline_v04/cohortB_hybrid"
DST="results/pipeline_v04_nosnap/cohortB_hybrid"
TS="$(date +%F_%H%M%S)"
ARCHIVE="results/_archive_seamless_nosnap_underconverged_${TS}"

SCENARIOS=(
  cohortB_hybrid_H0_bidir
  cohortB_hybrid_minimax_bidir
  cohortB_hybrid_admissible
  cohortB_hybrid_H1_bidir
  cohortB_hybrid_balanced_bidir
)

[[ -d "$SRC" ]] || { echo "[FATAL] converged source tree missing: $SRC" >&2; exit 1; }
mkdir -p "$DST" "$ARCHIVE"

echo "Refreshing no-snap seamless donors from converged pipeline_v04 ($TS)"
for s in "${SCENARIOS[@]}"; do
  [[ -d "$SRC/$s" ]] || { echo "[FATAL] missing converged donor: $SRC/$s" >&2; exit 1; }
  if [[ -d "$DST/$s" ]]; then
    mv "$DST/$s" "$ARCHIVE/$s"          # archive the under-converged version
  fi
  cp -a "$SRC/$s" "$DST/$s"             # promote the converged version
  bd="$DST/$s/${s}_best_design.csv"
  en=$(awk -F, '$1=="\"EN_null\""{print $2}' "$bd" 2>/dev/null || echo "?")
  echo "  promoted $s  (EN_null=$en)  [under-converged version archived]"
done

echo
echo "Archived under-converged no-snap seamless dirs -> $ARCHIVE"
echo "Next: regenerate the manifest, then run the seamless warm-start campaign"
echo "  (donors are now the converged designs). See docs/RECAL_NOSNAP_RUNBOOK.md sec 6.3."
