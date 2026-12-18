#!/bin/bash
R=/home/USER/R_libs_frozen/runs; MA=/home/USER/Downloads/adaptive-trial-bo-paper/results/pipeline_v04_nosnap/cohortB_multiarm
echo "START_F6 $(date +%s)"
$R/run_local.sh doublet_triplet_H0_fut,doublet_triplet_admissible_fut $MA 2025,2026,2027,2028,2029 $R/out/f6_betweenarm_LOCALFROZEN_2026-10_seeds2025-2029.csv > $R/logs/f6_ma_orig.log 2>&1; echo "f6_ma_orig $(date +%s)"
$R/run_local.sh doublet_triplet_H0_fut,doublet_triplet_admissible_fut $MA 3025,3026,3027,3028,3029 $R/out/f6_betweenarm_LOCALFROZEN_2026-10_seeds3025-3029.csv > $R/logs/f6_ma_new.log 2>&1; echo "f6_ma_new $(date +%s)"
echo DONE_F6
