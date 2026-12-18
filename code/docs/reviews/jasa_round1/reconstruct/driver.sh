#!/bin/bash
R=/home/USER/R_libs_frozen/runs; M=/home/USER/Downloads/adaptive-trial-bo-paper
HB=$M/results/pipeline_v04_nosnap/cohortB_hybrid; HA=$M/results/pipeline_v04/cohortB_hybrid; MA=$M/results/pipeline_v04_nosnap/cohortB_multiarm
T5=cohortB_hybrid_H0_bidir,cohortB_hybrid_minimax_bidir,cohortB_hybrid_balanced_bidir,cohortB_hybrid_H1_bidir
H7=cohortA_hybrid_H0_bidir,cohortA_hybrid_minimax_bidir,cohortA_hybrid_balanced_bidir,cohortA_hybrid_H1_bidir
O=2025,2026,2027,2028,2029; N=3025,3026,3027,3028,3029
echo "START $(date +%s)"
$R/run_local_tag.sh $T5 $HB $O $R/out/table5_seamless_TAGSCRIPT_hrmargin0.05_2026-10_seeds2025-2029.csv > $R/logs/t5_tag_orig.log 2>&1; echo "t5_tag_orig $(date +%s)"
$R/run_local.sh $T5 $HB $O $R/out/table5_seamless_CORRECTED_hrmargin_2026-10_seeds2025-2029.csv > $R/logs/t5_corr_orig.log 2>&1; echo "t5_corr_orig $(date +%s)"
$R/run_local.sh $T5 $HB $N $R/out/table5_seamless_CORRECTED_hrmargin_2026-10_seeds3025-3029.csv > $R/logs/t5_corr_new.log 2>&1; echo "t5_corr_new $(date +%s)"
$R/run_local.sh $H7 $HA $O $R/out/h7_cohortA_seamless_CORRECTED_hrmargin_2026-10_seeds2025-2029.csv > $R/logs/h7_corr_orig.log 2>&1; echo "h7_corr_orig $(date +%s)"
$R/run_local.sh $H7 $HA $N $R/out/h7_cohortA_seamless_CORRECTED_hrmargin_2026-10_seeds3025-3029.csv > $R/logs/h7_corr_new.log 2>&1; echo "h7_corr_new $(date +%s)"
$R/run_local.sh doublet_triplet_H0_fut,doublet_triplet_admissible_fut $MA $O $R/out/f6_betweenarm_LOCALFROZEN_2026-10_seeds2025-2029.csv > $R/logs/f6_ma_orig.log 2>&1; echo "f6_ma_orig $(date +%s)"
$R/run_local.sh doublet_triplet_H0_fut,doublet_triplet_admissible_fut $MA $N $R/out/f6_betweenarm_LOCALFROZEN_2026-10_seeds3025-3029.csv > $R/logs/f6_ma_new.log 2>&1; echo "f6_ma_new $(date +%s)"
echo DONE
