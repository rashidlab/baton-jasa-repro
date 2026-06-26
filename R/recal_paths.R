# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# =============================================================================
# Unified path resolution for the no-snap recalibration tree.
# =============================================================================
# ONE place that maps (scenario_id, rule_variant, results_base) -> best_design /
# warmstart paths under the single unified tree:
#
#   <results_base>/<variant_tag><cohort_subdir>/<scenario>/<scenario>_best_design.csv
#
# variant_tag: current="" , no_margin="opt4_" , symmetric="symm_" (matches the
# results_subdir convention in array_manifest_recal_nosnap.tsv / submit_recal_nosnap.sh).
# Sourced by every downstream aggregation/figure script so path logic never diverges.

# Cohort subdir inferred from the scenario_id naming convention (see CLAUDE.md
# "Multi-Arm Naming"): `_ma_` prefix or doublet_triplet -> multi-arm; `hybrid` ->
# hybrid; otherwise single-arm.
recal_cohort_subdir <- function(scenario_id) {
  if (grepl("_ma_|doublet_triplet", scenario_id)) return("cohortB_multiarm")
  if (grepl("hybrid", scenario_id))               return("cohortB_hybrid")
  "cohortB_singlearm"
}

# variant in {current, no_margin, symmetric, dual_margin}
recal_variant_tag <- function(rule_variant = "current") {
  switch(rule_variant,
         current   = "",
         no_margin = "opt4_",
         symmetric = "symm_",
         dual_margin = NA_character_,   # dual_margin uses its own flat subdir
         stop("unknown rule_variant: ", rule_variant))
}

# Results subdir for a (scenario, variant). dual_margin -> "dual_margin".
recal_results_subdir <- function(scenario_id, rule_variant = "current") {
  if (rule_variant == "dual_margin") return("dual_margin")
  paste0(recal_variant_tag(rule_variant), recal_cohort_subdir(scenario_id))
}

recal_design_path <- function(scenario_id, rule_variant = "current",
                              results_base = "results/pipeline_v04_nosnap") {
  file.path(results_base, recal_results_subdir(scenario_id, rule_variant),
            scenario_id, paste0(scenario_id, "_best_design.csv"))
}

recal_rds_path <- function(scenario_id, rule_variant = "current",
                           results_base = "results/pipeline_v04_nosnap") {
  file.path(results_base, recal_results_subdir(scenario_id, rule_variant),
            scenario_id, paste0(scenario_id, "_warmstart_result.rds"))
}

# tiny CLI helper shared by the consumers (so each can take --results_base)
recal_get_arg <- function(flag, default, args = commandArgs(trailingOnly = TRUE)) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}
