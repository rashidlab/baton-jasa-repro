#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#
# aggregate_rule_variant_comparison.R
#
# Builds the cross-variant CURR/OPT4/SYMM comparison summary used in
# Web Appendix K. Reads per-scenario best_design.csv files from each
# campaign, joins on scenario_id, computes per-scenario deltas, and
# emits two CSVs:
#   - results/rule_variant_comparison/cross_variant_per_scenario.csv
#       (one row per scenario, all variants side by side)
#   - results/rule_variant_comparison/cross_variant_by_regime.csv
#       (aggregated by effect-size regime; feeds Table K)
#
# Run: Rscript scripts/aggregate_rule_variant_comparison.R
#
# Idempotent; safe to re-run after each Phase 5 commit.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("R/recal_paths.R")
results_base <- recal_get_arg("--results_base", "results/pipeline_v04_nosnap")

# Unified no-snap tree: ALL three rule variants live under one base as prefixed
# cohort subdirs (current="", no_margin="opt4_", symmetric="symm_"). One rule,
# no per-scenario manifest lookup, no flat-vs-nested branching.
read_design <- function(subdir, scen) {
  f <- file.path(results_base, subdir, scen, paste0(scen, "_best_design.csv"))
  if (!file.exists(f)) return(NULL)
  df <- readr::read_csv(f, show_col_types = FALSE) %>%
    dplyr::distinct(parameter, .keep_all = TRUE) %>%
    dplyr::select(parameter, value) %>%
    tidyr::pivot_wider(names_from = parameter, values_from = value)
  df %>% mutate(scenario = scen, .before = 1)
}

.variant_rv <- c(C = "current", O = "no_margin", S = "symmetric")
variant_path <- function(scen, variant) recal_results_subdir(scen, .variant_rv[[variant]])

# candidate scenarios = every scenario dir under the current-variant cohort subdirs
list_scens <- function() {
  cohorts <- c("cohortB_singlearm", "cohortB_multiarm", "cohortB_hybrid")
  unlist(lapply(cohorts, function(co) {
    d <- file.path(results_base, co)
    if (!dir.exists(d)) return(character(0))
    list.dirs(d, recursive = FALSE, full.names = FALSE)
  }))
}
.cand <- unique(list_scens())
# keep those resolvable (best_design present) under all three rule variants
common <- Filter(function(s) {
  !is.null(read_design(variant_path(s, "C"), s)) &&
  !is.null(read_design(variant_path(s, "O"), s)) &&
  !is.null(read_design(variant_path(s, "S"), s))
}, .cand)
cat(sprintf("Common scenarios across all three rule variants: %d\n", length(common)))

read_camp <- function(variant, scens) {
  map_dfr(scens, function(s) read_design(variant_path(s, variant), s)) %>%
    select(scenario, total_n, EN_null, EN_alt, power, type1,
           any_of(c("weighted_EN_N", "margin", "hr_margin",
                    "margin_E", "margin_F", "eff", "fut")))
}

curr_df <- read_camp("C", common) %>% rename_with(~paste0(.x, "_C"), -scenario)
opt4_df <- read_camp("O", common) %>% rename_with(~paste0(.x, "_O"), -scenario)
symm_df <- read_camp("S", common) %>% rename_with(~paste0(.x, "_S"), -scenario)

per_scen <- curr_df %>%
  left_join(opt4_df, by = "scenario") %>%
  left_join(symm_df, by = "scenario") %>%
  mutate(
    delta_nmax_OvC = total_n_O - total_n_C,
    delta_nmax_SvC = total_n_S - total_n_C,
    delta_wEN_OvC  = weighted_EN_N_O - weighted_EN_N_C,
    delta_wEN_SvC  = weighted_EN_N_S - weighted_EN_N_C,
    regime = case_when(
      grepl("^cohortA_", scenario)         ~ "cohortA (HR=0.42)",
      grepl("^cohortB_", scenario)         ~ "cohortB (HR=0.67)",
      grepl("^TNBC_", scenario)            ~ "TNBC moderate-effect (HR=0.50)",
      grepl("^doublet_triplet_", scenario) ~ "doublet/triplet (HR=0.67)",
      grepl("^summit", scenario)           ~ "summit (HR=0.50)",
      TRUE ~ "other"
    )
  )

dir.create("results/rule_variant_comparison", showWarnings = FALSE)
write_csv(per_scen, "results/rule_variant_comparison/cross_variant_per_scenario.csv")
cat(sprintf("Saved: per-scenario (%d rows)\n", nrow(per_scen)))

by_regime <- per_scen %>%
  group_by(regime) %>%
  summarise(
    n              = n(),
    median_dN_OvC  = median(delta_nmax_OvC, na.rm = TRUE),
    iqr_dN_OvC     = sprintf("[%d, %d]",
                              round(quantile(delta_nmax_OvC, 0.25, na.rm = TRUE)),
                              round(quantile(delta_nmax_OvC, 0.75, na.rm = TRUE))),
    median_dN_SvC  = median(delta_nmax_SvC, na.rm = TRUE),
    iqr_dN_SvC     = sprintf("[%d, %d]",
                              round(quantile(delta_nmax_SvC, 0.25, na.rm = TRUE)),
                              round(quantile(delta_nmax_SvC, 0.75, na.rm = TRUE))),
    median_dwEN_OvC = round(median(delta_wEN_OvC, na.rm = TRUE), 1),
    median_dwEN_SvC = round(median(delta_wEN_SvC, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  arrange(regime)

write_csv(by_regime, "results/rule_variant_comparison/cross_variant_by_regime.csv")
cat(sprintf("Saved: by-regime (%d rows)\n", nrow(by_regime)))

# Loss-invariance summary (one-row aggregate)
li <- per_scen %>%
  summarise(
    n_total            = n(),
    pct_OvC_within_1   = round(100 * mean(abs(delta_wEN_OvC) <= 1, na.rm = TRUE)),
    pct_OvC_within_3   = round(100 * mean(abs(delta_wEN_OvC) <= 3, na.rm = TRUE)),
    max_OvC_abs        = round(max(abs(delta_wEN_OvC), na.rm = TRUE), 1),
    pct_SvC_within_1   = round(100 * mean(abs(delta_wEN_SvC) <= 1, na.rm = TRUE)),
    pct_SvC_within_3   = round(100 * mean(abs(delta_wEN_SvC) <= 3, na.rm = TRUE)),
    max_SvC_abs        = round(max(abs(delta_wEN_SvC), na.rm = TRUE), 1)
  )
write_csv(li, "results/rule_variant_comparison/cross_variant_loss_invariance.csv")
cat("Saved: loss-invariance summary\n")

cat("\n=== By-regime summary ===\n")
print(by_regime, n = Inf, width = 200)
cat("\n=== Loss-invariance summary ===\n")
print(li, width = 200)
