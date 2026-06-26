#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' regenerate_stopping_structure_comparison.R
#'
#' Regenerates results/design_philosophy/stopping_structure_comparison.csv
#' from the latest pipeline best_design.csv files.
#'
#' This pairs bidirectional and futility-only calibration results for the same
#' scenario and computes deltas (bidir - fut) for EN_null, EN_alt, and Nmax.
#'
#' Output: results/design_philosophy/stopping_structure_comparison.csv
#'
#' Usage:
#'   Rscript scripts/regenerate_stopping_structure_comparison.R

cat("\n")
cat("================================================================\n")
cat("  REGENERATE STOPPING STRUCTURE COMPARISON\n")
cat("  (From latest pipeline best_design.csv files)\n")
cat("================================================================\n\n")

source("R/recal_paths.R")
results_base <- recal_get_arg("--results_base", "results/pipeline_v04_nosnap")

# Define the 8 paired scenarios (bidir ↔ fut)
pairs <- data.frame(
  scenario_bidir = c(
    "cohortB_H0_bidir", "cohortB_H1_bidir",
    "cohortB_balanced_bidir", "cohortB_minimax_bidir",
    "doublet_triplet_H0_bidir", "doublet_triplet_H1_bidir",
    "doublet_triplet_balanced_bidir", "doublet_triplet_minimax_bidir"
  ),
  scenario_fut = c(
    "cohortB_H0_fut", "cohortB_H1_fut",
    "cohortB_balanced_fut", "cohortB_minimax_fut",
    "doublet_triplet_H0_fut", "doublet_triplet_H1_fut",
    "doublet_triplet_balanced_fut", "doublet_triplet_minimax_fut"
  ),
  trial_type = c(
    "other", "other", "other", "other",
    "multi_arm", "multi_arm", "multi_arm", "multi_arm"
  ),
  cohort = c(
    "Cohort B", "Cohort B", "Cohort B", "Cohort B",
    "Doublet-Triplet", "Doublet-Triplet", "Doublet-Triplet", "Doublet-Triplet"
  ),
  philosophy = c(
    "Optimal", "Alt-Optimal", "Fleming", "Minimax",
    "Optimal", "Alt-Optimal", "Fleming", "Minimax"
  ),
  stringsAsFactors = FALSE
)

# Helper: read a best_design.csv and return a named list
read_best_design <- function(scenario_id) {
  path <- recal_design_path(scenario_id, "current", results_base)
  if (!file.exists(path)) {
    warning("Missing: ", path)
    return(NULL)
  }
  df <- read.csv(path, stringsAsFactors = FALSE)
  vals <- setNames(df$value, df$parameter)
  vals
}

# Safe numeric extraction (returns NA if missing or NULL)
safe_num <- function(vals, key) {
  v <- vals[key]
  if (is.null(v) || length(v) == 0 || is.na(v)) return(NA_real_)
  as.numeric(v)
}

# Build the comparison table
results <- list()

for (i in seq_len(nrow(pairs))) {
  p <- pairs[i, ]

  cat(sprintf("  Pair %d: %s vs %s\n", i, p$scenario_bidir, p$scenario_fut))

  bidir <- read_best_design(p$scenario_bidir)
  fut   <- read_best_design(p$scenario_fut)

  if (is.null(bidir) || is.null(fut)) {
    cat("    SKIPPED (missing data)\n")
    next
  }

  # Extract OCs
  total_n_bidir <- safe_num(bidir, "total_n")
  total_n_fut   <- safe_num(fut, "total_n")
  EN_null_bidir <- safe_num(bidir, "EN_null")
  EN_null_fut   <- safe_num(fut, "EN_null")
  EN_alt_bidir  <- safe_num(bidir, "EN_alt")
  EN_alt_fut    <- safe_num(fut, "EN_alt")
  power_bidir   <- safe_num(bidir, "power")
  power_fut     <- safe_num(fut, "power")
  type1_bidir   <- safe_num(bidir, "type1")
  type1_fut     <- safe_num(fut, "type1")

  # PET columns
  PET_eff_null_bidir <- safe_num(bidir, "PET_eff_null")
  PET_eff_alt_bidir  <- safe_num(bidir, "PET_eff_alt")
  PET_fut_null_bidir <- safe_num(bidir, "PET_fut_null")
  PET_fut_alt_bidir  <- safe_num(bidir, "PET_fut_alt")
  PET_eff_null_fut   <- safe_num(fut, "PET_eff_null")
  PET_eff_alt_fut    <- safe_num(fut, "PET_eff_alt")
  PET_fut_null_fut   <- safe_num(fut, "PET_fut_null")
  PET_fut_alt_fut    <- safe_num(fut, "PET_fut_alt")

  # Compute deltas (bidir - fut)
  delta_EN_null <- EN_null_bidir - EN_null_fut
  delta_EN_alt  <- EN_alt_bidir - EN_alt_fut
  delta_Nmax    <- total_n_bidir - total_n_fut

  # Percent change relative to futility-only
  pct_EN_null <- if (!is.na(EN_null_fut) && EN_null_fut != 0) {
    (delta_EN_null / EN_null_fut) * 100
  } else NA_real_
  pct_EN_alt <- if (!is.na(EN_alt_fut) && EN_alt_fut != 0) {
    (delta_EN_alt / EN_alt_fut) * 100
  } else NA_real_
  pct_Nmax <- if (!is.na(total_n_fut) && total_n_fut != 0) {
    (delta_Nmax / total_n_fut) * 100
  } else NA_real_

  results[[i]] <- data.frame(
    scenario_bidir = p$scenario_bidir,
    scenario_fut   = p$scenario_fut,
    trial_type     = p$trial_type,
    cohort         = p$cohort,
    philosophy     = p$philosophy,
    total_n_bidir  = total_n_bidir,
    total_n_fut    = total_n_fut,
    EN_null_bidir  = EN_null_bidir,
    EN_null_fut    = EN_null_fut,
    EN_alt_bidir   = EN_alt_bidir,
    EN_alt_fut     = EN_alt_fut,
    power_bidir    = power_bidir,
    power_fut      = power_fut,
    type1_bidir    = type1_bidir,
    type1_fut      = type1_fut,
    delta_EN_null  = delta_EN_null,
    pct_EN_null    = pct_EN_null,
    delta_EN_alt   = delta_EN_alt,
    pct_EN_alt     = pct_EN_alt,
    delta_Nmax     = delta_Nmax,
    pct_Nmax       = pct_Nmax,
    PET_eff_null_bidir = PET_eff_null_bidir,
    PET_eff_alt_bidir  = PET_eff_alt_bidir,
    PET_fut_null_bidir = PET_fut_null_bidir,
    PET_fut_alt_bidir  = PET_fut_alt_bidir,
    PET_eff_null_fut   = PET_eff_null_fut,
    PET_eff_alt_fut    = PET_eff_alt_fut,
    PET_fut_null_fut   = PET_fut_null_fut,
    PET_fut_alt_fut    = PET_fut_alt_fut,
    stringsAsFactors = FALSE
  )

  cat(sprintf("    Nmax: bidir=%d, fut=%d (Δ=%+d)\n",
              total_n_bidir, total_n_fut, delta_Nmax))
  cat(sprintf("    EN_null: bidir=%.1f, fut=%.1f (Δ=%.1f, %+.1f%%)\n",
              EN_null_bidir, EN_null_fut, delta_EN_null, pct_EN_null))
  cat(sprintf("    EN_alt:  bidir=%.1f, fut=%.1f (Δ=%.1f, %+.1f%%)\n",
              EN_alt_bidir, EN_alt_fut, delta_EN_alt, pct_EN_alt))
}

# Combine and save
comparison_df <- do.call(rbind, results)

out_path <- "results/design_philosophy/stopping_structure_comparison.csv"
dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
write.csv(comparison_df, out_path, row.names = FALSE)

cat(sprintf("\nSaved: %s (%d paired comparisons)\n", out_path, nrow(comparison_df)))

# Summary
cat("\n================================================================\n")
cat("  SUMMARY\n")
cat("================================================================\n\n")

cat(sprintf("Mean %% change E0[N] (bidir vs fut): %+.1f%%\n",
            mean(comparison_df$pct_EN_null, na.rm = TRUE)))
cat(sprintf("Mean %% change E1[N] (bidir vs fut): %+.1f%%\n",
            mean(comparison_df$pct_EN_alt, na.rm = TRUE)))
cat(sprintf("Mean %% change Nmax (bidir vs fut): %+.1f%%\n",
            mean(comparison_df$pct_Nmax, na.rm = TRUE)))

cat("\nBy trial type:\n")
for (tt in unique(comparison_df$trial_type)) {
  sub <- comparison_df[comparison_df$trial_type == tt, ]
  cat(sprintf("  %s (n=%d): E0[N] %+.1f%%, E1[N] %+.1f%%, Nmax %+.1f%%\n",
              tt, nrow(sub),
              mean(sub$pct_EN_null, na.rm = TRUE),
              mean(sub$pct_EN_alt, na.rm = TRUE),
              mean(sub$pct_Nmax, na.rm = TRUE)))
}

cat("\n================================================================\n")
cat("  DONE\n")
cat("================================================================\n")
