#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' run_random_search_analysis.R
#'
#' Runs comprehensive random search analysis for manuscript claims:
#' - 2,000 random configurations
#' - Counts feasible solutions (power >= 0.80, type1 <= 0.10)
#' - Finds best feasible EN
#' - Compares to BATON result
#'
#' Output: results/validation/random_search_2000.csv
#'         results/validation/random_search_summary.csv

cat("=============================================================\n")
cat("  RANDOM SEARCH ANALYSIS (2,000 configurations)\n")
cat("  For manuscript Section 3.2 claims\n")
cat("=============================================================\n\n")

library(evolveTrial)
library(tidyverse)

# Create output directory
dir.create("results/validation", recursive = TRUE, showWarnings = FALSE)

# Configuration - matches Simon comparison
set.seed(2025)
P0 <- 0.20  # Null response rate
P1 <- 0.40  # Alternative response rate
ALPHA <- 0.10  # Type I error constraint
POWER_MIN <- 0.80  # Minimum power

N_RANDOM <- 2000  # Number of random configurations
N_SIMS <- 2000    # MC simulations per config (medium fidelity)

cat(sprintf("Design parameters: p0=%.2f, p1=%.2f, alpha=%.2f, power>=%.2f\n",
            P0, P1, ALPHA, POWER_MIN))
cat(sprintf("Random configurations: %d\n", N_RANDOM))
cat(sprintf("MC simulations per config: %d\n\n", N_SIMS))

# Parameter bounds (same as BATON uses)
BOUNDS <- list(
  eff_prob = c(0.85, 0.995),   # Efficacy probability threshold (lowered from 0.90 to reach Simon optimal)
  fut_prob = c(0.50, 0.95),    # Futility probability threshold
  n1 = c(8, 20),               # Stage 1 sample size
  n_total = c(20, 50)          # Total sample size
)

# Binary simulator function
sim_fun_binary <- function(theta, n_sims = N_SIMS, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)

  eff_prob <- as.numeric(theta["eff_prob"])
  fut_prob <- as.numeric(theta["fut_prob"])
  n1 <- round(as.numeric(theta["n1"]))
  n_total <- round(as.numeric(theta["n_total"]))

  # Ensure n1 < n_total
  if (n1 >= n_total) n1 <- n_total - 1
  if (n1 < 1) n1 <- 1

  # Run under NULL
  oc_null <- run_simulation_binary(
    num_simulations = n_sims,
    arm_names = "Arm",
    true_response_prob = c(Arm = P0),
    n1_per_arm = c(Arm = n1),
    n_total_per_arm = c(Arm = n_total),
    p0 = P0, p1 = P1,
    efficacy_threshold_binary_prob = eff_prob,
    futility_threshold_binary_prob = fut_prob,
    use_simon_rules = FALSE,
    progress = FALSE
  )

  # Run under ALTERNATIVE
  oc_alt <- run_simulation_binary(
    num_simulations = n_sims,
    arm_names = "Arm",
    true_response_prob = c(Arm = P1),
    n1_per_arm = c(Arm = n1),
    n_total_per_arm = c(Arm = n_total),
    p0 = P0, p1 = P1,
    efficacy_threshold_binary_prob = eff_prob,
    futility_threshold_binary_prob = fut_prob,
    use_simon_rules = FALSE,
    progress = FALSE
  )

  c(
    EN_null = oc_null$Exp_N,
    power = oc_alt$Type_I_Error_or_Power,
    type1 = oc_null$Type_I_Error_or_Power,
    PET_null = oc_null$PET_Futility
  )
}

# =============================================================================
# Run Random Search
# =============================================================================

cat("Running random search...\n")
start_time <- Sys.time()

results <- vector("list", N_RANDOM)

pb <- txtProgressBar(min = 0, max = N_RANDOM, style = 3)
for (i in 1:N_RANDOM) {
  # Generate random configuration
  theta <- c(
    eff_prob = runif(1, BOUNDS$eff_prob[1], BOUNDS$eff_prob[2]),
    fut_prob = runif(1, BOUNDS$fut_prob[1], BOUNDS$fut_prob[2]),
    n1 = round(runif(1, BOUNDS$n1[1], BOUNDS$n1[2])),
    n_total = round(runif(1, BOUNDS$n_total[1], BOUNDS$n_total[2]))
  )

  # Evaluate
  oc <- sim_fun_binary(theta, n_sims = N_SIMS, seed = 2025 + i)

  results[[i]] <- data.frame(
    config = i,
    eff_prob = theta["eff_prob"],
    fut_prob = theta["fut_prob"],
    n1 = theta["n1"],
    n_total = theta["n_total"],
    EN_null = oc["EN_null"],
    power = oc["power"],
    type1 = oc["type1"],
    PET_null = oc["PET_null"],
    feasible = (oc["power"] >= POWER_MIN & oc["type1"] <= ALPHA)
  )

  setTxtProgressBar(pb, i)
}
close(pb)

end_time <- Sys.time()
runtime <- as.numeric(difftime(end_time, start_time, units = "mins"))

cat(sprintf("\nCompleted in %.1f minutes\n\n", runtime))

# Combine results
results_df <- bind_rows(results)

# =============================================================================
# Analyze Results
# =============================================================================

cat("=============================================================\n")
cat("  RESULTS SUMMARY\n")
cat("=============================================================\n\n")

# Count feasible
n_feasible <- sum(results_df$feasible)
pct_feasible <- n_feasible / N_RANDOM * 100

cat(sprintf("Total configurations evaluated: %d\n", N_RANDOM))
cat(sprintf("Feasible solutions (power >= %.2f AND type1 <= %.2f): %d (%.1f%%)\n",
            POWER_MIN, ALPHA, n_feasible, pct_feasible))

# Best feasible
if (n_feasible > 0) {
  feasible_df <- results_df %>% filter(feasible == TRUE)
  best_random <- feasible_df %>% filter(EN_null == min(EN_null)) %>% slice(1)

  cat(sprintf("\nBest feasible random search solution:\n"))
  cat(sprintf("  EN_null: %.2f\n", best_random$EN_null))
  cat(sprintf("  Power: %.3f\n", best_random$power))
  cat(sprintf("  Type I: %.3f\n", best_random$type1))
  cat(sprintf("  n1: %d, n_total: %d\n", best_random$n1, best_random$n_total))
  cat(sprintf("  eff_prob: %.4f, fut_prob: %.4f\n", best_random$eff_prob, best_random$fut_prob))

  # Statistics on feasible solutions
  cat(sprintf("\nFeasible solution statistics:\n"))
  cat(sprintf("  EN_null - Mean: %.2f, SD: %.2f, Min: %.2f, Max: %.2f\n",
              mean(feasible_df$EN_null), sd(feasible_df$EN_null),
              min(feasible_df$EN_null), max(feasible_df$EN_null)))
} else {
  cat("\nNo feasible solutions found!\n")
  best_random <- results_df %>% filter(EN_null == min(EN_null)) %>% slice(1)
}

# =============================================================================
# Load BATON result for comparison
# =============================================================================

cat("\n=============================================================\n")
cat("  BATON COMPARISON\n")
cat("=============================================================\n\n")

# Load BATON frontier result
baton_file <- "results/validation/baton_frontier_distance.csv"
if (file.exists(baton_file)) {
  baton_df <- read_csv(baton_file, show_col_types = FALSE)
  baton_EN <- baton_df$baton_EN_null[1]

  cat(sprintf("BATON best EN_null: %.2f\n", baton_EN))
  cat(sprintf("Random search best EN_null: %.2f\n", best_random$EN_null))
  cat(sprintf("BATON improvement over random: %.1f%%\n",
              (best_random$EN_null - baton_EN) / best_random$EN_null * 100))
} else {
  cat("BATON frontier file not found, using reproducibility data...\n")
  repro_file <- "results/validation/reproducibility_10runs.csv"
  if (file.exists(repro_file)) {
    repro_df <- read_csv(repro_file, show_col_types = FALSE)
    baton_EN <- min(repro_df$EN_null)
    cat(sprintf("BATON best EN_null (from reproducibility): %.2f\n", baton_EN))
    cat(sprintf("Random search best EN_null: %.2f\n", best_random$EN_null))
  }
}

# =============================================================================
# Save Results
# =============================================================================

# Save full results
write_csv(results_df, "results/validation/random_search_2000.csv")

# Save summary
summary_df <- data.frame(
  n_total_configs = N_RANDOM,
  n_feasible = n_feasible,
  pct_feasible = pct_feasible,
  best_random_EN = best_random$EN_null,
  best_random_power = best_random$power,
  best_random_type1 = best_random$type1,
  best_random_n1 = best_random$n1,
  best_random_n_total = best_random$n_total,
  runtime_minutes = runtime
)
write_csv(summary_df, "results/validation/random_search_summary.csv")

cat("\nSaved: results/validation/random_search_2000.csv\n")
cat("Saved: results/validation/random_search_summary.csv\n")

cat("\n=============================================================\n")
cat("  DONE\n")
cat("=============================================================\n")
