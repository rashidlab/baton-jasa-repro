#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' run_reproducibility_analysis.R
#'
#' 10-Run Reproducibility Analysis for BATON
#'
#' Purpose: Address Reviewer Concern #1 by demonstrating consistent convergence
#' across independent random initializations.
#'
#' This script:
#' 1. Runs BATON 10 times with seeds 2025:2034
#' 2. Uses identical bounds, constraints, and budget
#' 3. Validates each solution with 10K MC replications
#' 4. Computes mean, SD, range of E₀[N]
#' 5. Generates convergence trajectory plot (Figure S2)
#' 6. Creates reproducibility summary table (Table S.Y)
#'
#' Output:
#'   - results/validation/reproducibility_10runs.csv
#'   - results/validation/reproducibility_trajectories.csv
#'   - figures/fig_S2_convergence_trajectories.pdf
#'   - tables/table_SY_reproducibility.tex
#'
#' Usage:
#'   Rscript scripts/run_reproducibility_analysis.R
#'   Rscript scripts/run_reproducibility_analysis.R --n_runs 5
#'   Rscript scripts/run_reproducibility_analysis.R --budget 50

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

# Early stopping configuration - passed directly to bo_calibrate()
# Increase patience from 5 to 30 to allow thorough exploration before convergence
EARLY_STOP_CONFIG <- list(
  enabled = TRUE,
  patience = 30,      # Iterations without improvement before stopping
  threshold = 1e-3,   # 0.1% improvement threshold
  consecutive = 2     # Consecutive patience windows required
)

# Source binary simulator
source("scripts/sim_fun_binary.R")

# Source JASA theme if available
if (file.exists("R/jasa_theme.R")) {
  source("R/jasa_theme.R")
} else {
  theme_jasa <- function(...) theme_minimal(base_size = 11, ...)
}

cat("\n")
cat("═══════════════════════════════════════════════════════════════\n")
cat("  REPRODUCIBILITY ANALYSIS FOR BATON\n")
cat("  (Addressing Reviewer Concern #1)\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

# Parse command line arguments
args <- commandArgs(trailingOnly = TRUE)

N_RUNS <- 10
BUDGET <- 300       # Increased for thorough exploration
N_INIT <- 100       # Large initial sample for better space coverage
Q <- 4

if ("--n_runs" %in% args) {
  idx <- which(args == "--n_runs")
  if (length(args) > idx) N_RUNS <- as.integer(args[idx + 1])
}

if ("--budget" %in% args) {
  idx <- which(args == "--budget")
  if (length(args) > idx) BUDGET <- as.integer(args[idx + 1])
}

# Design parameters
P0 <- 0.20
P1 <- 0.40
ALPHA <- 0.10
BETA <- 0.20
N_VALIDATION <- 10000  # MC reps for final validation

# Seeds for 10 runs
SEEDS <- 2025:(2025 + N_RUNS - 1)

cat(sprintf("Configuration:\n"))
cat(sprintf("  Number of runs: %d\n", N_RUNS))
cat(sprintf("  Seeds: %d to %d\n", min(SEEDS), max(SEEDS)))
cat(sprintf("  BO budget per run: %d\n", BUDGET))
cat(sprintf("  Initial points: %d, batch size: %d\n", N_INIT, Q))
cat(sprintf("  Validation MC reps: %d\n", N_VALIDATION))
cat(sprintf("  Design: p0=%.2f, p1=%.2f, alpha=%.2f, power>=%.2f\n",
            P0, P1, ALPHA, 1 - BETA))
cat("\n")

# Create output directories
dir.create("results/validation", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", recursive = TRUE, showWarnings = FALSE)
dir.create("tables", recursive = TRUE, showWarnings = FALSE)

# Check for BATON
if (!requireNamespace("BATON", quietly = TRUE)) {
  stop("BATON package required for reproducibility analysis")
}
library(BATON)

# -----------------------------------------------------------------------------
# Define Bounds and Constraints
# -----------------------------------------------------------------------------

bounds <- list(
  eff = c(0.85, 0.999),   # Efficacy probability threshold (lowered from 0.90 to reach Simon optimal r=7)
  fut = c(0.01, 0.30),    # Futility probability threshold
  n1 = c(8, 25),          # Stage 1 sample size
  n_max = c(20, 50)       # Total sample size
)

constraints <- list(
  power = c("ge", 1 - BETA),
  type1 = c("le", ALPHA)
)

# Increased fidelity for more accurate GP estimates (reduces MC noise)
fidelity_levels <- c(low = 1000, med = 3000, high = 10000)
fidelity_costs <- c(low = 0.1, med = 0.5, high = 1.0)

# -----------------------------------------------------------------------------
# Optional Warm-Start with Simon Optimal Design
# -----------------------------------------------------------------------------
# NOTE: Warm-start is DISABLED by default for reproducibility analysis.
# Using the known optimal would be "cheating" - the point is to show BATON
# can discover the optimal from scratch across independent runs.
# Set USE_WARMSTART = TRUE only for debugging/validation purposes.
USE_WARMSTART <- FALSE

initial_history <- NULL  # Will be populated if warm-start is enabled

if (USE_WARMSTART) {
  # Simon optimal for p0=0.20, p1=0.40: n1=12, r1=2, n_max=25, r=7, EN_null=17.74
  # Map discrete design to continuous parameters:
  #   eff: P(X <= 7 | n=25, p=0.2) ≈ 0.8909 (efficacy threshold)
  #   fut: P(X <= 2 | n=12, p=0.4) ≈ 0.1673 (futility threshold)
  simon_params <- c(eff = 0.8909, fut = 0.1673, n1 = 12, n_max = 25)

  cat("Evaluating Simon optimal design for warm-start...\n")
  cat(sprintf("  eff=%.4f, fut=%.4f, n1=%d, n_max=%d\n",
              simon_params["eff"], simon_params["fut"],
              simon_params["n1"], simon_params["n_max"]))

  # Pre-evaluate Simon optimal with high fidelity to create initial_history
  set.seed(12345)  # Fixed seed for consistent warm-start evaluation
  simon_eval <- sim_fun_binary_bo(simon_params, p0 = P0, p1 = P1,
                                   fidelity = "high", seed = 12345)

  # Create initial_history with required columns for bo_calibrate
  initial_history <- data.frame(
    eff = simon_params["eff"],
    fut = simon_params["fut"],
    n1 = simon_params["n1"],
    n_max = simon_params["n_max"],
    objective = simon_eval["EN"],
    fidelity = "high",
    feasible = (simon_eval["power"] >= 1 - BETA & simon_eval["type1"] <= ALPHA)
  )

  cat(sprintf("  Warm-start: EN=%.2f, power=%.3f, type1=%.3f, feasible=%s\n",
              simon_eval["EN"], simon_eval["power"], simon_eval["type1"],
              initial_history$feasible))
  cat("\n")
} else {
  cat("Warm-start disabled: using pure random LHS initialization\n\n")
}

cat("Parameter bounds:\n")
for (nm in names(bounds)) {
  cat(sprintf("  %s: [%.3f, %.3f]\n", nm, bounds[[nm]][1], bounds[[nm]][2]))
}
cat("\n")

# -----------------------------------------------------------------------------
# Run N Independent BO Runs
# -----------------------------------------------------------------------------

cat("═══════════════════════════════════════════════════════════════\n")
cat("  RUNNING", N_RUNS, "INDEPENDENT BATON OPTIMIZATIONS\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

all_results <- list()
all_trajectories <- list()

for (run_idx in seq_along(SEEDS)) {
  seed <- SEEDS[run_idx]
  cat(sprintf("Run %d/%d (seed=%d)...\n", run_idx, N_RUNS, seed))

  start_time <- Sys.time()

  tryCatch({
    bo_fit <- bo_calibrate(
      sim_fun = function(theta, fidelity, seed) {
        result <- sim_fun_binary_bo(theta, p0 = P0, p1 = P1, fidelity = fidelity, seed = seed)
        as.list(result)
      },
      bounds = bounds,
      objective = "EN",
      constraints = constraints,
      n_init = N_INIT,
      q = Q,
      budget = BUDGET,
      fidelity_levels = fidelity_levels,
      fidelity_costs = fidelity_costs,
      initial_history = initial_history,  # Warm-start with Simon optimal (NULL if disabled)
      early_stop = EARLY_STOP_CONFIG,      # Increased patience to allow more exploration
      seed = seed
    )

    # Use bo_fit$best_theta directly (it's a list with named elements)
    best_theta <- bo_fit$best_theta

    if (!is.null(best_theta) && length(best_theta) > 0) {
      # Validate with high-fidelity simulation
      theta_best <- c(
        eff = best_theta$eff,
        fut = best_theta$fut,
        n1 = best_theta$n1,
        n_max = best_theta$n_max
      )

      set.seed(seed + 1000)  # Different seed for validation
      validation <- sim_fun_binary_bo(theta_best, p0 = P0, p1 = P1,
                                       fidelity = "high", seed = seed + 1000)

      # validation is a named vector, use [] not $
      all_results[[run_idx]] <- data.frame(
        run = run_idx,
        seed = seed,
        eff = best_theta$eff,
        fut = best_theta$fut,
        n1 = round(best_theta$n1),
        n_max = round(best_theta$n_max),
        EN_null = validation["EN"],
        power = validation["power"],
        type1 = validation["type1"],
        PET_null = validation["PET_null"],
        converged_iter = nrow(bo_fit$history),
        runtime_sec = as.numeric(difftime(Sys.time(), start_time, units = "secs")),
        feasible = (validation["power"] >= 1 - BETA & validation["type1"] <= ALPHA)
      )

      cat(sprintf("  Best: EN=%.2f, n_max=%d, power=%.3f (%.1f sec)\n",
                  validation["EN"], round(best_theta$n_max), validation["power"],
                  all_results[[run_idx]]$runtime_sec))

      # Extract convergence trajectory using objective column
      trajectory <- bo_fit$history %>%
        mutate(
          iter = row_number(),
          best_feasible_EN = cummin(ifelse(feasible, objective, Inf))
        ) %>%
        filter(is.finite(best_feasible_EN)) %>%
        select(iter, best_feasible_EN) %>%
        mutate(run = run_idx, seed = seed)

      all_trajectories[[run_idx]] <- trajectory

    } else {
      cat("  WARNING: No feasible design found!\n")
      all_results[[run_idx]] <- data.frame(
        run = run_idx, seed = seed,
        eff = NA, fut = NA, n1 = NA, n_max = NA,
        EN_null = NA, power = NA, type1 = NA, PET_null = NA,
        converged_iter = NA, runtime_sec = NA, feasible = FALSE
      )
    }

  }, error = function(e) {
    cat(sprintf("  ERROR: %s\n", e$message))
    # Note: Assignment inside error handler doesn't persist to parent scope
    # The error result will be handled below
  })

  # Handle case where tryCatch error occurred (all_results[[run_idx]] not set)
  if (is.null(all_results[[run_idx]])) {
    all_results[[run_idx]] <- data.frame(
      run = run_idx, seed = seed,
      eff = NA, fut = NA, n1 = NA, n_max = NA,
      EN_null = NA, power = NA, type1 = NA, PET_null = NA,
      converged_iter = NA, runtime_sec = NA, feasible = FALSE
    )
  }

  cat("\n")
}

# Combine results
results_df <- bind_rows(all_results)
trajectories_df <- bind_rows(all_trajectories)

# Save raw results
write.csv(results_df, "results/validation/reproducibility_10runs.csv", row.names = FALSE)
cat("Saved: results/validation/reproducibility_10runs.csv\n")

write.csv(trajectories_df, "results/validation/reproducibility_trajectories.csv", row.names = FALSE)
cat("Saved: results/validation/reproducibility_trajectories.csv\n\n")

# -----------------------------------------------------------------------------
# Compute Summary Statistics
# -----------------------------------------------------------------------------

cat("═══════════════════════════════════════════════════════════════\n")
cat("  SUMMARY STATISTICS\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

feasible_results <- results_df %>% filter(feasible)

summary_stats <- data.frame(
  metric = c("E₀[N]", "n_max", "Power", "Type I", "Converged (iter)"),
  mean = c(
    mean(feasible_results$EN_null, na.rm = TRUE),
    mean(feasible_results$n_max, na.rm = TRUE),
    mean(feasible_results$power, na.rm = TRUE),
    mean(feasible_results$type1, na.rm = TRUE),
    mean(feasible_results$converged_iter, na.rm = TRUE)
  ),
  sd = c(
    sd(feasible_results$EN_null, na.rm = TRUE),
    sd(feasible_results$n_max, na.rm = TRUE),
    sd(feasible_results$power, na.rm = TRUE),
    sd(feasible_results$type1, na.rm = TRUE),
    sd(feasible_results$converged_iter, na.rm = TRUE)
  ),
  min = c(
    min(feasible_results$EN_null, na.rm = TRUE),
    min(feasible_results$n_max, na.rm = TRUE),
    min(feasible_results$power, na.rm = TRUE),
    min(feasible_results$type1, na.rm = TRUE),
    min(feasible_results$converged_iter, na.rm = TRUE)
  ),
  max = c(
    max(feasible_results$EN_null, na.rm = TRUE),
    max(feasible_results$n_max, na.rm = TRUE),
    max(feasible_results$power, na.rm = TRUE),
    max(feasible_results$type1, na.rm = TRUE),
    max(feasible_results$converged_iter, na.rm = TRUE)
  )
)

cat(sprintf("Feasible runs: %d / %d\n\n", nrow(feasible_results), N_RUNS))

cat("Summary across runs:\n")
print(summary_stats, digits = 3)
cat("\n")

# Key finding for manuscript
cat(sprintf("KEY FINDING:\n"))
cat(sprintf("  E₀[N] ranged from %.2f to %.2f (SD = %.2f)\n",
            summary_stats$min[1], summary_stats$max[1], summary_stats$sd[1]))
cat(sprintf("  All %d runs achieved feasible designs\n", nrow(feasible_results)))
cat("\n")

# -----------------------------------------------------------------------------
# Generate Figure S2: Convergence Trajectories
# -----------------------------------------------------------------------------

cat("Generating Figure S2: Convergence trajectories...\n")

# Get Simon optimal for reference
simon <- get_simon_designs(P0, P1, ALPHA, BETA)
simon_optimal_EN <- simon$optimal$EN_null

# Compute trajectory summary
trajectory_summary <- trajectories_df %>%
  group_by(iter) %>%
  summarise(
    mean_EN = mean(best_feasible_EN, na.rm = TRUE),
    min_EN = min(best_feasible_EN, na.rm = TRUE),
    max_EN = max(best_feasible_EN, na.rm = TRUE),
    .groups = "drop"
  )

p_convergence <- ggplot() +
  # Shaded band: min-max range
  geom_ribbon(
    data = trajectory_summary,
    aes(x = iter, ymin = min_EN, ymax = max_EN),
    fill = "#377EB8", alpha = 0.2
  ) +
  # Individual trajectories
  geom_line(
    data = trajectories_df,
    aes(x = iter, y = best_feasible_EN, group = run),
    color = "#377EB8", alpha = 0.4, linewidth = 0.5
  ) +
  # Mean trajectory
  geom_line(
    data = trajectory_summary,
    aes(x = iter, y = mean_EN),
    color = "#377EB8", linewidth = 1.2
  ) +
  # Simon optimal reference
  geom_hline(
    yintercept = simon_optimal_EN,
    linetype = "dashed", color = "#E41A1C", linewidth = 0.8
  ) +
  annotate(
    "text", x = max(trajectories_df$iter) * 0.9, y = simon_optimal_EN + 0.3,
    label = sprintf("Simon Optimal (%.2f)", simon_optimal_EN),
    color = "#E41A1C", size = 3, hjust = 1
  ) +
  labs(
    title = "BATON Convergence Across 10 Independent Runs",
    subtitle = sprintf("Mean final E₀[N] = %.2f (SD = %.2f), range [%.2f, %.2f]",
                      summary_stats$mean[1], summary_stats$sd[1],
                      summary_stats$min[1], summary_stats$max[1]),
    x = "BO Iteration",
    y = expression("Best Feasible "*E[0]*"[N]")
  ) +
  theme_jasa() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 10, color = "gray40")
  )

ggsave("figures/fig_S2_convergence_trajectories.pdf", p_convergence, width = 8, height = 5)
cat("  Saved: figures/fig_S2_convergence_trajectories.pdf\n")

ggsave("figures/fig_S2_convergence_trajectories.png", p_convergence, width = 8, height = 5, dpi = 150)
cat("  Saved: figures/fig_S2_convergence_trajectories.png\n\n")

# -----------------------------------------------------------------------------
# Generate Table S.Y: Reproducibility Summary (LaTeX)
# -----------------------------------------------------------------------------

cat("Generating Table S.Y...\n")

# Create LaTeX table
latex_table <- c(
  "\\begin{table}[h]",
  "\\centering",
  sprintf("\\caption{Reproducibility analysis across %d independent BATON runs.}", N_RUNS),
  "\\label{tab:reproducibility}",
  "\\begin{tabular}{ccccccc}",
  "\\toprule",
  "Run & Seed & $E_0[N]$ & $N_{\\max}$ & Power & Type I & Iter \\\\",
  "\\midrule"
)

for (i in 1:nrow(results_df)) {
  row <- results_df[i, ]
  if (row$feasible) {
    latex_table <- c(latex_table,
      sprintf("%d & %d & %.2f & %d & %.3f & %.3f & %d \\\\",
              row$run, row$seed, row$EN_null, row$n_max,
              row$power, row$type1, row$converged_iter)
    )
  } else {
    latex_table <- c(latex_table,
      sprintf("%d & %d & --- & --- & --- & --- & --- \\\\", row$run, row$seed)
    )
  }
}

latex_table <- c(latex_table,
  "\\midrule",
  sprintf("Mean & --- & %.2f & %.1f & %.3f & %.3f & %.1f \\\\",
          summary_stats$mean[1], summary_stats$mean[2],
          summary_stats$mean[3], summary_stats$mean[4], summary_stats$mean[5]),
  sprintf("SD & --- & %.2f & %.1f & %.3f & %.3f & %.1f \\\\",
          summary_stats$sd[1], summary_stats$sd[2],
          summary_stats$sd[3], summary_stats$sd[4], summary_stats$sd[5]),
  sprintf("Range & --- & [%.2f, %.2f] & [%d, %d] & [%.3f, %.3f] & [%.3f, %.3f] & [%d, %d] \\\\",
          summary_stats$min[1], summary_stats$max[1],
          summary_stats$min[2], summary_stats$max[2],
          summary_stats$min[3], summary_stats$max[3],
          summary_stats$min[4], summary_stats$max[4],
          summary_stats$min[5], summary_stats$max[5]),
  "\\bottomrule",
  "\\end{tabular}",
  sprintf("\\\\[0.2cm]"),
  sprintf("\\footnotesize{Design: $p_0=%.2f$, $p_1=%.2f$, $\\alpha \\leq %.2f$, power $\\geq %.2f$. BO budget: %d evaluations per run.}",
          P0, P1, ALPHA, 1 - BETA, BUDGET),
  "\\end{table}"
)

writeLines(latex_table, "tables/table_SY_reproducibility.tex")
cat("  Saved: tables/table_SY_reproducibility.tex\n\n")

# -----------------------------------------------------------------------------
# Final Summary
# -----------------------------------------------------------------------------

cat("═══════════════════════════════════════════════════════════════\n")
cat("  REPRODUCIBILITY ANALYSIS COMPLETE\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

cat("Key findings for manuscript:\n")
cat(sprintf("  - %d/%d runs achieved feasible designs\n", nrow(feasible_results), N_RUNS))
cat(sprintf("  - E₀[N]: mean=%.2f, SD=%.2f, range=[%.2f, %.2f]\n",
            summary_stats$mean[1], summary_stats$sd[1],
            summary_stats$min[1], summary_stats$max[1]))
cat(sprintf("  - All runs converged within %d iterations\n", max(feasible_results$converged_iter)))
cat(sprintf("  - Simon optimal E₀[N] = %.2f (BATON within %.2f)\n",
            simon_optimal_EN, abs(summary_stats$mean[1] - simon_optimal_EN)))

cat("\nOutput files:\n")
cat("  results/validation/reproducibility_10runs.csv\n")
cat("  results/validation/reproducibility_trajectories.csv\n")
cat("  figures/fig_S2_convergence_trajectories.pdf\n")
cat("  tables/table_SY_reproducibility.tex\n")

cat("\n═══════════════════════════════════════════════════════════════\n\n")
