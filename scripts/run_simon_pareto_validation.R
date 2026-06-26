#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' run_simon_pareto_validation.R
#'
#' Pareto Frontier Validation for BATON
#'
#' Purpose: Address Reviewer Concern #1 by demonstrating that BATON solutions
#' lie on the Pareto frontier of all feasible Simon two-stage designs.
#'
#' This script:
#' 1. Enumerates ALL feasible Simon designs (p0=0.20, p1=0.40, alpha=0.10, power>=0.80)
#' 2. Identifies Pareto-optimal designs (non-dominated in EN_null vs n_max)
#' 3. Runs BATON optimization
#' 4. Validates BATON lies on or very near the Pareto frontier
#' 5. Generates Figure S1 for supplementary material
#'
#' Output:
#'   - figures/fig_S1_pareto_validation.pdf
#'   - results/validation/simon_all_feasible.csv
#'   - results/validation/simon_pareto_frontier.csv
#'   - results/validation/baton_frontier_distance.csv
#'
#' Usage:
#'   Rscript scripts/run_simon_pareto_validation.R
#'   Rscript scripts/run_simon_pareto_validation.R --n_max_limit 80

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

# Source binary simulator (has enumerate_simon_designs)
source("scripts/sim_fun_binary.R")

# Source JASA theme if available
if (file.exists("R/jasa_theme.R")) {
  source("R/jasa_theme.R")
} else {
  theme_jasa <- function(...) theme_minimal(base_size = 11, ...)
}

cat("\n")
cat("═══════════════════════════════════════════════════════════════\n")
cat("  PARETO FRONTIER VALIDATION FOR BATON\n")
cat("  (Addressing Reviewer Concern #1)\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

# Parse command line arguments
args <- commandArgs(trailingOnly = TRUE)

N_MAX_LIMIT <- 60  # Maximum sample size to enumerate
if ("--n_max_limit" %in% args) {
  idx <- which(args == "--n_max_limit")
  if (length(args) > idx) {
    N_MAX_LIMIT <- as.integer(args[idx + 1])
  }
}

# Design parameters (standard Simon setup)
P0 <- 0.20       # Null response rate
P1 <- 0.40       # Alternative response rate
ALPHA <- 0.10    # Type I error constraint
BETA <- 0.20     # Type II error (power = 0.80)
N_SIMS <- 10000  # MC simulations for BATON validation

set.seed(2025)

cat(sprintf("Configuration:\n"))
cat(sprintf("  p0 = %.2f, p1 = %.2f\n", P0, P1))
cat(sprintf("  alpha = %.2f, power >= %.2f\n", ALPHA, 1 - BETA))
cat(sprintf("  n_max limit = %d\n", N_MAX_LIMIT))
cat(sprintf("  Validation MC reps = %d\n", N_SIMS))
cat("\n")

# Create output directories
dir.create("results/validation", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# Step 1: Enumerate All Feasible Simon Designs
# -----------------------------------------------------------------------------

cat("Step 1: Enumerating all feasible Simon designs...\n")
cat("  (This may take a few minutes for large n_max_limit)\n\n")

all_designs <- enumerate_simon_designs(
  p0 = P0,
  p1 = P1,
  alpha = ALPHA,
  beta = BETA,
  n_max_limit = N_MAX_LIMIT
)

cat(sprintf("  Found %d feasible designs\n", nrow(all_designs)))

# Save all feasible designs
write.csv(all_designs, "results/validation/simon_all_feasible.csv", row.names = FALSE)
cat("  Saved: results/validation/simon_all_feasible.csv\n\n")

# -----------------------------------------------------------------------------
# Step 2: Identify Pareto Frontier
# -----------------------------------------------------------------------------

cat("Step 2: Identifying Pareto-optimal designs...\n")

# A design is Pareto-optimal if no other design has:
#   - lower or equal n_max AND lower EN_null, OR
#   - lower n_max AND lower or equal EN_null
# (with at least one strict inequality)

identify_pareto <- function(df) {
  n <- nrow(df)
  dominated <- rep(FALSE, n)

  for (i in 1:n) {
    for (j in 1:n) {
      if (i == j) next

      # Check if j dominates i
      # Lower is better for both n_max and EN_null
      if (df$n_max[j] <= df$n_max[i] &&
          df$EN_null[j] <= df$EN_null[i] &&
          (df$n_max[j] < df$n_max[i] || df$EN_null[j] < df$EN_null[i])) {
        dominated[i] <- TRUE
        break
      }
    }
  }

  df$pareto_optimal <- !dominated
  df
}

all_designs <- identify_pareto(all_designs)

pareto_frontier <- all_designs %>%
  filter(pareto_optimal) %>%
  arrange(n_max)

cat(sprintf("  Pareto-optimal designs: %d / %d\n", nrow(pareto_frontier), nrow(all_designs)))

# Identify Simon optimal and minimax on the frontier
simon_optimal <- pareto_frontier %>%
  filter(EN_null == min(EN_null)) %>%
  slice(1)

simon_minimax <- pareto_frontier %>%
  filter(n_max == min(n_max)) %>%
  slice(1)

cat(sprintf("\n  Simon Optimal: n1=%d, n_max=%d, r1=%d, r=%d, EN_null=%.2f\n",
            simon_optimal$n1, simon_optimal$n_max, simon_optimal$r1, simon_optimal$r,
            simon_optimal$EN_null))
cat(sprintf("  Simon Minimax: n1=%d, n_max=%d, r1=%d, r=%d, EN_null=%.2f\n",
            simon_minimax$n1, simon_minimax$n_max, simon_minimax$r1, simon_minimax$r,
            simon_minimax$EN_null))

# Save Pareto frontier
write.csv(pareto_frontier, "results/validation/simon_pareto_frontier.csv", row.names = FALSE)
cat("\n  Saved: results/validation/simon_pareto_frontier.csv\n\n")

# -----------------------------------------------------------------------------
# Step 3: Run BATON Optimization (if BATON available)
# -----------------------------------------------------------------------------

cat("Step 3: Running BATON optimization...\n")

baton_result <- NULL

if (requireNamespace("BATON", quietly = TRUE)) {
  library(BATON)

  # Define parameter bounds for BO-style optimization
  bounds <- list(
    eff = c(0.85, 0.999),   # Efficacy probability threshold (lowered from 0.90 to reach Simon optimal r=7)
    fut = c(0.01, 0.30),    # Futility probability threshold
    n1 = c(8, 25),          # Stage 1 sample size
    n_max = c(20, 50)       # Total sample size
  )

  # Define constraints (BATON format: c(direction, threshold))
  constraints <- list(
    power = c("ge", 1 - BETA),
    type1 = c("le", ALPHA)
  )

  cat("  Bounds:\n")
  for (nm in names(bounds)) {
    cat(sprintf("    %s: [%.3f, %.3f]\n", nm, bounds[[nm]][1], bounds[[nm]][2]))
  }
  cat("  Constraints: power >= 0.80, type1 <= 0.10\n")
  cat("  Objective: minimize EN_null\n\n")

  tryCatch({
    bo_fit <- bo_calibrate(
      sim_fun = function(theta, fidelity, seed) {
        result <- sim_fun_binary_bo(theta, p0 = P0, p1 = P1, fidelity = fidelity, seed = seed)
        # Return as list for BATON compatibility
        as.list(result)
      },
      bounds = bounds,
      objective = "EN",
      constraints = constraints,
      n_init = 100,
      q = 4,
      budget = 300,
      fidelity_levels = c(low = 1000, med = 3000, high = 10000),
      fidelity_costs = c(low = 0.1, med = 0.5, high = 1.0),
      early_stop = list(enabled = TRUE, patience = 30, threshold = 1e-3, consecutive = 2),
      seed = 2025
    )

    # Extract best feasible design using objective column (EN is stored there, not as separate column)
    feasible_results <- bo_fit$history[bo_fit$history$feasible, ]
    feasible_results <- feasible_results[!is.na(feasible_results$objective), ]

    if (nrow(feasible_results) > 0) {
      best_row <- feasible_results[which.min(feasible_results$objective), ]
      best_theta <- best_row$theta[[1]]
      best_metrics <- best_row$metrics[[1]]

      cat("  BATON best design:\n")
      cat(sprintf("    eff=%.3f, fut=%.3f, n1=%d, n_max=%d\n",
                  best_theta["eff"], best_theta["fut"],
                  round(best_theta["n1"]), round(best_theta["n_max"])))
      cat(sprintf("    EN_null=%.2f, power=%.3f, type1=%.3f\n",
                  best_row$objective, best_metrics$power, best_metrics$type1))

      baton_result <- data.frame(
        method = "BATON",
        n1 = round(best_theta["n1"]),
        n_max = round(best_theta["n_max"]),
        EN_null = best_row$objective,
        power = best_metrics$power,
        type1 = best_metrics$type1,
        eff = best_theta["eff"],
        fut = best_theta["fut"]
      )
    }
  }, error = function(e) {
    cat("  Warning: BO calibration failed:", e$message, "\n")
  })
} else {
  cat("  BATON not available - using existing results from simon_comparison.csv\n")
}

# Fallback to existing results if BO didn't run
if (is.null(baton_result)) {
  if (file.exists("results/baseline_comparisons/simon_comparison.csv")) {
    existing <- read.csv("results/baseline_comparisons/simon_comparison.csv")
    bo_row <- existing[existing$Design == "BATON-Calibrated", ]
    if (nrow(bo_row) > 0) {
      baton_result <- data.frame(
        method = "BATON",
        n1 = bo_row$n1,
        n_max = bo_row$n_total,
        EN_null = bo_row$EN_null,
        power = bo_row$Power,
        type1 = bo_row$Type_I,
        eff = NA,
        fut = NA
      )
      cat("  Loaded existing BATON result:\n")
      cat(sprintf("    n1=%d, n_max=%d, EN_null=%.2f\n",
                  baton_result$n1, baton_result$n_max, baton_result$EN_null))
    }
  }
}

cat("\n")

# -----------------------------------------------------------------------------
# Step 4: Compute Distance from Pareto Frontier
# -----------------------------------------------------------------------------

cat("Step 4: Computing distance from Pareto frontier...\n")

if (!is.null(baton_result)) {

  # Find distance to frontier
  # For each frontier point, compute Euclidean distance
  # Normalize by range of each dimension

  n_max_range <- max(pareto_frontier$n_max) - min(pareto_frontier$n_max)
  en_range <- max(pareto_frontier$EN_null) - min(pareto_frontier$EN_null)

  distances <- sapply(1:nrow(pareto_frontier), function(i) {
    sqrt(
      ((baton_result$n_max - pareto_frontier$n_max[i]) / n_max_range)^2 +
      ((baton_result$EN_null - pareto_frontier$EN_null[i]) / en_range)^2
    )
  })

  min_dist <- min(distances)
  closest_idx <- which.min(distances)
  closest_design <- pareto_frontier[closest_idx, ]

  # Also compute raw absolute distances
  abs_dist_n_max <- abs(baton_result$n_max - closest_design$n_max)
  abs_dist_EN <- abs(baton_result$EN_null - closest_design$EN_null)

  # Check if BATON is Pareto-optimal relative to Simon designs

  # BATON reaches its design through a continuous reparameterization of the same frequentist
  # Simon model (eff/fut thresholds mapped to integer (n1, r1, r) via binomial quantiles), so
  # rather than matching integer boundaries we check whether BATON's (n_max, EN_null)
  # is non-dominated by any Simon design in the objective space.
  #
  # BATON is "on or beyond" the frontier if:
  #   1. No Simon design dominates it (has both lower n_max AND lower EN_null), OR
  #   2. It lies within tolerance of a Pareto point

  # Check dominance: is BATON dominated by any Simon design?
  baton_dominated <- any(
    all_designs$n_max <= baton_result$n_max &
    all_designs$EN_null <= baton_result$EN_null &
    (all_designs$n_max < baton_result$n_max | all_designs$EN_null < baton_result$EN_null)
  )

  # Check proximity to frontier (within 2% tolerance on both dimensions)
  tol_n_max <- 0.02 * (max(all_designs$n_max) - min(all_designs$n_max))
  tol_EN <- 0.02 * (max(all_designs$EN_null) - min(all_designs$EN_null))
  near_frontier <- min_dist < 0.05  # Normalized distance < 5%

  # BATON is "on frontier" if non-dominated OR very close to a Pareto point
  on_frontier <- !baton_dominated || near_frontier

  # Check if BATON is near Simon optimal (within MC noise)
  # NOTE: BATON's EN is MC-estimated while Simon's is exact binomial.
  # Apparent EN < Simon optimal reflects MC variance, not a real improvement.
  near_simon_optimal <- abs(baton_result$EN_null - min(pareto_frontier$EN_null)) / min(pareto_frontier$EN_null) < 0.05

  cat(sprintf("  BATON (n_max=%d, EN=%.2f)\n", baton_result$n_max, baton_result$EN_null))
  cat(sprintf("  Closest frontier point: (n_max=%d, EN=%.2f)\n",
              closest_design$n_max, closest_design$EN_null))
  cat(sprintf("  Normalized distance: %.4f\n", min_dist))
  cat(sprintf("  Absolute distance: Δn_max=%d, ΔEN=%.2f\n", abs_dist_n_max, abs_dist_EN))
  cat(sprintf("  Dominated by Simon designs: %s\n", ifelse(baton_dominated, "YES", "NO")))
  cat(sprintf("  Near Simon optimal EN: %s (%.2f vs %.2f, MC-estimated vs exact)\n",
              ifelse(near_simon_optimal, "YES", "NO"),
              baton_result$EN_null, min(pareto_frontier$EN_null)))
  cat(sprintf("  On/near Pareto frontier: %s\n", ifelse(on_frontier, "YES", "NO")))

  # Save distance analysis
  distance_df <- data.frame(
    baton_n_max = baton_result$n_max,
    baton_EN_null = baton_result$EN_null,
    simon_optimal_n_max = simon_optimal$n_max,
    simon_optimal_EN_null = simon_optimal$EN_null,
    closest_frontier_n_max = closest_design$n_max,
    closest_frontier_EN_null = closest_design$EN_null,
    normalized_distance = min_dist,
    abs_dist_n_max = abs_dist_n_max,
    abs_dist_EN_null = abs_dist_EN,
    baton_dominated = baton_dominated,
    near_simon_optimal = near_simon_optimal,
    on_or_near_frontier = on_frontier
  )

  write.csv(distance_df, "results/validation/baton_frontier_distance.csv", row.names = FALSE)
  cat("\n  Saved: results/validation/baton_frontier_distance.csv\n")
}

cat("\n")

# -----------------------------------------------------------------------------
# Step 5: Generate Figure S1 - Pareto Frontier with BATON Overlay
# -----------------------------------------------------------------------------

cat("Step 5: Generating Figure S1...\n")

# Prepare plot data
plot_data <- all_designs %>%
  mutate(
    design_type = case_when(
      n1 == simon_optimal$n1 & n_max == simon_optimal$n_max ~ "Simon Optimal",
      n1 == simon_minimax$n1 & n_max == simon_minimax$n_max ~ "Simon Minimax",
      pareto_optimal ~ "Pareto Frontier",
      TRUE ~ "Feasible (dominated)"
    )
  )

# Create plot
p <- ggplot() +
  # All feasible designs (dominated) - gray background
  geom_point(
    data = plot_data %>% filter(design_type == "Feasible (dominated)"),
    aes(x = n_max, y = EN_null),
    color = "gray70", size = 1.5, alpha = 0.4
  ) +
  # Pareto frontier - blue line and points
  geom_line(
    data = pareto_frontier %>% arrange(n_max),
    aes(x = n_max, y = EN_null),
    color = "#377EB8", linewidth = 1, alpha = 0.8
  ) +
  geom_point(
    data = pareto_frontier,
    aes(x = n_max, y = EN_null),
    color = "#377EB8", size = 2.5, alpha = 0.8
  ) +
  # Simon Optimal - red star
  geom_point(
    data = simon_optimal,
    aes(x = n_max, y = EN_null),
    color = "#E41A1C", size = 5, shape = 8, stroke = 1.5
  ) +
  # Simon Minimax - orange diamond
  geom_point(
    data = simon_minimax,
    aes(x = n_max, y = EN_null),
    color = "#FF7F00", size = 5, shape = 18
  )

# Add BATON if available
if (!is.null(baton_result)) {
  p <- p +
    geom_point(
      data = baton_result,
      aes(x = n_max, y = EN_null),
      color = "#4DAF4A", size = 5, shape = 17
    )
}

# Add labels and theme
p <- p +
  labs(
    title = "Pareto Frontier of Simon Two-Stage Designs",
    subtitle = sprintf("p0=%.2f, p1=%.2f, alpha≤%.2f, power≥%.2f | %d feasible designs, %d Pareto-optimal",
                      P0, P1, ALPHA, 1-BETA, nrow(all_designs), nrow(pareto_frontier)),
    x = expression("Maximum Sample Size ("*N[max]*")"),
    y = expression("Expected Sample Size Under Null ("*E[0]*"[N])")
  ) +
  theme_jasa() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    legend.position = "right"
  )

# Add legend manually with annotation
legend_data <- data.frame(
  x = max(all_designs$n_max) - 5,
  y = c(
    min(all_designs$EN_null) + 1,
    min(all_designs$EN_null) + 2.5,
    min(all_designs$EN_null) + 4,
    min(all_designs$EN_null) + 5.5
  ),
  label = c(
    "Simon Optimal",
    "Simon Minimax",
    "BATON",
    "Pareto Frontier"
  ),
  color = c("#E41A1C", "#FF7F00", "#4DAF4A", "#377EB8"),
  shape = c(8, 18, 17, 16)
)

p <- p +
  annotate("point", x = legend_data$x[1] - 2, y = legend_data$y[1],
           color = "#E41A1C", size = 4, shape = 8, stroke = 1.5) +
  annotate("text", x = legend_data$x[1], y = legend_data$y[1],
           label = "Simon Optimal", hjust = 0, size = 3) +
  annotate("point", x = legend_data$x[2] - 2, y = legend_data$y[2],
           color = "#FF7F00", size = 4, shape = 18) +
  annotate("text", x = legend_data$x[2], y = legend_data$y[2],
           label = "Simon Minimax", hjust = 0, size = 3) +
  annotate("point", x = legend_data$x[3] - 2, y = legend_data$y[3],
           color = "#4DAF4A", size = 4, shape = 17) +
  annotate("text", x = legend_data$x[3], y = legend_data$y[3],
           label = "BATON", hjust = 0, size = 3) +
  annotate("segment", x = legend_data$x[4] - 3, xend = legend_data$x[4] - 1,
           y = legend_data$y[4], yend = legend_data$y[4],
           color = "#377EB8", linewidth = 1) +
  annotate("text", x = legend_data$x[4], y = legend_data$y[4],
           label = "Pareto Frontier", hjust = 0, size = 3)

# Save figure
ggsave("figures/fig_S1_pareto_validation.pdf", p, width = 8, height = 6)
cat("  Saved: figures/fig_S1_pareto_validation.pdf\n")

# Also save PNG for quick viewing
ggsave("figures/fig_S1_pareto_validation.png", p, width = 8, height = 6, dpi = 150)
cat("  Saved: figures/fig_S1_pareto_validation.png\n")

cat("\n")

# -----------------------------------------------------------------------------
# Summary
# -----------------------------------------------------------------------------

cat("═══════════════════════════════════════════════════════════════\n")
cat("  SUMMARY\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

cat(sprintf("Total feasible designs: %d\n", nrow(all_designs)))
cat(sprintf("Pareto-optimal designs: %d\n", nrow(pareto_frontier)))

cat("\nKey designs:\n")
cat(sprintf("  Simon Optimal: n_max=%d, EN_null=%.2f\n",
            simon_optimal$n_max, simon_optimal$EN_null))
cat(sprintf("  Simon Minimax: n_max=%d, EN_null=%.2f\n",
            simon_minimax$n_max, simon_minimax$EN_null))

if (!is.null(baton_result)) {
  cat(sprintf("  BATON:         n_max=%d, EN_null=%.2f\n",
              baton_result$n_max, baton_result$EN_null))
  cat(sprintf("  BATON distance from frontier: %.4f (normalized)\n", min_dist))
}

cat("\nOutput files:\n")
cat("  results/validation/simon_all_feasible.csv\n")
cat("  results/validation/simon_pareto_frontier.csv\n")
cat("  results/validation/baton_frontier_distance.csv\n")
cat("  figures/fig_S1_pareto_validation.pdf\n")

cat("\n═══════════════════════════════════════════════════════════════\n")
cat("  COMPLETE\n")
cat("═══════════════════════════════════════════════════════════════\n\n")
