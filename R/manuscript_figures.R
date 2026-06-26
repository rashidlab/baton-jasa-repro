# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# manuscript_figures.R
# Figure generation functions for JASA manuscript
# "Constrained Bayesian Optimization for Calibration of Bayesian Adaptive Clinical Trials"

library(ggplot2)
library(dplyr)
library(tidyr)
library(ggrepel)  # For non-overlapping labels

# Source JASA theme
source("R/jasa_theme.R")

# =============================================================================
# Figure 1: BO Convergence with Constraints
# =============================================================================

#' Generate BO convergence figure
#'
#' Shows objective value and constraint satisfaction over iterations.
#'
#' @param bo_fit BO fit object from bo_calibrate()
#' @param output_path Output file path (PDF)
#' @return ggplot object (invisibly)
#' @export
fig_bo_convergence <- function(bo_fit, output_path = "figures/fig1_convergence.pdf") {
  if (is.null(bo_fit) || is.null(bo_fit$results)) {
    warning("No BO fit results provided")
    return(invisible(NULL))
  }

  results <- bo_fit$results
  results$iteration <- seq_len(nrow(results))

  # Mark feasible points
  results$feasible <- with(results,
    (is.na(power) | power >= 0.80) &
    (is.na(type1) | type1 <= 0.10)
  )

  # Best feasible value over iterations
  results$best_EN <- cummin(ifelse(results$feasible, results$EN, Inf))
  results$best_EN[is.infinite(results$best_EN)] <- NA

  # Panel A: Objective value
  p1 <- ggplot(results, aes(x = iteration, y = EN)) +
    geom_point(aes(color = feasible, shape = feasible), size = 2, alpha = 0.7) +
    geom_line(aes(y = best_EN), color = JASA_COLORS$primary, linewidth = 1) +
    scale_color_manual(values = c("TRUE" = JASA_COLORS$feasible,
                                   "FALSE" = JASA_COLORS$infeasible),
                       labels = c("TRUE" = "Feasible", "FALSE" = "Infeasible")) +
    scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                       labels = c("TRUE" = "Feasible", "FALSE" = "Infeasible")) +
    labs(
      title = "(a) Objective Value Over Iterations",
      x = "Iteration",
      y = expression(E[0]*"[N]"),
      color = "Constraint",
      shape = "Constraint"
    ) +
    theme_jasa() +
    theme(legend.position = "bottom")

  # Panel B: Constraint satisfaction
  if ("power" %in% names(results) && "type1" %in% names(results)) {
    constraint_df <- results %>%
      select(iteration, power, type1) %>%
      pivot_longer(cols = c(power, type1),
                   names_to = "constraint", values_to = "value") %>%
      mutate(threshold = ifelse(constraint == "power", 0.80, 0.10),
             satisfied = ifelse(constraint == "power",
                               value >= threshold, value <= threshold))

    p2 <- ggplot(constraint_df, aes(x = iteration, y = value, color = constraint)) +
      geom_point(alpha = 0.7) +
      geom_hline(data = data.frame(constraint = c("power", "type1"),
                                    threshold = c(0.80, 0.10)),
                 aes(yintercept = threshold, color = constraint),
                 linetype = "dashed", linewidth = 0.8) +
      scale_color_manual(values = c("power" = JASA_COLORS$primary,
                                     "type1" = JASA_COLORS$quaternary),
                         labels = c("power" = "Power (≥ 0.80)",
                                   "type1" = "Type I (≤ 0.10)")) +
      labs(
        title = "(b) Constraint Values Over Iterations",
        x = "Iteration",
        y = "Constraint Value",
        color = "Constraint"
      ) +
      theme_jasa() +
      theme(legend.position = "bottom")

    # Combine panels
    p <- gridExtra::grid.arrange(p1, p2, ncol = 2)
  } else {
    p <- p1
  }

  ggsave_jasa(p, output_path, type = "double")
  cat("Saved:", output_path, "\n")

  invisible(p)
}

# =============================================================================
# Figure 2: Pareto Frontier
# =============================================================================

#' Generate Pareto frontier figure
#'
#' Shows trade-off between E0[N] and N_max for feasible designs.
#'
#' @param results Data frame with columns: EN_null, n_max, philosophy (optional)
#' @param output_path Output file path (PDF)
#' @return ggplot object (invisibly)
#' @export
fig_pareto_frontier <- function(results, output_path = "figures/fig2_pareto.pdf") {

  # Handle different column naming conventions
  # Different sources use: n_max, total_n, or n_total
  if (!"n_max" %in% names(results)) {
    if ("total_n" %in% names(results)) {
      results$n_max <- results$total_n
    } else if ("n_total" %in% names(results)) {
      results$n_max <- results$n_total
    }
  }

  # Ensure we have required columns
  if (!all(c("EN_null", "n_max") %in% names(results))) {
    warning("Missing required columns EN_null or n_max")
    return(invisible(NULL))
  }

  # Compute Pareto frontier correctly:
  # A point is Pareto optimal if no other point dominates it
  # Point A dominates point B if A is better in at least one objective

  # and no worse in all others (for minimization: lower is better)
  results <- results %>%
    arrange(EN_null) %>%
    mutate(pareto = {
      p <- logical(n())
      n <- n()
      for (i in seq_len(n)) {
        is_dominated <- FALSE
        for (j in seq_len(n)) {
          if (i != j) {
            # j dominates i if j is <= in both AND < in at least one
            if (EN_null[j] <= EN_null[i] && n_max[j] <= n_max[i] &&
                (EN_null[j] < EN_null[i] || n_max[j] < n_max[i])) {
              is_dominated <- TRUE
              break
            }
          }
        }
        p[i] <- !is_dominated
      }
      p
    })

  # Create short labels for philosophy if available
  # NOTE: Simon-specific patterns MUST come before generic patterns
  # because case_when evaluates in order and "optimal" matches "simon_optimal"
  if ("philosophy" %in% names(results)) {
    results <- results %>%
      mutate(phil_short = case_when(
        # Simon-specific patterns FIRST (more specific)
        grepl("simon.*optimal", philosophy, ignore.case = TRUE) ~ "S-OPT",
        grepl("simon.*minimax", philosophy, ignore.case = TRUE) ~ "S-MIN",
        grepl("^simon", philosophy, ignore.case = TRUE) ~ "SIM",
        # Generic patterns AFTER (less specific)
        grepl("optimal", philosophy, ignore.case = TRUE) &
          !grepl("alt|alternative", philosophy, ignore.case = TRUE) ~ "OPT",
        grepl("minimax", philosophy, ignore.case = TRUE) ~ "MIN",
        grepl("admissible", philosophy, ignore.case = TRUE) ~ "ADM",
        grepl("alt|alternative", philosophy, ignore.case = TRUE) ~ "ALT",
        grepl("fleming", philosophy, ignore.case = TRUE) ~ "FLE",
        TRUE ~ toupper(substr(philosophy, 1, 3))
      ))

    # If effect_size column exists and has multiple values, add suffix to labels
    # This prevents label overlap when same philosophy appears at multiple effect sizes
    if ("effect_size" %in% names(results) &&
        length(unique(results$effect_size)) > 1) {
      results <- results %>%
        mutate(effect_suffix = case_when(
          grepl("strong", effect_size, ignore.case = TRUE) ~ "S",
          grepl("moderate", effect_size, ignore.case = TRUE) ~ "M",
          grepl("weak", effect_size, ignore.case = TRUE) ~ "W",
          TRUE ~ substr(effect_size, 1, 1)
        ),
        short_label = paste0(phil_short, "-", effect_suffix))
    } else {
      results$short_label <- results$phil_short
    }
  }

  p <- ggplot(results, aes(x = EN_null, y = n_max)) +
    # Pareto frontier line (connect Pareto optimal points)
    geom_line(data = results %>% filter(pareto) %>% arrange(EN_null),
              color = JASA_COLORS$constraint, linewidth = 1, alpha = 0.7,
              linetype = "dashed") +
    # All points
    geom_point(aes(color = pareto), size = 4, alpha = 0.8) +
    scale_color_manual(values = c("TRUE" = JASA_COLORS$optimal,
                                   "FALSE" = JASA_COLORS$gray),
                       labels = c("TRUE" = "Pareto Optimal",
                                 "FALSE" = "Dominated")) +
    labs(
      title = "Pareto Frontier: Expected vs Maximum Sample Size",
      x = expression(E[0]*"[N] - Expected Sample Size Under Null"),
      y = expression(N[max]*" - Maximum Sample Size"),
      color = ""
    ) +
    theme_jasa() +
    theme(legend.position = "bottom")

  # Add philosophy labels if available using ggrepel
  if ("short_label" %in% names(results)) {
    p <- p +
      geom_text_repel(aes(label = short_label),
                      size = 3,
                      box.padding = 0.4,
                      point.padding = 0.2,
                      segment.color = "gray60",
                      segment.size = 0.3,
                      max.overlaps = 20)
  } else if ("philosophy" %in% names(results)) {
    p <- p +
      geom_text_repel(aes(label = philosophy),
                      size = 3,
                      box.padding = 0.4,
                      point.padding = 0.2,
                      segment.color = "gray60",
                      segment.size = 0.3,
                      max.overlaps = 20)
  }

  ggsave_jasa(p, output_path, type = "double")
  cat("Saved:", output_path, "\n")

  invisible(p)
}

# =============================================================================
# Figure 3: Sobol Sensitivity Indices
# =============================================================================

#' Generate Sobol sensitivity barplot
#'
#' @param sobol_results Data frame with columns: parameter, S1, ST
#' @param output_path Output file path (PDF)
#' @return ggplot object (invisibly)
#' @export
fig_sobol_sensitivity <- function(sobol_results, output_path = "figures/fig3_sobol.pdf") {

  # Reshape for plotting
  plot_df <- sobol_results %>%
    select(parameter, S1, ST) %>%
    pivot_longer(cols = c(S1, ST),
                 names_to = "index", values_to = "value") %>%
    mutate(index = factor(index,
                          levels = c("S1", "ST"),
                          labels = c("First-order (S1)", "Total (ST)")))

  p <- ggplot(plot_df, aes(x = reorder(parameter, -value), y = value, fill = index)) +
    geom_bar(stat = "identity", position = "dodge", width = 0.7) +
    scale_fill_manual(values = c("First-order (S1)" = JASA_COLORS$primary,
                                  "Total (ST)" = JASA_COLORS$secondary)) +
    labs(
      title = "Parameter Sensitivity: Sobol Indices",
      x = "Parameter",
      y = "Sensitivity Index",
      fill = ""
    ) +
    theme_jasa() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    ) +
    coord_cartesian(ylim = c(0, 1))

  ggsave_jasa(p, output_path, type = "single")
  cat("Saved:", output_path, "\n")

  invisible(p)
}

# =============================================================================
# Figure 4: Method Comparison (Grid vs Random vs BO)
# =============================================================================

#' Generate method comparison figure
#'
#' @param benchmark_results Data frame from benchmark_methods()
#' @param output_path Output file path (PDF)
#' @return ggplot object (invisibly)
#' @export
fig_method_comparison <- function(benchmark_results, output_path = "figures/fig4_comparison.pdf") {

  # Summarize by method
  summary_df <- benchmark_results %>%
    group_by(method) %>%
    summarize(
      best_EN = min(EN[feasible], na.rm = TRUE),
      n_feasible = sum(feasible),
      n_evals = n(),
      efficiency = n_feasible / n_evals,
      .groups = "drop"
    ) %>%
    mutate(best_EN = ifelse(is.infinite(best_EN), NA, best_EN))

  # Bar chart of best E[N]
  p <- ggplot(summary_df, aes(x = reorder(method, best_EN), y = best_EN,
                              fill = method)) +
    geom_bar(stat = "identity", width = 0.6) +
    geom_text(aes(label = sprintf("%.1f", best_EN)), vjust = -0.5, size = 3.5) +
    scale_fill_manual(values = METHOD_COLORS) +
    labs(
      title = "Best Feasible Design by Calibration Method",
      x = "Method",
      y = expression("Best "*E[0]*"[N] Found"),
      fill = ""
    ) +
    theme_jasa() +
    theme(legend.position = "none") +
    coord_cartesian(ylim = c(0, max(summary_df$best_EN, na.rm = TRUE) * 1.15))

  ggsave_jasa(p, output_path, type = "single")
  cat("Saved:", output_path, "\n")

  invisible(p)
}

# =============================================================================
# Figure 5: Multi-Fidelity Allocation
# =============================================================================

#' Generate multi-fidelity allocation figure
#'
#' @param bo_fit BO fit object with fidelity tracking
#' @param output_path Output file path (PDF)
#' @return ggplot object (invisibly)
#' @export
fig_fidelity_allocation <- function(bo_fit, output_path = "figures/fig5_fidelity.pdf") {

  if (is.null(bo_fit$results$fidelity)) {
    warning("No fidelity information in BO results")
    return(invisible(NULL))
  }

  results <- bo_fit$results
  results$iteration <- seq_len(nrow(results))

  # Count by fidelity level
  fidelity_counts <- results %>%
    group_by(fidelity) %>%
    summarize(count = n(), .groups = "drop") %>%
    mutate(pct = count / sum(count) * 100,
           fidelity = factor(fidelity, levels = c("low", "med", "high")))

  p1 <- ggplot(fidelity_counts, aes(x = fidelity, y = pct, fill = fidelity)) +
    geom_bar(stat = "identity", width = 0.6) +
    geom_text(aes(label = sprintf("%.0f%%\n(n=%d)", pct, count)),
              vjust = -0.2, size = 3.5) +
    scale_fill_manual(values = FIDELITY_COLORS) +
    labs(
      title = "(a) Fidelity Allocation",
      x = "Fidelity Level",
      y = "Percentage of Evaluations",
      fill = ""
    ) +
    theme_jasa() +
    theme(legend.position = "none") +
    coord_cartesian(ylim = c(0, 100))

  # Fidelity over iterations
  p2 <- ggplot(results, aes(x = iteration, fill = fidelity)) +
    geom_histogram(binwidth = 10, position = "stack") +
    scale_fill_manual(values = FIDELITY_COLORS,
                      labels = FIDELITY_LABELS) +
    labs(
      title = "(b) Fidelity Over Iterations",
      x = "Iteration",
      y = "Count",
      fill = "Fidelity"
    ) +
    theme_jasa() +
    theme(legend.position = "bottom")

  p <- gridExtra::grid.arrange(p1, p2, ncol = 2)

  ggsave_jasa(p, output_path, type = "double")
  cat("Saved:", output_path, "\n")

  invisible(p)
}

# =============================================================================
# Figure 6: Design Philosophy Comparison
# =============================================================================

#' Generate design philosophy comparison figure
#'
#' @param philosophy_results Data frame with philosophy comparison results
#' @param output_path Output file path (PDF)
#' @return ggplot object (invisibly)
#' @export
fig_philosophy_comparison <- function(philosophy_results,
                                       output_path = "figures/fig6_philosophy.pdf") {

  # Handle different column naming conventions
  # Different sources use: n_max, total_n, or n_total
  if (!"n_max" %in% names(philosophy_results)) {
    if ("total_n" %in% names(philosophy_results)) {
      philosophy_results$n_max <- philosophy_results$total_n
    } else if ("n_total" %in% names(philosophy_results)) {
      philosophy_results$n_max <- philosophy_results$n_total
    }
  }

  # Create short labels for clarity (avoid overlap)
  # NOTE: Simon-specific patterns MUST come before generic patterns
  # because case_when evaluates in order and "optimal" matches "simon_optimal"
  philosophy_results <- philosophy_results %>%
    mutate(phil_short = case_when(
      # Simon-specific patterns FIRST (more specific)
      grepl("simon.*optimal", philosophy, ignore.case = TRUE) ~ "S-OPT",
      grepl("simon.*minimax", philosophy, ignore.case = TRUE) ~ "S-MIN",
      grepl("^simon", philosophy, ignore.case = TRUE) ~ "SIM",
      # Generic patterns AFTER (less specific)
      grepl("optimal", philosophy, ignore.case = TRUE) &
        !grepl("alt|alternative", philosophy, ignore.case = TRUE) ~ "OPT",
      grepl("minimax", philosophy, ignore.case = TRUE) ~ "MIN",
      grepl("admissible", philosophy, ignore.case = TRUE) ~ "ADM",
      grepl("alt|alternative", philosophy, ignore.case = TRUE) ~ "ALT",
      grepl("fleming", philosophy, ignore.case = TRUE) ~ "FLE",
      TRUE ~ toupper(substr(philosophy, 1, 3))
    ))

  # If effect_size column exists and has multiple values, add suffix to labels
  # This prevents label overlap when same philosophy appears at multiple effect sizes
  if ("effect_size" %in% names(philosophy_results) &&
      length(unique(philosophy_results$effect_size)) > 1) {
    philosophy_results <- philosophy_results %>%
      mutate(effect_suffix = case_when(
        grepl("strong", effect_size, ignore.case = TRUE) ~ "S",
        grepl("moderate", effect_size, ignore.case = TRUE) ~ "M",
        grepl("weak", effect_size, ignore.case = TRUE) ~ "W",
        TRUE ~ substr(effect_size, 1, 1)
      ),
      short_label = paste0(phil_short, "-", effect_suffix))
  } else {
    philosophy_results$short_label <- philosophy_results$phil_short
  }

  p <- ggplot(philosophy_results, aes(x = EN_null, y = n_max, color = philosophy)) +
    geom_point(size = 5) +
    geom_text_repel(aes(label = short_label),
                    size = 3.5,
                    fontface = "bold",
                    show.legend = FALSE,
                    box.padding = 0.5,
                    point.padding = 0.3,
                    segment.color = "gray60",
                    segment.size = 0.3,
                    max.overlaps = 20) +
    scale_color_manual(values = PHILOSOPHY_COLORS,
                       labels = PHILOSOPHY_LABELS) +
    labs(
      title = "Design Philosophy Trade-offs",
      subtitle = "Each point represents optimal design for given philosophy",
      x = expression(E[0]*"[N] - Expected Sample Size Under Null"),
      y = expression(N[max]*" - Maximum Sample Size"),
      color = "Philosophy"
    ) +
    theme_jasa() +
    theme(legend.position = "right")

  ggsave_jasa(p, output_path, type = "double")
  cat("Saved:", output_path, "\n")

  invisible(p)
}

# =============================================================================
# Master Figure Generator
# =============================================================================

#' Generate all manuscript figures
#'
#' @param results_dir Directory containing results files
#' @param figures_dir Directory for output figures
#' @export
generate_all_figures <- function(results_dir = "results",
                                  figures_dir = "figures") {

  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

  cat("=== Generating Manuscript Figures ===\n\n")

  # Figure 1: BO Convergence (requires bo_fit.rds)
  bo_fit_path <- file.path(results_dir, "case_study/case_fit.rds")
  if (file.exists(bo_fit_path)) {
    cat("Figure 1: BO Convergence...\n")
    bo_fit <- readRDS(bo_fit_path)
    fig_bo_convergence(bo_fit, file.path(figures_dir, "fig1_convergence.pdf"))
  } else {
    cat("Figure 1: Skipped (no BO fit found)\n")
  }

  # Figure 2: Pareto Frontier
  pareto_path <- file.path(results_dir, "design_philosophy/philosophy_comparison_results.csv")
  if (file.exists(pareto_path)) {
    cat("Figure 2: Pareto Frontier...\n")
    pareto_df <- read.csv(pareto_path)
    fig_pareto_frontier(pareto_df, file.path(figures_dir, "fig2_pareto.pdf"))
  } else {
    cat("Figure 2: Skipped (no pareto results found)\n")
  }

  # Figure 6: Philosophy Comparison
  if (file.exists(pareto_path)) {
    cat("Figure 6: Philosophy Comparison...\n")
    philosophy_df <- read.csv(pareto_path)
    fig_philosophy_comparison(philosophy_df,
                               file.path(figures_dir, "fig6_philosophy.pdf"))
  }

  cat("\n=== Figure Generation Complete ===\n")
}

cat("Manuscript figure functions loaded.\n")
cat("Use generate_all_figures() to create all figures.\n")
