# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# figure_generation.R
# Functions for generating diagnostic plots from BO calibration results

library(tidyverse)
library(ggplot2)
library(patchwork)

#' Plot convergence diagnostics
#'
#' Shows best objective value over iterations, constraint satisfaction,
#' and acquisition function values
#'
#' @param bo_fit Result from bo_calibrate()
#' @param scenario_id Scenario identifier for plot title
#' @return ggplot object
plot_convergence <- function(bo_fit, scenario_id = NULL) {
  # Extract iteration history
  history <- bo_fit$history

  # Guard against empty history (e.g., early exit scenarios)
  if (is.null(history) || nrow(history) == 0) {
    stop("Cannot generate convergence plot: history is empty or NULL")
  }

  # Check required columns exist
  if (!"objective" %in% names(history)) {
    stop("Cannot generate convergence plot: 'objective' column missing from history")
  }

  # Plot 1: Best objective over time
  p1 <- history %>%
    mutate(
      best_obj = cummin(objective),
      iteration = row_number()
    ) %>%
    ggplot(aes(x = iteration, y = best_obj)) +
    geom_line(linewidth = 1, color = "steelblue") +
    geom_point(size = 2, color = "steelblue", alpha = 0.6) +
    labs(
      x = "Iteration",
      y = "Best Objective Value",
      title = "Convergence: Best Objective"
    ) +
    theme_minimal()

  # Plot 2: Constraint satisfaction over time
  p2 <- history %>%
    mutate(iteration = row_number()) %>%
    ggplot(aes(x = iteration)) +
    geom_line(aes(y = power, color = "Power"), linewidth = 1) +
    geom_line(aes(y = type1, color = "Type I Error"), linewidth = 1) +
    geom_hline(yintercept = 0.80, linetype = "dashed", alpha = 0.5, color = "darkgreen") +
    geom_hline(yintercept = 0.10, linetype = "dashed", alpha = 0.5, color = "darkred") +
    scale_color_manual(
      values = c("Power" = "darkgreen", "Type I Error" = "darkred"),
      name = "Metric"
    ) +
    labs(
      x = "Iteration",
      y = "Value",
      title = "Constraint Satisfaction"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  # Plot 3: Fidelity usage over time (if available)
  if ("fidelity" %in% names(history)) {
    p3 <- history %>%
      mutate(iteration = row_number()) %>%
      count(iteration, fidelity) %>%
      ggplot(aes(x = iteration, y = n, fill = fidelity)) +
      geom_col() +
      scale_fill_viridis_d(option = "plasma") +
      labs(
        x = "Iteration",
        y = "Count",
        title = "Fidelity Selection",
        fill = "Fidelity"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")

    combined_plot <- (p1 / p2 / p3) +
      plot_annotation(
        title = if (!is.null(scenario_id)) paste("Scenario:", scenario_id) else "Convergence Diagnostics"
      )
  } else {
    combined_plot <- (p1 / p2) +
      plot_annotation(
        title = if (!is.null(scenario_id)) paste("Scenario:", scenario_id) else "Convergence Diagnostics"
      )
  }

  return(combined_plot)
}

#' Plot parameter trace evolution
#'
#' Shows how design parameters evolve during optimization
#'
#' @param bo_fit Result from bo_calibrate()
#' @param scenario_id Scenario identifier for plot title
#' @return ggplot object
plot_parameter_traces <- function(bo_fit, scenario_id = NULL) {
  history <- bo_fit$history

  # Extract parameter columns (exclude metrics, metadata, and result columns)
  param_cols <- setdiff(
    names(history),
    c("iter", "eval_id", "theta", "unit_x", "theta_id", "fidelity", "n_rep",
      "metrics", "variance", "objective", "feasible", "prob_feas", "cv_estimate", "acq_score",
      "power", "type1", "EN", "ET", "power_avg", "type1_avg", "constraint_violation")
  )

  # Reshape to long format
  traces_long <- history %>%
    mutate(iteration = row_number()) %>%
    select(iteration, all_of(param_cols)) %>%
    pivot_longer(
      cols = -iteration,
      names_to = "parameter",
      values_to = "value"
    )

  # Create faceted trace plot
  p <- traces_long %>%
    ggplot(aes(x = iteration, y = value)) +
    geom_line(linewidth = 0.8, color = "steelblue", alpha = 0.7) +
    geom_point(size = 1.5, color = "steelblue", alpha = 0.4) +
    facet_wrap(~parameter, scales = "free_y", ncol = 2) +
    labs(
      x = "Iteration",
      y = "Parameter Value",
      title = if (!is.null(scenario_id)) {
        paste("Parameter Evolution - Scenario:", scenario_id)
      } else {
        "Parameter Evolution"
      }
    ) +
    theme_minimal() +
    theme(
      strip.background = element_rect(fill = "gray90"),
      strip.text = element_text(face = "bold")
    )

  return(p)
}

#' Plot operating characteristics at optimal design
#'
#' Shows power, type I error, EN, ET at the best design found
#'
#' @param bo_fit Result from bo_calibrate()
#' @param scenario_id Scenario identifier for plot title
#' @return ggplot object (bar chart of OCs)
plot_operating_characteristics <- function(bo_fit, scenario_id = NULL) {
  # Guard against empty history
  if (is.null(bo_fit$history) || nrow(bo_fit$history) == 0) {
    stop("Cannot generate OC plot: history is empty or NULL")
  }

  # Extract best design (only among feasible designs)
  feasible_idx <- which(bo_fit$history$feasible == TRUE)
  if (length(feasible_idx) == 0) {
    warning("No feasible designs found! Plotting best infeasible design")
    best_idx <- which.min(bo_fit$history$objective)
  } else {
    best_idx <- feasible_idx[which.min(bo_fit$history$objective[feasible_idx])]
  }
  best_row <- bo_fit$history[best_idx, ]

  # Build OC data frame
  ocs <- tibble(
    metric = c("Power", "Type I Error", "E[N]/100", "E[T]/10"),
    value = c(
      best_row$power,
      best_row$type1,
      best_row$EN / 100,  # Scale for visualization
      if ("ET" %in% names(best_row)) best_row$ET / 10 else NA
    ),
    target = c(0.80, 0.10, NA, NA),
    meets_target = c(
      best_row$power >= 0.80,
      best_row$type1 <= 0.10,
      NA,
      NA
    )
  ) %>%
    filter(!is.na(value))

  # Create bar chart
  p <- ocs %>%
    ggplot(aes(x = metric, y = value, fill = meets_target)) +
    geom_col(width = 0.6) +
    geom_hline(data = filter(ocs, !is.na(target)), aes(yintercept = target),
               linetype = "dashed", alpha = 0.7) +
    geom_text(aes(label = sprintf("%.3f", value)), vjust = -0.5, size = 4) +
    scale_fill_manual(
      values = c("TRUE" = "darkgreen", "FALSE" = "darkred"),
      na.value = "steelblue",
      guide = "none"
    ) +
    labs(
      x = NULL,
      y = "Value",
      title = if (!is.null(scenario_id)) {
        paste("Operating Characteristics - Scenario:", scenario_id)
      } else {
        "Operating Characteristics at Optimal Design"
      }
    ) +
    theme_minimal() +
    theme(
      panel.grid.major.x = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 11)
    )

  return(p)
}

#' Plot operating characteristics for multi-arm scenario (per compare_id breakdown)
#'
#' @param bo_fit Result from bo_calibrate() for multi-arm scenario
#' @param scenario_id Scenario identifier for plot title
#' @return ggplot object
plot_operating_characteristics_multiarm <- function(bo_fit, scenario_id = NULL) {
  # Extract best design (only among feasible designs)
  feasible_idx <- which(bo_fit$history$feasible == TRUE)
  if (length(feasible_idx) == 0) {
    warning("No feasible designs found! Plotting best infeasible design")
    best_idx <- which.min(bo_fit$history$objective)
  } else {
    best_idx <- feasible_idx[which.min(bo_fit$history$objective[feasible_idx])]
  }

  # Try to get per-compare_id details from metrics
  # The metrics list-column may have attributes with per_compare_id breakdown
  best_metrics <- bo_fit$history$metrics[[best_idx]]
  per_cid_ocs <- extract_per_compare_id_ocs(best_metrics)

  if (is.null(per_cid_ocs)) {
    # Fallback to simple OC plot
    warning("No per-compare_id details found, using simple OC plot")
    return(plot_operating_characteristics(bo_fit, scenario_id))
  }

  # Create grouped bar chart
  ocs_long <- per_cid_ocs %>%
    select(compare_id, power, type1, EN) %>%
    pivot_longer(
      cols = c(power, type1, EN),
      names_to = "metric",
      values_to = "value"
    )

  p <- ocs_long %>%
    ggplot(aes(x = compare_id, y = value, fill = metric)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_hline(data = tibble(metric = c("power", "type1"), threshold = c(0.80, 0.10)),
               aes(yintercept = threshold), linetype = "dashed", alpha = 0.5) +
    facet_wrap(~metric, scales = "free_y", ncol = 1) +
    labs(
      x = "Compare ID",
      y = "Value",
      title = if (!is.null(scenario_id)) {
        paste("Per-Arm Operating Characteristics - Scenario:", scenario_id)
      } else {
        "Per-Arm Operating Characteristics"
      },
      fill = "Metric"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "none",
      strip.background = element_rect(fill = "gray90"),
      strip.text = element_text(face = "bold")
    )

  return(p)
}

#' Plot sensitivity profiles (1D sensitivity for each parameter)
#'
#' @param bo_fit Result from bo_calibrate()
#' @param bounds Parameter bounds from load_bounds()
#' @param scenario_id Scenario identifier for plot title
#' @param n_points Number of points to evaluate per parameter
#' @return ggplot object
plot_sensitivity_profiles <- function(bo_fit, bounds, scenario_id = NULL, n_points = 20) {
  # Extract best design (only among feasible designs)
  feasible_idx <- which(bo_fit$history$feasible == TRUE)
  if (length(feasible_idx) == 0) {
    warning("No feasible designs found! Using best infeasible design for sensitivity")
    best_idx <- which.min(bo_fit$history$objective)
  } else {
    best_idx <- feasible_idx[which.min(bo_fit$history$objective[feasible_idx])]
  }
  # Extract theta from list column (correct way to access parameters)
  best_theta <- bo_fit$history$theta[[best_idx]]

  # For each parameter, vary it while holding others constant
  sensitivity_data <- list()

  for (param_name in names(bounds)) {
    param_range <- seq(bounds[[param_name]][1], bounds[[param_name]][2], length.out = n_points)

    param_values <- numeric(n_points)
    power_values <- numeric(n_points)
    type1_values <- numeric(n_points)
    EN_values <- numeric(n_points)

    for (i in seq_along(param_range)) {
      theta_varied <- best_theta
      theta_varied[[param_name]] <- param_range[i]

      # Find closest evaluation in history
      # (In practice, you might want to re-evaluate, but this is faster)
      dists <- sapply(1:nrow(bo_fit$history), function(j) {
        # Extract theta from list column for comparison
        theta_j <- bo_fit$history$theta[[j]]
        sum((as.numeric(theta_varied[names(bounds)]) - as.numeric(theta_j[names(bounds)]))^2)
      })
      closest_idx <- which.min(dists)

      # Extract metrics from list column
      closest_metrics <- bo_fit$history$metrics[[closest_idx]]

      param_values[i] <- param_range[i]
      power_values[i] <- closest_metrics["power"]
      type1_values[i] <- closest_metrics["type1"]
      EN_values[i] <- closest_metrics["EN"]
    }

    sensitivity_data[[param_name]] <- tibble(
      parameter = param_name,
      param_value = param_values,
      power = power_values,
      type1 = type1_values,
      EN = EN_values
    )
  }

  sensitivity_df <- bind_rows(sensitivity_data)

  # Plot power and type I vs each parameter
  p1 <- sensitivity_df %>%
    ggplot(aes(x = param_value, y = power)) +
    geom_line(linewidth = 1, color = "darkgreen") +
    geom_hline(yintercept = 0.80, linetype = "dashed", alpha = 0.5) +
    facet_wrap(~parameter, scales = "free_x", ncol = 3) +
    labs(x = "Parameter Value", y = "Power", title = "Sensitivity: Power") +
    theme_minimal()

  p2 <- sensitivity_df %>%
    ggplot(aes(x = param_value, y = type1)) +
    geom_line(linewidth = 1, color = "darkred") +
    geom_hline(yintercept = 0.10, linetype = "dashed", alpha = 0.5) +
    facet_wrap(~parameter, scales = "free_x", ncol = 3) +
    labs(x = "Parameter Value", y = "Type I Error", title = "Sensitivity: Type I") +
    theme_minimal()

  combined_plot <- (p1 / p2) +
    plot_annotation(
      title = if (!is.null(scenario_id)) {
        paste("Sensitivity Profiles - Scenario:", scenario_id)
      } else {
        "Sensitivity Profiles"
      }
    )

  return(combined_plot)
}
