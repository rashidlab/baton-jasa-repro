#' plot_parameter_importance.R
#' Visualization functions for parameter importance analysis

library(tidyverse)
library(ggplot2)

#' Plot ARD lengthscales as importance bar chart
#'
#' @param importance_result Result from analyze_parameter_importance()
#' @param title Plot title
#' @param threshold_lines Show threshold lines for REMOVE/FIX cutoffs
#'
#' @return ggplot object
#'
plot_lengthscales <- function(
  importance_result,
  title = "Parameter Importance (ARD Lengthscales)",
  threshold_lines = TRUE
) {

  if (is.null(importance_result) || nrow(importance_result) == 0) {
    warning("No importance data to plot")
    return(NULL)
  }

  # Reorder by importance
  importance_result$parameter <- factor(
    importance_result$parameter,
    levels = importance_result$parameter[order(importance_result$importance)]
  )

  p <- ggplot(importance_result, aes(x = parameter, y = importance, fill = category)) +
    geom_col() +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "HIGH" = "#2E7D32",
        "MODERATE" = "#1976D2",
        "LOW" = "#FFA000",
        "NEGLIGIBLE" = "#D32F2F"
      ),
      name = "Category"
    ) +
    labs(
      title = title,
      x = "Parameter",
      y = "Importance (normalized inverse lengthscale)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = "right"
    )

  if (threshold_lines) {
    p <- p +
      geom_hline(yintercept = 0.01, linetype = "dashed", color = "#D32F2F", alpha = 0.7) +
      geom_hline(yintercept = 0.05, linetype = "dashed", color = "#FFA000", alpha = 0.7) +
      annotate("text", x = 0.5, y = 0.01, label = "REMOVE", hjust = 0, vjust = -0.5, size = 3, color = "#D32F2F") +
      annotate("text", x = 0.5, y = 0.05, label = "FIX", hjust = 0, vjust = -0.5, size = 3, color = "#FFA000")
  }

  p
}

#' Plot local sensitivity analysis
#'
#' @param sensitivity_result Result from compute_local_sensitivity()
#' @param title Plot title
#'
#' @return ggplot object
#'
plot_sensitivity <- function(
  sensitivity_result,
  title = "Local Sensitivity Analysis (Gradients)"
) {

  if (is.null(sensitivity_result) || nrow(sensitivity_result) == 0) {
    warning("No sensitivity data to plot")
    return(NULL)
  }

  # Reorder by normalized sensitivity
  sensitivity_result$parameter <- factor(
    sensitivity_result$parameter,
    levels = sensitivity_result$parameter[order(sensitivity_result$normalized_sensitivity)]
  )

  p <- ggplot(sensitivity_result, aes(x = parameter, y = normalized_sensitivity, fill = category)) +
    geom_col() +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "HIGH" = "#2E7D32",
        "MODERATE" = "#1976D2",
        "LOW" = "#FFA000",
        "NEGLIGIBLE" = "#D32F2F",
        "UNKNOWN" = "#9E9E9E"
      ),
      name = "Category"
    ) +
    labs(
      title = title,
      x = "Parameter",
      y = "Normalized Sensitivity"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = "right"
    )

  p
}

#' Plot Sobol indices
#'
#' @param sobol_result Result from compute_global_sensitivity()
#' @param title Plot title
#' @param show_interaction Show interaction effects
#'
#' @return ggplot object
#'
plot_sobol_indices <- function(
  sobol_result,
  title = "Global Sensitivity (Sobol Indices)",
  show_interaction = TRUE
) {

  if (is.null(sobol_result) || nrow(sobol_result) == 0) {
    warning("No Sobol data to plot")
    return(NULL)
  }

  # Pivot longer for plotting
  plot_data <- sobol_result %>%
    select(parameter, S1, ST) %>%
    pivot_longer(cols = c(S1, ST), names_to = "index_type", values_to = "value") %>%
    mutate(
      index_type = factor(index_type, levels = c("S1", "ST"),
                         labels = c("First-order (S1)", "Total (ST)"))
    )

  # Reorder by ST
  param_order <- sobol_result$parameter[order(sobol_result$ST)]
  plot_data$parameter <- factor(plot_data$parameter, levels = param_order)

  p <- ggplot(plot_data, aes(x = parameter, y = value, fill = index_type)) +
    geom_col(position = "dodge") +
    coord_flip() +
    scale_fill_manual(
      values = c("First-order (S1)" = "#1976D2", "Total (ST)" = "#2E7D32"),
      name = "Index Type"
    ) +
    labs(
      title = title,
      subtitle = "S1 = Main effect, ST = Total effect (includes interactions)",
      x = "Parameter",
      y = "Sobol Index"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      legend.position = "bottom"
    )

  p
}

#' Compare multiple importance methods
#'
#' @param recs param_recommendations object (from generate_recommendations)
#' @param title Plot title
#'
#' @return ggplot object
#'
plot_importance_comparison <- function(
  recs,
  title = "Comparison of Importance Methods"
) {

  if (is.null(recs) || is.null(recs$analysis)) {
    warning("No recommendations data to plot")
    return(NULL)
  }

  # Get individual analyses
  ard <- recs$individual_analyses$ard
  local <- recs$individual_analyses$local
  sobol <- recs$individual_analyses$sobol

  # Build comparison data frame
  plot_data <- data.frame(
    parameter = recs$analysis$parameter,
    stringsAsFactors = FALSE
  )

  if (!is.null(ard)) {
    plot_data <- plot_data %>%
      left_join(ard %>% select(parameter, importance) %>% rename(ARD = importance),
               by = "parameter")
  }

  if (!is.null(local)) {
    plot_data <- plot_data %>%
      left_join(local %>% select(parameter, normalized_sensitivity) %>% rename(Local = normalized_sensitivity),
               by = "parameter")
  }

  if (!is.null(sobol)) {
    plot_data <- plot_data %>%
      left_join(sobol %>% select(parameter, ST) %>% rename(Sobol = ST),
               by = "parameter")
  }

  # Add consensus
  plot_data <- plot_data %>%
    left_join(recs$analysis %>% select(parameter, consensus_importance) %>% rename(Consensus = consensus_importance),
             by = "parameter")

  # Pivot for plotting
  plot_long <- plot_data %>%
    pivot_longer(cols = -parameter, names_to = "method", values_to = "importance") %>%
    filter(!is.na(importance))

  # Reorder parameters by consensus
  param_order <- recs$analysis$parameter[order(recs$analysis$consensus_importance)]
  plot_long$parameter <- factor(plot_long$parameter, levels = param_order)

  p <- ggplot(plot_long, aes(x = parameter, y = importance, fill = method)) +
    geom_col(position = "dodge") +
    coord_flip() +
    scale_fill_brewer(palette = "Set2", name = "Method") +
    labs(
      title = title,
      x = "Parameter",
      y = "Importance Score"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = "bottom"
    )

  p
}

#' Plot recommendations summary
#'
#' @param recs param_recommendations object
#' @param title Plot title
#'
#' @return ggplot object
#'
plot_recommendations <- function(
  recs,
  title = "Parameter Recommendations"
) {

  if (is.null(recs) || is.null(recs$recommendations)) {
    warning("No recommendations to plot")
    return(NULL)
  }

  # Build data frame
  plot_data <- data.frame(
    parameter = names(recs$recommendations),
    action = sapply(recs$recommendations, function(r) r$action),
    importance = sapply(recs$recommendations, function(r) {
      if ("importance" %in% names(r)) r$importance else NA
    }),
    stringsAsFactors = FALSE
  )

  # Order by importance
  plot_data <- plot_data %>%
    arrange(desc(importance)) %>%
    mutate(parameter = factor(parameter, levels = parameter))

  # Color by action
  p <- ggplot(plot_data, aes(x = parameter, y = importance, fill = action)) +
    geom_col() +
    coord_flip() +
    scale_fill_manual(
      values = c(
        "OPTIMIZE" = "#2E7D32",
        "FIX" = "#FFA000",
        "REMOVE" = "#D32F2F",
        "UNKNOWN" = "#9E9E9E"
      ),
      name = "Action"
    ) +
    geom_hline(yintercept = recs$thresholds$irrelevant, linetype = "dashed", color = "#D32F2F") +
    geom_hline(yintercept = recs$thresholds$unimportant, linetype = "dashed", color = "#FFA000") +
    labs(
      title = title,
      subtitle = sprintf("Thresholds: REMOVE < %.0f%%, FIX < %.0f%%",
                        recs$thresholds$irrelevant * 100,
                        recs$thresholds$unimportant * 100),
      x = "Parameter",
      y = "Consensus Importance"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 9),
      legend.position = "right"
    )

  p
}

#' Plot parameter traces over optimization history
#'
#' Shows how parameter values evolved during optimization
#'
#' @param fit BO fit object with history
#' @param params Character vector of parameter names to plot (default: all)
#' @param highlight_feasible Logical: highlight feasible designs
#'
#' @return ggplot object
#'
plot_parameter_traces <- function(
  fit,
  params = NULL,
  highlight_feasible = TRUE
) {

  history <- fit$history
  if (is.null(history) || nrow(history) == 0) {
    warning("No history to plot")
    return(NULL)
  }

  # Get parameter columns
  if ("theta" %in% names(history) && is.list(history$theta)) {
    # Unpack theta
    theta_df <- do.call(rbind, lapply(history$theta, as.data.frame))
    history <- cbind(history, theta_df)
  }

  # Identify parameter columns
  exclude_cols <- c("objective", "feasible", "fidelity", "power", "type1",
                   "EN", "EN_null", "EN_alt", "total_n_result",
                   "PET_fut_null", "PET_eff_null", "PET_eff_alt", "PET_fut_alt",
                   "metrics", "timestamp", "batch", "iteration", "theta",
                   "var_EN", "var_power", "var_type1")
  all_params <- setdiff(names(history), exclude_cols)

  if (is.null(params)) {
    params <- all_params
  } else {
    params <- intersect(params, all_params)
  }

  if (length(params) == 0) {
    warning("No parameter columns found to plot")
    return(NULL)
  }

  # Add iteration index
  history$iteration <- seq_len(nrow(history))

  # Pivot for plotting
  plot_data <- history %>%
    select(iteration, all_of(params), feasible) %>%
    pivot_longer(cols = all_of(params), names_to = "parameter", values_to = "value")

  p <- ggplot(plot_data, aes(x = iteration, y = value)) +
    geom_line(alpha = 0.3) +
    geom_point(aes(color = feasible), size = 1.5, alpha = 0.7) +
    facet_wrap(~ parameter, scales = "free_y", ncol = 3) +
    scale_color_manual(
      values = c("TRUE" = "#2E7D32", "FALSE" = "#D32F2F"),
      labels = c("TRUE" = "Feasible", "FALSE" = "Infeasible"),
      name = ""
    ) +
    labs(
      title = "Parameter Exploration Over Optimization",
      x = "Iteration",
      y = "Parameter Value"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = "bottom",
      strip.text = element_text(face = "bold")
    )

  p
}

#' Generate all importance plots and save to directory
#'
#' @param recs param_recommendations object
#' @param output_dir Directory to save plots
#' @param prefix Filename prefix
#' @param width Plot width in inches
#' @param height Plot height in inches
#'
#' @return List of ggplot objects (invisibly)
#'
save_importance_plots <- function(
  recs,
  output_dir = "results/parameter_importance",
  prefix = "importance",
  width = 8,
  height = 6
) {

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  plots <- list()

  # ARD lengthscales
  if (!is.null(recs$individual_analyses$ard)) {
    plots$ard <- plot_lengthscales(recs$individual_analyses$ard)
    if (!is.null(plots$ard)) {
      ggsave(file.path(output_dir, paste0(prefix, "_ard.png")),
            plots$ard, width = width, height = height)
    }
  }

  # Local sensitivity
  if (!is.null(recs$individual_analyses$local)) {
    plots$local <- plot_sensitivity(recs$individual_analyses$local)
    if (!is.null(plots$local)) {
      ggsave(file.path(output_dir, paste0(prefix, "_local.png")),
            plots$local, width = width, height = height)
    }
  }

  # Sobol indices
  if (!is.null(recs$individual_analyses$sobol)) {
    plots$sobol <- plot_sobol_indices(recs$individual_analyses$sobol)
    if (!is.null(plots$sobol)) {
      ggsave(file.path(output_dir, paste0(prefix, "_sobol.png")),
            plots$sobol, width = width, height = height)
    }
  }

  # Comparison
  plots$comparison <- plot_importance_comparison(recs)
  if (!is.null(plots$comparison)) {
    ggsave(file.path(output_dir, paste0(prefix, "_comparison.png")),
          plots$comparison, width = width, height = height)
  }

  # Recommendations
  plots$recommendations <- plot_recommendations(recs)
  if (!is.null(plots$recommendations)) {
    ggsave(file.path(output_dir, paste0(prefix, "_recommendations.png")),
          plots$recommendations, width = width, height = height)
  }

  cat("Saved", length(plots), "plots to", output_dir, "\n")

  invisible(plots)
}
