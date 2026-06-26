# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' diagnostics.R
#' Post-scenario diagnostic functions for BO calibration runs
#'
#' This module provides functions to analyze Bayesian Optimization runs for:
#' - Boundary hitting behavior (parameters clustering at bounds)
#' - Convergence analysis (objective improvement over iterations)
#' - Constraint satisfaction validation
#' - GP surrogate model quality (when triggered)
#'
#' @author Adaptive Trial BO Paper
#' @date 2026-01-30

library(tidyverse)

# =============================================================================
# Section 1: Configuration & Thresholds
# =============================================================================

#' Default diagnostic thresholds
#'
#' Returns the default thresholds for triggering full diagnostic reports.
#' These can be overridden via globals.yml or environment variables.
#'
#' @return List of threshold values
#' @export
default_diagnostic_thresholds <- function() {
  list(
    boundary_rate_max = 0.30,
    validation_rate_min = 0.50,
    feasibility_rate_min = 0.30,
    convergence_improvement_min = 0.05,
    constraint_violation_any = TRUE
  )
}

#' Get diagnostic thresholds from config or defaults
#'
#' @param config Optional config list (from globals.yml)
#' @return List of threshold values
#' @export
get_diagnostic_thresholds <- function(config = NULL) {
  defaults <- default_diagnostic_thresholds()


  # Check environment variable overrides
  if (Sys.getenv("SKIP_DIAGNOSTICS", "") == "1") {
    return(list(skip = TRUE))
  }

  if (is.null(config) || is.null(config$diagnostics)) {
    return(defaults)
  }

  # Merge config with defaults
  thresholds <- defaults
  if (!is.null(config$diagnostics$thresholds)) {
    for (name in names(config$diagnostics$thresholds)) {
      if (name %in% names(thresholds)) {
        thresholds[[name]] <- config$diagnostics$thresholds[[name]]
      }
    }
  }

  thresholds
}

# =============================================================================
# Section 2: Boundary Analysis
# =============================================================================

#' Analyze boundary hits in BO history
#'
#' Examines how often parameter values landed within a margin of the bounds.
#' High boundary hit rates may indicate bounds are too tight or GP variance
#' inflation at boundaries is biasing the search.
#'
#' @param history Tibble with BO evaluation history (must have theta column)
#' @param bounds List of bounds by stage, or single-stage bounds list
#' @param margin Fraction of range considered "at boundary" (default 0.05 = 5%)
#'
#' @return Tibble with one row per parameter:
#'   - param: parameter name
#'   - lower_bound, upper_bound: the bounds
#'   - lower_hits: count of evaluations within margin of lower bound
#'   - upper_hits: count of evaluations within margin of upper bound
#'   - total_hits: lower_hits + upper_hits
#'   - hit_rate: total_hits / n_evaluations
#'   - dominant_side: "lower", "upper", "both", or "none"
#'
#' @export
analyze_boundary_hits <- function(history, bounds, margin = 0.05) {

  # Handle multi-stage bounds (use stage1 as reference)
  if ("stage1" %in% names(bounds)) {
    bounds <- bounds$stage1
  }

  n_evals <- nrow(history)

  # Get parameter names from bounds
  param_names <- names(bounds)

  # Check if theta is a list-column or if parameters are unpacked columns

  has_theta_column <- "theta" %in% names(history) && is.list(history$theta)
  has_param_columns <- all(param_names %in% names(history))

  if (!has_theta_column && !has_param_columns) {
    warning("History contains neither 'theta' list-column nor parameter columns: ",
            paste(param_names, collapse = ", "))
    return(tibble::tibble())
  }

  # Analyze each parameter
  results <- purrr::map_dfr(param_names, function(param) {

    lower <- bounds[[param]][1]
    upper <- bounds[[param]][2]
    range_width <- upper - lower
    margin_width <- range_width * margin

    # Extract parameter values - prefer unpacked columns, fall back to theta list
    values <- if (has_param_columns && param %in% names(history)) {
      as.numeric(history[[param]])
    } else if (has_theta_column) {
      purrr::map_dbl(history$theta, ~ {
        val <- .x[[param]]
        if (is.null(val)) NA_real_ else as.numeric(val)
      })
    } else {
      rep(NA_real_, n_evals)
    }

    # Count hits near bounds
    lower_hits <- sum(values <= (lower + margin_width), na.rm = TRUE)
    upper_hits <- sum(values >= (upper - margin_width), na.rm = TRUE)
    total_hits <- lower_hits + upper_hits

    # Determine dominant side
    dominant_side <- if (total_hits == 0) {
      "none"
    } else if (lower_hits > upper_hits * 1.5) {
      "lower"
    } else if (upper_hits > lower_hits * 1.5) {
      "upper"
    } else {
      "both"
    }

    tibble::tibble(
      param = param,
      lower_bound = lower,
      upper_bound = upper,
      lower_hits = lower_hits,
      upper_hits = upper_hits,
      total_hits = total_hits,
      hit_rate = total_hits / n_evals,
      dominant_side = dominant_side
    )
  })

  results
}

#' Recommend bound adjustment based on boundary and feasibility analysis
#'
#' Main entry point for bound adjustment recommendations. Uses mutually exclusive
#' logic to avoid circular reruns:
#' 1. If boundaries are being hit → recommend WIDENING (optimal may be outside bounds)
#' 2. If no boundary hitting but low feasibility → recommend NARROWING (focus search)
#' 3. Otherwise → no adjustment needed
#'
#' @param boundary_analysis Tibble from analyze_boundary_hits()
#' @param history Tibble with BO evaluation history (with parameter columns)
#' @param bounds List of original bounds
#' @param hit_rate_threshold Minimum hit rate to trigger widening (default 0.15)
#' @param feasibility_rate Feasibility rate from constraint analysis
#' @param feasibility_threshold Minimum feasibility to avoid narrowing (default 0.30)
#' @param adjustment_factor How much to adjust bounds (default 0.25 = 25%)
#'
#' @return List with:
#'   - adjustment: "widen", "narrow", or "none"
#'   - recommend_adjustment: logical, TRUE if any adjustment recommended
#'   - recommendations: tibble with per-parameter recommendations
#'   - new_bounds: list of suggested new bounds
#'   - justification: character string explaining the recommendation
#'
#' @export
recommend_bound_adjustment <- function(boundary_analysis,
                                        history = NULL,
                                        bounds = NULL,
                                        hit_rate_threshold = 0.15,
                                        feasibility_rate = NULL,
                                        feasibility_threshold = 0.30,
                                        adjustment_factor = 0.25) {

  if (is.null(boundary_analysis) || nrow(boundary_analysis) == 0) {
    return(list(
      adjustment = "none",
      recommend_adjustment = FALSE,
      recommendations = tibble::tibble(),
      new_bounds = list(),
      justification = "No boundary analysis available"
    ))
  }

  # Handle multi-stage bounds
  if (!is.null(bounds) && "stage1" %in% names(bounds)) {
    bounds <- bounds$stage1
  }

  # =========================================================================
  # PRIORITY 1: Check for boundary hitting → WIDEN
  # When parameters hit bounds, the optimal solution may be outside current bounds
  # =========================================================================
  high_hit_params <- boundary_analysis %>%
    dplyr::filter(hit_rate >= hit_rate_threshold) %>%
    dplyr::arrange(dplyr::desc(hit_rate))

  if (nrow(high_hit_params) > 0) {
    return(recommend_bound_widening_impl(
      high_hit_params = high_hit_params,
      bounds = bounds,
      adjustment_factor = adjustment_factor
    ))
  }

  # =========================================================================
  # PRIORITY 2: No boundary hitting but low feasibility → NARROW
  # If search space is too large, narrowing around promising regions improves efficiency
  # =========================================================================
  if (!is.null(feasibility_rate) &&
      !is.na(feasibility_rate) &&
      feasibility_rate < feasibility_threshold &&
      !is.null(history) &&
      "objective" %in% names(history)) {

    return(recommend_bound_narrowing_impl(
      boundary_analysis = boundary_analysis,
      history = history,
      bounds = bounds,
      adjustment_factor = adjustment_factor,
      feasibility_rate = feasibility_rate
    ))
  }

  # =========================================================================
  # No adjustment needed
  # =========================================================================
  list(
    adjustment = "none",
    recommend_adjustment = FALSE,
    recommendations = tibble::tibble(),
    new_bounds = list(),
    justification = sprintf(
      "No adjustment needed: max boundary hit rate %.1f%% (threshold %.0f%%), feasibility %.1f%% (threshold %.0f%%)",
      max(boundary_analysis$hit_rate, na.rm = TRUE) * 100,
      hit_rate_threshold * 100,
      (feasibility_rate %||% 1) * 100,
      feasibility_threshold * 100
    )
  )
}

#' Internal: Recommend bound widening when boundaries are hit
#'
#' When parameters cluster at bounds, the optimal solution may lie outside
#' the current search space. Widening expands the search in the direction
#' of boundary hitting.
#'
#' @param high_hit_params Tibble of parameters exceeding hit rate threshold
#' @param bounds List of original bounds
#' @param adjustment_factor How much to widen (default 0.25 = 25% of range)
#'
#' @return List with widening recommendations
#' @keywords internal
recommend_bound_widening_impl <- function(high_hit_params,
                                           bounds,
                                           adjustment_factor = 0.25) {

  recommendations <- high_hit_params %>%
    dplyr::mutate(
      action = "widen",
      widen_side = dplyr::case_when(
        dominant_side == "lower" ~ "lower",
        dominant_side == "upper" ~ "upper",
        dominant_side == "both" ~ "both",
        TRUE ~ "none"
      ),
      range_width = upper_bound - lower_bound,
      # WIDEN: Expand bounds OUTWARD in direction of hitting
      suggested_lower = dplyr::case_when(
        widen_side %in% c("lower", "both") ~ lower_bound - range_width * adjustment_factor,
        TRUE ~ lower_bound
      ),
      suggested_upper = dplyr::case_when(
        widen_side %in% c("upper", "both") ~ upper_bound + range_width * adjustment_factor,
        TRUE ~ upper_bound
      ),
      justification = sprintf(
        "%s: %.0f%% hit rate at %s bound → WIDEN %s (%.0f→%.0f to %.0f→%.0f)",
        param, hit_rate * 100, dominant_side, widen_side,
        lower_bound, suggested_lower, upper_bound, suggested_upper
      )
    )

  # Build new_bounds list
  new_bounds <- list()
  for (i in seq_len(nrow(recommendations))) {
    param <- recommendations$param[i]
    new_bounds[[param]] <- c(
      recommendations$suggested_lower[i],
      recommendations$suggested_upper[i]
    )
  }

  list(
    adjustment = "widen",
    recommend_adjustment = TRUE,
    recommendations = recommendations %>%
      dplyr::select(param, hit_rate, dominant_side, action, widen_side,
                    lower_bound, upper_bound, suggested_lower, suggested_upper,
                    justification),
    new_bounds = new_bounds,
    justification = paste(
      sprintf("WIDEN recommended for %d parameter(s) due to boundary hitting:", nrow(recommendations)),
      paste(recommendations$justification, collapse = "; "),
      sep = "\n"
    )
  )
}

#' Internal: Recommend bound narrowing for low feasibility
#'
#' When boundaries are not being hit but feasibility is low, the search space
#' may be too large for the GP to model well. Narrowing focuses the search
#' around the best observed solutions.
#'
#' @param boundary_analysis Full boundary analysis tibble
#' @param history BO evaluation history
#' @param bounds List of original bounds
#' @param adjustment_factor How much to narrow (default 0.25 = 25% from each edge)
#' @param feasibility_rate Current feasibility rate (for justification)
#'
#' @return List with narrowing recommendations
#' @keywords internal
recommend_bound_narrowing_impl <- function(boundary_analysis,
                                            history,
                                            bounds,
                                            adjustment_factor = 0.25,
                                            feasibility_rate = NULL) {

  # Identify where top solutions cluster
  n_top <- max(5, floor(nrow(history) * 0.20))
  top_solutions <- history %>%
    dplyr::slice_min(objective, n = n_top, with_ties = FALSE)

  # Generate narrowing recommendations for all parameters based on best solution clustering
  recommendations <- purrr::map_dfr(names(bounds), function(param) {
    if (!param %in% names(top_solutions)) {
      return(tibble::tibble())
    }

    lower <- bounds[[param]][1]
    upper <- bounds[[param]][2]
    range_width <- upper - lower

    param_values <- top_solutions[[param]]
    param_min <- min(param_values, na.rm = TRUE)
    param_max <- max(param_values, na.rm = TRUE)
    param_range <- param_max - param_min

    # Calculate how much the best solutions span the current bounds
    span_fraction <- param_range / range_width

    # Only narrow if best solutions cluster in less than 60% of the range
    if (span_fraction > 0.60) {
      return(tibble::tibble())
    }

    # Calculate narrowed bounds: focus around best solutions with margin
    margin <- param_range * 0.30  # 30% margin around best solutions
    suggested_lower <- max(lower, param_min - margin)
    suggested_upper <- min(upper, param_max + margin)

    # Ensure we don't narrow too aggressively (at least 50% of original range)
    new_range <- suggested_upper - suggested_lower
    if (new_range < range_width * 0.50) {
      center <- (param_min + param_max) / 2
      suggested_lower <- center - range_width * 0.25
      suggested_upper <- center + range_width * 0.25
      # Clamp recentered bounds back to original limits
      suggested_lower <- max(lower, suggested_lower)
      suggested_upper <- min(upper, suggested_upper)
    }

    tibble::tibble(
      param = param,
      hit_rate = boundary_analysis$hit_rate[boundary_analysis$param == param],
      dominant_side = "none",
      action = "narrow",
      narrow_side = "both",
      lower_bound = lower,
      upper_bound = upper,
      suggested_lower = suggested_lower,
      suggested_upper = suggested_upper,
      span_fraction = span_fraction,
      justification = sprintf(
        "%s: best solutions span %.0f%% of range → NARROW to focus search",
        param, span_fraction * 100
      )
    )
  })

  if (nrow(recommendations) == 0) {
    return(list(
      adjustment = "none",
      recommend_adjustment = FALSE,
      recommendations = tibble::tibble(),
      new_bounds = list(),
      justification = sprintf(
        "No narrowing beneficial: best solutions well-distributed (feasibility %.1f%%)",
        (feasibility_rate %||% NA) * 100
      )
    ))
  }

  # Build new_bounds list
  new_bounds <- list()
  for (i in seq_len(nrow(recommendations))) {
    param <- recommendations$param[i]
    new_bounds[[param]] <- c(
      recommendations$suggested_lower[i],
      recommendations$suggested_upper[i]
    )
  }

  list(
    adjustment = "narrow",
    recommend_adjustment = TRUE,
    recommendations = recommendations %>%
      dplyr::select(param, hit_rate, action, span_fraction,
                    lower_bound, upper_bound, suggested_lower, suggested_upper,
                    justification),
    new_bounds = new_bounds,
    justification = paste(
      sprintf("NARROW recommended to improve feasibility (currently %.1f%%):", (feasibility_rate %||% NA) * 100),
      "Best solutions cluster in a small region - focusing search may improve GP modeling.",
      paste(recommendations$justification, collapse = "; "),
      sep = "\n"
    )
  )
}

#' Legacy wrapper: Recommend bound narrowing (DEPRECATED)
#'
#' @description
#' This function is deprecated. Use `recommend_bound_adjustment()` instead,
#' which provides unified widening/narrowing logic based on boundary hit patterns
#' and feasibility rates.
#'
#' Note: For backwards compatibility, this wrapper calls the narrowing implementation
#' directly, bypassing the widening-first priority logic in `recommend_bound_adjustment()`.
#' This preserves the original behavior where high boundary hit rates triggered narrowing.
#'
#' @inheritParams recommend_bound_adjustment
#' @return List with narrowing recommendations (for backwards compatibility)
#' @export
recommend_bound_narrowing <- function(boundary_analysis,
                                       history = NULL,
                                       bounds = NULL,
                                       hit_rate_threshold = 0.15,
                                       narrowing_factor = 0.25) {
  .Deprecated("recommend_bound_adjustment")

  # Handle multi-stage bounds
  if (!is.null(bounds) && "stage1" %in% names(bounds)) {
    bounds <- bounds$stage1
  }

  # For backwards compatibility, call narrowing implementation directly
  # (bypasses the widening-first priority in recommend_bound_adjustment)

  # P3: Guard against NULL/empty boundary_analysis

  if (is.null(boundary_analysis) || nrow(boundary_analysis) == 0) {
    return(list(
      recommend_narrowing = FALSE,
      recommendations = tibble::tibble(),
      new_bounds = list(),
      justification = "No boundary analysis available for narrowing"
    ))
  }

  if (is.null(history) || !"objective" %in% names(history)) {
    return(list(
      recommend_narrowing = FALSE,
      recommendations = tibble::tibble(),
      new_bounds = list(),
      justification = "No history available for narrowing analysis"
    ))
  }

  if (!"hit_rate" %in% names(boundary_analysis)) {
    return(list(
      recommend_narrowing = FALSE,
      recommendations = tibble::tibble(),
      new_bounds = list(),
      justification = "Boundary analysis missing hit_rate; cannot determine narrowing"
    ))
  }

  # Legacy behavior: only narrow when boundary hits exceed the threshold
  max_hit_rate <- max(boundary_analysis$hit_rate, na.rm = TRUE)
  if (is.na(max_hit_rate) || max_hit_rate < hit_rate_threshold) {
    return(list(
      recommend_narrowing = FALSE,
      recommendations = tibble::tibble(),
      new_bounds = list(),
      justification = sprintf(
        "Boundary hit rate (%.1f%%) below threshold (%.1f%%) - no narrowing recommended",
        (max_hit_rate %||% 0) * 100, hit_rate_threshold * 100
      )
    ))
  }

  result <- recommend_bound_narrowing_impl(
    boundary_analysis = boundary_analysis,
    history = history,
    bounds = bounds,
    adjustment_factor = narrowing_factor,
    feasibility_rate = NULL
  )

  # Remap to old return format
  list(
    recommend_narrowing = result$recommend_adjustment,
    recommendations = result$recommendations,
    new_bounds = result$new_bounds,
    justification = result$justification
  )
}

# =============================================================================
# Section 3: Convergence Analysis
# =============================================================================

#' Analyze convergence of BO optimization
#'
#' Examines the objective value trajectory to determine if optimization
#' converged and when convergence occurred.
#'
#' @param history Tibble with BO evaluation history
#' @param objective_col Character: name of objective column (default "objective")
#' @param window_pct Fraction of budget for final window (default 0.20 = 20%)
#' @param improvement_threshold Minimum improvement in final window (default 0.05 = 5%)
#'
#' @return List with:
#'   - converged: logical, TRUE if improvement in final window < threshold
#'   - convergence_iter: iteration where 95% of final improvement was achieved
#'   - objective_initial: first feasible objective value
#'   - objective_final: best objective value
#'   - improvement_pct: total percentage improvement
#'   - improvement_rate: improvement in final window (for trigger check)
#'   - trajectory: tibble of cumulative best objective per iteration
#'
#' @export
analyze_convergence <- function(history,
                                 objective_col = "objective",
                                 window_pct = 0.20,
                                 improvement_threshold = 0.05) {

  if (!objective_col %in% names(history)) {
    warning("Objective column '", objective_col, "' not found in history")
    return(list(
      converged = NA,
      convergence_iter = NA_integer_,
      objective_initial = NA_real_,
      objective_final = NA_real_,
      improvement_pct = NA_real_,
      improvement_rate = NA_real_,
      trajectory = tibble::tibble()
    ))
  }

  # Get objective values, filtering to feasible if available
  if ("feasible" %in% names(history)) {
    feasible_history <- history %>% dplyr::filter(feasible == TRUE)
    if (nrow(feasible_history) == 0) {
      feasible_history <- history
    }
  } else {
    feasible_history <- history
  }

  objectives <- feasible_history[[objective_col]]
  n_evals <- length(objectives)

  if (n_evals == 0) {
    return(list(
      converged = NA,
      convergence_iter = NA_integer_,
      objective_initial = NA_real_,
      objective_final = NA_real_,
      improvement_pct = NA_real_,
      improvement_rate = NA_real_,
      trajectory = tibble::tibble()
    ))
  }

  # Compute cumulative best (assuming minimization)
  cumulative_best <- cummin(objectives)

  # Create trajectory tibble
  trajectory <- tibble::tibble(
    iter = seq_along(cumulative_best),
    objective = objectives,
    cumulative_best = cumulative_best
  )

  # Initial and final values
  objective_initial <- cumulative_best[1]
  objective_final <- cumulative_best[n_evals]

  # Total improvement
  total_improvement <- objective_initial - objective_final
  improvement_pct <- if (abs(objective_initial) > 1e-10) {
    total_improvement / abs(objective_initial)
  } else {
    0
  }

  # Improvement in final window
  window_start <- max(1, floor(n_evals * (1 - window_pct)))
  window_initial <- cumulative_best[window_start]
  window_improvement <- window_initial - objective_final
  improvement_rate <- if (abs(window_initial) > 1e-10) {
    window_improvement / abs(window_initial)
  } else {
    0
  }

  # Determine convergence
  converged <- improvement_rate < improvement_threshold

  # Find convergence iteration (when 95% of improvement achieved)
  target_value <- objective_initial - 0.95 * total_improvement
  convergence_iter <- which(cumulative_best <= target_value)[1]
  if (is.na(convergence_iter)) {
    convergence_iter <- n_evals
  }

  list(
    converged = converged,
    convergence_iter = as.integer(convergence_iter),
    objective_initial = objective_initial,
    objective_final = objective_final,
    improvement_pct = improvement_pct,
    improvement_rate = improvement_rate,
    trajectory = trajectory
  )
}

# =============================================================================
# Section 4: Constraint Analysis
# =============================================================================

#' Analyze constraint satisfaction in BO history
#'
#' Examines how often constraints were satisfied and the tightness of
#' constraint satisfaction for the best design.
#'
#' @param history Tibble with BO evaluation history
#' @param constraints List of constraint specifications (can be nested by stage or flat)
#' @param validation_result Optional validation result from warmstart
#'
#' @return List with:
#'   - n_feasible: count of feasible designs
#'   - feasible_rate: fraction of evaluations that were feasible
#'   - validation_rate: fraction of top-K that remained feasible at high fidelity
#'   - best_violates_constraint: logical, TRUE if best design violates any constraint
#'   - constraint_tightness: tibble of how close best design is to each constraint
#'
#' @export
analyze_constraints <- function(history, constraints, validation_result = NULL) {

  n_evals <- nrow(history)

  # Count feasible designs
  if ("feasible" %in% names(history)) {
    n_feasible <- sum(history$feasible, na.rm = TRUE)
  } else {
    n_feasible <- n_evals
  }

  feasible_rate <- n_feasible / n_evals

  # Validation rate
  validation_rate <- if (!is.null(validation_result) &&
                         !is.null(validation_result$validation_rate)) {
    validation_result$validation_rate
  } else {
    NA_real_
  }

  # Check if best design violates constraints
  best_violates <- FALSE
  constraint_tightness <- tibble::tibble()

  if ("feasible" %in% names(history)) {
    # Get best feasible design
    best_row <- history %>%
      dplyr::filter(feasible == TRUE) %>%
      dplyr::slice_min(order_by = objective, n = 1)

    if (nrow(best_row) == 0) {
      # No feasible design found
      best_violates <- TRUE
    } else {
      # Parse constraints - handle different formats
      parsed_constraints <- parse_constraint_format(constraints)

      if (length(parsed_constraints) > 0) {
        tightness_rows <- list()

        for (constraint in parsed_constraints) {
          metric_name <- constraint$metric
          threshold <- constraint$threshold
          direction <- constraint$direction

          if (metric_name %in% names(best_row)) {
            # Extract scalar value from tibble column
            metric_value <- as.numeric(best_row[[metric_name]])[1]

            # Calculate slack
            slack <- if (direction %in% c(">=", ">", "ge")) {
              metric_value - threshold
            } else {
              threshold - metric_value
            }

            # Check violation (ensure scalar)
            violated <- if (direction %in% c(">=", "ge")) {
              isTRUE(metric_value < threshold)
            } else if (direction == ">") {
              isTRUE(metric_value <= threshold)
            } else if (direction %in% c("<=", "le")) {
              isTRUE(metric_value > threshold)
            } else {
              isTRUE(metric_value >= threshold)
            }

            if (violated) best_violates <- TRUE

            tightness_rows[[length(tightness_rows) + 1]] <- tibble::tibble(
              constraint = metric_name,
              threshold = threshold,
              direction = direction,
              value = metric_value,
              slack = slack,
              violated = violated
            )
          }
        }

        if (length(tightness_rows) > 0) {
          constraint_tightness <- dplyr::bind_rows(tightness_rows)
        }
      }
    }
  }

  list(
    n_feasible = n_feasible,
    feasible_rate = feasible_rate,
    validation_rate = validation_rate,
    best_violates_constraint = best_violates,
    constraint_tightness = constraint_tightness
  )
}

#' Parse constraint format from various structures
#'
#' Handles different constraint formats:
#' - Nested by stage: list(stage1 = list(power = c("ge", "0.8"), type1 = c("le", "0.1")))
#' - Flat list: list(list(metric = "power", direction = ">=", threshold = 0.8))
#'
#' @param constraints Raw constraints from calibration result
#' @return List of standardized constraints with metric, direction, threshold
#' @keywords internal
parse_constraint_format <- function(constraints) {
  if (is.null(constraints) || length(constraints) == 0) {
    return(list())
  }

 # Check if nested by stage (e.g., stage1, stage2, stage3)
  if ("stage1" %in% names(constraints)) {
    # Use stage1 constraints as reference
    stage_constraints <- constraints$stage1
    return(parse_stage_constraints(stage_constraints))
  }

  # Check if it's already in list-of-lists format with metric/threshold
 if (is.list(constraints[[1]]) && "metric" %in% names(constraints[[1]])) {
    return(constraints)
  }

  # Try to parse as flat constraint format (metric = c(direction, threshold))
  parse_stage_constraints(constraints)
}

#' Parse stage-level constraints
#'
#' @param stage_constraints Constraints for a single stage
#' @return List of standardized constraints
#' @keywords internal
parse_stage_constraints <- function(stage_constraints) {
  parsed <- list()

  for (metric_name in names(stage_constraints)) {
    constraint_val <- stage_constraints[[metric_name]]

    # Skip attributes
    if (metric_name %in% c("buffer_applied", "buffer_value", "fidelity_reps")) {
      next
    }

    # Handle list format: list(direction = "ge", threshold = 0.8)
    if (is.list(constraint_val)) {
      direction <- constraint_val$direction %||% constraint_val$op %||% NULL
      threshold <- constraint_val$threshold %||% constraint_val$value %||% NULL
      if (!is.null(direction) && !is.null(threshold)) {
        parsed[[length(parsed) + 1]] <- list(
          metric = metric_name,
          direction = as.character(direction),
          threshold = as.numeric(threshold)
        )
        next
      }
    }

    # Handle vector format: c("ge", "0.8") or c("le", "0.1")
    if (is.character(constraint_val) && length(constraint_val) == 2) {
      direction <- constraint_val[1]
      threshold <- as.numeric(constraint_val[2])

      parsed[[length(parsed) + 1]] <- list(
        metric = metric_name,
        direction = direction,
        threshold = threshold
      )
    }
  }

  parsed
}

# =============================================================================
# Section 5: Trigger Logic
# =============================================================================

#' Determine if full diagnostic report should be generated
#'
#' Evaluates the minimal diagnostics against thresholds to decide
#' whether to trigger generation of a full diagnostic report.
#'
#' @param minimal_diagnostics List with boundary, convergence, and constraint results
#' @param thresholds List of threshold values from get_diagnostic_thresholds()
#'
#' @return List with:
#'   - triggered: logical, TRUE if any trigger condition met
#'   - reasons: character vector of trigger reasons
#'
#' @export
should_trigger_full_report <- function(minimal_diagnostics, thresholds) {

  # Check for skip flag
  if (isTRUE(thresholds$skip)) {
    return(list(triggered = FALSE, reasons = character()))
  }

  # Check for force flag
  if (Sys.getenv("FULL_DIAGNOSTICS", "") == "1") {
    return(list(triggered = TRUE, reasons = "FULL_DIAGNOSTICS=1"))
  }

  triggers <- list()

  # Boundary rate trigger
  if (!is.null(minimal_diagnostics$boundary) &&
      nrow(minimal_diagnostics$boundary) > 0) {
    max_rate <- max(minimal_diagnostics$boundary$hit_rate, na.rm = TRUE)
    if (max_rate > thresholds$boundary_rate_max) {
      triggers$boundary <- TRUE
    }
  }

  # Validation rate trigger
  if (!is.null(minimal_diagnostics$constraints$validation_rate) &&
      !is.na(minimal_diagnostics$constraints$validation_rate)) {
    if (minimal_diagnostics$constraints$validation_rate < thresholds$validation_rate_min) {
      triggers$validation <- TRUE
    }
  }


  # Convergence trigger: flag runs that did NOT converge (still improving when budget exhausted)
  # A run that hasn't converged has high improvement_rate in final window
  if (!is.null(minimal_diagnostics$convergence$converged)) {
    if (!isTRUE(minimal_diagnostics$convergence$converged)) {
      triggers$convergence <- TRUE
    }
  }

  # Constraint violation trigger
  if (isTRUE(thresholds$constraint_violation_any) &&
      isTRUE(minimal_diagnostics$constraints$best_violates_constraint)) {
    triggers$constraint <- TRUE
  }

  list(
    triggered = length(triggers) > 0,
    reasons = names(triggers)
  )
}

# =============================================================================
# Section 6: Main Entry Point
# =============================================================================
#' Compute diagnostics for a scenario calibration result
#'
#' Main entry point that computes minimal diagnostics and optionally
#' triggers full diagnostic report generation.
#'
#' @param calibration_result Result from run_scenario_calibration()
#' @param bounds List of bounds (by stage or single)
#' @param constraints List of constraint specifications
#' @param thresholds List of thresholds from get_diagnostic_thresholds()
#' @param output_dir Directory to write diagnostic outputs
#' @param verbose Print progress messages
#'
#' @return List with:
#'   - minimal: tibble row with minimal diagnostic metrics
#'   - full: list with full diagnostics (NULL if not triggered)
#'   - triggered: logical
#'   - trigger_reasons: character vector
#'   - output_files: list of generated file paths
#'
#' @export
compute_scenario_diagnostics <- function(calibration_result,
                                          bounds = NULL,
                                          constraints = NULL,
                                          thresholds = NULL,
                                          output_dir = NULL,
                                          verbose = TRUE) {

  scenario_id <- calibration_result$scenario_id %||% "unknown"

  if (verbose) {
    cat("\n--- Computing diagnostics for:", scenario_id, "---\n")
  }

  # Get thresholds
  if (is.null(thresholds)) {
    thresholds <- get_diagnostic_thresholds()
  }

  # Check skip flag
  if (isTRUE(thresholds$skip)) {
    if (verbose) cat("Diagnostics skipped (SKIP_DIAGNOSTICS=1)\n")
    return(list(
      minimal = tibble::tibble(
        scenario_id = scenario_id, skipped = TRUE,
        triggered_full = FALSE, trigger_reasons = "",
        recommend_adjustment = FALSE, adjustment_type = NA_character_,
        adjustment_params = NA_character_
      ),
      full = NULL,
      triggered = FALSE,
      trigger_reasons = character(),
      output_files = list()
    ))
  }

  # Extract history from calibration result
  history <- calibration_result$history_combined
  if (is.null(history)) {
    warning("No history_combined in calibration result for ", scenario_id)
    return(list(
      minimal = tibble::tibble(
        scenario_id = scenario_id, error = "no_history", skipped = TRUE,
        triggered_full = FALSE, trigger_reasons = "",
        recommend_adjustment = FALSE, adjustment_type = NA_character_,
        adjustment_params = NA_character_
      ),
      full = NULL,
      triggered = FALSE,
      trigger_reasons = character(),
      output_files = list()
    ))
  }

  # Use bounds from calibration result if not provided
  if (is.null(bounds)) {
    bounds <- calibration_result$bounds
  }

  # Use constraints from calibration result if not provided
  if (is.null(constraints)) {
    constraints <- calibration_result$constraints
  }

  # Get validation result if available
  validation_result <- calibration_result$diagnostics$validation

  # Compute minimal diagnostics
  boundary_analysis <- analyze_boundary_hits(history, bounds)
  convergence_analysis <- analyze_convergence(history)
  constraint_analysis <- analyze_constraints(history, constraints, validation_result)

  minimal_diagnostics <- list(
    boundary = boundary_analysis,
    convergence = convergence_analysis,
    constraints = constraint_analysis
  )

  # Check triggers
  trigger_result <- should_trigger_full_report(minimal_diagnostics, thresholds)

  # Compute bound adjustment recommendations (widening or narrowing)
  # Uses mutually exclusive logic:
  #   1. If boundaries hit → WIDEN (optimal may be outside bounds)
  #   2. If no hitting but low feasibility → NARROW (focus search)
  bound_adjustment <- recommend_bound_adjustment(
    boundary_analysis = boundary_analysis,
    history = history,
    bounds = bounds,
    hit_rate_threshold = thresholds$boundary_rate_max %||% 0.15,
    feasibility_rate = constraint_analysis$feasible_rate,
    feasibility_threshold = thresholds$feasibility_rate_min %||% 0.30,
    adjustment_factor = 0.25
  )

  if (verbose) {
    cat("  Boundary max hit rate:",
        round(max(boundary_analysis$hit_rate, na.rm = TRUE), 3), "\n")
    cat("  Convergence:",
        ifelse(convergence_analysis$converged, "YES", "NO"), "\n")
    cat("  Feasible rate:",
        round(constraint_analysis$feasible_rate, 3), "\n")
    if (bound_adjustment$recommend_adjustment) {
      action_label <- toupper(bound_adjustment$adjustment)
      cat(sprintf("  RECOMMEND BOUND %s:", action_label),
          paste(names(bound_adjustment$new_bounds), collapse = ", "), "\n")
    }
    if (trigger_result$triggered) {
      cat("  TRIGGERED full report:", paste(trigger_result$reasons, collapse = ", "), "\n")
    }
  }

  # Build minimal summary tibble
  boundary_params_flagged <- boundary_analysis %>%
    dplyr::filter(hit_rate > thresholds$boundary_rate_max) %>%
    dplyr::pull(param)

  minimal_df <- tibble::tibble(
    scenario_id = scenario_id,
    timestamp = Sys.time(),
    n_evaluations = nrow(history),
    n_feasible = constraint_analysis$n_feasible,
    feasible_rate = constraint_analysis$feasible_rate,
    validation_rate = constraint_analysis$validation_rate %||% NA_real_,
    objective_initial = convergence_analysis$objective_initial,
    objective_final = convergence_analysis$objective_final,
    improvement_pct = convergence_analysis$improvement_pct,
    convergence_iter = convergence_analysis$convergence_iter,
    converged = convergence_analysis$converged,
    boundary_params = paste(boundary_params_flagged, collapse = ","),
    boundary_max_rate = max(boundary_analysis$hit_rate, na.rm = TRUE),
    # New unified bound adjustment fields
    recommend_adjustment = bound_adjustment$recommend_adjustment,
    adjustment_type = bound_adjustment$adjustment,  # "widen", "narrow", or "none"
    adjustment_params = paste(names(bound_adjustment$new_bounds), collapse = ","),
    # Legacy field for backwards compatibility
    recommend_narrowing = bound_adjustment$recommend_adjustment && bound_adjustment$adjustment == "narrow",
    triggered_full = trigger_result$triggered,
    trigger_reasons = paste(trigger_result$reasons, collapse = ",")
  )

  # Generate outputs
  output_files <- list()

  if (!is.null(output_dir)) {
    diag_dir <- file.path(output_dir, "diagnostics")
    dir.create(diag_dir, recursive = TRUE, showWarnings = FALSE)

    # Write minimal CSV
    minimal_csv_path <- file.path(diag_dir, "minimal.csv")
    readr::write_csv(minimal_df, minimal_csv_path)
    output_files$minimal_csv <- minimal_csv_path

    # Write minimal JSON
    minimal_json_path <- file.path(diag_dir, "minimal.json")
    jsonlite::write_json(minimal_df, minimal_json_path, pretty = TRUE)
    output_files$minimal_json <- minimal_json_path

    # Write bound adjustment recommendations if applicable
    if (bound_adjustment$recommend_adjustment) {
      adjustment_path <- file.path(diag_dir, "bound_adjustment.json")
      jsonlite::write_json(
        list(
          scenario_id = scenario_id,
          adjustment = bound_adjustment$adjustment,  # "widen" or "narrow"
          recommend_adjustment = TRUE,
          recommendations = bound_adjustment$recommendations,
          new_bounds = bound_adjustment$new_bounds,
          justification = bound_adjustment$justification
        ),
        adjustment_path,
        pretty = TRUE,
        auto_unbox = TRUE
      )
      output_files$adjustment_json <- adjustment_path
      if (verbose) {
        cat(sprintf("  Wrote bound %s recommendations: %s\n",
                    toupper(bound_adjustment$adjustment), adjustment_path))
      }
    }

    if (verbose) {
      cat("  Wrote:", minimal_csv_path, "\n")
    }
  }

  # Generate full report if triggered
  full_diagnostics <- NULL

  if (trigger_result$triggered && !is.null(output_dir)) {
    if (verbose) {
      cat("  Generating full diagnostic report...\n")
    }

    full_diagnostics <- generate_full_diagnostics(
      history = history,
      bounds = bounds,
      constraints = constraints,
      minimal_diagnostics = minimal_diagnostics,
      scenario_id = scenario_id,
      output_dir = file.path(output_dir, "diagnostics"),
      verbose = verbose
    )

    output_files <- c(output_files, full_diagnostics$output_files)
  }

  list(
    minimal = minimal_df,
    full = full_diagnostics,
    bound_adjustment = bound_adjustment,
    # Legacy field for backwards compatibility
    bound_narrowing = list(
      recommend_narrowing = bound_adjustment$recommend_adjustment && bound_adjustment$adjustment == "narrow",
      recommendations = if (bound_adjustment$adjustment == "narrow") bound_adjustment$recommendations else tibble::tibble(),
      new_bounds = if (bound_adjustment$adjustment == "narrow") bound_adjustment$new_bounds else list(),
      justification = if (bound_adjustment$adjustment == "narrow") bound_adjustment$justification else "N/A"
    ),
    triggered = trigger_result$triggered,
    trigger_reasons = trigger_result$reasons,
    output_files = output_files
  )
}

# =============================================================================
# Section 7: Full Diagnostics Generation (Stubs - implemented in next task)
# =============================================================================

#' Generate full diagnostic report with figures
#'
#' Creates detailed diagnostic figures and HTML report when triggered.
#'
#' @param history BO evaluation history
#' @param bounds Parameter bounds
#' @param constraints Constraint specifications
#' @param minimal_diagnostics Pre-computed minimal diagnostics
#' @param scenario_id Scenario identifier
#' @param output_dir Output directory for figures and report
#' @param verbose Print progress
#'
#' @return List with output_files paths
#'
#' @export
generate_full_diagnostics <- function(history,
                                       bounds,
                                       constraints,
                                       minimal_diagnostics,
                                       scenario_id,
                                       output_dir,
                                       verbose = TRUE) {

  output_files <- list()

  # Create figures directory
  fig_dir <- file.path(output_dir, "figures")
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

  # Generate convergence plot
  tryCatch({
    p_conv <- plot_convergence(history, minimal_diagnostics$convergence)
    ggplot2::ggsave(file.path(fig_dir, "convergence.png"), p_conv,
                    width = 8, height = 5, dpi = 150)
    ggplot2::ggsave(file.path(fig_dir, "convergence.pdf"), p_conv,
                    width = 8, height = 5)
    output_files$convergence_png <- file.path(fig_dir, "convergence.png")
    if (verbose) cat("    Generated: convergence.png\n")
  }, error = function(e) {
    warning("Failed to generate convergence plot: ", e$message)
  })

  # Generate boundary heatmap
  tryCatch({
    p_boundary <- plot_boundary_heatmap(history, bounds)
    ggplot2::ggsave(file.path(fig_dir, "boundary_heatmap.png"), p_boundary,
                    width = 10, height = 6, dpi = 150)
    ggplot2::ggsave(file.path(fig_dir, "boundary_heatmap.pdf"), p_boundary,
                    width = 10, height = 6)
    output_files$boundary_png <- file.path(fig_dir, "boundary_heatmap.png")
    if (verbose) cat("    Generated: boundary_heatmap.png\n")
  }, error = function(e) {
    warning("Failed to generate boundary heatmap: ", e$message)
  })

  # Generate constraint trajectories
  tryCatch({
    p_constraints <- plot_constraint_trajectories(history, constraints)
    ggplot2::ggsave(file.path(fig_dir, "constraint_trajectories.png"), p_constraints,
                    width = 10, height = 6, dpi = 150)
    output_files$constraints_png <- file.path(fig_dir, "constraint_trajectories.png")
    if (verbose) cat("    Generated: constraint_trajectories.png\n")
  }, error = function(e) {
    warning("Failed to generate constraint trajectories: ", e$message)
  })

  # Generate parameter distributions
  tryCatch({
    p_params <- plot_parameter_distributions(history, bounds)
    ggplot2::ggsave(file.path(fig_dir, "parameter_distributions.png"), p_params,
                    width = 12, height = 8, dpi = 150)
    output_files$params_png <- file.path(fig_dir, "parameter_distributions.png")
    if (verbose) cat("    Generated: parameter_distributions.png\n")
  }, error = function(e) {
    warning("Failed to generate parameter distributions: ", e$message)
  })

  # Save full metrics RDS
  full_metrics_path <- file.path(output_dir, "full_metrics.rds")
  saveRDS(list(
    boundary = minimal_diagnostics$boundary,
    convergence = minimal_diagnostics$convergence,
    constraints = minimal_diagnostics$constraints,
    history_summary = history %>%
      dplyr::select(iter, fidelity, objective, feasible, any_of(c("power", "type1", "EN_null", "EN_alt")))
  ), full_metrics_path)
  output_files$full_metrics <- full_metrics_path

  list(output_files = output_files)
}

# =============================================================================
# Section 8: Figure Generation Functions
# =============================================================================

#' Plot convergence of BO optimization
#'
#' Creates a line plot showing objective value over iterations with
#' feasibility shading and stage transitions.
#'
#' @param history BO evaluation history
#' @param convergence_analysis Pre-computed convergence analysis (optional)
#'
#' @return ggplot object
#' @export
plot_convergence <- function(history, convergence_analysis = NULL) {

  # Compute convergence if not provided
  if (is.null(convergence_analysis)) {
    convergence_analysis <- analyze_convergence(history)
  }

  trajectory <- convergence_analysis$trajectory

  if (nrow(trajectory) == 0) {
    return(ggplot2::ggplot() +
             ggplot2::annotate("text", x = 0.5, y = 0.5, label = "No data") +
             ggplot2::theme_void())
  }

  # Add feasibility info if available
  if ("feasible" %in% names(history)) {
    trajectory$feasible <- history$feasible[seq_len(nrow(trajectory))]
  } else {
    trajectory$feasible <- TRUE
  }

  # Add stage info if available
  if ("stage" %in% names(history)) {
    trajectory$stage <- history$stage[seq_len(nrow(trajectory))]
  }

  # Build plot
  p <- ggplot2::ggplot(trajectory, ggplot2::aes(x = iter)) +
    ggplot2::geom_line(ggplot2::aes(y = cumulative_best),
                       color = "#2E86AB", linewidth = 1.2) +
    ggplot2::geom_point(ggplot2::aes(y = objective, color = feasible),
                        alpha = 0.5, size = 1.5) +
    ggplot2::scale_color_manual(
      values = c("TRUE" = "#28A745", "FALSE" = "#DC3545"),
      labels = c("TRUE" = "Feasible", "FALSE" = "Infeasible"),
      name = ""
    ) +
    ggplot2::labs(
      title = "BO Convergence",
      subtitle = sprintf("Final: %.2f | Improvement: %.1f%% | Converged: %s",
                         convergence_analysis$objective_final,
                         convergence_analysis$improvement_pct * 100,
                         ifelse(convergence_analysis$converged, "Yes", "No")),
      x = "Iteration",
      y = "Objective Value"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom"
    )

  # Add convergence point annotation
  if (!is.na(convergence_analysis$convergence_iter)) {
    conv_iter <- convergence_analysis$convergence_iter
    conv_value <- trajectory$cumulative_best[conv_iter]
    p <- p + ggplot2::geom_vline(xintercept = conv_iter,
                                  linetype = "dashed", color = "#6C757D") +
      ggplot2::annotate("text", x = conv_iter, y = max(trajectory$objective, na.rm = TRUE),
                        label = "95% improvement", hjust = -0.1, size = 3)
  }

  # Add stage transitions if available
  if ("stage" %in% names(trajectory)) {
    stage_transitions <- trajectory %>%
      dplyr::group_by(stage) %>%
      dplyr::summarise(start = min(iter), .groups = "drop") %>%
      dplyr::filter(start > 1)

    if (nrow(stage_transitions) > 0) {
      p <- p + ggplot2::geom_vline(
        data = stage_transitions,
        ggplot2::aes(xintercept = start),
        linetype = "dotted", color = "#FFC107", linewidth = 0.8
      )
    }
  }

  p
}

#' Plot boundary heatmap
#'
#' Creates a heatmap showing proximity to parameter bounds over iterations.
#'
#' @param history BO evaluation history
#' @param bounds Parameter bounds
#' @param n_bins Number of iteration bins (default 20)
#'
#' @return ggplot object
#' @export
plot_boundary_heatmap <- function(history, bounds, n_bins = 20) {

  # Handle multi-stage bounds

  if ("stage1" %in% names(bounds)) {
    bounds <- bounds$stage1
  }

  param_names <- names(bounds)
  n_evals <- nrow(history)

  # Create iteration bins
  history$iter_bin <- cut(seq_len(n_evals),
                          breaks = n_bins,
                          labels = FALSE,
                          include.lowest = TRUE)

  # Extract parameter values and compute normalized distance to nearest bound
  heatmap_data <- purrr::map_dfr(param_names, function(param) {
    lower <- bounds[[param]][1]
    upper <- bounds[[param]][2]
    range_width <- upper - lower

    values <- purrr::map_dbl(history$theta, ~ {
      val <- .x[[param]]
      if (is.null(val)) NA_real_ else as.numeric(val)
    })

    # Normalize to [0, 1] where 0 = at bound, 1 = at center
    normalized <- pmin(values - lower, upper - values) / (range_width / 2)
    normalized <- pmax(0, pmin(1, normalized))

    tibble::tibble(
      param = param,
      iter_bin = history$iter_bin,
      distance_to_bound = normalized
    )
  })

  # Aggregate by parameter and bin
  heatmap_summary <- heatmap_data %>%
    dplyr::group_by(param, iter_bin) %>%
    dplyr::summarise(
      mean_distance = mean(distance_to_bound, na.rm = TRUE),
      n_at_boundary = sum(distance_to_bound < 0.1, na.rm = TRUE),
      .groups = "drop"
    )

  # Create heatmap
  p <- ggplot2::ggplot(heatmap_summary,
                       ggplot2::aes(x = iter_bin, y = param, fill = mean_distance)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.5) +
    ggplot2::scale_fill_gradient2(
      low = "#DC3545",
      mid = "#FFC107",
      high = "#FFFFFF",
      midpoint = 0.5,
      name = "Distance\nto Bound",
      limits = c(0, 1)
    ) +
    ggplot2::labs(
      title = "Boundary Proximity Heatmap",
      subtitle = "Red = near boundary, White = far from boundary",
      x = "Iteration Bin",
      y = "Parameter"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      axis.text.y = ggplot2::element_text(face = "bold"),
      panel.grid = ggplot2::element_blank()
    )

  p
}

#' Plot constraint trajectories
#'
#' Creates faceted plots showing constraint metric values over iterations.
#'
#' @param history BO evaluation history
#' @param constraints List of constraint specifications
#'
#' @return ggplot object
#' @export
plot_constraint_trajectories <- function(history, constraints) {

  if (is.null(constraints) || length(constraints) == 0) {
    return(ggplot2::ggplot() +
             ggplot2::annotate("text", x = 0.5, y = 0.5, label = "No constraints defined") +
             ggplot2::theme_void())
  }

  # Normalize constraint format to list of {metric, threshold, direction}
  parsed_constraints <- parse_constraint_format(constraints)

  if (length(parsed_constraints) == 0) {
    return(ggplot2::ggplot() +
             ggplot2::annotate("text", x = 0.5, y = 0.5, label = "Could not parse constraints") +
             ggplot2::theme_void())
  }

  # Extract constraint metrics from history
  constraint_data <- purrr::map_dfr(parsed_constraints, function(constraint) {
    metric_name <- constraint$metric
    threshold <- constraint$threshold
    direction <- constraint$direction %||% ">="

    if (is.null(metric_name) || !nzchar(metric_name) || !metric_name %in% names(history)) {
      return(tibble::tibble())
    }

    tibble::tibble(
      iter = seq_len(nrow(history)),
      metric = metric_name,
      value = history[[metric_name]],
      threshold = threshold,
      direction = direction,
      feasible = if ("feasible" %in% names(history)) history$feasible else TRUE
    )
  })

  if (nrow(constraint_data) == 0) {
    return(ggplot2::ggplot() +
             ggplot2::annotate("text", x = 0.5, y = 0.5, label = "No constraint data found") +
             ggplot2::theme_void())
  }

  # Create faceted plot
  p <- ggplot2::ggplot(constraint_data, ggplot2::aes(x = iter, y = value)) +
    ggplot2::geom_point(ggplot2::aes(color = feasible), alpha = 0.6, size = 1.5) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = threshold),
                        linetype = "dashed", color = "#DC3545", linewidth = 1) +
    ggplot2::facet_wrap(~ metric, scales = "free_y", ncol = 2) +
    ggplot2::scale_color_manual(
      values = c("TRUE" = "#28A745", "FALSE" = "#DC3545"),
      labels = c("TRUE" = "Feasible", "FALSE" = "Infeasible"),
      name = ""
    ) +
    ggplot2::labs(
      title = "Constraint Trajectories",
      subtitle = "Dashed line = constraint threshold",
      x = "Iteration",
      y = "Metric Value"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold")
    )

  p
}

#' Plot parameter distributions across stages
#'
#' Creates violin plots showing parameter value distributions per stage.
#'
#' @param history BO evaluation history
#' @param bounds Parameter bounds
#'
#' @return ggplot object
#' @export
plot_parameter_distributions <- function(history, bounds) {

  # Handle multi-stage bounds
  if ("stage1" %in% names(bounds)) {
    bounds <- bounds$stage1
  }

  param_names <- names(bounds)

  # Extract parameter values with stage info
  param_data <- purrr::map_dfr(param_names, function(param) {
    values <- purrr::map_dbl(history$theta, ~ {
      val <- .x[[param]]
      if (is.null(val)) NA_real_ else as.numeric(val)
    })

    lower <- bounds[[param]][1]
    upper <- bounds[[param]][2]

    # Normalize values for comparison
    normalized <- (values - lower) / (upper - lower)

    tibble::tibble(
      param = param,
      value = values,
      normalized = normalized,
      stage = if ("stage" %in% names(history)) {
        paste0("S", history$stage)
      } else {
        "All"
      },
      lower = lower,
      upper = upper
    )
  })

  # Create faceted violin plot
  p <- ggplot2::ggplot(param_data, ggplot2::aes(x = stage, y = normalized, fill = stage)) +
    ggplot2::geom_violin(alpha = 0.7, draw_quantiles = c(0.25, 0.5, 0.75)) +
    ggplot2::geom_hline(yintercept = c(0, 1), linetype = "dashed",
                        color = "#DC3545", linewidth = 0.5) +
    ggplot2::facet_wrap(~ param, scales = "free_x", ncol = 4) +
    ggplot2::scale_fill_brewer(palette = "Set2", name = "Stage") +
    ggplot2::labs(
      title = "Parameter Distributions by Stage",
      subtitle = "Normalized to [0,1] range; dashed lines = bounds",
      x = "Stage",
      y = "Normalized Value"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    ) +
    ggplot2::coord_flip()

  p
}
