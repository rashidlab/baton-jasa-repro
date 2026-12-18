#' dimension_scaling.R
#' Dimension-aware configuration validation and scaling
#'
#' This module provides functions for:
#' - Pre-run validation of warmstart configurations
#' - Dimension-scaled thresholds for n_init, budget, and GP fitting
#' - Top-K design selection for bounds refinement
#' - Metric-aware constraint violation scoring

library(tidyverse)

# ============================================================================
# DIMENSION SCALING PROFILES
# ============================================================================
# Two profiles for different use cases:
# - LITE: Default, for expensive high-fidelity evaluations
# - STRICT: More demanding, for cheap evaluations or safety-critical scenarios

DIMENSION_SCALING_LITE <- list(
  k_gp = 1.5,        # MIN_POINTS_GP = ceil(1.5 × d)
  k_init = 3,        # MIN_N_INIT = ceil(3 × d)
  k_bo = 2,          # Additional BO evals per stage = ceil(2 × d)
  k_topk = 1.2,      # K_BASE = max(10, ceil(1.2 × d))
  name = "LITE"
)

DIMENSION_SCALING_STRICT <- list(
  k_gp = 2.5,        # MIN_POINTS_GP = ceil(2.5 × d)
  k_init = 6,        # MIN_N_INIT = ceil(6 × d)
  k_bo = 4,          # Additional BO evals per stage = ceil(4 × d)
  k_topk = 1.5,      # K_BASE = max(10, ceil(1.5 × d))
  name = "STRICT"
)

#' Get dimension scaling profile
#'
#' @param profile Character: "LITE" (default) or "STRICT"
#' @return Named list with scaling factors
#'
get_scaling_profile <- function(profile = "LITE") {
  profile <- toupper(profile)
  if (profile == "STRICT") {
    DIMENSION_SCALING_STRICT
  } else {
    DIMENSION_SCALING_LITE
  }
}

#' Compute dimension-scaled thresholds
#'
#' @param d Integer: dimension (number of parameters)
#' @param profile Character: "LITE" or "STRICT"
#' @param has_variance Logical: TRUE if hetGP variance estimates available (reduces GP threshold)
#'
#' @return Named list with:
#'   - min_points_gp: Minimum points for GP fitting
#'   - min_n_init: Minimum n_init for initial design
#'   - min_bo_per_stage: Minimum additional BO evaluations per stage
#'   - k_topk: Top-K base for design selection
#'
compute_dimension_thresholds <- function(d, profile = "LITE", has_variance = FALSE) {
  scaling <- get_scaling_profile(profile)

  min_points_gp <- ceiling(scaling$k_gp * d)

  # Reduce GP threshold if hetGP variance is available (better extrapolation)
  if (has_variance) {
    min_points_gp <- ceiling(min_points_gp * 0.6)
  }

  list(
    min_points_gp = max(5, min_points_gp),  # Absolute floor of 5
    min_n_init = ceiling(scaling$k_init * d),
    min_bo_per_stage = ceiling(scaling$k_bo * d),
    k_topk = max(10, ceiling(scaling$k_topk * d)),
    profile = scaling$name,
    dimension = d,
    has_variance = has_variance
  )
}

# ============================================================================
# PRE-RUN VALIDATION
# ============================================================================

#' Validate warmstart configuration before running
#'
#' Checks that n_init, budgets, and total budget are sufficient for the
#' problem dimension. By default, issues warnings only. Set strict_mode=TRUE
#' to abort for severely undersized configurations.
#'
#' @param d Integer: dimension (number of parameters)
#' @param n_init Integer: number of initial random designs
#' @param budget_s1 Integer: Stage 1 budget
#' @param budget_s2 Integer: Stage 2 budget
#' @param budget_s3 Integer: Stage 3 budget
#' @param profile Character: "LITE" or "STRICT"
#' @param allow_undersized Logical: DEPRECATED, use strict_mode instead
#' @param strict_mode Logical: if TRUE, stop() for severely undersized configs (default FALSE)
#' @param verbose Logical: print validation messages
#'
#' @return Invisibly returns validation result list
#'
validate_warmstart_config <- function(
  d,
  n_init,
  budget_s1,
  budget_s2,
  budget_s3,
  profile = "LITE",
  allow_undersized = NULL,  # DEPRECATED
  strict_mode = FALSE,
  verbose = TRUE
) {
  # Handle legacy allow_undersized parameter
  if (!is.null(allow_undersized)) {
    strict_mode <- !allow_undersized
  }

  thresholds <- compute_dimension_thresholds(d, profile)

  issues <- list()
  warnings <- list()

  # Check n_init
  if (n_init < thresholds$min_n_init) {
    pct_of_recommended <- round(100 * n_init / thresholds$min_n_init)
    msg <- sprintf(
      "n_init=%d < recommended %d for %dD problem (%.0f%% of recommended)",
      n_init, thresholds$min_n_init, d, pct_of_recommended
    )
    if (pct_of_recommended < 50) {
      issues[[length(issues) + 1]] <- msg
    } else {
      warnings[[length(warnings) + 1]] <- msg
    }
  }

  # Check individual stage budgets
  min_stage_budget <- thresholds$min_n_init + thresholds$min_bo_per_stage

  for (stage_name in c("budget_s1", "budget_s2", "budget_s3")) {
    budget <- get(stage_name)
    if (budget < min_stage_budget) {
      pct_of_recommended <- round(100 * budget / min_stage_budget)
      msg <- sprintf(
        "%s=%d < recommended %d for %dD problem (%.0f%% of recommended)",
        stage_name, budget, min_stage_budget, d, pct_of_recommended
      )
      if (pct_of_recommended < 50) {
        issues[[length(issues) + 1]] <- msg
      } else {
        warnings[[length(warnings) + 1]] <- msg
      }
    }
  }

  # Check total budget
  total_budget <- budget_s1 + budget_s2 + budget_s3
  min_total <- 3 * min_stage_budget
  if (total_budget < min_total) {
    pct_of_recommended <- round(100 * total_budget / min_total)
    msg <- sprintf(
      "Total budget=%d < recommended %d for %dD problem (%.0f%% of recommended)",
      total_budget, min_total, d, pct_of_recommended
    )
    if (pct_of_recommended < 50) {
      issues[[length(issues) + 1]] <- msg
    } else {
      warnings[[length(warnings) + 1]] <- msg
    }
  }

  # Report results
  result <- list(
    valid = length(issues) == 0,
    issues = issues,
    warnings = warnings,
    thresholds = thresholds,
    config = list(
      d = d,
      n_init = n_init,
      budget_s1 = budget_s1,
      budget_s2 = budget_s2,
      budget_s3 = budget_s3,
      profile = profile
    )
  )

  # Emit all issues as warnings (default behavior - no hard stop)
  if (verbose) {
    for (w in warnings) {
      warning("[CONFIG WARNING] ", w, immediate. = TRUE, call. = FALSE)
    }
    for (issue in issues) {
      warning("[CONFIG WARNING - UNDERSIZED] ", issue, immediate. = TRUE, call. = FALSE)
    }
  }

  # Only stop in strict_mode
  if (strict_mode && length(issues) > 0) {
    issue_text <- paste(issues, collapse = "\n  - ")
    stop(
      "[CONFIG CRITICAL] Configuration severely undersized (<50% of recommended):\n  - ",
      issue_text,
      "\n\nOptions:\n",
      "  1. Increase budgets to at least 50% of recommended\n",
      "  2. Set strict_mode=FALSE (default) to proceed with warnings only\n",
      "  3. Set profile='LITE' for less demanding thresholds\n",
      call. = FALSE
    )
  }

  if (verbose && length(issues) == 0 && length(warnings) == 0) {
    cat(sprintf("[CONFIG OK] %dD problem with %s profile: n_init=%d, budgets=(%d,%d,%d)\n",
                d, profile, n_init, budget_s1, budget_s2, budget_s3))
  }

  invisible(result)
}

# ============================================================================
# TOP-K DESIGN SELECTION
# ============================================================================

#' Compute constraint violation score for a design
#'
#' Metric-aware scoring that normalizes violations by their severity relative
#' to the constraint target.
#'
#' @param row Data frame row with constraint columns
#' @param constraints Named list of constraints (e.g., list(power = c("ge", 0.80)))
#'
#' @return Numeric violation score (0 = fully feasible, higher = more violated)
#'
compute_violation_score <- function(row, constraints) {
  total_violation <- 0

  for (metric in names(constraints)) {
    if (!metric %in% names(row)) next

    constraint_spec <- constraints[[metric]]
    direction <- constraint_spec[1]
    threshold <- as.numeric(constraint_spec[2])
    value <- as.numeric(row[[metric]])

    if (is.na(value)) {
      # Missing value counts as large violation
      total_violation <- total_violation + 1.0
      next
    }

    # Compute normalized violation
    if (direction %in% c("ge", ">=")) {
      # power >= 0.80: violation = (0.80 - power) / 0.80 if power < 0.80
      if (value < threshold) {
        violation <- (threshold - value) / max(threshold, 0.01)
        total_violation <- total_violation + violation
      }
    } else if (direction %in% c("le", "<=")) {
      # type1 <= 0.10: violation = (type1 - 0.10) / (1 - 0.10) if type1 > 0.10
      if (value > threshold) {
        violation <- (value - threshold) / max(1 - threshold, 0.01)
        total_violation <- total_violation + violation
      }
    }
  }

  total_violation
}

#' Select top-K designs for bounds refinement
#'
#' Uses a weighted ranking approach:
#' 1. Feasible designs ranked by objective (lower = better)
#' 2. Near-feasible designs ranked by violation score (lower = better)
#' 3. Feasible designs weighted higher than near-feasible
#'
#' @param history Data frame with columns: feasible, objective, and constraint columns
#' @param constraints Named list of constraints
#' @param k Integer: number of designs to select
#' @param objective Character: name of objective column (default "objective")
#' @param feasible_weight Numeric: weight for feasible designs (default 2.0)
#' @param near_feasible_threshold Numeric: violation score threshold for "near-feasible" (default 0.3)
#'
#' @return Data frame with top-K designs, sorted by composite score
#'
select_top_k_designs <- function(
  history,
  constraints,
  k,
  objective = "objective",
  feasible_weight = 2.0,
  near_feasible_threshold = 0.3,
  fidelity_bonus = 0.1
) {
  if (is.null(history) || nrow(history) == 0) {
    return(NULL)
  }

  # Ensure feasible column exists
  if (!"feasible" %in% names(history)) {
    warning("[select_top_k] History missing 'feasible' column", immediate. = TRUE)
    history$feasible <- FALSE
  }

  # Compute violation scores for all designs
  history$violation_score <- sapply(1:nrow(history), function(i) {
    compute_violation_score(history[i, , drop = FALSE], constraints)
  })

  # Classify designs
  history$is_feasible <- history$feasible
  history$is_near_feasible <- !history$feasible &
                               history$violation_score <= near_feasible_threshold

  # Normalize objective for ranking (0-1 scale)
  obj_values <- history[[objective]]
  obj_range <- max(obj_values, na.rm = TRUE) - min(obj_values, na.rm = TRUE)
  if (is.na(obj_range) || obj_range == 0) obj_range <- 1
  history$obj_normalized <- (obj_values - min(obj_values, na.rm = TRUE)) / obj_range

  # Fidelity bonus: higher fidelity gets a lower score (better)
  # high = -2*bonus, med = -1*bonus, low = 0
  if ("fidelity" %in% names(history) && !is.null(history$fidelity)) {
    history$fidelity_adj <- ifelse(
      history$fidelity == "high", -2 * fidelity_bonus,
      ifelse(history$fidelity == "med", -1 * fidelity_bonus, 0)
    )
  } else {
    history$fidelity_adj <- 0
  }

  # Compute composite score
  # Feasible: score = objective_normalized / feasible_weight + fidelity_adj
  # Near-feasible: score = 1 + violation_score + objective_normalized + fidelity_adj
  # Infeasible: score = 10 + violation_score + fidelity_adj
  history$composite_score <- ifelse(
    history$is_feasible,
    history$obj_normalized / feasible_weight + history$fidelity_adj,
    ifelse(
      history$is_near_feasible,
      1 + history$violation_score + history$obj_normalized + history$fidelity_adj,
      10 + history$violation_score + history$fidelity_adj
    )
  )

  # Sort by composite score and select top K
  history_sorted <- history[order(history$composite_score), ]
  top_k <- head(history_sorted, k)

  # Remove temporary columns
  top_k$violation_score <- NULL
  top_k$is_feasible <- NULL
  top_k$is_near_feasible <- NULL
  top_k$obj_normalized <- NULL
  top_k$fidelity_adj <- NULL
  top_k$composite_score <- NULL

  top_k
}

# ============================================================================
# HISTORY NORMALIZATION
# ============================================================================

# Note: ensure_theta_unpacked is defined in warmstart_utils.R
# This module uses it via the source("R/warmstart_utils.R") in scenario_configs.R

# ============================================================================
# GP WARM-START SAFEGUARD
# ============================================================================

#' Ensure sufficient history for GP fitting
#'
#' Iteratively widens bounds until enough points are retained from history.
#' Prefers hetGP when variance estimates are available.
#'
#' @param history Data frame of previous evaluations
#' @param bounds Current bounds (list of c(lower, upper))
#' @param min_points Minimum points needed for GP
#' @param max_iterations Maximum widening iterations (default 5)
#' @param expand_pct Per-iteration expansion percentage (default 0.10)
#' @param original_bounds Original (widest) bounds to not exceed
#' @param verbose Logical: print progress
#'
#' @return List with:
#'   - filtered_history: Data frame of retained points
#'   - final_bounds: Possibly widened bounds
#'   - n_iterations: Number of widening iterations performed
#'   - success: TRUE if min_points achieved
#'
ensure_sufficient_history <- function(
  history,
  bounds,
  min_points,
  max_iterations = 5,
  expand_pct = 0.10,
  original_bounds = NULL,
  verbose = TRUE
) {
  if (is.null(history) || nrow(history) == 0) {
    return(list(
      filtered_history = NULL,
      final_bounds = bounds,
      n_iterations = 0,
      success = FALSE
    ))
  }

  param_names <- names(bounds)
  current_bounds <- bounds

  for (iter in 1:max_iterations) {
    # Filter history to current bounds
    filtered <- filter_to_bounds(history, current_bounds)
    n_retained <- if (is.null(filtered)) 0 else nrow(filtered)

    if (n_retained >= min_points) {
      if (verbose && iter > 1) {
        cat(sprintf("  Bounds widened %d time(s) to retain %d points\n",
                    iter - 1, n_retained))
      }
      return(list(
        filtered_history = filtered,
        final_bounds = current_bounds,
        n_iterations = iter - 1,
        success = TRUE
      ))
    }

    # Widen bounds by expand_pct
    current_bounds <- widen_bounds(
      current_bounds,
      expand_pct,
      original_bounds
    )

    if (verbose) {
      cat(sprintf("  Iteration %d: %d points retained, widening bounds by %.0f%%\n",
                  iter, n_retained, 100 * expand_pct))
    }
  }

  # Final check after max iterations
  filtered <- filter_to_bounds(history, current_bounds)
  n_retained <- if (is.null(filtered)) 0 else nrow(filtered)

  if (verbose) {
    if (n_retained >= min_points) {
      cat(sprintf("  Final: %d points retained after %d iterations\n",
                  n_retained, max_iterations))
    } else {
      warning(sprintf(
        "[GP SAFEGUARD] Only %d/%d points retained after %d widening iterations",
        n_retained, min_points, max_iterations
      ), immediate. = TRUE, call. = FALSE)
    }
  }

  list(
    filtered_history = filtered,
    final_bounds = current_bounds,
    n_iterations = max_iterations,
    success = n_retained >= min_points
  )
}

#' Filter history to bounds (helper)
#'
#' @param history Data frame
#' @param bounds Named list of c(lower, upper)
#' @return Filtered data frame or NULL if empty
#'
filter_to_bounds <- function(history, bounds) {
  if (is.null(history) || nrow(history) == 0) return(NULL)

  param_names <- names(bounds)

  # CRITICAL: Normalize history (unpack theta) before filtering
  # Uses the ensure_theta_unpacked function from warmstart_utils.R
  if (exists("ensure_theta_unpacked", mode = "function")) {
    history <- ensure_theta_unpacked(history, param_names, verbose = FALSE)
  }

  filtered <- history
  for (param in param_names) {
    if (!param %in% names(filtered)) next
    lower <- bounds[[param]][1]
    upper <- bounds[[param]][2]
    filtered <- filtered[filtered[[param]] >= lower & filtered[[param]] <= upper, ]
  }

  if (nrow(filtered) == 0) NULL else filtered
}

#' Widen bounds by percentage (helper)
#'
#' @param bounds Current bounds
#' @param expand_pct Expansion percentage (e.g., 0.10 for 10%)
#' @param original_bounds Maximum bounds (don't exceed these)
#' @return Widened bounds
#'
widen_bounds <- function(bounds, expand_pct, original_bounds = NULL) {
  widened <- bounds

  for (param in names(bounds)) {
    lower <- bounds[[param]][1]
    upper <- bounds[[param]][2]
    range <- upper - lower

    new_lower <- lower - expand_pct * range
    new_upper <- upper + expand_pct * range

    # Respect original bounds if provided
    if (!is.null(original_bounds) && param %in% names(original_bounds)) {
      orig_lower <- original_bounds[[param]][1]
      orig_upper <- original_bounds[[param]][2]
      new_lower <- max(new_lower, orig_lower)
      new_upper <- min(new_upper, orig_upper)
    }

    widened[[param]] <- c(new_lower, new_upper)
  }

  widened
}

# ============================================================================
# BOUNDS REFINEMENT WITH TOP-K
# ============================================================================

#' Refine bounds using top-K designs
#'
#' Computes per-parameter ranges from top-K designs with padding.
#'
#' @param history Data frame of evaluations
#' @param constraints Named list of constraints
#' @param current_bounds Current bounds
#' @param k Number of top designs to use
#' @param padding_pct Padding percentage for new bounds (default 0.10)
#' @param min_range_pct Minimum range as percentage of original (default 0.20)
#' @param verbose Logical: print progress
#'
#' @return Named list of refined bounds
#'
refine_bounds_top_k <- function(
  history,
  constraints,
  current_bounds,
  k,
  padding_pct = 0.10,
  min_range_pct = 0.20,
  verbose = TRUE
) {
  if (is.null(history) || nrow(history) == 0) {
    if (verbose) cat("  No history for bounds refinement, keeping current bounds\n")
    return(current_bounds)
  }

  # Select top-K designs
  top_k <- select_top_k_designs(history, constraints, k)

  if (is.null(top_k) || nrow(top_k) == 0) {
    if (verbose) cat("  No designs selected for bounds refinement, keeping current bounds\n")
    return(current_bounds)
  }

  if (verbose) {
    n_feasible <- sum(top_k$feasible, na.rm = TRUE)
    cat(sprintf("  Using top %d designs (%d feasible) for bounds refinement\n",
                nrow(top_k), n_feasible))
  }

  refined <- current_bounds

  for (param in names(current_bounds)) {
    if (!param %in% names(top_k)) next

    values <- top_k[[param]]
    values <- values[!is.na(values)]

    if (length(values) == 0) next

    # Compute range from top-K
    param_min <- min(values)
    param_max <- max(values)
    param_range <- param_max - param_min

    # Original range for minimum constraint
    orig_lower <- current_bounds[[param]][1]
    orig_upper <- current_bounds[[param]][2]
    orig_range <- orig_upper - orig_lower

    # Apply padding
    new_lower <- param_min - padding_pct * param_range
    new_upper <- param_max + padding_pct * param_range

    # Enforce minimum range
    if ((new_upper - new_lower) < min_range_pct * orig_range) {
      center <- (param_min + param_max) / 2
      half_range <- (min_range_pct * orig_range) / 2
      new_lower <- center - half_range
      new_upper <- center + half_range
    }

    # Clip to original bounds
    new_lower <- max(new_lower, orig_lower)
    new_upper <- min(new_upper, orig_upper)

    refined[[param]] <- c(new_lower, new_upper)

    if (verbose) {
      old_width <- orig_upper - orig_lower
      new_width <- new_upper - new_lower
      reduction <- 100 * (1 - new_width / old_width)
      cat(sprintf("    %s: [%.3f, %.3f] -> [%.3f, %.3f] (%.0f%% reduction)\n",
                  param, orig_lower, orig_upper, new_lower, new_upper, reduction))
    }
  }

  refined
}
