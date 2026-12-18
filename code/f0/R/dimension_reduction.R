#' dimension_reduction.R
#' Integrated dimension reduction for warmstart calibration
#'
#' Provides automatic parameter importance analysis after Stage 1 to
#' reduce dimensionality for Stages 2-3. This improves efficiency by
#' fixing unimportant parameters at their best observed values.

library(tidyverse)

# Source the parameter importance functions
source("R/bo_parameter_importance.R")

#' Analyze parameter importance and recommend dimension reduction
#'
#' Uses correlation-based importance analysis (works without surrogates)
#' to identify parameters that can be fixed for subsequent stages.
#'
#' @param history Data frame: optimization history from Stage 1
#' @param bounds Named list: current parameter bounds
#' @param objective Character: objective metric name (e.g., "EN")
#' @param importance_threshold Numeric: parameters below this threshold will be fixed (default 0.05)
#' @param min_evaluations Integer: minimum evaluations required before analysis (default 40)
#' @param min_feasible Integer: minimum feasible designs required (default 10)
#' @param verbose Logical: print progress messages
#'
#' @return List with:
#'   - reduced_bounds: bounds for parameters to continue optimizing
#'   - fixed_params: named list of parameters fixed at best values
#'   - importance_analysis: full importance analysis results
#'   - reduction_applied: logical, whether reduction was applied
#'   - diagnostics: additional diagnostic information
#'
analyze_for_dimension_reduction <- function(
  history,
  bounds,
  objective = "EN",
  importance_threshold = 0.05,
  min_evaluations = 40,
  min_feasible = 10,
  verbose = TRUE
) {

  # Initialize result structure
  result <- list(
    reduced_bounds = bounds,
    fixed_params = list(),
    importance_analysis = NULL,
    reduction_applied = FALSE,
    diagnostics = list(
      n_evaluations = nrow(history),
      n_feasible = sum(history$feasible, na.rm = TRUE),
      threshold = importance_threshold,
      reason_skipped = NULL
    )
  )

  # Check prerequisites
  n_evals <- nrow(history)
  n_feasible <- sum(history$feasible, na.rm = TRUE)

  if (n_evals < min_evaluations) {
    result$diagnostics$reason_skipped <- sprintf(
      "Insufficient evaluations (%d < %d)", n_evals, min_evaluations
    )
    if (verbose) {
      cat("  Skipping dimension reduction:", result$diagnostics$reason_skipped, "\n")
    }
    return(result)
  }

  if (n_feasible < min_feasible) {
    result$diagnostics$reason_skipped <- sprintf(
      "Insufficient feasible designs (%d < %d)", n_feasible, min_feasible
    )
    if (verbose) {
      cat("  Skipping dimension reduction:", result$diagnostics$reason_skipped, "\n")
    }
    return(result)
  }

  # Build fit object for importance analysis
  fit <- list(
    history = history,
    bounds = bounds
  )

  # Run enhanced parameter analysis (importance + conflict detection)
  if (verbose) {
    cat("  Running parameter importance and conflict analysis...\n")
  }

  analysis_result <- tryCatch({
    analyze_parameters_for_fixing(
      fit,
      objective = objective,
      importance_threshold = importance_threshold,
      conflict_threshold = 0.2,  # Parameters with |cor| > 0.2 for both power AND type1
      verbose = verbose
    )
  }, error = function(e) {
    if (verbose) {
      cat("    Warning: Parameter analysis failed:", e$message, "\n")
    }
    NULL
  })

  if (is.null(analysis_result)) {
    result$diagnostics$reason_skipped <- "Parameter analysis failed"
    return(result)
  }

  result$importance_analysis <- analysis_result$importance_analysis
  result$conflict_analysis <- analysis_result$conflict_analysis

  # Find best feasible design for fixing parameter values
  best_theta <- get_best_theta_from_history(history, objective)

  if (is.null(best_theta)) {
    result$diagnostics$reason_skipped <- "Could not determine best design"
    if (verbose) {
      cat("  Skipping dimension reduction:", result$diagnostics$reason_skipped, "\n")
    }
    return(result)
  }

  # Use params_to_fix from enhanced analysis (includes both low importance AND conflicts)
  params_to_fix <- analysis_result$params_to_fix

  # Only proceed if we're actually reducing dimensions
  if (length(params_to_fix) == 0) {
    result$diagnostics$reason_skipped <- "No parameters below importance threshold"
    if (verbose) {
      cat("  No dimension reduction needed (all parameters important)\n")
    }
    return(result)
  }

  # Don't reduce to fewer than 2 parameters (BO needs at least 2D to work well)
  n_remaining <- length(bounds) - length(params_to_fix)
  importance_df <- analysis_result$importance_analysis  # Extract importance data frame
  if (n_remaining < 2) {
    # Keep the top 2 most important parameters active
    params_to_fix <- importance_df %>%
      arrange(importance) %>%
      head(length(bounds) - 2) %>%
      pull(parameter)
    n_remaining <- 2

    if (verbose) {
      cat("  Adjusted reduction to keep minimum 2D active\n")
    }
  }

  # Build fixed_params from best_theta
  fixed_params <- list()
  for (param in params_to_fix) {
    if (param %in% names(best_theta) && !is.na(best_theta[[param]])) {
      fixed_params[[param]] <- best_theta[[param]]
    } else if (param %in% names(bounds)) {
      # Fallback: use midpoint of bounds
      fixed_params[[param]] <- mean(bounds[[param]])
    }
  }

  # Create reduced bounds (remove fixed parameters)
  reduced_bounds <- bounds[setdiff(names(bounds), names(fixed_params))]

  # Update result
  result$reduced_bounds <- reduced_bounds
  result$fixed_params <- fixed_params
  result$reduction_applied <- TRUE
  result$diagnostics$original_dim <- length(bounds)
  result$diagnostics$reduced_dim <- length(reduced_bounds)
  result$diagnostics$fixed_params_names <- names(fixed_params)

  if (verbose) {
    cat(sprintf("  Dimension reduction: %dD -> %dD (%.0f%% reduction)\n",
                length(bounds), length(reduced_bounds),
                100 * (1 - length(reduced_bounds) / length(bounds))))
    cat("  Fixed parameters:\n")
    for (p in names(fixed_params)) {
      imp <- importance_df$importance[importance_df$parameter == p]
      if (length(imp) == 0) imp <- NA_real_
      cat(sprintf("    - %s = %.4f (importance: %.1f%%)\n",
                  p, fixed_params[[p]], ifelse(is.na(imp), 0, imp * 100)))
    }
    cat("  Active parameters:\n")
    for (p in names(reduced_bounds)) {
      imp <- importance_df$importance[importance_df$parameter == p]
      if (length(imp) == 0) imp <- NA_real_
      cat(sprintf("    - %s [%.3f, %.3f] (importance: %.1f%%)\n",
                  p, reduced_bounds[[p]][1], reduced_bounds[[p]][2], ifelse(is.na(imp), 0, imp * 100)))
    }
  }

  result
}

#' Get best theta from history
#'
#' @param history Data frame: optimization history
#' @param objective Character: objective metric name
#'
#' @return Named list of best parameter values, or NULL
#'
get_best_theta_from_history <- function(history, objective = "EN") {

  # Filter to feasible designs
  feasible_rows <- history[history$feasible == TRUE, , drop = FALSE]

  if (nrow(feasible_rows) == 0) {
    return(NULL)
  }

  # Find best design by objective
  obj_col <- if (objective %in% names(feasible_rows)) {
    objective
  } else if ("objective" %in% names(feasible_rows)) {
    "objective"
  } else {
    return(NULL)
  }

  best_idx <- which.min(feasible_rows[[obj_col]])

  # Identify parameter columns
  # NOTE: total_n and nmax ARE design parameters (max sample size) - keep them
  # Only exclude output metrics and metadata
  exclude_cols <- c(
    "objective", "feasible", "fidelity", "power", "type1",
    "EN", "EN_null", "EN_alt", "total_n_result",
    "PET_fut_null", "PET_eff_null", "PET_eff_alt", "PET_fut_alt",
    "EN_max", "ET", "EE", "EE_null", "EE_alt",
    "metrics", "timestamp", "batch", "iteration", "theta",
    "iter", "eval_id", "unit_x", "theta_id", "n_rep",
    "prob_feas", "cv_estimate", "acq_score", "stage",
    "var_EN", "var_power", "var_type1", "variance"
  )

  param_cols <- setdiff(names(feasible_rows), exclude_cols)
  param_cols <- param_cols[sapply(param_cols, function(col) is.numeric(feasible_rows[[col]]))]

  if (length(param_cols) == 0) {
    return(NULL)
  }

  # Extract best values
  best_row <- feasible_rows[best_idx, param_cols, drop = FALSE]
  as.list(best_row)
}

#' Create a wrapper function with fixed parameters
#'
#' @param wrapper Original wrapper function
#' @param fixed_params Named list of parameters to fix
#'
#' @return New wrapper function that injects fixed parameters
#'
create_dimension_reduced_wrapper <- function(wrapper, fixed_params) {

  if (length(fixed_params) == 0) {
    return(wrapper)
  }

  # Create new wrapper that merges fixed params with provided theta
  reduced_wrapper <- function(theta, fidelity = "low", seed = NULL, ...) {
    # Merge: fixed_params are injected, theta provides the optimized params
    full_theta <- c(as.list(theta), fixed_params)
    wrapper(full_theta, fidelity = fidelity, seed = seed, ...)
  }

  # Preserve attributes
  attr(reduced_wrapper, "fixed_params") <- fixed_params
  attr(reduced_wrapper, "original_wrapper") <- wrapper

  if (!is.null(attr(wrapper, "trial_type"))) {
    attr(reduced_wrapper, "trial_type") <- attr(wrapper, "trial_type")
  }

  reduced_wrapper
}

#' Practical budget recommendations for dimension reduction
#'
#' Provides guidance on budget and fidelity settings to facilitate
#' effective dimension reduction during warmstart calibration.
#'
#' @param n_params Integer: number of parameters in the original problem
#' @param verbose Logical: print recommendations
#'
#' @return List with recommended settings
#'
recommend_dimension_reduction_settings <- function(n_params, verbose = TRUE) {

 recommendations <- list(
    # Stage 1 needs enough evaluations for reliable importance estimation
    # Rule of thumb: 10× parameters, minimum 40
    budget_s1 = max(40, 10 * n_params),

    # Stage 1 fidelity: low is sufficient for importance analysis
    # Correlation-based method works well even with noisy estimates
    fidelity_low = 200,

    # Importance threshold: 5% is conservative
    # Lower threshold (3%) for more aggressive reduction
    importance_threshold = 0.05,

    # Minimum requirements for importance analysis
    min_evaluations = max(30, 5 * n_params),
    min_feasible = max(10, 2 * n_params),

    # After dimension reduction, later stages can use tighter budgets
    # Reduced dimensionality means faster GP fitting and convergence
    budget_s2_factor = 0.8,  # 80% of original S2 budget
    budget_s3_factor = 0.7   # 70% of original S3 budget
  )

  if (verbose) {
    cat("\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("  DIMENSION REDUCTION: PRACTICAL RECOMMENDATIONS\n")
    cat("═══════════════════════════════════════════════════════════════\n\n")

    cat(sprintf("For a %dD problem:\n\n", n_params))

    cat("STAGE 1 (Exploration + Importance Analysis):\n")
    cat(sprintf("  Budget:    %d evaluations (10× parameters)\n", recommendations$budget_s1))
    cat(sprintf("  Fidelity:  low=%d reps (sufficient for correlation analysis)\n",
                recommendations$fidelity_low))
    cat(sprintf("  Goal:      Explore parameter space + gather data for importance\n\n"))

    cat("IMPORTANCE ANALYSIS:\n")
    cat(sprintf("  Threshold: %.0f%% (parameters below this are fixed)\n",
                recommendations$importance_threshold * 100))
    cat(sprintf("  Min evals: %d (before analysis runs)\n", recommendations$min_evaluations))
    cat(sprintf("  Min feas:  %d feasible designs needed\n", recommendations$min_feasible))
    cat("  Method:    Correlation-based (fast, no surrogates needed)\n\n")

    cat("STAGES 2-3 (With Reduced Dimensionality):\n")
    cat(sprintf("  Budget S2: %.0f%% of original (faster GP fitting)\n",
                recommendations$budget_s2_factor * 100))
    cat(sprintf("  Budget S3: %.0f%% of original (focused optimization)\n",
                recommendations$budget_s3_factor * 100))
    cat("  Fidelity:  Increase to med/high for verification\n\n")

    cat("EXAMPLE CONFIGURATION:\n")
    cat("  Environment variables:\n")
    cat(sprintf("    BO_BUDGET_S1=%d\n", recommendations$budget_s1))
    cat(sprintf("    BO_BUDGET_S2=%d\n", round(0.8 * recommendations$budget_s1)))
    cat(sprintf("    BO_BUDGET_S3=%d\n", round(0.7 * recommendations$budget_s1)))
    cat(sprintf("    BO_LOW_REPS=%d\n", recommendations$fidelity_low))
    cat("    BO_MED_REPS=500\n")
    cat("    BO_HIGH_REPS=2000\n")
    cat("    BO_DIM_REDUCTION=TRUE\n")
    cat("    BO_IMPORTANCE_THRESHOLD=0.05\n\n")

    cat("═══════════════════════════════════════════════════════════════\n\n")
  }

  invisible(recommendations)
}
