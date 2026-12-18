#' recommend_parameters.R
#' Generate actionable recommendations for parameter dimension reduction
#'
#' Takes importance analysis results and produces:
#' - Which parameters to REMOVE (negligible importance)
#' - Which parameters to FIX (low importance, set to best value)
#' - Which parameters to OPTIMIZE (key parameters to keep)

library(tidyverse)
source("R/bo_parameter_importance.R")

#' Generate parameter recommendations for dimension reduction
#'
#' @param fit BO fit object with history and surrogates
#' @param threshold_irrelevant Numeric: importance below this -> REMOVE (default 0.01)
#' @param threshold_unimportant Numeric: importance below this -> FIX (default 0.05)
#' @param methods Character vector: which methods to use ("ard", "local", "sobol")
#' @param metric Character: which metric to analyze (default "EN")
#' @param verbose Logical: print progress messages
#'
#' @return param_recommendations object with analysis and recommendations
#'
generate_recommendations <- function(
  fit,
  threshold_irrelevant = 0.01,
  threshold_unimportant = 0.05,
  methods = c("ard", "local"),
  metric = "EN",
  verbose = TRUE
) {

  if (verbose) {
    cat("\n")
    cat("═══════════════════════════════════════════════════════════\n")
    cat("  Parameter Importance Analysis\n")
    cat("═══════════════════════════════════════════════════════════\n\n")
  }

  # Run requested analyses
  ard_result <- NULL
  local_result <- NULL
  sobol_result <- NULL
  correlation_result <- NULL

  if ("ard" %in% methods) {
    if (verbose) cat("Running ARD analysis (GP lengthscales)...\n")
    ard_result <- tryCatch({
      analyze_parameter_importance(fit, metric = metric)
    }, error = function(e) {
      if (verbose) cat("  Warning: ARD analysis failed:", e$message, "\n")
      NULL
    })
    if (!is.null(ard_result) && verbose) {
      cat("  ✓ ARD analysis complete\n")
    }
  }

  if ("local" %in% methods) {
    if (verbose) cat("Running local sensitivity analysis...\n")
    local_result <- tryCatch({
      compute_local_sensitivity(fit, metric = metric)
    }, error = function(e) {
      if (verbose) cat("  Warning: Local sensitivity failed:", e$message, "\n")
      NULL
    })
    if (!is.null(local_result) && verbose) {
      cat("  ✓ Local sensitivity complete\n")
    }
  }

  if ("sobol" %in% methods) {
    if (verbose) cat("Running global sensitivity analysis (Sobol)...\n")
    sobol_result <- tryCatch({
      compute_global_sensitivity(fit, metric = metric)
    }, error = function(e) {
      if (verbose) cat("  Warning: Sobol analysis failed:", e$message, "\n")
      NULL
    })
    if (!is.null(sobol_result) && verbose) {
      cat("  ✓ Sobol analysis complete\n")
    }
  }

  # Check if local sensitivity has all zeros (indicating failure)
  local_has_zeros <- !is.null(local_result) &&
                     all(local_result$normalized_sensitivity == 0, na.rm = TRUE)

  # Always try correlation-based analysis (works without surrogates)
  # Run when: explicitly requested, OR all other methods failed, OR local sensitivity returned all zeros
  needs_correlation <- "correlation" %in% methods ||
                       (is.null(ard_result) && (is.null(local_result) || local_has_zeros) && is.null(sobol_result)) ||
                       local_has_zeros

  if (needs_correlation) {
    if (verbose) cat("Running correlation-based analysis (from history)...\n")
    correlation_result <- tryCatch({
      compute_correlation_importance(fit, metric = metric)
    }, error = function(e) {
      if (verbose) cat("  Warning: Correlation analysis failed:", e$message, "\n")
      NULL
    })
    if (!is.null(correlation_result) && verbose) {
      cat("  ✓ Correlation analysis complete\n")
    }
  }

  # Combine results
  if (verbose) cat("\nCombining importance measures...\n")

  combined <- tryCatch({
    combine_importance_measures(
      ard_result = ard_result,
      local_result = local_result,
      sobol_result = sobol_result,
      correlation_result = correlation_result
    )
  }, error = function(e) {
    if (verbose) cat("  Warning: Could not combine measures:", e$message, "\n")
    # Fall back to whichever is available
    if (!is.null(correlation_result)) {
      correlation_result %>%
        rename(consensus_importance = importance) %>%
        mutate(rank = row_number())
    } else if (!is.null(ard_result)) {
      ard_result %>%
        rename(consensus_importance = importance) %>%
        mutate(rank = row_number())
    } else if (!is.null(local_result)) {
      local_result %>%
        rename(consensus_importance = normalized_sensitivity) %>%
        mutate(rank = row_number())
    } else {
      NULL
    }
  })

  if (is.null(combined)) {
    stop("No importance analysis succeeded. Cannot generate recommendations.")
  }

  # Get best design values for FIX recommendations
  best_theta <- get_best_theta(fit, metric = metric)

  # Generate recommendations
  recommendations <- list()

  for (i in seq_len(nrow(combined))) {
    param <- combined$parameter[i]
    importance <- combined$consensus_importance[i]

    if (is.na(importance)) {
      recommendations[[param]] <- list(
        action = "UNKNOWN",
        reason = "Could not compute importance"
      )
    } else if (importance < threshold_irrelevant) {
      recommendations[[param]] <- list(
        action = "REMOVE",
        importance = importance,
        reason = sprintf(
          "Negligible importance (%.1f%%). Safe to remove from optimization.",
          importance * 100
        )
      )
    } else if (importance < threshold_unimportant) {
      # Get recommended value from best design
      recommended_value <- if (!is.null(best_theta) && param %in% names(best_theta)) {
        best_theta[[param]]
      } else {
        NA
      }

      recommendations[[param]] <- list(
        action = "FIX",
        importance = importance,
        value = recommended_value,
        reason = sprintf(
          "Low importance (%.1f%%). Fix at best observed value: %.4f",
          importance * 100,
          recommended_value
        )
      )
    } else {
      recommendations[[param]] <- list(
        action = "OPTIMIZE",
        importance = importance,
        reason = sprintf(
          "Important parameter (%.1f%%). Continue optimizing.",
          importance * 100
        )
      )
    }
  }

  # Build result object
  result <- structure(
    list(
      analysis = combined,
      recommendations = recommendations,
      best_theta = best_theta,
      individual_analyses = list(
        ard = ard_result,
        local = local_result,
        sobol = sobol_result,
        correlation = correlation_result
      ),
      thresholds = list(
        irrelevant = threshold_irrelevant,
        unimportant = threshold_unimportant
      ),
      methods_used = methods,
      metric = metric
    ),
    class = "param_recommendations"
  )

  if (verbose) {
    cat("\n")
    print(result)
  }

  result
}

#' Extract best theta from fit object
#'
#' @param fit BO fit object
#' @param metric Character: which metric to use for finding best
#'
#' @return Named list of parameter values
#'
get_best_theta <- function(fit, metric = "EN") {

  # Direct best_theta

if ("best_theta" %in% names(fit) && !is.null(fit$best_theta)) {
    return(fit$best_theta)
  }

  if ("best_design" %in% names(fit) && !is.null(fit$best_design)) {
    return(fit$best_design)
  }

  # From history
  history <- fit$history
  if (is.null(history) || nrow(history) == 0) {
    return(NULL)
  }

  # Find best feasible design
  if ("feasible" %in% names(history)) {
    feasible_rows <- history[history$feasible == TRUE, ]
  } else {
    feasible_rows <- history
  }

  if (nrow(feasible_rows) == 0) {
    # If no feasible, use all history
    feasible_rows <- history
  }

  # Find minimum objective
  if (metric %in% names(feasible_rows)) {
    best_idx <- which.min(feasible_rows[[metric]])
  } else if ("objective" %in% names(feasible_rows)) {
    best_idx <- which.min(feasible_rows$objective)
  } else {
    best_idx <- 1
  }

  # Extract theta
  if ("theta" %in% names(feasible_rows) && is.list(feasible_rows$theta)) {
    return(feasible_rows$theta[[best_idx]])
  }

  # Try to extract parameter columns
  # Exclude known non-parameter columns
  exclude_cols <- c("objective", "feasible", "fidelity", "power", "type1",
                   "EN", "EN_null", "EN_alt", "total_n_result",
                   "PET_fut_null", "PET_eff_null", "PET_eff_alt", "PET_fut_alt",
                   "metrics", "timestamp", "batch", "iteration", "theta",
                   "var_EN", "var_power", "var_type1")

  param_cols <- setdiff(names(feasible_rows), exclude_cols)

  if (length(param_cols) > 0) {
    return(as.list(feasible_rows[best_idx, param_cols, drop = FALSE]))
  }

  NULL
}

#' Print method for param_recommendations
#'
print.param_recommendations <- function(x, ...) {
  cat("\n")
  cat("═══════════════════════════════════════════════════════════\n")
  cat("  Parameter Importance Recommendations\n")
  cat("═══════════════════════════════════════════════════════════\n\n")

  # Group by action
  remove_params <- names(x$recommendations)[
    sapply(x$recommendations, function(r) r$action == "REMOVE")
  ]
  fix_params <- names(x$recommendations)[
    sapply(x$recommendations, function(r) r$action == "FIX")
  ]
  optimize_params <- names(x$recommendations)[
    sapply(x$recommendations, function(r) r$action == "OPTIMIZE")
  ]
  unknown_params <- names(x$recommendations)[
    sapply(x$recommendations, function(r) r$action == "UNKNOWN")
  ]

  if (length(remove_params) > 0) {
    cat("REMOVE (negligible importance < ", x$thresholds$irrelevant * 100, "%):\n", sep = "")
    for (param in remove_params) {
      cat(sprintf("  ✗ %s: %s\n", param, x$recommendations[[param]]$reason))
    }
    cat("\n")
  }

  if (length(fix_params) > 0) {
    cat("FIX (low importance < ", x$thresholds$unimportant * 100, "%):\n", sep = "")
    for (param in fix_params) {
      cat(sprintf("  ⚙ %s: %s\n", param, x$recommendations[[param]]$reason))
    }
    cat("\n")
  }

  if (length(optimize_params) > 0) {
    cat("OPTIMIZE (key parameters):\n")
    for (param in optimize_params) {
      cat(sprintf("  ✓ %s: %s\n", param, x$recommendations[[param]]$reason))
    }
    cat("\n")
  }

  if (length(unknown_params) > 0) {
    cat("UNKNOWN:\n")
    for (param in unknown_params) {
      cat(sprintf("  ? %s: %s\n", param, x$recommendations[[param]]$reason))
    }
    cat("\n")
  }

  cat("───────────────────────────────────────────────────────────\n")
  n_original <- length(x$recommendations)
  n_reduced <- length(optimize_params)
  cat(sprintf("Dimensionality reduction: %dD → %dD\n", n_original, n_reduced))
  cat(sprintf("Parameters to fix/remove: %d\n", n_original - n_reduced))
  cat("═══════════════════════════════════════════════════════════\n\n")

  invisible(x)
}

#' Create reduced wrapper with fixed parameters
#'
#' @param wrapper Original wrapper function
#' @param fixed_params Named list of parameters to fix
#' @param original_bounds Original bounds (to identify param names)
#'
#' @return New wrapper function with reduced dimensionality
#'
fix_parameters <- function(wrapper, fixed_params, original_bounds = NULL) {

  if (length(fixed_params) == 0) {
    return(wrapper)
  }

  # Create new wrapper that injects fixed params
  reduced_wrapper <- function(theta, fidelity = "low", seed = NULL, ...) {
    # Merge fixed params with provided theta, ensuring fixed_params OVERRIDE
    # any values that might be accidentally passed in theta.
    # modifyList(x, val) returns x with elements from val replacing/adding to x,
    # so fixed_params take precedence over caller-supplied theta.
    full_theta <- modifyList(as.list(theta), fixed_params)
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

#' Remove fixed parameters from bounds
#'
#' @param bounds Original bounds list
#' @param fixed_params Named list of fixed parameters
#'
#' @return Reduced bounds list
#'
remove_fixed_from_bounds <- function(bounds, fixed_params) {
  params_to_remove <- names(fixed_params)
  bounds[setdiff(names(bounds), params_to_remove)]
}

#' Apply recommendations to create reduced optimization problem
#'
#' @param recs param_recommendations object
#' @param wrapper Original wrapper function
#' @param bounds Original bounds
#'
#' @return List with reduced_wrapper, reduced_bounds, fixed_params
#'
apply_recommendations <- function(recs, wrapper, bounds) {

  # Extract parameters to fix
  fix_params <- names(recs$recommendations)[
    sapply(recs$recommendations, function(r) r$action == "FIX")
  ]

  remove_params <- names(recs$recommendations)[
    sapply(recs$recommendations, function(r) r$action == "REMOVE")
  ]

  # Build fixed_params list
  fixed_params <- list()

  for (param in fix_params) {
    value <- recs$recommendations[[param]]$value
    if (!is.na(value)) {
      fixed_params[[param]] <- value
    }
  }

  # For REMOVE params, use midpoint of bounds or 0
  for (param in remove_params) {
    if (param %in% names(bounds)) {
      fixed_params[[param]] <- mean(bounds[[param]])
    }
  }

  # Create reduced wrapper and bounds
  reduced_wrapper <- fix_parameters(wrapper, fixed_params, bounds)
  reduced_bounds <- remove_fixed_from_bounds(bounds, fixed_params)

  list(
    reduced_wrapper = reduced_wrapper,
    reduced_bounds = reduced_bounds,
    fixed_params = fixed_params,
    original_dim = length(bounds),
    reduced_dim = length(reduced_bounds)
  )
}

#' Summary statistics for recommendations
#'
#' @param recs param_recommendations object
#'
#' @return List with summary statistics
#'
summary.param_recommendations <- function(object, ...) {
  recs <- object

  actions <- sapply(recs$recommendations, function(r) r$action)

  list(
    n_total = length(recs$recommendations),
    n_remove = sum(actions == "REMOVE"),
    n_fix = sum(actions == "FIX"),
    n_optimize = sum(actions == "OPTIMIZE"),
    n_unknown = sum(actions == "UNKNOWN"),
    dimension_reduction = sprintf(
      "%dD → %dD (%.0f%% reduction)",
      length(recs$recommendations),
      sum(actions == "OPTIMIZE"),
      100 * (1 - sum(actions == "OPTIMIZE") / length(recs$recommendations))
    ),
    methods_used = recs$methods_used,
    thresholds = recs$thresholds
  )
}
