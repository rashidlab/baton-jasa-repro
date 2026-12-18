#' bo_parameter_importance.R
#' Core functions for parameter importance analysis and dimension reduction
#'
#' Methods:
#' 1. ARD (Automatic Relevance Determination) - GP lengthscale-based
#' 2. Local Sensitivity Analysis - Gradient-based at best design
#' 3. Global Sensitivity - Sobol indices (variance decomposition)

library(tidyverse)

#' Extract lengthscales from GP surrogate
#'
#' Supports DiceKriging, hetGP, and laGP models
#'
#' @param surrogate A fitted GP model or list of surrogates
#' @param metric Character: which metric's surrogate to use (e.g., "EN", "power")
#'
#' @return Named numeric vector of lengthscales
#'
extract_lengthscales <- function(surrogate, metric = NULL) {

  # If surrogate is a list of surrogates (dictionary), extract the specified metric
  # Note: homGP objects are plain lists but should NOT be treated as dictionaries

  if (is.list(surrogate) && !inherits(surrogate, "km") && !inherits(surrogate, c("hetGP", "homGP"))) {
    if (is.null(metric)) {
      # Default to first surrogate or common metrics
      available <- names(surrogate)
      metric <- if ("EN" %in% available) "EN" else if ("objective" %in% available) "objective" else available[1]
    }

    if (!metric %in% names(surrogate)) {
      stop("Metric '", metric, "' not found in surrogates. Available: ", paste(names(surrogate), collapse = ", "))
    }

    surrogate <- surrogate[[metric]]
  }

  # Extract lengthscales based on model type
  if (inherits(surrogate, "km")) {
    # DiceKriging model (S4 class)
    lengthscales <- tryCatch({
      coef(surrogate)$range
    }, error = function(e) {
      # Try direct slot access for S4
      surrogate@covariance@range.val
    })
    param_names <- tryCatch({
      colnames(surrogate@X)
    }, error = function(e) {
      paste0("x", seq_along(lengthscales))
    })
    names(lengthscales) <- param_names

  } else if (inherits(surrogate, c("hetGP", "homGP"))) {
    # hetGP or homGP model (both have $theta and $X0)
    lengthscales <- surrogate$theta
    if (!is.null(colnames(surrogate$X0))) {
      names(lengthscales) <- colnames(surrogate$X0)
    }

  } else if (is.list(surrogate) && "theta" %in% names(surrogate)) {
    # Generic list with theta (e.g., laGP)
    lengthscales <- surrogate$theta

  } else {
    stop("Unsupported surrogate model type: ", class(surrogate)[1])
  }

  lengthscales
}

#' Analyze parameter importance using ARD lengthscales
#'
#' Small lengthscale = important parameter (function varies quickly)
#' Large lengthscale = unimportant parameter (function varies slowly)
#'
#' @param fit BO fit object with $surrogates
#' @param metric Character: which metric's surrogate to analyze
#'
#' @return Data frame with parameter importance ranking
#'
analyze_parameter_importance <- function(fit, metric = "EN") {

  # Handle different fit structures
  surrogates <- if ("surrogates" %in% names(fit)) {
    fit$surrogates
  } else if ("surrogate" %in% names(fit)) {
    fit$surrogate
  } else {
    stop("Fit object must contain 'surrogates' or 'surrogate'")
  }

  # Check if requested metric is available, try fallbacks
  if (is.list(surrogates) && !metric %in% names(surrogates)) {
    available <- names(surrogates)
    fallback_priority <- c("total_n", "objective", "EN_null", "EN_alt", "power")
    for (fb in fallback_priority) {
      if (fb %in% available) {
        warning("Metric '", metric, "' not available. Using '", fb, "' instead.")
        metric <- fb
        break
      }
    }
    if (!metric %in% names(surrogates)) {
      metric <- available[1]
      warning("Using first available surrogate: ", metric)
    }
  }

  # Extract lengthscales
  lengthscales <- tryCatch({
    extract_lengthscales(surrogates, metric)
  }, error = function(e) {
    warning("Could not extract lengthscales: ", e$message)
    return(NULL)
  })

  if (is.null(lengthscales) || length(lengthscales) == 0) {
    warning("No lengthscales extracted. Cannot compute ARD importance.")
    return(NULL)
  }

  # Compute importance (inverse lengthscale)
  # Normalize by bounds range if available
  importance_raw <- 1 / lengthscales
  importance_normalized <- importance_raw / sum(importance_raw)

  # Create ranking data frame
  result <- data.frame(
    parameter = names(lengthscales),
    lengthscale = as.numeric(lengthscales),
    importance_raw = as.numeric(importance_raw),
    importance = as.numeric(importance_normalized),
    rank = rank(-importance_normalized),
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(importance))

  # Add interpretation
  result$category <- case_when(
    result$importance < 0.01 ~ "NEGLIGIBLE",
    result$importance < 0.05 ~ "LOW",
    result$importance < 0.15 ~ "MODERATE",
    TRUE ~ "HIGH"
  )

  class(result) <- c("ard_importance", class(result))
  result
}

#' Compute local sensitivity at best design
#'
#' Uses numerical gradients to assess parameter influence
#'
#' @param fit BO fit object
#' @param epsilon Numeric: perturbation size (fraction of parameter range)
#' @param metric Character: which metric to compute sensitivity for
#'
#' @return Data frame with sensitivity analysis
#'
compute_local_sensitivity <- function(fit, epsilon = 0.01, metric = "EN") {

  # Check if surrogate exists and has the requested metric
  surrogates <- if ("surrogates" %in% names(fit)) fit$surrogates else fit$surrogate
  if (!is.null(surrogates) && is.list(surrogates) && !metric %in% names(surrogates)) {
    available <- names(surrogates)
    fallback_priority <- c("total_n", "objective", "EN_null", "EN_alt", "power")
    for (fb in fallback_priority) {
      if (fb %in% available) {
        metric <- fb
        break
      }
    }
  }

  # Get best design
  best_theta <- if ("best_theta" %in% names(fit)) {
    fit$best_theta
  } else if ("best_design" %in% names(fit)) {
    fit$best_design
  } else {
    # Try to find from history
    history <- fit$history
    if (!is.null(history) && "feasible" %in% names(history)) {
      feasible_rows <- history[history$feasible == TRUE, ]
      if (nrow(feasible_rows) > 0) {
        # Check if metric column exists before accessing
        metric_exists <- metric %in% names(feasible_rows)

        if (metric_exists) {
          metric_values <- feasible_rows[[metric]]
          non_na_mask <- !is.na(metric_values)
        } else {
          # Metric column doesn't exist - force fallback
          non_na_mask <- logical(0)
        }

        if (!metric_exists || !any(non_na_mask)) {
          # Metric column missing or all NA - try fallback metrics
          fallback_metrics <- c("objective", "total_n", "EN", "EN_null", "power")
          found_fallback <- FALSE
          for (fb_metric in fallback_metrics) {
            if (fb_metric %in% names(feasible_rows)) {
              fb_values <- feasible_rows[[fb_metric]]
              if (any(!is.na(fb_values))) {
                metric_values <- fb_values
                non_na_mask <- !is.na(metric_values)
                found_fallback <- TRUE
                break
              }
            }
          }
          if (!found_fallback) {
            # No valid metric found - use first feasible row
            warning("All metric values are NA - using first feasible design")
            non_na_mask <- rep(TRUE, nrow(feasible_rows))
            metric_values <- seq_len(nrow(feasible_rows))  # Use row order
          }
        }

        # Find best among non-NA rows
        valid_rows <- feasible_rows[non_na_mask, , drop = FALSE]
        valid_metrics <- metric_values[non_na_mask]
        best_idx_in_valid <- which.min(valid_metrics)

        if (length(best_idx_in_valid) == 0) {
          stop("Could not find valid design with non-NA metric values")
        }

        if ("theta" %in% names(valid_rows)) {
          valid_rows$theta[[best_idx_in_valid]]
        } else {
          # Extract parameter columns
          param_cols <- setdiff(names(valid_rows),
                               c("objective", "feasible", "fidelity", "power", "type1",
                                 "EN", "EN_null", "EN_alt", "PET_fut_null", "PET_eff_alt",
                                 "metrics", "timestamp", "batch", "iteration"))
          as.list(valid_rows[best_idx_in_valid, param_cols])
        }
      } else {
        stop("No feasible designs found in history")
      }
    } else {
      stop("Could not find best design in fit object")
    }
  }

  if (is.null(best_theta) || length(best_theta) == 0) {
    stop("Best design is empty or NULL")
  }

  # Get bounds for scaling
  bounds <- fit$bounds
  if (is.null(bounds)) {
    warning("No bounds found. Using epsilon as absolute perturbation.")
  }

  # Get surrogate for prediction
  surrogates <- if ("surrogates" %in% names(fit)) fit$surrogates else fit$surrogate

  if (is.null(surrogates)) {
    warning("No surrogates found. Cannot compute local sensitivity.")
    return(NULL)
  }

  # Predict function
  predict_surrogate <- function(theta_list) {
    theta_df <- as.data.frame(theta_list)

    if (is.list(surrogates) && metric %in% names(surrogates)) {
      model <- surrogates[[metric]]
    } else {
      model <- surrogates
    }

    if (inherits(model, "km")) {
      pred <- DiceKriging::predict(model, newdata = theta_df, type = "UK")
      return(pred$mean)
    } else if (inherits(model, "hetGP")) {
      pred <- predict(model, x = as.matrix(theta_df))
      return(pred$mean)
    } else {
      warning("Unsupported surrogate type for prediction")
      return(NA)
    }
  }

  # Compute gradients for each parameter
  param_names <- names(best_theta)
  sensitivities <- numeric(length(param_names))
  names(sensitivities) <- param_names

  for (param in param_names) {
    # Compute perturbation size
    if (!is.null(bounds) && param %in% names(bounds)) {
      delta <- epsilon * diff(bounds[[param]])
    } else {
      delta <- epsilon * abs(best_theta[[param]])
      if (delta == 0) delta <- epsilon
    }

    # Forward and backward perturbation
    theta_plus <- best_theta
    theta_minus <- best_theta
    theta_plus[[param]] <- best_theta[[param]] + delta
    theta_minus[[param]] <- best_theta[[param]] - delta

    # Predict
    y_plus <- predict_surrogate(theta_plus)
    y_minus <- predict_surrogate(theta_minus)

    # Central difference gradient
    if (!is.na(y_plus) && !is.na(y_minus)) {
      sensitivities[[param]] <- (y_plus - y_minus) / (2 * delta)
    } else {
      sensitivities[[param]] <- NA
    }
  }

  # Create result data frame
  abs_sens <- abs(sensitivities)
  total_abs <- sum(abs_sens, na.rm = TRUE)

  result <- data.frame(
    parameter = param_names,
    gradient = sensitivities,
    abs_sensitivity = abs_sens,
    normalized_sensitivity = if (total_abs > 0) abs_sens / total_abs else rep(NA, length(abs_sens)),
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(abs_sensitivity))

  # Add interpretation
  result$category <- case_when(
    is.na(result$normalized_sensitivity) ~ "UNKNOWN",
    result$normalized_sensitivity < 0.01 ~ "NEGLIGIBLE",
    result$normalized_sensitivity < 0.05 ~ "LOW",
    result$normalized_sensitivity < 0.15 ~ "MODERATE",
    TRUE ~ "HIGH"
  )

  class(result) <- c("local_sensitivity", class(result))
  result
}

#' Compute global sensitivity using Sobol indices
#'
#' Variance-based decomposition for understanding parameter contributions
#'
#' @param fit BO fit object with surrogates
#' @param n_samples Integer: number of samples for Monte Carlo estimation
#' @param metric Character: which metric to analyze
#'
#' @return Data frame with Sobol indices
#'
compute_global_sensitivity <- function(fit, n_samples = 1000, metric = "EN", seed = NULL) {

  # Get bounds
  bounds <- fit$bounds
  if (is.null(bounds)) {
    stop("Bounds required for global sensitivity analysis")
  }

  # Get surrogate
  surrogates <- if ("surrogates" %in% names(fit)) fit$surrogates else fit$surrogate

  if (is.null(surrogates)) {
    stop("Surrogates required for global sensitivity analysis")
  }

  if (is.list(surrogates) && metric %in% names(surrogates)) {
    model <- surrogates[[metric]]
  } else {
    model <- surrogates
  }

  # Predict function for surrogate
  predict_fn <- function(X) {
    if (inherits(model, "km")) {
      pred <- DiceKriging::predict(model, newdata = as.data.frame(X), type = "UK")
      return(pred$mean)
    } else if (inherits(model, "hetGP")) {
      pred <- predict(model, x = as.matrix(X))
      return(pred$mean)
    } else {
      stop("Unsupported surrogate type")
    }
  }

  param_names <- names(bounds)
  n_params <- length(param_names)

  # Generate base sample matrices using local RNG scope
  # (avoids resetting global RNG state which breaks reproducibility elsewhere)
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) {
    get(".Random.seed", envir = .GlobalEnv)
  } else {
    NULL
  }
  on.exit({
    if (!is.null(old_seed)) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  set.seed(if (!is.null(seed)) seed else 2025)

  # Sample A
  A <- matrix(nrow = n_samples, ncol = n_params)
  colnames(A) <- param_names
  for (i in seq_along(param_names)) {
    A[, i] <- runif(n_samples, bounds[[param_names[i]]][1], bounds[[param_names[i]]][2])
  }

  # Sample B
  B <- matrix(nrow = n_samples, ncol = n_params)
  colnames(B) <- param_names
  for (i in seq_along(param_names)) {
    B[, i] <- runif(n_samples, bounds[[param_names[i]]][1], bounds[[param_names[i]]][2])
  }

  # Evaluate model at A and B
  y_A <- tryCatch(predict_fn(A), error = function(e) rep(NA, n_samples))
  y_B <- tryCatch(predict_fn(B), error = function(e) rep(NA, n_samples))

  if (all(is.na(y_A)) || all(is.na(y_B))) {
    warning("Could not evaluate surrogate model. Returning NULL.")
    return(NULL)
  }

  # Compute variance of output
  y_var <- var(c(y_A, y_B), na.rm = TRUE)

  if (y_var < 1e-10) {
    warning("Output variance is near zero. Cannot compute Sobol indices.")
    return(NULL)
  }

  # Compute first-order and total indices for each parameter
  S1 <- numeric(n_params)
  ST <- numeric(n_params)
  names(S1) <- names(ST) <- param_names

  for (i in seq_along(param_names)) {
    # C_i: A with i-th column from B
    C_i <- A
    C_i[, i] <- B[, i]

    y_Ci <- tryCatch(predict_fn(C_i), error = function(e) rep(NA, n_samples))

    if (!all(is.na(y_Ci))) {
      # First-order index: S1_i = V[E[Y|X_i]] / V[Y]
      S1[i] <- mean(y_B * (y_Ci - y_A), na.rm = TRUE) / y_var

      # Total index: ST_i = E[V[Y|X_~i]] / V[Y]
      ST[i] <- 0.5 * mean((y_A - y_Ci)^2, na.rm = TRUE) / y_var
    } else {
      S1[i] <- NA
      ST[i] <- NA
    }
  }

  # Ensure indices are in [0, 1] range (clamp outliers)
  S1 <- pmax(0, pmin(1, S1))
  ST <- pmax(0, pmin(1, ST))

  # Create result data frame
  result <- data.frame(
    parameter = param_names,
    S1 = S1,
    ST = ST,
    interaction = ST - S1,  # Interaction effects
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(ST))

  # Add interpretation
  result$category <- case_when(
    is.na(result$ST) ~ "UNKNOWN",
    result$ST < 0.01 ~ "NEGLIGIBLE",
    result$ST < 0.05 ~ "LOW",
    result$ST < 0.15 ~ "MODERATE",
    TRUE ~ "HIGH"
  )

  class(result) <- c("sobol_indices", class(result))
  result
}

#' Compute correlation-based importance from history (no surrogates needed)
#'
#' Uses Spearman rank correlation between parameters and objective/constraints.
#' Spearman is preferred over Pearson because it captures monotonic (not just linear)
#' relationships and is robust to outliers and non-normal distributions.
#' Works without fitted surrogates - useful for warmstart results.
#'
#' @param fit BO fit object with history
#' @param metric Character: which metric to correlate with (default "EN")
#' @param param_cols Character vector: parameter column names (auto-detected if NULL)
#' @param method Character: correlation method, "spearman" (default) or "pearson"
#'
#' @return Data frame with correlation-based importance
#'
compute_correlation_importance <- function(fit, metric = "EN", param_cols = NULL,
                                           method = "spearman") {

  history <- fit$history
  if (is.null(history) || nrow(history) == 0) {
    stop("History required for correlation-based importance")
  }

  # Auto-detect parameter columns if not specified
  if (is.null(param_cols)) {
    # Extensive list of non-parameter columns (outcomes, metadata, constraints)
    # NOTE: total_n IS a design parameter (max sample size) and should NOT be excluded
    #       total_n_result is the realized sample size (outcome) and SHOULD be excluded
    exclude_cols <- c(
      # Outcomes and objectives (realized values, not design parameters)
      "objective", "feasible", "fidelity", "power", "type1",
      "EN", "EN_null", "EN_alt", "total_n_result",
      "PET_fut_null", "PET_eff_null", "PET_eff_alt", "PET_fut_alt",
      "EN_max", "ET",
      # Early exit outcomes
      "EE", "EE_null", "EE_alt",
      # Metadata
      "metrics", "timestamp", "batch", "iteration", "theta",
      "iter", "eval_id", "unit_x", "theta_id", "n_rep",
      "prob_feas", "cv_estimate", "acq_score", "stage",
      # Variance estimates
      "var_EN", "var_power", "var_type1", "variance"
    )

    param_cols <- setdiff(names(history), exclude_cols)

    # Filter to numeric columns with at least 50% non-NA values
    param_cols <- param_cols[sapply(param_cols, function(col) {
      if (!is.numeric(history[[col]])) return(FALSE)
      pct_complete <- sum(!is.na(history[[col]])) / nrow(history)
      pct_complete >= 0.3  # At least 30% non-NA
    })]
  }

  if (length(param_cols) == 0) {
    stop("No parameter columns found in history")
  }

  # Filter to complete cases for the parameter columns
  complete_mask <- complete.cases(history[, param_cols, drop = FALSE])
  history_complete <- history[complete_mask, ]

  if (nrow(history_complete) < 10) {
    warning("Only ", nrow(history_complete), " complete cases found. Using all rows with pairwise complete.")
    history_complete <- history  # Fall back to using all rows
  }

  # Check metric exists
  if (!metric %in% names(history_complete)) {
    # Try alternatives
    if ("objective" %in% names(history_complete)) {
      metric <- "objective"
    } else if ("EN_null" %in% names(history_complete)) {
      metric <- "EN_null"
    } else if ("total_n" %in% names(history_complete)) {
      metric <- "total_n"
    } else {
      stop("Metric '", metric, "' not found in history")
    }
  }

  # Compute correlations using complete cases
  # Use Spearman by default (robust to outliers, captures monotonic relationships)
  correlations <- sapply(param_cols, function(p) {
    cor(history_complete[[p]], history_complete[[metric]],
        method = method, use = "pairwise.complete.obs")
  })

  # Also compute correlation with feasibility
  if ("feasible" %in% names(history_complete)) {
    feas_corr <- sapply(param_cols, function(p) {
      cor(history_complete[[p]], as.numeric(history_complete$feasible),
          method = method, use = "pairwise.complete.obs")
    })
  } else {
    feas_corr <- rep(0, length(param_cols))
    names(feas_corr) <- param_cols
  }

  # Combined importance: weighted average of objective correlation and feasibility correlation
  # Higher |correlation| means more important
  abs_obj_corr <- abs(correlations)
  abs_feas_corr <- abs(feas_corr)

  # Normalize each
  norm_obj <- if (sum(abs_obj_corr, na.rm = TRUE) > 0) {
    abs_obj_corr / sum(abs_obj_corr, na.rm = TRUE)
  } else {
    rep(1/length(abs_obj_corr), length(abs_obj_corr))
  }

  norm_feas <- if (sum(abs_feas_corr, na.rm = TRUE) > 0) {
    abs_feas_corr / sum(abs_feas_corr, na.rm = TRUE)
  } else {
    rep(0, length(abs_feas_corr))
  }

  # Combined importance (60% objective, 40% feasibility)
  importance <- 0.6 * norm_obj + 0.4 * norm_feas
  importance[is.na(importance)] <- 0

  # Renormalize
  if (sum(importance) > 0) {
    importance <- importance / sum(importance)
  }

  result <- data.frame(
    parameter = param_cols,
    corr_objective = correlations,
    corr_feasibility = feas_corr,
    importance = importance,
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(importance)) %>%
    mutate(rank = row_number())

  # Add category
  result$category <- case_when(
    result$importance < 0.01 ~ "NEGLIGIBLE",
    result$importance < 0.05 ~ "LOW",
    result$importance < 0.15 ~ "MODERATE",
    TRUE ~ "HIGH"
  )

  class(result) <- c("correlation_importance", class(result))

  result
}

#' Compute Random Forest variable importance from history
#'
#' Uses Random Forest permutation importance to assess which parameters
#' most influence the objective. This method handles nonlinear effects and
#' interactions better than correlation-based methods.
#'
#' @param fit BO fit object with history
#' @param metric Character: which metric to predict (default "objective" or auto-detected)
#' @param param_cols Character vector: parameter column names (auto-detected if NULL)
#' @param ntree Integer: number of trees (default 500)
#' @param min_obs Integer: minimum observations required (default 30)
#' @param min_obs_per_dim Integer: minimum observations per dimension (default 5)
#'
#' @return Data frame with RF-based importance, or NULL if insufficient data
#'
compute_rf_importance <- function(fit, metric = "objective", param_cols = NULL,
                                  ntree = 500, min_obs = 30, min_obs_per_dim = 5) {

  # Check if randomForest is available
  if (!requireNamespace("randomForest", quietly = TRUE)) {
    warning("randomForest package not available. Skipping RF importance.")
    return(NULL)
  }

  history <- fit$history
  if (is.null(history) || nrow(history) < min_obs) {
    warning(sprintf("Insufficient data for RF importance (n=%d, need %d)",
                    nrow(history), min_obs))
    return(NULL)
  }

  # Auto-detect metric column
  if (!metric %in% names(history)) {
    if ("objective" %in% names(history)) {
      metric <- "objective"
    } else if ("EN" %in% names(history)) {
      metric <- "EN"
    } else if ("EN_null" %in% names(history)) {
      metric <- "EN_null"
    } else {
      warning("Could not find metric column for RF importance")
      return(NULL)
    }
  }

  # Auto-detect param columns
  if (is.null(param_cols)) {
    non_params <- c("objective", "feasible", "EN", "EN_null", "EN_alt", "EN_max",
                    "power", "type1", "PET_fut_null", "PET_eff_alt", "ET",
                    "var_EN", "var_power", "var_type1", "stage", "batch",
                    "fidelity", "eval_time", "theta", "total_n_result",
                    "EE", "EE_null", "EE_alt")
    param_cols <- setdiff(names(history), non_params)
    param_cols <- param_cols[sapply(history[param_cols], is.numeric)]
  }

  if (length(param_cols) < 2) {
    warning("Need at least 2 parameters for RF importance")
    return(NULL)
  }

  # Check points-per-dimension ratio
  n_dims <- length(param_cols)
  n_obs <- nrow(history)
  obs_per_dim <- n_obs / n_dims

  if (obs_per_dim < min_obs_per_dim) {
    warning(sprintf(
      "Insufficient data density for RF (n=%d, dims=%d, %.1f pts/dim, need %d)",
      n_obs, n_dims, obs_per_dim, min_obs_per_dim
    ))
    return(NULL)
  }

  # Prepare data - remove NA rows
  rf_data <- history[, c(param_cols, metric), drop = FALSE]
  rf_data <- rf_data[complete.cases(rf_data), ]

  if (nrow(rf_data) < min_obs) {
    warning(sprintf("Insufficient complete cases for RF (n=%d)", nrow(rf_data)))
    return(NULL)
  }

  # Fit Random Forest
  formula <- as.formula(paste(metric, "~", paste(param_cols, collapse = " + ")))

  rf_model <- tryCatch({
    randomForest::randomForest(
      formula,
      data = rf_data,
      ntree = ntree,
      importance = TRUE,
      na.action = na.omit
    )
  }, error = function(e) {
    warning(sprintf("RF fitting failed: %s", e$message))
    return(NULL)
  })

  if (is.null(rf_model)) return(NULL)

  # Extract %IncMSE importance (type 1)
  imp_raw <- randomForest::importance(rf_model, type = 1)[, 1]

  # Handle negative importance (set to 0)
  imp_raw <- pmax(imp_raw, 0)

  # Normalize to sum to 1
  importance <- if (sum(imp_raw) > 0) {
    imp_raw / sum(imp_raw)
  } else {
    rep(1 / length(imp_raw), length(imp_raw))
  }

  result <- data.frame(
    parameter = names(importance),
    importance_raw = as.numeric(imp_raw),
    importance = as.numeric(importance),
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(importance)) %>%
    mutate(rank = row_number())

  # Add category
  result$category <- case_when(
    result$importance < 0.01 ~ "NEGLIGIBLE",
    result$importance < 0.05 ~ "LOW",
    result$importance < 0.15 ~ "MODERATE",
    TRUE ~ "HIGH"
  )

  class(result) <- c("rf_importance", class(result))

  result
}

#' Print method for RF importance
#'
print.rf_importance <- function(x, ...) {
  cat("\n")
  cat("Random Forest Parameter Importance (%IncMSE)\n")
  cat("─────────────────────────────────────────────\n")
  print(as.data.frame(x), row.names = FALSE)
  cat("\n")
  invisible(x)
}

#' Detect parameters with conflicting constraint effects
#'
#' Identifies parameters that increase both power AND type1 (or decrease both),
#' creating fundamental trade-offs that make feasibility difficult.
#'
#' @param fit BO fit object with history containing power and type1 columns
#' @param conflict_threshold Numeric: minimum |correlation| to consider significant (default 0.2)
#' @param param_cols Character vector: parameter column names (auto-detected if NULL)
#'
#' @return Data frame with conflict analysis for each parameter
#'
detect_constraint_conflicts <- function(fit, conflict_threshold = 0.2, param_cols = NULL) {

  history <- fit$history
  if (is.null(history) || nrow(history) == 0) {
    stop("History required for conflict detection")
  }

  # Check that power and type1 exist
  if (!"power" %in% names(history) || !"type1" %in% names(history)) {
    warning("power and type1 columns required for conflict detection")
    return(NULL)
  }

  # Auto-detect parameter columns if not specified
  if (is.null(param_cols)) {
    exclude_cols <- c(
      "objective", "feasible", "fidelity", "power", "type1",
      "EN", "EN_null", "EN_alt", "total_n_result",
      "PET_fut_null", "PET_eff_null", "PET_eff_alt", "PET_fut_alt",
      "EN_max", "ET", "EE", "EE_null", "EE_alt",
      "metrics", "timestamp", "batch", "iteration", "theta",
      "iter", "eval_id", "unit_x", "theta_id", "n_rep",
      "prob_feas", "cv_estimate", "acq_score", "stage",
      "var_EN", "var_power", "var_type1", "variance",
      "weighted_EN_N"
    )
    param_cols <- setdiff(names(history), exclude_cols)
    param_cols <- param_cols[sapply(param_cols, function(col) {
      is.numeric(history[[col]]) && sum(!is.na(history[[col]])) / nrow(history) >= 0.3
    })]
  }

  if (length(param_cols) == 0) {
    return(NULL)
  }

  # Compute correlations with power and type1
  power_corr <- sapply(param_cols, function(p) {
    cor(history[[p]], history$power, use = "pairwise.complete.obs")
  })

  type1_corr <- sapply(param_cols, function(p) {
    cor(history[[p]], history$type1, use = "pairwise.complete.obs")
  })

  result <- data.frame(
    parameter = param_cols,
    corr_power = power_corr,
    corr_type1 = type1_corr,
    stringsAsFactors = FALSE
  )


  # Detect conflicts: both correlations have same sign, both significant,
 # AND the type1 effect is at least as strong as the power effect.
  # This prevents flagging params like total_n where power gain >> type1 increase.
  result$is_conflict <- with(result,
    sign(corr_power) == sign(corr_type1) &
    abs(corr_power) >= conflict_threshold &
    abs(corr_type1) >= conflict_threshold &
    abs(corr_type1) >= abs(corr_power)  # Type1 effect must dominate or equal
  )

  # Conflict severity: geometric mean of absolute correlations
  result$conflict_severity <- with(result,
    ifelse(is_conflict, sqrt(abs(corr_power) * abs(corr_type1)), 0)
  )

  # Conflict type
  result$conflict_type <- with(result,
    case_when(
      !is_conflict ~ "none",
      corr_power > 0 & corr_type1 > 0 ~ "both_increase",
      corr_power < 0 & corr_type1 < 0 ~ "both_decrease",
      TRUE ~ "none"
    )
  )

  # Recommended action for conflicts
  result$recommended_action <- with(result,
    case_when(
      conflict_type == "both_increase" ~
        "Fix at lower value (reduces type1 at cost of some power)",
      conflict_type == "both_decrease" ~
        "Fix at higher value (increases power at cost of some type1)",
      TRUE ~ "No action needed"
    )
  )

  result %>%
    arrange(desc(conflict_severity))
}

#' Enhanced parameter analysis for dimension reduction
#'
#' Combines importance analysis and conflict detection to identify
#' parameters that should be fixed for subsequent stages.
#'
#' Uses ARD (GP lengthscale) importance when surrogates are available (more accurate),
#' falling back to correlation-based importance otherwise.
#'
#' @param fit BO fit object with history and optionally surrogates
#' @param objective Character: objective metric name
#' @param importance_threshold Numeric: parameters below this are low importance
#' @param conflict_threshold Numeric: correlation threshold for conflict detection
#' @param prefer_ard Logical: prefer ARD over correlation when surrogates available (default TRUE)
#' @param verbose Logical: print analysis results
#'
#' @return List with importance_analysis, conflict_analysis, params_to_fix, and method_used
#'
analyze_parameters_for_fixing <- function(
  fit,
  objective = "EN",
  importance_threshold = 0.05,
  conflict_threshold = 0.2,
  prefer_ard = TRUE,
  verbose = TRUE
) {

  importance <- NULL
  method_used <- "none"

  # Try ARD-based importance first if surrogates available
  if (prefer_ard && ("surrogates" %in% names(fit) || "surrogate" %in% names(fit))) {
    importance <- tryCatch({
      result <- analyze_parameter_importance(fit, metric = objective)
      if (verbose) cat("  Using ARD (GP lengthscale) importance analysis\n")
      result
    }, error = function(e) {
      if (verbose) cat("  ARD analysis failed, falling back to correlation\n")
      NULL
    })
    if (!is.null(importance)) method_used <- "ARD"
  }

  # Fall back to correlation-based importance
  if (is.null(importance)) {
    importance <- tryCatch({
      result <- compute_correlation_importance(fit, metric = objective)
      if (verbose && method_used == "none") {
        cat("  Using correlation-based importance analysis\n")
      }
      result
    }, error = function(e) {
      if (verbose) cat("  Correlation analysis failed:", e$message, "\n")
      NULL
    })
    if (!is.null(importance)) method_used <- "correlation"
  }

  # Run conflict detection (always uses correlation with power/type1)
  conflicts <- tryCatch(
    detect_constraint_conflicts(fit, conflict_threshold = conflict_threshold),
    error = function(e) NULL
  )

  # Identify parameters to fix
  params_to_fix <- character(0)
  fix_reasons <- list()

  if (!is.null(importance)) {
    low_importance <- importance$parameter[importance$importance < importance_threshold]
    for (p in low_importance) {
      params_to_fix <- c(params_to_fix, p)
      fix_reasons[[p]] <- sprintf("Low importance (%.3f < %.3f, method=%s)",
        importance$importance[importance$parameter == p], importance_threshold, method_used)
    }
  }

  if (!is.null(conflicts)) {
    conflict_params <- conflicts$parameter[conflicts$is_conflict]
    for (p in conflict_params) {
      if (!p %in% params_to_fix) {
        params_to_fix <- c(params_to_fix, p)
        fix_reasons[[p]] <- sprintf("Constraint conflict (power: %.2f, type1: %.2f)",
          conflicts$corr_power[conflicts$parameter == p],
          conflicts$corr_type1[conflicts$parameter == p])
      } else {
        # Already marked for fixing due to low importance, add conflict note
        fix_reasons[[p]] <- paste(fix_reasons[[p]], "+ constraint conflict")
      }
    }
  }

  if (verbose && length(params_to_fix) > 0) {
    cat("\n  Parameters recommended for fixing:\n")
    for (p in params_to_fix) {
      cat(sprintf("    - %s: %s\n", p, fix_reasons[[p]]))
    }
  }

  list(
    importance_analysis = importance,
    conflict_analysis = conflicts,
    params_to_fix = params_to_fix,
    fix_reasons = fix_reasons,
    method_used = method_used
  )
}

#' Print method for correlation importance
#'
print.correlation_importance <- function(x, ...) {
  cat("\n")
  cat("Correlation-Based Parameter Importance\n")
  cat("──────────────────────────────────────\n")
  print(as.data.frame(x), row.names = FALSE)
  cat("\n")
  invisible(x)
}

#' Combine multiple importance measures into consensus ranking
#'
#' @param ard_result Result from analyze_parameter_importance()
#' @param local_result Result from compute_local_sensitivity()
#' @param sobol_result Result from compute_global_sensitivity() (optional)
#' @param correlation_result Result from compute_correlation_importance() (optional)
#' @param rf_result Result from compute_rf_importance() (optional, requires n>=30)
#' @param weights Named vector of method weights (default: equal for all methods)
#' @param exclude_params Character vector of parameters to exclude (e.g., constraint outputs)
#' @param single_method_penalty Numeric: weight multiplier when only one method contributes (default 0.5).
#'   This penalizes consensus estimates based on a single (possibly unreliable) method.
#' @param verbose Logical: print method availability summary?
#'
#' @return Data frame with consensus importance, plus method_agreement attribute
#'
combine_importance_measures <- function(
  ard_result = NULL,
  local_result = NULL,
  sobol_result = NULL,
  correlation_result = NULL,
  rf_result = NULL,
  weights = c(ard = 1, local = 1, sobol = 1, correlation = 1, rf = 1),
  # NOTE: Only exclude output metrics, NOT design parameters like total_n or nmax
  # total_n/nmax ARE design parameters (max sample size) that should be analyzed
  exclude_params = c("objective", "EN", "EN_null", "EN_alt", "total_n_result",
                     "EE", "EE_null", "EE_alt", "power", "type1",
                     "PET_fut_null", "PET_eff_alt", "EN_max", "ET"),
  single_method_penalty = 0.5,
  verbose = TRUE
) {

  # Helper to filter excluded params
  filter_excluded <- function(df) {
    if (!is.null(df) && "parameter" %in% names(df)) {
      df[!df$parameter %in% exclude_params, , drop = FALSE]
    } else {
      df
    }
  }

  # Collect available results (filter excluded params from each)
  results <- list()

  if (!is.null(ard_result) && nrow(ard_result) > 0) {
    results$ard <- filter_excluded(ard_result) %>%
      select(parameter, importance) %>%
      rename(ard_importance = importance)
  }

  if (!is.null(local_result) && nrow(local_result) > 0) {
    results$local <- filter_excluded(local_result) %>%
      select(parameter, normalized_sensitivity) %>%
      rename(local_importance = normalized_sensitivity)
  }

  if (!is.null(sobol_result) && nrow(sobol_result) > 0) {
    results$sobol <- filter_excluded(sobol_result) %>%
      select(parameter, ST) %>%
      rename(sobol_importance = ST)
  }

  if (!is.null(correlation_result) && nrow(correlation_result) > 0) {
    results$correlation <- filter_excluded(correlation_result) %>%
      select(parameter, importance) %>%
      rename(correlation_importance = importance)
  }

  if (!is.null(rf_result) && nrow(rf_result) > 0) {
    results$rf <- filter_excluded(rf_result) %>%
      select(parameter, importance) %>%
      rename(rf_importance = importance)
  }

  if (length(results) == 0) {
    stop("No valid importance results provided")
  }

  # Merge all results
  combined <- results[[1]]
  for (i in seq_along(results)[-1]) {
    combined <- full_join(combined, results[[i]], by = "parameter")
  }

  # Compute weighted consensus (per-parameter weighting to avoid dilution)
  importance_cols <- grep("_importance$", names(combined), value = TRUE)

  # Track method availability for logging
  methods_available <- names(results)
  n_methods_total <- length(methods_available)

  # Compute consensus per parameter, only using methods with non-NA values
  # Also track which methods contributed and how many
  consensus_results <- lapply(seq_len(nrow(combined)), function(i) {
    weighted_sum <- 0
    weight_sum <- 0
    methods_used <- character(0)

    for (col in importance_cols) {
      method <- sub("_importance$", "", col)
      w <- if (method %in% names(weights)) weights[[method]] else 1
      val <- combined[[col]][i]

      # Only include methods that have non-NA values for this parameter
      if (!is.na(val)) {
        weighted_sum <- weighted_sum + w * val
        weight_sum <- weight_sum + w
        methods_used <- c(methods_used, method)
      }
    }

    n_methods_used <- length(methods_used)

    # Apply single-method penalty when only one method contributed
    # This makes the consensus more conservative when we lack corroboration
    if (n_methods_used == 1 && !is.null(single_method_penalty) && single_method_penalty < 1) {
      # Don't reduce the importance value, but apply penalty to threshold decision later
      # For now, we'll reduce the consensus value by the penalty factor
      consensus_val <- if (weight_sum > 0) {
        (weighted_sum / weight_sum) * single_method_penalty
      } else {
        NA_real_
      }
      single_method_applied <- TRUE
    } else {
      consensus_val <- if (weight_sum > 0) weighted_sum / weight_sum else NA_real_
      single_method_applied <- FALSE
    }

    list(
      consensus = consensus_val,
      n_methods = n_methods_used,
      methods = paste(methods_used, collapse = ", "),
      single_method_penalty_applied = single_method_applied
    )
  })

  combined$consensus_importance <- sapply(consensus_results, `[[`, "consensus")
  combined$n_methods_contributing <- sapply(consensus_results, `[[`, "n_methods")
  combined$methods_contributing <- sapply(consensus_results, `[[`, "methods")
  combined$single_method_penalty_applied <- sapply(consensus_results, `[[`, "single_method_penalty_applied")

  # Log method availability summary
  n_single_method <- sum(combined$n_methods_contributing == 1, na.rm = TRUE)
  if (verbose && n_single_method > 0) {
    cat(sprintf("  ⚠️  Single-method consensus: %d/%d parameters (penalty=%.1fx applied)\n",
                n_single_method, nrow(combined), single_method_penalty))
    single_method_params <- combined$parameter[combined$n_methods_contributing == 1]
    single_method_types <- combined$methods_contributing[combined$n_methods_contributing == 1]
    for (j in seq_along(single_method_params)) {
      cat(sprintf("      - %s: only %s\n", single_method_params[j], single_method_types[j]))
    }
  }

  # Rank by consensus
  combined <- combined %>%
    arrange(desc(consensus_importance)) %>%
    mutate(rank = row_number())

  # Add category
  combined$category <- case_when(
    combined$consensus_importance < 0.01 ~ "NEGLIGIBLE",
    combined$consensus_importance < 0.05 ~ "LOW",
    combined$consensus_importance < 0.15 ~ "MODERATE",
    TRUE ~ "HIGH"
  )

  # Add method agreement metadata as attribute
  method_agreement <- list(
    methods_available = methods_available,
    n_methods_total = n_methods_total,
    weights_used = weights[methods_available],
    single_method_penalty = single_method_penalty,
    n_params_single_method = n_single_method,
    n_params_total = nrow(combined)
  )
  attr(combined, "method_agreement") <- method_agreement

  class(combined) <- c("consensus_importance", class(combined))
  combined
}

#' Print method for ARD importance
#'
print.ard_importance <- function(x, ...) {
  cat("\n")
  cat("ARD Parameter Importance (GP Lengthscales)\n")
  cat("──────────────────────────────────────────\n")
  print(as.data.frame(x), row.names = FALSE)
  cat("\n")
  invisible(x)
}

#' Print method for local sensitivity
#'
print.local_sensitivity <- function(x, ...) {
  cat("\n")
  cat("Local Sensitivity Analysis (Gradients at Best Design)\n")
  cat("─────────────────────────────────────────────────────\n")
  print(as.data.frame(x), row.names = FALSE)
  cat("\n")
  invisible(x)
}

#' Print method for Sobol indices
#'
print.sobol_indices <- function(x, ...) {
  cat("\n")
  cat("Global Sensitivity Analysis (Sobol Indices)\n")
  cat("───────────────────────────────────────────\n")
  cat("S1 = First-order effect, ST = Total effect\n\n")
  print(as.data.frame(x), row.names = FALSE)
  cat("\n")
  invisible(x)
}

#' Print method for consensus importance
#'
print.consensus_importance <- function(x, ...) {
  cat("\n")
  cat("═══════════════════════════════════════════════════════════\n")
  cat("  Consensus Parameter Importance\n")
  cat("═══════════════════════════════════════════════════════════\n\n")
  print(as.data.frame(x), row.names = FALSE)
  cat("\n")
  invisible(x)
}
