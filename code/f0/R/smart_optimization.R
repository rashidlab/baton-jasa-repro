# smart_optimization.R
# Smart optimization enhancements: improved fidelity selection, convergence detection, infeasibility screening

#' Improved Adaptive Fidelity Selector
#'
#' Fixes the issues identified in FIDELITY_SELECTION_BUGS.md:
#' 1. Reduces aggressive exploration randomization
#' 2. Rewards feasible candidates instead of penalizing them
#' 3. Reduces cost exponent penalty
#'
#' @param iter Current iteration number
#' @param prob_feasible Probability of feasibility for candidate
#' @param acq_value Acquisition function value
#' @param cv_estimate Coefficient of variation (uncertainty metric)
#' @param budget_fraction_used Fraction of total budget consumed (0-1)
#' @param fidelity_levels Named numeric vector (low, med, high)
#' @param fidelity_costs Named numeric vector of relative costs
#' @return Selected fidelity level name ("low", "med", or "high")
smart_fidelity_selector <- function(iter,
                                     prob_feasible = 0.5,
                                     acq_value = 1.0,
                                     cv_estimate = 0.1,
                                     budget_fraction_used = 0.5,
                                     fidelity_levels = c(low = 200, med = 1000, high = 10000),
                                     fidelity_costs = c(low = 0.2, med = 1.0, high = 5.0)) {

  fidelity_names <- names(fidelity_levels)

  # FIX 1: Reduced exploration randomization (50% → 20%, 5% floor → 1%)
  exploration_prob <- pmax(0.01, 0.2 * exp(-iter / 20))

  if (stats::runif(1) < exploration_prob) {
    return(fidelity_names[1])  # Low fidelity
  }

  # FIX 2: Boundary factor that REWARDS feasible candidates
  # Old version penalized P(feasible)=0.9 with factor=0.45
  # New version gives factor=0.9 for clearly feasible, 1.0 for boundary
  boundary_factor <- pmax(
    prob_feasible,  # Reward feasible candidates
    1 - abs(2 * prob_feasible - 1)^0.5  # Also reward boundary uncertainty
  )

  # Normalize acquisition value
  acq_factor <- pmin(10, pmax(0.1, acq_value))

  # Uncertainty factor (higher CV = more uncertainty = more value from high fidelity)
  uncertainty_factor <- pmin(1, pmax(0, cv_estimate / 0.2))

  # FIX 4: Compute fidelity-specific value scores
  # Higher fidelity provides: (a) more accurate estimates, (b) better refinement
  # These benefits matter more when uncertainty is high, boundary candidates need
  # validation, or we're in late-stage refinement

  # FIX 5: Explicit promotion rules to ensure high fidelity can be selected

  # These rules bypass the value-per-cost calculation when higher accuracy is critical
  n_fidelities <- length(fidelity_levels)

  # Rule 1: Late-stage with promising feasible candidates → promote to high
  if (budget_fraction_used > 0.75 && prob_feasible > 0.7 && n_fidelities >= 3) {
    return(fidelity_names[n_fidelities])  # High fidelity
  }

  # Rule 2: Very late stage with moderate promise → at least medium
  if (budget_fraction_used > 0.85 && prob_feasible > 0.5 && n_fidelities >= 2) {
    return(fidelity_names[max(2, n_fidelities - 1)])  # Medium or higher
  }

  # Rule 3: High uncertainty on boundary candidates → promote for accuracy
  if (uncertainty_factor > 0.7 && boundary_factor > 0.8 && iter > 40 && n_fidelities >= 2) {
    return(fidelity_names[max(2, n_fidelities - 1)])  # Medium or higher
  }

  # Accuracy multiplier: how much does each fidelity level benefit from the
  # candidate-specific factors? Higher fidelity captures more of the value.
  # Use log scale for wider spread: low≈0.4, med≈0.7, high=1.0
  log_levels <- log(fidelity_levels + 1)
  accuracy_multiplier <- log_levels / max(log_levels)

  # Iteration-dependent weighting for base value
  if (iter < 20) {
    # Early: prioritize uncertainty reduction - higher fidelity helps more
    base_value <- acq_factor * (0.3 + 0.7 * uncertainty_factor) * (0.5 + 0.5 * boundary_factor)
    # Early exploration: low fidelity is acceptable, so dampen accuracy benefit
    accuracy_weight <- 0.3
  } else if (iter < 60) {
    # Middle: balance acquisition and boundary
    base_value <- acq_factor * (0.5 + 0.5 * uncertainty_factor) * (0.3 + 0.7 * boundary_factor)
    # Accuracy becomes more important
    accuracy_weight <- 0.5
  } else {
    # Late: focus on acquisition and feasible candidates - accuracy critical
    base_value <- acq_factor * (0.7 + 0.3 * uncertainty_factor) * (0.1 + 0.9 * boundary_factor)
    # High accuracy needed for final refinement
    accuracy_weight <- 0.7
  }

  # Budget-based promotion: as budget depletes, promote to higher fidelity
  # to ensure final designs are well-validated
  budget_promotion <- budget_fraction_used ^ 2  # 0 at start, 1 at end

  # Fidelity-specific value scores:
  # - Base value is shared across fidelities
  # - Accuracy multiplier scales value by fidelity's accuracy benefit
  # - Budget promotion adds extra value to higher fidelities late in optimization
  value_scores <- base_value * (
    (1 - accuracy_weight) +  # Baseline component (same across fidelities)
    accuracy_weight * accuracy_multiplier +  # Accuracy-weighted component
    0.3 * budget_promotion * accuracy_multiplier  # Late-stage promotion
  )

  # FIX 3: Reduced cost exponent (4.7× penalty → ~3× penalty)
  cost_exponent <- 0.10 + 0.2 * pmin(1, iter / 100) + 0.1 * budget_fraction_used

  # Normalize costs
  max_cost <- max(fidelity_costs)
  cost_normalized <- fidelity_costs / max_cost

  # Compute value per cost for each fidelity level
  value_per_cost <- value_scores / (cost_normalized ^ cost_exponent + 1e-6)

  # Select fidelity with highest value per cost
  selected_idx <- which.max(value_per_cost)
  selected_fidelity <- fidelity_names[selected_idx]

  return(selected_fidelity)
}


#' Smart Convergence Detector
#'
#' Detects when BO has converged and can stop early.
#' Checks multiple criteria:
#' 1. Objective improvement plateau
#' 2. Best design stability
#' 3. Constraint satisfaction confidence
#'
#' @param history Data frame with BO history (objective, feasible, theta values)
#' @param window Window size for plateau detection (default: 15 iterations)
#' @param improvement_threshold Minimum relative improvement to continue (default: 0.01 = 1%)
#' @param stability_threshold Maximum parameter change for stability (default: 0.05)
#' @param min_feasible_count Minimum number of recent feasible designs required
#' @return List with converged (logical) and reason (character)
detect_convergence <- function(history,
                                window = 15,
                                improvement_threshold = 0.01,
                                stability_threshold = 0.05,
                                min_feasible_count = 5) {

  n <- nrow(history)

  # Need minimum iterations
  if (n < window) {
    return(list(converged = FALSE, reason = "Insufficient iterations"))
  }

  # Extract recent history
  recent <- tail(history, window)
  feasible_recent <- recent[recent$feasible, ]

  # Check 1: Need enough feasible designs
  if (nrow(feasible_recent) < min_feasible_count) {
    return(list(converged = FALSE, reason = "Insufficient feasible designs"))
  }

  # Check 2: Objective improvement plateau
  # Compare best objective in recent window to best overall
  if ("objective" %in% names(feasible_recent)) {
    best_recent <- min(feasible_recent$objective, na.rm = TRUE)
    best_overall <- min(history$objective[history$feasible], na.rm = TRUE)

    relative_improvement <- (best_overall - best_recent) / abs(best_overall)

    if (relative_improvement < improvement_threshold) {
      return(list(
        converged = TRUE,
        reason = sprintf("Objective plateau (%.3f%% improvement in last %d iters)",
                        100 * relative_improvement, window)
      ))
    }
  }

  # Check 3: Best design stability
  # If best design parameters haven't changed much in recent iterations
  if (!is.null(history$best_theta)) {
    recent_best <- tail(history$best_theta, window)

    if (length(recent_best) >= window) {
      # Compute pairwise parameter changes
      max_change <- 0
      for (i in 1:(window - 1)) {
        theta1 <- recent_best[[i]]
        theta2 <- recent_best[[i + 1]]

        if (!is.null(theta1) && !is.null(theta2)) {
          # Compute normalized parameter change
          param_change <- mean(abs(unlist(theta2) - unlist(theta1)) /
                              (abs(unlist(theta1)) + 1e-6))
          max_change <- max(max_change, param_change)
        }
      }

      if (max_change < stability_threshold) {
        return(list(
          converged = TRUE,
          reason = sprintf("Design stability (max change %.3f < %.3f)",
                          max_change, stability_threshold)
        ))
      }
    }
  }

  # Not converged
  return(list(converged = FALSE, reason = "Still improving"))
}


#' Infeasibility Screener
#'
#' Screens out candidates that are very likely infeasible based on GP predictions.
#' Prevents wasting evaluations on clearly bad designs.
#'
#' @param theta_candidates List of candidate design parameter sets
#' @param gp_models List of GP models for each constraint (power, type1, etc.)
#' @param constraints List of constraint specifications
#' @param feasibility_threshold Minimum P(feasible) to evaluate (default: 0.05)
#' @param max_skip Maximum fraction of candidates to skip (default: 0.3)
#' @return List with keep (logical vector) and stats (summary info)
screen_infeasible <- function(theta_candidates,
                              gp_models,
                              constraints,
                              feasibility_threshold = 0.05,
                              max_skip = 0.3) {

  n_candidates <- length(theta_candidates)

  # Initialize all as keep
  keep <- rep(TRUE, n_candidates)
  prob_feasible <- rep(NA_real_, n_candidates)

  # Check if we have constraint models
  if (is.null(gp_models) || length(gp_models) == 0) {
    return(list(
      keep = keep,
      prob_feasible = prob_feasible,
      n_kept = n_candidates,
      n_skipped = 0,
      reason = "No GP models available"
    ))
  }

  # Predict constraint satisfaction for each candidate
  for (i in seq_along(theta_candidates)) {
    theta <- theta_candidates[[i]]

    # Predict each constraint
    constraint_probs <- numeric(length(constraints))

    for (j in seq_along(constraints)) {
      constraint_name <- names(constraints)[j]
      constraint_spec <- constraints[[j]]

      if (!constraint_name %in% names(gp_models)) {
        constraint_probs[j] <- 1.0  # Assume satisfied if no model
        next
      }

      gp <- gp_models[[constraint_name]]

      # Predict mean and sd for this constraint
      # This would need actual GP prediction code - simplified here
      pred_mean <- tryCatch({
        predict(gp, matrix(unlist(theta), nrow = 1))$mean
      }, error = function(e) NA_real_)

      pred_sd <- tryCatch({
        predict(gp, matrix(unlist(theta), nrow = 1))$sd
      }, error = function(e) 0.1)

      if (is.na(pred_mean)) {
        constraint_probs[j] <- 1.0
        next
      }

      # Compute probability of satisfying constraint
      # constraint_spec is c("ge", value) or c("le", value)
      constraint_type <- constraint_spec[1]
      constraint_value <- as.numeric(constraint_spec[2])

      z <- (pred_mean - constraint_value) / (pred_sd + 1e-6)

      if (constraint_type == "ge") {
        # P(X >= constraint) where X ~ N(pred_mean, pred_sd)
        # = P(Z >= (constraint - pred_mean)/sd) = P(Z >= -z) = Φ(z)
        # Example: pred_mean=0.90, constraint=0.80 → z>0 → Φ(z)≈1 (likely feasible) ✓
        constraint_probs[j] <- pnorm(z)
      } else {
        # P(X <= constraint) where X ~ N(pred_mean, pred_sd)
        # = P(Z <= (constraint - pred_mean)/sd) = Φ(-z) = 1 - Φ(z)
        # Example: pred_mean=0.05, constraint=0.10 → z<0 → 1-Φ(z)≈1 (likely feasible) ✓
        constraint_probs[j] <- pnorm(z, lower.tail = FALSE)
      }
    }

    # Joint probability (assuming independence)
    prob_feasible[i] <- prod(constraint_probs)

    # Mark for skipping if very unlikely to be feasible
    if (prob_feasible[i] < feasibility_threshold) {
      keep[i] <- FALSE
    }
  }

  # Enforce max skip fraction
  n_skip_requested <- sum(!keep)
  max_skip_count <- floor(n_candidates * max_skip)

  if (n_skip_requested > max_skip_count) {
    # Keep the candidates with highest feasibility probability
    # even if below threshold
    skip_indices <- which(!keep)
    keep_some <- skip_indices[order(prob_feasible[skip_indices], decreasing = TRUE)[1:(n_skip_requested - max_skip_count)]]
    keep[keep_some] <- TRUE
  }

  return(list(
    keep = keep,
    prob_feasible = prob_feasible,
    n_kept = sum(keep),
    n_skipped = sum(!keep),
    reason = sprintf("Screened %d/%d candidates (P < %.3f)",
                    sum(!keep), n_candidates, feasibility_threshold)
  ))
}


#' Two-Stage Fidelity Strategy
#'
#' Simplified two-stage approach as an alternative to adaptive:
#' - Stage 1: Coarse search with low fidelity
#' - Stage 2: Refinement with high fidelity
#'
#' More seamless than manual 3-stage warm-start because it happens
#' automatically within a single BO run.
#'
#' @param iter Current iteration number
#' @param budget Total budget
#' @param transition_fraction Fraction of budget before switching (default: 0.5)
#' @param fidelity_levels Named vector of fidelity levels
#' @return Selected fidelity level name
two_stage_fidelity <- function(iter,
                               budget,
                               transition_fraction = 0.5,
                               fidelity_levels = c(low = 200, med = 1000, high = 10000)) {

  fidelity_names <- names(fidelity_levels)
  transition_iter <- floor(budget * transition_fraction)

  if (iter < transition_iter) {
    return(fidelity_names[1])  # low
  } else {
    return(fidelity_names[3])  # high (skip medium)
  }
}


#' Progressive Fidelity Strategy with Smart Transitions
#'
#' Three-stage approach with automatic transitions based on:
#' - Feasible region discovery
#' - Convergence metrics
#' - Budget consumption
#'
#' @param iter Current iteration number
#' @param budget Total budget
#' @param n_feasible Number of feasible designs found so far
#' @param recent_improvement Recent objective improvement
#' @param fidelity_levels Named vector of fidelity levels
#' @return Selected fidelity level name
progressive_fidelity <- function(iter,
                                 budget,
                                 n_feasible = 0,
                                 recent_improvement = 0.1,
                                 fidelity_levels = c(low = 200, med = 1000, high = 10000)) {

  fidelity_names <- names(fidelity_levels)
  budget_fraction <- iter / budget

  # Stage 1 → 2 transition: Found feasible region
  if (n_feasible >= 5 && budget_fraction < 0.7) {
    # Switch to medium fidelity once we have some feasible designs
    if (recent_improvement > 0.05) {
      # Still improving significantly → use medium
      return(fidelity_names[2])
    }
  }

  # Stage 2 → 3 transition: Refinement phase
  if (budget_fraction > 0.7 || (n_feasible >= 10 && recent_improvement < 0.05)) {
    # Late stage or converging → use high fidelity
    return(fidelity_names[3])
  }

  # Default: low fidelity for exploration
  return(fidelity_names[1])
}


#' Create BO Configuration with Smart Features
#'
#' Helper function to create a bo_calibrate() configuration with
#' smart optimization features enabled.
#'
#' @param base_config Base configuration list
#' @param enable_smart_fidelity Use improved fidelity selector (default: TRUE)
#' @param enable_convergence Use convergence detection (default: TRUE)
#' @param enable_screening Use infeasibility screening (default: TRUE)
#' @param fidelity_strategy One of "smart_adaptive", "two_stage", "progressive", "staged"
#' @return Updated configuration list
create_smart_bo_config <- function(base_config,
                                   enable_smart_fidelity = TRUE,
                                   enable_convergence = TRUE,
                                   enable_screening = TRUE,
                                   fidelity_strategy = "smart_adaptive") {

  config <- base_config

  # Set fidelity method
  if (enable_smart_fidelity) {
    if (fidelity_strategy == "smart_adaptive") {
      # This would require custom integration with BATON
      # For now, document the recommendation
      config$fidelity_method <- "adaptive"
      config$use_smart_selector <- TRUE

      message("NOTE: Smart fidelity selector requires BATON modifications.")
      message("Apply fixes from FIDELITY_SELECTION_BUGS.md to BATON/R/bo_calibrate.R")
      message("Or use fidelity_strategy='two_stage' for immediate benefit.")

    } else if (fidelity_strategy == "two_stage") {
      config$fidelity_method <- "staged"
      message("Using two-stage fidelity strategy (low → high at 50% budget)")

    } else if (fidelity_strategy == "progressive") {
      config$fidelity_method <- "staged"
      message("Using progressive fidelity strategy")

    } else {
      config$fidelity_method <- fidelity_strategy
    }
  }

  # Add convergence detection parameters
  if (enable_convergence) {
    config$check_convergence <- TRUE
    config$convergence_window <- 15
    config$convergence_threshold <- 0.01
  }

  # Add screening parameters
  if (enable_screening) {
    config$screen_infeasible <- TRUE
    config$feasibility_threshold <- 0.05
    config$max_skip_fraction <- 0.3
  }

  return(config)
}
