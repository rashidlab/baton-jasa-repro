# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' warmstart_core.R
#' Core reusable three-stage warmstart function
#'
#' This module provides the main run_three_stage_warmstart() function that
#' executes a complete coarse → medium → tight progressive refinement workflow.

library(tidyverse)

# Load BATON package
library(BATON)

# Source helpers
source("R/warmstart_utils.R")
source("R/dimension_scaling.R")
source("R/scenario_configs.R")
source("R/dimension_reduction.R")

# Helper: null-coalescing operator (vector-safe)
`%||%` <- function(x, y) {
  if (is.null(x)) return(y)
  if (length(x) == 1 && is.na(x)) return(y)
  x
}

# Helper: safe rounding
safe_round <- function(x, digits = 1) {
  if (is.na(x) || is.null(x) || !is.numeric(x)) return(NA_real_)
  round(x, digits)
}

# Helper: normalize metrics from list to named vector
# Hybrid wrappers return list(power=..., type1=...) but downstream code
# expects a named vector c(power=..., type1=...). This converts lists to
# named vectors, dropping non-scalar elements like results_by_scenario.
normalize_metrics <- function(metrics) {
  if (is.null(metrics)) return(NULL)
  if (is.numeric(metrics) && !is.null(names(metrics))) return(metrics)
  if (is.list(metrics) && !is.data.frame(metrics)) {
    scalar_idx <- vapply(metrics, function(x) is.numeric(x) && length(x) == 1, logical(1))
    return(unlist(metrics[scalar_idx]))
  }
  metrics
}

# Helper: coalesce function
coalesce <- function(...) {

  args <- list(...)
  for (x in args) {
    if (!is.na(x) && !is.null(x)) return(x)
  }
  return(NA_real_)
}

#' Allocate total sample size across arms based on randomization probabilities
#'
#' Distributes total_n across arms according to randomization_probs.
#' Handles single-arm (returns total_n directly), equal allocation,
#' and unequal allocation (e.g., 2:1 randomization).
#'
#' @param total_n Total sample size for the entire trial
#' @param randomization_probs Named vector of randomization probabilities (must sum to 1).
#'   If NULL and arm_names has length 1, returns total_n as single-arm.
#'   If NULL and arm_names has length > 1, defaults to equal allocation.
#' @param arm_names Optional character vector of arm names. Used to determine
#'   number of arms and provide names for output if randomization_probs is NULL.
#' @return Named integer vector of per-arm sample sizes
#' @examples
#' # Single-arm: returns total_n directly
#' allocate_n_per_arm(60, NULL, "Experimental")  # c(Experimental = 60)
#'
#' # Two-arm equal (1:1): each arm gets half
#' allocate_n_per_arm(100, c(Doublet = 0.5, Triplet = 0.5))  # c(Doublet = 50, Triplet = 50)
#'
#' # Two-arm unequal (2:1): reference gets 2/3, experimental gets 1/3
#' allocate_n_per_arm(90, c(Control = 0.67, Treatment = 0.33))  # c(Control = 60, Treatment = 30)
#'
#' # Three-arm equal: each arm gets 1/3
#' allocate_n_per_arm(90, NULL, c("A", "B", "C"))  # c(A = 30, B = 30, C = 30)
allocate_n_per_arm <- function(total_n, randomization_probs = NULL, arm_names = NULL) {
  # Input validation
  if (is.null(total_n) || is.na(total_n) || !is.numeric(total_n) || total_n <= 0) {
    stop("total_n must be a positive number, got: ", total_n)
  }

  # Validate randomization_probs if provided
  if (!is.null(randomization_probs)) {
    if (!is.numeric(randomization_probs)) {
      stop("randomization_probs must be a numeric vector")
    }
    if (any(randomization_probs < 0) || any(randomization_probs > 1)) {
      stop("randomization_probs must be between 0 and 1")
    }
    prob_sum <- sum(randomization_probs)
    if (abs(prob_sum - 1.0) > 0.01) {
      stop(sprintf("randomization_probs must sum to 1.0, got: %.3f", prob_sum))
    }
  }

  # Handle single-arm case
  if (is.null(randomization_probs)) {
    if (is.null(arm_names) || length(arm_names) == 1) {
      # Single arm: total_n is the per-arm cap
      arm_name <- if (!is.null(arm_names)) arm_names[1] else "Experimental"
      return(setNames(as.integer(total_n), arm_name))
    }
    # Multi-arm with no probs: default to equal allocation
    n_arms <- length(arm_names)
    randomization_probs <- setNames(rep(1 / n_arms, n_arms), arm_names)
  }

  # Allocate by randomization probabilities
  per_arm <- as.integer(round(total_n * randomization_probs))
  names(per_arm) <- names(randomization_probs)
  per_arm
}

#' Validate top feasible designs at higher fidelity
#'
#' Re-evaluates the best feasible designs from Stage 1 at high fidelity to
#' determine if they truly satisfy constraints. This validation phase helps
#' decide whether to proceed with Stage 2/3 or return early with a validated design.
#'
#' @param wrapper Simulator wrapper function
#' @param history Stage 1 history tibble
#' @param objective Character: name of objective metric (e.g., "weighted_EN_N")
#' @param constraints List of constraint specifications
#' @param fidelity_levels Named vector of fidelity levels (e.g., c(low=500, med=2000, high=10000))
#' @param validation_fidelity Character: which fidelity to use for validation ("high" recommended)
#' Pareto-front selection of best validated design
#'
#' Among feasible designs whose validated objective is within 1*MCSE of the
#' best, prefer smaller N_max as a secondary criterion (or smaller E_0[N]
#' when N_max is itself the primary objective, e.g. minimax). Falls back to
#' arrange(validated_objective) when only one feasible design exists.
#'
#' MCSE is heuristic: 20/sqrt(R) for EN-based objectives (matches empirical
#' SD on per-arm enrollment), sqrt(0.25/R) for proportion objectives. For
#' deterministic objectives (e.g. integer N_max), MCSE=0 collapses the
#' equivalence class to exact ties.
#'
#' @param validated_df Tibble of validation results (must contain validated_feasible,
#'   validated_objective, validated_power, validated_type1, theta, metrics)
#' @param objective Character name of the BO objective
#' @param fidelity_levels Named vector of fidelity reps
#' @param validation_fidelity Character key into fidelity_levels
#' @param verbose Logical: print tie-break diagnostic
#'
#' @return List with theta, theta_id, objective, power, type1, fidelity, n_rep,
#'   metrics, and (if available) design_rank — same shape as the previous
#'   inline construction. Returns NULL if no feasible designs.
#' @keywords internal
pareto_front_select_best <- function(validated_df, objective, fidelity_levels,
                                      validation_fidelity, verbose = FALSE) {
  feasible_validated <- validated_df %>% dplyr::filter(validated_feasible)
  if (nrow(feasible_validated) == 0) return(NULL)

  best_obj <- min(feasible_validated$validated_objective, na.rm = TRUE)
  n_rep_val <- fidelity_levels[[validation_fidelity]]

  mcse_obj <- if (objective %in% c("EN_null","EN_alt","EN","weighted_EN_N")) {
    20 / sqrt(n_rep_val)
  } else if (objective %in% c("power","type1")) {
    sqrt(0.5 * 0.5 / n_rep_val)
  } else 0.0

  equiv_class <- feasible_validated %>%
    dplyr::filter(validated_objective <= best_obj + mcse_obj)

  if (nrow(equiv_class) > 1) {
    is_n_max_obj <- grepl("^total_n$|^n_max$|^N_max$", objective)
    sec_vals <- if (is_n_max_obj) {
      vapply(equiv_class$metrics, function(m) {
        as.numeric(m$EN_null %||% m$EN %||% Inf)
      }, numeric(1))
    } else {
      vapply(equiv_class$theta, function(t) {
        if (!is.list(t)) t <- as.list(t)  # named-vector theta (donor seeds)
        as.numeric(t$total_n %||% t$n_max %||% t$nmax %||% Inf)
      }, numeric(1))
    }
    equiv_class <- equiv_class[order(sec_vals), ]

    if (verbose) {
      cat(sprintf("Pareto tie-break: %d designs within %.4f MCSE of best %s=%.4f; ",
                  nrow(equiv_class), mcse_obj, objective, best_obj))
      cat(sprintf("selected secondary %s=%.2f (saved %.0f vs naive top-1)\n",
                  if (is_n_max_obj) "E_0[N]" else "N_max",
                  sec_vals[order(sec_vals)[1]],
                  max(sec_vals) - sec_vals[order(sec_vals)[1]]))
    }
  }

  best_row <- equiv_class %>% dplyr::slice(1)

  result <- list(
    theta = best_row$theta[[1]],
    theta_id = best_row$theta_id,
    objective = best_row$validated_objective,
    power = best_row$validated_power,
    type1 = best_row$validated_type1,
    fidelity = validation_fidelity,
    n_rep = n_rep_val,
    metrics = best_row$metrics[[1]]
  )
  if ("design_rank" %in% names(best_row)) {
    result$design_rank <- best_row$design_rank
  }
  result
}

#' @param k Integer: number of top designs to validate (default 10)
#' @param seed Integer: RNG seed
#' @param verbose Logical: print progress?
#'
#' @return List with:
#'   - validated_designs: tibble of validation results
#'   - n_validated: count that remained feasible
#'   - validation_rate: n_validated / k_actual
#'   - best_validated: list with theta, objective, metrics for best validated design (or NULL)
#'   - validation_history: tibble in history format for combining with main history
#'   - runtime_min: validation runtime in minutes
#'
validate_feasible_designs <- function(
    wrapper,
    history,
    objective,
    constraints,
    fidelity_levels,
    validation_fidelity = "high",
    k = 10,
    seed = 2025,
    verbose = TRUE,
    original_constraints = NULL
) {

  start_time <- Sys.time()

  # Get feasible designs, sorted by objective (lower is better)
  feasible <- history %>%
    dplyr::filter(feasible == TRUE) %>%
    dplyr::arrange(.data[[objective]])

  if (nrow(feasible) == 0) {
    if (verbose) cat("No feasible designs to validate\n")
    return(list(
      validated_designs = tibble::tibble(),
      n_validated = 0,
      validation_rate = NA_real_,
      best_validated = NULL,
      validation_history = tibble::tibble(),
      runtime_min = 0
    ))
  }

  # Take top K
  k_actual <- min(k, nrow(feasible))
  top_k <- utils::head(feasible, k_actual)

  if (verbose) {
    cat(sprintf("\n=== VALIDATION PHASE ===\n"))
    cat(sprintf("Validating top %d feasible designs at %s fidelity (%d reps)\n",
                k_actual, validation_fidelity, fidelity_levels[[validation_fidelity]]))
  }

  # For validation at high fidelity, use original constraints without buffer
  # The buffer is applied during search to account for MC noise at low fidelity,
  # but at high fidelity we should check against the true constraint values
  validation_constraints <- if (!is.null(original_constraints)) {
    if (verbose) {
      cat("Using original constraints (no buffer) for high-fidelity validation\n")
    }
    original_constraints
  } else {
    # Fall back to passed constraints (which may have buffer)
    constraints
  }

  # Build constraint table for feasibility checking
  constraint_tbl <- BATON:::parse_constraints(validation_constraints)

  # Re-evaluate each design
  validation_results <- list()
  validation_history_rows <- list()

  for (i in seq_len(k_actual)) {
    theta <- top_k$theta[[i]]
    original_obj <- top_k[[objective]][i]
    original_power <- top_k$power[i]
    original_type1 <- top_k$type1[i]

    # Call wrapper at validation fidelity
    eval_seed <- seed + 10000 + i  # Different seed from S1
    set.seed(eval_seed)

    result <- tryCatch({
      wrapper(theta, fidelity = validation_fidelity, seed = eval_seed)
    }, error = function(e) {
      if (verbose) cat(sprintf("  Design %d: ERROR - %s\n", i, e$message))
      NULL
    })

    if (is.null(result)) {
      next
    }

    # Extract metrics - handle both list with $metrics and direct named vector returns
    # CRITICAL: Always ensure metrics is a list to avoid "$ operator is invalid for atomic vectors"
    metrics <- if (is.list(result) && "metrics" %in% names(result)) {
      result$metrics
    } else if (is.list(result)) {
      result  # result is already a list of metrics
    } else if (is.numeric(result) && !is.null(names(result))) {
      as.list(result)  # Convert named vector to list
    } else if (is.numeric(result)) {
      # Atomic vector without names - create list with standard metric names
      warning("Wrapper returned unnamed numeric vector. Assuming standard metric order.")
      if (length(result) >= 2) {
        as.list(setNames(result[1:2], c("power", "type1")))
      } else {
        list(value = result)
      }
    } else {
      # Last resort: wrap in list
      warning("Unexpected result type from wrapper: ", class(result)[1])
      if (is.atomic(result)) as.list(result) else list(result = result)
    }
    variance <- attr(result, "variance", exact = TRUE)
    n_rep <- fidelity_levels[[validation_fidelity]]

    # Check feasibility against constraints
    is_feasible <- BATON:::is_feasible(metrics, constraint_tbl)
    validated_obj <- metrics[[objective]]

    validation_results[[i]] <- tibble::tibble(
      design_rank = i,
      theta_id = top_k$theta_id[i],
      original_objective = original_obj,
      validated_objective = validated_obj,
      original_power = original_power,
      original_type1 = original_type1,
      validated_power = metrics$power,
      validated_type1 = metrics$type1,
      original_feasible = TRUE,
      validated_feasible = is_feasible,
      fidelity = validation_fidelity,
      n_rep = n_rep,
      theta = list(theta),
      metrics = list(metrics)  # Store full metrics for later use
    )

    # Build history row for combining with main history
    # Note: unit_x is not meaningful for validation rows (different bounds context)
    # We use NULL as placeholder since validation history is primarily for diagnostics
    validation_history_rows[[i]] <- tibble::tibble(
      iter = -1L,  # Mark as validation phase
      eval_id = 10000L + i,  # High eval_id to distinguish
      theta = list(theta),
      unit_x = list(NULL),  # Not meaningful for validation rows
      theta_id = top_k$theta_id[i],
      fidelity = validation_fidelity,
      n_rep = as.integer(n_rep),
      metrics = list(metrics),
      variance = list(variance),
      objective = validated_obj,
      feasible = is_feasible,
      prob_feas = NA_real_,
      cv_estimate = NA_real_,
      acq_score = NA_real_,
      power = metrics$power,
      type1 = metrics$type1,
      stage = "validation"
    )

    if (verbose) {
      status <- if (is_feasible) "[VALIDATED]" else "[FAILED]"
      power_change <- metrics$power - original_power
      type1_change <- metrics$type1 - original_type1
      cat(sprintf("  Design %d: %s=%.1f->%.1f, power=%.3f%+.3f, type1=%.3f%+.3f %s\n",
                  i, objective, original_obj, validated_obj,
                  metrics$power, power_change,
                  metrics$type1, type1_change,
                  status))
    }
  }

  # Combine results
  validated_df <- dplyr::bind_rows(validation_results)
  validation_history <- dplyr::bind_rows(validation_history_rows)

  if (nrow(validated_df) == 0) {
    if (verbose) cat("All validation evaluations failed\n")
    return(list(
      validated_designs = tibble::tibble(),
      n_validated = 0,
      validation_rate = 0,
      best_validated = NULL,
      validation_history = tibble::tibble(),
      runtime_min = as.numeric(difftime(Sys.time(), start_time, units = "mins"))
    ))
  }

  n_validated <- sum(validated_df$validated_feasible, na.rm = TRUE)
  validation_rate <- n_validated / k_actual

  # Get best validated design (Pareto-front selection within 1*MCSE on objective)
  best_validated <- pareto_front_select_best(
    validated_df, objective, fidelity_levels, validation_fidelity, verbose = verbose
  )

  runtime <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))

  if (verbose) {
    cat(sprintf("\nValidation complete: %d/%d (%.0f%%) validated\n",
                n_validated, k_actual, 100 * validation_rate))
    if (n_validated > 0) {
      cat(sprintf("Best validated design: %s=%.1f (power=%.3f, type1=%.3f)\n",
                  objective, best_validated$objective,
                  best_validated$power, best_validated$type1))
    }
    cat(sprintf("Runtime: %.1f min\n", runtime))
  }

  list(
    validated_designs = validated_df,
    n_validated = n_validated,
    validation_rate = validation_rate,
    best_validated = best_validated,
    validation_history = validation_history,
    runtime_min = runtime
  )
}

#' Validate top feasible designs using adaptive tiered strategy
#'
#' Implements a cost-efficient tiered validation approach:
#' - Tier 1: Validate top 3 designs (always run)
#' - Tier 2: Validate designs 4-5 (triggered if failures in Tier 1)
#'
#' With BPM incumbent method, GP smoothing makes top-5 ranking reliable.
#' This reduces high-fidelity evaluations from 5 to potentially 3 when
#' top designs validate successfully, while maintaining robustness through
#' fallback tier when failures occur.
#'
#' @param wrapper Simulator wrapper function
#' @param history History tibble containing feasible designs
#' @param objective Character: name of objective metric
#' @param constraints List of constraint specifications
#' @param fidelity_levels Named vector of fidelity levels
#' @param validation_fidelity Character: which fidelity to use ("high" recommended)
#' @param tier_sizes Integer vector: designs per tier (default c(3, 2))
#' @param min_validated_to_stop Integer: minimum validated needed to stop early (default 2)
#' @param seed Integer: RNG seed
#' @param verbose Logical: print progress?
#' @param original_constraints Original constraints without buffer (for high-fidelity check)
#'
#' @return List with:
#'   - validated_designs: tibble of all validation results
#'   - n_validated: total count that remained feasible
#'   - validation_rate: n_validated / total evaluated
#'   - best_validated: list with theta, objective, metrics for best validated design
#'   - validation_history: tibble in history format
#'   - runtime_min: validation runtime in minutes
#'   - tiers_evaluated: number of tiers that were evaluated
#'   - tier_results: list of per-tier results for diagnostics
#'
validate_feasible_designs_adaptive <- function(
    wrapper,
    history,
    objective,
    constraints,
    fidelity_levels,
    validation_fidelity = "high",
    tier_sizes = c(3, 2),  # Tier 1: top 3, Tier 2: 4-5 (BPM makes top-5 reliable)
    min_validated_to_stop = 2,
    seed = 2025,
    verbose = TRUE,
    original_constraints = NULL
) {

  start_time <- Sys.time()

  # Get feasible designs, sorted by objective (lower is better)
  feasible <- history %>%
    dplyr::filter(feasible == TRUE) %>%
    dplyr::arrange(.data[[objective]])

  if (nrow(feasible) == 0) {
    if (verbose) cat("No feasible designs to validate\n")
    return(list(
      validated_designs = tibble::tibble(),
      n_validated = 0,
      validation_rate = NA_real_,
      best_validated = NULL,
      validation_history = tibble::tibble(),
      runtime_min = 0,
      tiers_evaluated = 0,
      tier_results = list()
    ))
  }

  # Calculate tier boundaries
  n_feasible <- nrow(feasible)
  tier_ends <- cumsum(tier_sizes)
  n_tiers <- length(tier_sizes)

  # Build constraint table for feasibility checking
  validation_constraints <- if (!is.null(original_constraints)) {
    if (verbose) {
      cat("Using original constraints (no buffer) for high-fidelity validation\n")
    }
    original_constraints
  } else {
    constraints
  }
  constraint_tbl <- BATON:::parse_constraints(validation_constraints)

  # Storage for all results
  all_validation_results <- list()
  all_validation_history <- list()
  tier_summaries <- list()
  total_evaluated <- 0
  total_validated <- 0

  if (verbose) {
    cat(sprintf("\n=== ADAPTIVE VALIDATION PHASE ===\n"))
    # Build dynamic tier description for any number of tiers
    tier_desc <- paste(sprintf("Tier %d (%d)", seq_along(tier_sizes), tier_sizes), collapse = " → ")
    cat(sprintf("Strategy: %s\n", tier_desc))
    cat(sprintf("Early stop: when %d+ validated and all tier passes\n", min_validated_to_stop))
    cat(sprintf("Validation fidelity: %s (%d reps)\n\n",
                validation_fidelity, fidelity_levels[[validation_fidelity]]))
  }

  # Process each tier
  for (tier in seq_len(n_tiers)) {
    # Calculate ranks for this tier
    tier_start <- if (tier == 1) 1 else tier_ends[tier - 1] + 1
    tier_end <- min(tier_ends[tier], n_feasible)

    if (tier_start > n_feasible) {
      if (verbose) cat(sprintf("Tier %d: No more designs to validate\n", tier))
      break
    }

    tier_designs <- feasible[tier_start:tier_end, ]
    tier_size_actual <- nrow(tier_designs)

    if (verbose) {
      cat(sprintf("--- Tier %d: Validating designs ranked %d-%d (%d designs) ---\n",
                  tier, tier_start, tier_end, tier_size_actual))
    }

    tier_validated <- 0
    tier_failed <- 0

    for (i in seq_len(tier_size_actual)) {
      global_rank <- tier_start + i - 1
      theta <- tier_designs$theta[[i]]
      # Donor-seed thetas (from prepare_initial_history/normalize_history) are
      # stored as named numeric vectors, not lists; bo_calibrate's own
      # evaluations are lists. Coerce so the wrapper call and the stored
      # validated_df$theta (read with t$field in pareto_front_select_best) work
      # uniformly. Surfaces only when donor seeds rank top (early-stop seamless).
      if (!is.list(theta)) theta <- as.list(theta)
      original_obj <- tier_designs[[objective]][i]
      original_power <- tier_designs$power[i]
      original_type1 <- tier_designs$type1[i]

      # Call wrapper at validation fidelity
      eval_seed <- seed + 10000 + global_rank
      set.seed(eval_seed)

      result <- tryCatch({
        wrapper(theta, fidelity = validation_fidelity, seed = eval_seed)
      }, error = function(e) {
        if (verbose) cat(sprintf("  Rank %d: ERROR - %s\n", global_rank, e$message))
        NULL
      })

      # Count ALL attempted evaluations (including errors) for accurate validation rate
      total_evaluated <- total_evaluated + 1

      if (is.null(result)) {
        tier_failed <- tier_failed + 1
        next
      }

      # Extract metrics - CRITICAL: Always ensure metrics is a list to avoid "$ operator is invalid for atomic vectors"
      metrics <- if (is.list(result) && "metrics" %in% names(result)) {
        result$metrics
      } else if (is.list(result)) {
        result
      } else if (is.numeric(result) && !is.null(names(result))) {
        as.list(result)
      } else if (is.numeric(result)) {
        # Atomic vector without names - create list with standard metric names
        warning("Wrapper returned unnamed numeric vector. Assuming standard metric order.")
        if (length(result) >= 2) {
          as.list(setNames(result[1:2], c("power", "type1")))
        } else {
          list(value = result)
        }
      } else {
        # Last resort: wrap in list
        warning("Unexpected result type from wrapper: ", class(result)[1])
        if (is.atomic(result)) as.list(result) else list(result = result)
      }
      variance <- attr(result, "variance", exact = TRUE)
      n_rep <- fidelity_levels[[validation_fidelity]]

      # Check feasibility
      is_feasible <- BATON:::is_feasible(metrics, constraint_tbl)
      validated_obj <- metrics[[objective]]

      if (is_feasible) {
        tier_validated <- tier_validated + 1
        total_validated <- total_validated + 1
      } else {
        tier_failed <- tier_failed + 1
      }

      # Store result
      all_validation_results[[length(all_validation_results) + 1]] <- tibble::tibble(
        design_rank = global_rank,
        theta_id = tier_designs$theta_id[i],
        original_objective = original_obj,
        validated_objective = validated_obj,
        original_power = original_power,
        original_type1 = original_type1,
        validated_power = metrics$power,
        validated_type1 = metrics$type1,
        original_feasible = TRUE,
        validated_feasible = is_feasible,
        fidelity = validation_fidelity,
        n_rep = n_rep,
        tier = tier,
        theta = list(theta),
        metrics = list(metrics)
      )

      # Build history row
      all_validation_history[[length(all_validation_history) + 1]] <- tibble::tibble(
        iter = -1L,
        eval_id = 10000L + global_rank,
        theta = list(theta),
        unit_x = list(NULL),
        theta_id = tier_designs$theta_id[i],
        fidelity = validation_fidelity,
        n_rep = as.integer(n_rep),
        metrics = list(metrics),
        variance = list(variance),
        objective = validated_obj,
        feasible = is_feasible,
        prob_feas = NA_real_,
        cv_estimate = NA_real_,
        acq_score = NA_real_,
        power = metrics$power,
        type1 = metrics$type1,
        stage = "validation"
      )

      if (verbose) {
        status <- if (is_feasible) "[VALIDATED]" else "[FAILED]"
        power_change <- metrics$power - original_power
        type1_change <- metrics$type1 - original_type1
        cat(sprintf("  Rank %d: %s=%.1f->%.1f, power=%.3f%+.3f, type1=%.3f%+.3f %s\n",
                    global_rank, objective, original_obj, validated_obj,
                    metrics$power, power_change,
                    metrics$type1, type1_change,
                    status))
      }
    }

    # Store tier summary
    tier_summaries[[tier]] <- list(
      tier = tier,
      ranks = c(tier_start, tier_end),
      evaluated = tier_size_actual,
      validated = tier_validated,
      failed = tier_failed,
      validation_rate = tier_validated / tier_size_actual
    )

    if (verbose) {
      cat(sprintf("Tier %d result: %d/%d validated (%.0f%%)\n\n",
                  tier, tier_validated, tier_size_actual,
                  100 * tier_validated / tier_size_actual))
    }

    # Decision: continue to next tier?
    # Stop if: all designs in this tier validated AND we have enough total validated
    if (tier_failed == 0 && total_validated >= min_validated_to_stop) {
      if (verbose) {
        cat(sprintf("Early stopping: All Tier %d designs validated, %d total validated >= %d minimum\n",
                    tier, total_validated, min_validated_to_stop))
      }
      break
    }

    # Continue to next tier if there were failures
    if (tier_failed > 0 && tier < n_tiers) {
      if (verbose) {
        cat(sprintf("Proceeding to Tier %d due to %d failure(s) in Tier %d\n",
                    tier + 1, tier_failed, tier))
      }
    }
  }

  # Combine results
  validated_df <- dplyr::bind_rows(all_validation_results)
  validation_history <- dplyr::bind_rows(all_validation_history)
  tiers_evaluated <- length(tier_summaries)

  if (nrow(validated_df) == 0) {
    if (verbose) cat("All validation evaluations failed\n")
    return(list(
      validated_designs = tibble::tibble(),
      n_validated = 0,
      validation_rate = 0,
      best_validated = NULL,
      validation_history = tibble::tibble(),
      runtime_min = as.numeric(difftime(Sys.time(), start_time, units = "mins")),
      tiers_evaluated = tiers_evaluated,
      tier_results = tier_summaries
    ))
  }

  validation_rate <- total_validated / total_evaluated

  # Get best validated design (Pareto-front selection within 1*MCSE on objective;
  # within MCSE-equivalent class, prefer smaller N_max -- or smaller E_0[N] when
  # N_max IS the primary objective, e.g. minimax)
  best_validated <- pareto_front_select_best(
    validated_df, objective, fidelity_levels, validation_fidelity, verbose = verbose
  )

  runtime <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))

  if (verbose) {
    cat(sprintf("\n=== ADAPTIVE VALIDATION SUMMARY ===\n"))
    cat(sprintf("Tiers evaluated: %d of %d\n", tiers_evaluated, n_tiers))
    cat(sprintf("Total evaluated: %d designs\n", total_evaluated))
    cat(sprintf("Total validated: %d (%.0f%%)\n", total_validated, 100 * validation_rate))
    if (total_validated > 0) {
      cat(sprintf("Best validated: rank %d, %s=%.1f (power=%.3f, type1=%.3f)\n",
                  best_validated$design_rank, objective, best_validated$objective,
                  best_validated$power, best_validated$type1))
    }
    cat(sprintf("Evaluations saved: %d (vs full validation of %d)\n",
                sum(tier_sizes) - total_evaluated, sum(tier_sizes)))
    cat(sprintf("Runtime: %.1f min\n", runtime))
  }

  list(
    validated_designs = validated_df,
    n_validated = total_validated,
    validation_rate = validation_rate,
    best_validated = best_validated,
    validation_history = validation_history,
    runtime_min = runtime,
    tiers_evaluated = tiers_evaluated,
    tier_results = tier_summaries
  )
}

#' Run high-fidelity verification with percentile capture
#'
#' Runs verification simulations and captures sample size percentiles when
#' evolveTrial supports the return_percentiles parameter. When scenario_config
#' is provided, calls evolveTrial directly to capture exact percentiles.
#'
#' @param wrapper Simulation wrapper function
#' @param theta Design parameters to verify
#' @param fidelity Fidelity level ("high" recommended)
#' @param seed Random seed for reproducibility
#' @param verbose Print progress messages
#' @param scenario_config Optional scenario configuration (row from CSV) enabling
#'   direct evolveTrial calls with return_percentiles=TRUE for exact percentile capture
#' @param fidelity_levels Named vector of fidelity levels (e.g., c(low=500, med=2000, high=10000))
#'
#' @return List with:
#'   - metrics: Named vector of operating characteristics
#'   - percentiles: List with N_null, N_alt (each a 6-element vector: min, 25th, median, 75th, 90th, max)
#'   - percentile_probs: The probability values (0, 0.25, 0.5, 0.75, 0.9, 1.0)
run_verification_with_percentiles <- function(wrapper, theta, fidelity = "high",
                                              seed = 2025, verbose = TRUE,
                                              scenario_config = NULL,
                                              fidelity_levels = NULL) {

  # First run the standard wrapper to get aggregate metrics
  metrics <- tryCatch(
    wrapper(as.list(theta), fidelity = fidelity, seed = seed),
    error = function(e) {
      if (verbose) cat("⚠️  Verification failed:", e$message, "\n")
      NULL
    }
  )

  if (is.null(metrics)) {
    return(list(metrics = NULL, percentiles = NULL, percentile_probs = NULL))
  }

  # Normalize list metrics (from hybrid wrappers) to named vector

  metrics <- normalize_metrics(metrics)

  # Check if evolveTrial supports return_percentiles
  # Note: The return_percentiles parameter is exposed via run_scenarios(), not run_simulation_pure()
  percentiles <- NULL
  percentile_probs <- c(0, 0.25, 0.5, 0.75, 0.9, 1.0)

  supports_percentiles <- tryCatch({
    # Check run_scenarios first (primary function that exposes return_percentiles)
    has_in_run_scenarios <- "return_percentiles" %in% names(formals(evolveTrial::run_scenarios))
    # Also check run_simulation_pure as fallback
    has_in_run_simulation <- "return_percentiles" %in% names(formals(evolveTrial::run_simulation_pure))
    has_in_run_scenarios || has_in_run_simulation
  }, error = function(e) FALSE)

  if (supports_percentiles && !is.null(scenario_config)) {
    if (verbose) cat("Capturing exact sample size percentiles via evolveTrial...\n")

    # Direct evolveTrial call with return_percentiles = TRUE
    percentiles <- tryCatch({
      capture_percentiles_direct(
        theta = theta,
        scenario_config = scenario_config,
        fidelity = fidelity,
        fidelity_levels = fidelity_levels,
        seed = seed,
        verbose = verbose
      )
    }, error = function(e) {
      if (verbose) cat("Could not capture percentiles:", e$message, "\n")
      NULL
    })

    if (!is.null(percentiles) && verbose) {
      cat("✓ Captured exact percentiles for sample size distribution\n")
    }

  } else if (supports_percentiles) {
    if (verbose) {
      cat("Note: Percentile capture available but scenario_config not provided.\n")
      cat("      Pass scenario_config to run_three_stage_warmstart() for exact percentiles.\n")
    }
    # Return NA placeholders
    percentiles <- list(
      N_null = rep(NA_real_, 6),
      N_alt = rep(NA_real_, 6),
      EN_null = rep(NA_real_, 6),
      EN_alt = rep(NA_real_, 6)
    )
  }

  list(
    metrics = metrics,
    percentiles = percentiles,
    percentile_probs = percentile_probs
  )
}

#' Capture percentiles directly from evolveTrial
#'
#' Internal helper that calls evolveTrial::run_scenarios with return_percentiles=TRUE
#' to get exact sample size distribution percentiles.
#'
#' @param theta Design parameters
#' @param scenario_config Scenario configuration (row from CSV)
#' @param fidelity Fidelity level
#' @param fidelity_levels Named vector of fidelity levels
#' @param seed Random seed
#' @param verbose Print progress
#' @return List with N_null, N_alt, EN_null, EN_alt percentile vectors
capture_percentiles_direct <- function(theta, scenario_config, fidelity = "high",
                                       fidelity_levels = NULL, seed = 2025,
                                       verbose = TRUE) {

  # Get number of simulations from fidelity level
  num_sims <- if (!is.null(fidelity_levels) && fidelity %in% names(fidelity_levels)) {
    as.integer(fidelity_levels[[fidelity]])
  } else {
    # Default fidelity mapping
    switch(fidelity,
           low = 1000L,
           med = 2000L,
           high = 5000L,
           5000L)
  }

  # Build base evolveTrial arguments from scenario_config and theta
  # This mirrors the logic in verification_helpers.R
  theta_list <- as.list(theta)

  # Determine trial type from scenario_config
  trial_type <- scenario_config$trial_type %||% "single_arm"

  if (trial_type == "single_arm") {
    percentiles <- capture_percentiles_singlearm(theta_list, scenario_config, num_sims, seed, verbose)
  } else if (trial_type == "hybrid") {
    if (verbose) cat("Note: Percentile capture not yet supported for hybrid trials; skipping.\n")
    percentiles <- NULL
  } else {
    percentiles <- capture_percentiles_multiarm(theta_list, scenario_config, num_sims, seed, verbose)
  }

  percentiles
}

#' Capture percentiles for single-arm trial
#' @noRd
capture_percentiles_singlearm <- function(theta, scenario_config, num_sims, seed, verbose) {

  # Get scenario parameters (all should come from scenario_config)
  null_median <- scenario_config$null_median %||% scenario_config$historical_median
  alt_median <- scenario_config$median_true %||% scenario_config$alt_median
  fu_time <- scenario_config$fu_time
  accrual_rate <- scenario_config$accrual_rate

  # CRITICAL: Use SAME defaults as warmstart_wrappers.R::create_singlearm_wrapper_from_row()

  # See lines 145-183 of R/warmstart_wrappers.R for authoritative settings.
  # The wrapper uses cohort_size=1L, min_patients_for_analysis=0, min_events_hc=0, etc.
  # to enable more aggressive adaptive stopping, so we must match these exactly.
  cohort_size <- scenario_config$cohort_size %||% 1L  # Wrapper uses 1, not 5
  min_patients <- scenario_config$min_patients_for_analysis %||% 0  # Wrapper uses 0, not 10
  num_posterior_draws <- scenario_config$num_posterior_draws %||% 5000  # Wrapper uses 5000
  num_posterior_draws_pred <- scenario_config$num_posterior_draws_pred %||% 1000  # Wrapper uses 1000
  min_follow_up_final <- scenario_config$min_follow_up_at_final %||% 0  # Wrapper uses 0
  min_median_followup <- scenario_config$min_median_followup_hc %||% 0  # Wrapper uses 0
  weibull_shape <- scenario_config$weibull_shape %||% 1.0

  # Validate required scenario parameters

  if (is.null(null_median)) stop("scenario_config must specify null_median or historical_median")
  if (is.null(alt_median)) stop("scenario_config must specify median_true or alt_median")
  if (is.null(fu_time)) stop("scenario_config must specify fu_time")
  if (is.null(accrual_rate)) stop("scenario_config must specify accrual_rate")

  # Get design parameters from theta (all should come from theta)
  max_n <- theta$total_n %||% theta$nmax
  eff_thresh <- theta$eff
  fut_thresh <- theta$fut
  min_events <- theta$ev
  beat <- theta$beat
  # NOTE (2025-12-09): min_pt removed from calibration - always 0
  # Person-time gates were tied to fu_time, making early stopping impossible with fu_time=120
  margin <- theta$margin
  n_intervals <- theta$n_intervals %||% 8
  prior_strength <- theta$prior_strength %||% 0.40

  # Validate required theta parameters
  if (is.null(max_n)) stop("theta must specify total_n or nmax")
  if (is.null(eff_thresh)) stop("theta must specify eff (efficacy threshold)")
  if (is.null(fut_thresh)) stop("theta must specify fut (futility threshold)")
  if (is.null(min_events)) stop("theta must specify ev (minimum events)")
  if (is.null(beat)) stop("theta must specify beat (interim calendar beat)")
  if (is.null(margin)) stop("theta must specify margin (success margin)")

  # Build base arguments matching warmstart_wrappers.R::create_singlearm_wrapper_from_row()
  # See lines 117-197 of R/warmstart_wrappers.R for authoritative settings.
  base_args <- list(
    # Arm configuration (matches wrapper lines 125-132)
    arm_names = "Experimental",
    reference_arm_name = NULL,  # Wrapper uses NULL for single-arm
    compare_arms_option = FALSE,
    weibull_shape_true_arms = c(Experimental = weibull_shape),
    null_median_arms = c(Experimental = null_median),
    # Futility margin: stop if Pr(median < null_median + margin | data) >= p_F
    # Following Qing, Thall & Yuan (2023) piecewise exponential design
    futility_median_arms = c(Experimental = null_median + margin),

    # Time intervals (matches wrapper lines 134-138)
    interval_cutpoints_sim = seq(0, fu_time, length.out = as.integer(n_intervals) + 1),
    max_follow_up_sim = fu_time,
    censor_max_time_sim = fu_time,

    # Priors (matches wrapper lines 140-142)
    prior_alpha_params_model = rep(prior_strength, as.integer(n_intervals)),
    prior_beta_params_model = rep(prior_strength, as.integer(n_intervals)),
    num_posterior_draws = as.integer(num_posterior_draws),

    # Sample size & accrual (matches wrapper lines 144-150)
    cohort_size_per_arm = c(Experimental = as.integer(cohort_size)),  # Now correctly uses 1
    max_total_patients_per_arm = c(Experimental = as.integer(max_n)),
    min_patients_per_arm = 10,  # Matches wrapper
    min_patients_for_analysis = as.integer(min_patients),  # Now correctly uses 0
    overall_accrual_rate = accrual_rate,
    randomization_probs = c(Experimental = 1.0),

    # Stopping rules (matches wrapper lines 152-169)
    efficacy_stopping_rule_hc = TRUE,
    efficacy_threshold_hc_prob = c(Experimental = eff_thresh),  # Wrapper uses named vector
    futility_threshold_hc_prob = c(Experimental = fut_thresh),
    futility_stopping_rule_hc = TRUE,
    enable_efficacy_stopping = TRUE,
    enable_futility_stopping = TRUE,
    efficacy_stopping_rule_vs_ref = FALSE,
    futility_stopping_rule_vs_ref = FALSE,
    # NOTE: efficacy_margin_median removed — SA margin now routed through
    # futility_median_arms above (= null_median + margin).

    # Information gates (matches wrapper lines 176-183)
    # NOTE (2025-12-09): min_person_time_frac removed - always 0
    min_events_hc = 0,  # Wrapper uses 0, not theta$ev
    min_median_followup_hc = 0,  # Wrapper uses 0
    interim_calendar_beat = beat,
    min_events_per_arm = min_events,  # theta$ev goes here instead
    min_median_followup_per_arm = 3,
    min_person_time_frac_per_arm = 0,  # Disabled - use min_events instead
    min_follow_up_at_final = as.integer(min_follow_up_final),

    # Predictive probabilities (matches wrapper lines 185-194)
    pred_success_pp_threshold_hc = 0.90,  # Wrapper uses 0.90, not 1
    pred_futility_pp_threshold_hc = 0.20,  # Wrapper uses 0.20, not 0
    num_posterior_draws_pred = as.integer(num_posterior_draws_pred),
    predictive_fast = FALSE,
    median_pfs_success_threshold_arms = c(Experimental = null_median),
    # Futility margin applied to predictive probability threshold too
    median_pfs_futility_threshold_arms = c(Experimental = null_median + margin),

    # Execution settings
    parallel_replicates = TRUE,
    num_workers = NULL,
    cluster_type = "PSOCK",
    diagnostics = FALSE,
    num_simulations = num_sims
  )

  # Create null and alternative scenarios
  scenarios <- list(
    list(
      weibull_shape_true_arms = c(Experimental = weibull_shape),
      weibull_median_true_arms = c(Experimental = null_median),
      null_median_arms = c(Experimental = null_median)
    ),
    list(
      weibull_shape_true_arms = c(Experimental = weibull_shape),
      weibull_median_true_arms = c(Experimental = alt_median),
      null_median_arms = c(Experimental = null_median)
    )
  )

  # Run with percentile capture
  result <- evolveTrial::run_scenarios(
    base_args,
    scenarios,
    parallel = FALSE,
    seed = seed,
    return_percentiles = TRUE,
    percentile_probs = c(0, 0.25, 0.5, 0.75, 0.9, 1.0)
  )

  # Extract percentiles
  # result$percentiles is a list with one element per scenario
  # Each element has $N with per-arm percentiles
  pctl_null <- result$percentiles[[1]]$N$Experimental
  pctl_alt <- result$percentiles[[2]]$N$Experimental

  # Extract summary for EN values (scalars, not percentiles)
  summary_df <- as.data.frame(result$summary)
  en_null <- summary_df[summary_df$scenario == 1, "Exp_N"]
  en_alt <- summary_df[summary_df$scenario == 2, "Exp_N"]

  # NOTE: EN (expected sample size) is a summary statistic, NOT a distribution.
  # Each replicate has a single N, so we can compute N percentiles.
  # But EN is the mean across replicates - there's only one EN value per scenario.
  # Store EN as rep(NA, 6) so the Quarto docs display "N/A" in the percentile table,
  # and store the actual EN scalar separately for summary reporting.
  list(
    N_null = pctl_null,
    N_alt = pctl_alt,
    EN_null = rep(NA_real_, 6),  # NA vector for percentile table compatibility
    EN_alt = rep(NA_real_, 6),   # NA vector for percentile table compatibility
    EN_null_mean = en_null,      # Scalar mean for summary reporting
    EN_alt_mean = en_alt         # Scalar mean for summary reporting
  )
}

#' Capture percentiles for multi-arm trial
#' @noRd
capture_percentiles_multiarm <- function(theta, scenario_config, num_sims, seed, verbose) {

  # Get scenario parameters (all should come from scenario_config)
  ref_median <- scenario_config$ref_median
  exp_median_null <- ref_median  # Under null, experimental = reference
  exp_median_alt <- scenario_config$exp_median %||% scenario_config$median_true
  fu_time <- scenario_config$fu_time
  accrual_rate <- scenario_config$accrual_rate
  weibull_shape <- scenario_config$weibull_shape %||% 1.3
  ref_arm_name <- scenario_config$ref_arm_name %||% "Doublet"
  exp_arm_name <- scenario_config$exp_arm_name %||% "Triplet"

  # CRITICAL: Use SAME defaults as warmstart_wrappers.R::create_multiarm_wrapper_from_row()
  # See lines 331-412 of R/warmstart_wrappers.R for authoritative settings.
  cohort_size <- scenario_config$cohort_size %||% 1L  # Wrapper uses 1L (line 358)
  min_patients <- scenario_config$min_patients_for_analysis %||% 10  # Wrapper uses 10 (line 363)
  num_posterior_draws <- scenario_config$num_posterior_draws %||% 800  # Wrapper uses 800 (line 355)
  num_posterior_draws_pred <- scenario_config$num_posterior_draws_pred %||% 400  # Wrapper uses 400 (line 403)
  min_follow_up_final <- scenario_config$min_follow_up_at_final %||% 0  # Wrapper uses 0 (line 398)
  min_median_followup <- scenario_config$min_median_followup_vs_ref %||% 0  # Wrapper uses 0 (lines 392-393)

  # Validate required scenario parameters
  if (is.null(ref_median)) stop("scenario_config must specify ref_median")
  if (is.null(exp_median_alt)) stop("scenario_config must specify exp_median or median_true")
  if (is.null(fu_time)) stop("scenario_config must specify fu_time")
  if (is.null(accrual_rate)) stop("scenario_config must specify accrual_rate")

  # Get design parameters from theta (all should come from theta)
  # Note: theta$total_n is the TOTAL sample size for the entire multi-arm trial
  # Use allocate_n_per_arm() to distribute across arms based on randomization
  total_n <- theta$total_n %||% theta$nmax
  eff_thresh <- theta$eff
  fut_thresh <- theta$fut
  min_events <- theta$ev
  beat <- theta$beat
  # NOTE (2025-12-09): min_pt removed from calibration - always 0
  # Person-time gates were tied to fu_time, making early stopping impossible with fu_time=120
  margin <- theta$margin
  hr_margin <- theta$hr_margin
  n_intervals <- theta$n_intervals %||% 12
  prior_strength <- theta$prior_strength %||% 0.54

  # Validate required theta parameters
  if (is.null(total_n)) stop("theta must specify total_n or nmax")
  if (is.null(eff_thresh)) stop("theta must specify eff (efficacy threshold)")
  if (is.null(fut_thresh)) stop("theta must specify fut (futility threshold)")
  if (is.null(min_events)) stop("theta must specify ev (minimum events)")
  if (is.null(beat)) stop("theta must specify beat (interim calendar beat)")
  if (is.null(hr_margin)) stop("theta must specify hr_margin (hazard ratio margin)")

  arm_names <- c(ref_arm_name, exp_arm_name)

  # Get randomization probabilities from scenario config (default to equal allocation)
  rand_probs <- scenario_config$randomization_probs
  if (is.null(rand_probs)) {
    rand_probs <- setNames(rep(1 / length(arm_names), length(arm_names)), arm_names)
  }

  # Allocate total_n across arms using helper function
  per_arm_n <- allocate_n_per_arm(total_n, rand_probs, arm_names)

  # Build base arguments matching warmstart_wrappers.R::create_multiarm_wrapper_from_row()
  # See lines 331-412 of R/warmstart_wrappers.R for authoritative settings.
  base_args <- list(
    # Arm configuration (matches wrapper lines 338-345)
    arm_names = arm_names,
    reference_arm_name = ref_arm_name,
    compare_arms_option = TRUE,
    weibull_shape_true_arms = setNames(c(weibull_shape, weibull_shape), arm_names),
    null_median_arms = setNames(c(ref_median, ref_median), arm_names),
    futility_median_arms = setNames(c(ref_median, ref_median), arm_names),

    # Time intervals (matches wrapper lines 347-350)
    interval_cutpoints_sim = seq(0, fu_time, length.out = as.integer(n_intervals) + 1),
    max_follow_up_sim = fu_time,
    censor_max_time_sim = fu_time,

    # Priors (matches wrapper lines 352-355)
    prior_alpha_params_model = rep(prior_strength, as.integer(n_intervals)),
    prior_beta_params_model = rep(prior_strength, as.integer(n_intervals)),
    num_posterior_draws = as.integer(num_posterior_draws),

    # Sample size & accrual (matches wrapper lines 357-365)
    cohort_size_per_arm = 1L,  # Wrapper uses scalar 1L, not named vector
    max_total_patients_per_arm = per_arm_n,
    min_patients_per_arm = 10,
    min_patients_for_analysis = as.integer(min_patients),
    overall_accrual_rate = accrual_rate,
    randomization_probs = rand_probs,

    # Historical control (matches wrapper lines 367-371)
    efficacy_stopping_rule_hc = TRUE,
    efficacy_threshold_hc_prob = 0.95,
    futility_threshold_hc_prob = 0.80,
    futility_stopping_rule_hc = TRUE,

    # Vs-reference stopping (matches wrapper lines 373-384)
    enable_efficacy_stopping = TRUE,
    enable_futility_stopping = TRUE,
    efficacy_stopping_rule_vs_ref = TRUE,
    futility_stopping_rule_vs_ref = TRUE,
    efficacy_threshold = eff_thresh,
    futility_threshold = fut_thresh,
    efficacy_threshold_vs_ref_prob = eff_thresh,
    futility_threshold_vs_ref_prob = fut_thresh,
    # NOTE: efficacy_margin_median removed — not a formal param of run_simulation_pure().
    # compare_arms_futility_margin removed — dead code (PH branch fires first).
    compare_arms_hr_margin = hr_margin,

    # PH model (matches wrapper lines 386-389)
    use_ph_model_vs_ref = TRUE,
    ph_loghr_prior_mean = 0,
    ph_loghr_prior_sd = 1,

    # Information gates (matches wrapper lines 391-398)
    # NOTE (2025-12-09): min_person_time_frac removed - always 0
    min_events_hc = 0,
    min_median_followup_hc = 0,
    interim_calendar_beat = beat,
    min_events_per_arm = min_events,
    min_median_followup_per_arm = 3,
    min_person_time_frac_per_arm = 0,  # Disabled - use min_events instead
    min_follow_up_at_final = as.integer(min_follow_up_final),

    # Predictive probabilities (matches wrapper lines 400-408)
    pred_success_pp_threshold_hc = 0.90,
    pred_futility_pp_threshold_hc = 0.20,
    num_posterior_draws_pred = as.integer(num_posterior_draws_pred),
    predictive_fast = FALSE,
    median_pfs_success_threshold_arms = setNames(c(ref_median, ref_median), arm_names),
    median_pfs_futility_threshold_arms = setNames(c(ref_median, ref_median), arm_names),

    # Execution settings
    parallel_replicates = TRUE,
    num_workers = NULL,
    cluster_type = "PSOCK",
    diagnostics = FALSE,
    num_simulations = num_sims
  )

  # Create null and alternative scenarios
  scenarios <- list(
    # Null: both arms same
    list(
      weibull_shape_true_arms = setNames(c(weibull_shape, weibull_shape), arm_names),
      weibull_median_true_arms = setNames(c(ref_median, ref_median), arm_names)
    ),
    # Alternative: experimental better
    list(
      weibull_shape_true_arms = setNames(c(weibull_shape, weibull_shape), arm_names),
      weibull_median_true_arms = setNames(c(ref_median, exp_median_alt), arm_names)
    )
  )

  # Run with percentile capture
  result <- evolveTrial::run_scenarios(
    base_args,
    scenarios,
    parallel = FALSE,
    seed = seed,
    return_percentiles = TRUE,
    percentile_probs = c(0, 0.25, 0.5, 0.75, 0.9, 1.0)
  )

  # Extract total N percentiles (computed correctly from per-replicate sums in evolveTrial)
  # Note: evolveTrial now returns N_total for multi-arm trials, which is the correct way
  # to compute total N percentiles (sum per replicate, then compute quantiles).
  # Summing per-arm percentiles would be mathematically incorrect since percentiles are not linear.
  pctl_null <- result$percentiles[[1]]$N_total
  pctl_alt <- result$percentiles[[2]]$N_total

  # Fallback: if N_total not available (older evolveTrial), use per-arm sum with warning
  if (is.null(pctl_null)) {
    warning("evolveTrial did not return N_total percentiles. Using sum of per-arm percentiles (approximate).")
    pctl_null_ref <- result$percentiles[[1]]$N[[ref_arm_name]]
    pctl_null_exp <- result$percentiles[[1]]$N[[exp_arm_name]]
    pctl_null <- pctl_null_ref + pctl_null_exp
  }
  if (is.null(pctl_alt)) {
    pctl_alt_ref <- result$percentiles[[2]]$N[[ref_arm_name]]
    pctl_alt_exp <- result$percentiles[[2]]$N[[exp_arm_name]]
    pctl_alt <- pctl_alt_ref + pctl_alt_exp
  }

  # Extract summary for EN values (scalars, not percentiles)
  summary_df <- as.data.frame(result$summary)
  en_null <- sum(summary_df[summary_df$scenario == 1, "Exp_N"], na.rm = TRUE)
  en_alt <- sum(summary_df[summary_df$scenario == 2, "Exp_N"], na.rm = TRUE)

  # NOTE: EN (expected sample size) is a summary statistic, NOT a distribution.
  # Each replicate has a single total N, so we can compute N percentiles.
  # But EN is the mean across replicates - there's only one EN value per scenario.
  # Store EN as rep(NA, 6) so the Quarto docs display "N/A" in the percentile table,
  # and store the actual EN scalar separately for summary reporting.
  list(
    N_null = pctl_null,
    N_alt = pctl_alt,
    EN_null = rep(NA_real_, 6),  # NA vector for percentile table compatibility
    EN_alt = rep(NA_real_, 6),   # NA vector for percentile table compatibility
    EN_null_mean = en_null,      # Scalar mean for summary reporting
    EN_alt_mean = en_alt         # Scalar mean for summary reporting
  )
}

#' Extract all feasible designs from multiple stage fits
#'
#' Collects feasible designs from each stage's history with metrics,
#' uncertainty estimates, and design parameters.
#'
#' @param fit_list List of fit objects from each stage
#' @param stage_names Character vector of stage names
#'
#' @return Data frame of all feasible designs, or NULL if none found
extract_feasible_designs <- function(fit_list, stage_names) {
  # OPTIMIZED: Vectorize per-stage instead of per-row to avoid O(n^2) allocations
  all_stage_dfs <- vector("list", length(fit_list))

  for (i in seq_along(fit_list)) {
    fit <- fit_list[[i]]
    stage_name <- stage_names[i]

    if (is.null(fit) || is.null(fit$history)) next

    history <- fit$history
    feasible_rows <- history[history$feasible == TRUE, , drop = FALSE]

    if (nrow(feasible_rows) == 0) next

    # Extract base columns vectorized (once per stage, not per row)
    base_df <- data.frame(
      stage = rep(i, nrow(feasible_rows)),
      stage_name = rep(stage_name, nrow(feasible_rows)),
      iter = feasible_rows$iter,
      eval_id = feasible_rows$eval_id,
      fidelity = as.character(feasible_rows$fidelity),
      n_rep = feasible_rows$n_rep,
      objective = feasible_rows$objective,
      stringsAsFactors = FALSE
    )

    # Add metrics columns vectorized
    metrics <- c("power", "type1", "EN", "EN_null", "EN_alt", "EE", "ET",
                 "PET_fut_null", "PET_eff_alt", "PET_eff_null", "PET_fut_alt")
    for (m in metrics) {
      if (m %in% names(feasible_rows)) {
        base_df[[m]] <- feasible_rows[[m]]
      }
    }

    # Extract SEs from variance vectorized using vapply
    if ("variance" %in% names(feasible_rows)) {
      var_list <- feasible_rows$variance
      power_se <- vapply(var_list, function(v) {
        if (is.null(v) || length(v) < 1 || is.na(v[1])) NA_real_ else sqrt(v[1])
      }, numeric(1))
      type1_se <- vapply(var_list, function(v) {
        if (is.null(v) || length(v) < 2 || is.na(v[2])) NA_real_ else sqrt(v[2])
      }, numeric(1))
      if (any(!is.na(power_se))) base_df$power_se <- power_se
      if (any(!is.na(type1_se))) base_df$type1_se <- type1_se
    }

    # Extract theta parameters using data.table::rbindlist for efficiency
    theta_list <- feasible_rows$theta
    if (length(theta_list) > 0) {
      # First find param names from first non-null theta
      non_null_idx <- which(!vapply(theta_list, is.null, logical(1)))

      if (length(non_null_idx) > 0) {
        first_theta <- theta_list[[non_null_idx[1]]]
        first_theta_unlisted <- unlist(first_theta)
        orig_param_names <- names(first_theta_unlisted)
        # Fallback to default names if theta vectors are unnamed
        use_positional <- is.null(orig_param_names) || all(orig_param_names == "")
        if (use_positional) {
          param_names <- paste0("x", seq_along(first_theta_unlisted))
        } else {
          param_names <- orig_param_names
        }
        n_params <- length(param_names)

        # Flatten each theta, padding NULL entries with NAs to preserve row count
        theta_df <- tryCatch({
          flat_list <- lapply(theta_list, function(th) {
            if (is.null(th)) {
              # Return NA placeholder row to preserve row alignment
              na_row <- as.list(rep(NA_real_, n_params))
              names(na_row) <- param_names
              return(na_row)
            }
            vals <- unlist(th, use.names = TRUE)
            # Extract by position if original vectors were unnamed, by name otherwise
            if (use_positional) {
              result <- as.list(as.numeric(vals[seq_len(n_params)]))
            } else {
              result <- as.list(as.numeric(vals[param_names]))
            }
            names(result) <- param_names
            result
          })
          # Use data.table::rbindlist with fill=TRUE for efficiency
          if (requireNamespace("data.table", quietly = TRUE)) {
            as.data.frame(data.table::rbindlist(flat_list, fill = TRUE))
          } else {
            dplyr::bind_rows(flat_list)
          }
        }, error = function(e) NULL)

        if (!is.null(theta_df) && nrow(theta_df) == nrow(base_df) && ncol(theta_df) > 0) {
          if (!is.null(param_names) && length(param_names) == ncol(theta_df)) {
            names(theta_df) <- param_names
          }
          base_df <- cbind(base_df, theta_df)
        }
      }
      # If all thetas are NULL (non_null_idx empty), skip adding parameter columns
    }

    all_stage_dfs[[i]] <- base_df
  }

  # Filter out NULL entries and combine once with bind_rows
  all_stage_dfs <- Filter(Negate(is.null), all_stage_dfs)
  if (length(all_stage_dfs) == 0) return(NULL)

  dplyr::bind_rows(all_stage_dfs)
}

#' Format numeric columns in feasible designs for readability
#'
#' Applies intelligent rounding: integers stay as integers, probabilities get
#' 3 decimals, SEs get 4 decimals, counts get 2 decimals.
#'
#' @param df Data frame from extract_feasible_designs
#' @return Formatted data frame
format_feasible_designs <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)

  # Integer columns - no decimals
  int_cols <- c("stage", "iter", "eval_id", "n_rep", "total_n", "ev", "n_intervals")

  # Probability columns - 3 decimals
  prob_cols <- c("power", "type1", "PET_fut_null", "PET_eff_alt",
                 "PET_eff_null", "PET_fut_alt")

  # SE columns - 4 decimals
  se_cols <- c("power_se", "type1_se")

  # Count/time columns - 2 decimals
  count_cols <- c("EN", "EN_null", "EN_alt", "EE", "ET", "objective")

  # Design parameters - 3 significant digits
  # NOTE (2025-12-09): min_pt removed from calibration
  design_cols <- c("eff", "fut", "beat", "margin", "prior_strength")

  for (col in names(df)) {
    if (!is.numeric(df[[col]])) next

    if (col %in% int_cols) {
      df[[col]] <- as.integer(round(df[[col]]))
    } else if (col %in% prob_cols) {
      df[[col]] <- round(df[[col]], 3)
    } else if (col %in% se_cols) {
      df[[col]] <- round(df[[col]], 4)
    } else if (col %in% count_cols) {
      df[[col]] <- round(df[[col]], 2)
    } else if (col %in% design_cols) {
      df[[col]] <- signif(df[[col]], 3)
    }
  }

  df
}

#' Filter history to match fixed parameter values
#'
#' When dimension reduction fixes parameters, history rows must have those
#' parameters equal (within tolerance) to the fixed values. Otherwise,
#' the surrogate would be trained on data from different parameter regions.
#'
#' Uses BOUNDS-BASED tolerance scaling (not parameter-value based) to handle
#' edge cases like zero-valued parameters.
#'
#' @param history Data frame from previous stage
#' @param fixed_params Named list of fixed parameter values
#' @param bounds Named list of parameter bounds (each: c(lower, upper))
#' @param tolerance Numeric: relative tolerance as fraction of bounds range (default 0.10 = 10%)
#' @param min_retained Integer: minimum rows to trigger warning (default 10)
#' @param allow_fallback Logical: if TRUE, use k-nearest fallback when too few exact matches.
#'   **WARNING**: Setting TRUE is generally INVALID because non-matching rows have objectives
#'   computed under different fixed parameter values, contaminating the surrogate. Default FALSE.
#' @param verbose Logical: print filtering summary?
#'
#' @return Filtered data frame (exact matches only), or NULL if no matches
filter_history_by_fixed_params <- function(history, fixed_params, bounds = NULL,
                                            tolerance = 0.10, min_retained = 10,
                                            allow_fallback = FALSE, verbose = TRUE) {

  if (is.null(fixed_params) || length(fixed_params) == 0) {
    return(history)
  }

  if (is.null(history) || nrow(history) == 0) {
    return(NULL)
  }

  # Ensure parameter columns are present (theta may still be a list-column)
  history <- ensure_theta_unpacked(history, names(fixed_params), verbose = FALSE)
  if (is.null(history) || nrow(history) == 0) {
    return(NULL)
  }
  n_original <- nrow(history)

  # Compute per-row distance to fixed params for k-nearest fallback
  # Distance is normalized by bounds range
  row_distances <- rep(0, nrow(history))

  # PERFORMANCE: Build combined mask in single pass (avoids n_params copies)
  mask <- rep(TRUE, nrow(history))
  for (param in names(fixed_params)) {
    if (!param %in% names(history)) next

    fixed_val <- fixed_params[[param]]
    param_values <- history[[param]]

    # Determine if this is an integer parameter
    is_integer_param <- is.integer(fixed_val) ||
      (is.numeric(fixed_val) && isTRUE(all.equal(fixed_val, round(fixed_val))))

    # Compute bounds range for this parameter
    bounds_range <- NULL
    if (!is.null(bounds) && param %in% names(bounds)) {
      b <- bounds[[param]]
      if (length(b) >= 2) {
        bounds_range <- b[2] - b[1]
      }
    }

    # Fallback: compute range from history if bounds not provided
    if (is.null(bounds_range) || bounds_range <= 0) {
      hist_range <- diff(range(param_values, na.rm = TRUE))
      bounds_range <- if (hist_range > 0) hist_range else 1.0
    }

    if (is_integer_param) {
      # Integer parameter: require exact match (0.5 tolerance handles rounding only)
      diffs <- abs(param_values - fixed_val)
      mask <- mask & (diffs < 0.5)
      # Normalize distance for k-nearest (distance in "integer units")
      row_distances <- row_distances + (diffs / max(bounds_range, 1))
    } else {
      # Continuous parameter: tolerance as fraction of bounds range
      abs_tol <- max(bounds_range * tolerance, 0.001)
      diffs <- abs(param_values - fixed_val)
      mask <- mask & (diffs <= abs_tol)
      # Normalize distance for k-nearest
      row_distances <- row_distances + (diffs / bounds_range)
    }
  }

  # Indices of rows that passed tolerance mask (exact matches)

  exact_match_idx <- which(mask)
  n_exact <- length(exact_match_idx)

  # Default behavior: return only exact matches (no fallback)
  # The k-nearest fallback is INVALID because non-matching rows have objectives

  # computed under different fixed parameter values, contaminating the surrogate.

  if (n_exact == 0) {
    if (verbose) {
      cat("  ⚠️  No history rows match fixed parameter values - skipping warm-start\n")
    }
    return(NULL)
  }

  if (n_exact < min_retained && !allow_fallback) {
    # Warn but still return exact matches (don't contaminate with non-matching rows)
    if (verbose) {
      cat(sprintf("  ⚠️  Only %d exact matches (< %d threshold) - warm-start may be limited\n",
                  n_exact, min_retained))
      cat("     Consider widening tolerance or using random initialization\n")
    }
    filtered <- history[exact_match_idx, , drop = FALSE]
    n_retained <- n_exact

    if (verbose) {
      cat(sprintf("  Filtered history by fixed params: %d -> %d rows (exact matches only)\n",
                  n_original, n_retained))
    }
    return(filtered)
  }

  if (n_exact < min_retained && allow_fallback) {
    # DEPRECATED: K-nearest fallback - only use if explicitly requested
    # WARNING: This contaminates the surrogate with data from different parameter regions
    if (verbose) {
      warning("allow_fallback=TRUE is deprecated and may produce invalid results. ",
              "Non-matching rows have objectives computed under different fixed parameter values.")
    }

    k_needed <- min(min_retained, n_original)
    non_match_idx <- which(!mask)

    if (length(non_match_idx) > 0) {
      non_match_distances <- row_distances[non_match_idx]
      sorted_non_match <- non_match_idx[order(non_match_distances)]
      n_to_add <- min(k_needed - n_exact, length(sorted_non_match))
      neighbor_idx <- sorted_non_match[seq_len(n_to_add)]
      combined_idx <- c(exact_match_idx, neighbor_idx)
      filtered <- history[combined_idx, , drop = FALSE]
    } else {
      filtered <- history[exact_match_idx, , drop = FALSE]
    }

    n_retained <- nrow(filtered)
    if (verbose) {
      cat(sprintf("  Filtered history by fixed params: %d -> %d rows (%d exact + %d neighbors, DEPRECATED)\n",
                  n_original, n_retained, n_exact, n_retained - n_exact))
    }
    return(filtered)
  }

  # Normal case: enough exact matches
  filtered <- history[exact_match_idx, , drop = FALSE]
  n_retained <- n_exact

  if (verbose && n_retained < n_original) {
    cat(sprintf("  Filtered history by fixed params: %d -> %d rows (%.1f%% retained)\n",
                n_original, n_retained, 100 * n_retained / n_original))
  }

  filtered
}

#' Filter history to new bounds for warm-starting
#'
#' Extracts evaluations from previous stage that fall within new (narrowed) bounds.
#' This enables efficient reuse of previous evaluations instead of random initialization.
#'
#' @param history Data frame from previous stage with parameter columns
#' @param new_bounds List of new bounds (each element: c(lower, upper))
#' @param verbose Logical: print filtering summary?
#' @param keep_feasible Logical: always keep feasible designs even if outside bounds (default TRUE)
#' @param tolerance Numeric: how far outside bounds to keep feasible designs (default 0.1 = 10%)
#'
#' @return Filtered data frame with only rows within new bounds, or NULL if no matches
filter_history_to_bounds <- function(history, new_bounds, verbose = TRUE,
                                      keep_feasible = TRUE, tolerance = 0.1) {
  if (is.null(history) || nrow(history) == 0) {
    return(NULL)
  }

  # Quick schema sanity check - warn but don't fail
  if (!"objective" %in% names(history) || !"feasible" %in% names(history)) {
    warning(sprintf("[SCHEMA] History missing critical columns. objective=%s, feasible=%s",
            "objective" %in% names(history), "feasible" %in% names(history)),
            immediate. = TRUE, call. = FALSE)
  }

  # CRITICAL: Filter out rows with NA objective before passing to GP fitting

  # bo_calibrate's surrogate fit crashes on NA values in training data
  n_before_na <- nrow(history)
  if ("objective" %in% names(history)) {
    history <- history[!is.na(history$objective), , drop = FALSE]
  }
  n_after_na <- nrow(history)
  if (n_before_na != n_after_na && verbose) {
    cat(sprintf("  Dropped %d rows with NA objective (GP cannot handle NAs)\n",
                n_before_na - n_after_na))
  }

  if (nrow(history) == 0) {
    return(NULL)
  }

  param_names <- names(new_bounds)

  # Normalize history (unpack theta, pad missing params)
  history_unpacked <- normalize_history(history, param_names)
  filtered <- history_unpacked

  # PERFORMANCE: Build combined mask and apply in single pass (avoids n_params copies)
  # For feasible designs, use relaxed bounds (tolerance-extended)
  mask_strict <- rep(TRUE, nrow(filtered))
  mask_relaxed <- rep(TRUE, nrow(filtered))

  for (param in param_names) {
    if (!param %in% names(filtered)) next
    lower <- new_bounds[[param]][1]
    upper <- new_bounds[[param]][2]
    range_width <- upper - lower

    # Strict bounds (for infeasible designs)
    mask_strict <- mask_strict & (filtered[[param]] >= lower) & (filtered[[param]] <= upper)

    # Relaxed bounds (for feasible designs) - extend by tolerance
    lower_relaxed <- lower - tolerance * range_width
    upper_relaxed <- upper + tolerance * range_width
    mask_relaxed <- mask_relaxed & (filtered[[param]] >= lower_relaxed) & (filtered[[param]] <= upper_relaxed)
  }

  # FIX: Always keep feasible designs that are within relaxed bounds
  # This prevents losing valuable feasible designs when bounds are narrowed
  is_feasible <- if ("feasible" %in% names(filtered)) filtered$feasible else FALSE

  if (keep_feasible) {
    # Keep: (within strict bounds) OR (feasible AND within relaxed bounds)
    final_mask <- mask_strict | (is_feasible & mask_relaxed)
  } else {
    final_mask <- mask_strict
  }

  filtered <- filtered[final_mask, , drop = FALSE]

  n_retained <- nrow(filtered)
  n_original <- nrow(history)
  # Guard: feasible column may not exist in histories without feasibility data
  n_feasible_kept <- if ("feasible" %in% names(filtered)) sum(filtered$feasible, na.rm = TRUE) else 0L
  n_outside_strict <- sum(is_feasible & mask_relaxed & !mask_strict)

  if (verbose && n_retained > 0) {
    cat(sprintf(
      "  Reusing %d/%d evaluations from previous stage (%.1f%% within new bounds)\n",
      n_retained, n_original, 100 * n_retained / n_original
    ))
  } else if (verbose) {
    cat("  No previous evaluations within new bounds - using random initialization\n")
  }

  if (n_retained == 0) {
    return(NULL)
  }

  # Guard: Check if all parameter columns from bounds exist in filtered history
  # If any are missing, we cannot use this as initial_history for bo_calibrate
  missing_cols <- setdiff(param_names, names(filtered))
  if (length(missing_cols) > 0) {
    if (verbose) {
      cat(sprintf(
        "  Warning: Filtered history missing columns: %s\n",
        paste(missing_cols, collapse = ", ")
      ))
      cat("  Falling back to random initialization for this stage\n")
    }
    return(NULL)
  }

  return(filtered)
}

#' Run three-stage warmstart calibration
#'
#' Executes a complete progressive refinement workflow:
#' - Stage 1: Coarse exploration over wide bounds
#' - Stage 2: Medium refinement with adaptive bounds
#' - Stage 3: Tight optimization with final bounds
#'
#' @param wrapper Simulator wrapper function with signature: function(theta, fidelity, seed, ...)
#' @param objective Character: objective metric to minimize (e.g., "EN")
#' @param constraints Named list of constraints for all stages (e.g., list(power = c("ge", 0.80)))
#'   OR a list with stage-specific constraints: list(
#'     stage1 = list(power = c("ge", 0.80), type1 = c("le", 0.10)),
#'     stage2 = list(power = c("ge", 0.80), type1 = c("le", 0.10), PET_fut_null = c("ge", 0.30)),
#'     stage3 = list(...)
#'   )
#' @param bounds_stage1 Named list of bounds for stage 1 (each element: c(lower, upper))
#' @param bounds_stage2 Named list of bounds for stage 2 (or NULL for adaptive)
#' @param bounds_stage3 Named list of bounds for stage 3 (or NULL for adaptive)
#' @param stage_transition_fn Function for adaptive bounds refinement (or NULL)
#'   Signature: function(history, current_bounds, verbose) → list(refined_bounds, fixed_params, diagnostics)
#' @param budget_s1 Integer: budget for stage 1 (default 60)
#' @param budget_s2 Integer: budget for stage 2 (default 60)
#' @param budget_s3 Integer: budget for stage 3 (default 40)
#' @param n_init Integer: initial random designs (default 30)
#' @param batch_size Integer: batch size for batch BO (default 6)
#' @param fidelity_levels Named numeric vector: c(low = 200, med = 1000, high = 5000)
#' @param fidelity_costs Named numeric vector: c(low = 0.2, med = 1.0, high = 5.0)
#' @param integer_params Character vector: names of parameters that should be rounded to integers
#'   before simulation (e.g., c("total_n", "ev", "min_ev", "n_intervals")). Default: NULL (auto-detect).
#' @param dimension_reduction Logical: enable automatic dimension reduction after Stage 1 (default TRUE).
#'   Analyzes parameter importance and constraint conflicts to identify parameters that can be fixed.
#' @param importance_threshold Numeric: parameters with importance below this are fixed (default 0.05)
#' @param min_importance_evals Integer: minimum evaluations before importance analysis (default 40)
#' @param early_stop_patience Integer: stop after this many batches without improvement (default 5). Set to NULL to disable early stopping.
#' @param early_stop_tol Numeric: relative improvement threshold for early stopping (default 1e-3)
#' @param acq_flatline_threshold Numeric: stop if max acquisition < this for acq_flatline_patience batches (default NULL = disabled)
#' @param acq_flatline_patience Integer: number of batches with low acquisition before stopping (default 2)
#' @param enable_bound_narrowing Logical: enable conservative bound narrowing between stages (default TRUE)
#' @param narrowing_quantile_range Numeric vector: quantiles for narrowing (default c(0.05, 0.95))
#' @param narrowing_min_width_frac Numeric: minimum width as fraction of original (default 0.30)
#' @param narrowing_min_feasible Integer: minimum feasible designs before narrowing (default 10)
#' @param skip_stage_dim_threshold Integer: skip later stages if active dims <= this (default 2)
#' @param verify_fidelity Character: fidelity level for final verification ("low", "med", "high")
#' @param results_dir Character: directory to save outputs
#' @param scenario_name Character: name for this scenario (for file naming)
#' @param seed Integer: RNG seed (default 2025)
#' @param verbose Logical: print progress messages? (default TRUE)
#'
#' @return List with:
#'   - fit_stage1, fit_stage2, fit_stage3: BATON fit objects
#'   - history_combined: combined history from all stages
#'   - best_theta: best design across all stages
#'   - best_objective: best objective value
#'   - verification: high-fidelity verification results
#'   - summary_df: summary DataFrame
#'   - diagnostics: detailed diagnostics
#'
run_three_stage_warmstart <- function(
  wrapper,
  objective,
  constraints,
  bounds_stage1,
  bounds_stage2 = NULL,
  bounds_stage3 = NULL,
  stage_transition_fn = NULL,
  budget_s1 = 60,
  budget_s2 = 60,
  budget_s3 = 40,
  n_init = 30,
  batch_size = 6,
  fidelity_levels = c(low = 1000, med = 2000, high = 5000),
  fidelity_costs = c(low = 0.4, med = 1.0, high = 5.0),
  stage_fidelity_mode = "fixed_per_stage",  # "fixed_per_stage" (recommended) or "adaptive"
  integer_params = NULL,
  initial_history_s1 = NULL,  # Optional: warm-start Stage 1 from prior fit history
  dimension_reduction = TRUE,  # Enable dynamic parameter importance analysis after Stage 1
  importance_threshold = 0.05,
  min_importance_evals = 40,
  early_stop_patience = 20,  # INCREASED from 5: avoid premature convergence (AE revision)
  early_stop_tol = 1e-4,     # TIGHTENED from 1e-3: require smaller improvements to trigger convergence
  acq_flatline_threshold = NULL,
  acq_flatline_patience = 10,  # INCREASED from 3: more patience for acquisition flatline
  enable_bound_narrowing = TRUE,
  narrowing_quantile_range = c(0.05, 0.95),
  narrowing_min_width_frac = 0.30,
  narrowing_min_feasible = 10,
  skip_stage_dim_threshold = 2,
  verify_fidelity = "high",
  # Validation phase parameters (NEW)
  validation_enabled = TRUE,       # Enable validation of S1 feasibles at high fidelity
  validation_k = 5,                # Number of top feasible designs to validate (if adaptive=FALSE)
  validation_fidelity = "high",    # Fidelity level for validation
  validation_threshold = 0.3,      # Min validation rate to skip S2/S3 (0.3 = 30%)
  results_dir = "results/warmstart",
  scenario_name = "scenario",
  scenario_config = NULL,  # Optional: scenario row from CSV for percentile capture during verification
  seed = 2025,
  verbose = TRUE
) {

  # Environment variable overrides (env vars ALWAYS take priority when set)
  # Priority: environment variable (if set) > CSV value > default
  # This allows quick testing with reduced budgets without editing CSVs

  # Budget: env var overrides CSV when set
  env_budget_s1 <- Sys.getenv("BO_BUDGET_S1", "")
  env_budget_s2 <- Sys.getenv("BO_BUDGET_S2", "")
  env_budget_s3 <- Sys.getenv("BO_BUDGET_S3", "")
  if (nzchar(env_budget_s1)) budget_s1 <- as.integer(env_budget_s1)
  if (nzchar(env_budget_s2)) budget_s2 <- as.integer(env_budget_s2)
  if (nzchar(env_budget_s3)) budget_s3 <- as.integer(env_budget_s3)

  # Fidelity: env var overrides CSV when set
  env_low_reps <- Sys.getenv("BO_LOW_REPS", "")
  env_med_reps <- Sys.getenv("BO_MED_REPS", "")
  env_high_reps <- Sys.getenv("BO_HIGH_REPS", "")
  if (nzchar(env_low_reps)) fidelity_levels["low"] <- as.numeric(env_low_reps)
  if (nzchar(env_med_reps)) fidelity_levels["med"] <- as.numeric(env_med_reps)
  if (nzchar(env_high_reps)) fidelity_levels["high"] <- as.numeric(env_high_reps)

  # Validation phase: env var overrides
  env_validation_enabled <- Sys.getenv("BO_VALIDATION_ENABLED", "")
  env_validation_k <- Sys.getenv("BO_VALIDATION_K", "")
  env_validation_threshold <- Sys.getenv("BO_VALIDATION_THRESHOLD", "")
  if (nzchar(env_validation_enabled)) {
    validation_enabled <- tolower(env_validation_enabled) %in% c("true", "1", "yes")
  }
  if (nzchar(env_validation_k)) validation_k <- as.integer(env_validation_k)
  if (nzchar(env_validation_threshold)) validation_threshold <- as.numeric(env_validation_threshold)

  # Incumbent method: env var overrides (BPM or BOI)
  # BPM (Best Posterior Mean) - default: uses GP surrogate's posterior mean for ECI
  # BOI (Best Observed Incumbent): uses raw best observed value for ECI
  env_incumbent_method <- Sys.getenv("BO_INCUMBENT_METHOD", "bpm")
  incumbent_method <- match.arg(tolower(env_incumbent_method), c("bpm", "boi"))
  if (verbose) {
    cat(sprintf("  Incumbent method: %s (%s)\n", toupper(incumbent_method),
                if (incumbent_method == "bpm") "Best Posterior Mean" else "Best Observed Incumbent"))
  }

  # Seed override: env var overrides CSV seed
  # Useful for BPM vs BOI comparison with different noise realizations
  env_seed <- Sys.getenv("BO_SEED", "")
  if (nzchar(env_seed)) {
    seed <- as.integer(env_seed)
    if (verbose) cat(sprintf("  Seed override: %d (from BO_SEED env var)\n", seed))
  }

  # Adaptive validation: tiered approach to reduce high-fidelity evaluations
  # Tier 1: top 3, Tier 2: 4-5 (if failures in Tier 1)
  # With BPM incumbent, GP smoothing makes top-5 ranking reliable enough
  env_validation_adaptive <- Sys.getenv("BO_VALIDATION_ADAPTIVE", "")
  env_validation_tier_sizes <- Sys.getenv("BO_VALIDATION_TIER_SIZES", "")
  env_validation_min_stop <- Sys.getenv("BO_VALIDATION_MIN_STOP", "")

  validation_adaptive <- TRUE   # BPM makes tiered validation efficient (early stop when top 3 validate)
  validation_tier_sizes <- c(3L, 2L)
  validation_min_stop <- 2L

  if (nzchar(env_validation_adaptive)) {
    validation_adaptive <- tolower(env_validation_adaptive) %in% c("true", "1", "yes")
  }
  if (nzchar(env_validation_tier_sizes)) {
    # Parse comma-separated tier sizes (e.g., "3,2,5")
    parsed_sizes <- as.integer(strsplit(env_validation_tier_sizes, ",")[[1]])
    if (length(parsed_sizes) >= 2 && all(!is.na(parsed_sizes))) {
      validation_tier_sizes <- parsed_sizes
    }
  }
  if (nzchar(env_validation_min_stop)) {
    validation_min_stop <- as.integer(env_validation_min_stop)
  }

  # Stage fidelity mode: "fixed_per_stage" (recommended) or "adaptive"
  # - fixed_per_stage: Stage 1=low, Stage 2=med, Stage 3=high (RECOMMENDED)
  # - adaptive: All fidelity levels available at each stage (tends to stay on low)
  stage_fidelity_mode <- match.arg(stage_fidelity_mode, c("fixed_per_stage", "adaptive"))
  env_fidelity_mode <- Sys.getenv("BO_STAGE_FIDELITY_MODE", "")
  if (nzchar(env_fidelity_mode)) {
    stage_fidelity_mode <- match.arg(env_fidelity_mode, c("fixed_per_stage", "adaptive"))
  }

  # Create stage-specific fidelity levels (used when stage_fidelity_mode = "fixed_per_stage")
  # Stage 1: low fidelity only (fast exploration)
  # Stage 2: medium fidelity only (refined estimates)
  # Stage 3: high fidelity only (accurate convergence)
  fidelity_stage1 <- if (stage_fidelity_mode == "fixed_per_stage") {
    c(low = unname(fidelity_levels["low"]))
  } else {
    fidelity_levels
  }
  fidelity_stage2 <- if (stage_fidelity_mode == "fixed_per_stage") {
    c(med = unname(fidelity_levels["med"]))
  } else {
    fidelity_levels
  }
  fidelity_stage3 <- if (stage_fidelity_mode == "fixed_per_stage") {
    c(high = unname(fidelity_levels["high"]))
  } else {
    fidelity_levels
  }

  # Stage-specific fidelity costs (only relevant when using adaptive within stage)
  fidelity_costs_stage1 <- if (stage_fidelity_mode == "fixed_per_stage") {
    c(low = unname(fidelity_costs["low"]))
  } else {
    fidelity_costs
  }
  fidelity_costs_stage2 <- if (stage_fidelity_mode == "fixed_per_stage") {
    c(med = unname(fidelity_costs["med"]))
  } else {
    fidelity_costs
  }
  fidelity_costs_stage3 <- if (stage_fidelity_mode == "fixed_per_stage") {
    c(high = unname(fidelity_costs["high"]))
  } else {
    fidelity_costs
  }

  verify_fidelity <- Sys.getenv("BO_VERIFY_FIDELITY", verify_fidelity)
  results_dir <- Sys.getenv("BO_RESULTS_DIR", results_dir)

  # Dimension reduction overrides
  dim_reduction_env <- Sys.getenv("BO_DIM_REDUCTION", "")
  if (dim_reduction_env != "") {
    dimension_reduction <- as.logical(dim_reduction_env)
  }
  importance_threshold <- as.numeric(Sys.getenv("BO_IMPORTANCE_THRESHOLD", importance_threshold))
  min_importance_evals <- as.integer(Sys.getenv("BO_MIN_IMPORTANCE_EVALS", min_importance_evals))

  # Early stopping overrides
  early_stop_patience_env <- Sys.getenv("BO_EARLY_STOP_PATIENCE", "")
  if (early_stop_patience_env != "") {
    early_stop_patience <- as.integer(early_stop_patience_env)
  }
  early_stop_tol <- as.numeric(Sys.getenv("BO_EARLY_STOP_TOL", early_stop_tol))
  acq_flatline_env <- Sys.getenv("BO_ACQ_FLATLINE_THRESHOLD", "")
  if (acq_flatline_env != "") {
    acq_flatline_threshold <- as.numeric(acq_flatline_env)
  }
  acq_flatline_patience <- as.integer(Sys.getenv("BO_ACQ_FLATLINE_PATIENCE", acq_flatline_patience))

  # Bound narrowing overrides
  narrowing_env <- Sys.getenv("BO_ENABLE_NARROWING", "")
  if (narrowing_env != "") {
    enable_bound_narrowing <- as.logical(narrowing_env)
  }
  narrowing_min_width_frac <- as.numeric(Sys.getenv("BO_NARROWING_MIN_WIDTH", narrowing_min_width_frac))
  narrowing_min_feasible <- as.integer(Sys.getenv("BO_NARROWING_MIN_FEASIBLE", narrowing_min_feasible))
  skip_stage_dim_threshold <- as.integer(Sys.getenv("BO_SKIP_STAGE_DIM_THRESHOLD", skip_stage_dim_threshold))

  # Critical input validation (hard stops for clearly broken inputs)
  if (!is.function(wrapper)) stop("wrapper must be a function", call. = FALSE)
  if (!is.character(objective) || length(objective) != 1) stop("objective must be a single string", call. = FALSE)
  if (!is.list(bounds_stage1) || length(bounds_stage1) == 0) stop("bounds_stage1 must be a non-empty list", call. = FALSE)

  # Parse stage-specific constraints
  # Supports two formats:
  # 1. Single constraint list (applied to all stages): list(power = c("ge", 0.80), ...)

  # 2. Stage-specific lists: list(stage1 = list(...), stage2 = list(...), stage3 = list(...))
  if ("stage1" %in% names(constraints) || "stage2" %in% names(constraints)) {
    # Stage-specific format
    constraints_s1 <- constraints$stage1 %||% constraints$stage2 %||% constraints$stage3
    constraints_s2 <- constraints$stage2 %||% constraints_s1
    constraints_s3 <- constraints$stage3 %||% constraints_s2

    if (verbose) {
      cat("Using stage-specific constraints:\n")
      cat("  Stage 1:", length(constraints_s1), "constraints\n")
      cat("  Stage 2:", length(constraints_s2), "constraints\n")
      cat("  Stage 3:", length(constraints_s3), "constraints\n")

      # Show which constraints are added at each stage
      new_in_s2 <- setdiff(names(constraints_s2), names(constraints_s1))
      new_in_s3 <- setdiff(names(constraints_s3), names(constraints_s2))
      if (length(new_in_s2) > 0) {
        cat("  Added in Stage 2:", paste(new_in_s2, collapse = ", "), "\n")
      }
      if (length(new_in_s3) > 0) {
        cat("  Added in Stage 3:", paste(new_in_s3, collapse = ", "), "\n")
      }
    }
  } else {
    # Single constraint list for all stages
    constraints_s1 <- constraints
    constraints_s2 <- constraints
    constraints_s3 <- constraints
  }

  # Dimension-aware pre-run validation (warns by default, set STRICT_MODE=TRUE to abort)
  d <- length(bounds_stage1)
  strict_mode <- as.logical(Sys.getenv("BO_STRICT_MODE", "FALSE"))
  scaling_profile <- Sys.getenv("BO_SCALING_PROFILE", "LITE")

  validation_result <- validate_warmstart_config(
    d = d,
    n_init = n_init,
    budget_s1 = budget_s1,
    budget_s2 = budget_s2,
    budget_s3 = budget_s3,
    profile = scaling_profile,
    strict_mode = strict_mode,
    verbose = verbose
  )

  # Store dimension thresholds for later use
  dim_thresholds <- compute_dimension_thresholds(d, scaling_profile)

  # Legacy warning (now handled by dimension-aware validation)
  if (budget_s1 + budget_s2 + budget_s3 < 30) {
    warning("[CONFIG] Total budget < 30 evaluations may produce unreliable results",
            immediate. = TRUE, call. = FALSE)
  }

  # Auto-detect integer parameters if not specified
  if (is.null(integer_params)) {
    # Include all common integer params across trial types:
    # - single_arm: total_n, ev, min_ev, nmax, n_max
    # - multi_arm: total_n, ev, min_ev, nmax, n_max
    # - hybrid: ev_sa, ev_ba, nmax_sa, nmax_ba, max_additional_n, n_intervals
    common_integer_params <- c(
      "total_n", "ev", "min_ev", "n_intervals", "nmax", "n_max",
      # Hybrid-specific integer parameters
      "ev_sa", "ev_ba", "nmax_sa", "nmax_ba", "max_additional_n"
    )
    integer_params <- intersect(common_integer_params, names(bounds_stage1))
    if (length(integer_params) > 0 && verbose) {
      cat("Auto-detected integer parameters:", paste(integer_params, collapse = ", "), "\n")
    }
  }

  # Create results directory
  dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

  # Initialize diagnostics
  diagnostics <- list(
    scenario_name = scenario_name,
    seed = seed,
    start_time = Sys.time()
  )

  if (verbose) {
    # PERFORMANCE: Buffer all header output into single cat() call
    header_lines <- c(
      "",
      "═══════════════════════════════════════════════════════════════",
      "  THREE-STAGE WARMSTART CALIBRATION",
      "═══════════════════════════════════════════════════════════════",
      sprintf("  Scenario:  %s", scenario_name),
      sprintf("  Objective: %s", objective),
      sprintf("  Budgets:   S1=%d, S2=%d, S3=%d", budget_s1, budget_s2, budget_s3),
      sprintf("  Fidelity:  low=%d, med=%d, high=%d",
              fidelity_levels["low"], fidelity_levels["med"], fidelity_levels["high"]),
      sprintf("  FidMode:   %s%s", stage_fidelity_mode,
              if (stage_fidelity_mode == "fixed_per_stage") " (S1=low, S2=med, S3=high)" else "")
    )
    if (dimension_reduction) {
      header_lines <- c(header_lines, sprintf("  DimReduce: ON (threshold=%.0f%%, min_evals=%d)",
                                               importance_threshold * 100, min_importance_evals))
    } else {
      header_lines <- c(header_lines, "  DimReduce: OFF (disabled by BO_DIM_REDUCTION=FALSE)")
    }
    if (!is.null(early_stop_patience)) {
      header_lines <- c(header_lines, sprintf("  EarlyStop: ON (patience=%d batches, tol=%.1e)",
                                               early_stop_patience, early_stop_tol))
    }
    if (!is.null(acq_flatline_threshold)) {
      header_lines <- c(header_lines, sprintf("  AcqFlat:   ON (threshold=%.1e, patience=%d)",
                                               acq_flatline_threshold, acq_flatline_patience))
    }
    header_lines <- c(header_lines, "═══════════════════════════════════════════════════════════════", "")
    cat(paste(header_lines, collapse = "\n"), "\n")
  }

  # ========================================================================
  # STAGE 1: Coarse Exploration
  # ========================================================================

  if (verbose) {
    cat("───────────────────────────────────────────────────────────────\n")
    cat("STAGE 1: Coarse Exploration (", length(bounds_stage1), "D)\n")
    cat("───────────────────────────────────────────────────────────────\n\n")
  }

  start_time_s1 <- Sys.time()

  # Normalize bounds to ensure proper names and structure
  # STRICT: Bounds MUST have names from scenario parsing - fail fast if missing
  param_names_s1 <- names(bounds_stage1)
  if (is.null(param_names_s1) || length(param_names_s1) == 0) {
    stop(
      "Stage 1 bounds must have parameter names.\n",
      "  This indicates a parsing error in parse_warmstart_scenarios().\n",
      "  Check that bounds_stage1 column in CSV contains properly named bounds."
    )
  }
  bounds_stage1 <- normalize_bounds(bounds_stage1, param_names_s1)

  # Prepare initial_history_s1 if provided (warm-start from prior fit)
  prepared_initial_history_s1 <- NULL
  if (!is.null(initial_history_s1) && nrow(initial_history_s1) > 0) {
    if (verbose) {
      cat(sprintf("  Warm-starting Stage 1 from prior fit (%d evaluations)\n", nrow(initial_history_s1)))
    }

    # Filter history to current bounds
    prepared_initial_history_s1 <- filter_history_to_bounds(
      history = initial_history_s1,
      new_bounds = bounds_stage1,
      verbose = verbose
    )

    if (!is.null(prepared_initial_history_s1) && nrow(prepared_initial_history_s1) > 0) {
      # Prepare with required columns
      constraint_names_s1 <- if (is.list(constraints_s1)) names(constraints_s1) else NULL
      prepared_initial_history_s1 <- prepare_initial_history(
        history = prepared_initial_history_s1,
        bounds = bounds_stage1,
        objective = objective,
        constraint_names = constraint_names_s1,
        verbose = verbose
      )

      if (!is.null(prepared_initial_history_s1) && nrow(prepared_initial_history_s1) > 0) {
        if (verbose) {
          cat(sprintf("  Using %d evaluations from prior fit for warm-start\n\n", nrow(prepared_initial_history_s1)))
        }
      } else {
        if (verbose) cat("  No valid evaluations retained after filtering, starting fresh\n\n")
        prepared_initial_history_s1 <- NULL
      }
    } else {
      if (verbose) cat("  No evaluations within bounds, starting fresh\n\n")
      prepared_initial_history_s1 <- NULL
    }
  }

  # Configure early stopping for Stage 1 (only if explicitly requested)
  stopping_config_s1 <- if (!is.null(early_stop_patience)) {
    BATON::init_stopping_config(
      enabled = TRUE,
      min_init = max(30, n_init),
      check_every = batch_size * early_stop_patience,
      metrics = "objective",
      threshold = early_stop_tol,
      window = early_stop_patience,
      verbose = verbose
    )
  } else {
    NULL
  }

  # Configure early stopping for BO loop itself (stops iteration when converged)
  # Only enable if early_stop_patience is explicitly set (non-NULL)
  # Use dimension-scaled patience: min(max(10, n_params*4), 30)
  # UPDATED: Increased caps from 5/15 to 10/30 to avoid premature convergence (AE revision)
  early_stop_config_s1 <- if (!is.null(early_stop_patience)) {
    n_params_s1 <- length(bounds_stage1)
    bo_early_stop_patience <- min(max(10, n_params_s1 * 4), 30)
    list(
      enabled = TRUE,
      patience = bo_early_stop_patience,
      threshold = early_stop_tol %||% 1e-4,
      consecutive = 5  # INCREASED from 3: require more consecutive non-improvements
    )
  } else {
    NULL
  }

  fit_stage1 <- BATON::bo_calibrate(
    sim_fun = wrapper,
    bounds = bounds_stage1,
    objective = objective,
    constraints = constraints_s1,
    n_init = n_init,
    q = batch_size,
    budget = budget_s1,
    initial_history = prepared_initial_history_s1,
    init_stopping = stopping_config_s1,
    early_stop = early_stop_config_s1,
    fidelity_levels = fidelity_stage1,
    fidelity_costs = fidelity_costs_stage1,
    fidelity_method = "adaptive",
    integer_params = integer_params,
    incumbent_method = incumbent_method,
    seed = seed,
    verbose = verbose
  )

  runtime_s1 <- as.numeric(difftime(Sys.time(), start_time_s1, units = "mins"))
  history_s1 <- fit_stage1$history

  # Compute feasibility metrics
  feasible_s1 <- history_s1[history_s1$feasible, , drop = FALSE]
  n_feasible_s1 <- nrow(feasible_s1)
  feas_rate_s1 <- 100 * n_feasible_s1 / nrow(history_s1)

  # Compute best_objective from history (defensive)
  best_objective_s1 <- if (n_feasible_s1 > 0) {
    min(feasible_s1$objective, na.rm = TRUE)
  } else {
    NA_real_
  }

  if (verbose) {
    # PERFORMANCE: Buffer stage 1 completion output
    s1_lines <- c(
      "",
      "Stage 1 Complete:",
      sprintf("  Evaluations: %d", nrow(history_s1)),
      sprintf("  Feasible:    %d (%.1f%%)", n_feasible_s1, feas_rate_s1),
      sprintf("  Runtime:     %.1f min", runtime_s1),
      if (n_feasible_s1 > 0) sprintf("  Best %s: %.1f", objective, safe_round(best_objective_s1, 1))
      else sprintf("  Best %s:  TBD (no feasible designs)", objective),
      ""
    )
    cat(paste(s1_lines, collapse = "\n"), "\n")
  }

  # Check Stage 1 convergence
  s1_convergence <- check_stage_convergence(
    history = history_s1,
    objective = objective,
    patience = early_stop_patience %||% 5,
    improvement_threshold = early_stop_tol,
    acq_flatline_threshold = acq_flatline_threshold
  )
  diagnostics$s1_convergence <- s1_convergence

  if (s1_convergence$converged && verbose) {
    cat("  Stage 1 converged:", s1_convergence$reason, "\n\n")
  }

  # ========================================================================
  # VALIDATION PHASE (NEW)
  # ========================================================================
  # Re-evaluate top feasible designs at high fidelity to confirm they
  # truly satisfy constraints. If validation succeeds, skip S2/S3.
  # If validation fails, proceed to S2 in recovery mode (no bound narrowing).

  validation_result <- NULL
  skip_remaining_stages <- FALSE
  recovery_mode <- FALSE

  if (validation_enabled && n_feasible_s1 > 0) {

    # For high-fidelity validation, use original constraints without buffer
    # The buffer accounts for MC noise at low fidelity, but validation is done at high fidelity
    original_constraints_s1 <- unbuffer_constraints(constraints_s1)

    if (verbose) {
      buffer_val <- attr(constraints_s1, "buffer_value", exact = TRUE) %||% 0
      if (buffer_val > 0) {
        cat(sprintf("Note: Validation will use original constraints (buffer of %.2f removed)\n", buffer_val))
      }
    }

    # Choose validation strategy: adaptive (tiered) or standard (full k)
    if (validation_adaptive) {
      if (verbose) {
        cat(sprintf("Using ADAPTIVE validation (tiers: %s, min_stop: %d)\n",
                    paste(validation_tier_sizes, collapse = ","), validation_min_stop))
      }
      validation_result <- validate_feasible_designs_adaptive(
        wrapper = wrapper,
        history = history_s1,
        objective = objective,
        constraints = constraints_s1,
        fidelity_levels = fidelity_levels,
        validation_fidelity = validation_fidelity,
        tier_sizes = validation_tier_sizes,
        min_validated_to_stop = validation_min_stop,
        seed = seed + 5000,
        verbose = verbose,
        original_constraints = original_constraints_s1
      )
    } else {
      validation_result <- validate_feasible_designs(
        wrapper = wrapper,
        history = history_s1,
        objective = objective,
        constraints = constraints_s1,  # Keep buffered for reference
        fidelity_levels = fidelity_levels,
        validation_fidelity = validation_fidelity,
        k = validation_k,
        seed = seed + 5000,
        verbose = verbose,
        original_constraints = original_constraints_s1  # Use unbuffered for feasibility check
      )
    }

    diagnostics$validation <- validation_result

    if (!is.na(validation_result$validation_rate) &&
        validation_result$validation_rate >= validation_threshold) {
      # SUCCESS: At least some designs validated
      if (verbose) {
        cat(sprintf("\n*** VALIDATION SUCCESS: %.0f%% of top designs validated (threshold: %.0f%%) ***\n",
                    100 * validation_result$validation_rate,
                    100 * validation_threshold))
        cat("Skipping Stages 2 and 3 - returning best validated design\n\n")
      }

      skip_remaining_stages <- TRUE

    } else {
      # FAILED: Validation rate too low or NA
      if (verbose) {
        rate_str <- if (is.na(validation_result$validation_rate)) "NA" else
          sprintf("%.0f%%", 100 * validation_result$validation_rate)
        cat(sprintf("\n*** VALIDATION FAILED: %s validated (threshold: %.0f%%) ***\n",
                    rate_str, 100 * validation_threshold))
        cat("Proceeding to Stage 2 in RECOVERY MODE\n")
        cat("  - Bounds will NOT be narrowed (low-fidelity region unreliable)\n")
        cat("  - Using original Stage 1 bounds\n\n")
      }

      recovery_mode <- TRUE
      # Disable bound narrowing - critical for recovery mode
      enable_bound_narrowing <- FALSE
    }

    diagnostics$validation_success <- skip_remaining_stages
    diagnostics$recovery_mode <- recovery_mode
  }

  # ========================================================================
  # EARLY EXIT: If validation succeeded, skip S2/S3 and return
  # Can be disabled with BO_DISABLE_EARLY_EXIT=TRUE for comparison studies
  # ========================================================================

  # Check environment variable to disable early exit (for BPM vs BOI comparison studies)
  # Set BO_DISABLE_EARLY_EXIT=TRUE to force Stages 2/3 to run even when validation succeeds
  disable_early_exit <- tolower(Sys.getenv("BO_DISABLE_EARLY_EXIT", "false")) == "true"

  # Log when early exit is disabled but would have triggered
  if (disable_early_exit && skip_remaining_stages && !is.null(validation_result$best_validated) && verbose) {
    cat("\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("EARLY EXIT DISABLED (BO_DISABLE_EARLY_EXIT=TRUE)\n")
    cat("Would have skipped S2/S3 due to validation success, but continuing...\n")
    cat("═══════════════════════════════════════════════════════════════\n\n")
  }

  if (skip_remaining_stages && !is.null(validation_result$best_validated) && !disable_early_exit) {

    best_theta_overall <- validation_result$best_validated$theta
    best_objective_overall <- validation_result$best_validated$objective

    # Build minimal fit objects for skipped stages
    fit_stage2 <- list(
      history = tibble::tibble(),
      best_theta = NULL,
      best_objective = NA_real_,
      skipped = TRUE,
      skip_reason = "validation_success"
    )
    fit_stage3 <- fit_stage2

    # Combine histories (S1 + validation)
    history_s1_with_validation <- dplyr::bind_rows(
      history_s1 %>% dplyr::mutate(stage = "stage1"),
      validation_result$validation_history
    )

    # Build verification from validation result - include full metrics
    verification <- list(
      metrics = validation_result$best_validated$metrics,  # Full metrics object
      objective = validation_result$best_validated$objective,
      fidelity = validation_result$best_validated$fidelity,
      n_rep = validation_result$best_validated$n_rep,
      source = "validation_phase"
    )

    # Runtime summary
    total_runtime <- runtime_s1 + validation_result$runtime_min

    summary_df <- data.frame(
      stage = c("Stage 1: Coarse", "Validation", "Stage 2: SKIPPED", "Stage 3: SKIPPED", "TOTAL"),
      evaluations = c(nrow(history_s1), nrow(validation_result$validated_designs), 0, 0,
                      nrow(history_s1) + nrow(validation_result$validated_designs)),
      runtime_min = c(runtime_s1, validation_result$runtime_min, 0, 0, total_runtime),
      feasible_pct = c(
        sprintf("%.1f%%", feas_rate_s1),
        sprintf("%.1f%%", 100 * validation_result$validation_rate),
        "N/A", "N/A",
        sprintf("%.1f%%", feas_rate_s1)
      ),
      best_objective = c(best_objective_s1, validation_result$best_validated$objective,
                        NA, NA, validation_result$best_validated$objective),
      stringsAsFactors = FALSE
    )
    names(summary_df)[5] <- paste0("best_", objective)

    if (verbose) {
      cat("\n")
      cat("═══════════════════════════════════════════════════════════════\n")
      cat("EARLY SUCCESS: Validation passed - skipping Stages 2 and 3\n")
      cat("═══════════════════════════════════════════════════════════════\n")
      cat(sprintf("Best validated design: %s = %.1f\n", objective, best_objective_overall))
      cat(sprintf("  Power: %.3f\n", validation_result$best_validated$power))
      cat(sprintf("  Type I: %.3f\n", validation_result$best_validated$type1))
      cat(sprintf("Total runtime: %.1f min\n", total_runtime))
      cat(sprintf("Total evaluations: %d (saved ~%d by skipping S2/S3)\n",
                  nrow(history_s1) + nrow(validation_result$validated_designs),
                  budget_s2 + budget_s3))
      cat("\n")
    }

    # Save results
    if (!dir.exists(results_dir)) dir.create(results_dir, recursive = TRUE)

    result <- list(
      fit_stage1 = fit_stage1,
      fit_stage2 = fit_stage2,
      fit_stage3 = fit_stage3,
      history_combined = history_s1_with_validation,
      best_theta = best_theta_overall,
      best_objective = best_objective_overall,
      verification = verification,
      percentiles = NULL,
      summary_df = summary_df,
      diagnostics = diagnostics,
      fixed_params = list(stage2 = list(), stage3 = list()),
      bounds = list(
        stage1 = bounds_stage1,
        stage2 = bounds_stage1,  # Not used
        stage3 = bounds_stage1   # Not used
      ),
      constraints = list(
        stage1 = constraints_s1,
        stage2 = constraints_s1,
        stage3 = constraints_s1
      ),
      early_exit = TRUE,
      early_exit_reason = "validation_success"
    )

    # Save outputs (with fallback to uncompressed if gzip fails)
    rds_path <- file.path(results_dir, paste0(scenario_name, "_warmstart_result.rds"))
    tryCatch(
      saveRDS(result, rds_path),
      error = function(e) {
        warning("saveRDS (compressed) failed: ", conditionMessage(e), "\n  Retrying with compress=FALSE...")
        tryCatch(
          saveRDS(result, rds_path, compress = FALSE),
          error = function(e2) warning("saveRDS (uncompressed) also failed: ", conditionMessage(e2))
        )
      }
    )
    write.csv(summary_df, file.path(results_dir, paste0(scenario_name, "_summary.csv")),
              row.names = FALSE)

    # Save best design CSV - include all operating characteristics from full metrics
    # Handle both list and vector theta formats safely
    theta_values <- if (is.list(best_theta_overall)) {
      unlist(lapply(best_theta_overall, function(x) if (length(x) == 1) x else NA_real_))
    } else {
      as.numeric(best_theta_overall)
    }
    best_design_df <- data.frame(
      parameter = names(best_theta_overall),
      value = unname(theta_values),
      stringsAsFactors = FALSE
    )

    # Extract all operating characteristics from full metrics
    full_metrics <- validation_result$best_validated$metrics
    # Get all numeric metrics (exclude complex objects like lists/vectors)
    metric_names <- names(full_metrics)
    metric_values <- sapply(metric_names, function(nm) {
      val <- full_metrics[[nm]]
      if (is.numeric(val) && length(val) == 1) as.numeric(val) else NA_real_
    })
    valid_metrics <- !is.na(metric_values)
    oc_df <- data.frame(
      parameter = metric_names[valid_metrics],
      value = unname(metric_values[valid_metrics]),
      stringsAsFactors = FALSE
    )

    combined_df <- dplyr::bind_rows(
      cbind(best_design_df, type = "design_parameter"),
      cbind(oc_df, type = "operating_characteristic")
    )
    write.csv(combined_df,
              file.path(results_dir, paste0(scenario_name, "_best_design.csv")),
              row.names = FALSE)

    # Save feasible designs - drop list columns for CSV compatibility
    feasible_designs <- history_s1 %>%
      dplyr::filter(feasible == TRUE) %>%
      dplyr::mutate(stage = "Stage 1")
    if (nrow(feasible_designs) > 0) {
      # Remove list columns before writing CSV
      list_cols <- sapply(feasible_designs, is.list)
      feasible_designs_csv <- feasible_designs[, !list_cols, drop = FALSE]
      write.csv(feasible_designs_csv,
                file.path(results_dir, paste0(scenario_name, "_feasible_designs.csv")),
                row.names = FALSE)
    }

    if (verbose) {
      cat(sprintf("Results saved to: %s/\n", results_dir))
    }

    return(result)
  }

  # ========================================================================
  # STAGE 1 → STAGE 2 TRANSITION
  # ========================================================================

  # Determine bounds for stage 2
  # Track whether bounds are adaptive (can be widened) or user-provided (must not be widened)
  bounds_stage2_is_adaptive <- FALSE

  # RECOVERY MODE: If validation failed, use original S1 bounds without narrowing
  if (recovery_mode) {
    if (verbose) {
      cat("\n───────────────────────────────────────────────────────────────\n")
      cat("STAGE 2: RECOVERY MODE\n")
      cat("───────────────────────────────────────────────────────────────\n")
      cat("Using original Stage 1 bounds (validation failed, narrowing disabled)\n\n")
    }
    bounds_stage2 <- bounds_stage1
    fixed_params_s2 <- list()
    bounds_stage2_is_adaptive <- FALSE  # Don't widen in recovery mode
    diagnostics$stage1_transition <- list(
      recovery_mode = TRUE,
      reason = "validation_failed"
    )

  } else if (!is.null(stage_transition_fn) && is.null(bounds_stage2)) {
    if (verbose) {
      cat("Adaptive bounds refinement for Stage 2...\n")
    }

    transition_result <- stage_transition_fn(
      history = history_s1,
      current_bounds = bounds_stage1,
      verbose = verbose
    )

    bounds_stage2 <- transition_result$refined_bounds
    fixed_params_s2 <- transition_result$fixed_params
    diagnostics$stage1_transition <- transition_result$diagnostics
    bounds_stage2_is_adaptive <- TRUE  # Can be widened if needed

    # Normalize refined bounds before Stage 2
    bounds_stage2 <- normalize_bounds(bounds_stage2, param_names_s1)

  } else if (is.null(bounds_stage2)) {
    # Use stage 1 bounds as fallback
    bounds_stage2 <- bounds_stage1
    fixed_params_s2 <- list()
    bounds_stage2_is_adaptive <- TRUE  # Fallback to S1 bounds can be widened
    if (verbose) cat("Using Stage 1 bounds for Stage 2 (no adaptation).\n")

  } else {
    # User-provided bounds - validate using own names (Stage 2 may intentionally
    # drop parameters relative to Stage 1, e.g. globals.yml Stage 2 is 6D while
    # Stage 1 is 8D)
    bounds_stage2 <- normalize_bounds(bounds_stage2)
    bounds_stage2_is_adaptive <- FALSE  # User bounds must NOT be widened
    if (verbose) cat("Using pre-specified bounds for Stage 2.\n")

    # Identify parameters in Stage 1 but not in Stage 2 — fix at best values
    dropped_params_s2 <- setdiff(param_names_s1, names(bounds_stage2))
    fixed_params_s2 <- list()
    if (length(dropped_params_s2) > 0) {
      for (p in dropped_params_s2) {
        if (!is.null(fit_stage1$best_theta) && p %in% names(fit_stage1$best_theta)) {
          fixed_params_s2[[p]] <- fit_stage1$best_theta[[p]]
        }
      }
      if (verbose && length(fixed_params_s2) > 0) {
        cat(sprintf("  Fixing %d params from Stage 1 best: %s\n",
                    length(fixed_params_s2),
                    paste(sprintf("%s=%.3f", names(fixed_params_s2),
                                 unlist(fixed_params_s2)), collapse = ", ")))
      }
    }
  }

  # ========================================================================
  # DIMENSION REDUCTION (Optional - skip in recovery mode)
  # ========================================================================

  dim_reduction_result <- NULL

  # Skip dimension reduction in recovery mode (low-fidelity estimates are unreliable)
  if (dimension_reduction && !recovery_mode) {
    if (verbose) {
      cat("\n───────────────────────────────────────────────────────────────\n")
      cat("DIMENSION REDUCTION: Analyzing Parameter Importance\n")
      cat("───────────────────────────────────────────────────────────────\n\n")
    }

    dim_reduction_result <- analyze_for_dimension_reduction(
      history = history_s1,
      bounds = bounds_stage2,
      objective = objective,
      importance_threshold = importance_threshold,
      min_evaluations = min_importance_evals,
      min_feasible = max(10, 2 * length(bounds_stage2)),
      verbose = verbose
    )

    if (dim_reduction_result$reduction_applied) {
      # Update bounds and fixed params for Stage 2
      bounds_stage2 <- dim_reduction_result$reduced_bounds

      # Merge dimension reduction fixed params with any existing fixed params
      fixed_params_s2 <- c(fixed_params_s2, dim_reduction_result$fixed_params)

      # Store in diagnostics
      diagnostics$dimension_reduction <- dim_reduction_result

      if (verbose) {
        cat("\n  Dimension reduction will be applied to Stages 2 and 3\n")
      }
    } else {
      diagnostics$dimension_reduction <- list(
        reduction_applied = FALSE,
        reason = dim_reduction_result$diagnostics$reason_skipped
      )
    }

    cat("\n")
  } else if (recovery_mode) {
    # Skip dimension reduction in recovery mode
    diagnostics$dimension_reduction <- list(
      reduction_applied = FALSE,
      reason = "recovery_mode_skipped"
    )
    if (verbose) {
      cat("Skipping dimension reduction (recovery mode)\n")
    }
  }

  # ========================================================================
  # CONSERVATIVE BOUND NARROWING (Stage 1 → Stage 2)
  # Note: Already disabled in recovery mode via enable_bound_narrowing = FALSE
  # ========================================================================

  # CRITICAL: Do NOT narrow bounds if S1 found 0 feasible designs
  # Near-feasible designs might be misleading and narrow toward the wrong region
  # Only narrow if we have at least some feasible designs to guide the narrowing
  s1_has_feasibles <- n_feasible_s1 > 0

  if (enable_bound_narrowing && bounds_stage2_is_adaptive && s1_has_feasibles) {
    if (verbose) {
      cat("Applying conservative bound narrowing for Stage 2...\n")
    }

    # Compute minimum points needed for GP - use this to guide narrowing aggressiveness
    dim_s2 <- length(bounds_stage2)
    min_points_for_gp <- dim_s2 + 2

    # Softer narrowing when feasibility is low to preserve more history
    # Dynamically adjust based on feasibility rate
    # NOTE: Use local proportion variable to avoid overwriting feas_rate_s1 (which is on 0-100 scale for display)
    feas_prop_s1 <- feas_rate_s1 / 100  # Convert percentage to proportion for threshold comparisons

    # More conservative settings when feasibility is low
    dynamic_soften_threshold <- if (feas_prop_s1 < 0.15) 0.30 else 0.15
    dynamic_soften_factor <- if (feas_prop_s1 < 0.15) 0.25 else 0.40
    dynamic_min_width <- max(narrowing_min_width_frac, if (feas_prop_s1 < 0.20) 0.50 else 0.35)

    narrowing_result_s2 <- narrow_bounds_conservative(
      history = history_s1,
      bounds = bounds_stage2,
      original_bounds = bounds_stage1,
      quantile_range = narrowing_quantile_range,
      min_width_frac = dynamic_min_width,
      min_feasible = narrowing_min_feasible,
      soften_threshold = dynamic_soften_threshold,
      soften_factor = dynamic_soften_factor,
      verbose = verbose
    )

    bounds_stage2 <- narrowing_result_s2$bounds
    diagnostics$narrowing_s1_s2 <- narrowing_result_s2$diagnostics

    if (verbose && narrowing_result_s2$narrowed) {
      cat("\n")
    }
  } else if (bounds_stage2_is_adaptive && !s1_has_feasibles) {
    # When S1 found 0 feasibles, try WIDENING instead of narrowing
    # Analyze where near-feasible designs hit boundaries and widen in those directions
    if (verbose) {
      cat("Stage 1 found 0 feasible designs - analyzing boundary-hitting for widening...\n")
    }

    widening_result <- analyze_boundary_hitting(
      history = history_s1,
      bounds = bounds_stage2,
      constraints = constraints_s1,
      boundary_threshold = 0.25,
      top_k = 20,
      widen_pct = 0.30,
      verbose = verbose
    )

    if (length(widening_result$widenings) > 0) {
      bounds_stage2 <- widening_result$widened_bounds
      diagnostics$widening_s1_s2 <- widening_result

      if (verbose) {
        cat(sprintf("Applied %d bound widenings for Stage 2\n\n", length(widening_result$widenings)))
      }
    } else if (verbose) {
      cat("No boundary-hitting detected; using original bounds\n\n")
    }
  }

  # ========================================================================
  # STAGE 2 SKIP CHECK
  # ========================================================================

  skip_stage2 <- FALSE
  active_dims_s2 <- length(bounds_stage2)

  skip_s2_result <- should_skip_stage(
    active_dims = active_dims_s2,
    dim_threshold = skip_stage_dim_threshold,
    prev_stage_history = history_s1,
    prev_converged = s1_convergence$converged,
    objective = objective,
    improvement_threshold = early_stop_tol,
    patience = early_stop_patience %||% 5,
    verbose = verbose
  )

  if (skip_s2_result$skip) {
    skip_stage2 <- TRUE
    diagnostics$stage2_skipped <- skip_s2_result
  }

  # ========================================================================
  # FILTER HISTORY FOR NEW CONSTRAINTS (Constraint Layering)
  # ========================================================================

  # Identify constraints added in Stage 2 that weren't in Stage 1
  new_constraints_s2 <- constraints_s2[!names(constraints_s2) %in% names(constraints_s1)]

  if (length(new_constraints_s2) > 0 && verbose) {
    cat("Stage 2 adds constraints:", paste(names(new_constraints_s2), collapse = ", "), "\n")
  }

  # ========================================================================
  # STAGE 2: Medium Refinement
  # ========================================================================

  if (skip_stage2) {
    if (verbose) {
      cat("\n───────────────────────────────────────────────────────────────\n")
      cat("STAGE 2: SKIPPED (", skip_s2_result$reason, ")\n")
      cat("───────────────────────────────────────────────────────────────\n\n")
    }

    # Carry forward best design/diagnostics but record zero new evaluations
    fit_stage2 <- fit_stage1
    fit_stage2$history <- fit_stage1$history[0, , drop = FALSE]
    history_s2 <- fit_stage1$history[0, , drop = FALSE]
    runtime_s2 <- 0
    n_feasible_s2 <- 0
    feas_rate_s2 <- 0
    best_objective_s2 <- best_objective_s1
    s2_convergence <- s1_convergence

  } else {
    if (verbose) {
      cat("\n───────────────────────────────────────────────────────────────\n")
      cat("STAGE 2: Medium Refinement (", length(bounds_stage2), "D)\n")
      cat("───────────────────────────────────────────────────────────────\n\n")
    }

    # Build wrapper for stage 2 with fixed parameters
    wrapper_stage2 <- if (length(fixed_params_s2) > 0) {
      create_fixed_param_wrapper(wrapper, fixed_params_s2)
    } else {
      wrapper
    }

  # Filter Stage 1 history to Stage 2 bounds for warm-starting
  # Guard: Skip warm-start if zero feasibles to avoid dimension mismatches
  n_feas_s1 <- sum(fit_stage1$history$feasible, na.rm = TRUE)

  if (n_feas_s1 == 0) {
    if (verbose) {
      cat("Skipping warm-start for Stage 2 (0 feasibles in Stage 1)\n")
    }
    initial_history_s2 <- NULL
  } else {
    # CRITICAL: When dimension reduction fixes parameters, we must first filter
    # the history to only include rows where fixed parameters match the fixed values.
    # Otherwise, the surrogate would be trained on data from different parameter regions.
    history_for_warmstart <- fit_stage1$history

    if (length(fixed_params_s2) > 0) {
      if (verbose) {
        cat("Filtering history to match fixed parameter values...\n")
      }
      history_for_warmstart <- filter_history_by_fixed_params(
        history = history_for_warmstart,
        fixed_params = fixed_params_s2,
        bounds = bounds_stage2,  # Use bounds for tolerance scaling
        tolerance = 0.10,  # 10% of bounds range
        min_retained = 10,  # Keep at least 10 via k-nearest fallback
        verbose = verbose
      )

      if (is.null(history_for_warmstart) || nrow(history_for_warmstart) == 0) {
        if (verbose) {
          cat("  No history rows match fixed params - Stage 2 will use random initialization\n")
        }
        initial_history_s2 <- NULL
      }
    }

    # Filter history for new constraints (constraint layering)
    # Drop rows that don't have the new constraint metrics
    if (!is.null(history_for_warmstart) && nrow(history_for_warmstart) > 0 &&
        length(new_constraints_s2) > 0) {
      filter_result_s2 <- filter_history_for_new_constraints(
        history = history_for_warmstart,
        new_constraints = new_constraints_s2,
        verbose = verbose
      )
      history_for_warmstart <- filter_result_s2$history
      diagnostics$constraint_filter_s2 <- filter_result_s2
    }

    # Only proceed with bounds filtering if we still have history
    if (!is.null(history_for_warmstart) && nrow(history_for_warmstart) > 0) {
      # Check if history has variance estimates for hetGP preference
      has_variance_s1 <- "variance" %in% names(history_for_warmstart) &&
                         any(!is.na(history_for_warmstart$variance))

      # Compute minimum points needed for GP fitting (with hetGP discount if available)
      min_points_s2 <- compute_dimension_thresholds(
        d = length(bounds_stage2),
        profile = scaling_profile,
        has_variance = has_variance_s1
      )$min_points_gp

      if (bounds_stage2_is_adaptive) {
        # Adaptive bounds: can widen if needed to retain enough history points
        safeguard_result <- ensure_sufficient_history(
          history = history_for_warmstart,
          bounds = bounds_stage2,
          min_points = min_points_s2,
          max_iterations = 5,
          expand_pct = 0.10,
          original_bounds = bounds_stage1,
          verbose = verbose
        )

        initial_history_s2 <- safeguard_result$filtered_history
        bounds_stage2 <- safeguard_result$final_bounds  # May be widened

        if (!safeguard_result$success && verbose) {
          cat(sprintf("  ⚠️  Stage 2: Only %d points (need %d for GP). May fall back to random init.\n",
                      if (is.null(initial_history_s2)) 0 else nrow(initial_history_s2),
                      min_points_s2))
        }
      } else {
        # User-provided bounds: DO NOT widen - just filter and skip warm-start if insufficient
        initial_history_s2 <- filter_history_to_bounds(
          history = history_for_warmstart,
          new_bounds = bounds_stage2,
          verbose = verbose
        )

        n_retained <- if (is.null(initial_history_s2)) 0 else nrow(initial_history_s2)
        if (n_retained < min_points_s2) {
          if (verbose) {
            cat(sprintf("  ⚠️  Only %d points within user-provided bounds (need %d). Skipping warm-start.\n",
                        n_retained, min_points_s2))
          }
          initial_history_s2 <- NULL  # Skip warm-start, use random init
        }
      }
    } else {
      initial_history_s2 <- NULL
    }
  }

  # Guard: Ensure empty histories are NULL (filter_history_to_bounds can return empty tibble)
  if (!is.null(initial_history_s2) && nrow(initial_history_s2) == 0) {
    initial_history_s2 <- NULL
  }

  # CRITICAL: Handle budget edge case AND unique design requirement
  # 1. When budget <= nrow(initial_history), bo_calibrate skips the BO loop
  # 2. Kriging requires n_unique > n_params (more unique designs than dimensions)
  # Solution: Keep enough rows to ensure at least 1 BO iteration AND enough unique designs
  # BUT: Always cap at budget - 1 to guarantee at least one BO iteration
  if (!is.null(initial_history_s2) && nrow(initial_history_s2) >= budget_s2) {
    n_params <- length(bounds_stage2)
    min_unique_for_kriging <- n_params + 2  # Need n > d for kriging, add buffer

    # First, deduplicate by theta_id, keeping best per design
    # Priority: feasible > higher fidelity > lower objective
    deduped <- initial_history_s2 %>%
      mutate(fidelity_rank = case_when(
        fidelity == "high" ~ 3L,
        fidelity == "med" ~ 2L,
        TRUE ~ 1L
      )) %>%
      arrange(desc(feasible), desc(fidelity_rank), objective) %>%
      distinct(theta_id, .keep_all = TRUE) %>%
      select(-fidelity_rank)

    n_unique <- nrow(deduped)

    # Compute ideal keep_n but ALWAYS cap at budget - 1 to ensure BO runs
    ideal_keep_n <- max(min_unique_for_kriging, budget_s2 - batch_size)
    keep_n <- min(ideal_keep_n, budget_s2 - 1)

    # Warn if we can't meet kriging requirement due to budget constraint
    if (keep_n < min_unique_for_kriging) {
      warning(sprintf(
        "[WARMSTART] Stage 2: Budget (%d) too small for %dD problem. Keeping %d designs (need %d for kriging). GP may be unstable.",
        budget_s2, n_params, keep_n, min_unique_for_kriging
      ), immediate. = TRUE, call. = FALSE)
    }

    if (verbose) {
      cat(sprintf("  ⚠️  initial_history (%d rows, %d unique) >= budget (%d). ",
                  nrow(initial_history_s2), n_unique, budget_s2))
      cat(sprintf("Keeping %d unique designs (min for %dD kriging: %d).\n",
                  min(keep_n, n_unique), n_params, min_unique_for_kriging))
    }

    # Use deduplicated history (sorted by feasibility then objective)
    initial_history_s2 <- head(deduped, keep_n)

    # Warn if still too few unique designs (after head)
    if (nrow(initial_history_s2) <= n_params) {
      warning(sprintf(
        "[WARMSTART] Only %d unique designs for %dD problem. Kriging may fail. Consider increasing budget.",
        nrow(initial_history_s2), n_params
      ), immediate. = TRUE, call. = FALSE)
    }
  }

  # Extract constraint names for prepare_initial_history (use Stage 2 constraints for warm-start)
  constraint_names_s2 <- names(constraints_s2)

  # CRITICAL: Prepare initial_history with ALL required columns for bo_calibrate
  # This is the SINGLE POINT OF RESPONSIBILITY for schema compliance.
  # Ensures: theta, unit_x, metrics, variance, theta_id, n_rep, etc.
  if (!is.null(initial_history_s2)) {
    initial_history_s2 <- prepare_initial_history(
      history = initial_history_s2,
      bounds = bounds_stage2,
      objective = objective,
      constraint_names = constraint_names_s2,
      verbose = verbose
    )

    # SAFEGUARD: After prepare_initial_history drops NA rows, check if we still have enough
    # for kriging. Instead of clearing, AUGMENT with evaluated random designs.
    n_params_s2 <- length(bounds_stage2)
    min_for_kriging_s2 <- n_params_s2 + 2
    n_remaining_s2 <- if (is.null(initial_history_s2)) 0 else nrow(initial_history_s2)

    if (n_remaining_s2 > 0 && n_remaining_s2 < min_for_kriging_s2) {
      n_augment <- min_for_kriging_s2 - n_remaining_s2
      if (verbose) {
        cat(sprintf("  ⚠️  Only %d evaluations after NA removal (need %d for %dD kriging).\n",
                    n_remaining_s2, min_for_kriging_s2, n_params_s2))
        cat(sprintf("  → Augmenting with %d random evaluations (preserving %d feasible designs)\n",
                    n_augment, sum(initial_history_s2$feasible, na.rm = TRUE)))
      }

      # Generate and evaluate random designs to reach minimum
      initial_history_s2 <- augment_with_evaluated_designs(
        history = initial_history_s2,
        wrapper = wrapper_stage2,
        bounds = bounds_stage2,
        n_augment = n_augment,
        fidelity = names(fidelity_stage2)[1],  # Use lowest fidelity for speed
        objective = objective,
        constraint_names = constraint_names_s2,
        seed = seed + 500,
        verbose = verbose
      )
    }
  }

  start_time_s2 <- Sys.time()

  # Filter integer_params to only include parameters still in Stage 2 bounds
  # Fixed parameters shouldn't be in integer_params or BATON may create NA entries
  integer_params_s2 <- if (!is.null(integer_params)) {
    setdiff(integer_params[integer_params %in% names(bounds_stage2)], names(fixed_params_s2))
  } else {
    NULL
  }

  # Configure early stopping for Stage 2 (only if explicitly requested)
  stopping_config_s2 <- if (!is.null(early_stop_patience)) {
    BATON::init_stopping_config(
      enabled = TRUE,
      min_init = max(20, n_init),
      check_every = batch_size * early_stop_patience,
      metrics = "objective",
      threshold = early_stop_tol,
      window = early_stop_patience,
      verbose = verbose
    )
  } else {
    NULL
  }

  # Configure early stopping for BO loop (Stage 2)
  # Only enable if early_stop_patience is explicitly set (non-NULL)
  # UPDATED: Increased caps from 5/15 to 10/30 to avoid premature convergence (AE revision)
  early_stop_config_s2 <- if (!is.null(early_stop_patience)) {
    n_params_s2 <- length(bounds_stage2)
    bo_early_stop_patience_s2 <- min(max(10, n_params_s2 * 4), 30)
    list(
      enabled = TRUE,
      patience = bo_early_stop_patience_s2,
      threshold = early_stop_tol %||% 1e-4,
      consecutive = 5  # INCREASED from 3
    )
  } else {
    NULL
  }

  fit_stage2 <- BATON::bo_calibrate(
    sim_fun = wrapper_stage2,
    bounds = bounds_stage2,
    objective = objective,
    constraints = constraints_s2,
    initial_history = initial_history_s2,  # NEW: Reuse Stage 1 evaluations
    n_init = n_init,  # Ignored if initial_history is provided
    q = batch_size,
    budget = budget_s2,
    init_stopping = stopping_config_s2,
    early_stop = early_stop_config_s2,
    fidelity_levels = fidelity_stage2,
    fidelity_costs = fidelity_costs_stage2,
    fidelity_method = "adaptive",
    integer_params = integer_params_s2,
    incumbent_method = incumbent_method,
    seed = seed + 1000,  # Different seed
    verbose = verbose
  )

  runtime_s2 <- as.numeric(difftime(Sys.time(), start_time_s2, units = "mins"))
  history_s2 <- fit_stage2$history

  # Feasibility metrics
  feasible_s2 <- history_s2[history_s2$feasible, , drop = FALSE]
  n_feasible_s2 <- nrow(feasible_s2)
  feas_rate_s2 <- 100 * n_feasible_s2 / nrow(history_s2)

  best_objective_s2 <- if (n_feasible_s2 > 0) {
    min(feasible_s2$objective, na.rm = TRUE)
  } else {
    NA_real_
  }

    if (verbose) {
      # PERFORMANCE: Buffer stage 2 completion output
      s2_lines <- c(
        "",
        "Stage 2 Complete:",
        sprintf("  Evaluations: %d", nrow(history_s2)),
        sprintf("  Feasible:    %d (%.1f%%)", n_feasible_s2, feas_rate_s2),
        sprintf("  Runtime:     %.1f min", runtime_s2),
        if (n_feasible_s2 > 0) sprintf("  Best %s: %.1f", objective, safe_round(best_objective_s2, 1))
        else sprintf("  Best %s:  TBD (no feasible designs)", objective),
        ""
      )
      cat(paste(s2_lines, collapse = "\n"), "\n")
    }

    # Check Stage 2 convergence
    s2_convergence <- check_stage_convergence(
      history = history_s2,
      objective = objective,
      patience = early_stop_patience %||% 5,
      improvement_threshold = early_stop_tol,
      acq_flatline_threshold = acq_flatline_threshold
    )

    if (s2_convergence$converged && verbose) {
      cat("  Stage 2 converged:", s2_convergence$reason, "\n\n")
    }
  }  # End of skip_stage2 else block

  diagnostics$s2_convergence <- s2_convergence

  # ========================================================================
  # STAGE 2 → STAGE 3 TRANSITION
  # ========================================================================

  # Determine bounds for stage 3
  # Track whether bounds are adaptive (can be widened) or user-provided (must not be widened)
  bounds_stage3_is_adaptive <- FALSE
  active_param_names_s3 <- names(bounds_stage2)  # Reflects any dimension reduction already applied

  if (!is.null(stage_transition_fn) && is.null(bounds_stage3)) {
    if (verbose) {
      cat("Adaptive bounds refinement for Stage 3...\n")
    }

    # Combine stage 1 and 2 history for better adaptation
    # Use combine_histories to normalize schemas (unpack theta) before binding
    history_combined_s1_s2 <- combine_histories(
      histories = list(history_s1, history_s2),
      param_names = names(bounds_stage2)
    )

    transition_result <- stage_transition_fn(
      history = history_combined_s1_s2,
      current_bounds = bounds_stage2,
      verbose = verbose
    )

    bounds_stage3 <- transition_result$refined_bounds
    fixed_params_s3 <- transition_result$fixed_params
    diagnostics$stage2_transition <- transition_result$diagnostics
    bounds_stage3_is_adaptive <- TRUE  # Can be widened if needed

    # Normalize refined bounds before Stage 3
    # Use the active parameter set (respects dimension reduction from Stage 1)
    bounds_stage3 <- normalize_bounds(bounds_stage3, active_param_names_s3)

    # Merge dimension reduction fixed params (if any)
    if (!is.null(dim_reduction_result) && dim_reduction_result$reduction_applied) {
      fixed_params_s3 <- c(fixed_params_s3, dim_reduction_result$fixed_params)
      # Also remove fixed params from bounds
      bounds_stage3 <- bounds_stage3[!names(bounds_stage3) %in% names(dim_reduction_result$fixed_params)]
    }

  } else if (is.null(bounds_stage3)) {
    # Use stage 2 bounds as fallback (already has dimension reduction applied)
    bounds_stage3 <- bounds_stage2
    fixed_params_s3 <- fixed_params_s2
    bounds_stage3_is_adaptive <- TRUE  # Fallback bounds can be widened
    if (verbose) cat("Using Stage 2 bounds for Stage 3 (no adaptation).\n")

  } else {
    # User-provided bounds - validate using own names (Stage 3 may intentionally
    # drop parameters relative to Stage 2, e.g. globals.yml Stage 3 is 6D while
    # Stage 2 in recovery mode stays 8D)
    bounds_stage3 <- normalize_bounds(bounds_stage3)
    bounds_stage3_is_adaptive <- FALSE  # User bounds must NOT be widened
    if (verbose) cat("Using pre-specified bounds for Stage 3.\n")

    # Identify parameters in Stage 2 but not in Stage 3 — fix at best values
    dropped_params <- setdiff(names(bounds_stage2), names(bounds_stage3))
    fixed_params_s3 <- list()
    if (length(dropped_params) > 0) {
      for (p in dropped_params) {
        if (!is.null(fit_stage2$best_theta) && p %in% names(fit_stage2$best_theta)) {
          fixed_params_s3[[p]] <- fit_stage2$best_theta[[p]]
        } else if (p %in% names(fixed_params_s2)) {
          fixed_params_s3[[p]] <- fixed_params_s2[[p]]
        }
      }
      if (verbose && length(fixed_params_s3) > 0) {
        cat(sprintf("  Fixing %d params from Stage 2 best: %s\n",
                    length(fixed_params_s3),
                    paste(sprintf("%s=%.3f", names(fixed_params_s3),
                                 unlist(fixed_params_s3)), collapse = ", ")))
      }
    }

    # Also apply dimension reduction fixed params if available
    if (!is.null(dim_reduction_result) && dim_reduction_result$reduction_applied) {
      dim_fixed <- dim_reduction_result$fixed_params
      for (p in names(dim_fixed)) {
        if (!p %in% names(fixed_params_s3)) {
          fixed_params_s3[[p]] <- dim_fixed[[p]]
        }
      }
      bounds_stage3 <- bounds_stage3[!names(bounds_stage3) %in% names(fixed_params_s3)]
    }
  }

  # ========================================================================
  # CONSERVATIVE BOUND NARROWING (Stage 2 → Stage 3)
  # ========================================================================

  # First compute combined feasible count to decide if narrowing is appropriate
  combined_for_narrowing_check <- combine_histories(
    histories = list(history_s1, history_s2),
    param_names = names(bounds_stage3)
  )
  n_feasible_combined <- sum(combined_for_narrowing_check$feasible, na.rm = TRUE)
  has_any_feasibles <- n_feasible_combined > 0

  # Skip narrowing if:
  # - In recovery mode (validation failed - low-fidelity estimates unreliable)
  # - No feasible designs found in S1+S2 combined (near-feasibles may be misleading)
  if (enable_bound_narrowing && bounds_stage3_is_adaptive && !skip_stage2 && !recovery_mode && has_any_feasibles) {
    if (verbose) {
      cat("Applying conservative bound narrowing for Stage 3...\n")
    }

    # Use already-computed combined history
    combined_for_narrowing <- combined_for_narrowing_check

    # Compute minimum points needed for GP - use this to guide narrowing aggressiveness
    dim_s3 <- length(bounds_stage3)
    min_points_for_gp_s3 <- dim_s3 + 2

    # Softer narrowing when feasibility is low to preserve more history
    feas_rate_combined <- n_feasible_combined / nrow(combined_for_narrowing)

    # More conservative settings when feasibility is low
    dynamic_soften_threshold_s3 <- if (feas_rate_combined < 0.15) 0.30 else 0.15
    dynamic_soften_factor_s3 <- if (feas_rate_combined < 0.15) 0.25 else 0.40
    dynamic_min_width_s3 <- max(narrowing_min_width_frac, if (feas_rate_combined < 0.20) 0.50 else 0.35)

    narrowing_result_s3 <- narrow_bounds_conservative(
      history = combined_for_narrowing,
      bounds = bounds_stage3,
      original_bounds = bounds_stage1,
      quantile_range = narrowing_quantile_range,
      min_width_frac = dynamic_min_width_s3,
      min_feasible = narrowing_min_feasible,
      soften_threshold = dynamic_soften_threshold_s3,
      soften_factor = dynamic_soften_factor_s3,
      verbose = verbose
    )

    bounds_stage3 <- narrowing_result_s3$bounds
    diagnostics$narrowing_s2_s3 <- narrowing_result_s3$diagnostics

    if (verbose && narrowing_result_s3$narrowed) {
      cat("\n")
    }
  } else if (verbose && enable_bound_narrowing && bounds_stage3_is_adaptive && !skip_stage2 && !has_any_feasibles) {
    cat("Skipping S2→S3 bound narrowing: 0 feasible designs in S1+S2 combined\n")
    cat("(Near-feasible designs may point to wrong region; using current bounds)\n\n")
  }

  # ========================================================================
  # STAGE 3 SKIP CHECK
  # ========================================================================

  skip_stage3 <- FALSE
  active_dims_s3 <- length(bounds_stage3)

  # If Stage 2 was skipped due to CONVERGENCE, automatically skip Stage 3 as well

  # (if already converged, no point running Stage 3)
  # But if Stage 2 was skipped for other reasons (e.g., low dimensions),
  # Stage 3 might still be valuable for high-fidelity verification
  if (skip_stage2 && grepl("converged", skip_s2_result$reason, ignore.case = TRUE)) {
    skip_stage3 <- TRUE
    skip_s3_result <- list(
      skip = TRUE,
      reason = sprintf("Stage 2 was skipped due to convergence (%s)", skip_s2_result$reason),
      diagnostics = list(
        active_dims = active_dims_s3,
        prev_stage_skipped = TRUE,
        prev_skip_reason = skip_s2_result$reason
      )
    )
    diagnostics$stage3_skipped <- skip_s3_result
    if (verbose) {
      cat("Stage 3 will also be skipped (Stage 2 converged)\n")
    }
  } else if (skip_stage2 && verbose) {
    # Stage 2 was skipped for non-convergence reason (e.g., low dims)
    # Stage 3 will still run for high-fidelity verification
    cat("Stage 2 was skipped (", skip_s2_result$reason, "), but Stage 3 will run for high-fidelity verification\n")
  }

  # Identify constraints added in Stage 3 that weren't in Stage 2
  new_constraints_s3 <- constraints_s3[!names(constraints_s3) %in% names(constraints_s2)]

  if (length(new_constraints_s3) > 0 && verbose) {
    cat("Stage 3 adds constraints:", paste(names(new_constraints_s3), collapse = ", "), "\n")
  }

  # Only run skip checks if not already skipped due to Stage 2 skip
  if (!skip_stage3) {
    skip_s3_result <- should_skip_stage(
      active_dims = active_dims_s3,
      dim_threshold = skip_stage_dim_threshold,
      prev_stage_history = history_s2,
      prev_converged = s2_convergence$converged,
      objective = objective,
      improvement_threshold = early_stop_tol,
      patience = early_stop_patience %||% 5,
      verbose = verbose
    )

    if (skip_s3_result$skip) {
      skip_stage3 <- TRUE
      diagnostics$stage3_skipped <- skip_s3_result
    }
  }  # End of if (!skip_stage3) for skip checks

  # ========================================================================
  # STAGE 3: Tight Optimization
  # ========================================================================

  if (skip_stage3) {
    if (verbose) {
      cat("\n───────────────────────────────────────────────────────────────\n")
      cat("STAGE 3: SKIPPED (", skip_s3_result$reason, ")\n")
      cat("───────────────────────────────────────────────────────────────\n\n")
    }

    # Carry forward best design/diagnostics but record zero new evaluations
    fit_stage3 <- fit_stage2
    fit_stage3$history <- fit_stage2$history[0, , drop = FALSE]
    history_s3 <- fit_stage2$history[0, , drop = FALSE]
    runtime_s3 <- 0
    n_feasible_s3 <- 0
    feas_rate_s3 <- 0
    best_objective_s3 <- best_objective_s2

  } else {
    if (verbose) {
      cat("\n───────────────────────────────────────────────────────────────\n")
      cat("STAGE 3: Tight Optimization (", length(bounds_stage3), "D)\n")
      cat("───────────────────────────────────────────────────────────────\n\n")
    }

    # Build wrapper for stage 3 with fixed parameters
    wrapper_stage3 <- if (length(fixed_params_s3) > 0) {
      create_fixed_param_wrapper(wrapper, fixed_params_s3)
    } else {
      wrapper
    }

    # Filter Stage 1+2 history to Stage 3 bounds for warm-starting
  # Guard: Skip warm-start if zero feasibles to avoid dimension mismatches
  n_feas_s1 <- if (!is.null(fit_stage1$history)) sum(fit_stage1$history$feasible, na.rm = TRUE) else 0
  n_feas_s2 <- if (!is.null(fit_stage2$history)) sum(fit_stage2$history$feasible, na.rm = TRUE) else 0

  if (n_feas_s1 == 0 && n_feas_s2 == 0) {
    if (verbose) {
      cat("Skipping warm-start for Stage 3 (0 feasibles in Stages 1 & 2)\n")
    }
    initial_history_s3 <- NULL
  } else {
    # Use combine_histories to normalize schemas (unpack theta) before binding
    combined_history_s12 <- combine_histories(
      histories = list(fit_stage1$history, fit_stage2$history),
      param_names = names(bounds_stage3)
    )

    # CRITICAL: When dimension reduction fixes parameters, we must filter
    # the history to only include rows where fixed parameters match the fixed values.
    history_for_warmstart_s3 <- combined_history_s12

    if (length(fixed_params_s3) > 0) {
      if (verbose) {
        cat("Filtering history to match fixed parameter values for Stage 3...\n")
      }
      history_for_warmstart_s3 <- filter_history_by_fixed_params(
        history = history_for_warmstart_s3,
        fixed_params = fixed_params_s3,
        bounds = bounds_stage3,  # Use bounds for tolerance scaling
        tolerance = 0.10,  # 10% of bounds range
        min_retained = 10,  # Keep at least 10 via k-nearest fallback
        verbose = verbose
      )

      if (is.null(history_for_warmstart_s3) || nrow(history_for_warmstart_s3) == 0) {
        if (verbose) {
          cat("  No history rows match fixed params - Stage 3 will use random initialization\n")
        }
        initial_history_s3 <- NULL
      }
    }

    # Filter history for new constraints (constraint layering)
    # Drop rows that don't have the new constraint metrics
    if (!is.null(history_for_warmstart_s3) && nrow(history_for_warmstart_s3) > 0 &&
        length(new_constraints_s3) > 0) {
      filter_result_s3 <- filter_history_for_new_constraints(
        history = history_for_warmstart_s3,
        new_constraints = new_constraints_s3,
        verbose = verbose
      )
      history_for_warmstart_s3 <- filter_result_s3$history
      diagnostics$constraint_filter_s3 <- filter_result_s3
    }

    # Only proceed with bounds filtering if we still have history
    if (!is.null(history_for_warmstart_s3) && nrow(history_for_warmstart_s3) > 0) {
      # Check if combined history has variance estimates for hetGP preference
      has_variance_s12 <- "variance" %in% names(history_for_warmstart_s3) &&
                          any(!is.na(history_for_warmstart_s3$variance))

      # Compute minimum points needed for GP fitting (with hetGP discount if available)
      min_points_s3 <- compute_dimension_thresholds(
        d = length(bounds_stage3),
        profile = scaling_profile,
        has_variance = has_variance_s12
      )$min_points_gp

      if (bounds_stage3_is_adaptive) {
        # Adaptive bounds: can widen if needed to retain enough history points
        safeguard_result <- ensure_sufficient_history(
          history = history_for_warmstart_s3,
          bounds = bounds_stage3,
          min_points = min_points_s3,
          max_iterations = 5,
          expand_pct = 0.10,
          original_bounds = bounds_stage1,  # Use original Stage 1 as maximum
          verbose = verbose
        )

        initial_history_s3 <- safeguard_result$filtered_history
        bounds_stage3 <- safeguard_result$final_bounds  # May be widened

        if (!safeguard_result$success && verbose) {
          cat(sprintf("  ⚠️  Stage 3: Only %d points (need %d for GP). May fall back to random init.\n",
                      if (is.null(initial_history_s3)) 0 else nrow(initial_history_s3),
                      min_points_s3))
        }
      } else {
        # User-provided bounds: DO NOT widen - just filter and skip warm-start if insufficient
        initial_history_s3 <- filter_history_to_bounds(
          history = history_for_warmstart_s3,
          new_bounds = bounds_stage3,
          verbose = verbose
        )

        n_retained <- if (is.null(initial_history_s3)) 0 else nrow(initial_history_s3)
        if (n_retained < min_points_s3) {
          if (verbose) {
            cat(sprintf("  ⚠️  Only %d points within user-provided bounds (need %d). Skipping warm-start.\n",
                        n_retained, min_points_s3))
          }
          initial_history_s3 <- NULL  # Skip warm-start, use random init
        }
      }
    } else {
      initial_history_s3 <- NULL
    }
  }

  # Guard: Ensure empty histories are NULL (filter_history_to_bounds can return empty tibble)
  if (!is.null(initial_history_s3) && nrow(initial_history_s3) == 0) {
    initial_history_s3 <- NULL
  }

  # CRITICAL: Handle budget edge case AND unique design requirement
  # 1. When budget <= nrow(initial_history), bo_calibrate skips the BO loop
  # 2. Kriging requires n_unique > n_params (more unique designs than dimensions)
  # Solution: Keep enough rows to ensure at least 1 BO iteration AND enough unique designs
  # BUT: Always cap at budget - 1 to guarantee at least one BO iteration
  if (!is.null(initial_history_s3) && nrow(initial_history_s3) >= budget_s3) {
    n_params <- length(bounds_stage3)
    min_unique_for_kriging <- n_params + 2  # Need n > d for kriging, add buffer

    # First, deduplicate by theta_id, keeping best per design
    # Priority: feasible > higher fidelity > lower objective
    deduped <- initial_history_s3 %>%
      mutate(fidelity_rank = case_when(
        fidelity == "high" ~ 3L,
        fidelity == "med" ~ 2L,
        TRUE ~ 1L
      )) %>%
      arrange(desc(feasible), desc(fidelity_rank), objective) %>%
      distinct(theta_id, .keep_all = TRUE) %>%
      select(-fidelity_rank)

    n_unique <- nrow(deduped)

    # Compute ideal keep_n but ALWAYS cap at budget - 1 to ensure BO runs
    ideal_keep_n <- max(min_unique_for_kriging, budget_s3 - batch_size)
    keep_n <- min(ideal_keep_n, budget_s3 - 1)

    # Warn if we can't meet kriging requirement due to budget constraint
    if (keep_n < min_unique_for_kriging) {
      warning(sprintf(
        "[WARMSTART] Stage 3: Budget (%d) too small for %dD problem. Keeping %d designs (need %d for kriging). GP may be unstable.",
        budget_s3, n_params, keep_n, min_unique_for_kriging
      ), immediate. = TRUE, call. = FALSE)
    }

    if (verbose) {
      cat(sprintf("  ⚠️  initial_history (%d rows, %d unique) >= budget (%d). ",
                  nrow(initial_history_s3), n_unique, budget_s3))
      cat(sprintf("Keeping %d unique designs (min for %dD kriging: %d).\n",
                  min(keep_n, n_unique), n_params, min_unique_for_kriging))
    }

    # Use deduplicated history (sorted by feasibility then objective)
    initial_history_s3 <- head(deduped, keep_n)

    # Warn if still too few unique designs (after head)
    if (nrow(initial_history_s3) <= n_params) {
      warning(sprintf(
        "[WARMSTART] Only %d unique designs for %dD problem. Kriging may fail. Consider increasing budget.",
        nrow(initial_history_s3), n_params
      ), immediate. = TRUE, call. = FALSE)
    }
  }

  # Extract constraint names for Stage 3
  constraint_names_s3 <- names(constraints_s3)

  # CRITICAL: Prepare initial_history with ALL required columns for bo_calibrate
  # This is the SINGLE POINT OF RESPONSIBILITY for schema compliance.
  # Ensures: theta, unit_x, metrics, variance, theta_id, n_rep, etc.
  if (!is.null(initial_history_s3)) {
    initial_history_s3 <- prepare_initial_history(
      history = initial_history_s3,
      bounds = bounds_stage3,
      objective = objective,
      constraint_names = constraint_names_s3,
      verbose = verbose
    )

    # SAFEGUARD: After prepare_initial_history drops NA rows, check if we still have enough
    # for kriging. Instead of clearing, AUGMENT with evaluated random designs.
    n_params_s3 <- length(bounds_stage3)
    min_for_kriging_s3 <- n_params_s3 + 2
    n_remaining_s3 <- if (is.null(initial_history_s3)) 0 else nrow(initial_history_s3)

    if (n_remaining_s3 > 0 && n_remaining_s3 < min_for_kriging_s3) {
      n_augment <- min_for_kriging_s3 - n_remaining_s3
      if (verbose) {
        cat(sprintf("  ⚠️  Only %d evaluations after NA removal (need %d for %dD kriging).\n",
                    n_remaining_s3, min_for_kriging_s3, n_params_s3))
        cat(sprintf("  → Augmenting with %d random evaluations (preserving %d feasible designs)\n",
                    n_augment, sum(initial_history_s3$feasible, na.rm = TRUE)))
      }

      # Generate and evaluate random designs to reach minimum
      initial_history_s3 <- augment_with_evaluated_designs(
        history = initial_history_s3,
        wrapper = wrapper_stage3,
        bounds = bounds_stage3,
        n_augment = n_augment,
        fidelity = names(fidelity_stage3)[1],  # Use lowest fidelity for speed
        objective = objective,
        constraint_names = constraint_names_s3,
        seed = seed + 1500,
        verbose = verbose
      )
    }
  }

  start_time_s3 <- Sys.time()

  # Filter integer_params to only include parameters still in Stage 3 bounds
  # Fixed parameters shouldn't be in integer_params or BATON may create NA entries
  integer_params_s3 <- if (!is.null(integer_params)) {
    setdiff(integer_params[integer_params %in% names(bounds_stage3)], names(fixed_params_s3))
  } else {
    NULL
  }

  # Configure early stopping for Stage 3 (only if explicitly requested)
  stopping_config_s3 <- if (!is.null(early_stop_patience)) {
    BATON::init_stopping_config(
      enabled = TRUE,
      min_init = max(20, n_init),
      check_every = batch_size * early_stop_patience,
      metrics = "objective",
      threshold = early_stop_tol,
      window = early_stop_patience,
      verbose = verbose
    )
  } else {
    NULL
  }

  # Configure early stopping for BO loop (Stage 3)
  # Only enable if early_stop_patience is explicitly set (non-NULL)
  # UPDATED: Increased caps from 5/15 to 10/30 to avoid premature convergence (AE revision)
  early_stop_config_s3 <- if (!is.null(early_stop_patience)) {
    n_params_s3 <- length(bounds_stage3)
    bo_early_stop_patience_s3 <- min(max(10, n_params_s3 * 4), 30)
    list(
      enabled = TRUE,
      patience = bo_early_stop_patience_s3,
      threshold = early_stop_tol %||% 1e-4,
      consecutive = 5  # INCREASED from 3
    )
  } else {
    NULL
  }

  # Wrap Stage 3 in tryCatch to handle GP fitting failures gracefully
  fit_stage3 <- tryCatch({
    BATON::bo_calibrate(
      sim_fun = wrapper_stage3,
      bounds = bounds_stage3,
      objective = objective,
      constraints = constraints_s3,
      initial_history = initial_history_s3,  # NEW: Reuse Stage 1+2 evaluations
      n_init = n_init,  # Ignored if initial_history is provided
      q = batch_size,
      budget = budget_s3,
      init_stopping = stopping_config_s3,
      early_stop = early_stop_config_s3,
      fidelity_levels = fidelity_stage3,
      fidelity_costs = fidelity_costs_stage3,
      fidelity_method = "adaptive",
      integer_params = integer_params_s3,
      incumbent_method = incumbent_method,
      seed = seed + 2000,  # Different seed
      verbose = verbose
    )
  }, error = function(e) {
    if (verbose) {
      cat("\n⚠️  Stage 3 failed with error:\n")
      cat("  ", conditionMessage(e), "\n")
      cat("  → Falling back to Stage 2 results\n\n")
    }
    warning(sprintf(
      "[WARMSTART] Stage 3 GP fitting failed: %s. Using Stage 2 results.",
      conditionMessage(e)
    ), immediate. = TRUE, call. = FALSE)
    # Return a minimal fit object with Stage 2 history as fallback
    list(
      history = history_s2,
      best_theta = fit_stage2$best_theta,
      best_objective = fit_stage2$best_objective,
      stage3_failed = TRUE
    )
  })

  runtime_s3 <- as.numeric(difftime(Sys.time(), start_time_s3, units = "mins"))
  history_s3 <- fit_stage3$history

  # Feasibility metrics
  feasible_s3 <- history_s3[history_s3$feasible, , drop = FALSE]
  n_feasible_s3 <- nrow(feasible_s3)
  feas_rate_s3 <- 100 * n_feasible_s3 / nrow(history_s3)

  best_objective_s3 <- if (n_feasible_s3 > 0) {
    min(feasible_s3$objective, na.rm = TRUE)
  } else {
    NA_real_
  }

    if (verbose) {
      # PERFORMANCE: Buffer stage 3 completion output
      s3_lines <- c(
        "",
        "Stage 3 Complete:",
        sprintf("  Evaluations: %d", nrow(history_s3)),
        sprintf("  Feasible:    %d (%.1f%%)", n_feasible_s3, feas_rate_s3),
        sprintf("  Runtime:     %.1f min", runtime_s3),
        if (n_feasible_s3 > 0) sprintf("  Best %s: %.1f", objective, safe_round(best_objective_s3, 1))
        else sprintf("  Best %s:  TBD (no feasible designs)", objective),
        ""
      )
      cat(paste(s3_lines, collapse = "\n"), "\n")
    }
  }  # End of skip_stage3 else block

  # ========================================================================
  # BEST DESIGN & VERIFICATION
  # ========================================================================

  # Determine best design across all stages by LOWEST objective value
  # (not by stage number - a better design in Stage 1 should beat a worse one in Stage 3)
  best_theta_overall <- NULL
  best_source_stage <- NULL
  best_objective_overall <- Inf

  # Collect valid candidates from each stage
  candidates <- list()

  if (!is.na(best_objective_s1) && !is.null(fit_stage1$best_theta)) {
    candidates$s1 <- list(
      objective = best_objective_s1,
      theta = fit_stage1$best_theta,
      stage = "Stage 1"
    )
  }

  if (!is.na(best_objective_s2) && !is.null(fit_stage2$best_theta)) {
    candidates$s2 <- list(
      objective = best_objective_s2,
      theta = c(fit_stage2$best_theta, fixed_params_s2),
      stage = "Stage 2"
    )
  }

  if (!is.na(best_objective_s3) && !is.null(fit_stage3$best_theta)) {
    candidates$s3 <- list(
      objective = best_objective_s3,
      theta = c(fit_stage3$best_theta, fixed_params_s3),
      stage = "Stage 3"
    )
  }

  # Pick the candidate with the lowest objective
  for (cand in candidates) {
    if (cand$objective < best_objective_overall) {
      best_objective_overall <- cand$objective
      best_theta_overall <- cand$theta
      best_source_stage <- cand$stage
    }
  }

  # Run verification on whichever stage produced the best design
  verification <- NULL
  percentiles <- NULL

  if (!is.null(best_theta_overall)) {
    if (verbose) {
      cat("───────────────────────────────────────────────────────────────\n")
      cat(sprintf("VERIFICATION: High-Fidelity Evaluation (from %s)\n", best_source_stage))
      cat("───────────────────────────────────────────────────────────────\n\n")
    }

    # Convert to list - wrapper may use $notation which fails on named vectors
    best_theta_full <- as.list(best_theta_overall)

    # Run verification with percentile capture (use seed + 10000 for independence from calibration)
    # When scenario_config is provided, this will call evolveTrial directly to get exact percentiles
    verification_result <- run_verification_with_percentiles(
      wrapper = wrapper,
      theta = best_theta_full,
      fidelity = verify_fidelity,
      seed = seed + 10000,
      verbose = verbose,
      scenario_config = scenario_config,
      fidelity_levels = fidelity_levels
    )

    # Extract metrics and percentiles
    verification <- verification_result$metrics
    percentiles <- verification_result$percentiles

    # When recovery mode ran and BO-best fails constraints, prefer validated design
    if (recovery_mode && !is.null(verification) && length(verification) > 0 &&
        !is.null(diagnostics$validation$best_validated)) {

      bo_constraints <- unbuffer_constraints(constraints_s1)
      bo_constraint_tbl <- BATON:::parse_constraints(bo_constraints)
      bo_best_feasible <- BATON:::is_feasible(verification, bo_constraint_tbl)

      if (!bo_best_feasible) {
        validated <- diagnostics$validation$best_validated
        # Save pre-fallback values for logging
        bo_type1 <- verification[["type1"]]
        bo_power <- verification[["power"]]
        bo_stage <- best_source_stage

        if (verbose) {
          cat(sprintf("\n*** FALLBACK: BO-best design INFEASIBLE (type1=%.3f, power=%.3f from %s) ***\n",
                      bo_type1, bo_power, bo_stage))
          cat(sprintf("  Using validated design (rank %s): type1=%.3f, power=%.3f, %s=%.1f\n\n",
                      validated$design_rank %||% "?", validated$type1, validated$power,
                      objective, validated$objective))
        }

        best_theta_overall <- validated$theta
        best_objective_overall <- validated$objective
        best_source_stage <- "Stage 1 (validated fallback)"
        verification <- normalize_metrics(validated$metrics)
        percentiles <- NULL
        diagnostics$validated_fallback_used <- TRUE
      }
    }

    if (!is.null(verification) && length(verification) > 0) {
      if (verbose) {
        # PERFORMANCE: Buffer verification output into single cat() call
        verify_lines <- c(
          "Verified operating characteristics:",
          sprintf("  Power:          %.3f", safe_round(verification["power"], 3)),
          sprintf("  Type I Error:   %.3f", safe_round(verification["type1"], 3)),
          sprintf("  EN:             %.1f", safe_round(verification["EN"], 1)),
          sprintf("  EN (null):      %.1f", safe_round(verification["EN_null"], 1)),
          sprintf("  EN (alt):       %.1f", safe_round(verification["EN_alt"], 1)),
          sprintf("  EE (events):    %.1f", safe_round(verification["EE"], 1)),
          sprintf("  ET:             %.1f", safe_round(verification["ET"], 1)),
          sprintf("  PET (fut|null): %.3f (want high)", safe_round(verification["PET_fut_null"], 3)),
          sprintf("  PET (eff|alt):  %.3f (want high)", safe_round(verification["PET_eff_alt"], 3)),
          sprintf("  PET (eff|null): %.3f (want <0.10)", safe_round(verification["PET_eff_null"], 3)),
          sprintf("  PET (fut|alt):  %.3f (want <0.10)", safe_round(verification["PET_fut_alt"], 3)),
          "",
          "Best design parameters:",
          sapply(names(best_theta_full), function(param) {
            sprintf("  %-15s: %.3f", param, best_theta_full[[param]])
          }),
          ""
        )
        cat(paste(verify_lines, collapse = "\n"), "\n")

        # Report percentiles if captured
        if (!is.null(percentiles) && !all(is.na(percentiles$N_null))) {
          cat("\nSample size percentiles (exact from simulation):\n")
          cat(sprintf("  N under null: min=%.0f, 25th=%.0f, median=%.0f, 75th=%.0f, 90th=%.0f, max=%.0f\n",
                      percentiles$N_null[1], percentiles$N_null[2], percentiles$N_null[3],
                      percentiles$N_null[4], percentiles$N_null[5], percentiles$N_null[6]))
          cat(sprintf("  N under alt:  min=%.0f, 25th=%.0f, median=%.0f, 75th=%.0f, 90th=%.0f, max=%.0f\n\n",
                      percentiles$N_alt[1], percentiles$N_alt[2], percentiles$N_alt[3],
                      percentiles$N_alt[4], percentiles$N_alt[5], percentiles$N_alt[6]))
        }
      }
    } else {
      if (verbose) cat("⚠️  Could not verify design (verification returned NULL)\n\n")
    }
  } else {
    if (verbose) cat("⚠️  No feasible design found in any stage - skipping verification\n\n")
  }

  # ========================================================================
  # SUMMARY
  # ========================================================================

  # Total metrics
  total_evals <- nrow(history_s1) + nrow(history_s2) + nrow(history_s3)
  total_runtime <- runtime_s1 + runtime_s2 + runtime_s3

  # Build summary DataFrame with dynamic objective column name
  objective_col_name <- paste0("best_", objective)

  summary_df <- data.frame(
    stage = c("Stage 1: Coarse", "Stage 2: Medium", "Stage 3: Tight", "TOTAL"),
    evaluations = c(nrow(history_s1), nrow(history_s2), nrow(history_s3), total_evals),
    runtime_min = c(
      safe_round(runtime_s1, 1),
      safe_round(runtime_s2, 1),
      safe_round(runtime_s3, 1),
      safe_round(total_runtime, 1)
    ),
    feasible_pct = c(
      sprintf("%.1f%%", feas_rate_s1),
      sprintf("%.1f%%", feas_rate_s2),
      sprintf("%.1f%%", feas_rate_s3),
      sprintf("%.1f%%", 100 * (n_feasible_s1 + n_feasible_s2 + n_feasible_s3) / total_evals)
    ),
    best_objective_value = c(
      safe_round(best_objective_s1, 1),
      safe_round(best_objective_s2, 1),
      safe_round(best_objective_s3, 1),
      safe_round(coalesce(best_objective_s3, best_objective_s2, best_objective_s1), 1)
    ),
    stringsAsFactors = FALSE
  )

  # Rename objective column to use dynamic name
  names(summary_df)[names(summary_df) == "best_objective_value"] <- objective_col_name

  if (verbose) {
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("SUMMARY\n")
    cat("═══════════════════════════════════════════════════════════════\n\n")
    print(summary_df, row.names = FALSE)
    cat("\n")
  }

  # ========================================================================
  # SAVE RESULTS
  # ========================================================================

  # Combined history - use combine_histories to normalize schemas before binding
  history_combined <- combine_histories(
    histories = list(history_s1, history_s2, history_s3),
    stages = c("stage1", "stage2", "stage3"),
    param_names = names(bounds_stage1)  # Use stage1 bounds as reference for all params
  )

  # Preserve objective from best-design selection / validated fallback (set at lines 3610-3617)
  # Only use coalesce as last resort when no candidate was selected
  if (is.null(best_theta_overall) || best_objective_overall == Inf) {
    best_objective_overall <- coalesce(best_objective_s3, best_objective_s2, best_objective_s1)
  }

  # Save outputs
  # Store percentiles at top level for Quarto template access (fit_obj$percentiles)
  # Templates check: fit_obj$percentiles OR fit_obj$verification$percentiles
  result <- list(
    fit_stage1 = fit_stage1,
    fit_stage2 = fit_stage2,
    fit_stage3 = fit_stage3,
    history_combined = history_combined,
    best_theta = best_theta_overall,
    best_objective = best_objective_overall,
    verification = verification,
    percentiles = percentiles,  # Direct access: fit_obj$percentiles
    summary_df = summary_df,
    diagnostics = diagnostics,
    fixed_params = list(
      stage2 = fixed_params_s2,
      stage3 = fixed_params_s3
    ),
    bounds = list(
      stage1 = bounds_stage1,
      stage2 = bounds_stage2,
      stage3 = bounds_stage3
    ),
    constraints = list(
      stage1 = constraints_s1,
      stage2 = constraints_s2,
      stage3 = constraints_s3
    )
  )

  # Save RDS (with fallback to uncompressed if gzip fails)
  rds_path <- file.path(results_dir, paste0(scenario_name, "_warmstart_result.rds"))
  tryCatch(
    saveRDS(result, rds_path),
    error = function(e) {
      warning("saveRDS (compressed) failed: ", conditionMessage(e), "\n  Retrying with compress=FALSE...")
      tryCatch(
        saveRDS(result, rds_path, compress = FALSE),
        error = function(e2) warning("saveRDS (uncompressed) also failed: ", conditionMessage(e2))
      )
    }
  )

  # Save summary CSV
  write.csv(summary_df, file.path(results_dir, paste0(scenario_name, "_summary.csv")),
            row.names = FALSE)

  # Save best design CSV if available
  if (!is.null(best_theta_overall) && !is.null(verification)) {
    best_design_df <- data.frame(
      parameter = names(best_theta_overall),
      value = unname(unlist(best_theta_overall)),
      stringsAsFactors = FALSE
    )

    # Dynamically extract every numeric scalar metric from the verification
    # vector. Mirrors the validation-success code path at line 2443. Avoids
    # silently dropping new metrics (e.g., weighted_EN_N, EN_max, ET_null,
    # ET_alt, total_n) that previously required updating a hardcoded list.
    metric_names <- names(verification)
    metric_values <- vapply(metric_names, function(nm) {
      v <- verification[[nm]]
      if (is.numeric(v) && length(v) == 1) as.numeric(v) else NA_real_
    }, numeric(1))
    valid_metrics <- !is.na(metric_values)
    oc_df <- data.frame(
      parameter = metric_names[valid_metrics],
      value = unname(metric_values[valid_metrics]),
      stringsAsFactors = FALSE
    )

    combined_df <- dplyr::bind_rows(
      cbind(best_design_df, type = "design_parameter"),
      cbind(oc_df, type = "operating_characteristic")
    )

    write.csv(combined_df,
              file.path(results_dir, paste0(scenario_name, "_best_design.csv")),
              row.names = FALSE)
  }

  # Save all feasible designs CSV
  feasible_designs <- extract_feasible_designs(
    fit_list = list(fit_stage1, fit_stage2, fit_stage3),
    stage_names = c("Stage 1", "Stage 2", "Stage 3")
  )

  if (!is.null(feasible_designs) && nrow(feasible_designs) > 0) {
    # Sort by objective (low to high), then by EN
    if ("objective" %in% names(feasible_designs)) {
      if ("EN" %in% names(feasible_designs)) {
        feasible_designs <- feasible_designs[order(feasible_designs$objective, feasible_designs$EN), ]
      } else {
        feasible_designs <- feasible_designs[order(feasible_designs$objective), ]
      }
    }
    # Format numbers for readability before saving
    feasible_designs <- format_feasible_designs(feasible_designs)
    write.csv(feasible_designs,
              file.path(results_dir, paste0(scenario_name, "_feasible_designs.csv")),
              row.names = FALSE)
  }

  if (verbose) {
    # PERFORMANCE: Buffer final output into single cat() call
    final_lines <- c(
      sprintf("Results saved to: %s", results_dir),
      sprintf("  - %s_warmstart_result.rds", scenario_name),
      sprintf("  - %s_summary.csv", scenario_name)
    )
    if (!is.null(best_theta_overall) && !is.null(verification)) {
      final_lines <- c(final_lines, sprintf("  - %s_best_design.csv", scenario_name))
    }
    if (!is.null(feasible_designs) && nrow(feasible_designs) > 0) {
      final_lines <- c(final_lines, sprintf("  - %s_feasible_designs.csv (%d designs)",
                                             scenario_name, nrow(feasible_designs)))
    }
    final_lines <- c(final_lines,
      "",
      "═══════════════════════════════════════════════════════════════",
      "WARMSTART COMPLETE",
      "═══════════════════════════════════════════════════════════════",
      ""
    )
    cat(paste(final_lines, collapse = "\n"), "\n")
  }

  invisible(result)
}

#' Create wrapper with fixed parameters
#'
#' @param wrapper Original wrapper function
#' @param fixed_params Named list of parameters to fix
#'
#' @return New wrapper function with fixed parameters merged into theta
#'
create_fixed_param_wrapper <- function(wrapper, fixed_params) {
  function(theta, fidelity = "low", seed = NULL, ...) {
    # Merge fixed params into theta
    theta_full <- c(theta, fixed_params)
    wrapper(theta_full, fidelity = fidelity, seed = seed, ...)
  }
}
