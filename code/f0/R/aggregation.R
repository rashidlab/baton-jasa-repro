# aggregation.R
# Functions for aggregating results across compare_ids with strict constraints

#' Aggregate results across compare_ids with strict per-comparison constraints
#'
#' This function aggregates operating characteristics from multiple compare_ids
#' within a scenario, enforcing that EACH comparison must individually satisfy
#' power and type I error constraints.
#'
#' @param results_list List of results, one per compare_id
#' @return Named vector with aggregated metrics and per-compare_id constraints
aggregate_results_strict_constraints <- function(results_list) {
  # Extract per-compare_id metrics
  power_vec <- sapply(results_list, function(r) r$power)
  type1_vec <- sapply(results_list, function(r) r$type1)
  EN_vec <- sapply(results_list, function(r) r$EN)
  ET_vec <- sapply(results_list, function(r) {
    if ("ET" %in% names(r)) r$ET else NA
  })

  # Extract expected events metrics (informational only)
  EE_null_vec <- sapply(results_list, function(r) {
    if ("EE_null" %in% names(r)) r$EE_null else NA
  })
  EE_alt_vec <- sapply(results_list, function(r) {
    if ("EE_alt" %in% names(r)) r$EE_alt else NA
  })
  EE_vec <- sapply(results_list, function(r) {
    if ("EE" %in% names(r)) r$EE else NA
  })

  # Extract PET metrics if available
  PET_eff_null_vec <- sapply(results_list, function(r) {
    if ("PET_eff_null" %in% names(r)) r$PET_eff_null else NA
  })
  PET_eff_alt_vec <- sapply(results_list, function(r) {
    if ("PET_eff_alt" %in% names(r)) r$PET_eff_alt else NA
  })
  PET_fut_null_vec <- sapply(results_list, function(r) {
    if ("PET_fut_null" %in% names(r)) r$PET_fut_null else NA
  })
  PET_fut_alt_vec <- sapply(results_list, function(r) {
    if ("PET_fut_alt" %in% names(r)) r$PET_fut_alt else NA
  })

  weights <- sapply(results_list, function(r) r$weight)

  # Normalize weights if they don't sum to 1
  if (abs(sum(weights) - 1.0) > 0.01) {
    warning("Weights don't sum to 1.0, normalizing")
    weights <- weights / sum(weights)
  }

  # Compute weighted objective (for optimization)
  EN_weighted <- sum(weights * EN_vec, na.rm = TRUE)
  ET_weighted <- if (all(is.na(ET_vec))) NA else sum(weights * ET_vec, na.rm = TRUE)

  # Compute weighted expected events (informational)
  EE_null_weighted <- if (all(is.na(EE_null_vec))) NA else sum(weights * EE_null_vec, na.rm = TRUE)
  EE_alt_weighted <- if (all(is.na(EE_alt_vec))) NA else sum(weights * EE_alt_vec, na.rm = TRUE)
  EE_weighted <- if (all(is.na(EE_vec))) NA else sum(weights * EE_vec, na.rm = TRUE)

  # For constraints, use worst-case across all compare_ids
  # This ensures EACH comparison satisfies constraints individually
  power_min <- min(power_vec, na.rm = TRUE)
  type1_max <- max(type1_vec, na.rm = TRUE)

  # For PET constraints, use worst-case (minimum) across compare_ids
  # This ensures designs can stop early in ALL comparisons
  PET_eff_null_min <- if (all(is.na(PET_eff_null_vec))) NA else min(PET_eff_null_vec, na.rm = TRUE)
  PET_eff_alt_min <- if (all(is.na(PET_eff_alt_vec))) NA else min(PET_eff_alt_vec, na.rm = TRUE)
  PET_fut_null_min <- if (all(is.na(PET_fut_null_vec))) NA else min(PET_fut_null_vec, na.rm = TRUE)
  PET_fut_alt_min <- if (all(is.na(PET_fut_alt_vec))) NA else min(PET_fut_alt_vec, na.rm = TRUE)

  # Also compute weighted averages for reporting
  power_avg <- sum(weights * power_vec, na.rm = TRUE)
  type1_avg <- sum(weights * type1_vec, na.rm = TRUE)

  # Build output vector
  out <- c(
    EN = EN_weighted,                # Weighted objective
    ET = ET_weighted,                # Weighted time
    EE_null = EE_null_weighted,      # Expected events under null (informational)
    EE_alt = EE_alt_weighted,        # Expected events under alt (informational)
    EE = EE_weighted,                # Weighted expected events (informational)
    power = power_min,               # Worst-case power (for constraint checking)
    type1 = type1_max,               # Worst-case type I (for constraint checking)
    PET_eff_null = PET_eff_null_min, # Worst-case PET efficacy under null
    PET_eff_alt = PET_eff_alt_min,   # Worst-case PET efficacy under alt
    PET_fut_null = PET_fut_null_min, # Worst-case PET futility under null
    PET_fut_alt = PET_fut_alt_min,   # Worst-case PET futility under alt
    power_avg = power_avg,           # Average power (for reporting)
    type1_avg = type1_avg            # Average type I (for reporting)
  )

  # Store per-compare_id details as attributes
  attr(out, "per_compare_id") <- results_list
  attr(out, "power_vec") <- power_vec
  attr(out, "type1_vec") <- type1_vec
  attr(out, "EN_vec") <- EN_vec
  attr(out, "ET_vec") <- ET_vec
  attr(out, "EE_null_vec") <- EE_null_vec
  attr(out, "EE_alt_vec") <- EE_alt_vec
  attr(out, "EE_vec") <- EE_vec
  attr(out, "PET_eff_null_vec") <- PET_eff_null_vec
  attr(out, "PET_eff_alt_vec") <- PET_eff_alt_vec
  attr(out, "PET_fut_null_vec") <- PET_fut_null_vec
  attr(out, "PET_fut_alt_vec") <- PET_fut_alt_vec
  attr(out, "weights") <- weights

  return(out)
}

#' Aggregate results for minimax objective
#'
#' For minimax, we want to minimize the maximum sample size (total_n),
#' but still report EN as a secondary metric.
#'
#' @param results_list List of results, one per compare_id
#' @param theta Current design parameters (must include total_n)
#' @return Named vector with total_n as primary objective
aggregate_results_minimax <- function(results_list, theta) {
  # Get weighted EN results
  aggregated <- aggregate_results_strict_constraints(results_list)

  # For minimax, swap: optimize total_n, report EN separately
  if (!"total_n" %in% names(theta)) {
    stop("Minimax objective requires 'total_n' parameter in theta")
  }

  out <- c(
    EN = as.numeric(theta$total_n),  # This becomes the objective to minimize
    EN_actual = unname(aggregated["EN"]),    # Actual weighted EN (for reporting)
    ET = unname(aggregated["ET"]),
    EE_null = unname(aggregated["EE_null"]),     # Expected events under null (informational)
    EE_alt = unname(aggregated["EE_alt"]),       # Expected events under alt (informational)
    EE = unname(aggregated["EE"]),               # Weighted expected events (informational)
    power = unname(aggregated["power"]),     # Worst-case power
    type1 = unname(aggregated["type1"]),     # Worst-case type I
    PET_eff_null = unname(aggregated["PET_eff_null"]),  # Worst-case PET metrics
    PET_eff_alt = unname(aggregated["PET_eff_alt"]),
    PET_fut_null = unname(aggregated["PET_fut_null"]),
    PET_fut_alt = unname(aggregated["PET_fut_alt"]),
    power_avg = unname(aggregated["power_avg"]),
    type1_avg = unname(aggregated["type1_avg"])
  )

  # Preserve per-compare_id details
  attr(out, "per_compare_id") <- attr(aggregated, "per_compare_id")
  attr(out, "power_vec") <- attr(aggregated, "power_vec")
  attr(out, "type1_vec") <- attr(aggregated, "type1_vec")
  attr(out, "EN_vec") <- attr(aggregated, "EN_vec")
  attr(out, "ET_vec") <- attr(aggregated, "ET_vec")
  attr(out, "EE_null_vec") <- attr(aggregated, "EE_null_vec")
  attr(out, "EE_alt_vec") <- attr(aggregated, "EE_alt_vec")
  attr(out, "EE_vec") <- attr(aggregated, "EE_vec")
  attr(out, "PET_eff_null_vec") <- attr(aggregated, "PET_eff_null_vec")
  attr(out, "PET_eff_alt_vec") <- attr(aggregated, "PET_eff_alt_vec")
  attr(out, "PET_fut_null_vec") <- attr(aggregated, "PET_fut_null_vec")
  attr(out, "PET_fut_alt_vec") <- attr(aggregated, "PET_fut_alt_vec")
  attr(out, "weights") <- attr(aggregated, "weights")

  return(out)
}

#' Extract per-compare_id operating characteristics from aggregated results
#'
#' @param result Aggregated result vector (from sim_fun wrapper)
#' @return Data frame with per-compare_id metrics
extract_per_compare_id_ocs <- function(result) {
  if (is.null(attr(result, "per_compare_id"))) {
    warning("No per-compare_id details found in result")
    return(NULL)
  }

  compare_id_results <- attr(result, "per_compare_id")

  # Build data frame
  ocs <- tibble::tibble(
    compare_id = sapply(compare_id_results, function(r) r$compare_id),
    power = sapply(compare_id_results, function(r) r["power"]),
    type1 = sapply(compare_id_results, function(r) r["type1"]),
    EN = sapply(compare_id_results, function(r) r["EN"]),
    ET = sapply(compare_id_results, function(r) {
      if ("ET" %in% names(r)) r["ET"] else NA
    }),
    weight = sapply(compare_id_results, function(r) r$weight)
  )

  return(ocs)
}

# ==============================================================================
# HYBRID TRIAL AGGREGATION
# ==============================================================================

#' Aggregate hybrid trial results from multiple replications
#'
#' Computes operating characteristics for hybrid SA-to-BA trials including:
#' - Overall power and type I error
#' - BA-specific type I error under null_between scenario
#' - Conversion rates and phase-specific metrics
#' - Expected sample sizes across phases
#'
#' @param trial_results List of individual trial results from compile_hybrid_results()
#' @param weights Optional weights for each replication (default: equal weights)
#' @return Named vector with aggregated operating characteristics
#'
#' @export
aggregate_hybrid_results <- function(trial_results, weights = NULL) {

  n_trials <- length(trial_results)

  if (n_trials == 0) {
    warning("No trial results to aggregate")
    return(NULL)
  }

  if (is.null(weights)) {
    weights <- rep(1.0 / n_trials, n_trials)
  }

  # Normalize weights
  weights <- weights / sum(weights)

  # Extract key metrics from each trial
  # Success: BA efficacy OR (SA efficacy AND no-go decision)
  success <- sapply(trial_results, function(r) {
    r$decision %in% c("ba_efficacy", "ba_efficacy_at_max") ||
      (isTRUE(r$sa_efficacy_any) && r$conversion_decision %in% c("NO_GO", "AMBIGUOUS_NOGO"))
  })

  # BA-specific success (only from BA phase)
  ba_success <- sapply(trial_results, function(r) {
    isTRUE(r$ba_efficacy)
  })

  # Conversion to BA phase
  converted <- sapply(trial_results, function(r) {
    isTRUE(r$converted)
  })

  # SA phase outcomes
  sa_efficacy <- sapply(trial_results, function(r) {
    isTRUE(r$sa_efficacy_any)
  })
  sa_futility <- sapply(trial_results, function(r) {
    isTRUE(r$sa_futility_any)
  })

  # BA phase outcomes
  ba_efficacy <- sapply(trial_results, function(r) {
    isTRUE(r$ba_efficacy)
  })
  ba_futility <- sapply(trial_results, function(r) {
    isTRUE(r$ba_futility)
  })

  # Sample sizes
  total_n <- sapply(trial_results, function(r) {
    r$total_n %||% 0
  })
  n_phase1 <- sapply(trial_results, function(r) {
    r$n_phase1 %||% 0
  })
  n_phase2 <- sapply(trial_results, function(r) {
    r$n_phase2 %||% 0
  })

  # Duration
  duration <- sapply(trial_results, function(r) {
    r$duration %||% 0
  })

  # PP at conversion
  pp_at_conversion <- sapply(trial_results, function(r) {
    r$pp_at_conversion %||% NA_real_
  })

  # Compute weighted statistics
  power <- sum(weights * success)
  ba_power <- sum(weights * ba_success)
  P_conversion <- sum(weights * converted)

  P_eff_sa <- sum(weights * sa_efficacy)
  P_fut_sa <- sum(weights * sa_futility)
  P_eff_ba <- sum(weights * ba_efficacy)
  P_fut_ba <- sum(weights * ba_futility)

  EN_total <- sum(weights * total_n)
  EN_phase1 <- sum(weights * n_phase1)
  EN_phase2 <- sum(weights * n_phase2)

  # Conditional EN for BA phase (given conversion)
  EN_phase2_cond <- if (sum(converted) > 0) {
    mean(n_phase2[converted])
  } else {
    0
  }

  ET_total <- sum(weights * duration)

  # Mean PP at conversion (among those who converted)
  mean_pp_conversion <- if (sum(!is.na(pp_at_conversion)) > 0) {
    mean(pp_at_conversion, na.rm = TRUE)
  } else {
    NA_real_
  }

  # Variance estimates for heteroskedastic GP
  var_power <- power * (1 - power) / n_trials
  var_ba_power <- ba_power * (1 - ba_power) / n_trials

  # Build output vector
  out <- c(
    # Primary metrics
    power = power,
    ba_power = ba_power,

    # Conversion
    P_conversion = P_conversion,
    mean_pp_conversion = mean_pp_conversion,

    # Phase-specific
    P_eff_sa = P_eff_sa,
    P_fut_sa = P_fut_sa,
    P_eff_ba = P_eff_ba,
    P_fut_ba = P_fut_ba,

    # Sample sizes
    EN_total = EN_total,
    EN_phase1 = EN_phase1,
    EN_phase2 = EN_phase2,
    EN_phase2_cond = EN_phase2_cond,

    # Duration
    ET_total = ET_total,

    # Variance
    var_power = var_power,
    var_ba_power = var_ba_power
  )

  # Store detailed results as attributes
  attr(out, "n_trials") <- n_trials
  attr(out, "weights") <- weights
  attr(out, "success_vec") <- success
  attr(out, "converted_vec") <- converted
  attr(out, "total_n_vec") <- total_n

  out
}

#' Aggregate hybrid results across calibration scenarios
#'
#' Combines results from null_global, null_between, and alternative scenarios
#' to compute overall operating characteristics.
#'
#' @param results_by_scenario List with elements null_global, null_between, alternative
#' @param theta Hybrid design parameters
#' @param conversion_penalty_weight Weight for conversion penalty in objective
#' @return Named vector with combined metrics suitable for BATON optimization
#'
#' @export
aggregate_hybrid_scenarios <- function(results_by_scenario, theta = NULL,
                                         conversion_penalty_weight = 0.1) {

  null_global <- results_by_scenario$null_global
  null_between <- results_by_scenario$null_between
  alternative <- results_by_scenario$alternative

  # Primary constraints
  power <- alternative$power %||% alternative$success_rate
  type1 <- null_global$power %||% null_global$success_rate
  type1_between <- null_between$ba_power %||% null_between$ba_success_rate

  # Conversion rates
  P_conversion_null <- null_global$P_conversion %||% null_global$conversion_rate
  P_conversion_alt <- alternative$P_conversion %||% alternative$conversion_rate

  # Sample sizes
  EN_null <- null_global$EN_total
  EN_alt <- alternative$EN_total

  # Weighted EN (default 50/50)
  w_null <- theta$w_null %||% 0.5
  w_alt <- theta$w_alt %||% 0.5
  EN_weighted <- w_null * EN_null + w_alt * EN_alt

  # Objective with conversion penalty under null_between

  # Penalize unnecessary conversions when SA succeeds but BA shouldn't
  # The * 100 scaling puts the penalty on the same scale as EN (in patient units)
  # e.g., conversion_penalty_weight = 0.1 and P_conversion_null = 0.3 adds 3 patients to objective
  objective <- EN_weighted + conversion_penalty_weight * P_conversion_null * 100

  # Build output
  out <- c(
    # Primary
    power = power,
    type1 = type1,
    type1_between = type1_between,

    # Sample sizes
    EN = EN_weighted,
    EN_null = EN_null,
    EN_alt = EN_alt,
    EN_total = EN_weighted,

    # Conversion
    P_conversion = P_conversion_alt,
    P_conversion_null = P_conversion_null,
    P_conversion_alt = P_conversion_alt,

    # Phase-specific (from alternative)
    P_eff_sa = alternative$P_eff_sa %||% alternative$sa_efficacy_rate,
    P_fut_sa = null_global$P_fut_sa %||% null_global$sa_futility_rate,
    P_eff_ba = alternative$P_eff_ba %||% alternative$ba_efficacy_rate,

    # Duration
    ET_total = alternative$ET_total,

    # Variances
    var_power = alternative$var_power %||% alternative$var_success_rate,
    var_type1 = null_global$var_power %||% null_global$var_success_rate,

    # Objective
    objective = objective
  )

  # Store raw results
  attr(out, "results_by_scenario") <- results_by_scenario

  out
}

#' Compute hybrid trial objective value
#'
#' Computes the objective function value for hybrid trial optimization.
#' Supports multiple objective types:
#' - EN_total: Expected total sample size
#' - weighted_EN_N: Weighted combination of EN and max N
#' - conversion_penalized: EN with penalty for conversions under null
#'
#' @param aggregated_results Output from aggregate_hybrid_scenarios()
#' @param theta Design parameters
#' @param objective_type Type of objective function
#' @param objective_weights Weights for composite objectives
#' @param conversion_penalty_weight Weight for conversion penalty
#' @return Numeric objective value (lower is better)
#'
#' @export
compute_hybrid_objective <- function(aggregated_results,
                                      theta = NULL,
                                      objective_type = "EN_total",
                                      objective_weights = c(EN = 1.0, total_n = 0.0),
                                      conversion_penalty_weight = 0.1) {

  objective_type <- match.arg(objective_type,
                               c("EN_total", "weighted_EN_N", "conversion_penalized"))

  if (objective_type == "EN_total") {
    # Simple expected sample size
    return(aggregated_results["EN_total"])

  } else if (objective_type == "weighted_EN_N") {
    # Weighted combination of EN and max N
    EN <- aggregated_results["EN"]

    # Max N is from theta (nmax_ba * 2 typically)
    max_n <- if (!is.null(theta)) {
      (theta$nmax_ba %||% 80) * 2
    } else {
      aggregated_results["EN_alt"] * 1.5  # Approximate if theta unavailable
    }

    # Normalize to [0, 1] scale (assume max_n is upper bound)
    EN_norm <- EN / max_n
    N_norm <- max_n / max_n  # 1.0

    w_EN <- objective_weights["EN"] %||% 0.5
    w_N <- objective_weights["total_n"] %||% 0.5

    return(w_EN * EN_norm + w_N * N_norm)

  } else if (objective_type == "conversion_penalized") {
    # EN with penalty for conversions under null
    EN <- aggregated_results["EN_total"]
    P_conv_null <- aggregated_results["P_conversion_null"]

    # * 100 scaling puts penalty on same scale as EN (patient units)
    penalty <- conversion_penalty_weight * P_conv_null * 100
    return(EN + penalty)
  }

  stop("Unknown objective type: ", objective_type)
}

#' Check hybrid trial constraints
#'
#' Evaluates whether a hybrid design satisfies all constraints.
#'
#' @param aggregated_results Output from aggregate_hybrid_scenarios()
#' @param constraints Named list of constraints (e.g., list(power = c("ge", 0.80)))
#' @return List with feasible (logical) and violations (data frame)
#'
#' @export
check_hybrid_constraints <- function(aggregated_results, constraints) {

  violations <- data.frame(
    constraint = character(),
    direction = character(),
    target = numeric(),
    actual = numeric(),
    satisfied = logical(),
    stringsAsFactors = FALSE
  )

  all_satisfied <- TRUE

  for (name in names(constraints)) {
    spec <- constraints[[name]]
    direction <- spec[1]
    target <- as.numeric(spec[2])

    actual <- aggregated_results[[name]]

    # Core constraints must always be present
    core_constraints <- c("power", "type1", "type1_between")

    if (is.null(actual) || (length(actual) == 1 && is.na(actual))) {
      if (name %in% core_constraints) {
        stop("Required constraint metric '", name, "' not found in results. ",
             "Cannot evaluate design feasibility without core metrics.")
      } else {
        warning("Optional constraint metric '", name, "' not found in results, skipping")
        next
      }
    }

    satisfied <- switch(direction,
      "ge" = actual >= target,
      "le" = actual <= target,
      "eq" = abs(actual - target) < 0.001,
      TRUE
    )

    violations <- rbind(violations, data.frame(
      constraint = name,
      direction = direction,
      target = target,
      actual = actual,
      satisfied = satisfied,
      stringsAsFactors = FALSE
    ))

    if (!satisfied) {
      all_satisfied <- FALSE
    }
  }

  list(
    feasible = all_satisfied,
    violations = violations,
    n_violations = sum(!violations$satisfied)
  )
}
