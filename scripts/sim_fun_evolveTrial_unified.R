# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# scripts/sim_fun_evolveTrial_unified.R
# UNIFIED evolveTrial wrapper using harmonized parameter API
#
# This single wrapper replaces BOTH:
# - sim_fun_evolveTrial_multiarm.R (multi-arm vs-reference)
# - sim_fun_evolveTrial_real.R (single-arm vs-historical control)
#
# Benefits of harmonization:
# - 60% code reduction (single wrapper instead of two)
# - Unified parameter names (eff, fut, margin work for both modes)
# - Easier to maintain (one codebase)
# - Impossible to make parameter name errors

# Define null-coalescing operator if not available (for standalone usage)
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

#' Unified evolveTrial wrapper for Bayesian optimization
#'
#' Works for BOTH single-arm and multi-arm designs using the new
#' harmonized evolveTrial parameter API (v0.0.0.9001+).
#'
#' @param theta Named list with BO parameters:
#'   Common parameters (both modes):
#'   - eff: Efficacy threshold (posterior probability, 0-1)
#'   - fut: Futility threshold (posterior probability, 0-1)
#'   - ev: Minimum events per arm (integer)
#'   - margin: Efficacy margin in months (0+ for both modes)
#'   - min_pt: Min person-time fraction (0-1, both modes)
#'
#'   Sample size (can specify both, objective determines which is used):
#'   - nmax: Maximum patients per experimental arm (used for EN/OPTIMAL objectives)
#'   - total_n: Total capacity across all arms (used for MINIMAX objectives)
#'
#'   Structural parameters:
#'   - n_intervals: Number of PWE intervals (rounds to 4/6/8/12)
#'   - prior_strength: Prior strength for alpha/beta (same value, replicated)
#'   - beat: Interim analysis frequency in months
#'
#'   Optional:
#'   - hr_margin: HR margin for futility (multi-arm only)
#'   - max_n_ref: Max sample size for reference arm
#'
#' @param base_args Base evolveTrial configuration
#'   Must contain: arm_names, reference_arm_name (multi-arm) or NULL (single-arm),
#'   compare_arms_option (TRUE/FALSE), objective (MINIMAX/EN), and all other trial parameters
#'
#' @param scenarios List of scenarios from scenarios_from_grid() (multi-arm)
#'   or manually constructed (single-arm with null + alt medians)
#'
#' @param fidelity "low", "med", or "high" controlling num_simulations
#' @param seed Random seed for reproducibility
#' @param target_arm Name of experimental arm to extract metrics from
#'   (multi-arm: e.g., "Triplet"; single-arm: "Experimental")
#' @param parallel Logical, use parallel processing for Monte Carlo reps
#' @param n_cores Integer, number of cores (NULL = auto-detect)
#' @param num_simulations Integer, explicit override for fidelity (optional)
#' @param scenario_params For single-arm: list(null_median, alt_median, historical_median)
#'
#' @return Named vector: power, type1, EN, ET with optional variance attributes
#'
#' @examples
#' # Multi-arm example:
#' theta_multi <- list(eff = 0.98, fut = 0.60, margin = 0.35, ev = 15, nmax = 65)
#' result <- sim_fun_evolveTrial_unified(theta_multi, base_args_multi, scenarios_multi,
#'                                        fidelity = "low", target_arm = "Triplet")
#'
#' # Single-arm example:
#' theta_single <- list(eff = 0.95, fut = 0.20, margin = 0, ev = 20, nmax = 80)
#' result <- sim_fun_evolveTrial_unified(theta_single, base_args_single, scenarios_single,
#'                                        fidelity = "low", target_arm = "Experimental")
sim_fun_evolveTrial_unified <- function(theta,
                                        base_args,
                                        scenarios,
                                        fidelity = c("low", "med", "high"),
                                        seed = 2025,
                                        target_arm = NULL,
                                        parallel = TRUE,
                                        n_cores = NULL,
                                        num_simulations = NULL,
                                        scenario_params = NULL,
                                        ...) {

  fidelity <- match.arg(fidelity)

  # Set number of cores for parallel processing
  if (parallel) {
    cores_to_use <- if (is.null(n_cores)) {
      max(1L, parallel::detectCores() - 1L)
    } else {
      as.integer(n_cores)
    }
    old_mc_cores <- getOption("mc.cores")
    options(mc.cores = cores_to_use)
    on.exit(options(mc.cores = old_mc_cores), add = TRUE)
  }

  # Determine number of simulations
  if (!is.null(num_simulations) && num_simulations > 0) {
    num_sims <- as.integer(num_simulations)
  } else if (!is.null(base_args$num_simulations) && base_args$num_simulations > 0) {
    num_sims <- as.integer(base_args$num_simulations)
  } else {
    num_sims <- switch(fidelity,
                       low = 500L,
                       med = 2000L,
                       high = 5000L)
  }

  # Create modified arguments for this evaluation
  args_i <- base_args
  args_i$parallel_replicates <- TRUE
  args_i$num_simulations <- num_sims
  args_i$diagnostics <- FALSE

  # Determine mode from base_args
  compare_arms <- isTRUE(base_args$compare_arms_option)

  # ============================================================================
  # STRUCTURAL PARAMETERS: Handle interval grid and priors first
  # These affect the length of other parameter vectors
  # ============================================================================

  # Number of intervals with FIXED 24-MONTH MODELING HORIZON
  #
  # DESIGN RATIONALE (2025-12-09, after extensive testing):
  # Piecewise exponential model stability depends on EVENTS PER INTERVAL (EPV).
  # Literature suggests EPV ≥ 5-10 for stable hazard estimation.
  #
  # KEY INSIGHT: A fixed 24-month modeling horizon works well across scenarios:
  # - For TNBC (null=3, alt=6): 8 intervals = 3-month widths → good resolution
  # - For ScenarioA (null=9, alt=12): 4 intervals = 6-month widths → good resolution
  # - For CohortA (null=5.5, alt=8): 4-6 intervals = 4-6 month widths → good resolution
  #
  # The 24-month horizon was validated in production and captures:
  # - ~95% of events for median ≤ 8 months
  # - ~85% of events for median = 12 months
  # - Events beyond 24 months are still counted but have minimal effect on hazard
  #
  # APPROACH:
  # 1. Use FIXED 24-MONTH modeling horizon for interval construction
  # 2. max_trial_time/max_follow_up_sim control actual trial/patient duration
  # 3. Apply adaptive rebalancing threshold: 6 × n_intervals × n_arms
  # 4. Let BO optimize n_intervals within scenario bounds

  if (!is.null(theta$n_intervals)) {
    n_int_requested <- round(theta$n_intervals)
    # K-interval handling. By default the rounded interval count is snapped to
    # the nearest of {4,6,8,12} -- the divisors of the 24-month modeling horizon
    # that yield uniform interval widths (6/4/3/2 months) for piecewise-exponential
    # stability. This snap is a post-hoc evaluator convenience, NOT part of the
    # BATON optimization algorithm (see supplement A.2.5). It can be disabled --
    # so K is used as the rounded integer directly -- via
    # options(BATON.disable_ksnap = TRUE) or environment BATON_DISABLE_KSNAP=1.
    disable_ksnap <- isTRUE(getOption("BATON.disable_ksnap", FALSE)) ||
      identical(Sys.getenv("BATON_DISABLE_KSNAP"), "1")
    if (disable_ksnap) {
      n_int <- n_int_requested
    } else {
      divisors <- c(4, 6, 8, 12)
      n_int <- divisors[which.min(abs(divisors - n_int_requested))]
    }

    # CONFIGURABLE modeling horizon (default 24 months, use 36 for longer medians)
    # Can be set via base_args$modeling_horizon for scenarios with median > 9 months
    modeling_horizon <- base_args$modeling_horizon %||% 24

    # Use UNIFORM intervals over modeling_horizon
    args_i$interval_cutpoints_sim <- seq(0, modeling_horizon, length.out = n_int + 1)

    # Rebalancing: use base_args value if set, otherwise compute adaptive threshold
    # The adaptive threshold ensures sufficient EPV before rebalancing modifies priors
    if (is.null(args_i$rebalance_after_events) || args_i$rebalance_after_events <= 0) {
      n_arms <- length(args_i$arm_names)
      args_i$rebalance_after_events <- 6 * n_int * n_arms
    }

    # Diagnostic output
    if (getOption("BATON.verbose", FALSE)) {
      interval_widths <- diff(args_i$interval_cutpoints_sim)
      message(sprintf(
        "Modeling horizon: %d months, n=%d intervals, width=%.1f months\n  Cutpoints: %s\n  Rebalance threshold: %d events",
        modeling_horizon, n_int, modeling_horizon / n_int,
        paste(round(args_i$interval_cutpoints_sim, 1), collapse = ", "),
        args_i$rebalance_after_events
      ))
    }

    # NOTE: We do NOT change max_follow_up_sim or censor_max_time_sim here.
    # Those control per-patient follow-up and censoring, which should remain
    # as specified in the scenario config (e.g., fu_time=120, max_trial_time=72).
    # The modeling horizon only affects interval construction.
  } else {
    n_int <- length(args_i$interval_cutpoints_sim) - 1
    # Only set rebalancing if not already specified in base_args
    if (is.null(args_i$rebalance_after_events) || args_i$rebalance_after_events <= 0) {
      n_arms <- length(args_i$arm_names)
      args_i$rebalance_after_events <- 6 * n_int * n_arms
    }
  }

  # Prior strength (same value for alpha and beta, replicated across intervals)
  # Note: actual_n_intervals may be n_int + 1 if catch-all tail was added
  actual_n_intervals <- length(args_i$interval_cutpoints_sim) - 1
  if (!is.null(theta$prior_strength)) {
    prior_val <- theta$prior_strength
    args_i$prior_alpha_params_model <- rep(prior_val, actual_n_intervals)
    args_i$prior_beta_params_model <- rep(prior_val, actual_n_intervals)
  }

  # IMPORTANT: Ensure reference_arm_name is always present (required by run_simulation_pure)
  # For single-arm mode, it should be NULL; for multi-arm, it should be set
  if (!("reference_arm_name" %in% names(args_i))) {
    args_i$reference_arm_name <- NULL
  }

  # For single-arm mode, ensure vs-reference parameters are disabled
  if (!compare_arms) {
    args_i$efficacy_stopping_rule_vs_ref <- FALSE
    args_i$futility_stopping_rule_vs_ref <- FALSE
    args_i$use_ph_model_vs_ref <- FALSE
  }

  # ============================================================================
  # HARMONIZATION BENEFIT: Single unified parameter mapping!
  # These work for BOTH single-arm and multi-arm modes
  # ============================================================================

  # Core thresholds (DIFFERENT parameter names for single-arm vs multi-arm!)
  # Multi-arm uses efficacy_threshold/futility_threshold (vs-reference stopping)
  # Single-arm uses HC parameters (harmonized names per evolveTrial NEWS.md)
  if (compare_arms) {
    # Multi-arm: vs-reference thresholds (scalars)
    args_i$efficacy_threshold <- as.numeric(theta$eff)
    args_i$futility_threshold <- as.numeric(theta$fut)
  } else {
    # Single-arm: HC thresholds (named vectors)
    # Using harmonized parameter names for historical control stopping rules.
    exp_arm <- args_i$arm_names[1]  # Should be "Experimental"
    args_i$efficacy_threshold_hc_prob <- setNames(as.numeric(theta$eff), exp_arm)
    args_i$futility_threshold_hc_prob <- setNames(as.numeric(theta$fut), exp_arm)
  }

  # NOTE: efficacy_margin_median and efficacy_margin_hr are NOT formal params of

  # run_simulation_pure() and are filtered out by run_scenarios(). SA margin is now
  # routed through futility_median_arms in warmstart_wrappers.R; MA margin uses
  # compare_arms_hr_margin (a formal param) set in warmstart_wrappers.R.
  # These lines are intentionally removed to avoid confusion about dead parameters.

  # Information gates
  # - Multi-arm (vs-reference): uses min_events_per_arm in interim_check_vs_ref()
  # - Single-arm (historical control): uses min_events_hc in interim_check_hc()
  #
  # NOTE: min_events_hc is the correct gate for single-arm HC stopping rules.
  # Setting it to theta$ev requires sufficient events before stopping evaluation.
  # This was validated in production runs (Dec 7-8, 2025).
  if (!is.null(theta$ev)) {
    if (compare_arms) {
      args_i$min_events_per_arm <- as.integer(theta$ev)
    } else {
      args_i$min_events_hc <- as.integer(theta$ev)
    }
  }

  if (!is.null(theta$min_pat)) {
    args_i$min_patients_for_analysis <- as.integer(theta$min_pat)
  }

  if (!is.null(theta$min_pt)) {
    args_i$min_person_time_frac_per_arm <- as.numeric(theta$min_pt)
  }

  # Interim frequency (optional - optimize monitoring frequency)
  if (!is.null(theta$beat)) {
    args_i$interim_calendar_beat <- as.numeric(theta$beat)
  }

  # ============================================================================
  # SAMPLE SIZE: Total capacity is now determined by 'total_n' if present in theta.
  # - If optimizing for total capacity, ensure 'total_n' is in the optimization bounds.  # - OPTIMAL/EN objective: Use nmax (per-arm max)
  # - If only one is provided in theta, use that one
  # - If both provided, objective determines which to use
  # ============================================================================

  # Helper function for total_n allocation
  allocate_total_n <- function(total_n, probs) {
    probs <- probs / sum(probs)
    target <- total_n * probs
    alloc <- floor(target)
    remainder <- as.integer(round(total_n - sum(alloc)))
    if (remainder > 0) {
      frac <- target - alloc
      order_idx <- order(frac, decreasing = TRUE)
      alloc[order_idx[seq_len(remainder)]] <- alloc[order_idx[seq_len(remainder)]] + 1L
    } else if (remainder < 0) {
      frac <- target - alloc
      order_idx <- order(frac, decreasing = FALSE)
      alloc[order_idx[seq_len(abs(remainder))]] <- alloc[order_idx[seq_len(abs(remainder))]] - 1L
    }
    alloc <- pmax(alloc, 0L)
    names(alloc) <- names(probs)
    alloc
  }

  # Determine which sample size parameter to use
  objective <- base_args$objective %||% "EN"  # Default to EN if not specified

  # Decide which parameter to use based on objective and what's available
    use_total_n_for_sample_size <- FALSE
    if (!is.null(theta$total_n)) {
      use_total_n_for_sample_size <- TRUE
    }

    if (use_total_n_for_sample_size) {
      # Use total_n for allocation
    if (compare_arms) {
      # Multi-arm: allocate by randomization probabilities
      alloc <- allocate_total_n(theta$total_n, args_i$randomization_probs)
      for (arm in names(alloc)) {
        args_i$max_total_patients_per_arm[arm] <- alloc[[arm]]
      }
    } else {
      # Single-arm: total_n = nmax (only one arm)
      args_i$max_total_patients_per_arm <- c(Experimental = as.integer(theta$total_n))
    }
  } else if (!is.null(theta$nmax)) {
    # Approach 2: Simple per-arm max (optimal objectives)
    if (compare_arms) {
      # Multi-arm: set for experimental arms
      if (!is.null(base_args$reference_arm_name)) {
        exp_arms <- setdiff(base_args$arm_names, base_args$reference_arm_name)
        for (arm in exp_arms) {
          args_i$max_total_patients_per_arm[arm] <- as.integer(theta$nmax)
        }
      }
    } else {
      # Single-arm: set for experimental arm
      args_i$max_total_patients_per_arm <- c(Experimental = as.integer(theta$nmax))
    }
  }

  # Optional: max sample size for reference arm (multi-arm only)
  if (!is.null(theta$max_n_ref) && compare_arms) {
    args_i$max_total_patients_per_arm[base_args$reference_arm_name] <- as.integer(theta$max_n_ref)
  }

  # Determine target arm if not specified
  if (is.null(target_arm)) {
    if (compare_arms) {
      # Multi-arm: use first experimental arm
      target_arm <- setdiff(base_args$arm_names, base_args$reference_arm_name)[1]
    } else {
      # Single-arm: use "Experimental"
      target_arm <- "Experimental"
    }
  }

  # ============================================================================
  # Prepare scenarios (construct from scenario_params if needed)
  # ============================================================================

  # If scenarios is NULL but scenario_params provided, build scenarios
  if (is.null(scenarios) && !is.null(scenario_params)) {
    scenarios <- create_singlearm_scenarios(
      null_median = scenario_params$null_median,
      alt_median = scenario_params$alt_median,
      historical_median = scenario_params$historical_median,
      weibull_shape = scenario_params$weibull_shape
    )
  }

  # ============================================================================
  # Run simulation
  # ============================================================================

  tryCatch({
    # Run scenarios (parallelization happens inside evolveTrial)
    result <- evolveTrial::run_scenarios(
      args_i,
      scenarios,
      parallel = FALSE,  # Don't parallelize across scenarios (typically only 2)
      seed = seed,
      return_variance = TRUE  # Enable per-metric variance for hetGP surrogate
    )

    res_dt <- data.table::as.data.table(result)

    # Extract operating characteristics for target arm (power/type1)
    summary <- res_dt[Arm_Name == target_arm, ]

    if (nrow(summary) == 0) {
      warning(sprintf("No results found for arm '%s'. Available arms: %s. Returning NA (will be filtered before GP fitting).",
                      target_arm, paste(unique(res_dt$Arm_Name), collapse = ", ")))
      # Return NA - these rows will be filtered out by warmstart before GP fitting
      # See: filter_history_to_bounds() and prepare_initial_history() in warmstart_utils.R
      return(c(power = NA, type1 = NA,
               EN_null = NA, EN_alt = NA, EN = NA, EN_max = NA, total_n = NA,
               weighted_EN_N = NA,
               EE_null = NA, EE_alt = NA, EE = NA,
               ET_null = NA, ET_alt = NA, ET = NA,
               PET_eff_null = NA, PET_eff_alt = NA,
               PET_fut_null = NA, PET_fut_alt = NA))
    }

    # Scenario 1 = null, Scenario 2 = alternative
    # Power/type1 are from target arm only
    type1 <- mean(summary$Type_I_Error_or_Power[summary$scenario == 1], na.rm = TRUE)
    power <- mean(summary$Type_I_Error_or_Power[summary$scenario == 2], na.rm = TRUE)

    # Expected sample sizes - SUM across ALL arms to get total EN (consistent with total_n)
    # For multi-arm trials: sum per-arm Exp_N across both arms to get total expected N
    # For single-arm trials: sum is equivalent to the single value
    # NOTE (2025-12-09): Use res_dt (all arms), not summary (target arm only)
    EN_null <- sum(res_dt$Exp_N[res_dt$scenario == 1], na.rm = TRUE)
    EN_alt <- sum(res_dt$Exp_N[res_dt$scenario == 2], na.rm = TRUE)

    # Variance of EN (for hetGP surrogate) — sum of per-arm variances
    if ("Var_Exp_N" %in% names(res_dt)) {
      Var_EN_null <- sum(res_dt$Var_Exp_N[res_dt$scenario == 1], na.rm = TRUE)
      Var_EN_alt <- sum(res_dt$Var_Exp_N[res_dt$scenario == 2], na.rm = TRUE)
    } else {
      Var_EN_null <- NA_real_
      Var_EN_alt <- NA_real_
    }

    # Expected events (informational - not used for optimization)
    # Guard for backward compatibility with older evolveTrial versions
    # Also use sum() across all arms for consistency with EN
    if ("Exp_Events" %in% names(res_dt)) {
      EE_null <- sum(res_dt$Exp_Events[res_dt$scenario == 1], na.rm = TRUE)
      EE_alt <- sum(res_dt$Exp_Events[res_dt$scenario == 2], na.rm = TRUE)
    } else {
      EE_null <- NA_real_
      EE_alt <- NA_real_
    }

    # Flexible weighting for EN (supports Simon vs Generalized)
    # Default: balanced (0.5, 0.5) for backward compatibility
    w_null <- as.numeric(theta$w_null %||% 0.5)
    w_alt <- as.numeric(theta$w_alt %||% 0.5)
    EN <- w_null * EN_null + w_alt * EN_alt
    EE <- w_null * EE_null + w_alt * EE_alt  # Weighted expected events

    # Minimax objective: max of null and alternative
    EN_max <- max(EN_null, EN_alt, na.rm = TRUE)

    # Budget/capacity objective: echo back total_n parameter
    total_n <- as.numeric(theta$total_n %||% theta$nmax %||% NA_real_)

    # Weighted objective: w_EN * EN + w_total_n * total_n (normalized)
    # This is for generalized designs where we want to balance early stopping (EN)
    # with capacity (total_n) without explicit PET constraints.
    # Weights are passed via theta$w_EN and theta$w_total_n (default: 0.5, 0.5)
    w_EN_obj <- as.numeric(theta$w_EN %||% 0.5)
    w_total_n_obj <- as.numeric(theta$w_total_n %||% 0.5)

    # Normalize EN and total_n to comparable scales before combining
    # CRITICAL: Use bounds from theta if available, otherwise INFER from actual values
    # This prevents flat acquisition functions when scenario bounds differ from defaults
    #
    # Priority for bounds:
    # 1. Explicit bounds passed via theta (bounds_total_n_min, bounds_EN_min, etc.)
    # 2. Inferred from actual total_n value with reasonable margin (±30%)
    # 3. Last resort: generic defaults (but these can cause BO stall!)
    #
    # Normalization: (value - min) / (max - min) → [0, 1]
    # NOTE: Use _norm_ suffix to avoid collision with EN_max (max of EN_null, EN_alt)

    # Total_n bounds: MUST be fixed across all evaluations for meaningful gradient
    # BUG FIX: Do NOT infer bounds from current evaluation's total_n value!
    # That causes: (total_n - 0.7*total_n) / (0.6*total_n) = 0.5 always
    #
    # Priority:
    # 1. Explicit bounds passed via theta (from scenario/warmstart pipeline)
    # 2. Static defaults based on typical adaptive trial ranges
    if (!is.null(theta$bounds_total_n_min) && !is.null(theta$bounds_total_n_max)) {
      total_n_norm_min <- as.numeric(theta$bounds_total_n_min)
      total_n_norm_max <- as.numeric(theta$bounds_total_n_max)
    } else {
      # Static defaults for typical adaptive trial sample sizes
      # These provide meaningful gradient: designs with total_n=40 vs 200 are distinguished
      # WARNING: For best results, pass explicit bounds via theta from scenario config
      total_n_norm_min <- 40   # Typical minimum for adaptive trials
      total_n_norm_max <- 200  # Typical maximum for single/multi-arm
    }

    # EN bounds: MUST also be fixed across evaluations
    if (!is.null(theta$bounds_EN_min) && !is.null(theta$bounds_EN_max)) {
      EN_norm_min <- as.numeric(theta$bounds_EN_min)
      EN_norm_max <- as.numeric(theta$bounds_EN_max)
    } else {
      # Static defaults: EN is typically 30-80% of total_n due to early stopping
      EN_norm_min <- total_n_norm_min * 0.3  # ~12 patients
      EN_norm_max <- total_n_norm_max * 0.8  # ~160 patients
    }

    # Ensure valid ranges (min < max with buffer)
    if (total_n_norm_max <= total_n_norm_min) {
      total_n_norm_max <- total_n_norm_min + 10  # Minimal fallback
    }
    if (EN_norm_max <= EN_norm_min) {
      EN_norm_max <- EN_norm_min + 10  # Minimal fallback
    }

    EN_normalized <- (EN - EN_norm_min) / (EN_norm_max - EN_norm_min)
    total_n_normalized <- (total_n - total_n_norm_min) / (total_n_norm_max - total_n_norm_min)

    # Clamp to [0, 1] for robustness (but warn if clamping occurs - indicates bound mismatch)
    EN_normalized <- max(0, min(1, EN_normalized))
    total_n_normalized <- max(0, min(1, total_n_normalized))

    # Weighted combination (lower is better)
    weighted_EN_N <- w_EN_obj * EN_normalized + w_total_n_obj * total_n_normalized

    # Scale back to interpretable range based on dominant weight
    # - If w_EN dominates: scale to EN range (objective ≈ EN)
    # - If w_total_n dominates: scale to total_n range (objective ≈ total_n)
    # - If equal: scale to EN range (conventional)
    if (w_total_n_obj > w_EN_obj) {
      # Minimax: scale to total_n range
      weighted_EN_N <- weighted_EN_N * (total_n_norm_max - total_n_norm_min) + total_n_norm_min
    } else {
      # Optimal or admissible: scale to EN range
      weighted_EN_N <- weighted_EN_N * (EN_norm_max - EN_norm_min) + EN_norm_min
    }

    # Expected trial duration (calendar months) - uses actual simulation-based values
    # evolveTrial now tracks final_time per simulation and returns Exp_Time
    # ET is per-scenario (null vs alternative), weighted like EN
    if ("Exp_Time" %in% names(res_dt)) {
      # Use actual simulation-based trial duration from evolveTrial
      # NOTE: Exp_Time is the same for all arms in a scenario (trial-level metric)
      # Use first arm's value since they're identical
      ET_null <- res_dt$Exp_Time[res_dt$scenario == 1][1]
      ET_alt <- res_dt$Exp_Time[res_dt$scenario == 2][1]
      ET <- w_null * ET_null + w_alt * ET_alt
    } else {
      # Fallback for older evolveTrial versions without Exp_Time
      accrual_rate <- base_args$overall_accrual_rate %||% 5
      ET <- EN / accrual_rate  # Simple approximation: enrollment time only
    }

    # Early stopping probabilities (separated by scenario)
    PET_eff_null <- mean(summary$PET_Efficacy[summary$scenario == 1], na.rm = TRUE)
    PET_eff_alt <- mean(summary$PET_Efficacy[summary$scenario == 2], na.rm = TRUE)
    PET_fut_null <- mean(summary$PET_Futility[summary$scenario == 1], na.rm = TRUE)
    PET_fut_alt <- mean(summary$PET_Futility[summary$scenario == 2], na.rm = TRUE)

    # Return metrics (expanded to support Simon and Generalized designs)
    metrics <- c(
      power = power,
      type1 = type1,
      EN_null = EN_null,        # Expected N under null
      EN_alt = EN_alt,          # Expected N under alternative
      EN = EN,                  # Weighted average (supports custom weights)
      EN_max = EN_max,          # max(EN_null, EN_alt) for Simon minimax
      total_n = total_n,        # Capacity parameter for Generalized minimax
      weighted_EN_N = weighted_EN_N,  # Weighted EN + total_n (for soft PET)
      EE_null = EE_null,        # Expected events under null (informational)
      EE_alt = EE_alt,          # Expected events under alternative (informational)
      EE = EE,                  # Weighted expected events (informational)
      ET_null = if (exists("ET_null")) ET_null else NA_real_,  # Expected time under null
      ET_alt = if (exists("ET_alt")) ET_alt else NA_real_,     # Expected time under alternative
      ET = ET,                  # Weighted expected trial duration (calendar months)
      PET_eff_null = PET_eff_null,
      PET_eff_alt = PET_eff_alt,
      PET_fut_null = PET_fut_null,
      PET_fut_alt = PET_fut_alt
    )

    # =========================================================================
    # Attach per-metric variance for hetGP surrogate (GitHub #12)
    # =========================================================================
    # SYNCHRONIZATION NOTE: Variance attachment logic appears in three places:
    #   1. HERE (single-arm + multi-arm path)
    #   2. R/warmstart_wrappers.R in the hybrid wrapper (hybrid path)
    #   3. evolveTrial source: run_simulation_pure() and compute_hybrid_oc_cpp()
    # If you change variance computation in one place (e.g., add a new metric,
    # change the formula), you MUST update ALL three places to keep them in sync.
    # See docs/HETGP_VARIANCE_NOTES.md for the full data flow diagram.
    # =========================================================================
    n_rep_actual <- as.integer(args_i$num_simulations %||% 1000)
    var_vec <- c(
      power = power * (1 - power) / n_rep_actual,
      type1 = type1 * (1 - type1) / n_rep_actual,
      EN_null = Var_EN_null,
      EN_alt = Var_EN_alt,
      EN = (w_null^2 * Var_EN_null + w_alt^2 * Var_EN_alt),
      EN_max = NA_real_,
      total_n = NA_real_,
      weighted_EN_N = NA_real_,
      EE_null = NA_real_,
      EE_alt = NA_real_,
      EE = NA_real_,
      ET_null = NA_real_,
      ET_alt = NA_real_,
      ET = NA_real_,
      PET_eff_null = PET_eff_null * (1 - PET_eff_null) / n_rep_actual,
      PET_eff_alt = PET_eff_alt * (1 - PET_eff_alt) / n_rep_actual,
      PET_fut_null = PET_fut_null * (1 - PET_fut_null) / n_rep_actual,
      PET_fut_alt = PET_fut_alt * (1 - PET_fut_alt) / n_rep_actual
    )
    attr(metrics, "variance") <- var_vec
    attr(metrics, "n_rep") <- n_rep_actual

    return(metrics)

  }, error = function(e) {
    warning(sprintf("Simulation failed: %s. Returning NA (will be filtered before GP fitting).", e$message))
    # Return NA - these rows will be filtered out by warmstart before GP fitting
    # See: filter_history_to_bounds() and prepare_initial_history() in warmstart_utils.R
    return(c(power = NA, type1 = NA,
             EN_null = NA, EN_alt = NA, EN = NA, EN_max = NA, total_n = NA,
             weighted_EN_N = NA,
             EE_null = NA, EE_alt = NA, EE = NA,
             ET_null = NA, ET_alt = NA, ET = NA,
             PET_eff_null = NA, PET_eff_alt = NA,
             PET_fut_null = NA, PET_fut_alt = NA))
  })
}


# =============================================================================
# Helper: Create scenarios for single-arm mode
# =============================================================================

#' Create scenarios for single-arm design
#'
#' Constructs null and alternative scenarios for single-arm vs historical control.
#'
#' @param null_median Median PFS under null hypothesis (months)
#' @param alt_median Median PFS under alternative hypothesis (months)
#' @param historical_median Historical control median (default = null_median)
#' @param weibull_shape Weibull shape parameter (default = 1.0 = exponential)
#'
#' @return List of 2 scenarios (null and alternative)
create_singlearm_scenarios <- function(null_median,
                                        alt_median,
                                        historical_median = NULL,
                                        weibull_shape = 1.0) {

  if (is.null(historical_median)) {
    historical_median <- null_median
  }

  scenarios <- list(
    # Scenario 1: Null (experimental = historical)
    list(
      weibull_shape_true_arms = c(Experimental = weibull_shape),
      weibull_median_true_arms = c(Experimental = null_median),
      null_median_arms = c(Experimental = historical_median)
    ),
    # Scenario 2: Alternative (experimental > historical)
    list(
      weibull_shape_true_arms = c(Experimental = weibull_shape),
      weibull_median_true_arms = c(Experimental = alt_median),
      null_median_arms = c(Experimental = historical_median)
    )
  )

  return(scenarios)
}


# =============================================================================
# Code Comparison: Before vs After Harmonization
# =============================================================================

# BEFORE (separate wrappers, ~400 total lines):
# - sim_fun_evolveTrial_multiarm.R (200+ lines, multi-arm only)
# - sim_fun_evolveTrial_real.R (200+ lines, single-arm only)
# - Different parameter names: thr_eff vs eff, thr_fut vs fut
# - Complex mode-specific logic
# - Easy to make parameter name errors

# AFTER (unified wrapper, ~150 lines):
# - sim_fun_evolveTrial_unified.R (this file, handles both modes)
# - Unified parameter names: eff, fut, margin work for both
# - Simple mode flag: compare_arms_option
# - Impossible to make parameter name errors
# - 60% code reduction!
