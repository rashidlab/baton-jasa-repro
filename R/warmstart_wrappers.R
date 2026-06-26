# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' warmstart_wrappers.R
#' Simplified wrapper creation for warmstart CSV-driven scenarios
#'
#' This is a companion to wrapper_factory.R, providing a simpler interface
#' for warmstart scenarios that don't need the full complexity of the
#' scenario loading system.

library(tidyverse)

# Source the simulator
source("scripts/sim_fun_evolveTrial_unified.R")

# Source the loss function (provides apply_wn_regularizer used in
# w_N -> w_total_n / w_EN derivation below)
source("R/scenario_configs.R")

# Helper: null-coalescing operator (vector-safe)
`%||%` <- function(x, y) {
  if (is.null(x)) return(y)
  if (length(x) == 1 && is.na(x)) return(y)
  x
}

#' Safe numeric coercion with validation
#'
#' Converts input to numeric with validation. Returns default if conversion
#' fails or produces NA. Issues warning for unexpected inputs.
#'
#' @param x Value to convert to numeric
#' @param name Parameter name for error messages
#' @param default Default value if x is NULL (NULL means required)
#' @return Numeric value
#' @noRd
safe_numeric <- function(x, name, default = NULL) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) {
    if (is.null(default)) stop(sprintf("Required parameter '%s' is missing", name))
    return(default)
  }
  result <- suppressWarnings(as.numeric(x))
  if (is.na(result)) {
    stop(sprintf("Parameter '%s' must be numeric, got: '%s'", name, x))
  }
  result
}

#' Detect number of workers for parallel processing
#'
#' Checks SLURM environment variables first, then falls back to detectCores().
#' This ensures proper parallelization on SLURM clusters where detectCores()
#' may not correctly identify the allocated CPUs.
#'
#' @param verbose Logical; whether to print message about worker count (default TRUE)
#' @return Integer number of workers to use
#'
detect_num_workers <- function(verbose = TRUE) {
  # Priority 1: SLURM_CPUS_PER_TASK (most reliable on SLURM)
  slurm_cpus <- Sys.getenv("SLURM_CPUS_PER_TASK", "")
  if (nzchar(slurm_cpus)) {
    workers <- as.integer(slurm_cpus)
    if (!is.na(workers) && workers > 0) {
      if (verbose) message(sprintf("[PARALLEL] Using SLURM_CPUS_PER_TASK = %d workers", workers))
      return(workers)
    }
  }

  # Priority 2: MC_CORES environment variable
  mc_cores <- Sys.getenv("MC_CORES", "")
  if (nzchar(mc_cores)) {
    workers <- as.integer(mc_cores)
    if (!is.na(workers) && workers > 0) {
      if (verbose) message(sprintf("[PARALLEL] Using MC_CORES = %d workers", workers))
      return(workers)
    }
  }

  # Priority 3: Fall back to detectCores() - 1
  workers <- max(1L, parallel::detectCores() - 1L)
  if (verbose) message(sprintf("[PARALLEL] Using detectCores() - 1 = %d workers", workers))

  return(workers)
}

#' Compute maximum total patients from per-arm cap and randomization probabilities
#'
#' For two arms with potentially unequal randomization, compute the total number
#' of patients needed to allow the smaller-probability arm to reach its per-arm cap.
#'
#' @param nmax_ba Per-arm cap in BA phase (absolute, not additional)
#' @param randomization_probs Named numeric vector of randomization probabilities
#'   (must sum to 1). Defaults to c(0.5, 0.5) for 1:1 randomization.
#'
#' @return Integer total patient capacity
#'
#' @details
#' For equal randomization (0.5, 0.5): ceiling(nmax_ba / 0.5) = 2 * nmax_ba
#' For 2:1 randomization (0.67, 0.33): ceiling(nmax_ba / 0.33) = 3 * nmax_ba
#'
#' @note Two-arm approximation. Future extension: support >2 arms with
#'   arm-specific caps (e.g., nmax_ba_ref, nmax_ba_exp) or explicit nmax_ba_total.
#'
#' @examples
#' compute_max_total_n(80)  # 160 (1:1 default)
#' compute_max_total_n(80, c(0.5, 0.5))  # 160 (1:1 explicit)
#' compute_max_total_n(80, c(0.67, 0.33))
  # 243 (2:1)
#'
compute_max_total_n <- function(nmax_ba, randomization_probs = c(0.5, 0.5)) {
  if (is.null(randomization_probs) || length(randomization_probs) == 0) {
    randomization_probs <- c(0.5, 0.5)
  }
  # Total needed for smallest-prob arm to reach per-arm cap
  as.integer(ceiling(nmax_ba / min(randomization_probs)))
}

#' Resolve nmax_ba from n_add_ba or direct specification with validation
#'
#' Implements precedence rules for hybrid trial sample size parameters:
#' 1. If n_add_ba provided: nmax_ba = nmax_sa + n_add_ba
#' 2. If both provided: check consistency, stop if conflict
#' 3. If only nmax_ba provided: validate nmax_ba >= nmax_sa
#'
#' Also ensures SSR search space (max_additional_n) doesn't exceed the BA extension.
#'
#' @param nmax_sa Per-arm cap in SA phase
#' @param nmax_ba Per-arm cap in BA phase (absolute), or NULL
#' @param n_add_ba Additional patients per arm beyond SA, or NULL
#' @param max_additional_n SSR search cap (for PP curve), or NULL
#' @param default_nmax_ba Default nmax_ba if neither provided
#'
#' @return List with resolved nmax_ba, n_add_ba, and max_additional_n
#'
resolve_hybrid_sample_size <- function(nmax_sa, nmax_ba = NULL, n_add_ba = NULL,
                                        max_additional_n = NULL, default_nmax_ba = 80L) {

  # Case 1: n_add_ba provided - compute nmax_ba
  if (!is.null(n_add_ba) && !is.na(n_add_ba)) {
    computed_nmax_ba <- as.integer(nmax_sa + n_add_ba)

    # Check for conflict if nmax_ba also provided
    if (!is.null(nmax_ba) && !is.na(nmax_ba)) {
      if (as.integer(nmax_ba) != computed_nmax_ba) {
        stop(sprintf(
          "Conflict: n_add_ba=%d implies nmax_ba=%d (nmax_sa + n_add_ba), but nmax_ba=%d was also provided. Use one or ensure consistency.",
          n_add_ba, computed_nmax_ba, nmax_ba
        ))
      }
    }
    resolved_nmax_ba <- computed_nmax_ba
    resolved_n_add_ba <- as.integer(n_add_ba)

  # Case 2: Only nmax_ba provided
  } else if (!is.null(nmax_ba) && !is.na(nmax_ba)) {
    resolved_nmax_ba <- as.integer(nmax_ba)
    resolved_n_add_ba <- resolved_nmax_ba - as.integer(nmax_sa)

    # Guardrail: nmax_ba must be >= nmax_sa
    if (resolved_nmax_ba < nmax_sa) {
      stop(sprintf(
        "Invalid: nmax_ba (%d) < nmax_sa (%d). nmax_ba is the absolute per-arm cap in BA phase, not additional patients. Use n_add_ba if you want to specify additional patients beyond SA.",
        resolved_nmax_ba, nmax_sa
      ))
    }

  # Case 3: Neither provided - use default
  } else {
    resolved_nmax_ba <- as.integer(default_nmax_ba)
    resolved_n_add_ba <- resolved_nmax_ba - as.integer(nmax_sa)

    # Still validate default
    if (resolved_nmax_ba < nmax_sa) {
      warning(sprintf(
        "Default nmax_ba (%d) < nmax_sa (%d). Adjusting nmax_ba to nmax_sa.",
        resolved_nmax_ba, nmax_sa
      ))
      resolved_nmax_ba <- as.integer(nmax_sa)
      resolved_n_add_ba <- 0L
    }
  }

  # Tie SSR search to cap: max_additional_n should not exceed n_add_ba
  # This prevents PP curve from recommending additions larger than allowed
  if (is.null(max_additional_n) || is.na(max_additional_n)) {
    resolved_max_additional_n <- resolved_n_add_ba
  } else {
    resolved_max_additional_n <- min(as.integer(max_additional_n), resolved_n_add_ba)
  }

  list(
    nmax_ba = resolved_nmax_ba,
    n_add_ba = resolved_n_add_ba,
    max_additional_n = resolved_max_additional_n
  )
}

#' Create single-arm wrapper from simple CSV row
#'
#' @param row Data frame row or named list with columns:
#'   Required:
#'     - median_true: True median survival under alternative (months)
#'     - weibull_shape: Weibull shape parameter
#'     - hr_true: True hazard ratio (experimental/control)
#'   Optional:
#'     - null_median: Null/historical control median (defaults to median_true)
#'     - accrual_rate: Overall accrual rate (defaults to 2.0 patients/month)
#'     - fu_time: Follow-up time (defaults to 24 months)
#'     - w_null, w_alt: Weights for EN computation (defaults: 0.5, 0.5)
#'     - fidelity_low, fidelity_med, fidelity_high: Custom fidelity levels
#'
#' @param normalization_bounds Optional list with bounds_total_n_min/max, bounds_EN_min/max
#'   for proper weighted objective scaling. Prevents flat acquisition functions.
#'
#' @return Simulator wrapper function with signature: function(theta, fidelity, seed, ...)
#'
create_singlearm_wrapper_simple <- function(row, normalization_bounds = NULL) {

  # Validate required columns
  required <- c("median_true", "weibull_shape", "hr_true")
  missing <- setdiff(required, names(row))
  if (length(missing) > 0) {
    stop("Missing required columns for single-arm wrapper: ",
         paste(missing, collapse = ", "))
  }

  # Extract parameters with defaults
  median_true <- as.numeric(row$median_true)
  weibull_shape <- as.numeric(row$weibull_shape)
  hr_true <- as.numeric(row$hr_true)

  null_median <- as.numeric(row$null_median %||% median_true)
  accrual_rate <- as.numeric(row$accrual_rate %||% 2.0)

  # Follow-up time parameters:
  # - fu_time: Per-patient max follow-up from enrollment (default 120 = effectively no cap)
  # - max_trial_time: Absolute calendar cutoff for entire trial (default 72 months)
  #   After enrollment completes, interims continue until early stop or max_trial_time
  fu_time <- as.numeric(row$fu_time %||% 120)
  max_trial_time <- as.numeric(row$max_trial_time %||% 72)

  # Modeling horizon: time window for piecewise exponential model
  # Default 24 months captures 93-98% of events for median 6-9 months
  # Use 36 months for longer medians (e.g., median=12 months)
  modeling_horizon <- as.numeric(row$modeling_horizon %||% 24)

  # EN weighting (for Simon vs Generalized designs)
  # Defaults: balanced (0.5, 0.5) - can be overridden per scenario
  #
  # NOTE: These %||% fallbacks fire "Unknown or uninitialised column" warnings
  # when called from multiseed_sensitivity.R (which bypasses
  # scenario_parser.R). The fallbacks are SAFE for multi-seed because the
  # wrapper's output metrics (power, type1, EN_null, EN_alt) don't depend on
  # these weights — only the weighted_EN_N objective does, and multi-seed
  # doesn't report that column. Calibration paths go through
  # scenario_parser.R which maps w_0/w_1 → w_null/w_alt, so calibration uses
  # the correct philosophy weights.
  #
  # The warnings are intentionally retained (not silenced with explicit
  # %in% names() checks) because they act as a schema-drift canary: warning-
  # order changes signal that the CSV schema has shifted. See CLAUDE.md "CSV
  # Column Access Safety" and docs/plans/2026-05-09-baton-v04-production-
  # rerun.md (follow-up #1: route multiseed through parser to eliminate this
  # architectural inconsistency post-production).
  w_null <- as.numeric(row$w_null %||% 0.5)
  w_alt <- as.numeric(row$w_alt %||% 0.5)

  # Unified loss function weights from taxonomy (see docs/plans/2026-01-29-factorial-design-taxonomy.md)
  # L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
  #
  # The taxonomy uses w_N (weight on N_max) as the primary control:
  #   - w_N = 0: Pure EN optimization (H0_optimal, H1_optimal, balanced_EN)
  #   - w_N = 1: Pure N_max optimization (minimax)
  #   - w_N ∈ (0,1): Admissible tradeoff (admissible variants)
  #
  # CRITICAL FIX (2026-02-02): Map taxonomy w_N to simulator weights w_EN/w_total_n
  # Previously, w_EN and w_total_n were read from CSV columns that don't exist,
  # causing ALL scenarios to use 0.5/0.5 defaults regardless of w_N setting.
  w_N_raw <- row$w_N
  w_N <- apply_wn_regularizer(w_N_raw)

  # Derive simulator weights from taxonomy w_N:
  #   w_total_n = w_N (weight on N_max/total_n in weighted_EN_N objective)
  #   w_EN = 1 - w_N (weight on EN in weighted_EN_N objective)
  w_total_n <- w_N
  w_EN <- 1.0 - w_N

  # Stopping structure: controls interim stopping behavior
  # - "futility_only": Only futility stopping at interims (Simon's original)
  # - "bidirectional": Both futility AND efficacy stopping (Fleming's extension)
  # Default to "bidirectional" for backward compatibility
  # NOTE: Guard against both NULL and NA
  stopping_structure_raw <- row$stopping_structure
  stopping_structure <- if (is.null(stopping_structure_raw) || is.na(stopping_structure_raw) || !nzchar(stopping_structure_raw)) {
    "bidirectional"
  } else {
    as.character(stopping_structure_raw)
  }

  # Derive disable_interim_eff_stop from stopping_structure
  # PRIORITY: stopping_structure is authoritative when provided
  # Only fall back to legacy disable_interim_eff_stop column when stopping_structure is missing
  if (!is.null(stopping_structure_raw) && !is.na(stopping_structure_raw) && nzchar(stopping_structure_raw)) {
    # New mode: derive from stopping_structure (authoritative)
    disable_interim_eff_stop <- (stopping_structure == "futility_only")
  } else if ("disable_interim_eff_stop" %in% names(row) && !is.na(row$disable_interim_eff_stop)) {
    # Legacy fallback: use direct column value if stopping_structure not provided
    disable_interim_eff_stop <- isTRUE(as.logical(row$disable_interim_eff_stop))
  } else {
    # Default: bidirectional = FALSE (allow efficacy stopping)
    disable_interim_eff_stop <- FALSE
  }

  # ==========================================================================
  # FIDELITY: globals.yml as default, row overrides honored for testing
  # ==========================================================================
  # Production scenarios use globals.yml (no fidelity columns in CSV).
  # Test scripts can pass explicit fidelity_low/med/high for quick runs.
  # ==========================================================================
  source("R/globals_loader.R")
  globals_fidelity <- get_fidelity_from_globals()

  # Check for explicit row overrides (for test scripts)
  row_low <- if ("fidelity_low" %in% names(row) && !is.na(row$fidelity_low)) as.integer(row$fidelity_low) else NULL
  row_med <- if ("fidelity_med" %in% names(row) && !is.na(row$fidelity_med)) as.integer(row$fidelity_med) else NULL
  row_high <- if ("fidelity_high" %in% names(row) && !is.na(row$fidelity_high)) as.integer(row$fidelity_high) else NULL

  # Use row values if ALL three are provided, otherwise use globals
  if (!is.null(row_low) && !is.null(row_med) && !is.null(row_high)) {
    fidelity_levels <- c(low = row_low, med = row_med, high = row_high)
    message("  Using row-level fidelity override: ", row_low, "/", row_med, "/", row_high)
  } else {
    fidelity_levels <- globals_fidelity$levels
  }

  # PERFORMANCE: Cache num_workers at wrapper creation time (not per evaluation)
  cached_num_workers <- detect_num_workers(verbose = TRUE)

  # Decision-rule variant for delta's role in stopping rules (closure captures
  # rule_variant from outer scope; see ablation in scripts/rule_variant_ablation.R).
  # Default "current" preserves legacy asymmetric behavior.
  # See w_null/w_alt comment above (line ~246) for the schema-drift-canary
  # rationale on retaining the "Unknown column" warning from multi-seed paths.
  rule_variant <- as.character(row$rule_variant %||% "current")
  if (!rule_variant %in% c("current", "symmetric", "no_margin", "dual_margin")) {
    stop("rule_variant must be 'current', 'symmetric', 'no_margin', or 'dual_margin'; got: ",
         rule_variant)
  }

  # Build wrapper function (single-arm)
  wrapper <- function(theta, fidelity = "low", seed = NULL, ...) {

    # Apply rule_variant to derive per-evaluation decision-rule thresholds.
    #   current:     eff = null_median,            fut = null_median + theta$margin
    #   symmetric:   eff = null_median + margin,   fut = null_median + margin
    #   no_margin:   eff = null_median,            fut = null_median            (delta = 0)
    #   dual_margin: eff = null_median + margin_E, fut = null_median + margin_F (separate offsets)
    if (rule_variant == "dual_margin") {
      eff_thr <- null_median + (theta$margin_E %||% 0)
      fut_thr <- null_median + (theta$margin_F %||% 0)
    } else {
      effective_margin <- if (rule_variant == "no_margin") 0 else (theta$margin %||% 0)
      eff_thr <- null_median + if (rule_variant == "symmetric") effective_margin else 0
      fut_thr <- null_median + effective_margin
    }

    # Validate core BO parameters are present (catch silent %||% fallback bugs)
    required_theta <- c("eff", "fut", "ev", "total_n")
    missing_theta <- setdiff(required_theta, names(theta))
    if (length(missing_theta) > 0) {
      warning("theta missing core parameters: ", paste(missing_theta, collapse = ", "),
              ". Silent defaults will be used — check BO bounds definition.", call. = FALSE)
    }

    # Deprecation warning for min_pt parameter (2025-12-09)
    if (!is.null(theta$min_pt)) {
      warning("min_pt parameter is deprecated and ignored. Use min_events (ev) as the primary information gate.", call. = FALSE)
    }

    # Match fidelity level
    fidelity <- match.arg(fidelity, c("low", "med", "high"))
    num_simulations <- fidelity_levels[[fidelity]]

    # Build base_args for single-arm
    base_args <- list(
      num_simulations = num_simulations,
      diagnostics = FALSE,
      parallel_replicates = TRUE,
      num_workers = cached_num_workers,  # Use cached value
      cluster_type = "auto",  # FORK on Unix (faster, shared memory), PSOCK on Windows

      # Arm configuration
      arm_names = "Experimental",
      reference_arm_name = NULL,
      compare_arms_option = FALSE,
      weibull_shape_true_arms = c(Experimental = weibull_shape),
      weibull_median_true_arms = c(Experimental = median_true),
      null_median_arms = c(Experimental = null_median),
      # Futility median threshold (see rule_variant block above for eff_thr/fut_thr).
      # Following Qing, Thall & Yuan (2023) piecewise exponential design.
      futility_median_arms = c(Experimental = fut_thr),

      # Time intervals - will be customized by theta$n_intervals
      interval_cutpoints_sim = seq(0, fu_time, length.out = (theta$n_intervals %||% 8) + 1),
      max_follow_up_sim = fu_time,
      censor_max_time_sim = fu_time,

      # Priors - will be customized by theta$prior_strength
      prior_alpha_params_model = rep(theta$prior_strength %||% 0.5, theta$n_intervals %||% 8),
      prior_beta_params_model = rep(theta$prior_strength %||% 0.5, theta$n_intervals %||% 8),
      num_posterior_draws = 5000,

      # Sample size & accrual
      cohort_size_per_arm = 1L,
      max_total_patients_per_arm = c(Experimental = theta$total_n %||% 60),
      min_patients_per_arm = 10,
      min_patients_for_analysis = 0,
      overall_accrual_rate = accrual_rate,
      randomization_probs = c(Experimental = 1.0),

      # Stopping rules - calibrated via theta
      # INTERIM efficacy stopping: disabled when disable_interim_eff_stop=TRUE (Simon-comparable)
      # Final efficacy threshold (final_success_posterior_prob_threshold) is still tuned via theta$eff
      efficacy_stopping_rule_hc = !disable_interim_eff_stop,
      efficacy_threshold_hc_prob = c(Experimental = theta$eff %||% 0.95),
      futility_threshold_hc_prob = c(Experimental = theta$fut %||% 0.10),
      futility_stopping_rule_hc = TRUE,

      # Vs-reference (not used for single-arm)
      enable_efficacy_stopping = TRUE,
      enable_futility_stopping = TRUE,
      efficacy_stopping_rule_vs_ref = FALSE,
      futility_stopping_rule_vs_ref = FALSE,
      efficacy_threshold = 0.98,
      futility_threshold = 0.60,
      efficacy_threshold_vs_ref_prob = 0.98,
      futility_threshold_vs_ref_prob = 0.60,
      # NOTE: efficacy_margin_median removed — SA margin now routed through
      # futility_median_arms above (= null_median + margin). compare_arms_*
      # params are irrelevant for single-arm (vs-ref stopping is FALSE).

      # PH model (not used)
      use_ph_model_vs_ref = FALSE,
      ph_loghr_prior_mean = 0,
      ph_loghr_prior_sd = 1,

      # Information gates - calibrated via theta
      # NOTE (2025-12-09): min_person_time_frac removed from calibration
      # It was tied to fu_time denominator, making early stopping impossible with fu_time=120
      # Now using only min_events (ev) as the information gate
      # CRITICAL FIX (2025-12-10): min_events_hc MUST be set to theta$ev for single-arm!
      # Setting it to 0 allows stopping evaluation with insufficient events, causing power collapse.
      # This was the root cause of power going from 0.82 to 0.05 after Dec 9 changes.
      min_events_hc = theta$ev %||% 25,  # FIXED: Use theta$ev, not 0!
      min_median_followup_hc = 0,
      interim_calendar_beat = theta$beat %||% 3.0,
      min_events_per_arm = theta$ev %||% 10,
      min_median_followup_per_arm = 3,
      min_person_time_frac_per_arm = 0,  # Disabled - use min_events instead
      # Calendar-time cutoff: max_trial_time controls when trial ends
      # min_follow_up_at_final = 0 (immediate analysis possible after enrollment)
      # max_trial_time = absolute cutoff; interims continue until early stop or this time
      min_follow_up_at_final = 0,
      max_trial_time = max_trial_time,

      # Predictive probabilities
      pred_success_pp_threshold_hc = 0.90,
      pred_futility_pp_threshold_hc = 0.20,
      num_posterior_draws_pred = 1000,
      predictive_fast = FALSE,
      median_pfs_success_threshold_arms = c(Experimental = eff_thr),
      # Futility threshold (matches futility_median_arms for consistent interim/final rules)
      median_pfs_futility_threshold_arms = c(Experimental = fut_thr),
      # CRITICAL: Final thresholds must match interim thresholds for type I control
      final_success_posterior_prob_threshold = theta$eff %||% 0.95,
      final_futility_posterior_prob_threshold = theta$fut %||% 0.10,

      # Additional
      rebalance_after_events = 50,

      # Modeling horizon for piecewise exponential model (passed to unified simulator)
      modeling_horizon = modeling_horizon
    )

    # DEFENSIVE: Validate critical threshold parameters are set
    # These parameters control Type I error - if NULL, evolveTrial uses defaults
    # which may differ from calibrated values, causing error rate inflation
    if (is.null(base_args$final_success_posterior_prob_threshold)) {
      warning("[TYPE I ERROR RISK] final_success_posterior_prob_threshold is NULL - ",
              "this may cause inflated Type I error rates")
    }
    if (is.null(base_args$final_futility_posterior_prob_threshold)) {
      warning("[TYPE I ERROR RISK] final_futility_posterior_prob_threshold is NULL - ",
              "this may affect futility stopping")
    }

    # Build scenario params for unified simulator
    scenario_params <- list(
      null_median = null_median,
      alt_median = median_true,
      historical_median = null_median,
      weibull_shape = weibull_shape
    )

    # Inject EN weights and objective weights into theta
    # These are fixed per scenario, not optimized by BO
    # - w_null, w_alt: control EN weighting for Simon vs Generalized
    # - w_N: control weight on max sample size for design_loss objective (NEW)
    # - w_EN, w_total_n: control weighted_EN_N objective for soft PET (LEGACY)
    # - bounds_*: normalization bounds for weighted objective (prevents flat acquisition)
    theta_with_weights <- c(as.list(theta), list(
      w_null = w_null, w_alt = w_alt,
      w_N = w_N,  # NEW: unified loss function weight
      w_EN = w_EN, w_total_n = w_total_n,  # LEGACY weights
      stopping_structure = stopping_structure  # NEW: for downstream reference
    ))

    # Inject normalization bounds if provided (ensures proper objective gradient)
    if (!is.null(normalization_bounds)) {
      theta_with_weights <- c(theta_with_weights, normalization_bounds)
    }

    # Call unified simulator
    if (!is.null(seed)) set.seed(seed)

    result <- sim_fun_evolveTrial_unified(
      theta = theta_with_weights,
      base_args = base_args,
      scenarios = NULL,  # Single-arm uses scenario_params
      fidelity = fidelity,
      seed = seed,
      target_arm = "Experimental",
      scenario_params = scenario_params,
      parallel = TRUE,
      n_cores = cached_num_workers,  # Respect SLURM_CPUS_PER_TASK; NULL would over-fork
      num_simulations = num_simulations
    )

    # Return with variance attributes
    result
  }

  # Attach metadata
  attr(wrapper, "trial_type") <- "single_arm"
  attr(wrapper, "scenario_params") <- list(
    hr_true = hr_true,
    median_true = median_true,
    weibull_shape = weibull_shape,
    null_median = null_median
  )
  attr(wrapper, "objective_for_bo") <- "EN"
  attr(wrapper, "constraints_for_bo") <- c("power", "type1", "PET_fut_null", "PET_eff_alt")

  wrapper
}

#' Create multi-arm wrapper from simple CSV row
#'
#' @param row Data frame row with columns:
#'   Required:
#'     - ref_arm_name: Reference arm name (e.g., "Doublet")
#'     - exp_arm_name: Experimental arm name (e.g., "Triplet")
#'     - ref_median: Reference arm median survival (months)
#'     - exp_median: Experimental arm median survival (months)
#'     - weibull_shape: Weibull shape (assumed same for both arms)
#'     - hr_true: True hazard ratio (exp/ref)
#'   Optional:
#'     - accrual_rate, fu_time: Same as single-arm
#'     - w_null, w_alt: Weights for EN computation (defaults: 0.5, 0.5)
#'     - fidelity_low, fidelity_med, fidelity_high: Custom fidelity levels
#'
#' @param normalization_bounds Optional list with bounds_total_n_min/max, bounds_EN_min/max
#'   for proper weighted objective scaling. Prevents flat acquisition functions.
#'
#' @return Simulator wrapper function
#'
create_multiarm_wrapper_simple <- function(row, normalization_bounds = NULL) {

  # Validate
  required <- c("ref_arm_name", "exp_arm_name", "ref_median", "exp_median",
                "weibull_shape", "hr_true")
  missing <- setdiff(required, names(row))
  if (length(missing) > 0) {
    stop("Missing required columns for multi-arm wrapper: ",
         paste(missing, collapse = ", "))
  }

  # Extract parameters
  ref_arm_name <- as.character(row$ref_arm_name)
  exp_arm_name <- as.character(row$exp_arm_name)
  ref_median <- as.numeric(row$ref_median)
  exp_median <- as.numeric(row$exp_median)
  weibull_shape <- as.numeric(row$weibull_shape)
  hr_true <- as.numeric(row$hr_true)

  accrual_rate <- as.numeric(row$accrual_rate %||% 2.0)

  # Follow-up time parameters:
  # - fu_time: Per-patient max follow-up from enrollment (default 120 = effectively no cap)
  # - max_trial_time: Absolute calendar cutoff for entire trial (default 72 months)
  #   After enrollment completes, interims continue until early stop or max_trial_time
  fu_time <- as.numeric(row$fu_time %||% 120)
  max_trial_time <- as.numeric(row$max_trial_time %||% 72)

  # Modeling horizon: time window for piecewise exponential model
  # Default 24 months captures 93-98% of events for median 6-9 months
  # Use 36 months for longer medians (e.g., median=12 months)
  modeling_horizon <- as.numeric(row$modeling_horizon %||% 24)

  # EN weighting (for Simon vs Generalized designs)
  # Defaults: balanced (0.5, 0.5) - can be overridden per scenario
  #
  # NOTE: These %||% fallbacks fire "Unknown or uninitialised column" warnings
  # when called from multiseed_sensitivity.R (which bypasses
  # scenario_parser.R). The fallbacks are SAFE for multi-seed because the
  # wrapper's output metrics (power, type1, EN_null, EN_alt) don't depend on
  # these weights — only the weighted_EN_N objective does, and multi-seed
  # doesn't report that column. Calibration paths go through
  # scenario_parser.R which maps w_0/w_1 → w_null/w_alt, so calibration uses
  # the correct philosophy weights.
  #
  # The warnings are intentionally retained (not silenced with explicit
  # %in% names() checks) because they act as a schema-drift canary: warning-
  # order changes signal that the CSV schema has shifted. See CLAUDE.md "CSV
  # Column Access Safety" and docs/plans/2026-05-09-baton-v04-production-
  # rerun.md (follow-up #1: route multiseed through parser to eliminate this
  # architectural inconsistency post-production).
  w_null <- as.numeric(row$w_null %||% 0.5)
  w_alt <- as.numeric(row$w_alt %||% 0.5)

  # Unified loss function weights from taxonomy (see docs/plans/2026-01-29-factorial-design-taxonomy.md)
  # L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
  #
  # The taxonomy uses w_N (weight on N_max) as the primary control:
  #   - w_N = 0: Pure EN optimization (H0_optimal, H1_optimal, balanced_EN)
  #   - w_N = 1: Pure N_max optimization (minimax)
  #   - w_N ∈ (0,1): Admissible tradeoff (admissible variants)
  #
  # CRITICAL FIX (2026-02-02): Map taxonomy w_N to simulator weights w_EN/w_total_n
  # Previously, w_EN and w_total_n were read from CSV columns that don't exist,
  # causing ALL scenarios to use 0.5/0.5 defaults regardless of w_N setting.
  w_N_raw <- row$w_N
  w_N <- apply_wn_regularizer(w_N_raw)

  # Derive simulator weights from taxonomy w_N:
  #   w_total_n = w_N (weight on N_max/total_n in weighted_EN_N objective)
  #   w_EN = 1 - w_N (weight on EN in weighted_EN_N objective)
  w_total_n <- w_N
  w_EN <- 1.0 - w_N

  # Stopping structure: controls interim stopping behavior
  # - "futility_only": Only futility stopping at interims (Simon's original)
  # - "bidirectional": Both futility AND efficacy stopping (Fleming's extension)
  # Default to "bidirectional" for backward compatibility
  # NOTE: Guard against both NULL and NA
  stopping_structure_raw <- row$stopping_structure
  stopping_structure <- if (is.null(stopping_structure_raw) || is.na(stopping_structure_raw) || !nzchar(stopping_structure_raw)) {
    "bidirectional"
  } else {
    as.character(stopping_structure_raw)
  }

  # Derive disable_interim_eff_stop from stopping_structure
  # PRIORITY: stopping_structure is authoritative when provided
  # Only fall back to legacy disable_interim_eff_stop column when stopping_structure is missing
  if (!is.null(stopping_structure_raw) && !is.na(stopping_structure_raw) && nzchar(stopping_structure_raw)) {
    # New mode: derive from stopping_structure (authoritative)
    disable_interim_eff_stop <- (stopping_structure == "futility_only")
  } else if ("disable_interim_eff_stop" %in% names(row) && !is.na(row$disable_interim_eff_stop)) {
    # Legacy fallback: use direct column value if stopping_structure not provided
    disable_interim_eff_stop <- isTRUE(as.logical(row$disable_interim_eff_stop))
  } else {
    # Default: bidirectional = FALSE (allow efficacy stopping)
    disable_interim_eff_stop <- FALSE
  }

  # ==========================================================================
  # FIDELITY: globals.yml as default, row overrides honored for testing
  # ==========================================================================
  # Production scenarios use globals.yml (no fidelity columns in CSV).
  # Test scripts can pass explicit fidelity_low/med/high for quick runs.
  # ==========================================================================
  source("R/globals_loader.R")
  globals_fidelity <- get_fidelity_from_globals()

  # Check for explicit row overrides (for test scripts)
  row_low <- if ("fidelity_low" %in% names(row) && !is.na(row$fidelity_low)) as.integer(row$fidelity_low) else NULL
  row_med <- if ("fidelity_med" %in% names(row) && !is.na(row$fidelity_med)) as.integer(row$fidelity_med) else NULL
  row_high <- if ("fidelity_high" %in% names(row) && !is.na(row$fidelity_high)) as.integer(row$fidelity_high) else NULL

  # Use row values if ALL three are provided, otherwise use globals
  if (!is.null(row_low) && !is.null(row_med) && !is.null(row_high)) {
    fidelity_levels <- c(low = row_low, med = row_med, high = row_high)
    message("  Using row-level fidelity override: ", row_low, "/", row_med, "/", row_high)
  } else {
    fidelity_levels <- globals_fidelity$levels
  }

  # Arm names vector
  arm_names <- c(ref_arm_name, exp_arm_name)

  # PERFORMANCE: Cache num_workers at wrapper creation time (not per evaluation)
  cached_num_workers <- detect_num_workers(verbose = TRUE)

  # Build wrapper (multi-arm)
  wrapper <- function(theta, fidelity = "low", seed = NULL, ...) {

    # Validate core BO parameters are present (catch silent %||% fallback bugs)
    required_theta <- c("eff", "fut", "ev", "total_n")
    missing_theta <- setdiff(required_theta, names(theta))
    if (length(missing_theta) > 0) {
      warning("theta missing core parameters: ", paste(missing_theta, collapse = ", "),
              ". Silent defaults will be used — check BO bounds definition.", call. = FALSE)
    }

    # Deprecation warning for min_pt parameter (2025-12-09)
    if (!is.null(theta$min_pt)) {
      warning("min_pt parameter is deprecated and ignored. Use min_events (ev) as the primary information gate.", call. = FALSE)
    }

    fidelity <- match.arg(fidelity, c("low", "med", "high"))
    num_simulations <- fidelity_levels[[fidelity]]

    # Build base_args for multi-arm
    n_intervals <- theta$n_intervals %||% 12
    prior_strength <- theta$prior_strength %||% 0.54

    # Derive BOTH hazard-ratio margins from rule_variant (mirrors the SA
    # wrapper's effective_margin logic at ~L355-362). The BA decision compares
    # HR (efficacy = HR < 1). delta_HR buffers the comparator toward benefit.
    #   current:   eff = HR < 1,            fut = HR >= 1 - delta_HR
    #   symmetric: eff = HR < 1 - delta_HR, fut = HR >= 1 - delta_HR
    #   no_margin: eff = HR < 1,            fut = HR >= 1            (delta = 0)
    # compare_arms_hr_eff_margin = NULL leaves the efficacy comparator
    # unbuffered (HR < 1), so current/no_margin are identical to prior behavior.
    rule_variant <- as.character(row$rule_variant %||% "current")
    if (!rule_variant %in% c("current", "symmetric", "no_margin")) {
      stop("create_multiarm_wrapper_simple: rule_variant must be 'current', 'symmetric', or 'no_margin' for multi-arm/BA designs; got: ", rule_variant,
           ". (dual_margin is single-arm only.)")
    }
    hr_delta     <- theta$hr_margin %||% 0.05
    compare_arms_hr_margin     <- if (rule_variant == "no_margin") 0 else hr_delta
    compare_arms_hr_eff_margin <- if (rule_variant == "symmetric") hr_delta else NULL

    base_args <- list(
      num_simulations = num_simulations,
      diagnostics = FALSE,
      parallel_replicates = TRUE,
      num_workers = cached_num_workers,  # Use cached value
      cluster_type = "auto",  # FORK on Unix (faster, shared memory), PSOCK on Windows

      # Arm configuration
      arm_names = arm_names,
      reference_arm_name = ref_arm_name,
      compare_arms_option = TRUE,
      weibull_shape_true_arms = setNames(c(weibull_shape, weibull_shape), arm_names),
      weibull_median_true_arms = setNames(c(ref_median, exp_median), arm_names),
      null_median_arms = setNames(c(ref_median, ref_median), arm_names),  # Null: both same as ref
      futility_median_arms = setNames(c(ref_median, ref_median), arm_names),

      # Time intervals
      interval_cutpoints_sim = seq(0, fu_time, length.out = n_intervals + 1),
      max_follow_up_sim = fu_time,
      censor_max_time_sim = fu_time,

      # Priors
      prior_alpha_params_model = rep(prior_strength, n_intervals),
      prior_beta_params_model = rep(prior_strength, n_intervals),
      num_posterior_draws = 800,

      # Sample size & accrual
      cohort_size_per_arm = 1L,
      # Note: This base_args value may be overwritten by sim_fun_evolveTrial_unified
      # when theta$total_n is set (via allocate_total_n function)
      max_total_patients_per_arm = setNames(c(theta$total_n %||% 65, theta$total_n %||% 65), arm_names),
      min_patients_per_arm = 10,
      min_patients_for_analysis = 10,
      overall_accrual_rate = accrual_rate,
      randomization_probs = setNames(c(0.5, 0.5), arm_names),

      # Historical control (not used)
      efficacy_stopping_rule_hc = TRUE,
      efficacy_threshold_hc_prob = 0.95,
      futility_threshold_hc_prob = 0.80,
      futility_stopping_rule_hc = TRUE,

      # Vs-reference stopping (PRIMARY for multi-arm)
      # INTERIM efficacy stopping: disabled when disable_interim_eff_stop=TRUE (Simon-comparable)
      # Final efficacy threshold (final_success_posterior_prob_threshold) is still tuned via theta$eff
      enable_efficacy_stopping = !disable_interim_eff_stop,
      enable_futility_stopping = TRUE,
      efficacy_stopping_rule_vs_ref = !disable_interim_eff_stop,
      futility_stopping_rule_vs_ref = TRUE,
      # CRITICAL: Use 'eff' and 'fut' to match bounds in scenario_configs.R
      # Previously used 'thr_eff'/'thr_fut' which caused parameter mismatch
      efficacy_threshold = theta$eff %||% theta$thr_eff %||% 0.98,
      futility_threshold = theta$fut %||% theta$thr_fut %||% 0.10,
      efficacy_threshold_vs_ref_prob = theta$eff %||% theta$thr_eff %||% 0.98,
      futility_threshold_vs_ref_prob = theta$fut %||% theta$thr_fut %||% 0.10,
      # NOTE: efficacy_margin_median removed — not a formal param of run_simulation_pure().
      # compare_arms_futility_margin removed — dead code (PH branch fires first).
      # Both HR margins are derived from rule_variant just above (BO bounds for
      # hr_margin are pruned in scenario_parser.R for variants that don't use it).
      compare_arms_hr_margin     = compare_arms_hr_margin,
      compare_arms_hr_eff_margin = compare_arms_hr_eff_margin,

      # PH model
      use_ph_model_vs_ref = TRUE,
      ph_loghr_prior_mean = 0,
      ph_loghr_prior_sd = 1,

      # Information gates
      # NOTE (2025-12-09): min_person_time_frac removed from calibration
      # It was tied to fu_time denominator, making early stopping impossible with fu_time=120
      # Now using only min_events (ev) as the information gate
      # FIX (2025-12-24): min_events_hc was 0, now uses theta$ev to match single-arm behavior
      min_events_hc = theta$ev %||% 25,
      min_median_followup_hc = 0,
      interim_calendar_beat = theta$beat %||% 3.0,
      # FIX (2025-12-24): Changed theta$min_ev to theta$ev to match bounds definition
      min_events_per_arm = theta$ev %||% 10,
      min_median_followup_per_arm = 3,
      min_person_time_frac_per_arm = 0,  # Disabled - use min_events instead
      # Calendar-time cutoff: max_trial_time controls when trial ends
      # min_follow_up_at_final = 0 (immediate analysis possible after enrollment)
      # max_trial_time = absolute cutoff; interims continue until early stop or this time
      min_follow_up_at_final = 0,
      max_trial_time = max_trial_time,

      # Predictive probabilities
      pred_success_pp_threshold_hc = 0.90,
      pred_futility_pp_threshold_hc = 0.20,
      num_posterior_draws_pred = 400,
      predictive_fast = FALSE,
      median_pfs_success_threshold_arms = setNames(c(ref_median, ref_median), arm_names),
      median_pfs_futility_threshold_arms = setNames(c(ref_median, ref_median), arm_names),
      # CRITICAL: Final thresholds must use 'eff'/'fut' to match bounds in scenario_configs.R
      # These control Type I error - using wrong parameter names causes inflated error rates
      final_success_posterior_prob_threshold = theta$eff %||% theta$thr_eff %||% 0.95,
      final_futility_posterior_prob_threshold = theta$fut %||% theta$thr_fut %||% 0.10,

      # Additional
      rebalance_after_events = 50,

      # Modeling horizon for piecewise exponential model (passed to unified simulator)
      modeling_horizon = modeling_horizon
    )

    # DEFENSIVE: Validate critical threshold parameters are set
    # These parameters control Type I error - if NULL, evolveTrial uses defaults
    # which may differ from calibrated values, causing error rate inflation
    if (is.null(base_args$final_success_posterior_prob_threshold)) {
      warning("[TYPE I ERROR RISK] final_success_posterior_prob_threshold is NULL - ",
              "this may cause inflated Type I error rates")
    }
    if (is.null(base_args$final_futility_posterior_prob_threshold)) {
      warning("[TYPE I ERROR RISK] final_futility_posterior_prob_threshold is NULL - ",
              "this may affect futility stopping")
    }

    # Build scenarios using evolveTrial::scenarios_from_grid
    scenarios <- evolveTrial::scenarios_from_grid(list(
      weibull_median_true_arms = list(
        setNames(c(ref_median, ref_median), arm_names),  # Null
        setNames(c(ref_median, exp_median), arm_names)   # Alt
      )
    ))

    # Inject EN weights and objective weights into theta
    # These are fixed per scenario, not optimized by BO
    # - w_null, w_alt: control EN weighting for Simon vs Generalized
    # - w_N: control weight on max sample size for design_loss objective (NEW)
    # - w_EN, w_total_n: control weighted_EN_N objective for soft PET (LEGACY)
    # - bounds_*: normalization bounds for weighted objective (prevents flat acquisition)
    theta_with_weights <- c(as.list(theta), list(
      w_null = w_null, w_alt = w_alt,
      w_N = w_N,  # NEW: unified loss function weight
      w_EN = w_EN, w_total_n = w_total_n,  # LEGACY weights
      stopping_structure = stopping_structure  # NEW: for downstream reference
    ))

    # Inject normalization bounds if provided (ensures proper objective gradient)
    if (!is.null(normalization_bounds)) {
      theta_with_weights <- c(theta_with_weights, normalization_bounds)
    }

    # Call unified simulator
    if (!is.null(seed)) set.seed(seed)

    result <- sim_fun_evolveTrial_unified(
      theta = theta_with_weights,
      base_args = base_args,
      scenarios = scenarios,
      fidelity = fidelity,
      seed = seed,
      target_arm = exp_arm_name,
      scenario_params = NULL,  # Multi-arm uses scenarios
      parallel = TRUE,
      n_cores = cached_num_workers,  # Respect SLURM_CPUS_PER_TASK; NULL would over-fork
      num_simulations = num_simulations
    )

    result
  }

  # Metadata
  attr(wrapper, "trial_type") <- "multi_arm"
  attr(wrapper, "scenario_params") <- list(
    arms = arm_names,
    medians = c(ref_median, exp_median),
    hr_true = hr_true,
    weibull_shape = weibull_shape
  )
  attr(wrapper, "objective_for_bo") <- "EN"
  attr(wrapper, "constraints_for_bo") <- c("power", "type1", "PET_fut_null", "PET_eff_alt")

  wrapper
}

#' Create hybrid single-arm to between-arm wrapper from CSV row
#'
#' This wrapper creates a hybrid trial that:
#' 1. Begins with single-arm (SA) monitoring against historical control
#' 2. Evaluates conversion to between-arm (BA) comparison based on PP
#' 3. Uses seamless data from SA phase in BA comparison
#'
#' @param row Data frame row with columns:
#'   Required:
#'     - ref_arm_name: Reference arm name
#'     - exp_arm_name: Experimental arm name
#'     - ref_median: Reference arm median survival (months)
#'     - exp_median: Experimental arm median survival (months)
#'     - historical_median: Historical control median for SA comparison
#'     - weibull_shape: Weibull shape parameter
#'   Optional Phase 1 (SA):
#'     - eff_sa: SA efficacy threshold (default 0.90)
#'     - fut_sa: SA futility threshold (default 0.10)
#'     - hr_threshold_sa: Target HR vs historical (default 0.80)
#'     - ev_sa: Min events for SA interim (default 15)
#'     - nmax_sa: Max N per arm in SA phase (default 40)
#'   Optional Conversion:
#'     - pp_go: PP threshold to proceed to BA (default 0.70)
#'     - pp_nogo: PP threshold to stop (default 0.20)
#'     - conversion_trigger: "any_single_success", "all_single_success", "k_of_K"
#'     - ss_method: "predictive" or "posterior" (default "predictive")
#'     - max_additional_n: Max additional patients for BA (default 60)
#'   Optional Phase 2 (BA):
#'     - eff_ba: BA efficacy threshold (default 0.975)
#'     - fut_ba: BA futility threshold (default 0.05)
#'     - ev_ba: Min events for BA interim (default 15)
#'     - nmax_ba: Max N per arm in BA phase (default 80)
#'   Optional Structural:
#'     - futility_action: "stop_trial", "drop_arm", "continue"
#'     - prior_strength: Gamma prior concentration (default 0.5)
#'     - n_intervals: Number of PWE intervals (default 8)
#'     - n_outer: MC outer samples for PP (default 1000)
#'     - fidelity_low, fidelity_med, fidelity_high: Custom fidelity levels
#'
#' @param normalization_bounds Optional list for objective scaling
#'
#' @return Simulator wrapper function with signature: function(theta, fidelity, seed, ...)
#'
#' @export
create_hybrid_wrapper_simple <- function(row, normalization_bounds = NULL) {

  # Validate required columns
  required <- c("ref_arm_name", "exp_arm_name", "ref_median", "exp_median",
                "historical_median", "weibull_shape")
  missing <- setdiff(required, names(row))
  if (length(missing) > 0) {
    stop("Missing required columns for hybrid wrapper: ",
         paste(missing, collapse = ", "))
  }

  # Extract arm configuration
  ref_arm_name <- as.character(row$ref_arm_name)
  exp_arm_name <- as.character(row$exp_arm_name)
  ref_median <- as.numeric(row$ref_median)
  exp_median <- as.numeric(row$exp_median)
  historical_median <- as.numeric(row$historical_median)
  weibull_shape <- as.numeric(row$weibull_shape)

  # Calculate true hazard ratios for scenarios
  hr_exp_vs_hist <- historical_median / exp_median  # Lower = better
  hr_ref_vs_hist <- historical_median / ref_median
  hr_exp_vs_ref <- ref_median / exp_median  # True BA HR

  # Time and accrual parameters
  accrual_rate <- as.numeric(row$accrual_rate %||% 2.0)
  fu_time <- as.numeric(row$fu_time %||% 120)
  max_trial_time <- as.numeric(row$max_trial_time %||% 72)
  modeling_horizon <- as.numeric(row$modeling_horizon %||% 24)

  # EN weights (for weighting E_0[N] vs E_1[N])
  w_null <- as.numeric(row$w_null %||% 0.5)
  w_alt <- as.numeric(row$w_alt %||% 0.5)

  # Unified loss function weights from taxonomy (see docs/plans/2026-01-29-factorial-design-taxonomy.md)
  # L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
  #
  # CRITICAL FIX (2026-02-02): Map taxonomy w_N to simulator weights w_EN/w_total_n
  # Previously, hybrid wrapper simply used weighted_EN_N = EN_total, ignoring w_N entirely.
  w_N_raw <- row$w_N
  w_N <- apply_wn_regularizer(w_N_raw)

  # Derive simulator weights from taxonomy w_N:
  w_total_n <- w_N
  w_EN <- 1.0 - w_N

  # Stopping structure: controls SA-phase interim stopping behavior
  # - "futility_only": Only futility stopping at SA interims (eff_sa fixed at 1.0)
  # - "bidirectional": Both futility AND efficacy stopping at SA interims
  # BA conversion decision is always efficacy-driven regardless of this setting.
  stopping_structure_raw <- row$stopping_structure
  stopping_structure <- if (is.null(stopping_structure_raw) || is.na(stopping_structure_raw) || !nzchar(stopping_structure_raw)) {
    "bidirectional"
  } else {
    as.character(stopping_structure_raw)
  }
  disable_sa_eff_stop <- (stopping_structure == "futility_only")

  # Rule variant: controls how the between-arm HR margin (delta_HR) enters the
  # decision rule. The BA decision compares HR (efficacy = HR < 1).
  #   current:   BA futility uses HR >= 1 - delta_HR; efficacy unbuffered (HR < 1)
  #   symmetric: BA efficacy ALSO buffered (HR < 1 - delta_HR)
  #   no_margin: delta_HR forced to 0 on both sides
  # hr_margin (delta_HR) is BO-calibrated; hr_eff_margin is derived from it.
  rule_variant <- as.character(row$rule_variant %||% "current")
  if (!rule_variant %in% c("current", "symmetric", "no_margin")) {
    stop("create_hybrid_wrapper_simple: rule_variant must be 'current', 'symmetric', or 'no_margin' ",
         "for hybrid/seamless designs; got: ", rule_variant, ". (dual_margin is single-arm only.)")
  }

  # ==========================================================================
  # FIDELITY: globals.yml as default, row overrides honored for testing
  # ==========================================================================
  # Production scenarios use globals.yml (no fidelity columns in CSV).
  # Test scripts can pass explicit fidelity_low/med/high for quick runs.
  # ==========================================================================
  source("R/globals_loader.R")
  globals_fidelity <- get_fidelity_from_globals()

  # Check for explicit row overrides (for test scripts)
  row_low <- if ("fidelity_low" %in% names(row) && !is.na(row$fidelity_low)) as.integer(row$fidelity_low) else NULL
  row_med <- if ("fidelity_med" %in% names(row) && !is.na(row$fidelity_med)) as.integer(row$fidelity_med) else NULL
  row_high <- if ("fidelity_high" %in% names(row) && !is.na(row$fidelity_high)) as.integer(row$fidelity_high) else NULL

  # Use row values if ALL three are provided, otherwise use globals
  if (!is.null(row_low) && !is.null(row_med) && !is.null(row_high)) {
    fidelity_levels <- c(low = row_low, med = row_med, high = row_high)
    message("  Using row-level fidelity override: ", row_low, "/", row_med, "/", row_high)
  } else {
    fidelity_levels <- globals_fidelity$levels
  }

  # Cache workers
  cached_num_workers <- detect_num_workers(verbose = TRUE)

  # Arm names vector
  arm_names <- c(ref_arm_name, exp_arm_name)

  # Build wrapper
  wrapper <- function(theta, fidelity = "low", seed = NULL, ...) {

    # Coerce theta to a list so the theta$param accesses below work whether the
    # caller passes a named list (normal BO) or a named numeric vector (the
    # three-stage validation tier and the cross-philosophy warm-start path).
    # Without this, theta$nmax_sa throws "$ operator is invalid for atomic
    # vectors" on a named vector. The single-arm/multi-arm wrappers already
    # coerce via as.list(theta); this brings the hybrid wrapper into line.
    if (!is.list(theta)) theta <- as.list(theta)

    fidelity <- match.arg(fidelity, c("low", "med", "high"))
    num_simulations <- fidelity_levels[[fidelity]]

    # Helper: Get value with NA fallback (handles both NULL and NA)
    get_val <- function(primary, fallback) {
      # Handle NULL first, then NA (is.na(NULL) returns logical(0))
      if (is.null(primary)) return(fallback)
      if (length(primary) == 0) return(fallback)
      if (is.na(primary[1])) return(fallback)
      primary
    }
    get_int <- function(primary, fallback) {
      val <- get_val(primary, fallback)
      if (is.null(val) || length(val) == 0 || is.na(val[1])) {
        return(as.integer(fallback))
      }
      as.integer(val)
    }

    # Build hybrid theta from row defaults + BO-calibrated theta
    # First extract nmax_sa (needed for sample size resolution)
    nmax_sa_resolved <- get_int(theta$nmax_sa, get_int(as.numeric(row$nmax_sa), 40))

    # Resolve nmax_ba from n_add_ba or direct nmax_ba with precedence rules:
    # 1. If n_add_ba provided: nmax_ba = nmax_sa + n_add_ba
    # 2. If both provided and conflict: error
    # 3. If only nmax_ba provided: validate nmax_ba >= nmax_sa
    # Also ties SSR search (max_additional_n) to the BA extension cap
    raw_nmax_ba <- get_int(theta$nmax_ba, get_int(as.numeric(row$nmax_ba), NA))
    raw_n_add_ba <- get_int(theta$n_add_ba, get_int(as.numeric(row$n_add_ba), NA))
    raw_max_additional_n <- get_int(theta$max_additional_n, get_int(as.numeric(row$max_additional_n), NA))

    sample_size_resolved <- resolve_hybrid_sample_size(
      nmax_sa = nmax_sa_resolved,
      nmax_ba = if (is.na(raw_nmax_ba)) NULL else raw_nmax_ba,
      n_add_ba = if (is.na(raw_n_add_ba)) NULL else raw_n_add_ba,
      max_additional_n = if (is.na(raw_max_additional_n)) NULL else raw_max_additional_n,
      default_nmax_ba = 80L
    )

    # Trim n_add_candidates to not exceed the resolved max_additional_n
    # (which is already capped to n_add_ba by resolve_hybrid_sample_size)
    # This prevents PP curve from recommending additions larger than allowed
    n_add_candidates_default <- seq(10, 100, by = 10)
    n_add_candidates_trimmed <- n_add_candidates_default[n_add_candidates_default <= sample_size_resolved$max_additional_n]
    if (length(n_add_candidates_trimmed) == 0) {
      # If max_additional_n is very small, use just that value
      n_add_candidates_trimmed <- sample_size_resolved$max_additional_n
    }

    hybrid_theta <- list(
      # Phase 1 (SA) - from theta or row defaults
      # When SA is futility-only, fix eff_sa = 1.0 (impossible threshold disables SA efficacy stopping)
      # This means SA interims can only stop for futility, not efficacy
      eff_sa = if (disable_sa_eff_stop) 1.0 else get_val(theta$eff_sa, get_val(as.numeric(row$eff_sa), 0.90)),
      fut_sa = get_val(theta$fut_sa, get_val(as.numeric(row$fut_sa), 0.10)),
      # D4: hr_threshold_sa fixed at 1.0 so the SA comparator is median > M_ctrl
      # (Web Appendix A.4.3 conversion rule), NOT median > 1.25 * M_ctrl. This is a
      # fixed config value, not a BO-calibrated parameter (A.4.6 13-parameter vector).
      hr_threshold_sa = get_val(theta$hr_threshold_sa, get_val(as.numeric(row$hr_threshold_sa), 1.0)),
      ev_sa = get_int(theta$ev_sa, get_int(as.numeric(row$ev_sa), 15)),
      nmax_sa = nmax_sa_resolved,

      # Conversion
      conversion_trigger = get_val(theta$conversion_trigger, get_val(as.character(row$conversion_trigger), "any_single_success")),
      k_required = get_int(theta$k_required, get_int(as.numeric(row$k_required), 1)),
      pp_go = get_val(theta$pp_go, get_val(as.numeric(row$pp_go), 0.70)),
      pp_nogo = get_val(theta$pp_nogo, get_val(as.numeric(row$pp_nogo), 0.20)),
      ss_method = get_val(theta$ss_method, get_val(as.character(row$ss_method), "predictive")),
      max_additional_n = sample_size_resolved$max_additional_n,  # Capped to n_add_ba
      n_add_candidates = n_add_candidates_trimmed,  # Trimmed to n_add_ba

      # Phase 2 (BA) - nmax_ba is absolute per-arm cap (resolved from n_add_ba or direct)
      eff_ba = get_val(theta$eff_ba, get_val(as.numeric(row$eff_ba), 0.975)),
      fut_ba = get_val(theta$fut_ba, get_val(as.numeric(row$fut_ba), 0.05)),
      ev_ba = get_int(theta$ev_ba, get_int(as.numeric(row$ev_ba), 15)),
      nmax_ba = sample_size_resolved$nmax_ba,  # Resolved absolute per-arm cap

      # Between-arm HR margin (delta_HR). Task 1.6: hr_margin is now a BO-calibrated
      # parameter of the seamless 13-parameter vector. The C++ hybrid simulator
      # reads theta_list["hr_margin"] / theta_list["hr_eff_margin"] (Task 1.4).
      #   current/symmetric: hr_margin = delta_HR (BA futility buffer)
      #   no_margin:         hr_margin forced to 0
      #   symmetric:         hr_eff_margin = delta_HR (also buffers BA efficacy);
      #                      otherwise 0 (efficacy comparator stays HR < 1).
      hr_margin = if (rule_variant == "no_margin") 0 else
        get_val(theta$hr_margin, get_val(as.numeric(row$hr_margin), 0.05)),
      hr_eff_margin = if (rule_variant == "symmetric")
        get_val(theta$hr_margin, get_val(as.numeric(row$hr_margin), 0.05)) else 0,

      # Futility handling
      futility_action = get_val(theta$futility_action, get_val(as.character(row$futility_action), "drop_arm")),

      # Structural
      prior_strength = get_val(theta$prior_strength, get_val(as.numeric(row$prior_strength), 0.5)),
      n_outer = get_int(theta$n_outer, get_int(as.numeric(row$n_outer), 1000)),
      n_inner = get_int(theta$n_inner, get_int(as.numeric(row$n_inner), 250))
    )

    # Validate hybrid_theta - check for NA values
    na_params <- names(hybrid_theta)[vapply(hybrid_theta, function(x) {
      if (is.atomic(x) && length(x) == 1) is.na(x) else FALSE
    }, logical(1))]
    if (length(na_params) > 0) {
      stop("hybrid_theta contains NA values for: ", paste(na_params, collapse = ", "),
           "\nCheck that theta and row contain valid values for these parameters.")
    }

    # Build base_args for evolveTrial hybrid simulator
    n_intervals <- get_int(theta$n_intervals, get_int(as.numeric(row$n_intervals), 8))

    if (is.na(n_intervals) || n_intervals < 1) {
      stop("n_intervals must be a positive integer, got: ", n_intervals)
    }

    base_args <- list(
      num_simulations = num_simulations,
      diagnostics = FALSE,
      parallel_replicates = TRUE,
      num_workers = cached_num_workers,
      cluster_type = "auto",  # FORK on Unix (faster, shared memory), PSOCK on Windows

      # Arm configuration
      arm_names = arm_names,
      reference_arm_name = ref_arm_name,
      compare_arms_option = TRUE,
      weibull_shape_true_arms = setNames(c(weibull_shape, weibull_shape), arm_names),
      weibull_median_true_arms = setNames(c(ref_median, exp_median), arm_names),
      null_median_arms = setNames(c(ref_median, ref_median), arm_names),
      futility_median_arms = setNames(c(ref_median, ref_median), arm_names),

      # Historical control for SA comparison
      historical_median = historical_median,

      # Time intervals
      n_intervals = n_intervals,
      interval_cutpoints_sim = seq(0, fu_time, length.out = n_intervals + 1),
      max_follow_up_sim = fu_time,
      censor_max_time_sim = fu_time,
      max_trial_time = max_trial_time,

      # Priors
      prior_alpha_params_model = rep(hybrid_theta$prior_strength, n_intervals),
      prior_beta_params_model = rep(hybrid_theta$prior_strength, n_intervals),
      num_posterior_draws = 5000,

      # Sample size & accrual
      cohort_size_per_arm = 1L,
      min_patients_per_arm = 10,
      overall_accrual_rate = accrual_rate,
      randomization_probs = setNames(c(0.5, 0.5), arm_names)
    )

    # Scenario parameters for true effects
    scenario_params <- list(
      historical_median = historical_median,
      ref_median = ref_median,
      exp_median = exp_median,
      weibull_shape = weibull_shape,
      hr_exp_vs_hist = hr_exp_vs_hist,
      hr_ref_vs_hist = hr_ref_vs_hist,
      hr_exp_vs_ref = hr_exp_vs_ref
    )

    # Validate base_args before calling simulator
    if (is.null(base_args$interval_cutpoints_sim) || length(base_args$interval_cutpoints_sim) < 2) {
      stop("base_args$interval_cutpoints_sim must have at least 2 elements")
    }
    if (is.null(base_args$overall_accrual_rate) || base_args$overall_accrual_rate <= 0) {
      stop("base_args$overall_accrual_rate must be positive")
    }

    # Set seed if provided
    if (!is.null(seed)) set.seed(seed)

    # Call the hybrid simulator
    result <- sim_fun_hybrid(
      hybrid_theta = hybrid_theta,
      base_args = base_args,
      scenario_params = scenario_params,
      num_simulations = num_simulations,
      parallel = TRUE,
      n_cores = cached_num_workers,
      seed = seed
    )

    # Add EN weights for objective computation
    theta_with_weights <- c(as.list(theta), list(
      w_null = w_null, w_alt = w_alt
    ))

    if (!is.null(normalization_bounds)) {
      theta_with_weights <- c(theta_with_weights, normalization_bounds)
    }

    # Compute weighted objective using scenario-specific w_null/w_alt
    # FIX (2026-02-17): sim_fun_hybrid hardcodes EN_total = 0.5*EN_null + 0.5*EN_alt,
    # ignoring w_null/w_alt. Override both EN and EN_total here with correct weights.
    if (!is.null(result$EN_null) && !is.null(result$EN_alt)) {
      result$EN <- w_null * result$EN_null + w_alt * result$EN_alt
      result$EN_total <- result$EN
    }

    # Compute weighted_EN_N for weighted objectives (CRITICAL FIX 2026-02-02)
    # For hybrid trials, weighted_EN_N must properly combine EN and N_max based on w_N.
    # Previously this just used EN_total, ignoring w_N (minimax/admissible weights).
    #
    # Formula: weighted_EN_N = w_EN * EN_normalized + w_total_n * total_n_normalized
    # where w_total_n = w_N and w_EN = 1 - w_N (derived from taxonomy)

    EN_for_obj <- result$EN_total %||% result$EN %||% NA_real_

    # For hybrid trials, total_n = 2 * nmax_ba (both arms at per-arm cap for 1:1 randomization)
    # nmax_ba is available in hybrid_theta which was constructed above
    total_n_for_obj <- 2 * hybrid_theta$nmax_ba

    # Normalization bounds (use provided bounds or static defaults)
    if (!is.null(normalization_bounds)) {
      total_n_norm_min <- normalization_bounds$bounds_total_n_min %||% 40
      total_n_norm_max <- normalization_bounds$bounds_total_n_max %||% 200
      EN_norm_min <- normalization_bounds$bounds_EN_min %||% (total_n_norm_min * 0.3)
      EN_norm_max <- normalization_bounds$bounds_EN_max %||% (total_n_norm_max * 0.8)
    } else {
      # Static defaults for typical adaptive trial ranges
      total_n_norm_min <- 40
      total_n_norm_max <- 200
      EN_norm_min <- 12   # ~30% of min total_n
      EN_norm_max <- 160  # ~80% of max total_n
    }

    # Normalize to [0, 1]
    EN_normalized <- (EN_for_obj - EN_norm_min) / (EN_norm_max - EN_norm_min)
    total_n_normalized <- (total_n_for_obj - total_n_norm_min) / (total_n_norm_max - total_n_norm_min)

    # Clamp to [0, 1] for robustness
    EN_normalized <- max(0, min(1, EN_normalized))
    total_n_normalized <- max(0, min(1, total_n_normalized))

    # Weighted combination (lower is better)
    weighted_obj <- w_EN * EN_normalized + w_total_n * total_n_normalized

    # Scale back to interpretable range based on dominant weight
    if (w_total_n > w_EN) {
      # Minimax: scale to total_n range
      result$weighted_EN_N <- weighted_obj * (total_n_norm_max - total_n_norm_min) + total_n_norm_min
    } else {
      # Optimal or admissible: scale to EN range
      result$weighted_EN_N <- weighted_obj * (EN_norm_max - EN_norm_min) + EN_norm_min
    }

    # =========================================================================
    # Attach per-metric variance for hetGP surrogate (GitHub #12)
    # =========================================================================
    # SYNCHRONIZATION NOTE: Variance attachment logic appears in three places:
    #   1. scripts/sim_fun_evolveTrial_unified.R (single-arm + multi-arm path)
    #   2. HERE (hybrid path)
    #   3. evolveTrial source: run_simulation_pure() and compute_hybrid_oc_cpp()
    # If you change variance computation in one place (e.g., add a new metric,
    # change the formula), you MUST update ALL three places to keep them in sync.
    # See docs/HETGP_VARIANCE_NOTES.md for the full data flow diagram.
    # =========================================================================
    Var_EN_null <- result$var_EN_null %||% NA_real_
    Var_EN_alt  <- result$var_EN_alt  %||% NA_real_
    # Weighted EN variance: EN = w_null*EN_null + w_alt*EN_alt
    Var_EN <- if (!is.na(Var_EN_null) && !is.na(Var_EN_alt)) {
      w_null^2 * Var_EN_null + w_alt^2 * Var_EN_alt
    } else NA_real_
    var_vec <- c(
      power         = result$var_power         %||% NA_real_,
      type1         = result$var_type1         %||% NA_real_,
      type1_between = result$var_type1_between %||% NA_real_,
      EN_null       = Var_EN_null,
      EN_alt        = Var_EN_alt,
      EN            = Var_EN,
      EN_total      = Var_EN,
      weighted_EN_N = NA_real_
    )
    attr(result, "variance") <- var_vec
    attr(result, "n_rep") <- as.integer(num_simulations)

    result
  }

  # Metadata
  attr(wrapper, "trial_type") <- "hybrid"
  attr(wrapper, "scenario_params") <- list(
    arms = arm_names,
    medians = c(ref_median, exp_median),
    historical_median = historical_median,
    hr_exp_vs_hist = hr_exp_vs_hist,
    hr_exp_vs_ref = hr_exp_vs_ref,
    weibull_shape = weibull_shape
  )
  attr(wrapper, "objective_for_bo") <- "weighted_EN_N"  # Fixed 2026-02-02: now respects w_N weight
  attr(wrapper, "constraints_for_bo") <- c("power", "type1", "type1_between", "P_conversion")

  wrapper
}

#' Hybrid trial simulator function
#'
#' Runs Monte Carlo simulation of hybrid SA-to-BA trials.
#' This function is called by create_hybrid_wrapper_simple().
#'
#' Uses Rcpp implementation for ~20-30x speedup when available.
#'
#' @param hybrid_theta Hybrid design parameters from create_hybrid_theta()
#' @param base_args evolveTrial base configuration
#' @param scenario_params Scenario parameters (true effects)
#' @param num_simulations Number of MC replications
#' @param parallel Whether to run in parallel (ignored for Rcpp version)
#' @param n_cores Number of cores for parallel execution (ignored for Rcpp)
#' @param seed Random seed
#' @param use_rcpp Whether to use the Rcpp implementation (default TRUE)
#'
#' @return List with operating characteristics
sim_fun_hybrid <- function(hybrid_theta, base_args, scenario_params,
                           num_simulations = 1000, parallel = TRUE,
                           n_cores = NULL, seed = NULL, use_rcpp = TRUE) {

  # Use Rcpp implementation if available (20-30x faster)
  # Check in evolveTrial package namespace explicitly
  if (use_rcpp && requireNamespace("evolveTrial", quietly = TRUE)) {
    if (exists("compute_hybrid_oc_rcpp", where = asNamespace("evolveTrial"), mode = "function")) {
      # Extract parallel settings from base_args or use defaults
      parallel_replicates <- isTRUE(base_args$parallel_replicates) || isTRUE(parallel)
      num_workers <- base_args$num_workers %||% n_cores %||% (parallel::detectCores() - 1L)

      # Guard against invalid num_workers (0, NA, or negative)
      if (is.na(num_workers) || num_workers < 1L) {
        num_workers <- 1L
      }

      if (parallel_replicates && num_workers > 1) {
        message("[RCPP] Using C++ implementation with ", num_workers, " parallel workers")
      } else {
        message("[RCPP] Using C++ implementation (single-threaded)")
      }

      # Try with parallel args first, fall back to basic call if not supported
      result <- tryCatch({
        evolveTrial::compute_hybrid_oc_rcpp(
          hybrid_theta = hybrid_theta,
          base_args = base_args,
          scenario_params = scenario_params,
          num_simulations = num_simulations,
          seed = seed,
          parallel_replicates = parallel_replicates,
          num_workers = num_workers
        )
      }, error = function(e) {
        if (grepl("unused argument", e$message)) {
          # Older evolveTrial version without parallel args - retry without them
          message("[RCPP] Falling back to basic Rcpp call (parallel args not supported)")
          evolveTrial::compute_hybrid_oc_rcpp(
            hybrid_theta = hybrid_theta,
            base_args = base_args,
            scenario_params = scenario_params,
            num_simulations = num_simulations,
            seed = seed
          )
        } else {
          stop(e)  # Re-throw other errors
        }
      })
      return(result)
    }
  }

  # Fall back to R implementation
  message("[R] Using R implementation (consider installing evolveTrial with Rcpp support)")

  # Check if evolveTrial hybrid functions are available
  if (!exists("create_hybrid_state", mode = "function")) {
    # Try to source from evolveTrial
    hybrid_trial_path <- file.path(
      dirname(dirname(getwd())), "evolveTrial", "R", "hybrid_trial.R"
    )
    if (file.exists(hybrid_trial_path)) {
      source(hybrid_trial_path)
    } else {
      stop("hybrid_trial.R not found. Please ensure evolveTrial hybrid functions are available.")
    }
  }

  if (!exists("perform_ssr", mode = "function")) {
    hybrid_ssr_path <- file.path(
      dirname(dirname(getwd())), "evolveTrial", "R", "hybrid_ssr.R"
    )
    if (file.exists(hybrid_ssr_path)) {
      source(hybrid_ssr_path)
    }
  }

  if (!exists("classify_trial_outcome", mode = "function")) {
    hybrid_decisions_path <- file.path(
      dirname(dirname(getwd())), "evolveTrial", "R", "hybrid_decisions.R"
    )
    if (file.exists(hybrid_decisions_path)) {
      source(hybrid_decisions_path)
    }
  }

  # Convert hybrid_theta to proper class if needed
  if (!inherits(hybrid_theta, "hybrid_theta")) {
    hybrid_theta <- do.call(create_hybrid_theta, hybrid_theta)
  }

  if (!is.null(seed)) set.seed(seed)

  # Single trial simulation function
  simulate_one_trial <- function(i, scenario_type = "alternative") {

    # Initialize state
    state <- create_hybrid_state(
      arm_names = base_args$arm_names,
      reference_arm = base_args$reference_arm_name,
      theta = hybrid_theta,
      base_args = base_args
    )

    # Simulate enrollment and follow-up
    # Use generalized total calculation for unequal randomization support
    # Note: For 1:1 this equals 2 * nmax_ba; for 2:1 this equals 3 * nmax_ba
    # Future extension: support >2 arms with arm-specific caps
    randomization_probs <- base_args$randomization_probs %||% c(0.5, 0.5)
    max_patients <- compute_max_total_n(hybrid_theta$nmax_ba, randomization_probs)
    accrual_rate <- base_args$overall_accrual_rate
    enrollment_duration <- max_patients / accrual_rate
    max_time <- base_args$max_trial_time %||% (enrollment_duration + 24)

    # Generate patient data
    enrollment_times <- sort(runif(max_patients, 0, enrollment_duration))
    arm_assignments <- sample(base_args$arm_names, max_patients, replace = TRUE,
                               prob = base_args$randomization_probs)

    # Generate survival times using WEIBULL distribution (matches evolveTrial)
    # Get Weibull shape from scenario_params (required, from CSV)
    weibull_shape <- scenario_params$weibull_shape

    # Use evolveTrial's calculate_weibull_scale() to prevent drift
    # (exported from evolveTrial, or use ::: if not yet exported)
    calculate_weibull_scale <- if (exists("calculate_weibull_scale", mode = "function")) {
      get("calculate_weibull_scale", mode = "function")
    } else {
      # Fallback to evolveTrial internal function
      evolveTrial:::calculate_weibull_scale
    }

    # Get median values for each scenario type
    if (scenario_type == "null_global") {
      ref_median_true <- scenario_params$historical_median
      exp_median_true <- scenario_params$historical_median
    } else if (scenario_type == "null_between") {
      null_between_improvement <- scenario_params$null_between_improvement %||% 1.25
      ref_median_true <- scenario_params$historical_median * null_between_improvement
      exp_median_true <- scenario_params$historical_median * null_between_improvement
    } else {
      ref_median_true <- scenario_params$ref_median
      exp_median_true <- scenario_params$exp_median
    }

    ref_scale <- calculate_weibull_scale(ref_median_true, weibull_shape)
    exp_scale <- calculate_weibull_scale(exp_median_true, weibull_shape)

    for (p in seq_len(max_patients)) {
      arm <- arm_assignments[p]

      # Generate survival time from WEIBULL (consistent with evolveTrial)
      if (arm == base_args$reference_arm_name) {
        surv_time <- rweibull(1, shape = weibull_shape, scale = ref_scale)
      } else {
        surv_time <- rweibull(1, shape = weibull_shape, scale = exp_scale)
      }

      # Apply administrative censoring at max follow-up
      fu_time <- base_args$max_follow_up_sim %||% 120
      is_censored <- surv_time > fu_time
      observed_surv_time <- min(surv_time, fu_time)

      event_time <- enrollment_times[p] + observed_surv_time

      # Add to registry
      # IMPORTANT: Store is_admin_censored to preserve censoring status during follow-up updates
      # The event column should remain FALSE for censored patients even when event_time <= t
      state$registries[[arm]] <- rbind(state$registries[[arm]], data.frame(
        patient_id = p,
        enrollment_time = enrollment_times[p],
        event_time = event_time,
        observed_time = NA_real_,
        event = !is_censored,  # TRUE if event observed, FALSE if censored
        is_admin_censored = is_censored,  # Track censoring status permanently
        stringsAsFactors = FALSE
      ))
    }

    # Run state machine until terminal
    interim_times <- seq(hybrid_theta$ev_sa / accrual_rate,
                         max_time,
                         by = base_args$interim_calendar_beat %||% 3)

    for (t in interim_times) {
      if (state$current_state == "STATE_STOP") break

      state$current_time <- t
      state$interim_count <- state$interim_count + 1

      # Update observed times and events
      for (arm in base_args$arm_names) {
        registry <- state$registries[[arm]]
        for (j in seq_len(nrow(registry))) {
          if (registry$enrollment_time[j] <= t) {
            state$n_enrolled[arm] <- max(state$n_enrolled[arm],
                                          sum(registry$enrollment_time <= t))
            registry$observed_time[j] <- min(registry$event_time[j], t) -
              registry$enrollment_time[j]
            # BUG FIX: Only update event if NOT administratively censored
            # Censored patients must remain event=FALSE even after event_time passes
            # (event_time for censored patients is enrollment + fu_time, not true event time)
            if (!registry$is_admin_censored[j]) {
              registry$event[j] <- registry$event_time[j] <= t
            }
            # else: event remains FALSE (as set during data generation)
          }
        }
        state$registries[[arm]] <- registry
      }

      # Update state machine
      state <- update_hybrid_state(state, hybrid_theta, base_args, scenario_params)
    }

    # Force terminal if not already
    if (state$current_state != "STATE_STOP") {
      state$current_state <- "STATE_STOP"
      state$trial_outcome <- "max_time_reached"
      state$stop_reason <- "Reached maximum trial time"
    }

    # Compile results
    compile_hybrid_results(state, hybrid_theta)
  }

  # Run simulations for each scenario
  scenarios_to_run <- c("null_global", "null_between", "alternative")

  results_by_scenario <- lapply(scenarios_to_run, function(scenario_type) {

    if (parallel && !is.null(n_cores) && n_cores > 1) {
      # Parallel execution
      cl <- parallel::makeCluster(n_cores)
      on.exit(parallel::stopCluster(cl))

      parallel::clusterExport(cl, c(
        "hybrid_theta", "base_args", "scenario_params",
        "create_hybrid_state", "create_hybrid_theta",
        "update_hybrid_state", "handle_state_single",
        "handle_state_consider_conversion", "handle_state_between",
        "compute_p_single_arm", "compute_p_between_arm",
        "compute_pp_curve", "compile_hybrid_results",
        "update_posteriors", "compute_interval_metrics",
        "check_conversion_trigger", "handle_sa_futility",
        "get_historical_hazard", "count_arm_events",
        "compute_pwe_median", "simulate_pwe_survival",
        "compute_pp_predictive", "compute_pp_predictive_full",
        "compute_pp_posterior", "simulate_future_arm_pwe",
        "HYBRID_STATES", "%||%"
      ), envir = environment())

      # Load evolveTrial on workers with validation
      load_results <- parallel::clusterEvalQ(cl, {
        if (!requireNamespace("evolveTrial", quietly = TRUE)) {
          stop("evolveTrial package must be installed on all workers for parallel hybrid trial simulation")
        }
        library(evolveTrial)
        TRUE
      })

      # Verify all workers loaded successfully
      if (!all(sapply(load_results, isTRUE))) {
        parallel::stopCluster(cl)
        stop("Failed to load evolveTrial on one or more parallel workers")
      }

      trial_results <- parallel::parLapply(cl, seq_len(num_simulations),
                                            simulate_one_trial,
                                            scenario_type = scenario_type)
    } else {
      # Sequential execution
      trial_results <- lapply(seq_len(num_simulations), simulate_one_trial,
                               scenario_type = scenario_type)
    }

    # Aggregate results
    aggregate_hybrid_scenario(trial_results, scenario_type)
  })

  names(results_by_scenario) <- scenarios_to_run

  # Combine into final output
  list(
    # Power and type I error
    power = results_by_scenario$alternative$success_rate,
    type1 = results_by_scenario$null_global$success_rate,
    type1_between = results_by_scenario$null_between$ba_success_rate,

    # Expected sample sizes
    EN_null = results_by_scenario$null_global$EN_total,
    EN_alt = results_by_scenario$alternative$EN_total,
    # NOTE: This default 0.5/0.5 weighting is overridden by the wrapper closure
    # with correct w_null/w_alt weights after sim_fun_hybrid returns.
    EN_total = 0.5 * results_by_scenario$null_global$EN_total +
      0.5 * results_by_scenario$alternative$EN_total,

    # Conversion rates
    P_conversion_null = results_by_scenario$null_global$conversion_rate,
    P_conversion_alt = results_by_scenario$alternative$conversion_rate,

    # Phase-specific
    P_eff_sa_alt = results_by_scenario$alternative$sa_efficacy_rate,
    P_fut_sa_null = results_by_scenario$null_global$sa_futility_rate,

    # BA-specific
    P_eff_ba_alt = results_by_scenario$alternative$ba_efficacy_rate,
    P_fut_ba_null = results_by_scenario$null_global$ba_futility_rate,

    # Sample size details
    EN_phase1 = results_by_scenario$alternative$EN_phase1,
    EN_phase2_cond = results_by_scenario$alternative$EN_phase2_cond,

    # Duration
    ET_total = results_by_scenario$alternative$ET_total,

    # Variance estimates for heteroskedastic GP
    var_power = results_by_scenario$alternative$var_success_rate,
    var_type1 = results_by_scenario$null_global$var_success_rate,

    # Raw results for debugging
    results_by_scenario = results_by_scenario
  )
}

#' Aggregate hybrid trial results for a single scenario
#'
#' @param trial_results List of individual trial results
#' @param scenario_type Scenario name
#'
#' @return Aggregated metrics
aggregate_hybrid_scenario <- function(trial_results, scenario_type) {

  n_trials <- length(trial_results)

  # Extract vectors
  success <- sapply(trial_results, function(r) {
    r$decision %in% c("ba_efficacy", "ba_efficacy_at_max") ||
      (r$sa_efficacy_any && r$conversion_decision %in% c("NO_GO", "AMBIGUOUS_NOGO"))
  })

  ba_success <- sapply(trial_results, function(r) {
    r$ba_efficacy %||% FALSE
  })

  converted <- sapply(trial_results, function(r) r$converted %||% FALSE)
  sa_efficacy <- sapply(trial_results, function(r) r$sa_efficacy_any %||% FALSE)
  sa_futility <- sapply(trial_results, function(r) r$sa_futility_any %||% FALSE)
  ba_efficacy <- sapply(trial_results, function(r) r$ba_efficacy %||% FALSE)
  ba_futility <- sapply(trial_results, function(r) r$ba_futility %||% FALSE)

  total_n <- sapply(trial_results, function(r) r$total_n %||% 0)
  n_phase1 <- sapply(trial_results, function(r) r$n_phase1 %||% 0)
  n_phase2 <- sapply(trial_results, function(r) r$n_phase2 %||% 0)
  duration <- sapply(trial_results, function(r) r$duration %||% 0)

  success_rate <- mean(success)

  list(
    scenario = scenario_type,
    n_trials = n_trials,

    # Primary
    success_rate = success_rate,
    ba_success_rate = mean(ba_success),
    var_success_rate = success_rate * (1 - success_rate) / n_trials,

    # Conversion
    conversion_rate = mean(converted),

    # SA phase
    sa_efficacy_rate = mean(sa_efficacy),
    sa_futility_rate = mean(sa_futility),

    # BA phase
    ba_efficacy_rate = mean(ba_efficacy),
    ba_futility_rate = mean(ba_futility),

    # Sample sizes
    EN_total = mean(total_n),
    EN_phase1 = mean(n_phase1),
    EN_phase2 = mean(n_phase2),
    EN_phase2_cond = if (sum(converted) > 0) mean(n_phase2[converted]) else 0,

    # Duration
    ET_total = mean(duration),

    # Quantiles
    total_n_q25 = quantile(total_n, 0.25),
    total_n_q50 = quantile(total_n, 0.50),
    total_n_q75 = quantile(total_n, 0.75)
  )
}
