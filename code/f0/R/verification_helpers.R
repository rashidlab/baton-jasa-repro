# verification_helpers.R
# Helper functions for high-fidelity verification with per-replicate data

#' Build base evolveTrial arguments from scenario configuration
#'
#' @param scenario Scenario row from scenarios CSV
#' @param theta Design parameters (from BO optimal design)
#' @param config Run configuration (optional)
#' @return List of base arguments for evolveTrial
build_base_args_from_scenario <- function(scenario, theta, config = NULL) {

  # Load config if not provided
  if (is.null(config)) {
    config <- read_csv("config/run_config.csv", show_col_types = FALSE)
    config <- setNames(as.list(config$value), config$setting)
  }

  # Build base arguments
  # Note: Use total_n (from unified pipeline) with fallback to nmax (legacy)
  max_n <- theta$total_n %||% theta$nmax
  if (is.null(max_n)) {
    stop("Design theta must have either 'total_n' or 'nmax' parameter for sample size")
  }

  base_args <- list(
    # Single-arm design
    arm_names = "Experimental",
    reference_arm_name = "Experimental",
    compare_arms_option = FALSE,

    # Timing
    interim_calendar_beat = theta$beat,
    min_follow_up_at_final = 3,
    max_follow_up_sim = 24,
    censor_max_time_sim = scenario$fu_time %||% 24,

    # Sample size
    max_total_patients_per_arm = c(Experimental = as.integer(max_n)),
    cohort_size_per_arm = c(Experimental = 5),
    overall_accrual_rate = scenario$accrual_rate,

    # Analysis criteria
    min_patients_for_analysis = 10,
    min_events_hc = as.integer(theta$ev),
    min_median_followup_hc = 2,
    # NOTE (2025-12-09): min_pt deprecated - use min_events (ev) as primary gate
    min_person_time_frac_per_arm = 0,

    # Decision thresholds
    efficacy_threshold_hc_prob = theta$eff,
    futility_threshold_hc_prob = theta$fut,
    final_success_posterior_prob_threshold = theta$eff,
    final_futility_posterior_prob_threshold = theta$fut,

    # Success/futility margins
    null_median_arms = c(Experimental = scenario$null_median),
    futility_median_arms = c(Experimental = scenario$null_median + theta$margin),
    median_pfs_success_threshold_arms = c(Experimental = scenario$null_median + theta$margin),

    # Piecewise exponential intervals
    interval_cutpoints_sim = seq(0, 24, length.out = as.integer(theta$n_intervals) + 1),

    # Prior specification
    prior_alpha_params_model = rep(theta$prior_strength, as.integer(theta$n_intervals)),
    prior_beta_params_model = rep(theta$prior_strength, as.integer(theta$n_intervals)),

    # Randomization
    randomization_probs = c(Experimental = 1.0),

    # Posterior sampling
    num_posterior_draws = 500,
    num_posterior_draws_pred = 100,

    # Stopping rules
    efficacy_stopping_rule_hc = TRUE,
    futility_stopping_rule_hc = TRUE,
    efficacy_stopping_rule_vs_ref = FALSE,
    futility_stopping_rule_vs_ref = FALSE,
    pred_success_pp_threshold_hc = 1,
    pred_futility_pp_threshold_hc = 0,

    # Parallelization
    parallel_replicates = TRUE,
    num_workers = NULL,
    cluster_type = "PSOCK",

    # Diagnostics
    diagnostics = FALSE
  )

  return(base_args)
}


#' Run high-fidelity verification with per-replicate data capture
#'
#' Runs verification simulations and attempts to extract per-replicate
#' enrollment data. Falls back to approximation if raw data not available.
#'
#' @param theta Design parameters (from BO optimal design)
#' @param scenario Scenario configuration from scenarios CSV
#' @param n_sims Number of simulations (default: 10000)
#' @param seed Random seed for reproducibility
#' @param use_approximation If TRUE, forces approximation (for testing)
#' @return List with:
#'   - metrics: Aggregate operating characteristics
#'   - enrollments_null: Vector of enrollment counts under null
#'   - enrollments_alt: Vector of enrollment counts under alternative
#'   - data_source: "real" or "approximation"
#'   - raw_null: Full raw data for null (if available)
#'   - raw_alt: Full raw data for alternative (if available)
run_verification_simulation <- function(theta,
                                       scenario,
                                       n_sims = 10000,
                                       seed = 2025,
                                       use_approximation = FALSE) {

  cat("Setting up verification simulation...\n")

  # Compute max_n with unified parameter support (total_n preferred, nmax fallback)
  max_n <- theta$total_n %||% theta$nmax
  if (is.null(max_n)) {
    stop("Design theta must have either 'total_n' or 'nmax' parameter for sample size")
  }

  # Build base arguments
  base_args <- build_base_args_from_scenario(scenario, theta)

  # Create null and alternative scenarios
  scenarios <- list(
    # Scenario 1: Null (experimental = null)
    list(
      weibull_shape_true_arms = c(Experimental = 1.0),
      weibull_median_true_arms = c(Experimental = scenario$null_median),
      null_median_arms = c(Experimental = scenario$null_median)
    ),
    # Scenario 2: Alternative (experimental = alternative)
    list(
      weibull_shape_true_arms = c(Experimental = 1.0),
      weibull_median_true_arms = c(Experimental = scenario$median_true),
      null_median_arms = c(Experimental = scenario$null_median)
    )
  )

  # Check if evolveTrial supports return_percentiles (new API as of 2025-12)
  supports_percentiles <- FALSE

  if (!use_approximation) {
    # Try to detect if return_percentiles parameter exists
    run_scenarios_args <- names(formals(evolveTrial::run_scenarios))

    if ("return_percentiles" %in% run_scenarios_args) {
      supports_percentiles <- TRUE
      cat("✓ evolveTrial supports return_percentiles parameter\n")
    } else {
      cat("Note: evolveTrial does not support return_percentiles (will use approximation)\n")
      cat("      Update evolveTrial package to enable exact percentile calculation\n")
    }
  }

  # Run simulation
  if (supports_percentiles) {
    # === PERCENTILES MODE (exact sample size distribution) ===
    cat(sprintf("Running %d simulations with percentile calculation...\n", n_sims))

    # Update base args for verification
    base_args$num_simulations <- n_sims

    result <- evolveTrial::run_scenarios(
      base_args,
      scenarios,
      parallel = FALSE,  # Parallelism handled within evolveTrial
      seed = seed,
      return_percentiles = TRUE,  # Request exact percentiles
      percentile_probs = c(0, 0.25, 0.5, 0.75, 0.9, 1.0)  # min, 25th, median, 75th, 90th, max
    )

    # Extract summary and percentiles
    metrics_data <- as.data.frame(result$summary)

    # Scenario 1 = null, Scenario 2 = alternative
    null_summary <- metrics_data[metrics_data$scenario == 1 & metrics_data$Arm_Name == "Experimental", ]
    alt_summary <- metrics_data[metrics_data$scenario == 2 & metrics_data$Arm_Name == "Experimental", ]

    # Extract percentiles per scenario (with NULL guards)
    # result$percentiles is a list with one element per scenario
    percentiles_null <- tryCatch({
      result$percentiles[[1]]$N$Experimental  # Named vector: 0%, 25%, 50%, 75%, 90%, 100%
    }, error = function(e) {
      cat("Warning: Could not extract null percentiles:", e$message, "\n")
      NULL
    })
    percentiles_alt <- tryCatch({
      result$percentiles[[2]]$N$Experimental
    }, error = function(e) {
      cat("Warning: Could not extract alt percentiles:", e$message, "\n")
      NULL
    })

    metrics <- list(
      type1 = mean(null_summary$Type_I_Error_or_Power, na.rm = TRUE),
      power = mean(alt_summary$Type_I_Error_or_Power, na.rm = TRUE),
      EN_null = mean(null_summary$Exp_N, na.rm = TRUE),
      EN_alt = mean(alt_summary$Exp_N, na.rm = TRUE),
      pr_max_n_null = mean(null_summary$Pr_Reach_Max_N, na.rm = TRUE),
      pr_max_n_alt = mean(alt_summary$Pr_Reach_Max_N, na.rm = TRUE)
    )

    cat(sprintf("✓ Computed exact percentiles from %d replicates per scenario\n", n_sims))

    return(list(
      metrics = metrics,
      percentiles_null = percentiles_null,  # Named vector with min, 25th, median, 75th, 90th, max
      percentiles_alt = percentiles_alt,
      data_source = "percentiles",
      probs = c(0, 0.25, 0.5, 0.75, 0.9, 1.0)
    ))

  } else {
    # === APPROXIMATION MODE ===
    cat(sprintf("Running %d simulations (will approximate distribution)...\n", n_sims))

    # Update base args
    base_args$num_simulations <- n_sims

    # Run without raw data
    result <- evolveTrial::run_scenarios(
      base_args,
      scenarios,
      parallel = FALSE,
      seed = seed
    )

    # Extract aggregate statistics
    metrics_data <- as.data.frame(result)

    null_summary <- metrics_data %>% filter(scenario == 1, Arm_Name == "Experimental")
    alt_summary <- metrics_data %>% filter(scenario == 2, Arm_Name == "Experimental")

    # Build statistics for approximation
    null_stats <- list(
      mean_n = mean(null_summary$Exp_N, na.rm = TRUE),
      pr_max_n = mean(null_summary$Pr_Reach_Max_N, na.rm = TRUE),
      pr_fut = mean(null_summary$Pr_Final_Futility, na.rm = TRUE),
      pr_eff = 1 - mean(null_summary$Pr_Final_Futility, na.rm = TRUE),
      max_n = max_n  # Uses precomputed total_n/nmax
    )

    alt_stats <- list(
      mean_n = mean(alt_summary$Exp_N, na.rm = TRUE),
      pr_max_n = mean(alt_summary$Pr_Reach_Max_N, na.rm = TRUE),
      pr_eff = mean(alt_summary$Type_I_Error_or_Power, na.rm = TRUE),
      pr_fut = mean(alt_summary$Pr_Final_Futility, na.rm = TRUE),
      max_n = max_n  # Uses precomputed total_n/nmax
    )

    # Approximate enrollment distributions
    set.seed(seed)
    enrollments_null <- approximate_enrollment_distribution(null_stats, n_sims, theta$ev)
    enrollments_alt <- approximate_enrollment_distribution(alt_stats, n_sims, theta$ev)

    metrics <- list(
      type1 = mean(null_summary$Type_I_Error_or_Power, na.rm = TRUE),
      power = mean(alt_summary$Type_I_Error_or_Power, na.rm = TRUE),
      EN_null = mean(enrollments_null),
      EN_alt = mean(enrollments_alt),
      pr_max_n_null = null_stats$pr_max_n,
      pr_max_n_alt = alt_stats$pr_max_n
    )

    cat(sprintf("✓ Approximated %d replicates per scenario\n", n_sims))
    cat("   Note: Distribution is approximate. For exact data, modify evolveTrial.\n")

    return(list(
      metrics = metrics,
      enrollments_null = enrollments_null,
      enrollments_alt = enrollments_alt,
      data_source = "approximation",
      raw_null = NULL,
      raw_alt = NULL
    ))
  }
}


#' Approximate enrollment distribution from aggregate statistics
#'
#' Creates approximate per-replicate enrollment data based on summary stats.
#' This is a fallback when evolveTrial doesn't return raw data.
#'
#' @param stats List with mean_n, pr_max_n, pr_eff, pr_fut, max_n
#' @param n_reps Number of replicates to generate
#' @param min_n Minimum sample size (typically minimum events)
#' @return Vector of approximate enrollment counts
approximate_enrollment_distribution <- function(stats, n_reps, min_n = 15) {

  # Three-component mixture model:
  # 1. Efficacy stops: typically later, uniform[min_n, 0.8*max_n]
  # 2. Futility stops: typically earlier, uniform[min_n, 0.6*max_n]
  # 3. Max N reached: point mass at max_n

  n_max_n <- round(stats$pr_max_n * n_reps)
  n_eff <- round(stats$pr_eff * n_reps)
  n_fut <- n_reps - n_max_n - n_eff
  n_fut <- max(0, n_fut)  # Ensure non-negative

  enrollments <- c(
    # Efficacy stops (tend to be later)
    if (n_eff > 0) round(runif(n_eff, min = min_n, max = 0.8 * stats$max_n)) else numeric(0),

    # Futility stops (tend to be earlier)
    if (n_fut > 0) round(runif(n_fut, min = min_n, max = 0.6 * stats$max_n)) else numeric(0),

    # Max N reached
    rep(stats$max_n, n_max_n)
  )

  # Adjust to match observed mean
  current_mean <- mean(enrollments)
  if (current_mean > 0) {
    scale_factor <- stats$mean_n / current_mean
    enrollments <- round(enrollments * scale_factor)
  }

  # Enforce bounds
  enrollments <- pmax(min_n, pmin(stats$max_n, enrollments))

  return(enrollments)
}


#' Check if evolveTrial supports percentile calculation
#'
#' @return Logical indicating if return_percentiles parameter is available
check_evolvetrial_percentiles_support <- function() {
  if (!requireNamespace("evolveTrial", quietly = TRUE)) {
    return(FALSE)
  }

  run_scenarios_args <- names(formals(evolveTrial::run_scenarios))
  return("return_percentiles" %in% run_scenarios_args)
}


#' Print guidance for enabling percentile calculation
print_percentiles_guidance <- function() {
  cat("\n")
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("  EXACT PERCENTILES NOT AVAILABLE\n")
  cat("═══════════════════════════════════════════════════════════════\n\n")

  cat("The current evolveTrial version does not support per-replicate\n")
  cat("data capture. Enrollment distributions will be APPROXIMATED.\n\n")

  cat("For exact percentiles (min, 25th, median, 75th, 90th, max),\n")
  cat("update evolveTrial to the latest version which includes the\n")
  cat("'return_percentiles' parameter.\n\n")

  cat("Usage:\n")
  cat("  result <- run_simulation_pure(\n")
  cat("    num_simulations = 10000,\n")
  cat("    ...,\n")
  cat("    return_percentiles = TRUE,\n")
  cat("    percentile_probs = c(0, 0.25, 0.5, 0.75, 0.9, 1.0)\n")
  cat("  )\n\n")

  cat("  # Access percentiles:\n")
  cat("  result$percentiles$N$Experimental  # Named vector\n\n")

  cat("═══════════════════════════════════════════════════════════════\n\n")
}
