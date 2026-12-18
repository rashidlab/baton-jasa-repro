#' hybrid_dual_wrappers.R
#' Simulator wrappers for Hybrid Dual SA→BA Calibration
#'
#' Creates wrapper functions that interface between BATON's BO engine
#' and the evolveTrial hybrid simulator. The wrapper translates
#' BO parameters (theta) into hybrid trial configuration and returns
#' operating characteristics.

library(tidyverse)

# Source config and evolveTrial simulator
source("R/hybrid_dual_configs.R")

# Detect workers for parallel MC
detect_num_workers_hybrid <- function(verbose = TRUE) {
  slurm_cpus <- Sys.getenv("SLURM_CPUS_PER_TASK", "")
  if (nzchar(slurm_cpus)) {
    workers <- as.integer(slurm_cpus)
    if (!is.na(workers) && workers > 0) {
      if (verbose) message(sprintf("[PARALLEL] Using SLURM_CPUS_PER_TASK = %d workers", workers))
      return(workers)
    }
  }

  mc_cores <- Sys.getenv("MC_CORES", "")
  if (nzchar(mc_cores)) {
    workers <- as.integer(mc_cores)
    if (!is.na(workers) && workers > 0) {
      if (verbose) message(sprintf("[PARALLEL] Using MC_CORES = %d workers", workers))
      return(workers)
    }
  }

  workers <- max(1L, parallel::detectCores() - 1L)
  if (verbose) message(sprintf("[PARALLEL] Using detectCores() - 1 = %d workers", workers))
  workers
}

#' Create hybrid dual wrapper from scenario specification
#'
#' @param spec Scenario specification from parse_hybrid_dual_scenario()
#' @param verbose Print progress messages?
#'
#' @return Function(theta, fidelity, seed) that returns OC results
#'
create_hybrid_dual_wrapper <- function(spec, verbose = TRUE) {

  # Extract configuration
  trial_config <- spec$trial_config
  w_null <- spec$w_null
  w_alt <- spec$w_alt
  w_EN <- spec$w_EN
  w_max_N <- spec$w_max_N
  fixed_sa_params <- spec$fixed_sa_params
  fidelity_levels <- spec$fidelity_levels

  # Cache workers
  cached_num_workers <- detect_num_workers_hybrid(verbose = verbose)

  # Build scenarios
  # Scenario 1: null_null (both arms = HC, no effect)
  # Scenario 2: alt_null (Exp superior to HC, Ref = HC)
  scenarios <- list(
    null_null = list(
      exp_median = trial_config$historical_median,  # No effect
      ref_median = trial_config$historical_median,
      historical_median = trial_config$historical_median,
      scenario_name = "null_null"
    ),
    alt_null = list(
      exp_median = trial_config$exp_median_alt,  # Superior
      ref_median = trial_config$ref_median,      # = HC (or close)
      historical_median = trial_config$historical_median,
      scenario_name = "alt_null"
    )
  )

  # Base arguments for evolveTrial (interval_cutpoints added dynamically per-call)
  base_args_template <- list(
    accrual_rate = trial_config$accrual_rate,
    fu_time = trial_config$fu_time,
    max_trial_time = trial_config$max_trial_time,
    modeling_horizon = trial_config$modeling_horizon,
    weibull_shape = trial_config$weibull_shape,
    arm_names = c("Reference", "Experimental"),
    parallel_replicates = TRUE,
    num_workers = cached_num_workers
  )

  # Wrapper function
  function(theta, fidelity = "low", seed = NULL) {

    fidelity <- match.arg(fidelity, c("low", "med", "high"))
    num_simulations <- fidelity_levels[[fidelity]]

    # Decode theta to hybrid parameters
    params <- decode_hybrid_dual_theta(theta, fixed_sa_params)

    # Build base_args with interval_cutpoints_sim based on decoded n_intervals
    n_intervals <- params$n_intervals %||% 7
    fu_time <- base_args_template$fu_time
    base_args <- c(base_args_template, list(
      interval_cutpoints_sim = seq(0, fu_time, length.out = n_intervals + 1),
      max_follow_up_sim = fu_time,
      censor_max_time_sim = fu_time
    ))

    # Build hybrid_theta for evolveTrial
    hybrid_theta <- list(
      # SA Phase
      eff_sa = params$eff_sa,
      fut_sa = params$fut_sa,
      nmax_sa = params$nmax_sa,
      ev_sa = params$ev_sa,
      prior_strength = params$prior_strength,
      n_intervals = params$n_intervals,
      hr_threshold_sa = 0.8,  # HR threshold for SA efficacy

      # BA Phase
      eff_ba = params$eff_ba,
      fut_ba = params$fut_ba,
      nmax_ba = params$nmax_ba,
      ev_ba = params$ev_ba,
      # Between-arm HR margin (delta_HR). Task 1.6: forwarded to the C++ hybrid
      # simulator. This experimental dual-SA/BA wrapper does not calibrate it,
      # so it is fixed; hr_eff_margin = 0 (efficacy comparator stays HR < 1).
      hr_margin = params$hr_margin %||% 0.05,
      hr_eff_margin = 0,

      # Structural
      ss_method = params$ss_method,
      conversion_trigger = params$conversion_trigger,
      futility_action = "drop_arm",  # What to do on futility

      # Predictive probability thresholds for SSR
      pp_go = 0.70,    # PP threshold to proceed to BA
      pp_nogo = 0.20,  # PP threshold to stop (futility)

      # SSR parameters (handle edge case where n_add_ba is small)
      n_add_candidates = if (params$n_add_ba >= 10) {
        seq(10, min(100, params$n_add_ba), by = 10)
      } else {
        params$n_add_ba  # Just use the single value if too small
      },
      max_additional_n = params$n_add_ba,
      ss_fut_threshold = 0.05,
      ss_eff_threshold = 0.95,

      # Monte Carlo parameters for predictive calcs
      n_outer = 500,
      n_inner = 100
    )

    # Build scenario_params for evolveTrial
    # compute_hybrid_oc_rcpp runs both null and alt scenarios internally
    scenario_params <- list(
      exp_median = scenarios$alt_null$exp_median,  # Under alternative
      ref_median = scenarios$alt_null$ref_median,
      historical_median = scenarios$null_null$historical_median,
      weibull_shape = base_args$weibull_shape,
      scenario_name = "hybrid_dual"
    )

    # Call compute_hybrid_oc_rcpp - it returns results for both scenarios
    result <- tryCatch({
      evolveTrial::compute_hybrid_oc_rcpp(
        hybrid_theta = hybrid_theta,
        base_args = base_args,
        scenario_params = scenario_params,
        num_simulations = num_simulations,
        seed = seed,
        parallel_replicates = base_args$parallel_replicates %||% TRUE,
        num_workers = base_args$num_workers %||% 1
      )
    }, error = function(e) {
      # Fall back to simpler call if parallel args not supported
      if (grepl("unused argument", e$message)) {
        evolveTrial::compute_hybrid_oc_rcpp(
          hybrid_theta = hybrid_theta,
          base_args = base_args,
          scenario_params = scenario_params,
          num_simulations = num_simulations,
          seed = seed
        )
      } else {
        stop(e)
      }
    })

    # Extract OCs from compute_hybrid_oc_rcpp output
    # Note: compute_hybrid_oc_rcpp returns results for both scenarios in one call
    power_global <- result$power        # Overall power (under alt)
    power_exp <- result$power_exp       # Power for experimental arm
    type1_global <- result$type1        # Type I error (under null)
    type1_exp <- result$type1_exp       # Type I for experimental arm
    type1_ref <- result$type1_ref       # Type I for reference arm

    # Conversion rates
    P_convert_null <- result$P_conversion_null
    P_convert_alt <- result$P_conversion_alt

    # Sample size metrics
    EN_null <- result$EN_null
    EN_alt <- result$EN_alt
    max_N <- 2 * params$nmax_ba  # Total capacity (2 arms)

    # Compute weighted objective
    EN_weighted <- w_null * EN_null + w_alt * EN_alt
    admissible <- w_EN * EN_weighted + w_max_N * max_N

    # Variance estimates from compute_hybrid_oc_rcpp
    var_power <- result$var_power %||% (power_global * (1 - power_global) / num_simulations)
    var_type1 <- result$var_type1 %||% (type1_global * (1 - type1_global) / num_simulations)
    var_EN <- 0  # TODO: extract from result if available

    # Return all metrics
    list(
      # Primary OCs
      power = power_global,
      type1 = type1_global,
      local_power_exp = power_exp,
      local_type1_exp = type1_exp,
      local_type1_ref = type1_ref,

      # Conversion
      P_convert_null = P_convert_null,
      P_convert_alt = P_convert_alt,

      # Sample size
      EN_null = EN_null,
      EN_alt = EN_alt,
      EN_weighted = EN_weighted,
      max_N = max_N,

      # Objective
      admissible = admissible,

      # Variance estimates
      var_power = var_power,
      var_type1 = var_type1,
      var_EN = var_EN,

      # Parameters (for logging)
      params = params
    )
  }
}

#' Run single hybrid scenario using evolveTrial Rcpp
#'
#' @param hybrid_theta Hybrid design parameters
#' @param base_args Base evolveTrial configuration
#' @param scenario Scenario parameters (medians)
#' @param num_simulations Number of MC replications
#' @param seed Random seed
#'
#' @return List with OC metrics for this scenario
#'
run_hybrid_scenario <- function(hybrid_theta, base_args, scenario,
                                 num_simulations = 1000, seed = NULL) {

  # Build scenario_params for evolveTrial
  scenario_params <- list(
    exp_median = scenario$exp_median,
    ref_median = scenario$ref_median,
    historical_median = scenario$historical_median,
    weibull_shape = base_args$weibull_shape,
    scenario_name = scenario$scenario_name
  )

  # Try to use Rcpp implementation
  if (requireNamespace("evolveTrial", quietly = TRUE)) {
    if (exists("compute_hybrid_oc_rcpp", where = asNamespace("evolveTrial"), mode = "function")) {

      result <- tryCatch({
        evolveTrial::compute_hybrid_oc_rcpp(
          hybrid_theta = hybrid_theta,
          base_args = base_args,
          scenario_params = scenario_params,
          num_simulations = num_simulations,
          seed = seed,
          parallel_replicates = base_args$parallel_replicates %||% TRUE,
          num_workers = base_args$num_workers %||% 1
        )
      }, error = function(e) {
        # Fall back to basic call without parallel args
        if (grepl("unused argument", e$message)) {
          evolveTrial::compute_hybrid_oc_rcpp(
            hybrid_theta = hybrid_theta,
            base_args = base_args,
            scenario_params = scenario_params,
            num_simulations = num_simulations,
            seed = seed
          )
        } else {
          stop(e)
        }
      })

      return(result)
    }
  }

  # Fall back to R implementation (slower)
  warning("Rcpp implementation not available, using R fallback (slower)")
  run_hybrid_scenario_r(hybrid_theta, base_args, scenario_params, num_simulations, seed)
}

#' R fallback for hybrid scenario simulation
#'
run_hybrid_scenario_r <- function(hybrid_theta, base_args, scenario_params,
                                   num_simulations = 1000, seed = NULL) {

  if (!is.null(seed)) set.seed(seed)

  # Check for evolveTrial R functions
  if (!exists("run_hybrid_trial_simulation", mode = "function")) {
    # Try to load from evolveTrial
    if (requireNamespace("evolveTrial", quietly = TRUE)) {
      # Functions should be available
    } else {
      stop("evolveTrial package required for hybrid simulation")
    }
  }

  # Parallel MC
  n_workers <- base_args$num_workers %||% 1

  if (n_workers > 1 && requireNamespace("parallel", quietly = TRUE)) {
    cl <- parallel::makeCluster(n_workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)

    # Export required objects
    parallel::clusterExport(cl, c("hybrid_theta", "base_args", "scenario_params"),
                           envir = environment())

    # Run simulations
    results <- parallel::parLapply(cl, 1:num_simulations, function(i) {
      evolveTrial::run_hybrid_trial_simulation(
        hybrid_theta = hybrid_theta,
        base_args = base_args,
        scenario_params = scenario_params,
        seed = if (!is.null(seed)) seed + i else NULL
      )
    })
  } else {
    results <- lapply(1:num_simulations, function(i) {
      evolveTrial::run_hybrid_trial_simulation(
        hybrid_theta = hybrid_theta,
        base_args = base_args,
        scenario_params = scenario_params,
        seed = if (!is.null(seed)) seed + i else NULL
      )
    })
  }

  # Aggregate results
  outcomes <- sapply(results, function(r) r$trial_outcome)
  total_N <- sapply(results, function(r) r$total_N)
  conversions <- sapply(results, function(r) r$converted %||% FALSE)

  sa_efficacy_exp <- sapply(results, function(r) r$sa_efficacy_reached[2] %||% FALSE)
  sa_efficacy_ref <- sapply(results, function(r) r$sa_efficacy_reached[1] %||% FALSE)

  # OC metrics
  list(
    efficacy_rate = mean(outcomes == "efficacy"),
    futility_rate = mean(outcomes == "futility"),
    sa_efficacy_exp = mean(sa_efficacy_exp),
    sa_efficacy_ref = mean(sa_efficacy_ref),
    conversion_rate = mean(conversions),
    mean_N = mean(total_N),
    var_N = var(total_N),
    var_efficacy = var(outcomes == "efficacy")
  )
}

#' Create wrapper for fixed SA calibration
#'
#' Convenience function for creating wrapper when SA parameters are fixed
#' from a previous single-arm optimization.
#'
#' @param fixed_sa_file Path to RDS file with single-arm optimization result
#' @param trial_config Trial configuration list
#' @param ... Additional arguments passed to create_hybrid_dual_wrapper()
#'
#' @return Wrapper function
#'
create_fixed_sa_wrapper <- function(fixed_sa_file, trial_config = NULL, ...) {

  if (!file.exists(fixed_sa_file)) {
    stop("Fixed SA file not found: ", fixed_sa_file)
  }

  # Load SA result
  sa_result <- readRDS(fixed_sa_file)

  # Extract SA parameters
  fixed_sa_params <- list(
    eff_sa = sa_result$best_params$eff %||% sa_result$best_params$eff_sa,
    fut_sa = sa_result$best_params$fut %||% sa_result$best_params$fut_sa,
    nmax_sa = sa_result$best_params$total_n %||% sa_result$best_params$nmax_sa,
    ev_sa = sa_result$best_params$ev %||% sa_result$best_params$ev_sa,
    prior_strength = sa_result$best_params$prior_strength,
    n_intervals = sa_result$best_params$n_intervals %||% 7
  )

  # Default trial config if not provided
  if (is.null(trial_config)) {
    trial_config <- list(
      historical_median = 6,
      exp_median_alt = 9,
      ref_median = 6,
      weibull_shape = 1.0,
      accrual_rate = 2.0,
      fu_time = 120,
      max_trial_time = 72,
      modeling_horizon = 24
    )
  }

  # Build spec
  spec <- list(
    trial_config = trial_config,
    w_null = 0.5,
    w_alt = 0.5,
    w_EN = 0.5,
    w_max_N = 0.5,
    fixed_sa_params = fixed_sa_params,
    fidelity_levels = c(low = 1000, med = 2000, high = 5000)
  )

  create_hybrid_dual_wrapper(spec, ...)
}

#' Extract feasible designs from BO history
#'
#' @param history Data frame with BO evaluation history
#' @param constraints Constraint specification
#'
#' @return Data frame with feasible designs only
#'
extract_feasible_hybrid_designs <- function(history, constraints) {

  if (is.null(history) || nrow(history) == 0) {
    return(data.frame())
  }

  feasible <- history

  for (constraint_name in names(constraints)) {
    constraint <- constraints[[constraint_name]]
    direction <- constraint[1]
    threshold <- as.numeric(constraint[2])

    if (constraint_name %in% names(feasible)) {
      if (direction == "ge") {
        feasible <- feasible[feasible[[constraint_name]] >= threshold, , drop = FALSE]
      } else if (direction == "le") {
        feasible <- feasible[feasible[[constraint_name]] <= threshold, , drop = FALSE]
      }
    }
  }

  # Remove list columns (theta, unit_x, metrics, variance) for CSV compatibility
  list_cols <- sapply(feasible, is.list)
  if (any(list_cols)) {
    feasible <- feasible[, !list_cols, drop = FALSE]
  }

  feasible
}
