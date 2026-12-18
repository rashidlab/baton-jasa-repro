# wrapper_factory.R
# Factory functions to create sim_fun wrappers for scenarios

library(tidyverse)

# Source simulator functions
source("scripts/sim_fun_evolveTrial_unified.R")
source("R/aggregation.R")

#' Detect number of workers for parallel processing (SLURM-aware)
#'
#' @return Integer number of workers to use
detect_num_workers <- function() {
  # Priority 1: SLURM_CPUS_PER_TASK
  slurm_cpus <- Sys.getenv("SLURM_CPUS_PER_TASK", "")
  if (nzchar(slurm_cpus)) {
    workers <- as.integer(slurm_cpus)
    if (!is.na(workers) && workers > 0) return(workers)
  }
  # Priority 2: MC_CORES
  mc_cores <- Sys.getenv("MC_CORES", "")
  if (nzchar(mc_cores)) {
    workers <- as.integer(mc_cores)
    if (!is.na(workers) && workers > 0) return(workers)
  }
  # Fallback: detectCores() - 1
  max(1L, parallel::detectCores() - 1L)
}

#' Create single-arm simulator wrapper for a scenario
#'
#' @param scenario_row Single row from load_scenarios_singlearm() output
#' @param config Run configuration from load_run_config()
#' @param base_args_template Base arguments for evolveTrial (will be customized per compare_id)
#' @return Function with signature: function(theta, fidelity, seed, ...)
create_singlearm_wrapper <- function(scenario_row, config, base_args_template) {
  scenario_data <- scenario_row$data[[1]]
  objective_type <- scenario_row$objective_type
  compare_ids <- unique(scenario_data$compare_id)

  # Retrieve scenario-specific PET constraints, defaulting to 0 if not present
  pet_fut_null_min_scenario <- scenario_row$pet_fut_null_min_scenario %||% 0
  pet_eff_alt_min_scenario  <- scenario_row$pet_eff_alt_min_scenario %||% 0

  # Dynamically set success/futility thresholds to the scenario's historical median.
  historical_median_val <- scenario_data$median_control[1]
  base_args_template$median_pfs_success_threshold_arms <- c(Experimental = historical_median_val)
  base_args_template$median_pfs_futility_threshold_arms <- c(Experimental = historical_median_val)

  # Determine objective to be passed to bo_calibrate and constraints
  objective_for_bo <- "EN" # Default to minimizing EN

  # Initialize constraints list. Power and Type I are always included.
  # Other constraints are added based on objective_type
  constraints_for_bo <- list(
    power = c("ge", config$power_min),
    type1 = c("le", config$type1_max)
  )

  if (tolower(objective_type) == "minimax") {
    # Minimax objective: minimize total N, subject to power/type1
    objective_for_bo <- "EN" # bo_calibrate will use "EN" (total N)
    # No additional PET constraints from scenario for minimax by default
  } else if (tolower(objective_type) %in% c("admissible", "hybrid")) {
    # Admissible objective: minimize total N, subject to power/type1 and optional PETs
    # Note: "hybrid" is a legacy alias for "admissible"
    objective_for_bo <- "EN"
    if (pet_fut_null_min_scenario > 0) {
      constraints_for_bo$PET_fut_null <- c("ge", pet_fut_null_min_scenario)
    }
    if (pet_eff_alt_min_scenario > 0) {
      constraints_for_bo$PET_eff_alt <- c("ge", pet_eff_alt_min_scenario)
    }
  } else if (tolower(objective_type) == "optimal") {
    # Optimal objective: minimize expected N per arm (usually EN)
    objective_for_bo <- "EN"
    # No additional PET constraints from scenario for optimal by default
  } else {
    stop(sprintf("Unknown objective_type '%s' for scenario '%s'", objective_type, scenario_row$scenario_id))
  }

  # Set objective in base_args from scenario for internal use (e.g., sample size allocation)
  base_args_template$objective <- toupper(objective_type) # Store original objective_type


  # Create fidelity map from config (captured in closure)
  fidelity_map <- c(
    low = config$fid_low_singlearm,
    med = config$fid_med_singlearm,
    high = config$fid_high_singlearm
  )

  # Build wrapper function
  wrapper <- function(theta, fidelity = c("low", "med", "high"), seed = 2025, ...) {
    fidelity <- match.arg(fidelity)

    # Look up actual number of simulations from config
    num_simulations <- fidelity_map[[fidelity]]

    results_list <- list()

    # Evaluate each compare_id
    for (i in seq_along(compare_ids)) {
      cid <- compare_ids[i]
      cid_data <- filter(scenario_data, compare_id == cid)

      # Extract null and alt parameters
      null_row <- filter(cid_data, hypothesis == "null")
      alt_row <- filter(cid_data, hypothesis == "alt")

      # Build scenario_params for sim_fun_evolveTrial_real_dual
      # PRIMARY METHOD: Direct median specification
      scenario_params <- list(
        null_median = null_row$median_experimental[1],
        alt_median = alt_row$median_experimental[1],
        historical_median = null_row$median_control[1],  # Explicitly set (usually = null_median)
        weibull_shape = null_row$weibull_shape[1]        # Assume same shape for null and alt
      )

      # Call unified wrapper for single-arm mode
      # Uses scenario_params for historical control comparison
      result_raw <- sim_fun_evolveTrial_unified(
        theta = theta,
        base_args = base_args_template,  # Pass base_args with objective set from scenario
        scenarios = NULL,  # Single-arm uses scenario_params instead
        fidelity = fidelity,
        seed = seed,
        target_arm = base_args_template$arm_names[1],  # "Experimental"
        scenario_params = scenario_params,
        parallel = TRUE,  # Enable parallel processing
        n_cores = NULL,   # Use all available cores - 1
        num_simulations = num_simulations  # Pass actual number from config
      )

      # Build result list with compare_id and weight
      result_combined <- list(
        power = unname(result_raw["power"]),
        type1 = unname(result_raw["type1"]),
        EN = unname(result_raw["EN"]),
        ET = unname(result_raw["ET"]),
        EE_null = unname(result_raw["EE_null"]),
        EE_alt = unname(result_raw["EE_alt"]),
        EE = unname(result_raw["EE"]),
        PET_eff_null = unname(result_raw["PET_eff_null"]),
        PET_eff_alt = unname(result_raw["PET_eff_alt"]),
        PET_fut_null = unname(result_raw["PET_fut_null"]),
        PET_fut_alt = unname(result_raw["PET_fut_alt"]),
        compare_id = cid,
        weight = as.numeric(unique(cid_data$weight)[1])  # Ensure scalar numeric
      )

      results_list[[i]] <- result_combined
    }

    # Aggregate results with strict constraints
    # (The aggregation functions don't care about objective_type, only the final metrics)
    if (tolower(objective_type) %in% c("minimax", "admissible")) {
      aggregated <- aggregate_results_minimax(results_list, theta)
    } else { # optimal
      aggregated <- aggregate_results_strict_constraints(results_list)
    }

    return(aggregated)
  }

  # Attach objective_for_bo and constraints_for_bo to the wrapper function as attributes
  # These will be read by bo_calibrate
  attr(wrapper, "objective_for_bo") <- objective_for_bo
  attr(wrapper, "constraints_for_bo") <- constraints_for_bo

  return(wrapper)
}

#' Load base_args from CSV file and apply overrides
#'
#' Reads a CSV file with base_args parameter overrides and applies them to
#' an existing base_args template. This allows scenario-specific customization
#' of evolveTrial configuration without modifying R code.
#'
#' CSV format:
#'   parameter,value,type,description
#'   num_posterior_draws,5000,integer,Number of posterior draws
#'   interval_cutpoints_sim,"0,3,6,9,12",vector,Interval cutpoints
#'
#' Supported types:
#'   - integer: converted to integer
#'   - numeric: converted to numeric
#'   - logical: converted to TRUE/FALSE
#'   - vector: comma-separated values parsed to numeric vector
#'   - character: kept as string
#'
#' @param base_args_template Base template from get_default_base_args_*()
#' @param csv_path Path to CSV file with overrides (optional)
#' @return base_args with CSV overrides applied
#' @examples
#' \dontrun{
#' base_args <- get_default_base_args_singlearm()
#' base_args <- load_base_args_overrides(base_args, "config/base_args_singlearm.csv")
#' }
load_base_args_overrides <- function(base_args_template, csv_path = NULL) {
  # If no CSV path provided, return template as-is
  if (is.null(csv_path) || !file.exists(csv_path)) {
    return(base_args_template)
  }

  # Read CSV
  overrides <- read.csv(csv_path, stringsAsFactors = FALSE, sep = ",")

  # Clone template to avoid modifying original
  base_args <- base_args_template

  # Apply each override
  for (i in seq_len(nrow(overrides))) {
    param <- overrides$parameter[i]
    value_str <- overrides$value[i]
    type <- overrides$type[i]

    # Parse value based on type
    value_parsed <- switch(type,
      integer = as.integer(value_str),
      numeric = as.numeric(value_str),
      logical = as.logical(value_str),
      vector = {
        # Parse comma-separated vector
        as.numeric(strsplit(value_str, ",")[[1]])
      },
      character = value_str,
      # Default: keep as string
      value_str
    )

    # Apply override
    base_args[[param]] <- value_parsed
  }

  return(base_args)
}

#' Create multi-arm simulator wrapper for a scenario
#'
#' @param scenario_row Single row from load_scenarios_multiarm() output
#' @param config Run configuration from load_run_config()
#' @param base_args_template Base arguments for evolveTrial (will be customized per compare_id)
#' @return Function with signature: function(theta, fidelity, seed, ...)
create_multiarm_wrapper <- function(scenario_row, config, base_args_template) {
  scenario_data <- scenario_row$data[[1]]
  objective_type <- scenario_row$objective_type
  compare_ids <- unique(scenario_data$compare_id)

  # Retrieve scenario-specific PET constraints, defaulting to 0 if not present
  pet_fut_null_min_scenario <- scenario_row$pet_fut_null_min_scenario %||% 0
  pet_eff_alt_min_scenario  <- scenario_row$pet_eff_alt_min_scenario %||% 0

  # Determine objective to be passed to bo_calibrate and constraints
  objective_for_bo <- "EN" # Default to minimizing EN

  # Initialize constraints list. Power and Type I are always included.
  # Other constraints are added based on objective_type
  constraints_for_bo <- list(
    power = c("ge", config$power_min),
    type1 = c("le", config$type1_max)
  )

  if (tolower(objective_type) == "minimax") {
    # Minimax objective: minimize total N, subject to power/type1
    objective_for_bo <- "EN" # bo_calibrate will use "EN" (total N)
    # No additional PET constraints from scenario for minimax by default
  } else if (tolower(objective_type) %in% c("admissible", "hybrid")) {
    # Admissible objective: minimize total N, subject to power/type1 and optional PETs
    # Note: "hybrid" is a legacy alias for "admissible"
    objective_for_bo <- "EN"
    if (pet_fut_null_min_scenario > 0) {
      constraints_for_bo$PET_fut_null <- c("ge", pet_fut_null_min_scenario)
    }
    if (pet_eff_alt_min_scenario > 0) {
      constraints_for_bo$PET_eff_alt <- c("ge", pet_eff_alt_min_scenario)
    }
  } else if (tolower(objective_type) == "optimal") {
    # Optimal objective: minimize expected N per arm (usually EN)
    objective_for_bo <- "EN"
    # No additional PET constraints from scenario for optimal by default
  } else {
    stop(sprintf("Unknown objective_type '%s' for scenario '%s'", objective_type, scenario_row$scenario_id))
  }

  # Set objective in base_args from scenario for internal use (e.g., sample size allocation)
  base_args_template$objective <- toupper(objective_type) # Store original objective_type


  # Create fidelity map from config (captured in closure)
  fidelity_map <- c(
    low = config$fid_low_multiarm,
    med = config$fid_med_multiarm,
    high = config$fid_high_multiarm
  )

  # Build wrapper function
  wrapper <- function(theta, fidelity = c("low", "med", "high"), seed = 2025, ...) {
    fidelity <- match.arg(fidelity)

    # Look up actual number of simulations from config
    num_simulations <- fidelity_map[[fidelity]]

    results_list <- list()

    # Evaluate each compare_id
    for (i in seq_along(compare_ids)) {
      cid <- compare_ids[i]
      cid_data <- filter(scenario_data, compare_id == cid)

      # Extract null and alt arm specifications
      null_arms <- filter(cid_data, hypothesis == "null")
      alt_arms <- filter(cid_data, hypothesis == "alt")

      # Identify control and experimental arms
      control_arm <- null_arms$arm_name[null_arms$is_control][1]
      experimental_arm <- null_arms$arm_name[!null_arms$is_control][1]

      # Build evolveTrial scenarios
      scenarios <- build_evolveTrial_scenarios_multiarm(
        null_arms, alt_arms, control_arm, experimental_arm
      )

      # Update base_args with scenario-specific parameters from CSV
      base_args <- base_args_template
      arm_names <- c(control_arm, experimental_arm)
      base_args$arm_names <- arm_names
      base_args$reference_arm_name <- control_arm

      # Extract medians and Weibull shapes from CSV
      null_control_median <- null_arms$median_mos[null_arms$arm_name == control_arm][1]
      exp_median_null <- null_arms$median_mos[null_arms$arm_name == experimental_arm][1]

      # Weibull shape (assume consistent across arms and scenarios)
      weibull_shape <- null_arms$weibull_shape[1]

      # Build named vectors for scenario-specific parameters
      null_medians <- setNames(c(null_control_median, exp_median_null), arm_names)
      weibull_shapes <- setNames(rep(weibull_shape, 2), arm_names)

      # Populate all scenario-specific base_args parameters
      base_args$weibull_shape_true_arms <- weibull_shapes
      base_args$weibull_median_true_arms <- null_medians  # Default to null (scenarios override)
      base_args$null_median_arms <- null_medians
      base_args$futility_median_arms <- null_medians
      base_args$median_pfs_success_threshold_arms <- null_medians
      base_args$median_pfs_futility_threshold_arms <- null_medians

      # Sample size and randomization (default: 65 per arm, equal allocation)
      base_args$max_total_patients_per_arm <- setNames(c(65, 65), arm_names)
      base_args$randomization_probs <- setNames(c(1/2, 1/2), arm_names)

      # Call unified wrapper for multi-arm mode
      result <- sim_fun_evolveTrial_unified(
        theta = theta,
        base_args = base_args,
        scenarios = scenarios,
        fidelity = fidelity,
        seed = seed,
        target_arm = experimental_arm,
        parallel = TRUE,
        n_cores = NULL,           # Use all available cores - 1
        num_simulations = num_simulations  # Pass actual number from config
      )

      # Convert vector to list to avoid "Coercing LHS to list" warning
      result_list <- as.list(result)
      result_list$compare_id <- cid
      result_list$weight <- as.numeric(unique(cid_data$weight)[1])  # Ensure scalar numeric

      results_list[[i]] <- result_list
    }

    # Aggregate results with strict constraints
    if (tolower(objective_type) %in% c("minimax", "admissible")) {
      aggregated <- aggregate_results_minimax(results_list, theta)
    } else {
      aggregated <- aggregate_results_strict_constraints(results_list)
    }

    return(aggregated)
  }

  # Attach objective_for_bo and constraints_for_bo to the wrapper function as attributes
  # These will be read by bo_calibrate
  attr(wrapper, "objective_for_bo") <- objective_for_bo
  attr(wrapper, "constraints_for_bo") <- constraints_for_bo

  return(wrapper)
}

#' Build evolveTrial scenarios from multi-arm CSV data
#'
#' Uses evolveTrial::scenarios_from_grid() to create proper scenario objects.
#' Based on run_case_study_multiarm.R implementation (lines 37-42).
#'
#' @param null_arms Data frame with null hypothesis arm specifications
#' @param alt_arms Data frame with alt hypothesis arm specifications
#' @param control_arm Name of control arm
#' @param experimental_arm Name of experimental arm
#' @return evolveTrial scenarios object from scenarios_from_grid()
build_evolveTrial_scenarios_multiarm <- function(null_arms, alt_arms, control_arm, experimental_arm) {
  # Extract medians for each arm under null hypothesis
  control_median_null <- null_arms$median_mos[null_arms$arm_name == control_arm][1]
  exp_median_null <- null_arms$median_mos[null_arms$arm_name == experimental_arm][1]

  # Extract medians for each arm under alternative hypothesis
  control_median_alt <- alt_arms$median_mos[alt_arms$arm_name == control_arm][1]
  exp_median_alt <- alt_arms$median_mos[alt_arms$arm_name == experimental_arm][1]

  # Build named vectors for scenario medians
  # Order: c(control, experimental) to match arm_names order
  arm_names <- c(control_arm, experimental_arm)

  null_medians <- setNames(
    c(control_median_null, exp_median_null),
    arm_names
  )

  alt_medians <- setNames(
    c(control_median_alt, exp_median_alt),
    arm_names
  )

  # Call evolveTrial::scenarios_from_grid with proper structure
  # This matches the format used in run_case_study_multiarm.R
  scenarios <- evolveTrial::scenarios_from_grid(list(
    weibull_median_true_arms = list(null_medians, alt_medians)
  ))

  return(scenarios)
}

#' Get default base_args template for multi-arm simulations
#'
#' Returns complete evolveTrial configuration template with all 55 required parameters.
#' Scenario-specific parameters (arm names, medians, shapes) are set to NULL and
#' must be filled by create_multiarm_wrapper() from CSV data.
#'
#' @param csv_path Optional path to CSV file with parameter overrides (default: "config/base_args_multiarm.csv")
#' @return List of default base_args for evolveTrial
get_default_base_args_multiarm <- function(csv_path = "config/base_args_multiarm.csv") {
  # Complete evolveTrial base_args matching run_case_study_multiarm.R structure
  # Based on vs-reference design with PH model (lines 45-113)

  base_args <- list(
    # A. Simulation Control
    num_simulations                   = 500,  # Placeholder, overridden by fidelity
    diagnostics                       = FALSE,
    parallel_replicates               = TRUE,  # Enable parallel MC reps
    num_workers                       = detect_num_workers(),  # SLURM-aware worker detection
    cluster_type                      = "PSOCK",  # Parallel backend type
    rebalance_after_events            = 50,
    objective                         = "EN",  # Objective type: "EN", "MINIMAX", "CAPACITY", "MAX_N"

    # B. Arm Configuration - SCENARIO-SPECIFIC (filled by wrapper from CSV)
    arm_names                         = NULL,  # Extracted from CSV arm_name
    reference_arm_name                = NULL,  # Extracted from CSV is_control=TRUE
    compare_arms_option               = TRUE,  # Fixed for vs-reference design
    weibull_shape_true_arms           = NULL,  # Extracted from CSV weibull_shape
    weibull_median_true_arms          = NULL,  # Extracted from CSV median_mos
    null_median_arms                  = NULL,  # Extracted from CSV hypothesis="null"
    futility_median_arms              = NULL,  # Extracted from CSV hypothesis="null"

    # C. Time Intervals & Follow-up
    interval_cutpoints_sim            = seq(0, 24, by = 3),  # 8 intervals
    max_follow_up_sim                 = 24,
    censor_max_time_sim               = 24,

    # D. Bayesian Model Priors
    prior_alpha_params_model          = rep(0.5, 8),  # Length matches num intervals
    prior_beta_params_model           = rep(0.5, 8),
    num_posterior_draws               = 800,

    # E. Sample Size & Accrual
    cohort_size_per_arm               = 1L,
    max_total_patients_per_arm        = NULL,  # Filled by wrapper (default 65 per arm)
    min_patients_per_arm              = 10,
    min_patients_for_analysis         = 10,    # DEPRECATED but still required by evolveTrial internally
    overall_accrual_rate              = 2.0,
    randomization_probs               = NULL,  # Filled by wrapper (default equal allocation)

    # F. Historical Control Stopping Rules (not used for vs-reference, but required)
    efficacy_stopping_rule_hc         = TRUE,
    efficacy_threshold_hc_prob        = 0.95,
    futility_threshold_hc_prob        = 0.80,
    futility_stopping_rule_hc         = TRUE,

    # G. Vs-Reference Stopping Rules (calibrated via theta)
    enable_efficacy_stopping          = TRUE,
    enable_futility_stopping          = TRUE,
    efficacy_stopping_rule_vs_ref     = TRUE,     # DEPRECATED but required
    futility_stopping_rule_vs_ref     = TRUE,     # DEPRECATED but required
    efficacy_threshold                = 0.98,     # Default (calibrated via theta$eff)
    futility_threshold                = 0.60,     # Default (calibrated via theta$fut)
    efficacy_threshold_vs_ref_prob    = 0.98,     # DEPRECATED but required
    futility_threshold_vs_ref_prob    = 0.60,     # DEPRECATED but required
    # NOTE: efficacy_margin_median is NOT a formal param of run_simulation_pure()
    # and gets filtered out. MA margin now uses compare_arms_hr_margin only.
    efficacy_margin_median            = 0.35,     # DEAD CODE — kept for template completeness
    compare_arms_futility_margin      = 0.35,     # DEAD CODE — PH branch fires first
    compare_arms_hr_margin            = 0.12,     # Default (calibrated via theta$hr_margin)

    # H. PH Model Settings
    use_ph_model_vs_ref               = TRUE,
    ph_loghr_prior_mean               = 0,
    ph_loghr_prior_sd                 = 1,

    min_events_hc                     = 0,
    min_median_followup_hc            = 0,
    interim_calendar_beat             = 3.0,
    min_events_per_arm                = 10,       # Default (calibrated via theta$min_ev)
    min_median_followup_per_arm       = 3,
    min_person_time_frac_per_arm      = 0.1,      # Default (calibrated via theta$min_pt)
    min_follow_up_at_final            = 0,

    # J. Predictive Probabilities & Final Analysis
    pred_success_pp_threshold_hc      = 0.90,
    pred_futility_pp_threshold_hc     = 0.20,
    num_posterior_draws_pred          = 400,
    predictive_fast                   = FALSE,
    median_pfs_success_threshold_arms = NULL,  # Filled by wrapper (null medians)
    median_pfs_futility_threshold_arms = NULL,
    # CRITICAL: Use correct parameter names for final analysis thresholds
    final_success_posterior_prob_threshold = 0.95,
    final_futility_posterior_prob_threshold = 0.90
  )

  # Apply CSV overrides if file exists
  base_args <- load_base_args_overrides(base_args, csv_path)

  return(base_args)
}

#' Get default base_args template for single-arm simulations
#'
#' Returns complete evolveTrial configuration template for single-arm vs historical control.
#' Now supports PWE models with tunable intervals, priors, and interim frequency.
#' Single-arm is a proper subset of multi-arm with compare_arms_option=FALSE.
#'
#' Tunable parameters (controlled via theta):
#' - n_intervals: Number of PWE intervals (e.g., 1, 4, 8)
#' - prior_strength: Prior weight (alpha, beta parameters)
#' - beat: Interim analysis frequency in months
#' - eff: Efficacy threshold probability
#' - fut: Futility threshold probability
#' - ev: Minimum events for analysis
#' - nmax: Maximum sample size
#'
#' @param csv_path Optional path to CSV file with parameter overrides (default: "config/base_args_singlearm.csv")
#' @return List of default base_args for evolveTrial single-arm design
get_default_base_args_singlearm <- function(csv_path = "config/base_args_singlearm.csv") {
  # Complete evolveTrial base_args for single-arm vs historical control
  # Structure matches multiarm but with compare_arms_option=FALSE

  base_args <- list(
    # A. Simulation Control
    num_simulations                   = 500,  # Placeholder, overridden by fidelity
    diagnostics                       = FALSE,
    parallel_replicates               = TRUE,  # Enable parallel MC reps
    num_workers                       = detect_num_workers(),  # SLURM-aware worker detection
    cluster_type                      = "PSOCK",  # Parallel backend type
    rebalance_after_events            = 50,
    objective                         = "EN",  # Objective type: "EN", "MINIMAX", "CAPACITY", "MAX_N"

    # B. Arm Configuration - Single arm only
    arm_names                         = "Experimental",  # Single arm
    reference_arm_name                = NULL,  # Not used for single-arm
    compare_arms_option               = FALSE,  # Single-arm vs historical control
    weibull_shape_true_arms           = c(Experimental = 1.0),  # Default (scenarios override)
    weibull_median_true_arms          = c(Experimental = 10.0),  # Default (scenarios override)
    null_median_arms                  = c(Experimental = 10.0),  # Default historical control median
    futility_median_arms              = c(Experimental = 10.0),  # Default futility threshold median

    # C. Time Intervals & Follow-up (tunable via theta$n_intervals)
    interval_cutpoints_sim            = seq(0, 24, by = 3),  # 8 intervals default (tunable)
    max_follow_up_sim                 = 24,
    censor_max_time_sim               = 24,

    # D. Bayesian Model Priors (tunable via theta$prior_strength)
    prior_alpha_params_model          = rep(0.5, 8),  # Length matches num intervals (tunable)
    prior_beta_params_model           = rep(0.5, 8),  # Length matches num intervals (tunable)
    num_posterior_draws               = 5000,  # Higher draws for single-arm precision

    # E. Sample Size & Accrual
    cohort_size_per_arm               = 1L,
    max_total_patients_per_arm        = c(Experimental = 60),  # Default sample size
    min_patients_per_arm              = 10,
    min_patients_for_analysis         = 0,    # DEPRECATED but still required by evolveTrial internally
    overall_accrual_rate              = 2.0,
    randomization_probs               = c(Experimental = 1.0),  # All patients to experimental arm

    # F. Historical Control Stopping Rules (PRIMARY for single-arm)
    # Corrected parameter names to align with modern evolveTrial versions.
    efficacy_stopping_rule_hc         = TRUE,  # Enable HC stopping rules
    efficacy_threshold_hc_prob        = c(Experimental = 0.95),
    futility_threshold_hc_prob        = c(Experimental = 0.80),
    futility_stopping_rule_hc         = TRUE,  # Enable HC stopping rules

    # G. Vs-Reference Stopping Rules (not used for single-arm, but required)
    enable_efficacy_stopping          = TRUE,  # Global flag for all efficacy stopping
    enable_futility_stopping          = TRUE,  # Global flag for all futility stopping
    efficacy_stopping_rule_vs_ref     = FALSE,  # DEPRECATED but required
    futility_stopping_rule_vs_ref     = FALSE,  # DEPRECATED but required
    efficacy_threshold                = 0.98,
    futility_threshold                = 0.60,
    efficacy_threshold_vs_ref_prob    = 0.98,   # DEPRECATED but required
    futility_threshold_vs_ref_prob    = 0.60,   # DEPRECATED but required
    # NOTE: SA margin routed through futility_median_arms (= null_median + margin)
    efficacy_margin_median            = 0.35,   # DEAD CODE — kept for template completeness
    compare_arms_futility_margin      = 0.35,   # DEAD CODE — not used for single-arm
    compare_arms_hr_margin            = 0.12,   # Not used for single-arm (vs-ref FALSE)

    # H. PH Model Settings (not used for single-arm)
    use_ph_model_vs_ref               = FALSE,  # Not used
    ph_loghr_prior_mean               = 0,
    ph_loghr_prior_sd                 = 1,

    # I. Information Gates (tunable via theta$beat, theta$ev)
    min_events_hc              = 0,
    min_median_followup_hc     = 0,
    interim_calendar_beat             = 3.0,    # Default (calibrated via theta$beat)
    min_events_per_arm                = 10,     # Default (calibrated via theta$ev)
    min_median_followup_per_arm       = 3,
    min_person_time_frac_per_arm      = 0.1,
    min_follow_up_at_final            = 0,

    # J. Predictive Probabilities & Final Analysis
    pred_success_pp_threshold_hc      = 0.90,
    pred_futility_pp_threshold_hc     = 0.20,
    num_posterior_draws_pred          = 1000,   # Higher draws for single-arm precision
    predictive_fast                   = FALSE,
    median_pfs_success_threshold_arms = c(Experimental = 10.0),  # Default null median
    median_pfs_futility_threshold_arms = c(Experimental = 10.0),
    # CRITICAL: Use correct parameter names for final analysis thresholds
    final_success_posterior_prob_threshold = 0.95,
    final_futility_posterior_prob_threshold = 0.90
  )

  # Apply CSV overrides if file exists
  base_args <- load_base_args_overrides(base_args, csv_path)

  return(base_args)
}
