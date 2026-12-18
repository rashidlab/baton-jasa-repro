#' hybrid_calibration_scenarios.R
#' Calibration scenarios for hybrid single-arm to between-arm trials
#'
#' Defines the scenarios used for calibrating hybrid trial designs:
#' - null_global: Both arms equal to historical (Type I error control)
#' - null_between: Both beat historical, no between-arm difference
#' - alt_both_different: A better than B, both beat historical
#' - alt_strong_difference: Strong between-arm difference
#' - one_arm_futile: One arm futile (edge case)

# ==============================================================================
# CALIBRATION SCENARIOS
# ==============================================================================

#' Get hybrid calibration scenarios
#'
#' Returns a list of scenarios for calibrating hybrid trial designs.
#' Each scenario specifies true hazard ratios for computing operating characteristics.
#'
#' @param historical_median Median survival for historical control (months)
#' @param ref_median Reference arm median (for alternative scenarios)
#' @param exp_median Experimental arm median (for alternative scenarios)
#'
#' @return Named list of scenarios, each with:
#'   - name: Human-readable description
#'   - true_hr_vs_hist: Named vector of HRs vs historical for each arm
#'   - true_hr_between: HR for experimental vs reference
#'   - weight: Weight for objective computation
#'   - constraint_type: "null" or "alternative"
#'
#' @export
get_hybrid_calibration_scenarios <- function(historical_median = 6,
                                              ref_median = 7.5,
                                              exp_median = 9) {

  # Compute hazard ratios
  # HR = hazard_arm / hazard_hist = median_hist / median_arm
  # Lower HR = better (lower hazard, longer survival)

  hr_ref <- historical_median / ref_median
  hr_exp <- historical_median / exp_median
  hr_between <- ref_median / exp_median  # HR for exp vs ref

  list(
    # =========================================================================
    # NULL SCENARIOS (for Type I error control)
    # =========================================================================

    null_global = list(
      name = "Global null: both arms equal to historical",
      description = "Neither arm beats historical control. Used for overall Type I error.",
      true_hr_vs_hist = c(
        Experimental = 1.0,
        Reference = 1.0
      ),
      true_hr_between = 1.0,
      weight = 0.5,
      constraint_type = "null",
      metrics = c("type1", "P_fut_sa_null", "EN_null")
    ),

    null_between = list(
      name = "Both beat historical, no between-arm difference",
      description = "Both arms improve over historical, but equal to each other. Used for BA-specific Type I error.",
      true_hr_vs_hist = c(
        Experimental = 0.80,  # 20% improvement vs historical
        Reference = 0.80
      ),
      true_hr_between = 1.0,  # No difference between arms
      weight = 0.0,  # Not used in objective, only constraint
      constraint_type = "null_between",
      metrics = c("type1_between", "P_conversion_null_between")
    ),

    # =========================================================================
    # ALTERNATIVE SCENARIOS (for power)
    # =========================================================================

    alt_both_different = list(
      name = "A better than B, both beat historical",
      description = "Both arms beat historical, experimental better than reference. Main power scenario.",
      true_hr_vs_hist = c(
        Experimental = hr_exp,
        Reference = hr_ref
      ),
      true_hr_between = hr_between,
      weight = 0.5,
      constraint_type = "alternative",
      metrics = c("power", "P_eff_sa", "P_eff_ba", "P_conversion", "EN_alt")
    ),

    alt_strong_difference = list(
      name = "Strong between-arm difference",
      description = "Experimental much better than reference. Tests BA detection power.",
      true_hr_vs_hist = c(
        Experimental = 0.60,  # Strong improvement
        Reference = 1.0       # Equal to historical
      ),
      true_hr_between = 0.60,  # Strong BA effect
      weight = 0.0,  # Not in main objective, for sensitivity
      constraint_type = "alternative_strong",
      metrics = c("power_strong", "P_eff_ba_strong")
    ),

    # =========================================================================
    # EDGE CASES
    # =========================================================================

    one_arm_futile = list(
      name = "One arm futile",
      description = "Experimental beats historical, reference is futile. Tests SA futility handling.",
      true_hr_vs_hist = c(
        Experimental = 0.67,  # Beats historical
        Reference = 1.20      # Worse than historical
      ),
      true_hr_between = 0.55,  # Strong BA effect if both proceed
      weight = 0.0,  # Edge case, not in objective
      constraint_type = "edge_case",
      metrics = c("P_fut_sa_ref", "P_conversion_edge")
    )
  )
}

#' Get default scenario weights for BATON calibration
#'
#' Returns weights for combining scenario results into a single objective.
#' Default: 50/50 weighting of null_global and alt_both_different.
#'
#' @param scenario_type Optimization type: "optimal", "minimax", "admissible"
#' @return Named vector of weights
#'
#' @export
get_hybrid_scenario_weights <- function(scenario_type = "optimal") {

  scenario_type <- match.arg(scenario_type,
                              c("optimal", "minimax", "admissible", "fleming"))

  if (scenario_type == "optimal") {
    # Focus on minimizing EN under alternative, with constraint on null
    c(
      null_global = 0.3,
      null_between = 0.0,  # Constraint only
      alt_both_different = 0.7,
      alt_strong_difference = 0.0,
      one_arm_futile = 0.0
    )

  } else if (scenario_type == "minimax") {
    # Balance across scenarios
    c(
      null_global = 0.5,
      null_between = 0.0,
      alt_both_different = 0.5,
      alt_strong_difference = 0.0,
      one_arm_futile = 0.0
    )

  } else {
    # Fleming / Admissible: balanced EN
    c(
      null_global = 0.5,
      null_between = 0.0,
      alt_both_different = 0.5,
      alt_strong_difference = 0.0,
      one_arm_futile = 0.0
    )
  }
}

#' Create CSV row for hybrid scenario
#'
#' Creates a row suitable for the warmstart CSV format.
#'
#' @param scenario_id Unique scenario identifier
#' @param scenario_type Optimization type
#' @param ref_arm_name Reference arm name
#' @param exp_arm_name Experimental arm name
#' @param historical_median Historical control median
#' @param ref_median Reference arm true median
#' @param exp_median Experimental arm true median
#' @param weibull_shape Weibull shape parameter
#' @param ... Additional columns
#'
#' @return Data frame row
#'
#' @export
create_hybrid_csv_row <- function(scenario_id,
                                   scenario_type = "optimal",
                                   ref_arm_name = "Reference",
                                   exp_arm_name = "Experimental",
                                   historical_median = 6,
                                   ref_median = 7.5,
                                   exp_median = 9,
                                   weibull_shape = 1.0,
                                   ...) {

  # Get default thresholds from scenario_configs.
  # Fallback (1.0, 0.0) matches Jung 2004 admissible / Simon H0-Optimal:
  # EN component is E_0[N] alone. Manuscript canon (jasa_manuscript.qmd:484).
  defaults <- tryCatch(
    get_hybrid_scenario_defaults(scenario_type),
    error = function(e) {
      list(w_null = 1.0, w_alt = 0.0)
    }
  )

  row <- data.frame(
    scenario_id = scenario_id,
    trial_type = "hybrid",
    scenario_type = scenario_type,

    # Arm configuration
    ref_arm_name = ref_arm_name,
    exp_arm_name = exp_arm_name,

    # Survival parameters
    historical_median = historical_median,
    ref_median = ref_median,
    exp_median = exp_median,
    weibull_shape = weibull_shape,

    # EN weighting
    w_null = defaults$w_null,
    w_alt = defaults$w_alt,

    # Default structural
    n_intervals = 8,
    prior_strength = 0.45,

    # Default conversion
    ss_method = "predictive",
    conversion_trigger = "any_single_success",
    futility_action = "drop_arm",

    stringsAsFactors = FALSE
  )

  # Add additional columns
  extra <- list(...)
  for (name in names(extra)) {
    row[[name]] <- extra[[name]]
  }

  row
}

#' Create hybrid production scenarios CSV
#'
#' Generates a CSV file with hybrid calibration scenarios for BATON.
#'
#' @param output_file Path to output CSV file
#' @param scenarios Named list of scenario specifications
#' @param base_config Base configuration (historical_median, weibull_shape, etc.)
#'
#' @return Data frame of scenarios (also written to file)
#'
#' @export
create_hybrid_scenarios_csv <- function(output_file = NULL,
                                         scenarios = NULL,
                                         base_config = list()) {

  # Default base configuration
  config <- list(
    historical_median = 6,
    weibull_shape = 1.0,
    accrual_rate = 2.0,
    fu_time = 120,
    max_trial_time = 72,
    modeling_horizon = 24
  )

  # Override with provided config
  for (name in names(base_config)) {
    config[[name]] <- base_config[[name]]
  }

  # Default scenarios if not provided
  if (is.null(scenarios)) {
    scenarios <- list(
      # Optimal design for the platform program platform trial
      adapt_optimal = list(
        scenario_type = "optimal",
        ref_median = 7.5,
        exp_median = 9,
        description = "the platform program platform: optimize EN under alternative"
      ),

      # Minimax design
      adapt_minimax = list(
        scenario_type = "minimax",
        ref_median = 7.5,
        exp_median = 9,
        description = "the platform program platform: minimize max sample size"
      ),

      # Fleming (balanced) design
      adapt_fleming = list(
        scenario_type = "fleming",
        ref_median = 7.5,
        exp_median = 9,
        description = "the platform program platform: balanced EN optimization"
      ),

      # Strong effect scenario
      strong_effect = list(
        scenario_type = "optimal",
        ref_median = 6,
        exp_median = 10,
        description = "Strong effect: larger difference between arms"
      ),

      # Moderate effect scenario
      moderate_effect = list(
        scenario_type = "optimal",
        ref_median = 7,
        exp_median = 8.5,
        description = "Moderate effect: smaller difference"
      )
    )
  }

  # Build CSV rows
  rows <- lapply(names(scenarios), function(scenario_id) {
    spec <- scenarios[[scenario_id]]

    create_hybrid_csv_row(
      scenario_id = scenario_id,
      scenario_type = spec$scenario_type %||% "optimal",
      ref_arm_name = spec$ref_arm_name %||% "Reference",
      exp_arm_name = spec$exp_arm_name %||% "Experimental",
      historical_median = config$historical_median,
      ref_median = spec$ref_median %||% 7.5,
      exp_median = spec$exp_median %||% 9,
      weibull_shape = config$weibull_shape,
      accrual_rate = config$accrual_rate,
      fu_time = config$fu_time,
      max_trial_time = config$max_trial_time,
      modeling_horizon = config$modeling_horizon,
      description = spec$description %||% ""
    )
  })

  csv_df <- do.call(rbind, rows)

  # Write to file if specified
  if (!is.null(output_file)) {
    write.csv(csv_df, output_file, row.names = FALSE)
    message("Wrote ", nrow(csv_df), " hybrid scenarios to: ", output_file)
  }

  csv_df
}

# ==============================================================================
# SCENARIO PARSING
# ==============================================================================

#' Parse hybrid scenario from CSV row
#'
#' Extracts hybrid trial configuration from a warmstart CSV row.
#'
#' @param row Data frame row from CSV
#' @return List with parsed configuration
#'
#' @export
parse_hybrid_scenario <- function(row) {

  # Validate trial_type
  if (row$trial_type != "hybrid") {
    stop("Expected trial_type='hybrid', got: ", row$trial_type)
  }

  # Validate critical clinical parameters are present (not silently defaulted)
  required_clinical <- c("historical_median", "ref_median", "exp_median",
                         "weibull_shape", "accrual_rate", "fu_time", "max_trial_time")
  missing_clinical <- setdiff(required_clinical, names(row))
  if (length(missing_clinical) > 0) {
    warning("Hybrid scenario '", row$scenario_id, "' missing critical clinical columns: ",
            paste(missing_clinical, collapse = ", "),
            ". Silent defaults will be used — verify this is intentional.")
  }

  list(
    scenario_id = row$scenario_id,
    scenario_type = row$scenario_type %||% "optimal",

    # Arm configuration
    ref_arm_name = row$ref_arm_name %||% "Reference",
    exp_arm_name = row$exp_arm_name %||% "Experimental",

    # Survival parameters
    historical_median = as.numeric(row$historical_median %||% 6),
    ref_median = as.numeric(row$ref_median %||% 7.5),
    exp_median = as.numeric(row$exp_median %||% 9),
    weibull_shape = as.numeric(row$weibull_shape %||% 1.0),

    # Time parameters
    accrual_rate = as.numeric(row$accrual_rate %||% 2.0),
    fu_time = as.numeric(row$fu_time %||% 120),
    max_trial_time = as.numeric(row$max_trial_time %||% 72),
    modeling_horizon = as.numeric(row$modeling_horizon %||% 24),

    # EN weights
    w_null = as.numeric(row$w_null %||% 0.5),
    w_alt = as.numeric(row$w_alt %||% 0.5),

    # Structural
    n_intervals = as.integer(row$n_intervals %||% 8),
    prior_strength = as.numeric(row$prior_strength %||% 0.45),

    # Conversion
    ss_method = row$ss_method %||% "predictive",
    conversion_trigger = row$conversion_trigger %||% "any_single_success",
    futility_action = row$futility_action %||% "drop_arm",

    # Fidelity levels (from globals.yml with CSV override)
    fidelity_low = as.integer(row$fidelity_low %||% .get_fidelity_defaults()$low),
    fidelity_med = as.integer(row$fidelity_med %||% .get_fidelity_defaults()$med),
    fidelity_high = as.integer(row$fidelity_high %||% .get_fidelity_defaults()$high)
  )
}

# ==============================================================================
# NULL COALESCING OPERATOR
# ==============================================================================

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# ==============================================================================
# GLOBALS LOADER HELPER
# ==============================================================================

#' Get fidelity defaults from globals.yml if available
#'
#' @return List with low, med, high fidelity levels
.get_fidelity_defaults <- function() {
  # Try to use globals_loader if available
  if (exists("get_fidelity_from_globals", mode = "function")) {
    fid <- get_fidelity_from_globals()
    return(list(low = fid$levels["low"], med = fid$levels["med"], high = fid$levels["high"]))
  }

  # Try to source globals_loader.R if not already loaded
  tryCatch({
    # Search for globals_loader.R in common locations
    search_paths <- c(
      "R/globals_loader.R",
      "../R/globals_loader.R",
      "globals_loader.R"
    )
    for (path in search_paths) {
      if (file.exists(path)) {
        source(path, local = TRUE)
        if (exists("get_fidelity_from_globals", mode = "function")) {
          fid <- get_fidelity_from_globals()
          return(list(low = fid$levels["low"], med = fid$levels["med"], high = fid$levels["high"]))
        }
      }
    }
  }, error = function(e) NULL)

  # Fallback to hardcoded defaults matching globals.yml
  list(low = 1000, med = 2000, high = 5000)
}
