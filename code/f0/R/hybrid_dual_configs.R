#' hybrid_dual_configs.R
#' Configuration for Hybrid Dual SA→BA Calibration
#'
#' Provides bounds, constraints, and defaults for hybrid dual scenarios
#' where both arms are first compared to historical control (SA phase),
#' then head-to-head (BA phase) if conversion criteria are met.
#'
#' Key insight from calibration experiments:
#' - Joint optimization of SA+BA parameters finds designs with lower max_N
#' - The `any_single_success` conversion trigger is often preferred
#' - P(convert|null) constraint helps find efficient designs
#' - SA parameters from single-arm optimization may not be compatible
#'   with hybrid BA constraints (fut_sa too low → Type I error leakage)

library(tidyverse)

# =============================================================================
# GLOBALS LOADER HELPER
# =============================================================================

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
    search_paths <- c("R/globals_loader.R", "../R/globals_loader.R", "globals_loader.R")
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

# =============================================================================
# SCENARIO DEFAULTS
# =============================================================================

#' Get default configuration for hybrid dual scenario type
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming",
#'   or "alternative_optimal"
#' @return List with w_null, w_alt, w_EN, w_max_N, objective, constraints
#'
get_hybrid_dual_scenario_defaults <- function(scenario_type = "admissible") {

  valid_types <- c("optimal", "minimax", "admissible", "fleming", "alternative_optimal")
  scenario_type <- match.arg(scenario_type, valid_types)

  # Base defaults shared across all types
  base <- list(
    # Scenario EN weighting (for EN_weighted = w_null*EN_null + w_alt*EN_alt)
    w_null = 0.5,
    w_alt = 0.5,

    # Objective component weighting (for admissible = w_EN*EN_weighted + w_max_N*max_N)
    w_EN = 0.5,
    w_max_N = 0.5,

    # Constraints (power, type1, local constraints, P_convert_null)
    power_min = 0.80,
    type1_max = 0.10,
    local_type1_exp_max = 0.10,
    local_type1_ref_max = 0.10,
    local_power_exp_min = 0.80,
    P_convert_null_max = 0.50,  # Key constraint for efficiency

    # Trial design
    conversion_trigger = "any_single_success",  # or "not_both_futile"
    ss_method = "predictive",  # or "posterior"

    # Fixed trial parameters
    historical_median = 6,
    exp_median_alt = 9,
    ref_median = 6,
    weibull_shape = 1.0,
    accrual_rate = 2.0,
    fu_time = 120,
    max_trial_time = 72,
    modeling_horizon = 24
  )

  if (scenario_type == "optimal") {
    # Simon's Optimal: minimize EN(p0)
    return(modifyList(base, list(
      w_null = 1.0,
      w_alt = 0.0,
      w_EN = 1.0,
      w_max_N = 0.0,
      description = "Simon Optimal: minimize EN under null"
    )))

  } else if (scenario_type == "minimax") {
    # Simon's Minimax: minimize max_N
    return(modifyList(base, list(
      w_null = 0.5,  # Not used when w_EN=0
      w_alt = 0.5,
      w_EN = 0.0,
      w_max_N = 1.0,
      description = "Simon Minimax: minimize max sample size"
    )))

  } else if (scenario_type == "admissible") {
    # Admissible: Pareto trade-off between E_0[N] and max_N (Jung 2004).
    # Per manuscript jasa_manuscript.qmd line 484: "Jung's admissible
    # (w_N in (0,1), w_0=1)". Only w_N varies along the frontier; the EN
    # component is E_0[N] alone, i.e. (w_null, w_alt) = (1, 0).
    return(modifyList(base, list(
      w_null = 1.0,
      w_alt = 0.0,
      w_EN = 0.5,
      w_max_N = 0.5,
      description = "Admissible: balanced E_0[N] and max_N (Jung 2004 Pareto)"
    )))

  } else if (scenario_type == "fleming") {
    # Fleming-inspired: balanced EN with bidirectional stopping
    return(modifyList(base, list(
      w_null = 0.5,
      w_alt = 0.5,
      w_EN = 1.0,
      w_max_N = 0.0,
      description = "Fleming-style: balanced EN with bidirectional stopping"
    )))

  } else if (scenario_type == "alternative_optimal") {
    # Alternative-Optimal: minimize EN(p1)
    return(modifyList(base, list(
      w_null = 0.0,
      w_alt = 1.0,
      w_EN = 1.0,
      w_max_N = 0.0,
      description = "Alternative-Optimal: minimize EN under alternative"
    )))
  }

  stop("Unknown scenario_type: ", scenario_type)
}

# =============================================================================
# PARAMETER BOUNDS
# =============================================================================

#' Get parameter bounds for hybrid dual calibration
#'
#' Returns bounds for all 11 parameters in joint SA+BA optimization.
#' Based on successful calibration experiments that found max_N=108.
#'
#' @param scenario_type Character: scenario type (affects some bound choices)
#' @param fixed_sa_params Optional list of fixed SA parameters (for conditional optimization)
#'
#' @return List of bounds for each parameter
#'
get_hybrid_dual_bounds <- function(scenario_type = "admissible", fixed_sa_params = NULL) {

  if (!is.null(fixed_sa_params)) {
    # Fixed SA mode: only optimize BA parameters
    return(list(
      # BA Phase only (6 parameters)
      eff_ba = c(0.80, 0.99),
      fut_ba = c(0.01, 0.10),
      n_add_ba = c(5, 100),
      ev_ba = c(15, 40),

      # Structural (can still be optimized)
      ss_method_cont = c(0, 1),         # 0=posterior, 1=predictive
      conversion_rule_cont = c(0, 1),   # 0=not_both_futile, 1=any_single_success

      # Fixed from SA
      fixed = fixed_sa_params
    ))
  }

  # Joint optimization: all 11 parameters
  list(
    # SA Phase (6 parameters)
    eff_sa = c(0.75, 0.999),    # Wider than original (was 0.90, 0.995)
    fut_sa = c(0.01, 0.40),    # Allow more aggressive futility
    nmax_sa = c(30, 80),       # Per-arm SA cap
    ev_sa = c(10, 35),         # Minimum events for SA decisions
    prior_strength = c(0.2, 0.8),
    n_intervals = c(5, 10),    # Piecewise exponential intervals (often fixed)

    # BA Phase (4 parameters)
    eff_ba = c(0.80, 0.99),
    fut_ba = c(0.01, 0.10),
    n_add_ba = c(5, 100),      # Additional N per arm beyond SA
    ev_ba = c(15, 40),         # Minimum events for BA decisions

    # Structural (1 parameter, categorical encoded as continuous)
    ss_method_cont = c(0, 1),         # 0=posterior, 1=predictive
    conversion_rule_cont = c(0, 1)    # 0=not_both_futile, 1=any_single_success
  )
}

#' Get narrow bounds for focused refinement
#'
#' Used after initial exploration to refine around promising regions.
#'
get_hybrid_dual_bounds_narrow <- function(center_params = NULL) {

  if (is.null(center_params)) {
    # Default narrow bounds based on best design from calibration
    return(list(
      eff_sa = c(0.90, 0.99),
      fut_sa = c(0.15, 0.35),
      nmax_sa = c(35, 55),
      ev_sa = c(18, 28),
      prior_strength = c(0.35, 0.65),
      n_intervals = c(6, 8),

      eff_ba = c(0.82, 0.92),
      fut_ba = c(0.04, 0.08),
      n_add_ba = c(10, 30),
      ev_ba = c(18, 28),

      ss_method_cont = c(0, 1),
      conversion_rule_cont = c(0, 1)
    ))
  }


  # Compute narrow bounds around center_params
  # Use ±20% of range for continuous params
  bounds <- get_hybrid_dual_bounds()
  narrow <- list()

  for (param in names(bounds)) {
    if (param %in% names(center_params)) {
      center <- center_params[[param]]
      range <- bounds[[param]][2] - bounds[[param]][1]
      delta <- 0.2 * range
      narrow[[param]] <- c(
        max(bounds[[param]][1], center - delta),
        min(bounds[[param]][2], center + delta)
      )
    } else {
      narrow[[param]] <- bounds[[param]]
    }
  }

  narrow
}

# =============================================================================
# CONSTRAINTS
# =============================================================================

#' Get constraint specification for hybrid dual calibration
#'
#' @param include_P_convert Logical: include P_convert_null constraint?
#' @param P_convert_max Maximum P(convert|null), default 0.50
#' @param power_min Minimum power, default 0.80
#' @param type1_max Maximum Type I error, default 0.10
#'
#' @return Named list of constraints in BATON format
#'
get_hybrid_dual_constraints <- function(include_P_convert = TRUE,
                                         P_convert_max = 0.50,
                                         power_min = 0.80,
                                         type1_max = 0.10) {

  constraints <- list(
    # Global BA constraints (unconditional)
    power = c("ge", power_min),
    type1 = c("le", type1_max),

    # Local SA constraints
    local_type1_exp = c("le", type1_max),
    local_type1_ref = c("le", type1_max),
    local_power_exp = c("ge", power_min)
  )

  if (include_P_convert) {
    constraints$P_convert_null <- c("le", P_convert_max)
  }

  constraints
}

# =============================================================================
# THETA DECODING
# =============================================================================

#' Decode BO theta vector to hybrid dual parameters
#'
#' Converts continuous BO parameters to hybrid trial parameters,
#' handling categorical encoding for ss_method and conversion_rule.
#'
#' @param theta Named list from BO
#' @param fixed_sa_params Optional list of fixed SA parameters
#'
#' @return List with decoded hybrid parameters
#'
decode_hybrid_dual_theta <- function(theta, fixed_sa_params = NULL) {

  # Start with fixed SA params if provided
  if (!is.null(fixed_sa_params)) {
    params <- fixed_sa_params
  } else {
    params <- list(
      eff_sa = theta$eff_sa,
      fut_sa = theta$fut_sa,
      nmax_sa = as.integer(round(theta$nmax_sa)),
      ev_sa = as.integer(round(theta$ev_sa)),
      prior_strength = theta$prior_strength,
      n_intervals = as.integer(round(theta$n_intervals %||% 7))
    )
  }

  # BA parameters
  params$eff_ba <- theta$eff_ba
  params$fut_ba <- theta$fut_ba
  params$n_add_ba <- as.integer(round(theta$n_add_ba))
  params$nmax_ba <- params$nmax_sa + params$n_add_ba
  params$ev_ba <- as.integer(round(theta$ev_ba))

  # Decode categorical parameters
  params$ss_method <- if (theta$ss_method_cont >= 0.5) "predictive" else "posterior"
  # evolveTrial valid options: "any_single_success", "all_single_success", "k_of_K", "not_both_futile"
  # Map continuous [0,1] to: 0-0.5 = "not_both_futile", 0.5-1.0 = "any_single_success"
  params$conversion_trigger <- if (theta$conversion_rule_cont >= 0.5) {
    "any_single_success"  # Convert if any arm reaches efficacy threshold
  } else {
    "not_both_futile"     # Convert if at least one arm is not futile
  }

  params
}

# =============================================================================
# OBJECTIVE COMPUTATION
# =============================================================================

#' Compute admissible objective for hybrid dual design
#'
#' @param oc_results Operating characteristics from simulator
#' @param w_null Weight on EN_null
#' @param w_alt Weight on EN_alt
#' @param w_EN Weight on EN_weighted component
#' @param w_max_N Weight on max_N component
#'
#' @return Numeric objective value (lower is better)
#'
compute_hybrid_dual_objective <- function(oc_results,
                                          w_null = 0.5, w_alt = 0.5,
                                          w_EN = 0.5, w_max_N = 0.5) {

  # Weighted EN across scenarios
  EN_weighted <- w_null * oc_results$EN_null + w_alt * oc_results$EN_alt

  # max_N is total patients possible (2 * nmax_ba for two arms)
  max_N <- oc_results$max_N

  # Admissible criterion
  admissible <- w_EN * EN_weighted + w_max_N * max_N

  admissible
}

# =============================================================================
# SCENARIO PARSING
# =============================================================================

#' Parse hybrid dual scenario from CSV row
#'
#' @param row Data frame row with scenario specification
#' @param verbose Logical: print progress messages?
#'
#' @return List with scenario specification
#'
parse_hybrid_dual_scenario <- function(row, verbose = TRUE) {

  scenario_id <- as.character(row$scenario_id)
  scenario_type <- as.character(row$scenario_type %||% "admissible")

  # Get defaults for this scenario type
  defaults <- get_hybrid_dual_scenario_defaults(scenario_type)

  # Override with CSV values
  w_null <- as.numeric(row$w_null %||% defaults$w_null)
  w_alt <- as.numeric(row$w_alt %||% defaults$w_alt)
  w_EN <- as.numeric(row$w_EN %||% defaults$w_EN)
  w_max_N <- as.numeric(row$w_max_N %||% defaults$w_max_N)

  # Constraint overrides
  power_min <- as.numeric(row$power_min %||% defaults$power_min)
  type1_max <- as.numeric(row$type1_max %||% defaults$type1_max)
  P_convert_null_max <- as.numeric(row$P_convert_null_max %||% defaults$P_convert_null_max)
  include_P_convert <- as.logical(row$include_P_convert %||% TRUE)

  # Trial configuration overrides
  historical_median <- as.numeric(row$historical_median %||% defaults$historical_median)
  exp_median_alt <- as.numeric(row$exp_median_alt %||% defaults$exp_median_alt)
  ref_median <- as.numeric(row$ref_median %||% defaults$ref_median)
  weibull_shape <- as.numeric(row$weibull_shape %||% defaults$weibull_shape)
  accrual_rate <- as.numeric(row$accrual_rate %||% defaults$accrual_rate)

  # Fixed SA parameters (optional - for conditional optimization)
  fixed_sa_file <- as.character(row$fixed_sa_file %||% NA)
  fixed_sa_params <- NULL

  if (!is.na(fixed_sa_file) && nzchar(fixed_sa_file)) {
    if (file.exists(fixed_sa_file)) {
      sa_result <- readRDS(fixed_sa_file)
      fixed_sa_params <- list(
        eff_sa = sa_result$best_params$eff %||% sa_result$best_params$eff_sa,
        fut_sa = sa_result$best_params$fut %||% sa_result$best_params$fut_sa,
        nmax_sa = sa_result$best_params$total_n %||% sa_result$best_params$nmax_sa,
        ev_sa = sa_result$best_params$ev %||% sa_result$best_params$ev_sa,
        prior_strength = sa_result$best_params$prior_strength,
        n_intervals = sa_result$best_params$n_intervals %||% 7
      )
      if (verbose) {
        cat("    Loaded fixed SA params from:", fixed_sa_file, "\n")
      }
    } else {
      warning("Fixed SA file not found: ", fixed_sa_file)
    }
  }

  # Budget and fidelity
  bo_budget <- as.integer(row$bo_budget %||% 100)
  n_init <- as.integer(row$n_init %||% min(60, bo_budget - 10))
  # Fidelity levels (from globals.yml with CSV override)
  fid_defaults <- .get_fidelity_defaults()
  fidelity_low <- as.integer(row$fidelity_low %||% fid_defaults$low)
  fidelity_med <- as.integer(row$fidelity_med %||% fid_defaults$med)
  fidelity_high <- as.integer(row$fidelity_high %||% fid_defaults$high)

  seed <- as.integer(row$seed %||% 2025)

  # Build specification
  list(
    scenario_id = scenario_id,
    scenario_type = scenario_type,

    # Weights
    w_null = w_null,
    w_alt = w_alt,
    w_EN = w_EN,
    w_max_N = w_max_N,

    # Constraints
    constraints = get_hybrid_dual_constraints(
      include_P_convert = include_P_convert,
      P_convert_max = P_convert_null_max,
      power_min = power_min,
      type1_max = type1_max
    ),

    # Bounds
    bounds = get_hybrid_dual_bounds(scenario_type, fixed_sa_params),
    fixed_sa_params = fixed_sa_params,

    # Trial configuration
    trial_config = list(
      historical_median = historical_median,
      exp_median_alt = exp_median_alt,
      ref_median = ref_median,
      weibull_shape = weibull_shape,
      accrual_rate = accrual_rate,
      fu_time = as.numeric(row$fu_time %||% 120),
      max_trial_time = as.numeric(row$max_trial_time %||% 72),
      modeling_horizon = as.numeric(row$modeling_horizon %||% 24)
    ),

    # BO configuration
    bo_budget = bo_budget,
    n_init = n_init,
    fidelity_levels = c(low = fidelity_low, med = fidelity_med, high = fidelity_high),
    seed = seed,

    # Metadata
    description = as.character(row$description %||% defaults$description),
    priority = as.integer(row$priority %||% 5),
    enabled = as.logical(row$enabled %||% TRUE)
  )
}

#' Parse multiple scenarios from CSV
#'
#' @param csv_path Path to CSV file
#' @param filter_enabled Only parse enabled scenarios?
#' @param verbose Print progress messages?
#'
#' @return Named list of scenario specifications
#'
parse_hybrid_dual_scenarios <- function(csv_path, filter_enabled = TRUE, verbose = TRUE) {

  if (verbose) {
    cat("\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("  PARSING HYBRID DUAL SCENARIOS\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("  CSV File:", csv_path, "\n\n")
  }

  if (!file.exists(csv_path)) {
    stop("CSV file not found: ", csv_path)
  }

  # Read CSV (skip comment lines)
  df <- read.csv(csv_path, stringsAsFactors = FALSE, na.strings = c("", "NA"),
                 comment.char = "#")

  if (verbose) cat("  Rows read:", nrow(df), "\n")

  # Filter blank rows
  df <- df[!is.na(df$scenario_id) & nzchar(df$scenario_id), , drop = FALSE]

  if (verbose) cat("  After filtering blank rows:", nrow(df), "\n")

  # Filter enabled
  if (filter_enabled && "enabled" %in% names(df)) {
    df$enabled <- as.logical(df$enabled)
    df <- df[!is.na(df$enabled) & df$enabled == TRUE, , drop = FALSE]
    if (verbose) cat("  Enabled scenarios:", nrow(df), "\n")
  }

  if (nrow(df) == 0) {
    if (verbose) cat("  No scenarios to parse.\n\n")
    return(list())
  }

  # Sort by priority
  if ("priority" %in% names(df)) {
    df$priority <- as.integer(df$priority)
    df$priority[is.na(df$priority)] <- 999
    df <- df[order(df$priority), , drop = FALSE]
  }

  # Parse each row
  scenarios <- list()

  for (i in seq_len(nrow(df))) {
    row <- df[i, , drop = FALSE]

    if (verbose) {
      cat("\n  Parsing scenario", i, "of", nrow(df), ":", row$scenario_id, "\n")
    }

    tryCatch({
      spec <- parse_hybrid_dual_scenario(row, verbose = verbose)
      scenarios[[row$scenario_id]] <- spec
      if (verbose) cat("    ✓ Success\n")
    }, error = function(e) {
      if (verbose) cat("    ✗ Failed:", e$message, "\n")
      warning(sprintf("Failed to parse scenario '%s': %s", row$scenario_id, e$message))
    })
  }

  if (verbose) {
    cat("\n═══════════════════════════════════════════════════════════════\n")
    cat("  PARSING COMPLETE: ", length(scenarios), "/", nrow(df), " scenarios\n")
    cat("═══════════════════════════════════════════════════════════════\n\n")
  }

  scenarios
}

#' Print summary of parsed scenarios
#'
print_hybrid_dual_scenario_summary <- function(scenarios) {

  cat("\n")
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("  HYBRID DUAL SCENARIO SUMMARY\n")
  cat("═══════════════════════════════════════════════════════════════\n\n")

  if (length(scenarios) == 0) {
    cat("  No scenarios loaded.\n\n")
    return(invisible(NULL))
  }

  summary_df <- data.frame(
    scenario_id = character(),
    type = character(),
    w_EN = numeric(),
    w_max_N = numeric(),
    P_conv_max = character(),
    fixed_SA = character(),
    budget = integer(),
    stringsAsFactors = FALSE
  )

  for (scenario_id in names(scenarios)) {
    spec <- scenarios[[scenario_id]]

    P_conv_constraint <- if ("P_convert_null" %in% names(spec$constraints)) {
      sprintf("≤%.2f", as.numeric(spec$constraints$P_convert_null[2]))
    } else {
      "none"
    }

    fixed_SA <- if (!is.null(spec$fixed_sa_params)) "Yes" else "No"

    summary_df <- rbind(summary_df, data.frame(
      scenario_id = spec$scenario_id,
      type = spec$scenario_type,
      w_EN = spec$w_EN,
      w_max_N = spec$w_max_N,
      P_conv_max = P_conv_constraint,
      fixed_SA = fixed_SA,
      budget = spec$bo_budget,
      stringsAsFactors = FALSE
    ))
  }

  print(summary_df, row.names = FALSE)

  cat("\n  Total scenarios:", nrow(summary_df), "\n")
  cat("  Total evaluations:", sum(summary_df$budget), "\n\n")

  invisible(summary_df)
}
