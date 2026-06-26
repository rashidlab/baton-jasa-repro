# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' globals_loader.R
#' Load configuration from globals.yml
#'
#' This module provides functions to read the centralized globals.yml configuration
#' and fall back to hardcoded defaults if the file is missing (for backward compatibility).
#'
#' @author Adaptive Trial BO Paper
#' @date 2026-01-30

# Cache for loaded globals (avoid repeated file reads)
.globals_cache <- new.env(parent = emptyenv())

#' Find globals.yml file
#'
#' Searches for globals.yml in common locations relative to the working directory.
#'
#' @return Path to globals.yml or NULL if not found
#'
find_globals_path <- function() {
  # Search paths in order of preference
  search_paths <- c(
    "globals.yml",
    "../globals.yml",
    file.path(Sys.getenv("PROJECT_ROOT", "."), "globals.yml")
  )

  for (path in search_paths) {
    if (file.exists(path)) {
      return(normalizePath(path))
    }
  }

  NULL
}

#' Load globals configuration
#'
#' Reads globals.yml and caches the result. Falls back to hardcoded defaults
#' if the file is not found.
#'
#' @param force_reload Logical: if TRUE, bypass cache and reload from file
#' @param globals_path Optional: explicit path to globals.yml
#' @return Named list with all global configuration
#'
#' @export
load_globals <- function(force_reload = FALSE, globals_path = NULL) {

  # Find globals file path first
  resolved_path <- if (is.null(globals_path)) find_globals_path() else globals_path

  cache_key <- if (!is.null(resolved_path)) {
    normalizePath(resolved_path, winslash = "/", mustWork = FALSE)
  } else {
    "<defaults>"
  }

  if (!force_reload && exists(cache_key, envir = .globals_cache)) {
    return(get(cache_key, envir = .globals_cache))
  }

  globals_path <- resolved_path

  if (!is.null(globals_path) && file.exists(globals_path)) {
    # Load from YAML
    if (!requireNamespace("yaml", quietly = TRUE)) {
      warning("yaml package not installed. Using hardcoded defaults.")
      config <- get_hardcoded_defaults()
    } else {
      config <- yaml::read_yaml(globals_path)
      message("Loaded globals from: ", globals_path)
    }
  } else {
    warning("globals.yml not found. Using hardcoded defaults.")
    config <- get_hardcoded_defaults()
  }

  # Cache and return (keyed by resolved path or defaults)
  assign(cache_key, config, envir = .globals_cache)
  config
}

#' Clear globals cache
#'
#' Forces next load_globals() call to re-read from file.
#'
#' @export
clear_globals_cache <- function() {
  cached <- ls(envir = .globals_cache)
  if (length(cached) > 0) {
    rm(list = cached, envir = .globals_cache)
  }
}

#' Get bounds for trial type
#'
#' Retrieves bounds from globals.yml for the specified trial type.
#' Falls back to hardcoded defaults if globals.yml is unavailable.
#'
#' @param trial_type Character: "single_arm", "multi_arm", or "hybrid"
#' @param scenario_type Character: scenario type (used for type-specific adjustments)
#' @param globals Optional: pre-loaded globals list
#' @return List with stage1, stage2, stage3 bounds
#'
#' @export
get_bounds_from_globals <- function(trial_type = "single_arm",
                                     scenario_type = "optimal",
                                     globals = NULL) {

  trial_type <- match.arg(trial_type, c("single_arm", "multi_arm", "hybrid"))

  if (is.null(globals)) {
    globals <- load_globals()
  }

  # Get base bounds for trial type
  if (!is.null(globals$bounds) && !is.null(globals$bounds[[trial_type]])) {
    bounds <- globals$bounds[[trial_type]]

    # Convert YAML lists to proper R format
    bounds <- lapply(bounds, function(stage) {
      lapply(stage, function(x) {
        if (is.list(x)) as.numeric(unlist(x)) else as.numeric(x)
      })
    })
  } else {
    # Fall back to hardcoded defaults
    bounds <- get_bounds_defaults(trial_type, scenario_type)
  }

  # Apply scenario-type specific adjustments
  bounds <- apply_scenario_adjustments(bounds, scenario_type, trial_type)

  bounds
}

#' Get fidelity settings from globals
#'
#' @param globals Optional: pre-loaded globals list
#' @return List with levels, costs, and verify_fidelity
#'
#' @export
get_fidelity_from_globals <- function(globals = NULL) {

  if (is.null(globals)) {
    globals <- load_globals()
  }

  if (!is.null(globals$fidelity)) {
    fidelity <- globals$fidelity

    # Convert to named vectors
    levels <- c(
      low = as.numeric(fidelity$levels$low %||% 1000),
      med = as.numeric(fidelity$levels$med %||% 2000),
      high = as.numeric(fidelity$levels$high %||% 5000)
    )
    costs <- c(
      low = as.numeric(fidelity$costs$low %||% 0.4),
      med = as.numeric(fidelity$costs$med %||% 1.0),
      high = as.numeric(fidelity$costs$high %||% 5.0)
    )
    verify <- as.character(fidelity$verify_fidelity %||% "high")

    list(levels = levels, costs = costs, verify_fidelity = verify)
  } else {
    # Defaults
    list(
      levels = c(low = 1000, med = 2000, high = 5000),
      costs = c(low = 0.4, med = 1.0, high = 5.0),
      verify_fidelity = "high"
    )
  }
}

#' Get BO settings from globals
#'
#' @param globals Optional: pre-loaded globals list
#' @return List with budget, batch_size, patience, etc.
#'
#' @export
get_bo_settings_from_globals <- function(globals = NULL) {

  if (is.null(globals)) {
    globals <- load_globals()
  }

  if (!is.null(globals$bo_settings)) {
    bo <- globals$bo_settings
    list(
      budget_s1 = as.integer(bo$budget_s1 %||% 300),
      budget_s2 = as.integer(bo$budget_s2 %||% 200),
      budget_s3 = as.integer(bo$budget_s3 %||% 150),
      batch_size = as.integer(bo$batch_size %||% 3),
      patience = as.integer(bo$patience %||% 10),
      acquisition = as.character(bo$acquisition %||% "BPM"),
      n_init = as.integer(bo$n_init %||% 60)
    )
  } else {
    # Defaults
    list(
      budget_s1 = 300L,
      budget_s2 = 200L,
      budget_s3 = 150L,
      batch_size = 3L,
      patience = 10L,
      acquisition = "BPM",
      n_init = 60L
    )
  }
}

#' Get constraint specifications from globals
#'
#' @param trial_type Character: "single_arm", "multi_arm", or "hybrid"
#' @param globals Optional: pre-loaded globals list
#' @return List with power_min, type1_max, buffer settings
#'
#' @export
get_constraints_from_globals <- function(trial_type = "single_arm",
                                          globals = NULL) {

  trial_type <- match.arg(trial_type, c("single_arm", "multi_arm", "hybrid"))

  if (is.null(globals)) {
    globals <- load_globals()
  }

  if (!is.null(globals$constraints)) {
    constraints <- globals$constraints

    # Get trial-type specific constraints
    trial_constraints <- constraints[[trial_type]] %||% list()

    list(
      power_min = as.numeric(trial_constraints$power_min %||% 0.80),
      type1_max = as.numeric(trial_constraints$type1_max %||% 0.10),
      buffer_base = as.numeric(constraints$buffer$base_value %||% 0.02),
      buffer_ref_reps = as.integer(constraints$buffer$reference_reps %||% 1000)
    )
  } else {
    # Defaults (all trial types use the 0.80 power floor; see globals.yml constraints)
    power_min <- 0.80
    list(
      power_min = power_min,
      type1_max = 0.10,
      buffer_base = 0.02,
      buffer_ref_reps = 500L
    )
  }
}

#' Get stage transition configuration from globals
#'
#' @param globals Optional: pre-loaded globals list
#' @return List with transition parameters
#'
#' @export
get_transition_config_from_globals <- function(globals = NULL) {

  if (is.null(globals)) {
    globals <- load_globals()
  }

  if (!is.null(globals$stage_transition)) {
    config <- globals$stage_transition
    list(
      clustering_threshold = as.numeric(config$clustering_threshold %||% 0.15),
      iqr_expansion = as.numeric(config$iqr_expansion %||% 0.25),
      min_range_pct = as.numeric(config$min_range_pct %||% 0.20),
      zero_feasible = list(
        use_infeasible_hints = isTRUE(config$zero_feasible$use_infeasible_hints %||% TRUE),
        cluster_threshold = as.numeric(config$zero_feasible$cluster_threshold %||% 0.30),
        analyze_violations = isTRUE(config$zero_feasible$analyze_violations %||% TRUE)
      ),
      defaults = config$defaults %||% list()
    )
  } else {
    # Hardcoded defaults
    list(
      clustering_threshold = 0.15,
      iqr_expansion = 0.25,
      min_range_pct = 0.20,
      zero_feasible = list(
        use_infeasible_hints = TRUE,
        cluster_threshold = 0.30,
        analyze_violations = TRUE
      ),
      defaults = list(
        single_arm = list(prior_strength = 0.40, n_intervals = 8),
        multi_arm = list(prior_strength = 0.54, n_intervals = 12),
        hybrid = list(prior_strength = 0.50, n_intervals = 8)
      )
    )
  }
}

#' Get cohort definition from globals
#'
#' @param cohort_name Character: cohort identifier (e.g., "cohortA", "cohortB")
#' @param globals Optional: pre-loaded globals list
#' @return List with cohort parameters or NULL if not found
#'
#' @export
get_cohort_from_globals <- function(cohort_name, globals = NULL) {

  if (is.null(globals)) {
    globals <- load_globals()
  }

  if (!is.null(globals$cohorts) && !is.null(globals$cohorts[[cohort_name]])) {
    globals$cohorts[[cohort_name]]
  } else {
    NULL
  }
}

# =============================================================================
# Internal helpers
# =============================================================================

#' Apply scenario-type specific adjustments to bounds
#'
#' @param bounds Base bounds list
#' @param scenario_type Scenario type
#' @param trial_type Trial type
#' @return Adjusted bounds
#'
apply_scenario_adjustments <- function(bounds, scenario_type, trial_type) {

  # Map canonical names to legacy for bounds lookup
  canonical_to_legacy <- list(
    "H0_optimal" = "optimal",
    "H1_optimal" = "alternative_optimal",
    "balanced_EN" = "admissible"
  )
  if (scenario_type %in% names(canonical_to_legacy)) {
    scenario_type <- canonical_to_legacy[[scenario_type]]
  }

  # Minimax for single-arm uses higher ev lower bound
  if (trial_type == "single_arm" && scenario_type == "minimax") {
    for (stage in names(bounds)) {
      if (!is.null(bounds[[stage]]$ev)) {
        bounds[[stage]]$ev[1] <- max(bounds[[stage]]$ev[1], 8)
      }
    }
  }

  bounds
}

#' Get hardcoded default bounds (fallback when globals.yml unavailable)
#'
#' @param trial_type Trial type
#' @param scenario_type Scenario type
#' @return Bounds list
#'
get_bounds_defaults <- function(trial_type, scenario_type = "optimal") {

  if (trial_type == "single_arm") {
    list(
      stage1 = list(
        total_n = c(30, 120),
        eff = c(0.85, 0.99),
        fut = c(0.03, 0.40),
        ev = c(5, 30),
        beat = c(2.0, 8.0),
        margin = c(0.03, 0.40),
        prior_strength = c(0.15, 0.60),
        n_intervals = c(3, 10)
      ),
      stage2 = list(
        total_n = c(30, 120),
        eff = c(0.85, 0.99),
        fut = c(0.03, 0.40),
        ev = c(5, 30),
        beat = c(2.0, 8.0),
        margin = c(0.03, 0.40)
      ),
      stage3 = list(
        total_n = c(30, 120),
        eff = c(0.85, 0.99),
        fut = c(0.03, 0.40),
        ev = c(5, 30),
        beat = c(2.0, 8.0),
        margin = c(0.03, 0.40)
      )
    )

  } else if (trial_type == "multi_arm") {
    list(
      stage1 = list(
        total_n = c(80, 150),
        eff = c(0.95, 0.99),
        fut = c(0.20, 0.80),
        ev = c(8, 25),
        beat = c(2.0, 6.0),
        margin = c(0.00, 0.50),
        hr_margin = c(0.00, 0.25),
        prior_strength = c(0.05, 0.50),
        n_intervals = c(6, 12)
      ),
      stage2 = list(
        total_n = c(80, 150),
        eff = c(0.95, 0.99),
        fut = c(0.20, 0.80),
        ev = c(8, 25),
        beat = c(2.0, 6.0),
        margin = c(0.00, 0.50),
        hr_margin = c(0.00, 0.25)
      ),
      stage3 = list(
        total_n = c(80, 150),
        eff = c(0.95, 0.99),
        fut = c(0.20, 0.80),
        ev = c(8, 25),
        beat = c(2.0, 6.0),
        margin = c(0.00, 0.50),
        hr_margin = c(0.00, 0.25)
      )
    )

  } else {  # hybrid
    # MUST match globals.yml hybrid bounds.
    # Task 1.6: hr_threshold_sa removed (fixed at 1.0 in wrapper, not calibrated);
    # hr_margin (delta_HR) added — between-arm futility margin, copied from the
    # multi_arm hr_margin bounds c(0.00, 0.25) above.
    list(
      stage1 = list(
        eff_sa = c(0.75, 0.95),
        fut_sa = c(0.15, 0.40),
        ev_sa = c(15, 30),
        nmax_sa = c(30, 50),
        pp_go = c(0.55, 0.85),
        pp_nogo = c(0.15, 0.35),
        eff_ba = c(0.80, 0.95),
        fut_ba = c(0.01, 0.10),
        ev_ba = c(15, 35),
        n_add_ba = c(10, 40),
        hr_margin = c(0.00, 0.25),
        prior_strength = c(0.20, 0.80),
        n_intervals = c(5, 10)
      ),
      stage2 = list(
        eff_sa = c(0.75, 0.95),
        fut_sa = c(0.15, 0.40),
        ev_sa = c(15, 30),
        nmax_sa = c(30, 50),
        pp_go = c(0.55, 0.85),
        pp_nogo = c(0.15, 0.35),
        eff_ba = c(0.80, 0.95),
        fut_ba = c(0.01, 0.10),
        ev_ba = c(15, 35),
        n_add_ba = c(10, 40),
        hr_margin = c(0.00, 0.25)
      ),
      stage3 = list(
        eff_sa = c(0.75, 0.95),
        fut_sa = c(0.15, 0.40),
        ev_sa = c(15, 30),
        nmax_sa = c(30, 50),
        pp_go = c(0.55, 0.85),
        pp_nogo = c(0.15, 0.35),
        eff_ba = c(0.80, 0.95),
        fut_ba = c(0.01, 0.10),
        ev_ba = c(15, 35),
        n_add_ba = c(10, 40),
        hr_margin = c(0.00, 0.25)
      )
    )
  }
}

#' Get hardcoded defaults (complete fallback)
#'
#' Returns a complete configuration structure when globals.yml is unavailable.
#'
#' @return List mimicking globals.yml structure
#'
get_hardcoded_defaults <- function() {
  list(
    bounds = list(
      single_arm = get_bounds_defaults("single_arm"),
      multi_arm = get_bounds_defaults("multi_arm"),
      hybrid = get_bounds_defaults("hybrid")
    ),
    fidelity = list(
      levels = list(low = 1000, med = 2000, high = 5000),
      costs = list(low = 0.4, med = 1.0, high = 5.0)
    ),
    bo_settings = list(
      budget_s1 = 300,
      budget_s2 = 200,
      budget_s3 = 150,
      batch_size = 3,
      patience = 10,
      acquisition = "BPM",
      n_init = 60
    ),
    constraints = list(
      single_arm = list(power_min = 0.80, type1_max = 0.10),
      multi_arm = list(power_min = 0.80, type1_max = 0.10),
      hybrid = list(power_min = 0.80, type1_max = 0.10),
      buffer = list(base_value = 0.02, reference_reps = 1000)
    ),
    stage_transition = list(
      clustering_threshold = 0.15,
      iqr_expansion = 0.25,
      min_range_pct = 0.20,
      zero_feasible = list(
        use_infeasible_hints = TRUE,
        cluster_threshold = 0.30,
        analyze_violations = TRUE
      ),
      defaults = list(
        single_arm = list(prior_strength = 0.40, n_intervals = 8),
        multi_arm = list(prior_strength = 0.54, n_intervals = 12),
        hybrid = list(prior_strength = 0.50, n_intervals = 8)
      )
    )
  )
}

# Define %||% if not already available
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}
