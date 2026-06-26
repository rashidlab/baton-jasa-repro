# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# scenario_loader.R
# Functions to load and validate scenario CSV files

library(tidyverse)

#' Load and validate single-arm scenarios
#'
#' @param csv_path Path to scenarios_singlearm.csv
#' @return List of scenario data grouped by scenario_id
load_scenarios_singlearm <- function(csv_path) {
  raw <- readr::read_csv(csv_path, show_col_types = FALSE)

  # Validate required columns
  required_cols <- c("scenario_id", "compare_id", "hypothesis", "experimental_name",
                     "hr_true", "median_control", "median_experimental",
                     "weibull_shape", "objective_type", "weight")
  missing_cols <- setdiff(required_cols, names(raw))
  if (length(missing_cols) > 0) {
    stop("Missing required columns in single-arm scenarios CSV: ", paste(missing_cols, collapse = ", "))
  }

  # Validate each compare_id has both null and alt
  validate_paired_hypotheses(raw)

  # Group by scenario_id
  scenarios <- raw %>%
    group_by(scenario_id) %>%
    nest() %>%
    mutate(
      compare_ids = map(data, ~unique(.x$compare_id)),
      n_comparisons = map_int(compare_ids, length),
      objective_type = map_chr(data, ~unique(.x$objective_type)[1]),
      # FIX: Sum one weight per compare_id (not unique values across all rows)
      # Each compare_id has null+alt rows with same weight, so use distinct()
      total_weight = map_dbl(data, ~ .x %>%
                               dplyr::distinct(compare_id, .keep_all = TRUE) %>%
                               dplyr::pull(weight) %>%
                               sum())
    )

  # Validate weights sum to ~1.0 per scenario
  invalid_weights <- scenarios %>%
    filter(abs(total_weight - 1.0) > 0.01)
  if (nrow(invalid_weights) > 0) {
    warning("Scenario weights don't sum to 1.0 for: ",
            paste(invalid_weights$scenario_id, collapse = ", "))
  }

  return(scenarios)
}

#' Load and validate multi-arm scenarios
#'
#' @param csv_path Path to scenarios_multiarm.csv
#' @return List of scenario data grouped by scenario_id
load_scenarios_multiarm <- function(csv_path) {
  raw <- readr::read_csv(csv_path, show_col_types = FALSE)

  # Validate required columns
  required_cols <- c("scenario_id", "compare_id", "hypothesis", "arm_name",
                     "median_mos", "weibull_shape", "is_control",
                     "objective_type", "weight")
  missing_cols <- setdiff(required_cols, names(raw))
  if (length(missing_cols) > 0) {
    stop("Missing required columns in multi-arm scenarios CSV: ", paste(missing_cols, collapse = ", "))
  }

  # Validate each compare_id has both null and alt
  validate_paired_hypotheses(raw)

  # Validate each compare_id has exactly one is_control = TRUE
  validate_control_arms(raw)

  # Group by scenario_id
  scenarios <- raw %>%
    group_by(scenario_id) %>%
    nest() %>%
    mutate(
      compare_ids = map(data, ~unique(.x$compare_id)),
      n_comparisons = map_int(compare_ids, length),
      objective_type = map_chr(data, ~unique(.x$objective_type)[1]),
      # FIX: Sum one weight per compare_id (not unique values across all rows)
      # Each compare_id has null+alt rows with same weight, so use distinct()
      total_weight = map_dbl(data, ~ .x %>%
                               dplyr::distinct(compare_id, .keep_all = TRUE) %>%
                               dplyr::pull(weight) %>%
                               sum())
    )

  # Validate weights sum to ~1.0 per scenario
  invalid_weights <- scenarios %>%
    filter(abs(total_weight - 1.0) > 0.01)
  if (nrow(invalid_weights) > 0) {
    warning("Scenario weights don't sum to 1.0 for: ",
            paste(invalid_weights$scenario_id, collapse = ", "))
  }

  return(scenarios)
}

#' Validate that each compare_id has both null and alt hypotheses
#'
#' @param raw Raw scenario data frame
validate_paired_hypotheses <- function(raw) {
  check <- raw %>%
    group_by(scenario_id, compare_id) %>%
    summarise(
      has_null = "null" %in% hypothesis,
      has_alt = "alt" %in% hypothesis,
      .groups = "drop"
    ) %>%
    filter(!has_null | !has_alt)

  if (nrow(check) > 0) {
    stop("The following compare_ids are missing null or alt hypotheses:\n",
         paste(sprintf("  %s / %s", check$scenario_id, check$compare_id), collapse = "\n"))
  }
}

#' Validate that each compare_id has exactly one control arm
#'
#' @param raw Raw multi-arm scenario data frame
validate_control_arms <- function(raw) {
  check <- raw %>%
    group_by(scenario_id, compare_id, hypothesis) %>%
    summarise(
      n_controls = sum(is_control),
      .groups = "drop"
    ) %>%
    filter(n_controls != 1)

  if (nrow(check) > 0) {
    stop("Each compare_id must have exactly one is_control = TRUE arm:\n",
         paste(sprintf("  %s / %s / %s has %d controls",
                       check$scenario_id, check$compare_id, check$hypothesis, check$n_controls),
               collapse = "\n"))
  }
}

#' Load parameter bounds
#'
#' @param csv_path Path to bounds CSV file
#' @return Named list of parameter bounds
load_bounds <- function(csv_path) {
  bounds_df <- readr::read_csv(csv_path, show_col_types = FALSE)

  # Guard against empty bounds file

  if (nrow(bounds_df) == 0) {
    stop(sprintf("Bounds CSV '%s' is empty. At least one parameter bound is required.", csv_path))
  }

  # Convert to named list format expected by bo_calibrate
  bounds <- list()
  for (i in seq_len(nrow(bounds_df))) {
    param_name <- bounds_df$parameter[i]
    bounds[[param_name]] <- c(bounds_df$min[i], bounds_df$max[i])
  }

  return(bounds)
}

#' Load run configuration
#'
#' @param csv_path Path to run_config.csv
#' @return Named list of configuration values
load_run_config <- function(csv_path) {
  config_df <- readr::read_csv(csv_path, show_col_types = FALSE)

  # Convert to named list
  config <- setNames(as.list(config_df$value), config_df$setting)

  # Convert numeric strings to numbers
  for (name in names(config)) {
    val <- config[[name]]
    if (!is.na(suppressWarnings(as.numeric(val)))) {
      config[[name]] <- as.numeric(val)
    }
  }

  return(config)
}

# =============================================================================
# SCHEMA VALIDATION
# =============================================================================

#' Validate data frame has expected columns
#'
#' @param df Data frame to validate
#' @param expected_cols Character vector of required columns
#' @param file_path Path for error messages
#' @param context Context string for error messages
#' @export
validate_production_csv_schema <- function(df, expected_cols, file_path = "unknown", context = "data") {
  missing <- setdiff(expected_cols, names(df))
  if (length(missing) > 0) {
    stop(sprintf(
      "CSV schema mismatch in %s (%s):\n  Missing columns: %s\n  Available columns: %s",
      file_path,
      context,
      paste(missing, collapse = ", "),
      paste(names(df), collapse = ", ")
    ))
  }
  invisible(TRUE)
}

#' Get schema for single-arm production CSV
#' @return Character vector of required column names
#' @note Fidelity columns are NOT required - fidelity comes from globals.yml
#' @note Uses taxonomy columns (w_N, w_0, w_1) NOT legacy (w_EN, w_total_n)
#'       See docs/plans/2026-01-29-factorial-design-taxonomy.md
get_schema_singlearm_production <- function() {
  c("scenario_id", "trial_type", "scenario_type", "w_N", "w_0", "w_1",
    "median_true", "weibull_shape", "hr_true", "null_median",
    "accrual_rate", "fu_time", "budget_s1", "budget_s2", "budget_s3",
    "description", "priority", "enabled")
}

#' Get schema for multi-arm production CSV
#' @return Character vector of required column names
#' @note Fidelity columns are NOT required - fidelity comes from globals.yml
#' @note Uses taxonomy columns (w_N, w_0, w_1) NOT legacy (w_EN, w_total_n)
#'       See docs/plans/2026-01-29-factorial-design-taxonomy.md
get_schema_multiarm_production <- function() {
  c("scenario_id", "trial_type", "scenario_type", "w_N", "w_0", "w_1",
    "ref_arm_name", "exp_arm_name", "ref_median", "exp_median",
    "weibull_shape", "hr_true", "accrual_rate", "fu_time",
    "budget_s1", "budget_s2", "budget_s3",
    "description", "priority", "enabled")
}

#' Get schema for bounds CSV
#' @return Character vector of required column names
get_schema_bounds <- function() {
  c("parameter", "min", "max")
}

#' Get schema for run_config CSV
#' @return Character vector of required column names
get_schema_run_config <- function() {
  c("setting", "value")
}

#' Validate warmstart scenario CSV against production schema
#'
#' @param csv_path Path to CSV file
#' @param trial_type "single_arm" or "multi_arm"
#' @return TRUE if valid, throws error otherwise
#' @export
validate_warmstart_csv <- function(csv_path, trial_type = c("single_arm", "multi_arm")) {
  trial_type <- match.arg(trial_type)

  if (!file.exists(csv_path)) {
    stop("CSV file not found: ", csv_path)
  }

  df <- readr::read_csv(csv_path, show_col_types = FALSE, comment = "#")

  schema <- if (trial_type == "single_arm") {
    get_schema_singlearm_production()
  } else {
    get_schema_multiarm_production()
  }

  validate_production_csv_schema(df, schema, csv_path, trial_type)

  # Additional validation: check enabled column values
  if ("enabled" %in% names(df)) {
    invalid_enabled <- df$enabled[!df$enabled %in% c(TRUE, FALSE, "TRUE", "FALSE")]
    if (length(invalid_enabled) > 0) {
      warning("Invalid 'enabled' values in ", csv_path, ": ",
              paste(unique(invalid_enabled), collapse = ", "))
    }
  }

  # Check scenario_type values
  valid_types <- c("optimal", "minimax", "admissible", "fleming", "alternative_optimal")
  if ("scenario_type" %in% names(df)) {
    invalid_types <- setdiff(unique(df$scenario_type), valid_types)
    if (length(invalid_types) > 0) {
      warning("Unknown 'scenario_type' values in ", csv_path, ": ",
              paste(invalid_types, collapse = ", "),
              "\n  Valid types: ", paste(valid_types, collapse = ", "))
    }
  }

  invisible(TRUE)
}

# =============================================================================
# CANONICAL PARAMETER MAPPING
# =============================================================================

#' Canonical parameter names and their aliases
#'
#' Use this to map deprecated names to canonical names.
#' @return Named list: canonical name -> vector of aliases
get_canonical_params <- function() {
  list(
    total_n = c("nmax", "max_n", "n_max"),
    objective_type = c("objective"),
    median_control = c("null_median", "control_median"),
    median_experimental = c("median_true", "alt_median", "exp_median"),
    type1 = c("typeI", "type_I", "alpha"),
    eff = c("thr_eff", "efficacy_threshold"),
    fut = c("thr_fut", "futility_threshold")
  )
}

#' Normalize parameter names to canonical form
#'
#' @param params Named list or vector of parameters
#' @param warn Warn about deprecated names (default TRUE)
#' @return Named list with canonical names
#' @export
normalize_param_names <- function(params, warn = TRUE) {
  canonical <- get_canonical_params()
  # Convert to list to support both vectors and lists uniformly
  # (assigning NULL to remove elements only works for lists)
  result <- as.list(params)

  for (canon_name in names(canonical)) {
    aliases <- canonical[[canon_name]]
    for (alias in aliases) {
      if (alias %in% names(result) && !canon_name %in% names(result)) {
        if (warn) {
          message(sprintf("Note: '%s' is deprecated, use '%s' instead", alias, canon_name))
        }
        result[[canon_name]] <- result[[alias]]
        result[[alias]] <- NULL
      }
    }
  }

  result
}
