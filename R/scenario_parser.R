# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' scenario_parser.R
#' Parse CSV scenario files and create warmstart specifications
#'
#' This module reads CSV files with scenario specifications and converts
#' them into ready-to-run warmstart configurations.

library(tidyverse)

# Source dependencies
source("R/warmstart_wrappers.R")
source("R/scenario_configs.R")
source("R/globals_loader.R")

#' Parse warmstart scenarios from CSV
#'
#' @param csv_path Character: path to CSV file
#' @param filter_enabled Logical: only return enabled scenarios? (default TRUE)
#' @param verbose Logical: print parsing messages? (default TRUE)
#'
#' @return List of scenario specifications, each with:
#'   - scenario_id
#'   - wrapper (function)
#'   - objective
#'   - constraints
#'   - bounds_stage1/2/3
#'   - stage_transition_fn
#'   - budget_s1/2/3, n_init, batch_size
#'   - fidelity_levels, fidelity_costs
#'   - verify_fidelity, seed
#'   - metadata
#'
parse_warmstart_scenarios <- function(csv_path,
                                       filter_enabled = TRUE,
                                       verbose = TRUE) {

  if (verbose) {
    cat("\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("  PARSING WARMSTART SCENARIOS\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("  CSV File:", csv_path, "\n\n")
  }

  # Check file exists
  if (!file.exists(csv_path)) {
    stop("CSV file not found: ", csv_path)
  }

  # Read CSV (skip comment lines starting with #)
  df <- read.csv(csv_path, stringsAsFactors = FALSE, na.strings = c("", "NA"),
                 comment.char = "#")

  if (verbose) {
    cat("  Rows read:", nrow(df), "\n")
  }

  # Filter out blank rows
  df <- df[!is.na(df$scenario_id) & nzchar(df$scenario_id), , drop = FALSE]

  if (verbose) {
    cat("  After filtering blank rows:", nrow(df), "\n")
  }

  # Filter enabled
  if (filter_enabled) {
    if ("enabled" %in% names(df)) {
      # Convert to logical
      df$enabled <- as.logical(df$enabled)
      # Explicitly exclude NA values
      df <- df[!is.na(df$enabled) & df$enabled == TRUE, , drop = FALSE]
      if (verbose) {
        cat("  Enabled scenarios:", nrow(df), "\n")
      }
    }
  }

  if (nrow(df) == 0) {
    if (verbose) cat("  No scenarios to parse.\n\n")
    return(list())
  }

  # Sort by priority (lower = higher priority, runs first)
  if ("priority" %in% names(df)) {
    df$priority <- as.integer(df$priority)
    df$priority[is.na(df$priority)] <- 999  # Default for missing priority
    df <- df[order(df$priority), , drop = FALSE]
    if (verbose) {
      cat("  Sorted by priority (1=highest):", paste(df$scenario_id, collapse = " → "), "\n")
    }
  }

  # Validate schema
  validate_scenario_csv_schema(df, verbose = verbose)

  # Parse each row
  scenarios <- list()

  for (i in seq_len(nrow(df))) {
    row <- df[i, , drop = FALSE]

    if (verbose) {
      cat("\n  Parsing scenario", i, "of", nrow(df), ":", row$scenario_id, "\n")
    }

    tryCatch({
      spec <- parse_single_scenario(row, verbose = verbose)
      scenarios[[row$scenario_id]] <- spec
      if (verbose) cat("    ✓ Success\n")
    }, error = function(e) {
      if (verbose) cat("    ✗ Failed:", e$message, "\n")
      warning(sprintf("Failed to parse scenario '%s': %s", row$scenario_id, e$message))
    })
  }

  if (verbose) {
    cat("\n═══════════════════════════════════════════════════════════════\n")
    cat("  PARSING COMPLETE\n")
    cat("═══════════════════════════════════════════════════════════════\n")
    cat("  Total scenarios parsed:", length(scenarios), "/", nrow(df), "\n\n")
  }

  scenarios
}

#' Validate CSV schema
#'
#' @param df Data frame from CSV
#' @param verbose Logical
#'
validate_scenario_csv_schema <- function(df, verbose = TRUE) {

  # Only scenario_id, trial_type, and scenario_type are truly required
  # objective is auto-derived from scenario_type if not provided
  # category is deprecated (all scenarios use generalized framework)
  required_cols <- c("scenario_id", "trial_type", "scenario_type")
  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  # Validate trial_type values
  # Supported: single_arm, multi_arm, hybrid (SA→BA seamless design)
  invalid_trial_types <- setdiff(unique(df$trial_type), c("single_arm", "multi_arm", "hybrid"))
  if (length(invalid_trial_types) > 0) {
    stop("Invalid trial_type values: ", paste(invalid_trial_types, collapse = ", "))
  }

  # Validate scenario_type values
  # Supported types: optimal, minimax, admissible, fleming, alternative_optimal
  # Note: "hybrid" is accepted as a legacy alias for "admissible"
  valid_types <- c("optimal", "minimax", "admissible", "fleming", "alternative_optimal", "hybrid")
  invalid_scenario_types <- setdiff(unique(df$scenario_type), valid_types)
  if (length(invalid_scenario_types) > 0) {
    stop("Invalid scenario_type values: ", paste(invalid_scenario_types, collapse = ", "),
         "\nValid types: ", paste(setdiff(valid_types, "hybrid"), collapse = ", "))
  }
  # Convert any "hybrid" to "admissible"
  df$scenario_type[df$scenario_type == "hybrid"] <- "admissible"

  # Check for duplicate scenario_ids
  duplicates <- df$scenario_id[duplicated(df$scenario_id)]
  if (length(duplicates) > 0) {
    stop("Duplicate scenario_id values: ", paste(duplicates, collapse = ", "))
  }

  if (verbose) {
    cat("  ✓ Schema validation passed\n")
  }

  invisible(TRUE)
}

#' Parse single scenario row
#'
#' @param row Data frame row (1 row)
#' @param verbose Logical
#'
#' @return Scenario specification list
#'
parse_single_scenario <- function(row, verbose = TRUE) {

  # Extract required fields
  scenario_id <- as.character(row$scenario_id)
  trial_type <- as.character(row$trial_type)
  scenario_type <- as.character(row$scenario_type)

  # Validate trial type and scenario_type
  # trial_type: single_arm, multi_arm, or hybrid (SA→BA seamless design)
  trial_type <- match.arg(trial_type, c("single_arm", "multi_arm", "hybrid"))
  # Accept "hybrid" as legacy alias for "admissible" in scenario_type (not trial_type)
  if (scenario_type == "hybrid") scenario_type <- "admissible"
  scenario_type <- match.arg(scenario_type, c("optimal", "minimax", "admissible", "fleming", "alternative_optimal"))

  # Get scenario defaults (category is deprecated - all use generalized framework)
  # Use hybrid-specific defaults for hybrid trial type
  if (trial_type == "hybrid") {
    defaults <- get_hybrid_scenario_defaults(scenario_type)
  } else {
    defaults <- get_scenario_defaults(scenario_type)
  }

  # Extract objective (optional - defaults from scenario_type)
  objective <- if ("objective" %in% names(row) && !is.na(row$objective) && nzchar(row$objective)) {
    as.character(row$objective)
  } else {
    defaults$objective
  }

  # Apply defaults for weights if not provided in CSV
  # NEW: Map canonical taxonomy columns (w_0, w_1) to loss function weights (w_null, w_alt)
  # w_0 = weight on E_0[N] (expected sample size under null) → w_null
  # w_1 = weight on E_1[N] (expected sample size under alternative) → w_alt
  # This mapping ensures the new factorial taxonomy columns drive the actual loss function.

  # Map w_0 → w_null (if w_0 is present and w_null is not)
  if (("w_0" %in% names(row)) && !is.na(row$w_0)) {
    if (!("w_null" %in% names(row)) || is.na(row$w_null)) {
      row$w_null <- as.numeric(row$w_0)
      if (verbose) message("  Mapped w_0 = ", row$w_0, " → w_null for taxonomy alignment")
    }
  }

  # Map w_1 → w_alt (if w_1 is present and w_alt is not)
  if (("w_1" %in% names(row)) && !is.na(row$w_1)) {
    if (!("w_alt" %in% names(row)) || is.na(row$w_alt)) {
      row$w_alt <- as.numeric(row$w_1)
      if (verbose) message("  Mapped w_1 = ", row$w_1, " → w_alt for taxonomy alignment")
    }
  }

  # Apply defaults for weights if still not provided (legacy fallback)
  if (!("w_null" %in% names(row)) || is.na(row$w_null)) {
    if (!is.na(defaults$w_null)) {
      row$w_null <- defaults$w_null
      if (verbose) message("  Applied default w_null = ", defaults$w_null, " for ", scenario_type)
    }
  }
  if (!("w_alt" %in% names(row)) || is.na(row$w_alt)) {
    if (!is.na(defaults$w_alt)) {
      row$w_alt <- defaults$w_alt
      if (verbose) message("  Applied default w_alt = ", defaults$w_alt, " for ", scenario_type)
    }
  }

  # Parse stopping_structure (NEW: controls interim stopping behavior)
  # - "futility_only": Only futility stopping at interims (Simon's original)
  # - "bidirectional": Both futility AND efficacy stopping (Fleming's extension)
  # Default to "bidirectional" for backward compatibility with existing behavior
  stopping_structure <- if ("stopping_structure" %in% names(row) && !is.na(row$stopping_structure) && nzchar(row$stopping_structure)) {
    as.character(row$stopping_structure)
  } else {
    defaults$stopping_structure %||% "bidirectional"
  }
  stopping_structure <- match.arg(stopping_structure, c("futility_only", "bidirectional"))

  # Derive disable_interim_eff_stop from stopping_structure
  disable_interim_eff_stop <- (stopping_structure == "futility_only")

  if (verbose) {
    message("  Stopping structure: ", stopping_structure,
            " (disable_interim_eff_stop=", disable_interim_eff_stop, ")")
  }

  # Parse conversion_trigger (controls SA→BA conversion decision for hybrid trials)
  # - "any_single_success": Convert when any arm reaches SA efficacy (requires PP curve evaluation)
  # - "not_both_futile": Convert when all arms decided and not both futile (bypasses PP curve)
  conversion_trigger <- if ("conversion_trigger" %in% names(row) && !is.na(row$conversion_trigger) && nzchar(row$conversion_trigger)) {
    as.character(row$conversion_trigger)
  } else {
    "any_single_success"  # Default for backward compatibility
  }

  if (verbose && trial_type == "hybrid") {
    message("  Conversion trigger: ", conversion_trigger)
  }

  # Parse rule_variant (controls how the decision-rule margin parameter
  # influences efficacy/futility thresholds; consumed by warmstart_wrappers.R)
  # - "current"     (default, matches manuscript): asymmetric — δ on futility only
  #                 (eff_thr = null_median, fut_thr = null_median + theta$margin)
  # - "symmetric":   δ applied to BOTH thresholds
  #                 (eff_thr = null_median + δ, fut_thr = null_median + δ)
  # - "no_margin":   δ = 0 on both thresholds (equivalent to fixing margin = 0).
  #                  `margin` and `hr_margin` are pruned from BO bounds below.
  # - "dual_margin": SA only — two independent offsets margin_E and margin_F
  #                  (eff_thr = null_median + theta$margin_E,
  #                   fut_thr = null_median + theta$margin_F).
  #                  `margin` is pruned and replaced with `margin_E`/`margin_F`
  #                  in BO bounds below. See docs for FDA interpretation +
  #                  identifiability discussion.
  rule_variant <- if ("rule_variant" %in% names(row) && !is.na(row$rule_variant) && nzchar(row$rule_variant)) {
    as.character(row$rule_variant)
  } else {
    "current"
  }
  if (!rule_variant %in% c("current", "symmetric", "no_margin", "dual_margin")) {
    stop("rule_variant must be 'current', 'symmetric', 'no_margin', or 'dual_margin'; got: ",
         rule_variant)
  }
  if (rule_variant == "dual_margin" && trial_type != "single_arm") {
    # MA/hybrid DO support an HR margin: hr_margin (delta_HR, futility) is a
    # calibrated parameter and hr_eff_margin (efficacy) is derived under the
    # symmetric variant. dual_margin, however, requires two INDEPENDENT HR
    # offsets (delta_HR_E != delta_HR_F), which evolveTrial's PH-model
    # comparator does not yet support for the between-arm decision.
    stop("rule_variant='dual_margin' is currently only supported for single_arm trials; got trial_type=",
         trial_type, ". MA/hybrid support a single shared HR margin (hr_margin / hr_eff_margin) ",
         "but not two independent asymmetric HR offsets.")
  }
  if (verbose && rule_variant != "current") {
    message("  Rule variant: ", rule_variant)
  }

  # Parse design loss function weights (NEW unified framework)
  # L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
  # See scenario_configs.R for detailed documentation
  # apply_wn_regularizer() enforces w_N >= 0.01 for non-minimax philosophies
  # to break ties on flat weighted-EN ridges (see Web Appendix D.2).
  w_N_raw <- if ("w_N" %in% names(row) && !is.na(row$w_N)) {
    as.numeric(row$w_N)
  } else {
    defaults$w_N %||% 0.0  # Default: pure EN optimization
  }
  w_N <- apply_wn_regularizer(w_N_raw)

  # Parse objective weights for weighted objective
  # Canonical columns (per taxonomy): w_N, w_0, w_1
  # Legacy columns (backward compatible): w_total_n, w_EN
  #
  # The weighted objective is: w_N * total_n + (1 - w_N) * EN
  # where EN can be E_0[N], E_1[N], or a weighted combination
  objective_weights <- NULL
  use_soft_constraints <- defaults$use_soft_constraints %||% FALSE

  if (!is.null(defaults$objective_weights)) {
    # Start with defaults
    objective_weights <- defaults$objective_weights

    # Override with CSV values if provided
    # CANONICAL (taxonomy): w_0, w_N (see docs/plans/2026-01-29-factorial-design-taxonomy.md)
    # DEPRECATED (legacy):  w_EN, w_total_n (kept for backward compatibility with old CSVs)
    # NOTE: Production CSVs use canonical names. Legacy fallbacks are dead code paths.
    w_0_value <- if ("w_0" %in% names(row) && !is.na(row$w_0)) {
      as.numeric(row$w_0)
    } else if ("w_EN" %in% names(row) && !is.na(row$w_EN)) {
      as.numeric(row$w_EN)  # DEPRECATED: Legacy fallback for old CSVs
    } else {
      NULL
    }

    w_N_value <- if ("w_N" %in% names(row) && !is.na(row$w_N)) {
      as.numeric(row$w_N)
    } else if ("w_total_n" %in% names(row) && !is.na(row$w_total_n)) {
      as.numeric(row$w_total_n)  # DEPRECATED: Legacy fallback for old CSVs
    } else {
      NULL
    }
    if (!is.null(w_N_value)) w_N_value <- apply_wn_regularizer(w_N_value)

    if (!is.null(w_0_value)) {
      objective_weights["EN"] <- w_0_value
    }
    if (!is.null(w_N_value)) {
      objective_weights["total_n"] <- w_N_value
    }

    # Normalize weights to sum to 1
    objective_weights <- objective_weights / sum(objective_weights)

    if (verbose) {
      message("  Objective weights: EN=", round(objective_weights["EN"], 2),
              ", total_n=", round(objective_weights["total_n"], 2))
    }
  }

  # Check if CSV explicitly specifies use_soft_constraints
  if ("use_soft_constraints" %in% names(row) && !is.na(row$use_soft_constraints)) {
    use_soft_constraints <- as.logical(row$use_soft_constraints)
  }

  # Warn if objective doesn't match default (but allow override)
  if (objective != defaults$objective && verbose) {
    message("  Note: objective '", objective, "' differs from default '", defaults$objective,
            "' for ", scenario_type)
  }

  # Get bounds progression FIRST (needed for wrapper normalization)
  # Use extended version to support single_arm, multi_arm, and hybrid trial types
  bounds_progression <- get_bounds_progression_extended(scenario_type, trial_type)

  # Check for CSV column overrides for total_n bounds
  # Columns: total_n_min, total_n_max (optional - override hard-coded defaults)
  if ("total_n_min" %in% names(row) && !is.na(row$total_n_min)) {
    custom_min <- as.numeric(row$total_n_min)
    for (stage_name in names(bounds_progression)) {
      if (!is.null(bounds_progression[[stage_name]]$total_n)) {
        bounds_progression[[stage_name]]$total_n[1] <- custom_min
      }
    }
    if (verbose) {
      message("  Overriding total_n lower bound: ", custom_min)
    }
  }
  if ("total_n_max" %in% names(row) && !is.na(row$total_n_max)) {
    custom_max <- as.numeric(row$total_n_max)
    for (stage_name in names(bounds_progression)) {
      if (!is.null(bounds_progression[[stage_name]]$total_n)) {
        bounds_progression[[stage_name]]$total_n[2] <- custom_max
      }
    }
    if (verbose) {
      message("  Overriding total_n upper bound: ", custom_max)
    }
  }

  # =============================================================================
  # CSV BOUND OVERRIDES FOR HYBRID TRIAL PARAMETERS
  # =============================================================================
  # Extend the total_n pattern to support ALL hybrid bound parameters.
  # CSV columns follow the pattern: {param}_min and {param}_max
  # If present and not NA, they override the corresponding bounds from globals.yml.
  #
  # Supported hybrid parameters:
  # - SA phase: eff_sa, fut_sa, nmax_sa, ev_sa
  # - BA phase: eff_ba, fut_ba, n_add_ba, ev_ba, hr_margin
  # - Conversion: pp_go, pp_nogo
  # - Structural: prior_strength, n_intervals
  #
  # Task 1.6: hr_threshold_sa removed — it is no longer a BO-calibrated
  # dimension (fixed at 1.0 in the wrapper; Web Appendix A.4.3). hr_margin
  # (delta_HR, the between-arm futility margin) added in its place — it IS a
  # calibrated parameter of the 13-parameter seamless vector (A.4.6).
  # =============================================================================

  # Define all hybrid parameters that can be overridden via CSV
  hybrid_override_params <- c(
    # SA phase parameters
    "eff_sa", "fut_sa", "nmax_sa", "ev_sa",
    # BA phase parameters
    "eff_ba", "fut_ba", "n_add_ba", "ev_ba", "hr_margin",
    # Conversion thresholds
    "pp_go", "pp_nogo",
    # Structural parameters
    "prior_strength", "n_intervals"
  )

  # Apply CSV overrides for each hybrid parameter
  for (param in hybrid_override_params) {
    col_min <- paste0(param, "_min")
    col_max <- paste0(param, "_max")

    # Check for _min override
    if (col_min %in% names(row) && !is.na(row[[col_min]])) {
      custom_min <- as.numeric(row[[col_min]])
      for (stage_name in names(bounds_progression)) {
        if (!is.null(bounds_progression[[stage_name]][[param]])) {
          bounds_progression[[stage_name]][[param]][1] <- custom_min
        }
      }
      if (verbose) {
        message("  Overriding ", param, " lower bound: ", custom_min)
      }
    }

    # Check for _max override
    if (col_max %in% names(row) && !is.na(row[[col_max]])) {
      custom_max <- as.numeric(row[[col_max]])
      for (stage_name in names(bounds_progression)) {
        if (!is.null(bounds_progression[[stage_name]][[param]])) {
          bounds_progression[[stage_name]][[param]][2] <- custom_max
        }
      }
      if (verbose) {
        message("  Overriding ", param, " upper bound: ", custom_max)
      }
    }
  }

  # For futility-only hybrid, remove eff_sa from calibration bounds (fixed at 1.0 in wrapper)
  # This reduces dimensionality from 13D to 12D, giving the optimizer more flexibility
  if (stopping_structure == "futility_only" && trial_type == "hybrid") {
    for (stage in names(bounds_progression)) {
      bounds_progression[[stage]]$eff_sa <- NULL
    }
    if (verbose) {
      message("  Hybrid futility-only: removed eff_sa from bounds (fixed at 1.0)")
    }
  }

  # For rule_variant = "no_margin", margin (and hr_margin in MA) are inert —
  # the wrapper forces effective_margin = 0 regardless of theta$margin. Prune
  # them from BO bounds to avoid wasted exploration of a zero-effect dimension.
  # See R/warmstart_wrappers.R:328-333 for the variant-specific threshold rules.
  if (rule_variant == "no_margin") {
    pruned <- character(0)
    for (stage in names(bounds_progression)) {
      if (!is.null(bounds_progression[[stage]]$margin)) {
        bounds_progression[[stage]]$margin <- NULL
        pruned <- c(pruned, "margin")
      }
      if (!is.null(bounds_progression[[stage]]$hr_margin)) {
        bounds_progression[[stage]]$hr_margin <- NULL
        pruned <- c(pruned, "hr_margin")
      }
    }
    if (verbose && length(pruned) > 0) {
      message("  rule_variant=no_margin: removed ", paste(unique(pruned), collapse = ", "),
              " from bounds (forced to 0 in wrapper)")
    }
  }

  # For rule_variant = "dual_margin", remove the single `margin` parameter and
  # add two independent offsets `margin_E` and `margin_F` to BO bounds. Default
  # bounds match the existing single-margin range [0, 1.0] and are scenario-
  # type agnostic; trialists may narrow them via CSV bounds_margin_E_*/bounds_margin_F_*
  # columns if desired (handled by the same bounds-override loop above).
  if (rule_variant == "dual_margin") {
    for (stage in names(bounds_progression)) {
      bounds_progression[[stage]]$margin <- NULL
      # Default bounds [0, 1.0] mirror the existing single-margin range.
      # margin_E typically settles at smaller values than margin_F; we let BO learn.
      bounds_progression[[stage]]$margin_E <- c(0.0, 1.0)
      bounds_progression[[stage]]$margin_F <- c(0.0, 1.0)
    }
    if (verbose) {
      message("  rule_variant=dual_margin: replaced `margin` with `margin_E` and `margin_F` ",
              "in bounds (defaults [0, 1.0])")
    }
  }

  # For not_both_futile hybrid, remove pp_go and pp_nogo from calibration bounds
  # These are inert: when not_both_futile triggers, conversion is automatic (PP curve bypassed)
  # Removing them reduces dimensionality by 2, improving BO efficiency
  if (conversion_trigger == "not_both_futile" && trial_type == "hybrid") {
    for (stage in names(bounds_progression)) {
      bounds_progression[[stage]]$pp_go <- NULL
      bounds_progression[[stage]]$pp_nogo <- NULL
    }
    if (verbose) {
      message("  Hybrid not_both_futile: removed pp_go/pp_nogo from bounds (PP curve bypassed)")
    }
  }

  # Extract normalization bounds from stage1 for weighted objective scaling
  # This ensures the objective function has proper gradient across the search space
  normalization_bounds <- NULL
  if (!is.null(bounds_progression$stage1$total_n)) {
    normalization_bounds <- list(
      bounds_total_n_min = bounds_progression$stage1$total_n[1],
      bounds_total_n_max = bounds_progression$stage1$total_n[2],
      # EN is typically 30-80% of total_n due to early stopping
      bounds_EN_min = bounds_progression$stage1$total_n[1] * 0.3,
      bounds_EN_max = bounds_progression$stage1$total_n[2] * 0.8
    )
  }

  # Create wrapper based on trial type (pass normalization bounds)
  if (trial_type == "single_arm") {
    wrapper <- create_singlearm_wrapper_from_row(row, normalization_bounds = normalization_bounds, verbose = verbose)
  } else if (trial_type == "multi_arm") {
    wrapper <- create_multiarm_wrapper_from_row(row, normalization_bounds = normalization_bounds, verbose = verbose)
  } else if (trial_type == "hybrid") {
    wrapper <- create_hybrid_wrapper_from_row(row, normalization_bounds = normalization_bounds, verbose = verbose)
  } else {
    stop("Unknown trial_type: ", trial_type)
  }

  # Get fidelity_low early for constraint buffer scaling (from globals.yml)
  fidelity_low <- get_fidelity_from_globals()$levels["low"]

  # Extract optional conversion_min from CSV (default handled by get_hybrid_constraints)
  # P_conversion >= conversion_min ensures the design actually converts to BA phase
  conv_min_args <- list()
  if ("conversion_min" %in% names(row) && !is.na(row$conversion_min)) {
    conv_min_args$conversion_min <- as.numeric(row$conversion_min)
    if (verbose) {
      message("  Conversion constraint: P_conversion >= ", conv_min_args$conversion_min)
    }
  }

  # Get constraints (pass use_soft_constraints to exclude PET for weighted objectives)
  # Pass fidelity_reps to scale buffer with Monte Carlo variance
  # Use extended version to support single_arm, multi_arm, and hybrid trial types
  constraints <- do.call(get_constraints_extended, c(
    list(
      scenario_type,
      trial_type = trial_type,
      use_soft_constraints = use_soft_constraints,
      fidelity_reps = fidelity_low
    ),
    conv_min_args
  ))

  if (verbose && use_soft_constraints) {
    buffer_info <- attr(constraints, "buffer_value")
    if (!is.null(buffer_info) && buffer_info > 0) {
      message(sprintf("  Using soft constraints with %.1f%% buffer (scaled for %d reps)",
                      buffer_info * 100, fidelity_low))
    } else {
      message("  Using soft constraints (power/type1 only, PET via weighted objective)")
    }
  }

  # Get dimension scaling profile (environment variable override or default)
  scaling_profile <- Sys.getenv("BO_SCALING_PROFILE", "LITE")

  # Get stage transition function with constraints for metric-aware violation scoring
  stage_transition_fn <- get_stage_transition_fn(
    trial_type = trial_type,
    constraints = constraints,
    profile = scaling_profile
  )

  # =============================================================================
  # BO SETTINGS: USE globals.yml AS DEFAULT (WITH CSV OVERRIDES FOR TESTING)
  # =============================================================================
  # CSV columns budget_s1/s2/s3, n_init, batch_size can override globals.yml for

  # quick test runs. Production scenarios should NOT have these columns and will
  # use globals.yml values (300/200/150/60/3).
  # =============================================================================
  bo_settings <- get_bo_settings_from_globals()
  budget_s1 <- extract_optional_int(row, "budget_s1", bo_settings$budget_s1)
  budget_s2 <- extract_optional_int(row, "budget_s2", bo_settings$budget_s2)
  budget_s3 <- extract_optional_int(row, "budget_s3", bo_settings$budget_s3)
  n_init <- extract_optional_int(row, "n_init", bo_settings$n_init)
  batch_size <- extract_optional_int(row, "batch_size", bo_settings$batch_size)

  # =============================================================================
  # FIDELITY: ALWAYS USE globals.yml (SINGLE SOURCE OF TRUTH)
  # =============================================================================
  # CSV columns fidelity_low/med/high are IGNORED to prevent configuration drift.
  # All fidelity settings must come from globals.yml for consistency.
  # =============================================================================
  globals_fidelity <- get_fidelity_from_globals()
  # globals_fidelity$levels and $costs are named vectors: c(low=X, med=Y, high=Z)
  fidelity_levels <- globals_fidelity$levels
  fidelity_costs <- globals_fidelity$costs

  # Override fidelity_low for constraint buffer scaling (use globals value)
  fidelity_low <- fidelity_levels["low"]

  # Warn if CSV has fidelity columns (they will be ignored)
  if (any(c("fidelity_low", "fidelity_med", "fidelity_high") %in% names(row))) {
    csv_low <- extract_optional_int(row, "fidelity_low", NA)
    csv_med <- extract_optional_int(row, "fidelity_med", NA)
    csv_high <- extract_optional_int(row, "fidelity_high", NA)
    if (!is.na(csv_low) || !is.na(csv_med) || !is.na(csv_high)) {
      message("  NOTE: CSV fidelity columns IGNORED - using globals.yml: ",
              fidelity_levels["low"], "/", fidelity_levels["med"], "/", fidelity_levels["high"])
    }
  }

  # Use verify_fidelity from globals.yml (with CSV override option)
  verify_fidelity <- extract_optional_char(row, "verify_fidelity", globals_fidelity$verify_fidelity)
  verify_fidelity <- match.arg(verify_fidelity, c("low", "med", "high"))

  seed <- extract_optional_int(row, "seed", 2025)

  use_adaptive_bounds <- extract_optional_logical(row, "use_adaptive_bounds", TRUE)

  # Extract base_scenario_id (for pairing across stopping structures)
  # Used to identify related scenarios (e.g., futility_only and bidirectional variants)
  base_scenario_id <- if ("base_scenario_id" %in% names(row) && !is.na(row$base_scenario_id) && nzchar(row$base_scenario_id)) {
    as.character(row$base_scenario_id)
  } else {
    scenario_id  # Default to scenario_id if not specified
  }

  # Metadata
  metadata <- list(
    scenario_id = scenario_id,
    base_scenario_id = base_scenario_id,
    description = extract_optional_char(row, "description", scenario_id),
    notes = extract_optional_char(row, "notes", ""),
    trial_type = trial_type,
    scenario_type = scenario_type,
    priority = extract_optional_int(row, "priority", 5)
  )

  # Extract fixed parameters (for dimensionality reduction)
  # These are parameters identified as low-importance and fixed at sensible values
  fixed_params <- bounds_progression$fixed %||% list()

  # Build scenario specification
  spec <- list(
    scenario_id = scenario_id,
    base_scenario_id = base_scenario_id,
    wrapper = wrapper,
    objective = objective,
    objective_weights = objective_weights,  # For weighted_EN_N: c(EN=w1, total_n=w2) (LEGACY)
    # New unified loss function weights (see scenario_configs.R compute_design_loss)
    w_N = w_N,                               # Weight on max sample size
    w_null = as.numeric(row$w_null %||% defaults$w_null %||% 0.5),  # Weight on EN(null)
    w_alt = as.numeric(row$w_alt %||% defaults$w_alt %||% 0.5),     # Weight on EN(alt)
    stopping_structure = stopping_structure, # "futility_only" or "bidirectional"
    disable_interim_eff_stop = disable_interim_eff_stop,  # Derived from stopping_structure
    use_soft_constraints = use_soft_constraints,  # TRUE = only power/type1 constraints
    constraints = constraints,
    bounds_stage1 = bounds_progression$stage1,
    bounds_stage2 = if (use_adaptive_bounds) NULL else bounds_progression$stage2,
    bounds_stage3 = if (use_adaptive_bounds) NULL else bounds_progression$stage3,
    fixed_params = fixed_params,  # Parameters fixed at predefined values (dim reduction)
    stage_transition_fn = if (use_adaptive_bounds) stage_transition_fn else NULL,
    budget_s1 = budget_s1,
    budget_s2 = budget_s2,
    budget_s3 = budget_s3,
    n_init = n_init,
    batch_size = batch_size,
    fidelity_levels = fidelity_levels,
    fidelity_costs = fidelity_costs,
    verify_fidelity = verify_fidelity,
    seed = seed,
    metadata = metadata,
    scenario_config = as.list(row)  # Raw CSV row for percentile capture during verification
  )

  # Validate specification
  validate_scenario_spec(spec, verbose = verbose)

  spec
}

#' Create single-arm wrapper from CSV row with validation
#'
#' @param row CSV row with scenario parameters
#' @param normalization_bounds Optional list with bounds_total_n_min/max, bounds_EN_min/max
#'   for proper weighted objective scaling
#' @param verbose Print progress messages
#'
create_singlearm_wrapper_from_row <- function(row, normalization_bounds = NULL, verbose = TRUE) {

  # Validate required columns
  required <- c("median_true", "weibull_shape", "hr_true")
  missing <- setdiff(required, names(row))
  if (length(missing) > 0) {
    stop("Missing required single-arm columns: ", paste(missing, collapse = ", "))
  }

  # Validate values
  median_true <- as.numeric(row$median_true)
  weibull_shape <- as.numeric(row$weibull_shape)
  hr_true <- as.numeric(row$hr_true)
  null_median <- if ("null_median" %in% names(row)) as.numeric(row$null_median) else NA

  if (is.na(median_true) || median_true <= 0) {
    stop("median_true must be > 0")
  }
  if (is.na(weibull_shape) || weibull_shape <= 0) {
    stop("weibull_shape must be > 0")
  }
  if (is.na(hr_true) || hr_true <= 0 || hr_true >= 1) {
    warning("hr_true = ", hr_true, " is unusual (typically 0 < hr < 1)")
  }

  # === CLINICAL SANITY CHECKS ===

  # Check 1: Alternative should have LONGER survival (higher median) than null
  if (!is.na(null_median) && median_true < null_median) {
    warning("\n",
            "  ⚠️  CLINICAL WARNING: median_true (", median_true, ") < null_median (", null_median, ")\n",
            "      This implies treatment WORSENS survival. Did you swap the values?\n",
            "      Expected: median_true (alternative) > null_median for beneficial treatment")
  }

  # Check 2: HR should approximately match null_median / median_true ratio
  if (!is.na(null_median) && median_true > 0) {
    implied_hr <- null_median / median_true
    hr_diff <- abs(hr_true - implied_hr) / implied_hr
    if (hr_diff > 0.15) {  # More than 15% difference
      warning("\n",
              "  ⚠️  HR CONSISTENCY WARNING:\n",
              "      Specified hr_true = ", round(hr_true, 3), "\n",
              "      Implied HR (null_median/median_true) = ", round(implied_hr, 3), "\n",
              "      These differ by ", round(hr_diff * 100, 1), "%. Verify configuration.")
    }
  }

  # Check 3: Warn about weak effect sizes that may need larger sample sizes
  if (hr_true > 0.75) {
    warning("\n",
            "  ⚠️  WEAK EFFECT SIZE WARNING: HR = ", hr_true, " (> 0.75)\n",
            "      This weak effect may require larger sample sizes (total_n > 100)\n",
            "      to achieve 80% power. Consider widening total_n bounds.")
  }

  # Create wrapper (pass normalization bounds for weighted objective scaling)
  wrapper <- create_singlearm_wrapper_simple(row, normalization_bounds = normalization_bounds)

  if (verbose) {
    cat("      Trial: Single-arm vs historical control\n")
    cat("      Median (alt):", median_true, "months\n")
    if (!is.na(null_median)) cat("      Median (null):", null_median, "months\n")
    cat("      HR (true):", hr_true, "\n")
  }

  wrapper
}

#' Create multi-arm wrapper from CSV row with validation
#'
#' @param row CSV row with scenario parameters
#' @param normalization_bounds Optional list with bounds_total_n_min/max, bounds_EN_min/max
#'   for proper weighted objective scaling
#' @param verbose Print progress messages
#'
create_multiarm_wrapper_from_row <- function(row, normalization_bounds = NULL, verbose = TRUE) {

  # Validate required columns
  required <- c("ref_arm_name", "exp_arm_name", "ref_median", "exp_median",
                "weibull_shape", "hr_true")
  missing <- setdiff(required, names(row))
  if (length(missing) > 0) {
    stop("Missing required multi-arm columns: ", paste(missing, collapse = ", "))
  }

  # Validate values
  ref_arm_name <- as.character(row$ref_arm_name)
  exp_arm_name <- as.character(row$exp_arm_name)
  ref_median <- as.numeric(row$ref_median)
  exp_median <- as.numeric(row$exp_median)
  weibull_shape <- as.numeric(row$weibull_shape)
  hr_true <- as.numeric(row$hr_true)

  if (ref_arm_name == exp_arm_name) {
    stop("ref_arm_name and exp_arm_name must be different")
  }
  if (is.na(ref_median) || ref_median <= 0) {
    stop("ref_median must be > 0")
  }
  if (is.na(exp_median) || exp_median <= 0) {
    stop("exp_median must be > 0")
  }
  if (is.na(weibull_shape) || weibull_shape <= 0) {
    stop("weibull_shape must be > 0")
  }
  if (is.na(hr_true) || hr_true <= 0 || hr_true >= 1) {
    warning("hr_true = ", hr_true, " is unusual (typically 0 < hr < 1)")
  }

  # === CLINICAL SANITY CHECKS ===

  # Check 1: Experimental arm should have LONGER survival (higher median)
  if (exp_median < ref_median) {
    warning("\n",
            "  ⚠️  CLINICAL WARNING: exp_median (", exp_median, ") < ref_median (", ref_median, ")\n",
            "      This implies experimental treatment WORSENS survival. Did you swap the values?\n",
            "      Expected: exp_median > ref_median for beneficial treatment")
  }

  # Check 2: HR should approximately match ref_median / exp_median ratio
  if (exp_median > 0 && ref_median > 0) {
    implied_hr <- ref_median / exp_median
    hr_diff <- abs(hr_true - implied_hr) / implied_hr
    if (hr_diff > 0.15) {  # More than 15% difference
      warning("\n",
              "  ⚠️  HR CONSISTENCY WARNING:\n",
              "      Specified hr_true = ", round(hr_true, 3), "\n",
              "      Implied HR (ref_median/exp_median) = ", round(implied_hr, 3), "\n",
              "      These differ by ", round(hr_diff * 100, 1), "%. Verify configuration.")
    }
  }

  # Check 3: Warn about weak effect sizes
  if (hr_true > 0.75) {
    warning("\n",
            "  ⚠️  WEAK EFFECT SIZE WARNING: HR = ", hr_true, " (> 0.75)\n",
            "      This weak effect may require larger sample sizes (total_n > 120)\n",
            "      to achieve 80% power. Consider widening total_n bounds.")
  }

  # Create wrapper (pass normalization bounds for weighted objective scaling)
  wrapper <- create_multiarm_wrapper_simple(row, normalization_bounds = normalization_bounds)

  if (verbose) {
    cat("      Trial:", ref_arm_name, "vs", exp_arm_name, "\n")
    cat("      Medians:", ref_median, "vs", exp_median, "months\n")
    cat("      HR (true):", hr_true, "\n")
  }

  wrapper
}

#' Create hybrid (SA→BA) wrapper from CSV row
#'
#' Creates a wrapper for hybrid trials that start with single-arm monitoring
#' against historical control and can convert to between-arm comparison.
#'
#' @param row CSV row with scenario parameters
#' @param normalization_bounds Optional list with bounds_total_n_min/max, bounds_EN_min/max
#'   for proper weighted objective scaling
#' @param verbose Print progress messages
#'
create_hybrid_wrapper_from_row <- function(row, normalization_bounds = NULL, verbose = TRUE) {

  # Validate required columns for hybrid mode
  # Hybrid requires both SA (vs historical) and BA (vs reference) parameters
  required <- c("ref_arm_name", "exp_arm_name", "ref_median", "exp_median",
                "historical_median", "weibull_shape")
  missing <- setdiff(required, names(row))
  if (length(missing) > 0) {
    stop("Missing required columns for hybrid wrapper: ",
         paste(missing, collapse = ", "),
         "\nHybrid mode requires: ", paste(required, collapse = ", "))
  }

  # Extract parameters for validation
  ref_arm_name <- as.character(row$ref_arm_name)
  exp_arm_name <- as.character(row$exp_arm_name)
  ref_median <- as.numeric(row$ref_median)
  exp_median <- as.numeric(row$exp_median)
  historical_median <- as.numeric(row$historical_median)
  weibull_shape <- as.numeric(row$weibull_shape)

  # Compute true hazard ratios for logging
  hr_exp_vs_hist <- historical_median / exp_median
  hr_exp_vs_ref <- ref_median / exp_median

  # Validate parameters
  if (is.na(ref_median) || ref_median <= 0) {
    stop("ref_median must be a positive number")
  }
  if (is.na(exp_median) || exp_median <= 0) {
    stop("exp_median must be a positive number")
  }
  if (is.na(historical_median) || historical_median <= 0) {
    stop("historical_median must be a positive number")
  }
  if (is.na(weibull_shape) || weibull_shape <= 0) {
    stop("weibull_shape must be a positive number")
  }

  # Create wrapper (pass normalization bounds for weighted objective scaling)
  wrapper <- create_hybrid_wrapper_simple(row, normalization_bounds = normalization_bounds)

  if (verbose) {
    cat("      Trial:", exp_arm_name, "vs", ref_arm_name, "(Hybrid SA→BA)\n")
    cat("      Historical median:", historical_median, "months\n")
    cat("      Ref median:", ref_median, "months\n")
    cat("      Exp median:", exp_median, "months\n")
    cat("      HR (exp vs hist):", round(hr_exp_vs_hist, 3), "\n")
    cat("      HR (exp vs ref):", round(hr_exp_vs_ref, 3), "\n")
  }

  wrapper
}

#' Validate scenario specification
#'
validate_scenario_spec <- function(spec, verbose = TRUE) {

  # Check budgets
  if (spec$budget_s1 < 10) {
    warning("budget_s1 = ", spec$budget_s1, " may be too small for GP fitting")
  }
  if (spec$budget_s2 < 10) {
    warning("budget_s2 = ", spec$budget_s2, " may be too small for GP fitting")
  }
  if (spec$budget_s3 < 10) {
    warning("budget_s3 = ", spec$budget_s3, " may be too small for GP fitting")
  }

  # Check n_init vs dimensionality
  n_params <- length(spec$bounds_stage1)
  if (spec$n_init < n_params + 1) {
    warning(sprintf("n_init = %d may be too small for %dD parameter space (need >= %d)",
                    spec$n_init, n_params, n_params + 1))
  }

  # Check fidelity ordering
  if (spec$fidelity_levels["low"] >= spec$fidelity_levels["med"] ||
      spec$fidelity_levels["med"] >= spec$fidelity_levels["high"]) {
    stop("Fidelity levels must be strictly increasing: low < med < high")
  }

  if (verbose) {
    cat("      Budgets: S1=", spec$budget_s1, ", S2=", spec$budget_s2,
        ", S3=", spec$budget_s3, "\n", sep = "")
    cat("      Fidelity: low=", spec$fidelity_levels["low"],
        ", med=", spec$fidelity_levels["med"],
        ", high=", spec$fidelity_levels["high"], "\n", sep = "")
  }

  invisible(TRUE)
}

#' Helper: Extract optional integer column
#'
extract_optional_int <- function(row, col_name, default) {
  if (col_name %in% names(row) && !is.na(row[[col_name]])) {
    as.integer(row[[col_name]])
  } else {
    default
  }
}

#' Helper: Extract optional character column
#'
extract_optional_char <- function(row, col_name, default) {
  if (col_name %in% names(row) && !is.na(row[[col_name]])) {
    as.character(row[[col_name]])
  } else {
    default
  }
}

#' Helper: Extract optional logical column
#'
extract_optional_logical <- function(row, col_name, default) {
  if (col_name %in% names(row) && !is.na(row[[col_name]])) {
    as.logical(row[[col_name]])
  } else {
    default
  }
}

#' Helper: Extract optional numeric column
#'
extract_optional_numeric <- function(row, col_name, default) {
  if (col_name %in% names(row) && !is.na(row[[col_name]])) {
    as.numeric(row[[col_name]])
  } else {
    default
  }
}

#' Print scenario summary
#'
#' @param scenarios List of scenario specifications
#'
print_scenario_summary <- function(scenarios) {

  cat("\n")
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("  SCENARIO SUMMARY\n")
  cat("═══════════════════════════════════════════════════════════════\n\n")

  if (length(scenarios) == 0) {
    cat("  No scenarios loaded.\n\n")
    return(invisible(NULL))
  }

  summary_df <- data.frame(
    scenario_id = character(),
    trial_type = character(),
    scenario_type = character(),
    objective = character(),
    total_budget = integer(),
    description = character(),
    stringsAsFactors = FALSE
  )

  for (scenario_id in names(scenarios)) {
    spec <- scenarios[[scenario_id]]

    # Use bind_rows for consistency (tolerant to schema changes)
    summary_df <- dplyr::bind_rows(summary_df, data.frame(
      scenario_id = spec$scenario_id,
      trial_type = spec$metadata$trial_type,
      scenario_type = spec$metadata$scenario_type,
      objective = spec$objective,
      total_budget = spec$budget_s1 + spec$budget_s2 + spec$budget_s3,
      description = spec$metadata$description,
      stringsAsFactors = FALSE
    ))
  }

  print(summary_df, row.names = FALSE)

  cat("\n")
  cat("  Total scenarios:", nrow(summary_df), "\n")
  cat("  Total evaluations:", sum(summary_df$total_budget), "\n\n")

  invisible(summary_df)
}
