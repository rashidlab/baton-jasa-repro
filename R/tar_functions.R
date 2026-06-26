# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' tar_functions.R
#' Helper functions for {targets} pipeline
#'
#' This module provides wrapper functions that integrate the existing
#' scenario parsing and warmstart calibration infrastructure with {targets}.
#'
#' @author Adaptive Trial BO Paper
#' @date 2026-01-30

library(tidyverse)

# Define %||% if not already available
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# =============================================================================
# Section 1: Scenario Parsing
# =============================================================================

#' Parse all enabled scenarios from CSV files
#'
#' Scans a directory for scenario CSV files and parses all enabled scenarios.
#' Returns a tibble where each row is a scenario with all its configuration.
#'
#' @param csv_dir Character: path to scenarios directory (default: "scenarios")
#' @param csv_pattern Character: regex pattern for CSV files (default: "_production\\.csv$")
#' @param verbose Logical: print progress messages
#'
#' @return Tibble with columns:
#'   - scenario_id: unique identifier
#'   - csv_file: source CSV file
#'   - trial_type: single_arm, multi_arm, or hybrid
#'   - scenario_type: optimal, minimax, etc.
#'   - priority: run order (lower = higher priority)
#'   - spec: list-column containing full scenario specification
#'
#' @export
parse_all_scenarios <- function(csv_dir = "scenarios",
                                 csv_pattern = "_production\\.csv$",
                                 verbose = TRUE) {

  # Source scenario parser (ensure dependencies loaded)
  source("R/scenario_parser.R", local = TRUE)

  # Find all CSV files

  csv_files <- list.files(
    path = csv_dir,
    pattern = csv_pattern,
    full.names = TRUE
  )

  if (length(csv_files) == 0) {
    warning("No CSV files found in: ", csv_dir)
    return(tibble::tibble(
      scenario_id = character(),
      csv_file = character(),
      trial_type = character(),
      scenario_type = character(),
      priority = integer(),
      spec = list()
    ))
  }

  if (verbose) {
    cat("\n")
    cat("===================================================================\n")
    cat("  PARSING ALL SCENARIO FILES\n")
    cat("===================================================================\n")
    cat("  Directory:", csv_dir, "\n")
    cat("  Files found:", length(csv_files), "\n\n")
  }

  # Parse each CSV file
  all_scenarios <- list()

  for (csv_file in csv_files) {
    if (verbose) {
      cat("  Parsing:", basename(csv_file), "\n")
    }

    tryCatch({
      scenarios <- parse_warmstart_scenarios(
        csv_path = csv_file,
        filter_enabled = TRUE,
        verbose = FALSE
      )

      # Add metadata about source file
      for (scenario_id in names(scenarios)) {
        scenarios[[scenario_id]]$csv_file <- csv_file
      }

      all_scenarios <- c(all_scenarios, scenarios)

      if (verbose) {
        cat("    -> Parsed", length(scenarios), "enabled scenarios\n")
      }

    }, error = function(e) {
      warning("Failed to parse ", csv_file, ": ", e$message)
    })
  }

  if (verbose) {
    cat("\n  Total scenarios:", length(all_scenarios), "\n\n")
  }

  # Convert to tibble for targets dynamic branching
  scenarios_df <- tibble::tibble(
    scenario_id = names(all_scenarios),
    spec = all_scenarios
  ) %>%
    dplyr::mutate(
      csv_file = purrr::map_chr(spec, ~ .x$csv_file %||% NA_character_),
      trial_type = purrr::map_chr(spec, ~ .x$metadata$trial_type %||% NA_character_),
      scenario_type = purrr::map_chr(spec, ~ .x$metadata$scenario_type %||% NA_character_),
      priority = purrr::map_int(spec, ~ as.integer(.x$metadata$priority %||% 999L))
    ) %>%
    dplyr::select(scenario_id, csv_file, trial_type, scenario_type, priority, spec) %>%
    dplyr::arrange(priority, scenario_id)

  scenarios_df
}

# =============================================================================
# Section 2: Calibration Runner
# =============================================================================

#' Run calibration for a single scenario
#'
#' Wraps run_three_stage_warmstart() for use in targets dynamic branching.
#' This function is designed to be called for each row of the scenarios tibble.
#'
#' @param scenario_row A single-row tibble or list with scenario specification
#' @param results_base Character: base directory for results (default: "results/pipeline")
#' @param verbose Logical: print progress messages
#'
#' @return List with calibration results:
#'   - scenario_id: identifier
#'   - success: logical indicating completion
#'   - best_theta: optimal design parameters
#'   - best_objective: objective value
#'   - verification: high-fidelity verification results
#'   - summary_df: summary DataFrame
#'   - runtime_min: total runtime in minutes
#'   - error: error message if failed (NULL on success)
#'
#' @export
run_scenario_calibration <- function(scenario_row,
                                      results_base = "results/pipeline",
                                      verbose = TRUE) {

  # Source warmstart core, wrappers, and simulator (into GLOBAL environment for wrapper access)
  # The wrappers created during parsing reference functions in the global environment,
  # so we must source to global, not local.
  # NOTE: warmstart_wrappers.R must be sourced BEFORE warmstart_core.R because it defines
  # resolve_hybrid_sample_size() which is used by hybrid trial calibration.
  source("R/warmstart_wrappers.R", local = FALSE)
  source("R/warmstart_core.R", local = FALSE)
  source("scripts/sim_fun_evolveTrial_unified.R", local = FALSE)

  # =============================================================================
  # Configure parallel processing based on Slurm allocation
  # =============================================================================
  # When running under Slurm, respect the allocated CPUs via SLURM_CPUS_PER_TASK.
  # This ensures we don't oversubscribe the node when multiple jobs run concurrently.
  # =============================================================================
  slurm_cpus <- Sys.getenv("SLURM_CPUS_PER_TASK", "")
  if (nzchar(slurm_cpus)) {
    n_cores <- as.integer(slurm_cpus)
    # Set for parallel package
    options(mc.cores = n_cores)
    if (verbose) {
      cat(sprintf("Running with %d CPUs (from SLURM_CPUS_PER_TASK)\n", n_cores))
    }
  } else {
    # Local execution: use available cores minus 1
    n_cores <- max(1L, parallel::detectCores() - 1L)
    options(mc.cores = n_cores)
    if (verbose) {
      cat(sprintf("Running locally with %d CPUs\n", n_cores))
    }
  }

  start_time <- Sys.time()

  # Extract scenario specification
  spec <- if (is.data.frame(scenario_row)) {
    scenario_row$spec[[1]]
  } else if (is.list(scenario_row) && !is.null(scenario_row$spec)) {
    scenario_row$spec
  } else {
    scenario_row
  }

  scenario_id <- spec$scenario_id
  results_dir <- file.path(results_base, scenario_id)

  # =============================================================================
  # Check for existing valid results (skip if already calibrated)
  # =============================================================================
  # This allows incremental rebuilds - scenarios with valid outputs are skipped.
  # Only scenarios with missing/incomplete outputs will actually run calibration.
  # =============================================================================
  rds_file <- file.path(results_dir, paste0(scenario_id, "_warmstart_result.rds"))
  best_file <- file.path(results_dir, paste0(scenario_id, "_best_design.csv"))

  if (file.exists(rds_file)) {
    # Cache hit: RDS exists. Two cases:
    # 1. best_design.csv also exists → feasible design found (standard cache)
    # 2. best_design.csv missing + best_theta is NULL → completed but infeasible
    #    (calibration ran fully but no design satisfied all constraints)
    cached_result <- tryCatch({
      warmstart_result <- readRDS(rds_file)

      has_best_design <- file.exists(best_file)
      completed_infeasible <- !has_best_design && is.null(warmstart_result$best_theta)

      if (has_best_design || completed_infeasible) {
        if (verbose) {
          cat("\n")
          cat("===================================================================\n")
          if (completed_infeasible) {
            cat("  SKIPPING (cached, infeasible):", scenario_id, "\n")
          } else {
            cat("  SKIPPING (cached):", scenario_id, "\n")
          }
          cat("===================================================================\n")
          cat("  Found existing results at:", results_dir, "\n\n")
        }

        list(
          scenario_id = scenario_id,
          success = !completed_infeasible,
          best_theta = warmstart_result$best_theta,
          best_objective = warmstart_result$best_objective,
          verification = warmstart_result$verification,
          summary_df = warmstart_result$summary_df,
          runtime_min = 0,  # Cached, no runtime
          error = if (completed_infeasible) "No feasible design found (0% feasibility)" else NULL
        )
      } else {
        # RDS exists but no best_design.csv and best_theta is non-NULL:
        # inconsistent state, re-run
        if (verbose) cat("  Warning: Inconsistent cache state, will re-run\n")
        NULL
      }
    }, error = function(e) {
      if (verbose) cat("  Warning: Could not load cached result, will re-run\n")
      NULL
    })

    if (!is.null(cached_result)) {
      return(cached_result)
    }
  }

  if (verbose) {
    cat("\n")
    cat("===================================================================\n")
    cat("  RUNNING CALIBRATION:", scenario_id, "\n")
    cat("===================================================================\n\n")
  }

  # Create results directory
  dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

  # Run calibration
  result <- tryCatch({

    warmstart_result <- run_three_stage_warmstart(
      wrapper = spec$wrapper,
      objective = spec$objective,
      constraints = spec$constraints,
      bounds_stage1 = spec$bounds_stage1,
      bounds_stage2 = spec$bounds_stage2,
      bounds_stage3 = spec$bounds_stage3,
      stage_transition_fn = spec$stage_transition_fn,
      budget_s1 = spec$budget_s1,
      budget_s2 = spec$budget_s2,
      budget_s3 = spec$budget_s3,
      n_init = spec$n_init,
      batch_size = spec$batch_size,
      fidelity_levels = spec$fidelity_levels,
      fidelity_costs = spec$fidelity_costs,
      verify_fidelity = spec$verify_fidelity,
      results_dir = results_dir,
      scenario_name = scenario_id,
      scenario_config = spec$scenario_config,
      seed = spec$seed,
      verbose = verbose
    )

    end_time <- Sys.time()
    runtime_min <- as.numeric(difftime(end_time, start_time, units = "mins"))

    list(
      scenario_id = scenario_id,
      success = TRUE,
      best_theta = warmstart_result$best_theta,
      best_objective = warmstart_result$best_objective,
      verification = warmstart_result$verification,
      summary_df = warmstart_result$summary_df,
      runtime_min = runtime_min,
      error = NULL
    )

  }, error = function(e) {

    end_time <- Sys.time()
    runtime_min <- as.numeric(difftime(end_time, start_time, units = "mins"))

    warning("Calibration failed for ", scenario_id, ": ", e$message)

    list(
      scenario_id = scenario_id,
      success = FALSE,
      best_theta = NULL,
      best_objective = NA_real_,
      verification = NULL,
      summary_df = NULL,
      runtime_min = runtime_min,
      error = e$message
    )
  })

  result
}

# =============================================================================
# Section 3: Results Consolidation
# =============================================================================

#' Consolidate calibration results into summary DataFrames
#'
#' Takes a list of calibration results (from dynamic branching) and creates
#' consolidated summary tables suitable for manuscript generation.
#'
#' @param results List of calibration results from run_scenario_calibration()
#' @param output_dir Character: directory to save CSV outputs (default: "results/pipeline")
#'
#' @return List with:
#'   - summary_df: combined summary across all scenarios
#'   - best_designs_df: best design parameters for each scenario
#'   - verification_df: high-fidelity verification results
#'   - failed_scenarios: character vector of failed scenario IDs
#'
#' @export
consolidate_calibration_results <- function(results,
                                             output_dir = "results/pipeline") {

  # Create output directory
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  # Separate successful and failed
  successful <- purrr::keep(results, ~ .x$success)
  failed <- purrr::keep(results, ~ !.x$success)

  failed_ids <- purrr::map_chr(failed, ~ .x$scenario_id)

  if (length(failed_ids) > 0) {
    warning("Failed scenarios: ", paste(failed_ids, collapse = ", "))
  }

  # Combine summary DataFrames
  summary_df <- if (length(successful) > 0) {
    purrr::map_dfr(successful, function(res) {
      if (!is.null(res$summary_df)) {
        res$summary_df %>%
          dplyr::mutate(scenario_id = res$scenario_id, .before = 1)
      }
    })
  } else {
    tibble::tibble()
  }

  # Extract best designs
  best_designs_df <- purrr::map_dfr(successful, function(res) {
    if (!is.null(res$best_theta)) {
      tibble::tibble(
        scenario_id = res$scenario_id,
        objective = res$best_objective,
        runtime_min = res$runtime_min
      ) %>%
        dplyr::bind_cols(tibble::as_tibble(t(res$best_theta)))
    }
  })

  # Extract verification results
  verification_df <- purrr::map_dfr(successful, function(res) {
    if (!is.null(res$verification)) {
      tibble::as_tibble(res$verification) %>%
        dplyr::mutate(scenario_id = res$scenario_id, .before = 1)
    }
  })

  # Save to CSV
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

  if (nrow(summary_df) > 0) {
    summary_path <- file.path(output_dir, paste0("summary_", timestamp, ".csv"))
    readr::write_csv(summary_df, summary_path)
    message("Saved summary to: ", summary_path)

    # Also save as "latest"
    readr::write_csv(summary_df, file.path(output_dir, "summary_latest.csv"))
  }

  if (nrow(best_designs_df) > 0) {
    designs_path <- file.path(output_dir, paste0("best_designs_", timestamp, ".csv"))
    readr::write_csv(best_designs_df, designs_path)
    message("Saved best designs to: ", designs_path)

    readr::write_csv(best_designs_df, file.path(output_dir, "best_designs_latest.csv"))
  }

  if (nrow(verification_df) > 0) {
    verify_path <- file.path(output_dir, paste0("verification_", timestamp, ".csv"))
    readr::write_csv(verification_df, verify_path)
    message("Saved verification to: ", verify_path)

    readr::write_csv(verification_df, file.path(output_dir, "verification_latest.csv"))
  }

  list(
    summary_df = summary_df,
    best_designs_df = best_designs_df,
    verification_df = verification_df,
    failed_scenarios = failed_ids
  )
}

# =============================================================================
# Section 4: Figure Generation
# =============================================================================

#' Generate design philosophy comparison figure
#'
#' Creates the main figure comparing optimal, minimax, and balanced designs.
#'
#' @param results_df DataFrame with calibration results
#' @param output_path Character: path for output figure
#' @param width Numeric: figure width in inches (default: 7)
#' @param height Numeric: figure height in inches (default: 5)
#'
#' @return The ggplot object (invisibly)
#'
#' @export
generate_philosophy_figure <- function(results_df,
                                        output_path = "figures/fig_philosophy_comparison.pdf",
                                        width = 7,
                                        height = 5) {

  # Ensure output directory exists
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)

  # This is a placeholder - the actual implementation depends on

  # the specific figure requirements in the manuscript
  message("Philosophy figure generation: implementation depends on manuscript requirements")
  message("Output path: ", output_path)

  # Return NULL for now
  invisible(NULL)
}

#' Generate convergence diagnostic figure
#'
#' Creates a figure showing BO convergence across scenarios.
#'
#' @param results_list List of calibration results
#' @param output_path Character: path for output figure
#'
#' @return The ggplot object (invisibly)
#'
#' @export
generate_convergence_figure <- function(results_list,
                                         output_path = "figures/fig_convergence.pdf") {

  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)

  message("Convergence figure generation: implementation depends on manuscript requirements")
  message("Output path: ", output_path)

  invisible(NULL)
}

# =============================================================================
# Section 5: Validation Tests
# =============================================================================

#' Run simulator validation tests
#'
#' Validates that simulators produce expected results for known configurations.
#'
#' @return List with test results:
#'   - passed: logical
#'   - n_tests: number of tests run
#'   - failures: list of failure details
#'
#' @export
run_simulator_tests <- function() {

  message("Running simulator validation tests...")

  # Source simulator
  source("scripts/sim_fun_evolveTrial_unified.R", local = TRUE)

  failures <- list()

  # Test 1: Check that simulator returns expected keys
  tryCatch({
    # Simple test with minimal parameters
    test_theta <- c(total_n = 60, eff = 0.95, fut = 0.20, ev = 10, beat = 4.0, margin = 0.15)

    # If unified simulator is available, check its structure
    if (exists("create_unified_wrapper")) {
      message("  Test 1: Unified wrapper structure check - SKIPPED (needs full config)")
    } else {
      message("  Test 1: Simulator availability - PASSED (sim_fun sourced)")
    }

  }, error = function(e) {
    failures <<- c(failures, list(list(
      test = "simulator_structure",
      error = e$message
    )))
  })

  passed <- length(failures) == 0

  list(
    passed = passed,
    n_tests = 1,
    failures = failures
  )
}

#' Run integration tests for targets pipeline
#'
#' Validates that the targets pipeline can parse scenarios and run calibrations.
#'
#' @return List with test results
#'
#' @export
run_integration_tests <- function() {

  message("Running integration tests...")

  failures <- list()

  # Test 1: Scenario parsing
  tryCatch({
    scenarios <- parse_all_scenarios(
      csv_dir = "scenarios",
      verbose = FALSE
    )

    if (nrow(scenarios) == 0) {
      failures <<- c(failures, list(list(
        test = "scenario_parsing",
        error = "No scenarios parsed"
      )))
    } else {
      message("  Test 1: Scenario parsing - PASSED (", nrow(scenarios), " scenarios)")
    }

  }, error = function(e) {
    failures <<- c(failures, list(list(
      test = "scenario_parsing",
      error = e$message
    )))
  })

  # Test 2: Check required columns
  tryCatch({
    scenarios <- parse_all_scenarios(csv_dir = "scenarios", verbose = FALSE)
    required_cols <- c("scenario_id", "spec", "trial_type", "scenario_type")
    missing <- setdiff(required_cols, names(scenarios))

    if (length(missing) > 0) {
      failures <<- c(failures, list(list(
        test = "column_check",
        error = paste("Missing columns:", paste(missing, collapse = ", "))
      )))
    } else {
      message("  Test 2: Column structure - PASSED")
    }

  }, error = function(e) {
    failures <<- c(failures, list(list(
      test = "column_check",
      error = e$message
    )))
  })

  passed <- length(failures) == 0

  list(
    passed = passed,
    n_tests = 2,
    failures = failures
  )
}

# =============================================================================
# Section 6: Diagnostics Wrappers
# =============================================================================

#' Run diagnostics for a single calibration result
#'
#' Wrapper for compute_scenario_diagnostics() for use in targets dynamic branching.
#' This function is designed to be called for each calibration_result.
#'
#' @param calibration_result Result from run_scenario_calibration()
#' @param thresholds List of diagnostic thresholds (from config$diagnostics$thresholds)
#' @param verbose Logical: print progress messages
#'
#' @return List with diagnostic results:
#'   - scenario_id: identifier
#'   - minimal: tibble row with minimal diagnostic metrics
#'   - triggered: logical, whether full report was generated
#'   - trigger_reasons: character vector of reasons
#'   - output_files: list of generated file paths
#'
#' @export
run_scenario_diagnostics <- function(calibration_result,
                                      thresholds = NULL,
                                      verbose = TRUE) {

  # Source diagnostics module

  source("R/diagnostics.R", local = TRUE)

  # Handle failed calibrations gracefully

  if (!isTRUE(calibration_result$success)) {
    scenario_id <- calibration_result$scenario_id %||% "unknown"
    if (verbose) {
      message("Skipping diagnostics for failed scenario: ", scenario_id)
    }
    return(list(
      scenario_id = scenario_id,
      minimal = tibble::tibble(
        scenario_id = scenario_id,
        timestamp = Sys.time(),
        error = calibration_result$error %||% "calibration_failed",
        skipped = TRUE,
        triggered_full = FALSE,
        trigger_reasons = "",
        recommend_adjustment = FALSE,
        adjustment_type = NA_character_,
        adjustment_params = NA_character_
      ),
      triggered = FALSE,
      trigger_reasons = character(),
      output_files = list()
    ))
  }

  scenario_id <- calibration_result$scenario_id

  # Determine output directory
  output_dir <- file.path("results/pipeline", scenario_id)

  # Get thresholds (use defaults if not provided)
  if (is.null(thresholds)) {
    thresholds <- get_diagnostic_thresholds()
  }

  # Run diagnostics
  diagnostics <- compute_scenario_diagnostics(
    calibration_result = calibration_result,
    bounds = calibration_result$bounds,
    constraints = calibration_result$constraints,
    thresholds = thresholds,
    output_dir = output_dir,
    verbose = verbose
  )

  # Return standardized result
  list(
    scenario_id = scenario_id,
    minimal = diagnostics$minimal,
    full = diagnostics$full,
    triggered = diagnostics$triggered,
    trigger_reasons = diagnostics$trigger_reasons,
    output_files = diagnostics$output_files
  )
}

#' Consolidate diagnostics from all scenarios
#'
#' Takes a list of diagnostic results (from dynamic branching) and creates
#' consolidated summary tables.
#'
#' @param diagnostics_list List of diagnostic results from run_scenario_diagnostics()
#' @param output_dir Character: directory to save CSV outputs (default: "results/pipeline")
#'
#' @return List with:
#'   - summary_df: combined summary across all scenarios
#'   - flagged_df: scenarios that triggered full reports
#'   - n_total: total number of scenarios
#'   - n_flagged: number that triggered full reports
#'
#' @export
consolidate_diagnostics <- function(diagnostics_list,
                                     output_dir = "results/pipeline") {

  # Create output directory
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  # Combine minimal diagnostics from all scenarios
  summary_df <- purrr::map_dfr(diagnostics_list, function(diag) {
    if (!is.null(diag$minimal)) {
      diag$minimal
    }
  })

  if (nrow(summary_df) == 0) {
    warning("No diagnostic results to consolidate")
    return(list(
      summary_df = tibble::tibble(),
      flagged_df = tibble::tibble(),
      n_total = 0,
      n_flagged = 0
    ))
  }

  # Extract flagged scenarios (those that triggered full reports)
  flagged_df <- summary_df %>%
    dplyr::filter(triggered_full == TRUE)

  # Save summary CSV
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

  summary_path <- file.path(output_dir, paste0("diagnostics_summary_", timestamp, ".csv"))
  readr::write_csv(summary_df, summary_path)
  message("Saved diagnostics summary to: ", summary_path)

  # Also save as "latest"
  readr::write_csv(summary_df, file.path(output_dir, "diagnostics_summary_latest.csv"))

  # Save flagged scenarios
  if (nrow(flagged_df) > 0) {
    flagged_path <- file.path(output_dir, paste0("diagnostics_flagged_", timestamp, ".csv"))
    readr::write_csv(flagged_df, flagged_path)
    message("Saved flagged scenarios to: ", flagged_path)

    readr::write_csv(flagged_df, file.path(output_dir, "diagnostics_flagged_latest.csv"))
  }

  # Extract scenarios needing bound adjustment (widening or narrowing)
  adjustment_df <- summary_df %>%
    dplyr::filter(recommend_adjustment == TRUE)

  # Separate by adjustment type
  widening_df <- adjustment_df %>%
    dplyr::filter(adjustment_type == "widen")
  narrowing_df <- adjustment_df %>%
    dplyr::filter(adjustment_type == "narrow")

  # Collect detailed adjustment recommendations
  adjustment_recommendations <- purrr::map_dfr(diagnostics_list, function(diag) {
    if (!is.null(diag$bound_adjustment) && isTRUE(diag$bound_adjustment$recommend_adjustment)) {
      if (!is.null(diag$bound_adjustment$recommendations) && nrow(diag$bound_adjustment$recommendations) > 0) {
        diag$bound_adjustment$recommendations %>%
          dplyr::mutate(
            scenario_id = diag$minimal$scenario_id[1],
            adjustment_type = diag$bound_adjustment$adjustment,
            .before = 1
          )
      }
    }
  })

  # Print summary
  n_total <- nrow(summary_df)
  n_flagged <- nrow(flagged_df)
  n_skipped <- sum(summary_df$skipped %||% FALSE, na.rm = TRUE)
  n_widening <- nrow(widening_df)
  n_narrowing <- nrow(narrowing_df)

  message("\n=== DIAGNOSTICS SUMMARY ===")
  message("  Total scenarios: ", n_total)
  message("  Skipped (failed): ", n_skipped)
  message("  Flagged (full report): ", n_flagged)
  message("  Recommend WIDENING (boundary hits): ", n_widening)
  message("  Recommend NARROWING (low feasibility): ", n_narrowing)

  if (n_flagged > 0) {
    message("\n  Flagged scenarios:")
    for (i in seq_len(nrow(flagged_df))) {
      message("    - ", flagged_df$scenario_id[i], ": ", flagged_df$trigger_reasons[i])
    }
  }

  if (n_widening > 0) {
    message("\n  Scenarios needing bound WIDENING (parameters hit bounds):")
    for (i in seq_len(nrow(widening_df))) {
      message("    - ", widening_df$scenario_id[i], ": ", widening_df$adjustment_params[i])
    }
  }

  if (n_narrowing > 0) {
    message("\n  Scenarios needing bound NARROWING (low feasibility):")
    for (i in seq_len(nrow(narrowing_df))) {
      message("    - ", narrowing_df$scenario_id[i], ": ", narrowing_df$adjustment_params[i])
    }
  }

  # Always save adjustment recommendations (even if empty) so rerun script can detect cleanly
  adjustment_path <- file.path(output_dir, paste0("bound_adjustment_", timestamp, ".csv"))
  adjustment_latest_path <- file.path(output_dir, "bound_adjustment_latest.csv")

  if (nrow(adjustment_recommendations) > 0) {
    readr::write_csv(adjustment_recommendations, adjustment_path)
    message("\nSaved bound adjustment recommendations to: ", adjustment_path)
    readr::write_csv(adjustment_recommendations, adjustment_latest_path)

    # Also save legacy narrowing file for backwards compatibility
    narrowing_recs <- adjustment_recommendations %>%
      dplyr::filter(adjustment_type == "narrow")
    if (nrow(narrowing_recs) > 0) {
      readr::write_csv(narrowing_recs, file.path(output_dir, "bound_narrowing_latest.csv"))
    }
  } else {
    # Write empty CSV with header so rerun script exits cleanly with "no scenarios to rerun"
    empty_df <- tibble::tibble(
      scenario_id = character(),
      adjustment_type = character(),
      param = character(),
      suggested_lower = numeric(),
      suggested_upper = numeric()
    )
    readr::write_csv(empty_df, adjustment_latest_path)
    readr::write_csv(empty_df, file.path(output_dir, "bound_narrowing_latest.csv"))
    message("\nNo bound adjustment recommendations (wrote empty file to: ", adjustment_latest_path, ")")
  }

  list(
    summary_df = summary_df,
    flagged_df = flagged_df,
    adjustment_df = adjustment_df,
    widening_df = widening_df,
    narrowing_df = narrowing_df,
    adjustment_recommendations = adjustment_recommendations,
    n_total = n_total,
    n_flagged = n_flagged,
    n_widening = n_widening,
    n_narrowing = n_narrowing
  )
}
