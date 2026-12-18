#' hybrid_warmstart_from_multiarm.R
#' Create hybrid trial initial designs from multiarm calibration results
#'
#' This enables warm-starting hybrid BO calibration using knowledge from
#' multiarm trials, which share the between-arm (BA) comparison structure.

library(tidyverse)

#' Map multiarm best design to hybrid parameter space
#'
#' @param multiarm_design Named list or row with multiarm parameters
#' @param sa_defaults Optional list overriding SA phase defaults
#' @param conversion_grid Grid of pp_go/pp_nogo values to explore
#' @return Data frame of hybrid initial designs
#'
map_multiarm_to_hybrid <- function(multiarm_design,
                                    sa_defaults = NULL,
                                    conversion_grid = NULL) {

  # Extract multiarm BA parameters
  eff_ba <- multiarm_design$eff %||% 0.975
  fut_ba <- multiarm_design$fut %||% 0.10
  total_n <- multiarm_design$total_n %||% 100

  # Map to per-arm max N (assuming 1:1 allocation)
  nmax_ba <- round(total_n / 2)

  # SA phase defaults (heuristics based on BA parameters)
  sa <- list(
    eff_sa = min(0.95, eff_ba * 0.98),  # Slightly less stringent
    fut_sa = min(0.25, fut_ba * 1.5),    # More lenient for SA
    nmax_sa = round(nmax_ba * 0.5)       # SA phase smaller
  )

  # Override with user-provided SA defaults
  if (!is.null(sa_defaults)) {
    sa <- modifyList(sa, sa_defaults)
  }

  # Default conversion grid (explore multiple thresholds)
  if (is.null(conversion_grid)) {
    conversion_grid <- expand.grid(
      pp_go = c(0.55, 0.65, 0.75, 0.85),
      pp_nogo = c(0.20, 0.30)
    )
  }

  # Create hybrid designs by combining BA params + SA defaults + conversion grid
  hybrid_designs <- conversion_grid %>%
    mutate(
      eff_ba = eff_ba,
      fut_ba = fut_ba,
      nmax_ba = nmax_ba,
      eff_sa = sa$eff_sa,
      fut_sa = sa$fut_sa,
      nmax_sa = sa$nmax_sa,
      source = "multiarm_warmstart"
    )

  hybrid_designs
}

#' Create initial_history for hybrid BO from multiarm results
#'
#' This function:
#' 1. Reads multiarm calibration results
#' 2. Maps feasible designs to hybrid parameter space
#' 3. Creates a grid varying conversion thresholds
#' 4. Returns a data frame suitable for bo_calibrate(initial_history=...)
#'
#' @param multiarm_results_path Path to multiarm warmstart_result.rds or best_design.csv
#' @param hybrid_wrapper Hybrid simulator wrapper function
#' @param hybrid_bounds Hybrid parameter bounds
#' @param n_designs Number of initial designs to generate
#' @param fidelity Fidelity level for evaluating initial designs
#' @param seed Random seed
#' @param evaluate Whether to actually evaluate designs (TRUE) or just return parameters
#'
#' @return Data frame with columns matching hybrid_bounds + metrics
#'
create_hybrid_init_from_multiarm <- function(multiarm_results_path,
                                              hybrid_wrapper = NULL,
                                              hybrid_bounds = NULL,
                                              n_designs = 20,
                                              fidelity = "low",
                                              seed = 2024,
                                              evaluate = FALSE) {

  # Load multiarm results
  if (grepl("\\.rds$", multiarm_results_path)) {
    multiarm_fit <- readRDS(multiarm_results_path)

    # Extract feasible designs from history
    if (!is.null(multiarm_fit$history)) {
      feasible <- multiarm_fit$history[multiarm_fit$history$feasible == TRUE, ]
    } else if (!is.null(multiarm_fit$evaluations)) {
      feasible <- multiarm_fit$evaluations[multiarm_fit$evaluations$feasible == TRUE, ]
    } else {
      stop("Could not find feasible designs in multiarm results")
    }

  } else if (grepl("\\.csv$", multiarm_results_path)) {
    feasible <- read.csv(multiarm_results_path)
  } else {
    stop("Unsupported file format. Use .rds or .csv")
  }

  if (nrow(feasible) == 0) {
    warning("No feasible multiarm designs found. Using default initialization.")
    return(NULL)
  }

  message(sprintf("Found %d feasible multiarm designs", nrow(feasible)))

  # Select diverse subset of multiarm designs
  n_multiarm <- min(5, nrow(feasible))

  # Prioritize by objective (best first) and diversity
  feasible <- feasible[order(feasible$EN_alt %||% feasible$objective), ]
  selected_multiarm <- feasible[seq_len(n_multiarm), ]

  # Map each multiarm design to hybrid space with conversion grid
  hybrid_init <- bind_rows(lapply(seq_len(nrow(selected_multiarm)), function(i) {
    map_multiarm_to_hybrid(selected_multiarm[i, ])
  }))

  # Deduplicate and limit to n_designs
  hybrid_init <- hybrid_init %>%
    distinct(eff_sa, fut_sa, eff_ba, fut_ba, nmax_sa, nmax_ba, pp_go, pp_nogo,
             .keep_all = TRUE) %>%
    head(n_designs)

  message(sprintf("Created %d hybrid initial designs from multiarm", nrow(hybrid_init)))

  # Optionally evaluate designs
  if (evaluate && !is.null(hybrid_wrapper)) {
    message("Evaluating hybrid initial designs...")

    set.seed(seed)

    evaluated <- bind_rows(lapply(seq_len(nrow(hybrid_init)), function(i) {
      theta <- as.list(hybrid_init[i, ])

      # Run simulation
      result <- tryCatch({
        hybrid_wrapper(theta, fidelity = fidelity, seed = seed + i)
      }, error = function(e) {
        warning(sprintf("Design %d failed: %s", i, e$message))
        list(power = NA, type1 = NA, EN_alt = NA, EN_null = NA)
      })

      # Combine theta + results
      cbind(
        hybrid_init[i, ],
        data.frame(
          power = result$power %||% NA,
          type1 = result$type1 %||% NA,
          EN_alt = result$EN_alt %||% NA,
          EN_null = result$EN_null %||% NA,
          P_conversion_alt = result$P_conversion_alt %||% NA,
          fidelity = fidelity,
          feasible = (!is.na(result$power) && result$power >= 0.80 &&
                       !is.na(result$type1) && result$type1 <= 0.10)
        )
      )
    }))

    return(evaluated)
  }

  hybrid_init
}

#' Convenience wrapper: Run hybrid calibration with multiarm warm-start
#'
#' @param multiarm_scenario Scenario ID from multiarm results (e.g., "doublet_triplet_gen_optimal")
#' @param multiarm_results_dir Directory containing multiarm results
#' @param hybrid_scenario_row Row from hybrid scenarios CSV
#' @param budget Total BO budget
#' @param ... Additional arguments to bo_calibrate
#'
#' @return bo_calibrate result object
#'
run_hybrid_with_multiarm_warmstart <- function(multiarm_scenario,
                                                multiarm_results_dir = "results/cohortB_multiarm_production",
                                                hybrid_scenario_row,
                                                budget = 100,
                                                ...) {

  # Load multiarm best design
  multiarm_path <- file.path(multiarm_results_dir,
                              paste0(multiarm_scenario, "_warmstart_result.rds"))

  if (!file.exists(multiarm_path)) {
    # Try CSV fallback
    multiarm_path <- file.path(multiarm_results_dir,
                                paste0(multiarm_scenario, "_best_design.csv"))
  }

  if (!file.exists(multiarm_path)) {
    stop(sprintf("Multiarm results not found: %s", multiarm_scenario))
  }

  # Create hybrid wrapper
  source("R/warmstart_wrappers.R")
  hybrid_wrapper <- create_hybrid_wrapper_simple(hybrid_scenario_row)

  # Define hybrid bounds
  hybrid_bounds <- list(
    eff_sa = c(0.70, 0.99),
    fut_sa = c(0.01, 0.25),
    eff_ba = c(0.80, 1.00),
    fut_ba = c(0.01, 0.15),
    nmax_sa = c(30, 100),
    nmax_ba = c(40, 150),
    pp_go = c(0.50, 0.90),
    pp_nogo = c(0.10, 0.40)
  )

  # Create initial designs from multiarm
  initial_history <- create_hybrid_init_from_multiarm(
    multiarm_results_path = multiarm_path,
    hybrid_wrapper = hybrid_wrapper,
    hybrid_bounds = hybrid_bounds,
    n_designs = 20,
    fidelity = "low",
    evaluate = TRUE
  )

  message(sprintf("\nWarm-starting hybrid with %d designs from multiarm\n",
                  nrow(initial_history)))

  # Run BO calibration with warm-start
  fit <- BATON::bo_calibrate(
    sim_fun = hybrid_wrapper,
    bounds = hybrid_bounds,
    objective = "EN_alt",
    constraints = list(
      power = c("ge", 0.80),
      type1 = c("le", 0.10)
    ),
    initial_history = initial_history,  # WARM-START HERE
    n_init = 0,  # Skip random init since we have warm-start
    budget = budget,
    ...
  )

  fit
}
