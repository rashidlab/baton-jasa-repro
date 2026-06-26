# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# sim_fun_binary.R
# Binary two-stage simulator for Simon design validation
#
# This simulator implements a two-stage binary response design matching
# Simon's (1989) optimal/minimax structure. Used to validate that BO
# recovers exact classical designs before extending to survival endpoints.
#
# Key features:
# - Binary endpoint (response/no response)
# - Two-stage design with futility stopping after stage 1
# - Exact binomial calculations (no simulation needed for OCs)
# - Monte Carlo option for variance estimation
#
# Author: ADAPT Design Consortium
# Date: 2025-11-28

library(stats)

# =============================================================================
# Main Simulator Function
# =============================================================================

#' Binary Two-Stage Trial Simulator
#'
#' Simulates a two-stage phase II trial with binary endpoint.
#' Compatible with Simon's (1989) optimal/minimax designs.
#'
#' @param theta Named vector with design parameters:
#'   - n1: Number of patients in stage 1
#'   - r1: Futility boundary (stop if X1 <= r1 responses in stage 1)
#'   - n_max: Total sample size (n1 + n2)
#'   - r: Final efficacy boundary (declare success if X1 + X2 > r)
#' @param p0 Null response rate (default 0.20)
#' @param p1 Alternative response rate (default 0.40)
#' @param fidelity Fidelity level for MC variance estimation: "low", "med", "high"
#' @param n_reps Number of MC replications for variance estimation (NULL = exact)
#' @param seed Random seed for reproducibility
#'
#' @return Named vector with:
#'   - power: P(reject H0 | p = p1)
#'   - type1: P(reject H0 | p = p0)
#'   - EN_null: E[N | p = p0]
#'   - EN_alt: E[N | p = p1]
#'   - PET_null: P(early termination | p = p0)
#'   - PET_alt: P(early termination | p = p1)
#'   - n1: Stage 1 sample size
#'   - n_max: Total sample size
#'   - r1: Stage 1 futility boundary
#'   - r: Final boundary
#'
#' @export
sim_fun_binary <- function(theta,
                           p0 = 0.20,
                           p1 = 0.40,
                           fidelity = "high",
                           n_reps = NULL,
                           seed = NULL) {

  # Extract parameters
  n1 <- as.integer(round(theta["n1"]))
  r1 <- as.integer(round(theta["r1"]))
  n_max <- as.integer(round(theta["n_max"]))
  r <- as.integer(round(theta["r"]))

  # Validate parameters
  if (n1 < 1 || n1 >= n_max) {
    return(c(power = NA, type1 = NA, EN_null = NA, EN_alt = NA,
             PET_null = NA, PET_alt = NA, n1 = n1, n_max = n_max, r1 = r1, r = r))
  }

  n2 <- n_max - n1

  # Calculate exact operating characteristics
  oc <- calculate_exact_oc(n1, n2, r1, r, p0, p1)

  # If MC variance estimation requested, run simulations
  if (!is.null(n_reps) || fidelity %in% c("low", "med", "high")) {
    if (!is.null(seed)) set.seed(seed)

    # Determine number of reps based on fidelity
    if (is.null(n_reps)) {
      n_reps <- switch(fidelity,
        low = 500,
        med = 2000,
        high = 5000,
        2000
      )
    }

    # Run MC simulations for variance estimation
    mc_results <- simulate_binary_mc(n1, n2, r1, r, p0, p1, n_reps)

    # Add variance attributes
    attr(oc, "var_power") <- mc_results$var_power
    attr(oc, "var_type1") <- mc_results$var_type1
    attr(oc, "var_EN_null") <- mc_results$var_EN_null
    attr(oc, "var_EN_alt") <- mc_results$var_EN_alt
    attr(oc, "n_reps") <- n_reps
  }

  return(oc)
}

# =============================================================================
# Exact Calculations
# =============================================================================

#' Calculate exact operating characteristics for two-stage design
#'
#' @param n1 Stage 1 sample size
#' @param n2 Stage 2 sample size
#' @param r1 Stage 1 futility boundary
#' @param r Final boundary
#' @param p0 Null response rate
#' @param p1 Alternative response rate
#'
#' @return Named vector of operating characteristics
calculate_exact_oc <- function(n1, n2, r1, r, p0, p1) {

  # P(early termination) = P(X1 <= r1)
  PET_null <- pbinom(r1, n1, p0)
  PET_alt <- pbinom(r1, n1, p1)

  # P(reject H0) = sum over x1 > r1 of P(X1 = x1) * P(X1 + X2 > r | X1 = x1)
  power <- 0
  type1 <- 0

  for (x1 in (r1 + 1):n1) {
    # Need X1 + X2 > r, so X2 > r - x1
    # P(X2 > r - x1) = 1 - P(X2 <= r - x1)
    p_reject_x2_alt <- 1 - pbinom(r - x1, n2, p1)
    p_reject_x2_null <- 1 - pbinom(r - x1, n2, p0)

    power <- power + dbinom(x1, n1, p1) * p_reject_x2_alt
    type1 <- type1 + dbinom(x1, n1, p0) * p_reject_x2_null
  }

  # E[N] = n1 * PET + n_max * (1 - PET)
  EN_null <- n1 * PET_null + (n1 + n2) * (1 - PET_null)
  EN_alt <- n1 * PET_alt + (n1 + n2) * (1 - PET_alt)

  c(
    power = power,
    type1 = type1,
    EN_null = EN_null,
    EN_alt = EN_alt,
    PET_null = PET_null,
    PET_alt = PET_alt,
    n1 = n1,
    n_max = n1 + n2,
    r1 = r1,
    r = r
  )
}

# =============================================================================
# Monte Carlo Simulation (for variance estimation)
# =============================================================================

#' Simulate binary two-stage trials via Monte Carlo
#'
#' @param n1 Stage 1 sample size
#' @param n2 Stage 2 sample size
#' @param r1 Stage 1 futility boundary
#' @param r Final boundary
#' @param p0 Null response rate
#' @param p1 Alternative response rate
#' @param n_reps Number of replications
#'
#' @return List with point estimates and variances
simulate_binary_mc <- function(n1, n2, r1, r, p0, p1, n_reps) {

  # Simulate under null
  x1_null <- rbinom(n_reps, n1, p0)
  continue_null <- x1_null > r1
  x2_null <- ifelse(continue_null, rbinom(n_reps, n2, p0), 0)
  reject_null <- continue_null & (x1_null + x2_null > r)
  N_null <- ifelse(continue_null, n1 + n2, n1)

  # Simulate under alternative
  x1_alt <- rbinom(n_reps, n1, p1)
  continue_alt <- x1_alt > r1
  x2_alt <- ifelse(continue_alt, rbinom(n_reps, n2, p1), 0)
  reject_alt <- continue_alt & (x1_alt + x2_alt > r)
  N_alt <- ifelse(continue_alt, n1 + n2, n1)

  list(
    power = mean(reject_alt),
    type1 = mean(reject_null),
    EN_null = mean(N_null),
    EN_alt = mean(N_alt),
    var_power = var(reject_alt) / n_reps,
    var_type1 = var(reject_null) / n_reps,
    var_EN_null = var(N_null) / n_reps,
    var_EN_alt = var(N_alt) / n_reps
  )
}

# =============================================================================
# BO-Compatible Wrapper
# =============================================================================

#' BO-compatible wrapper for binary two-stage simulator
#'
#' Maps continuous BO parameters to discrete design parameters.
#' This is the function that should be passed to bo_calibrate().
#'
#' @param theta Named vector with BO parameters:
#'   - eff: Efficacy probability threshold (0.9 - 0.999)
#'   - fut: Futility probability threshold (0.01 - 0.30)
#'   - n1: Stage 1 sample size (10 - 50)
#'   - n_max: Total sample size (30 - 100)
#' @param p0 Null response rate (default 0.20)
#' @param p1 Alternative response rate (default 0.40)
#' @param fidelity Fidelity level
#' @param seed Random seed
#'
#' @return Named vector compatible with bo_calibrate
#' @export
sim_fun_binary_bo <- function(theta,
                              p0 = 0.20,
                              p1 = 0.40,
                              fidelity = "high",
                              seed = NULL) {

  # Extract and round parameters (bo_calibrate passes theta as a list)
  n1 <- as.integer(round(theta[["n1"]]))
  n_max <- as.integer(round(theta[["n_max"]]))

  # Map probability thresholds to decision boundaries
  # eff: probability threshold for declaring efficacy
  # fut: probability threshold for declaring futility
  eff <- theta[["eff"]]
  fut <- theta[["fut"]]

  # Convert to Simon-style boundaries
  # r1: stop for futility if X1 <= r1 (where P(X1 <= r1 | p1) < fut)
  # r: declare efficacy if X1 + X2 > r (where P(X > r | p0) < 1 - eff)

  # Find r1: largest value such that P(X1 <= r1 | p1) < fut
  r1 <- qbinom(fut, n1, p1) - 1
  r1 <- max(0, min(r1, n1 - 1))

  # Find r: smallest value such that P(X > r | p0) < 1 - eff
  # Equivalently: P(X <= r | p0) > eff
  r <- qbinom(eff, n_max, p0)
  r <- max(r1 + 1, min(r, n_max - 1))

  # Create Simon-style parameter vector
  theta_simon <- c(n1 = n1, r1 = r1, n_max = n_max, r = r)

  # Run simulator
  oc <- sim_fun_binary(theta_simon, p0 = p0, p1 = p1, fidelity = fidelity, seed = seed)

  # Return BO-compatible format (use unname to avoid double names like power.power)
  result <- c(
    power = unname(oc["power"]),
    type1 = unname(oc["type1"]),
    EN = unname(oc["EN_null"]),  # Objective: minimize EN under null
    EN_null = unname(oc["EN_null"]),
    EN_alt = unname(oc["EN_alt"]),
    total_n = unname(oc["n_max"]),
    PET_null = unname(oc["PET_null"]),
    PET_alt = unname(oc["PET_alt"])
  )

  # Preserve variance attributes if present
  if (!is.null(attr(oc, "var_power"))) {
    attr(result, "var_power") <- attr(oc, "var_power")
    attr(result, "var_type1") <- attr(oc, "var_type1")
    attr(result, "var_EN") <- attr(oc, "var_EN_null")
  }

  result
}

# =============================================================================
# Simon Design Enumeration
# =============================================================================

#' Enumerate all valid Simon two-stage designs
#'
#' Finds optimal and minimax designs matching Simon (1989).
#' This can be compared against BO results for validation.
#'
#' @param p0 Null response rate
#' @param p1 Alternative response rate
#' @param alpha Type I error constraint
#' @param beta Type II error constraint (1 - power)
#' @param n_max_limit Maximum sample size to consider
#'
#' @return Data frame of all feasible designs with OCs
#' @export
enumerate_simon_designs <- function(p0 = 0.20,
                                     p1 = 0.40,
                                     alpha = 0.10,
                                     beta = 0.20,
                                     n_max_limit = 100) {

  designs <- data.frame()

  for (n_max in 10:n_max_limit) {
    for (n1 in 5:(n_max - 5)) {
      n2 <- n_max - n1
      for (r1 in 0:(n1 - 1)) {
        for (r in (r1 + 1):(n_max - 1)) {

          # Calculate exact OCs
          oc <- calculate_exact_oc(n1, n2, r1, r, p0, p1)

          # Check constraints
          if (oc["type1"] <= alpha && oc["power"] >= (1 - beta)) {
            designs <- rbind(designs, data.frame(
              n1 = n1,
              n2 = n2,
              n_max = n_max,
              r1 = r1,
              r = r,
              power = oc["power"],
              type1 = oc["type1"],
              EN_null = oc["EN_null"],
              EN_alt = oc["EN_alt"],
              PET_null = oc["PET_null"],
              PET_alt = oc["PET_alt"]
            ))
          }
        }
      }
    }
  }

  if (nrow(designs) == 0) {
    warning("No feasible designs found")
    return(designs)
  }

  # Find optimal (min EN_null) and minimax (min n_max)
  optimal_idx <- which.min(designs$EN_null)
  minimax_idx <- which.min(designs$n_max)

  designs$design_type <- "admissible"
  designs$design_type[optimal_idx] <- "optimal"
  designs$design_type[minimax_idx] <- "minimax"

  designs
}

#' Get Simon optimal and minimax designs (wrapper for clinfun::ph2simon)
#'
#' @param p0 Null response rate
#' @param p1 Alternative response rate
#' @param alpha Type I error constraint
#' @param beta Type II error constraint
#'
#' @return List with optimal and minimax designs (as named lists with consistent column names)
#' @export
get_simon_designs <- function(p0 = 0.20,
                               p1 = 0.40,
                               alpha = 0.10,
                               beta = 0.20) {

  # Helper to convert clinfun row to named list with consistent names
  normalize_simon_row <- function(row) {
    list(
      r1 = as.numeric(row["r1"]),
      n1 = as.numeric(row["n1"]),
      r = as.numeric(row["r"]),
      n = as.numeric(row["n"]),
      n_max = as.numeric(row["n"]),
      EN_null = as.numeric(row["EN(p0)"]),
      `EN(p0)` = as.numeric(row["EN(p0)"]),
      PET_null = as.numeric(row["PET(p0)"]),
      `PET(p0)` = as.numeric(row["PET(p0)"])
    )
  }

  # Try using clinfun if available
  if (requireNamespace("clinfun", quietly = TRUE)) {
    simon <- clinfun::ph2simon(p0, p1, alpha, beta)
    # NOTE: ph2simon()$out rows are sorted by n (ascending).
    # Row 1 is minimax (min n), NOT optimal (min EN).
    # Use which.min() to identify the correct rows.
    opt_idx <- which.min(simon$out[, "EN(p0)"])
    mm_idx <- which.min(simon$out[, "n"])
    return(list(
      optimal = normalize_simon_row(simon$out[opt_idx, ]),
      minimax = normalize_simon_row(simon$out[mm_idx, ]),
      full = simon$out
    ))
  }

  # Fallback to our enumeration
  designs <- enumerate_simon_designs(p0, p1, alpha, beta)

  optimal <- designs[designs$design_type == "optimal", ]
  minimax <- designs[designs$design_type == "minimax", ]

  list(
    optimal = as.list(optimal[1, ]),
    minimax = as.list(minimax[1, ]),
    full = designs
  )
}

# =============================================================================
# Utility Functions
# =============================================================================

#' Create bounds for BO calibration of binary designs
#'
#' @param n1_range Range for stage 1 sample size
#' @param n_max_range Range for total sample size
#' @param eff_range Range for efficacy threshold
#' @param fut_range Range for futility threshold
#'
#' @return Named list of bounds for bo_calibrate
#' @export
create_binary_bounds <- function(n1_range = c(10, 50),
                                  n_max_range = c(30, 100),
                                  eff_range = c(0.85, 0.999),  # Lowered from 0.90 to reach Simon optimal r=7
                                  fut_range = c(0.01, 0.30)) {
  list(
    n1 = n1_range,
    n_max = n_max_range,
    eff = eff_range,
    fut = fut_range
  )
}

#' Create constraints for BO calibration matching Simon
#'
#' @param power_min Minimum power (default 0.80)
#' @param type1_max Maximum type I error (default 0.10)
#'
#' @return Named list of constraints for bo_calibrate
#' @export
create_binary_constraints <- function(power_min = 0.80,
                                       type1_max = 0.10) {
  list(
    power = c("ge", power_min),
    type1 = c("le", type1_max)
  )
}

# =============================================================================
# Test Function
# =============================================================================

#' Test the binary simulator against Simon's designs
#'
#' @param p0 Null response rate
#' @param p1 Alternative response rate
#'
#' @return Comparison data frame
#' @export
test_binary_simulator <- function(p0 = 0.20, p1 = 0.40) {

  cat("Testing binary two-stage simulator...\n")
  cat(sprintf("p0 = %.2f, p1 = %.2f\n\n", p0, p1))

  # Get Simon designs
  simon <- get_simon_designs(p0, p1, alpha = 0.10, beta = 0.20)

  cat("Simon Optimal Design:\n")
  print(simon$optimal)

  cat("\nSimon Minimax Design:\n")
  print(simon$minimax)

  # Test our simulator on Simon optimal
  if (length(simon$optimal) > 0) {
    theta_opt <- c(
      n1 = simon$optimal$n1,
      r1 = simon$optimal$r1,
      n_max = simon$optimal$n_max,
      r = simon$optimal$r
    )

    oc_opt <- sim_fun_binary(theta_opt, p0, p1)
    cat("\nOur simulator on Simon optimal:\n")
    print(oc_opt)

    cat("\nDifferences (should be ~0):\n")
    cat(sprintf("  Power diff: %.6f\n", oc_opt["power"] - simon$optimal$power))
    cat(sprintf("  Type I diff: %.6f\n", oc_opt["type1"] - simon$optimal$type1))
    cat(sprintf("  EN_null diff: %.6f\n", oc_opt["EN_null"] - simon$optimal$EN_null))
  }

  invisible(list(simon = simon, oc = oc_opt))
}

# Run test if executed directly
if (sys.nframe() == 0) {
  test_binary_simulator()
}
