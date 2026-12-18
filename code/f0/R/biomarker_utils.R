##############################################################################
# biomarker_utils.R
#
# Shared utility functions for the biomarker promotion simulation framework.
# Defines scenario parameters, sample size grid, the platform program constants, and
# helper functions for hazard conversion and constraint checking.
#
# Usage:
#   source("R/biomarker_utils.R")
##############################################################################

# --- the platform program Cohort B Clinical Parameters ---
ADAPT_PARAMS <- list(
  null_median          = 6.0,
  target_median        = 9.0,
  hr_target            = 0.67,
  weibull_shape        = 1.3,
  accrual_rate         = 2,

biomarker_prevalence = 0.30,
  interval_cutpoints   = c(0, 3, 6, 12, 24),
  max_follow_up        = 24,
  censor_min_time      = 18,
  censor_max_time      = 36
)

# --- Biomarker Effect Scenarios ---
# Each scenario defines median PFS (months) for B+ and B- subgroups,
# the implied hazard ratio for B+ vs all-comers null, and a display label.
#
# B- patients are UNAFFECTED by treatment: their median PFS stays at the
# null value (6.0 months) regardless of truth scenario. Only B+ patients
# benefit from the biomarker-targeted therapy. This is more realistic than
# the previous all-comers constraint (prev * median_B+ + (1-prev) * median_B-
# = 6.0) which artificially harmed B- patients under alternatives.
#
# Effective-arm scenarios: overall arm above null. These are needed to
# evaluate the RMST discrimination criterion's ability to reject
# non-discriminating biomarkers when the treatment works for everyone.
BIOMARKER_SCENARIOS <- list(
  # --- Original scenarios (B- fixed at null median) ---
  null      = list(median_b_pos = 6.0,  median_b_neg = 6.0,  hr_b_pos = 1.00,
                   label = "Null", all_comers_constrained = FALSE),
  weak      = list(median_b_pos = 7.5,  median_b_neg = 6.0,  hr_b_pos = 0.80,
                   label = "Weak", all_comers_constrained = FALSE),
  threshold = list(median_b_pos = 9.0,  median_b_neg = 6.0,  hr_b_pos = 0.67,
                   label = "Threshold", all_comers_constrained = FALSE),
  strong    = list(median_b_pos = 12.0, median_b_neg = 6.0,  hr_b_pos = 0.50,
                   label = "Strong", all_comers_constrained = FALSE),
  # --- Effective-arm scenarios (overall arm above null) ---
  effective_nondisc = list(median_b_pos = 9.0,  median_b_neg = 9.0,  hr_b_pos = 0.67,
                           label = "Effective (no disc)", all_comers_constrained = FALSE),
  effective_weak_disc = list(median_b_pos = 10.0, median_b_neg = 8.5,  hr_b_pos = 0.60,
                             label = "Effective (weak disc)", all_comers_constrained = FALSE)
)

# --- Sample Size Grid (Legacy) ---
# Retained for backward compatibility with existing results/figures.
# New simulations use N_TOTAL_GRID x PREVALENCE_GRID below.
SAMPLE_SIZE_GRID <- data.frame(
  n_b_pos = c(15, 25, 40, 60, 100),
  label   = c("Early subtrial", "Mature subtrial", "Full subtrial",
              "Pooled 2-3", "Platform aggregate"),
  stringsAsFactors = FALSE
)

# --- New Parametrization: (n_total, prevalence) ---
# Grid axes for updated simulation. Actual n_b_pos per rep is stochastic:
# rbinom(1, n_total, prevalence). This captures the real-world scenario
# where a trialist designs for total N but B+ yield depends on prevalence.

# Total arm sample size grid
# N=20 dropped: too small for reliable biomarker promotion (expected B+=3 at
# prev=0.15), and no the platform program/evolveTrial arms will ever be this small.
N_TOTAL_GRID <- c(40, 60, 80, 120)

# Biomarker prevalence grid
PREVALENCE_GRID <- c(0.15, 0.30, 0.50)

# --- Helper Functions ---

#' Convert median PFS to piecewise constant hazard rate vector
#'
#' Under an exponential model, the hazard is constant at log(2)/median.
#' This returns a vector of length n_intervals, each element equal to
#' log(2)/median_pfs, suitable for simulate_piecewise_exponential_data().
#'
#' @param median_pfs Median progression-free survival (months). Must be > 0.
#' @param n_intervals Number of intervals. Default 4 (matching ADAPT_PARAMS
#'   interval_cutpoints c(0,3,6,12,24) which has 4 intervals).
#' @return Numeric vector of length n_intervals.
median_to_hazard_vector <- function(median_pfs, n_intervals = 4L) {
  stopifnot(is.numeric(median_pfs), length(median_pfs) == 1L,
            median_pfs > 0,
            is.numeric(n_intervals), length(n_intervals) == 1L,
            n_intervals >= 1L)
  rep(log(2) / median_pfs, n_intervals)
}

#' Validate biomarker-stratified scenario preserves all-comers median
#'
#' Checks that the prevalence-weighted median across B+ and B- subgroups
#' is within tolerance of the target all-comers median (the platform program null = 6.0).
#'
#' @param median_b_pos Median PFS for biomarker-positive subgroup.
#' @param median_b_neg Median PFS for biomarker-negative subgroup.
#' @param prevalence Biomarker prevalence (proportion B+). Default 0.30.
#' @param target_all_comers Target all-comers median. Default 6.0.
#' @param tolerance Acceptable deviation in months. Default 0.2.
#' @return Named list with weighted_median, target, and pass (logical).
check_all_comers_constraint <- function(median_b_pos, median_b_neg,
                                        prevalence = 0.30,
                                        target_all_comers = 6.0,
                                        tolerance = 0.2) {
  stopifnot(is.numeric(median_b_pos), is.numeric(median_b_neg),
            is.numeric(prevalence), is.numeric(target_all_comers),
            is.numeric(tolerance),
            median_b_pos > 0, median_b_neg > 0,
            prevalence > 0, prevalence < 1,
            tolerance >= 0)

  weighted <- prevalence * median_b_pos + (1 - prevalence) * median_b_neg
  pass <- abs(weighted - target_all_comers) < tolerance

  list(weighted_median = weighted, target = target_all_comers, pass = pass)
}

#' Derive total N from target n_b+ and prevalence
#'
#' Given the desired number of biomarker-positive patients and the prevalence,
#' computes the total enrollment needed (ceiling to ensure integer).
#'
#' @param n_b_pos Target number of biomarker-positive patients.
#' @param prevalence Biomarker prevalence. Default 0.30.
#' @return Integer total sample size.
compute_n_total <- function(n_b_pos, prevalence = 0.30) {
  stopifnot(is.numeric(n_b_pos), length(n_b_pos) == 1L,
            n_b_pos > 0,
            is.numeric(prevalence), length(prevalence) == 1L,
            prevalence > 0, prevalence < 1)
  ceiling(n_b_pos / prevalence)
}

# --- PPoS Computation Defaults ---
# BATON-calibrated thresholds (2026-02-09, job 29947524).
# Optimized to minimize E_interims subject to FPR <= 0.10, TPR >= 0.80.
# Result: FPR=0.066, TPR=0.814, E_interims=4.598.
PPOS_DEFAULTS <- list(
  # Prior specification (weakly informative Gamma prior)
  prior_strength = 0.1,

  # PPoS computation parameters
  num_posterior_draws = 1000,
  final_success_posterior_prob = 0.90,  # P(median > threshold) for success

  # Three-zone decision thresholds (BATON-calibrated)
  theta_go      = 0.988,  # PPoS >= theta_go -> GO
  theta_consider = 0.556, # PPoS in [theta_consider, theta_go) -> CONSIDER
  theta_stop    = 0.124,  # PPoS < theta_stop -> NO-GO

  # Posterior futility parameters (BATON-calibrated)
  pi_stop       = 0.944   # P(median < null) > pi_stop -> NO-GO (belt-and-suspenders)
)

# --- Embedded UQ Grids ---

# Prior strengths for sensitivity analysis (U1: prior sensitivity)
# Three levels: very weak, default-matching, moderately informative
PRIOR_SENSITIVITY_GRID <- c(0.05, 0.10, 0.30)

# Biomarker misclassification error rates (U3: measurement error)
# Probability that a patient's true biomarker status is flipped
MISCLASS_ERROR_GRID <- c(0.00, 0.05, 0.10, 0.15)

# --- RMST Dual-Criterion Defaults ---
# Parameters for the RMST-based discrimination criterion.
# Not yet BATON-calibrated; initial values from empirical power analysis
# (see docs/plans/2026-02-28-rmst-mixture-ppos-framework.md Section 9).
RMST_DEFAULTS <- list(
  tau              = 12,     # restriction time (months)
  delta            = 0,      # minimum RMST discrimination B+ - B- (months)
  theta_disc       = 0.95,   # posterior threshold: P(RMST_B+ - RMST_B- > delta) >= theta_disc
  theta_floor_go   = 0.95,   # P(RMST_B+ > RMST_null) >= this -> floor GO
  theta_floor_stop = 0.10    # P(RMST_B+ > RMST_null) < this -> floor NO-GO
)

# Pre-computed RMST under null (exponential, median = 6, tau = 12):
# RMST_null = (1/lambda) * (1 - exp(-lambda * tau)) where lambda = log(2)/6
RMST_NULL <- (1 / (log(2) / ADAPT_PARAMS$null_median)) *
  (1 - exp(-(log(2) / ADAPT_PARAMS$null_median) * 12))

# --- Misspecification Scenario Constants ---
# Prior strength for prior-data conflict scenario (moderately informative).
# Default PPoS uses prior_strength = 0.1 (weakly informative).
# Prior conflict uses 0.5 (5x stronger), creating a scenario where the
# informative prior conflicts with the true null DGP.
PRIOR_CONFLICT_STRENGTH <- 0.5
