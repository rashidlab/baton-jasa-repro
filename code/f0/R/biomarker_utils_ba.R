##############################################################################
# biomarker_utils_ba.R
#
# Shared constants and scenarios for the between-arm (BA) biomarker promotion
# framework. Defines interaction-test scenarios, simulation grid, and priors.
#
# The BA phase tests treatment x biomarker interaction via a Cox PH model:
#   log(h_ij) = beta_0 + beta_trt * trt_i + beta_bio * bio_j + beta_int * (trt_i * bio_j)
# Promotion: P(beta_int < 0 | data, projected to full enrollment) > theta_go
#
# Under H0 (no interaction), the treatment effect is identical for B+ and B-.
# Under H1, B+ gets an extra benefit (beta_int < 0), with the constraint that
# the prevalence-weighted experimental arm median is preserved at ~9.0 months.
#
# Dependencies:
#   - R/biomarker_utils.R (ADAPT_PARAMS, median_to_hazard_vector)
#
# Usage:
#   source("R/biomarker_utils_ba.R")
##############################################################################

source("R/biomarker_utils.R")

# --- the platform program Cohort B Between-Arm Parameters ---
# Reference arm: doublet (both subgroups share same median)
# Experimental arm: triplet (subgroup medians differ under H1)
BA_ADAPT_PARAMS <- list(
  ref_median      = 6.0,   # Reference arm median PFS (months), both subgroups
  exp_median_all  = 9.0,   # Overall experimental arm median (weighted target)
  hr_overall      = 0.67,  # Overall HR (exp vs ref)
  weibull_shape   = 1.3,   # Retained for documentation; data is piecewise exponential

  accrual_rate    = 2,     # Patients per month (total, split 1:1 across arms)
  randomization_ratio = 0.5  # 1:1 randomization
)


# --- Between-Arm Interaction Scenarios ---
# Each scenario specifies median PFS for 4 cells: (ref/exp) x (B+/B-).
# Reference arm medians are equal across subgroups (no prognostic effect).
# Under H0 (null), experimental arm medians are also equal (no interaction).
# Under H1, B+ gets extra benefit, B- gets less, subject to the constraint:
#   prevalence * exp_median_bpos + (1 - prevalence) * exp_median_bneg ~= 9.0
# This preserves the overall experimental arm median at the the platform program target.
BA_SCENARIOS <- list(
  null = list(
    ref_median_bpos = 6.0, ref_median_bneg = 6.0,
    exp_median_bpos = 9.0, exp_median_bneg = 9.0,
    label = "Null (no interaction)"
  ),
  weak = list(
    ref_median_bpos = 6.0, ref_median_bneg = 6.0,
    exp_median_bpos = 10.5, exp_median_bneg = 8.4,
    label = "Weak interaction"
  ),
  strong = list(
    ref_median_bpos = 6.0, ref_median_bneg = 6.0,
    exp_median_bpos = 13.5, exp_median_bneg = 7.1,
    label = "Strong interaction"
  )
)


# --- Simulation Grid: (n_per_arm, prevalence) ---
# n_per_arm = total patients per treatment arm (both B+ and B-).
# Total trial N = 2 * n_per_arm. Actual B+ count per arm is stochastic:
# rbinom(1, n_per_arm, prevalence).
BA_N_PER_ARM_GRID <- c(40, 65, 100)
BA_PREVALENCE_GRID <- c(0.15, 0.30, 0.50)

# Full factorial grid as data.frame
BA_GRID <- expand.grid(
  n_per_arm  = BA_N_PER_ARM_GRID,
  prevalence = BA_PREVALENCE_GRID,
  stringsAsFactors = FALSE
)


# --- Interim Analysis Schedule ---
# Same 3-month intervals as SA framework.
BA_INTERIM_SCHEDULE <- list(
  interval_months   = 3,
  max_calendar_time = 72,
  interim_times     = seq(3, 72, by = 3)
)


# --- Prior Specification for Interaction Term ---
# N(0, prior_loghr_sd^2) prior on log-HR interaction coefficient (beta_int).
# prior_loghr_sd = 1.0 is weakly informative: allows HR from ~0.14 to ~7.4
# at 2 SD. This covers any plausible interaction magnitude.
BA_PRIOR_DEFAULTS <- list(
  prior_loghr_sd   = 1.0,
  theta_go         = 0.90,    # Placeholder; will be BATON-calibrated

  theta_consider   = 0.50,    # Placeholder; midpoint of theta_go and theta_stop
  theta_stop       = 0.10     # Placeholder; will be BATON-calibrated
)


# --- Minimum Data Requirements ---
# Minimum total events across ALL 4 cells (ref/exp x B+/B-) before fitting
# the interaction model. Cox PH with 3 covariates needs adequate events to
# avoid separation/convergence issues. 20 events is conservative but safe.
MIN_EVENTS_FOR_INTERACTION <- 20L

# Minimum patients per cell before attempting interaction model.
# Cells with 0-2 patients cause complete separation in Cox model.
MIN_PATIENTS_PER_CELL <- 3L


# --- Prior Sensitivity Grid (U1: interaction prior sensitivity) ---
# Three levels: tight, default, diffuse
BA_PRIOR_SENSITIVITY_GRID <- c(0.5, 1.0, 2.0)


# --- Helper Functions ---

#' Validate BA scenario preserves overall experimental arm median
#'
#' Checks that the prevalence-weighted experimental arm median across B+ and
#' B- subgroups is within tolerance of the target (9.0 months).
#'
#' @param exp_median_bpos Experimental arm median PFS for B+ subgroup.
#' @param exp_median_bneg Experimental arm median PFS for B- subgroup.
#' @param prevalence Biomarker prevalence (proportion B+). Default 0.30.
#' @param target_exp_median Target overall experimental arm median. Default 9.0.
#' @param tolerance Acceptable deviation in months. Default 0.5.
#' @return Named list with weighted_median, target, and pass (logical).
check_exp_arm_constraint <- function(exp_median_bpos, exp_median_bneg,
                                     prevalence = 0.30,
                                     target_exp_median = 9.0,
                                     tolerance = 0.5) {
  stopifnot(
    is.numeric(exp_median_bpos), is.numeric(exp_median_bneg),
    is.numeric(prevalence), is.numeric(target_exp_median),
    is.numeric(tolerance),
    exp_median_bpos > 0, exp_median_bneg > 0,
    prevalence > 0, prevalence < 1,
    tolerance >= 0
  )

  weighted <- prevalence * exp_median_bpos + (1 - prevalence) * exp_median_bneg
  pass <- abs(weighted - target_exp_median) < tolerance

  list(weighted_median = weighted, target = target_exp_median, pass = pass)
}


#' Compute implied interaction hazard ratio from scenario medians
#'
#' Under exponential survival, the interaction HR on the log scale is:
#'   log(HR_interaction) = log(HR_bpos) - log(HR_bneg)
#' where HR_subgroup = ref_median / exp_median for each subgroup.
#'
#' @param scenario Named list with ref_median_bpos, ref_median_bneg,
#'   exp_median_bpos, exp_median_bneg.
#' @return Named list with hr_bpos, hr_bneg, hr_interaction, log_hr_interaction.
compute_interaction_hr <- function(scenario) {
  hr_bpos <- scenario$ref_median_bpos / scenario$exp_median_bpos
  hr_bneg <- scenario$ref_median_bneg / scenario$exp_median_bneg

  log_hr_int <- log(hr_bpos) - log(hr_bneg)

  list(
    hr_bpos             = hr_bpos,
    hr_bneg             = hr_bneg,
    hr_interaction      = exp(log_hr_int),
    log_hr_interaction  = log_hr_int
  )
}
