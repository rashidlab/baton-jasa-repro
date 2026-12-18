##############################################################################
# biomarker_binary_utils.R
#
# Binary endpoint utility functions for the biomarker promotion simulation.
# Defines response rate scenarios (ORR and ctDNA clearance), analytic
# Beta-Binomial PPoS computation, prior sensitivity grids, and correlation
# attenuation for surrogate endpoint modeling.
#
# Unlike the PFS-based PPoS (which requires MC inner loops via evolveTrial),
# the binary PPoS is exact: a finite sum over Beta-Binomial predictive
# probabilities with at most n_target terms. No Monte Carlo error.
#
# Dependencies:
#   - R/biomarker_utils.R (N_TOTAL_GRID, PREVALENCE_GRID, MISCLASS_ERROR_GRID,
#     ADAPT_PARAMS)
#
# Usage:
#   source("R/biomarker_binary_utils.R")
#   ppos <- compute_ppos_binary(x = 8, n = 20, n_target = 40, null_rate = 0.20)
##############################################################################

source("R/biomarker_utils.R")

# --- Binary Endpoint Response Rate Derivation ---
# B+ rates are derived FROM PFS survival parameters via Burzykowski et al.
# 2008 (JCO): trial-level correlation log(OR_response) = -0.96 * log(HR_PFS).
# B- rates stay at null_rate (no biomarker benefit in B- subgroup).
#
# This ensures binary effect sizes are consistent with the survival DGP.
# The copula in joint_surrogate_dgp.R then adds individual-level correlation
# (patients with good PFS are more likely to respond), but the MARGINAL
# rates are fixed by this mapping.
BURZYKOWSKI_SLOPE <- 0.96  # trial-level corr(logOR, logHR)

# Helper: derive B+ rate from HR and null rate via Burzykowski
.derive_bpos_rate <- function(hr, null_rate) {
  or_implied <- exp(-BURZYKOWSKI_SLOPE * log(unname(hr)))
  odds_null  <- null_rate / (1 - null_rate)
  odds_bpos  <- odds_null * or_implied
  unname(odds_bpos / (1 + odds_bpos))
}

# Compute HRs from PFS medians (B- median / B+ median)
.pfs_hrs <- vapply(
  c("null", "weak", "threshold", "strong"),
  function(nm) {
    s <- BIOMARKER_SCENARIOS[[nm]]
    s$median_b_neg / s$median_b_pos
  }, numeric(1)
)

# --- Binary Endpoint Response Rate Scenarios ---
# B+ rates derived from PFS via Burzykowski; B- rates = null_rate.
ORR_NULL_RATE   <- 0.20
CTDNA_NULL_RATE <- 0.15

BINARY_SCENARIOS <- list(
  null      = list(response_b_pos = ORR_NULL_RATE, response_b_neg = ORR_NULL_RATE, label = "Null"),
  weak      = list(response_b_pos = .derive_bpos_rate(.pfs_hrs["weak"], ORR_NULL_RATE),
                   response_b_neg = ORR_NULL_RATE, label = "Weak"),
  threshold = list(response_b_pos = .derive_bpos_rate(.pfs_hrs["threshold"], ORR_NULL_RATE),
                   response_b_neg = ORR_NULL_RATE, label = "Threshold"),
  strong    = list(response_b_pos = .derive_bpos_rate(.pfs_hrs["strong"], ORR_NULL_RATE),
                   response_b_neg = ORR_NULL_RATE, label = "Strong")
)

# --- Endpoint Type Definitions ---
# Two binary surrogate endpoints with rates derived from PFS via Burzykowski.
# B+ rates reflect the survival benefit mapped through trial-level surrogacy.
# B- rates stay at null_rate (no biomarker benefit).
#
# ORR: Burzykowski et al. 2008 (JCO), trial-level corr(logOR, logHR) = 0.96.
#   Null rate 0.20 from all-comers baseline ORR in 2L HER2+ breast cancer.
#
# ctDNA: npj Breast Cancer 2025, BEECH trial, CDK4/6i data.
#   Null rate 0.15 from baseline ctDNA clearance in non-responders.
BINARY_ENDPOINT_TYPES <- list(
  orr = list(
    label      = "3-Month ORR",
    null_rate  = ORR_NULL_RATE,
    b_pos_rates = c(
      null      = ORR_NULL_RATE,
      weak      = .derive_bpos_rate(.pfs_hrs["weak"], ORR_NULL_RATE),
      threshold = .derive_bpos_rate(.pfs_hrs["threshold"], ORR_NULL_RATE),
      strong    = .derive_bpos_rate(.pfs_hrs["strong"], ORR_NULL_RATE)
    ),
    b_neg_rates = c(null = ORR_NULL_RATE, weak = ORR_NULL_RATE,
                    threshold = ORR_NULL_RATE, strong = ORR_NULL_RATE)
  ),
  ctdna = list(
    label      = "3-Month ctDNA Clearance",
    null_rate  = CTDNA_NULL_RATE,
    b_pos_rates = c(
      null      = CTDNA_NULL_RATE,
      weak      = .derive_bpos_rate(.pfs_hrs["weak"], CTDNA_NULL_RATE),
      threshold = .derive_bpos_rate(.pfs_hrs["threshold"], CTDNA_NULL_RATE),
      strong    = .derive_bpos_rate(.pfs_hrs["strong"], CTDNA_NULL_RATE)
    ),
    b_neg_rates = c(null = CTDNA_NULL_RATE, weak = CTDNA_NULL_RATE,
                    threshold = CTDNA_NULL_RATE, strong = CTDNA_NULL_RATE)
  )
)

# --- Surrogate Correlation Grid ---
# Scales the B+ effect size to model imperfect surrogacy (ORR-PFS R^2
# ranges 0.31-0.55 at trial level). Used in sensitivity analyses.
# corr=1.0: perfect surrogate (full effect as above)
# corr=0.7: realistic attenuation
# corr=0.5: weak surrogate
SURROGATE_CORRELATION_GRID <- c(0.5, 0.7, 1.0)

# --- Beta Prior Defaults ---
# Beta(1,1) = uniform prior on response rate.
# Standard for phase II oncology (Lee & Liu 2008, Saville & Berry 2016).
BINARY_PRIOR_DEFAULTS <- list(
  alpha = 1,
  beta  = 1
)

# --- PPoS Decision Thresholds ---
# theta_success: P(p > null_rate | final data) must exceed this for "success"
# theta_go: PPoS >= this -> GO (promote biomarker)
# theta_stop: PPoS < this -> NO-GO (futility)
# interim_every: evaluate PPoS after every K B+ patients
#
# BINARY_PPOS_DEFAULTS: Uncalibrated defaults from Lee & Liu (2008) / Saville
# & Berry (2016). Used for standalone binary simulation.
BINARY_PPOS_DEFAULTS <- list(
  theta_success = 0.90,
  theta_go      = 0.90,
  theta_stop    = 0.05,
  interim_every = 5L
)

# BINARY_CALIBRATED_THRESHOLDS: Grid-search calibrated to match PFS BATON OCs
# (FPR <= 0.10, TPR >= 0.80) at reference cell (n=80, prev=0.30, 10000 reps).
# See scripts/biomarker_promotion/calibrate_binary_thresholds.R for method.
# Used in paired/joint comparisons so that disagreement reflects surrogate
# quality, not threshold gap.
BINARY_CALIBRATED_THRESHOLDS <- list(
  orr = list(
    theta_go   = 0.963,
    theta_stop = 0.250
  ),
  ctdna = list(
    theta_go   = 0.990,
    theta_stop = 0.250
  )
)

#' Get calibrated thresholds for a given endpoint type
#'
#' Returns a complete threshold list (theta_go, theta_stop, theta_success,
#' interim_every) using calibrated values for theta_go/theta_stop if available,
#' otherwise falling back to BINARY_PPOS_DEFAULTS. Common parameters
#' (theta_success, interim_every) always come from BINARY_PPOS_DEFAULTS.
#'
#' @param endpoint_type Character: "orr" or "ctdna".
#' @return List with theta_go, theta_stop, theta_success, interim_every.
get_calibrated_thresholds <- function(endpoint_type) {
  base <- BINARY_PPOS_DEFAULTS
  if (endpoint_type %in% names(BINARY_CALIBRATED_THRESHOLDS)) {
    cal <- BINARY_CALIBRATED_THRESHOLDS[[endpoint_type]]
    base$theta_go   <- cal$theta_go
    base$theta_stop <- cal$theta_stop
  }
  base
}

# --- Prior Sensitivity Grid (U1 metric) ---
# Three Beta priors spanning non-informative to weakly informative.
BINARY_PRIOR_SENSITIVITY_GRID <- list(
  jeffreys = list(alpha = 0.5, beta = 0.5),
  uniform  = list(alpha = 1.0, beta = 1.0),
  weak_inf = list(alpha = 2.0, beta = 2.0)
)

# --- Minimum B+ patients for analysis ---
BINARY_MIN_BPOS_FOR_ANALYSIS <- 5L

# --- Observation delays (months) ---
# Time from enrollment to response assessment availability.
# ORR: first imaging scan at 8-12 weeks.
# ctDNA: blood draw at ~4 weeks.
BINARY_OBS_DELAYS <- list(
  orr   = 2,   # months
  ctdna = 1    # months
)


# --- Core Functions ---

#' Compute Predictive Probability of Success for binary endpoint
#'
#' Exact computation via Beta-Binomial predictive distribution. No Monte Carlo
#' error. For n_target <= 120, the sum has at most ~120 terms.
#'
#' Given x responses in n B+ patients so far, computes the probability that
#' the trial will declare success at the final analysis (n_target B+ patients),
#' where success means P(p > null_rate | all data) >= theta_success.
#'
#' @param x Integer: observed responses among B+ patients so far.
#' @param n Integer: B+ patients observed so far.
#' @param n_target Integer: maximum B+ patients at final analysis.
#' @param null_rate Numeric: null hypothesis response rate.
#' @param alpha_prior Numeric: Beta prior alpha parameter. Default 1.
#' @param beta_prior Numeric: Beta prior beta parameter. Default 1.
#' @param theta_success Numeric: posterior probability threshold for success.
#'   Default 0.90.
#'
#' @return Scalar numeric in [0, 1]: exact PPoS.
compute_ppos_binary <- function(x, n, n_target, null_rate,
                                alpha_prior   = BINARY_PRIOR_DEFAULTS$alpha,
                                beta_prior    = BINARY_PRIOR_DEFAULTS$beta,
                                theta_success = BINARY_PPOS_DEFAULTS$theta_success) {
  stopifnot(
    is.numeric(x), length(x) == 1L, x >= 0,
    is.numeric(n), length(n) == 1L, n >= 0,
    x <= n,
    is.numeric(n_target), length(n_target) == 1L, n_target >= 1,
    is.numeric(null_rate), length(null_rate) == 1L,
    null_rate > 0, null_rate < 1,
    is.numeric(alpha_prior), length(alpha_prior) == 1L, alpha_prior > 0,
    is.numeric(beta_prior), length(beta_prior) == 1L, beta_prior > 0,
    is.numeric(theta_success), length(theta_success) == 1L,
    theta_success > 0, theta_success < 1
  )

  # If already at or past target enrollment, just check success criterion
  if (n >= n_target) {
    a_final <- alpha_prior + x
    b_final <- beta_prior + n - x
    p_exceed <- 1 - pbeta(null_rate, a_final, b_final)
    return(as.numeric(p_exceed >= theta_success))
  }

  # Current posterior parameters
  a_post <- alpha_prior + x
  b_post <- beta_prior + n - x
  m <- n_target - n  # remaining B+ patients

  # Vectorized computation over all possible future outcomes y in 0:m
  # Beta-Binomial PMF: P(Y = y | current data) = C(m,y) * B(a+y, b+m-y) / B(a, b)
  y <- 0:m
  log_p_y <- lchoose(m, y) +
    lbeta(a_post + y, b_post + m - y) -
    lbeta(a_post, b_post)

  # Posterior probability of exceeding null under each possible final dataset
  p_exceed <- 1 - pbeta(null_rate, a_post + y, b_post + m - y)

  # PPoS = sum of predictive probabilities where success criterion is met
  sum(exp(log_p_y[p_exceed >= theta_success]))
}


#' Compute Discriminatory PPoS for binary endpoint (B+ vs B−)
#'
#' Exact computation: double sum over Beta-Binomial predictive distributions
#' for both B+ and B− arms. Computes P(p_B+ − p_B− > delta | current data,
#' remaining enrollment for both arms).
#'
#' @param x_pos Integer: observed B+ responses.
#' @param n_pos Integer: B+ patients observed.
#' @param x_neg Integer: observed B− responses.
#' @param n_neg Integer: B− patients observed.
#' @param n_pos_target Integer: expected total B+ at final.
#' @param n_neg_target Integer: expected total B− at final.
#' @param delta Numeric: minimum rate difference for discrimination.
#' @param alpha_prior_pos Numeric: Beta prior alpha for B+ arm.
#' @param beta_prior_pos Numeric: Beta prior beta for B+ arm.
#' @param alpha_prior_neg Numeric: Beta prior alpha for B− arm.
#' @param beta_prior_neg Numeric: Beta prior beta for B− arm.
#' @param theta_success Numeric: posterior threshold for declaring disc success.
#'
#' @return Scalar numeric in [0, 1]: exact discriminatory PPoS.
compute_ppos_binary_disc <- function(
    x_pos, n_pos, x_neg, n_neg,
    n_pos_target, n_neg_target,
    delta            = 0,
    alpha_prior_pos  = BINARY_PRIOR_DEFAULTS$alpha,
    beta_prior_pos   = BINARY_PRIOR_DEFAULTS$beta,
    alpha_prior_neg  = BINARY_PRIOR_DEFAULTS$alpha,
    beta_prior_neg   = BINARY_PRIOR_DEFAULTS$beta,
    theta_success    = BINARY_PPOS_DEFAULTS$theta_success
) {
  stopifnot(
    is.numeric(x_pos), length(x_pos) == 1L, x_pos >= 0, x_pos <= n_pos,
    is.numeric(n_pos), length(n_pos) == 1L, n_pos >= 0,
    is.numeric(x_neg), length(x_neg) == 1L, x_neg >= 0, x_neg <= n_neg,
    is.numeric(n_neg), length(n_neg) == 1L, n_neg >= 0,
    is.numeric(n_pos_target), n_pos_target >= 1,
    is.numeric(n_neg_target), n_neg_target >= 1,
    is.numeric(delta), length(delta) == 1L, delta >= 0,
    is.numeric(theta_success), theta_success > 0, theta_success < 1
  )

  # Current posterior parameters
  a_pos <- alpha_prior_pos + x_pos
  b_pos <- beta_prior_pos + n_pos - x_pos
  a_neg <- alpha_prior_neg + x_neg
  b_neg <- beta_prior_neg + n_neg - x_neg

  m_pos <- max(0L, n_pos_target - n_pos)  # remaining B+
  m_neg <- max(0L, n_neg_target - n_neg)  # remaining B−

  # Precompute B+ predictive log-PMF
  y_pos <- 0:m_pos
  if (m_pos > 0) {
    log_p_ypos <- lchoose(m_pos, y_pos) +
      lbeta(a_pos + y_pos, b_pos + m_pos - y_pos) -
      lbeta(a_pos, b_pos)
  } else {
    log_p_ypos <- 0  # degenerate: no future B+ data
  }

  # Precompute B− predictive log-PMF
  y_neg <- 0:m_neg
  if (m_neg > 0) {
    log_p_yneg <- lchoose(m_neg, y_neg) +
      lbeta(a_neg + y_neg, b_neg + m_neg - y_neg) -
      lbeta(a_neg, b_neg)
  } else {
    log_p_yneg <- 0
  }

  # Helper: P(p_pos − p_neg > delta | final data) via numerical integration
  # Uses the joint posterior: p_pos ~ Beta(a1, b1), p_neg ~ Beta(a2, b2)
  # P(p_pos − p_neg > delta) = integral over p_neg of
  #   [1 − F_pos(p_neg + delta)] * f_neg(p_neg) dp_neg
  p_disc_exceeds <- function(a1, b1, a2, b2) {
    integrand <- function(p_neg) {
      dbeta(p_neg, a2, b2) * (1 - pbeta(pmin(p_neg + delta, 1), a1, b1))
    }
    result <- integrate(integrand, lower = 0, upper = max(0, 1 - delta),
                        rel.tol = 1e-6, subdivisions = 200L)
    result$value
  }

  # Double sum over all possible future outcomes
  ppos_disc <- 0
  for (i in seq_along(y_pos)) {
    a1_final <- a_pos + y_pos[i]
    b1_final <- b_pos + m_pos - y_pos[i]
    w_pos <- exp(log_p_ypos[i])
    if (w_pos < 1e-15) next  # skip negligible terms

    for (j in seq_along(y_neg)) {
      w_neg <- exp(log_p_yneg[j])
      if (w_pos * w_neg < 1e-15) next

      a2_final <- a_neg + y_neg[j]
      b2_final <- b_neg + m_neg - y_neg[j]

      # Check if discrimination criterion is met
      p_exceed <- p_disc_exceeds(a1_final, b1_final, a2_final, b2_final)
      if (p_exceed >= theta_success) {
        ppos_disc <- ppos_disc + w_pos * w_neg
      }
    }
  }

  ppos_disc
}


#' Classify PPoS into decision zone (binary endpoint version)
#'
#' Three-zone classification: GO if PPoS >= theta_go, NO-GO if PPoS < theta_stop,
#' CONSIDER otherwise (continue monitoring).
#'
#' @param ppos Scalar PPoS value in [0, 1].
#' @param theta_go PPoS threshold for GO.
#' @param theta_stop PPoS threshold for NO-GO.
#'
#' @return Character string: "GO", "NO-GO", or "CONSIDER".
classify_decision_binary <- function(
    ppos,
    theta_go   = BINARY_PPOS_DEFAULTS$theta_go,
    theta_stop = BINARY_PPOS_DEFAULTS$theta_stop
) {
  if (ppos >= theta_go) return("GO")
  if (ppos < theta_stop) return("NO-GO")
  return("CONSIDER")
}


#' Classify binary dual-criterion decision
#'
#' Maps (floor PPoS zone, disc PPoS pass/fail) to a final decision.
#' Mirrors PFS classify_dual_decision() in compute_ppos.R.
#'
#'   Floor GO + disc pass    -> GO (go_dual_pass)
#'   Floor GO + disc fail    -> CONSIDER (go_disc_fail)
#'   Floor GO + disc NA      -> CONSIDER (go_disc_insufficient_data)
#'   Floor CONSIDER + *      -> CONSIDER (floor_consider)
#'   Floor NO-GO + *         -> NO-GO (floor_nogo)
#'
#' @param floor_zone Character: "GO", "CONSIDER", or "NO-GO" from floor PPoS.
#' @param disc_pass Logical: TRUE if disc PPoS passes, FALSE if not, NA if
#'   insufficient data.
#'
#' @return Named list with decision and reason.
classify_dual_decision_binary <- function(floor_zone, disc_pass) {
  stopifnot(
    is.character(floor_zone), length(floor_zone) == 1L,
    floor_zone %in% c("GO", "CONSIDER", "NO-GO")
  )

  if (floor_zone == "NO-GO") {
    return(list(decision = "NO-GO", reason = "floor_nogo"))
  }
  if (floor_zone == "CONSIDER") {
    return(list(decision = "CONSIDER", reason = "floor_consider"))
  }
  # Floor GO: check discrimination gate
  if (is.na(disc_pass)) {
    return(list(decision = "CONSIDER", reason = "go_disc_insufficient_data"))
  }
  if (disc_pass) {
    return(list(decision = "GO", reason = "go_dual_pass"))
  } else {
    return(list(decision = "CONSIDER", reason = "go_disc_fail"))
  }
}


#' Compute posterior futility for binary endpoint
#'
#' P(p <= null_rate | current data) = pbeta(null_rate, alpha + x, beta + n - x).
#' Fully analytic — no MC sampling.
#'
#' @param x Integer: observed responses.
#' @param n Integer: patients observed.
#' @param null_rate Numeric: null hypothesis response rate.
#' @param alpha_prior Numeric: Beta prior alpha.
#' @param beta_prior Numeric: Beta prior beta.
#'
#' @return Scalar numeric in [0, 1]: posterior futility probability.
compute_posterior_futility_binary <- function(
    x, n, null_rate,
    alpha_prior = BINARY_PRIOR_DEFAULTS$alpha,
    beta_prior  = BINARY_PRIOR_DEFAULTS$beta
) {
  pbeta(null_rate, alpha_prior + x, beta_prior + n - x)
}


#' Compute posterior CI width for response rate (U2 metric)
#'
#' Width of the (1-alpha) credible interval for the response rate,
#' computed analytically from the Beta posterior.
#'
#' @param x Integer: observed responses.
#' @param n Integer: patients observed.
#' @param alpha_prior Numeric: Beta prior alpha.
#' @param beta_prior Numeric: Beta prior beta.
#' @param ci_level Numeric: credible interval level. Default 0.90.
#'
#' @return Scalar numeric: CI width for response rate.
compute_posterior_ci_width_binary <- function(
    x, n,
    alpha_prior = BINARY_PRIOR_DEFAULTS$alpha,
    beta_prior  = BINARY_PRIOR_DEFAULTS$beta,
    ci_level    = 0.90
) {
  alpha_tail <- (1 - ci_level) / 2
  a_post <- alpha_prior + x
  b_post <- beta_prior + n - x
  ci_lower <- qbeta(alpha_tail, a_post, b_post)
  ci_upper <- qbeta(1 - alpha_tail, a_post, b_post)
  as.numeric(ci_upper - ci_lower)
}


#' Apply correlation attenuation to response rates
#'
#' Models imperfect surrogacy by attenuating the B+ response rate toward
#' the null rate. At corr=1.0, the full effect is used. At corr < 1.0,
#' the effect is shrunk: rate = null + corr * (full_rate - null).
#'
#' @param response_b_pos Full B+ response rate (at corr=1.0).
#' @param null_rate Null response rate (baseline).
#' @param corr Correlation parameter in [0, 1].
#'
#' @return Attenuated B+ response rate.
apply_correlation_attenuation <- function(response_b_pos, null_rate, corr) {
  stopifnot(
    is.numeric(corr), length(corr) == 1L,
    corr >= 0, corr <= 1
  )
  null_rate + corr * (response_b_pos - null_rate)
}
