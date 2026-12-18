##############################################################################
# joint_surrogate_dgp.R
#
# Weibull DGP + Gaussian copula for joint surrogate-PFS simulation.
# Generates Weibull-distributed PFS event times and copula-correlated binary
# responses (ORR, ctDNA clearance) for the same patients.
#
# Key design decisions:
#   - Weibull(shape=1.3) DGP: increasing hazard, realistic for 2L breast cancer
#   - Piecewise exponential ANALYSIS model (intentional misspecification)
#   - Binary responses DERIVED from PFS via copula (no pre-specified marginal
#     rates). PFS quantiles are computed against a NULL reference Weibull, so
#     patients with longer-than-null PFS are more likely to respond. The
#     response threshold is the null_rate, ensuring that under null PFS the
#     marginal response rate equals null_rate exactly.
#   - Copula uses independent epsilon draws for ORR and ctDNA:
#     z_orr   = rho_orr   * z_pfs + sqrt(1 - rho_orr^2)   * eps_orr
#     z_ctdna = rho_ctdna * z_pfs + sqrt(1 - rho_ctdna^2) * eps_ctdna
#     This yields rho(ORR, ctDNA) = rho_orr * rho_ctdna (conditional
#     independence given PFS).
#
# Dependencies:
#   - R/biomarker_binary_utils.R (BINARY_ENDPOINT_TYPES for null_rate and
#     obs_delay, and transitively R/biomarker_utils.R for BIOMARKER_SCENARIOS,
#     ADAPT_PARAMS)
#
# Usage:
#   source("R/joint_surrogate_dgp.R")
#   joint <- simulate_joint_trial(80, 0.30, "strong", rho_orr=0.7, rho_ctdna=0.5, seed=42)
#
# Self-test:
#   Rscript -e 'source("R/joint_surrogate_dgp.R"); .self_test_joint_dgp()'
##############################################################################

source("R/biomarker_binary_utils.R")


#' Simulate Weibull PFS data for a single subgroup
#'
#' Generates event times from Weibull(shape, scale) where scale is derived
#' from the target median PFS. Adds random censoring and returns a data.frame
#' compatible with the existing biomarker simulation pipeline.
#'
#' @param n Integer: number of patients.
#' @param median_pfs Numeric: target median PFS (months).
#' @param weibull_shape Numeric: Weibull shape parameter. Default 1.3.
#' @param max_follow_up Numeric: maximum follow-up time. Default 24.
#' @param censor_min_time Numeric: minimum random censoring time. Default 18.
#' @param censor_max_time Numeric: maximum random censoring time. Default 36.
#' @param start_id Integer: starting patient ID. Default 1.
#'
#' @return data.frame with columns: id, true_pfs_time, effective_censor_time,
#'   observed_time, event_status.
simulate_weibull_pfs <- function(
    n,
    median_pfs,
    weibull_shape   = ADAPT_PARAMS$weibull_shape,
    max_follow_up   = ADAPT_PARAMS$max_follow_up,
    censor_min_time = ADAPT_PARAMS$censor_min_time,
    censor_max_time = ADAPT_PARAMS$censor_max_time,
    start_id        = 1L
) {
  stopifnot(n >= 0, median_pfs > 0, weibull_shape > 0)

  if (n == 0L) {
    return(data.frame(
      id = integer(0), true_pfs_time = numeric(0),
      effective_censor_time = numeric(0), observed_time = numeric(0),
      event_status = numeric(0), stringsAsFactors = FALSE
    ))
  }

  # Weibull scale from median: scale = median / (log(2))^(1/shape)
  weibull_scale <- median_pfs / (log(2))^(1 / weibull_shape)

  # Generate true PFS event times
  true_pfs_time <- rweibull(n, shape = weibull_shape, scale = weibull_scale)

  # Random censoring times (uniform on [censor_min, censor_max])
  censor_time <- runif(n, min = censor_min_time, max = censor_max_time)

  # Effective censoring: min of random censor and max follow-up
  effective_censor_time <- pmin(censor_time, max_follow_up)

  # Observed = min(true event, effective censor)
  observed_time <- pmin(true_pfs_time, effective_censor_time)
  event_status  <- as.integer(true_pfs_time <= effective_censor_time)

  data.frame(
    id                   = seq(start_id, start_id + n - 1L),
    true_pfs_time        = true_pfs_time,
    effective_censor_time = effective_censor_time,
    observed_time        = observed_time,
    event_status         = event_status,
    stringsAsFactors     = FALSE
  )
}


#' Simulate a joint biomarker trial with Weibull PFS and copula binary endpoints
#'
#' For each patient:
#'   1. Assign biomarker status via rbinom(1, n_total, prevalence)
#'   2. Generate latent Weibull PFS from subgroup-specific parameters
#'   3. Derive correlated ORR and ctDNA responses via Gaussian copula
#'   4. Apply enrollment times and censoring
#'
#' The copula uses independent epsilon draws:
#'   z_orr   = rho_orr * z_pfs + sqrt(1 - rho_orr^2) * eps_orr
#'   z_ctdna = rho_ctdna * z_pfs + sqrt(1 - rho_ctdna^2) * eps_ctdna
#' which produces rho(ORR, ctDNA) = rho_orr * rho_ctdna.
#'
#' @param n_total Integer: total patients.
#' @param prevalence Numeric: biomarker prevalence.
#' @param truth_name Character: one of "null", "weak", "threshold", "strong".
#' @param rho_orr Numeric [0,1]: PFS-ORR copula correlation.
#' @param rho_ctdna Numeric [0,1]: PFS-ctDNA copula correlation.
#' @param weibull_shape Numeric: Weibull shape. Default from ADAPT_PARAMS.
#' @param seed Integer: RNG seed. NULL for no seed.
#'
#' @return Named list with:
#'   \item{pfs_data}{data.frame: id, biomarker_status, enroll_time, event_time,
#'     event_status, observed_time}
#'   \item{orr_data}{data.frame: id, biomarker_status, response}
#'   \item{ctdna_data}{data.frame: id, biomarker_status, response}
simulate_joint_trial <- function(
    n_total,
    prevalence,
    truth_name,
    rho_orr,
    rho_ctdna,
    weibull_shape = ADAPT_PARAMS$weibull_shape,
    seed          = NULL
) {
  stopifnot(
    n_total > 0, prevalence > 0, prevalence < 1,
    truth_name %in% names(BIOMARKER_SCENARIOS),
    rho_orr >= 0, rho_orr <= 1,
    rho_ctdna >= 0, rho_ctdna <= 1
  )

  if (!is.null(seed)) set.seed(seed)

  # --- Scenario parameters ---
  scen <- BIOMARKER_SCENARIOS[[truth_name]]
  orr_ep   <- BINARY_ENDPOINT_TYPES[["orr"]]
  ctdna_ep <- BINARY_ENDPOINT_TYPES[["ctdna"]]

  # --- Biomarker assignment ---
  n_b_pos <- rbinom(1L, n_total, prevalence)
  n_b_neg <- n_total - n_b_pos
  bm_status <- c(rep("pos", n_b_pos), rep("neg", n_b_neg))

  # --- Subgroup-specific parameters ---
  median_pos <- scen$median_b_pos
  median_neg <- scen$median_b_neg

  # --- Weibull PFS generation (per subgroup) ---
  dat_pos <- simulate_weibull_pfs(n_b_pos, median_pos, weibull_shape, start_id = 1L)
  dat_neg <- simulate_weibull_pfs(n_b_neg, median_neg, weibull_shape, start_id = n_b_pos + 1L)
  dat <- rbind(dat_pos, dat_neg)
  dat <- dat[order(dat$id), ]

  # --- Enrollment times (Poisson process) ---
  # Shuffle so B+ patients don't systematically get earliest enrollment slots
  enroll_time <- cumsum(rexp(n_total, rate = ADAPT_PARAMS$accrual_rate))
  enroll_time <- enroll_time[sample(n_total)]

  # --- Copula: derive binary responses FROM PFS via null reference ---
  # PFS quantiles are computed against the NULL Weibull (not the true subgroup
  # Weibull). This means:
  #   - Under null PFS: q_pfs ~ U(0,1) → z_pfs ~ N(0,1) → P(resp) = null_rate
  #   - Under better PFS (B+ alternative): q_pfs shifted high → z_pfs shifted
  #     negative → P(resp) > null_rate (response rate increases organically)
  #   - B- always at null PFS → P(resp) = null_rate (no surrogate benefit)
  # The copula rho controls how strongly individual PFS drives response:
  #   rho=1: response fully determined by PFS; rho=0: independent of PFS.
  null_scale <- ADAPT_PARAMS$null_median / (log(2))^(1 / weibull_shape)
  q_pfs <- pweibull(dat$true_pfs_time, shape = weibull_shape, scale = null_scale)
  q_pfs <- pmax(pmin(q_pfs, 1 - 1e-10), 1e-10)  # clamp for qnorm stability

  # Map to standard normal via survival quantile (so long PFS -> low z -> response)
  z_pfs <- qnorm(1 - q_pfs)

  # Generate correlated noise for ORR and ctDNA (independent epsilons)
  eps_orr   <- rnorm(n_total)
  eps_ctdna <- rnorm(n_total)

  z_orr   <- rho_orr * z_pfs + sqrt(1 - rho_orr^2) * eps_orr
  z_ctdna <- rho_ctdna * z_pfs + sqrt(1 - rho_ctdna^2) * eps_ctdna

  u_orr   <- pnorm(z_orr)
  u_ctdna <- pnorm(z_ctdna)

  # Fixed threshold = null_rate: response rate emerges from PFS + copula
  response_orr   <- as.integer(u_orr < orr_ep$null_rate)
  response_ctdna <- as.integer(u_ctdna < ctdna_ep$null_rate)

  # --- Assemble outputs ---
  pfs_data <- data.frame(
    id               = dat$id,
    biomarker_status = bm_status,
    enroll_time      = enroll_time,
    event_time       = dat$true_pfs_time,
    event_status     = dat$event_status,
    observed_time    = dat$observed_time,
    stringsAsFactors = FALSE
  )

  orr_data <- data.frame(
    id               = dat$id,
    biomarker_status = bm_status,
    enroll_time      = enroll_time,
    obs_delay        = BINARY_OBS_DELAYS$orr,
    response_time    = enroll_time + BINARY_OBS_DELAYS$orr,
    response         = response_orr,
    stringsAsFactors = FALSE
  )

  ctdna_data <- data.frame(
    id               = dat$id,
    biomarker_status = bm_status,
    enroll_time      = enroll_time,
    obs_delay        = BINARY_OBS_DELAYS$ctdna,
    response_time    = enroll_time + BINARY_OBS_DELAYS$ctdna,
    response         = response_ctdna,
    stringsAsFactors = FALSE
  )

  list(pfs_data = pfs_data, orr_data = orr_data, ctdna_data = ctdna_data)
}


# --- Self-test ---
.self_test_joint_dgp <- function() {
  set.seed(42)

  # Test 1: Weibull median recovery
  n_test <- 10000
  dat <- simulate_weibull_pfs(n_test, median_pfs = 9.0, weibull_shape = 1.3)
  observed_median <- median(dat$true_pfs_time)
  stopifnot(abs(observed_median - 9.0) < 0.3)
  message(sprintf("Test 1 PASSED: Weibull median = %.2f (target 9.0)", observed_median))

  # Test 2: Weibull shape produces increasing hazard
  q3  <- mean(dat$true_pfs_time <= 3)
  q12 <- mean(dat$true_pfs_time > 3 & dat$true_pfs_time <= 12) / 9
  message(sprintf("Test 2 INFO: Event density 0-3mo = %.3f/mo, 3-12mo = %.3f/mo", q3 / 3, q12))

  # Test 3: Under null, B+ and B- ORR rates should both be ~null_rate (0.20)
  joint_null <- simulate_joint_trial(5000, 0.50, "null", rho_orr = 0.7, rho_ctdna = 0.5, seed = 99)
  orr_pos_null <- mean(joint_null$orr_data$response[joint_null$orr_data$biomarker_status == "pos"])
  orr_neg_null <- mean(joint_null$orr_data$response[joint_null$orr_data$biomarker_status == "neg"])
  stopifnot(abs(orr_pos_null - 0.20) < 0.03, abs(orr_neg_null - 0.20) < 0.03)
  message(sprintf("Test 3 PASSED: Null ORR B+ = %.3f, B- = %.3f (both ~0.20)", orr_pos_null, orr_neg_null))

  # Test 4: Under strong, B+ ORR > null_rate and B- ORR ~= null_rate
  joint <- simulate_joint_trial(5000, 0.50, "strong", rho_orr = 0.7, rho_ctdna = 0.5, seed = 99)
  orr_pos <- mean(joint$orr_data$response[joint$orr_data$biomarker_status == "pos"])
  orr_neg <- mean(joint$orr_data$response[joint$orr_data$biomarker_status == "neg"])
  stopifnot(orr_pos > 0.20 + 0.03)  # B+ rate must exceed null_rate
  stopifnot(abs(orr_neg - 0.20) < 0.03)  # B- rate stays at null
  message(sprintf("Test 4 PASSED: Strong ORR B+ = %.3f (> 0.20), B- = %.3f (~0.20)", orr_pos, orr_neg))

  # Test 5: ctDNA follows same pattern (B+ elevated, B- at null)
  ctdna_pos <- mean(joint$ctdna_data$response[joint$ctdna_data$biomarker_status == "pos"])
  ctdna_neg <- mean(joint$ctdna_data$response[joint$ctdna_data$biomarker_status == "neg"])
  stopifnot(ctdna_pos > 0.15 + 0.03)  # ctDNA null_rate is 0.15
  stopifnot(abs(ctdna_neg - 0.15) < 0.03)
  message(sprintf("Test 5 PASSED: Strong ctDNA B+ = %.3f (> 0.15), B- = %.3f (~0.15)", ctdna_pos, ctdna_neg))

  # Test 6: Copula correlation — responders should have longer PFS
  pos_idx <- which(joint$pfs_data$biomarker_status == "pos")
  resp_pfs    <- joint$pfs_data$event_time[pos_idx[joint$orr_data$response[pos_idx] == 1]]
  nonresp_pfs <- joint$pfs_data$event_time[pos_idx[joint$orr_data$response[pos_idx] == 0]]
  ratio <- median(resp_pfs) / median(nonresp_pfs)
  stopifnot(ratio > 1.2)
  message(sprintf("Test 6 PASSED: Responder/non-responder PFS ratio = %.2f", ratio))

  # Test 7: At rho=0, response rate still elevated for B+ (because PFS is better)
  # but NO individual-level PFS-response correlation
  joint0 <- simulate_joint_trial(5000, 0.50, "strong", rho_orr = 0.0, rho_ctdna = 0.0, seed = 99)
  orr_pos0 <- mean(joint0$orr_data$response[joint0$orr_data$biomarker_status == "pos"])
  # At rho=0, z_orr = eps (pure noise), u_orr ~ U(0,1), P(resp) = null_rate
  # regardless of PFS. So B+ rate should be ~null_rate even under strong.
  stopifnot(abs(orr_pos0 - 0.20) < 0.03)
  message(sprintf("Test 7 PASSED: rho=0 B+ ORR = %.3f (~0.20, no PFS coupling)", orr_pos0))

  # Test 8: At rho=0, no individual PFS-response correlation within B+
  pos_idx0 <- which(joint0$pfs_data$biomarker_status == "pos")
  resp_pfs0    <- joint0$pfs_data$event_time[pos_idx0[joint0$orr_data$response[pos_idx0] == 1]]
  nonresp_pfs0 <- joint0$pfs_data$event_time[pos_idx0[joint0$orr_data$response[pos_idx0] == 0]]
  ratio0 <- median(resp_pfs0) / median(nonresp_pfs0)
  stopifnot(ratio0 > 0.8 && ratio0 < 1.2)
  message(sprintf("Test 8 PASSED: rho=0 ratio = %.2f (should be ~1.0)", ratio0))

  # Test 9: Higher rho should yield higher B+ response rate
  joint_hi <- simulate_joint_trial(5000, 0.50, "strong", rho_orr = 0.95, rho_ctdna = 0.5, seed = 99)
  orr_pos_hi <- mean(joint_hi$orr_data$response[joint_hi$orr_data$biomarker_status == "pos"])
  stopifnot(orr_pos_hi > orr_pos)  # rho=0.95 > rho=0.7 → higher B+ rate
  message(sprintf("Test 9 PASSED: Higher rho yields higher B+ ORR (rho=0.95: %.3f > rho=0.7: %.3f)",
                  orr_pos_hi, orr_pos))

  message("\nAll joint DGP self-tests PASSED.")
}
