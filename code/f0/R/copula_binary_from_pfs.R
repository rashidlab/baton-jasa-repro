##############################################################################
# copula_binary_from_pfs.R
#
# Gaussian copula for deriving correlated binary responses from PFS trial
# data. Used in the paired surrogate-PFS comparison to generate patient-level
# coupling between PFS and binary endpoints (ORR, ctDNA clearance).
#
# The copula maps latent PFS event times to uniform quantiles via the
# piecewise exponential CDF, then generates a correlated binary response
# through a bivariate normal intermediate step. The marginal response rate
# is preserved exactly by construction; the correlation parameter rho
# controls how strongly long-PFS patients tend to be responders.
#
# Dependencies:
#   - R/biomarker_binary_utils.R (BINARY_ENDPOINT_TYPES, BINARY_SCENARIOS,
#     and transitively R/biomarker_utils.R for BIOMARKER_SCENARIOS,
#     ADAPT_PARAMS, median_to_hazard_vector)
#
# Usage:
#   source("R/copula_binary_from_pfs.R")
#   bin <- derive_binary_scenario(pfs_data, "strong", "orr", rho = 0.7, seed = 42)
#
# Self-test:
#   Rscript -e 'source("R/copula_binary_from_pfs.R"); .self_test_copula()'
##############################################################################

source("R/biomarker_binary_utils.R")


#' Compute PFS quantile (CDF value) for each patient
#'
#' Uses the piecewise exponential survival model with hazard rates derived
#' from the subgroup median via median_to_hazard_vector(). The quantile is
#' computed using the LATENT event_time (not censored observed_time) so that
#' the copula operates on the true biological PFS.
#'
#' S(t) = exp(-cumulative_hazard(t)) where cumulative hazard is piecewise
#' constant over ADAPT_PARAMS$interval_cutpoints.
#'
#' @param event_times Numeric vector of latent PFS event times (months).
#' @param median_pfs Numeric scalar: median PFS for this subgroup.
#' @param interval_cutpoints Numeric vector of interval boundaries.
#'   Default from ADAPT_PARAMS.
#'
#' @return Numeric vector of quantiles in (0, 1).
compute_pfs_quantile <- function(event_times, median_pfs,
                                  interval_cutpoints = ADAPT_PARAMS$interval_cutpoints) {
  stopifnot(
    is.numeric(event_times), all(event_times > 0),
    is.numeric(median_pfs), length(median_pfs) == 1L, median_pfs > 0,
    is.numeric(interval_cutpoints), length(interval_cutpoints) >= 2L
  )

  n_intervals <- length(interval_cutpoints) - 1L
  lambdas <- median_to_hazard_vector(median_pfs, n_intervals)

  # Vectorized cumulative hazard computation
  cum_haz <- numeric(length(event_times))
  for (j in seq_len(n_intervals)) {
    lo <- interval_cutpoints[j]
    hi <- interval_cutpoints[j + 1L]
    # Time spent in this interval by each patient
    time_in_interval <- pmax(pmin(event_times, hi) - lo, 0)
    cum_haz <- cum_haz + lambdas[j] * time_in_interval
  }
  # Time beyond last cutpoint (if any)
  last_cut <- interval_cutpoints[n_intervals + 1L]
  beyond <- pmax(event_times - last_cut, 0)
  cum_haz <- cum_haz + lambdas[n_intervals] * beyond

  # CDF = 1 - S(t), clamped to (eps, 1-eps) for qnorm stability on both ends
  # (needed since derive_binary_from_pfs uses qnorm(1 - q) as well as qnorm(q))
  pmax(pmin(1 - exp(-cum_haz), 1 - 1e-10), 1e-10)
}


#' Derive correlated binary responses from PFS trial data via Gaussian copula
#'
#' For each patient:
#'   1. Compute PFS quantile: q = F(event_time | median)
#'   2. Map to normal via survival quantile: z_pfs = qnorm(1 - q)
#'      (so that long PFS -> low z -> low u_bin -> response = 1)
#'   3. Generate correlated normal: z_bin = rho * z_pfs + sqrt(1 - rho^2) * eps
#'   4. Map back to uniform: u_bin = pnorm(z_bin)
#'   5. Assign response: response = as.integer(u_bin < response_rate)
#'
#' The marginal response rate is preserved exactly by the copula construction.
#' At rho=1, long-PFS patients respond deterministically. At rho=0, independent.
#'
#' @param pfs_trial_data Data.frame from simulate_biomarker_scenario_ntotal() with
#'   columns: id, biomarker_status, enroll_time, event_time, event_status, observed_time.
#' @param median_b_pos Numeric: median PFS for B+ subgroup (months).
#' @param median_b_neg Numeric: median PFS for B- subgroup (months).
#' @param response_b_pos Numeric: target B+ response rate (after correlation attenuation).
#' @param response_b_neg Numeric: target B- response rate.
#' @param rho Numeric in [0, 1]: copula correlation controlling PFS-binary agreement.
#' @param seed Integer: RNG seed for the copula noise (epsilon). If NULL, no seed set.
#'
#' @return Data.frame with columns: id, biomarker_status, response.
#'   Same patient ordering and biomarker assignments as pfs_trial_data.
derive_binary_from_pfs <- function(
    pfs_trial_data,
    median_b_pos,
    median_b_neg,
    response_b_pos,
    response_b_neg,
    rho,
    seed = NULL
) {
  stopifnot(
    is.data.frame(pfs_trial_data),
    all(c("id", "biomarker_status", "event_time") %in% names(pfs_trial_data)),
    is.numeric(rho), length(rho) == 1L, rho >= 0, rho <= 1
  )

  if (!is.null(seed)) set.seed(seed)

  n <- nrow(pfs_trial_data)
  is_pos <- pfs_trial_data$biomarker_status == "pos"

  # Compute PFS quantile per subgroup (using subgroup-specific median)
  q <- numeric(n)
  q[is_pos]  <- compute_pfs_quantile(pfs_trial_data$event_time[is_pos], median_b_pos)
  q[!is_pos] <- compute_pfs_quantile(pfs_trial_data$event_time[!is_pos], median_b_neg)

  # Gaussian copula: correlated uniform for binary response
  # Use survival quantile (1 - CDF) so that long PFS -> low z_pfs -> low u_bin
  # -> u_bin < response_rate -> response = 1. This ensures positive correlation
  # between PFS duration and binary response at rho > 0.
  z_pfs <- qnorm(1 - q)
  eps <- rnorm(n)
  z_bin <- rho * z_pfs + sqrt(1 - rho^2) * eps
  u_bin <- pnorm(z_bin)

  # Assign response using subgroup-specific rates
  response_rate <- ifelse(is_pos, response_b_pos, response_b_neg)
  response <- as.integer(u_bin < response_rate)

  data.frame(
    id               = pfs_trial_data$id,
    biomarker_status = pfs_trial_data$biomarker_status,
    response         = response,
    stringsAsFactors = FALSE
  )
}


#' Convenience wrapper: derive binary responses for a named scenario
#'
#' Looks up PFS medians from BIOMARKER_SCENARIOS and binary response rates
#' from BINARY_ENDPOINT_TYPES, applies correlation attenuation, and calls
#' derive_binary_from_pfs().
#'
#' @param pfs_trial_data Data.frame from PFS simulation.
#' @param truth_name One of "null", "weak", "threshold", "strong".
#' @param endpoint_type "orr" or "ctdna".
#' @param rho Copula correlation [0, 1].
#' @param seed RNG seed for copula noise.
#'
#' @return Data.frame with columns: id, biomarker_status, response.
derive_binary_scenario <- function(
    pfs_trial_data,
    truth_name,
    endpoint_type = "orr",
    rho = 1.0,
    seed = NULL
) {
  # PFS medians
  scen <- BIOMARKER_SCENARIOS[[truth_name]]
  median_b_pos <- scen$median_b_pos
  median_b_neg <- scen$median_b_neg

  # Binary response rates (endpoint-specific, with correlation attenuation)
  endpoint <- BINARY_ENDPOINT_TYPES[[endpoint_type]]
  null_rate <- endpoint$null_rate
  response_b_pos_full <- endpoint$b_pos_rates[truth_name]
  response_b_neg <- endpoint$b_neg_rates[truth_name]

  # Note: correlation attenuation of the EFFECT SIZE (existing mechanism from
  # binary sim) is NOT applied here. The copula rho handles the PFS-binary
  # correlation directly. The B+ rate is the full rate for this endpoint.
  response_b_pos <- response_b_pos_full

  derive_binary_from_pfs(
    pfs_trial_data  = pfs_trial_data,
    median_b_pos    = median_b_pos,
    median_b_neg    = median_b_neg,
    response_b_pos  = response_b_pos,
    response_b_neg  = response_b_neg,
    rho             = rho,
    seed            = seed
  )
}


# --- Self-test (run with: Rscript -e 'source("R/copula_binary_from_pfs.R"); .self_test_copula()') ---
.self_test_copula <- function() {
  source("scripts/biomarker_promotion/sim_biomarker_data.R")

  # Test 0: Piecewise exponential quantile at median should give ~0.50
  q_at_median <- compute_pfs_quantile(6.0, median_pfs = 6.0)
  stopifnot(abs(q_at_median - 0.50) < 0.01)
  q_at_double <- compute_pfs_quantile(12.0, median_pfs = 6.0)
  stopifnot(q_at_double > 0.70 && q_at_double < 0.80)  # ~0.75 for exponential
  message("Test 0: PFS quantile function PASSED.")

  set.seed(42)
  dat <- simulate_biomarker_scenario_ntotal("strong", n_total = 1000, prevalence = 0.50)

  # At rho=1, marginal rate should match target; responders should have longer PFS
  bin1 <- derive_binary_scenario(dat, "strong", "orr", rho = 1.0, seed = 99)
  rate1 <- mean(bin1$response[bin1$biomarker_status == "pos"])
  stopifnot(abs(rate1 - 0.52) < 0.05)  # Within 5pp of target

  # At rho=0, marginal rate preserved but PFS-response correlation ~ 0
  bin0 <- derive_binary_scenario(dat, "strong", "orr", rho = 0.0, seed = 99)
  rate0 <- mean(bin0$response[bin0$biomarker_status == "pos"])
  stopifnot(abs(rate0 - 0.52) < 0.05)

  # At rho=1, responders should have much higher median PFS than non-responders
  pos_idx <- which(dat$biomarker_status == "pos")
  pfs_responders     <- dat$event_time[pos_idx[bin1$response[pos_idx] == 1]]
  pfs_non_responders <- dat$event_time[pos_idx[bin1$response[pos_idx] == 0]]
  stopifnot(median(pfs_responders) > median(pfs_non_responders) * 1.5)

  # At rho=0, median PFS should be similar between responders and non-responders
  pfs_resp0     <- dat$event_time[pos_idx[bin0$response[pos_idx] == 1]]
  pfs_non_resp0 <- dat$event_time[pos_idx[bin0$response[pos_idx] == 0]]
  ratio0 <- median(pfs_resp0) / median(pfs_non_resp0)
  stopifnot(ratio0 > 0.7 && ratio0 < 1.5)  # Roughly similar

  message("All copula self-tests PASSED.")
}
