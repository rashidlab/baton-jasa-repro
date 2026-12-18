# opt_sa.R
# Simulated annealing arm (Simon only), plan Section 3.6 and manifest Section 3.
#
# engine = "GenSA" (default; manifest names CRAN GenSA): generalized simulated annealing
#   (Tsallis and Stariolo 1996; Xiang et al. 2013, R Journal 5(1)). Visiting distribution
#   with parameter visiting.param (default 2.62), acceptance.param (default -5), initial
#   temperature (default 5230). The temperature schedule of GSA is
#   T(t) = T0 (2^(qv-1) - 1) / ((1 + t)^(qv-1) - 1) in the step count t; GenSA exposes no
#   option to tie it to a target number of evaluations, and it re-anneals internally.
#   GenSA's local search (smooth = TRUE) runs L-BFGS-B with finite differences, which on a
#   rounded, Monte Carlo objective spends evaluations on near-identical continuous points;
#   config$smooth defaults to FALSE (GenSA then skips the gradient local search).
#   RNG: control$seed = -seed_k (GenSA's internal generator) and set.seed(seed_k).
#
# engine = "SANN" (documented fallback; base R optim(method = "SANN")): Gaussian proposal
#   on unit-scaled inputs, N(0, sigma_unit^2) per coordinate, clamped to [0, 1] (plan 3.6);
#   optim's SANN cooling is the logarithmic schedule T_k = temp / log(floor((k-1)/tmax) *
#   tmax + e), fixed by optim; maxit (the number of proposals) is set to the run's
#   evaluation count n_evals, which is the only way SANN's schedule can be "set for the run's
#   evaluation count". optim's SANN is not geometric cooling.
#
# Both engines: Deb-consistent penalized objective (opt_common.R tr$penalized); integer
# rounding at evaluation; exact stop by the budget tracker; re-launch from a new seed if the
# engine ends or stalls on cached designs before n_evals (restart = re-heating).
#
# CONFLICT reported (not resolved here): plan Section 3.6 specifies "Gaussian proposal on
# scaled inputs, geometric cooling set for the run's evaluation count"; that matches neither
# GenSA (Tsallis visiting distribution, GSA schedule) nor optim SANN (logarithmic schedule).
# The manifest (which governs) names GenSA with SANN as fallback; that is what is built.

run_sa <- function(problem, n_evals, search_seed, eval_fn, config = list()) {
  defaults <- list(engine = "GenSA", temperature = 5230, visiting_param = 2.62,
                   acceptance_param = -5, smooth = FALSE, simple_function = FALSE,
                   sann_temp = 10, sann_tmax = 10L, sigma_unit = 0.1,
                   dedup = TRUE, max_consec_hits = 5000L, max_idle_restarts = 5L)
  cfg <- opt_merge_config(defaults, config, "sa")
  if (!cfg$engine %in% c("GenSA", "SANN")) stop("config$engine must be 'GenSA' or 'SANN'")
  tr <- make_budget_tracker(problem, eval_fn, n_evals, dedup = cfg$dedup,
                            max_consec_hits = cfg$max_consec_hits)
  lo <- opt_lower(problem); hi <- opt_upper(problem)
  d <- length(lo)
  fn <- function(x) tr$penalized(tr$evaluate_one(x))

  if (cfg$engine == "GenSA") {
    if (!requireNamespace("GenSA", quietly = TRUE)) stop("package GenSA not available (pilot comparator library)")
    launch <- function(seed_k, k) {
      set.seed(seed_k)
      GenSA::GenSA(par = NULL, fn = fn, lower = unname(lo), upper = unname(hi),
                   control = list(maxit = 1e7, max.call = 1e9,
                                  temperature = cfg$temperature,
                                  visiting.param = cfg$visiting_param,
                                  acceptance.param = cfg$acceptance_param,
                                  smooth = cfg$smooth, simple.function = cfg$simple_function,
                                  verbose = FALSE, trace.mat = TRUE,
                                  seed = -abs(as.integer(seed_k))))
    }
    engine <- paste0("GenSA ", utils::packageVersion("GenSA"))
  } else {
    proposal <- function(x) {
      u <- as.numeric(to_unit(matrix(x, nrow = 1), problem))
      u <- pmin(pmax(u + stats::rnorm(d, 0, cfg$sigma_unit), 0), 1)
      as.numeric(from_unit(matrix(u, nrow = 1), problem))
    }
    launch <- function(seed_k, k) {
      set.seed(seed_k)
      x0 <- stats::runif(d, lo, hi)
      stats::optim(par = x0, fn = fn, gr = proposal, method = "SANN",
                   control = list(maxit = as.integer(n_evals), temp = cfg$sann_temp,
                                  tmax = as.integer(cfg$sann_tmax)))
    }
    engine <- "stats::optim SANN"
  }
  rr <- run_with_restarts(tr, search_seed, launch, max_idle_restarts = cfg$max_idle_restarts)
  opt_result(tr, rr$stop_reason, cfg, list(engine = engine, restarts = rr$log))
}
