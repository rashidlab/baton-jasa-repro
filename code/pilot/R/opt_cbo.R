# opt_cbo.R
# Plain constrained Bayesian optimization (cBO), the PRIMARY comparator (plan Section 3.5,
# manifest Section 3). Independent implementation written from the specification and the
# literature only (PI Decision 4): no BATON code was read or called.
#
# References
#   Schonlau, Welch and Jones (1998), "Global versus local search in constrained
#     optimization of computer models": EI(x) x prod_k P(constraint k satisfied | x).
#   Gardner, Kusner, Xu, Weinberger and Cunningham (2014), "Bayesian optimization with
#     inequality constraints" (ICML): same acquisition; before any feasible point is
#     observed, maximize the probability of feasibility.
#   Jones, Schonlau and Welch (1998): expected improvement.
#   Ginsbourger, Le Riche and Carraro (2010): kriging believer batch heuristic.
#   Roustant, Ginsbourger and Deville (2012): DiceKriging.
#
# Algorithm
#   0. set.seed(search_seed). Initial design: LHS of size n_init (config, required; 60 on
#      P-SA, 150 on Simon), rounded, duplicates after rounding replaced by uniform draws,
#      truncated to n_evals.
#   1. Fit one DiceKriging::km per output: objective and every metric in
#      problem$constraints_search (power, type1). Constant trend, covtype "matern5_2",
#      nugget.estim = TRUE (homoskedastic), inputs = rounded evaluated designs scaled to
#      [0, 1]^d, responses standardized (mean 0, sd 1) before fitting. Rows with NA in an
#      output are dropped for that output's model only.
#      Predictive sd for the acquisition: latent (nugget removed; config predictive_sd).
#   2. Incumbent f* = smallest OBSERVED objective among search-feasible evaluations
#      (violation() == 0 on the R = 3,000 estimates).
#      Acquisition a(u) = EI(u; f*) x prod_k PF_k(u) if f* exists, else prod_k PF_k(u).
#      PF for ">= b": 1 - Phi((b - mu)/sd); for "<= b": Phi((b - mu)/sd).
#   3. Optimize a over the continuous relaxation [0, 1]^d: score n_pool uniform points,
#      start L-BFGS-B (optim, numerical gradient, on -log a) from the n_starts best pool
#      points plus n_starts uniform points. Candidates = optimized points then pool points,
#      ranked by a at the continuous point. The first candidate whose ROUNDED design is not
#      already evaluated and not already in the current batch is taken; others are skipped
#      (logged count). If none survives, a uniform unevaluated design is taken (logged).
#   4. Batch q = 3 by kriging believer: after each pick, every model is refit with the pick
#      added at its predicted mean, hyperparameters held fixed (no re-estimation), and step
#      3 repeats. The incumbent stays the observed one.
#   5. Evaluate the batch (truncated to the remaining budget) through eval_fn; repeat from 1
#      until exactly n_evals evaluations.
#
# km fitting failures (never silent; every event is appended to result$log$fit_events and
# emitted with message()):
#   (a) km with nugget.estim = TRUE;  on error ->
#   (b) km with a fixed nugget of 1e-2 on the standardized scale;  on error ->
#   (c) constant model: predictive mean = sample mean, predictive sd = sample sd for every
#       u (the output then contributes a constant factor to the acquisition).
#   An output with zero variance (e.g. power = 1 at every design) uses (c) directly with
#   sd = max(1e-6, |mean| 1e-6) and is logged as "constant_output".
#   Prediction and the kriging-believer update use a closed-form predictor that reproduces
#   predict.km exactly (see cbo_matern52 below). If the Cholesky factor of a covariance
#   matrix fails, a jitter of 1e-8 sd2 is added to the diagonal (logged "chol_jitter_added").

# Evaluate expr with km's console output captured (DiceKriging prints even with trace off).
cbo_quiet <- function(expr) {
  res <- NULL
  utils::capture.output(res <- expr)
  res
}

cbo_fit_one <- function(U, y, name, iter, cfg, events) {
  ok <- is.finite(y)
  U <- U[ok, , drop = FALSE]; y <- y[ok]
  mu <- mean(y); s <- stats::sd(y)
  if (length(y) < 2 || !is.finite(s) || s < 1e-12) {
    events$add(iter, name, "constant_output", sprintf("n=%d mean=%.6g", length(y), mu))
    return(list(type = "const", mu = mu, sd = max(1e-6, abs(mu) * 1e-6), name = name))
  }
  ys <- (y - mu) / s
  D <- as.data.frame(U)
  fit <- function(nugget_estim) {
    args <- list(formula = ~1, design = D, response = ys, covtype = cfg$covtype,
                 control = list(trace = FALSE), optim.method = "BFGS")
    if (nugget_estim) args$nugget.estim <- TRUE else args$nugget <- cfg$fallback_nugget
    suppressWarnings(do.call(DiceKriging::km, args))
  }
  m <- tryCatch(cbo_quiet(fit(TRUE)), error = function(e) e)
  if (inherits(m, "error")) {
    events$add(iter, name, "km_nugget_estim_failed", conditionMessage(m))
    m <- tryCatch(cbo_quiet(fit(FALSE)), error = function(e) e)
    if (inherits(m, "error")) {
      events$add(iter, name, "km_fixed_nugget_failed_constant_model", conditionMessage(m))
      return(list(type = "const", mu = mu, sd = s, name = name))
    }
    events$add(iter, name, "km_fixed_nugget_used", sprintf("nugget=%g", cfg$fallback_nugget))
  }
  cbo_km_state(list(type = "km", model = m, mu = mu, s = s, U = U, ys = ys, name = name,
                    obs_sd = identical(cfg$predictive_sd, "observation")),
               iter, events)
}

# Closed-form universal-kriging predictor reproducing DiceKriging::predict.km(type = "UK")
# for a constant-trend Matern 5/2 km (tensor product of 1-D kernels). predict.km's sd at a
# new point includes the estimated nugget (observation sd); config predictive_sd =
# "observation" reproduces that. The default "latent" removes the nugget, i.e. the
# posterior sd of the latent output, the quantity EI and P(feasible) are defined on in
# Schonlau et al. (1998) and Gardner et al. (2014). Agreement
# with predict.km is asserted in pilot/tests/test_optimizers.R. Used because predict.km's
# per-call overhead dominated run time inside the L-BFGS-B multistart (225 s for a
# 150-evaluation toy run); the kriging believer update is the same algebra with one row
# appended and hyperparameters fixed (Ginsbourger et al. 2010).
cbo_matern52 <- function(A, B, theta) {
  out <- 1
  for (j in seq_along(theta)) {
    r <- abs(outer(A[, j], B[, j], "-")) / theta[j]
    out <- out * (1 + sqrt(5) * r + (5 / 3) * r^2) * exp(-sqrt(5) * r)
  }
  out
}

cbo_km_state <- function(mod, iter, events) {
  m <- mod$model
  if (m@covariance@name != "matern5_2") stop("cbo_km_state: only matern5_2 is implemented")
  mod$theta <- as.numeric(m@covariance@range.val)
  mod$sd2 <- as.numeric(m@covariance@sd2)
  mod$nug <- if (isTRUE(m@covariance@nugget.flag)) as.numeric(m@covariance@nugget) else 0
  mod$beta <- as.numeric(m@trend.coef)
  cbo_refactor(mod, iter, events)
}

cbo_refactor <- function(mod, iter, events) {
  n <- nrow(mod$U)
  C <- mod$sd2 * cbo_matern52(mod$U, mod$U, mod$theta) + diag(mod$nug, n)
  L <- tryCatch(chol(C), error = function(e) NULL)
  if (is.null(L)) {
    jit <- 1e-8 * mod$sd2
    events$add(iter, mod$name, "chol_jitter_added", sprintf("jitter=%g", jit))
    L <- chol(C + diag(jit, n))
  }
  ci <- function(v) backsolve(L, forwardsolve(t(L), v))
  mod$L <- L
  mod$a <- ci(mod$ys - mod$beta)
  mod$c1 <- ci(rep(1, n))
  mod$oco <- sum(mod$c1)
  mod
}

cbo_predict <- function(mod, U) {
  if (mod$type == "const") {
    return(list(mean = rep(mod$mu, nrow(U)), sd = rep(mod$sd, nrow(U))))
  }
  kx <- mod$sd2 * cbo_matern52(U, mod$U, mod$theta)
  ms <- mod$beta + as.numeric(kx %*% mod$a)
  w <- forwardsolve(t(mod$L), t(kx))
  v <- mod$sd2 + (if (isTRUE(mod$obs_sd)) mod$nug else 0) - colSums(w^2) +
    (1 - as.numeric(kx %*% mod$c1))^2 / mod$oco
  list(mean = mod$mu + mod$s * ms, sd = pmax(mod$s * sqrt(pmax(v, 0)), 1e-12))
}

# Kriging believer: add (u, predicted mean) with hyperparameters fixed.
cbo_believe <- function(mod, u, iter, events) {
  if (mod$type == "const") return(mod)
  pm <- cbo_predict(mod, matrix(u, nrow = 1))$mean
  mod$U <- rbind(mod$U, u)
  mod$ys <- c(mod$ys, (pm - mod$mu) / mod$s)
  cbo_refactor(mod, iter, events)
}

cbo_acq <- function(U, models, constraints, fstar) {
  d <- models$d
  U <- matrix(U, ncol = d)
  logpf <- numeric(nrow(U))
  for (k in seq_len(nrow(constraints))) {
    met <- as.character(constraints$metric[k])
    p <- cbo_predict(models[[met]], U)
    z <- (constraints$bound[k] - p$mean) / p$sd
    lp <- if (constraints$dir[k] == ">=") stats::pnorm(z, lower.tail = FALSE, log.p = TRUE)
          else stats::pnorm(z, log.p = TRUE)
    logpf <- logpf + lp
  }
  if (is.null(fstar)) return(logpf)
  p <- cbo_predict(models$objective, U)
  z <- (fstar - p$mean) / p$sd
  ei <- (fstar - p$mean) * stats::pnorm(z) + p$sd * stats::dnorm(z)
  log(pmax(ei, 1e-300)) + logpf
}

# cBO n_init is problem-specific (coordinator ruling on B, 2026-10-18: "150 Simon, 60 P-SA,
# matching BATON"; not a tuned value). The frozen tuning grid carries the Simon value; on
# P-SA the harness must override it. NULL for problems outside the pilot set (toy tests).
cbo_n_init_for <- function(problem) {
  id <- problem$id %||% ""
  # P-TUNE-SIM selects the cBO configuration used on P-SA, so it is run in the P-SA regime
  # (n_init 60, n_match evaluations; coordinator ruling 2026-10-18): with n_init 150 and n_match = 111
  # tuning evaluations, every tuning run would be its initial LHS only and the choice arbitrary.
  if (id %in% c("P-SA", "P-TUNE-SA", "P-TUNE-SIM")) return(60L)
  # E2 (manifest Section 3): the problem-specific value = BATON's n_init on the same problem (90).
  if (id %in% c("P-B", "P-TUNE-B")) return(90L)
  if (grepl("^P-SIM-(X|MC)-[0-9]+$", id)) return(150L)
  NULL
}

run_cbo <- function(problem, n_evals, search_seed, eval_fn, config = list()) {
  defaults <- list(n_init = NULL, q = 3L, covtype = "matern5_2", n_pool = 2000L,
                   n_starts = 10L, lbfgs_maxit = 50L, fallback_nugget = 1e-2,
                   lhs_method = "random", predictive_sd = "latent", smoke_n_init_label = NULL)
  cfg <- opt_merge_config(defaults, config, "cbo")
  if (!cfg$predictive_sd %in% c("latent", "observation")) stop("predictive_sd must be 'latent' or 'observation'")
  if (is.null(cfg$n_init)) stop("run_cbo(): config$n_init is required (60 on P-SA, 150 on Simon)")
  need <- cbo_n_init_for(problem)
  if (!is.null(need) && !identical(as.integer(cfg$n_init), need)) {
    # The only admitted deviation is a labeled smoke reduction outside production.
    if (is.null(cfg$smoke_n_init_label) || identical(Sys.getenv("PILOT_PRODUCTION"), "1")) {
      stop(sprintf("run_cbo(): n_init %s on %s; the problem-specific value is %d", cfg$n_init, problem$id, need))
    }
    message(sprintf("[cbo] SMOKE n_init %d instead of %d on %s (%s)", as.integer(cfg$n_init), need,
                    problem$id, cfg$smoke_n_init_label))
  }
  if (!requireNamespace("DiceKriging", quietly = TRUE)) stop("package DiceKriging not available")
  tr <- make_budget_tracker(problem, eval_fn, n_evals, dedup = TRUE)
  cons <- problem$constraints_search
  mets <- unique(as.character(cons$metric))
  d <- length(problem$param_names)

  ev <- new.env(); ev$rows <- list()
  events <- list(add = function(iter, output, event, detail) {
    ev$rows[[length(ev$rows) + 1L]] <- data.frame(iter = iter, used = tr$used, output = output,
                                                  event = event, detail = substr(detail, 1, 300))
    message(sprintf("[cbo] iter %d output %s: %s (%s)", iter, output, event, substr(detail, 1, 120)))
  })
  sel <- list()

  set.seed(search_seed)
  n0 <- min(as.integer(cfg$n_init), n_evals)
  X0 <- distinct_rounded_design(n0, problem, method = cfg$lhs_method)
  if (nrow(X0) < n0) events$add(0L, "design", "initial_design_short", sprintf("%d of %d", nrow(X0), n0))
  tr$simulate_rows(X0)

  iter <- 0L
  while (tr$used < n_evals) {
    iter <- iter + 1L
    q_now <- min(as.integer(cfg$q), n_evals - tr$used)
    U <- to_unit(tr$X, problem)
    colnames(U) <- paste0("u", seq_len(d))
    models <- list(d = d, objective = cbo_fit_one(U, tr$out$objective, "objective", iter, cfg, events))
    for (met in mets) models[[met]] <- cbo_fit_one(U, tr$out[[met]], met, iter, cfg, events)
    v <- violation(tr$out, problem)
    feas <- is.finite(v) & v == 0 & is.finite(tr$out$objective)
    fstar <- if (any(feas)) min(tr$out$objective[feas]) else NULL
    batch <- matrix(numeric(0), 0, d)
    batch_keys <- character(0)
    for (b in seq_len(q_now)) {
      f <- function(u) cbo_acq(matrix(u, nrow = 1), models, cons, fstar)
      pool <- matrix(stats::runif(cfg$n_pool * d), ncol = d)
      a_pool <- cbo_acq(pool, models, cons, fstar)
      ord <- order(a_pool, decreasing = TRUE)
      starts <- rbind(pool[ord[seq_len(min(cfg$n_starts, nrow(pool)))], , drop = FALSE],
                      matrix(stats::runif(cfg$n_starts * d), ncol = d))
      opt_pts <- matrix(NA_real_, nrow(starts), d); opt_val <- rep(-Inf, nrow(starts))
      for (s in seq_len(nrow(starts))) {
        o <- tryCatch(stats::optim(starts[s, ], function(u) -f(u), method = "L-BFGS-B",
                                   lower = rep(0, d), upper = rep(1, d),
                                   control = list(maxit = cfg$lbfgs_maxit)),
                      error = function(e) NULL)
        if (!is.null(o) && is.finite(o$value)) { opt_pts[s, ] <- o$par; opt_val[s] <- -o$value }
      }
      okp <- is.finite(opt_val)
      cand <- rbind(opt_pts[okp, , drop = FALSE], pool)
      cval <- c(opt_val[okp], a_pool)
      co <- order(cval, decreasing = TRUE)
      Xc <- round_theta(from_unit(cand[co, , drop = FALSE], problem), problem)
      kc <- theta_key(Xc)
      taken <- kc %in% tr$keys | kc %in% batch_keys
      pick <- which(!taken)[1]
      skipped <- if (is.na(pick)) length(kc) else pick - 1L
      if (is.na(pick)) {
        xr <- distinct_rounded_design(1L, problem, exclude_keys = c(tr$keys, batch_keys))
        if (!nrow(xr)) {
          events$add(iter, "acquisition", "space_exhausted", "no unevaluated design left")
          break
        }
        events$add(iter, "acquisition", "all_candidates_duplicate_uniform_fallback",
                   sprintf("%d candidates skipped", skipped))
        x_pick <- xr[1, ]; a_pick <- NA_real_
      } else {
        x_pick <- Xc[pick, ]; a_pick <- cval[co][pick]
      }
      sel[[length(sel) + 1L]] <- data.frame(iter = iter, slot = b, log_acq = a_pick,
                                            dup_skipped = skipped,
                                            mode = if (is.null(fstar)) "pf_only" else "ei_pf")
      batch <- rbind(batch, x_pick)
      batch_keys <- c(batch_keys, theta_key(matrix(x_pick, nrow = 1)))
      if (b < q_now) {
        u_pick <- as.numeric(to_unit(matrix(x_pick, nrow = 1), problem))
        for (nm in setdiff(names(models), "d")) models[[nm]] <- cbo_believe(models[[nm]], u_pick, iter, events)
      }
    }
    if (!nrow(batch)) break
    colnames(batch) <- problem$param_names
    tr$simulate_rows(batch)
  }
  stop_reason <- if (tr$used == n_evals) "n_evals_reached" else "space_exhausted"
  fe <- if (length(ev$rows)) do.call(rbind, ev$rows) else
    data.frame(iter = integer(0), used = integer(0), output = character(0),
               event = character(0), detail = character(0))
  opt_result(tr, stop_reason, cfg,
             list(engine = paste0("DiceKriging ", utils::packageVersion("DiceKriging")),
                  iterations = iter, fit_events = fe,
                  selections = if (length(sel)) do.call(rbind, sel) else NULL))
}
