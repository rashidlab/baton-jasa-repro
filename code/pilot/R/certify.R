# certify.R -- certification rule, identical for every final design (pilot-manifest.md Section 6).
#
# Monte Carlo mode (P-SA, P-SIM-MC): R = problem$R_cert (10,000) on each of problem$cert_seeds
# (9001-9005), pooled to 50,000, through the evaluator API (spec Section 2):
#   evaluate(problem, theta, R, seed, method, run_id, purpose = "cert", eval_index)
# which must return a one-row data.frame with power, type1, objective, objective_se, n_rep
# (and error_flag, if it reports errors). The evaluator locks seeds 9001-9005 unless
# PILOT_PRODUCTION=1; this file does not touch that lock.
#
# TEST-ONLY seed override: `seeds_test_override` replaces cert_seeds and must lie in 6001-6999
# (the smoke/test seed range, spec breakage 15). Any other override is refused. Production calls
# leave it NULL.
#
# Rule: certified if, for every nominal constraint, the one-sided 95% normal bound
# (estimate -/+ 1.645 SE, SE = sqrt(p(1-p)/N) at the pooled estimate) meets it; unresolved if
# every point estimate meets nominal but a bound does not; not certified otherwise. One-sided
# Clopper-Pearson bounds are reported alongside (not used for the decision). Objective reported
# at the pooled estimate with its MCSE.
# Exact mode (P-SIM-X): certification is the exact operating characteristics. Simon MC final
# designs are also scored by exact OCs (score_exact) to measure the MC rule's error rate.

CERT_Z <- 1.645

.cert_seeds <- function(problem, seeds_test_override) {
  if (is.null(seeds_test_override)) {
    s <- problem$cert_seeds
    if (is.null(s)) stop("problem$cert_seeds missing")
    return(s)
  }
  if (!all(seeds_test_override %in% 6001:6999))
    stop("seeds_test_override is test-only and must lie in 6001-6999")
  if (length(seeds_test_override) != length(problem$cert_seeds))
    stop("seeds_test_override must have as many seeds as problem$cert_seeds")
  seeds_test_override
}

#' Pool per-seed outputs (equal or unequal R) and classify against nominal constraints.
pool_and_classify <- function(outs, constraints_nominal, z = CERT_Z) {
  need <- c("power", "type1", "objective", "objective_se", "n_rep")
  miss <- setdiff(need, names(outs)); if (length(miss)) stop("cert outputs missing: ", paste(miss, collapse = ", "))
  err <- is.na(outs$power) | is.na(outs$type1) | is.na(outs$objective)
  if ("error_flag" %in% names(outs)) err <- err | (outs$error_flag %in% TRUE)
  N <- sum(outs$n_rep)
  res <- list(n_seeds = nrow(outs), n_errored = sum(err), N = N)
  if (any(err)) {
    res$status <- "not certified"; res$reason <- "errored certification evaluation(s); charged, not certified"
    return(res)
  }
  w <- outs$n_rep / N
  res$objective <- sum(w * outs$objective)
  res$objective_se <- sqrt(sum(w^2 * outs$objective_se^2))
  rows <- list()
  for (i in seq_len(nrow(constraints_nominal))) {
    m <- constraints_nominal$metric[i]; d <- constraints_nominal$dir[i]; b <- as.numeric(constraints_nominal$bound[i])
    p <- sum(w * outs[[m]]); se <- sqrt(p * (1 - p) / N)
    x <- sum(round(outs[[m]] * outs$n_rep))
    if (d == "<=") {
      nb <- p + z * se; cp <- if (x >= N) 1 else stats::qbeta(0.95, x + 1, N - x)
      pt_ok <- p <= b; nb_ok <- nb <= b; cp_ok <- cp <= b
    } else if (d == ">=") {
      nb <- p - z * se; cp <- if (x <= 0) 0 else stats::qbeta(0.05, x, N - x + 1)
      pt_ok <- p >= b; nb_ok <- nb >= b; cp_ok <- cp >= b
    } else stop("constraint dir must be >= or <=")
    rows[[i]] <- data.frame(metric = m, dir = d, nominal = b, estimate = p, se = se,
                            normal_bound = nb, cp_bound = cp, point_ok = pt_ok,
                            normal_ok = nb_ok, cp_ok = cp_ok, stringsAsFactors = FALSE)
  }
  tab <- do.call(rbind, rows)
  res$constraints <- tab
  res$status <- if (all(tab$normal_ok)) "certified" else if (all(tab$point_ok)) "unresolved" else "not certified"
  res
}

#' Monte Carlo certification of one design through the evaluator.
certify_mc <- function(problem, theta, method, run_id, eval_index_base,
                       eval_impl = get("evaluate", mode = "function"),
                       seeds_test_override = NULL) {
  for (f in c("R_cert", "cert_seeds", "constraints_nominal")) if (is.null(problem[[f]])) stop("problem$", f, " missing")
  seeds <- .cert_seeds(problem, seeds_test_override)
  outs <- do.call(rbind, lapply(seq_along(seeds), function(j) {
    o <- eval_impl(problem, theta, problem$R_cert, seeds[j], method, run_id,
                   purpose = "cert", eval_index = eval_index_base + j)
    if (!is.data.frame(o) || nrow(o) != 1) stop("evaluator must return a one-row data.frame")
    o$seed <- seeds[j]; o
  }))
  res <- pool_and_classify(outs, problem$constraints_nominal)
  res$mode <- "mc"; res$seeds <- seeds; res$per_seed <- outs; res$R_per_seed <- problem$R_cert
  res
}

#' Exact certification (P-SIM-X): exact OCs, no Monte Carlo, free.
certify_exact <- function(problem, theta) {
  if (!is.function(problem$exact_oc)) stop("problem$exact_oc missing")
  ex <- as.list(problem$exact_oc(theta))
  ok <- meets_exact(ex, problem$constraints_nominal)
  list(mode = "exact", status = if (ok) "certified" else "not certified", exact = ex)
}

meets_exact <- function(ex, constraints) {
  all(vapply(seq_len(nrow(constraints)), function(i) {
    v <- ex[[constraints$metric[i]]]; b <- as.numeric(constraints$bound[i])
    if (constraints$dir[i] == "<=") v <= b else v >= b
  }, logical(1)))
}

#' Score an MC-certified Simon design against its exact OCs. false_certification = certified by
#' the MC rule although the exact OCs violate a nominal constraint.
score_exact <- function(problem, theta, cert) {
  ex <- as.list(problem$exact_oc(theta))
  truth <- meets_exact(ex, problem$constraints_nominal)
  list(exact = ex, exact_feasible = truth,
       false_certification = identical(cert$status, "certified") && !truth)
}

#' Composed acceptance region at certification: the pooled estimate at which the normal bound
#' exactly meets the nominal constraint (solves p +/- z sqrt(p(1-p)/N) = nominal).
cert_boundary <- function(nominal, dir, N = 50000, z = CERT_Z) {
  f <- if (dir == "<=") function(p) p + z * sqrt(p * (1 - p) / N) - nominal
       else function(p) p - z * sqrt(p * (1 - p) / N) - nominal
  p <- stats::uniroot(f, c(1e-9, 1 - 1e-9), tol = 1e-12)$root
  c(p = p, se = sqrt(p * (1 - p) / N))
}
