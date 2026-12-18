# opt_ga.R
# Real-coded GA via CRAN GA (Scrucca 2013), plan Section 3.6.
#
#   representation : real-valued on the continuous relaxation of the bounds; integer
#                    coordinates rounded at evaluation only (population keeps real values)
#   selection      : GA::gareal_tourSelection, tournament size config$tour_k (default 2,
#                    binary tournament as in Deb 2000)
#   crossover      : simulated binary crossover, bounded form (Deb and Agrawal 1995; the
#                    NSGA-II reference implementation), distribution index eta_c.
#                    NOT shipped by GA 3.2.5 (its real-valued operators are single-point,
#                    whole-arithmetic, local-arithmetic, BLX-alpha and Laplace); supplied
#                    here as a user operator through ga(crossover = ), which GA supports.
#   mutation       : polynomial mutation, bounded form (Deb and Goyal 1996), distribution
#                    index eta_m, per-gene probability 1/d; NOT shipped by GA (it has
#                    uniform random, nonuniform, random-around-solution, power); supplied as
#                    a user operator through ga(mutation = ). GA's pmutation is the
#                    per-individual probability of applying it (default 1).
#   elitism        : GA's elitism (top config$elitism_frac of popSize, at least 1)
#   constraints    : Deb (2000) rules. GA maximizes a scalar fitness, so a postFitness hook
#                    re-maps the WHOLE current population every generation from the run's
#                    evaluation cache: feasible -> -objective; infeasible -> -(f_max_pop +
#                    violation), f_max_pop = worst feasible objective in the population (or
#                    0 if none). This is Deb's penalty-free scalarization; tournament and
#                    elitism then follow Deb's pairwise rules exactly within a generation.
#   stopping       : the budget tracker aborts ga() right after the n_evals-th evaluation
#                    (see opt_common.R). maxiter is set large; if ga() ends first or stalls
#                    on cached designs, it is restarted from a fresh random population.
#   RNG            : ga(seed = search_seed) (restart k: search_seed + 100003 k).

sbx_crossover_op <- function(eta_c, p_var = 0.5) {
  force(eta_c); force(p_var)
  function(object, parents) {
    P <- object@population[parents, , drop = FALSE]
    lo <- object@lower; hi <- object@upper
    d <- ncol(P)
    c1 <- P[1, ]; c2 <- P[2, ]
    for (j in seq_len(d)) {
      if (stats::runif(1) > p_var) next
      y1 <- min(P[1, j], P[2, j]); y2 <- max(P[1, j], P[2, j])
      if (abs(y2 - y1) < 1e-14) next
      yl <- lo[j]; yu <- hi[j]
      r <- stats::runif(1)
      beta <- 1 + 2 * (y1 - yl) / (y2 - y1)
      alpha <- 2 - beta^(-(eta_c + 1))
      bq <- if (r <= 1 / alpha) (r * alpha)^(1 / (eta_c + 1)) else (1 / (2 - r * alpha))^(1 / (eta_c + 1))
      ch1 <- 0.5 * ((y1 + y2) - bq * (y2 - y1))
      beta <- 1 + 2 * (yu - y2) / (y2 - y1)
      alpha <- 2 - beta^(-(eta_c + 1))
      bq <- if (r <= 1 / alpha) (r * alpha)^(1 / (eta_c + 1)) else (1 / (2 - r * alpha))^(1 / (eta_c + 1))
      ch2 <- 0.5 * ((y1 + y2) + bq * (y2 - y1))
      ch1 <- min(max(ch1, yl), yu); ch2 <- min(max(ch2, yl), yu)
      if (stats::runif(1) <= 0.5) { c1[j] <- ch2; c2[j] <- ch1 } else { c1[j] <- ch1; c2[j] <- ch2 }
    }
    list(children = rbind(c1, c2, deparse.level = 0), fitness = rep(NA_real_, 2))
  }
}

poly_mutation_op <- function(eta_m, p_gene = NULL) {
  force(eta_m); force(p_gene)
  function(object, parent) {
    x <- as.numeric(object@population[parent, ])
    lo <- object@lower; hi <- object@upper
    d <- length(x)
    pg <- p_gene %||% (1 / d)
    for (j in seq_len(d)) {
      if (stats::runif(1) > pg) next
      yl <- lo[j]; yu <- hi[j]
      if (yu <= yl) next
      y <- x[j]
      d1 <- (y - yl) / (yu - yl); d2 <- (yu - y) / (yu - yl)
      r <- stats::runif(1)
      mp <- 1 / (eta_m + 1)
      if (r <= 0.5) {
        xy <- 1 - d1
        val <- 2 * r + (1 - 2 * r) * xy^(eta_m + 1)
        dq <- val^mp - 1
      } else {
        xy <- 1 - d2
        val <- 2 * (1 - r) + 2 * (r - 0.5) * xy^(eta_m + 1)
        dq <- 1 - val^mp
      }
      x[j] <- min(max(y + dq * (yu - yl), yl), yu)
    }
    x
  }
}

run_ga <- function(problem, n_evals, search_seed, eval_fn, config = list()) {
  if (!requireNamespace("GA", quietly = TRUE)) stop("package GA not available (pilot comparator library)")
  defaults <- list(pop_size = 50L, pcrossover = 0.9, pmutation = 1.0, eta_c = 15, eta_m = 20,
                   tour_k = 2L, elitism_frac = 0.05, max_generations = NULL, dedup = TRUE,
                   max_consec_hits = 5000L, max_idle_restarts = 5L)
  cfg <- opt_merge_config(defaults, config, "ga")
  tr <- make_budget_tracker(problem, eval_fn, n_evals, dedup = cfg$dedup,
                            max_consec_hits = cfg$max_consec_hits)
  lo <- opt_lower(problem); hi <- opt_upper(problem)
  pop <- as.integer(cfg$pop_size)
  maxgen <- as.integer(cfg$max_generations %||% max(200L, 20L * ceiling(n_evals / pop)))
  elit <- max(1L, as.integer(round(pop * cfg$elitism_frac)))

  fitness <- function(x) -tr$penalized(tr$evaluate_one(x))

  post_fitness <- function(object, ...) {
    m <- round_theta(object@population, problem)
    keys <- theta_key(m)
    idx <- vapply(keys, tr$lookup, integer(1))
    if (anyNA(idx)) stop("internal: GA population member not in the evaluation cache")
    o <- tr$out[idx, , drop = FALSE]
    v <- violation(o, problem)
    feas <- is.finite(v) & v == 0 & is.finite(o$objective)
    fmax <- if (any(feas)) max(o$objective[feas]) else 0
    vv <- ifelse(is.finite(v), v, 1e6)
    object@fitness <- ifelse(feas, -o$objective, -(fmax + 1 + vv))
    object
  }

  tour <- function(object, ...) GA::gareal_tourSelection(object, k = cfg$tour_k)

  launch <- function(seed_k, k) {
    GA::ga(type = "real-valued", fitness = fitness, lower = unname(lo), upper = unname(hi),
           popSize = pop, pcrossover = cfg$pcrossover, pmutation = cfg$pmutation,
           elitism = elit, selection = tour,
           crossover = sbx_crossover_op(cfg$eta_c),
           mutation = poly_mutation_op(cfg$eta_m),
           # E2u (PI ruling 2026-10-24): tr$e2u_raw is set only by pilot/e2u/R/e2u_mode.R (PILOT_E2U=1); then GA
           # runs without the Deb re-mapping and maximizes -raw objective. Unset (E2, E2c): unchanged.
           postFitness = if (isTRUE(tr$e2u_raw)) NULL else post_fitness, maxiter = maxgen, run = maxgen,
           monitor = FALSE, parallel = FALSE, seed = seed_k)
  }
  rr <- run_with_restarts(tr, search_seed, launch, max_idle_restarts = cfg$max_idle_restarts)
  cfg$max_generations <- maxgen
  opt_result(tr, rr$stop_reason, cfg,
             list(engine = paste0("GA ", utils::packageVersion("GA")), restarts = rr$log))
}
