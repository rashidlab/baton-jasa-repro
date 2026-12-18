# opt_pso.R
# PSO arm, labeled "PSO (globpso)" (eleventh ruling, 2026-10-18; manifest Section 3 table).
#
# Engine: globpso::globpso() (CRAN globpso 1.3.1, P-Y Chen and R-B Chen), installed in the
# isolated comparator library PILOT_COMP_LIB (default /home/USER/R_libs_frozen/jasa_r1_pilot_comp), called
# UNALTERED. globpso is the PSO engine GBOP2 calls; this arm is never labeled or described
# as GBOP2 (GBOP2's drivers take G-BOP2 design specifications only, with a hard-wired
# objective; docs/reviews/jasa_round1/pso-arm-decision.md). The earlier pso::psoptim
# (SPSO 2007) path is removed; there is one PSO comparator.
#
# Settings
#   PSO_INFO  : getPSOInfo(psoType, freeRun = 1, nSwarm, maxIter). Every other getPSOInfo
#               argument stays at its default, the defaults GBOP2 uses: c1 = c2 = 2.05,
#               inertia w0 1.2 to w1 0.2 (w_var 0.8), velocity clamp vk 4, tol 1e-6
#               (inactive at freeRun = 1), quantum/dexp constants at their defaults.
#   psoType   : config$pso_type in {basic, quantum, dexp} (GBOP2's pso_method "default",
#               "quantum", "dexp").
#   nSwarm    : config$n_swarm.
#   maxIter   : chosen per launch so that nSwarm x (maxIter + 1) >= the remaining budget
#               (globpso makes exactly nSwarm x (maxIter + 1) objective calls).
#   seed      : globpso's own `seed` argument (globpso calls set.seed(seed) itself) =
#               the method's seeded stream for launch k, search_seed + 100003 k
#               (opt_common.R run_with_restarts, the harness convention for every method).
#   init/fixed: NULL (globpso's own random initial swarm; no fixed dimensions).
#
# Harness framework (opt_common.R, common to every metaheuristic; NOT GBOP2's procedure):
#   * rounding of integer parameters at evaluation; globpso works on the continuous box;
#   * the common Deb-based score (tr$penalized): feasible -> objective, infeasible ->
#     fixed anchor (upper bound of the maximum-sample-size parameter) + 1 + violation. No
#     tunable penalty coefficient. GBOP2's death penalty (999) is not used;
#   * dedup cache: a re-proposed rounded design returns its stored outputs, not simulated,
#     not counted;
#   * exact n_evals: after the n_evals-th evaluation, every further globpso call returns
#     without simulating (value Inf). No R condition is thrown through globpso's compiled
#     loop; the stop is signalled in R after globpso returns;
#   * relaunch when a launch ends before the budget is spent (cache hits); `stalled` stop
#     after max_idle_restarts consecutive launches without a new evaluation. The stall
#     guard (max_consec_hits consecutive cache hits) makes the rest of that launch return
#     without simulating, then relaunches;
#   * RNG: globpso draws from R's global RNG. The tracker saves and restores .Random.seed
#     around every eval_fn call (and the evaluator does too, rng_isolate = TRUE), so the
#     simulator's set.seed() cannot alter globpso's trajectory (tested).
#   * Seeding: fresh simulation seed per evaluation (evaluator: search_seed x 1e5 + i).
#     GBOP2's fixed-seed common random numbers are NOT reproduced (eleventh ruling).

run_pso <- function(problem, n_evals, search_seed, eval_fn, config = list()) {
  if (!requireNamespace("globpso", quietly = TRUE)) {
    stop("package globpso not available (pilot comparator library)")
  }
  defaults <- list(pso_type = "basic", n_swarm = 16L, dedup = TRUE,
                   max_consec_hits = 5000L, max_idle_restarts = 5L)
  cfg <- opt_merge_config(defaults, config, "pso")
  if (!cfg$pso_type %in% c("basic", "quantum", "dexp")) {
    stop("config$pso_type must be 'basic', 'quantum' or 'dexp'")
  }
  n_swarm <- as.integer(cfg$n_swarm)
  if (is.na(n_swarm) || n_swarm < 2L) stop("config$n_swarm must be an integer >= 2")
  tr <- make_budget_tracker(problem, eval_fn, n_evals, dedup = cfg$dedup,
                            max_consec_hits = cfg$max_consec_hits)
  lo <- unname(opt_lower(problem)); hi <- unname(opt_upper(problem))
  cnt <- new.env(parent = emptyenv())
  cnt$calls <- 0L; cnt$post_budget <- 0L; cnt$post_stall <- 0L
  cnt$launch_stalled <- FALSE

  fn <- function(x) {
    cnt$calls <- cnt$calls + 1L
    if (isTRUE(tr$exhausted)) { cnt$post_budget <- cnt$post_budget + 1L; return(Inf) }
    if (isTRUE(cnt$launch_stalled)) { cnt$post_stall <- cnt$post_stall + 1L; return(Inf) }
    r <- tryCatch(tr$evaluate_one(x),
                  opt_budget_exhausted = function(e) tr$row_result(nrow(tr$X)),
                  opt_stalled = function(e) {
                    cnt$launch_stalled <- TRUE
                    m <- round_theta(as_theta_matrix(x, problem), problem)
                    tr$row_result(tr$lookup(theta_key(m)))
                  })
    tr$penalized(r)
  }

  launches <- list()
  launch <- function(seed_k, k) {
    rem <- tr$n_evals - tr$used
    max_iter <- max(1L, as.integer(ceiling(rem / n_swarm)) - 1L)
    info <- globpso::getPSOInfo(nSwarm = n_swarm, maxIter = max_iter,
                                psoType = cfg$pso_type, freeRun = 1)
    cnt$launch_stalled <- FALSE
    calls0 <- cnt$calls
    globpso::globpso(objFunc = fn, lower = lo, upper = hi, PSO_INFO = info,
                     seed = seed_k, verbose = FALSE)
    launches[[length(launches) + 1L]] <<- data.frame(
      restart = k, seed = seed_k, max_iter = max_iter, remaining_at_launch = rem,
      globpso_calls = cnt$calls - calls0)
    # Signal the stop in R (never through globpso's compiled loop).
    if (isTRUE(tr$exhausted)) stop(opt_condition("opt_budget_exhausted", "n_evals reached"))
    if (isTRUE(cnt$launch_stalled)) {
      tr$stalled <- TRUE
      stop(opt_condition("opt_stalled", "consecutive cache hits reached the stall guard"))
    }
    invisible(NULL)
  }
  rr <- run_with_restarts(tr, search_seed, launch, max_idle_restarts = cfg$max_idle_restarts)
  opt_result(tr, rr$stop_reason, cfg,
             list(engine = paste0("globpso ", utils::packageVersion("globpso"), " globpso()"),
                  label = "PSO (globpso)", restarts = rr$log,
                  launches = do.call(rbind, launches),
                  globpso_calls = cnt$calls, post_budget_calls = cnt$post_budget,
                  post_stall_calls = cnt$post_stall))
}
