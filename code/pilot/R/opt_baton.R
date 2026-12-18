# opt_baton.R -- BATON adapter (plan Section 3.4, build step 6; harness-build-spec Section 4).
#
# BATON runs as frozen (BATON 0.4.0 + F0 orchestration at tag 1863cecb). The adapter only
#   (1) builds the F0 call exactly as F0 builds it (P-SA: F0 run_three_stage_warmstart() with
#       F0-CONF; Simon: the bo_calibrate() call parsed from F0
#       scripts/run_multiscenario_simon_validation.R), with seed = search seed;
#   (2) wraps the simulator BATON receives in a logging decorator that calls the simulator
#       unchanged (same arguments, same object, no RNG use, no argument changes) and appends
#       one ledger row per call through evaluate(passthrough = ..., rng_isolate = FALSE);
#   (3) asserts that the constraints, objective and bounds BATON is handed equal the problem
#       object the comparators use (spec Section 4 item 5), counting matched fields;
#   (4) reconstructs a second ledger from BATON's own history n_rep and checks agreement.
#
# Not common random numbers: BATON derives its simulator seeds internally (bo_calibrate:
# seed + eval_counter; F0 validation: seed + 5000 + j; F0 verification: seed + 10000).
#
# Entry points
#   run_baton(problem, n_evals, search_seed, eval_fn = NULL, config)   spec Section 2 shape
#   run_baton_psa(problem, search_seed, run_id, config, decorate)
#   run_baton_simon(problem, search_seed, run_id, config, decorate)
#   baton_decorate(), baton_assert_match(), baton_reconcile()

if (!exists("PILOT_ROOT")) {
  source(file.path(if (nzchar(Sys.getenv("PILOT_ROOT"))) Sys.getenv("PILOT_ROOT") else
    "/home/USER/Downloads/adaptive-trial-bo-paper/pilot", "R", "job_header.R"))
}
if (!exists("pilot_problem")) source(file.path(PILOT_ROOT, "R", "problems.R"))
if (!exists("evaluate")) source(file.path(PILOT_ROOT, "R", "evaluator.R"))

# F0-CONF (manifest Section 1; F0 config/recal_nosnap.yml exported by
# scripts/cluster/recal_config_env.R). BO_N_INIT is not exported here: F0
# run_three_stage_warmstart() does not read it (n_init is passed as an argument, 60 per plan
# Section 3.4, = globals.yml bo_settings.n_init used by the stored cold-start run).
BATON_F0_CONF_ENV <- c(BO_LOW_REPS = "3000", BO_MED_REPS = "5000", BO_HIGH_REPS = "10000",
                       BO_BUDGET_S1 = "700", BO_BUDGET_S2 = "300", BO_BUDGET_S3 = "200",
                       BO_USE_BUFFER = "TRUE", BO_CONSTRAINT_BUFFER = "0.02",
                       BO_VALIDATION_TIER_SIZES = "5,5", BO_VALIDATION_MIN_STOP = "10")

# PI RNG ruling: paired labels stay unchanged, but each BATON run receives a
# separate seed namespace. All frozen stage/validation offsets fit within 100000.
# The 1e9 offset separates BATON from comparator search seeds (label * 1e5 + i).
# Only the root supplied to the frozen implementation changes; its RNG kind,
# simulator calls, within-evaluation coupling, and internal offsets stay intact.
baton_rng_seed <- function(search_seed) {
  if (length(search_seed) != 1L || !is.finite(search_seed) ||
      search_seed != round(search_seed) || search_seed < 1 || search_seed > 10000)
    stop("BATON search label must be an integer in 1:10000")
  as.integer(1e9 + search_seed * 1e5)
}

# Set environment variables for the duration of expr, then restore exactly.
with_env <- function(vars, expr) {
  old <- Sys.getenv(names(vars), unset = NA, names = TRUE)
  do.call(Sys.setenv, as.list(vars))
  on.exit({
    for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(old[[k]]), k))
  }, add = TRUE)
  force(expr)
}

# ---------------------------------------------------------------------------
# Logging decorator (spec Section 4 item 1)
# ---------------------------------------------------------------------------
# dec(...) calls sim_fun(...) with the arguments exactly as received (no defaults filled,
# no copies, no reordering), returns its value unchanged, and re-signals its error
# unchanged. Logging happens after the call: list(...) only reads already-forced
# promises; convert() and evaluate() use no random numbers. Attributes of sim_fun
# (trial_type, scenario_params, ...) are copied so F0 code that reads them is unaffected.
baton_decorate <- function(sim_fun, problem, run_id, search_seed, fid_levels, convert,
                           method = "baton", default_fidelity = "low") {
  force(sim_fun); force(problem); force(run_id); force(search_seed); force(fid_levels)
  force(convert); force(method)
  st <- new.env(parent = emptyenv())
  st$i <- 0L
  dec <- function(...) {
    t0 <- Sys.time()
    res <- tryCatch(sim_fun(...), error = function(e) e)
    wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    a <- list(...)
    nm <- names(a); if (is.null(nm)) nm <- rep("", length(a))
    theta <- if ("theta" %in% nm) a$theta else a[[which(!nzchar(nm))[1]]]
    fidelity <- if ("fidelity" %in% nm) a$fidelity else default_fidelity
    seed <- if ("seed" %in% nm && !is.null(a$seed)) a$seed else NA_real_
    # Exact-mode Simon (P-SIM-X, the faithful F0-SIMON reproduction): F0 handed BATON exact
    # operating characteristics, so no replicates exist; the ledger records R = 0 while
    # BATON's own history keeps its nominal n_rep (fidelity level).
    R <- if (problem$mode == "exact") 0L else as.integer(fid_levels[[fidelity]])
    err <- NULL; out <- NULL
    if (inherits(res, "error")) {
      err <- res
    } else {
      out <- tryCatch(convert(res, theta), error = function(e)
        simpleError(paste("decorator conversion failed:", conditionMessage(e))))
      if (inherits(out, "error")) { err <- out; out <- NULL }
    }
    st$i <- st$i + 1L
    # Selection is identified by F0's validation/verification call sites at any R.
    # Fidelity alone cannot identify selection: Stage 3 searches at high R too.
    purpose <- if (baton_in_selection_call()) "rescreen" else "search"
    evaluate(problem, theta, R, seed, method, run_id, purpose, st$i, rng_isolate = FALSE,
             search_seed = search_seed,
             passthrough = list(out = out, wall_s = wall, error = err,
                                allowed_R = if (problem$mode == "exact") 0L else fid_levels))
    if (inherits(res, "error")) stop(res)
    res
  }
  for (k in setdiff(names(attributes(sim_fun)), "srcref")) attr(dec, k) <- attr(sim_fun, k)
  attr(dec, "pilot_decorator_state") <- st
  dec
}

# TRUE when the current simulator call is made from F0's run_verification_with_percentiles()
# (its wrapper call; capture_percentiles_direct() bypasses the decorator). Read from the call
# stack only; nothing in F0 is altered.
baton_in_verification_call <- function(calls = sys.calls()) {
  any(vapply(calls, function(cl) {
    f <- cl[[1]]
    is.name(f) && identical(as.character(f), "run_verification_with_percentiles")
  }, logical(1)))
}

baton_in_selection_call <- function(calls = sys.calls()) {
  sites <- c("validate_feasible_designs", "validate_feasible_designs_adaptive",
             "run_verification_with_percentiles")
  any(vapply(calls, function(cl) {
    f <- cl[[1]]
    is.name(f) && as.character(f) %in% sites
  }, logical(1)))
}

# ---------------------------------------------------------------------------
# Item 5: what BATON is handed == the comparators' problem object
# ---------------------------------------------------------------------------
baton_assert_match <- function(problem, bounds, constraints, objective, integer_params = NULL,
                               search_R = NULL, tol = 1e-12) {
  n <- 0L; bad <- character(0)
  chk <- function(ok, what) { if (isTRUE(ok)) n <<- n + 1L else bad <<- c(bad, what) }
  bd <- bounds_df(bounds)
  chk(identical(nrow(bd), nrow(problem$bounds)), "bounds: number of parameters")
  for (i in seq_len(min(nrow(bd), nrow(problem$bounds)))) {
    chk(identical(bd$name[i], problem$bounds$name[i]), paste("bounds name", i))
    chk(abs(bd$lower[i] - problem$bounds$lower[i]) <= tol, paste("bounds lower", bd$name[i]))
    chk(abs(bd$upper[i] - problem$bounds$upper[i]) <= tol, paste("bounds upper", bd$name[i]))
  }
  cs <- constraints_df(constraints)
  ps <- problem$constraints_search
  chk(identical(nrow(cs), nrow(ps)), "constraints: count")
  for (i in seq_len(min(nrow(cs), nrow(ps)))) {
    chk(identical(cs$metric[i], ps$metric[i]), paste("constraint metric", i))
    chk(identical(cs$dir[i], ps$dir[i]), paste("constraint dir", cs$metric[i]))
    chk(abs(cs$bound[i] - ps$bound[i]) <= tol, sprintf("constraint bound %s: BATON %.15g vs problem %.15g",
                                                      cs$metric[i], cs$bound[i], ps$bound[i]))
  }
  chk(identical(objective, problem$objective_name), paste("objective", objective, "vs", problem$objective_name))
  if (!is.null(integer_params)) {
    chk(setequal(integer_params, problem$integer_params), "integer params")
  }
  if (!is.null(search_R)) chk(identical(as.integer(search_R), as.integer(problem$R_search)), "search R")
  if (length(bad)) stop("BATON inputs differ from the problem object (", n, " fields matched): ",
                        paste(bad, collapse = "; "))
  invisible(n)
}

# ---------------------------------------------------------------------------
# Item 1/acceptance: ledger vs BATON's own history n_rep
# ---------------------------------------------------------------------------
# hist: BATON history rows in evaluation order (theta list column, objective, n_rep,
# metrics list column). extra: list of calls outside the history (e.g. F0 verification),
# each list(theta, R). Compares row by row: R vs n_rep, theta, objective, power, type1.
baton_reconcile <- function(run_id, hist, problem, extra = list(), tol = 1e-12) {
  d <- utils::read.csv(ledger_path(run_id), stringsAsFactors = FALSE)
  pn <- problem$param_names
  H <- data.frame(R = as.integer(hist$n_rep), objective = as.numeric(hist$objective),
                  power = vapply(hist$metrics, function(m) as.numeric(m[["power"]]), 0),
                  type1 = vapply(hist$metrics, function(m) as.numeric(m[["type1"]]), 0))
  # F0's non-early-exit path drops the theta list column from history_combined and keeps
  # the flattened parameter columns; the early-exit path keeps both.
  TH <- if ("theta" %in% names(hist)) {
    do.call(rbind, lapply(hist$theta, function(t) as.numeric(unlist(t[pn]))))
  } else {
    as.matrix(as.data.frame(hist)[pn])
  }
  dimnames(TH) <- NULL
  for (e in extra) {
    H <- rbind(H, data.frame(R = as.integer(e$R), objective = NA_real_, power = NA_real_, type1 = NA_real_))
    TH <- rbind(TH, as.numeric(unlist(e$theta[pn])))
  }
  LT <- as.matrix(d[paste0("theta_", pn)])
  same_n <- nrow(d) == nrow(H)
  k <- min(nrow(d), nrow(H))
  eqv <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= tol)
  ok_R <- d$R[seq_len(k)] == H$R[seq_len(k)]
  ok_th <- vapply(seq_len(k), function(i) all(abs(LT[i, ] - TH[i, ]) <= tol), TRUE)
  has_out <- !is.na(H$objective[seq_len(k)]) | !is.na(H$power[seq_len(k)])
  ok_obj <- ifelse(has_out, eqv(d$objective[seq_len(k)], H$objective[seq_len(k)]), TRUE)
  ok_pow <- ifelse(has_out, eqv(d$power[seq_len(k)], H$power[seq_len(k)]), TRUE)
  ok_t1 <- ifelse(has_out, eqv(d$type1[seq_len(k)], H$type1[seq_len(k)]), TRUE)
  list(ledger_rows = nrow(d), history_rows = nrow(hist), extra_rows = length(extra),
       ledger_replicates = sum(d$R), history_replicates = sum(as.integer(hist$n_rep)),
       reconstructed_replicates = sum(H$R),
       agree = same_n && all(ok_R) && all(ok_th) && all(ok_obj) && all(ok_pow) && all(ok_t1) &&
         sum(d$R) == sum(H$R),
       n_R_match = sum(ok_R), n_theta_match = sum(ok_th), n_objective_match = sum(ok_obj),
       n_power_match = sum(ok_pow), n_type1_match = sum(ok_t1),
       ledger_by_R = table(d$R), history_by_R = table(hist$n_rep),
       ledger_invalid = sum(d$invalid_design %in% TRUE), ledger_errors = sum(d$error_flag %in% TRUE))
}

# ---------------------------------------------------------------------------
# P-SA: F0 run_three_stage_warmstart() with F0-CONF, cold start
# ---------------------------------------------------------------------------
baton_load_f0_core <- function() {
  if (isTRUE(.pilot_f0$core_loaded)) return(invisible(TRUE))
  f0_load_singlearm()
  # As F0 scripts/run_warmstart_scenarios.R (the production Phase 1 driver) does.
  suppressPackageStartupMessages({ library(tidyverse); library(BATON) })
  with_f0_wd(suppressMessages(suppressWarnings({
    source("R/warmstart_core.R", local = globalenv())
  })))
  .pilot_f0$core_loaded <- TRUE
  invisible(TRUE)
}

# config: budget_s1/s2/s3, n_init (F0-CONF defaults), env (extra BO_* overrides; smoke only),
# scenario_config (TRUE = pass the CSV row as F0 production does).
run_baton_psa <- function(problem, search_seed, run_id, config = list(), decorate = TRUE,
                          method = "baton", verbose = TRUE) {
  if (!pilot_is_f0_problem(problem$id)) stop("run_baton_psa: F0 evolveTrial problem (P-SA, P-TUNE-SA, P-B, P-TUNE-B) required")
  if (!pilot_production() && !search_seed %in% PILOT_TEST_SEEDS) stop("search_seed outside 6001-6999")
  # n_init: 60 on P-SA (pilot); problem$baton_n_init on the E2 between-arm problems (90).
  cfg <- utils::modifyList(list(budget_s1 = 700L, budget_s2 = 300L, budget_s3 = 200L,
                                n_init = problem$baton_n_init %||% 60L,
                                env = character(0), scenario_config = TRUE), config)
  rng_seed <- baton_rng_seed(search_seed)
  env <- BATON_F0_CONF_ENV
  env[c("BO_BUDGET_S1", "BO_BUDGET_S2", "BO_BUDGET_S3")] <- as.character(c(cfg$budget_s1, cfg$budget_s2, cfg$budget_s3))
  if (length(cfg$env)) env[names(cfg$env)] <- as.character(cfg$env)
  baton_load_f0_core()

  # Re-parse the F0 scenario under F0-CONF (buffer on), as production parsed it, with the
  # wrapper's worker count = problem$workers.
  spec <- with_env(c(env, SLURM_CPUS_PER_TASK = as.character(problem$workers)), {
    sc <- with_f0_wd(suppressMessages(suppressWarnings(
      parse_warmstart_scenarios(problem$f0_csv %||% "scenarios/cohortB_singlearm_production.csv", verbose = FALSE))))
    ids <- vapply(sc, function(s) s$scenario_id %||% NA_character_, "")
    sc[[which(ids == problem$scenario_id)]]
  })
  f0_int <- intersect(f0_integer_param_vector(), names(spec$bounds_stage1))
  n_match <- baton_assert_match(problem, spec$bounds_stage1, spec$constraints, spec$objective,
                                integer_params = f0_int, search_R = spec$fidelity_levels[["low"]])
  # Same simulator as the comparators: hand BATON problem$wrapper itself; assert that the
  # re-parsed wrapper carries the same objective weights, normalization and fidelity map.
  we0 <- environment(problem$wrapper); we1 <- environment(spec$wrapper)
  wk <- c("w_null", "w_alt", "w_N", "w_EN", "w_total_n", "stopping_structure", "normalization_bounds",
          "fidelity_levels", "cached_num_workers")
  same_w <- vapply(wk, function(k) identical(we0[[k]], we1[[k]]), TRUE)
  if (!all(same_w)) stop("re-parsed F0 wrapper differs from problem$wrapper in: ", paste(wk[!same_w], collapse = ", "))
  n_match <- n_match + length(wk)

  fid <- problem$fidelity_levels
  W <- problem$wrapper
  if (decorate) {
    W <- baton_decorate(problem$wrapper, problem, run_id, search_seed, fid,
                        convert = problem$convert, method = method)
  }
  out_dir <- file.path(pilot_results_dir(run_id), "f0_out")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  t0 <- Sys.time()
  res <- with_env(c(env, SLURM_CPUS_PER_TASK = as.character(problem$workers)), with_f0_wd(
    run_three_stage_warmstart(
      wrapper = W,
      objective = spec$objective,
      constraints = spec$constraints,
      bounds_stage1 = spec$bounds_stage1,
      bounds_stage2 = spec$bounds_stage2,
      bounds_stage3 = spec$bounds_stage3,
      stage_transition_fn = spec$stage_transition_fn,
      budget_s1 = cfg$budget_s1,
      budget_s2 = cfg$budget_s2,
      budget_s3 = cfg$budget_s3,
      n_init = cfg$n_init,
      batch_size = spec$batch_size,
      fidelity_levels = spec$fidelity_levels,
      fidelity_costs = spec$fidelity_costs,
      initial_history_s1 = NULL,                 # cold start (no donor seeds)
      dimension_reduction = TRUE,                # run_warmstart_scenarios.R default
      importance_threshold = 0.05,               # run_warmstart_scenarios.R default
      verify_fidelity = spec$verify_fidelity,
      results_dir = out_dir,
      scenario_name = spec$scenario_id,
      scenario_config = if (isTRUE(cfg$scenario_config)) spec$scenario_config else NULL,
      seed = rng_seed,
      verbose = verbose)))
  wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  vf <- if (nzchar(env["BO_VERIFY_FIDELITY"] %||% "") && !is.na(env["BO_VERIFY_FIDELITY"])) env[["BO_VERIFY_FIDELITY"]] else spec$verify_fidelity
  list(result = res, n_fields_matched = n_match, config = cfg, env = env, wall_s = wall,
       rng_seed = rng_seed,
       verify_R = as.integer(fid[[vf]]),
       decorated = decorate, n_calls = if (decorate) attr(W, "pilot_decorator_state")$i else NA_integer_)
}

# Report call detection (spec Sections 5-6, PI ruling 2026-10-18), from F0's return only.
# On F0's non-early-exit path run_verification_with_percentiles() first calls the wrapper
# (ledgered by the decorator) and then, when evolveTrial supports return_percentiles and
# scenario_config was passed, capture_percentiles_direct() at the verify R, bypassing the
# decorator. Evidence in the return: early_exit not TRUE, verification metrics present and a
# percentiles list that is not F0's NA placeholder. If the path conditions hold but percentiles
# is NULL, the call was attempted and failed inside F0's tryCatch: still charged (replicates
# may have been spent), flagged "attempted".
baton_report_detect <- function(res, verify_R, scenario_config_passed, search_seed) {
  r <- res
  non_early <- !isTRUE(r$early_exit) && !is.null(r$best_theta) && !is.null(r$verification)
  supports <- tryCatch("return_percentiles" %in% names(formals(evolveTrial::run_scenarios)) ||
                         "return_percentiles" %in% names(formals(evolveTrial::run_simulation_pure)),
                       error = function(e) FALSE)
  pc <- r$percentiles
  placeholder <- is.list(pc) && all(vapply(pc[c("N_null", "N_alt")], function(x) all(is.na(x)), TRUE))
  got <- is.list(pc) && !placeholder
  called <- non_early && isTRUE(scenario_config_passed) && supports
  list(non_early_exit = non_early, supports_percentiles = supports,
       scenario_config_passed = isTRUE(scenario_config_passed),
       percentiles_returned = got, called = called,
       status = if (!called) "not_called" else if (got) "called" else "attempted",
       R = if (called) as.integer(verify_R) else 0L,
       theta = if (called) as.list(r$best_theta) else NULL,
       seed = search_seed + 10000)
}

# The F0 verification call (outside history_combined) is made only when the early-exit
# (validation success) path is not taken: run_verification_with_percentiles(seed + 10000).
baton_psa_extra_calls <- function(res, search_seed) {
  r <- res$result
  if (isTRUE(r$early_exit) || is.null(r$best_theta) || is.null(r$verification)) return(list())
  list(list(theta = as.list(r$best_theta), R = res$verify_R))
}

# ---------------------------------------------------------------------------
# Simon: bo_calibrate() exactly as F0 run_multiscenario_simon_validation.R calls it
# ---------------------------------------------------------------------------
f0_simon_bo_call <- function(problem) {
  f <- file.path(PILOT_F0_DIR, "scripts/run_multiscenario_simon_validation.R")
  ex <- parse(f, keep.source = FALSE)
  consts <- c("BO_BUDGET", "BO_N_INIT", "BO_Q", "BO_PATIENCE", "FIDELITY_LOW", "FIDELITY_MED", "FIDELITY_HIGH")
  cenv <- new.env(parent = baseenv())
  cenv$QUICK_MODE <- FALSE                 # the full (non --quick) configuration
  bo <- NULL
  walk <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% consts) {
        assign(as.character(e[[2]]), eval(e[[3]], cenv), envir = cenv)
      }
      if (identical(e[[1]], as.name("bo_calibrate"))) bo <<- e
      walk_children(e, walk, skip_first = TRUE)
    } else if (is.expression(e) || is.pairlist(e) || is.list(e)) walk_children(e, walk)
  }
  walk(ex)
  miss <- consts[!vapply(consts, exists, TRUE, envir = cenv, inherits = FALSE)]
  if (length(miss) || is.null(bo)) stop("F0 Simon script: could not extract ", paste(c(miss, if (is.null(bo)) "bo_calibrate"), collapse = ", "))
  cfg <- f0_simon_config()
  scen <- cfg$scenarios[cfg$scenarios$scenario_id == problem$simon_scenario, ]
  aenv <- new.env(parent = cenv)
  aenv$scen <- scen
  aenv$bounds <- cfg$bounds                # F0 bounds list, parsed from the same script
  aenv$constraints <- eval(cfg$constraints_expr, list(scen = scen), baseenv())
  aenv$sim_fun_scenario <- NULL            # replaced by the harness MC simulator
  args <- as.list(bo)[-1]
  vals <- lapply(names(args), function(k) if (k == "sim_fun") NULL else eval(args[[k]], aenv))
  names(vals) <- names(args)
  list(args = vals, arg_names = names(args), consts = mget(consts, envir = cenv), scen = scen)
}

# Harness Simon MC evaluator in the F0 sim_fun_scenario shape: function(theta, fidelity, seed),
# returning a plain list (F0's as.list() drops attributes, so BATON applies its default
# binomial variance at n_rep = fidelity level in both). R = BATON's fidelity level.
make_simon_baton_sim <- function(problem, fid_levels) {
  side <- new.env(parent = emptyenv())
  f <- function(theta, fidelity, seed) {
    R <- if (problem$mode == "exact") 0L else as.integer(fid_levels[[fidelity]])
    d <- problem$simulate(theta, R, seed)
    side$last <- d
    as.list(c(power = d$power, type1 = d$type1, EN = d$objective, EN_null = d$objective))
  }
  conv <- function(res, theta) {
    d <- side$last
    if (is.null(d)) stop("no simulator output captured")
    side$last <- NULL
    d
  }
  list(sim = f, convert = conv)
}

run_baton_simon <- function(problem, search_seed, run_id, config = list(), decorate = TRUE,
                            method = "baton", verbose = FALSE) {
  if (!grepl("^P-SIM-MC-|^P-SIM-X-|^P-TUNE-SIM$", problem$id)) stop("run_baton_simon: Simon problem required")
  if (!pilot_production() && !search_seed %in% PILOT_TEST_SEEDS) stop("search_seed outside 6001-6999")
  bc <- f0_simon_bo_call(problem)
  a <- bc$args
  n_match <- baton_assert_match(problem, a$bounds, a$constraints, a$objective)
  fid <- a$fidelity_levels
  ms <- make_simon_baton_sim(problem, fid)
  sim <- ms$sim
  if (decorate) sim <- baton_decorate(ms$sim, problem, run_id, search_seed, fid, convert = ms$convert,
                                      method = method)
  a$sim_fun <- sim
  a$seed <- baton_rng_seed(search_seed)
  for (k in intersect(names(config), c("budget", "n_init"))) a[[k]] <- config[[k]]
  a <- a[bc$arg_names]
  t0 <- Sys.time()
  fit <- if (verbose) do.call(BATON::bo_calibrate, a) else suppressMessages(do.call(BATON::bo_calibrate, a))
  wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  list(result = fit, n_fields_matched = n_match, f0_args = bc, wall_s = wall, decorated = decorate,
       rng_seed = a$seed,
       n_calls = if (decorate) attr(sim, "pilot_decorator_state")$i else NA_integer_)
}

# ---------------------------------------------------------------------------
# Spec Section 2 shape. n_evals is not a BATON input (BATON stops itself under its own
# budget/patience rules); it is recorded only. eval_fn is not used: BATON calls its own
# simulator through the logging decorator.
# ---------------------------------------------------------------------------
run_baton <- function(problem, n_evals = NA_integer_, search_seed, eval_fn = NULL, config = list()) {
  run_id <- config$run_id %||% stop("config$run_id required")
  r <- if (pilot_is_f0_problem(problem$id)) {
    run_baton_psa(problem, search_seed, run_id, config$baton %||% list())
  } else {
    run_baton_simon(problem, search_seed, run_id, config$baton %||% list())
  }
  h <- if (!is.null(r$result$history_combined)) r$result$history_combined else r$result$history
  h <- as.data.frame(h)
  if ("stage" %in% names(h)) h <- h[h$stage != "validation", , drop = FALSE]
  P <- if ("theta" %in% names(h)) {
    do.call(rbind, lapply(h$theta, function(t) as.data.frame(as.list(unlist(t[problem$param_names])))))
  } else h[problem$param_names]
  pw <- vapply(h$metrics, function(m) as.numeric(m[["power"]]), 0)
  t1 <- vapply(h$metrics, function(m) as.numeric(m[["type1"]]), 0)
  hist <- data.frame(eval_index = seq_len(nrow(h)), P, objective = h$objective, power = pw, type1 = t1,
                     search_feasible = h$feasible, R = h$n_rep, check.names = FALSE)
  list(history = hist, n_evals_used = nrow(hist), stop_reason = "baton_internal", config = config,
       baton = r)
}
