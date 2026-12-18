# test_e2u_driver.R -- desktop driver-level test of E2u with a stub simulator behind the real P-B problem object (no
# evolveTrial call). Runs the harness path of run_pilot_run.R (driver_search, error gate, driver_select with cert = none,
# then the certification phase: fairness check, certify_all_selected, build_charges, check_ledger, check_charges) in
# production mode (PILOT_PRODUCTION=1, seeds 1001-1005) under a temporary results root.
#   Rscript test_e2u_driver.R e2u   <pilot root> <results root> <E2c results root> [methods] [seeds]
#   Rscript test_e2u_driver.R plain <pilot root> <results root> <E2c results root> [methods] [seeds] [n_evals]
# e2u: E2u activated over a desktop stand-in for e2c_activate() (breakage items 3, 4, 6, 12 inputs); n_evals = 282.
# plain: PILOT_E2U unset, no E2u file sourced (item 1 at driver level: run once with the HEAD tree, once with the working
# tree, and compare the outputs). Stub: power rises with total_n, type I falls with eff; the raw objective's minimum
# (small total_n, high fut) is infeasible.
a <- commandArgs(TRUE)
mode <- a[1]; root <- normalizePath(a[2]); res_root <- a[3]; e2c_res <- normalizePath(a[4])
methods <- if (length(a) >= 5 && nzchar(a[5])) strsplit(a[5], ",")[[1]] else c("pso", "ga", "sa")
seeds <- if (length(a) >= 6 && nzchar(a[6])) as.integer(strsplit(a[6], ",")[[1]]) else 1001:1005
n_evals <- if (length(a) >= 7) as.integer(a[7]) else 282L
stopifnot(mode %in% c("e2u", "plain"), !dir.exists(res_root))
dir.create(res_root, recursive = TRUE)
lib_comp <- "/home/USER/R_libs_frozen/jasa_r1_pilot_comp"
if (dir.exists(lib_comp)) .libPaths(c(lib_comp, .libPaths()))
Sys.unsetenv(c("PILOT_E2U", "PILOT_E2C", "PILOT_JOB_CPUS"))
Sys.setenv(PILOT_ROOT = root, PILOT_RESULTS = normalizePath(res_root), PILOT_PRODUCTION = "1")
source(file.path(root, "R", "job_header.R")); source(file.path(root, "R", "run_driver.R")); pilot_source_all()
PILOT_PB_STORED <- sub(dirname(PILOT_ROOT), "/home/USER/Downloads/adaptive-trial-bo-paper", PILOT_PB_STORED, fixed = TRUE)

# Stub simulator inside the real P-B problem: the simulate/convert closure's `wrapper` is replaced by a stub carrying the
# real wrapper's closure values (weights, normalization), so convert() and the F0 objective block run unchanged.
pp_real <- pilot_problem
pilot_problem <- function(id, workers) {
  p <- pp_real(id, workers)
  se <- environment(p$simulate)
  real <- get("wrapper", envir = se)
  e <- new.env(parent = globalenv())
  for (k in ls(environment(real), all.names = TRUE)) assign(k, get(k, environment(real)), envir = e)
  e$real_wrapper <- real; e$fidx <- p$fidelity_levels
  stub <- function(theta, fidelity = "low", seed = NULL, ...) {
    if (!is.null(seed)) set.seed(seed)
    R <- fidx[[fidelity]]
    z <- (theta$total_n - 80) / 90
    pp <- stats::plogis(-1.2 + 4 * z - 3 * (theta$fut - 0.2))
    pt <- 0.04 + 0.08 * (0.99 - theta$eff) / 0.04
    power <- stats::rbinom(1, R, pp) / R; type1 <- stats::rbinom(1, R, pt) / R
    EN_null <- theta$total_n * (0.3 + 0.6 * (1 - theta$fut)) + stats::rnorm(1, 0, 0.5)
    EN_alt <- theta$total_n * (0.8 + 0.1 * theta$eff) + stats::rnorm(1, 0, 0.5)
    ob <- f0_objective(f0_theta_with_weights(real_wrapper, theta), EN_null, EN_alt)
    m <- c(power = power, type1 = type1, EN_null = EN_null, EN_alt = EN_alt, EN = unname(ob[["EN"]]),
           weighted_EN_N = unname(ob[["weighted_EN_N"]]))
    attr(m, "variance") <- c(power = power * (1 - power) / R, type1 = type1 * (1 - type1) / R, EN = 0.25, weighted_EN_N = 0.25)
    attr(m, "n_rep") <- R
    m
  }
  environment(stub) <- e
  assign("wrapper", stub, envir = se)
  p$cert_seeds <- 940001:940010                       # as e2c_activate() sets them (E2C_CERT_SEEDS)
  p
}

if (mode == "e2u") {
  Sys.setenv(PILOT_E2C = "1", PILOT_E2U = "1", PILOT_E2C_FREEZE = file.path(root, "e2c", "E2C_FREEZE.md"),
             PILOT_E2U_FREEZE = file.path(root, "e2u", "E2U_FREEZE.md"))
  source(file.path(root, "e2c", "R", "e2c_engine.R"))
  invisible(e2c_freeze()); E2C$active <- TRUE         # desktop stand-in: the Tier 1 engine is a the shared university cluster object (smoke, item 5)
  assign("pool_and_classify", e2c_pool_and_classify, envir = globalenv())
  source(file.path(root, "e2u", "R", "e2u_mode.R"))
  e2u_activate(run_id = "unset")
}
cfg_id <- c(pso = "pso-8", ga = "ga-4", sa = "sa-s3")
prefix <- if (mode == "e2u") "PBU" else "PB"

run_one <- function(method, seed) {
  run_id <- sprintf("%s-%s-%d", prefix, method, seed)
  if (mode == "e2u") E2U$run_id <- run_id             # one process runs several runs here; run_pilot_run.R runs one
  problem <- pilot_problem("P-B", 16L)
  mc <- driver_method_config(method, problem, cfg_id[[method]])
  state <- list(meta = list(run_id = run_id, method = method, problem = "P-B", seed = seed, workers = 16L,
                            n_evals = n_evals, config = mc$config, config_id = mc$config_id, grid_n_init = mc$grid_n_init,
                            cbo_n_init_required = NA, smoke_labels = character(0), baton_config = list(), reuse_from = NULL,
                            cert_seeds_test = NULL, tuning_offset = 0, rescreen_k_max = 10L, header = NULL),
                rescreen = list(), certs = list())
  if (exists("e2u_state_meta", mode = "function")) state$meta$e2u <- e2u_state_meta()
  dir.create(file.path(PILOT_RESULTS, run_id), showWarnings = FALSE)
  state$fairness <- fairness_fingerprint(problem)
  state <- driver_search(state, problem)
  state <- driver_error_gate(state, read_ledger(run_id))
  state <- driver_select(state, problem, cert = "none", rescreen_k_max = 10L)
  state <- driver_error_gate(state, read_ledger(run_id))
  problem <- pilot_problem("P-B", 19L)
  if (!identical(fairness_fingerprint(problem), state$fairness)) stop("fairness fingerprint differs at certification")
  state <- certify_all_selected(state, problem); state$certified_policy <- "all"
  state$charge_notes <- build_charges(state, problem)
  state$checks <- list(ledger = check_ledger(run_id, problem$param_names), charges = check_charges(state, problem))
  write_state(state, run_id)
  d <- read_ledger(run_id)
  cat(sprintf("RUN %s: search %d rescreen %d cert %d rows; policies %s; selections %s; certs %s; ledger ok %s; charge assertions %d\n",
              run_id, sum(d$purpose == "search"), sum(d$purpose == "rescreen"), sum(d$purpose == "cert"),
              paste(state$policies, collapse = ","), paste(names(state$selections), collapse = ","),
              paste(vapply(state$certs, `[[`, "", "status"), collapse = ","), state$checks$ledger$ok, state$checks$charges$n_assertions))
  invisible(state)
}
for (m in methods) for (s in seeds) run_one(m, s)
cat("DRIVER TEST DONE\n")
