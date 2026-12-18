# run_pilot_run.R -- driver for ONE pilot run (method x problem x seed). Launch only through
# pilot/bin/run_job.sh (explicit env, registry port, cgroup scope), under the watchdog:
#
#   pilot/bin/run_job.sh --class sim --step T2 --watchdog <cap_core_h> --record <records.csv> \
#       --arm diag --run-id <run_id> <job> <cpus> pilot/bin/run_pilot_run.R key=value ...
#
# Keys
#   phase=search_select|certify    (default search_select)
#   method=baton|cbo|random|ga|pso|sa   problem=<pilot problem id>   seed=<search seed>
#   run_id=<id>   workers=<int>    n_evals=<int> (comparators; BATON stops itself)
#   cert=all|none                  certify every selected design in this job (default all)
#   cert_policy=P1-k3|all          certify phase: certify the design this policy selected at the
#                                  final checkpoint (falls back through P1-k10, P0 if NA; SMOKE
#                                  shortcut), or `all`: every distinct selected design (production
#                                  default; the only value accepted with PILOT_PRODUCTION=1)
#   dry_run=1                      validate the arguments (production lock included), build the
#                                  problem and configuration, then stop before any simulator call
#   rescreen_k_max=10              smoke economy: P1 policies with k above this are skipped (recorded)
#   config_id=<grid id>            frozen tuning-grid configuration (default: simplicity rank 1)
#   smoke_n_init=<int>             cBO only, SMOKE ONLY, labeled in the run state and the log
#   baton_budget=, baton_n_init=   BATON Simon smoke budget (bo_calibrate budget / n_init)
#   reuse_from=<run_id>            BATON P-SA: adopt a finished BATON run (no new BATON search)
#   cert_seeds_test=a:b            smoke certification seeds (must lie in 6001-6999); production
#                                  leaves it unset and the problem's 9001-9005 apply (locked
#                                  unless PILOT_PRODUCTION=1)
#   tuning_offset=<replicates>     the method's tuning replicates / 5 (default 0)
# With PILOT_PRODUCTION=1, driver_production_guard() refuses every smoke-only setting before any
# simulator call (rescreen_k_max < 10, non-problem-specific n_init, reduced BATON budgets,
# certification seeds other than 9001-9005, single-design certification).
root <- Sys.getenv("PILOT_ROOT")
source(file.path(root, "R", "job_header.R")); hdr <- pilot_job_header()
source(file.path(root, "R", "run_driver.R")); pilot_source_all()
# E2c (PI ruling 2026-10-23b): with PILOT_E2C=1 only, switch the simulator to the Tier 1 corrected model and the
# certification to the ruling's rule, in this process, before any problem is built (pilot/e2c/R/e2c_engine.R).
if (identical(Sys.getenv("PILOT_E2C"), "1")) { source(file.path(root, "e2c", "R", "e2c_engine.R")); e2c_activate() }
# E2u (PI ruling 2026-10-24): with PILOT_E2U=1 only (requires PILOT_E2C=1), the comparators minimize the raw objective and
# select by it (pilot/e2u/R/e2u_mode.R). Unset: nothing here runs.
if (identical(Sys.getenv("PILOT_E2U"), "1")) { source(file.path(root, "e2u", "R", "e2u_mode.R")); e2u_activate() }

kv <- commandArgs(TRUE)
if (!length(kv) || !all(grepl("^[a-z_0-9]+=", kv))) stop("arguments must be key=value")
A <- stats::setNames(sub("^[^=]*=", "", kv), sub("=.*$", "", kv))
known <- c("phase", "method", "problem", "seed", "run_id", "workers", "n_evals", "cert", "cert_policy",
           "rescreen_k_max", "config_id", "smoke_n_init", "baton_budget", "baton_n_init", "reuse_from",
           "cert_seeds_test", "tuning_offset", "dry_run")
if (length(setdiff(names(A), known))) stop("unknown key(s): ", paste(setdiff(names(A), known), collapse = ", "))
req <- function(k) { if (is.na(A[k]) || !nzchar(A[k])) stop("key ", k, " is required"); A[[k]] }
opt <- function(k, default = NULL) if (is.na(A[k])) default else A[[k]]
phase <- opt("phase", "search_select")
dry_run <- identical(opt("dry_run", "0"), "1")
prod <- pilot_production()
# Production lock: refuse every smoke-only setting before anything else (no simulator call).
driver_production_guard(A, phase, if (phase == "search_select") opt("problem") else
  read_state(req("run_id"))$meta$problem)
run_id <- req("run_id")
workers <- as.integer(req("workers"))
if (!identical(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK")), workers) && workers > 1)
  stop("workers ", workers, " != job cpus ", Sys.getenv("SLURM_CPUS_PER_TASK"))

t_start <- Sys.time()
if (phase == "search_select") {
  if (file.exists(file.path(PILOT_RESULTS, run_id, "sim_ledger.csv"))) stop("run exists: ", run_id)
  method <- req("method"); pid <- req("problem"); seed <- as.integer(req("seed"))
  problem <- pilot_problem(pid, workers)
  mc <- driver_method_config(method, problem, opt("config_id"), if (!is.null(opt("smoke_n_init"))) as.integer(opt("smoke_n_init")))
  cst <- opt("cert_seeds_test"); cst <- if (is.null(cst)) NULL else eval(parse(text = cst))
  bcfg <- list()
  if (!is.null(opt("baton_budget"))) bcfg$budget <- as.integer(opt("baton_budget"))
  if (!is.null(opt("baton_n_init"))) bcfg$n_init <- as.integer(opt("baton_n_init"))
  state <- list(meta = list(run_id = run_id, method = method, problem = pid, seed = seed, workers = workers,
                            n_evals = if (method == "baton") NA_integer_ else as.integer(req("n_evals")),
                            config = mc$config, config_id = mc$config_id, grid_n_init = mc$grid_n_init,
                            cbo_n_init_required = if (method == "cbo") cbo_n_init_for(problem) else NA,
                            smoke_labels = c(if (!is.null(opt("smoke_n_init"))) mc$config$smoke_n_init_label,
                                             if (length(bcfg)) sprintf("T2 SMOKE ONLY: BATON budget %s n_init %s", bcfg$budget %||% "F0", bcfg$n_init %||% "F0"),
                                             if (!is.null(cst)) sprintf("T2 SMOKE ONLY: certification seeds %s", paste(range(cst), collapse = "-"))),
                            baton_config = bcfg, reuse_from = opt("reuse_from"), cert_seeds_test = cst,
                            tuning_offset = as.numeric(opt("tuning_offset", "0")),
                            rescreen_k_max = as.integer(opt("rescreen_k_max", "10")),
                            header = hdr),
                rescreen = list(), certs = list())
  if (exists("e2c_smoke_labels")) state$meta$smoke_labels <- c(state$meta$smoke_labels, e2c_smoke_labels())
  if (exists("e2u_state_meta", mode = "function")) state$meta$e2u <- e2u_state_meta()
  dir.create(file.path(PILOT_RESULTS, run_id), showWarnings = FALSE)
  state$fairness <- fairness_fingerprint(problem)
  if (method == "cbo") cat(sprintf("cBO n_init: grid %s, problem-specific %d, used %d%s\n", mc$grid_n_init,
                                   cbo_n_init_for(problem), as.integer(mc$config$n_init),
                                   if (!is.null(mc$config$smoke_n_init_label)) paste0(" [", mc$config$smoke_n_init_label, "]") else ""))
  first_row <- 1L
  if (dry_run) {
    cat(sprintf("DRY RUN OK: phase %s method %s problem %s seed %d workers %d production %s config %s; stopped before the first simulator call\n",
                phase, method, pid, seed, workers, prod, mc$config_id %||% "NA"))
    unlink(file.path(PILOT_RESULTS, run_id), recursive = TRUE)
    quit(save = "no", status = 0)
  }
  state <- driver_search(state, problem)
  state <- driver_error_gate(state, read_ledger(run_id))   # breakage 9: >2% errored = defect, exit non-zero
  # Rows this job did not simulate: an adopted BATON run's ledger and its report row (the
  # reporting call ran inside the adopted run's job).
  excl <- if (!is.null(state$meta$reuse_from)) c(state$baton$own_rows, state$baton$report_row) else integer(0)
  state <- driver_select(state, problem, cert = opt("cert", "all"), rescreen_k_max = state$meta$rescreen_k_max)
  state <- driver_error_gate(state, read_ledger(run_id))
} else if (phase == "certify") {
  state <- read_state(run_id)
  cst <- opt("cert_seeds_test")
  if (!is.null(cst)) {
    state$meta$cert_seeds_test <- eval(parse(text = cst))
    state$meta$smoke_labels <- c(state$meta$smoke_labels, sprintf("T2 SMOKE ONLY: certification seeds %s", cst))
  }
  problem <- pilot_problem(state$meta$problem, workers)
  fp <- fairness_fingerprint(problem)
  if (!identical(fp, state$fairness)) stop("fairness fingerprint at certification differs from the search phase")
  d0 <- read_ledger(run_id); first_row <- max(d0$row_id) + 1L; excl <- integer(0)
  nck <- length(state$checkpoints$positions)
  cpol <- opt("cert_policy", if (prod) "all" else "P1-k3")
  if (identical(cpol, "all")) {
    if (dry_run) {
      cat(sprintf("DRY RUN OK: phase certify run %s cert_policy all production %s; stopped before the first simulator call\n", run_id, prod))
      quit(save = "no", status = 0)
    }
    cat(sprintf("certifying every distinct selected design with %d workers\n", workers))
    state <- certify_all_selected(state, problem)
    state$certified_policy <- "all"
  } else {
    pol <- NULL
    for (p in unique(c(cpol, "P1-k10", "P0"))) {
      s <- state$selections[[paste(p, nck)]]
      if (!is.null(s) && !is.null(s$key)) { pol <- p; break }
    }
    if (is.null(pol)) stop("no selected design to certify")
    s <- state$selections[[paste(pol, nck)]]
    if (dry_run) {
      cat(sprintf("DRY RUN OK: phase certify run %s policy %s; stopped before the first simulator call\n", run_id, pol))
      quit(save = "no", status = 0)
    }
    cat(sprintf("certifying the %s selection at checkpoint %d with %d workers (SMOKE shortcut)\n", pol, nck, workers))
    state <- certify_design(state, problem, s$key, s$theta)
    state$certified_policy <- pol
  }
  state <- driver_error_gate(state, read_ledger(run_id))
} else stop("unknown phase ", phase)

notes <- build_charges(state, problem)
state$charge_notes <- notes
lc <- check_ledger(run_id, problem$param_names)
cc <- check_charges(state, problem)
state$checks <- list(ledger = lc, charges = cc)
state$cost_run <- run_cost_breakdown(run_id)
write_state(state, run_id)
state$cost_curves <- curve_final_breakdown(run_id)
write_state(state, run_id)
jb <- write_job_breakdown(run_id, first_row, excl)

cat("\n== T2 RUN SUMMARY ==\n")
cat(sprintf("run %s phase %s method %s problem %s seed %d workers %d wall %.1f s\n", run_id, phase,
            state$meta$method, state$meta$problem, state$meta$seed, workers,
            as.numeric(difftime(Sys.time(), t_start, units = "secs"))))
if (length(state$meta$smoke_labels)) cat("smoke labels:", paste(state$meta$smoke_labels, collapse = "; "), "\n")
cat(sprintf("ledger ok %s rows %d replicates %d errors %d invalid %d; charge rows %d; charge assertions %d\n",
            lc$ok, lc$n_rows, lc$replicates, lc$errors, lc$invalid, lc$n_charge_rows, cc$n_assertions))
if (!is.null(cc$acceptance_4_4)) with(cc$acceptance_4_4, cat(sprintf(
  "manifest 4.4: search evaluations %d (n_evals %d); search replicates %d (expected %d)\n",
  search_evaluations, n_evals, search_replicates, expected_replicates)))
if (!is.null(cc$acceptance_4_4$unspent)) cat(sprintf("grid: lattice %d points, unspent %d of n_evals %d\n",
  cc$acceptance_4_4$n_evals_expected, cc$acceptance_4_4$unspent, cc$acceptance_4_4$n_evals))
if (state$meta$method == "baton") cat(sprintf("BATON fields matched %s; report %s (R %d)\n",
                                              state$baton$n_fields_matched, state$baton$report$status, state$baton$report$R))
cat("run cost (spent):\n"); print(state$cost_run[, c(COST_CATEGORIES, "total_workflow", "evaluations_search", "alloc_core_h_ledger")], row.names = FALSE)
cat("curve cost (charged, final checkpoint):\n"); print(state$cost_curves[, c("policy", "checkpoint", COST_CATEGORIES, "total_workflow")], row.names = FALSE)
if (!is.null(jb)) { cat("job breakdown (watchdog record):\n"); print(jb) }
for (p in names(notes)) if (length(notes[[p]])) cat(p, ":", paste(unique(notes[[p]]), collapse = "; "), "\n")
cat("T2 RUN DONE\n")
