# recal_search.R -- Stage II seamless recalibration, one philosophy per process (SEAMLESS-FEASIBILITY-PLAN.md
# Section 4.1; rulings 2026-10-21j, 2026-10-21k). The historical executed method, unchanged except as the plan states:
#   BATON v0.4.0 through F0 (1863cecb) run_three_stage_warmstart(), as F0 scripts/run_warmstart_scenarios.R calls it
#   (sequential path, no future plan: BATON 0.4.0 evaluates in-process), with the campaign settings of
#   config/recal_nosnap.yml (R 3,000 / 5,000 / 10,000, budgets 700 / 300 / 200, buffer 0.02, gate tiers "5,5" with
#   min_stop 10 = top-10 re-screen at R 10,000), eci, q 3, pool 2000 (BATON defaults), n_init 100 (CSV).
# Changes (plan Section 4.1):
#   - Weibull 1.3 engine: pilot/verify/R/verify_m1_switch.R installed in THIS process before any evaluation; the
#     evolveTrial worker split is mclapply (fork), so workers inherit it. Per-call echo -> <out>/switch_calls.tsv;
#     one row per wrapper call -> <out>/evals.csv (theta, metrics, engine echo, call site).
#   - BATON seed from the staged CSV `seed` column (50001 / 51001 / 52001 / 53001).
#   - Warm start: staged/warm_start.csv (all 300 Stage I evaluations, Stage I Weibull outcomes at R 3,000: the 100
#     historical LHS points re-evaluated, 100 new LHS points, PERT points, the four frozen vectors) enters as
#     initial_history_s1; with budget 700 up to 400 BO evaluations follow. Rows are built with BATON:::record_evaluation from the stored
#     outcomes (exact BATON schema), objective = the wrapper's weighted_EN_N formula with this philosophy's weights.
#     In BATON 0.4.0 an initial_history replaces the LHS initial design (bo_calibrate.R:351-511, n_init ignored);
#     the 200 LHS rows of the warm start stand in for it (coordinator decision 2+3).
#   - Gate at nominal type1_between <= 0.10: F0 unbuffer_constraints() adds back the full buffer to the half-buffered
#     type1_between (0.0942 -> 0.1058, gate1-fidelity-diagnosis.md:64-69); it is wrapped here so the gate checks 0.10.
#   - Objective: the historical metric per philosophy (OBJ below; EN_total for H0 / balanced / H1, weighted_EN_N for
#     minimax), as parsed by F0. Objective weights: the parser's explicit w_0 -> w_null, w_1 -> w_alt mapping (F0 scenario_parser.R:211-236),
#     never build_wrapper on raw CSV rows; every task asserts the four wrappers' weights against Section 1.4.
#   Rscript recal_search.R --scenario <sid> --out <dir> [--smoke-R <n> --smoke-extra <k>]
# Environment: VERIFY_ROOT (switch), VERIFY_F0_DIR (F0 worktree), VERIFY_EXPECTED_LIB (M1 evolveTrial library),
# RECAL_ROOT (pilot/recal: staged/), SLURM_CPUS_PER_TASK (workers).
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
SID <- opt("--scenario"); OUT <- opt("--out")
SMOKE_R <- as.integer(opt("--smoke-R", "0")); SMOKE_EXTRA <- as.integer(opt("--smoke-extra", "6"))
VR <- Sys.getenv("VERIFY_ROOT"); F0 <- Sys.getenv("VERIFY_F0_DIR"); LIB <- Sys.getenv("VERIFY_EXPECTED_LIB")
RR <- Sys.getenv("RECAL_ROOT")
stopifnot(nzchar(VR), nzchar(F0), nzchar(LIB), nzchar(RR))
if (dir.exists(OUT) && length(list.files(OUT))) stop("output directory not empty: ", OUT)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); OUT <- normalizePath(OUT)   # absolute: F0 is the cwd during the run
F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
if (!identical(system2("git", c("-C", F0, "rev-parse", "HEAD"), stdout = TRUE), F0_SHA)) stop("F0 worktree not at 1863cecb")
if (length(system2("git", c("-C", F0, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE))) stop("F0 worktree has modified tracked files")
CSV <- file.path(RR, "staged", "cohortB_hybrid_recal.csv"); WS <- file.path(RR, "staged", "warm_start.csv")
SW <- file.path(VR, "R", "verify_m1_switch.R")

# Section 1.1 bounds, 1.3 stored (buffered, R 3,000) constraints, 1.4 weights (w_N regularized to [0.01, 0.99];
# minimax w_null = w_alt = 0.5, scenario_configs.R:175), Section 4.1 seeds.
BOUNDS <- list(eff_sa = c(0.75, 0.95), fut_sa = c(0.15, 0.40), ev_sa = c(15, 30), nmax_sa = c(20, 100),
               pp_go = c(0.55, 0.85), pp_nogo = c(0.15, 0.35), eff_ba = c(0.80, 0.99), fut_ba = c(0.01, 0.10),
               ev_ba = c(15, 50), n_add_ba = c(5, 40), hr_margin = c(0.00, 0.25), prior_strength = c(0.20, 0.80),
               n_intervals = c(3, 10))
CONS <- c(power = 0.8115, type1 = 0.0885, type1_between = 0.0942, P_conversion = 0.5115, P_conversion_null = 0.0885)
GATE <- c(power = 0.80, type1 = 0.10, type1_between = 0.10, P_conversion = 0.50, P_conversion_null = 0.10)
WEIGHTS <- rbind(cohortB_hybrid_minimax_bidir = c(w_N = 0.99, w_null = 0.5, w_alt = 0.5),
                 cohortB_hybrid_H0_bidir = c(w_N = 0.01, w_null = 1, w_alt = 0),
                 cohortB_hybrid_balanced_bidir = c(w_N = 0.01, w_null = 0.5, w_alt = 0.5),
                 cohortB_hybrid_H1_bidir = c(w_N = 0.01, w_null = 0, w_alt = 1))
SEEDS <- c(cohortB_hybrid_minimax_bidir = 50001L, cohortB_hybrid_H0_bidir = 51001L,
           cohortB_hybrid_balanced_bidir = 52001L, cohortB_hybrid_H1_bidir = 53001L)
# Historical objective metric (stored fit_stage1$policies, pipeline_v04 2026-05-20 runs; F0 get_hybrid_scenario_defaults):
# EN_total = w_null E0[N] + w_alt E1[N] (WW:1258-1260) for H0 / balanced / H1, weighted_EN_N for minimax.
OBJ <- c(cohortB_hybrid_minimax_bidir = "weighted_EN_N", cohortB_hybrid_H0_bidir = "EN_total",
         cohortB_hybrid_balanced_bidir = "EN_total", cohortB_hybrid_H1_bidir = "EN_total")
if (!SID %in% rownames(WEIGHTS)) stop("not a Stage II seamless scenario: ", SID)

# F0-CONF (config/recal_nosnap.yml via scripts/cluster/recal_config_env.R; as pilot/R/opt_baton.R BATON_F0_CONF_ENV)
ENV <- c(BO_LOW_REPS = "3000", BO_MED_REPS = "5000", BO_HIGH_REPS = "10000",
         BO_BUDGET_S1 = "700", BO_BUDGET_S2 = "300", BO_BUDGET_S3 = "200",
         BO_USE_BUFFER = "TRUE", BO_CONSTRAINT_BUFFER = "0.02",
         BO_VALIDATION_TIER_SIZES = "5,5", BO_VALIDATION_MIN_STOP = "10", BATON_DISABLE_KSNAP = "1")
WS_ROWS <- utils::read.csv(WS, stringsAsFactors = FALSE)
if (SMOKE_R > 0L) ENV[c("BO_LOW_REPS", "BO_MED_REPS", "BO_HIGH_REPS", "BO_BUDGET_S1")] <-
  as.character(c(SMOKE_R, SMOKE_R, SMOKE_R, nrow(WS_ROWS) + SMOKE_EXTRA))
do.call(Sys.setenv, as.list(ENV))

suppressPackageStartupMessages({ library(tidyverse); library(BATON) })
loadNamespace("evolveTrial")
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != normalizePath(LIB)) stop("evolveTrial not from ", LIB)
if (!identical(as.character(utils::packageVersion("BATON")), "0.4.0")) stop("BATON is ", utils::packageVersion("BATON"), ", not 0.4.0")
BL <- Sys.getenv("RECAL_BATON_LIB")   # set on the shared university cluster (= the M1 library, a copy of R_libs_frozen); unset locally
if (nzchar(BL) && dirname(normalizePath(find.package("BATON"))) != normalizePath(BL)) stop("BATON not from ", BL)
old <- setwd(F0)
suppressMessages(suppressWarnings({
  source("R/scenario_parser.R"); source("R/warmstart_core.R"); source("R/scenario_configs.R")
  source("R/warmstart_wrappers.R"); source("scripts/sim_fun_evolveTrial_unified.R")
}))
sc <- suppressMessages(parse_warmstart_scenarios(csv_path = CSV, filter_enabled = TRUE, verbose = FALSE))
setwd(old)
if (!setequal(names(sc), rownames(WEIGHTS))) stop("staged CSV parsed to ", paste(names(sc), collapse = ","))
workers <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK"))
chk <- character(0)
for (s in names(sc)) {   # explicit weight mapping, all four philosophies
  we <- environment(sc[[s]]$wrapper)
  got <- c(w_N = we$w_total_n, w_null = we$w_null, w_alt = we$w_alt)
  if (!isTRUE(all.equal(got, WEIGHTS[s, ], tolerance = 1e-12)) || !isTRUE(all.equal(we$w_EN, 1 - we$w_total_n)))
    stop(s, ": wrapper weights ", paste(names(got), got, collapse = " "), " != Section 1.4")
  chk <- c(chk, sprintf("%s w_N %.2f w_null %.2f w_alt %.2f", s, got[["w_N"]], got[["w_null"]], got[["w_alt"]]))
}
spec <- sc[[SID]]; W0 <- spec$wrapper; we <- environment(W0)
cs1 <- if (is.list(spec$constraints) && !is.null(spec$constraints$stage1)) spec$constraints$stage1 else spec$constraints
if (!identical(spec$seed, SEEDS[[SID]])) stop("seed ", spec$seed, " != ", SEEDS[[SID]])
if (!identical(spec$objective, OBJ[[SID]])) stop("objective ", spec$objective, " != historical ", OBJ[[SID]])
if (!identical(as.integer(spec$n_init), 100L) || !identical(as.integer(spec$batch_size), 3L)) stop("n_init or batch size differs")
if (!setequal(names(spec$bounds_stage1), names(BOUNDS)) ||
    !all(vapply(names(BOUNDS), function(p) isTRUE(all.equal(as.numeric(spec$bounds_stage1[[p]]), BOUNDS[[p]])), TRUE)))
  stop("Stage 1 bounds differ from Section 1.1")
cv <- vapply(names(CONS), function(k) as.numeric(cs1[[k]][2]), 0)
if (!isTRUE(all.equal(cv, CONS, tolerance = 1e-3)) || !setequal(names(cs1), names(CONS))) stop("constraints differ from Section 1.3: ", paste(names(cv), cv, collapse = " "))
if (!identical(as.integer(we$cached_num_workers), workers)) stop("wrapper cached ", we$cached_num_workers, " workers, expected ", workers)
FL <- c(low = 3000, med = 5000, high = 10000)
if (!isTRUE(all.equal(unlist(we$fidelity_levels)[c("low", "med", "high")], FL, check.attributes = FALSE))) stop("F0 wrapper fidelity is not 3000/5000/10000")
if (SMOKE_R > 0L) { e <- new.env(parent = we); assign("fidelity_levels", c(low = SMOKE_R, med = SMOKE_R, high = SMOKE_R), envir = e)
  environment(W0) <- e; spec$fidelity_levels[] <- SMOKE_R }

# Gate at nominal 0.10 for type1_between (the only constraint F0 unbuffers wrongly; the others return to nominal).
.unbuffer_f0 <- unbuffer_constraints
assign("unbuffer_constraints", function(constraints) {
  u <- .unbuffer_f0(constraints)
  if (!is.null(u$type1_between)) u$type1_between <- c("le", "0.1")
  g <- vapply(names(GATE), function(k) as.numeric(u[[k]][2]), 0)
  if (!isTRUE(all.equal(g, GATE, tolerance = 1e-9))) stop("gate constraints not nominal: ", paste(names(g), g, collapse = " "))
  cat(sprintf("[recal] gate constraints (nominal): %s\n", paste(names(g), g, collapse = " ")))
  u
}, envir = globalenv())

# Weibull switch, this process
source(SW)
LOG <- file.path(OUT, "switch_calls.tsv")
verify_m1_install("weibull", LOG)

# Warm start: stored Stage I outcomes -> BATON history rows (record_evaluation with a replay simulator)
PN <- names(BOUNDS); INTP <- c("ev_sa", "nmax_sa", "ev_ba", "n_intervals")
obj_fun <- function(E0, E1, Nmax) {   # WW:1262-1312 with this wrapper's weights and static normalization
  EN <- we$w_null * E0 + we$w_alt * E1
  en <- max(0, min(1, (EN - 12) / (160 - 12))); nn <- max(0, min(1, (Nmax - 40) / (200 - 40)))
  o <- we$w_EN * en + we$w_total_n * nn
  if (we$w_total_n > we$w_EN) o * (200 - 40) + 40 else o * (160 - 12) + 12
}
ctbl <- BATON:::parse_constraints(cs1)
hist <- NULL
for (i in seq_len(nrow(WS_ROWS))) {
  r <- WS_ROWS[i, ]
  th <- as.list(r[PN]); for (p in INTP) th[[p]] <- as.integer(round(th[[p]]))
  Nmax <- 2 * (as.integer(th$nmax_sa) + as.integer(th$n_add_ba))
  EN <- we$w_null * r$EN_null + we$w_alt * r$EN_alt
  res <- list(power = r$power, type1 = r$type1, type1_between = r$type1_between, P_conversion = r$P_conversion,
              P_conversion_alt = r$P_conversion_alt, P_conversion_null = r$P_conversion_null,
              EN_null = r$EN_null, EN_alt = r$EN_alt, EN = EN, EN_total = EN, weighted_EN_N = obj_fun(r$EN_null, r$EN_alt, Nmax))
  attr(res, "variance") <- c(power = r$var_power, type1 = r$var_type1, type1_between = r$var_type1_between,
                             EN_null = NA_real_, EN_alt = NA_real_, EN = NA_real_, EN_total = NA_real_, weighted_EN_N = NA_real_)
  attr(res, "n_rep") <- as.integer(r$R)
  replay <- function(theta, fidelity, seed, ...) res
  hist <- BATON:::record_evaluation(hist, replay, th, spec$bounds_stage1, spec$objective, ctbl, "low",
                                    c(low = as.integer(r$R)), eval_id = i, iter = 0L, seed = r$stage1_seed, progress = FALSE)
}
hist$warm_point_id <- WS_ROWS$point_id
cat(sprintf("[recal] warm start %d rows (%d feasible under the stored constraints), Stage I Weibull outcomes, R %s\n",
            nrow(hist), sum(hist$feasible), paste(unique(hist$n_rep), collapse = ",")))

# Logging decorator: calls W0 unchanged, one row per call
EV <- file.path(OUT, "evals.csv"); .k <- 0L
site <- function() { cl <- vapply(sys.calls(), function(x) sub("^.*::", "", paste(deparse(x[[1]]), collapse = "")), "")
  if (any(cl %in% c("validate_feasible_designs", "validate_feasible_designs_adaptive"))) "gate"
  else if (any(cl == "run_verification_with_percentiles")) "verify" else if (any(cl == "bo_calibrate")) "bo" else "other" }
W <- function(theta, fidelity = "low", seed = NULL, ...) {
  .k <<- .k + 1L; n0 <- if (file.exists(LOG)) length(readLines(LOG)) else 0L; t0 <- Sys.time(); st <- site()
  # F0 warm-start rows reach the gate with an atomic theta (normalize_history drops the list column and
  # prepare_initial_history rebuilds it with unlist, warmstart_utils.R:101-200, 508+), and the wrapper's theta$...
  # then errors, so every warm-start design would fail the gate as an error. Same values, passed as a list.
  coerced <- is.atomic(theta); if (coerced) theta <- as.list(theta)
  res <- tryCatch(W0(theta, fidelity = fidelity, seed = seed, ...), error = function(err) err)
  lg <- if (file.exists(LOG)) readLines(LOG) else character(0); new <- if (length(lg) > n0) lg[(n0 + 1):length(lg)] else character(0)
  echo <- if (length(new)) paste(sort(unique(vapply(strsplit(new, "\t"), `[`, "", 4))), collapse = ",") else "none"
  ok <- !inherits(res, "error"); g <- function(n) if (ok && !is.null(res[[n]]) && length(res[[n]]) == 1L) as.numeric(res[[n]]) else NA_real_
  th <- unlist(theta)[PN]
  row <- data.frame(call = .k, site = st, fidelity = fidelity, R = unname(environment(W0)$fidelity_levels[[fidelity]]),
                    seed = seed %||% NA, theta_coerced = coerced, as.list(th), status = if (ok) "ok" else paste("error:", conditionMessage(res)),
                    power = g("power"), type1 = g("type1"), type1_between = g("type1_between"), P_conversion = g("P_conversion"),
                    P_conversion_null = g("P_conversion_null"), EN_null = g("EN_null"), EN_alt = g("EN_alt"),
                    EN_total = g("EN_total"), weighted_EN_N = g("weighted_EN_N"), engine_echo = echo, switch_calls = length(new),
                    wall_s = as.numeric(difftime(Sys.time(), t0, units = "secs")), timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  utils::write.table(row, EV, sep = ",", row.names = FALSE, col.names = !file.exists(EV), append = file.exists(EV), qmethod = "double")
  if (!ok) stop(res)
  res
}
attributes(W) <- attributes(W0)[setdiff(names(attributes(W0)), "srcref")]

writeLines(c(sprintf("scenario %s seed %d workers %d smoke_R %d", SID, spec$seed, workers, SMOKE_R),
             sprintf("env %s=%s", names(ENV), ENV), chk,
             sprintf("BATON %s %s", utils::packageVersion("BATON"), dirname(find.package("BATON"))),
             sprintf("evolveTrial %s patch %s %s", utils::packageVersion("evolveTrial"),
                     utils::packageDescription("evolveTrial")$VerifyM1PatchMD5 %||% "none", LIB),
             sprintf("md5 %s %s", tools::md5sum(c(CSV, WS, SW)), basename(c(CSV, WS, SW))),
             sprintf("driver_md5 %s", tools::md5sum(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
             sprintf("host %s job %s start %s", Sys.info()[["nodename"]], Sys.getenv("SLURM_JOB_ID"), format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))),
           file.path(OUT, "manifest.txt"))
t0 <- Sys.time()
setwd(F0)
res <- tryCatch(run_three_stage_warmstart(
  wrapper = W, objective = spec$objective, constraints = spec$constraints,
  bounds_stage1 = spec$bounds_stage1, bounds_stage2 = spec$bounds_stage2, bounds_stage3 = spec$bounds_stage3,
  stage_transition_fn = spec$stage_transition_fn,
  budget_s1 = spec$budget_s1, budget_s2 = spec$budget_s2, budget_s3 = spec$budget_s3,
  n_init = spec$n_init, batch_size = spec$batch_size,
  fidelity_levels = spec$fidelity_levels, fidelity_costs = spec$fidelity_costs,
  initial_history_s1 = hist, dimension_reduction = TRUE, importance_threshold = 0.05,   # run_warmstart_scenarios.R defaults
  verify_fidelity = spec$verify_fidelity, results_dir = file.path(OUT, "f0_out"),
  scenario_name = spec$scenario_id, scenario_config = spec$scenario_config, seed = spec$seed, verbose = TRUE),
  error = function(err) err)
setwd(old)
wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
saveRDS(list(result = res, scenario_id = SID, seed = spec$seed, smoke_R = SMOKE_R, warm_point_id = WS_ROWS$point_id,
             env = ENV, wall_s = wall), file.path(OUT, "search_result.rds"))
ev <- utils::read.csv(EV, stringsAsFactors = FALSE)
st <- if (inherits(res, "error")) paste("error:", conditionMessage(res)) else if (isTRUE(res$early_exit)) "gate_success" else "no_gate_success"
cat(sprintf("[recal] %s %s: %d wrapper calls (%s), echo %s, wall %.1f min\n", SID, st, nrow(ev),
            paste(names(table(ev$site)), table(ev$site), collapse = " "), paste(unique(ev$engine_echo), collapse = ","), wall / 60))
writeLines(st, file.path(OUT, "SEARCH-STATUS.txt"))
