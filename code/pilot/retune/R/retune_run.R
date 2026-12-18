# retune_run.R -- tier 1 retune, ONE uninterrupted process per call (RETUNE-ALL-MANIFEST.md eb05ef6c; PI rulings
# 2026-10-21k, 21l, 21m). Platform-neutral entry point: a Slurm task on the shared university cluster or a plain process in a container.
#
#   Rscript retune_run.R --phase search   --task T05 --workers 16 --out <dir> [--donor <donor task dir>]
#                        [--smoke-R 200 --smoke-extra 6 --smoke-n-init 12]
#   Rscript retune_run.R --phase selcheck --task T05 --workers 16 --out <dir> --search <task search dir>
#   Rscript retune_run.R --phase certify  --design R23 --seed 900001 --workers 19 --out <dir> --select <select dir>
#   Rscript retune_run.R --phase equiv    --task T01 --workers 19 --out <dir> --design-csv <historical best_design.csv>
#                        --seeds 41001,...   (path equivalence: this driver's evaluation path on a historical design at
#                        Stage B seeds must reproduce the Stage B pooled counts, same engine and worker count)
#
# Environment (all required unless noted):
#   RETUNE_ROOT          pilot/retune (staged/)
#   RETUNE_F0_DIR        F0 worktree (1863cecb); the cwd while F0 code is sourced and run
#   RETUNE_EXPECTED_LIB  library holding the M4 evolveTrial build (7565a17 + m4_nodropout.patch, P6 build field)
#   RETUNE_P6R_PROTOCOL  path of pilot/p6recert/R/p6r_protocol.R (sourced unchanged)
#   RETUNE_M4_SWITCH     path of pilot/verify/R/verify_m4_switch.R (sourced unchanged)
#   RETUNE_BATON_LIB     (optional) library BATON is loaded from (lib.loc); its version must equal --baton-version
#                        (default 0.4.0, ruling 21n Decision A; switching to another release needs only these two)
#   R_PARALLEL_PORT      (optional) fixed port for the evolveTrial FORK cluster (the shared university cluster: from the port registry)
# No other BO_* variable may be set (fail closed); the campaign settings are set here.
#
# What is reproduced (historical protocol, F0 R/ code unchanged; BATON v0.4.0 bo_calibrate inside F0
# run_three_stage_warmstart, sequential, no future plan; evolveTrial workers are FORK children, never multisession):
#   config/recal_nosnap.yml settings: R 3,000 / 5,000 / 10,000, budgets 700 / 300 / 200, buffer 0.02, gate tiers 5,5
#   min_stop 10 (single-fidelity R 3,000 search, then the top-10 re-screen at R 10,000), K-snap off, BO_N_INIT 90.
#   protocol rws   scripts/run_warmstart_scenarios.R (F0) as run_v04_production.R Phase 1 calls it
#   protocol bws   scripts/run_bound_widen_smoke.R (main e2e7e6ca), control mode: the Scenario B five-seed restarts
#   protocol xphil scripts/run_cross_philosophy_warmstart.R (main 26e0b403): the donor's top-3 feasible high-fidelity
#                  designs (donor = THIS retune's base search) seed Stage 1; per PI ruling 2026-10-21n D5 only their
#                  coordinates are reused and they are re-evaluated in this process (no donor outcome is imported)
# What changes (rulings 21l, 21m D1): the engine. In THIS process, before any evaluation: verify_m4_install("off")
# (random_dropout = FALSE) and then p6r_install("p6") (min_follow_up_at_final 0 -> 6, looks_stop_at_final TRUE), the
# order verify_m4_run.R uses. Seeds: BO_SEED = the task's seed (1000001 + 20000 k).
# Per evaluation (one wrapper call): one row in evals.csv with the call site, theta, outcomes, the closure weights,
# and the engine echo read back from both switches (m4 switch log + worker probe; P6 F/option count + worker probe).
# Any call whose echo is not "P6 (F 6, option TRUE) + dropout off (FALSE)" ends the process (status 3, ENGINE-FAIL.txt).
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
PHASE <- opt("--phase"); OUT <- opt("--out"); WORKERS <- as.integer(opt("--workers"))
stopifnot(PHASE %in% c("search", "selcheck", "certify", "equiv"), !is.na(WORKERS), WORKERS >= 1L)
SMOKE_R <- as.integer(opt("--smoke-R", "0")); SMOKE_EXTRA <- as.integer(opt("--smoke-extra", "6"))
SMOKE_NI <- as.integer(opt("--smoke-n-init", "12"))
BATON_VERSION <- opt("--baton-version", "0.4.0")       # ruling 21n Decision A (v0.4.0) unless the PI decides otherwise (21o)
if (!grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", BATON_VERSION)) stop("bad --baton-version")
COERCE <- identical(opt("--coerce-theta", "1"), "1")   # 1 (default, coordinator decision 10.1) = pass an atomic theta as a list; 0 = historical F0 behavior
TEST_R <- as.integer(opt("--test-R", "0"))   # selcheck/certify on a smoke search, local tests only: rows carry R = TEST_R
if (TEST_R > 0L && PHASE == "search") stop("--test-R is for selcheck/certify; searches use --smoke-R")
EV <- Sys.getenv(c("RETUNE_ROOT", "RETUNE_F0_DIR", "RETUNE_EXPECTED_LIB", "RETUNE_P6R_PROTOCOL", "RETUNE_M4_SWITCH"))
if (!all(nzchar(EV))) stop("missing environment: ", paste(names(EV)[!nzchar(EV)], collapse = ", "))
RR <- normalizePath(EV[["RETUNE_ROOT"]]); F0 <- normalizePath(EV[["RETUNE_F0_DIR"]]); LIB <- normalizePath(EV[["RETUNE_EXPECTED_LIB"]])
P6R <- normalizePath(EV[["RETUNE_P6R_PROTOCOL"]]); M4S <- normalizePath(EV[["RETUNE_M4_SWITCH"]])
SELF <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
if (dir.exists(OUT) && length(list.files(OUT))) stop("output directory not empty: ", OUT)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); OUT <- normalizePath(OUT)

# ---- inputs: staged md5, F0 files md5 (platform-neutral), git check where available -----------------------------
md5f <- function(f) unname(tools::md5sum(f))
chk_list <- function(listing, base) { x <- read.table(listing, stringsAsFactors = FALSE, col.names = c("md5", "path"))
  bad <- x$path[md5f(file.path(base, x$path)) != x$md5 | !file.exists(file.path(base, x$path))]
  if (length(bad)) stop("md5 mismatch: ", paste(bad, collapse = ", ")) }
chk_list(file.path(RR, "staged", "STAGED.md5"), file.path(RR, "staged"))
chk_list(file.path(RR, "staged", "f0_files.md5"), F0)
F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
git_sha <- tryCatch(suppressWarnings(system2("git", c("-C", F0, "rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE)), error = function(e) character(0))
if (length(git_sha) && !identical(git_sha, F0_SHA)) stop("F0 worktree at ", git_sha, ", not 1863cecb")
TK <- utils::read.delim(file.path(RR, "staged", "t1_tasks.tsv"), stringsAsFactors = FALSE, na.strings = "")

# ---- which task --------------------------------------------------------------------------------------------------
if (PHASE == "certify") {
  DESIGN <- opt("--design"); CSEED <- as.integer(opt("--seed")); SEL <- normalizePath(opt("--select"))
  cd <- utils::read.csv(file.path(SEL, "cert_design.csv"), stringsAsFactors = FALSE)
  if (md5f(file.path(SEL, "cert_design.csv")) != strsplit(readLines(file.path(SEL, "cert_design.md5")), " ")[[1]][1]) stop("cert_design.csv md5 != frozen")
  cr <- cd[cd$design == DESIGN & cd$cert_seed == CSEED, ]
  if (nrow(cr) != 1L) stop("design ", DESIGN, " seed ", CSEED, " is not exactly one row of the frozen cert_design.csv")
  TASK <- cr$task
} else TASK <- opt("--task")
tr <- TK[TK$task == TASK, ]
if (nrow(tr) != 1L) stop("unknown task ", TASK)
SID <- tr$scenario_id; PROT <- tr$protocol; SEED <- as.integer(tr$seed)

# ---- campaign settings (config/recal_nosnap.yml through recal_config_env.R) -------------------------------------
stray <- grep("^BO_", names(Sys.getenv()), value = TRUE)
if (length(stray)) stop("BO_* variables already set (fail closed): ", paste(stray, collapse = ", "))
SLW <- Sys.getenv("SLURM_CPUS_PER_TASK")
if (nzchar(SLW) && !identical(as.integer(SLW), WORKERS)) stop("SLURM_CPUS_PER_TASK ", SLW, " != --workers ", WORKERS)
ENV <- c(BO_LOW_REPS = "3000", BO_MED_REPS = "5000", BO_HIGH_REPS = "10000",
         BO_BUDGET_S1 = "700", BO_BUDGET_S2 = "300", BO_BUDGET_S3 = "200", BO_N_INIT = "90",
         BO_USE_BUFFER = "TRUE", BO_CONSTRAINT_BUFFER = "0.02",
         BO_VALIDATION_TIER_SIZES = "5,5", BO_VALIDATION_MIN_STOP = "10", BATON_DISABLE_KSNAP = "1",
         BO_SEED = as.character(SEED), SLURM_CPUS_PER_TASK = as.character(WORKERS))
if (PHASE == "search" && SMOKE_R > 0L) {
  # smoke only: R and budgets cut; the warm-start probe keeps its 3 donor rows (n_init ignored by BATON 0.4.0)
  ENV[c("BO_LOW_REPS", "BO_MED_REPS", "BO_HIGH_REPS")] <- as.character(SMOKE_R)
  ENV["BO_BUDGET_S1"] <- as.character((if (PROT == "xphil") 3L else SMOKE_NI) + SMOKE_EXTRA)
  ENV[c("BO_BUDGET_S2", "BO_BUDGET_S3")] <- as.character(SMOKE_EXTRA)
  if (PROT == "bws") ENV["BO_N_INIT"] <- as.character(SMOKE_NI)
}
do.call(Sys.setenv, as.list(ENV))

# ---- libraries -------------------------------------------------------------------------------------------------
# evolveTrial from the M4 library and BATON from RETUNE_BATON_LIB (one explicit parameter pair: --baton-version and
# RETUNE_BATON_LIB), each loaded by lib.loc so neither library can shadow the other; both checked, refusal on mismatch.
.libPaths(unique(c(LIB, .libPaths())))
loadNamespace("evolveTrial", lib.loc = LIB)
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != LIB) stop("evolveTrial not from ", LIB)
BL <- Sys.getenv("RETUNE_BATON_LIB")
suppressPackageStartupMessages({ library(tidyverse); if (nzchar(BL)) library(BATON, lib.loc = BL) else library(BATON) })
if (!identical(as.character(utils::packageVersion("BATON")), BATON_VERSION)) stop("BATON is ", utils::packageVersion("BATON"), ", not ", BATON_VERSION)
if (nzchar(BL) && dirname(normalizePath(getNamespaceInfo("BATON", "path"))) != normalizePath(BL)) stop("BATON not from ", BL)
if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != LIB) stop("evolveTrial reloaded from another library")
ED <- utils::packageDescription("evolveTrial", lib.loc = LIB)
if (!identical(ED$VerifyM4PatchMD5, "83de2c8b2de1902630eddf00c334b508") || !identical(ED$P6RecertEvolveTrialSHA, "7565a17c625573d2a697d0d4a85efb2fa6c58ad9"))
  stop("library ", LIB, " is not the M4 build (P6 7565a17 + m4_nodropout.patch)")

# ---- F0 code, in each historical runner's source order, and the scenario row parsed as that runner did ----------
SRC <- list(rws = c("R/scenario_parser.R", "R/warmstart_core.R", "R/scenario_configs.R", "R/warmstart_wrappers.R", "scripts/sim_fun_evolveTrial_unified.R"),
            bws = c("R/scenario_parser.R", "R/warmstart_wrappers.R", "R/warmstart_core.R", "scripts/sim_fun_evolveTrial_unified.R"),
            xphil = c("R/warmstart_wrappers.R", "R/warmstart_core.R", "R/scenario_parser.R", "scripts/sim_fun_evolveTrial_unified.R"))
old <- setwd(F0)
suppressMessages(suppressWarnings(for (f in SRC[[PROT]]) source(f, local = FALSE)))
CSV <- file.path(F0, tr$csv)
spec <- switch(PROT,
  rws = { sc <- suppressMessages(parse_warmstart_scenarios(csv_path = CSV, filter_enabled = TRUE, verbose = FALSE)); sc[[SID]] },
  bws = { d <- readr::read_csv(CSV, show_col_types = FALSE); suppressMessages(parse_single_scenario(dplyr::filter(d, scenario_id == SID), verbose = FALSE)) },
  xphil = { d <- readr::read_csv(CSV, show_col_types = FALSE); r <- dplyr::filter(d, scenario_id == !!SID)
            if (nrow(r) != 1L) stop("row not unique"); suppressMessages(parse_single_scenario(r, verbose = FALSE)) })
setwd(old)
if (is.null(spec) || !identical(spec$scenario_id, SID)) stop("scenario ", SID, " not parsed")

# ---- explicit assertions: weights (taxonomy + w_N regularizer, from the parser's w_0/w_1 mapping), objective,
#      constraints, bounds, fidelity, workers, n_init ---------------------------------------------------------------
WEIGHTS <- rbind(cohortA_H0_fut = c(0.01, 1, 0), cohortA_admissible_fut = c(0.5, 1, 0), cohortA_minimax_fut = c(0.99, 0.5, 0.5),
                 doublet_triplet_H0_fut = c(0.01, 1, 0), doublet_triplet_admissible_fut = c(0.5, 1, 0),
                 doublet_triplet_minimax_fut = c(0.99, 0.5, 0.5), doublet_triplet_admissible_N_fut = c(0.75, 1, 0),
                 doublet_triplet_balanced_fut = c(0.01, 0.5, 0.5))
colnames(WEIGHTS) <- c("w_N", "w_null", "w_alt")
BOUNDS <- list(A = list(total_n = c(30, 120), eff = c(0.85, 0.99), fut = c(0.03, 0.65), ev = c(3, 50), beat = c(1, 16),
                        margin = c(0, 1), prior_strength = c(0.15, 0.6), n_intervals = c(3, 10)),
               B = list(total_n = c(80, 170), eff = c(0.95, 0.99), fut = c(0.2, 0.8), ev = c(5, 25), beat = c(1, 16),
                        margin = c(0, 0.5), hr_margin = c(0, 0.25), prior_strength = c(0.05, 0.5), n_intervals = c(6, 16)))
B1 <- BOUNDS[[tr$group]]; if (SID == "cohortA_minimax_fut") B1$ev <- c(8, 50)   # the one philosophy-dependent bound (runbook 6.1)
W0 <- spec$wrapper; we <- environment(W0)
got <- c(w_N = we$w_total_n, w_null = we$w_null, w_alt = we$w_alt)
if (!isTRUE(all.equal(got, WEIGHTS[SID, ], tolerance = 1e-12)) || !isTRUE(all.equal(we$w_EN, 1 - we$w_total_n)))
  stop(SID, ": wrapper weights ", paste(names(got), got, collapse = " "), " != expected ", paste(WEIGHTS[SID, ], collapse = " "))
if (!identical(spec$objective, "weighted_EN_N")) stop("objective ", spec$objective, " != weighted_EN_N")
cs <- if (is.list(spec$constraints) && !is.null(spec$constraints$stage1)) spec$constraints$stage1 else spec$constraints
# stored (searched) constraints carry the campaign buffer 0.02 / sqrt(3) = 0.011547 (headline_provenance.csv column
# buffer); the gate unbuffers them back to 0.80 / 0.10 (F0 unbuffer_constraints)
BUF <- 0.02 / sqrt(3)
cv <- c(power = as.numeric(cs$power[2]), type1 = as.numeric(cs$type1[2]))
if (!setequal(names(cs), c("power", "type1")) || !identical(cs$power[1], "ge") || !identical(cs$type1[1], "le") ||
    !isTRUE(all.equal(unname(cv), c(0.80 + BUF, 0.10 - BUF), tolerance = 1e-6)))
  stop("stored constraints are not power >= 0.80 + buffer, type1 <= 0.10 - buffer: ", paste(names(cs), sapply(cs, paste, collapse = " "), collapse = "; "))
if (!setequal(names(spec$bounds_stage1), names(B1)) ||
    !all(vapply(names(B1), function(p) isTRUE(all.equal(as.numeric(spec$bounds_stage1[[p]]), B1[[p]])), TRUE))) stop("stage-1 bounds differ from F0")
if (!identical(as.integer(we$cached_num_workers), WORKERS)) stop("wrapper cached ", we$cached_num_workers, " workers, expected ", WORKERS)
FL <- c(low = 3000, med = 5000, high = 10000)
if (!isTRUE(all.equal(unlist(we$fidelity_levels)[c("low", "med", "high")], FL, check.attributes = FALSE))) stop("F0 wrapper fidelity is not 3000/5000/10000")
if (!identical(as.integer(spec$n_init), 60L) || !identical(as.integer(spec$batch_size), 3L)) stop("row n_init / batch size differ from F0 (60 / 3)")
if (!identical(attr(W0, "trial_type"), tr$trial_type)) stop("wrapper trial_type ", attr(W0, "trial_type"), " != ", tr$trial_type)
if (TEST_R > 0L) { e <- new.env(parent = we); fl <- we$fidelity_levels; fl[["high"]] <- TEST_R
  assign("fidelity_levels", fl, envir = e); environment(W0) <- e }
if (PHASE == "search" && SMOKE_R > 0L) {
  e <- new.env(parent = we); assign("fidelity_levels", c(low = SMOKE_R, med = SMOKE_R, high = SMOKE_R), envir = e); environment(W0) <- e
  spec$fidelity_levels[] <- SMOKE_R; if (PROT == "rws") spec$n_init <- SMOKE_NI
}

# ---- decision 10.1, second half (the main-branch fix f65fd29a, applied in-process, F0 files unchanged): a coerced
# warm-start design that passes the gate is stored in validated_df$theta as the original named vector, and F0
# pareto_front_select_best (warmstart_core.R:177) reads t$total_n on it and errors. The wrapper below converts such
# entries to lists (same values) before calling the F0 function; each conversion is logged.
if (COERCE) {
  .pfsb_f0 <- pareto_front_select_best
  assign("pareto_front_select_best", function(validated_df, ...) {
    if (!is.null(validated_df$theta)) {
      at <- vapply(validated_df$theta, function(t) !is.list(t), TRUE)
      if (any(at)) { validated_df$theta[at] <- lapply(validated_df$theta[at], as.list)
        cat(sprintf("%s pareto_front_select_best: %d atomic theta entr%s of %d passed as lists\n", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                    sum(at), if (sum(at) == 1) "y" else "ies", length(at)), file = file.path(OUT, "coerced_calls.log"), append = TRUE) }
    }
    .pfsb_f0(validated_df, ...)
  }, envir = globalenv())
}

# ---- engine: M4 switch off, then P6, in THIS process (FORK workers inherit both) --------------------------------
source(M4S); source(P6R)
M4LOG <- file.path(OUT, "m4_switch_calls.tsv"); M4PROBE <- file.path(OUT, "m4_probe"); P6EV <- file.path(OUT, "p6_events")
verify_m4_install("off", M4LOG, M4PROBE)
p6r_install("p6", "probe", ev_dir = file.path(P6EV, "_init"), expected_lib = LIB)
PN <- names(spec$bounds_stage1)
rd_lines <- function(f) if (file.exists(f)) readLines(f, warn = FALSE) else character(0)
probe_lines <- function() unlist(lapply(sort(list.files(M4PROBE, full.names = TRUE)), rd_lines))
EVF <- file.path(OUT, "evals.csv"); .k <- 0L; .SITE <- NULL
site <- function() { cl <- vapply(sys.calls(), function(x) sub("^.*::", "", paste(deparse(x[[1]]), collapse = "")), "")
  if (any(cl %in% c("validate_feasible_designs", "validate_feasible_designs_adaptive"))) "gate"
  else if (any(cl == "run_verification_with_percentiles")) "verify" else if (any(cl == "bo_calibrate")) "bo" else "other" }
engine_fail <- function(msg) { writeLines(c(format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), msg), file.path(OUT, "ENGINE-FAIL.txt"))
  cat("[retune] ENGINE FAIL:", msg, "\n"); quit(save = "no", status = 3) }
W <- function(theta, fidelity = "low", seed = NULL, ...) {
  .k <<- .k + 1L; st <- if (!is.null(.SITE)) .SITE else if (PHASE == "search") site() else PHASE; t0 <- Sys.time()
  n4 <- length(rd_lines(M4LOG)); np <- length(probe_lines()); n6 <- p6r_ncalls()
  p6r_set_ev_dir(file.path(P6EV, sprintf("c%05d", .k)))
  # F0 warm-start rows reach the gate with an atomic theta (normalize_history / prepare_initial_history,
  # warmstart_utils.R:101-200, 508+) and the wrapper's theta$... errors, so a donor row in the top 10 counts as a gate
  # failure. Decision 10.1 (RETUNE-T1-BUILD.md): --coerce-theta 1 passes the same values as a list; every coerced call
  # is logged (evals.csv theta_coerced, coerced_calls.log). --coerce-theta 0 restores the historical behavior.
  atomic <- is.atomic(theta); coerced <- atomic && COERCE
  if (coerced) { theta <- as.list(theta)
    cat(sprintf("%s call %d site %s seed %s: atomic theta passed as a list (%s)\n", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), .k, st,
                format(seed %||% NA), paste(names(theta), signif(unlist(theta), 10), sep = "=", collapse = " ")),
        file = file.path(OUT, "coerced_calls.log"), append = TRUE) }
  res <- tryCatch(W0(theta, fidelity = fidelity, seed = seed, ...), error = function(err) err)
  ok <- !inherits(res, "error")
  m4n <- rd_lines(M4LOG); m4n <- if (length(m4n) > n4) m4n[(n4 + 1):length(m4n)] else character(0)
  pr <- probe_lines(); pr <- if (length(pr) > np) pr[(np + 1):length(pr)] else character(0)
  nc <- p6r_ncalls() - n6; ck <- p6r_check_calls(n6, nc)
  ev <- tryCatch(p6r_read_events(.p6r$ev_dir)$W, error = function(e) NULL)
  m4sw <- unique(vapply(strsplit(m4n, "\t"), `[`, "", 3)); m4pass <- unique(vapply(strsplit(m4n, "\t"), `[`, "", 4))
  prv <- unique(vapply(strsplit(pr, "\t"), `[`, "", 3))
  p6F <- if (is.null(ev)) character(0) else unique(ev$frame_F); p6o <- if (is.null(ev)) character(0) else unique(ev$frame_opt)
  p6b <- if (is.null(ev)) character(0) else unique(ev$build)
  echo <- sprintf("p6[calls=%d F=%s opt=%s workers=%d frameF=%s frameOpt=%s build=%s] dropout[calls=%d switch=%s passed=%s workers=%d seen=%s]",
                  nc, paste(ck$F_values, collapse = "/"), paste(ck$option_values, collapse = "/"), if (is.null(ev)) 0L else length(unique(ev$pid)),
                  paste(p6F, collapse = "/"), paste(p6o, collapse = "/"), substr(paste(p6b, collapse = "/"), 1, 7),
                  length(m4n), paste(m4sw, collapse = "/"), paste(m4pass, collapse = "/"), length(pr), paste(prv, collapse = "/"))
  eng_ok <- !ok || (nc >= 1L && ck$ok && length(m4n) == nc && identical(m4sw, "off") && identical(m4pass, "FALSE") &&
                    length(pr) >= 1L && identical(prv, "FALSE") && identical(p6F, "6") && identical(p6o, "TRUE") &&
                    identical(p6b, P6R_CONST$et_sha))
  g <- function(n) { v <- if (ok) tryCatch(res[[n]], error = function(e) NULL) else NULL
    if (!is.null(v) && length(v) == 1L) as.numeric(v) else NA_real_ }
  th <- unlist(theta)[PN]; R <- tryCatch(unname(environment(W0)$fidelity_levels[[as.character(fidelity)]]), error = function(e) NA_real_)
  row <- data.frame(call = .k, phase = PHASE, site = st, fidelity = as.character(fidelity), R = R, seed = seed %||% NA,
                    theta_atomic = atomic, theta_coerced = coerced, as.list(th), status = if (ok) "ok" else paste("error:", conditionMessage(res)),
                    power = g("power"), type1 = g("type1"), EN_null = g("EN_null"), EN_alt = g("EN_alt"), EN = g("EN"),
                    weighted_EN_N = g("weighted_EN_N"), metric_total_n = g("metric_total_n"),
                    w_N = we$w_total_n, w_EN = we$w_EN, w_null = we$w_null, w_alt = we$w_alt,
                    engine_ok = eng_ok, engine_echo = echo, wall_s = as.numeric(difftime(Sys.time(), t0, units = "secs")),
                    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  utils::write.table(row, EVF, sep = ",", row.names = FALSE, col.names = !file.exists(EVF), append = file.exists(EVF), qmethod = "double")
  if (!eng_ok) engine_fail(sprintf("call %d: %s", .k, echo))
  if (!ok) stop(res)
  res
}
attributes(W) <- attributes(W0)[setdiff(names(attributes(W0)), "srcref")]

man <- c(sprintf("phase %s task %s design %s role %s scenario %s protocol %s seed %d workers %d smoke_R %d test_R %d coerce_theta %d baton_version %s",
                 PHASE, TASK, tr$design, tr$role, SID, PROT, SEED, WORKERS, SMOKE_R, TEST_R, as.integer(COERCE), BATON_VERSION),
         sprintf("env %s=%s", names(ENV), ENV),
         sprintf("weights w_N %.2f w_EN %.2f w_null %.2f w_alt %.2f objective %s", we$w_total_n, we$w_EN, we$w_null, we$w_alt, spec$objective),
         sprintf("normalization_bounds %s", as.character(jsonlite::toJSON(we$normalization_bounds, auto_unbox = TRUE, digits = NA, null = "null"))),
         sprintf("BATON %s %s (requested %s)", utils::packageVersion("BATON"), dirname(getNamespaceInfo("BATON", "path")), BATON_VERSION),
         sprintf("evolveTrial %s P6 %s M4 patch %s %s", utils::packageVersion("evolveTrial"), ED$P6RecertEvolveTrialSHA, ED$VerifyM4PatchMD5, LIB),
         sprintf("F0 %s git %s", F0, if (length(git_sha)) git_sha else "unavailable (md5 list checked)"),
         sprintf("md5 %s %s", md5f(c(SELF, P6R, M4S, file.path(RR, "staged", "STAGED.md5"))), c("retune_run.R", "p6r_protocol.R", "verify_m4_switch.R", "STAGED.md5")),
         sprintf("R_PARALLEL_PORT %s", Sys.getenv("R_PARALLEL_PORT", "unset")),
         sprintf("host %s job %s start %s", Sys.info()[["nodename"]], Sys.getenv("SLURM_JOB_ID", "none"), format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")))
writeLines(man, file.path(OUT, "manifest.txt"))
counts <- function(m, R) { f <- function(p) { x <- p * R; if (is.finite(x) && abs(x - round(x)) < 1e-6) round(x) else NA_real_ }
  c(power_count = f(m[["power"]]), type1_count = f(m[["type1"]])) }
theta_of <- function(json) as.list(jsonlite::fromJSON(json))

# ================================================================================================================
if (PHASE == "search") {
  initial_history <- NULL; status_pre <- NULL
  if (PROT == "xphil") {   # run_cross_philosophy_warmstart.R extract_top_verified(top_k = 3) on THIS retune's donor
    DON <- normalizePath(opt("--donor"))
    dr <- readRDS(file.path(DON, "search_result.rds"))
    if (!identical(dr$task, tr$donor_task) || !identical(dr$scenario_id, tr$donor_scenario)) stop("donor directory is not task ", tr$donor_task)
    if (!identical(dr$smoke_R, SMOKE_R)) stop("donor smoke_R ", dr$smoke_R, " != ", SMOKE_R)
    if (inherits(dr$result, "error") || is.null(dr$result$history_combined)) stop("donor search has no history")
    h0 <- dr$result$history_combined
    hist <- h0 %>% dplyr::filter(feasible, fidelity == "high") %>% dplyr::arrange(objective) %>% dplyr::slice_head(n = 3)
    if (nrow(hist) < 3) hist <- dplyr::bind_rows(hist, h0 %>% dplyr::filter(feasible, !(eval_id %in% hist$eval_id)) %>%
                                                   dplyr::arrange(objective) %>% dplyr::slice_head(n = 3 - nrow(hist)))
    n_pre <- nrow(hist)
    setwd(F0); initial_history <- filter_history_to_bounds(hist, new_bounds = spec$bounds_stage1, verbose = TRUE, tolerance = 0); setwd(old)
    n_post <- if (is.null(initial_history)) 0L else nrow(initial_history)
    # PI ruling 2026-10-21n D5: design COORDINATES only. The donor's simulation results (power, type I, sample sizes,
    # objective) are not imported: each in-bounds donor coordinate is re-evaluated here, on this process's engine
    # (P6 + dropout off), with the TARGET wrapper (target weights), at the fidelity the historical donor rows carried
    # ("high", R 10,000), with new seeds probe seed + 16001.. (disjoint from BO seeds seed + 1..~700 and gate seeds
    # seed + 15001..15010), and recorded as BATON history rows with BATON:::record_evaluation (exact BATON schema).
    ws_log <- character(0)
    if (n_post > 0L) {
      ctbl <- BATON:::parse_constraints(cs); RH <- unname(environment(W0)$fidelity_levels[["high"]]); h <- NULL
      .SITE <- "warmstart"; setwd(F0)
      for (i in seq_len(n_post)) {
        th <- lapply(as.list(initial_history[i, PN, drop = FALSE]), function(v) as.numeric(v[[1]]))
        sd_i <- SEED + 16000L + i; tw <- Sys.time()
        h <- BATON:::record_evaluation(h, W, th, spec$bounds_stage1, spec$objective, ctbl, "high", c(high = RH),
                                       eval_id = i, iter = 0L, seed = sd_i, progress = FALSE)
        ws_log <- c(ws_log, sprintf("warm %d seed %d R %d wall_s %.1f core_s %.1f coords %s", i, sd_i, RH,
                                    as.numeric(difftime(Sys.time(), tw, units = "secs")), WORKERS * as.numeric(difftime(Sys.time(), tw, units = "secs")),
                                    as.character(jsonlite::toJSON(th, auto_unbox = TRUE, digits = NA))))
      }
      setwd(old); .SITE <- NULL; initial_history <- h
    }
    writeLines(c(sprintf("donor_task %s donor_scenario %s donor_md5 %s", tr$donor_task, tr$donor_scenario, md5f(file.path(DON, "search_result.rds"))),
                 sprintf("extracted %d coordinates (donor's feasible high-fidelity rows, by donor objective); %d within %s stage-1 bounds; donor outcomes NOT imported (ruling 21n D5)", n_pre, n_post, SID),
                 sprintf("donor eval_id %s", hist$eval_id), ws_log), file.path(OUT, "warm_start.txt"))
    if (n_pre == 0L || n_post == 0L) status_pre <- "skipped_no_inbounds_seeds"
  }
  t0 <- Sys.time()
  TRACE <- NULL
  trace_hook <- function(e) TRACE <<- vapply(sys.calls(), function(x) paste(deparse(x, nlines = 1L), collapse = ""), "")
  res <- if (!is.null(status_pre)) NULL else { setwd(F0); r <- tryCatch(withCallingHandlers(switch(PROT,
    rws = run_three_stage_warmstart(
      wrapper = W, objective = spec$objective, constraints = spec$constraints,
      bounds_stage1 = spec$bounds_stage1, bounds_stage2 = spec$bounds_stage2, bounds_stage3 = spec$bounds_stage3,
      stage_transition_fn = spec$stage_transition_fn, budget_s1 = spec$budget_s1, budget_s2 = spec$budget_s2, budget_s3 = spec$budget_s3,
      n_init = spec$n_init, batch_size = spec$batch_size, fidelity_levels = spec$fidelity_levels, fidelity_costs = spec$fidelity_costs,
      initial_history_s1 = NULL, dimension_reduction = TRUE, importance_threshold = 0.05, verify_fidelity = spec$verify_fidelity,
      results_dir = file.path(OUT, "f0_out"), scenario_name = SID, scenario_config = spec$scenario_config, seed = spec$seed, verbose = TRUE),
    bws = { geti <- function(k, d) as.integer(Sys.getenv(k, d))
      run_three_stage_warmstart(
      wrapper = W, objective = spec$objective, constraints = spec$constraints,
      bounds_stage1 = spec$bounds_stage1, bounds_stage2 = spec$bounds_stage2, bounds_stage3 = spec$bounds_stage3,
      stage_transition_fn = spec$stage_transition_fn,
      budget_s1 = geti("BO_BUDGET_S1", "50"), budget_s2 = geti("BO_BUDGET_S2", "25"), budget_s3 = geti("BO_BUDGET_S3", "12"),
      n_init = geti("BO_N_INIT", "30"), batch_size = spec$batch_size,
      fidelity_levels = c(low = geti("BO_LOW_REPS", "500"), med = geti("BO_MED_REPS", "1500"), high = geti("BO_HIGH_REPS", "3000")),
      fidelity_costs = spec$fidelity_costs, verify_fidelity = geti("BO_HIGH_REPS", "3000"),
      results_dir = file.path(OUT, "f0_out"), scenario_name = TASK, scenario_config = spec$scenario_config,
      seed = geti("BO_SEED", "2025"), verbose = FALSE) },
    xphil = run_three_stage_warmstart(
      wrapper = W, objective = spec$objective, constraints = spec$constraints,
      bounds_stage1 = spec$bounds_stage1, bounds_stage2 = spec$bounds_stage2, bounds_stage3 = spec$bounds_stage3,
      stage_transition_fn = spec$stage_transition_fn, budget_s1 = spec$budget_s1, budget_s2 = spec$budget_s2, budget_s3 = spec$budget_s3,
      n_init = spec$n_init, batch_size = spec$batch_size, fidelity_levels = spec$fidelity_levels, fidelity_costs = spec$fidelity_costs,
      verify_fidelity = spec$verify_fidelity, initial_history_s1 = initial_history, results_dir = file.path(OUT, "f0_out"),
      scenario_name = TASK, scenario_config = spec$scenario_config, seed = as.integer(Sys.getenv("BO_SEED", "2025")), verbose = TRUE)),
    error = trace_hook), error = function(err) err); setwd(old); r }
  if (!is.null(TRACE)) writeLines(TRACE, file.path(OUT, "error_trace.txt"))
  wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(res, "error") && PROT == "xphil" && grepl("no rows within bounds|within bounds", conditionMessage(res), ignore.case = TRUE))
    status_pre <- "skipped_boundary_error"
  st <- if (!is.null(status_pre)) status_pre else if (inherits(res, "error")) paste("error:", conditionMessage(res)) else
    if (isTRUE(res$early_exit)) "gate_success" else "no_gate_success"
  # candidate = the design F0 reports (runner-true output; the historical probe "monotone override" that copied the
  # DONOR's best_design.csv is not reproduced, as merge_cross_phil_warmstart_nosnap.R also read the runner-true file)
  cand <- NULL
  if (!is.null(res) && !inherits(res, "error") && !is.null(res$best_theta)) {
    # gate values as the historical selection read them: <scenario_name>_best_design.csv (parameter/value/type),
    # as merge_cross_phil_warmstart_nosnap.R read_bd and analyze_scenarioB_variance.R gv did
    th <- as.list(res$best_theta)
    bdf <- file.path(OUT, "f0_out", paste0(if (PROT == "rws") SID else TASK, "_best_design.csv"))
    bd <- if (file.exists(bdf)) utils::read.csv(bdf, stringsAsFactors = FALSE) else NULL
    gm <- function(n) { v <- if (is.null(bd)) NULL else suppressWarnings(as.numeric(bd$value[bd$parameter == n]))
      if (!length(v)) NA_real_ else v[1] }
    cand <- data.frame(task = TASK, design = tr$design, scenario_id = SID, seed = SEED, status = st,
                       baton_version = as.character(utils::packageVersion("BATON")),
                       theta_json = as.character(jsonlite::toJSON(th[PN], auto_unbox = TRUE, digits = NA)),
                       N_max = as.numeric(th$total_n), power = gm("power"), type1 = gm("type1"), EN_null = gm("EN_null"),
                       EN_alt = gm("EN_alt"), weighted_EN_N = gm("weighted_EN_N"), best_objective = res$best_objective %||% NA_real_,
                       stringsAsFactors = FALSE)
    utils::write.csv(cand, file.path(OUT, "candidate.csv"), row.names = FALSE)
  }
  saveRDS(list(result = res, baton_version = as.character(utils::packageVersion("BATON")), task = TASK, design = tr$design, scenario_id = SID, protocol = PROT, seed = SEED, smoke_R = SMOKE_R,
               donor_task = tr$donor_task, donor_scenario = tr$donor_scenario, initial_history = initial_history, env = ENV,
               wall_s = wall, status = st), file.path(OUT, "search_result.rds"))
  ev <- if (file.exists(EVF)) utils::read.csv(EVF, stringsAsFactors = FALSE) else data.frame(site = character(0), engine_ok = logical(0))
  cat(sprintf("[retune] %s %s %s: %d wrapper calls (%s), engine_ok %s, wall %.1f min\n", TASK, SID, st, nrow(ev),
              paste(names(table(ev$site)), table(ev$site), collapse = " "), all(ev$engine_ok), wall / 60))
  writeLines(st, file.path(OUT, "SEARCH-STATUS.txt"))
}

# ================================================================================================================
if (PHASE %in% c("selcheck", "certify", "equiv")) {
  if (PHASE == "equiv") {
    DCSV <- normalizePath(opt("--design-csv")); bd <- utils::read.csv(DCSV, stringsAsFactors = FALSE)
    bd <- bd[bd$type == "design_parameter" & bd$parameter %in% PN, ]
    th <- stats::setNames(as.list(as.numeric(bd$value)), bd$parameter)[PN]
    seeds <- as.integer(strsplit(opt("--seeds"), ",")[[1]]); src <- c(design_csv_md5 = md5f(DCSV))
  } else if (PHASE == "selcheck") {
    SD <- normalizePath(opt("--search"))
    sr <- readRDS(file.path(SD, "search_result.rds"))
    if (!identical(sr$task, TASK) || (!identical(sr$smoke_R, 0L) && TEST_R == 0L)) stop("search directory is not the production search of ", TASK)
    cf <- file.path(SD, "candidate.csv"); if (!file.exists(cf)) stop("search of ", TASK, " produced no candidate (status ", sr$status, ")")
    cand <- utils::read.csv(cf, stringsAsFactors = FALSE); th <- theta_of(cand$theta_json)
    seeds <- as.integer(strsplit(tr$selection_seeds, ",")[[1]])
    src <- c(search_md5 = md5f(file.path(SD, "search_result.rds")), candidate_md5 = md5f(cf))
  } else {
    th <- theta_of(cr$theta_json); seeds <- CSEED; src <- c(cert_design_md5 = md5f(file.path(SEL, "cert_design.csv")))
  }
  if (!setequal(names(th), PN)) stop("theta names differ from the stage-1 parameters")
  for (p in PN) if (th[[p]] < spec$bounds_stage1[[p]][1] - 1e-9 || th[[p]] > spec$bounds_stage1[[p]][2] + 1e-9) stop("theta ", p, " outside stage-1 bounds")
  # frozen design id: a probe task (design R01p / R02p) that wins its target certifies as that design (R01 / R02)
  DES_ID <- if (PHASE == "certify") cr$design else sub("p$", "", tr$design)
  if (PHASE == "certify" && !identical(sub("p$", "", tr$design), cr$design)) stop("task ", TASK, " is not a run of design ", cr$design)
  rows <- list(); setwd(F0)
  for (s in seeds) {
    pt0 <- proc.time(); t0 <- Sys.time()
    m <- W(th, fidelity = "high", seed = s)
    wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    RW <- if (TEST_R > 0L) TEST_R else 10000L
    R <- attr(m, "n_rep") %||% NA; cc <- counts(m, RW)
    rows[[length(rows) + 1]] <- data.frame(phase = PHASE, task = TASK, design = DES_ID, scenario_id = SID, seed = s, R = RW,
      n_rep = R, power = m[["power"]], type1 = m[["type1"]], power_count = cc[["power_count"]], type1_count = cc[["type1_count"]],
      EN_null = m[["EN_null"]], EN_alt = m[["EN_alt"]], weighted_EN_N = m[["weighted_EN_N"]], theta_total_n = th$total_n,
      strict_feasible = isTRUE(m[["power"]] >= 0.80 && m[["type1"]] <= 0.10), mode = "p6", dropout = "off", workers = WORKERS,
      baton_version = as.character(utils::packageVersion("BATON")),
      wall_s = wall, alloc_core_s = wall * WORKERS, error_flag = FALSE, stringsAsFactors = FALSE)
  }
  setwd(old)
  out <- do.call(rbind, rows)
  if (anyNA(out$power_count) || anyNA(out$type1_count) || !all(out$n_rep == out$R)) stop("counts not exact or n_rep != R")
  utils::write.csv(out, file.path(OUT, "rows.csv"), row.names = FALSE)
  writeLines(sprintf("%s %s", names(src), src), file.path(OUT, "inputs.md5"))
  cat(sprintf("[retune] %s %s %s: %s\n", PHASE, TASK, tr$design,
              paste(sprintf("seed %d power %.4f type1 %.4f E0N %.2f", out$seed, out$power, out$type1, out$EN_null), collapse = " | ")))
}
