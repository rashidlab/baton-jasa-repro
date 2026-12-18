# p6recert.R -- E2 P6 recertification driver (docs/reviews/jasa_round1/e2-p6-recert-plan.md). One process evaluates
# a subset of the 32 distinct E2 selected designs at R replicates and given seeds, under one simulator mode.
#
#   Rscript p6recert.R --designs-file designs.rds --out <dir> --mode p6|p6false|frozen --instrument split|probe|none
#                      --designs D01,D07|all --R 10000 --seeds 9001[,9002...] [--allow-test-R 1]
#
# Simulator: the frozen F0 P-B wrapper and problem definition exactly as the E2 certification built them
# (pilot_problem("P-B", workers) from the E2 harness, sourced read-only), called as problem$simulate does
# (wrapper(theta, fidelity = "high", seed) then problem$convert). Only the library (env R_LIBS), the P6 option and
# F = 6 (p6r_protocol.R) differ. R = 10,000 is the F0 "high" label unchanged; any other R is a TEST-ONLY override of
# the wrapper's fidelity map in a child environment (--allow-test-R 1), labelled in every row.
# No E2 file is written: results go to --out only; evaluate() and its ledgers are not used.
#
# Guards (plan Section 5 breakage inventory):
#   1 P6 option/F reaching the simulator: one run_scenarios call per evaluation, with the mode's F and option
#     (p6r_check_calls); and the values seen inside the simulating frame on every worker (W lines)
#   2 library on workers: every worker reports the build field read from disk and its library dir (W lines);
#     master asserts the loaded namespace path, build field and formals (p6r_install)
#   3 stop-timing split: in-process interim_check instrumentation; fails closed unless the logged futility stops
#     equal PET_fut x R exactly per hypothesis
#   4 design key: theta from run_state (designs.rds) -> assert_theta (E2 evaluator) must return the same values
#     with integer coordinates exactly integer; the key string must reproduce theta
#   5 ports: the sbatch registers a free port (R_PARALLEL_PORT) under flock; checked here before any simulation
#   6 fail-closed: a row is complete only if every check passes; otherwise error_flag TRUE with the reasons
a <- commandArgs(TRUE)
opt <- function(flag, def = NULL) { i <- match(flag, a); if (is.na(i)) { if (is.null(def)) stop("missing ", flag); def } else a[i + 1] }
MODE <- opt("--mode"); INSTR <- opt("--instrument", "split"); OUT <- opt("--out"); DF <- opt("--designs-file")
R <- as.integer(opt("--R")); SEEDS <- as.integer(strsplit(opt("--seeds"), ",")[[1]]); DSEL <- opt("--designs")
ALLOW_TEST_R <- identical(opt("--allow-test-R", "0"), "1")
P6R_ROOT <- Sys.getenv("P6R_ROOT"); EXP_LIB <- Sys.getenv("P6R_EXPECTED_LIB")
stopifnot(nzchar(P6R_ROOT), nzchar(EXP_LIB), MODE %in% c("p6", "p6false", "frozen"), INSTR %in% c("split", "probe", "none"))
if (!all(SEEDS %in% 9001:9005) || anyDuplicated(SEEDS)) stop("seeds must be distinct values in 9001-9005 (cert seeds)")
if (is.na(R) || R < 1L) stop("R must be a positive integer")
if (R != 10000L && !ALLOW_TEST_R) stop("R = ", R, " is not the certification R; pass --allow-test-R 1 for a test run")
if (R == 10000L && ALLOW_TEST_R) stop("--allow-test-R is for R != 10,000 only")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (file.exists(file.path(OUT, "rows.csv"))) stop("output directory already holds rows.csv: ", OUT, " (no overwrite)")

# --- environment and E2 harness (read-only) -------------------------------------------------------------------
Sys.setenv(PILOT_FROZEN_LIB = EXP_LIB)
source(file.path(Sys.getenv("PILOT_ROOT"), "R", "job_header.R"))
hdr <- pilot_job_header(check_port = FALSE)
port <- Sys.getenv("R_PARALLEL_PORT"); reg <- Sys.getenv("P6R_PORT_REG")
if (!grepl("^[0-9]+$", port)) stop("R_PARALLEL_PORT not set to a fixed port")
rl <- strsplit(readLines(reg, warn = FALSE), " +")
hit <- Filter(function(z) length(z) >= 3 && z[1] == port && z[3] == "active", rl)
if (length(hit) != 1L || hit[[1]][2] != Sys.getenv("SLURM_JOB_ID"))
  stop("port ", port, " is not registered exactly once as active to job ", Sys.getenv("SLURM_JOB_ID"), " in ", reg)
for (f in c("evaluator.R", "problems.R", "certify.R")) source(file.path(PILOT_ROOT, "R", f))
source(file.path(P6R_ROOT, "R", "p6r_protocol.R"))
src_sha <- vapply(c(file.path(PILOT_ROOT, "R", c("job_header.R", "evaluator.R", "problems.R", "certify.R")),
                    file.path(P6R_ROOT, "R", c("p6r_protocol.R", "p6recert.R"))),
                  function(f) unname(tools::md5sum(f)), "")

workers <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK"))
problem <- pilot_problem("P-B", workers)   # asserts the F0 worktree (f0_load_singlearm) and the manifest values
p6r_install(MODE, INSTR, ev_dir = file.path(OUT, "events", "_init"), expected_lib = EXP_LIB)
target_arm <- environment(problem$wrapper)$exp_arm_name
if (!is.character(target_arm) || length(target_arm) != 1) stop("target arm not found in the F0 wrapper environment")
w <- problem$wrapper
fid <- environment(w)$fidelity_levels
if (!identical(unname(fid[["high"]]), 10000)) stop("F0 high fidelity is not 10,000")
if (R != 10000L) {                      # TEST-ONLY: child environment with the high label set to R
  e <- new.env(parent = environment(w)); fl <- fid; fl[["high"]] <- R
  assign("fidelity_levels", fl, envir = e); environment(w) <- e
}

# --- designs ---------------------------------------------------------------------------------------------------
dz <- readRDS(DF)$designs
if (nrow(dz) != 32L || anyDuplicated(dz$key)) stop("designs.rds must hold 32 distinct designs (has ", nrow(dz), ")")
ids <- if (identical(DSEL, "all")) dz$design_id else strsplit(DSEL, ",")[[1]]
if (!all(ids %in% dz$design_id) || anyDuplicated(ids)) stop("unknown or duplicated design id(s): ", DSEL)
cat(sprintf("== p6recert mode %s instrument %s R %d seeds %s designs %s workers %d port %s host %s\n", MODE, INSTR, R,
            paste(SEEDS, collapse = ","), paste(ids, collapse = ","), workers, port, Sys.info()[["nodename"]]))

PN <- problem$param_names
rows <- list()
for (id in ids) for (seed in SEEDS) {
  d <- dz[dz$design_id == id, ]
  why <- character(0); bad <- function(...) why <<- c(why, sprintf(...))
  theta_rs <- unlist(d[1, PN])
  kv <- as.numeric(trimws(strsplit(d$key, "|", fixed = TRUE)[[1]]))
  if (length(kv) != length(PN) || any(abs(kv - theta_rs) > 1e-9 * pmax(1, abs(theta_rs)))) bad("key does not reproduce theta")
  th <- tryCatch(assert_theta(problem, as.list(theta_rs)), error = function(e) e)
  if (inherits(th, "error")) { bad("assert_theta: %s", conditionMessage(th)); th <- as.list(theta_rs) }
  if (!identical(unname(unlist(th)[PN]), unname(theta_rs))) bad("theta changed by assert_theta (rounding/coercion)")
  evd <- file.path(OUT, "events", sprintf("%s_s%d", id, seed)); p6r_set_ev_dir(evd)
  n0 <- p6r_ncalls(); pt0 <- proc.time(); t0 <- Sys.time()
  res <- tryCatch(with_f0_wd(w(as.list(th), fidelity = "high", seed = seed)), error = function(e) e)
  wall <- as.numeric(difftime(Sys.time(), t0, units = "secs")); pt <- proc.time() - pt0
  cpu_s <- sum(pt[c("user.self", "sys.self", "user.child", "sys.child")], na.rm = TRUE)
  o <- NULL
  if (inherits(res, "error")) bad("simulator error: %s", conditionMessage(res)) else {
    o <- tryCatch(problem$convert(res, th), error = function(e) e)
    if (inherits(o, "error")) { bad("convert: %s", conditionMessage(o)); o <- NULL }
  }
  ck <- p6r_check_calls(n0, 1L)
  if (!ck$ok) bad("override check: %d run_scenarios call(s), F {%s}, option {%s}", ck$n_calls,
                  paste(ck$F_values, collapse = ","), paste(ck$option_values, collapse = ","))
  m <- if (is.null(o)) NULL else res
  if (!is.null(o)) {
    core <- c(o$objective, o$power, o$type1)
    if (any(!is.finite(core))) bad("non-finite objective/power/type1")
    if (any(c(o$power, o$type1) < 0 | c(o$power, o$type1) > 1, na.rm = TRUE)) bad("power/type1 outside [0,1]")
    if (!isTRUE(o$n_rep == R)) bad("n_rep %s != R %d", format(o$n_rep), R)
    for (v in c("power", "type1")) { p <- o[[v]]; se <- o[[paste0(v, "_se")]]; b <- sqrt(p * (1 - p) / R)
      if (!is.finite(se) || (b > 0 && abs(se - b) > 0.05 * b)) bad("%s_se %s vs binomial %s", v, format(se), format(b)) }
  }
  if (!(wall > R / 10000)) bad("wall %.3f s too short for R = %d", wall, R)
  # worker evidence (W lines) and the futility split (F lines)
  ev <- tryCatch(p6r_read_events(evd), error = function(e) e)
  nw <- NA_integer_; split <- NULL
  if (inherits(ev, "error")) bad("events: %s", conditionMessage(ev)) else if (INSTR != "none") {
    W <- ev$W
    exp_build <- if (MODE == "frozen") "none" else P6R_CONST$et_sha
    exp_opt <- switch(MODE, p6 = "TRUE", p6false = "FALSE", frozen = "NA")
    if (is.null(W) || !setequal(unique(W$hyp), c("null", "alt"))) bad("worker probe: hypotheses seen {%s}", paste(unique(W$hyp), collapse = ","))
    else {
      nw <- length(unique(W$pid[W$pid != Sys.getpid()]))
      if (R >= 100 && workers > 1 && nw < 2) bad("worker probe: only %d worker process(es) reported", nw)
      if (any(W$build != exp_build)) bad("worker build {%s} != %s", paste(unique(W$build), collapse = ","), exp_build)
      if (any(W$lib != normalizePath(EXP_LIB))) bad("worker library {%s}", paste(unique(W$lib), collapse = ","))
      if (any(W$frame_opt != exp_opt)) bad("worker frame looks_stop_at_final {%s} != %s", paste(unique(W$frame_opt), collapse = ","), exp_opt)
      if (any(as.numeric(W$frame_F) != .p6r$F_target)) bad("worker frame min_follow_up_at_final {%s} != %g", paste(unique(W$frame_F), collapse = ","), .p6r$F_target)
    }
    if (INSTR == "split" && !is.null(m)) {
      split <- tryCatch(p6r_split(ev$F, target_arm, R, list(null = unname(m[["PET_fut_null"]]), alt = unname(m[["PET_fut_alt"]]))),
                        error = function(e) e)
      if (inherits(split, "error")) { bad("split: %s", conditionMessage(split)); split <- NULL }
      else if (MODE == "p6" && sum(split$after_full_postT) > 0) bad("P6: %d futility stop(s) at or after T*", sum(split$after_full_postT))
    }
  }
  flag <- length(why) > 0
  cls <- if (!flag) pool_and_classify(data.frame(power = o$power, type1 = o$type1, objective = o$objective,
                                                 objective_se = o$objective_se, n_rep = o$n_rep), problem$constraints_nominal) else NULL
  g <- function(x, nm) if (is.null(x)) NA_real_ else unname(x[[nm]])
  sp <- function(h, col) if (is.null(split)) NA_real_ else split[split$hyp == h, col]
  row <- data.frame(
    design_id = id, run_ids = paste(dz$run_id[dz$key == d$key], collapse = ";"), mode = MODE, instrument = INSTR,
    test_R = R != 10000L, R = R, seed = seed, as.list(stats::setNames(unname(unlist(th)[PN]), paste0("theta_", PN))),
    power = g(o, "power"), type1 = g(o, "type1"), objective = g(o, "objective"), power_se = g(o, "power_se"),
    type1_se = g(o, "type1_se"), objective_se = g(o, "objective_se"), n_rep = g(o, "n_rep"),
    EN_null = g(m, "EN_null"), EN_alt = g(m, "EN_alt"), PET_fut_null = g(m, "PET_fut_null"), PET_fut_alt = g(m, "PET_fut_alt"),
    PET_eff_null = g(m, "PET_eff_null"), PET_eff_alt = g(m, "PET_eff_alt"),
    status_1seed = if (is.null(cls)) NA_character_ else cls$status,
    power_lb = if (is.null(cls)) NA_real_ else cls$constraints$normal_bound[cls$constraints$metric == "power"],
    type1_ub = if (is.null(cls)) NA_real_ else cls$constraints$normal_bound[cls$constraints$metric == "type1"],
    fut_before_full_null = sp("null", "p_before_full"), fut_after_full_preT_null = sp("null", "p_after_full_preT"),
    fut_after_full_postT_null = sp("null", "p_after_full_postT"),
    fut_before_full_alt = sp("alt", "p_before_full"), fut_after_full_preT_alt = sp("alt", "p_after_full_preT"),
    fut_after_full_postT_alt = sp("alt", "p_after_full_postT"),
    frozen_status = d$frozen_status, frozen_power = d$frozen_power, frozen_power_lb = d$frozen_power_lb,
    frozen_type1 = d$frozen_type1, frozen_type1_ub = d$frozen_type1_ub, frozen_objective = d$frozen_objective,
    frozen_objective_se = d$frozen_objective_se,
    error_flag = flag, error_msg = paste(why, collapse = " | "), override_calls = ck$n_calls,
    override_F = paste(ck$F_values, collapse = ","), override_opt = paste(ck$option_values, collapse = ","),
    n_workers_seen = nw, wall_s = wall, cpu_s = cpu_s, cpus = workers, alloc_core_s = wall * workers,
    host = Sys.info()[["nodename"]], port = port, job = Sys.getenv("SLURM_JOB_ID"), lib = EXP_LIB,
    et_build = utils::packageDescription("evolveTrial")[[P6R_CONST$build_field]] %||% "422eb40 (frozen)",
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), stringsAsFactors = FALSE, check.names = FALSE)
  saveRDS(list(row = row, res = res, split = split, events = if (inherits(ev, "error")) NULL else ev,
               header = hdr, src_md5 = src_sha, theta = th, key = d$key),
          file.path(OUT, sprintf("row_%s_s%d_%s.rds", id, seed, MODE)))
  rows[[length(rows) + 1L]] <- row
  cat(sprintf("%s seed %d: power %.5f type1 %.5f obj %.4f | split null %s alt %s | workers %s | wall %.1f s | %s%s\n",
              id, seed, row$power, row$type1, row$objective,
              paste(signif(c(row$fut_before_full_null, row$fut_after_full_preT_null, row$fut_after_full_postT_null), 4), collapse = "/"),
              paste(signif(c(row$fut_before_full_alt, row$fut_after_full_preT_alt, row$fut_after_full_postT_alt), 4), collapse = "/"),
              format(nw), wall, if (flag) "ERROR: " else "OK", row$error_msg))
}
rr <- do.call(rbind, rows)
utils::write.csv(rr, file.path(OUT, "rows.csv"), row.names = FALSE)
cat(sprintf("== done: %d row(s), %d errored; src md5 %s\n", nrow(rr), sum(rr$error_flag), paste(substr(src_sha, 1, 8), collapse = " ")))
quit(status = if (any(rr$error_flag)) 1 else 0)
