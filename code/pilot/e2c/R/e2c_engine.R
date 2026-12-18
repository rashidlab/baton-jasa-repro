# e2c_engine.R -- E2c (PI ruling 2026-10-23b): the frozen E2 harness with ONLY the simulator switched to the Tier 1
# corrected model, plus the certification the ruling prescribes. Sourced by bin/run_pilot_run.R when PILOT_E2C=1,
# after pilot_source_all() and before any problem is built. With PILOT_E2C unset nothing here is sourced, so E2 and
# every other user of the harness are unchanged.
#
# In THIS process only (nothing on disk is edited; evolveTrial FORK workers inherit the namespace and options):
#  1. Engine, exactly as Tier 1 (RETUNE_T1_FREEZE.md Section 2, retune_run.R): verify_m4_install("off") and then
#     p6r_install("p6", "probe"), from the two Tier 1 files sourced unchanged (md5 = the freeze lines, which equal the
#     Tier 1 freeze), with evolveTrial 7565a17 + M4 patch 83de2c8b and BATON 0.4.0 from PILOT_FROZEN_LIB (job_header.R
#     already asserted that both packages resolve there and that BATON is 0.4.0).
#  2. Echo on EVERY simulator call: an outermost wrapper on evolveTrial::run_scenarios, carrying the original formals
#     (F0 reads formals(evolveTrial::run_scenarios) to choose its percentile path, warmstart_core.R:808 and
#     verification_helpers.R:150, so the E2 code path is kept), checks after each call that the P6 switch saw exactly
#     one call with F 6 and option TRUE, the M4 switch logged exactly one call with switch off and FALSE passed, and
#     every reporting worker's simulating frame held random_dropout FALSE, F 6, looks_stop_at_final TRUE, build 7565a17
#     and the expected library. One row per call in <engine dir>/engine_echo.tsv. Any other echo writes ENGINE-FAIL.txt
#     and ends the process with status 3 (a harness defect, never an errored evaluation). A call that errors inside
#     the simulator is logged (status error) and the error propagates, as in E2 (charged as an errored evaluation).
#  3. Certification (ruling: as in Tier 1): problem$cert_seeds = the freeze's fresh seeds, and pool_and_classify is
#     replaced by the exact one-sided Clopper-Pearson rule at alpha = 0.05 / m, m the freeze's family size.
#  4. TEST ONLY, refused with PILOT_PRODUCTION=1: PILOT_E2C_TEST_R=1 scales R 3,000 / 5,000 / 10,000 to
#     300 / 500 / 1,000 wherever the harness and F0 read it; PILOT_E2C_SMOKE_BATON="s1:s2:s3" sets the BATON stage
#     budgets (with run_pilot_run.R's baton_n_init key). Every such run is labelled in its state (smoke_labels).
#
# Environment (set by job.sbatch from the e2c env): PILOT_E2C_FREEZE (E2C_FREEZE.md), PILOT_E2C_P6R
# (p6r_protocol.R), PILOT_E2C_M4S (verify_m4_switch.R), PILOT_E2C_ENGINE_DIR (per job; a per-process subdir is used).

E2C <- new.env(parent = emptyenv())

e2c_freeze_lines <- function(f = Sys.getenv("PILOT_E2C_FREEZE")) {
  if (!nzchar(f) || !file.exists(f)) stop("E2c: PILOT_E2C_FREEZE not set or not readable: '", f, "'")
  L <- readLines(f, warn = FALSE)
  L <- L[grepl("^E2C_[A-Z0-9_]+: ", L)]
  k <- sub(":.*$", "", L); v <- trimws(sub("^[^:]*: ", "", L))
  if (anyDuplicated(k)) stop("E2c freeze: duplicated line(s) ", paste(unique(k[duplicated(k)]), collapse = ", "))
  stats::setNames(v, k)
}

e2c_freeze <- function() {
  if (!is.null(E2C$fz)) return(E2C$fz)
  v <- e2c_freeze_lines()
  need <- c("E2C_CERT_SEEDS", "E2C_FAMILY_M", "E2C_ALPHA", "E2C_P6R_PROTOCOL_MD5", "E2C_M4_SWITCH_MD5", "E2C_ET_SHA",
            "E2C_M4_PATCH_MD5", "E2C_BATON_VERSION", "E2C_F0_SHA", "E2C_CERT_R")
  miss <- setdiff(need, names(v)); if (length(miss)) stop("E2c freeze lacks: ", paste(miss, collapse = ", "))
  s <- as.integer(strsplit(v[["E2C_CERT_SEEDS"]], "-", fixed = TRUE)[[1]])
  if (length(s) != 2 || anyNA(s) || s[2] < s[1]) stop("E2C_CERT_SEEDS must be 'a-b'")
  m <- as.integer(v[["E2C_FAMILY_M"]]); al <- as.numeric(v[["E2C_ALPHA"]])
  if (is.na(m) || m < 1 || !isTRUE(abs(al - 0.05 / m) < 1e-12)) stop("E2C_ALPHA ", al, " != 0.05 / E2C_FAMILY_M (", m, ")")
  E2C$fz <- list(cert_seeds = seq.int(s[1], s[2]), m = m, alpha = al, p6r_md5 = v[["E2C_P6R_PROTOCOL_MD5"]],
                 m4s_md5 = v[["E2C_M4_SWITCH_MD5"]], et_sha = v[["E2C_ET_SHA"]], m4_patch = v[["E2C_M4_PATCH_MD5"]],
                 baton = v[["E2C_BATON_VERSION"]], f0 = v[["E2C_F0_SHA"]], cert_R = as.integer(v[["E2C_CERT_R"]]))
  E2C$fz
}

# ---- certification rule (3) --------------------------------------------------------------------------------------
e2c_cp_lo <- function(x, n, al) if (x <= 0) 0 else stats::qbeta(al, x, n - x + 1)
e2c_cp_hi <- function(x, n, al) if (x >= n) 1 else stats::qbeta(1 - al, x + 1, n - x)

#' Same signature and return shape as certify.R pool_and_classify(); the decision is the exact one-sided
#' Clopper-Pearson bound at alpha = 0.05 / m on the pooled counts (Tier 1, RETUNE_T1_FREEZE.md Section 4):
#' certified iff power LL >= 0.80 and type I UL <= 0.10; unresolved iff both pooled point estimates meet nominal but
#' a bound does not (the harness's third state); not certified otherwise. The normal bounds stay in the table
#' (columns normal_bound, normal_ok) for reference only. Counts must be integers (fail closed).
e2c_pool_and_classify <- function(outs, constraints_nominal, z = CERT_Z) {
  al <- e2c_freeze()$alpha
  need <- c("power", "type1", "objective", "objective_se", "n_rep")
  miss <- setdiff(need, names(outs)); if (length(miss)) stop("cert outputs missing: ", paste(miss, collapse = ", "))
  err <- is.na(outs$power) | is.na(outs$type1) | is.na(outs$objective)
  if ("error_flag" %in% names(outs)) err <- err | (outs$error_flag %in% TRUE)
  N <- sum(outs$n_rep)
  res <- list(n_seeds = nrow(outs), n_errored = sum(err), N = N, rule = sprintf(
    "E2c: exact one-sided Clopper-Pearson, alpha = 0.05 / %d = %.10g (PI ruling 2026-10-23b, as Tier 1)", e2c_freeze()$m, al),
    alpha = al, family_m = e2c_freeze()$m)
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
    xi <- outs[[m]] * outs$n_rep
    if (any(abs(xi - round(xi)) > 1e-6)) stop("E2c certification: ", m, " x n_rep is not an integer count")
    if (any(xi < -1e-9 | xi > outs$n_rep + 1e-9)) stop("E2c certification: ", m, " outside [0, 1]")
    x <- sum(round(xi)); p <- x / N; se <- sqrt(p * (1 - p) / N)
    if (d == "<=") {
      nb <- p + z * se; cp <- e2c_cp_hi(x, N, al); pt_ok <- p <= b; cp_ok <- cp <= b; nb_ok <- nb <= b
    } else if (d == ">=") {
      nb <- p - z * se; cp <- e2c_cp_lo(x, N, al); pt_ok <- p >= b; cp_ok <- cp >= b; nb_ok <- nb >= b
    } else stop("constraint dir must be >= or <=")
    rows[[i]] <- data.frame(metric = m, dir = d, nominal = b, estimate = p, se = se, count = x,
                            normal_bound = nb, cp_bound = cp, cp_alpha = al, point_ok = pt_ok,
                            normal_ok = nb_ok, cp_ok = cp_ok, stringsAsFactors = FALSE)
  }
  tab <- do.call(rbind, rows)
  res$constraints <- tab
  res$status <- if (all(tab$cp_ok)) "certified" else if (all(tab$point_ok)) "unresolved" else "not certified"
  res
}

# ---- engine (1) and echo (2) --------------------------------------------------------------------------------------
e2c_md5 <- function(f) unname(tools::md5sum(f))

e2c_fail <- function(msg) {
  f <- file.path(E2C$dir, "ENGINE-FAIL.txt")
  E2C$failed <- TRUE
  writeLines(c(format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), msg), f)
  cat("[e2c] ENGINE FAIL:", msg, "\n")
  quit(save = "no", status = 3)
}

e2c_rd <- function(f) if (file.exists(f)) readLines(f, warn = FALSE) else character(0)

# New M4 worker-probe lines since the last call (files are per pid; only grown files are read).
e2c_new_probe_lines <- function() {
  fs <- list.files(E2C$m4probe, "^probe_[0-9]+\\.tsv$", full.names = TRUE)
  out <- character(0)
  for (f in fs) {
    L <- e2c_rd(f); n0 <- E2C$probe_seen[[f]] %||% 0L
    if (length(L) > n0) { out <- c(out, L[(n0 + 1L):length(L)]); E2C$probe_seen[[f]] <- length(L) }
  }
  out
}

e2c_install_engine <- function() {
  fz <- e2c_freeze()
  p6r <- Sys.getenv("PILOT_E2C_P6R"); m4s <- Sys.getenv("PILOT_E2C_M4S"); base <- Sys.getenv("PILOT_E2C_ENGINE_DIR")
  if (!file.exists(p6r) || !file.exists(m4s)) stop("E2c: PILOT_E2C_P6R / PILOT_E2C_M4S not readable")
  if (e2c_md5(p6r) != fz$p6r_md5) stop("E2c: p6r_protocol.R md5 ", e2c_md5(p6r), " != freeze ", fz$p6r_md5)
  if (e2c_md5(m4s) != fz$m4s_md5) stop("E2c: verify_m4_switch.R md5 ", e2c_md5(m4s), " != freeze ", fz$m4s_md5)
  if (!nzchar(base)) stop("E2c: PILOT_E2C_ENGINE_DIR not set")
  lib <- normalizePath(PILOT_FROZEN_LIB)
  d <- utils::packageDescription("evolveTrial", lib.loc = lib)
  if (!identical(d$P6RecertEvolveTrialSHA, fz$et_sha)) stop("E2c: evolveTrial build ", d$P6RecertEvolveTrialSHA %||% "NA", " != ", fz$et_sha)
  if (!identical(d$VerifyM4PatchMD5, fz$m4_patch)) stop("E2c: evolveTrial M4 patch ", d$VerifyM4PatchMD5 %||% "NA", " != ", fz$m4_patch)
  if (as.character(utils::packageVersion("BATON", lib.loc = lib)) != fz$baton) stop("E2c: BATON version != ", fz$baton)
  if (!identical(PILOT_F0_SHA, fz$f0)) stop("E2c: harness F0 ", PILOT_F0_SHA, " != freeze ", fz$f0)
  E2C$dir <- file.path(base, sprintf("pid%d", Sys.getpid()))
  if (dir.exists(E2C$dir)) stop("E2c: engine directory exists: ", E2C$dir)
  dir.create(E2C$dir, recursive = TRUE)
  E2C$lib <- lib
  E2C$m4log <- file.path(E2C$dir, "m4_switch_calls.tsv"); E2C$m4probe <- file.path(E2C$dir, "m4_probe")
  E2C$p6ev <- file.path(E2C$dir, "p6_events"); E2C$echo <- file.path(E2C$dir, "engine_echo.tsv")
  E2C$probe_seen <- list(); E2C$k <- 0L; E2C$n_ok <- 0L; E2C$n_err <- 0L
  ns <- new.env(parent = globalenv())
  sys.source(m4s, envir = ns); sys.source(p6r, envir = ns)
  E2C$ns <- ns
  etns <- asNamespace("evolveTrial")
  orig_formals <- formals(get("run_scenarios", envir = etns))
  if (dirname(normalizePath(getNamespaceInfo("evolveTrial", "path"))) != lib) stop("E2c: evolveTrial loaded from another library")
  # Tier 1 order (retune_run.R:191-192): M4 switch off, then P6.
  ns$verify_m4_install("off", E2C$m4log, E2C$m4probe)
  ns$p6r_install("p6", "probe", ev_dir = file.path(E2C$p6ev, "_init"), expected_lib = lib)
  inner <- get("run_scenarios", envir = etns)
  E2C$inner <- inner
  outer <- function() {
    mc <- match.call(expand.dots = TRUE)
    mc[[1L]] <- E2C$inner
    k <- E2C$k + 1L; E2C$k <- k
    n4 <- length(e2c_rd(E2C$m4log)); n6 <- E2C$ns$p6r_ncalls()
    invisible(e2c_new_probe_lines())                     # drain (nothing new is expected between calls)
    E2C$ns$p6r_set_ev_dir(file.path(E2C$p6ev, sprintf("c%06d", k)))
    pf <- parent.frame()
    ba <- tryCatch(eval(mc$base_args, pf), error = function(e) NULL)   # evaluated once, passed as a value
    if (!is.null(ba)) mc$base_args <- ba
    t0 <- Sys.time()
    res <- tryCatch(eval(mc, pf), error = function(e) e)
    ok <- !inherits(res, "error")
    m4n <- e2c_rd(E2C$m4log); m4n <- if (length(m4n) > n4) m4n[(n4 + 1L):length(m4n)] else character(0)
    pr <- e2c_new_probe_lines()
    nc <- E2C$ns$p6r_ncalls() - n6; ck <- E2C$ns$p6r_check_calls(n6, nc)
    ev <- tryCatch(E2C$ns$p6r_read_events(E2C$ns$.p6r$ev_dir)$W, error = function(e) NULL)
    sp <- function(x, i) unique(vapply(strsplit(x, "\t", fixed = TRUE), `[`, "", i))
    m4sw <- sp(m4n, 3); m4pass <- sp(m4n, 4); prv <- sp(pr, 3)
    u <- function(col) if (is.null(ev)) character(0) else unique(as.character(ev[[col]]))
    p6F <- u("frame_F"); p6o <- u("frame_opt"); p6b <- u("build"); p6l <- u("lib")
    nw <- if (is.null(ev)) 0L else length(unique(ev$pid))
    eng_ok <- nc == 1L && isTRUE(ck$ok) && length(m4n) == 1L && identical(m4sw, "off") && identical(m4pass, "FALSE") &&
      length(pr) >= 1L && identical(prv, "FALSE") && identical(p6F, "6") && identical(p6o, "TRUE") &&
      identical(p6b, E2C$fz_et) && identical(p6l, E2C$lib) && nw >= 1L
    echo <- sprintf("p6[calls=%d F=%s opt=%s workers=%d frameF=%s frameOpt=%s build=%s lib=%s] dropout[calls=%d switch=%s passed=%s workers=%d seen=%s]",
                    nc, paste(ck$F_values, collapse = "/"), paste(ck$option_values, collapse = "/"), nw,
                    paste(p6F, collapse = "/"), paste(p6o, collapse = "/"), substr(paste(p6b, collapse = "/"), 1, 7),
                    if (identical(p6l, E2C$lib)) "expected" else paste(p6l, collapse = "/"),
                    length(m4n), paste(m4sw, collapse = "/"), paste(m4pass, collapse = "/"), length(pr), paste(prv, collapse = "/"))
    nsim <- if (is.list(ba) && length(ba$num_simulations) == 1L) as.integer(ba$num_simulations) else NA_integer_
    row <- data.frame(call = k, pid = Sys.getpid(), status = if (ok) "ok" else paste("error:", conditionMessage(res)),
                      engine_ok = eng_ok || !ok, engine_echo = echo, num_simulations = nsim,
                      wall_s = as.numeric(difftime(Sys.time(), t0, units = "secs")),
                      timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), stringsAsFactors = FALSE)
    utils::write.table(row, E2C$echo, sep = "\t", row.names = FALSE, col.names = !file.exists(E2C$echo),
                       append = file.exists(E2C$echo), quote = TRUE)
    if (!ok) { E2C$n_err <- E2C$n_err + 1L; stop(res) }
    if (!eng_ok) e2c_fail(sprintf("call %d: %s", k, echo))
    E2C$n_ok <- E2C$n_ok + 1L
    res
  }
  formals(outer) <- orig_formals
  environment(outer) <- globalenv()
  E2C$fz_et <- fz$et_sha
  utils::assignInNamespace("run_scenarios", outer, ns = "evolveTrial")
  if (!identical(names(formals(evolveTrial::run_scenarios)), names(orig_formals))) stop("E2c: run_scenarios formals not kept")
  writeLines(c(sprintf("E2c engine installed %s pid %d host %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), Sys.getpid(), Sys.info()[["nodename"]]),
               sprintf("evolveTrial %s build %s M4 patch %s lib %s", utils::packageVersion("evolveTrial", lib.loc = lib), d$P6RecertEvolveTrialSHA, d$VerifyM4PatchMD5, lib),
               sprintf("BATON %s; F0 %s; p6r_protocol.R %s; verify_m4_switch.R %s", fz$baton, fz$f0, fz$p6r_md5, fz$m4s_md5),
               sprintf("switches: M4 off (random_dropout FALSE), P6 (min_follow_up_at_final 0 -> 6, looks_stop_at_final TRUE)"),
               sprintf("certification: seeds %d-%d, R %d per seed, exact one-sided CP alpha 0.05/%d", min(fz$cert_seeds), max(fz$cert_seeds), fz$cert_R, fz$m)),
             file.path(E2C$dir, "ENGINE.txt"))
  reg.finalizer(E2C, function(e) {
    if (!is.null(e$dir) && dir.exists(e$dir)) {
      msg <- sprintf("E2C ENGINE SUMMARY: %d run_scenarios calls, %d engine-ok, %d simulator errors, %d engine failure(s)",
                     e$k, e$n_ok, e$n_err, as.integer(isTRUE(e$failed)))
      cat(msg, "\n", sep = "", file = file.path(e$dir, "SUMMARY.txt")); cat(msg, " (", e$dir, ")\n", sep = "")
    }
  }, onexit = TRUE)
  invisible(TRUE)
}

# ---- problem hook (3, 4) ---------------------------------------------------------------------------------------------
E2C_TEST_SCALE <- c(low = 300, med = 500, high = 1000)

e2c_scale_fid <- function(fl) {
  v <- unlist(fl)[c("low", "med", "high")]
  if (identical(unname(as.numeric(v)), unname(E2C_TEST_SCALE[c("low", "med", "high")]))) return(fl)   # already scaled
  if (!identical(unname(as.numeric(v)), c(3000, 5000, 10000))) stop("E2c test R: fidelity map is not 3000/5000/10000")
  for (n in names(fl)) if (n %in% names(E2C_TEST_SCALE)) {
    nv <- E2C_TEST_SCALE[[n]]; if (is.integer(fl[[n]])) nv <- as.integer(nv); fl[[n]] <- nv
  }
  fl
}

e2c_test_R_problem <- function(p) {
  we <- environment(p$wrapper)
  assign("fidelity_levels", e2c_scale_fid(we$fidelity_levels), envir = we)
  p$spec$fidelity_levels <- e2c_scale_fid(p$spec$fidelity_levels)
  p$fidelity_levels <- e2c_scale_fid(p$fidelity_levels)
  assign("fid", p$fidelity_levels, envir = environment(p$simulate))
  p$R_search <- 300L; p$R_rescreen <- 1000L; p$R_cert <- 1000L
  p$e2c_test_R <- TRUE
  # BATON's run_baton_psa() re-parses the F0 CSV (opt_baton.R): scale every re-parsed spec and its wrapper the same way,
  # so its identity checks against problem$wrapper still hold. F0's parser is in globalenv once the problem is built.
  if (!exists(".e2c_parse_f0", envir = globalenv())) {
    assign(".e2c_parse_f0", get("parse_warmstart_scenarios", envir = globalenv()), envir = globalenv())
    assign("parse_warmstart_scenarios", function(...) {
      sc <- .e2c_parse_f0(...)
      lapply(sc, function(s) {
        if (!is.null(s$fidelity_levels)) s$fidelity_levels <- e2c_scale_fid(s$fidelity_levels)
        if (is.function(s$wrapper)) { we <- environment(s$wrapper)
          if (!is.null(we$fidelity_levels)) assign("fidelity_levels", e2c_scale_fid(we$fidelity_levels), envir = we) }
        s
      })
    }, envir = globalenv())
  }
  p
}

e2c_activate <- function() {
  if (isTRUE(E2C$active)) stop("e2c_activate called twice")
  prod <- pilot_production()
  test_R <- identical(Sys.getenv("PILOT_E2C_TEST_R"), "1")
  smoke_b <- Sys.getenv("PILOT_E2C_SMOKE_BATON")
  if (prod && (test_R || nzchar(smoke_b))) stop("E2c: PILOT_E2C_TEST_R / PILOT_E2C_SMOKE_BATON are test-only (PILOT_PRODUCTION=1)")
  fz <- e2c_freeze()
  e2c_install_engine()
  assign("pool_and_classify", e2c_pool_and_classify, envir = globalenv())
  f_e2 <- get("pilot_problem", envir = globalenv())
  assign(".e2c_pilot_problem_e2", f_e2, envir = globalenv())
  assign("pilot_problem", function(id, workers) {
    if (!id %in% c("P-B", "P-TUNE-B")) stop("E2c: problem ", id, " is not an E2c problem (P-B)")
    p <- .e2c_pilot_problem_e2(id, workers)
    if (!identical(as.integer(p$cert_seeds), 9001:9005)) stop("E2c: E2 problem cert seeds changed")
    p$cert_seeds <- fz$cert_seeds
    if (!identical(as.integer(p$R_cert), fz$cert_R)) stop("E2c: R_cert ", p$R_cert, " != freeze ", fz$cert_R)
    if (identical(Sys.getenv("PILOT_E2C_TEST_R"), "1")) p <- e2c_test_R_problem(p)
    validate_problem(p)
    p
  }, envir = globalenv())
  if (test_R) {
    env <- get("BATON_F0_CONF_ENV", envir = globalenv())
    env[c("BO_LOW_REPS", "BO_MED_REPS", "BO_HIGH_REPS")] <- c("300", "500", "1000")
    assign("BATON_F0_CONF_ENV", env, envir = globalenv())
    cat("E2c TEST ONLY: R scaled to 300 / 500 / 1,000 (PILOT_E2C_TEST_R=1)\n")
  }
  if (nzchar(smoke_b)) {
    b <- as.integer(strsplit(smoke_b, ":", fixed = TRUE)[[1]])
    if (length(b) != 3 || anyNA(b) || any(b < 1)) stop('PILOT_E2C_SMOKE_BATON must be "s1:s2:s3"')
    f_b <- get("run_baton_psa", envir = globalenv())
    assign(".e2c_run_baton_psa", f_b, envir = globalenv())
    assign("run_baton_psa", function(problem, search_seed, run_id, config = list(), ...) {
      config$budget_s1 <- b[1]; config$budget_s2 <- b[2]; config$budget_s3 <- b[3]
      .e2c_run_baton_psa(problem, search_seed, run_id, config, ...)
    }, envir = globalenv())
    cat(sprintf("E2c TEST ONLY: BATON stage budgets %d / %d / %d (PILOT_E2C_SMOKE_BATON)\n", b[1], b[2], b[3]))
  }
  E2C$active <- TRUE
  cat(sprintf("E2C ACTIVE: engine P6 + dropout off (evolveTrial %s), cert seeds %d-%d, CP alpha %.6g (m %d), production %s, test_R %s\n",
              substr(fz$et_sha, 1, 7), min(fz$cert_seeds), max(fz$cert_seeds), fz$alpha, fz$m, prod, test_R))
  invisible(TRUE)
}

# Labels for the run state (smoke runs carry them; production carries none).
e2c_smoke_labels <- function() c(
  if (identical(Sys.getenv("PILOT_E2C_TEST_R"), "1")) "E2c TEST ONLY: R 300 / 500 / 1,000",
  if (nzchar(Sys.getenv("PILOT_E2C_SMOKE_BATON"))) paste("E2c TEST ONLY: BATON budgets", Sys.getenv("PILOT_E2C_SMOKE_BATON")))
