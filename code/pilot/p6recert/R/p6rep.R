# p6rep.R -- P6 verification driver for the 10 reported designs (docs/reviews/jasa_round1/
# p6-reported-designs-prelaunch-2026-10-20.md, Sections 3.1-3.2). Minimal extension of the E2 recert driver
# (p6recert.R): same library modes, same protocol override and instrumentation (p6r_protocol.R via p6rep_protocol.R),
# same per-row guards. What differs:
#   * designs come from the staged parameter files (out/designs_reported.rds, written by p6rep_stage.R), not E2 run_state;
#   * each design is simulated by the F0 wrapper of its OWN scenario row (F0 1863cecb CSV), which is the row its
#     calibration and its frozen fresh-seed runs used. Mapping guard: the row's wrapper closure may differ from the
#     reference row (P-SA cohortA_admissible_fut for Scenario A; P-B doublet_triplet_admissible_fut for Scenario B) only
#     in objective weights and descriptive metadata, and its wrapper body must be identical;
#   * seeds are the design's frozen seeds (3025-3029, or 4025-4029 for R27/R28); any other seed is refused;
#   * theta is the frozen fresh-seed form (multiseed_sensitivity.R load_design: 11 names, absent ones NA);
#   * per-row event counts (power and type I successes out of R) are stored as integers for exact Clopper-Pearson.
#
#   Rscript p6rep.R --designs-file out/designs_reported.rds --out <dir> --mode p6|p6false|frozen
#                   --instrument split|probe|none --designs R01,R24|all --R 10000 --seeds own|3025[,3026...]
# --seeds own: each design's five frozen seeds from the staging record (production).
#                   [--allow-test-R 1] [--row own|ref]
# --row ref (gate 4 only) simulates the design on the reference row's wrapper; rows are labelled row_used = ref.
a <- commandArgs(TRUE)
opt <- function(flag, def = NULL) { i <- match(flag, a); if (is.na(i)) { if (is.null(def)) stop("missing ", flag); def } else a[i + 1] }
MODE <- opt("--mode"); INSTR <- opt("--instrument", "split"); OUT <- opt("--out"); DF <- opt("--designs-file")
R <- as.integer(opt("--R")); SEEDS_ARG <- opt("--seeds"); DSEL <- opt("--designs")
SEEDS <- if (identical(SEEDS_ARG, "own")) integer(0) else as.integer(strsplit(SEEDS_ARG, ",")[[1]])
ALLOW_TEST_R <- identical(opt("--allow-test-R", "0"), "1"); ROW <- opt("--row", "own")
P6R_ROOT <- Sys.getenv("P6R_ROOT"); EXP_LIB <- Sys.getenv("P6R_EXPECTED_LIB")
stopifnot(nzchar(P6R_ROOT), nzchar(EXP_LIB), MODE %in% c("p6", "p6false", "frozen"),
          INSTR %in% c("split", "probe", "none"), ROW %in% c("own", "ref"))
if (anyDuplicated(SEEDS)) stop("duplicated seeds")
if (is.na(R) || R < 1L) stop("R must be a positive integer")
if (R != 10000L && !ALLOW_TEST_R) stop("R = ", R, " is not the verification R; pass --allow-test-R 1 for a test run")
if (R == 10000L && ALLOW_TEST_R) stop("--allow-test-R is for R != 10,000 only")
if (ROW == "ref" && !ALLOW_TEST_R) stop("--row ref is a gate-only check (test R only)")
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
for (f in c("evaluator.R", "problems.R")) source(file.path(PILOT_ROOT, "R", f))
source(file.path(P6R_ROOT, "R", "p6rep_protocol.R"))
src_files <- c(file.path(PILOT_ROOT, "R", c("job_header.R", "evaluator.R", "problems.R")),
               file.path(Sys.getenv("P6R_E2_HARNESS"), "R", "p6r_protocol.R"),
               file.path(P6R_ROOT, "R", c("p6rep_protocol.R", "p6rep.R")))
src_sha <- stats::setNames(vapply(src_files, function(f) unname(tools::md5sum(f)), ""), basename(src_files))

workers <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK"))
f0_check_worktree()                                      # F0 1863cecb, clean
p6r_install(MODE, INSTR, ev_dir = file.path(OUT, "events", "_init"), expected_lib = EXP_LIB)

# --- designs and their F0 scenario rows -------------------------------------------------------------------------
DZ <- readRDS(DF); dz <- DZ$designs
if (nrow(dz) != 10L || anyDuplicated(dz$design_id) || !all(dz$md5_ok) || !all(dz$heritage_ok) || length(DZ$issues))
  stop("designs_reported.rds is not the clean 10-design staging output")
ids <- if (identical(DSEL, "all")) dz$design_id else strsplit(DSEL, ",")[[1]]
if (!all(ids %in% dz$design_id) || anyDuplicated(ids)) stop("unknown or duplicated design id(s): ", DSEL)
STAGED <- file.path(P6R_ROOT, "staged", "params")

sc_single <- f0_parse_singlearm(workers); sc_multi <- f0_parse_multiarm(workers)
get_spec <- function(sid, tt) {
  sc <- if (tt == "single_arm") sc_single else sc_multi
  sids <- vapply(sc, function(s) s$scenario_id %||% NA_character_, "")
  if (sum(sids == sid) != 1L) stop("scenario ", sid, " not found exactly once in the F0 ", tt, " CSV")
  sc[[which(sids == sid)]]
}
# closure variables allowed to differ from the reference row: objective weights only (w_N_raw, w_N, w_EN, w_total_n,
# w_null, w_alt), `row` (only in weight and descriptive columns) and `wrapper` (body must be identical). Theta is
# checked against the design's OWN row's stage-1 bounds below.
ROW_OK_COLS <- c("scenario_id", "base_scenario_id", "scenario_type", "objective_family", "w_N", "w_0", "w_1", "w_null",
                 "w_alt", "literature_anchor", "description", "priority", "paper_section")
ENV_OK <- c("row", "wrapper", "w_N_raw", "w_N", "w_EN", "w_total_n", "w_null", "w_alt")
map_check <- function(spec, ref) {
  e <- environment(spec$wrapper); e0 <- environment(ref$wrapper)
  nm <- union(ls(e, all.names = TRUE), ls(e0, all.names = TRUE))
  dif <- nm[!vapply(nm, function(n) exists(n, e, inherits = FALSE) && exists(n, e0, inherits = FALSE) &&
                      identical(get(n, e), get(n, e0)), TRUE)]
  r <- get("row", e); r0 <- get("row", e0)
  rdif <- union(setdiff(names(r), names(r0)), names(r)[!mapply(function(x, y) identical(x, y), r, r0[names(r)])])
  body_same <- identical(deparse(get("wrapper", e)), deparse(get("wrapper", e0))) &&
    identical(deparse(spec$wrapper), deparse(ref$wrapper))
  # Search bounds are not part of the scenario-row mapping (they bound the search, not the simulation): recorded only.
  # cohortA_minimax_fut has stage-1 ev lower bound 8 vs 3 on the P-SA row (parser rule by scenario type; dry run 5903379).
  list(ok = all(dif %in% ENV_OK) && all(rdif %in% ROW_OK_COLS) && body_same,
       env_diff = paste(dif, collapse = ","), row_diff = paste(rdif, collapse = ","), body_same = body_same,
       bounds_same = isTRUE(all.equal(spec$bounds_stage1, ref$bounds_stage1)))
}
cat(sprintf("== p6rep mode %s instrument %s R %d seeds %s designs %s row %s workers %d port %s host %s\n", MODE, INSTR, R,
            paste(SEEDS, collapse = ","), paste(ids, collapse = ","), ROW, workers, port, Sys.info()[["nodename"]]))

rows <- list()
for (id in ids) {
  d <- dz[dz$design_id == id, ]
  dseeds <- as.integer(strsplit(d$seeds, ",")[[1]])
  if (identical(SEEDS_ARG, "own")) SEEDS <- dseeds
  if (!length(SEEDS) || !all(SEEDS %in% dseeds)) stop(id, ": seeds ", paste(SEEDS, collapse = ","), " are not this design's frozen seeds ", d$seeds)
  spec <- get_spec(d$sid, d$trial_type); ref <- get_spec(d$ref_row, d$trial_type)
  mc <- map_check(spec, ref)
  cat(sprintf("%s %s -> own row %s; reference row %s (%s): mapping %s | env diff {%s} | row diff {%s}\n", id, d$sid,
              spec$scenario_id, ref$scenario_id, d$ref_problem, if (mc$ok) "OK" else "FAILED", mc$env_diff, mc$row_diff))
  w <- if (ROW == "own") spec$wrapper else ref$wrapper
  we <- environment(w)
  if (!identical(as.integer(we$cached_num_workers), workers)) stop("wrapper cached ", we$cached_num_workers, " workers")
  if (!identical(attr(w, "trial_type"), d$trial_type)) stop(id, ": wrapper trial_type ", attr(w, "trial_type"), " != ", d$trial_type)
  fid <- we$fidelity_levels
  if (!identical(unname(fid[["high"]]), 10000)) stop("F0 high fidelity is not 10,000")
  if (R != 10000L) {                      # TEST-ONLY: child environment with the high label set to R
    e <- new.env(parent = we); fl <- fid; fl[["high"]] <- R
    assign("fidelity_levels", fl, envir = e); environment(w) <- e
  }
  target_arm <- if (d$trial_type == "multi_arm") we$exp_arm_name else "Experimental"
  # theta: staged file re-read and compared with the staging record (md5 and values), then bounds/integers
  f <- file.path(STAGED, paste0(d$sid, "_best_design.csv"))
  th <- DZ$theta[[id]]
  for (s in SEEDS) {
    why <- character(0); bad <- function(...) why <<- c(why, sprintf(...))
    if (!mc$ok) bad("mapping: env diff {%s} row diff {%s} body_same %s bounds_same %s", mc$env_diff, mc$row_diff, mc$body_same, mc$bounds_same)
    md5 <- unname(tools::md5sum(f))
    if (!identical(md5, d$md5)) bad("parameter file md5 %s != staged %s", md5, d$md5)
    b <- spec$bounds_stage1
    for (k in names(b)) { v <- th[[k]]
      if (is.null(v) || is.na(v) || v < b[[k]][1] - 1e-12 || v > b[[k]][2] + 1e-12) bad("theta %s = %s outside [%g, %g]", k, format(v), b[[k]][1], b[[k]][2]) }
    for (k in c("total_n", "ev", "n_intervals")) if (!isTRUE(th[[k]] == round(th[[k]]))) bad("theta %s not integer", k)
    evd <- file.path(OUT, "events", sprintf("%s_s%d", id, s)); p6r_set_ev_dir(evd)
    n0 <- p6r_ncalls(); pt0 <- proc.time(); t0 <- Sys.time()
    res <- tryCatch(with_f0_wd(w(th, fidelity = "high", seed = s)), error = function(e) e)
    wall <- as.numeric(difftime(Sys.time(), t0, units = "secs")); pt <- proc.time() - pt0
    cpu_s <- sum(pt[c("user.self", "sys.self", "user.child", "sys.child")], na.rm = TRUE)
    m <- NULL
    if (inherits(res, "error")) bad("simulator error: %s", conditionMessage(res)) else m <- if (is.list(res) && !is.null(res$metrics)) res$metrics else res
    ck <- p6r_check_calls(n0, 1L)
    if (!ck$ok) bad("override check: %d run_scenarios call(s), F {%s}, option {%s}", ck$n_calls,
                    paste(ck$F_values, collapse = ","), paste(ck$option_values, collapse = ","))
    g <- function(nm) if (is.null(m) || !(nm %in% names(m))) NA_real_ else unname(m[[nm]])
    v <- if (is.null(m)) NULL else attr(m, "variance"); nrep <- if (is.null(m)) NA else attr(m, "n_rep")
    gv <- function(nm) if (is.null(v) || !(nm %in% names(v))) NA_real_ else unname(v[[nm]])
    pw <- g("power"); t1 <- g("type1")
    cnt <- c(power = NA_real_, type1 = NA_real_)
    if (!is.null(m)) {
      if (any(!is.finite(c(pw, t1, g("EN_null"), g("EN_alt"))))) bad("non-finite power/type1/EN")
      if (!isTRUE(nrep == R)) bad("n_rep %s != R %d", format(nrep), R)
      for (k in c("power", "type1")) { p <- g(k); x <- p * R
        if (is.finite(x) && abs(x - round(x)) > 1e-6) bad("%s x R = %.8f is not an integer count", k, x)
        cnt[[k]] <- round(x)
        bse <- sqrt(p * (1 - p) / R); se <- sqrt(gv(k))
        if (!is.finite(se) || (bse > 0 && abs(se - bse) > 0.05 * bse)) bad("%s_se %s vs binomial %s", k, format(se), format(bse)) }
    }
    if (!(wall > R / 10000)) bad("wall %.3f s too short for R = %d", wall, R)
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
        split <- tryCatch(p6r_split(ev$F, target_arm, R, list(null = g("PET_fut_null"), alt = g("PET_fut_alt"))),
                          error = function(e) e)
        if (inherits(split, "error")) { bad("split: %s", conditionMessage(split)); split <- NULL }
        else if (MODE == "p6" && sum(split$after_full_postT) > 0) bad("P6: %d futility stop(s) at or after T*", sum(split$after_full_postT))
      }
    }
    flag <- length(why) > 0
    sp <- function(h, col) if (is.null(split)) NA_real_ else split[split$hyp == h, col]
    row <- data.frame(
      design_id = id, no = d$no, sid = d$sid, trial_type = d$trial_type, row_used = ROW,
      scenario_row = if (ROW == "own") spec$scenario_id else ref$scenario_id, ref_row = d$ref_row,
      ref_problem = d$ref_problem, mapping_ok = mc$ok, family = d$family, m_family = d$m_family,
      mode = MODE, instrument = INSTR, test_R = R != 10000L, R = R, seed = s,
      as.list(stats::setNames(unlist(th), paste0("theta_", names(th)))),
      power = pw, type1 = t1, power_count = cnt[["power"]], type1_count = cnt[["type1"]], n_rep = as.numeric(nrep),
      EN_null = g("EN_null"), EN_alt = g("EN_alt"), EN_null_var = gv("EN_null"), EN_alt_var = gv("EN_alt"),
      PET_fut_null = g("PET_fut_null"), PET_fut_alt = g("PET_fut_alt"), PET_eff_null = g("PET_eff_null"),
      PET_eff_alt = g("PET_eff_alt"), objective_weighted_EN_N = g("weighted_EN_N"),
      fut_before_full_null = sp("null", "p_before_full"), fut_after_full_preT_null = sp("null", "p_after_full_preT"),
      fut_after_full_postT_null = sp("null", "p_after_full_postT"),
      fut_before_full_alt = sp("alt", "p_before_full"), fut_after_full_preT_alt = sp("alt", "p_after_full_preT"),
      fut_after_full_postT_alt = sp("alt", "p_after_full_postT"),
      error_flag = flag, error_msg = paste(why, collapse = " | "), override_calls = ck$n_calls,
      override_F = paste(ck$F_values, collapse = ","), override_opt = paste(ck$option_values, collapse = ","),
      n_workers_seen = nw, wall_s = wall, cpu_s = cpu_s, cpus = workers, alloc_core_s = wall * workers,
      host = Sys.info()[["nodename"]], port = port, job = Sys.getenv("SLURM_JOB_ID"), lib = EXP_LIB,
      et_build = utils::packageDescription("evolveTrial")[[P6R_CONST$build_field]] %||% "422eb40 (frozen)",
      param_md5 = md5, src_md5 = paste(sprintf("%s:%s", names(src_sha), substr(src_sha, 1, 8)), collapse = ";"),
      timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), stringsAsFactors = FALSE, check.names = FALSE)
    saveRDS(list(row = row, res = res, split = split, events = if (inherits(ev, "error")) NULL else ev,
                 header = hdr, src_md5 = src_sha, theta = th, mapping = mc),
            file.path(OUT, sprintf("row_%s_s%d_%s_%s.rds", id, s, MODE, ROW)))
    rows[[length(rows) + 1L]] <- row
    cat(sprintf("%s seed %d: power %.5f (%s) type1 %.5f (%s) EN0 %.3f EN1 %.3f | preT null %s alt %s | workers %s | wall %.1f s | %s%s\n",
                id, s, row$power, format(row$power_count), row$type1, format(row$type1_count), row$EN_null, row$EN_alt,
                format(signif(row$fut_after_full_preT_null, 4)), format(signif(row$fut_after_full_preT_alt, 4)),
                format(nw), wall, if (flag) "ERROR: " else "OK", row$error_msg))
  }
}
rr <- do.call(rbind, rows)
utils::write.csv(rr, file.path(OUT, "rows.csv"), row.names = FALSE)
cat(sprintf("== done: %d row(s), %d errored\n", nrow(rr), sum(rr$error_flag)))
quit(status = if (any(rr$error_flag)) 1 else 0)
