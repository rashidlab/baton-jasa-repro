# e2u_mode.R -- E2u (PI ruling 2026-10-24, HANDOFF-2026-10-24 Section 8; plan rev2-now/E2U-PLAN-2026-10-24.md): the E2c
# harness with the comparators' constraint handling removed. Sourced by bin/run_pilot_run.R when PILOT_E2U=1, after
# e2c_activate() (E2u requires PILOT_E2C=1: corrected simulator and E2c certification machinery). Sourcing defines
# functions only; e2u_activate() makes the replacements, so with PILOT_E2U unset nothing changes for E2 or E2c.
#
# In THIS process only (nothing on disk is edited):
#  1. Optimizer: every budget tracker scores proposals by the raw objective (non-finite -> E2U_ERROR_SCORE) instead of the
#     Deb-consistent penalty tr$penalized; the fixed-anchor assertion is off; tr$e2u_raw = TRUE makes run_ga() pass no
#     postFitness (no Deb scalarization). The history keeps point_feasible (= search_feasible, the R 3,000 search-buffer
#     check), for reporting only.
#  2. Selection (PI ruling 2026-10-24, P0u only): P0u = lowest R 3,000 raw objective over all non-errored search
#     evaluations. No re-screen: driver_select keeps only P0 (e2u_policy_filter) and runs no R 10,000 re-screen
#     (e2u_rescreen_k returns 0; rescreen_designs stops if reached). P1-k3, P1-k10 and P-BATON are dropped.
#  3. Certification: E2c's exact one-sided Clopper-Pearson rule at the E2u family (alpha = 0.05 / E2U_FAMILY_M).
#  4. Reporting capture: E0[N] and E1[N] are not in the harness ledger; the problem's simulator call appends EN_null and
#     EN_alt (with seed, R and the design key) to <PILOT_RESULTS>/<run_id>/e2u_en_capture.csv.
#  5. Guards: methods pso, ga, sa only; under PILOT_PRODUCTION=1 the freeze's seeds, n_match_B and configuration ids.
#
# Environment: PILOT_E2U=1, PILOT_E2U_FREEZE (E2U_FREEZE.md), and every PILOT_E2C_* variable (E2c engine).

E2U <- new.env(parent = emptyenv())
E2U_METHODS <- c("pso", "ga", "sa")

e2u_freeze_lines <- function(f = Sys.getenv("PILOT_E2U_FREEZE")) {
  if (!nzchar(f) || !file.exists(f)) stop("E2u: PILOT_E2U_FREEZE not set or not readable: '", f, "'")
  L <- readLines(f, warn = FALSE)
  L <- L[grepl("^E2U_[A-Z0-9_]+: ", L)]
  k <- sub(":.*$", "", L); v <- trimws(sub("^[^:]*: ", "", L))
  if (anyDuplicated(k)) stop("E2u freeze: duplicated line(s) ", paste(unique(k[duplicated(k)]), collapse = ", "))
  stats::setNames(v, k)
}

e2u_freeze <- function() {
  if (!is.null(E2U$fz)) return(E2U$fz)
  v <- e2u_freeze_lines()
  need <- c("E2U_FREEZE_STATUS", "E2U_E2C_FREEZE_MD5", "E2U_METHODS", "E2U_CONFIG_PSO", "E2U_CONFIG_GA", "E2U_CONFIG_SA",
            "E2U_N_MATCH_B", "E2U_SEARCH_SEEDS", "E2U_ERROR_SCORE", "E2U_POLICIES", "E2U_CERT_SEEDS",
            "E2U_CERT_R", "E2U_FAMILY_M", "E2U_ALPHA")
  miss <- setdiff(need, names(v)); if (length(miss)) stop("E2u freeze lacks: ", paste(miss, collapse = ", "))
  rng <- function(k) { s <- as.integer(strsplit(v[[k]], "-", fixed = TRUE)[[1]])
    if (length(s) != 2 || anyNA(s) || s[2] < s[1]) stop(k, " must be 'a-b'"); seq.int(s[1], s[2]) }
  m <- as.integer(v[["E2U_FAMILY_M"]]); al <- as.numeric(v[["E2U_ALPHA"]])
  if (is.na(m) || m < 1 || !isTRUE(abs(al - 0.05 / m) < 1e-12)) stop("E2U_ALPHA ", al, " != 0.05 / E2U_FAMILY_M (", m, ")")
  if (!identical(strsplit(v[["E2U_METHODS"]], ",", fixed = TRUE)[[1]], E2U_METHODS)) stop("E2U_METHODS must be pso,ga,sa")
  if (!identical(v[["E2U_POLICIES"]], "P0u")) stop("E2U_POLICIES must be P0u (PI ruling 2026-10-24)")
  if ("E2U_RESCREEN_K" %in% names(v)) stop("E2U_RESCREEN_K is not an E2u line (no re-screen under P0u only)")
  es <- as.numeric(v[["E2U_ERROR_SCORE"]]); if (!isTRUE(es == 1e6)) stop("E2U_ERROR_SCORE must be 1e6 (plan B.3)")
  if (!v[["E2U_FREEZE_STATUS"]] %in% c("DRAFT", "FROZEN")) stop("E2U_FREEZE_STATUS must be DRAFT or FROZEN")
  E2U$fz <- list(status = v[["E2U_FREEZE_STATUS"]], e2c_md5 = v[["E2U_E2C_FREEZE_MD5"]],
                 config = c(pso = v[["E2U_CONFIG_PSO"]], ga = v[["E2U_CONFIG_GA"]], sa = v[["E2U_CONFIG_SA"]]),
                 n_match_B = as.integer(v[["E2U_N_MATCH_B"]]), search_seeds = rng("E2U_SEARCH_SEEDS"),
                 error_score = es, cert_seeds = rng("E2U_CERT_SEEDS"), cert_R = as.integer(v[["E2U_CERT_R"]]),
                 m = m, alpha = al)
  E2U$fz
}

# ---- 1. optimizer: raw objective --------------------------------------------------------------------------------------
# Raw score of one tracker row result (replaces tr$penalized): the objective itself; a non-finite objective (errored or
# invalid evaluation) scores the freeze's error score. Point feasibility plays no role.
e2u_raw_score <- function(r) {
  o <- suppressWarnings(as.numeric(r$objective))
  if (length(o) == 1L && is.finite(o)) o else e2u_freeze()$error_score
}

e2u_wrap_tracker <- function(make_tracker) {
  force(make_tracker)
  function(...) {
    tr <- make_tracker(...)
    tr$e2u_raw <- TRUE                                   # read by run_ga(): no postFitness
    tr$penalized <- e2u_raw_score                        # PSO fn, GA fitness, SA fn call tr$penalized at run time
    tr$check_anchor <- function(obj) invisible(TRUE)     # no penalty ordering to protect
    h0 <- tr$history
    tr$history <- function() {
      h <- h0()
      h$point_feasible <- h$search_feasible              # R 3,000 search-buffer check, reporting only
      h
    }
    tr
  }
}

# ---- 2. selection ----------------------------------------------------------------------------------------------------
#' E2u candidates: non-errored rows ranked by R 3,000 raw objective (ties by eval_index), feasibility ignored.
e2u_rank_candidates <- function(history, k = Inf) {
  .req_cols(history, c("eval_index", "objective", "power", "type1", "search_feasible"), "history")
  if (anyDuplicated(history$eval_index)) stop("duplicate eval_index in history")
  err <- .errored(history)
  ok <- history[!err, , drop = FALSE]
  ok <- ok[order(ok$objective, ok$eval_index), , drop = FALSE]
  ok$rank_r3000 <- seq_len(nrow(ok))
  list(candidates = utils::head(ok, k), errored = history$eval_index[err],
       n_search_feasible = sum(ok$search_feasible %in% TRUE), n_ranked = nrow(ok))
}

#' P0u: lowest R 3,000 raw objective over all non-errored search evaluations. No re-screen, no rescue.
e2u_select_p0 <- function(history) {
  rc <- e2u_rank_candidates(history, 1)
  sel <- if (nrow(rc$candidates)) rc$candidates$eval_index[1] else NA
  list(policy = "P0u", selected_eval_index = sel, k = 0L, rescreen_eval_index = integer(0),
       errored_search = rc$errored, errored_rescreen = integer(0), n_search_feasible = rc$n_search_feasible,
       selected_point_feasible = if (nrow(rc$candidates)) rc$candidates$search_feasible[1] %in% TRUE else NA)
}

.e2u_policy_filter <- function(pols) {
  if ("P-BATON" %in% pols) stop("E2u: BATON is not run under E2u")
  if (!"P0" %in% pols) stop("E2u: policy list lacks P0: ", paste(pols, collapse = ", "))
  "P0"
}

# No re-screen under P0u only: driver_select's re-screen depth (read through this hook) is 0, and the re-screen itself
# refuses to run if anything reaches it.
.e2u_rescreen_k <- function(kmax) 0L
e2u_no_rescreen <- function(state, problem, keys, thetas) stop("E2u: no re-screen under P0u only (PI ruling 2026-10-24)")

# ---- 3. certification at the E2u family ------------------------------------------------------------------------------
#' E2c's rule (e2c_pool_and_classify, unchanged code) evaluated with the E2u family size and alpha; E2C$fz is restored.
e2u_pool_and_classify <- function(outs, constraints_nominal, z = CERT_Z) {
  fu <- e2u_freeze()
  fz0 <- e2c_freeze()
  on.exit(E2C$fz <- fz0, add = TRUE)
  E2C$fz <- utils::modifyList(fz0, list(m = fu$m, alpha = fu$alpha))
  res <- e2c_pool_and_classify(outs, constraints_nominal, z)
  res$rule <- sprintf("E2u: exact one-sided Clopper-Pearson, alpha = 0.05 / %d = %.10g (E2u family; E2c rule)", fu$m, fu$alpha)
  res
}

# ---- 4. E0[N] / E1[N] capture ------------------------------------------------------------------------------------------
e2u_en_record <- function(theta, R, seed, res) {
  if (is.null(E2U$run_id)) return(invisible(FALSE))
  d <- file.path(PILOT_RESULTS, E2U$run_id)
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  g <- function(n) if (is.data.frame(res) && n %in% names(res)) as.numeric(res[[n]][1]) else NA_real_
  th <- unlist(theta)
  row <- data.frame(design_key = paste(formatC(as.numeric(th), digits = 15, format = "g"), collapse = "|"),
                    seed = seed, R = R, EN_null = g("EN_null"), EN_alt = g("EN_alt"), objective = g("objective"),
                    power = g("power"), type1 = g("type1"), timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                    stringsAsFactors = FALSE)
  f <- file.path(d, "e2u_en_capture.csv")
  utils::write.table(row, f, sep = ",", row.names = FALSE, col.names = !file.exists(f), append = file.exists(f))
  invisible(TRUE)
}

e2u_wrap_problem <- function(pilot_problem_e2c) {
  force(pilot_problem_e2c)
  function(id, workers) {
    p <- pilot_problem_e2c(id, workers)
    sim0 <- p$simulate
    p$simulate <- function(theta, R, seed) {
      r <- sim0(theta, R, seed)
      e2u_en_record(theta, R, seed, r)
      r
    }
    p$e2u <- TRUE
    p
  }
}

# ---- 5. driver guards ------------------------------------------------------------------------------------------------
e2u_wrap_driver_search <- function(driver_search_e2c) {
  force(driver_search_e2c)
  function(state, problem) {
    fz <- e2u_freeze(); m <- state$meta
    if (!m$method %in% E2U_METHODS) stop("E2u: method ", m$method, " is not run under E2u (pso, ga, sa only)")
    if (pilot_production()) {
      if (!identical(problem$id, "P-B")) stop("E2u: production problem must be P-B, got ", problem$id)
      if (!m$seed %in% fz$search_seeds) stop("E2u: search seed ", m$seed, " not in the freeze's seeds")
      if (!identical(as.integer(m$n_evals), fz$n_match_B)) stop("E2u: n_evals ", m$n_evals, " != n_match_B ", fz$n_match_B)
      if (!identical(m$config_id, fz$config[[m$method]])) stop("E2u: config ", m$config_id, " != freeze ", fz$config[[m$method]])
    }
    state <- driver_search_e2c(state, problem)
    if (!"point_feasible" %in% names(state$history)) stop("E2u: search history lacks point_feasible (tracker not wrapped)")
    state
  }
}

.e2u_state_meta <- function() {
  fz <- e2u_freeze()
  list(active = TRUE, label = "E2u ablation: raw objective, no constraint handling (PI ruling 2026-10-24)",
       freeze_status = fz$status, freeze_md5 = unname(tools::md5sum(Sys.getenv("PILOT_E2U_FREEZE"))),
       policies = c(P0 = "P0u"), error_score = fz$error_score, family_m = fz$m, alpha = fz$alpha,
       en_capture = "e2u_en_capture.csv")
}

e2u_activate <- function(run_id = NULL) {
  if (isTRUE(E2U$active)) stop("e2u_activate called twice")
  if (!identical(Sys.getenv("PILOT_E2U"), "1")) stop("E2u: e2u_activate needs PILOT_E2U=1")
  if (!identical(Sys.getenv("PILOT_E2C"), "1") || !exists("E2C") || !isTRUE(E2C$active)) {
    stop("E2u requires PILOT_E2C=1 and e2c_activate() first (corrected simulator, E2c certification)")
  }
  fz <- e2u_freeze(); fc <- e2c_freeze()
  md5c <- unname(tools::md5sum(Sys.getenv("PILOT_E2C_FREEZE")))
  if (!identical(md5c, fz$e2c_md5)) stop("E2u: E2c freeze md5 ", md5c, " != E2U_E2C_FREEZE_MD5 ", fz$e2c_md5)
  if (!identical(fc$cert_seeds, fz$cert_seeds) || !identical(fc$cert_R, fz$cert_R)) stop("E2u: certification seeds or R differ from E2c's")
  if (is.null(run_id)) {
    a <- grep("^run_id=", commandArgs(TRUE), value = TRUE)
    if (length(a) != 1) stop("E2u: exactly one run_id= argument expected")
    run_id <- sub("^run_id=", "", a)
  }
  E2U$run_id <- run_id
  ge <- globalenv()
  assign("make_budget_tracker", e2u_wrap_tracker(get("make_budget_tracker", envir = ge)), envir = ge)
  assign("rank_candidates", e2u_rank_candidates, envir = ge)
  assign("select_p0", e2u_select_p0, envir = ge)
  assign("rescreen_designs", e2u_no_rescreen, envir = ge)
  assign("pool_and_classify", e2u_pool_and_classify, envir = ge)
  assign("pilot_problem", e2u_wrap_problem(get("pilot_problem", envir = ge)), envir = ge)
  assign("driver_search", e2u_wrap_driver_search(get("driver_search", envir = ge)), envir = ge)
  assign("e2u_policy_filter", .e2u_policy_filter, envir = ge)
  assign("e2u_rescreen_k", .e2u_rescreen_k, envir = ge)
  assign("e2u_state_meta", .e2u_state_meta, envir = ge)
  E2U$active <- TRUE
  cat(sprintf("E2U ACTIVE: raw objective (non-finite -> %g), no Deb penalty / GA postFitness / anchor; P0u only, no re-screen; CP alpha 0.05/%d; freeze %s; run %s\n",
              fz$error_score, fz$m, fz$status, run_id))
  invisible(TRUE)
}
