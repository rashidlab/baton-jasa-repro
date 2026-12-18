# run_driver.R -- one pilot run = method x problem x seed (plan Sections 3.7-3.8, build step 8;
# harness-build-spec Sections 2, 4-7). Sequential, local (eighth ruling): search, then each
# selection policy at each prespecified checkpoint, re-screen, certification, charge ledger,
# ledger invariants, cost breakdown, fairness fingerprint, guard breakdown file.
#
# Phases (one job each; P-SA certification runs at 19 workers in its own job):
#   search_select  search (or, for BATON with reuse_from, adopt a finished BATON run), report-row
#                  detection, checkpoints, policies, re-screens, certification if cert = "all",
#                  charges, invariants
#   certify        certify the design selected by `cert_policy` at the final checkpoint (P-SA),
#                  then rebuild charges and re-check invariants
#
# Policies: P0, P1-k3, P1-k10 (re-screen at R_rescreen; skipped and recorded when k exceeds
# rescreen_k_max, a smoke-only economy), P-BATON (BATON arm only, final checkpoint). P-SIM-X has
# no re-screen (manifest 4.4 exception): P0 (and P-BATON) only.
#
# Charging (manifest Section 6): every curve carries its own search, re-screen and certification
# charges; within a curve a design already re-screened or certified at an earlier checkpoint is not
# charged again; across curves nothing is inherited. Simulation output is computed once per
# distinct design per run and referenced by every curve's charge rows.

DRIVER_POLICIES <- c("P0", "P1-k3", "P1-k10", "P-BATON")

pilot_source_all <- function() {
  for (f in c("problems.R", "evaluator.R", "opt_common.R", "opt_cbo.R", "opt_random.R", "opt_grid.R", "opt_ga.R",
              "opt_pso.R", "opt_sa.R", "select.R", "certify.R", "opt_baton.R", "summaries.R",
              "budget_guard.R")) {
    source(file.path(PILOT_ROOT, "R", f))
  }
}

checkpoint_mode <- function(problem) {
  if (pilot_is_f0_problem(problem$id)) "psa" else if (problem$mode == "exact") "simon_exact" else "simon_mc"
}

# ---------------------------------------------------------------------------------------------
# Method configuration from the FROZEN tuning grid (never edited here)
# ---------------------------------------------------------------------------------------------
driver_method_config <- function(method, problem, config_id = NULL, smoke_n_init = NULL) {
  if (method %in% c("baton", "random", "grid")) return(list(config_id = NA_character_, config = list(), grid_n_init = NA))
  g <- yaml::read_yaml(file.path(PILOT_ROOT, "config", "tuning_grids.yml"))
  if (!grepl("^FROZEN", g$status)) stop("tuning_grids.yml is not FROZEN")
  ent <- g[[method]]
  # E2 SA (manifest Section 4): config ids sa-s1..sa-s8 come from the FROZEN sa_sann grid of
  # tuning_grids_ext.yml (optim SANN). Without such an id the frozen GenSA `sa` grid applies, unchanged.
  if (method == "sa" && !is.null(config_id) && grepl("^sa-s[0-9]+$", config_id)) {
    gx <- yaml::read_yaml(file.path(PILOT_ROOT, "config", "tuning_grids_ext.yml"))
    if (!grepl("^FROZEN", gx$status)) stop("tuning_grids_ext.yml is not FROZEN")
    ent <- gx$sa_sann
  }
  if (is.null(ent)) stop("no tuning grid for method ", method)
  ids <- vapply(ent, `[[`, "", "id")
  e <- if (is.null(config_id)) ent[[which.min(vapply(ent, function(x) x$simplicity, 0))]] else ent[[match(config_id, ids)]]
  if (is.null(e)) stop("config id not in the frozen grid: ", config_id)
  cfg <- e$config
  grid_n_init <- cfg$n_init %||% NA
  if (method == "cbo") {
    need <- cbo_n_init_for(problem)
    if (is.null(need)) stop("cBO n_init: unknown problem ", problem$id)
    cfg$n_init <- need               # problem-specific; never the Simon-tuned value on P-SA
    if (!is.null(smoke_n_init)) {
      cfg$n_init <- as.integer(smoke_n_init)
      cfg$smoke_n_init_label <- sprintf("T2 SMOKE ONLY: n_init %d instead of %d", as.integer(smoke_n_init), need)
    }
    if (is.null(smoke_n_init) && !identical(as.integer(cfg$n_init), need)) stop("cBO n_init assertion failed")
  }
  list(config_id = e$id, config = cfg, grid_n_init = grid_n_init)
}

# ---------------------------------------------------------------------------------------------
# Production lock on smoke-only settings (coordinator ruling on T2 Section 6 item 8, 2026-10-18).
# With PILOT_PRODUCTION=1 every smoke economy is refused before any simulator call:
#   rescreen_k_max < 10; an n_init other than the problem-specific value (60 P-SA/P-TUNE-SA,
#   150 Simon); reduced BATON budgets (baton_budget / baton_n_init); certification seeds other
#   than 9001-9005; the single-design certification shortcut (certify phase with a single
#   policy instead of cert_policy=all; cert=none on a problem whose certification is not run in
#   a separate certify job, i.e. anything but P-SA / P-TUNE-SA).
# Returns the refusal reasons (character(0) = accepted); stops when `stop_on_refusal`.
# ---------------------------------------------------------------------------------------------
driver_production_guard <- function(A, phase, problem_id = NULL, production = pilot_production(),
                                    stop_on_refusal = TRUE) {
  if (!isTRUE(production)) return(invisible(character(0)))
  val <- function(k) if (is.na(A[k]) || !nzchar(A[[k]])) NULL else A[[k]]
  bad <- character(0)
  if (!is.null(val("rescreen_k_max")) && !(as.integer(val("rescreen_k_max")) >= 10L))
    bad <- c(bad, sprintf("rescreen_k_max=%s < 10 (smoke economy)", val("rescreen_k_max")))
  if (!is.null(val("smoke_n_init"))) {
    need <- cbo_n_init_for(list(id = problem_id))
    if (is.null(need) || !identical(as.integer(val("smoke_n_init")), need))
      bad <- c(bad, sprintf("n_init %s differs from the problem-specific value %s", val("smoke_n_init"),
                            if (is.null(need)) "unknown" else need))
  }
  for (k in c("baton_budget", "baton_n_init")) if (!is.null(val(k)))
    bad <- c(bad, sprintf("%s=%s (reduced BATON budget; F0 budgets only)", k, val(k)))
  if (!is.null(val("cert_seeds_test"))) {
    cs <- tryCatch(as.integer(eval(parse(text = val("cert_seeds_test")), envir = baseenv())), error = function(e) NA)
    if (!identical(cs, 9001:9005)) bad <- c(bad, sprintf("certification seeds %s are not 9001-9005", val("cert_seeds_test")))
  }
  if (identical(phase, "certify") && !identical(val("cert_policy") %||% "all", "all"))
    bad <- c(bad, sprintf("cert_policy=%s certifies a single design (shortcut); production needs cert_policy=all",
                          val("cert_policy")))
  if (identical(phase, "search_select") && identical(val("cert"), "none") &&
      !pilot_is_f0_problem(problem_id %||% ""))
    bad <- c(bad, sprintf("cert=none on %s leaves selected designs uncertified (shortcut)", problem_id %||% "?"))
  if (length(bad) && stop_on_refusal)
    stop("PILOT_PRODUCTION=1 refuses smoke-only setting(s): ", paste(bad, collapse = "; "), call. = FALSE)
  invisible(bad)
}

# Certify every distinct selected design (every policy, every checkpoint) not yet certified:
# what cert = "all" does inside search_select, run as the separate certification job.
certify_all_selected <- function(state, problem) {
  for (sn in names(state$selections)) {
    s <- state$selections[[sn]]
    if (!is.null(s$key)) state <- certify_design(state, problem, s$key, s$theta)
  }
  state
}

# ---------------------------------------------------------------------------------------------
# Fairness fingerprint (PI instruction 5, spec Section 4): constraints (search and nominal),
# objective definition, bounds, R values and certification rule, hashed field by field.
# ---------------------------------------------------------------------------------------------
fairness_fingerprint <- function(problem) {
  h <- function(x) digest_text(paste(deparse(x, control = c("keepNA", "keepInteger", "digits17")), collapse = "\n"))
  fn <- function(f) h(deparse(f))
  obj_def <- if (pilot_is_f0_problem(problem$id)) {
    we <- environment(problem$wrapper)
    list(objective_name = problem$objective_name, scenario = problem$scenario_id,
         w = mget(c("w_null", "w_alt", "w_N", "w_EN", "w_total_n", "stopping_structure",
                    "normalization_bounds", "fidelity_levels"), envir = we),
         convert = fn(problem$convert))
  } else {
    list(objective_name = problem$objective_name, scenario = problem$simon_scenario, p0 = problem$p0,
         p1 = problem$p1, simulate = fn(problem$simulate), exact_oc = fn(problem$exact_oc), mode = problem$mode)
  }
  c(bounds = h(problem$bounds), integer_params = h(problem$integer_params),
    constraints_search = h(problem$constraints_search), constraints_nominal = h(problem$constraints_nominal),
    objective = h(obj_def),
    R_values = h(c(problem$R_search, problem$R_rescreen, problem$R_cert)),
    cert_seeds = h(problem$cert_seeds),
    cert_rule = h(list(CERT_Z, deparse(pool_and_classify), deparse(certify_mc), deparse(certify_exact),
                       deparse(meets_exact))))
}

# ---------------------------------------------------------------------------------------------
# Small helpers
# ---------------------------------------------------------------------------------------------
read_ledger <- function(run_id) utils::read.csv(ledger_path(run_id), stringsAsFactors = FALSE)

design_key_of <- function(theta_df, problem) {
  m <- round_theta(as.matrix(theta_df[, problem$param_names, drop = FALSE]), problem)
  theta_key(m)
}

# Match each history row to a ledger row (same theta to 1e-9, same objective, purpose in
# `purposes`), first unused in ledger order. Returns ledger row_id per history row.
match_history_to_ledger <- function(hist, d, problem, purposes, allow_inherited = FALSE) {
  pn <- problem$param_names
  cand <- which(d$purpose %in% purposes)
  used <- rep(FALSE, nrow(d))
  LT <- as.matrix(d[, paste0("theta_", pn)])
  out <- integer(nrow(hist))
  for (i in seq_len(nrow(hist))) {
    th <- as.numeric(hist[i, pn])
    ok <- cand
    ok <- ok[vapply(ok, function(r) all(abs(LT[r, ] - th) <= 1e-9 * pmax(1, abs(th))), TRUE)]
    for (met in intersect(c("objective", "power", "type1"), names(hist))) {
      o <- hist[[met]][i]
      ok <- ok[(is.na(o) & is.na(d[[met]][ok])) | (!is.na(o) & !is.na(d[[met]][ok]) & abs(d[[met]][ok] - o) <= 1e-9 * max(1, abs(o)))]
    }
    if ("n_rep_baton" %in% names(hist) && problem$mode != "exact")
      ok <- ok[d$R[ok] == hist$n_rep_baton[i]]
    if (!length(ok)) stop("history row ", i, " has no matching ledger row")
    fresh <- ok[!used[ok]]
    if (!length(fresh) && !allow_inherited) stop("history row ", i, " reuses a ledger row")
    pick <- if (length(fresh)) fresh[1] else ok[1]
    used[pick] <- TRUE
    out[i] <- d$row_id[pick]
  }
  out
}

# BATON history (spec shape) from a P-SA F0 result or a Simon bo_calibrate fit.
baton_history <- function(problem, res) {
  h <- if (!is.null(res$history_combined)) res$history_combined else res$history
  h <- as.data.frame(h)
  if ("stage" %in% names(h)) h <- h[h$stage != "validation", , drop = FALSE]
  P <- if (all(problem$param_names %in% names(h))) h[problem$param_names] else
    do.call(rbind, lapply(h$theta, function(t) as.data.frame(as.list(unlist(t[problem$param_names])))))
  data.frame(P, objective = as.numeric(h$objective),
             power = vapply(h$metrics, function(m) as.numeric(m[["power"]]), 0),
             type1 = vapply(h$metrics, function(m) as.numeric(m[["type1"]]), 0),
             search_feasible = as.logical(h$feasible) %in% TRUE, n_rep_baton = as.integer(h$n_rep),
             check.names = FALSE, row.names = NULL)
}

# Breakage 9 gate: more than 2% errored evaluations in the run's simulation ledger is a software
# defect. Records the rate in the run state; on a defect saves the state (the ledger is already on
# disk; results are kept) and exits non-zero so the run is NOT counted as complete.
# `ledger` is the simulation ledger (read_ledger(run_id)); exit_fn is injectable for tests.
DRIVER_DEFECT_STATUS <- 6L
driver_error_gate <- function(state, ledger, exit_fn = function(status) quit(save = "no", status = status)) {
  er <- check_error_rate(ledger)
  state$error_rate <- er
  state$defect <- isTRUE(er$defect)
  if (state$defect) {
    state$complete <- FALSE
    write_state(state, state$meta$run_id)
    cat(sprintf("SOFTWARE DEFECT: %d of %d evaluations errored (rate %.4f > 0.02); run %s is not complete; results kept\n",
                er$n_errored, er$n, er$rate, state$meta$run_id))
    exit_fn(DRIVER_DEFECT_STATUS)
  }
  state
}

write_state <- function(state, run_id) saveRDS(state, file.path(PILOT_RESULTS, run_id, "run_state.rds"))
read_state <- function(run_id) readRDS(file.path(PILOT_RESULTS, run_id, "run_state.rds"))

# ---------------------------------------------------------------------------------------------
# Search
# ---------------------------------------------------------------------------------------------
driver_search <- function(state, problem) {
  m <- state$meta; run_id <- m$run_id
  if (m$method == "baton") {
    if (!is.null(m$reuse_from)) {
      # Adopt a finished BATON run (no new BATON search): copy its ledger (run_id column
      # rewritten to this run), F0 result and meta. The source directory is not modified.
      src <- file.path(PILOT_RESULTS, m$reuse_from)
      d <- utils::read.csv(file.path(src, "sim_ledger.csv"), stringsAsFactors = FALSE)
      d$run_id <- run_id
      utils::write.csv(d, ledger_path(run_id), row.names = FALSE)
      ledger_reset_cache(run_id)
      res <- readRDS(file.path(src, "baton_result.rds"))
      bm <- readRDS(file.path(src, "baton_meta.rds"))
      state$baton <- list(result = res, n_fields_matched = bm$n_fields_matched, config = bm$config,
                          rng_seed = bm$rng_seed %||% m$seed, # legacy smoke artifacts retain their actual root
                          verify_R = bm$verify_R, wall_s = bm$wall_s, reused_from = m$reuse_from,
                          scenario_config_passed = isTRUE(bm$config$scenario_config),
                          source_md5 = unname(tools::md5sum(file.path(src, c("sim_ledger.csv", "baton_result.rds")))))
    } else if (pilot_is_f0_problem(problem$id)) {
      r <- run_baton_psa(problem, m$seed, run_id, m$baton_config %||% list(), decorate = TRUE, verbose = FALSE)
      state$baton <- list(result = r$result, n_fields_matched = r$n_fields_matched, config = r$config,
                          rng_seed = r$rng_seed,
                          verify_R = r$verify_R, wall_s = r$wall_s, scenario_config_passed = isTRUE(r$config$scenario_config))
    } else {
      r <- run_baton_simon(problem, m$seed, run_id, m$baton_config %||% list(), decorate = TRUE, verbose = FALSE)
      state$baton <- list(result = r$result, n_fields_matched = r$n_fields_matched, config = m$baton_config,
                          rng_seed = r$rng_seed,
                          wall_s = r$wall_s, scenario_config_passed = FALSE)
    }
    res <- state$baton$result
    hist <- baton_history(problem, res)
    d <- read_ledger(run_id)
    rid <- match_history_to_ledger(hist, d, problem, "search", allow_inherited = TRUE)
    hist$ledger_row <- rid
    # F0 combines whole stage histories, including inherited observations. Those
    # aliases do not represent new simulations. Retain every actual ledger call
    # once, in call order; F0's result and selected design remain untouched.
    hist <- hist[!duplicated(hist$ledger_row), , drop = FALSE]
    hist <- hist[order(hist$ledger_row), , drop = FALSE]
    rid <- hist$ledger_row
    hist$eval_index <- d$eval_index[match(rid, d$row_id)]
    if (!all(d$purpose[match(rid, d$row_id)] == "search")) stop("BATON search history matched a non-search ledger row")
    if (any(diff(hist$eval_index) <= 0)) stop("BATON history order differs from ledger order")
    state$history <- hist
    state$baton$own_rows <- d$row_id                         # every row BATON's own run wrote
    state$baton$gate_rows <- d$row_id[d$purpose == "rescreen"]   # in-run gate + F0 verification call
    state$baton$extra_rows <- setdiff(d$row_id[d$purpose == "search"], rid)  # search rows outside the history
    # Report call (spec Section 6): detect from F0's return; append one ledger row.
    if (pilot_is_f0_problem(problem$id)) {
      rd <- baton_report_detect(res, state$baton$verify_R, state$baton$scenario_config_passed,
                                state$baton$rng_seed)
      state$baton$report <- rd
      if (rd$called) {
        th <- rd$theta[problem$param_names]
        o <- report_append(problem, run_id, th, rd$R, rd$seed, "baton", m$seed)
        state$baton$report_row <- o$row_id
      }
    } else {
      state$baton$report <- list(called = FALSE, status = "not_applicable (bo_calibrate path has no F0 reporting call)", R = 0L)
    }
    state$search <- list(n_evals_used = nrow(hist), stop_reason = "baton_internal")
  } else {
    fn <- switch(m$method, cbo = run_cbo, random = run_random, grid = run_grid, ga = run_ga, pso = run_pso, sa = run_sa,
                 stop("unknown method ", m$method))
    ef <- make_eval_fn(problem, m$method, run_id, m$seed, "search")
    r <- fn(problem, m$n_evals, m$seed, ef, m$config)
    hist <- r$history
    d <- read_ledger(run_id)
    s <- d[d$purpose == "search", , drop = FALSE]
    hist$ledger_row <- s$row_id[match(hist$eval_index, s$eval_index)]
    if (anyNA(hist$ledger_row)) stop("history eval_index absent from the ledger")
    LT <- as.matrix(s[match(hist$eval_index, s$eval_index), paste0("theta_", problem$param_names)])
    if (max(abs(LT - as.matrix(hist[problem$param_names]))) > 1e-9) stop("history theta != ledger theta")
    state$history <- hist
    state$search <- list(n_evals_used = r$n_evals_used, stop_reason = r$stop_reason,
                         log_counts = list(proposals = r$log$proposals, cache_hits = r$log$cache_hits,
                                           restarts = if (is.data.frame(r$log$restarts)) max(0L, nrow(r$log$restarts) - 1L) else 0L,   # relaunches
                                           gp_iterations = r$log$iterations,
                                           globpso_calls = r$log$globpso_calls,
                                           post_budget_calls = r$log$post_budget_calls,
                                           post_stall_calls = r$log$post_stall_calls))
    # Grid comparator (PLAN_GRID_ARM Section 5 item 3): the lattice size is the expected number of search
    # evaluations; the unspent budget (n_match minus lattice size) is recorded, not reallocated.
    if (identical(m$method, "grid")) {
      state$search$lattice_size <- r$log$lattice_size; state$search$n_match <- r$log$n_match
      state$search$unspent <- r$log$unspent; state$search$levels <- r$log$levels
    }
  }
  state
}

# ---------------------------------------------------------------------------------------------
# Checkpoints, policies, re-screens, certification
# ---------------------------------------------------------------------------------------------
driver_checkpoints <- function(state, problem) {
  mode <- checkpoint_mode(problem)
  d <- read_ledger(state$meta$run_id)
  hist <- state$history
  if (mode == "simon_exact") {
    pos <- checkpoint_positions("simon_exact", n_evals = nrow(hist))
    trunc <- lapply(pos, function(p) hist[seq_len(p), , drop = FALSE])
  } else {
    # Search spend counts only the run's search rows that are in the history (BATON's F0
    # verification call is a selection row, charged with the run, not a history row).
    sl <- d[d$row_id %in% hist$ledger_row, , drop = FALSE]
    pos <- checkpoint_positions(mode, sl)
    trunc <- lapply(pos, function(p) truncate_history(hist, p, sl, "replicates"))
  }
  list(mode = mode, positions = pos, histories = trunc)
}

rescreen_designs <- function(state, problem, keys, thetas) {
  todo <- which(!keys %in% names(state$rescreen))
  if (length(todo)) {
    ef <- make_eval_fn(problem, state$meta$method, state$meta$run_id, state$meta$seed, "rescreen")
    df <- as.data.frame(round_theta(as.matrix(thetas[todo, problem$param_names, drop = FALSE]), problem))
    names(df) <- problem$param_names
    o <- ef(df)
    for (j in seq_along(todo)) state$rescreen[[keys[todo[j]]]] <- o[j, , drop = FALSE]
  }
  state
}

certify_design <- function(state, problem, key, theta) {
  if (key %in% names(state$certs)) return(state)
  m <- state$meta
  d <- read_ledger(m$run_id)
  base <- if (any(d$purpose == "cert")) max(d$eval_index[d$purpose == "cert"]) else 0L
  th <- as.list(round_theta(as.matrix(as.data.frame(theta)[, problem$param_names, drop = FALSE]), problem)[1, ])
  if (problem$mode == "exact") {
    o <- evaluate(problem, th, 0L, NA, m$method, m$run_id, "cert", base + 1L, search_seed = m$seed)
    ce <- certify_exact(problem, th)
    state$certs[[key]] <- list(status = ce$status, rows = o$row_id, replicates = 0, exact = ce$exact,
                               theta = th, workers = problem$workers)
  } else {
    ce <- certify_mc(problem, th, m$method, m$run_id, base, seeds_test_override = m$cert_seeds_test)
    rows <- read_ledger(m$run_id)
    rows <- rows$row_id[rows$purpose == "cert" & rows$eval_index > base]
    sc <- if (grepl("^P-SIM-MC-|^P-TUNE-SIM$", problem$id)) score_exact(problem, th, ce) else NULL
    state$certs[[key]] <- list(status = ce$status, rows = rows, replicates = sum(ce$per_seed$n_rep),
                               objective = ce$objective, objective_se = ce$objective_se,
                               constraints = ce$constraints, seeds = ce$seeds, exact_score = sc,
                               theta = th, workers = problem$workers)
  }
  state
}

# Apply every policy at every checkpoint. cert: "all" (certify every distinct selected design)
# or "none" (selections recorded; certification left to the certify phase).
driver_select <- function(state, problem, cert = c("all", "none"), rescreen_k_max = 10L) {
  cert <- match.arg(cert)
  cp <- driver_checkpoints(state, problem)
  state$checkpoints <- cp[c("mode", "positions")]
  pols <- c("P0", if (cp$mode != "simon_exact") c("P1-k3", "P1-k10"), if (state$meta$method == "baton") "P-BATON")
  # E2u (PI ruling 2026-10-24): e2u_policy_filter exists only after e2u_activate() (pilot/e2u/R/e2u_mode.R, PILOT_E2U=1);
  # it keeps P0 only (run as P0u; PI ruling 2026-10-24). Unset (E2, E2c): unchanged.
  if (exists("e2u_policy_filter", mode = "function")) pols <- e2u_policy_filter(pols)
  state$policies <- pols
  state$skipped_policies <- character(0)
  sel <- list()
  for (ci in seq_along(cp$positions)) {
    h <- cp$histories[[ci]]
    h$design_key <- if (nrow(h)) design_key_of(h, problem) else character(0)
    # Re-screen once per distinct design: the top max(k) candidates over P1 policies run here.
    kmax <- if (cp$mode == "simon_exact") 0L else min(10L, as.integer(rescreen_k_max))
    if (exists("e2u_rescreen_k", mode = "function")) kmax <- e2u_rescreen_k(kmax)   # E2u only (after e2u_activate): 0
    if (kmax > 0) {
      rc <- rank_candidates(h, kmax)$candidates
      if (nrow(rc)) state <- rescreen_designs(state, problem, rc$design_key, rc)
    }
    for (pol in pols) {
      s <- NULL
      if (pol == "P0") {
        s <- select_p0(h)
      } else if (pol %in% c("P1-k3", "P1-k10")) {
        k <- if (pol == "P1-k3") 3L else 10L
        if (k > kmax) { state$skipped_policies <- union(state$skipped_policies, pol); next }
        rc <- rank_candidates(h, k)$candidates
        rs <- if (nrow(rc)) do.call(rbind, lapply(rc$design_key, function(kk) state$rescreen[[kk]])) else NULL
        rs_tab <- if (nrow(rc)) data.frame(eval_index = rc$eval_index, objective = rs$objective, power = rs$power,
                                           type1 = rs$type1, objective_se = rs$objective_se,
                                           error_flag = rs$error_flag, row_id = rs$row_id) else
          data.frame(eval_index = integer(0), objective = numeric(0), power = numeric(0), type1 = numeric(0),
                     objective_se = numeric(0), error_flag = logical(0), row_id = integer(0))
        s <- select_p1(h, rs_tab, k, problem$constraints_nominal)
        s$rescreen_keys <- rc$design_key
        s$rescreen_rows <- rs_tab$row_id
      } else if (pol == "P-BATON") {
        if (ci != length(cp$positions)) next                  # BATON's own output exists at end only
        res <- state$baton$result
        th <- if (pilot_is_f0_problem(problem$id)) select_pbaton(res)$theta else res$best_theta
        s <- list(policy = "P-BATON", selected_eval_index = NA,
                  source = if (pilot_is_f0_problem(problem$id)) "diagnostics$validation$best_validated" else "bo_calibrate best_theta")
        if (!is.null(th)) {
          s$theta <- as.data.frame(as.list(unlist(th)[problem$param_names]))
          s$key <- design_key_of(s$theta, problem)
        }
      }
      if (pol != "P-BATON") {
        if (!is.na(s$selected_eval_index)) {
          r <- h[h$eval_index == s$selected_eval_index, , drop = FALSE]
          s$theta <- r[, problem$param_names, drop = FALSE]; s$key <- r$design_key
        }
      }
      s$checkpoint <- ci
      if (!is.null(s$key) && cert == "all") state <- certify_design(state, problem, s$key, s$theta)
      sel[[paste(pol, ci)]] <- s
    }
  }
  state$selections <- sel
  state
}

# ---------------------------------------------------------------------------------------------
# Charges (rebuilt from the run state each time; manifest Section 6)
# ---------------------------------------------------------------------------------------------
build_charges <- function(state, problem) {
  run_id <- state$meta$run_id
  f <- charge_path(run_id); if (file.exists(f)) file.remove(f)
  d <- read_ledger(run_id)
  hist <- state$history
  cp <- state$checkpoints
  nck <- length(cp$positions)
  # Search rows per checkpoint increment (history rows, in ledger order).
  if (cp$mode == "simon_exact") {
    upto <- cp$positions
    inc_rows <- lapply(seq_len(nck), function(i) hist$ledger_row[(if (i == 1) 0 else upto[i - 1]) < seq_len(nrow(hist)) & seq_len(nrow(hist)) <= upto[i]])
  } else {
    cs <- cumsum(as.numeric(d$R[match(hist$ledger_row, d$row_id)]))
    prev <- c(-Inf, cp$positions[-nck])
    inc_rows <- lapply(seq_len(nck), function(i) hist$ledger_row[cs > prev[i] + 1e-9 & cs <= cp$positions[i] + 1e-9])
  }
  R_of <- function(rows) sum(as.numeric(d$R[match(rows, d$row_id)]))
  curves <- list()
  for (pol in state$policies) {
    if (pol %in% state$skipped_policies) next
    seen_rs <- character(0); seen_rs_rows <- integer(0); seen_cert <- character(0); notes <- character(0)
    charge_append(run_id, pol, 0, "tuning_offset", state$meta$tuning_offset)
    for (ci in seq_len(nck)) {
      rows <- inc_rows[[ci]]
      if (ci == nck && state$meta$method == "baton") rows <- sort(c(rows, state$baton$extra_rows))
      if (length(rows)) charge_append(run_id, pol, ci, "search", R_of(rows), rows)
      if (ci == nck && state$meta$method == "baton") {
        gate_rows <- setdiff(unique(as.integer(state$baton$gate_rows)), seen_rs_rows)
        if (length(gate_rows)) {
          seen_rs_rows <- c(seen_rs_rows, gate_rows)
          charge_append(run_id, pol, ci, "rescreen", R_of(gate_rows), gate_rows)
        }
        if (!is.null(state$baton$report_row)) charge_append(run_id, pol, ci, "report", R_of(state$baton$report_row), state$baton$report_row)
      }
      s <- state$selections[[paste(pol, ci)]]
      if (is.null(s)) next
      if (grepl("^P1-k", pol)) for (j in seq_along(s$rescreen_keys)) {
        kk <- s$rescreen_keys[j]
        rr <- as.integer(s$rescreen_rows[j])
        if (kk %in% seen_rs || rr %in% seen_rs_rows) next
        seen_rs <- c(seen_rs, kk)
        seen_rs_rows <- c(seen_rs_rows, rr)
        charge_append(run_id, pol, ci, "rescreen", R_of(rr), rr)
      }
      if (!is.null(s$key)) {
        if (s$key %in% names(state$certs)) {
          if (!s$key %in% seen_cert) {
            seen_cert <- c(seen_cert, s$key)
            cr <- state$certs[[s$key]]$rows
            charge_append(run_id, pol, ci, "cert", R_of(cr), cr)
          }
        } else notes <- c(notes, sprintf("checkpoint %d: selected design not certified in this run (cert not computed)", ci))
      }
    }
    curves[[pol]] <- notes
  }
  curves
}

# Manifest Section 6 and 4.4 assertions, counted. Returns a list of counts; stops on violation.
check_charges <- function(state, problem) {
  run_id <- state$meta$run_id
  cd <- utils::read.csv(charge_path(run_id), stringsAsFactors = FALSE, colClasses = c(sim_rows = "character"))
  d <- read_ledger(run_id)
  n <- 0L; bad <- character(0)
  chk <- function(ok, what) { if (isTRUE(ok)) n <<- n + 1L else bad <<- c(bad, what) }
  rows_of <- function(x) as.integer(strsplit(x, ";")[[1]])
  gate_rows <- if (identical(state$meta$method, "baton")) unique(as.integer(state$baton$gate_rows)) else integer(0)
  gate_charge <- if (length(gate_rows)) sum(as.numeric(d$R[match(gate_rows, d$row_id)])) else 0
  is_gate_charge <- function(sr_vec) {
    if (!length(gate_rows) || !length(sr_vec)) return(rep(FALSE, length(sr_vec)))
    vapply(sr_vec, function(z) {
      ids <- rows_of(z)
      length(ids) > 0 && all(ids %in% gate_rows)
    }, TRUE)
  }
  for (pol in unique(cd$policy)) {
    x <- cd[cd$policy == pol, ]
    chk(all(diff(x$cum_cost) >= 0), paste(pol, "cum_cost not monotone"))
    chk(all(diff(x$checkpoint) >= 0), paste(pol, "checkpoints out of order"))
    # within-curve no double charge of a design's re-screen or certification, or any simulation row
    for (it in c("rescreen", "cert")) {
      y <- x[x$item == it, ]
      sim_ids <- unlist(lapply(y$sim_rows, rows_of))
      chk(!anyDuplicated(y$sim_rows) && !anyDuplicated(sim_ids),
          paste(pol, it, "charged twice for the same rows"))
    }
    all_ids <- unlist(lapply(x$sim_rows[x$item != "tuning_offset"], rows_of))
    chk(!anyDuplicated(all_ids), paste(pol, "simulation row charged twice"))
  }
  if (length(gate_rows)) {
    nck <- length(state$checkpoints$positions)
    for (pol in unique(cd$policy)) {
      rs_pol <- cd[cd$policy == pol & cd$item == "rescreen", , drop = FALSE]
      gf <- is_gate_charge(rs_pol$sim_rows)
      chk(sum(gf) == 1L && all(rs_pol$checkpoint[gf] == nck) && sum(rs_pol$replicates[gf]) == gate_charge,
          sprintf("%s F0 internal validation charge %g != %g", pol, sum(rs_pol$replicates[gf]), gate_charge))
    }
  }
  for (pol in intersect(c("P0", "P-BATON"), unique(cd$policy))) {
    rs_pol <- cd[cd$policy == pol & cd$item == "rescreen", , drop = FALSE]
    gf <- is_gate_charge(rs_pol$sim_rows)
    chk(sum(rs_pol$replicates[!gf]) == 0, sprintf("%s incremental re-screen charge != 0", pol))
  }
  # P1-k3 carries its own incremental re-screen charge rows (30,000 when k = 3 at one checkpoint),
  # referencing the shared re-screen rows, never inherited from P1-k10, and separated from F0 gate_rows.
  if (all(c("P1-k3", "P1-k10") %in% cd$policy)) {
    rs3 <- cd[cd$policy == "P1-k3" & cd$item == "rescreen", , drop = FALSE]
    rs10 <- cd[cd$policy == "P1-k10" & cd$item == "rescreen", , drop = FALSE]
    r3 <- unlist(lapply(rs3$sim_rows[!is_gate_charge(rs3$sim_rows)], rows_of))
    r10 <- unlist(lapply(rs10$sim_rows[!is_gate_charge(rs10$sim_rows)], rows_of))
    chk(all(r3 %in% r10), "P1-k3 re-screen rows not a subset of the P1-k10 re-screen rows")
  }
  for (pol in intersect(c("P1-k3", "P1-k10"), unique(cd$policy))) {
    for (ci in unique(cd$checkpoint[cd$policy == pol])) {
      s <- state$selections[[paste(pol, ci)]]
      if (is.null(s)) next
      prev_keys <- if (ci > 1) unlist(lapply(seq_len(ci - 1), function(j) state$selections[[paste(pol, j)]]$rescreen_keys)) else character(0)
      new_keys <- setdiff(s$rescreen_keys, prev_keys)
      rs_ci <- cd[cd$policy == pol & cd$item == "rescreen" & cd$checkpoint == ci, , drop = FALSE]
      gf <- is_gate_charge(rs_ci$sim_rows)
      got <- sum(rs_ci$replicates[!gf])
      chk(got == length(new_keys) * problem$R_rescreen, sprintf("%s checkpoint %d re-screen charge %g != %d x %d", pol, ci, got, length(new_keys), problem$R_rescreen))
    }
  }
  # No cross-policy inheritance: each curve whose selection has a computed certification carries a
  # cert charge for it (at the first checkpoint that selects it on that curve).
  for (sn in names(state$selections)) {
    s <- state$selections[[sn]]
    if (is.null(s$key) || !s$key %in% names(state$certs)) next
    pol <- sub(" [0-9]+$", "", sn)
    cr <- paste(state$certs[[s$key]]$rows, collapse = ";")
    y <- cd[cd$policy == pol & cd$item == "cert" & cd$sim_rows == cr, ]
    chk(nrow(y) == 1 && y$checkpoint <= s$checkpoint, paste(sn, "certification not charged exactly once on its own curve"))
    if (problem$mode != "exact") chk(y$replicates == length(problem$cert_seeds) * problem$R_cert, paste(sn, "cert charge != 5 x R_cert"))
  }
  # Every curve's final cost = run search (+ BATON gate, extra, report) + its own charges + offset.
  for (pol in unique(cd$policy)) {
    x <- cd[cd$policy == pol, ]
    chk(isTRUE(all.equal(max(x$cum_cost), sum(x$replicates))), paste(pol, "final cum_cost != sum of its rows"))
  }
  # Sim ledger cumulative-spend stamps monotone (check_ledger also asserts this).
  chk(all(diff(d$cum_spend) >= 0), "sim ledger cum_spend not monotone")
  # Manifest 4.4 acceptance (comparators): search evaluations = n_evals; search replicates = n_evals x R.
  # Grid (PLAN_GRID_ARM Section 5 item 3): evaluations = lattice size, and lattice size + unspent = n_evals.
  acc <- NULL
  if (state$meta$method != "baton") {
    s <- d[d$purpose == "search", ]
    n_exp <- state$meta$n_evals
    if (identical(state$meta$method, "grid")) {
      n_exp <- state$search$lattice_size
      chk(!is.null(n_exp) && !is.null(state$search$unspent) && n_exp + state$search$unspent == state$meta$n_evals,
          "grid lattice size + unspent != n_evals")
    }
    acc <- list(search_evaluations = nrow(s), n_evals = state$meta$n_evals, n_evals_expected = n_exp,
                search_replicates = sum(s$R), expected_replicates = n_exp * problem$R_search,
                unspent = if (identical(state$meta$method, "grid")) state$search$unspent else NULL)
    chk(nrow(s) == n_exp, sprintf("search evaluations %d != expected %d (n_evals %d)", nrow(s), n_exp, state$meta$n_evals))
    chk(sum(s$R) == n_exp * problem$R_search, "search replicates != expected evaluations x R_search")
  }
  if (length(bad)) stop("charge/acceptance assertions failed for ", run_id, ": ", paste(bad, collapse = " | "))
  list(n_assertions = n, acceptance_4_4 = acc)
}

# Job-level replicate breakdown for the watchdog's run record (rows appended in this job).
write_job_breakdown <- function(run_id, first_row, exclude_rows = integer(0)) {
  f <- Sys.getenv("PILOT_BREAKDOWN_FILE")
  if (!nzchar(f)) return(invisible(NULL))
  d <- read_ledger(run_id)
  d <- d[d$row_id >= first_row & !d$row_id %in% exclude_rows, , drop = FALSE]
  v <- breakdown_from_rows(d, 0)
  writeLines(c("rep_search,rep_selection,rep_certification,rep_tuning_offset,rep_report,rep_total_workflow",
               paste(format(v[c("search", "selection", "certification", "tuning_offset", "report", "total_workflow")],
                            scientific = FALSE, trim = TRUE), collapse = ",")), f)
  invisible(v)
}
