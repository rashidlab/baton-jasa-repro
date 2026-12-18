# select.R -- selection policies, checkpoint truncation and per-policy charge rows.
# pilot-manifest.md Sections 4.2 and 5 (charging: Section 6); plan Section 3.7.
#
# Inputs
#   history  : spec Section 2 optimizer history, data.frame(eval_index, <param_names>, objective,
#              power, type1, search_feasible). Optional column error_flag. A row is ERRORED if
#              error_flag is TRUE or any of objective/power/type1 is NA; errored rows are excluded
#              from every policy and returned in the log (manifest Section 5).
#   rescreen : data.frame(eval_index, objective, power, type1, objective_se, error_flag), one row
#              per re-screened candidate at R = 10,000; eval_index is the SEARCH row it re-screens.
#   constraints_nominal : data.frame(metric, dir, bound) (problem object field).

.req_cols <- function(df, cols, what) {
  miss <- setdiff(cols, names(df))
  if (length(miss)) stop(what, " missing column(s): ", paste(miss, collapse = ", "))
}

.errored <- function(df) {
  e <- is.na(df$objective) | is.na(df$power) | is.na(df$type1)
  if ("error_flag" %in% names(df)) e <- e | (df$error_flag %in% TRUE)
  e
}

#' TRUE where every nominal constraint holds at the point estimate.
meets_constraints <- function(df, constraints) {
  .req_cols(constraints, c("metric", "dir", "bound"), "constraints")
  ok <- rep(TRUE, nrow(df))
  for (i in seq_len(nrow(constraints))) {
    m <- constraints$metric[i]; b <- as.numeric(constraints$bound[i])
    if (!m %in% names(df)) stop("constraint metric not in data: ", m)
    ok <- ok & switch(constraints$dir[i], ">=" = df[[m]] >= b, "<=" = df[[m]] <= b,
                      stop("constraint dir must be >= or <=: ", constraints$dir[i]))
  }
  ok & !is.na(ok)
}

#' Search candidates: non-errored, search-feasible rows ranked by R = 3,000 objective
#' (ties by eval_index, i.e. evaluation order). Returns the top k (fewer if fewer exist) with
#' rank_r3000, plus the errored-row log.
rank_candidates <- function(history, k = Inf) {
  .req_cols(history, c("eval_index", "objective", "power", "type1", "search_feasible"), "history")
  if (anyDuplicated(history$eval_index)) stop("duplicate eval_index in history")
  err <- .errored(history)
  ok <- history[!err & history$search_feasible %in% TRUE, , drop = FALSE]
  ok <- ok[order(ok$objective, ok$eval_index), , drop = FALSE]
  ok$rank_r3000 <- seq_len(nrow(ok))
  list(candidates = utils::head(ok, k),
       errored = history$eval_index[err],
       n_search_feasible = nrow(ok))
}

#' P0: best R = 3,000 objective among search-feasible designs. No re-screen.
select_p0 <- function(history) {
  rc <- rank_candidates(history, 1)
  sel <- if (nrow(rc$candidates)) rc$candidates$eval_index[1] else NA
  list(policy = "P0", selected_eval_index = sel, k = 0L, rescreen_eval_index = integer(0),
       errored_search = rc$errored, errored_rescreen = integer(0),
       n_search_feasible = rc$n_search_feasible)
}

#' P1-k (k = 3 or 10): re-screen the top k search-feasible designs at R = 10,000; select the
#' lowest R = 10,000 objective among nominal-feasible point estimates; designs whose objective is
#' within 1 MCSE (the R = 10,000 objective MCSE of that lowest design) of it are ties, broken by
#' better R = 3,000 rank. Errored re-screens are excluded and logged. k < requested when fewer
#' designs are search-feasible. P1-k3 reads its values from the P1-k10 re-screen (pass the same
#' rescreen table): it takes the top 3 of the same candidate ranking.
select_p1 <- function(history, rescreen, k, constraints_nominal) {
  if (!k %in% c(3, 10)) stop("P1 policies are k = 3 or k = 10")
  .req_cols(rescreen, c("eval_index", "objective", "power", "type1", "objective_se", "error_flag"),
            "rescreen")
  rc <- rank_candidates(history, k)
  cand <- rc$candidates
  out <- list(policy = paste0("P1-k", k), selected_eval_index = NA, k = nrow(cand),
              rescreen_eval_index = cand$eval_index, errored_search = rc$errored,
              errored_rescreen = integer(0), n_search_feasible = rc$n_search_feasible,
              table = NULL)
  if (!nrow(cand)) return(out)
  miss <- setdiff(cand$eval_index, rescreen$eval_index)
  if (length(miss)) stop("re-screen missing for candidate eval_index: ", paste(miss, collapse = ", "))
  if (anyDuplicated(rescreen$eval_index)) stop("duplicate re-screen rows for one candidate")
  rs <- rescreen[match(cand$eval_index, rescreen$eval_index), , drop = FALSE]
  rs$rank_r3000 <- cand$rank_r3000
  err <- .errored(rs)
  out$errored_rescreen <- rs$eval_index[err]
  rs$nominal_feasible <- !err & meets_constraints(rs, constraints_nominal)
  out$table <- rs
  f <- rs[rs$nominal_feasible, , drop = FALSE]
  if (!nrow(f)) return(out)
  ib <- which.min(f$objective)
  se <- f$objective_se[ib]
  if (is.na(se)) stop("objective_se of the lowest re-screened design is NA; the 1 MCSE tie rule needs it")
  tie <- f[f$objective <= f$objective[ib] + se, , drop = FALSE]
  out$selected_eval_index <- tie$eval_index[which.min(tie$rank_r3000)]
  out$tie_set <- tie$eval_index
  out
}

#' P-BATON: BATON's own gate output (best_validated), BATON arm only.
select_pbaton <- function(baton_result) {
  bv <- baton_result$diagnostics$validation$best_validated
  if (is.null(bv)) return(list(policy = "P-BATON", theta = NULL, objective = NA))
  list(policy = "P-BATON", theta = bv$theta, theta_id = bv$theta_id, objective = bv$objective,
       power = bv$power, type1 = bv$type1, design_rank = bv$design_rank)
}

# ---------------------------------------------------------------------------------------------
# Checkpoints and truncation (manifest 4.2, plan 3.7)
# ---------------------------------------------------------------------------------------------

#' Cumulative SEARCH replicates per search row, in evaluation order, from the run's simulation
#' ledger (columns eval_index, purpose, R). Errored rows are charged at R.
search_cum_spend <- function(sim_ledger) {
  .req_cols(sim_ledger, c("eval_index", "purpose", "R"), "sim ledger")
  s <- sim_ledger[sim_ledger$purpose == "search", , drop = FALSE]
  s <- s[order(s$eval_index), , drop = FALSE]
  data.frame(eval_index = s$eval_index, cum_search = cumsum(as.numeric(s$R)))
}

#' Checkpoint positions: P-SA end of search only; Simon MC every 10% of the run's ACTUAL search
#' spend (replicates); Simon exact every 10% of evaluations.
checkpoint_positions <- function(mode, sim_ledger = NULL, n_evals = NULL) {
  switch(mode,
    psa = { cs <- search_cum_spend(sim_ledger); utils::tail(cs$cum_search, 1) },
    simon_mc = { cs <- search_cum_spend(sim_ledger); utils::tail(cs$cum_search, 1) * (1:10) / 10 },
    simon_exact = { if (is.null(n_evals)) stop("n_evals required"); floor(n_evals * (1:10) / 10) },
    stop("mode must be psa, simon_mc or simon_exact"))
}

#' Truncate a history at a checkpoint: keep search rows whose cumulative search spend is at or
#' below the checkpoint (replicate modes), or the first `position` evaluations (exact mode).
truncate_history <- function(history, position, sim_ledger = NULL, mode = c("replicates", "evaluations")) {
  mode <- match.arg(mode)
  if (mode == "evaluations") return(history[history$eval_index <= position, , drop = FALSE])
  cs <- search_cum_spend(sim_ledger)
  if (!all(history$eval_index %in% cs$eval_index)) stop("history rows absent from the sim ledger")
  keep <- cs$eval_index[cs$cum_search <= position + 1e-9]
  history[history$eval_index %in% keep, , drop = FALSE]
}

# ---------------------------------------------------------------------------------------------
# Charge rows (manifest Section 6 charging rule; spec Section 2 charge ledger)
# ---------------------------------------------------------------------------------------------

# A2's charge_curve() / charge_end_of_search() were removed 2026-10-18 (coordinator ruling on T2
# Section 6 item 4): they wrote search charge rows with empty sim_rows, which check_ledger()
# rejects, and the driver never used them. The single charging implementation is
# run_driver.R build_charges() (checked by check_charges() and check_ledger()); its tests are in
# tests/test-t2-driver.R.

#' Breakage 9: error rate above 2% of a run's evaluations is a software defect, classed before
#' any result is read. Returns list(n, n_errored, rate, defect).
# Rows flagged invalid_design (F0 "design not defined", e.g. Simon n1 >= n_max; coordinator
# ruling 2026-10-18) are evaluations but NOT errors: excluded from the numerator, kept in the
# denominator, and counted separately. Pass the simulation ledger (it carries the flag);
# a history without the column is treated as having no invalid rows.
check_error_rate <- function(history, threshold = 0.02) {
  # BATON `report` rows (frozen percentile call, spec Section 6) are not evaluations and carry NA
  # outputs by design: they never enter the error gate.
  if ("purpose" %in% names(history)) history <- history[!(history$purpose %in% "report"), , drop = FALSE]
  inv <- if ("invalid_design" %in% names(history)) history$invalid_design %in% TRUE else rep(FALSE, nrow(history))
  e <- .errored(history) & !inv
  list(n = nrow(history), n_errored = sum(e), rate = mean(e), defect = mean(e) > threshold,
       errored_eval_index = history$eval_index[e], n_invalid = sum(inv))
}

#' Convert a STORED BATON warm-start result (F0 format: history_combined with stage1/2/3 search
#' rows at R = 3,000 and stage "validation" rows at R = 10,000) into the spec history and a
#' re-screen table. eval_index = position among the search rows in history order. The stored
#' validation rows are matched to search rows by theta_id. objective_se is not stored for the
#' objective (variance entry NA), so it is supplied by the caller (objective_se argument).
baton_stored_history <- function(res, objective_se = NA_real_) {
  h <- as.data.frame(res$history_combined)
  srch <- h[h$stage != "validation", , drop = FALSE]
  val <- h[h$stage == "validation", , drop = FALSE]
  pn <- names(srch$theta[[1]])
  P <- do.call(rbind, lapply(srch$theta, function(t) as.data.frame(t[pn])))
  hist <- data.frame(eval_index = seq_len(nrow(srch)), P, objective = srch$objective,
                     power = srch$power, type1 = srch$type1, search_feasible = srch$feasible,
                     R = srch$n_rep, theta_id = srch$theta_id, stringsAsFactors = FALSE)
  m <- match(val$theta_id, hist$theta_id)
  if (anyNA(m)) stop("validation row with no matching search row")
  if (anyDuplicated(hist$theta_id[hist$search_feasible])) stop("duplicate search-feasible theta_id: matching ambiguous")
  rs <- data.frame(eval_index = hist$eval_index[m], objective = val$objective,
                   power = vapply(val$metrics, function(x) x$power, 0),
                   type1 = vapply(val$metrics, function(x) x$type1, 0),
                   objective_se = objective_se, error_flag = FALSE, R = val$n_rep,
                   theta_id = val$theta_id, stringsAsFactors = FALSE)
  list(history = hist, rescreen = rs, param_names = pn,
       stored_best_theta_id = res$diagnostics$validation$best_validated$theta_id,
       stored_best_theta = res$best_theta)
}
