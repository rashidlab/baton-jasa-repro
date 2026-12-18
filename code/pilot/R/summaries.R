# summaries.R -- cost accounting tables (harness-build-spec Section 6, PI ruling 2026-10-18).
#
# Every run's cost is broken into five categories of replicates plus their sum:
#   search         ledger purpose "search" (initial design, iterations; BATON: every evaluation
#                  its own run made at its search fidelities)
#   selection      ledger purpose "rescreen": harness re-screens (P1-k3, P1-k10), BATON's in-run
#                  R = 10,000 gate, and F0's post-search verification wrapper call (seed + 10000;
#                  classified by call site at any R, coordinator ruling 2026-10-18)
#   certification  ledger purpose "cert" (5 x R_cert per distinct certified design)
#   tuning_offset  the method's tuning replicates / 5 evaluation runs (0 for BATON; 0 in smoke)
#   report         ledger purpose "report": BATON's frozen capture_percentiles_direct() call on F0's
#                  non-early-exit path (R = verify R), detected from F0's return
#   total_workflow the sum. total_workflow drives the primary axis (manifest 4.2); the breakdown is
#                  carried beside it.
#
# Two views:
#   run_cost_breakdown(run_id)   what the run SPENT (simulation ledger; compute; what the guard's
#                                run record reconciles against)
#   curve_cost_breakdown(run_id) what each (run, policy) curve is CHARGED (charge ledger; manifest
#                                Section 6: each curve carries its own re-screen and certification)
#   method_cost_table(run_ids)   per (problem, method, policy): median/min/max over runs of each
#                                category of the charged total. A cost table, not a quality
#                                comparison.

COST_CATEGORIES <- c("search", "selection", "certification", "tuning_offset", "report")
PURPOSE_TO_CATEGORY <- c(search = "search", rescreen = "selection", cert = "certification",
                         report = "report")
CHARGE_ITEM_TO_CATEGORY <- c(search = "search", rescreen = "selection", cert = "certification",
                             tuning_offset = "tuning_offset", report = "report")

.read_run_meta <- function(run_id) {
  f <- file.path(PILOT_RESULTS, run_id, "run_state.rds")
  if (!file.exists(f)) return(list(method = NA_character_, problem = NA_character_, tuning_offset = 0))
  s <- readRDS(f)
  list(method = s$meta$method, problem = s$meta$problem, tuning_offset = s$meta$tuning_offset %||% 0)
}

#' Replicates spent by category from a set of simulation-ledger rows (diag/tuning rows excluded:
#' diagnostics are not attributable to a method; tuning runs live in their own run_ids and enter
#' a run only through the tuning offset).
breakdown_from_rows <- function(d, tuning_offset = 0) {
  v <- stats::setNames(numeric(length(COST_CATEGORIES)), COST_CATEGORIES)
  for (p in names(PURPOSE_TO_CATEGORY)) v[PURPOSE_TO_CATEGORY[[p]]] <- v[PURPOSE_TO_CATEGORY[[p]]] + sum(as.numeric(d$R[d$purpose == p]))
  v["tuning_offset"] <- tuning_offset
  c(v, total_workflow = sum(v))
}

run_cost_breakdown <- function(run_id) {
  d <- utils::read.csv(ledger_path(run_id), stringsAsFactors = FALSE)
  m <- .read_run_meta(run_id)
  v <- breakdown_from_rows(d, m$tuning_offset)
  alloc <- tapply(as.numeric(d$alloc_core_s), d$purpose, sum, na.rm = TRUE)
  ga <- function(k) if (k %in% names(alloc)) unname(alloc[[k]]) / 3600 else 0
  data.frame(run_id = run_id, method = m$method, problem = m$problem,
             as.list(v), evaluations_search = sum(d$purpose == "search"),
             alloc_core_h_ledger = sum(as.numeric(d$alloc_core_s), na.rm = TRUE) / 3600,
             alloc_core_h_search = ga("search"), alloc_core_h_selection = ga("rescreen"),
             alloc_core_h_certification = ga("cert"),
             stringsAsFactors = FALSE, check.names = FALSE, row.names = NULL)
}

#' Charged cost per (run, policy, checkpoint), cumulative, by category. One row per checkpoint
#' (checkpoint 0 = tuning offset at spend 0). total_workflow = the curve's cum_cost (asserted).
curve_cost_breakdown <- function(run_id) {
  f <- charge_path(run_id)
  if (!file.exists(f)) stop("no charge ledger for ", run_id)
  cd <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = c(sim_rows = "character"))
  m <- .read_run_meta(run_id)
  out <- list()
  for (pol in unique(cd$policy)) {
    x <- cd[cd$policy == pol, , drop = FALSE]
    for (cp in sort(unique(x$checkpoint))) {
      y <- x[x$checkpoint <= cp, , drop = FALSE]
      v <- stats::setNames(numeric(length(COST_CATEGORIES)), COST_CATEGORIES)
      for (it in names(CHARGE_ITEM_TO_CATEGORY)) {
        k <- CHARGE_ITEM_TO_CATEGORY[[it]]; v[k] <- v[k] + sum(y$replicates[y$item == it])
      }
      tot <- sum(v)
      if (!isTRUE(all.equal(tot, max(y$cum_cost)))) stop("curve ", pol, " checkpoint ", cp, ": breakdown sum ", tot,
                                                          " != cum_cost ", max(y$cum_cost))
      # Evaluations axis (Simon exact mode, where no replicates exist): search rows charged so far.
      ev <- length(unique(unlist(lapply(y$sim_rows[y$item == "search"], function(z) strsplit(z, ";")[[1]]))))
      out[[length(out) + 1]] <- data.frame(run_id = run_id, method = m$method, problem = m$problem,
                                           policy = pol, checkpoint = cp, as.list(v), total_workflow = tot,
                                           search_evaluations_charged = ev,
                                           stringsAsFactors = FALSE, check.names = FALSE)
    }
  }
  do.call(rbind, out)
}

#' Final (last checkpoint) charged breakdown per curve.
curve_final_breakdown <- function(run_id) {
  cb <- curve_cost_breakdown(run_id)
  do.call(rbind, lapply(split(cb, cb$policy), function(x) x[which.max(x$checkpoint), , drop = FALSE]))
}

#' Per (problem, method, policy) cost table over runs: n, and for each category and total_workflow
#' the median, min and max of the final charged value. Cost only.
method_cost_table <- function(run_ids) {
  fb <- do.call(rbind, lapply(run_ids, curve_final_breakdown))
  cols <- c(COST_CATEGORIES, "total_workflow")
  grp <- split(fb, list(fb$problem, fb$method, fb$policy), drop = TRUE)
  do.call(rbind, lapply(grp, function(x) {
    s <- unlist(lapply(cols, function(k) stats::setNames(c(stats::median(x[[k]]), min(x[[k]]), max(x[[k]])),
                                                          paste0(k, c("_median", "_min", "_max")))))
    data.frame(problem = x$problem[1], method = x$method[1], policy = x$policy[1], n_runs = nrow(x),
               as.list(s), stringsAsFactors = FALSE, check.names = FALSE, row.names = NULL)
  }))
}

#' Per-run table (spent) over several runs.
run_cost_table <- function(run_ids) do.call(rbind, lapply(run_ids, run_cost_breakdown))
