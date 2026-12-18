# tuning.R -- comparator tuning on P-TUNE-SIM (manifest Section 8 rule 2; frozen tuning_grids.yml;
# brief ruling 1(c)). The selection rule is the YAML's, verbatim:
#   "min over configs of median_{seeds 8001-8003} certified-by-exact E0[N]; ties -> lower simplicity rank"
#   "A seed whose run certifies no design contributes +Inf to the median."
# Per tuning run the value is read from the design the primary policy (P1-k10) selected at the run's
# final checkpoint: its exact E0[N] if its EXACT operating characteristics meet the nominal
# constraints (certification by exact OCs, the P-TUNE-SIM truth), else +Inf; a run with no selected
# design, or whose selected design has no exact score, is +Inf (brief: "a run with no
# exactly-feasible design counts as +Inf").
# Nothing here edits tuning_grids.yml; it is read and its FROZEN status asserted.

TUNING_POLICY <- "P1-k10"

# E2 GA and SA tuning (manifest Section 4): GA from the frozen `ga` grid of tuning_grids.yml, SA from
# the frozen `sa_sann` grid of tuning_grids_ext.yml. Each entry: c(grid file, key).
TUNING_EXT_GRIDS <- list(ga = c("tuning_grids.yml", "ga"), sa = c("tuning_grids_ext.yml", "sa_sann"))

tuning_grid <- function(root = PILOT_ROOT, method, grid = NULL) {
  file <- if (is.null(grid)) "tuning_grids.yml" else grid[[1]]
  key <- if (is.null(grid)) method else grid[[2]]
  g <- yaml::read_yaml(file.path(root, "config", file))
  if (!grepl("^FROZEN", g$status)) stop(file, " is not FROZEN")
  ent <- g[[key]]
  if (is.null(ent)) stop("no tuning grid for ", method, " (", file, ":", key, ")")
  list(ids = vapply(ent, `[[`, "", "id"), simplicity = vapply(ent, function(e) as.numeric(e$simplicity), 0),
       seeds = as.integer(unlist(g$tuning_seeds)), problem = g$tuning_problem, rule = g$selection_rule)
}

tuning_run_id <- function(method, config_id, seed) sprintf("TUNE-%s-%s-%d", method, config_id, as.integer(seed))

#' Value of one finished tuning run (reads only its run state).
tuning_run_value <- function(state, policy = TUNING_POLICY) {
  cps <- state$checkpoints$positions
  if (is.null(cps)) return(list(value = Inf, reason = "no checkpoints"))
  s <- state$selections[[paste(policy, length(cps))]]
  if (is.null(s) || is.null(s$key)) return(list(value = Inf, reason = "no design selected"))
  ce <- state$certs[[s$key]]
  if (is.null(ce)) return(list(value = Inf, reason = "selected design not certified in the run"))
  ex <- ce$exact_score
  if (is.null(ex)) {
    if (identical(ce$status, "certified") && !is.null(ce$exact)) return(list(value = as.numeric(ce$exact$objective), reason = "exact mode certified"))
    return(list(value = Inf, reason = "no exact score"))
  }
  if (!isTRUE(ex$exact_feasible)) return(list(value = Inf, reason = "selected design exactly infeasible"))
  list(value = as.numeric(ex$exact$objective), reason = sprintf("exactly feasible (MC certification: %s)", ce$status))
}

#' Apply the frozen rule to a table with columns config_id, simplicity, seed, value.
#' Returns the chosen config id and the per-config summary (median, n_inf, rank).
tuning_select <- function(tab) {
  need <- c("config_id", "simplicity", "seed", "value")
  if (length(setdiff(need, names(tab)))) stop("tuning table needs ", paste(need, collapse = ", "))
  if (anyNA(tab$value)) stop("tuning value NA (use Inf for a run without an exactly feasible design)")
  cfg <- unique(tab$config_id)
  summ <- do.call(rbind, lapply(cfg, function(c) {
    x <- tab[tab$config_id == c, , drop = FALSE]
    if (length(unique(x$simplicity)) != 1) stop("config ", c, " has more than one simplicity rank")
    data.frame(config_id = c, simplicity = x$simplicity[1], n_seeds = nrow(x),
               median = stats::median(x$value), n_inf = sum(is.infinite(x$value)), stringsAsFactors = FALSE)
  }))
  if (length(unique(summ$n_seeds)) != 1) stop("configs have unequal numbers of tuning seeds")
  if (anyDuplicated(summ$simplicity)) stop("duplicate simplicity ranks")
  best <- min(summ$median)
  tied <- summ[summ$median == best, , drop = FALSE]      # exact equality (Inf == Inf ties too)
  chosen <- tied$config_id[which.min(tied$simplicity)]
  summ$chosen <- summ$config_id == chosen
  summ <- summ[order(summ$median, summ$simplicity), , drop = FALSE]
  list(chosen = chosen, best_median = best, n_tied = nrow(tied), all_inf = is.infinite(best), summary = summ)
}

#' Collect the tuning table for one method from finished runs in results_dir.
tuning_collect <- function(results_dir, method, root = PILOT_ROOT, seeds = NULL, grid = NULL) {
  g <- tuning_grid(root, method, grid)
  seeds <- seeds %||% g$seeds
  rows <- list()
  for (i in seq_along(g$ids)) for (s in seeds) {
    rid <- tuning_run_id(method, g$ids[i], s)
    f <- file.path(results_dir, rid, "run_state.rds")
    if (!file.exists(f)) stop("tuning run missing: ", rid)
    st <- readRDS(f)
    if (!identical(st$meta$config_id, g$ids[i]) || !identical(as.integer(st$meta$seed), as.integer(s)) ||
        !identical(st$meta$method, method)) stop("tuning run ", rid, " meta does not match its id")
    v <- tuning_run_value(st)
    rows[[length(rows) + 1]] <- data.frame(method = method, config_id = g$ids[i], simplicity = g$simplicity[i],
                                           seed = s, run_id = rid, value = v$value, reason = v$reason,
                                           n_evals = st$meta$n_evals, problem = st$meta$problem,
                                           stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

#' Choose for several methods and write the JSON record (before any evaluation run).
tuning_choose_write <- function(results_dir, methods, out_json, n_evals, root = PILOT_ROOT, seeds = NULL,
                                extra = list(), grids = NULL) {
  rules <- unique(vapply(methods, function(m) tuning_grid(root, m, grids[[m]])$rule, ""))
  if (length(rules) != 1) stop("the grids of ", paste(methods, collapse = ", "), " state different selection rules")
  out <- list(rule = rules, policy_read = TUNING_POLICY,
              value_definition = "exact E0[N] of the final-checkpoint P1-k10 selection if its exact OCs meet nominal, else +Inf",
              n_evals = n_evals, timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), methods = list())
  for (m in methods) {
    tab <- tuning_collect(results_dir, m, root, seeds, grids[[m]])
    if (any(tab$n_evals != n_evals)) stop("tuning runs of ", m, " were not run at n_evals = ", n_evals)
    sel <- tuning_select(tab)
    out$methods[[m]] <- list(chosen = sel$chosen, best_median = if (is.finite(sel$best_median)) sel$best_median else "Inf",
                             n_tied = sel$n_tied, all_inf = sel$all_inf,
                             summary = lapply(split(sel$summary, seq_len(nrow(sel$summary))), function(r) {
                               r <- as.list(r); r$median <- if (is.finite(r$median)) r$median else "Inf"; r }),
                             runs = lapply(split(tab, seq_len(nrow(tab))), function(r) {
                               r <- as.list(r); r$value <- if (is.finite(r$value)) r$value else "Inf"; r }))
  }
  out <- c(out, extra)
  if (file.exists(out_json)) stop(out_json, " exists; the tuning choice is written once and never revised")
  writeLines(jsonlite::toJSON(out, auto_unbox = TRUE, pretty = TRUE, digits = NA), out_json)
  invisible(out)
}

#' E2 (manifest Section 4): choose GA and SA on P-TUNE-SIM and write tuning_choice_ext.json. Asserts the
#' extension grid's tuning problem, seeds and n_evals (111) before choosing; written once.
tuning_choose_write_ext <- function(results_dir, out_json, n_evals = 111L, root = PILOT_ROOT) {
  gx <- yaml::read_yaml(file.path(root, "config", "tuning_grids_ext.yml"))
  if (!grepl("^FROZEN", gx$status)) stop("tuning_grids_ext.yml is not FROZEN")
  if (!identical(gx$tuning_problem, "P-TUNE-SIM") || !identical(as.integer(unlist(gx$tuning_seeds)), 8001:8003) ||
      !identical(as.integer(gx$n_evals), as.integer(n_evals))) stop("tuning_grids_ext.yml tuning problem/seeds/n_evals differ")
  for (m in names(TUNING_EXT_GRIDS)) {
    g <- tuning_grid(root, m, TUNING_EXT_GRIDS[[m]])
    if (length(g$ids) != 8L) stop(m, " grid has ", length(g$ids), " configurations, manifest 8")
  }
  tuning_choose_write(results_dir, names(TUNING_EXT_GRIDS), out_json, n_evals, root, seeds = 8001:8003,
                      grids = TUNING_EXT_GRIDS,
                      extra = list(grid_sources = lapply(TUNING_EXT_GRIDS, function(x) paste(x, collapse = ":")),
                                   manifest = "docs/reviews/jasa_round1/e2-scenB-manifest.md Section 4"))
}
