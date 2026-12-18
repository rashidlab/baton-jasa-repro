# search_diagnostics_e2c.R
#
# Search-history diagnostics for the finished E2c comparison on problem P-B
# (Scenario B multi-arm calibration), methods baton, pso, ga, sa, seeds
# 1001-1005. This script reads existing ledgers and run states only. It runs
# no simulation and contacts no cluster.
#
# Usage:
#   Rscript pilot/e2c/search_diagnostics_e2c.R <results_live> \
#     <results_certrecovery> <primary_analysis_dir> <out_dir>
#
# Inputs:
#   <results_live>/<run_id>/{sim_ledger.csv, run_state.rds}
#   <results_certrecovery>/<run_id>/...  used for PB-sa-1004 and PB-pso-1003
#     only (the live copies of these two hold failed attempts).
#   <primary_analysis_dir>/run_policy.csv  certification verdict per policy
#     (final_selection_status), taken as given and not recomputed.
#   <primary_analysis_dir>/summary.csv     P1-k10 yields, used as a check.
#   The selected design per policy is read from run_state.rds$selections
#   (single checkpoint in every E2c run).
#
# Definitions (nominal constraints power >= 0.80 and type1 <= 0.10; loss is
# the ledger column `objective`, lower is better):
#   Rows with purpose == "report" and errored rows (NA objective, power or
#   type1, or error_flag TRUE) are excluded from every metric and counted.
#   Point-feasible: power >= 0.80 and type1 <= 0.10 (point estimates).
#   Clearly infeasible: power + 2*power_se < 0.80 or type1 - 2*type1_se > 0.10.
#   Near-boundary: |power - 0.80| <= 2*power_se or |type1 - 0.10| <= 2*type1_se.
#   Violation magnitude: power shortfall 0.80 - power among power-violating
#     search rows, type1 excess type1 - 0.10 among type1-violating rows.
#   Thirds: the run's search rows in evaluation order, split into the first,
#     middle and last third (row i of n in third ceiling(3 i / n)).
#   Cumulative search replicates: running sum of R over search rows.
#   Rescreen matching: each rescreen row is matched to search rows by exact
#     equality of all theta_* columns; the first matching search row supplies
#     the search-fidelity estimates. A design is "rescreen-feasible" when every
#     rescreen row of that design is point-feasible at R = 10000 (BATON runs
#     carry two rescreen rows per design, its internal re-screen and the
#     harness P1 rescreen).
#   Time to feasibility (a) first point-feasible search row; (b) first search
#     row of a design that is rescreen-feasible in that run's own rescreen set;
#     (c) first search row of the design selected under P1-k10.
#   Progress at spend: best objective among point-feasible search rows with
#     cumulative search replicates <= 25/50/75/100% of the run's own total
#     search replicates, and also at the common absolute marks 25/50/75/100%
#     of 846,000 replicates (the comparator search total).

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4) {
  stop("usage: search_diagnostics_e2c.R <results_live> <results_certrecovery> <primary_analysis_dir> <out_dir>")
}
live_dir <- args[1]
recov_dir <- args[2]
prim_dir <- args[3]
out_dir <- args[4]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

methods <- c("baton", "pso", "ga", "sa")
seeds <- 1001:1005
recovered <- c("PB-sa-1004", "PB-pso-1003")
pow_min <- 0.80
t1_max <- 0.10
theta_cols <- c("theta_total_n", "theta_eff", "theta_fut", "theta_ev",
                "theta_beat", "theta_margin", "theta_hr_margin",
                "theta_prior_strength", "theta_n_intervals")

run_policy <- read.csv(file.path(prim_dir, "run_policy.csv"), stringsAsFactors = FALSE)
summary_prim <- read.csv(file.path(prim_dir, "summary.csv"), stringsAsFactors = FALSE)

# exact key: 17 significant digits round-trips every double, so string
# equality here is exact equality of the theta values
key_of <- function(df) {
  do.call(paste, c(lapply(df[theta_cols], function(v) sprintf("%.17g", as.numeric(v))), sep = "|"))
}
# Same formatting as pilot/R/opt_common.R theta_key (15 significant digits).
key15_of <- function(df) {
  apply(as.matrix(df[theta_cols]), 1, function(r) {
    paste(formatC(r, digits = 15, format = "g"), collapse = "|")
  })
}
first_or_na <- function(x) if (length(x)) x[1] else NA
med_rng <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  sprintf("%s [%s, %s]", signif(median(x), 4), signif(min(x), 4), signif(max(x), 4))
}
best_by <- function(obj, ok, cum, mark) {
  i <- ok & cum <= mark
  if (any(i)) min(obj[i]) else NA_real_
}

per_run <- list()
by_third <- list()
progress <- list()
false_feas <- list()
verif <- list()

for (m in methods) for (sd in seeds) {
  run_id <- sprintf("PB-%s-%d", m, sd)
  src <- if (run_id %in% recovered) recov_dir else live_dir
  led <- read.csv(file.path(src, run_id, "sim_ledger.csv"), stringsAsFactors = FALSE)
  st <- readRDS(file.path(src, run_id, "run_state.rds"))

  is_report <- led$purpose == "report"
  is_err <- is.na(led$objective) | is.na(led$power) | is.na(led$type1) |
    (led$error_flag %in% TRUE)
  n_excl_report <- sum(is_report)
  n_excl_err <- sum(is_err & !is_report)
  use <- led[!is_report & !is_err, ]
  use$feas <- use$power >= pow_min & use$type1 <= t1_max

  srch <- use[use$purpose == "search", ]
  srch <- srch[order(srch$eval_index), ]
  resc <- use[use$purpose == "rescreen", ]
  n_cert <- sum(use$purpose == "cert")
  # cumulative search replicates over all non-report search rows (errored rows
  # still consumed replicates; none exist in the files read here)
  all_srch <- led[led$purpose == "search", ]
  all_srch <- all_srch[order(all_srch$eval_index), ]
  cum_all <- cumsum(all_srch$R)
  srch$cum_rep <- cum_all[match(srch$eval_index, all_srch$eval_index)]
  total_rep <- sum(all_srch$R)

  # M1
  pv <- srch$power < pow_min
  tv <- srch$type1 > t1_max
  anyv <- pv | tv
  clear <- (srch$power + 2 * srch$power_se < pow_min) |
    (srch$type1 - 2 * srch$type1_se > t1_max)
  near <- (abs(srch$power - pow_min) <= 2 * srch$power_se) |
    (abs(srch$type1 - t1_max) <= 2 * srch$type1_se)
  n_s <- nrow(srch)
  third <- ceiling(3 * seq_len(n_s) / n_s)
  for (h in 1:3) {
    i <- third == h
    by_third[[length(by_third) + 1]] <- data.frame(
      run_id = run_id, method = m, seed = sd, third = h, n_search = sum(i),
      first_eval_index = min(srch$eval_index[i]), last_eval_index = max(srch$eval_index[i]),
      cum_rep_end = max(srch$cum_rep[i]),
      share_infeasible = mean(anyv[i]), share_power_violating = mean(pv[i]),
      share_type1_violating = mean(tv[i]), share_clearly_infeasible = mean(clear[i]),
      share_near_boundary = mean(near[i]))
  }

  # rescreen matching
  skey <- key_of(srch)
  rkey <- key_of(resc)
  n_match_all <- vapply(rkey, function(k) sum(skey == k), integer(1))
  midx <- match(rkey, skey)
  unmatched <- resc$row_id[is.na(midx)]
  resc$search_feas <- srch$feas[midx]
  resc$search_eval_index <- srch$eval_index[midx]
  design_keys <- unique(rkey)
  d_search_feas <- srch$feas[match(design_keys, skey)]
  d_resc_feas <- vapply(design_keys, function(k) all(resc$feas[rkey == k]), logical(1))
  d_resc_any_inf <- vapply(design_keys, function(k) any(!resc$feas[rkey == k]), logical(1))

  # M3 (a), (b)
  ia <- first_or_na(which(srch$feas))
  ok_keys <- design_keys[d_resc_feas]
  ib <- first_or_na(which(skey %in% ok_keys))

  # selections and verdicts
  pols <- if (m == "baton") c("P0", "P1-k3", "P1-k10", "P-BATON") else c("P0", "P1-k3", "P1-k10")
  sel_info <- list()
  for (p in pols) {
    s <- st$selections[[paste(p, 1)]]
    rp <- run_policy[run_policy$run_id == run_id & run_policy$policy == p, ]
    if (nrow(rp) != 1) stop("run_policy row count != 1 for ", run_id, " ", p)
    verdict <- rp$final_selection_status
    # exact match first; P-BATON theta is held at full precision in the run
    # state, so it falls back to the 15-digit key used by the harness
    sk <- key_of(setNames(as.data.frame(s$theta), paste0("theta_", names(s$theta))))
    hit <- which(skey == sk)
    how <- "exact"
    if (!length(hit)) {
      hit <- which(key15_of(srch) == s$key)
      how <- if (length(hit)) "key15" else "none"
    }
    sei <- if (length(hit)) srch$eval_index[hit[1]] else NA
    sfeas <- if (length(hit)) srch$feas[hit[1]] else NA
    rr <- if (length(hit)) which(rkey == skey[hit[1]]) else integer(0)
    rfeas <- if (length(rr)) all(resc$feas[rr]) else NA
    false_feas[[length(false_feas) + 1]] <- data.frame(
      run_id = run_id, method = m, seed = sd, policy = p,
      selected_eval_index_state = if (is.null(s$selected_eval_index)) NA else s$selected_eval_index,
      match_method = how, first_search_eval_index = sei,
      first_search_cum_rep = if (length(hit)) srch$cum_rep[hit[1]] else NA,
      n_search_rows_same_theta = length(hit),
      search_point_feasible = sfeas, n_rescreen_rows = length(rr),
      rescreen_point_feasible_all = rfeas, verdict = verdict,
      feasible_search_and_rescreen_not_certified =
        isTRUE(sfeas) && isTRUE(rfeas) && verdict != "certified",
      stringsAsFactors = FALSE)
    sel_info[[p]] <- list(ei = sei, cum = if (length(hit)) srch$cum_rep[hit[1]] else NA,
                          verdict = verdict)
  }

  # progress at spend
  for (f in c(0.25, 0.5, 0.75, 1)) {
    progress[[length(progress) + 1]] <- data.frame(
      run_id = run_id, method = m, seed = sd, scale = "own_total", fraction = f,
      replicate_mark = f * total_rep,
      best_feasible_objective = best_by(srch$objective, srch$feas, srch$cum_rep, f * total_rep))
    progress[[length(progress) + 1]] <- data.frame(
      run_id = run_id, method = m, seed = sd, scale = "common_846000", fraction = f,
      replicate_mark = f * 846000,
      best_feasible_objective = best_by(srch$objective, srch$feas, srch$cum_rep, f * 846000))
  }

  k10 <- sel_info[["P1-k10"]]
  per_run[[length(per_run) + 1]] <- data.frame(
    run_id = run_id, method = m, seed = sd, source = basename(normalizePath(src)),
    n_rows_ledger = nrow(led), n_excluded_report = n_excl_report,
    n_excluded_errored = n_excl_err,
    n_search = n_s, n_rescreen = nrow(resc), n_cert = n_cert,
    total_search_replicates = total_rep,
    share_infeasible = mean(anyv), share_power_violating = mean(pv),
    share_type1_violating = mean(tv), share_clearly_infeasible = mean(clear),
    share_near_boundary = mean(near),
    median_power_shortfall = if (any(pv)) median(pow_min - srch$power[pv]) else NA,
    median_type1_excess = if (any(tv)) median(srch$type1[tv] - t1_max) else NA,
    n_rescreen_unmatched = length(unmatched),
    n_rescreen_multi_match = sum(n_match_all > 1),
    n_rescreen_designs = length(design_keys),
    resc_rows_search_feasible = sum(resc$search_feas, na.rm = TRUE),
    resc_rows_search_feasible_then_infeasible = sum(resc$search_feas & !resc$feas, na.rm = TRUE),
    resc_designs_search_feasible = sum(d_search_feas, na.rm = TRUE),
    resc_designs_search_feasible_then_any_infeasible = sum(d_search_feas & d_resc_any_inf, na.rm = TRUE),
    ttf_a_eval_index = if (is.na(ia)) NA else srch$eval_index[ia],
    ttf_a_search_ordinal = ia,
    ttf_a_cum_rep = if (is.na(ia)) NA else srch$cum_rep[ia],
    ttf_b_eval_index = if (is.na(ib)) NA else srch$eval_index[ib],
    ttf_b_search_ordinal = ib,
    ttf_b_cum_rep = if (is.na(ib)) NA else srch$cum_rep[ib],
    ttf_c_eval_index = k10$ei, ttf_c_cum_rep = k10$cum,
    p1k10_verdict = k10$verdict,
    stringsAsFactors = FALSE)
  verif[[length(verif) + 1]] <- data.frame(
    run_id = run_id, unmatched_rescreen_row_ids = paste(unmatched, collapse = ";"))
}

per_run <- do.call(rbind, per_run)
by_third <- do.call(rbind, by_third)
progress <- do.call(rbind, progress)
false_feas <- do.call(rbind, false_feas)
verif <- do.call(rbind, verif)

# per-method summaries: median [min, max] over the 5 seeds
num_cols <- names(per_run)[vapply(per_run, is.numeric, logical(1))]
num_cols <- setdiff(num_cols, "seed")
per_method <- do.call(rbind, lapply(methods, function(m) {
  x <- per_run[per_run$method == m, ]
  out <- data.frame(method = m, n_runs = nrow(x), stringsAsFactors = FALSE)
  for (cc in num_cols) out[[cc]] <- med_rng(x[[cc]])
  out$p1k10_certified <- sprintf("%d/%d", sum(x$p1k10_verdict == "certified"), nrow(x))
  out$p1k10_unresolved <- sum(x$p1k10_verdict == "unresolved")
  out$n_runs_ttf_b_none <- sum(is.na(x$ttf_b_eval_index))
  out
}))
third_method <- do.call(rbind, lapply(methods, function(m) do.call(rbind, lapply(1:3, function(h) {
  x <- by_third[by_third$method == m & by_third$third == h, ]
  data.frame(run_id = "ALL", method = m, seed = NA, third = h,
             n_search = med_rng(x$n_search), first_eval_index = NA, last_eval_index = NA,
             cum_rep_end = med_rng(x$cum_rep_end),
             share_infeasible = med_rng(x$share_infeasible),
             share_power_violating = med_rng(x$share_power_violating),
             share_type1_violating = med_rng(x$share_type1_violating),
             share_clearly_infeasible = med_rng(x$share_clearly_infeasible),
             share_near_boundary = med_rng(x$share_near_boundary))
}))))
by_third_out <- rbind(as.data.frame(lapply(by_third, as.character), stringsAsFactors = FALSE),
                      as.data.frame(lapply(third_method, as.character), stringsAsFactors = FALSE))
prog_method <- do.call(rbind, lapply(split(progress, list(progress$method, progress$scale, progress$fraction)),
  function(x) data.frame(run_id = "ALL", method = x$method[1], seed = NA, scale = x$scale[1],
                         fraction = x$fraction[1], replicate_mark = med_rng(x$replicate_mark),
                         best_feasible_objective = med_rng(x$best_feasible_objective),
                         n_runs_no_feasible = sum(is.na(x$best_feasible_objective)))))
progress$n_runs_no_feasible <- NA
progress_out <- rbind(as.data.frame(lapply(progress, as.character), stringsAsFactors = FALSE),
                      as.data.frame(lapply(prog_method, as.character), stringsAsFactors = FALSE))

write.csv(per_run, file.path(out_dir, "per_run.csv"), row.names = FALSE)
write.csv(per_method, file.path(out_dir, "per_method.csv"), row.names = FALSE)
write.csv(by_third_out, file.path(out_dir, "by_third.csv"), row.names = FALSE)
write.csv(progress_out, file.path(out_dir, "progress_at_spend.csv"), row.names = FALSE)
write.csv(false_feas, file.path(out_dir, "false_feasibility.csv"), row.names = FALSE)

# verification by object counting
cat("runs read:", nrow(per_run), "\n")
print(per_run[, c("run_id", "source", "n_search", "n_rescreen", "n_cert",
                  "n_excluded_report", "n_excluded_errored", "n_rescreen_unmatched")])
y <- tapply(per_run$p1k10_verdict == "certified", per_run$method, sum)
u <- tapply(per_run$p1k10_verdict == "unresolved", per_run$method, sum)
ps <- summary_prim[summary_prim$policy == "P1-k10", c("method", "yield", "n_unresolved")]
chk <- data.frame(method = ps$method, prim_yield = ps$yield, prim_unres = ps$n_unresolved,
                  here_yield = sprintf("%d/5", y[ps$method]), here_unres = u[ps$method])
print(chk)
if (any(chk$prim_yield != chk$here_yield | chk$prim_unres != chk$here_unres)) {
  stop("P1-k10 verdict counts disagree with summary.csv")
}
cat("P1-k10 verdict counts agree with summary.csv\n")
