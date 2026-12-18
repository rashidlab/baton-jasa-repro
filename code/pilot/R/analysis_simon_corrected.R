# analysis_simon_corrected.R -- corrected Simon benchmark tables from the completed pilot (2026-10-19).
#
# Read-only on the pilot store; does not source or modify analysis.R. Corrects two flaws of analysis.R:
#  (1) Checkpoint-labeling artifact: analysis.R `status` is "certified" if ANY checkpoint's design was ever
#      certified, while `final_exact_feasible` reads the FINAL checkpoint's design. Here, for every
#      (run, policy), certification status, exact feasibility and exact E0[N] are all read from the SAME
#      design: the one selected at the final checkpoint.
#  (2) Exact mode (P-SIM-X): the cost axis is the evaluation count (manifest 4.2/4.4: no replicates exist),
#      not replicates plus tuning offsets. Tuning is reported separately (tuning_separate.csv).
# Accounting (PI amendment 2026-10-19): primary = target-problem spend (search + re-screen + certification);
# comparator tuning offsets are reported separately and never folded in.
#
# Usage: Rscript pilot/R/analysis_simon_corrected.R [results_dir] [out_dir] [simon_optimum_csv]
# Run from the repository root; defaults are repository-relative.

args <- commandArgs(TRUE)
RES <- if (length(args) >= 1) args[1] else "pilot/results"
OUT <- if (length(args) >= 2) args[2] else "docs/reviews/jasa_round1/pilot-simon-corrected"
OPT_CSV <- if (length(args) >= 3) args[3] else "results/validation/multiscenario_simon_summary.csv"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

SCEN <- c(3L, 6L, 11L)
METHODS <- c("baton", "cbo", "pso", "ga", "sa", "random")
PRIMARY_POLICY <- c(exact = "P0", MC = "P1-k10")   # as in the scientific summary
REC_TOL <- 0.01                                    # recovery: exact E0[N] within 0.01 of the optimum
BOOT_B <- 2000L; BOOT_SEED <- 20261019L
FEAS_TOL <- 1e-9

opt <- read.csv(OPT_CSV, stringsAsFactors = FALSE)
opt <- opt[opt$scenario_id %in% SCEN, ]
rownames(opt) <- as.character(opt$scenario_id)

runs <- list.dirs(RES, full.names = FALSE, recursive = FALSE)
runs <- runs[grepl("^L[23]-[a-z]+-(X|MC)[0-9]+-100[1-5]$", runs)]
runs <- runs[file.exists(file.path(RES, runs, "run_state.rds")) & file.exists(file.path(RES, runs, "charge_ledger.csv"))]
stopifnot(length(runs) == 180)   # 6 methods x 3 scenarios x 5 seeds x 2 modes

one_run <- function(r) {
  st <- readRDS(file.path(RES, r, "run_state.rds"))
  m <- st$meta; nck <- length(st$checkpoints$positions)
  mode <- if (grepl("^L2-", r)) "exact" else "MC"
  scen <- as.integer(sub(".*-(X|MC)([0-9]+)-.*", "\\2", r))
  cd <- read.csv(file.path(RES, r, "charge_ledger.csv"), stringsAsFactors = FALSE, colClasses = c(sim_rows = "character"))
  sl <- read.csv(file.path(RES, r, "sim_ledger.csv"), stringsAsFactors = FALSE)
  n_search <- sum(sl$purpose == "search")
  o <- opt[as.character(scen), ]
  out <- list()
  for (p in unique(cd$policy)) {
    x <- cd[cd$policy == p, , drop = FALSE]
    tune <- sum(x$replicates[x$item == "tuning_offset"])
    rr <- x$sim_rows[x$item == "rescreen"]
    n_rescreen <- length(unique(unlist(strsplit(rr[nzchar(rr)], ";", fixed = TRUE))))  # this policy only
    target <- sum(x$replicates[x$item %in% c("search", "rescreen", "cert")])
    s <- st$selections[[paste(p, nck)]]
    sel <- !is.null(s) && !is.null(s$key)
    ce <- if (sel) st$certs[[s$key]] else NULL
    status <- if (!sel) "none selected" else if (is.null(ce)) "not computed" else ce$status
    ex <- NULL
    if (!is.null(ce)) ex <- if (mode == "exact") ce$exact else ce$exact_score$exact
    exact_obj <- if (is.null(ex)) NA_real_ else as.numeric(ex$objective)
    exact_feas <- if (is.null(ex)) NA else (as.numeric(ex$type1) <= o$alpha + FEAS_TOL && as.numeric(ex$power) >= 1 - o$beta - FEAS_TOL)
    if (mode == "MC" && !is.null(ce$exact_score)) {
      # cross-check the recomputed feasibility against the harness's own flag
      if (!identical(isTRUE(exact_feas), isTRUE(ce$exact_score$exact_feasible)))
        warning(r, " ", p, ": recomputed exact feasibility differs from exact_score$exact_feasible")
    }
    # ever-certified (analysis.R's `status`), for the artifact diagnosis only
    ever <- FALSE
    for (ci in seq_len(nck)) {
      s2 <- st$selections[[paste(p, ci)]]
      if (!is.null(s2$key) && identical(st$certs[[s2$key]]$status, "certified")) { ever <- TRUE; break }
    }
    out[[length(out) + 1]] <- data.frame(
      run_id = r, mode = mode, scenario = scen, method = m$method, seed = m$seed, policy = p,
      final_status = status, certified = identical(status, "certified"),
      exact_feasible = exact_feas, exact_E0N = exact_obj, simon_E0N = o$simon_EN_null,
      ratio = exact_obj / o$simon_EN_null,
      recovered = !is.na(exact_obj) && isTRUE(exact_feas) && abs(exact_obj - o$simon_EN_null) < REC_TOL,
      false_cert = identical(status, "certified") && identical(exact_feas, FALSE),
      ever_certified_any_checkpoint = ever,
      search_evals = n_search, rescreen_evals = n_rescreen,
      target_replicates = target, tuning_offset_replicates = tune,
      stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

rl <- do.call(rbind, lapply(runs, one_run))
rl <- rl[order(rl$mode, rl$scenario, rl$method, rl$policy, rl$seed), ]
write.csv(rl, file.path(OUT, "simon_run_level.csv"), row.names = FALSE)

# ---- cell summaries ---------------------------------------------------------------------------------
boot_se <- function(f, n) {   # f(idx) -> statistic; resample the seeds within the cell
  set.seed(BOOT_SEED)
  v <- vapply(seq_len(BOOT_B), function(b) f(sample.int(n, n, replace = TRUE)), 0)
  if (all(is.na(v))) NA_real_ else stats::sd(v, na.rm = TRUE)
}
rng <- function(v) if (length(v) && any(!is.na(v))) sprintf("%.3f [%.3f, %.3f]", median(v, na.rm = TRUE), min(v, na.rm = TRUE), max(v, na.rm = TRUE)) else "none"

cell <- function(d) {
  n <- nrow(d)
  rat <- d$ratio[d$exact_feasible %in% TRUE]
  data.frame(
    runs = n,
    certified_n = sum(d$certified), certified_yield = mean(d$certified),
    certified_yield_se = boot_se(function(i) mean(d$certified[i]), n),
    exact_feasible_n = sum(d$exact_feasible %in% TRUE), exact_feasible_yield = mean(d$exact_feasible %in% TRUE),
    exact_feasible_yield_se = boot_se(function(i) mean(d$exact_feasible[i] %in% TRUE), n),
    false_cert_n = sum(d$false_cert),
    ratio_median = if (length(rat)) median(rat) else NA, ratio_min = if (length(rat)) min(rat) else NA,
    ratio_max = if (length(rat)) max(rat) else NA, ratio_mean = if (length(rat)) mean(rat) else NA,
    ratio_mean_se = boot_se(function(i) { r <- d$ratio[i][d$exact_feasible[i] %in% TRUE]; if (length(r)) mean(r) else NA }, n),
    ratio_median_se = boot_se(function(i) { r <- d$ratio[i][d$exact_feasible[i] %in% TRUE]; if (length(r)) median(r) else NA }, n),
    recovered_n = sum(d$recovered), recovered_rate = mean(d$recovered),
    recovered_rate_se = boot_se(function(i) mean(d$recovered[i]), n),
    search_evals_median = median(d$search_evals), search_evals_min = min(d$search_evals), search_evals_max = max(d$search_evals),
    rescreen_evals_median = median(d$rescreen_evals),
    target_replicates_median = median(d$target_replicates), target_replicates_min = min(d$target_replicates),
    target_replicates_max = max(d$target_replicates),
    tuning_offset_replicates = max(d$tuning_offset_replicates),
    ever_certified_but_final_not_n = sum(d$ever_certified_any_checkpoint & !d$certified),
    stringsAsFactors = FALSE)
}
keys <- unique(rl[, c("mode", "scenario", "method", "policy")])
cells <- do.call(rbind, lapply(seq_len(nrow(keys)), function(i) {
  k <- keys[i, ]
  d <- rl[rl$mode == k$mode & rl$scenario == k$scenario & rl$method == k$method & rl$policy == k$policy, ]
  cbind(k, cell(d))
}))
cells$method <- factor(cells$method, METHODS)
cells <- cells[order(cells$mode, cells$policy, cells$scenario, cells$method), ]
cells$method <- as.character(cells$method)
write.csv(cells, file.path(OUT, "simon_cells_all_policies.csv"), row.names = FALSE)

prim <- cells[cells$policy == PRIMARY_POLICY[cells$mode], ]
write.csv(prim, file.path(OUT, "simon_primary_cells.csv"), row.names = FALSE)

# ---- tuning separate -------------------------------------------------------------------------------
tun <- unique(rl[rl$policy == PRIMARY_POLICY[rl$mode], c("mode", "method", "scenario", "tuning_offset_replicates")])
tun <- tun[order(tun$mode, tun$method, tun$scenario), ]
write.csv(tun, file.path(OUT, "tuning_separate.csv"), row.names = FALSE)

# ---- method totals (15 runs per method, mode, primary policy) --------------------------------------
pooled <- do.call(rbind, lapply(c("exact", "MC"), function(md) do.call(rbind, lapply(METHODS, function(me) {
  d <- rl[rl$mode == md & rl$method == me & rl$policy == PRIMARY_POLICY[md], ]
  cbind(data.frame(mode = md, method = me, policy = PRIMARY_POLICY[md]), cell(d))
}))))
write.csv(pooled, file.path(OUT, "simon_pooled_by_method.csv"), row.names = FALSE)

# ---- manuscript row group: exact mode, 500 evaluations --------------------------------------------
ex <- rl[rl$mode == "exact" & rl$policy == "P0", ]
rg <- do.call(rbind, lapply(METHODS, function(me) {
  d <- ex[ex$method == me, ]
  f <- d[d$exact_feasible %in% TRUE, ]
  per <- vapply(SCEN, function(s) rng(f$ratio[f$scenario == s]), "")
  data.frame(method = me,
    feasible_yield = sprintf("%d/%d", sum(d$exact_feasible %in% TRUE), nrow(d)),
    E0N_ratio_median_range_pooled = rng(f$ratio),
    E0N_ratio_scen3 = per[1], E0N_ratio_scen6 = per[2], E0N_ratio_scen11 = per[3],
    optimum_recovered = sprintf("%d/%d", sum(d$recovered), nrow(d)),
    evaluations_median_range = sprintf("%g [%g, %g]", median(d$search_evals), min(d$search_evals), max(d$search_evals)),
    stringsAsFactors = FALSE)
}))
write.csv(rg, file.path(OUT, "simon_manuscript_rowgroup.csv"), row.names = FALSE)

# ---- label-artifact accounting (MC mode, all policies, final vs ever certified) ---------------------
mc <- rl[rl$mode == "MC" & rl$policy %in% c("P0", "P1-k3", "P1-k10"), ]
art <- do.call(rbind, lapply(METHODS, function(me) {
  d <- mc[mc$method == me, ]
  data.frame(method = me, run_policy_rows = nrow(d),
    analysis_R_status_certified = sum(d$ever_certified_any_checkpoint),
    final_design_certified = sum(d$certified),
    analysis_R_certified_but_final_exactly_infeasible = sum(d$ever_certified_any_checkpoint & d$exact_feasible %in% FALSE),
    final_design_certified_but_exactly_infeasible = sum(d$false_cert))
}))
write.csv(art, file.path(OUT, "label_artifact_accounting.csv"), row.names = FALSE)

# ---- verification against the scientific summary --------------------------------------------------
summ_rec <- c(baton = 6, cbo = 4, pso = 2, ga = 0, sa = 0, random = 1)
summ_med <- list(baton = c(1.045, 1.000, 1.035), cbo = c(1.050, 1.110, 1.026), pso = c(1.045, 1.111, 1.026),
                 ga = c(1.045, 1.164, 1.044), sa = c(1.084, 1.306, 1.074), random = c(1.104, 1.253, 1.072))
ver <- do.call(rbind, lapply(METHODS, function(me) {
  pc <- prim[prim$mode == "exact" & prim$method == me, ]; pc <- pc[match(SCEN, pc$scenario), ]
  data.frame(method = me, summary_recoveries = summ_rec[[me]], corrected_recoveries = sum(pc$recovered_n),
    summary_median_ratios = paste(summ_med[[me]], collapse = "/"),
    corrected_median_ratios = paste(sprintf("%.3f", pc$ratio_median), collapse = "/"),
    max_abs_diff_median = max(abs(pc$ratio_median - summ_med[[me]])),
    corrected_feasible = sum(pc$exact_feasible_n), corrected_false_cert_exact = sum(pc$false_cert_n))
}))
write.csv(ver, file.path(OUT, "verification_vs_summary.csv"), row.names = FALSE)

message("runs: ", length(runs), "; run-policy rows: ", nrow(rl), "; outputs in ", OUT)
print(rg, row.names = FALSE); print(ver, row.names = FALSE); print(art, row.names = FALSE)
