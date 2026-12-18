# analysis.R -- prespecified analysis of the pilot (manifest 4.2 Steps 1-2, 4.4, 4.5, Sections 6, 11,
# 12; coordinator build brief ruling 4). Reads only run states, simulation ledgers and charge ledgers.
#
# Order is enforced in code: analysis_cost_ordering() reads the charge-ledger cost columns ONLY and
# writes cost_ordering.csv (with a timestamp and the sha256 of every charge ledger it read) BEFORE
# analysis_quality() opens any run state's selections or certifications.
# No superiority language: comparisons are phrased by the manifest 4.2 Step 2 reading rules.

`%||%` <- function(x, y) if (is.null(x)) y else x
AN_POLICIES <- c("P0", "P1-k3", "P1-k10", "P-BATON")
AN_PRIMARY <- "P1-k10"
AN_COMPARATORS <- c("cbo", "pso", "random", "ga", "sa", "grid")
AN_BOOT_B <- 2000L
AN_BOOT_SEED <- 20261018L

an_stamp <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
an_sha <- function(f) digest::digest(file = f, algo = "sha256")

#' Runs to analyse: directories under results_dir with a run state and a charge ledger whose id
#' matches `pattern` (production: P-SA search runs and Simon line runs; never TUNE/HOLD/CERT ids).
an_runs <- function(results_dir, pattern = "^(PSA-(baton|cbo|pso|random|grid)-100[1-5]|L[234]-[a-z]+-(X|MC)[0-9]+-100[1-5])$") {
  d <- list.dirs(results_dir, full.names = FALSE, recursive = FALSE)
  d <- d[grepl(pattern, d)]
  d[file.exists(file.path(results_dir, d, "charge_ledger.csv")) & file.exists(file.path(results_dir, d, "run_state.rds"))]
}

an_group <- function(run_id) {
  if (grepl("^PSA-", run_id)) "P-SA" else if (grepl("^L4-", run_id)) "SIM-MC-EXT" else
    if (grepl("^L2-", run_id)) "P-SIM-X" else if (grepl("^L3-", run_id)) "P-SIM-MC" else "smoke"
}

# ---------------------------------------------------------------------------------------------
# Step 1: cost ordering from the charge ledgers only
# ---------------------------------------------------------------------------------------------

an_read_charges <- function(results_dir, run_id) {
  utils::read.csv(file.path(results_dir, run_id, "charge_ledger.csv"), stringsAsFactors = FALSE,
                  colClasses = c(sim_rows = "character"))
}

#' Final charged cost per (run, policy) with the category breakdown, from the charge ledger.
#' Method and problem come from the run id (production) or the ledger's run_id column; no state read.
an_cost_table <- function(results_dir, runs, method_of, problem_of) {
  out <- list()
  for (r in runs) {
    cd <- an_read_charges(results_dir, r)
    for (p in unique(cd$policy)) {
      x <- cd[cd$policy == p, , drop = FALSE]
      v <- vapply(c("search", "rescreen", "cert", "tuning_offset", "report"), function(it) sum(x$replicates[x$item == it]), 0)
      tot <- sum(x$replicates)
      if (!isTRUE(all.equal(tot, max(x$cum_cost)))) stop(r, " ", p, ": charged sum != final cum_cost")
      out[[length(out) + 1]] <- data.frame(run_id = r, method = method_of(r), problem = problem_of(r), group = an_group(r),
        policy = p, n_checkpoints = max(x$checkpoint), search = v[["search"]], selection = v[["rescreen"]],
        certification = v[["cert"]], tuning_offset = v[["tuning_offset"]], report = v[["report"]],
        total_workflow = tot, charge_sha256 = an_sha(file.path(results_dir, r, "charge_ledger.csv")),
        stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, out)
}

#' Manifest 4.2 Step 1: per problem and policy, method A versus BATON over the runs of each:
#' "A costs more" if min C_A > max C_BATON; "A costs less" if max C_A < min C_BATON; else "overlapping".
an_cost_ordering <- function(ct) {
  out <- list()
  for (pb in unique(ct$problem)) for (p in unique(ct$policy[ct$problem == pb])) {
    b <- ct$total_workflow[ct$problem == pb & ct$policy == p & ct$method == "baton"]
    for (m in setdiff(unique(ct$method[ct$problem == pb & ct$policy == p]), "baton")) {
      a <- ct$total_workflow[ct$problem == pb & ct$policy == p & ct$method == m]
      ord <- if (!length(b) || !length(a)) "no BATON runs at this policy" else
        if (min(a) > max(b)) "A costs more" else if (max(a) < min(b)) "A costs less" else "overlapping"
      out[[length(out) + 1]] <- data.frame(problem = pb, policy = p, method = m, n_A = length(a), n_BATON = length(b),
        C_A_min = if (length(a)) min(a) else NA, C_A_max = if (length(a)) max(a) else NA,
        C_BATON_min = if (length(b)) min(b) else NA, C_BATON_max = if (length(b)) max(b) else NA,
        ordering = ord, stringsAsFactors = FALSE)
    }
  }
  if (length(out)) do.call(rbind, out) else data.frame()
}

# ---------------------------------------------------------------------------------------------
# Quality (read after the cost ordering is on disk)
# ---------------------------------------------------------------------------------------------

an_cert_value <- function(ce) {
  if (is.null(ce)) return(list(status = "not computed", objective = NA, se = NA, exact_feasible = NA, false_cert = NA))
  if (identical(ce$exact %||% NULL, NULL) && is.null(ce$objective)) return(list(status = ce$status, objective = NA, se = NA, exact_feasible = NA, false_cert = NA))
  if (!is.null(ce$exact) && is.null(ce$objective)) {   # exact mode certification
    return(list(status = ce$status, objective = as.numeric(ce$exact$objective), se = 0,
                exact_feasible = identical(ce$status, "certified"), false_cert = FALSE))
  }
  list(status = ce$status, objective = as.numeric(ce$objective %||% NA), se = as.numeric(ce$objective_se %||% NA),
       exact_feasible = if (is.null(ce$exact_score)) NA else isTRUE(ce$exact_score$exact_feasible),
       false_cert = if (is.null(ce$exact_score)) NA else isTRUE(ce$exact_score$false_certification),
       exact_objective = if (is.null(ce$exact_score)) NA else as.numeric(ce$exact_score$exact$objective))
}

#' One row per (run, policy): certification status, certified objective with MCSE, actual cost,
#' cost to first certified design, rank-1 false-feasible, stop reason, errors, total_n <= 32 share.
an_run_policy <- function(results_dir, run_id, ct) {
  st <- readRDS(file.path(results_dir, run_id, "run_state.rds"))
  cd <- an_read_charges(results_dir, run_id)
  d <- utils::read.csv(file.path(results_dir, run_id, "sim_ledger.csv"), stringsAsFactors = FALSE)
  m <- st$meta; nck <- length(st$checkpoints$positions)
  hist <- st$history
  frac32 <- if ("total_n" %in% names(hist)) mean(hist$total_n <= 32) else NA
  stop_reason <- st$search$stop_reason %||% NA
  if (identical(m$method, "baton") && !is.null(st$baton$result$early_exit))
    stop_reason <- sprintf("baton_internal (early_exit %s%s)", st$baton$result$early_exit,
                           if (!is.null(st$baton$result$early_exit_reason)) paste0(": ", st$baton$result$early_exit_reason) else "")
  # rank-1 false-feasible at re-screen: the best R = 3,000 search-feasible design fails nominal at R = 10,000
  r1 <- NA
  s10 <- st$selections[[paste("P1-k10", nck)]]
  if (!is.null(s10$table) && nrow(s10$table)) {
    t1 <- s10$table[s10$table$rank_r3000 == 1, , drop = FALSE]
    if (nrow(t1)) r1 <- !isTRUE(t1$nominal_feasible[1])
  }
  search_rows <- d[d$purpose == "search", , drop = FALSE]
  out <- list()
  for (p in intersect(AN_POLICIES, unique(cd$policy))) {
    best <- NA; best_se <- NA; first_cost <- NA; final <- NULL
    for (ci in seq_len(nck)) {
      s <- st$selections[[paste(p, ci)]]
      if (is.null(s) || is.null(s$key)) next
      cv <- an_cert_value(st$certs[[s$key]])
      if (ci == nck) final <- cv
      if (identical(cv$status, "certified")) {
        if (is.na(first_cost)) first_cost <- max(cd$cum_cost[cd$policy == p & cd$checkpoint <= ci])
        if (is.na(best) || cv$objective < best) { best <- cv$objective; best_se <- cv$se }
      }
    }
    fs <- if (is.null(st$selections[[paste(p, nck)]]$key)) "none selected" else (final$status %||% "not computed")
    run_status <- if (!is.na(best)) "certified" else if (fs %in% c("unresolved")) "unresolved" else
      if (fs %in% c("not certified")) "not certified" else fs
    cr <- ct[ct$run_id == run_id & ct$policy == p, , drop = FALSE]
    out[[length(out) + 1]] <- data.frame(run_id = run_id, group = an_group(run_id), problem = m$problem, method = m$method,
      seed = m$seed, policy = p, n_checkpoints = nck, status = run_status, final_selection_status = fs,
      certified_objective = best, certified_objective_mcse = best_se,
      final_exact_feasible = final$exact_feasible %||% NA, final_false_certification = final$false_cert %||% NA,
      final_exact_objective = final$exact_objective %||% NA,
      total_workflow = cr$total_workflow, search = cr$search, selection = cr$selection, certification = cr$certification,
      tuning_offset = cr$tuning_offset, report = cr$report,
      cost_to_first_certified = first_cost, rank1_false_feasible_rescreen = r1,
      stop_reason = stop_reason, n_search_evals = nrow(search_rows), n_evals_budget = m$n_evals %||% NA,
      n_evals_expected = st$search$lattice_size %||% m$n_evals %||% NA,
      search_replicates = sum(as.numeric(search_rows$R)),
      n_errored = st$error_rate$n_errored %||% NA, n_invalid = st$error_rate$n_invalid %||% NA,
      defect = isTRUE(st$defect), ledger_ok = isTRUE(st$checks$ledger$ok),
      frac_total_n_le_32 = frac32, config_id = m$config_id %||% NA, tuning_offset_meta = m$tuning_offset %||% 0,
      stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

an_boot_se <- function(a, b, f = mean) {
  if (length(a) < 2 || length(b) < 2) return(NA_real_)
  set.seed(AN_BOOT_SEED)
  v <- replicate(AN_BOOT_B, f(sample(a, replace = TRUE)) - f(sample(b, replace = TRUE)))
  stats::sd(v)
}
an_boot_ci <- function(a, b) {   # yields (0/1 per run)
  if (!length(a) || !length(b)) return(c(NA_real_, NA_real_))
  set.seed(AN_BOOT_SEED)
  v <- replicate(AN_BOOT_B, mean(sample(a, replace = TRUE)) - mean(sample(b, replace = TRUE)))
  unname(stats::quantile(v, c(0.025, 0.975)))
}

#' Comparisons of each method with BATON at each policy (manifest 4.2 Step 2, Section 11 MC test).
an_compare <- function(rp, ord) {
  out <- list()
  for (pb in unique(rp$problem)) for (p in unique(rp$policy[rp$problem == pb])) {
    B <- rp[rp$problem == pb & rp$policy == p & rp$method == "baton", , drop = FALSE]
    for (m in setdiff(unique(rp$method[rp$problem == pb & rp$policy == p]), "baton")) {
      A <- rp[rp$problem == pb & rp$policy == p & rp$method == m, , drop = FALSE]
      ya <- as.numeric(A$status == "certified"); yb <- as.numeric(B$status == "certified")
      oa <- A$certified_objective[A$status == "certified"]; ob <- B$certified_objective[B$status == "certified"]
      sa <- A$certified_objective_mcse[A$status == "certified"]; sb <- B$certified_objective_mcse[B$status == "certified"]
      dobj <- if (length(oa) && length(ob)) mean(oa) - mean(ob) else NA
      mcse <- if (length(oa) && length(ob)) sqrt(sum(sa^2, na.rm = TRUE) / length(sa)^2 + sum(sb^2, na.rm = TRUE) / length(sb)^2) else NA
      bse <- an_boot_se(oa, ob)
      ci <- an_boot_ci(ya, yb)
      obj_noise <- if (is.na(dobj)) NA else isTRUE(abs(dobj) <= 2 * mcse) || isTRUE(abs(dobj) <= 2 * bse)
      yld_noise <- if (anyNA(ci)) NA else (ci[1] <= 0 && ci[2] >= 0)
      o <- ord$ordering[ord$problem == pb & ord$policy == p & ord$method == m]
      o <- if (length(o)) o else "not ordered"
      out[[length(out) + 1]] <- data.frame(problem = pb, policy = p, method = m, n_A = nrow(A), n_BATON = nrow(B),
        yield_A = sum(ya), yield_BATON = sum(yb), yield_diff_ci_lo = ci[1], yield_diff_ci_hi = ci[2],
        mean_obj_A = if (length(oa)) mean(oa) else NA, mean_obj_BATON = if (length(ob)) mean(ob) else NA,
        diff_obj = dobj, pooled_mcse = mcse, seed_boot_se = bse, obj_within_noise = obj_noise,
        yield_within_noise = yld_noise, cost_ordering = o,
        reading = an_reading(o, dobj, obj_noise, sum(ya), sum(yb), yld_noise), stringsAsFactors = FALSE)
    }
  }
  if (length(out)) do.call(rbind, out) else data.frame()
}

#' Manifest 4.2 Step 2 reading rule (objective: smaller is better). Text only from the manifest.
an_reading <- function(ordering, dobj, noise, ya, yb, ynoise) {
  q <- if (is.na(dobj)) {
    if (isTRUE(ynoise) || is.na(ynoise)) "no detectable difference (no certified objective pair; yield within seed noise or not estimable)"
    else if (ya > yb) "A better (yield)" else "BATON better (yield)"
  } else if (isTRUE(noise)) "no detectable difference" else if (dobj < 0) "A better" else "BATON better"
  if (grepl("^no detectable", q)) return(q)
  switch(ordering,
    "A costs more" = if (startsWith(q, "A better")) "better at higher cost (A); not cost-matched superiority" else "BATON at least as good at lower cost: a BATON cost-and-quality advantage",
    "A costs less" = if (startsWith(q, "A better")) "A at least as good at lower cost: an A cost-and-quality advantage" else "BATON better at higher cost",
    "overlapping" = paste0(q, " in the per-run (C, objective) scatter; no cost-efficiency claim in either direction"),
    paste0(q, "; cost ordering not available"))
}

an_summary <- function(rp) {
  g <- split(rp, list(rp$problem, rp$method, rp$policy), drop = TRUE)
  do.call(rbind, lapply(g, function(x) {
    ok <- x$status == "certified"
    q <- function(v) if (length(v)) sprintf("%.4g [%.4g, %.4g]", stats::median(v), min(v), max(v)) else "none"
    data.frame(problem = x$problem[1], method = x$method[1], policy = x$policy[1], n_runs = nrow(x),
      yield = sprintf("%d/%d", sum(ok), nrow(x)), n_unresolved = sum(x$status == "unresolved"),
      certified_objective_median_range = q(x$certified_objective[ok]),
      cost_median_range = q(x$total_workflow), cost_at_certified_median_range = q(x$total_workflow[ok]),
      first_certified_cost_median_range = q(x$cost_to_first_certified[!is.na(x$cost_to_first_certified)]),
      rank1_false_feasible = sprintf("%d/%d", sum(x$rank1_false_feasible_rescreen %in% TRUE), sum(!is.na(x$rank1_false_feasible_rescreen))),
      errored = sum(x$n_errored, na.rm = TRUE), invalid = sum(x$n_invalid, na.rm = TRUE),
      frac_total_n_le_32 = if (all(is.na(x$frac_total_n_le_32))) NA else round(mean(x$frac_total_n_le_32, na.rm = TRUE), 3),
      stringsAsFactors = FALSE)
  }))
}

#' Manifest Section 11 classification of every unfavorable result (first class that fires).
an_classify <- function(rp, cmp) {
  defect_runs <- function(pb, ms) {
    x <- rp[rp$problem == pb & rp$method %in% ms, , drop = FALSE]
    bad <- x$defect | !x$ledger_ok | (x$n_errored > 0.02 * pmax(1, x$n_search_evals)) |
      (!x$method %in% "baton" & !is.na(x$n_evals_budget) &
         x$n_search_evals != (if ("n_evals_expected" %in% names(x)) x$n_evals_expected else x$n_evals_budget))
    unique(x$run_id[bad %in% TRUE])
  }
  out <- list()
  add <- function(item, pb, ms, unres, noise, evidence) {
    dr <- defect_runs(pb, ms)
    cls <- if (length(dr)) "Software defect" else if (isTRUE(noise) || unres) "Monte Carlo uncertainty" else
      "Optimizer behaviour or Genuine finding (trajectory review required; not decided by script)"
    out[[length(out) + 1]] <<- data.frame(item = item, problem = pb, class = cls,
      evidence = if (length(dr)) paste("invariant/acceptance failure in", paste(dr, collapse = ",")) else evidence,
      stringsAsFactors = FALSE)
  }
  for (i in seq_len(nrow(cmp))) {
    c <- cmp[i, ]
    if (grepl("^no detectable", c$reading)) next
    unres <- any(rp$status[rp$problem == c$problem & rp$policy == c$policy & rp$method %in% c("baton", c$method)] == "unresolved")
    add(sprintf("%s vs BATON at %s: %s", c$method, c$policy, c$reading), c$problem, c(c$method, "baton"), unres,
        c$obj_within_noise, sprintf("diff %.4g, pooled MCSE %.3g, seed-bootstrap SE %.3g, yield %d vs %d",
                                    c$diff_obj, c$pooled_mcse, c$seed_boot_se, c$yield_A, c$yield_BATON))
  }
  for (k in split(rp, list(rp$problem, rp$method, rp$policy), drop = TRUE)) {
    if (k$policy[1] != AN_PRIMARY && !(k$policy[1] == "P0" && all(k$group == "P-SIM-X"))) next
    if (all(k$status == "certified")) next
    add(sprintf("%s at %s: %d of %d runs certified", k$method[1], k$policy[1], sum(k$status == "certified"), nrow(k)),
        k$problem[1], k$method[1], any(k$status == "unresolved"), FALSE,
        paste0("statuses: ", paste(k$status, collapse = ", ")))
  }
  if (length(out)) do.call(rbind, out) else data.frame(item = character(0), problem = character(0), class = character(0), evidence = character(0))
}

an_simon_optimum <- function(repo_root) {
  f <- file.path(repo_root, "results", "validation", "multiscenario_simon_summary.csv")
  if (!file.exists(f)) return(NULL)
  s <- utils::read.csv(f, stringsAsFactors = FALSE)
  stats::setNames(s$simon_EN_null, s$scenario_id)
}

#' Section 12 gates (A, A', B1, B2, C, D) filled from the numbers; E, F n/a.
an_gates <- function(rp, cmp, repo_root) {
  g <- list()
  row <- function(pkg, evidence, verdict) g[[length(g) + 1]] <<- data.frame(package = pkg, evidence = evidence, verdict = verdict, stringsAsFactors = FALSE)
  psa <- cmp[cmp$problem == "P-SA" & cmp$policy == AN_PRIMARY, , drop = FALSE]
  if (nrow(psa)) {
    ev <- paste(sprintf("%s: yield %d vs BATON %d, objective diff %s (2 x boot SE %s), %s", psa$method, psa$yield_A, psa$yield_BATON,
                        format(signif(psa$diff_obj, 4)), format(signif(2 * psa$seed_boot_se, 3)), psa$reading), collapse = "; ")
    expand <- any(abs(psa$yield_A - psa$yield_BATON) >= 2 | (!is.na(psa$diff_obj) & !is.na(psa$seed_boot_se) & abs(psa$diff_obj) > 2 * psa$seed_boot_se))
    cb <- cmp[cmp$problem == "P-SA" & cmp$method == "cbo", , drop = FALSE]
    stopx <- nrow(cb) && all(grepl("^no detectable", cb$reading))
    row("A. Optimizer comparison", ev, if (expand) "Expand criterion met (recommendation to the PI; check no open software-defect class)" else
      if (stopx) "Stop expansion: cBO matches BATON within noise at every policy" else "Investigate")
  } else row("A. Optimizer comparison", "no P-SA comparison yet", "not evaluable")
  pol <- rp[rp$problem == "P-SA" | rp$group == "P-SIM-MC", , drop = FALSE]
  if (nrow(pol)) {
    eff <- do.call(rbind, lapply(split(pol, list(pol$problem, pol$method), drop = TRUE), function(x) {
      y <- function(p) sum(x$status[x$policy == p] == "certified")
      data.frame(problem = x$problem[1], method = x$method[1], P0 = y("P0"), P1k3 = y("P1-k3"), P1k10 = y("P1-k10"))
    }))
    ev <- paste(sprintf("%s %s: P0 %d, P1-k3 %d, P1-k10 %d", eff$problem, eff$method, eff$P0, eff$P1k3, eff$P1k10), collapse = "; ")
    d <- pmax(abs(eff$P1k10 - eff$P0), abs(eff$P1k3 - eff$P0))
    sg <- sign(eff$P1k10 - eff$P0)
    row("A'. Selection policy", ev, if (any(d >= 2)) "Expand criterion met: the re-screen carries the effect" else
      if (length(unique(sg[sg != 0])) > 1) "Investigate: policy effect differs in sign across methods" else
      if (all(d == 0)) "Stop expansion: policies agree in certified yield (selected designs compared in the run table)" else "Investigate")
  }
  r1 <- rp[rp$policy == AN_PRIMARY & !is.na(rp$rank1_false_feasible_rescreen), , drop = FALSE]
  if (nrow(r1)) {
    rt <- tapply(r1$rank1_false_feasible_rescreen, r1$method, mean)
    ev <- paste(sprintf("%s %.3f (n %d)", names(rt), rt, as.integer(table(r1$method)[names(rt)])), collapse = "; ")
    bc <- rt[intersect(c("baton", "cbo"), names(rt))]
    row("B1. Pruning", ev, if (any(bc >= 0.05) && length(unique(round(rt, 6))) > 1) "Expand criterion met" else
      if (all(rt < 0.02)) "Stop expansion" else "Investigate (compare with the 15/272 estimate by binomial error)")
  }
  b2 <- rp[rp$problem == "P-SA" & rp$policy == AN_PRIMARY & rp$status == "certified" & rp$method %in% c("baton", "cbo"), , drop = FALSE]
  if (nrow(b2)) {
    sds <- tapply(b2$certified_objective, b2$method, stats::sd)
    row("B2. Initialization robustness", paste(sprintf("%s seed SD %.4g", names(sds), sds), collapse = "; "),
        "needs the Table 3 adjacent-philosophy gap (not in the pilot outputs): coordinator compares SD with half that gap")
  }
  opt <- an_simon_optimum(repo_root)
  sb <- rp[rp$method == "baton" & rp$group %in% c("P-SIM-X", "P-SIM-MC") & rp$policy %in% c("P0", "P-BATON", AN_PRIMARY), , drop = FALSE]
  if (nrow(sb) && !is.null(opt)) {
    sb$scenario <- as.integer(sub(".*-", "", sb$problem))
    sb$exact_obj <- ifelse(sb$group == "P-SIM-X", sb$certified_objective, sb$final_exact_objective)
    sb$ratio <- sb$exact_obj / opt[as.character(sb$scenario)]
    ms <- do.call(rbind, lapply(split(sb, list(sb$group, sb$policy), drop = TRUE), function(x) data.frame(group = x$group[1], policy = x$policy[1],
      mean_ratio = mean(x$ratio, na.rm = TRUE), recovered = length(unique(x$scenario[abs(x$ratio - 1) < 1e-9 & !is.na(x$ratio)])))))
    ev <- paste(sprintf("%s %s: mean E0[N] ratio %.4f, exact recovery in %d of 3 scenarios", ms$group, ms$policy, ms$mean_ratio, ms$recovered), collapse = "; ")
    row("C. Discreteness at small N", paste0(ev, " (optimum: stored ph2simon EN0, results/validation/multiscenario_simon_summary.csv)"),
        if (any(ms$mean_ratio > 1.03 | ms$recovered <= 1, na.rm = TRUE)) "Expand criterion met (new labeled variant on held-out Simon scenarios)" else
        if (all(ms$mean_ratio <= 1.01, na.rm = TRUE)) "Stop expansion: limitation sentence only" else "Investigate")
  }
  bd <- rp[rp$problem == "P-SA" & rp$method == "baton" & rp$policy == AN_PRIMARY, , drop = FALSE]
  if (nrow(bd)) row("D. Failure and convergence table", sprintf("BATON P-SA P1-k10: %d of %d certified; stop reasons: %s",
                    sum(bd$status == "certified"), nrow(bd), paste(unique(bd$stop_reason), collapse = " | ")),
                    if (sum(bd$status == "certified") < nrow(bd)) "Expand criterion met: a BATON pilot seed is not certified" else
                    if (length(unique(bd$stop_reason)) == 1) "Stop expansion: 5 of 5 certified, consistent stops" else "Investigate: stop reasons vary")
  row("E. Dominance definition", "writing task", "n/a")
  row("F. Exposition", "writing task", "n/a")
  do.call(rbind, g)
}

an_md_table <- function(df, digits = 4) {
  if (is.null(df) || !nrow(df)) return("(none)")
  f <- function(v) if (is.numeric(v)) ifelse(is.na(v), "NA", formatC(signif(v, digits), format = "fg", flag = "")) else ifelse(is.na(v), "NA", as.character(v))
  c(paste0("| ", paste(names(df), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(as.data.frame(lapply(df, f), stringsAsFactors = FALSE), 1, function(r) paste0("| ", paste(trimws(r), collapse = " | "), " |")))
}

#' Full analysis. Returns the list of tables; writes CSVs to out_dir and the markdown report.
analysis_run <- function(results_dir, state_dir, out_md, out_dir, stage = "1", runs = NULL,
                         repo_root = normalizePath(file.path(results_dir, "..", ".."), mustWork = FALSE),
                         label = "production") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  runs <- runs %||% an_runs(results_dir)
  if (!length(runs)) stop("no runs to analyse in ", results_dir)
  # Labels only (method, problem) from the run state's meta; no selection or certification is read here.
  meta <- lapply(runs, function(r) readRDS(file.path(results_dir, r, "run_state.rds"))$meta[c("method", "problem")])
  names(meta) <- runs
  meth <- function(r) meta[[r]]$method
  prob <- function(r) if (an_group(r) == "SIM-MC-EXT") sub("^P-SIM-MC-", "SIM-MC-EXT-", meta[[r]]$problem) else meta[[r]]$problem
  # Step 1: cost ordering from ledger cost columns ONLY, written before any quality outcome is read.
  ct <- an_cost_table(results_dir, runs, meth, prob)
  ord <- an_cost_ordering(ct)
  t_ord <- an_stamp()
  utils::write.csv(ct, file.path(out_dir, "cost_table.csv"), row.names = FALSE)
  utils::write.csv(cbind(ord, written_at = rep(t_ord, nrow(ord))), file.path(out_dir, "cost_ordering.csv"), row.names = FALSE)
  writeLines(c(paste("cost ordering written", t_ord, "before any quality outcome was read"),
               paste(ct$run_id, ct$policy, ct$charge_sha256)), file.path(out_dir, "cost_ordering.provenance.txt"))
  # Quality
  rp <- do.call(rbind, lapply(runs, an_run_policy, results_dir = results_dir, ct = ct))
  rp$problem <- ct$problem[match(paste(rp$run_id, rp$policy), paste(ct$run_id, ct$policy))]
  summ <- an_summary(rp)
  cmp <- an_compare(rp, ord)
  cls <- an_classify(rp, cmp)
  gates <- an_gates(rp, cmp, repo_root)
  rj <- function(f) if (file.exists(file.path(state_dir, f))) jsonlite::fromJSON(file.path(state_dir, f)) else NULL
  bm <- rj("B_match_PSA.json"); tc <- rj("tuning_choice.json"); tcs <- rj("tuning_choice_simon.json")
  # Fixed-budget readout (4.4): comparators on P-SA and Simon MC, from the ledger
  fb <- rp[rp$policy %in% c("P0", "P1-k3", "P1-k10") & rp$group %in% c("P-SA", "P-SIM-MC", "smoke"), c("run_id", "problem", "method", "policy",
          "n_search_evals", "n_evals_budget", "search_replicates", "selection", "status", "certified_objective"), drop = FALSE]
  if (nrow(fb) && !is.null(bm)) {
    fb$S_match <- ifelse(fb$problem == "P-SA", bm$S_match, NA)
    fb$B_match <- ifelse(fb$problem == "P-SA", bm$B_match, NA)
    fb$search_plus_rescreen_le_B_match <- ifelse(fb$method != "baton" & fb$problem == "P-SA", fb$search_replicates + fb$selection <= bm$B_match, NA)
    fb$P0_gap_to_B_match <- ifelse(fb$policy == "P0" & fb$problem == "P-SA", bm$B_match - fb$search_replicates, NA)
  }
  # Allowed-budget readout (4.5): BATON at its configured P-SA cap; SIM-MC-EXT table
  ab <- rp[rp$method == "baton" & rp$problem == "P-SA" & rp$policy == "P-BATON", c("run_id", "search", "selection", "report"), drop = FALSE]
  if (nrow(ab)) { ab$realized <- ab$search + ab$selection; ab$cap <- 2.2e6; ab$fraction_of_cap <- ab$realized / ab$cap }
  ext <- rp[rp$group == "SIM-MC-EXT", , drop = FALSE]
  utils::write.csv(rp, file.path(out_dir, "run_policy.csv"), row.names = FALSE)
  utils::write.csv(summ, file.path(out_dir, "summary.csv"), row.names = FALSE)
  utils::write.csv(cmp, file.path(out_dir, "comparisons.csv"), row.names = FALSE)
  utils::write.csv(cls, file.path(out_dir, "classification.csv"), row.names = FALSE)
  utils::write.csv(gates, file.path(out_dir, "gates.csv"), row.names = FALSE)
  utils::write.csv(fb, file.path(out_dir, "fixed_budget.csv"), row.names = FALSE)
  utils::write.csv(ab, file.path(out_dir, "allowed_budget.csv"), row.names = FALSE)
  # Markdown
  L <- c(sprintf("# Pilot results (%s, analysis stage %s, %s)", label, stage, an_stamp()), "",
    "Generated by `pilot/R/analysis.R` from run states, simulation ledgers and charge ledgers only. No value is typed.",
    "Prespecified reading rules (manifest 4.2 Step 2) only; no superiority language. Disclosures, stated in every pilot report:",
    "comparator tuning allowance is smaller than BATON's development tuning and the asymmetry favors BATON (manifest 8.2);",
    "equal seed labels are a common seeding policy, not common random numbers (eleventh ruling); P-SA has one end-of-search",
    "checkpoint, so anytime behavior is studied on Simon MC only; certification is pointwise one-sided 95% (level i), with",
    "shared seeds 9001-9005 making certification errors correlated across designs; BATON's frozen R = 10,000 reporting call is",
    "inside `total_workflow` as `report`; P-SIM-MC BATON is a standardized-benchmark condition, not the submitted Simon configuration.", "",
    sprintf("Runs analysed: %d (%s).", length(runs), paste(names(table(vapply(runs, an_group, ""))), table(vapply(runs, an_group, "")), sep = " ", collapse = ", ")), "")
  if (!is.null(bm)) L <- c(L, sprintf("B_match(P-SA) = %s, n_match = %s, S_match = %s, unspent remainder %s (argmax %s).",
                                      format(bm$B_match, big.mark = ","), bm$n_match, format(bm$S_match, big.mark = ","), bm$unspent_remainder, bm$argmax_run), "")
  if (!is.null(tc)) L <- c(L, sprintf("Tuning choice (frozen before evaluation runs): %s.", paste(names(tc$methods), vapply(tc$methods, function(x) as.character(x$chosen), ""), collapse = ", ")))
  if (!is.null(tcs)) L <- c(L, sprintf("GA/SA tuning choice: %s.", paste(names(tcs$methods), vapply(tcs$methods, function(x) as.character(x$chosen), ""), collapse = ", ")))
  L <- c(L, "", "## Step 1: cost ordering (charge-ledger cost columns only; written before any quality outcome)", "",
         sprintf("Written %s; provenance (sha256 of every charge ledger) in `cost_ordering.provenance.txt`.", t_ord), "", an_md_table(ord), "",
         "## Per run and policy (all seeds; P1-k10 primary)", "",
         an_md_table(rp[, c("run_id", "policy", "status", "certified_objective", "certified_objective_mcse", "total_workflow", "search", "selection",
                            "certification", "tuning_offset", "report", "cost_to_first_certified", "rank1_false_feasible_rescreen",
                            "stop_reason", "n_errored", "n_invalid", "frac_total_n_le_32")]), "",
         "## Summary per method and policy", "", an_md_table(summ), "",
         "## Comparisons with BATON (manifest 4.2 Step 2 reading rules)", "", an_md_table(cmp), "",
         "## Fixed-budget readout (manifest 4.4; secondary, not pooled with the primary axis)", "", an_md_table(fb), "",
         "## Allowed-budget readout (manifest 4.5; secondary)", "", an_md_table(ab), "",
         if (nrow(ext)) c("SIM-MC-EXT (own table):", "", an_md_table(an_summary(ext)), "") else "SIM-MC-EXT: not run yet.", "",
         "## Section 11 classification of unfavorable results", "", an_md_table(cls), "",
         "## Section 12 gate table", "", an_md_table(gates), "")
  dir.create(dirname(out_md), recursive = TRUE, showWarnings = FALSE)
  writeLines(L, out_md)
  invisible(list(cost = ct, ordering = ord, run_policy = rp, summary = summ, comparisons = cmp, classification = cls,
                 gates = gates, fixed_budget = fb, allowed_budget = ab, ordering_written = t_ord))
}
