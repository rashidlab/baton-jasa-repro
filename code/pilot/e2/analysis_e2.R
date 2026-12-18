# analysis_e2.R -- E2 analysis configuration (e2-scenB-manifest.md Section 8; PI rulings 2026-10-19
# Sections 14 and 15). Analysis only: reads run states, simulation ledgers, charge ledgers and
# run_records; never writes into a results tree.
#
# PRIMARY = the prespecified analysis, unchanged in method: the shared pilot/R/analysis.R functions
# (an_cost_table, an_cost_ordering, an_run_policy, an_summary, an_compare, an_classify) applied to an
# explicit E2 run list. This file only fixes the CONFIGURATION that analysis.R's pilot defaults got
# wrong for E2 (an_runs() pattern excluded PB-*, an_group() labelled them "smoke"):
#   1. run set = an explicit allow-list from the frozen manifest (Sections 3 and 6: five methods x search
#      seeds 1001-1005), never a name pattern; everything else in the results root is reported as excluded;
#   2. certification source = the live run directory, except where an explicit override names the
#      recovery root (PB-sa-1003, ruling Sections 12-15); the failed live record is never read for status;
#   3. "certified" requires validate_cert.R PASS (fail-closed) AND harness status "certified"; a run whose
#      certification is invalid or missing is "uncertified (infrastructure)", distinct from not certified
#      and unresolved, and is left out of yield numerators and denominators (reported, never dropped);
#   4. allow-listed runs that are not complete are reported as pending, not dropped;
#   5. policies P0, P1-k3, P1-k10, P-BATON are kept separate (analysis.R does this per policy).
# pilot/R/analysis.R is sourced, not edited, so the pilot analysis is unaffected.
#
# SUPPLEMENTARY (ruling Section 15: labelled, used only where the shared randomness supports it):
#   S1. shared-randomness check on the certification rows (seed effect common to designs);
#   S2. certification-noise MCSE of each method-vs-BATON objective difference computed from per-seed
#       differences (common certification seeds 9001-9005), beside analysis.R's independence formula.
#   No search-seed pairing: search seeds label independent runs (see the report), so none is done.

`%||%` <- function(x, y) if (is.null(x)) y else x

.e2_here <- function() {
  if (nzchar(Sys.getenv("PILOT_ROOT"))) return(file.path(Sys.getenv("PILOT_ROOT"), "e2"))
  for (fr in rev(sys.frames())) if (!is.null(fr$ofile)) return(dirname(normalizePath(fr$ofile)))
  a <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
  if (!is.na(a)) dirname(normalizePath(a)) else stop("cannot locate pilot/e2")
}
E2_PILOT_ROOT <- normalizePath(file.path(.e2_here(), ".."))
source(file.path(E2_PILOT_ROOT, "R", "analysis.R"))
source(file.path(E2_PILOT_ROOT, "R", "validate_cert.R"))

# --- Frozen configuration (e2-scenB-manifest.md, frozen at 002003a7) ------------------------------
E2_PROBLEM <- "P-B"
E2_METHODS <- c("baton", "cbo", "pso", "ga", "sa")          # Section 3
E2_SEARCH_SEEDS <- 1001:1005                                 # Section 6
E2_CERT_SEEDS <- 9001:9005                                   # Sections 6, 7
E2_CERT_R <- 10000L                                          # Section 7 (R per certification seed)
E2_GROUP <- "E2-PB"
# Section 3 x Section 6, written out (allow-list, not a pattern). A test checks it equals the product.
E2_RUNS <- data.frame(
  run_id = c("PB-baton-1001", "PB-baton-1002", "PB-baton-1003", "PB-baton-1004", "PB-baton-1005",
             "PB-cbo-1001", "PB-cbo-1002", "PB-cbo-1003", "PB-cbo-1004", "PB-cbo-1005",
             "PB-pso-1001", "PB-pso-1002", "PB-pso-1003", "PB-pso-1004", "PB-pso-1005",
             "PB-ga-1001", "PB-ga-1002", "PB-ga-1003", "PB-ga-1004", "PB-ga-1005",
             "PB-sa-1001", "PB-sa-1002", "PB-sa-1003", "PB-sa-1004", "PB-sa-1005"),
  method = rep(E2_METHODS, each = 5L), seed = rep(E2_SEARCH_SEEDS, 5L), stringsAsFactors = FALSE)
# Section 7: P0, P1-k3, P1-k10 for every method, P-BATON for BATON.
e2_expected_policies <- function(method) if (method == "baton") AN_POLICIES else setdiff(AN_POLICIES, "P-BATON")
# Certification overrides (ruling Sections 12-15). The live record stays on disk and is never counted.
E2_CERT_OVERRIDE <- list(
  "PB-sa-1003" = list(root = "recovery", note = paste(
    "recovered certification, job 5829598 (2026-10-19), validator PASS (job 5830420);",
    "live results/PB-sa-1003 holds the failed CERT 5671570 record (5 errored rows), preserved, not counted")))
# Root of a run's SEARCH record and files: "live" unless an override sets search_root (a search rerun on the
# recovery root; used by E2c only, none in E2).
e2_search_source <- function(r) E2_CERT_OVERRIDE[[r]]$search_root %||% "live"

# --- Resolution: which directory each allow-listed run is read from, and its completion state ------
#' Job record written by the shared university cluster job script, one file per job: `<root>/production/records/<RID>.csv`
#' (header + one row; `write_record`, pilot/cluster/job.sbatch:99-114). For kind `run` (search, and
#' certification with RID CERT-<run>) the status is "killed" at the Slurm time limit (:152), "error" on a
#' non-zero exit (:153), else "complete" with reason "ended under cap" (:154). A job that has not ended has
#' no record. NULL when there is no record.
e2_read_record <- function(root, rid) {
  f <- file.path(root, "production", "records", paste0(rid, ".csv"))
  if (is.na(root) || !file.exists(f)) return(NULL)
  x <- utils::read.csv(f, stringsAsFactors = FALSE)
  if (nrow(x) != 1 || !all(c("status", "reason") %in% names(x))) return(list(status = "unreadable", reason = f))
  list(status = x$status, reason = x$reason)
}

#' Does the run state hold a selected design for at least one policy?
e2_any_selection <- function(dir) {
  st <- tryCatch(readRDS(file.path(dir, "run_state.rds")), error = function(e) NULL)
  if (is.null(st)) return(NA)
  any(vapply(st$selections, function(s) !is.null(s$key), TRUE))
}

#' Completion is read from the job records, never inferred from missing files:
#'   no search record                     -> pending (search running | not started)
#'   search record killed / error         -> search incomplete (time limit or failure): reported, flagged,
#'                                           kept out of comparisons
#'   search record complete, run files missing -> search incomplete (record complete, run files missing)
#'   search complete, no selected design  -> complete (no certifiable design): an unsuccessful run, counted
#'                                           in denominators (no certification is expected)
#'   search complete, design selected:
#'     no CERT record                     -> pending (certification)
#'     CERT record killed / error         -> uncertified (infrastructure)
#'     CERT record complete               -> complete; certification validity is then decided by the
#'                                           fail-closed validator, never by the record status alone.
#' The search record is always the live one; the CERT record comes from the certification source root.
#' roots: named list(live = <results root>, recovery = <results_certrecovery root>).
e2_resolve <- function(roots) {
  out <- lapply(seq_len(nrow(E2_RUNS)), function(i) {
    r <- E2_RUNS$run_id[i]
    ov <- E2_CERT_OVERRIDE[[r]]
    src <- if (is.null(ov)) "live" else ov$root
    root <- roots[[src]] %||% NA_character_
    sroot <- roots[[e2_search_source(r)]] %||% NA_character_   # live unless the override reruns the search (E2c)
    rs <- e2_read_record(sroot, r)
    rc <- e2_read_record(root, paste0("CERT-", r))
    files_ok <- function(dir) all(file.exists(file.path(dir, c("run_state.rds", "charge_ledger.csv", "sim_ledger.csv"))))
    state <- if (is.null(rs)) {
      if (file.exists(file.path(sroot, r, "sim_ledger.csv"))) "pending (search running)" else "pending (not started)"
    } else if (!identical(rs$status, "complete")) {
      sprintf("search incomplete (time limit or failure): record %s, %s", rs$status, rs$reason)
    } else if (!files_ok(file.path(sroot, r))) {
      "search incomplete (record complete, run files missing)"
    } else if (identical(e2_any_selection(file.path(sroot, r)), FALSE)) {
      "complete (no certifiable design)"
    } else if (is.null(rc)) {
      if (is.null(ov)) "pending (certification)" else "uncertified (infrastructure): no CERT record in the override source"
    } else if (!identical(rc$status, "complete")) {
      sprintf("uncertified (infrastructure): CERT record %s, %s", rc$status, rc$reason)
    } else if (is.na(root) || !files_ok(file.path(root, r))) {
      "uncertified (infrastructure): CERT record complete, run files missing in the certification source"
    } else "complete"
    data.frame(run_id = r, method = E2_RUNS$method[i], seed = E2_RUNS$seed[i], source = src,
               root = if (is.na(root)) NA_character_ else normalizePath(root, mustWork = FALSE),
               resolution = state, search_record = rs$status %||% NA_character_, cert_record = rc$status %||% NA_character_,
               override_note = ov$note %||% "", stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}
E2_DONE <- c("complete", "complete (no certifiable design)")   # runs that enter the analysis tables

#' Directories under the live root that are not on the allow-list (reported as excluded).
e2_excluded <- function(live_root) {
  d <- list.dirs(live_root, full.names = FALSE, recursive = FALSE)
  sort(setdiff(d, E2_RUNS$run_id))
}

# --- Certification validity ----------------------------------------------------------------------
#' Fail-closed: validator verdict for the run (its source root), and the selected design key per policy.
e2_cert_validity <- function(res) {
  do.call(rbind, lapply(which(res$resolution == "complete"), function(i) {
    r <- res$run_id[i]
    v <- tryCatch(validate_cert(res$root[i], r, R = E2_CERT_R, seeds = E2_CERT_SEEDS),
                  error = function(e) list(verdict = "FAILED", reasons = paste("unreadable:", conditionMessage(e)),
                                           n_cert_rows = NA, n_designs = NA))
    data.frame(run_id = r, source = res$source[i], validator = v$verdict, n_cert_rows = v$n_cert_rows,
               n_designs = v$n_designs, reasons = paste(v$reasons, collapse = " | "), stringsAsFactors = FALSE)
  }))
}

#' Per-seed certification rows of the design a policy selected (final checkpoint).
e2_cert_rows <- function(root, run_id, policy) {
  st <- readRDS(file.path(root, run_id, "run_state.rds"))
  nck <- length(st$checkpoints$positions)
  s <- st$selections[[paste(policy, nck)]]
  if (is.null(s$key) || is.null(st$certs[[s$key]])) return(NULL)
  d <- utils::read.csv(file.path(root, run_id, "sim_ledger.csv"), stringsAsFactors = FALSE)
  x <- d[d$row_id %in% st$certs[[s$key]]$rows & d$purpose == "cert", c("row_id", "seed", "objective", "power", "type1")]
  x <- x[order(x$seed), , drop = FALSE]
  cbind(run_id = run_id, policy = policy, key = s$key, x, stringsAsFactors = FALSE)
}

# --- Reconciliation against the frozen manifest and the ledgers ----------------------------------
e2_reconcile <- function(res, val, rp, ct, run_records = NULL, bmatch = NULL) {
  L <- list()
  add <- function(item, expected, observed, note = "") L[[length(L) + 1]] <<- data.frame(item = item,
    expected = as.character(expected), observed = as.character(observed),
    match = identical(as.character(expected), as.character(observed)), note = note, stringsAsFactors = FALSE)
  comp_all <- res[res$resolution %in% E2_DONE, , drop = FALSE]          # enter the tables
  comp <- res[res$resolution == "complete", , drop = FALSE]              # carry a certification
  nd <- res$resolution[!res$resolution %in% E2_DONE]
  add("allow-listed runs (manifest 5 methods x 5 seeds)", 25, nrow(res))
  add("runs complete (job records: search complete; certification complete or no certifiable design)", 25, nrow(comp_all),
      paste("not complete:", paste(res$run_id[!res$resolution %in% E2_DONE], nd, sep = " = ", collapse = "; ")))
  for (m in E2_METHODS) add(sprintf("complete runs, %s", m), 5, sum(comp_all$method == m))
  si <- res$run_id[grepl("^search incomplete", res$resolution)]
  add("search incomplete (time limit or failure; FLAG, kept out of comparisons)", "0 runs", sprintf("%d runs", length(si)), paste(si, collapse = ","))
  nc <- res$run_id[res$resolution == "complete (no certifiable design)"]
  add("complete with no certifiable design (informational; unsuccessful in denominators)", sprintf("%d runs", length(nc)),
      sprintf("%d runs", length(nc)), paste(nc, collapse = ","))
  # meta identity
  bad_meta <- character()
  for (i in seq_len(nrow(comp_all))) {
    mm <- readRDS(file.path(comp_all$root[i], comp_all$run_id[i], "run_state.rds"))$meta
    if (!identical(mm$method, comp_all$method[i]) || !identical(mm$problem, E2_PROBLEM) || !isTRUE(mm$seed == comp_all$seed[i]))
      bad_meta <- c(bad_meta, comp_all$run_id[i])
  }
  add("run_state meta (method, problem P-B, search seed) equals the allow-list", "0 mismatches", sprintf("%d mismatches", length(bad_meta)), paste(bad_meta, collapse = ","))
  # policies per run
  exp_rows <- sum(vapply(comp_all$method, function(m) length(e2_expected_policies(m)), 0L))
  add("run-policy rows (3 per comparator run, 4 per BATON run)", exp_rows, nrow(rp))
  pol_bad <- vapply(seq_len(nrow(comp_all)), function(i) !setequal(rp$policy[rp$run_id == comp_all$run_id[i]], e2_expected_policies(comp_all$method[i])), TRUE)
  add("each run carries exactly its manifest policies", "0 runs off", sprintf("%d runs off", sum(pol_bad)), paste(comp_all$run_id[pol_bad], collapse = ","))
  for (p in AN_POLICIES) add(sprintf("run-policy rows at %s", p), sum(vapply(comp_all$method, function(m) p %in% e2_expected_policies(m), TRUE)), sum(rp$policy == p))
  # certification rows and seeds
  add("validator PASS (complete runs)", nrow(comp), sum(val$validator == "PASS"),
      paste(val$run_id[val$validator != "PASS"], collapse = ","))
  ns <- length(E2_CERT_SEEDS)
  add(sprintf("cert rows = %d x distinct selected designs", ns), sum(ns * val$n_designs, na.rm = TRUE), sum(val$n_cert_rows, na.rm = TRUE))
  seeds_bad <- character()
  for (i in seq_len(nrow(comp))) for (p in e2_expected_policies(comp$method[i])) {
    x <- e2_cert_rows(comp$root[i], comp$run_id[i], p)
    if (is.null(x) || !identical(as.integer(x$seed), E2_CERT_SEEDS)) seeds_bad <- c(seeds_bad, paste(comp$run_id[i], p))
  }
  add(sprintf("each (run, policy) certified design has seeds %d-%d once each", min(E2_CERT_SEEDS), max(E2_CERT_SEEDS)), "0 off", sprintf("%d off", length(seeds_bad)), paste(seeds_bad, collapse = ","))
  # charge ledger: one cert item of length(E2_CERT_SEEDS) x E2_CERT_R (E2: 50,000) per policy
  cr_n <- ns * E2_CERT_R
  cert_bad <- ct$run_id[ct$run_id %in% comp$run_id & ct$certification != cr_n]
  add(sprintf("charge ledger: certification = %s per (run, policy)", format(cr_n, big.mark = ",")), "0 off", sprintf("%d off", length(cert_bad)), paste(unique(cert_bad), collapse = ","))
  # search budget and B_match (Section 5)
  if (!is.null(bmatch)) {
    cmpx <- rp[rp$method != "baton", , drop = FALSE]
    off <- unique(cmpx$run_id[cmpx$n_search_evals != bmatch$n_match | cmpx$search_replicates != bmatch$S_match])
    add(sprintf("comparator search evaluations = n_match_B %d (S_match_B %s), tolerance 0", bmatch$n_match, format(bmatch$S_match, big.mark = ",")),
        "0 runs off", sprintf("%d runs off", length(off)), paste(off, collapse = ","))
  }
  # run_records (job level) against the sim ledger
  if (!is.null(run_records)) {
    rr_bad <- character()
    for (i in seq_len(nrow(comp))) {
      r <- comp$run_id[i]
      d <- utils::read.csv(file.path(comp$root[i], r, "sim_ledger.csv"), stringsAsFactors = FALSE)
      rr <- run_records[[comp$source[i]]]
      s <- rr[rr$run_id == r & rr$status == "complete", , drop = FALSE]
      cc <- rr[rr$run_id == paste0("CERT-", r) & rr$status == "complete", , drop = FALSE]
      ss <- e2_search_source(r)
      if (comp$source[i] != ss) s <- run_records[[ss]][run_records[[ss]]$run_id == r & run_records[[ss]]$status == "complete", , drop = FALSE]
      ok <- nrow(s) == 1 && nrow(cc) == 1 &&
        s$rep_search == sum(d$R[d$purpose == "search"]) && s$rep_selection == sum(d$R[d$purpose %in% c("rescreen", "report")]) &&
        cc$rep_certification == sum(d$R[d$purpose == "cert"])
      if (!isTRUE(ok)) rr_bad <- c(rr_bad, r)
    }
    add("run_records (search + CERT job, status complete) replicates = sim ledger search / rescreen / cert", "0 runs off",
        sprintf("%d runs off", length(rr_bad)), paste(rr_bad, collapse = ","))
  }
  do.call(rbind, L)
}

# --- Supplementary S1: is certification randomness shared across designs? -------------------------
#' Two-way additive layout design x certification seed on the per-seed certification values of every
#' distinct validly certified design. Under independent streams the seed main effect is null:
#' F = MS_seed / MS_resid ~ F(4, 4(D - 1)). Also the mean pairwise correlation of the within-design
#' centred seed profiles.
e2_shared_cert_randomness <- function(cr) {
  cr <- cr[!duplicated(paste(cr$run_id, cr$key, cr$seed)), , drop = FALSE]
  cr$design <- paste(cr$run_id, cr$key)
  do.call(rbind, lapply(c("objective", "power", "type1"), function(v) {
    M <- tapply(cr[[v]], list(cr$design, cr$seed), mean)
    D <- nrow(M); J <- ncol(M)
    E <- sweep(M, 1, rowMeans(M))                       # within-design centred
    seff <- colMeans(E)                                 # common seed effect
    resid <- sweep(E, 2, seff)
    ms_seed <- D * sum(seff^2) / (J - 1); ms_res <- sum(resid^2) / ((J - 1) * (D - 1))
    Fv <- ms_seed / ms_res
    C <- stats::cor(t(E)); rbar <- mean(C[upper.tri(C)])
    data.frame(metric = v, n_designs = D, n_seeds = J, F_seed = Fv, df1 = J - 1, df2 = (J - 1) * (D - 1),
               p_seed = stats::pf(Fv, J - 1, (J - 1) * (D - 1), lower.tail = FALSE),
               mean_pairwise_cor = rbar, share_of_within_design_var = sum(D * seff^2) / sum(E^2),
               stringsAsFactors = FALSE)
  }))
}

# --- Supplementary S2: certification-noise MCSE of the objective difference under common seeds -----
#' diff_obj = mean over certified A runs - mean over certified BATON runs = mean_j D_j with
#' D_j = (mean_A y_j - mean_B y_j) at certification seed j. crn_mcse = sd_j(D_j) / sqrt(5) keeps the
#' covariance the common seeds create; indep_mcse_empirical drops it; pooled_mcse is analysis.R:178.
e2_crn_mcse <- function(rp_eval, cr, cmp) {
  out <- list()
  for (i in seq_len(nrow(cmp))) {
    p <- cmp$policy[i]; m <- cmp$method[i]
    ra <- rp_eval$run_id[rp_eval$policy == p & rp_eval$method == m & rp_eval$status == "certified"]
    rb <- rp_eval$run_id[rp_eval$policy == p & rp_eval$method == "baton" & rp_eval$status == "certified"]
    ya <- cr[cr$policy == p & cr$run_id %in% ra, , drop = FALSE]; yb <- cr[cr$policy == p & cr$run_id %in% rb, , drop = FALSE]
    if (!nrow(ya) || !nrow(yb)) { out[[i]] <- data.frame(policy = p, method = m, n_A = length(ra), n_BATON = length(rb),
      diff_obj = NA, diff_from_seeds = NA, crn_mcse = NA, indep_mcse_empirical = NA, pooled_mcse_analysisR = cmp$pooled_mcse[i],
      seed_boot_se_analysisR = cmp$seed_boot_se[i], stringsAsFactors = FALSE); next }
    ma <- tapply(ya$objective, ya$seed, mean); mb <- tapply(yb$objective, yb$seed, mean)
    Dj <- ma[as.character(E2_CERT_SEEDS)] - mb[as.character(E2_CERT_SEEDS)]
    out[[i]] <- data.frame(policy = p, method = m, n_A = length(ra), n_BATON = length(rb), diff_obj = cmp$diff_obj[i],
      diff_from_seeds = mean(Dj), crn_mcse = stats::sd(Dj) / sqrt(length(Dj)),
      indep_mcse_empirical = sqrt(stats::var(ma) / length(ma) + stats::var(mb) / length(mb)),
      pooled_mcse_analysisR = cmp$pooled_mcse[i], seed_boot_se_analysisR = cmp$seed_boot_se[i], stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

#' Status overlay on the prespecified run-policy table. Certified needs validator PASS AND harness
#' "certified" (an_run_policy); validator not PASS -> "uncertified (infrastructure)" (fail-closed, kept
#' out of comparisons); a run with no certifiable design -> "complete (no certifiable design)", which is not
#' "certified" and so counts as unsuccessful in yields (an_summary, an_compare use status == "certified").
e2_overlay_status <- function(rp, nocert) {
  rp$harness_status <- rp$status
  rp$status[rp$run_id %in% nocert] <- "complete (no certifiable design)"
  infra <- !(rp$run_id %in% nocert) & !(rp$validator %in% "PASS")
  rp$status[infra] <- "uncertified (infrastructure)"
  rp$certified_objective[infra | rp$run_id %in% nocert] <- NA
  rp$certified_objective_mcse[infra | rp$run_id %in% nocert] <- NA
  rp
}

# --- Entry point -------------------------------------------------------------------------------------
#' roots: list(live = results root, recovery = results_certrecovery root). state_dir: holds
#' B_match_PB.json (and run_records.csv). Writes CSVs and a markdown report under out_dir only.
analysis_e2_run <- function(roots, state_dir, out_dir, label = "E2 interim dry run (QC only)") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  res <- e2_resolve(roots)
  excl <- e2_excluded(roots$live)
  comp <- res[res$resolution %in% E2_DONE, , drop = FALSE]
  nocert <- res$run_id[res$resolution == "complete (no certifiable design)"]
  if (!nrow(comp)) stop("no complete E2 runs")
  rootof <- stats::setNames(comp$root, comp$run_id)
  meta <- lapply(comp$run_id, function(r) readRDS(file.path(rootof[[r]], r, "run_state.rds"))$meta[c("method", "problem")])
  names(meta) <- comp$run_id
  # Step 1 (prespecified order): cost from the charge ledgers only, written before any quality outcome.
  ct <- do.call(rbind, lapply(comp$run_id, function(r) an_cost_table(dirname(file.path(rootof[[r]], r)), r,
                                                                      function(x) meta[[x]]$method, function(x) meta[[x]]$problem)))
  ct$group <- E2_GROUP
  ord <- an_cost_ordering(ct)
  ct_t <- ct; ct_t$total_workflow <- ct$total_workflow - ct$tuning_offset   # amendment 2026-10-19 Section 1
  ord_t <- an_cost_ordering(ct_t)
  t_ord <- an_stamp()
  utils::write.csv(ct, file.path(out_dir, "cost_table.csv"), row.names = FALSE)
  utils::write.csv(cbind(ord, written_at = rep(t_ord, nrow(ord))), file.path(out_dir, "cost_ordering.csv"), row.names = FALSE)
  utils::write.csv(cbind(ord_t, written_at = rep(t_ord, nrow(ord_t))), file.path(out_dir, "cost_ordering_target_problem.csv"), row.names = FALSE)
  writeLines(c(paste("cost ordering written", t_ord, "before any quality outcome was read"),
               paste(ct$run_id, ct$policy, ct$charge_sha256)), file.path(out_dir, "cost_ordering.provenance.txt"))
  # Quality: validity first, then the prespecified per-run table.
  val <- e2_cert_validity(res)
  rp <- do.call(rbind, lapply(comp$run_id, function(r) an_run_policy(dirname(file.path(rootof[[r]], r)), r, ct)))
  rp$group <- E2_GROUP
  rp$problem <- ct$problem[match(paste(rp$run_id, rp$policy), paste(ct$run_id, ct$policy))]
  rp$cert_source <- res$source[match(rp$run_id, res$run_id)]
  rp$validator <- val$validator[match(rp$run_id, val$run_id)]
  rp <- e2_overlay_status(rp, nocert)
  infra <- rp$status == "uncertified (infrastructure)"
  # Pending rows (reported, not dropped), one per expected policy.
  pend <- res[!res$resolution %in% E2_DONE, , drop = FALSE]
  if (nrow(pend)) {
    pr <- do.call(rbind, lapply(seq_len(nrow(pend)), function(i) data.frame(run_id = pend$run_id[i], group = E2_GROUP,
      problem = E2_PROBLEM, method = pend$method[i], seed = pend$seed[i], policy = e2_expected_policies(pend$method[i]),
      status = pend$resolution[i], cert_source = pend$source[i], validator = NA, harness_status = NA, stringsAsFactors = FALSE)))
    for (cc in setdiff(names(rp), names(pr))) pr[[cc]] <- NA
    rp_all <- rbind(rp, pr[, names(rp)])
  } else rp_all <- rp
  rp_all$flag <- ifelse(grepl("^search incomplete", rp_all$status), "FLAG: search incomplete (time limit or failure)",
                 ifelse(grepl("^uncertified \\(infrastructure\\)", rp_all$status), "FLAG: uncertified (infrastructure)", ""))
  # Prespecified computations on evaluable rows only (complete, valid certification).
  rp_eval <- rp[!infra, , drop = FALSE]
  summ <- an_summary(rp_eval)
  cmp <- an_compare(rp_eval, ord)
  cls <- an_classify(rp_eval, cmp)
  # Fixed-budget readout (manifest Section 5 / 8) with B_match_B, comparators only.
  bm <- if (file.exists(file.path(state_dir, "B_match_PB.json"))) jsonlite::fromJSON(file.path(state_dir, "B_match_PB.json")) else NULL
  fb <- rp_eval[rp_eval$policy %in% c("P0", "P1-k3", "P1-k10"), c("run_id", "method", "policy", "n_search_evals",
          "n_evals_budget", "search_replicates", "selection", "status", "certified_objective"), drop = FALSE]
  if (nrow(fb) && !is.null(bm)) {
    fb$n_match_B <- bm$n_match; fb$S_match_B <- bm$S_match; fb$B_match_B <- bm$B_match
    fb$search_plus_rescreen_le_B_match <- ifelse(fb$method != "baton", fb$search_replicates + fb$selection <= bm$B_match, NA)
  }
  # Real cost (the shared university cluster allocated core-h) from run_records; failed infrastructure attempts listed apart.
  rd <- function(f) if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
  rr <- list(live = rd(file.path(state_dir, "run_records.csv")),
             recovery = rd(file.path(roots$recovery %||% "", "production", "run_records.csv")))
  core <- NULL
  if (!is.null(rr$live)) {
    core <- do.call(rbind, lapply(comp$run_id, function(r) {
      ss <- e2_search_source(r)
      s <- rr[[ss]][rr[[ss]]$run_id == r, , drop = FALSE]
      src <- res$source[res$run_id == r]
      cc <- rr[[src]][rr[[src]]$run_id == paste0("CERT-", r), , drop = FALSE]
      failed <- if (src != "live") sum(rr$live$alloc_core_h[rr$live$run_id == paste0("CERT-", r)]) else 0
      x <- data.frame(run_id = r, search_core_h = sum(s$alloc_core_h), search_wall_h = sum(s$wall_s) / 3600,
                      cert_core_h = sum(cc$alloc_core_h), cert_wall_h = sum(cc$wall_s) / 3600, cert_source = src,
                      failed_cert_attempt_core_h = failed, stringsAsFactors = FALSE)
      # E2c only (an override with search_root): the failed live search attempt, listed apart
      if (any(vapply(E2_CERT_OVERRIDE, function(o) !is.null(o$search_root), TRUE))) {
        x$search_source <- ss
        x$failed_search_attempt_core_h <- if (ss != "live") sum(rr$live$alloc_core_h[rr$live$run_id == r]) else 0
      }
      x
    }))
  }
  rec <- e2_reconcile(res, val, rp, ct, rr, bm)
  # Supplementary.
  cr <- do.call(rbind, lapply(seq_len(nrow(rp_eval)), function(i) e2_cert_rows(rootof[[rp_eval$run_id[i]]], rp_eval$run_id[i], rp_eval$policy[i])))
  has_cr <- !is.null(cr) && nrow(cr) > 0   # e.g. only no-certifiable-design completions: no supplementary tables
  s1 <- if (has_cr) e2_shared_cert_randomness(cr) else NULL
  s2 <- if (has_cr) e2_crn_mcse(rp_eval, cr, cmp) else NULL
  # Write.
  w <- function(x, f) if (!is.null(x)) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE)
  w(res, "resolution.csv"); w(data.frame(excluded_dir = excl), "excluded.csv"); w(val, "cert_validity.csv")
  w(rp_all, "run_policy.csv"); w(summ, "summary.csv"); w(cmp, "comparisons.csv"); w(cls, "classification.csv")
  w(fb, "fixed_budget.csv"); w(core, "core_hours.csv"); w(rec, "reconciliation.csv")
  w(cr, "supp_cert_rows.csv"); w(s1, "supp_S1_shared_cert_randomness.csv"); w(s2, "supp_S2_crn_mcse.csv")
  L <- c(sprintf("# E2 analysis (%s, %s)", label, an_stamp()), "",
    "INTERIM QC ARTIFACT: counts and logic only; no scientific interpretation (PI ruling Section 15).",
    "Primary = prespecified pilot/R/analysis.R functions on the E2 allow-list; supplementary tables are labelled S1, S2.", "",
    sprintf("Allow-listed runs: %d; complete: %d (of which no certifiable design: %d); not complete: %s.", nrow(res), nrow(comp),
            length(nocert), if (nrow(pend)) paste(pend$run_id, pend$resolution, sep = " = ", collapse = "; ") else "none"),
    if (any(grepl("^search incomplete", res$resolution))) sprintf("**FLAG: search incomplete (kept out of comparisons): %s.**",
      paste(res$run_id[grepl("^search incomplete", res$resolution)], collapse = ", ")) else "Search incomplete: none.",
    sprintf("Excluded directories under the live root: %s.", if (length(excl)) paste(excl, collapse = ", ") else "none"), "",
    "## Reconciliation", "", an_md_table(rec), "", "## Certification validity", "", an_md_table(val), "",
    "## Cost ordering (frozen, tuning-inclusive; written before quality)", "", an_md_table(ord), "",
    "## Cost ordering (amendment 2026-10-19: target-problem only, tuning excluded)", "", an_md_table(ord_t), "",
    "## Per run and policy", "", an_md_table(rp_all[, c("run_id", "policy", "status", "flag", "harness_status", "validator", "cert_source",
      "certified_objective", "total_workflow", "tuning_offset", "search", "selection", "certification", "report")]), "",
    "## Summary per method and policy (prespecified)", "", an_md_table(summ), "",
    "## Comparisons with BATON (prespecified reading rules; frozen cost ordering)", "", an_md_table(cmp), "",
    "## Section 11 classification (prespecified)", "", an_md_table(cls), "",
    "## Fixed-budget readout at B_match_B", "", an_md_table(fb), "",
    "## the shared university cluster allocated core-h (run_records)", "", an_md_table(core), "",
    "## SUPPLEMENTARY S1: shared certification randomness across designs", "", an_md_table(s1), "",
    "## SUPPLEMENTARY S2: certification-noise MCSE under common certification seeds", "", an_md_table(s2), "")
  writeLines(L, file.path(out_dir, "e2_analysis.md"))
  invisible(list(resolution = res, excluded = excl, validity = val, cost = ct, ordering = ord, ordering_target = ord_t,
                 run_policy = rp_all, run_policy_eval = rp_eval, summary = summ, comparisons = cmp, classification = cls,
                 fixed_budget = fb, core_hours = core, reconciliation = rec, cert_rows = cr, s1 = s1, s2 = s2))
}

if (sys.nframe() == 0L) {
  a <- commandArgs(TRUE)
  if (length(a) < 4) stop("usage: Rscript pilot/e2/analysis_e2.R <live_results_root> <recovery_root> <state_dir> <out_dir>")
  o <- analysis_e2_run(list(live = a[1], recovery = a[2]), a[3], a[4])
  cat(sprintf("E2 ANALYSIS: %d allow-listed, %d complete, %d run-policy rows (%d evaluable), %d comparisons, %d classified; reconciliation mismatches %d\n",
              nrow(o$resolution), sum(o$resolution$resolution == "complete"), nrow(o$run_policy), nrow(o$run_policy_eval),
              nrow(o$comparisons), nrow(o$classification), sum(!o$reconciliation$match)))
}
