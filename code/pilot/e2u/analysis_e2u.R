# analysis_e2u.R -- E2u readout (PI ruling 2026-10-24; plan rev2-now/E2U-PLAN-2026-10-24.md Section B items 1-4, breakage
# item 12). Self-contained (base R); reads the E2u run states, simulation ledgers, E0[N]/E1[N] capture files and job
# records, never the E2c results. Reported as is, failures included:
#   e2u_run_policy.csv  one row per run x policy (P0u only, PI ruling 2026-10-24: 15 rows in production): the selected
#                       design, its R 3,000 search values and point feasibility, its certification (pooled
#                       power, type I, Clopper-Pearson limits, E0[N], E1[N], loss, verdict, power shortfall, type I
#                       excess), or a visible failure row (status not "complete") when the search, the selection or the
#                       certification is missing
#   e2u_summary.csv     per method x policy: certification yield, frequency and magnitude of violations, loss among
#                       certified designs, point feasibility of the selections and of the search histories
#   e2u_baton_e2c.csv   the E2c BATON rows, read unchanged from the E2c primary readout (comparison only; BATON not rerun)
#   e2u_analysis.md     the tables above
#
#   Rscript pilot/e2u/analysis_e2u.R <e2u_results_root> <out_dir> <E2U_FREEZE.md> <e2c_primary_dir> [--runs runs.csv] [--label t]
# --runs (smoke only): CSV run_id,method,seed replacing the production allow-list; output labelled SMOKE ONLY.

`%||%` <- function(x, y) if (is.null(x)) y else x

E2U_POLICY_KEYS <- c(P0u = "P0")   # P0u only (PI ruling 2026-10-24); harness key P0
E2U_NOMINAL <- c(power = 0.80, type1 = 0.10)

e2u_an_freeze <- function(freeze) {
  L <- readLines(freeze, warn = FALSE)
  g <- function(k) { x <- sub(paste0("^", k, ":[[:space:]]*"), "", grep(paste0("^", k, ":"), L, value = TRUE))
    if (length(x) != 1) stop("freeze line ", k, " missing or duplicated"); trimws(x) }
  rng <- function(k) { s <- as.integer(strsplit(g(k), "-", fixed = TRUE)[[1]]); seq.int(s[1], s[2]) }
  list(methods = strsplit(g("E2U_METHODS"), ",", fixed = TRUE)[[1]], seeds = rng("E2U_SEARCH_SEEDS"),
       cert_seeds = rng("E2U_CERT_SEEDS"), cert_R = as.integer(g("E2U_CERT_R")), m = as.integer(g("E2U_FAMILY_M")),
       alpha = as.numeric(g("E2U_ALPHA")), status = g("E2U_FREEZE_STATUS"))
}

e2u_allow_list <- function(fz) {
  g <- expand.grid(seed = fz$seeds, method = fz$methods, stringsAsFactors = FALSE)
  data.frame(run_id = sprintf("PBU-%s-%d", g$method, g$seed), method = g$method, seed = g$seed, stringsAsFactors = FALSE)
}

e2u_key <- function(theta) paste(formatC(as.numeric(unlist(theta)), digits = 15, format = "g"), collapse = "|")

e2u_records <- function(root) {
  f <- file.path(root, "production", "run_records.csv")
  if (!file.exists(f)) return(NULL)
  utils::read.csv(f, stringsAsFactors = FALSE)
}

e2u_rec_status <- function(rec, rid) {
  if (is.null(rec)) return(NA_character_)
  x <- rec[rec$run_id == rid, , drop = FALSE]
  if (!nrow(x)) return("no record")
  paste(unique(x$status), collapse = "/")
}

# One run: list(rows = run x policy rows, hist = search summary). Never stops on a missing piece: it becomes a failure row.
e2u_one_run <- function(root, run, fz, rec, production) {
  rid <- run$run_id
  base <- data.frame(run_id = rid, method = run$method, seed = run$seed, stringsAsFactors = FALSE)
  fail <- function(why) lapply(stats::setNames(names(E2U_POLICY_KEYS), names(E2U_POLICY_KEYS)), function(p)
    cbind(base, policy = p, status = why, stringsAsFactors = FALSE))
  sf <- file.path(root, rid, "run_state.rds")
  rs <- e2u_rec_status(rec, rid); rc <- e2u_rec_status(rec, paste0("CERT-", rid))
  if (!file.exists(sf)) return(list(rows = fail(sprintf("no run state (search record: %s)", rs)), hist = NULL))
  st <- readRDS(sf)
  if (!isTRUE(st$meta$e2u$active)) return(list(rows = fail("run state is not an E2u run (meta$e2u absent)"), hist = NULL))
  h <- st$history
  pf <- if ("point_feasible" %in% names(h)) h$point_feasible %in% TRUE else rep(NA, nrow(h))
  err <- is.na(h$objective) | is.na(h$power) | is.na(h$type1)
  hs <- cbind(base, n_search_evals = nrow(h), n_errored = sum(err), n_point_feasible = sum(pf, na.rm = TRUE),
              frac_point_feasible = mean(pf), stop_reason = st$search$stop_reason %||% NA_character_,
              min_raw_objective = suppressWarnings(min(h$objective[!err])), stringsAsFactors = FALSE)
  cap_f <- file.path(root, rid, "e2u_en_capture.csv")
  cap <- if (file.exists(cap_f)) utils::read.csv(cap_f, stringsAsFactors = FALSE, colClasses = c(design_key = "character")) else NULL
  nck <- length(st$checkpoints$positions)
  rows <- list()
  for (p in names(E2U_POLICY_KEYS)) {
    r <- cbind(base, policy = p, stringsAsFactors = FALSE)
    s <- st$selections[[paste(E2U_POLICY_KEYS[[p]], nck)]]
    if (is.null(s)) { r$status <- if (E2U_POLICY_KEYS[[p]] %in% st$skipped_policies) "policy skipped (smoke economy)" else "no selection recorded"
      rows[[p]] <- r; next }
    if (is.null(s$key) || is.na(s$selected_eval_index)) { r$status <- "no design selected (no non-errored candidate)"; rows[[p]] <- r; next }
    hr <- h[h$eval_index == s$selected_eval_index, , drop = FALSE]
    r$selected_eval_index <- s$selected_eval_index; r$design_key <- s$key
    r$search_objective <- hr$objective; r$search_power <- hr$power; r$search_type1 <- hr$type1
    r$search_point_feasible <- hr$point_feasible %in% TRUE
    ce <- st$certs[[s$key]]
    if (is.null(ce)) { r$status <- sprintf("not certified: certification missing (certification record: %s)", rc); rows[[p]] <- r; next }
    if (production && !identical(as.integer(ce$seeds), fz$cert_seeds)) stop(rid, ": certification seeds differ from the freeze")
    r$verdict <- ce$status
    cn <- ce$constraints
    if (!is.null(cn)) {
      pw <- cn[cn$metric == "power", , drop = FALSE]; t1 <- cn[cn$metric == "type1", , drop = FALSE]
      r$cert_power <- pw$estimate; r$cert_power_lower <- pw$cp_bound
      r$cert_type1 <- t1$estimate; r$cert_type1_upper <- t1$cp_bound
      r$power_shortfall <- max(0, E2U_NOMINAL[["power"]] - pw$estimate)
      r$type1_excess <- max(0, t1$estimate - E2U_NOMINAL[["type1"]])
      r$cp_alpha <- pw$cp_alpha %||% NA_real_
    }
    r$cert_loss <- ce$objective %||% NA_real_; r$cert_loss_mcse <- ce$objective_se %||% NA_real_
    r$cert_N <- ce$replicates
    # E0[N] / E1[N]: capture rows of this design at the certification seeds and R, replicate-weighted (equal R per seed).
    if (!is.null(cap)) {
      k <- e2u_key(ce$theta)
      x <- cap[cap$design_key == k & cap$seed %in% ce$seeds & cap$R == ce$replicates / length(ce$seeds), , drop = FALSE]
      x <- x[!duplicated(x$seed), , drop = FALSE]
      r$en_capture_seeds <- nrow(x)
      if (nrow(x) == length(ce$seeds)) { r$cert_E0N <- mean(x$EN_null); r$cert_E1N <- mean(x$EN_alt) }
    } else r$en_capture_seeds <- 0L
    r$status <- "complete"
    rows[[p]] <- r
  }
  list(rows = rows, hist = hs)
}

e2u_bind <- function(lst) {
  cols <- unique(unlist(lapply(lst, names)))
  do.call(rbind, lapply(lst, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols, drop = FALSE] }))
}

e2u_summary <- function(rp, hist) {
  q <- function(x, f) if (length(x)) f(x) else NA_real_
  out <- list()
  for (m in unique(rp$method)) for (p in names(E2U_POLICY_KEYS)) {
    x <- rp[rp$method == m & rp$policy == p, , drop = FALSE]
    ok <- x$status == "complete"
    cert <- ok & x$verdict %in% "certified"
    pv <- ok & is.finite(x$cert_power) & x$cert_power < E2U_NOMINAL[["power"]]
    tv <- ok & is.finite(x$cert_type1) & x$cert_type1 > E2U_NOMINAL[["type1"]]
    l <- x$cert_loss[cert]
    hs <- hist[hist$method == m, , drop = FALSE]
    out[[length(out) + 1L]] <- data.frame(
      method = m, policy = p, n_runs = nrow(x), n_complete = sum(ok), n_failure_rows = sum(!ok),
      n_certified = sum(cert), n_unresolved = sum(ok & x$verdict %in% "unresolved"),
      n_not_certified = sum(ok & x$verdict %in% "not certified"), yield = sprintf("%d/%d", sum(cert), nrow(x)),
      n_selected_point_feasible = sum(ok & x$search_point_feasible %in% TRUE),
      n_power_below_0.80 = sum(pv), median_power_shortfall = q(x$power_shortfall[pv], stats::median),
      max_power_shortfall = q(x$power_shortfall[pv], max),
      n_type1_above_0.10 = sum(tv), median_type1_excess = q(x$type1_excess[tv], stats::median),
      max_type1_excess = q(x$type1_excess[tv], max),
      n_both_violated = sum(pv & tv),
      certified_loss_median = q(l, stats::median), certified_loss_min = q(l, min), certified_loss_max = q(l, max),
      search_frac_point_feasible_median = q(hs$frac_point_feasible, stats::median),
      stringsAsFactors = FALSE, check.names = FALSE)
  }
  do.call(rbind, out)
}

e2u_md_table <- function(d) {
  f <- function(v) if (is.numeric(v)) ifelse(is.na(v), "NA", formatC(v, digits = 4, format = "g")) else ifelse(is.na(v), "NA", as.character(v))
  c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|"),
    apply(as.data.frame(lapply(d, f), stringsAsFactors = FALSE), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

analysis_e2u_run <- function(results_root, out_dir, freeze, e2c_primary_dir, runs = NULL,
                             label = "E2u ablation readout (raw objective, no constraint handling)") {
  fz <- e2u_an_freeze(freeze)
  production <- is.null(runs)
  if (production) runs <- e2u_allow_list(fz)
  if (!production) label <- paste("SMOKE ONLY, not a result:", label)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  rec <- e2u_records(results_root)
  res <- lapply(seq_len(nrow(runs)), function(i) e2u_one_run(results_root, runs[i, ], fz, rec, production))
  rp <- e2u_bind(unlist(lapply(res, `[[`, "rows"), recursive = FALSE))
  rownames(rp) <- NULL
  hist <- e2u_bind(Filter(Negate(is.null), lapply(res, `[[`, "hist")))
  if (is.null(hist)) hist <- data.frame(method = character(0), frac_point_feasible = numeric(0))
  # Breakage item 12: one row per run x policy, each a verdict row or a visible failure row.
  if (nrow(rp) != length(E2U_POLICY_KEYS) * nrow(runs)) stop("run-policy rows ", nrow(rp), " != ", length(E2U_POLICY_KEYS), " x ", nrow(runs), " runs")
  if (any(rp$status == "complete" & !rp$verdict %in% c("certified", "unresolved", "not certified"))) stop("a complete row lacks a verdict")
  sm <- e2u_summary(rp, hist)
  # E2c BATON rows, unchanged (comparison only).
  bf <- file.path(e2c_primary_dir, "run_policy.csv")
  e2c <- utils::read.csv(bf, stringsAsFactors = FALSE)
  bt <- e2c[e2c$method == "baton", , drop = FALSE]
  if (length(unique(bt$run_id)) != 5L) stop("E2c BATON rows: ", length(unique(bt$run_id)), " runs, expected 5")
  utils::write.csv(rp, file.path(out_dir, "e2u_run_policy.csv"), row.names = FALSE)
  utils::write.csv(sm, file.path(out_dir, "e2u_summary.csv"), row.names = FALSE)
  utils::write.csv(hist, file.path(out_dir, "e2u_search.csv"), row.names = FALSE)
  # Byte copy of the header and the BATON lines (no re-serialization), checked cell by cell as text.
  L <- readLines(bf, warn = FALSE)
  if (length(L) != nrow(e2c) + 1L) stop("E2c run_policy.csv has multi-line records; line copy not possible")
  writeLines(L[c(1L, which(e2c$method == "baton") + 1L)], file.path(out_dir, "e2u_baton_e2c.csv"))
  ca <- utils::read.csv(bf, colClasses = "character"); cb <- utils::read.csv(file.path(out_dir, "e2u_baton_e2c.csv"), colClasses = "character")
  if (!identical(unname(as.list(cb)), unname(as.list(ca[ca$method == "baton", , drop = FALSE])))) stop("E2c BATON rows changed in the copy")
  bsum <- do.call(rbind, lapply(split(bt, bt$policy), function(x) data.frame(policy = x$policy[1],
    yield = sprintf("%d/%d", sum(x$final_selection_status %in% "certified"), nrow(x)),
    certified_loss_median = stats::median(x$certified_objective[x$final_selection_status %in% "certified"]), stringsAsFactors = FALSE)))
  keep <- c("run_id", "policy", "status", "selected_eval_index", "search_objective", "search_point_feasible", "verdict",
            "cert_power", "cert_type1", "cert_E0N", "cert_E1N", "cert_loss", "power_shortfall", "type1_excess")
  md <- c(paste0("# ", label), "",
          sprintf("Freeze %s (status %s): certification family m = %d, alpha = %.6g, seeds %d-%d at R %d.", basename(freeze),
                  fz$status, fz$m, fz$alpha, min(fz$cert_seeds), max(fz$cert_seeds), fz$cert_R),
          sprintf("Runs %d, run-policy rows %d (complete %d, failure rows %d).", nrow(runs), nrow(rp),
                  sum(rp$status == "complete"), sum(rp$status != "complete")), "",
          "## Summary by method and policy", "", e2u_md_table(sm), "",
          "## Run x policy", "", e2u_md_table(rp[, intersect(keep, names(rp)), drop = FALSE]), "",
          "## Search histories (point feasibility at the R 3,000 search buffer, reporting only)", "", e2u_md_table(hist), "",
          sprintf("## E2c BATON (not rerun; %s, %d rows, %d runs)", bf, nrow(bt), length(unique(bt$run_id))), "", e2u_md_table(bsum), "")
  writeLines(md, file.path(out_dir, "e2u_analysis.md"))
  invisible(list(run_policy = rp, summary = sm, search = hist, baton = bt, runs = runs))
}

if (sys.nframe() == 0L) {
  a <- commandArgs(TRUE)
  if (length(a) < 4) stop("usage: Rscript pilot/e2u/analysis_e2u.R <e2u_results_root> <out_dir> <E2U_FREEZE.md> <e2c_primary_dir> [--runs f] [--label t]")
  opt <- function(f) { i <- match(f, a); if (is.na(i)) NULL else a[i + 1] }
  runs <- if (!is.null(opt("--runs"))) utils::read.csv(opt("--runs"), stringsAsFactors = FALSE) else NULL
  o <- analysis_e2u_run(a[1], a[2], a[3], a[4], runs, opt("--label") %||% "E2u ablation readout (raw objective, no constraint handling)")
  cat(sprintf("E2U ANALYSIS: %d runs, %d run-policy rows (%d complete, %d failure rows), %d certified; E2c BATON rows %d (%d runs)\n",
              nrow(o$runs), nrow(o$run_policy), sum(o$run_policy$status == "complete"), sum(o$run_policy$status != "complete"),
              sum(o$run_policy$verdict %in% "certified"), nrow(o$baton), length(unique(o$baton$run_id))))
}
