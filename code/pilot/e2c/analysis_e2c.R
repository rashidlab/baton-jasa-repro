# analysis_e2c.R -- E2c analysis (PI ruling 2026-10-23b: "the frozen E2 analysis code with only the inputs changed.
# Reported as is, including failures"). Sources pilot/e2/analysis_e2.R unchanged in method and changes only its inputs:
#   - certification seeds and R per seed: the E2c freeze (E2C_CERT_SEEDS, E2C_CERT_R), as the E2c runs were certified;
#   - E2's PB-sa-1003 override belongs to E2. E2c has its own two (PI ruling 2026-10-24, completion of the prespecified
#     campaign): PB-sa-1004 (certification rerun) and PB-pso-1003 (search and certification rerun), both after port
#     collisions before any simulation, read from the recovery root (--recovery); see rev2-now/E2C-CERT-SA-1004-RECOVERY.md;
#   - group label E2c-PB; the run allow-list is E2's (same 25 run ids, methods, search seeds 1001-1005);
#   - roots: the E2c results tree (live) and, for the two overrides, results_certrecovery (--recovery).
# Writes the E2 tables (resolution, run_policy, summary, comparisons, classification, cost, fixed budget, core-h,
# reconciliation, supplementary S1/S2) plus one new table, e2_vs_e2c_ranking.csv: E2 (frozen primary analysis,
# e2-primary-analysis-2026-10-20/summary.csv) beside E2c, per policy, methods ranked by median best certified loss
# with yield, as the ruling requires ("any difference in method ranking between E2 and E2c is reported").
#
#   Rscript pilot/e2c/analysis_e2c.R <e2c_results_root> <state_dir> <out_dir> <E2C_FREEZE.md> <e2_summary.csv>
#       [--recovery results_certrecovery] [--runs runs.csv --cert-seeds a:b --cert-R n] [--label text]
# --runs, --cert-seeds, --cert-R (smoke only): the smoke's run ids (CSV run_id,method,seed), test certification seeds
# and test R replace the allow-list and the freeze values; the output is labelled SMOKE ONLY.

`%||%` <- function(x, y) if (is.null(x)) y else x
.e2c_here <- function() {
  for (fr in rev(sys.frames())) if (!is.null(fr$ofile)) return(dirname(normalizePath(fr$ofile)))   # sourced
  a <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])                       # Rscript
  if (!is.na(a)) return(dirname(normalizePath(a)))
  stop("cannot locate pilot/e2c")
}
E2C_DIR <- .e2c_here()
Sys.setenv(PILOT_ROOT = normalizePath(file.path(E2C_DIR, "..")))
source(file.path(E2C_DIR, "..", "e2", "analysis_e2.R"))     # defines E2_* and the analysis; its CLI block does not run

e2c_set_inputs <- function(freeze, runs = NULL, cert_seeds = NULL, cert_R = NULL) {
  L <- readLines(freeze, warn = FALSE)
  g <- function(k) { x <- sub(paste0("^", k, ":[[:space:]]*"), "", grep(paste0("^", k, ":"), L, value = TRUE))
    if (length(x) != 1) stop("freeze line ", k, " missing or duplicated"); trimws(x) }
  s <- as.integer(strsplit(g("E2C_CERT_SEEDS"), "-", fixed = TRUE)[[1]])
  E2_CERT_SEEDS <<- seq.int(s[1], s[2])
  E2_CERT_R <<- as.integer(g("E2C_CERT_R"))
  if (!is.null(cert_seeds)) E2_CERT_SEEDS <<- as.integer(cert_seeds)   # smoke only
  if (!is.null(cert_R)) E2_CERT_R <<- as.integer(cert_R)               # smoke only (test R)
  E2_CERT_OVERRIDE <<- if (is.null(runs)) E2C_CERT_OVERRIDE else list()   # smoke: none
  E2_GROUP <<- "E2c-PB"
  if (!is.null(runs)) {
    E2_RUNS <<- runs[, c("run_id", "method", "seed")]
    E2_GROUP <<- "E2c-PB-SMOKE"
  }
  invisible(TRUE)
}

#' Side-by-side ranking: per policy, each method's yield and median best certified loss in E2 and in E2c, and its
#' rank by median certified loss among the REPORTED methods (BATON, PSO, GA, SA) with at least one certified run (ties
#' share the lower rank). A method with no certified run has rank NA ("none certified"). cBO rows are kept with their
#' yield and loss, unranked (internal diagnostic, not reported; ruling 23b). rank_changed is TRUE when the two ranks
#' differ, including NA against a number.
E2C_REPORTED <- c("baton", "pso", "ga", "sa")
# Recovered runs (PI ruling 2026-10-24). The failed live attempts stay on disk and are never counted; their core-h is
# listed apart in core_hours.csv. search_root reruns the search as well (e2_search_source, pilot/e2/analysis_e2.R).
E2C_CERT_OVERRIDE <- list(
  "PB-sa-1004" = list(root = "recovery", note = paste(
    "recovered certification, job 6401609 (2026-10-23, same seeds and arguments, free-checked port);",
    "live results/PB-sa-1004 holds the failed CERT 6369900 record (10 errored rows, port collision), preserved, not counted")),
  "PB-pso-1003" = list(root = "recovery", search_root = "recovery", note = paste(
    "rerun search 6406254 and certification 6406255 (2026-10-23/24, same seed and arguments, free-checked port);",
    "live results/PB-pso-1003 holds the failed search 6403424 (282 errored rows, port collision), preserved, not counted")))
e2c_ranking <- function(e2_summary, e2c_summary) {
  med <- function(x) suppressWarnings(as.numeric(sub(" .*$", "", x)))
  one <- function(s) {
    s$med_loss <- med(s$certified_objective_median_range)
    s$n_cert <- as.integer(sub("/.*$", "", s$yield))
    do.call(rbind, lapply(split(s, s$policy), function(x) {
      ok <- x$n_cert > 0 & is.finite(x$med_loss) & x$method %in% E2C_REPORTED
      r <- rep(NA_integer_, nrow(x)); r[ok] <- as.integer(rank(x$med_loss[ok], ties.method = "min"))
      data.frame(policy = x$policy, method = x$method, yield = x$yield, median_certified_loss = x$med_loss,
                 rank = r, stringsAsFactors = FALSE)
    }))
  }
  a <- one(e2_summary); b <- one(e2c_summary)
  m <- merge(a, b, by = c("policy", "method"), all = TRUE, suffixes = c("_E2", "_E2c"))
  m$rank_changed <- ifelse(m$method %in% E2C_REPORTED,
                           xor(is.na(m$rank_E2), is.na(m$rank_E2c)) | (!is.na(m$rank_E2) & !is.na(m$rank_E2c) & m$rank_E2 != m$rank_E2c), NA)
  m$note <- ifelse(m$method == "cbo", "cBO: internal diagnostic, not reported, unranked",
                   ifelse(is.na(m$rank_E2c) & m$method %in% E2C_REPORTED, "E2c: none certified (or not run)", ""))
  m[order(m$policy, is.na(m$rank_E2c), m$rank_E2c, m$method), ]
}

analysis_e2c_run <- function(results_root, state_dir, out_dir, freeze, e2_summary_csv, runs = NULL,
                             label = "E2c PRIMARY analysis (corrected model)", cert_seeds = NULL, cert_R = NULL,
                             recovery_root = NULL) {
  if (is.null(runs) && (!is.null(cert_seeds) || !is.null(cert_R))) stop("certification seed / R overrides are for the smoke (--runs) only")
  e2c_set_inputs(freeze, runs, cert_seeds, cert_R)
  if (is.null(runs) && length(E2C_CERT_OVERRIDE) && is.null(recovery_root)) stop("the E2c overrides need --recovery <results_certrecovery>")
  o <- analysis_e2_run(list(live = results_root, recovery = recovery_root), state_dir, out_dir,
                       label = if (is.null(runs)) label else paste("SMOKE ONLY, not a result:", label))
  e2s <- utils::read.csv(e2_summary_csv, stringsAsFactors = FALSE)
  rk <- e2c_ranking(e2s[e2s$problem == "P-B", , drop = FALSE], o$summary)
  utils::write.csv(rk, file.path(out_dir, "e2_vs_e2c_ranking.csv"), row.names = FALSE)
  md <- file.path(out_dir, "e2_analysis.md")
  cat(c("", "## E2 (frozen, original simulator) vs E2c (corrected model): method ranking by median best certified loss", "",
        "E2 values: e2-primary-analysis-2026-10-20/summary.csv (422eb40, pointwise normal-bound certification at 9001-9005).",
        sprintf("E2c values: this analysis (P6 + dropout off, exact one-sided Clopper-Pearson certification at %d-%d).",
                min(E2_CERT_SEEDS), max(E2_CERT_SEEDS)), "",
        an_md_table(rk), ""), file = md, sep = "\n", append = TRUE)
  o$ranking <- rk
  invisible(o)
}

if (sys.nframe() == 0L) {
  a <- commandArgs(TRUE)
  if (length(a) < 5) stop("usage: Rscript pilot/e2c/analysis_e2c.R <e2c_results_root> <state_dir> <out_dir> <E2C_FREEZE.md> <e2_summary.csv> [--runs f] [--label t]")
  opt <- function(f) { i <- match(f, a); if (is.na(i)) NULL else a[i + 1] }
  runs <- if (!is.null(opt("--runs"))) utils::read.csv(opt("--runs"), stringsAsFactors = FALSE) else NULL
  cs <- if (!is.null(opt("--cert-seeds"))) eval(parse(text = opt("--cert-seeds")), envir = baseenv()) else NULL
  cr <- if (!is.null(opt("--cert-R"))) as.integer(opt("--cert-R")) else NULL
  o <- analysis_e2c_run(a[1], a[2], a[3], a[4], a[5], runs, opt("--label") %||% "E2c PRIMARY analysis (corrected model)", cs, cr,
                        opt("--recovery"))
  cat(sprintf("E2C ANALYSIS: %d allow-listed, %d complete, %d run-policy rows (%d evaluable), %d comparisons, %d classified; reconciliation mismatches %d; ranking rows %d (%d changed)\n",
              nrow(o$resolution), sum(o$resolution$resolution == "complete"), nrow(o$run_policy), nrow(o$run_policy_eval),
              nrow(o$comparisons), nrow(o$classification), sum(!o$reconciliation$match), nrow(o$ranking), sum(o$ranking$rank_changed, na.rm = TRUE)))
}
