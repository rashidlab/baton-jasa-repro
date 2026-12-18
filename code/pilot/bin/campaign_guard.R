# campaign_guard.R -- decisions and derived numbers for run_campaign.sh (no simulator call ever).
#
#   Rscript pilot/bin/campaign_guard.R admit <records.csv> <diag.csv> <step> <k|-> [tuning_done=0|1]
#           [holdout_done=0|1] [closed=L2,L3]
#       one line "ADMIT|STOP step=.. k=.. spent=.. [components] projection=.. check=.. line=290 cap=..";
#       exit 0 ADMIT, 3 STOP. Steps: tune holdout cbo pso random L2 L3 L4 cert simon (campaign.R).
#   Rscript pilot/bin/campaign_guard.R bmatch <results_dir> <out.json> <problem> <run_id>...
#       B_match / n_match from BATON's own ledger rows; writes the JSON (refuses to overwrite).
#   Rscript pilot/bin/campaign_guard.R ematch <results_dir> <out.json> <run_id>...
#   Rscript pilot/bin/campaign_guard.R tune-select <results_dir> <out.json> <n_evals> <m1,m2> [seeds=a:b]
#   Rscript pilot/bin/campaign_guard.R offset <results_dir> <run_id>...     (prints the offset)
#   Rscript pilot/bin/campaign_guard.R offsets-b <results_dir> <import_dir> <out.json>
#       E2 tuning offsets on P-B (e2-scenB-manifest Section 12 item 1) for cbo, pso, ga, sa: frozen grids ->
#       expected TUNE ids (cBO/PSO from the pilot import dir, GA/SA from results_dir) + HOLDB-<m>-8001;
#       writes the JSON once (refuses if it exists or anything expected is missing or extra).
#
# The BATON arm keeps its own guard (arm_first_guard.R, unchanged); this script is never used for it.

suppressPackageStartupMessages(library(utils))
args_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
PILOT_ROOT <- normalizePath(file.path(dirname(args_file), ".."))
source(file.path(PILOT_ROOT, "R", "budget_guard.R"))
source(file.path(PILOT_ROOT, "R", "campaign.R"))
a <- commandArgs(TRUE)
if (!length(a)) stop("usage: campaign_guard.R <admit|bmatch|ematch|tune-select|tune-select-ext|offset|offsets-b> ...")
kv <- function(x, key, default) { h <- grep(paste0("^", key, "="), x, value = TRUE)
  if (length(h)) sub("^[^=]*=", "", h[1]) else default }

cmd <- a[1]
if (cmd == "admit") {
  rd <- camp_read(a[2], a[3])
  k <- if (a[5] == "-") NA_integer_ else as.integer(a[5])
  cl <- kv(a, "closed", ""); cl <- if (nzchar(cl)) strsplit(cl, ",")[[1]] else character(0)
  v <- camp_admit(rd, a[4], k, tuning_done = kv(a, "tuning_done", "0") == "1",
                  holdout_done = kv(a, "holdout_done", "0") == "1", closed = cl)
  cat(camp_format(v), "\n", sep = "")
  quit(status = if (isTRUE(v$admit)) 0 else 3)
} else if (cmd == "bmatch") {
  out <- a[3]
  if (file.exists(out)) stop(out, " exists; B_match is written once")
  b <- bmatch_compute(a[2], a[-(1:4)], problem = a[4])
  writeLines(jsonlite::toJSON(b, auto_unbox = TRUE, pretty = TRUE, digits = NA), out)
  cat(sprintf("B_match=%d n_match=%d S_match=%d remainder=%d argmax=%s\n", as.integer(b$B_match), as.integer(b$n_match),
              as.integer(b$S_match), as.integer(b$unspent_remainder), b$argmax_run))
  for (r in b$runs) cat(sprintf("  %s search %d (%d rows) + gate %d (%d rows %d-%d) = %d; excluded harness re-screen %d (%d rows), report %d, cert %d; sha256 %s\n",
                                r$run_id, as.integer(r$search), r$n_search, as.integer(r$baton_gate), r$n_gate, r$gate_rows[1], r$gate_rows[2],
                                as.integer(r$b), as.integer(r$excluded_harness_rescreen), r$n_harness_rescreen,
                                as.integer(r$excluded_report), as.integer(r$excluded_cert), r$ledger_sha256))
} else if (cmd == "ematch") {
  out <- a[3]
  if (file.exists(out)) stop(out, " exists; E_match is written once")
  e <- ematch_compute(a[2], a[-(1:3)])
  writeLines(jsonlite::toJSON(e, auto_unbox = TRUE, pretty = TRUE, digits = NA), out)
  cat(sprintf("E_match=%d argmax=%s\n", as.integer(e$E_match), e$argmax_run))
} else if (cmd == "tune-select") {
  source(file.path(PILOT_ROOT, "R", "tuning.R"))
  sd <- kv(a, "seeds", ""); seeds <- if (nzchar(sd)) eval(parse(text = sd), baseenv()) else NULL
  o <- tuning_choose_write(a[2], strsplit(a[5], ",")[[1]], a[3], as.integer(a[4]), PILOT_ROOT, seeds)
  for (m in names(o$methods)) cat(sprintf("TUNING %s chosen=%s best_median=%s tied=%d all_inf=%s\n", m, o$methods[[m]]$chosen,
                                          o$methods[[m]]$best_median, o$methods[[m]]$n_tied, o$methods[[m]]$all_inf))
} else if (cmd == "tune-select-ext") {
  # E2 (manifest Section 4): campaign_guard.R tune-select-ext <results_dir> <out.json> [n_evals=111]
  source(file.path(PILOT_ROOT, "R", "tuning.R"))
  o <- tuning_choose_write_ext(a[2], a[3], as.integer(kv(a, "n_evals", "111")), PILOT_ROOT)
  for (m in names(o$methods)) cat(sprintf("TUNING %s chosen=%s best_median=%s tied=%d all_inf=%s\n", m, o$methods[[m]]$chosen,
                                          o$methods[[m]]$best_median, o$methods[[m]]$n_tied, o$methods[[m]]$all_inf))
} else if (cmd == "offset") {
  o <- tuning_offset_compute(a[2], a[-(1:2)])
  cat(format(o$offset, scientific = FALSE, nsmall = 1), "\n")
} else if (cmd == "offsets-b") {
  if (length(a) != 4) stop("usage: campaign_guard.R offsets-b <results_dir> <import_dir> <out.json>")
  out <- a[4]
  if (file.exists(out)) stop(out, " exists; tuning offsets B are written once")
  source(file.path(PILOT_ROOT, "R", "tuning.R"))
  o <- offsets_b_compute(a[2], a[3], offsets_b_expected(PILOT_ROOT))
  offsets_b_write(o, out)
  for (m in names(o$methods)) { x <- o$methods[[m]]
    cat(sprintf("OFFSET_B %s offset=%s total_undivided=%s tuning=%s (%d runs, %s) holdout=%s (%s: search %s rescreen %s cert %s other %s)\n",
                m, offsets_b_num(x$offset, 1L), offsets_b_num(x$total_undivided), offsets_b_num(x$tuning_total),
                x$n_tuning_runs, x$tuning_source, offsets_b_num(x$holdout_total), x$holdout_run,
                offsets_b_num(x$holdout_search), offsets_b_num(x$holdout_rescreen), offsets_b_num(x$holdout_cert),
                offsets_b_num(x$holdout_other))) }
  cat(sprintf("OFFSETS_B written %s (import SHA256SUMS sha256 %s)\n", out, o$import_sums_sha256))
} else stop("unknown command ", cmd)
