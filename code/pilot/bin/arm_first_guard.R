# arm_first_guard.R -- guard check for the BATON-arm-first order
# (docs/reviews/jasa_round1/arm-first-guard-proposal.md; applies only once the PI ruling is recorded).
#
#   Rscript pilot/bin/arm_first_guard.R <production_records.csv> <diag_ledger.csv> <k>
#
# Decides whether BATON run k (1..5) may start. Prints one line
#   ADMIT|STOP k=<k> spent=<core-h> projection=<core-h> check=<core-h> cap=<core-h>
# and exits 0 on ADMIT, 3 on STOP (PI seed-cut decision). `cap` is the job's hard watchdog cap.
#
# Spent (allocated core-hours) = production run records + diagnostic ledger + T1 timing (5.81: 5.51
# allocated in t1_raw_all.csv plus about 0.3 of pinning and port-collision runs, t1-timing-preflight.md)
# + reserved upfront lines not yet run (L5 Simon tuning 2.0; L8 cBO tuning check at band top 6.23)
# + 1.53 certification reserve for every completed BATON run (certification is spent at plan step 13).

suppressPackageStartupMessages(library(utils))
args_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
source(file.path(dirname(args_file), "..", "R", "budget_guard.R"))
a <- commandArgs(TRUE)
if (length(a) != 3) stop("usage: arm_first_guard.R <records.csv> <diag_ledger.csv> <k>")
rec_file <- a[1]; diag_file <- a[2]; k <- as.integer(a[3])
stopifnot(k %in% 1:5)

LINE <- 290; RESERVE <- 10
T1_SPENT <- 5.81
UPFRONT_RESERVED <- 2.0 + 6.23
CERT_PER_RUN <- 1.53
R_TOP <- 0.191; PLAN_B <- 0.47e6
RUN_TOP <- PLAN_B * R_TOP / 3600 + CERT_PER_RUN   # 26.47: band-top single run incl. certification

rec <- if (file.exists(rec_file)) read.csv(rec_file, stringsAsFactors = FALSE) else data.frame()
diag <- read.csv(diag_file, stringsAsFactors = FALSE)
if (!"alloc_core_h" %in% names(diag)) stop("diag ledger has no alloc_core_h column")
if (any(!is.finite(as.numeric(diag$alloc_core_h)) | as.numeric(diag$alloc_core_h) < 0))
  stop("diagnostic ledger has invalid allocated cost; reconcile before admission")
# Rows of jobs launched with --record (note token `recorded=<file>:<run_id>`) are already in the
# run records: exclude them from the diag sum (no double count).
if (nrow(rec)) guard_check_records(rec)
diag <- guard_drop_recorded_diag(diag, rec_file, rec)

baton <- if (nrow(rec)) rec[rec$arm == "pair" & grepl("-baton-", rec$run_id), , drop = FALSE] else rec
if (nrow(baton) && any(baton$status != "complete")) {
  cat(sprintf("STOP k=%d reason=an earlier BATON run is %s (pair counts as incomplete)\n",
              k, paste(unique(baton$status[baton$status != "complete"]), collapse = ",")))
  quit(status = 3)
}
done <- nrow(baton)
if (done != k - 1) stop(sprintf("expected %d completed BATON runs before run %d, found %d", k - 1, k, done))

spent <- (if (nrow(rec)) sum(as.numeric(rec$alloc_core_h)) else 0) +
  sum(as.numeric(diag$alloc_core_h)) + T1_SPENT + UPFRONT_RESERVED + CERT_PER_RUN * done

if (done == 0) {
  projection <- RUN_TOP                                       # probe: this run only, band-top cost
} else {
  c_run <- max(as.numeric(baton$alloc_core_h)) + CERT_PER_RUN
  projection <- (5 - done + 5) * 1.1 * c_run                  # remaining BATON runs + 5 cBO runs
}
check <- spent + projection + RESERVE
cap <- LINE - RESERVE - spent
verdict <- if (check <= LINE) "ADMIT" else "STOP"
cat(sprintf("%s k=%d spent=%.2f projection=%.2f check=%.2f line=%d cap=%.2f\n",
            verdict, k, spent, projection, check, LINE, cap))
quit(status = if (verdict == "ADMIT") 0 else 3)
