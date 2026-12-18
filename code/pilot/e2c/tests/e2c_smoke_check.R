# e2c_smoke_check.R -- acceptance of the E2c smoke (pilot/e2c/cluster/submit_e2c.sh smoke). Exit 0 only if every check
# passes; every failure is listed. Reads the smoke root only; writes <smoke_root>/SMOKECHECK.md and the smoke analysis
# under <smoke_root>/analysis (labelled SMOKE ONLY).
#   Rscript e2c_smoke_check.R <smoke_root> <E2C_FREEZE.md> <e2_primary_summary.csv>
# Checks
#  J  every expected job has a record with status complete (7 jobs: 5 searches, 2 certifications)
#  E  engine: in every process that simulated, ENGINE.txt names build 7565a17 and the M4 patch; no ENGINE-FAIL.txt;
#     every engine_echo.tsv row is engine_ok; every ok row's echo is exactly P6 (1 call, F 6, option TRUE, frame F 6,
#     frame option TRUE, build 7565a17, expected library) + dropout off (1 call, switch off, FALSE passed, workers FALSE)
#  C  per run, the echo calls (num_simulations of every ok call over the run's jobs) equal the ledger's simulated rows
#     (R of every row with R > 0), as multisets: the echo covered every simulator call that reached the ledger
#  L  ledger: R in {300, 1000} (test R), git_sha_F0 = freeze F0, no errored row
#  K  certification: every state cert carries the E2c rule (Clopper-Pearson, alpha of the freeze); 10 cert rows per
#     certified design at seeds 6901-6910; the status recomputed here from the ledger counts with qbeta equals the state's
#  S  smoke labels present in every run state (E2c TEST ONLY)
#  A  the E2c analysis (pilot/e2c/analysis_e2c.R) runs on the smoke and writes its tables and the E2 vs E2c ranking
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
if (length(a) < 3) stop("usage: e2c_smoke_check.R <smoke_root> <E2C_FREEZE.md> <e2_summary.csv>")
SR <- normalizePath(a[1]); FZ <- a[2]; E2S <- a[3]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
fl <- readLines(FZ); fz <- function(k) trimws(sub(paste0("^", k, ":"), "", grep(paste0("^", k, ":"), fl, value = TRUE)))
ALPHA <- as.numeric(fz("E2C_ALPHA")); F0 <- fz("E2C_F0_SHA"); ET7 <- substr(fz("E2C_ET_SHA"), 1, 7)
bad <- character(0); note <- character(0)
fail <- function(...) bad <<- c(bad, sprintf(...))
RUNS <- data.frame(run_id = c("S-baton-6601", "S-cbo-6602", "S-pso-6603", "S-ga-6604", "S-sa-6605"),
                   method = c("baton", "cbo", "pso", "ga", "sa"), seed = 6601:6605, stringsAsFactors = FALSE)
JOBS <- c(RUNS$run_id, "CERT-S-baton-6601", "CERT-S-pso-6603")
CSEEDS <- 6901:6910

# J
for (j in JOBS) {
  f <- file.path(SR, "production", "records", paste0(j, ".csv"))
  if (!file.exists(f)) { fail("J %s: no job record", j); next }
  r <- utils::read.csv(f, stringsAsFactors = FALSE)
  if (!identical(r$status, "complete")) fail("J %s: record status %s (%s)", j, r$status, r$reason)
  note <- c(note, sprintf("job %s: %s, wall %.0f s, %.3f allocated core-h", j, r$status, r$wall_s, r$alloc_core_h))
}

# E
re <- sprintf("^p6\\[calls=1 F=6 opt=TRUE workers=[1-9][0-9]* frameF=6 frameOpt=TRUE build=%s lib=expected\\] dropout\\[calls=1 switch=off passed=FALSE workers=[1-9][0-9]* seen=FALSE\\]$", ET7)
edirs <- list.dirs(file.path(SR, "jobs", "engine"), recursive = TRUE)
edirs <- edirs[grepl("/pid[0-9]+$", edirs)]
if (!length(edirs)) fail("E: no engine directory under jobs/engine")
echo_all <- list()
for (d in edirs) {
  job <- basename(dirname(d))
  if (file.exists(file.path(d, "ENGINE-FAIL.txt"))) fail("E %s: ENGINE-FAIL.txt: %s", d, paste(readLines(file.path(d, "ENGINE-FAIL.txt")), collapse = " "))
  en <- if (file.exists(file.path(d, "ENGINE.txt"))) readLines(file.path(d, "ENGINE.txt")) else character(0)
  if (!any(grepl(paste0("build ", fz("E2C_ET_SHA"), " M4 patch ", fz("E2C_M4_PATCH_MD5")), en))) fail("E %s: ENGINE.txt lacks build / M4 patch", d)
  sm <- file.path(d, "SUMMARY.txt")
  if (!file.exists(sm) || !grepl(" 0 engine failure", readLines(sm)[1])) fail("E %s: SUMMARY.txt missing or reports a failure", d)
  ef <- file.path(d, "engine_echo.tsv")
  if (!file.exists(ef)) next                                # a process that made no simulator call (dry pass, analysis)
  e <- utils::read.delim(ef, stringsAsFactors = FALSE)
  e$job <- job
  if (!all(e$engine_ok %in% TRUE)) fail("E %s: %d echo row(s) not engine_ok", d, sum(!(e$engine_ok %in% TRUE)))
  ok <- e$status == "ok"
  if (any(!grepl(re, e$engine_echo[ok]))) fail("E %s: %d ok call(s) with a non-P6/dropout-off echo, e.g. %s", d,
                                             sum(!grepl(re, e$engine_echo[ok])), e$engine_echo[ok][!grepl(re, e$engine_echo[ok])][1])
  if (any(!ok)) note <- c(note, sprintf("%s: %d simulator error call(s)", d, sum(!ok)))
  echo_all[[d]] <- e
}
echo_all <- do.call(rbind, echo_all)
note <- c(note, sprintf("engine: %d process dir(s), %d simulator calls echoed, %d ok", length(edirs), nrow(echo_all) %||% 0L,
                        sum(echo_all$status == "ok")))

# C, L, K, S
cp_lo <- function(x, n, al) if (x <= 0) 0 else stats::qbeta(al, x, n - x + 1)
cp_hi <- function(x, n, al) if (x >= n) 1 else stats::qbeta(1 - al, x + 1, n - x)
for (i in seq_len(nrow(RUNS))) {
  r <- RUNS$run_id[i]; dir <- file.path(SR, r)
  if (!file.exists(file.path(dir, "sim_ledger.csv"))) { fail("C %s: no ledger", r); next }
  d <- utils::read.csv(file.path(dir, "sim_ledger.csv"), stringsAsFactors = FALSE, colClasses = c(git_sha_F0 = "character"))
  st <- readRDS(file.path(dir, "run_state.rds"))
  ej <- echo_all[grepl(paste0("^ll_(CERT-)?", r, "_"), echo_all$job) & echo_all$status == "ok", , drop = FALSE]
  a1 <- sort(as.integer(ej$num_simulations)); a2 <- sort(as.integer(d$R[d$R > 0 & !(d$error_flag %in% TRUE)]))
  if (!identical(a1, a2)) fail("C %s: echo calls (n %d, R %s) != ledger simulated rows (n %d, R %s)", r, length(a1),
                               paste(unique(a1), collapse = "/"), length(a2), paste(unique(a2), collapse = "/"))
  note <- c(note, sprintf("%s: %d ledger rows (%s), %d echoed calls", r, nrow(d), paste(names(table(d$purpose)), table(d$purpose), sep = " ", collapse = ", "), length(a1)))
  if (!all(d$R[d$R > 0] %in% c(300, 1000))) fail("L %s: R values %s (test R 300 / 1000 expected)", r, paste(unique(d$R), collapse = ","))
  if (!all(d$git_sha_F0 == F0)) fail("L %s: git_sha_F0 not the freeze F0", r)
  if (any(d$error_flag %in% TRUE)) fail("L %s: %d errored ledger row(s)", r, sum(d$error_flag %in% TRUE))
  if (!any(grepl("E2c TEST ONLY", st$meta$smoke_labels))) fail("S %s: no E2c smoke label in run state", r)
  for (k in names(st$certs)) {
    ce <- st$certs[[k]]
    if (is.null(ce$constraints$cp_alpha) || !isTRUE(all(abs(ce$constraints$cp_alpha - ALPHA) < 1e-15)) ||
        !identical(ce$status, if (all(ce$constraints$cp_ok)) "certified" else if (all(ce$constraints$point_ok)) "unresolved" else "not certified"))
      fail("K %s: cert table not from the E2c rule (cp_alpha %s)", r, paste(ce$constraints$cp_alpha, collapse = ","))
    cr <- d[d$row_id %in% ce$rows & d$purpose == "cert", , drop = FALSE]
    if (nrow(cr) != 10 || !setequal(cr$seed, CSEEDS)) fail("K %s design: %d cert rows, seeds %s", r, nrow(cr), paste(range(cr$seed), collapse = "-"))
    N <- sum(cr$n_rep); xp <- sum(round(cr$power * cr$n_rep)); xt <- sum(round(cr$type1 * cr$n_rep))
    ll <- cp_lo(xp, N, ALPHA); ul <- cp_hi(xt, N, ALPHA)
    s2 <- if (ll >= 0.80 && ul <= 0.10) "certified" else if (xp / N >= 0.80 && xt / N <= 0.10) "unresolved" else "not certified"
    if (!identical(s2, ce$status)) fail("K %s: recomputed status %s != state %s", r, s2, ce$status)
    note <- c(note, sprintf("%s cert: N %d, power %.4f (LL %.4f), type I %.4f (UL %.4f) -> %s", r, N, xp / N, ll, xt / N, ul, ce$status))
  }
}
if (!length(Filter(function(r) length(readRDS(file.path(SR, r, "run_state.rds"))$certs) > 0,
                   RUNS$run_id[file.exists(file.path(SR, RUNS$run_id, "run_state.rds"))]))) fail("K: no certified design anywhere in the smoke")

# A
rf <- tempfile(fileext = ".csv"); utils::write.csv(RUNS, rf, row.names = FALSE)
Sys.setenv(PILOT_ROOT = normalizePath(file.path(here, "..", "..")))
src <- normalizePath(file.path(here, "..", "analysis_e2c.R"))
oa <- tryCatch({ source(src); analysis_e2c_run(SR, file.path(SR, "production"), file.path(SR, "analysis"), FZ, E2S, RUNS,
                                              "E2c smoke", cert_seeds = CSEEDS, cert_R = 1000L) }, error = function(e) e)
if (inherits(oa, "error")) fail("A: analysis failed: %s", conditionMessage(oa)) else {
  for (f in c("run_policy.csv", "summary.csv", "cost_table.csv", "reconciliation.csv", "e2_vs_e2c_ranking.csv", "e2_analysis.md"))
    if (!file.exists(file.path(SR, "analysis", f))) fail("A: %s not written", f)
  note <- c(note, sprintf("analysis: %d allow-listed, %d complete, %d run-policy rows, %d ranking rows; reconciliation mismatches %d (expected in a smoke: budgets and policies are reduced)",
                          nrow(oa$resolution), sum(oa$resolution$resolution == "complete"), nrow(oa$run_policy), nrow(oa$ranking), sum(!oa$reconciliation$match)))
}

out <- c(sprintf("# E2c smoke check %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), "", sprintf("root %s", SR), "",
         "## Notes", "", paste0("- ", note), "", "## Failures", "", if (length(bad)) paste0("- ", bad) else "none", "",
         sprintf("SMOKECHECK: %s (%d failure(s))", if (length(bad)) "FAIL" else "PASS", length(bad)))
writeLines(out, file.path(SR, "SMOKECHECK.md")); cat(out, sep = "\n")
quit(status = if (length(bad)) 1 else 0)
