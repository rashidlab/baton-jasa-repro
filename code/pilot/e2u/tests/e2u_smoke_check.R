# e2u_smoke_check.R -- acceptance of the E2u smoke (pilot/e2u/cluster/submit_e2u.sh smoke), adapted from
# pilot/e2c/tests/e2c_smoke_check.R. Exit 0 only if every check passes; every failure is listed. Reads the smoke root only;
# writes <smoke_root>/SMOKECHECK.md and the smoke analysis under <smoke_root>/analysis (labelled SMOKE ONLY).
#   Rscript e2u_smoke_check.R <smoke_root> <E2C_FREEZE.md> <E2U_FREEZE.md> <e2c_primary_dir>
# Checks
#  J  every expected job has a record with status complete (6 jobs: 3 searches, 3 certifications)
#  E  engine (item 5): as E2c, in every process that simulated: ENGINE.txt names build 7565a17 and the M4 patch (the Tier 1
#     md5 lines), no ENGINE-FAIL.txt, every engine_echo.tsv row engine_ok with the P6 + dropout-off echo
#  C  per run, the echo calls equal the ledger's simulated rows (multisets of R)
#  L  ledger: R in {300, 1000} (test R), git_sha_F0 = E2c freeze F0, no errored row
#  K  certification: every state cert carries the E2u family alpha (E2U_ALPHA); 10 cert rows per design at seeds 6901-6910;
#     the status recomputed from the ledger counts with qbeta equals the state's; exactly 1 design per run (P0u only)
#  S  E2c TEST ONLY label in every run state
#  U  E2u: meta$e2u active; policy P0 only, labelled P0u (PI ruling 2026-10-24); history has point_feasible; P0u = argmin raw
#     objective over non-errored rows; no re-screen row in the ledger; the job logs say E2U ACTIVE; the
#     E0[N]/E1[N] capture has one row per simulated ledger row
#  D  seeds (item 6): search seeds seed x 1e5 + i
#  P  ports (item 10): the three searches overlapped in time (at least one pair) and every overlapping pair used distinct
#     ports, all in 11500-11999 (free-port check of job_e2u.sbatch)
#  A  pilot/e2u/analysis_e2u.R runs on the smoke (--runs) and writes its tables
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
if (length(a) < 4) stop("usage: e2u_smoke_check.R <smoke_root> <E2C_FREEZE.md> <E2U_FREEZE.md> <e2c_primary_dir>")
SR <- normalizePath(a[1]); FZC <- a[2]; FZU <- a[3]; PDIR <- a[4]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
rd <- function(f) { l <- readLines(f); function(k) trimws(sub(paste0("^", k, ":"), "", grep(paste0("^", k, ":"), l, value = TRUE))) }
fzc <- rd(FZC); fzu <- rd(FZU)
ALPHA <- as.numeric(fzu("E2U_ALPHA")); F0 <- fzc("E2C_F0_SHA"); ET7 <- substr(fzc("E2C_ET_SHA"), 1, 7)
bad <- character(0); note <- character(0)
fail <- function(...) bad <<- c(bad, sprintf(...))
RUNS <- data.frame(run_id = c("S-pso-6621", "S-ga-6622", "S-sa-6623"), method = c("pso", "ga", "sa"), seed = 6621:6623,
                   stringsAsFactors = FALSE)
JOBS <- c(RUNS$run_id, paste0("CERT-", RUNS$run_id))
CSEEDS <- 6901:6910

# J
recs <- list()
for (j in JOBS) {
  f <- file.path(SR, "production", "records", paste0(j, ".csv"))
  if (!file.exists(f)) { fail("J %s: no job record", j); next }
  r <- utils::read.csv(f, stringsAsFactors = FALSE); recs[[j]] <- r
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
  if (!any(grepl(paste0("build ", fzc("E2C_ET_SHA"), " M4 patch ", fzc("E2C_M4_PATCH_MD5")), en))) fail("E %s: ENGINE.txt lacks build / M4 patch", d)
  if (!any(grepl(paste0("p6r_protocol.R ", fzc("E2C_P6R_PROTOCOL_MD5"), "; verify_m4_switch.R ", fzc("E2C_M4_SWITCH_MD5")), en))) fail("E %s: ENGINE.txt lacks the Tier 1 md5 lines", d)
  sm <- file.path(d, "SUMMARY.txt")
  if (!file.exists(sm) || !grepl(" 0 engine failure", readLines(sm)[1])) fail("E %s: SUMMARY.txt missing or reports a failure", d)
  ef <- file.path(d, "engine_echo.tsv")
  if (!file.exists(ef)) next
  e <- utils::read.delim(ef, stringsAsFactors = FALSE); e$job <- job
  if (!all(e$engine_ok %in% TRUE)) fail("E %s: %d echo row(s) not engine_ok", d, sum(!(e$engine_ok %in% TRUE)))
  ok <- e$status == "ok"
  if (any(!grepl(re, e$engine_echo[ok]))) fail("E %s: %d ok call(s) with a non-P6/dropout-off echo", d, sum(!grepl(re, e$engine_echo[ok])))
  echo_all[[d]] <- e
}
echo_all <- do.call(rbind, echo_all)
note <- c(note, sprintf("engine: %d process dir(s), %d simulator calls echoed, %d ok", length(edirs), nrow(echo_all) %||% 0L, sum(echo_all$status == "ok")))

# C, L, K, S, U, D
cp_lo <- function(x, n, al) if (x <= 0) 0 else stats::qbeta(al, x, n - x + 1)
cp_hi <- function(x, n, al) if (x >= n) 1 else stats::qbeta(1 - al, x + 1, n - x)
ports <- list()
for (i in seq_len(nrow(RUNS))) {
  r <- RUNS$run_id[i]; s <- RUNS$seed[i]; dir <- file.path(SR, r)
  if (!file.exists(file.path(dir, "sim_ledger.csv")) || !file.exists(file.path(dir, "run_state.rds"))) { fail("C %s: no ledger or state", r); next }
  d <- utils::read.csv(file.path(dir, "sim_ledger.csv"), stringsAsFactors = FALSE, colClasses = c(git_sha_F0 = "character", port = "character"))
  st <- readRDS(file.path(dir, "run_state.rds"))
  ej <- echo_all[grepl(paste0("^ll_(CERT-)?", r, "_"), echo_all$job) & echo_all$status == "ok", , drop = FALSE]
  a1 <- sort(as.integer(ej$num_simulations)); a2 <- sort(as.integer(d$R[d$R > 0 & !(d$error_flag %in% TRUE)]))
  if (!identical(a1, a2)) fail("C %s: echo calls (n %d) != ledger simulated rows (n %d)", r, length(a1), length(a2))
  note <- c(note, sprintf("%s: %d ledger rows (%s), %d echoed calls", r, nrow(d), paste(names(table(d$purpose)), table(d$purpose), sep = " ", collapse = ", "), length(a1)))
  if (!all(d$R[d$R > 0] %in% c(300, 1000))) fail("L %s: R values %s (test R 300 / 1000 expected)", r, paste(unique(d$R), collapse = ","))
  if (!all(d$git_sha_F0 == F0)) fail("L %s: git_sha_F0 not the freeze F0", r)
  if (any(d$error_flag %in% TRUE)) fail("L %s: %d errored ledger row(s)", r, sum(d$error_flag %in% TRUE))
  if (!any(grepl("E2c TEST ONLY", st$meta$smoke_labels))) fail("S %s: no E2c smoke label in run state", r)
  if (length(st$certs) != 1L) fail("K %s: %d certified designs (exactly 1 under P0u only)", r, length(st$certs))
  for (k in names(st$certs)) {
    ce <- st$certs[[k]]
    if (is.null(ce$constraints$cp_alpha) || !isTRUE(all(abs(ce$constraints$cp_alpha - ALPHA) < 1e-15)) ||
        !identical(ce$status, if (all(ce$constraints$cp_ok)) "certified" else if (all(ce$constraints$point_ok)) "unresolved" else "not certified"))
      fail("K %s: cert table not from the E2u family rule (cp_alpha %s)", r, paste(ce$constraints$cp_alpha, collapse = ","))
    cr <- d[d$row_id %in% ce$rows & d$purpose == "cert", , drop = FALSE]
    if (nrow(cr) != 10 || !setequal(cr$seed, CSEEDS)) fail("K %s design: %d cert rows", r, nrow(cr))
    N <- sum(cr$n_rep); xp <- sum(round(cr$power * cr$n_rep)); xt <- sum(round(cr$type1 * cr$n_rep))
    ll <- cp_lo(xp, N, ALPHA); ul <- cp_hi(xt, N, ALPHA)
    s2 <- if (ll >= 0.80 && ul <= 0.10) "certified" else if (xp / N >= 0.80 && xt / N <= 0.10) "unresolved" else "not certified"
    if (!identical(s2, ce$status)) fail("K %s: recomputed status %s != state %s", r, s2, ce$status)
    note <- c(note, sprintf("%s cert: N %d, power %.4f (LL %.4f), type I %.4f (UL %.4f) -> %s", r, N, xp / N, ll, xt / N, ul, ce$status))
  }
  # U
  h <- st$history
  if (!isTRUE(st$meta$e2u$active)) fail("U %s: run state lacks meta$e2u", r)
  if (!identical(st$policies, "P0") || !identical(names(st$selections), "P0 1")) fail("U %s: policies %s", r, paste(st$policies, collapse = ","))
  if (!identical(st$selections[["P0 1"]]$policy, "P0u")) fail("U %s: selection label", r)
  if (any(d$purpose == "rescreen") || length(st$rescreen)) fail("U %s: %d re-screen row(s) (none under P0u only)", r, sum(d$purpose == "rescreen"))
  if (!"point_feasible" %in% names(h)) fail("U %s: history lacks point_feasible", r)
  okh <- !(is.na(h$objective) | is.na(h$power) | is.na(h$type1)); o <- h[okh, ][order(h$objective[okh], h$eval_index[okh]), ]
  if (!identical(st$selections[["P0 1"]]$selected_eval_index, o$eval_index[1])) fail("U %s: P0u is not the raw argmin", r)
  logs <- list.files(file.path(SR, "jobs"), pattern = paste0("^ll_", r, "_[0-9]+\\.log$"), full.names = TRUE)
  if (!length(logs) || !any(grepl("^E2U ACTIVE", unlist(lapply(logs, readLines))))) fail("U %s: search job log lacks E2U ACTIVE", r)
  cf <- file.path(dir, "e2u_en_capture.csv")
  if (!file.exists(cf)) fail("U %s: no e2u_en_capture.csv", r) else {
    cap <- utils::read.csv(cf); if (nrow(cap) != length(a2) || anyNA(cap$EN_null)) fail("U %s: capture rows %d != simulated ledger rows %d (or NA)", r, nrow(cap), length(a2)) }
  note <- c(note, sprintf("%s: %d of %d search rows point-feasible; P0u eval %s (point feasible %s)", r, sum(h$point_feasible %in% TRUE), nrow(h),
                          st$selections[["P0 1"]]$selected_eval_index, h$point_feasible[h$eval_index == st$selections[["P0 1"]]$selected_eval_index]))
  # D
  ds <- d[d$purpose == "search", ]; ds <- ds[order(ds$eval_index), ]
  if (!identical(as.numeric(ds$seed), s * 1e5 + ds$eval_index)) fail("D %s: search seeds are not seed x 1e5 + i", r)
  ports[[r]] <- unique(ds$port)
}

# P
sr <- RUNS$run_id[RUNS$run_id %in% names(recs)]
if (length(sr) == 3) {
  ov <- 0L
  for (x in 1:2) for (y in (x + 1):3) {
    A <- recs[[sr[x]]]; B <- recs[[sr[y]]]
    if (A$start_epoch < B$end_epoch && B$start_epoch < A$end_epoch) { ov <- ov + 1L
      if (length(intersect(ports[[sr[x]]], ports[[sr[y]]]))) fail("P %s and %s overlapped and shared port %s", sr[x], sr[y], paste(intersect(ports[[sr[x]]], ports[[sr[y]]]), collapse = ",")) }
  }
  if (ov == 0L) fail("P: no two smoke searches overlapped in time (item 10 not exercised)")
  pu <- as.integer(unlist(ports)); if (anyNA(pu) || any(pu < 11500 | pu > 11999)) fail("P: ports %s outside 11500-11999", paste(pu, collapse = ","))
  note <- c(note, sprintf("ports: %s; overlapping search pairs %d", paste(names(ports), unlist(ports), sep = " ", collapse = ", "), ov))
} else fail("P: not all three search records present")

# A
rf <- tempfile(fileext = ".csv"); utils::write.csv(RUNS, rf, row.names = FALSE)
src <- normalizePath(file.path(here, "..", "analysis_e2u.R"))
oa <- tryCatch({ source(src); analysis_e2u_run(SR, file.path(SR, "analysis"), FZU, PDIR, RUNS, "E2u smoke") }, error = function(e) e)
if (inherits(oa, "error")) fail("A: analysis failed: %s", conditionMessage(oa)) else {
  for (f in c("e2u_run_policy.csv", "e2u_summary.csv", "e2u_baton_e2c.csv", "e2u_analysis.md"))
    if (!file.exists(file.path(SR, "analysis", f))) fail("A: %s not written", f)
  note <- c(note, sprintf("analysis: %d run-policy rows (%d complete), %d BATON rows", nrow(oa$run_policy), sum(oa$run_policy$status == "complete"), nrow(oa$baton)))
}

out <- c(sprintf("# E2u smoke check %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), "", sprintf("root %s", SR), "",
         "## Notes", "", paste0("- ", note), "", "## Failures", "", if (length(bad)) paste0("- ", bad) else "none", "",
         sprintf("SMOKECHECK: %s (%d failure(s))", if (length(bad)) "FAIL" else "PASS", length(bad)))
writeLines(out, file.path(SR, "SMOKECHECK.md")); cat(out, sep = "\n")
quit(status = if (length(bad)) 1 else 0)
