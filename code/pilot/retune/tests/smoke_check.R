# smoke_check.R -- checks a retune search (or selcheck/certify) directory, call by call:
#   1. every wrapper call echoed P6 (one run_scenarios call per evaluation, F 6, looks_stop_at_final TRUE, every worker
#      on the 7565a17 build with frame F 6 and option TRUE) and dropout off (switch off, FALSE passed, every worker saw
#      FALSE); engine_ok TRUE on every row
#   2. weights in the wrapper closure = the expected explicit mapping for the scenario (not raw-CSV values)
#   3. on every successful call: EN = w_null E0[N] + w_alt E1[N], and weighted_EN_N equals the F0 formula
#      (sim_fun_evolveTrial_unified.R:452-527) with the closure weights and normalization bounds
#   4. seeds: BO calls use seed + eval counter (consecutive), gate calls seed + 15001..15010
#   Rscript smoke_check.R <dir> [<dir> ...]     prints PASS/FAIL lines; exit status 1 on any FAIL
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE); nf <- 0L
W <- rbind(cohortA_H0_fut = c(0.01, 1, 0), cohortA_admissible_fut = c(0.5, 1, 0), cohortA_minimax_fut = c(0.99, 0.5, 0.5),
           doublet_triplet_H0_fut = c(0.01, 1, 0), doublet_triplet_admissible_fut = c(0.5, 1, 0),
           doublet_triplet_minimax_fut = c(0.99, 0.5, 0.5), doublet_triplet_admissible_N_fut = c(0.75, 1, 0),
           doublet_triplet_balanced_fut = c(0.01, 0.5, 0.5))
rep_ <- function(ok, msg) { cat(sprintf("%s %s\n", if (ok) "PASS" else "FAIL", msg)); if (!ok) nf <<- nf + 1L }
for (d in a) {
  m <- readLines(file.path(d, "manifest.txt")); h <- strsplit(m[1], " ")[[1]]; kv <- function(k) h[match(k, h) + 1]
  sid <- kv("scenario"); seed <- as.integer(kv("seed")); task <- kv("task")
  nb <- jsonlite::fromJSON(sub("^normalization_bounds ", "", grep("^normalization_bounds ", m, value = TRUE)))
  ev <- utils::read.csv(file.path(d, "evals.csv"), stringsAsFactors = FALSE); okc <- ev$status == "ok"
  tag <- sprintf("[%s %s %s]", basename(d), task, sid)
  rep_(nrow(ev) > 0 && all(ev$engine_ok), sprintf("%s engine_ok on all %d calls", tag, nrow(ev)))
  pat <- "^p6\\[calls=1 F=6 opt=TRUE workers=[1-9][0-9]* frameF=6 frameOpt=TRUE build=7565a17\\] dropout\\[calls=1 switch=off passed=FALSE workers=[1-9][0-9]* seen=FALSE\\]$"
  rep_(all(grepl(pat, ev$engine_echo[okc])), sprintf("%s echo 'P6 F=6 opt=TRUE + dropout off (FALSE)' on every successful call (%d)", tag, sum(okc)))
  rep_(all(abs(ev$w_N - W[sid, 1]) < 1e-12 & abs(ev$w_null - W[sid, 2]) < 1e-12 & abs(ev$w_alt - W[sid, 3]) < 1e-12 &
           abs(ev$w_EN - (1 - W[sid, 1])) < 1e-12), sprintf("%s weights w_N %.2f w_null %.2f w_alt %.2f on every call", tag, W[sid, 1], W[sid, 2], W[sid, 3]))
  e <- ev[okc, ]
  rep_(all(abs(e$EN - (e$w_null * e$EN_null + e$w_alt * e$EN_alt)) < 1e-9), sprintf("%s EN = w_null E0[N] + w_alt E1[N] on %d calls", tag, nrow(e)))
  nmin <- nb$bounds_total_n_min %||% 40; nmax <- nb$bounds_total_n_max %||% 200
  emin <- nb$bounds_EN_min %||% (0.3 * nmin); emax <- nb$bounds_EN_max %||% (0.8 * nmax)
  en <- pmax(0, pmin(1, (e$EN - emin) / (emax - emin))); nn <- pmax(0, pmin(1, (e$total_n - nmin) / (nmax - nmin)))
  o <- e$w_EN * en + e$w_N * nn; o <- ifelse(e$w_N > e$w_EN, o * (nmax - nmin) + nmin, o * (emax - emin) + emin)
  rep_(all(abs(o - e$weighted_EN_N) < 1e-8), sprintf("%s weighted_EN_N = F0 formula with closure weights on %d calls (max abs diff %.2e)", tag, nrow(e), max(abs(o - e$weighted_EN_N))))
  if (all(ev$phase == "search")) {
    b <- ev$seed[ev$site == "bo"]; g <- ev$seed[ev$site == "gate"]
    rep_(length(b) > 0 && all(diff(b) == 1) && b[1] > seed && b[1] <= seed + 4, sprintf("%s BO seeds consecutive from %d (seed %d + eval counter)", tag, b[1], seed))
    rep_(length(g) > 0 && all(g - seed >= 15001 & g - seed <= 15010), sprintf("%s gate seeds %d-%d = seed + 15001..15010", tag, min(g), max(g)))
  }
}

cat(sprintf("%d FAIL\n", nf)); quit(status = if (nf) 1 else 0)
