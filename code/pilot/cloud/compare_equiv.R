# compare_equiv.R -- cloud equivalence gate (PI ruling 2026-10-21m Part 2), prespecified BEFORE any cloud run.
#   Rscript compare_equiv.R <cloud tag dir> <the shared university cluster verify_stageA dir> <out report.tsv>
# Exit 0 = PASS-BITWISE, 4 = PASS-NUMERICAL or PASS-STATISTICAL (see below; needs the report's note), 1 = FAIL.
#
# Cases (all re-run with the frozen task-table seed, R and worker count; inputs identical by construction):
#   equiv_1..4   M1 seamless, R = 200, 2 workers: frozen 422eb40 library, M1 default, M1 explicit exponential
#   equiv_5..8   M1 seamless, R = 10,000, 19 workers, per-chunk trial records
#   equiv_9, 10  M4 (corrected P6 engine, switch default) R25 seed 3025 and R27 seed 4025, R = 10,000, 19 workers
#                (R25, R27: type I 0.090-0.096, the near-boundary Scenario B designs)
#   stageA_m4_2, _10, _14, _18   M4 dropout OFF (the Tier 1 search model), seed 43001, R = 2,000, 19 workers, per-trial
#                records: R01 (ordinary, Scenario A), R23 (ordinary, Scenario B, longest wall), R25 and R27 (near the
#                type I boundary)
#
# RULE (written before the first cloud run; not changed after seeing results)
# Level 1, bitwise. A case is BITWISE when all hold:
#   (a) inputs: M4 designs_verify.rds identical() to the shared university cluster file (the object p6rep.R read);
#   (b) integer event counts equal (M4 power_count, type1_count; M1 power, type1, type1_between x R);
#   (c) every numeric outcome equal exactly: M4 rows.csv outcome and theta columns (==), and the stored result object
#       identical(); M1 result identical() for every sub-run;
#   (d) per-trial records (where written) identical after removing the process id: M4 T lines joined on
#       (hypothesis, simulation index), M4 S lines as a multiset; M1 per-chunk records matched on their RNG start digest;
#   (e) instrumentation as on the shared university cluster: M4 switch log and worker probes (default: absent/TRUE; off: off/FALSE).
#   All cases BITWISE -> PASS-BITWISE.
# Level 2, diagnosis of any non-bitwise case, from the per-trial records (rerun M4 default cases with the trial
#   instrument if needed). Implementation note: the script prints the Level 2 diagnostics but always exits with
#   status 1 on a non-bitwise result. PASS-NUMERICAL or PASS-STATISTICAL below is a coordinator judgment from those
#   diagnostics, reported to the PI under ruling 21m, never an automatic pass.
#   - "random streams diverge": some trial's RNG digest at trial start (M4 T-line rng0; M1 chunk start) differs.
#   - "deterministic numerics differ": every RNG digest equal, but an outcome differs.
#   Deterministic numerics: PASS-NUMERICAL only if every per-trial decision field (stop look, final n, events, stop
#     flags) is identical, all integer counts are identical and continuous summaries agree to relative 1e-9
#     (floating-point reassociation scale). Anything else FAILS: Monte Carlo error is not an admissible explanation
#     when the same simulated trials are reproduced.
#   Random streams diverge: the divergence source must be identified and shown not to be simulation logic (same
#     library md5s of R/ code, same RNGkind, same per-worker seeding call); then the prespecified statistical test:
#     for every case and every operating characteristic (power, type I; M1 also between-arm type I) a two-sided
#     two-proportion z test (independent streams), and for E0[N], E1[N] a z test on the difference of means using the
#     reported variances of the means; Holm correction over all tests at familywise 0.05. PASS-STATISTICAL iff no
#     Holm rejection; in addition the constraint classification (power >= 0.80, type I <= 0.10) must agree for every
#     case, and any disagreement is a FAIL pending investigation.
args <- commandArgs(TRUE); CL <- args[1]; LL <- args[2]; REP <- args[3]
rd <- function(f) tryCatch(readRDS(f), error = function(e) NULL)
csv <- function(f) tryCatch(utils::read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
out <- list(); add <- function(case, check, ok, detail = "") out[[length(out) + 1L]] <<- data.frame(case = case, check = check,
  result = if (isTRUE(ok)) "PASS" else "FAIL", detail = detail, stringsAsFactors = FALSE)
diag <- list()

# --- M1 ------------------------------------------------------------------------------------------------------------
m1_trials <- function(d) {
  fs <- list.files(file.path(d, "trials"), "^trials_.*\\.rds$", full.names = TRUE)
  x <- lapply(fs, function(f) { z <- readRDS(f); z$pid <- NULL; z })
  # records without a start field (null_between) would share a key; add a content hash so the order of
  # the per-worker files cannot affect the comparison (codex review of 7ee2c623)
  h <- function(z) { f <- tempfile(); on.exit(unlink(f)); saveRDS(z, f, compress = FALSE); unname(tools::md5sum(f)) }
  names(x) <- vapply(x, function(z) paste(z$kind, z$start, z$n_sim, h(z), sep = "|"), "")
  x[order(names(x))]
}
for (i in 1:8) {
  case <- sprintf("equiv_%d", i)
  subs <- if (i <= 4) c("frozen_frozen", "default_m1", "exponential_m1") else "default_m1"
  for (s in subs) {
    a <- rd(file.path(CL, case, s, "result.rds")); b <- rd(file.path(LL, "eqC1021", case, s, "result.rds"))
    ok <- !is.null(a) && !is.null(b) && identical(a$res, b$res)
    det <- if (!is.null(a) && !is.null(b)) sprintf("power %s/%s type1 %s/%s between %s/%s EN0 %s/%s",
      format(a$row$power), format(b$row$power), format(a$row$type1), format(b$row$type1), format(a$row$type1_between),
      format(b$row$type1_between), format(a$row$EN_null, digits = 12), format(b$row$EN_null, digits = 12)) else "missing output"
    add(case, paste0(s, " result identical()"), ok, det)
    if (!is.null(a) && !is.null(b) && !is.null(a$log)) add(case, paste0(s, " switch log as the shared university cluster"), identical(a$log$echo, b$log$echo),
                                                          paste(unique(a$log$echo), collapse = ","))
    if (!is.null(a) && !is.null(b)) diag[[paste(case, s)]] <- list(kind = "m1", R = a$row$R, a = a$row, b = b$row)
  }
  if (i >= 5) {
    ta <- m1_trials(file.path(CL, case, "default_m1")); tb <- m1_trials(file.path(LL, "eqC1021", case, "default_m1"))
    same_keys <- identical(names(ta), names(tb))
    add(case, "per-chunk trial records identical (pid removed)", same_keys && identical(unname(ta), unname(tb)),
        sprintf("%d/%d chunks; RNG start digests %s", length(ta), length(tb), if (same_keys) "all equal" else
          sprintf("%d of %d the shared university cluster digests found", sum(names(tb) %in% names(ta)), length(tb))))
  }
}

# --- M4 ------------------------------------------------------------------------------------------------------------
ocols <- c("power", "type1", "power_count", "type1_count", "n_rep", "EN_null", "EN_alt", "EN_null_var", "EN_alt_var",
           "PET_fut_null", "PET_fut_alt", "PET_eff_null", "PET_eff_alt", "objective_weighted_EN_N", "fut_before_full_null",
           "fut_after_full_preT_null", "fut_after_full_postT_null", "fut_before_full_alt", "fut_after_full_preT_alt",
           "fut_after_full_postT_alt")
read_tr <- function(d) {
  fs <- list.files(file.path(d, "trials"), "^trials_[0-9]+\\.tsv$", full.names = TRUE)
  if (!length(fs)) return(NULL)
  L <- unlist(lapply(fs, readLines, warn = FALSE))
  sp <- strsplit(L, "\t", fixed = TRUE)
  T <- do.call(rbind, lapply(sp[vapply(sp, `[`, "", 1) == "T"], function(z) z[-2]))
  S <- vapply(sp[vapply(sp, `[`, "", 1) == "S"], function(z) paste(z[-2], collapse = "\t"), "")
  T <- as.data.frame(T, stringsAsFactors = FALSE)
  names(T) <- c("tag", "hyp", "chunk", "sim", "rng0", "final_time", "arms", "n", "events", "stop_eff", "stop_fut", "eff",
                "fut", "random_dropout")
  list(T = T[order(T$hyp, as.integer(T$sim)), ], S = sort(S))
}
m4_cases <- c("equiv_9", "equiv_10", "stageA_m4_2", "stageA_m4_10", "stageA_m4_14", "stageA_m4_18")
ll_dir <- function(case) file.path(LL, if (startsWith(case, "equiv")) "eqC1021" else "saC1021", case)
for (case in m4_cases) {
  cd <- file.path(CL, case); ld <- ll_dir(case)
  add(case, "input designs_verify.rds identical()", identical(rd(file.path(cd, "designs_verify.rds")), rd(file.path(ld, "designs_verify.rds"))))
  a <- csv(file.path(cd, "rows.csv")); b <- csv(file.path(ld, "rows.csv"))
  if (is.null(a) || is.null(b)) { add(case, "rows.csv present", FALSE, "missing"); next }
  add(case, "no error flag", !a$error_flag, a$error_msg)
  add(case, "counts equal", a$power_count == b$power_count && a$type1_count == b$type1_count,
      sprintf("power %d/%d type1 %d/%d (cloud/the shared university cluster) of R = %d", a$power_count, b$power_count, a$type1_count, b$type1_count, a$R))
  th <- grep("^theta_", names(b), value = TRUE)
  neq <- c(ocols, th)[!mapply(function(u, v) identical(u, v) || (is.na(u) && is.na(v)), a[c(ocols, th)], b[c(ocols, th)])]
  rel <- vapply(ocols, function(cn) { u <- a[[cn]]; v <- b[[cn]]; if (is.na(u) && is.na(v)) 0 else if (v == 0) abs(u) else abs(u - v) / abs(v) }, 0)
  add(case, "all outcome and theta columns equal exactly", !length(neq),
      if (length(neq)) sprintf("differ: %s; max rel %.3g", paste(neq, collapse = ","), max(rel)) else "max rel 0")
  fa <- list.files(cd, "^row_.*\\.rds$", full.names = TRUE); fb <- list.files(ld, "^row_.*\\.rds$", full.names = TRUE)
  ra <- if (length(fa) == 1) rd(fa) else NULL; rb <- if (length(fb) == 1) rd(fb) else NULL
  add(case, "stored metrics object identical()", !is.null(ra) && !is.null(rb) && identical(ra$res, rb$res))
  if (!is.null(ra) && !is.null(rb)) add(case, "split (futility timing) identical()", identical(ra$split, rb$split))
  la <- tryCatch(utils::read.delim(file.path(cd, "switch_calls.tsv"), header = FALSE, colClasses = "character"), error = function(e) NULL)
  lb <- tryCatch(utils::read.delim(file.path(ld, "switch_calls.tsv"), header = FALSE, colClasses = "character"), error = function(e) NULL)
  pv <- function(d) unlist(lapply(list.files(file.path(d, "probe"), full.names = TRUE), function(f) utils::read.delim(f, header = FALSE, colClasses = "character")$V3))
  add(case, "switch log and worker probes as the shared university cluster", !is.null(la) && identical(la$V3, lb$V3) && identical(la$V4, lb$V4) &&
        identical(sort(unique(pv(cd))), sort(unique(pv(ld)))) && length(pv(cd)) >= 2,
      sprintf("switch %s echo %s; probes %s (%d files)", paste(unique(la$V3), collapse = ","), paste(unique(la$V4), collapse = ","),
              paste(unique(pv(cd)), collapse = ","), length(list.files(file.path(cd, "probe")))))
  tb <- read_tr(ld)
  if (!is.null(tb)) {
    ta <- read_tr(cd)
    if (is.null(ta)) add(case, "per-trial records identical", FALSE, "no cloud trial records") else {
      m <- merge(ta$T, tb$T, by = c("hyp", "sim"), suffixes = c(".c", ".l"))
      flds <- c("chunk", "rng0", "final_time", "arms", "n", "events", "stop_eff", "stop_fut", "eff", "fut", "random_dropout")
      dif <- vapply(flds, function(f) sum(m[[paste0(f, ".c")]] != m[[paste0(f, ".l")]]), 0)
      add(case, "per-trial records identical (T lines joined on hypothesis x simulation)",
          nrow(m) == nrow(tb$T) && nrow(ta$T) == nrow(tb$T) && all(dif == 0),
          sprintf("%d/%d trials matched; fields differing: %s", nrow(m), nrow(tb$T),
                  if (all(dif == 0)) "none" else paste(sprintf("%s %d", names(dif)[dif > 0], dif[dif > 0]), collapse = ", ")))
      add(case, "interim look records identical (S lines, multiset)", identical(ta$S, tb$S), sprintf("%d/%d lines", length(ta$S), length(tb$S)))
      diag[[case]] <- list(kind = "m4", rng_diverge = any(m$rng0.c != m$rng0.l), a = a, b = b)
    }
  } else diag[[case]] <- list(kind = "m4", rng_diverge = NA, a = a, b = b)
  add(case, "wall (info)", TRUE, sprintf("cloud %.1f s, the shared university cluster %.1f s, workers %d/%d", a$wall_s, b$wall_s, a$cpus, b$cpus))
}

res <- do.call(rbind, out)
utils::write.table(res, REP, sep = "\t", quote = FALSE, row.names = FALSE)
nf <- sum(res$result == "FAIL")
cat(sprintf("%-14s %-6s %-70s %s\n", res$case, res$result, res$check, res$detail), sep = "")
if (nf == 0) { cat(sprintf("CLOUD-EQUIV: PASS-BITWISE (%d checks, 0 failed)\n", nrow(res))); quit(status = 0) }
cat(sprintf("CLOUD-EQUIV: NOT BITWISE (%d checks, %d failed); Level 2 diagnosis follows\n", nrow(res), nf))
for (k in names(diag)) if (identical(diag[[k]]$kind, "m4")) cat(sprintf("  %s: random streams %s\n", k,
  if (is.na(diag[[k]]$rng_diverge)) "not instrumented (rerun with --vinstrument trial)" else if (diag[[k]]$rng_diverge) "DIVERGE" else "identical (deterministic numerics)"))
# prespecified statistical comparison (applies only if streams diverge; computed for every case for the record)
zp <- function(x1, x2, n) { p <- (x1 + x2) / (2 * n); se <- sqrt(2 * p * (1 - p) / n); if (se == 0) 1 else 2 * pnorm(-abs(x1 / n - x2 / n) / se) }
zm <- function(m1, m2, v1, v2) { se <- sqrt(v1 + v2); if (!is.finite(se) || se == 0) (if (m1 == m2) 1 else 0) else 2 * pnorm(-abs(m1 - m2) / se) }
st <- list()
for (k in names(diag)) { d <- diag[[k]]; a <- d$a; b <- d$b
  if (d$kind == "m4") {
    st[[length(st) + 1]] <- data.frame(case = k, oc = c("power", "type1", "EN_null", "EN_alt"),
      cloud = c(a$power, a$type1, a$EN_null, a$EN_alt), cluster = c(b$power, b$type1, b$EN_null, b$EN_alt),
      p = c(zp(a$power_count, b$power_count, a$R), zp(a$type1_count, b$type1_count, a$R),
            zm(a$EN_null, b$EN_null, a$EN_null_var, b$EN_null_var), zm(a$EN_alt, b$EN_alt, a$EN_alt_var, b$EN_alt_var)),
      class_agree = c(rep((a$power >= 0.80 && a$type1 <= 0.10) == (b$power >= 0.80 && b$type1 <= 0.10), 4)))
  } else if (d$R >= 10000) {
    st[[length(st) + 1]] <- data.frame(case = k, oc = c("power", "type1", "type1_between"),
      cloud = c(a$power, a$type1, a$type1_between), cluster = c(b$power, b$type1, b$type1_between),
      p = c(zp(round(a$power * a$R), round(b$power * b$R), a$R), zp(round(a$type1 * a$R), round(b$type1 * b$R), a$R),
            zp(round(a$type1_between * a$R), round(b$type1_between * b$R), a$R)),
      class_agree = rep((a$power >= 0.80 && a$type1 <= 0.10) == (b$power >= 0.80 && b$type1 <= 0.10), 3))
  } }
st <- do.call(rbind, st); st$p_holm <- p.adjust(st$p, "holm")
print(st, row.names = FALSE)
utils::write.table(st, sub("\\.tsv$", "_stat.tsv", REP), sep = "\t", quote = FALSE, row.names = FALSE)
cat(sprintf("Statistical comparison: %d Holm rejections at 0.05; classification disagreements %d (decisive only if streams diverge)\n",
            sum(st$p_holm < 0.05), sum(!st$class_agree)))
# Any result that is not bitwise identical fails the automatic gate (status 1). The diagnostics above go to the
# coordinator, and under ruling 21m a discrepancy is investigated and reported, not accepted automatically.
quit(status = 1)
