# verify_readout_B.R -- Stage B readout (PI ruling 2026-10-21j; freeze VERIFY_FREEZE.md Section 6). Pools counts per
# design across the frozen Stage B seeds and applies the frozen criteria; nothing here is tuned to the outcomes.
#   Rscript verify_readout_B.R --m4 <dir>[,<dir>] --m1 <dir>[,<dir>] --tasks <verify_tasks.tsv> --freeze <VERIFY_FREEZE.md>
#       --spend <core-h> --out <dir>
# A second directory per model is only for the one logged infrastructure rerun on the same seeds (Section 6): each
# task must have exactly one valid output across the directories, otherwise its design is "unresolved".
# Criteria (Section 6, the P6 convention p6rep_summarize.R:33-34, 85-92): exact one-sided Clopper-Pearson limits on
# pooled counts, power lower limit qbeta(alpha, x, n - x + 1), type I upper limit qbeta(1 - alpha, x + 1, n - x),
# alpha = 0.05 / m. Families F1 (R01 R02 R03 R23 R24 R25, m = 24), F2 (R27 R28, m = 4), F3 (R04 R26, m = 4): certified
# iff power LL >= 0.80 and type I UL <= 0.10. F4 (four seamless designs, m = 12): certified iff power LL >= 0.80, type
# I UL <= 0.10 and between-arm type I UL <= 0.10. Verdict per design: certified, not certified, or unresolved (any
# task missing, errored, duplicated or not a Stage B run). Dominance as P6 (p6rep_summarize.R:125-131), pairs #27 vs
# #25 and #28 vs #24. Pr(convert | H0) <= 0.50 and Pr(convert | H1) >= 0.50 reported pointwise (one-sided 95% CP),
# outside F4, deciding nothing.
a <- commandArgs(TRUE)
opt <- function(f) { i <- match(f, a); if (is.na(i)) stop("missing ", f); a[i + 1] }
D4 <- strsplit(opt("--m4"), ",")[[1]]; D1 <- strsplit(opt("--m1"), ",")[[1]]
TT <- utils::read.delim(opt("--tasks"), stringsAsFactors = FALSE); FZ <- opt("--freeze")
SP <- suppressWarnings(as.numeric(opt("--spend"))); OUT <- opt("--out")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
unlink(list.files(OUT, full.names = TRUE, all.files = TRUE, no.. = TRUE), recursive = TRUE)
if (!is.finite(SP) || SP < 0) {
  writeLines(sprintf("NO VERDICT: spend '%s' missing or not a number (fail closed)", opt("--spend")), file.path(OUT, "NO-VERDICT.txt"))
  cat(readLines(file.path(OUT, "NO-VERDICT.txt")), sep = "\n"); quit(status = 2)
}
cp_lo <- function(x, n, al) if (x == 0) 0 else stats::qbeta(al, x, n - x + 1)
cp_hi <- function(x, n, al) if (x == n) 1 else stats::qbeta(1 - al, x + 1, n - x)
mse <- function(v) if (length(v) > 1) stats::sd(v) / sqrt(length(v)) else NA_real_
FAM <- data.frame(design = c("R01", "R02", "R03", "R23", "R24", "R25", "R27", "R28", "R04", "R26"),
                  family = c(rep("F1", 6), "F2", "F2", "F3", "F3"), m = c(rep(24, 6), 4, 4, 4, 4), stringsAsFactors = FALSE)
M_F4 <- 12; R_SEED <- 10000L
st <- list()                                               # per-task status
note <- function(ph, t, d, s, status, why = "") st[[length(st) + 1]] <<- data.frame(phase = ph, task = t, design = d, seed = s, status = status, why = why, stringsAsFactors = FALSE)
man <- function(f) { m <- tryCatch(utils::read.delim(f, header = FALSE, stringsAsFactors = FALSE, quote = ""), error = function(e) NULL)
  if (is.null(m)) return(list()); stats::setNames(as.list(m$V2), m$V1) }
# ---- M4: one rows.csv per task ------------------------------------------------------------------------------------
m4 <- TT[TT$phase == "stageB_m4", ]; R4 <- list()
for (i in seq_len(nrow(m4))) {
  t <- m4$task[i]; d <- m4$design[i]; s <- as.integer(m4$seed[i]); ok <- list(); why <- character(0)
  for (b in file.path(D4, paste0("stageB_m4_", t))) {
    if (!dir.exists(b)) next
    r <- tryCatch(utils::read.csv(file.path(b, "rows.csv"), stringsAsFactors = FALSE), error = function(e) NULL); mf <- man(file.path(b, "verify_manifest.txt"))
    w <- c(if (is.null(r) || nrow(r) != 1) "rows.csv missing or not one row" else c(
      if (!identical(r$error_flag, FALSE)) "error_flag set", if (!identical(r$design_id, d)) "design differs",
      if (!isTRUE(r$seed == s)) "seed differs", if (!isTRUE(r$R == R_SEED && r$n_rep == R_SEED)) "R or n_rep not 10,000",
      if (!identical(r$mode, "p6") || !identical(r$row_used, "own")) "not a p6 own-row run",
      if (!isTRUE(is.finite(r$power_count) && is.finite(r$type1_count))) "counts missing"),
      if (!identical(mf$stage, "B") || !identical(mf$switch, "off")) "manifest is not stage B, switch off")
    if (length(w)) why <- c(why, paste0(basename(dirname(b)), ": ", paste(w, collapse = ", "))) else ok[[length(ok) + 1]] <- r
  }
  if (length(ok) == 1) { R4[[length(R4) + 1]] <- ok[[1]]; note("stageB_m4", t, d, s, "ok") }
  else note("stageB_m4", t, d, s, if (length(ok) > 1) "duplicate" else "missing", if (length(why)) paste(why, collapse = " | ") else "no output")
}
R4 <- if (length(R4)) do.call(rbind, lapply(R4, function(r) r[, c("design_id", "seed", "n_rep", "power_count", "type1_count", "EN_null", "EN_alt",
                                                                  "theta_total_n", "m_family", "alloc_core_s")])) else NULL
ST <- do.call(rbind, st)
res <- do.call(rbind, lapply(seq_len(nrow(FAM)), function(k) {
  d <- FAM$design[k]; al <- 0.05 / FAM$m[k]; seeds <- m4$seed[m4$design == d]
  bad <- ST[ST$phase == "stageB_m4" & ST$design == d & ST$status != "ok", ]
  x <- if (is.null(R4)) NULL else R4[R4$design_id == d, ]
  base <- data.frame(design = d, family = FAM$family[k], m = FAM$m[k], alpha = al, seeds = paste(range(seeds), collapse = "-"),
                     tasks = length(seeds), tasks_ok = length(seeds) - nrow(bad), stringsAsFactors = FALSE)
  if (nrow(bad) || is.null(x) || nrow(x) != length(seeds))
    return(cbind(base, verdict = "unresolved", N_max = NA, n_pooled = NA, power_count = NA, power = NA, power_LL = NA, power_margin = NA,
                 type1_count = NA, type1 = NA, type1_UL = NA, type1_margin = NA, power_LL_pw95 = NA, type1_UL_pw95 = NA,
                 E0N = NA, E0N_mcse = NA, E1N = NA, E1N_mcse = NA, m_family_row = NA, alloc_core_h = NA,
                 note = sprintf("%d of %d tasks missing or invalid", max(nrow(bad), length(seeds) - NROW(x)), length(seeds))))
  n <- sum(x$n_rep); xp <- sum(x$power_count); xt <- sum(x$type1_count)
  pl <- cp_lo(xp, n, al); tu <- cp_hi(xt, n, al); cert <- pl >= 0.80 && tu <= 0.10
  v <- if (cert) "certified" else paste0("not certified (", paste(c(if (pl < 0.80) "power", if (tu > 0.10) "type I"), collapse = " and "), ")")
  cbind(base, verdict = v, N_max = x$theta_total_n[1], n_pooled = n, power_count = xp, power = xp / n, power_LL = pl, power_margin = pl - 0.80,
        type1_count = xt, type1 = xt / n, type1_UL = tu, type1_margin = 0.10 - tu, power_LL_pw95 = cp_lo(xp, n, 0.05), type1_UL_pw95 = cp_hi(xt, n, 0.05),
        E0N = mean(x$EN_null), E0N_mcse = mse(x$EN_null), E1N = mean(x$EN_alt), E1N_mcse = mse(x$EN_alt),
        m_family_row = paste(unique(x$m_family), collapse = ","), alloc_core_h = sum(x$alloc_core_s) / 3600,
        note = if (!all(x$m_family == FAM$m[k])) "row m_family differs from the freeze family size (freeze value used)" else "")
}))
# ---- dominance (P6, p6rep_summarize.R:125-131): A dominates B if both certified, N_max(A) <= N_max(B) and E0[N](A) <= E0[N](B), one strict
dom <- do.call(rbind, lapply(list(c("R27", "R25"), c("R28", "R24")), function(p) {
  A <- res[res$design == p[1], ]; B <- res[res$design == p[2], ]
  ev <- A$verdict != "unresolved" && B$verdict != "unresolved"
  dE <- if (ev) A$E0N - B$E0N else NA_real_; se <- if (ev) sqrt(A$E0N_mcse^2 + B$E0N_mcse^2) else NA_real_
  dominates <- ev && A$N_max <= B$N_max && A$E0N <= B$E0N && (A$N_max < B$N_max || A$E0N < B$E0N)
  Ac <- A$verdict == "certified"; Bc <- B$verdict == "certified"
  state <- if (A$verdict == "unresolved") "unresolved" else if (B$verdict == "unresolved") "comparator unresolved" else
    if (!Bc) "O5 comparator not certified" else if (!Ac) "S3 not certified" else if (dominates) "S1 certified and dominates" else "S2 certified, does not dominate"
  data.frame(pair = paste(p, collapse = " vs "), N_max = A$N_max, N_max_comp = B$N_max, E0N = A$E0N, E0N_comp = B$E0N,
             E0N_diff = dE, E0N_diff_mcse = se, dominates_points = ev && dominates, design_certified = Ac, comparator_certified = Bc,
             state = state, stringsAsFactors = FALSE)
}))
# ---- M1 seamless (F4) ---------------------------------------------------------------------------------------------
m1 <- TT[TT$phase == "stageB_m1", ]; R1 <- list(); st <- list()
cnt <- function(p, R) { x <- p * R; if (is.finite(x) && abs(x - round(x)) < 1e-6) round(x) else NA_real_ }
for (i in seq_len(nrow(m1))) {
  t <- m1$task[i]; d <- m1$design[i]; s <- as.integer(m1$seed[i]); ok <- list(); why <- character(0)
  for (b in file.path(D1, paste0("stageB_m1_", t))) {
    if (!dir.exists(b)) next
    r <- tryCatch(utils::read.csv(file.path(b, "weibull_m1", "row.csv"), stringsAsFactors = FALSE), error = function(e) NULL)
    w <- if (is.null(r) || nrow(r) != 1) "row.csv missing or not one row" else c(
      if (!identical(r$stage, "B") || !identical(r$mode, "weibull")) "not stage B Weibull", if (!identical(r$scenario_id, d)) "design differs",
      if (!isTRUE(r$seed == s)) "seed differs", if (!isTRUE(r$R == R_SEED)) "R not 10,000",
      if (anyNA(vapply(c("power", "type1", "type1_between"), function(k) cnt(r[[k]], r$R), 0))) "power or type I not an exact count over R")
    if (length(w)) why <- c(why, paste0(basename(b), ": ", paste(w, collapse = ", "))) else ok[[length(ok) + 1]] <- r
  }
  if (length(ok) == 1) { R1[[length(R1) + 1]] <- ok[[1]]; note("stageB_m1", t, d, s, "ok") }
  else note("stageB_m1", t, d, s, if (length(ok) > 1) "duplicate" else "missing", if (length(why)) paste(why, collapse = " | ") else "no output")
}
ST <- rbind(ST, do.call(rbind, st))
R1 <- if (length(R1)) do.call(rbind, R1) else NULL
alF4 <- 0.05 / M_F4
sea <- do.call(rbind, lapply(unique(m1$design), function(d) {
  seeds <- m1$seed[m1$design == d]; bad <- ST[ST$phase == "stageB_m1" & ST$design == d & ST$status != "ok", ]
  x <- if (is.null(R1)) NULL else R1[R1$scenario_id == d, ]
  base <- data.frame(design = d, family = "F4", m = M_F4, alpha = alF4, seeds = paste(range(seeds), collapse = "-"), tasks = length(seeds),
                     tasks_ok = length(seeds) - nrow(bad), stringsAsFactors = FALSE)
  if (nrow(bad) || is.null(x) || nrow(x) != length(seeds))
    return(cbind(base, verdict = "unresolved", n_pooled = NA, power = NA, power_LL = NA, power_margin = NA, type1 = NA, type1_UL = NA,
                 type1_margin = NA, type1_between = NA, type1_between_UL = NA, type1_between_margin = NA,
                 conv_H0 = NA, conv_H0_UL_pw95 = NA, conv_H1 = NA, conv_H1_LL_pw95 = NA, E0N = NA, E1N = NA, alloc_core_h = NA,
                 note = sprintf("%d of %d tasks missing or invalid", max(nrow(bad), length(seeds) - NROW(x)), length(seeds))))
  n <- sum(x$R); k <- function(v) sum(mapply(cnt, x[[v]], x$R))
  xp <- k("power"); xt <- k("type1"); xb <- k("type1_between"); c0 <- k("P_conversion_null"); c1 <- k("P_conversion_alt")
  pl <- cp_lo(xp, n, alF4); tu <- cp_hi(xt, n, alF4); bu <- cp_hi(xb, n, alF4)
  fails <- c(if (pl < 0.80) "power", if (tu > 0.10) "type I", if (bu > 0.10) "between-arm type I")
  cbind(base, verdict = if (length(fails)) paste0("not certified (", paste(fails, collapse = ", "), ")") else "certified",
        n_pooled = n, power = xp / n, power_LL = pl, power_margin = pl - 0.80, type1 = xt / n, type1_UL = tu, type1_margin = 0.10 - tu,
        type1_between = xb / n, type1_between_UL = bu, type1_between_margin = 0.10 - bu,
        conv_H0 = c0 / n, conv_H0_UL_pw95 = if (is.na(c0)) NA else cp_hi(c0, n, 0.05), conv_H1 = c1 / n, conv_H1_LL_pw95 = if (is.na(c1)) NA else cp_lo(c1, n, 0.05),
        E0N = mean(x$EN_null), E1N = mean(x$EN_alt), alloc_core_h = sum(x$alloc_core_s) / 3600,
        note = if (is.na(c0) || is.na(c1)) "conversion probability not an exact count over R (reported as NA)" else "")
}))
# ---- outputs ------------------------------------------------------------------------------------------------------
utils::write.csv(res, file.path(OUT, "stageB_m4_designs.csv"), row.names = FALSE)
utils::write.csv(sea, file.path(OUT, "stageB_seamless_designs.csv"), row.names = FALSE)
utils::write.csv(dom, file.path(OUT, "stageB_dominance.csv"), row.names = FALSE)
utils::write.csv(ST, file.path(OUT, "stageB_tasks.csv"), row.names = FALSE)
tb <- function(d) { d[] <- lapply(d, function(x) if (is.numeric(x)) signif(x, 6) else x)
  c(paste("|", paste(names(d), collapse = " | "), "|"), paste("|", paste(rep("---", ncol(d)), collapse = " | "), "|"),
    apply(d, 1, function(r) paste("|", paste(r, collapse = " | "), "|"))) }
fz <- readLines(FZ); fam <- fz[seq(grep("^## 6", fz)[1], grep("^## 7", fz)[1] - 1)]
wc <- with(TT[TT$phase %in% c("stageB_m4", "stageB_m1"), ], sum(cpus * (time_min * 60 + 30) / 3600))
unres <- c(res$design[res$verdict == "unresolved"], sea$design[sea$verdict == "unresolved"])
L <- c("# Stage B readout (certification, freeze Section 6)", "", sprintf("Generated %s from %s (M4) and %s (seamless).", format(Sys.time()),
       paste(D4, collapse = ", "), paste(D1, collapse = ", ")), "",
       "## 1. Verdicts", "", tb(rbind(res[, c("design", "family", "m", "verdict")], sea[, c("design", "family", "m", "verdict")])), "",
       if (length(unres)) sprintf("Unresolved (missing or invalid tasks, see stageB_tasks.csv): %s", paste(unres, collapse = ", ")) else "Every design resolved.", "",
       "## 2. Single-arm and between-arm designs (M4, dropout off): pooled counts, simultaneous CP limits, margins", "",
       tb(res[, c("design", "family", "alpha", "tasks_ok", "n_pooled", "power", "power_LL", "power_margin", "type1", "type1_UL", "type1_margin",
                  "N_max", "E0N", "E0N_mcse", "verdict", "note")]), "",
       "## 3. Dominance (P6 rule, point estimates; reported with the E0[N] difference and unpaired MCSE)", "", tb(dom), "",
       "## 4. Seamless designs (M1, Weibull 1.3), family F4, alpha = 0.05/12", "",
       tb(sea[, c("design", "tasks_ok", "n_pooled", "power", "power_LL", "power_margin", "type1", "type1_UL", "type1_margin",
                  "type1_between", "type1_between_UL", "type1_between_margin", "verdict", "note")]), "",
       "Conversion probabilities, pointwise (one-sided 95% CP; outside F4, decide nothing): Pr(convert | H0) <= 0.50, Pr(convert | H1) >= 0.50.", "",
       tb(sea[, c("design", "conv_H0", "conv_H0_UL_pw95", "conv_H1", "conv_H1_LL_pw95", "E0N", "E1N")]), "",
       "## 5. Frozen criteria (quoted from the freeze)", "", fam, "",
       "## 6. Compute", "", sprintf("- Actual allocation to date, all program jobs (sacct spend, passed in): %.3f core-h", SP),
       sprintf("- Stage B rows, wall x CPUs (in-R, excludes start-up): %.3f core-h", sum(res$alloc_core_h, sea$alloc_core_h, na.rm = TRUE)),
       sprintf("- Stage B worst case from the task table: %.3f core-h", wc))
writeLines(L, file.path(OUT, "STAGE-B-READOUT.md"))
cat(sprintf("Stage B readout written: %s (%d certified, %d not certified, %d unresolved)\n", file.path(OUT, "STAGE-B-READOUT.md"),
            sum(c(res$verdict, sea$verdict) == "certified"), sum(grepl("^not certified", c(res$verdict, sea$verdict))), length(unres)))
quit(status = if (length(unres)) 1 else 0)
