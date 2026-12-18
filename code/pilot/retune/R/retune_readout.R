# retune_readout.R -- tier 1 certification readout. The arithmetic of pilot/verify/R/verify_readout_B.R (Stage B,
# freeze VERIFY_FREEZE.md Section 6) on the retuned designs: pooled counts per design across its certification seeds,
# exact one-sided Clopper-Pearson, power lower limit qbeta(alpha, x, n - x + 1) >= 0.80 and type I upper limit
# qbeta(1 - alpha, x + 1, n - x) <= 0.10, alpha = 0.05 / m; families F1' (R01 R02 R03 R23 R24 R25, m = 24) and F2'
# (R27 R28, m = 4) (manifest Section 3); verdict certified / not certified / unresolved (any task missing, errored,
# duplicated, or not R 10,000 / P6 / dropout off). Dominance as P6 (p6rep_summarize.R:125-131): #27 vs #25 and #28 vs
# #24. Single look; one logged infrastructure rerun per task may be passed as a second directory.
#   Rscript retune_readout.R --cert <dir>[,<rerun dir>] --select <select dir> --spend <core-h> --out <dir> [--test 1]
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
DC <- strsplit(opt("--cert"), ",")[[1]]; SEL <- opt("--select"); SP <- suppressWarnings(as.numeric(opt("--spend"))); OUT <- opt("--out")
TEST <- identical(opt("--test", "0"), "1")
if (dir.exists(OUT) && length(list.files(OUT))) stop("refused: ", OUT, " exists")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
if (!is.finite(SP) || SP < 0) stop("spend missing or not a number (fail closed)")
CD <- utils::read.csv(file.path(SEL, "cert_design.csv"), stringsAsFactors = FALSE)
if (unname(tools::md5sum(file.path(SEL, "cert_design.csv"))) != strsplit(readLines(file.path(SEL, "cert_design.md5")), " ")[[1]][1])
  stop("cert_design.csv md5 != frozen")
S <- utils::read.csv(file.path(SEL, "selected.csv"), stringsAsFactors = FALSE)
cp_lo <- function(x, n, al) if (x == 0) 0 else stats::qbeta(al, x, n - x + 1)
cp_hi <- function(x, n, al) if (x == n) 1 else stats::qbeta(1 - al, x + 1, n - x)
mse <- function(v) if (length(v) > 1) stats::sd(v) / sqrt(length(v)) else NA_real_
R_SEED <- 10000L
st <- list(); R4 <- list()
for (i in seq_len(nrow(CD))) {
  t <- CD$cert_task[i]; d <- CD$design[i]; s <- CD$cert_seed[i]; ok <- list(); why <- character(0)
  for (b in file.path(DC, sprintf("certify_%d", t))) {
    if (!dir.exists(b)) next
    r <- tryCatch(utils::read.csv(file.path(b, "rows.csv"), stringsAsFactors = FALSE), error = function(e) NULL)
    w <- if (is.null(r) || nrow(r) != 1) "rows.csv missing or not one row" else c(
      if (!identical(r$phase, "certify")) "not a certify run", if (!identical(r$error_flag, FALSE)) "error_flag set",
      if (!identical(r$design, d)) "design differs", if (!isTRUE(r$seed == s)) "seed differs",
      if (!TEST && !isTRUE(r$R == R_SEED && r$n_rep == R_SEED)) "R or n_rep not 10,000",
      if (!identical(r$mode, "p6") || !identical(r$dropout, "off")) "not P6 with dropout off",
      if (!isTRUE(is.finite(r$power_count) && is.finite(r$type1_count))) "counts missing")
    ev <- tryCatch(utils::read.csv(file.path(b, "evals.csv"), stringsAsFactors = FALSE), error = function(e) NULL)
    if (is.null(ev) || !all(ev$engine_ok)) w <- c(w, "engine echo missing or not P6 + dropout off")
    if (length(w)) why <- c(why, paste0(basename(b), ": ", paste(w, collapse = ", "))) else ok[[length(ok) + 1]] <- r
  }
  status <- if (length(ok) == 1) "ok" else if (length(ok) > 1) "duplicate" else "missing"
  if (status == "ok") R4[[length(R4) + 1]] <- ok[[1]]
  st[[length(st) + 1]] <- data.frame(cert_task = t, design = d, seed = s, status = status, why = paste(why, collapse = " | "), stringsAsFactors = FALSE)
}
ST <- do.call(rbind, st); R4 <- if (length(R4)) do.call(rbind, R4) else NULL
res <- do.call(rbind, lapply(seq_len(nrow(S)), function(k) {
  d <- S$design[k]; m <- S$m[k]; al <- 0.05 / m; seeds <- CD$cert_seed[CD$design == d]
  bad <- ST[ST$design == d & ST$status != "ok", ]; x <- if (is.null(R4)) NULL else R4[R4$design == d, ]
  base <- data.frame(design = d, task = S$task[k], family = S$family[k], m = m, alpha = al, seeds = paste(range(seeds), collapse = "-"),
                     tasks = length(seeds), tasks_ok = length(seeds) - nrow(bad), stringsAsFactors = FALSE)
  if (nrow(bad) || is.null(x) || nrow(x) != length(seeds))
    return(cbind(base, verdict = "unresolved", N_max = S$N_max[k], n_pooled = NA, power = NA, power_LL = NA, power_margin = NA,
                 type1 = NA, type1_UL = NA, type1_margin = NA, E0N = NA, E0N_mcse = NA, E1N = NA, alloc_core_h = NA))
  n <- sum(x$n_rep); xp <- sum(x$power_count); xt <- sum(x$type1_count)
  pl <- cp_lo(xp, n, al); tu <- cp_hi(xt, n, al); cert <- pl >= 0.80 && tu <= 0.10
  v <- if (cert) "certified" else paste0("not certified (", paste(c(if (pl < 0.80) "power", if (tu > 0.10) "type I"), collapse = " and "), ")")
  cbind(base, verdict = v, N_max = x$theta_total_n[1], n_pooled = n, power = xp / n, power_LL = pl, power_margin = pl - 0.80,
        type1 = xt / n, type1_UL = tu, type1_margin = 0.10 - tu, E0N = mean(x$EN_null), E0N_mcse = mse(x$EN_null),
        E1N = mean(x$EN_alt), alloc_core_h = sum(x$alloc_core_s) / 3600)
}))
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
utils::write.csv(res, file.path(OUT, "t1_cert_designs.csv"), row.names = FALSE)
utils::write.csv(dom, file.path(OUT, "t1_dominance.csv"), row.names = FALSE)
utils::write.csv(ST, file.path(OUT, "t1_cert_tasks.csv"), row.names = FALSE)
tb <- function(d) { d[] <- lapply(d, function(x) if (is.numeric(x)) signif(x, 6) else x)
  c(paste("|", paste(names(d), collapse = " | "), "|"), paste("|", paste(rep("---", ncol(d)), collapse = " | "), "|"),
    apply(d, 1, function(r) paste("|", paste(r, collapse = " | "), "|"))) }
vf <- file.path(SEL, "variability.csv")
unres <- res$design[res$verdict == "unresolved"]
writeLines(c("# Tier 1 retune certification readout", "", sprintf("Generated %s from %s; selection %s.%s", format(Sys.time()), paste(DC, collapse = ", "), SEL,
             if (TEST) " TEST MODE." else ""), "", "## 1. Verdicts (P6, dropout off; pooled counts, simultaneous one-sided CP)", "",
             tb(res[, c("design", "task", "family", "alpha", "tasks_ok", "n_pooled", "power", "power_LL", "power_margin", "type1", "type1_UL",
                        "type1_margin", "N_max", "E0N", "E0N_mcse", "verdict")]), "",
             if (length(unres)) sprintf("Unresolved: %s (see t1_cert_tasks.csv)", paste(unres, collapse = ", ")) else "Every design resolved.", "",
             "## 2. Dominance (P6 rule, point estimates; E0[N] difference with unpaired MCSE)", "",
             "Scope (PI ruling 2026-10-21n D3): comparisons among the tier 1 searches' certified designs only; 'dominates' means",
             "non-dominated or dominating among evaluated designs, not global optimality. Earlier #27/#28 conclusions are not carried over.", "", tb(dom), "",
             "## 3. Between-restart variability (Scenario B, from the frozen selection)", "",
             if (file.exists(vf)) tb(utils::read.csv(vf)) else "not available", "",
             "## 4. Compute", "", sprintf("- Actual allocation to date on this ledger (passed in): %.3f core-h", SP),
             sprintf("- Certification rows, wall x CPUs: %.3f core-h", sum(res$alloc_core_h, na.rm = TRUE))), file.path(OUT, "T1-READOUT.md"))
cat(sprintf("readout: %d certified, %d not certified, %d unresolved -> %s\n", sum(res$verdict == "certified"),
            sum(grepl("^not certified", res$verdict)), length(unres), file.path(OUT, "T1-READOUT.md")))
quit(status = if (length(unres)) 1 else 0)
