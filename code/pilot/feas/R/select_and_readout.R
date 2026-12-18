# select_and_readout.R -- Stage I readout (SEAMLESS-FEASIBILITY-PLAN.md Section 3.3, thresholds as frozen in
# pilot/feas/FEAS_FREEZE.md). Local or login node; no simulation.
#   --phase smoke   --rows <dir> --out <dir>
#       echo "weibull" on every row, non-NA variances, each anchor within 4 MCSE of its Stage A M1 value (saC1021)
#   --phase screen  --rows <dir> --design design_300.csv --out <dir> [--K 10]
#       Step 1 screen-feasible, Step 2 rank and freeze up to K candidates: writes candidates.csv (+ confirm_seed
#       47001..) and candidates.md5 BEFORE any confirm run; INFEASIBLE (with the empirical frontier) if none
#   --phase confirm --candidates <candidates.csv> --rows <dir> --out <dir>
#       Step 3 Clopper-Pearson at alpha = 0.05 / (5K): FEASIBLE / INCONCLUSIVE (NO OUTCOME if a candidate row is missing)
# --rows: a directory searched recursively for rows.csv (one per task).
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
PHASE <- opt("--phase"); OUT <- opt("--out"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# Frozen (FEAS_FREEZE.md Sections 2-3)
B_SCREEN <- 0.0115; R_SCREEN <- 3000L; R_CONF <- 10000L; K_MAX <- 10L; ALPHA_FAMILY <- 0.05
NOM <- c(power = 0.80, type1 = 0.10, type1_between = 0.10, P_conversion = 0.50, P_conversion_null = 0.10)
DIR <- c(power = "ge", type1 = "le", type1_between = "le", P_conversion = "ge", P_conversion_null = "le")
SCR <- ifelse(DIR == "ge", NOM + B_SCREEN, NOM - B_SCREEN)        # 0.8115 0.0885 0.0885 0.5115 0.0885
MET <- names(NOM)
PN <- c("eff_sa", "fut_sa", "ev_sa", "nmax_sa", "pp_go", "pp_nogo", "eff_ba", "fut_ba", "ev_ba", "n_add_ba",
        "hr_margin", "prior_strength", "n_intervals")

read_rows <- function(d) {
  fs <- list.files(d, "^rows\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(fs)) return(NULL)
  x <- do.call(rbind, lapply(fs, function(f) cbind(utils::read.csv(f, stringsAsFactors = FALSE), task_dir = basename(dirname(f)))))
  if (anyDuplicated(x$point_id)) stop("point evaluated twice: ", paste(unique(x$point_id[duplicated(x$point_id)]), collapse = ","))
  x
}
# signed margin in the feasible direction, standardized by the binomial MCSE at the bound and R
smargin <- function(x, bound, R) {
  m <- vapply(MET, function(k) if (DIR[[k]] == "ge") x[[k]] - bound[[k]] else bound[[k]] - x[[k]], numeric(nrow(x)))
  m <- matrix(m, nrow(x)); colnames(m) <- MET
  sweep(m, 2, sqrt(bound * (1 - bound) / R), `/`)
}
ok_row <- function(x) x$status == "ok" & x$engine_echo == "weibull" & stats::complete.cases(x[, MET])
fmt <- function(v, d = 4) formatC(v, format = "f", digits = d)
md <- function(df) { df <- as.data.frame(df); c(paste("|", paste(names(df), collapse = " | "), "|"), paste0(paste(rep("|---", ncol(df)), collapse = ""), "|"),
  apply(df, 1, function(r) paste("|", paste(r, collapse = " | "), "|"))) }

if (PHASE == "smoke") {
  # Stage A M1 (saC1021, seed 3025, R 10,000, Weibull): ~/pilot_r1/verify_stageA/saC1021/stageA_m1_{1..4}/weibull_m1/row.csv
  REF <- data.frame(src = c("cohortB_hybrid_minimax_bidir", "cohortB_hybrid_H0_bidir", "cohortB_hybrid_balanced_bidir", "cohortB_hybrid_H1_bidir"),
                    power = c(0.7097, 0.7161, 0.6935, 0.7133), type1 = c(0.0036, 0.0049, 0.0034, 0.0052),
                    type1_between = c(0.0339, 0.0394, 0.0208, 0.0244), P_conversion = c(0.6165, 0.6065, 0.5885, 0.5975),
                    P_conversion_null = c(0.0022, 0.0037, 0.0026, 0.0044), point_id = 297:300)
  x <- read_rows(opt("--rows")); if (is.null(x)) stop("no rows")
  x <- merge(x, REF, by = "point_id", suffixes = c("", "_A"))
  chk <- c(echo = all(x$engine_echo == "weibull"), status = all(x$status == "ok"),
           variances = !anyNA(x[, c("var_power", "var_type1", "var_type1_between")]), anchors = nrow(x) == 4L)
  z <- sapply(MET, function(k) { p <- x[[paste0(k, "_A")]]; s <- sqrt(pmax(p * (1 - p), 1e-4) * (1 / x$R + 1 / 10000)); abs(x[[k]] - p) / s })
  chk["within_4_mcse"] <- all(z <= 4)
  L <- c("# Stage I smoke readout", "", paste0("- ", names(chk), ": ", ifelse(chk, "PASS", "FAIL")), "",
         md(data.frame(point = x$point_id, power = fmt(x$power), power_A = fmt(x$power_A), max_z = fmt(apply(matrix(z, nrow(x)), 1, max), 2),
                       echo = x$engine_echo, wall_s = fmt(x$wall_s, 1))), "", paste("SMOKE:", if (all(chk)) "PASS" else "FAIL"))
  writeLines(L, file.path(OUT, "SMOKE.md")); cat(tail(L, 1), "\n"); quit(status = if (all(chk)) 0 else 1)
}

if (PHASE == "screen") {
  K <- as.integer(opt("--K", K_MAX)); stopifnot(K >= 1L, K <= K_MAX)
  D <- utils::read.csv(opt("--design"), stringsAsFactors = FALSE); stopifnot(nrow(D) == 300L)
  x <- read_rows(opt("--rows")) %||% data.frame(point_id = integer(0))
  if (nrow(x) && any(x$R != R_SCREEN)) stop("screen rows not at R = 3,000")
  ne <- setdiff(D$point_id, x$point_id)
  x <- x[x$point_id %in% D$point_id, ]
  # parameters come from the frozen design file; rows that carry them must agree
  if (nrow(x) && all(PN %in% names(x)) && max(abs(as.matrix(x[, PN]) - as.matrix(D[match(x$point_id, D$point_id), PN]))) > 1e-9)
    stop("row parameters differ from the design file")
  x <- cbind(x[, setdiff(names(x), PN), drop = FALSE], D[match(x$point_id, D$point_id), PN, drop = FALSE])
  bad <-x[!ok_row(x), ]; x <- x[ok_row(x), ]
  zs <- smargin(x, SCR, R_SCREEN); zn <- smargin(x, NOM, R_SCREEN)
  feas <- if (nrow(x)) apply(zs >= 0, 1, all) else logical(0)
  x$min_z_screen <- if (nrow(x)) apply(zs, 1, min) else numeric(0)
  x$min_z_nominal <- if (nrow(x)) apply(zn, 1, min) else numeric(0)
  x$screen_feasible <- feas
  utils::write.csv(x, file.path(OUT, "screen_scored.csv"), row.names = FALSE)
  # Step 2: rank by smallest standardized margin to the nominal bound (MCSE at the bound, R = 3,000), ties by E0[N]
  f <- x[feas, ]; f <- f[order(-f$min_z_nominal, f$E0N), ]
  cand <- head(f, K)
  # empirical frontier
  oth <- if (nrow(x)) apply(zs[, setdiff(MET, "power"), drop = FALSE] >= 0, 1, all) else logical(0)
  fr_pow <- if (any(oth)) x[oth, ][which.max(x$power[oth]), ] else NULL
  close <- if (nrow(x)) x[which.max(x$min_z_screen), ] else NULL
  L <- c("# Stage I screen readout", "", sprintf("Design points 300; evaluated ok %d; failed/non-Weibull %d (%s); not evaluated %d (%s).",
         nrow(x), nrow(bad), paste(bad$point_id, collapse = ","), length(ne), paste(ne, collapse = ",")),
         sprintf("Screen-feasible (power >= %.4f, type1 <= %.4f, type1_between <= %.4f, P_conversion >= %.4f, P_conversion_null <= %.4f): %d.",
                 SCR[1], SCR[2], SCR[3], SCR[4], SCR[5], sum(feas)),
         sprintf("Screen-feasible by set: %s.", if (any(feas)) paste(names(table(x$set[feas])), table(x$set[feas]), sep = "=", collapse = " ") else "none"),
         sprintf("P_conversion_null <= 0.50 (reported bound): %d of %d evaluated points.", sum(x$P_conversion_null <= 0.50), nrow(x)),
         sprintf("Spend by rows (allocated core-h): %.3f.", sum(x$alloc_core_s, bad$alloc_core_s, na.rm = TRUE) / 3600), "",
         "## Empirical frontier", "",
         if (is.null(fr_pow)) "No point meets the four constraints other than power." else
           sprintf("Maximum power among points meeting the other four screen constraints: %.4f (point %d, %s, E0[N] %.1f, N_max %d).",
                   fr_pow$power, fr_pow$point_id, fr_pow$set, fr_pow$E0N, fr_pow$N_max),
         if (is.null(close)) "" else sprintf("Closest to screen-feasible: point %d (%s), smallest standardized margin %.2f; margins %s.", close$point_id, close$set,
           close$min_z_screen, paste(MET, fmt(smargin(close, SCR, R_SCREEN)[1, ], 2), sep = " ", collapse = ", ")), "")
  if (!nrow(cand)) {
    L <- c(L, "## Outcome", "", "**INFEASIBLE**: no screen-feasible point among the evaluated design points. Returned to the PI; no extended search.")
    writeLines(L, file.path(OUT, "SCREEN-READOUT.md")); cat("OUTCOME: INFEASIBLE\n"); quit(status = 0)
  }
  cand$rank <- seq_len(nrow(cand)); cand$confirm_seed <- 47000L + cand$rank
  cf <- file.path(OUT, "candidates.csv")
  if (file.exists(cf)) stop("candidates.csv exists: selection is frozen once")
  utils::write.csv(cand[, c("rank", "confirm_seed", "point_id", "set", PN, MET, "E0N", "E1N", "N_max", "min_z_nominal", "min_z_screen",
                            "obj_minimax", "obj_H0", "obj_balanced", "obj_H1")], cf, row.names = FALSE)
  m5 <- unname(tools::md5sum(cf)); writeLines(sprintf("%s  candidates.csv  K=%d  %s", m5, nrow(cand), format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), file.path(OUT, "candidates.md5"))
  L <- c(L, sprintf("## Frozen candidates (K = %d, md5 %s)", nrow(cand), m5), "",
         md(data.frame(rank = cand$rank, point = cand$point_id, set = cand$set, power = fmt(cand$power), type1 = fmt(cand$type1),
                       t1b = fmt(cand$type1_between), Pc = fmt(cand$P_conversion), Pc0 = fmt(cand$P_conversion_null),
                       min_z = fmt(cand$min_z_nominal, 2), E0N = fmt(cand$E0N, 1), N_max = cand$N_max, seed = cand$confirm_seed)))
  writeLines(L, file.path(OUT, "SCREEN-READOUT.md")); cat(sprintf("SCREEN: %d screen-feasible, K = %d frozen, md5 %s\n", sum(feas), nrow(cand), m5)); quit(status = 0)
}

if (PHASE == "confirm") {
  cf <- opt("--candidates"); C <- utils::read.csv(cf, stringsAsFactors = FALSE)
  m5f <- file.path(dirname(cf), "candidates.md5")
  if (!file.exists(m5f) || !identical(strsplit(readLines(m5f)[1], " ")[[1]][1], unname(tools::md5sum(cf)))) stop("candidates.csv does not match its frozen md5")
  K <- nrow(C); alpha <- ALPHA_FAMILY / (5 * K)
  x <- read_rows(opt("--rows")) %||% data.frame(point_id = integer(0))
  x <- merge(C[, c("rank", "point_id", "confirm_seed")], x, by = "point_id", all.x = TRUE, suffixes = c("", ".row"))
  for (k in c("status", "engine_echo", "R", "seed", MET)) if (is.null(x[[k]])) x[[k]] <- NA  # no rows written at all
  have <- !is.na(x$status) & x$status == "ok" & x$engine_echo == "weibull"
  if (any(have & (x$R != R_CONF | x$seed != x$confirm_seed))) stop("confirm row with wrong R or seed")
  cp <- function(p, n, dir) { k <- round(p * n)
    if (dir == "ge") ifelse(k == 0, 0, stats::qbeta(alpha, k, n - k + 1)) else ifelse(k == n, 1, stats::qbeta(1 - alpha, k + 1, n - k)) }
  for (k in MET) x[[paste0(k, "_cp")]] <- ifelse(have, cp(x[[k]], R_CONF, DIR[[k]]), NA_real_)
  pass <- have & x$power_cp >= NOM[["power"]] & x$type1_cp <= NOM[["type1"]] & x$type1_between_cp <= NOM[["type1_between"]] &
    x$P_conversion_cp >= NOM[["P_conversion"]] & x$P_conversion_null_cp <= NOM[["P_conversion_null"]]
  x$pass <- pass; x$P_conversion_null_le_050 <- have & x$P_conversion_null_cp <= 0.50
  x <- x[order(x$rank), ]
  utils::write.csv(x, file.path(OUT, "confirm_scored.csv"), row.names = FALSE)
  outcome <- if (any(pass)) "FEASIBLE" else if (all(have)) "INCONCLUSIVE" else "NO OUTCOME (candidate rows missing: infrastructure; one rerun on the same seeds allowed)"
  L <- c("# Stage I confirmation readout", "", sprintf("Candidates K = %d (candidates.csv md5 %s); one-sided Clopper-Pearson at alpha = 0.05/(5K) = %.5f; R = %d per scenario.",
         K, unname(tools::md5sum(cf)), alpha, R_CONF), "",
         md(data.frame(rank = x$rank, point = x$point_id, seed = x$confirm_seed, power = fmt(x$power), power_LL = fmt(x$power_cp),
                       type1_UL = fmt(x$type1_cp), t1b_UL = fmt(x$type1_between_cp), Pc_LL = fmt(x$P_conversion_cp),
                       Pc0_UL = fmt(x$P_conversion_null_cp), Pc0_le_0.50 = x$P_conversion_null_le_050, E0N = fmt(x$E0N, 1),
                       N_max = x$N_max, pass = x$pass)), "", paste0("## Outcome: **", outcome, "**"))
  writeLines(L, file.path(OUT, "CONFIRM-READOUT.md")); cat("OUTCOME:", outcome, "\n"); quit(status = 0)
}
stop("unknown --phase")
