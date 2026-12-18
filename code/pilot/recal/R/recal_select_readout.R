# recal_select_readout.R -- Stage II frozen selection and F4 certification readout (SEAMLESS-FEASIBILITY-PLAN.md
# Section 4; F4 arithmetic of pilot/verify/freeze/VERIFY_FREEZE.md Section 6, as applied by
# pilot/verify/R/verify_readout_B.R). Local or login node; no simulation.
#   --phase smokecheck --search <dir> --out <dir>
#       every wrapper call echoed "weibull", BO and gate calls present, weights of all four philosophies logged
#   --phase select --search <dir> --out <dir>
#       per philosophy (coordinator decision 6): the F0 pipeline as a whole is the algorithm. The search succeeds if a
#       gate passes at any stage within --time, and the selected design is the one F0 reports from that pass:
#         Stage 1: the top-10 R 10,000 re-screen validates (early exit), F0's best validated design;
#         Stage 2/3 (F0 continued after a Stage 1 gate failure): F0 has no separate gate there; its end-of-pipeline
#           R 10,000 verification of the reported design (seed + 10000) is the gate, passed iff the verified
#           metrics meet the nominal constraints (power >= 0.80, type1 <= 0.10, type1_between <= 0.10,
#           P_conversion >= 0.50, P_conversion_null <= 0.10); F0's validated fallback is a Stage 1 gate pass.
#       Anything else (error, no gate pass, --time hit, a call not echoing weibull) is a FAILED SEARCH, reported, not
#       certified. Writes selected.csv,
#       cert_design.csv (selected designs x seeds 48001-48005) and their md5 BEFORE any certification job; refuses an
#       existing output directory.
#   --phase readout --cert <dir> --select <dir> --out <dir>
#       F4-R (recalibrated designs; family defined before certification under ruling 21n): m = 20 (4 designs x 5
#       constraints, fixed), alpha = 0.05/20, pooled counts over 5 x 10,000 per check, exact one-sided Clopper-Pearson:
#       power LL >= 0.80, type I UL <= 0.10, between-arm type I UL <= 0.10, Pr(convert | H1) LL >= 0.50,
#       Pr(convert | H0) UL <= 0.10 (the search constraints). Pointwise 95% limits are also reported, and Pr(convert | H0)
#       against 0.50. The historical-design F4 of Stage B (m = 12) is unchanged.
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
PHASE <- opt("--phase"); OUT <- opt("--out")
PHIL <- c(minimax = "cohortB_hybrid_minimax_bidir", H0 = "cohortB_hybrid_H0_bidir",
          balanced = "cohortB_hybrid_balanced_bidir", H1 = "cohortB_hybrid_H1_bidir")   # search task t = 1..4
SEEDS <- c(50001L, 51001L, 52001L, 53001L)
CERT_SEEDS <- 48001:48005; R_CERT <- 10000L; M_F4 <- 20; ALPHA <- 0.05 / M_F4  # ruling 21n: 4 designs x 5 constraints
NOM <- c(power = 0.80, type1 = 0.10, type1_between = 0.10, P_conversion = 0.50, P_conversion_null = 0.10)
DIR <- c(power = "ge", type1 = "le", type1_between = "le", P_conversion = "ge", P_conversion_null = "le")
PN <- c("eff_sa", "fut_sa", "ev_sa", "nmax_sa", "pp_go", "pp_nogo", "eff_ba", "fut_ba", "ev_ba", "n_add_ba",
        "hr_margin", "prior_strength", "n_intervals")
cp_lo <- function(x, n, al) if (x == 0) 0 else stats::qbeta(al, x, n - x + 1)       # verify_readout_B.R
cp_hi <- function(x, n, al) if (x == n) 1 else stats::qbeta(1 - al, x + 1, n - x)
mse <- function(v) if (length(v) > 1) stats::sd(v) / sqrt(length(v)) else NA_real_
fmt <- function(v, d = 4) ifelse(is.na(v), "NA", formatC(v, format = "f", digits = d))
md <- function(df) { df <- as.data.frame(df); c(paste("|", paste(names(df), collapse = " | "), "|"),
  paste0(paste(rep("|---", ncol(df)), collapse = ""), "|"), apply(df, 1, function(r) paste("|", paste(r, collapse = " | "), "|"))) }
rd_ev <- function(d) { f <- file.path(d, "evals.csv"); if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE) else NULL }

if (PHASE == "smokecheck") {
  dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  d <- opt("--search"); ev <- rd_ev(d); man <- if (file.exists(file.path(d, "manifest.txt"))) readLines(file.path(d, "manifest.txt")) else character(0)
  st <- if (file.exists(file.path(d, "SEARCH-STATUS.txt"))) readLines(file.path(d, "SEARCH-STATUS.txt")) else "missing"
  ck <- c(evals = !is.null(ev) && nrow(ev) > 0,
          all_weibull = !is.null(ev) && all(ev$engine_echo == "weibull" & ev$switch_calls > 0),
          all_ok = !is.null(ev) && all(ev$status == "ok"),
          bo_calls = !is.null(ev) && any(ev$site == "bo"), gate_calls = !is.null(ev) && any(ev$site == "gate"),
          weights_4 = sum(grepl("^cohortB_hybrid_.* w_N ", man)) == 4L, search_ended = !startsWith(st, "error") && st != "missing")
  out <- c(sprintf("%s %s", ifelse(ck, "PASS", "FAIL"), names(ck)), sprintf("status %s; %d calls", st, NROW(ev)),
           sprintf("SMOKE: %s", if (all(ck)) "PASS" else "FAIL"))
  writeLines(out, file.path(OUT, "SMOKE-READOUT.txt")); cat(out, sep = "\n"); quit(status = if (all(ck)) 0 else 1)
}

if (PHASE == "select") {
  if (dir.exists(OUT)) stop("refusing: ", OUT, " exists (selection is frozen once written)")
  dir.create(OUT, recursive = TRUE)
  SD <- opt("--search"); rows <- list(); rep <- list()
  for (t in seq_along(PHIL)) {
    sid <- PHIL[[t]]; d <- file.path(SD, paste0("search_", t)); ev <- rd_ev(d)
    f <- file.path(d, "search_result.rds"); r <- if (file.exists(f)) readRDS(f) else NULL
    res <- r$result; why <- character(0)
    if (is.null(r)) why <- "no search_result.rds (job lost or --time reached)"
    else if (!identical(r$scenario_id, sid) || !identical(as.integer(r$seed), SEEDS[t])) why <- "scenario or seed differs"
    else if (!identical(as.integer(r$smoke_R), 0L)) why <- "smoke run, not a search"
    else if (inherits(res, "error")) why <- paste("error:", conditionMessage(res))
    else if (is.null(res$best_theta) || is.null(res$verification)) why <- "no gate pass (F0 reported no verified design)"
    gstage <- NA_character_; m <- NULL
    if (!length(why)) {
      if (isTRUE(res$early_exit) && identical(res$early_exit_reason, "validation_success")) {
        gstage <- "Stage 1 gate (top-10 re-screen)"; m <- res$verification$metrics; gR <- res$verification$n_rep
      } else {
        m <- as.list(res$verification); gR <- NA
        if (isTRUE(res$diagnostics$validated_fallback_used)) { gstage <- "Stage 1 gate (F0 validated fallback)"; gR <- 10000L }
        else {
          k <- which(vapply(1:3, function(j) isTRUE(all.equal(res[[paste0("fit_stage", j)]]$best_objective %||% NA_real_, res$best_objective)), TRUE))
          gstage <- sprintf("Stage %s final verification", if (length(k)) paste(k, collapse = "/") else "?")
          vr <- if (is.null(ev)) integer(0) else ev$R[ev$site == "verify"]
          gR <- if (length(vr)) vr[length(vr)] else NA
        }
      }
      gv0 <- vapply(names(NOM), function(k) as.numeric(m[[k]] %||% NA), 0)
      if (!isTRUE(all(ifelse(DIR == "ge", gv0 >= NOM, gv0 <= NOM)))) why <- sprintf("no gate pass (%s metrics fail the nominal constraints)", gstage)
      else if (!identical(as.integer(gR), 10000L)) why <- sprintf("no gate pass (%s not at R 10,000)", gstage)
    }
    if (is.null(ev) || !nrow(ev)) why <- c(why, "no evals.csv")
    else if (!all(ev$engine_echo == "weibull" & ev$switch_calls > 0)) why <- c(why, sprintf("%d calls not echoing weibull", sum(ev$engine_echo != "weibull" | ev$switch_calls == 0)))
    nb <- if (is.null(ev)) NA else sum(ev$site == "bo"); ng <- if (is.null(ev)) NA else sum(ev$site == "gate")
    base <- data.frame(task = t, philosophy = names(PHIL)[t], scenario_id = sid, search_seed = SEEDS[t],
                       n_history = if (is.null(res$fit_stage1$history)) NA else nrow(res$fit_stage1$history),
                       bo_calls = nb, gate_calls = ng, stringsAsFactors = FALSE)
    if (length(why)) { rep[[t]] <- cbind(base, status = "FAILED SEARCH", why = paste(why, collapse = "; ")); next }
    th <- as.list(unlist(res$best_theta))[PN]; if (anyNA(unlist(th)) || length(th) != 13L) stop(sid, ": best_theta lacks a parameter")
    gv <- vapply(names(NOM), function(k) as.numeric(m[[k]] %||% NA), 0)
    gate_ok <- all(ifelse(DIR == "ge", gv >= NOM, gv <= NOM))
    nmax_ba <- as.integer(round(th$nmax_sa)) + as.integer(th$n_add_ba)
    sel <- cbind(base, as.data.frame(th), gate_stage = gstage, gate_R = as.integer(gR),
                 as.data.frame(as.list(stats::setNames(gv, paste0("gate_", names(gv))))),
                 gate_EN_null = as.numeric(m$EN_null %||% NA), gate_EN_alt = as.numeric(m$EN_alt %||% NA),
                 objective = res$best_objective, N_max = 2L * nmax_ba, gate_recheck_nominal = gate_ok)
    rows[[length(rows) + 1]] <- sel
    rep[[t]] <- cbind(base, status = paste("selected:", gstage), why = "")
  }
  RP <- do.call(rbind, rep)
  if (length(rows)) {
    S <- do.call(rbind, rows)
    utils::write.csv(S, file.path(OUT, "selected.csv"), row.names = FALSE)
    C <- do.call(rbind, lapply(seq_len(nrow(S)), function(i) data.frame(point_id = (i - 1L) * 5L + seq_along(CERT_SEEDS),
           set = S$philosophy[i], cert_seed = CERT_SEEDS, S[i, PN], row.names = NULL)))
    utils::write.csv(C, file.path(OUT, "cert_design.csv"), row.names = FALSE)
    for (f in c("selected.csv", "cert_design.csv")) writeLines(sprintf("%s  %s", tools::md5sum(file.path(OUT, f)), f), file.path(OUT, sub("csv$", "md5", f)))
  }
  txt <- c("# Stage II frozen selection", "",
           sprintf("Written %s, before any certification job. Gate = F0 top-10 re-screen at R 10,000 (Stage 1) or F0's final R 10,000 verification (Stages 2/3), nominal constraints (type1_between <= 0.10).", format(Sys.time(), "%Y-%m-%d %H:%M %Z")), "",
           md(RP), "",
           if (length(rows)) c("## Selected designs (gate values at R 10,000)", "", md(cbind(S[, c("philosophy", "gate_stage", "N_max", "objective")],
             data.frame(lapply(S[, paste0("gate_", names(NOM))], fmt)), recheck = S$gate_recheck_nominal)), "",
             sprintf("selected.csv md5 %s; cert_design.csv md5 %s (%d rows, seeds %d-%d)", tools::md5sum(file.path(OUT, "selected.csv")),
                     tools::md5sum(file.path(OUT, "cert_design.csv")), nrow(C), min(CERT_SEEDS), max(CERT_SEEDS)))
           else "No design selected: no certification phase.")
  writeLines(txt, file.path(OUT, "SELECT-READOUT.md")); cat(txt, sep = "\n")
  quit(status = 0)
}

if (PHASE == "readout") {
  dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  SL <- opt("--select"); S <- utils::read.csv(file.path(SL, "selected.csv"), stringsAsFactors = FALSE)
  C <- utils::read.csv(file.path(SL, "cert_design.csv"), stringsAsFactors = FALSE)
  for (f in c("selected.csv", "cert_design.csv")) if (!identical(unname(tools::md5sum(file.path(SL, f))), strsplit(readLines(file.path(SL, sub("csv$", "md5", f))), " ")[[1]][1]))
    stop(f, " md5 differs from the frozen value")
  fs <- list.files(opt("--cert"), "^rows\\.csv$", recursive = TRUE, full.names = TRUE)
  X <- if (length(fs)) do.call(rbind, lapply(fs, function(f) utils::read.csv(f, stringsAsFactors = FALSE))) else NULL
  out <- do.call(rbind, lapply(seq_len(nrow(S)), function(i) {
    want <- C[C$set == S$philosophy[i], ]
    x <- if (is.null(X)) NULL else X[X$point_id %in% want$point_id, ]
    ok <- !is.null(x) && nrow(x) == nrow(want) && !anyDuplicated(x$point_id) && all(x$status == "ok") &&
      all(x$engine_echo == "weibull") && all(x$R == R_CERT) && setequal(x$seed, CERT_SEEDS) &&
      isTRUE(all.equal(as.matrix(x[order(x$point_id), PN]), as.matrix(want[order(want$point_id), PN]), check.attributes = FALSE))
    base <- data.frame(philosophy = S$philosophy[i], N_max = S$N_max[i], stringsAsFactors = FALSE)
    if (!ok) return(cbind(base, verdict = "unresolved", n = NA, power = NA, power_LL = NA, type1 = NA, type1_UL = NA, t1b = NA, t1b_UL = NA,
                          Pc_H1 = NA, Pc_H1_LL = NA, Pc_H1_LL95 = NA, Pc_H0_UL = NA, Pc_H0 = NA, Pc_H0_UL95 = NA, Pc_H0_le_0.10 = NA, Pc_H0_le_0.50 = NA,
                          E0N = NA, E0N_mcse = NA, E1N = NA, E1N_mcse = NA,
                          note = sprintf("%d of %d seed rows found; all must be ok, weibull, R 10,000, seeds 48001-48005, frozen design", NROW(x), nrow(want))))
    n <- R_CERT * nrow(x); k <- function(v) sum(round(v * R_CERT))
    xp <- k(x$power); xt <- k(x$type1); xb <- k(x$type1_between); xc <- k(x$P_conversion); x0 <- k(x$P_conversion_null)
    pl <- cp_lo(xp, n, ALPHA); tu <- cp_hi(xt, n, ALPHA); bu <- cp_hi(xb, n, ALPHA); cl <- cp_lo(xc, n, ALPHA); cu <- cp_hi(x0, n, ALPHA)
    cert <- pl >= 0.80 && tu <= 0.10 && bu <= 0.10 && cl >= 0.50 && cu <= 0.10
    v <- if (cert) "certified" else paste0("not certified (", paste(c(if (pl < 0.80) "power", if (tu > 0.10) "type I", if (bu > 0.10) "between-arm type I",
      if (cl < 0.50) "Pr(convert | H1)", if (cu > 0.10) "Pr(convert | H0)"), collapse = ", "), ")")
    c0 <- cp_hi(x0, n, 0.05)
    cbind(base, verdict = v, n = n, power = xp / n, power_LL = pl, type1 = xt / n, type1_UL = tu, t1b = xb / n, t1b_UL = bu,
          Pc_H1 = xc / n, Pc_H1_LL = cl, Pc_H1_LL95 = cp_lo(xc, n, 0.05), Pc_H0_UL = cu, Pc_H0 = x0 / n, Pc_H0_UL95 = c0, Pc_H0_le_0.10 = c0 <= 0.10, Pc_H0_le_0.50 = c0 <= 0.50,
          E0N = mean(x$E0N), E0N_mcse = mse(x$E0N), E1N = mean(x$E1N), E1N_mcse = mse(x$E1N), note = "")
  }))
  utils::write.csv(out, file.path(OUT, "f4_recal.csv"), row.names = FALSE)
  show <- out; for (k in c("power", "power_LL", "type1", "type1_UL", "t1b", "t1b_UL", "Pc_H1", "Pc_H1_LL95", "Pc_H0", "Pc_H0_UL95")) show[[k]] <- fmt(show[[k]])
  for (k in c("E0N", "E0N_mcse", "E1N", "E1N_mcse")) show[[k]] <- fmt(show[[k]], 2)
  txt <- c("# Stage II F4-R certification readout (recalibrated seamless designs; all five constraints in the family)", "",
           sprintf("F4: m = %d, alpha = 0.05/%d = %.7f, exact one-sided Clopper-Pearson on pooled counts (seeds %d-%d x %d per check).",
                   M_F4, M_F4, ALPHA, min(CERT_SEEDS), max(CERT_SEEDS), R_CERT),
           "Certified iff power LL >= 0.80, type I UL <= 0.10, between-arm type I UL <= 0.10, Pr(convert | H1) LL >= 0.50 and Pr(convert | H0) UL <= 0.10, all at alpha 0.05/20 (columns Pc_H1_LL, Pc_H0_UL). Pointwise one-sided 95% limits (Pc_H1_LL95, Pc_H0_UL95) and Pr(convert | H0) against 0.50 are also reported.",
           sprintf("Philosophies without a selected design (failed searches) are listed in SELECT-READOUT.md; m stays %d.", M_F4), "",
           md(show))
  writeLines(txt, file.path(OUT, "F4-READOUT.md")); cat(txt, sep = "\n")
  quit(status = 0)
}
stop("unknown --phase")
