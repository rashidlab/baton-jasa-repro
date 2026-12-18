# verify_readout.R -- Stage A readout (PI ruling 2026-10-21d execution item 3). Diagnostic only: no certification
# verdict is made from Stage A (freeze Section 5). Fails closed: if any Stage A or paired equivalence task output is
# missing or unreadable, any instrument file does not reproduce its engine row exactly (a missing chunk or trial), or
# the spend is missing or not a number, it writes NO-VERDICT.txt listing the gaps and no results, and exits 2.
#   Rscript verify_readout.R --stageA <dir> --equiv <dir> --tasks <verify_tasks.tsv> --freeze <VERIFY_FREEZE.md>
#       --spend <core-h> --out <dir>
# Reports: (1) engineering pass conditions (freeze Section 5.3); (2) model-change effects, off - on (M4) and
# Weibull - exponential (M1), with between-chunk MCSE (chunks = worker chunks, the independent units; plan Section
# 3.3(a) as corrected in 60d826c7) and the number of chunks; (3) pairing diagnostics on the aligned-start subset
# (trials whose RNG state at trial start is identical in both conditions) and on all trials; (4) the certification
# family definitions (quoted from the freeze); (5) numerical margins of the Stage A estimates to the thresholds;
# (6) actual (sacct spend, and per-task wall x CPUs) vs projected and worst-case compute.
`%||%` <- function(x, y) if (is.null(x)) y else x
a <- commandArgs(TRUE)
opt <- function(f) { i <- match(f, a); if (is.na(i)) stop("missing ", f); a[i + 1] }
SA <- opt("--stageA"); EQ <- opt("--equiv"); TT <- utils::read.delim(opt("--tasks"), stringsAsFactors = FALSE)
FZ <- opt("--freeze"); SP <- suppressWarnings(as.numeric(opt("--spend"))); OUT <- opt("--out")
VR <- Sys.getenv("VERIFY_ROOT", file.path(dirname(dirname(normalizePath(FZ)))))
source(file.path(VR, "R", "verify_m4_switch.R"))
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
# A reused output directory never keeps an earlier report: clear it before any verdict (commit review).
unlink(list.files(OUT, full.names = TRUE, all.files = TRUE, no.. = TRUE), recursive = TRUE)
gaps <- character(0); gap <- function(...) gaps <<- c(gaps, sprintf(...))
if (!is.finite(SP) || SP < 0) gap("spend '%s' missing or not a number", opt("--spend"))
sp <- function(v, i) as.numeric(vapply(strsplit(v, ","), `[`, "", i))
mcse_chunk <- function(d, ch) {            # d: per-trial difference (paired by chunk); ratio-estimator SE over chunks
  n <- tapply(rep(1, length(d)), ch, sum); s <- tapply(d, ch, sum); N <- sum(n); est <- sum(s) / N; C <- length(n)
  if (C < 2) return(c(est = est, se = NA, chunks = C))
  c(est = est, se = sqrt(C / (C - 1) * sum((s - n * est)^2) / N^2), chunks = C)
}
# ---- M4 ----------------------------------------------------------------------------------------------------------
m4 <- TT[TT$phase == "stageA_m4", ]; M4 <- list(); EVCHK <- list()
for (id in unique(m4$design)) {
  X <- list()
  for (sw in c("on", "off")) {
    t <- m4$task[m4$design == id & m4$switch == sw]; b <- file.path(SA, paste0("stageA_m4_", t))
    row <- tryCatch(utils::read.csv(file.path(b, "rows.csv"), stringsAsFactors = FALSE), error = function(e) NULL)
    tr <- tryCatch(verify_m4_read_trials(file.path(b, "trials")), error = function(e) NULL)
    if (is.null(row) || nrow(row) != 1 || isTRUE(row$error_flag)) { gap("%s %s: rows.csv missing or errored (%s)", id, sw, b); next }
    if (is.null(tr$T)) { gap("%s %s: instrument files missing", id, sw); next }
    T <- tr$T; arms <- strsplit(T$arms[1], ",")[[1]]; tgt <- if (length(arms) == 2) which(arms == "Triplet") else 1L
    if (length(tgt) != 1) { gap("%s: target arm not found", id); next }
    T$succ <- sp(T$stop_eff, tgt) + sp(T$final_eff, tgt); T$fut <- sp(T$stop_fut, tgt); T$eff <- sp(T$stop_eff, tgt)
    T$N <- Reduce(`+`, lapply(seq_along(arms), function(i) sp(T$n, i)))
    for (i in seq_along(arms)) T[[paste0("ev_", arms[i])]] <- sp(T$events, i)
    R <- row$R; ok <- TRUE
    for (h in c("null", "alt")) { u <- T[T$hyp == h, ]
      if (nrow(u) != R || anyDuplicated(u$sim)) { gap("%s %s %s: %d trial records for R = %d", id, sw, h, nrow(u), R); ok <- FALSE; next }
      if (mean(u$succ) != as.numeric(if (h == "alt") row$power else row$type1) || abs(mean(u$N) - row[[paste0("EN_", h)]]) > 1e-9 ||
          !isTRUE(all.equal(mean(u$fut), row[[paste0("PET_fut_", h)]])))
        { gap("%s %s %s: instrument does not reproduce the engine row (missing or extra trials)", id, sw, h); ok <- FALSE } }
    if (ok) X[[sw]] <- list(row = row, T = T, S = tr$S, arms = arms)
  }
  if (length(X) == 2) M4[[id]] <- X
}
# ---- M1 ----------------------------------------------------------------------------------------------------------
m1 <- TT[TT$phase == "stageA_m1", ]; M1 <- list()
rd_m1 <- function(b, sid) {
  r <- tryCatch(readRDS(file.path(b, "result.rds")), error = function(e) NULL)
  fs <- list.files(file.path(b, "trials"), "\\.rds$", full.names = TRUE)
  if (is.null(r) || !length(fs)) return(NULL)
  recs <- lapply(fs, readRDS); pid <- vapply(recs, function(z) as.character(z$pid), "")
  W <- lapply(split(seq_along(recs), pid), function(ix) {
    oc <- Filter(function(z) z$kind == "oc", recs[ix]); nb <- Filter(function(z) z$kind == "null_between", recs[ix])
    if (length(oc) != 1 || length(nb) != 1) return(NULL)
    list(start = oc[[1]]$start, alt = oc[[1]]$alt, null = oc[[1]]$null, nb = nb[[1]]$null_between) })
  if (any(vapply(W, is.null, TRUE))) return(NULL)
  names(W) <- vapply(W, `[[`, "", "start")
  cat_ <- function(k) do.call(rbind, lapply(names(W), function(s) cbind(W[[s]][[k]], chunk = s)))
  out <- list(row = r$row, alt = cat_("alt"), null = cat_("null"), nb = cat_("nb"), starts = names(W))
  R <- r$row$R
  if (nrow(out$alt) != R || nrow(out$null) != R || nrow(out$nb) != R ||
      !identical(mean(out$alt$is_success), r$row$power) || !identical(mean(out$null$is_success), r$row$type1) ||
      !identical(mean(out$nb$ba_efficacy), r$row$type1_between)) return(NULL)
  out
}
for (i in seq_len(nrow(m1))) {
  sid <- m1$design[i]; eqt <- TT$task[TT$phase == "equiv" & TT$design == sid & TT$R == 10000]
  E <- rd_m1(file.path(EQ, paste0("equiv_", eqt), "default_m1"), sid); Wb <- rd_m1(file.path(SA, paste0("stageA_m1_", m1$task[i]), "weibull_m1"), sid)
  if (is.null(E)) gap("%s: exponential arm (equiv %s) missing, unreadable or incomplete", sid, eqt)
  if (is.null(Wb)) gap("%s: Weibull arm (stageA_m1 %d) missing, unreadable or incomplete", sid, m1$task[i])
  if (!is.null(E) && !is.null(Wb)) { if (!setequal(E$starts, Wb$starts)) gap("%s: worker chunks do not pair", sid) else M1[[sid]] <- list(exp = E, wb = Wb) }
}
if (length(gaps)) {
  writeLines(c("NO VERDICT: Stage A readout incomplete (fail closed). Gaps:", paste0("- ", gaps)), file.path(OUT, "NO-VERDICT.txt"))
  cat(readLines(file.path(OUT, "NO-VERDICT.txt")), sep = "\n"); quit(status = 2)
}
# ---- tables ------------------------------------------------------------------------------------------------------
L <- c("# Stage A readout (diagnostic; not a certification)", "", sprintf("Generated %s from %s and %s.", format(Sys.time()), SA, EQ), "")
eff <- list(); pair <- list(); evt <- list(); eng <- list()
for (id in names(M4)) {
  on <- M4[[id]]$on; off <- M4[[id]]$off
  for (h in c("null", "alt")) {
    A <- on$T[on$T$hyp == h, ]; B <- off$T[off$T$hyp == h, ]; A <- A[order(A$sim), ]; B <- B[order(B$sim), ]
    stopifnot(identical(A$sim, B$sim), identical(A$chunk, B$chunk))
    for (k in c("succ", "fut", "eff", "N")) { m <- mcse_chunk(B[[k]] - A[[k]], A$chunk)
      eff[[length(eff) + 1]] <- data.frame(model = "M4", design = id, hyp = h, quantity = k, on_or_exp = mean(A[[k]]), off_or_wb = mean(B[[k]]),
                                           diff = m[["est"]], mcse_between_chunk = m[["se"]], chunks = m[["chunks"]]) }
    al <- A$rng0 == B$rng0
    dec <- (A$succ != B$succ) | (A$fut != B$fut) | (A$eff != B$eff) | (A$final_eff != B$final_eff) | (A$final_fut != B$final_fut)
    path <- dec | (A$final_time != B$final_time) | (A$N != B$N)
    pair[[length(pair) + 1]] <- data.frame(model = "M4", design = id, hyp = h, trials = nrow(A), aligned_start = sum(al),
      decision_changed_aligned = sum(dec & al), share_aligned = mean(dec[al]), decision_changed_all = sum(dec), share_all = mean(dec),
      path_changed_aligned = sum(path & al), path_changed_all = sum(path))
    for (arm in on$arms) { k <- paste0("ev_", arm)
      evt[[length(evt) + 1]] <- data.frame(design = id, hyp = h, arm = arm, final_events_on = mean(A[[k]]), final_events_off = mean(B[[k]]),
                                           rel_change = mean(B[[k]]) / mean(A[[k]]) - 1) }
    # deterministic pre-divergence events check on aligned-start trials, analyses with equal RNG digest and time
    SAo <- on$S; SBo <- off$S; viol <- 0L; ncmp <- 0L
    for (j in which(al)) { sa <- SAo[SAo$key == A$key[j], ]; sb <- SBo[SBo$key == B$key[j], ]; kk <- intersect(sa$k, sb$k)
      sa <- sa[match(kk, sa$k), ]; sb <- sb[match(kk, sb$k), ]
      ali <- cumprod(sa$rng == sb$rng & sa$time == sb$time) == 1
      ncmp <- ncmp + sum(ali); viol <- viol + sum(ali & (sa$n != sb$n | sb$events < sa$events)) }
    eng[[length(eng) + 1]] <- data.frame(design = id, hyp = h, nonadmin_censored_off = sum(off$S$nonadmin[off$S$key %in% B$key]),
      nonadmin_censored_on = sum(on$S$nonadmin[on$S$key %in% A$key]), analyses_compared = ncmp, events_check_violations = viol)
  }
}
for (sid in names(M1)) {
  E <- M1[[sid]]$exp; Wb <- M1[[sid]]$wb
  q <- list(power = c("alt", "is_success"), type1 = c("null", "is_success"), type1_between = c("nb", "ba_efficacy"),
            E1N = c("alt", "total_n"), E0N = c("null", "total_n"), conv_H1 = c("alt", "converted"), conv_H0 = c("null", "converted"))
  for (nm in names(q)) { e <- E[[q[[nm]][1]]]; w <- Wb[[q[[nm]][1]]]
    e <- e[order(e$chunk), ]; w <- w[order(w$chunk), ]
    ord <- function(z) unlist(lapply(split(seq_len(nrow(z)), z$chunk), identity))
    m <- mcse_chunk(as.numeric(w[[q[[nm]][2]]]) - as.numeric(e[[q[[nm]][2]]]), e$chunk)
    eff[[length(eff) + 1]] <- data.frame(model = "M1", design = sid, hyp = q[[nm]][1], quantity = nm, on_or_exp = mean(as.numeric(e[[q[[nm]][2]]])),
                                         off_or_wb = mean(as.numeric(w[[q[[nm]][2]]])), diff = m[["est"]], mcse_between_chunk = m[["se"]], chunks = m[["chunks"]]) }
  for (h in c("alt", "null", "nb")) { e <- E[[h]]; w <- Wb[[h]]
    same <- e$outcome == w$outcome & e$total_n == w$total_n & e$converted == w$converted
    pair[[length(pair) + 1]] <- data.frame(model = "M1", design = sid, hyp = h, trials = nrow(e), aligned_start = NA,
      decision_changed_aligned = NA, share_aligned = NA, decision_changed_all = sum(!same), share_all = mean(!same),
      path_changed_aligned = NA, path_changed_all = sum(!same))
    rt <- merge(as.data.frame(table(route = e$outcome)), as.data.frame(table(route = w$outcome)), by = "route", all = TRUE, suffixes = c("_exp", "_wb"))
    rt[is.na(rt)] <- 0
    write.csv(rt, file.path(OUT, sprintf("routes_%s_%s.csv", sid, h)), row.names = FALSE) }
}
eff <- do.call(rbind, eff); pair <- do.call(rbind, pair); evt <- do.call(rbind, evt); eng <- do.call(rbind, eng)
write.csv(eff, file.path(OUT, "model_change_effects.csv"), row.names = FALSE); write.csv(pair, file.path(OUT, "pairing.csv"), row.names = FALSE)
write.csv(evt, file.path(OUT, "events.csv"), row.names = FALSE); write.csv(eng, file.path(OUT, "engineering_checks.csv"), row.names = FALSE)
wb_differs <- vapply(names(M1), function(s) !identical(M1[[s]]$exp$row[c("power", "type1", "EN_null")], M1[[s]]$wb$row[c("power", "type1", "EN_null")]), TRUE)
cond <- c(sprintf("zero non-administrative censoring with dropout off: %s", all(eng$nonadmin_censored_off == 0)),
          sprintf("positive control, censoring present with dropout on: %s", all(eng$nonadmin_censored_on > 0)),
          sprintf("pre-divergence events check (off >= on, equal n, %d analyses): %d violations", sum(eng$analyses_compared), sum(eng$events_check_violations)),
          sprintf("Weibull differs from exponential (positive control), all four: %s", all(wb_differs)),
          sprintf("T-R2 and T-C1 on the shared university cluster: see EQUIV-PASS.txt (required before Stage A could be submitted)"))
pass <- all(eng$nonadmin_censored_off == 0) && all(eng$nonadmin_censored_on > 0) && sum(eng$events_check_violations) == 0 && all(wb_differs)
# margins (Stage A estimates of the corrected model, diagnostic) to the thresholds
mg <- rbind(
  do.call(rbind, lapply(names(M4), function(id) { r <- M4[[id]]$off$row
    data.frame(design = id, check = c("power >= 0.80", "type I <= 0.10"), estimate = c(r$power, r$type1), margin = c(r$power - 0.80, 0.10 - r$type1), R = r$R) })),
  do.call(rbind, lapply(names(M1), function(s) { r <- M1[[s]]$wb$row
    data.frame(design = s, check = c("power >= 0.80", "type I <= 0.10", "between-arm type I <= 0.10", "Pr(convert | H0) <= 0.50"),
               estimate = c(r$power, r$type1, r$type1_between, r$P_conversion_null),
               margin = c(r$power - 0.80, 0.10 - r$type1, 0.10 - r$type1_between, 0.50 - r$P_conversion_null), R = r$R) })))
write.csv(mg, file.path(OUT, "margins.csv"), row.names = FALSE)
alloc <- sum(vapply(names(M4), function(id) sum(M4[[id]]$on$row$alloc_core_s, M4[[id]]$off$row$alloc_core_s), 0)) +
  sum(vapply(names(M1), function(s) sum(M1[[s]]$wb$row$alloc_core_s, M1[[s]]$exp$row$alloc_core_s), 0))
fz <- readLines(FZ)
fl <- function(n) { x <- grep(paste0("^", n, ":"), fz, value = TRUE); if (length(x) == 1) sub("^[^:]+:[[:space:]]*", "", x) else "NA" }
wc <- with(TT[TT$phase %in% c("build", "equiv", "stageA_m4", "stageA_m1"), ], sum(cpus * (time_min * 60 + 30) / 3600))
tb <- function(d) { d[] <- lapply(d, function(x) if (is.numeric(x)) signif(x, 5) else x)
  c(paste("|", paste(names(d), collapse = " | "), "|"), paste("|", paste(rep("---", ncol(d)), collapse = " | "), "|"),
    apply(d, 1, function(r) paste("|", paste(r, collapse = " | "), "|"))) }
fam <- fz[seq(grep("^## 6", fz)[1], grep("^## 7", fz)[1] - 1)]
L <- c(L, "## 1. Engineering pass conditions", "", paste0("- ", cond), "", sprintf("Overall: %s", if (pass) "PASS" else "FAIL (stop; return to the PI)"), "",
       "## 2. Model-change effects (corrected minus historical; MCSE from between-chunk variance)", "", tb(eff), "",
       "## 3. Pairing diagnostics", "", "M4: aligned-start = RNG state at trial start identical in both runs. M1: Weibull changes every event time, so no trial is data-paired; the counts are outcome-record differences only.", "", tb(pair), "",
       "Final events per arm (relative change reported against the closed-form 3.6 to 8.2 percent; not gating):", "", tb(evt), "", tb(eng), "",
       "## 4. Certification-family definitions (quoted from the freeze)", "", fam, "",
       "## 5. Numerical margins of the Stage A estimates (diagnostic; Stage A makes no certification)", "", tb(mg), "",
       "## 6. Compute", "", sprintf("- Actual allocation to date, all program jobs (sacct spend, passed in): %.3f core-h", SP),
       sprintf("- Stage A and equivalence rows, wall x CPUs (in-R, excludes start-up and the R = 200 tasks): %.3f core-h", alloc / 3600),
       sprintf("- Projected (freeze VERIFY_PROJ_STAGE0A_CORE_H): %s core-h; worst case from the task table: %.3f core-h; ceiling %s core-h", fl("VERIFY_PROJ_STAGE0A_CORE_H"), wc, fl("STAGEV_TOTAL_CAP_CORE_H")))
writeLines(L, file.path(OUT, "STAGE-A-READOUT.md"))
cat(sprintf("Stage A readout written: %s (engineering %s)\n", file.path(OUT, "STAGE-A-READOUT.md"), if (pass) "PASS" else "FAIL"))
quit(status = if (pass) 0 else 1)
