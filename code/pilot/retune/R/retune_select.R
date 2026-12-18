# retune_select.R -- tier 1 selection, frozen (md5) before any certification job (RETUNE-ALL-MANIFEST.md Sections 3
# and 5 item 5; PI ruling 2026-10-21m D2: five restarts, original selection rule, between-restart variability reported).
#   Rscript retune_select.R --runs <dir holding search_<task>/ and selcheck_<task>/> --tasks <staged/t1_tasks.tsv>
#                           --out <select dir> [--test 1]
# Rules (historical, reproduced; nothing is tuned to outcomes):
#   Scenario A (R01, R02, R03). merge_cross_phil_warmstart_nosnap.R: per target, candidates = the base search and its
#     cross-philosophy probes (R01: T01, T04, T05; R02: T02, T06, T07; R03: T03 only); a candidate is feasible if its
#     gate values (best_design.csv, R 10,000) give power >= 0.80 and type I <= 0.10; the winner has the smallest
#     weighted_EN_N, and a probe replaces the base only if it improves the objective by more than 1e-6. Skipped or
#     errored probes are not candidates.
#   Scenario B (R23, R24, R25). RECAL_NOSNAP_RUNBOOK.md Section 6.2: over the five restarts, the multi-seed mean and
#     across-restart SD of (N_max, E0[N]) (gate values), standardized distance sqrt(z_N^2 + z_E0^2) of each restart to
#     the mean; the representative is the nearest restart whose five-seed check is strictly feasible at every seed.
#   #27, #28 (R27, R28). Single search: the search's design.
#   Every selected design must pass its five-seed check (power >= 0.80 and type I <= 0.10 at each of the five
#   selection seeds, R 10,000; historically "all 7 adopted designs verify 5/5"). A Scenario A or #27/#28 design that
#   fails it is NOT replaced here: the selection is blocked (SELECTION-BLOCKED.md) and goes to the PI.
# Outputs: selected.csv, cert_design.csv (design x certification seed, the frozen input of every certification job)
# and cert_design.md5, candidates.csv, variability.csv, SELECTION.md. A second selection into the same directory is
# refused.
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
RUNS <- normalizePath(opt("--runs")); TK <- utils::read.delim(opt("--tasks"), stringsAsFactors = FALSE, na.strings = "")
OUT <- opt("--out"); TEST <- identical(opt("--test", "0"), "1")
if (dir.exists(OUT) && length(list.files(OUT))) stop("refused: ", OUT, " exists (selection is frozen once)")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R_SEL <- 10000L; TOL <- 1e-6
CERT <- list(A = 900001:900005, B = 900001:900010)          # manifest Section 3: R 50,000 (A), 100,000 (B)
FAM <- c(R01 = "F1p", R02 = "F1p", R03 = "F1p", R23 = "F1p", R24 = "F1p", R25 = "F1p", R27 = "F2p", R28 = "F2p")
MFAM <- c(F1p = 24L, F2p = 4L)

rd <- function(task) {
  sd <- file.path(RUNS, paste0("search_", task)); cd <- file.path(RUNS, paste0("selcheck_", task))
  st <- if (file.exists(file.path(sd, "SEARCH-STATUS.txt"))) readLines(file.path(sd, "SEARCH-STATUS.txt"))[1] else "missing"
  c0 <- if (file.exists(file.path(sd, "candidate.csv"))) utils::read.csv(file.path(sd, "candidate.csv"), stringsAsFactors = FALSE) else NULL
  ev <- if (file.exists(file.path(sd, "evals.csv"))) utils::read.csv(file.path(sd, "evals.csv"), stringsAsFactors = FALSE) else NULL
  sm <- if (file.exists(file.path(sd, "search_result.rds"))) readRDS(file.path(sd, "search_result.rds"))$smoke_R else NA
  sc <- if (file.exists(file.path(cd, "rows.csv"))) utils::read.csv(file.path(cd, "rows.csv"), stringsAsFactors = FALSE) else NULL
  skipped <- grepl("^skipped", st)   # a probe skipped before any evaluation has no evals.csv and is not a candidate
  why <- c(if (!skipped && (is.null(ev) || !all(ev$engine_ok))) "engine echo not P6 + dropout off on every call",
           if (!TEST && !identical(as.integer(sm), 0L)) "smoke search",
           if (!is.null(sc) && !TEST && !all(sc$R == R_SEL & sc$n_rep == R_SEL)) "five-seed check not at R 10,000",
           if (!is.null(sc) && nrow(sc) != 5L) "five-seed check does not have 5 rows")
  data.frame(task = task, status = st, has_candidate = !is.null(c0), N_max = c0$N_max %||% NA, EN_null = c0$EN_null %||% NA,
             EN_alt = c0$EN_alt %||% NA, power = c0$power %||% NA, type1 = c0$type1 %||% NA, weighted_EN_N = c0$weighted_EN_N %||% NA,
             theta_json = c0$theta_json %||% NA, sel_n = if (is.null(sc)) NA else nrow(sc),
             sel_feasible = if (is.null(sc)) NA else sum(sc$power >= 0.80 & sc$type1 <= 0.10),
             sel_power_min = if (is.null(sc)) NA else min(sc$power), sel_type1_max = if (is.null(sc)) NA else max(sc$type1),
             sel_E0N_mean = if (is.null(sc)) NA else mean(sc$EN_null), invalid = paste(why, collapse = "; "), stringsAsFactors = FALSE)
}
`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
C <- do.call(rbind, lapply(TK$task, rd)); C <- cbind(TK[match(C$task, TK$task), c("design", "role", "group", "scenario_id", "restart", "seed")], C)
C$gate_feasible <- C$has_candidate & C$power >= 0.80 & C$type1 <= 0.10
C$sel_pass <- !is.na(C$sel_feasible) & C$sel_feasible == 5L
# one optimizer release across every search and five-seed check (ruling 21o: the version is an explicit parameter)
bv <- unique(unlist(lapply(TK$task, function(t) { f <- file.path(RUNS, paste0("search_", t), "candidate.csv")
  g <- file.path(RUNS, paste0("selcheck_", t), "rows.csv")
  c(if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE)$baton_version, if (file.exists(g)) utils::read.csv(g, stringsAsFactors = FALSE)$baton_version) })))
if (length(bv) > 1L) stop("runs used more than one BATON version: ", paste(bv, collapse = ", "))
bad <- C[nzchar(C$invalid), ]
if (nrow(bad)) { writeLines(c("# SELECTION REFUSED", "", sprintf("- %s: %s", bad$task, bad$invalid)), file.path(OUT, "SELECTION-REFUSED.md"))
  stop("invalid runs: ", paste(bad$task, collapse = ", ")) }

sel <- list(); notes <- character(0); block <- character(0)
pick <- function(design, task, rule) sel[[design]] <<- data.frame(design = design, task = task, rule = rule, stringsAsFactors = FALSE)
# ---- Scenario A ----------------------------------------------------------------------------------------------------
for (d in c("R01", "R02", "R03")) {
  sid <- C$scenario_id[C$design == d & C$role == "base"]
  cc <- C[C$scenario_id == sid & C$group == "A" & C$role %in% c("base", "probe") & C$has_candidate & !grepl("^skipped|^error", C$status), ]
  base <- cc[cc$role == "base", ]
  if (nrow(base) != 1L) { block <- c(block, sprintf("%s: base search has no candidate", d)); next }
  f <- cc[cc$gate_feasible, ]
  if (!nrow(f)) { block <- c(block, sprintf("%s: no gate-feasible candidate", d)); next }
  w <- f[which.min(f$weighted_EN_N), ]
  if (w$role != "base" && !(w$weighted_EN_N < base$weighted_EN_N - TOL)) w <- base
  if (!base$gate_feasible && w$role == "base") { block <- c(block, sprintf("%s: base not gate-feasible and no improving probe", d)); next }
  notes <- c(notes, sprintf("%s (%s): candidates %s; winner %s (weighted_EN_N %.4f; base %.4f)", d, sid,
                            paste(sprintf("%s[%s, obj %.4f, gate %s]", cc$task, cc$role, cc$weighted_EN_N, ifelse(cc$gate_feasible, "feasible", "infeasible")), collapse = ", "),
                            w$task, w$weighted_EN_N, base$weighted_EN_N))
  if (!w$sel_pass) { block <- c(block, sprintf("%s: winner %s fails the five-seed check (%s of 5 strictly feasible)", d, w$task, w$sel_feasible)); next }
  pick(d, w$task, "merge rule (min weighted_EN_N among gate-feasible base + probes)")
}
# ---- Scenario B five restarts ----------------------------------------------------------------------------------------
V <- list()
for (d in c("R23", "R24", "R25")) {
  cc <- C[C$design == d & C$role == "restart", ]
  ok <- cc[cc$status == "gate_success" & cc$has_candidate, ]
  if (nrow(ok) < nrow(cc)) notes <- c(notes, sprintf("%s: %d of 5 restarts ended without gate success (%s); mean and SD use the %d that did",
                                                     d, nrow(cc) - nrow(ok), paste(cc$task[!cc$task %in% ok$task], collapse = ","), nrow(ok)))
  if (nrow(ok) < 2L) { block <- c(block, sprintf("%s: fewer than two usable restarts", d)); next }
  mN <- mean(ok$N_max); mE <- mean(ok$EN_null); sN <- stats::sd(ok$N_max); sE <- stats::sd(ok$EN_null)
  zz <- function(x, m, s) if (is.finite(s) && s > 0) (x - m) / s else 0
  ok$dist <- sqrt(zz(ok$N_max, mN, sN)^2 + zz(ok$EN_null, mE, sE)^2)
  if (!(sN > 0) || !(sE > 0)) notes <- c(notes, sprintf("%s: an across-restart SD is 0 (N_max SD %.3f, E0[N] SD %.3f); that axis contributes 0", d, sN, sE))
  ok <- ok[order(ok$dist), ]; ok$rank <- seq_len(nrow(ok))
  V[[d]] <- ok
  w <- ok[ok$sel_pass, ]
  notes <- c(notes, sprintf("%s: mean N_max %.2f (SD %.2f), mean E0[N] %.2f (SD %.2f); order by distance %s", d, mN, sN, mE, sE,
                            paste(sprintf("%s(r%d, d=%.3f, 5-seed %s/5)", ok$task, ok$restart, ok$dist, ok$sel_feasible), collapse = " ")))
  if (!nrow(w)) { block <- c(block, sprintf("%s: no restart passes the five-seed check", d)); next }
  pick(d, w$task[1], sprintf("nearest to the five-restart mean among five-seed-feasible restarts (distance rank %d)", w$rank[1]))
}
# ---- #27, #28 --------------------------------------------------------------------------------------------------------
for (d in c("R27", "R28")) {
  x <- C[C$design == d, ]
  if (!x$has_candidate || x$status != "gate_success") { block <- c(block, sprintf("%s: search %s ended %s", d, x$task, x$status)); next }
  if (!x$sel_pass) { block <- c(block, sprintf("%s: %s fails the five-seed check (%s of 5)", d, x$task, x$sel_feasible)); next }
  pick(d, x$task, "single search")
}
utils::write.csv(C, file.path(OUT, "candidates.csv"), row.names = FALSE)
VV <- if (length(V)) do.call(rbind, V) else NULL
var_sum <- if (is.null(VV)) NULL else do.call(rbind, lapply(split(VV, VV$design), function(v) data.frame(design = v$design[1],
  restarts = nrow(v), N_max_mean = mean(v$N_max), N_max_sd = stats::sd(v$N_max), N_max_min = min(v$N_max), N_max_max = max(v$N_max),
  E0N_mean = mean(v$EN_null), E0N_sd = stats::sd(v$EN_null), E0N_min = min(v$EN_null), E0N_max = max(v$EN_null),
  obj_mean = mean(v$weighted_EN_N), obj_sd = stats::sd(v$weighted_EN_N), five_seed_feasible = sum(v$sel_pass))))
if (!is.null(VV)) utils::write.csv(VV[, c("design", "task", "restart", "seed", "N_max", "EN_null", "EN_alt", "power", "type1", "weighted_EN_N",
                                         "dist", "rank", "sel_feasible", "sel_power_min", "sel_type1_max")], file.path(OUT, "variability_restarts.csv"), row.names = FALSE)
if (!is.null(var_sum)) utils::write.csv(var_sum, file.path(OUT, "variability.csv"), row.names = FALSE)
tb <- function(d) { d[] <- lapply(d, function(x) if (is.numeric(x)) signif(x, 5) else x)
  c(paste("|", paste(names(d), collapse = " | "), "|"), paste("|", paste(rep("---", ncol(d)), collapse = " | "), "|"),
    apply(d, 1, function(r) paste("|", paste(r, collapse = " | "), "|"))) }
if (length(block)) {
  writeLines(c("# SELECTION BLOCKED (goes to the PI; nothing frozen, no certification may start)", "", sprintf("- %s", block), "",
               "## Notes", "", sprintf("- %s", notes)), file.path(OUT, "SELECTION-BLOCKED.md"))
  cat(readLines(file.path(OUT, "SELECTION-BLOCKED.md")), sep = "\n"); quit(status = 1)
}
S <- do.call(rbind, sel); S <- cbind(S, C[match(S$task, C$task), c("scenario_id", "group", "seed", "N_max", "EN_null", "EN_alt", "power", "type1",
                                                                     "weighted_EN_N", "sel_feasible", "sel_E0N_mean", "theta_json")])
S$family <- FAM[S$design]; S$m <- MFAM[S$family]
utils::write.csv(S, file.path(OUT, "selected.csv"), row.names = FALSE)
CD <- do.call(rbind, lapply(seq_len(nrow(S)), function(i) data.frame(design = S$design[i], task = S$task[i], scenario_id = S$scenario_id[i],
  family = S$family[i], m = S$m[i], cert_seed = CERT[[S$group[i]]], theta_json = S$theta_json[i], stringsAsFactors = FALSE)))
CD$cert_task <- seq_len(nrow(CD))
utils::write.csv(CD, file.path(OUT, "cert_design.csv"), row.names = FALSE)
writeLines(sprintf("%s  cert_design.csv", tools::md5sum(file.path(OUT, "cert_design.csv"))), file.path(OUT, "cert_design.md5"))
writeLines(c("# Tier 1 retune selection (frozen)", "", sprintf("Generated %s from %s; BATON %s.%s", format(Sys.time()), RUNS, paste(bv, collapse = ","), if (TEST) " TEST MODE (not R 10,000)." else ""), "",
             "## Selected designs", "", tb(S[, c("design", "task", "rule", "N_max", "EN_null", "power", "type1", "weighted_EN_N", "sel_feasible")]), "",
             "## Between-restart variability, Scenario B (gate values, five restarts)", "", if (is.null(var_sum)) "none" else tb(var_sum), "",
             if (is.null(VV)) "" else tb(VV[, c("design", "task", "restart", "N_max", "EN_null", "weighted_EN_N", "dist", "rank", "sel_feasible")]), "",
             "Historical reference (RECAL_NOSNAP_RUNBOOK.md 6.2, 422eb40 with dropout): Minimax N_max 99.4 +/- 2.7, E0[N] 82.9 +/- 3.7;",
             "Admissible 103.4 +/- 1.1, 72.7 +/- 0.9; Optimal 133.8 +/- 14.4, 65.9 +/- 2.6.", "",
             "## Notes", "", sprintf("- %s", notes), "",
             sprintf("cert_design.csv: %d rows (design x certification seed), md5 %s", nrow(CD), tools::md5sum(file.path(OUT, "cert_design.csv")))),
           file.path(OUT, "SELECTION.md"))
cat(sprintf("selection frozen: %d designs, %d certification tasks -> %s\n", nrow(S), nrow(CD), OUT))
