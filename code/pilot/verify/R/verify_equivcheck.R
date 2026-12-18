# verify_equivcheck.R -- the shared university cluster environment and simulator equivalence check (PI ruling 2026-10-21d D4 amendment;
# freeze Section 4). Fail closed: any missing or unreadable task output is a FAIL.
#   Rscript verify_equivcheck.R <equiv tag dir> <staged dir>        exit 0 = PASS (all checks), 1 = FAIL
# E1 (equiv 1-4, R = 200, 2 CPUs, seed 3025): M1 build with no event_model and with "exponential" explicitly equals
#     the E2 frozen 422eb40 library on the shared university cluster: identical() on the whole result (default) and on every frozen field
#     (explicit; plus echo "exponential").
# E2 (equiv 5-8, R = 10,000, 19 CPUs, seed 3025, instrument on): M1 build default reproduces the stored seamless row
#     (table5_seamless_CORRECTED_hrmargin_2026-10_seeds3025-3029.csv, produced locally under R 4.6.0): power, type I
#     and between-arm type I counts out of 10,000 equal; E0[N], E1[N] equal to 1e-9 (the stored values are exact
#     multiples of 1/10,000).
# E3 (equiv 9-10 = T-R2): M4 build, switch default, R25 seed 3025 and R27 seed 4025 at R = 10,000 and 19 CPUs
#     reproduce the stored P6 rows (p6rep_R10k_rows_all.csv): power and type I counts equal, every other numeric
#     outcome column equal to relative 1e-12; switch log "absent", every worker probe TRUE.
a <- commandArgs(TRUE); D <- a[1]; ST <- a[2]
ONLY <- if (length(a) >= 4 && a[3] == "--only") strsplit(a[4], ",")[[1]] else c("E1", "E2", "E3")   # --only: local tests only
`%||%` <- function(x, y) if (is.null(x)) y else x
res <- character(0); chk <- function(ok, msg) res <<- c(res, sprintf("%s %s", if (isTRUE(ok)) "PASS" else "FAIL", msg))
rd <- function(f) tryCatch(readRDS(f), error = function(e) NULL)
sids <- c("cohortB_hybrid_minimax_bidir", "cohortB_hybrid_H0_bidir", "cohortB_hybrid_balanced_bidir", "cohortB_hybrid_H1_bidir")
if ("E1" %in% ONLY) for (i in 1:4) {
  b <- file.path(D, paste0("equiv_", i))
  fz <- rd(file.path(b, "frozen_frozen", "result.rds")); df <- rd(file.path(b, "default_m1", "result.rds"))
  ex <- rd(file.path(b, "exponential_m1", "result.rds"))
  ok <- !is.null(fz) && !is.null(df) && !is.null(ex) && fz$row$scenario_id == sids[i]
  chk(ok && identical(fz$res, df$res), sprintf("E1 %s default == frozen 422eb40 (identical)", sids[i]))
  ex2 <- ex$res; ex2$event_model <- NULL   # removing the echo keeps the attributes (variance, n_rep)
  chk(ok && identical(ex2, fz$res) && identical(ex$res$event_model, "exponential") &&
        setequal(names(ex$res), c(names(fz$res), "event_model")),
      sprintf("E1 %s explicit exponential == frozen on every frozen field, echo exponential", sids[i]))
  chk(ok && all(df$log$echo == "absent") && all(ex$log$echo == "exponential"), sprintf("E1 %s switch log", sids[i]))
}
st <- utils::read.csv(file.path(ST, "table5_seamless_CORRECTED_hrmargin_2026-10_seeds3025-3029.csv"), stringsAsFactors = FALSE)
if ("E2" %in% ONLY) for (i in 1:4) {
  r <- rd(file.path(D, paste0("equiv_", i + 4), "default_m1", "result.rds"))
  s <- st[st$scenario_id == sids[i] & st$seed == 3025, ]
  ok <- !is.null(r) && nrow(s) == 1 && r$row$R == 10000 && r$row$seed == 3025
  cnt <- function(x) round(x * 10000)
  chk(ok && cnt(r$row$power) == cnt(s$power) && cnt(r$row$type1) == cnt(s$type1) && cnt(r$row$type1_between) == cnt(s$type1_between) &&
        abs(r$row$EN_null - s$EN_null) < 1e-9 && abs(r$row$EN_alt - s$EN_alt) < 1e-9,
      sprintf("E2 %s the shared university cluster full-R reproduces stored row (power %s/%s type1 %s/%s between %s/%s EN0 %s/%s)", sids[i],
              format(r$row$power %||% NA), s$power[1], format(r$row$type1 %||% NA), s$type1[1], format(r$row$type1_between %||% NA),
              s$type1_between[1], format(r$row$EN_null %||% NA), s$EN_null[1]))
}
p6 <- utils::read.csv(file.path(ST, "p6rep_R10k_rows_all.csv"), stringsAsFactors = FALSE)
cols <- c("power", "type1", "EN_null", "EN_alt", "EN_null_var", "EN_alt_var", "PET_fut_null", "PET_fut_alt", "PET_eff_null", "PET_eff_alt")
if ("E3" %in% ONLY) for (k in 1:2) {
  id <- c("R25", "R27")[k]; sd <- c(3025, 4025)[k]; b <- file.path(D, paste0("equiv_", 8 + k))
  x <- tryCatch(utils::read.csv(file.path(b, "rows.csv"), stringsAsFactors = FALSE), error = function(e) NULL)
  s <- p6[p6$design_id == id & p6$seed == sd & p6$mode == "p6", ]
  ok <- !is.null(x) && nrow(x) == 1 && nrow(s) == 1 && !x$error_flag
  rel <- if (ok) vapply(cols, function(cn) { u <- x[[cn]]; v <- s[[cn]]; if (v == 0) abs(u) else abs(u - v) / abs(v) }, 0) else NA
  chk(ok && x$power_count == s$power_count && x$type1_count == s$type1_count && all(rel <= 1e-12),
      sprintf("E3 T-R2 %s seed %d reproduces stored P6 row (counts %s/%s, %s/%s; max rel %s)", id, sd, format(x$power_count %||% NA),
              s$power_count[1], format(x$type1_count %||% NA), s$type1_count[1], format(max(rel))))
  lg <- tryCatch(utils::read.delim(file.path(b, "switch_calls.tsv"), header = FALSE, colClasses = "character"), error = function(e) NULL)
  pr <- unlist(lapply(list.files(file.path(b, "probe"), full.names = TRUE), function(f) utils::read.delim(f, header = FALSE, colClasses = "character")$V3))
  chk(!is.null(lg) && all(lg$V4 == "absent") && length(pr) >= 2 && all(pr == "TRUE"), sprintf("E3 %s switch default: nothing passed, workers saw TRUE", id))
}
cat(res, sep = "\n")
nf <- sum(startsWith(res, "FAIL")); cat(sprintf("EQUIV: %s (%d checks, %d failed)\n", if (nf || !setequal(ONLY, c("E1", "E2", "E3"))) (if (nf) "FAIL" else "PARTIAL-LOCAL") else "PASS", length(res), nf))
quit(status = if (nf) 1 else if (!setequal(ONLY, c("E1", "E2", "E3"))) 3 else 0)   # 3: partial (local), never PASS
