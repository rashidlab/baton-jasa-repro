# p6rep_stage.R -- staging verification for the P6 verification of the 10 reported designs
# (docs/reviews/jasa_round1/p6-reported-designs-prelaunch-2026-10-20.md Section 3.1). Read-only on the staged copies;
# no simulation. Writes out/designs_reported.{rds,csv} and prints a count summary (stage.log when redirected).
#   Rscript p6rep_stage.R <harness root, e.g. /proj/LAB/USER/e2_ll/harness_p6reported>
# Theta is built exactly as the frozen fresh-seed runs built it: scripts/multiseed_sensitivity.R load_design() at
# atbo-r1-fix e54c5bb1 (11 names for single- and multi-arm; names absent from the file become NA).
a <- commandArgs(TRUE); H <- a[1]; stopifnot(dir.exists(H))
S <- file.path(H, "staged")
spec <- data.frame(
  no = c(1, 2, 3, 4, 23, 24, 25, 26, 27, 28),
  sid = c("cohortA_H0_fut", "cohortA_admissible_fut", "cohortA_minimax_fut", "cohortA_admissible_EN_fut",
          paste0("doublet_triplet_", c("H0_fut", "admissible_fut", "minimax_fut", "admissible_EN_fut",
                                       "admissible_N_fut", "balanced_fut"))),
  md5_12 = c("35fea2a655b9", "5cc09f665b60", "8e94b628a77e", "2a4d4729faff", "6b476076e576", "9f4e3187d878",
             "6fa1d7086ffa", "4469975ca651", "f36640c71ec1", "882e429fe1cf"),
  seed0 = c(3025, 3025, 3025, 3025, 3025, 3025, 3025, 3025, 4025, 4025),
  paired = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE),
  family = c("freshseed24", "freshseed24", "freshseed24", "unpaired4", "freshseed24", "freshseed24", "freshseed24",
             "unpaired4", "dominating4", "dominating4"),
  m_family = c(24, 24, 24, 4, 24, 24, 24, 4, 4, 4),
  comparator = c(NA, NA, NA, NA, NA, NA, NA, NA, "doublet_triplet_minimax_fut", "doublet_triplet_admissible_fut"),
  stringsAsFactors = FALSE)
spec$design_id <- sprintf("R%02d", spec$no)
spec$trial_type <- ifelse(grepl("^cohortA_", spec$sid), "single_arm", "multi_arm")
spec$ref_row <- ifelse(spec$trial_type == "single_arm", "cohortA_admissible_fut", "doublet_triplet_admissible_fut")
spec$ref_problem <- ifelse(spec$trial_type == "single_arm", "P-SA", "P-B")
spec$seeds <- vapply(spec$seed0, function(s) paste(s + 0:4, collapse = ","), "")

theta_names <- c("total_n", "eff", "fut", "ev", "beat", "margin", "margin_E", "margin_F", "hr_margin",
                 "prior_strength", "n_intervals")
load_design <- function(f) {               # multiseed_sensitivity.R load_design(), base R
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  pivot <- function(name) {
    rows <- d[d$parameter == name & d$type == "design_parameter", ]
    if (nrow(rows) == 0) rows <- d[d$parameter == name, ]
    if (nrow(rows) == 0) return(NA_real_)
    as.numeric(rows$value[1])
  }
  stats::setNames(lapply(theta_names, pivot), theta_names)
}
oc <- function(f, nm) { d <- utils::read.csv(f, stringsAsFactors = FALSE)
  as.numeric(d$value[d$parameter == nm & d$type == "operating_characteristic"][1]) }

her <- utils::read.csv(file.path(S, "heritage", "philosophy_comparison_heritage.csv"), stringsAsFactors = FALSE)
fz_files <- c(file.path(S, "frozen", c("f6_cohortA_H0_fut_RECONSTRUCTED_2026-10_seeds3025-3029.csv",
  "f6_cohortA_admissible_minimax_fut_FRESHSEED_2026-10_seeds3025-3029.csv",
  "f6_betweenarm_LOCALFROZEN_2026-10_seeds3025-3029.csv",
  "f6_doublet_triplet_minimax_fut_FRESHSEED_2026-10_seeds3025-3029.csv",
  "scenB_dominating_FRESHSEED_2026-10_seeds4025-4029.csv")))
fz <- do.call(rbind, lapply(fz_files, function(f) { x <- utils::read.csv(f, stringsAsFactors = FALSE)
  x <- x[, c("scenario_id", "seed", "total_n", "beat", "K", "EN_null", "EN_alt", "power", "type1")]
  x$frozen_file <- basename(f); x }))
fsum <- utils::read.csv(file.path(S, "frozen", "freshseed_simultaneous_summary.csv"), stringsAsFactors = FALSE)
if (unname(substr(tools::md5sum(file.path(S, "frozen", "freshseed_simultaneous_summary.csv")), 1, 8)) != "562df3ec")
  stop("freshseed_simultaneous_summary.csv md5 != 562df3ec")
if (unname(substr(tools::md5sum(file.path(S, "frozen", "scenB_dominating_FRESHSEED_2026-10_seeds4025-4029_summary.csv")), 1, 8)) != "88143f79")
  stop("scenB_dominating summary md5 != 88143f79")
# theta-check logs written by the frozen fresh-seed runs: md5 of the best_design file each run read
tc <- unlist(lapply(Sys.glob(file.path(S, "frozen", "theta_check_*.txt")), readLines))
tc_md5 <- regmatches(tc, regexec("^== (\\S+) .*md5 best_design: ([0-9a-f]{32})", tc))
tc_md5 <- do.call(rbind, lapply(Filter(length, tc_md5), function(z) data.frame(sid = z[2], md5 = z[3])))

n_md5 <- n_her <- n_fzt <- 0L; issues <- character(0); rows <- list(); thetas <- list()
for (i in seq_len(nrow(spec))) {
  s <- spec[i, ]; f <- file.path(S, "params", paste0(s$sid, "_best_design.csv"))
  if (!file.exists(f)) { issues <- c(issues, sprintf("%s: parameter file missing", s$sid)); next }
  md5 <- unname(tools::md5sum(f)); ok_md5 <- substr(md5, 1, 12) == s$md5_12; n_md5 <- n_md5 + ok_md5
  if (!ok_md5) issues <- c(issues, sprintf("%s: md5 %s != spec %s", s$sid, substr(md5, 1, 12), s$md5_12))
  th <- load_design(f)
  if (any(is.na(unlist(th[c("total_n", "eff", "fut", "ev", "beat", "margin", "prior_strength", "n_intervals")]))))
    issues <- c(issues, sprintf("%s: a calibrated coordinate is NA", s$sid))
  if (s$trial_type == "multi_arm" && is.na(th$hr_margin)) issues <- c(issues, sprintf("%s: hr_margin NA", s$sid))
  for (k in c("total_n", "ev", "n_intervals")) if (!isTRUE(th[[k]] == round(th[[k]]))) issues <- c(issues, sprintf("%s: %s not integer", s$sid, k))
  h <- her[her$scenario_id == s$sid, ]
  pw <- oc(f, "power"); t1 <- oc(f, "type1")
  ok_her <- nrow(h) == 1 && h$n_max == th$total_n && abs(h$power - pw) <= 5e-4 && abs(h$type1 - t1) <= 5e-4
  n_her <- n_her + isTRUE(ok_her)
  if (!isTRUE(ok_her)) issues <- c(issues, sprintf("%s: heritage mismatch (rows %d)", s$sid, nrow(h)))
  seeds <- as.integer(strsplit(s$seeds, ",")[[1]])
  z <- fz[fz$scenario_id == s$sid, ]
  fz_ok <- NA; fz_note <- "unpaired (no frozen run at these seeds)"
  if (s$paired) {
    fz_ok <- nrow(z) == 5 && setequal(z$seed, seeds) && all(z$total_n == th$total_n) && all(z$K == th$n_intervals) &&
      all(abs(z$beat - th$beat) < 1e-12)
    fz_note <- sprintf("%d frozen rows in %s; total_n, beat, K equal", nrow(z), paste(unique(z$frozen_file), collapse = ";"))
    m5 <- tc_md5$md5[tc_md5$sid == s$sid]
    if (length(m5)) { fz_note <- paste0(fz_note, sprintf("; frozen theta-check md5 %s", if (all(m5 == md5)) "equal" else "DIFFERS"))
      fz_ok <- fz_ok && all(m5 == md5) }
    fs <- fsum[fsum$design == s$sid, ]
    if (s$family == "freshseed24" && (nrow(fs) != 2 || any(fs$m_family != 24) || any(fs$seeds != "3025-3029")))
      { fz_ok <- FALSE; fz_note <- paste0(fz_note, "; freshseed summary rows wrong") }
    n_fzt <- n_fzt + isTRUE(fz_ok)
    if (!isTRUE(fz_ok)) issues <- c(issues, sprintf("%s: frozen theta mismatch (%s)", s$sid, fz_note))
  } else if (nrow(z) > 0) issues <- c(issues, sprintf("%s: unpaired design has frozen rows", s$sid))
  thetas[[s$design_id]] <- th
  rows[[i]] <- data.frame(s, md5 = md5, md5_ok = ok_md5, heritage_n_max = h$n_max[1], heritage_power = h$power[1],
                          heritage_type1 = h$type1[1], file_power = pw, file_type1 = t1, heritage_ok = isTRUE(ok_her),
                          frozen_theta_ok = fz_ok, frozen_note = fz_note,
                          as.list(stats::setNames(unlist(th), paste0("theta_", theta_names))), stringsAsFactors = FALSE)
}
dz <- do.call(rbind, rows)
cat(sprintf("designs staged: %d | md5 matches: %d | heritage matches: %d | frozen-theta matches (paired): %d of %d\n",
            nrow(dz), n_md5, n_her, n_fzt, sum(spec$paired)))
if (length(issues)) { cat("ISSUES:\n"); cat(paste0("  - ", issues), sep = "\n") } else cat("no issues\n")
out <- file.path(H, "out", "designs_reported.rds")
if (file.exists(out)) stop("refusing to overwrite ", out)
saveRDS(list(designs = dz, theta = thetas, theta_names = theta_names, frozen_rows = fz, issues = issues,
             created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), out)
utils::write.csv(dz, sub("\\.rds$", ".csv", out), row.names = FALSE)
quit(status = if (length(issues)) 1 else 0)
