# stage_t1.R -- builds the staged inputs of the tier 1 (main-text) retune (RETUNE-ALL-MANIFEST.md eb05ef6c Sections 2-3;
# PI rulings 2026-10-21k, 21l, 21m). Run once, locally, before the freeze. Writes under pilot/retune/staged/:
#   t1_tasks.tsv                 the 24 searches: task, seed (1000001 + 20000 k), scenario row, historical protocol
#                                reproduced, donor task (probes), historical run it replaces
#   cohortB_singlearm_t1.csv     F0 (1863cecb) header + the 3 Scenario A rows, byte-identical lines (audit copy)
#   cohortB_multiarm_t1.csv      F0 header + the 5 Scenario B rows, byte-identical lines (audit copy)
#   f0_files.md5                 md5 of every F0 file the drivers source or read (checked by every task; platform-
#                                neutral replacement of the git check where no .git is available)
#   STAGED.md5                   md5 of the three files above
# The CSV rows are NOT edited (harness injection, VERIFY_FREEZE.md D10). The search seed is injected through BO_SEED,
# the mechanism the historical restarts and probes used (F0 R/warmstart_core.R:1871-1875, env > argument). At run
# time the drivers parse the F0 CSV itself (as the historical runners did), so readr/read.csv type guessing is the
# historical one; the staged copies are the md5-checked record that the rows are the F0 rows.
#   Rscript stage_t1.R --f0 ~/Downloads/atbo-f0 --out pilot/retune/staged
a <- commandArgs(TRUE)
opt <- function(f, def = NULL) { i <- match(f, a); if (is.na(i)) { if (is.null(def)) stop("missing ", f); def } else a[i + 1] }
F0 <- normalizePath(opt("--f0")); OUT <- opt("--out")
F0_SHA <- "1863cecb928eca56d4e52fe202542630568a5f35"
if (!identical(system2("git", c("-C", F0, "rev-parse", "HEAD"), stdout = TRUE), F0_SHA)) stop("F0 not at 1863cecb")
if (length(system2("git", c("-C", F0, "status", "--porcelain", "--untracked-files=no"), stdout = TRUE))) stop("F0 has modified tracked files")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
SA <- "scenarios/cohortB_singlearm_production.csv"; MA <- "scenarios/cohortB_multiarm_production.csv"

# Manifest Section 2(a) rows (CSV:line) and the historical protocol of each tier-1 design.
rows <- data.frame(
  scenario_id = c("cohortA_H0_fut", "cohortA_admissible_fut", "cohortA_minimax_fut",
                  "doublet_triplet_H0_fut", "doublet_triplet_admissible_fut", "doublet_triplet_minimax_fut",
                  "doublet_triplet_admissible_N_fut", "doublet_triplet_balanced_fut"),
  csv = c(SA, SA, SA, MA, MA, MA, MA, MA), line = c(31L, 35L, 32L, 6L, 34L, 7L, 35L, 8L),
  design = c("R01", "R02", "R03", "R23", "R24", "R25", "R27", "R28"), stringsAsFactors = FALSE)
for (i in seq_len(nrow(rows))) {
  L <- readLines(file.path(F0, rows$csv[i]))
  if (!startsWith(L[rows$line[i]], paste0(rows$scenario_id[i], ","))) stop(rows$scenario_id[i], " is not at ", rows$csv[i], ":", rows$line[i])
  if (sum(startsWith(L, paste0(rows$scenario_id[i], ","))) != 1L) stop(rows$scenario_id[i], " not unique in ", rows$csv[i])
}
stage_csv <- function(csv, out) {
  L <- readLines(file.path(F0, csv)); r <- rows[rows$csv == csv, ]
  writeLines(c(L[1], L[sort(r$line)]), file.path(OUT, out))
}
stage_csv(SA, "cohortB_singlearm_t1.csv"); stage_csv(MA, "cohortB_multiarm_t1.csv")

# Tasks, k = 0..23 (seed 1000001 + 20000 k). Protocols (historical runner reproduced in-process by retune_run.R):
#   rws    run_v04_production.R Phase 1 -> scripts/run_warmstart_scenarios.R (F0, sequential path): parse_warmstart_scenarios,
#          n_init from the row (60), dimension_reduction TRUE / 0.05, verify_fidelity "high", no warm start
#   bws    scripts/run_bound_widen_smoke.R (main e2e7e6ca, not in F0; control mode, overrides ""): parse_single_scenario on
#          the readr row, n_init BO_N_INIT (90), verify_fidelity BO_HIGH_REPS (the integer 10000), verbose FALSE
#   xphil  scripts/run_cross_philosophy_warmstart.R (main 26e0b403): donor's top-3 feasible high-fidelity history rows
#          (from THIS retune's donor search, never a historical RDS), stage-1 bound pre-filter, n_init ignored by BATON
#          0.4.0 when a warm start is given (historical n_lhs 0)
tk <- data.frame(
  design = c("R01", "R02", "R03", "R01p", "R01p", "R02p", "R02p", rep("R23", 5), rep("R24", 5), rep("R25", 5), "R27", "R28"),
  role = c("base", "base", "base", "probe", "probe", "probe", "probe", rep("restart", 15), "base", "base"),
  scenario_id = c("cohortA_H0_fut", "cohortA_admissible_fut", "cohortA_minimax_fut",
                  "cohortA_H0_fut", "cohortA_H0_fut", "cohortA_admissible_fut", "cohortA_admissible_fut",
                  rep("doublet_triplet_H0_fut", 5), rep("doublet_triplet_admissible_fut", 5), rep("doublet_triplet_minimax_fut", 5),
                  "doublet_triplet_admissible_N_fut", "doublet_triplet_balanced_fut"),
  protocol = c("rws", "rws", "rws", rep("xphil", 4), rep("bws", 15), "rws", "rws"),
  donor_task = c(NA, NA, NA, "T02", "T03", "T01", "T03", rep(NA, 17)),
  restart = c(rep(NA, 7), rep(1:5, 3), NA, NA),
  historical_run = c("pipeline_v04_nosnap/cohortB_singlearm/cohortA_H0_fut (seed 2025; superseded by probe T05)",
                     "pipeline_v04_nosnap/cohortB_singlearm/cohortA_admissible_fut (seed 2025, adopted)",
                     "pipeline_v04_nosnap/cohortB_singlearm/cohortA_minimax_fut (seed 2025, adopted)",
                     "pipeline_warmstart_nosnap/cohortA_H0_fut__from__cohortA_admissible_fut (seed 2025, 103.9 min)",
                     "pipeline_warmstart_nosnap/cohortA_H0_fut__from__cohortA_minimax_fut (seed 2025, 76.3 min, ADOPTED R01)",
                     "pipeline_warmstart_nosnap/cohortA_admissible_fut__from__cohortA_H0_fut (seed 2025, 53.0 min)",
                     "pipeline_warmstart_nosnap/cohortA_admissible_fut__from__cohortA_minimax_fut (seed 2025, 92.0 min)",
                     sprintf("scenarioB_variance/doublet_triplet_H0_fut__seed%d%s", 2025:2029, c("", "", "", " (ADOPTED R23)", "")),
                     sprintf("scenarioB_variance/doublet_triplet_admissible_fut__seed%d%s", 2025:2029, c(" (ADOPTED R24)", "", "", " (nearest, failed five-seed check)", "")),
                     sprintf("scenarioB_variance/doublet_triplet_minimax_fut__seed%d%s", 2025:2029, c(" (ADOPTED R25)", "", "", "", "")),
                     "pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_admissible_N_fut (seed 2025)",
                     "pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_balanced_fut (seed 2025)"),
  stringsAsFactors = FALSE)
tk$k <- seq_len(nrow(tk)) - 1L
tk$task <- sprintf("T%02d", tk$k + 1L)
tk$seed <- 1000001L + 20000L * tk$k
tk$group <- ifelse(grepl("^cohortA", tk$scenario_id), "A", "B")
tk$trial_type <- ifelse(tk$group == "A", "single_arm", "multi_arm")
tk$csv <- ifelse(tk$group == "A", SA, MA)
tk$csv_line <- rows$line[match(tk$scenario_id, rows$scenario_id)]
tk$donor_scenario <- tk$scenario_id[match(tk$donor_task, tk$task)]
tk$n_init_expected <- ifelse(tk$protocol == "rws", 60L, ifelse(tk$protocol == "bws", 90L, 0L))
# Selection-check seeds (coordinator decision 10.2, the historical practice): ONE common five-seed set per design for all
# of its candidates (base + probes, or the five restarts), as multiseed_sensitivity.R checked every candidate on 2025-2029.
# New seeds in the unused tier 1 slot k = 24: 1480001 + 10 j + 0..4 (j = design index), disjoint from every search range
# (1000001 + 20000 k .. + 16003, k <= 23), from certification 900001-900010 and from tier 2a (2000001+).
tk$base_design <- sub("p$", "", tk$design)
DJ <- c(R01 = 0L, R02 = 1L, R03 = 2L, R23 = 3L, R24 = 4L, R25 = 5L, R27 = 6L, R28 = 7L)
tk$selection_seeds <- vapply(tk$base_design, function(d) paste(1480001L + 10L * DJ[[d]] + 0:4, collapse = ","), "")
tk$gate_seeds <- vapply(tk$seed, function(s) sprintf("%d-%d", s + 15001L, s + 15010L), "")
stopifnot(nrow(tk) == 24L, !anyDuplicated(tk$seed), all(diff(tk$seed) == 20000L))
ss <- as.integer(unlist(strsplit(unique(tk$selection_seeds), ",")))
stopifnot(length(ss) == 40L, !anyDuplicated(ss), all(ss > max(tk$seed) + 16003L), all(ss < 1500001L))
# donors are base tasks of the same scenario family (cohortA fut), run before the probe
stopifnot(all(tk$role[match(na.omit(tk$donor_task), tk$task)] == "base"))
cols <- c("task", "k", "seed", "design", "role", "group", "trial_type", "scenario_id", "csv", "csv_line", "protocol",
          "restart", "donor_task", "donor_scenario", "n_init_expected", "base_design", "selection_seeds", "gate_seeds", "historical_run")
utils::write.table(tk[, cols], file.path(OUT, "t1_tasks.tsv"), sep = "\t", quote = FALSE, row.names = FALSE, na = "")

# F0 files sourced or read at run time (all of R/, the simulator, globals, the two production CSVs).
ff <- c(sort(list.files(file.path(F0, "R"), "\\.R$", full.names = FALSE)))
ff <- c(file.path("R", ff), "scripts/sim_fun_evolveTrial_unified.R", "globals.yml", SA, MA)
m <- tools::md5sum(file.path(F0, ff))
writeLines(sprintf("%s  %s", m, ff), file.path(OUT, "f0_files.md5"))
st <- c("t1_tasks.tsv", "cohortB_singlearm_t1.csv", "cohortB_multiarm_t1.csv", "f0_files.md5")
writeLines(sprintf("%s  %s", tools::md5sum(file.path(OUT, st)), st), file.path(OUT, "STAGED.md5"))
cat(sprintf("staged %d tasks, %d F0 rows, %d F0 files\n", nrow(tk), nrow(rows), length(ff)))
print(tk[, c("task", "seed", "design", "role", "scenario_id", "protocol", "donor_task")], row.names = FALSE)
