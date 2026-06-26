#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# Build philosophy_comparison_heritage.csv from W3 best_design.csv files.
#
# Heritage-faithful framing (per JASA revision):
#   Main text:   futility-only Optimal/Minimax/Admissible variants (Simon 1989, Jung 2004)
#                + 5 single-arm cohortA + 5 single-arm cohortB + 5 multi-arm doublet/triplet
#   Supp:        bidirectional sensitivity (Fleming 1982, Mander-Thompson 2010 + bidir
#                versions of all main-text philosophies for sensitivity comparison)
#                + futility-only Fleming/Alt-Optimal as additional sensitivity
#
# All values pulled from the W3 calibration baseline (results/pipeline/*).
# Warmstart sensitivity is reported in a separate appendix CSV, NOT used
# here, to avoid mixed-source cherry-picking concerns.

suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(readr); library(purrr)
})
source("R/recal_paths.R")
results_base <- recal_get_arg("--results_base", "results/pipeline_v04_nosnap")

extract_best <- function(scenario_id, philosophy, admissible_variant, objective_family,
                         stopping_structure, paper_section, base = NULL,
                         file_override = NULL) {
  # Unified no-snap tree: cohort inferred from scenario_id (recal_paths.R).
  if (!is.null(file_override)) {
    f <- file_override
  } else {
    f <- recal_design_path(scenario_id, "current", results_base)
  }
  if (!file.exists(f)) {
    warning("Missing: ", f); return(NULL)
  }
  d <- read_csv(f, show_col_types = FALSE)
  pivot <- function(name) {
    rows <- d[d$parameter == name, ]
    if (nrow(rows) == 0) return(NA_real_)
    as.numeric(rows$value[1])
  }
  trial_type <- if (grepl("^doublet_triplet", scenario_id)) "multi_arm" else "single_arm"
  tibble(
    scenario_id = scenario_id,
    trial_type = trial_type,
    n_max = pivot("total_n"),
    EN_null = pivot("EN_null"),
    EN_alt = pivot("EN_alt"),
    power = pivot("power"),
    type1 = pivot("type1"),
    PET_null = pivot("PET_fut_null"),
    PET_eff_alt = pivot("PET_eff_alt"),
    PET_eff_null = pivot("PET_eff_null"),
    philosophy = philosophy,
    admissible_variant = admissible_variant,
    objective_family = objective_family,
    stopping_structure = stopping_structure,
    paper_section = paper_section
  )
}

# Heritage-faithful main text: Simon Optimal/Minimax + Jung Admissible variants
# under futility-only stopping. Single-arm cohortA, cohortB, and multi-arm doublet/triplet.
main_text_rows <- list(
  # cohortA single-arm (TNBC, HR=0.42)
  list("cohortA_H0_fut",            "optimal",        NA,           "H0_optimal"),
  list("cohortA_admissible_EN_fut", "admissible_EN",  "favor_EN",   "admissible"),
  list("cohortA_admissible_fut",    "admissible",     "balanced",   "admissible"),
  list("cohortA_admissible_N_fut",  "admissible_N",   "favor_N",    "admissible"),
  list("cohortA_minimax_fut",       "minimax",        NA,           "minimax"),
  # cohortB single-arm (HR=0.67)
  list("cohortB_H0_fut",            "optimal",        NA,           "H0_optimal"),
  list("cohortB_admissible_EN_fut", "admissible_EN",  "favor_EN",   "admissible"),
  list("cohortB_admissible_fut",    "admissible",     "balanced",   "admissible"),
  list("cohortB_admissible_N_fut",  "admissible_N",   "favor_N",    "admissible"),
  list("cohortB_minimax_fut",       "minimax",        NA,           "minimax"),
  # multi-arm doublet/triplet (HR=0.67)
  list("doublet_triplet_H0_fut",            "optimal",       NA,         "H0_optimal"),
  list("doublet_triplet_admissible_EN_fut", "admissible_EN", "favor_EN", "admissible"),
  list("doublet_triplet_admissible_fut",    "admissible",    "balanced", "admissible"),
  list("doublet_triplet_admissible_N_fut",  "admissible_N",  "favor_N",  "admissible"),
  list("doublet_triplet_minimax_fut",       "minimax",       NA,         "minimax")
)

# Supp bidirectional sensitivity: Fleming and Alt-Optimal in their native
# bidirectional form, plus bidir variants of the main-text philosophies for
# sensitivity comparison.
supp_bidir_rows <- list(
  # cohortA single-arm bidir
  list("cohortA_H0_bidir",            "optimal",        NA,           "H0_optimal"),
  list("cohortA_balanced_bidir",      "fleming",        NA,           "balanced_EN"),
  list("cohortA_H1_bidir",            "alt_optimal",    NA,           "H1_optimal"),
  list("cohortA_admissible_EN_bidir", "admissible_EN",  "favor_EN",   "admissible"),
  list("cohortA_admissible_bidir",    "admissible",     "balanced",   "admissible"),
  list("cohortA_admissible_N_bidir",  "admissible_N",   "favor_N",    "admissible"),
  list("cohortA_minimax_bidir",       "minimax",        NA,           "minimax"),
  # cohortB single-arm bidir
  list("cohortB_H0_bidir",            "optimal",        NA,           "H0_optimal"),
  list("cohortB_balanced_bidir",      "fleming",        NA,           "balanced_EN"),
  list("cohortB_H1_bidir",            "alt_optimal",    NA,           "H1_optimal"),
  list("cohortB_admissible_EN_bidir", "admissible_EN",  "favor_EN",   "admissible"),
  list("cohortB_admissible_bidir",    "admissible",     "balanced",   "admissible"),
  list("cohortB_admissible_N_bidir",  "admissible_N",   "favor_N",    "admissible"),
  list("cohortB_minimax_bidir",       "minimax",        NA,           "minimax"),
  # multi-arm doublet/triplet bidir.
  # NOTE: doublet_triplet_gen_optimal is sourced from the post-HR-margin-fix
  # Fleming-warmstart calibration in the v04 campaign dir, NOT the Phase-1
  # campaign baseline. The Phase-1 baseline (E_0[N]=65.09, N_max=149) sat at a
  # BO local minimum that Fleming's calibrated point Pareto-dominated under
  # Optimal's own loss function. Seeding Stage 0 with Fleming's top-3
  # HF-verified designs recovered an Optimal design (E_0[N]=60.21, N_max=161,
  # weighted loss 64.97) that strictly improves on the Phase-1 baseline
  # (weighted loss 65.53) under Optimal's loss. Re-run under the corrected
  # evolveTrial 0.0.0.9001 simulator -- the earlier pre-fix override file
  # (results/pipeline_warmstart/.../doublet_triplet_gen_optimal_from_fleming)
  # was stale: dated 2026-05-07, before the 2026-05-20 HR-margin fixes.
  # See scripts/run_cross_philosophy_warmstart.R and Web App G.5.
  list("doublet_triplet_gen_optimal",       "optimal",       NA,         "H0_optimal",
       file_override = recal_design_path("doublet_triplet_gen_optimal", "current", results_base)),
  list("doublet_triplet_gen_fleming",       "fleming",       NA,         "balanced_EN"),
  list("doublet_triplet_gen_alt_optimal",   "alt_optimal",   NA,         "H1_optimal"),
  list("doublet_triplet_gen_admissible_EN", "admissible_EN", "favor_EN", "admissible"),
  list("doublet_triplet_gen_admissible",    "admissible",    "balanced", "admissible"),
  list("doublet_triplet_gen_admissible_N",  "admissible_N",  "favor_N",  "admissible"),
  list("doublet_triplet_gen_minimax",       "minimax",       NA,         "minimax")
)

# Supp futility-only sensitivity: Fleming and H1 with futility-only stopping
# (illustrating that the bidirectional-heritage philosophies can also be
# evaluated under fut-only as a methodological sensitivity).
supp_fut_sensitivity_rows <- list(
  list("cohortA_balanced_fut",          "fleming",     NA, "balanced_EN"),
  list("cohortA_H1_fut",                "alt_optimal", NA, "H1_optimal"),
  list("cohortB_balanced_fut",          "fleming",     NA, "balanced_EN"),
  list("cohortB_H1_fut",                "alt_optimal", NA, "H1_optimal"),
  list("doublet_triplet_balanced_fut",  "fleming",     NA, "balanced_EN"),
  list("doublet_triplet_H1_fut",        "alt_optimal", NA, "H1_optimal")
)

build <- function(rows, stopping_structure, paper_section) {
  bind_rows(map(rows, function(r) {
    fo <- if (!is.null(r$file_override)) r$file_override else NULL
    extract_best(
      scenario_id = r[[1]], philosophy = r[[2]], admissible_variant = r[[3]],
      objective_family = r[[4]], stopping_structure = stopping_structure,
      paper_section = paper_section, file_override = fo
    )
  }))
}

main_text  <- build(main_text_rows,            "futility_only", "main")
supp_bidir <- build(supp_bidir_rows,           "bidirectional", "supp")
supp_futsens <- build(supp_fut_sensitivity_rows, "futility_only", "supp")

heritage <- bind_rows(main_text, supp_bidir, supp_futsens)

dir.create("results/design_philosophy", showWarnings = FALSE, recursive = TRUE)
out_csv <- "results/design_philosophy/philosophy_comparison_heritage.csv"
write_csv(heritage, out_csv)

cat(sprintf("Wrote %s with %d rows\n", out_csv, nrow(heritage)))
cat(sprintf("  main:                   %d rows\n", sum(heritage$paper_section == "main")))
cat(sprintf("  supp (bidir):           %d rows\n",
            sum(heritage$paper_section == "supp" & heritage$stopping_structure == "bidirectional")))
cat(sprintf("  supp (fut sensitivity): %d rows\n",
            sum(heritage$paper_section == "supp" & heritage$stopping_structure == "futility_only")))

# Quick sanity: print main-text §4.2 multi-arm rows (the §4.2 main table data)
cat("\n=== §4.2 multi-arm main text (Table 5 source) ===\n")
print(as.data.frame(heritage %>%
  filter(trial_type == "multi_arm", paper_section == "main") %>%
  select(scenario_id, n_max, EN_null, EN_alt, power, type1, philosophy) %>%
  arrange(EN_null)),
  digits = 4, row.names = FALSE)
