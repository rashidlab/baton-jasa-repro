#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# Aggregate verification-fidelity operating characteristics across all calibrated
# designs (single-arm, between-arm, seamless) into a single coverage CSV that
# Web Appendix E can analyze. Replaces the prior 6-row constraint_coverage_analysis.csv
# (which was a narrow ablation) with the full main-text design set.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

# Relative paths below assume the working directory is the repository root;
# run this script from the repo root (e.g. `Rscript scripts/regenerate_coverage_analysis.R`).

PHIL_PATH    <- "results/design_philosophy/philosophy_comparison_heritage.csv"
SEAMLESS_PATH <- "results/design_philosophy/seamless_design_summary.csv"
OUT_PATH     <- "results/constraint_coverage_analysis.csv"

# Constraint thresholds (main text Table 2)
POWER_MIN  <- 0.80
TYPE1_MAX  <- 0.10

# Map cohort from scenario_id prefix
infer_cohort <- function(sid) {
  case_when(
    grepl("cohortA|^TNBC|tnbc",   sid, ignore.case = TRUE) ~ "A",
    grepl("cohortB|hybrid|doublet", sid, ignore.case = TRUE) ~ "B",
    TRUE ~ NA_character_
  )
}

# --- Single-arm + between-arm philosophy designs ----------------------------
phil <- read_csv(PHIL_PATH, show_col_types = FALSE)

phil_long <- phil %>%
  transmute(
    source       = trial_type,             # single_arm or multi_arm (multi_arm = between-arm)
    design       = scenario_id,
    philosophy   = philosophy,
    cohort       = infer_cohort(scenario_id),
    stopping     = stopping_structure,
    paper_section = paper_section,
    power        = power,
    type1        = type1,
    n_max        = n_max,
    EN_null      = EN_null,
    EN_alt       = EN_alt
  )

# --- Seamless designs --------------------------------------------------------
seamless <- read_csv(SEAMLESS_PATH, show_col_types = FALSE)

seamless_long <- seamless %>%
  filter(!is.na(power), !is.na(type1)) %>%
  transmute(
    source       = "seamless",
    design       = scenario_id,
    philosophy   = philosophy,
    cohort       = infer_cohort(scenario_id),
    stopping     = NA_character_,
    paper_section = "supplement",
    power        = power,
    type1        = type1,
    n_max        = max_N,
    EN_null      = EN_null,
    EN_alt       = EN_alt
  )

# --- Combine -----------------------------------------------------------------
coverage <- bind_rows(phil_long, seamless_long) %>%
  mutate(
    power_satisfied = power  >= POWER_MIN,
    type1_satisfied = type1  <= TYPE1_MAX,
    both_satisfied  = power_satisfied & type1_satisfied,
    power_margin    = power  - POWER_MIN,
    type1_margin    = TYPE1_MAX - type1
  ) %>%
  select(
    source, design, philosophy, cohort, stopping, paper_section,
    n_max, EN_null, EN_alt, power, type1,
    power_satisfied, type1_satisfied, both_satisfied,
    power_margin, type1_margin
  )

write_csv(coverage, OUT_PATH)

# --- Print headline statistics ----------------------------------------------
cat("\n========== Coverage analysis regenerated ==========\n")
cat("Total designs:", nrow(coverage), "\n")
cat("  single_arm:",  sum(coverage$source == "single_arm"), "\n")
cat("  between-arm:", sum(coverage$source == "multi_arm"), "\n")
cat("  seamless:",    sum(coverage$source == "seamless"), "\n\n")

cat("Constraint satisfaction (aggregate):\n")
cat("  Power >= 0.80:    ", sum(coverage$power_satisfied), "/", nrow(coverage),
    sprintf(" (%.1f%%)\n", 100 * mean(coverage$power_satisfied)))
cat("  Type1 <= 0.10:    ", sum(coverage$type1_satisfied), "/", nrow(coverage),
    sprintf(" (%.1f%%)\n", 100 * mean(coverage$type1_satisfied)))
cat("  Both satisfied:   ", sum(coverage$both_satisfied), "/", nrow(coverage),
    sprintf(" (%.1f%%)\n\n", 100 * mean(coverage$both_satisfied)))

cat("Correlation between power and type1 estimates:\n")
cat("  Pearson:  ", round(cor(coverage$power, coverage$type1, use = "complete.obs"), 3), "\n")
cat("  Spearman: ", round(cor(coverage$power, coverage$type1, method = "spearman", use = "complete.obs"), 3), "\n\n")

cat("Stratified by source x cohort:\n")
strat <- coverage %>%
  group_by(source, cohort) %>%
  summarise(
    n = n(),
    pct_power_sat = mean(power_satisfied),
    pct_type1_sat = mean(type1_satisfied),
    pct_both_sat  = mean(both_satisfied),
    .groups = "drop"
  )
print(strat, n = Inf)

cat("\nMargin statistics (jointly feasible designs only):\n")
fb <- coverage %>% filter(both_satisfied)
cat("  mean power margin: ",  round(mean(fb$power_margin), 4),
    " (SD ", round(sd(fb$power_margin), 4), ")\n", sep = "")
cat("  mean type1 margin: ", round(mean(fb$type1_margin), 4),
    " (SD ", round(sd(fb$type1_margin), 4), ")\n", sep = "")

cat("\nWrote:", OUT_PATH, "\n")
