#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# update_manuscript_figures.R
# Update manuscript figures with latest calibration results
#
# IMPORTANT: This script uses results with UNBOUNDED efficacy stopping.
# For publication, consider using the Simon-comparable results instead:
#
#   Main manuscript (Simon-comparable, futility-only):
#     Rscript scripts/update_manuscript_figures_simon.R
#
#   Supplementary (unbounded efficacy):
#     Rscript scripts/update_manuscript_figures_supplement.R
#
# Usage: Rscript scripts/update_manuscript_figures.R
#
# Data source: <results_base>/<cohort>/<scenario_id>/ (default results/pipeline_v04_nosnap; --results_base to override)

library(tidyverse)
library(ggplot2)

cat("=============================================================\n")
cat("Updating Manuscript Figures with Latest Results\n")
cat("=============================================================\n\n")

# Source JASA theme
source("R/jasa_theme.R")

# Create directories
dir.create("figures", showWarnings = FALSE)
dir.create("results/design_philosophy", recursive = TRUE, showWarnings = FALSE)

source("R/recal_paths.R")
results_base <- recal_get_arg("--results_base", "results/pipeline_v04_nosnap")

# =============================================================================
# Helper Function: Load results with warmstart/PET-constrained fallback
# =============================================================================

load_scenario_result <- function(scenario, trial_type = "single_arm") {
  # Primary source: pipeline_v04 (Jung-canon admissible recalibration, May 2026).
  # Unified no-snap tree: <results_base>/<cohort>/<scenario>/ (single base;
  # cohort by trial_type). No legacy W3 fallback (avoids silent staleness).
  cohort_subdir <- if (trial_type == "single_arm") "cohortB_singlearm" else
                   if (trial_type == "multi_arm")  "cohortB_multiarm"  else "cohortB_hybrid"
  pipeline_dir <- file.path(results_base, cohort_subdir, scenario)

  result <- NULL
  source_used <- NULL

  # Try individual scenario files in <pipeline_dir>/
  best_file <- NULL
  candidate <- file.path(pipeline_dir, paste0(scenario, "_best_design.csv"))
  if (file.exists(candidate)) {
    best_file <- candidate
  } else {
    # Fall back to feasible_designs format
    candidate2 <- file.path(pipeline_dir, paste0(scenario, "_feasible_designs.csv"))
    if (file.exists(candidate2)) {
      best_file <- candidate2
    }
  }

  if (!is.null(best_file) && file.exists(best_file)) {
    df <- read_csv(best_file, show_col_types = FALSE)

    # Check if it's wide format (feasible_designs) or long format (best_design)
    if ("feasible" %in% names(df) && "objective" %in% names(df)) {
      # Wide format: filter to feasible and get best
      feasible_df <- df %>% filter(feasible == TRUE)
      if (nrow(feasible_df) > 0) {
        best_row <- feasible_df %>%
          filter(objective == min(objective, na.rm = TRUE)) %>%
          slice(1)

        result <- tibble(
          scenario_id = scenario,
          trial_type = trial_type,
          n_max = as.numeric(best_row$total_n),
          EN_null = as.numeric(best_row$EN_null),
          EN_alt = as.numeric(best_row$EN_alt),
          power = as.numeric(best_row$power),
          type1 = as.numeric(best_row$type1),
          PET_null = if ("PET_fut_null" %in% names(best_row)) as.numeric(best_row$PET_fut_null) else NA_real_,
          PET_eff_alt = if ("PET_eff_alt" %in% names(best_row)) as.numeric(best_row$PET_eff_alt) else NA_real_,
          PET_eff_null = if ("PET_eff_null" %in% names(best_row)) as.numeric(best_row$PET_eff_null) else NA_real_
        )
        source_used <- paste0("pipeline:", pipeline_dir)
      }
    } else if ("parameter" %in% names(df) && "value" %in% names(df) && "type" %in% names(df)) {
      # Long format: pivot to wide
      params <- df %>% filter(type == "design_parameter") %>%
        select(parameter, value) %>%
        pivot_wider(names_from = parameter, values_from = value)

      ocs <- df %>% filter(type == "operating_characteristic") %>%
        select(parameter, value) %>%
        pivot_wider(names_from = parameter, values_from = value)

      result <- tibble(
        scenario_id = scenario,
        trial_type = trial_type,
        n_max = as.numeric(params$total_n),
        EN_null = as.numeric(ocs$EN_null),
        EN_alt = as.numeric(ocs$EN_alt),
        power = as.numeric(ocs$power),
        type1 = as.numeric(ocs$type1),
        PET_null = if ("PET_fut_null" %in% names(ocs)) as.numeric(ocs$PET_fut_null) else NA_real_,
        PET_eff_alt = if ("PET_eff_alt" %in% names(ocs)) as.numeric(ocs$PET_eff_alt) else NA_real_,
        PET_eff_null = if ("PET_eff_null" %in% names(ocs)) as.numeric(ocs$PET_eff_null) else NA_real_
      )
      source_used <- paste0("pipeline:", pipeline_dir)
    } else {
      warning(paste("Unknown format for", best_file))
    }
  }

  if (!is.null(result)) {
    # Determine philosophy from scenario name
    # NOTE: Order matters - check more specific patterns first
    # Handle three admissible variants: _admissible, _admissible_EN, _admissible_N
    philosophy <- case_when(
      grepl("_alt_optimal", scenario) ~ "alt_optimal",
      grepl("_optimal", scenario) ~ "optimal",
      grepl("_minimax", scenario) ~ "minimax",
      grepl("_admissible_EN", scenario) ~ "admissible_EN",
      grepl("_admissible_N", scenario) ~ "admissible_N",
      grepl("_admissible", scenario) ~ "admissible",
      grepl("_fleming", scenario) ~ "fleming",
      TRUE ~ "unknown"
    )
    result$philosophy <- philosophy

    # Add admissible variant info
    admissible_variant <- case_when(
      grepl("_admissible_EN", scenario) ~ "favor_EN",
      grepl("_admissible_N", scenario) ~ "favor_N",
      grepl("_admissible", scenario) ~ "balanced",
      TRUE ~ NA_character_
    )
    result$admissible_variant <- admissible_variant

    return(list(result = result, source = source_used))
  }

  return(NULL)
}

# =============================================================================
# Load Latest Results (TAXONOMY-DRIVEN)
# =============================================================================
# Uses the 4x2 factorial taxonomy from docs/plans/2026-01-29-factorial-design-taxonomy.md
# Maps: objective_family -> philosophy for figures
# Filters by: paper_section, stopping_structure, enabled

cat("Loading latest results...\n")
cat("  Using taxonomy-driven scenario discovery\n")
cat(sprintf("  Source: %s/ (no-snap recalibration tree)\n\n", results_base))

# Map objective_family to figure philosophy labels
OBJECTIVE_TO_PHILOSOPHY <- c(
  "H0_optimal" = "optimal",
  "minimax" = "minimax",
  "balanced_EN" = "fleming",
  "H1_optimal" = "alt_optimal"
)

# Function to load scenarios from production CSVs using taxonomy columns
# cohort_filter: Optional prefix to filter scenarios (e.g., "cohortA" for Cohort A case study)
load_taxonomy_scenarios <- function(csv_path, trial_type_filter,
                                     paper_sections = c("main", "main/supp"),
                                     cohort_filter = NULL,
                                     stopping_structure_filter = "futility_only") {
  if (!file.exists(csv_path)) {
    cat("  Warning: CSV not found:", csv_path, "\n")
    return(tibble())
  }

  csv_df <- read_csv(csv_path, show_col_types = FALSE, comment = "#")

  # Filter to enabled scenarios in target paper sections
  # Default stopping_structure = "futility_only" matches heritage-faithful framing
  # (Simon Optimal/Minimax + Jung Admissible variants are futility-only by heritage).
  # Pass stopping_structure_filter = "bidirectional" for Fleming/Alt-Optimal panels.
  target_scenarios <- csv_df %>%
    filter(
      enabled == TRUE,
      trial_type == trial_type_filter,
      paper_section %in% paper_sections,
      stopping_structure == stopping_structure_filter
    )

  # Apply cohort filter if specified (filters by scenario_id prefix)
  # This ensures deterministic selection of the intended cohort for manuscript
  if (!is.null(cohort_filter) && nzchar(cohort_filter)) {
    target_scenarios <- target_scenarios %>%
      filter(str_starts(scenario_id, cohort_filter))
    cat("  Filtered to cohort:", cohort_filter, "\n")
  }

  # Get one scenario per objective_family (prefer lower priority number)
  target_scenarios <- target_scenarios %>%
    group_by(objective_family) %>%
    slice_min(priority, n = 1, with_ties = FALSE) %>%
    ungroup()

  return(target_scenarios)
}

# Load single-arm scenarios from production CSV
# NOTE: Manuscript describes Cohort A case study (median 3.8 months, HR 0.42)
# Filter to cohortA prefix to ensure deterministic selection matching narrative
singlearm_csv <- "scenarios/cohortB_singlearm_production.csv"
singlearm_taxonomy <- load_taxonomy_scenarios(singlearm_csv, "single_arm",
                                               cohort_filter = "cohortA")

cat("\nSingle-arm scenarios from taxonomy:\n")
if (nrow(singlearm_taxonomy) > 0) {
  for (i in seq_len(nrow(singlearm_taxonomy))) {
    cat("  ", singlearm_taxonomy$scenario_id[i], " -> ",
        singlearm_taxonomy$objective_family[i], "\n")
  }
}

# Load results for taxonomy-discovered scenarios
singlearm_results <- list()
for (i in seq_len(nrow(singlearm_taxonomy))) {
  scenario <- singlearm_taxonomy$scenario_id[i]
  obj_family <- singlearm_taxonomy$objective_family[i]
  loaded <- load_scenario_result(scenario, "single_arm")
  if (!is.null(loaded)) {
    # Use taxonomy-based philosophy mapping
    loaded$result$philosophy <- OBJECTIVE_TO_PHILOSOPHY[obj_family]
    loaded$result$objective_family <- obj_family
    singlearm_results[[scenario]] <- loaded$result
    cat("  Loaded:", scenario, "(", loaded$source, ") -> philosophy:",
        OBJECTIVE_TO_PHILOSOPHY[obj_family], "\n")
  } else {
    cat("  Not found:", scenario, "\n")
  }
}

singlearm_df <- bind_rows(singlearm_results)

# Load admissible variants (supplement Table I.5)
# These have scenario_type="admissible" and paper_section="supp", so the
# taxonomy loader (which filters to main/main+supp and de-duplicates by
# objective_family) misses them. Load them explicitly.
cat("\nLoading admissible variants for supplement...\n")

ADMISSIBLE_PHILOSOPHY_MAP <- c(
  "admissible" = "admissible",
  "admissible_EN" = "admissible_EN",
  "admissible_N" = "admissible_N"
)

load_admissible_scenarios <- function(csv_path, cohort_filter,
                                       stopping_structure_filter = "futility_only") {
  if (!file.exists(csv_path)) return(tibble())
  csv_df <- read_csv(csv_path, show_col_types = FALSE, comment = "#")
  csv_df %>%
    filter(
      enabled == TRUE,
      scenario_type == "admissible",
      stopping_structure == stopping_structure_filter,
      !grepl("^cohortB_komal", scenario_id),  # skip legacy duplicates
      str_starts(scenario_id, cohort_filter)
    )
}

admissible_taxonomy <- load_admissible_scenarios(singlearm_csv, "cohortA")
admissible_results <- list()
for (i in seq_len(nrow(admissible_taxonomy))) {
  scenario <- admissible_taxonomy$scenario_id[i]
  loaded <- load_scenario_result(scenario, "single_arm")
  if (!is.null(loaded)) {
    # Derive admissible variant from scenario name
    variant <- case_when(
      grepl("_admissible_EN_", scenario) ~ "admissible_EN",
      grepl("_admissible_N_", scenario) ~ "admissible_N",
      grepl("_admissible_", scenario) ~ "admissible"
    )
    loaded$result$philosophy <- variant
    loaded$result$objective_family <- "admissible"
    admissible_results[[scenario]] <- loaded$result
    cat("  Loaded:", scenario, "-> philosophy:", variant, "\n")
  } else {
    cat("  Not found:", scenario, "\n")
  }
}

admissible_df <- bind_rows(admissible_results)
singlearm_df <- bind_rows(singlearm_df, admissible_df)

# Load multi-arm scenarios from production CSV
# NOTE: Manuscript uses Doublet vs Triplet comparison (ref_median=6, exp_median=9)
# Filter to doublet_triplet prefix for deterministic selection matching narrative
multiarm_csv <- "scenarios/cohortB_multiarm_production.csv"
multiarm_taxonomy <- load_taxonomy_scenarios(multiarm_csv, "multi_arm",
                                              cohort_filter = "doublet_triplet")

cat("\nMulti-arm scenarios from taxonomy:\n")
if (nrow(multiarm_taxonomy) > 0) {
  for (i in seq_len(nrow(multiarm_taxonomy))) {
    cat("  ", multiarm_taxonomy$scenario_id[i], " -> ",
        multiarm_taxonomy$objective_family[i], "\n")
  }
}

# Load results for taxonomy-discovered scenarios
multiarm_results <- list()
for (i in seq_len(nrow(multiarm_taxonomy))) {
  scenario <- multiarm_taxonomy$scenario_id[i]
  obj_family <- multiarm_taxonomy$objective_family[i]
  loaded <- load_scenario_result(scenario, "multi_arm")
  if (!is.null(loaded)) {
    # Use taxonomy-based philosophy mapping
    loaded$result$philosophy <- OBJECTIVE_TO_PHILOSOPHY[obj_family]
    loaded$result$objective_family <- obj_family
    multiarm_results[[scenario]] <- loaded$result
    cat("  Loaded:", scenario, "(", loaded$source, ") -> philosophy:",
        OBJECTIVE_TO_PHILOSOPHY[obj_family], "\n")
  } else {
    cat("  Not found:", scenario, "\n")
  }
}

multiarm_df <- bind_rows(multiarm_results)

# Load multi-arm admissible variants (same approach as single-arm admissible)
# These use doublet_triplet_gen_admissible* naming convention
cat("\nLoading multi-arm admissible variants...\n")

# Heritage-faithful: use futility-only admissible variants (matching the
# Optimal/Minimax fut scenarios above). The legacy *_gen_admissible* (bidir)
# variants remain in the CSV but are no longer used in the heritage main text.
ma_admissible_scenarios <- c(
  "doublet_triplet_admissible_fut" = "admissible",
  "doublet_triplet_admissible_EN_fut" = "admissible_EN",
  "doublet_triplet_admissible_N_fut" = "admissible_N"
)

ma_admissible_results <- list()
for (scenario in names(ma_admissible_scenarios)) {
  variant <- ma_admissible_scenarios[[scenario]]
  loaded <- load_scenario_result(scenario, "multi_arm")
  if (!is.null(loaded)) {
    loaded$result$philosophy <- variant
    loaded$result$objective_family <- "admissible"
    ma_admissible_results[[scenario]] <- loaded$result
    cat("  Loaded:", scenario, "-> philosophy:", variant, "\n")
  } else {
    cat("  Not found:", scenario, "\n")
  }
}

ma_admissible_df <- bind_rows(ma_admissible_results)
multiarm_df <- bind_rows(multiarm_df, ma_admissible_df)

# Combine all results
all_results <- bind_rows(singlearm_df, multiarm_df)

cat("\nLoaded", nrow(all_results), "designs total\n")

# =============================================================================
# Generate Updated Figures
# =============================================================================

cat("\n=== Generating Updated Figures ===\n\n")

# Define colors and labels
# NOTE: Core philosophies from 4x2 taxonomy + admissible variants
PHILOSOPHY_COLORS <- c(
  "optimal" = "#1f77b4",
  "minimax" = "#ff7f0e",
  "admissible" = "#2ca02c",
  "admissible_EN" = "#98df8a",
  "admissible_N" = "#006400",
  "fleming" = "#d62728",
  "alt_optimal" = "#9467bd"
)


PHILOSOPHY_LABELS <- c(
  optimal        = expression("Optimal"~"(min"~E[0]*"[N])"),
  minimax        = expression("Minimax"~"(min"~N[max]*")"),
  admissible     = expression("Admissible"~"(50/50)"),
  admissible_EN  = expression("Admissible"~"(favor"~E[N]*")"),
  admissible_N   = expression("Admissible"~"(favor"~N*")"),
  fleming        = expression("Fleming"~"(balanced)"),
  alt_optimal    = expression("Alt-Optimal"~"(min"~E[1]*"[N])")
)

# Figure 4: Philosophy Comparison - SEPARATE PANELS
cat("Figure 4: Philosophy comparison (separate panels A, B, C)...\n")

# Define shapes for each philosophy (distinct shapes help when points overlap)
PHILOSOPHY_SHAPES <- c(
  "optimal" = 16,      # filled circle
  "minimax" = 17,      # filled triangle
  "admissible" = 15,   # filled square
  "admissible_EN" = 0, # open square
  "admissible_N" = 7,  # open square with X
  "fleming" = 18,      # filled diamond
  "alt_optimal" = 8    # asterisk
)

# Helper function for consistent philosophy scatter plot styling
make_philosophy_scatter <- function(data, title_suffix = "") {
  ggplot(data, aes(x = EN_null, y = n_max, color = philosophy, shape = philosophy)) +
    geom_point(size = 5) +
    ggrepel::geom_label_repel(
      aes(label = toupper(substr(philosophy, 1, 3))),
      size = 3.5, fontface = "bold", show.legend = FALSE,
      box.padding = 0.5, point.padding = 0.3,
      min.segment.length = 0, segment.color = "gray50"
    ) +
    scale_color_manual(values = PHILOSOPHY_COLORS, labels = PHILOSOPHY_LABELS) +
    scale_shape_manual(values = PHILOSOPHY_SHAPES, labels = PHILOSOPHY_LABELS) +
    labs(
      x = expression(E[0]*"[N]"),
      y = expression(N[max]),
      color = "Philosophy",
      shape = "Philosophy"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", size = 11)
    ) +
    guides(color = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))
}

# Main figures label only the core philosophies, but the Pareto frontier line
# is computed from ALL 7 philosophies (including admissible_EN and admissible_N,
# which can dominate `admissible` or `minimax`). Drawing the frontier only over
# the labeled set produced a misleading line that omitted true frontier points
# (GitHub issue #13). We keep the label clutter constrained to the core set
# while ensuring the dashed frontier line is honest about Pareto geometry.
# Core philosophies for labeled points: OPT, ADM, MIN only
# (Fleming and Alt-Optimal results are in the tables; keeping figures clean)
singlearm_core <- singlearm_df %>%
  filter(philosophy %in% c("optimal", "admissible", "minimax"))
multiarm_core <- multiarm_df %>%
  filter(philosophy %in% c("optimal", "admissible", "minimax"))

# Philosophy sets used to compute the Pareto frontier. Heritage-faithful main-text
# figures show only the three canonical philosophies (Optimal, Admissible w_N=0.5,
# Minimax). Fleming/Alt-Optimal go to Web Appendix G; admissible-EN and
# admissible-N variants are reported as a sensitivity in Web Appendix G.5 and
# excluded from the main-text Pareto frontier line.
singlearm_for_pareto <- singlearm_df %>%
  filter(philosophy %in% c("optimal", "admissible", "minimax"))
multiarm_for_pareto <- multiarm_df %>%
  filter(philosophy %in% c("optimal", "admissible", "minimax"))

# Figure 4A: Single-Arm (vs Historical Control) - WITH PARETO FRONTIER

if (nrow(singlearm_core) > 0) {
  # Connector line: OPT -> ADM -> MIN (in that order). Not a Pareto frontier
  # line (MIN is typically dominated by ADM). This is a visual "tour" through
  # the three labeled design philosophies so the reader can read the trajectory
  # left-to-right: reducing n_max requires accepting higher E_0[N], and MIN
  # pays the full cost with no n_max advantage over ADM.
  connector_sa <- singlearm_core %>%
    mutate(.ord = match(philosophy, c("optimal", "admissible", "minimax"))) %>%
    arrange(.ord)

  p4a <- ggplot(singlearm_core, aes(x = EN_null, y = n_max)) +
    # Connector line through OPT -> ADM -> MIN
    geom_path(data = connector_sa, aes(x = EN_null, y = n_max),
              color = "#1976D2", linewidth = 1.2, linetype = "dashed", alpha = 0.7) +
    # Points with philosophy colors/shapes
    geom_point(aes(color = philosophy, shape = philosophy), size = 5) +
    # Labels with nudge to prevent overlap
    ggrepel::geom_label_repel(
      aes(label = toupper(substr(philosophy, 1, 3)), color = philosophy),
      size = 5, fontface = "bold", show.legend = FALSE,
      box.padding = 0.6, point.padding = 0.4,
      min.segment.length = 0, segment.color = "gray50"
    ) +
    scale_color_manual(values = PHILOSOPHY_COLORS, labels = PHILOSOPHY_LABELS) +
    scale_shape_manual(values = PHILOSOPHY_SHAPES, labels = PHILOSOPHY_LABELS) +
    coord_cartesian(
      xlim = c(min(singlearm_core$EN_null) - 2, max(singlearm_core$EN_null) + 3),
      ylim = c(min(singlearm_core$n_max) - 5, max(singlearm_core$n_max) + 8)
    ) +
    labs(
      x = expression(E[0] * "[N]"),
      y = expression(N[max]),
      color = "Design Philosophy",
      shape = "Design Philosophy"
    ) +
    theme_minimal(base_size = 22) +
    theme(
      legend.position = "bottom",
      legend.background = element_rect(fill = "white", color = "gray80", linewidth = 0.3),
      legend.key.size = unit(0.5, "cm"),
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5), shape = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5))

  ggsave("figures/fig4a_singlearm_philosophy.pdf", p4a, width = 6, height = 5)
  ggsave("figures/fig4a_singlearm_philosophy.png", p4a, width = 6, height = 5, dpi = 300)
  cat("  Saved: figures/fig4a_singlearm_philosophy.pdf (with Pareto frontier)\n")
}

# Figure 4B: Between-Arm (Randomized Comparison) - WITH PARETO FRONTIER
if (nrow(multiarm_core) > 0) {
  # Connector line: OPT -> ADM -> MIN (see 4A comment).
  connector_ma <- multiarm_core %>%
    mutate(.ord = match(philosophy, c("optimal", "admissible", "minimax"))) %>%
    arrange(.ord)

  p4b <- ggplot(multiarm_core, aes(x = EN_null, y = n_max)) +
    # Connector line through OPT -> ADM -> MIN
    geom_path(data = connector_ma, aes(x = EN_null, y = n_max),
              color = "#1976D2", linewidth = 1.2, linetype = "dashed", alpha = 0.7) +
    # Points with philosophy colors/shapes
    geom_point(aes(color = philosophy, shape = philosophy), size = 5) +
    # Labels with extra padding for multi-arm (ADM/MIN cluster)
    ggrepel::geom_label_repel(
      aes(label = toupper(substr(philosophy, 1, 3)), color = philosophy),
      size = 5, fontface = "bold", show.legend = FALSE,
      box.padding = 0.7, point.padding = 0.5,
      min.segment.length = 0, segment.color = "gray50",
      force = 3, max.overlaps = 20
    ) +
    scale_color_manual(values = PHILOSOPHY_COLORS, labels = PHILOSOPHY_LABELS) +
    scale_shape_manual(values = PHILOSOPHY_SHAPES, labels = PHILOSOPHY_LABELS) +
    coord_cartesian(
      xlim = c(min(multiarm_core$EN_null) - 3, max(multiarm_core$EN_null) + 8),
      ylim = c(min(multiarm_core$n_max) - 5, max(multiarm_core$n_max) + 8)
    ) +
    labs(
      x = expression(E[0] * "[N]"),
      y = expression(N[max]),
      color = "Design Philosophy",
      shape = "Design Philosophy"
    ) +
    theme_minimal(base_size = 22) +
    theme(
      legend.position = "bottom",
      legend.background = element_rect(fill = "white", color = "gray80", linewidth = 0.3),
      legend.key.size = unit(0.5, "cm"),
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5), shape = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5))

  ggsave("figures/fig4b_multiarm_philosophy.pdf", p4b, width = 7, height = 5)
  ggsave("figures/fig4b_multiarm_philosophy.png", p4b, width = 7, height = 5, dpi = 300)
  cat("  Saved: figures/fig4b_multiarm_philosophy.pdf (with Pareto frontier)\n")
}

# =============================================================================
# Figure 4C: Patient Impact Summary - Clinical-Friendly Bar Chart
# =============================================================================

cat("Figure 4C: Patient Impact Summary (clinical-friendly)...\n")

# Load actual design results for comparison
load_design_metrics <- function(path) {
  if (!file.exists(path)) return(NULL)
  df <- read_csv(path, show_col_types = FALSE)
  # Convert to named list
  metrics <- setNames(as.list(df$value), df$parameter)
  metrics
}

# Single-arm optimal design (for maximum patient savings demo)
# Using cohortA for distinct design philosophies
# Panel C/D source paths: use heritage-faithful futility-only designs to match
# Tables 4/5 in the main text. Previously sourced from _bidir variants, which
# produced figure values (32/14, 92/83) inconsistent with Tables 4/5 values
# (34/14.6 for SA Optimal, 104/74.2 for MA Admissible). The bidir variants
# are reported in Web Appendix G as sensitivity; main text Panel C/D should
# reflect the philosophy taxonomy as Simon 1989 / Jung 2004 defined it.
sa_optimal_path <- recal_design_path("cohortA_H0_fut", "current", results_base)
if (!file.exists(sa_optimal_path))
  stop(sprintf("Fig 4 panel C/D: no-snap SA reference design missing: %s\n  (no silent fallback to snapped W3 data)", sa_optimal_path))
sa_optimal <- load_design_metrics(sa_optimal_path)

# Multi-arm (between-arm) admissible design (for balanced approach demo)
ma_admissible_path <- recal_design_path("doublet_triplet_admissible_fut", "current", results_base)
if (!file.exists(ma_admissible_path))
  stop(sprintf("Fig 4 panel C/D: no-snap MA reference design missing: %s\n  (no silent fallback to snapped W3 data)", ma_admissible_path))
ma_admissible <- load_design_metrics(ma_admissible_path)

# Get accrual rates from scenario configs
sa_config_path <- "scenarios/cohortB_singlearm_production.csv"
ma_config_path <- "scenarios/cohortB_multiarm_production.csv"

if (!is.null(sa_optimal) && !is.null(ma_admissible) &&
    file.exists(sa_config_path) && file.exists(ma_config_path)) {

  sa_config <- read_csv(sa_config_path, show_col_types = FALSE, comment = "#") %>%
    filter(grepl("optimal", scenario_id)) %>% slice(1)
  ma_config <- read_csv(ma_config_path, show_col_types = FALSE, comment = "#") %>%
    filter(grepl("admissible", scenario_id), !grepl("_EN|_N", scenario_id)) %>% slice(1)

  # Create patient impact comparison data
  # For single-arm: compare optimal adaptive vs fixed (all patients to Nmax)
  # For multi-arm: compare admissible adaptive vs fixed

  impact_data <- tibble(
    design_type = c("Single-Arm\n(total patients)", "Single-Arm\n(total patients)",
                   "Between-Arm\n(total patients)", "Between-Arm\n(total patients)"),
    approach = c("Contracted capacity", "Expected adaptive enrollment",
                "Contracted capacity", "Expected adaptive enrollment"),
    scenario = c("If Drug Ineffective", "If Drug Ineffective",
                "If Drug Ineffective", "If Drug Ineffective"),
    patients = c(
      as.numeric(sa_optimal$total_n),  # Fixed = Nmax
      as.numeric(sa_optimal$EN_null),  # Adaptive under null
      as.numeric(ma_admissible$total_n),  # Fixed = Nmax
      as.numeric(ma_admissible$EN_null)   # Adaptive under null
    )
  )

  # Add "If Drug Effective" scenarios
  impact_data_alt <- tibble(
    design_type = c("Single-Arm\n(total patients)", "Single-Arm\n(total patients)",
                   "Between-Arm\n(total patients)", "Between-Arm\n(total patients)"),
    approach = c("Contracted capacity", "Expected adaptive enrollment",
                "Contracted capacity", "Expected adaptive enrollment"),
    scenario = c("If Drug Effective", "If Drug Effective",
                "If Drug Effective", "If Drug Effective"),
    patients = c(
      as.numeric(sa_optimal$total_n),  # Fixed = Nmax
      as.numeric(sa_optimal$EN_alt),   # Adaptive under alt
      as.numeric(ma_admissible$total_n),  # Fixed = Nmax
      as.numeric(ma_admissible$EN_alt)    # Adaptive under alt
    )
  )

  # CRITICAL: set explicit factor levels so SA = x position 1, MA = x position 2
  impact_data_full <- bind_rows(impact_data, impact_data_alt) %>%
    mutate(
      design_type = factor(design_type,
        levels = c("Single-Arm\n(total patients)", "Between-Arm\n(total patients)")),
      approach = factor(approach, levels = c("Contracted capacity", "Expected adaptive enrollment")),
      scenario = factor(scenario, levels = c("If Drug Ineffective", "If Drug Effective"))
    )

  # Calculate savings for annotations
  sa_savings_null <- round(as.numeric(sa_optimal$total_n) - as.numeric(sa_optimal$EN_null), 0)
  sa_pct_null <- round((1 - as.numeric(sa_optimal$EN_null) / as.numeric(sa_optimal$total_n)) * 100, 0)
  ma_savings_null <- round(as.numeric(ma_admissible$total_n) - as.numeric(ma_admissible$EN_null), 0)
  ma_pct_null <- round((1 - as.numeric(ma_admissible$EN_null) / as.numeric(ma_admissible$total_n)) * 100, 0)

  # Colors
  approach_colors <- c("Contracted capacity" = "#9E9E9E", "Expected adaptive enrollment" = "#4B9CD3")

  # Compute bar heights
  sa_fixed_n <- as.numeric(sa_optimal$total_n)
  sa_adapt_n <- as.numeric(sa_optimal$EN_null)
  ma_fixed_n <- as.numeric(ma_admissible$total_n)
  ma_adapt_n <- as.numeric(ma_admissible$EN_null)

  # Dodge width = 0.7, bar width = 0.6
  # With position_dodge(0.7): Fixed bar center = x - 0.175, Adaptive = x + 0.175
  # SA is x=1, MA is x=2

  # Vertical arrows to the RIGHT of each bar pair, connecting bar tops
  # x-position: just right of the rightmost (adaptive) bar edge
  sa_arrow_x <- 1 + 0.175 + 0.3 * 0.4  # right edge of adaptive bar + gap

  ma_arrow_x <- 2 + 0.175 + 0.3 * 0.4

  p4c <- ggplot(impact_data_full %>% filter(scenario == "If Drug Ineffective"),
                aes(x = design_type, y = patients, fill = approach)) +
    geom_col(position = position_dodge(width = 0.6), width = 0.5) +
    # Bar value labels centered above each bar
    geom_text(aes(label = round(patients, 0)),
              position = position_dodge(width = 0.7),
              vjust = -0.5, hjust = 0.5, size = 4.5, fontface = "bold") +
    # SA savings: vertical double-headed arrow to right of SA bars
    annotate("segment", x = sa_arrow_x, xend = sa_arrow_x,
             y = sa_adapt_n, yend = sa_fixed_n,
             color = "#2E7D32", linewidth = 0.8,
             arrow = arrow(ends = "both", length = unit(0.08, "inches"))) +
    annotate("label", x = sa_arrow_x + 0.05, y = (sa_fixed_n + sa_adapt_n) / 2,
             label = sprintf("%d fewer\n(%d%%)", sa_savings_null, sa_pct_null),
             color = "#2E7D32", size = 5, fontface = "bold",
             fill = "white", label.size = 0, hjust = 0) +
    # MA savings: vertical double-headed arrow to right of MA bars
    annotate("segment", x = ma_arrow_x, xend = ma_arrow_x,
             y = ma_adapt_n, yend = ma_fixed_n,
             color = "#2E7D32", linewidth = 0.8,
             arrow = arrow(ends = "both", length = unit(0.08, "inches"))) +
    annotate("label", x = ma_arrow_x + 0.05, y = (ma_fixed_n + ma_adapt_n) / 2,
             # n_max and EN_null in heritage CSV are TOTAL (both arms combined).
             # Use "fewer total" rather than "fewer/arm" — Tables 5/6 caption is
             # explicit that multi-arm enrollment is reported as total.
             label = sprintf("%d fewer total\n(%d%%)", ma_savings_null, ma_pct_null),
             color = "#2E7D32", size = 5, fontface = "bold",
             fill = "white", label.size = 0, hjust = 0) +
    scale_fill_manual(values = approach_colors, name = NULL) +
    scale_x_discrete(expand = expansion(add = c(0.5, 1.0))) +
    scale_y_continuous(limits = c(0, max(sa_fixed_n, ma_fixed_n) * 1.15),
                       expand = expansion(mult = c(0, 0.05))) +
    labs(
      x = NULL,
      y = "Patients Enrolled"
    ) +
    theme_minimal(base_size = 22) +
    theme(
      legend.position = "bottom",
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )

  ggsave("figures/fig4c_patient_impact.pdf", p4c, width = 8, height = 5)
  ggsave("figures/fig4c_patient_impact.png", p4c, width = 8, height = 5, dpi = 300)
  cat("  Saved: figures/fig4c_patient_impact.pdf\n")

  # =============================================================================
  # Figure 4D: Trial Timeline Comparison
  # =============================================================================

  cat("Figure 4D: Trial Timeline Comparison (clinical-friendly)...\n")

  # Get accrual rates
  sa_accrual <- as.numeric(sa_config$accrual_rate[1])
  ma_accrual <- as.numeric(ma_config$accrual_rate[1])

  # Calculate fixed design times (enrollment time = Nmax / accrual_rate)
  # Note: ET metrics from simulation include both enrollment + follow-up
  sa_fixed_time <- as.numeric(sa_optimal$total_n) / sa_accrual
  ma_fixed_time <- as.numeric(ma_admissible$total_n) / ma_accrual

  # Safely extract ET_null (may be NULL if not in best_design CSV)
  sa_et_null <- if (!is.null(sa_optimal$ET_null)) as.numeric(sa_optimal$ET_null) else NA_real_
  ma_et_null <- if (!is.null(ma_admissible$ET_null)) as.numeric(ma_admissible$ET_null) else NA_real_

  # Create timeline data
  timeline_data <- tibble(
    trial_type = c("Single-Arm", "Single-Arm", "Between-Arm", "Between-Arm"),
    approach = c("Contracted capacity", "Expected adaptive enrollment", "Contracted capacity", "Expected adaptive enrollment"),
    months = c(
      sa_fixed_time,    # Fixed SA
      sa_et_null,       # Adaptive SA under null
      ma_fixed_time,    # Fixed MA
      ma_et_null        # Adaptive MA under null
    )
  ) %>%
    mutate(
      approach = factor(approach, levels = c("Expected adaptive enrollment", "Contracted capacity")),
      trial_type = factor(trial_type, levels = c("Single-Arm", "Between-Arm"))
    )

  # Calculate time savings
  sa_time_saved <- round(sa_fixed_time - sa_et_null, 1)
  ma_time_saved <- round(ma_fixed_time - ma_et_null, 1)

  timeline_colors <- c("Contracted capacity" = "#9E9E9E", "Expected adaptive enrollment" = "#4B9CD3")

  # Filter out rows with NA months (missing ET_null from incomplete calibrations)
  timeline_plot_data <- timeline_data %>% filter(!is.na(months))

  # Split: short bars get dark label outside, long bars get white label inside
  # Use threshold of 40 so medium bars (~36 mo) get readable dark labels outside
  short_bars <- timeline_plot_data %>% filter(months < 40)
  long_bars  <- timeline_plot_data %>% filter(months >= 40)

  p4d <- ggplot(timeline_plot_data, aes(x = trial_type, y = months, fill = approach)) +
    geom_col(position = position_dodge(width = 0.7), width = 0.6) +
    # Long bars: label just inside bar end, white text
    geom_text(data = long_bars,
              aes(label = sprintf("%.0f mo", months)),
              position = position_dodge(width = 0.7),
              hjust = 1.15, vjust = -1.4, size = 4.5, fontface = "bold", color = "white") +
    # Short bars: label just outside bar end
    geom_text(data = short_bars,
              aes(label = sprintf("%.0f mo", months)),
              position = position_dodge(width = 0.7),
              hjust = -0.15, vjust = 2.25, size = 4.5, fontface = "bold", color = "gray30") +
    scale_fill_manual(values = timeline_colors, name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    coord_flip(clip = "off") +
    labs(
      x = NULL,
      y = "Months to Complete Trial"
    ) +
    theme_minimal(base_size = 22) +
    theme(
      legend.position = "bottom",
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank()
    )

  # Add time savings annotations — position between bar groups (not on top of bars)
  if (!is.na(sa_et_null) && !is.na(sa_time_saved)) {
    p4d <- p4d +
      annotate("segment", x = 1.39, xend = 1.39,
               y = sa_et_null, yend = sa_fixed_time,
               color = "#C62828", linewidth = 0.8,
               arrow = arrow(ends = "both", length = unit(0.08, "inches"))) +
      annotate("label", x = 1.54, y = (sa_fixed_time + sa_et_null) / 2,
               label = sprintf("%.0f mo faster", sa_time_saved),
               color = "#C62828", size = 5, fontface = "bold",
               fill = "white", linewidth = 0)
  }
  if (!is.na(ma_et_null) && !is.na(ma_time_saved)) {
    p4d <- p4d +
      annotate("segment", x = 2.39, xend = 2.39,
               y = ma_et_null, yend = ma_fixed_time,
               color = "#C62828", linewidth = 0.8,
               arrow = arrow(ends = "both", length = unit(0.08, "inches"))) +
      annotate("label", x = 2.54, y = (ma_fixed_time + ma_et_null) / 2,
               label = sprintf("%.0f mo faster", ma_time_saved),
               color = "#C62828", size = 5, fontface = "bold",
               fill = "white", linewidth = 0)
  }

  ggsave("figures/fig4d_timeline_comparison.pdf", p4d, width = 8, height = 5)
  ggsave("figures/fig4d_timeline_comparison.png", p4d, width = 8, height = 5, dpi = 300)
  cat("  Saved: figures/fig4d_timeline_comparison.pdf\n")

  # =============================================================================
  # Figure 4 Combined: 2x2 Panel Layout
  # =============================================================================

  cat("Figure 4 Combined: 2x2 panel layout...\n")

  if (exists("p4a") && exists("p4b")) {
    library(patchwork)

    g <- ggplotGrob(p4a)
    top_legend <- g$grobs[[which(sapply(g$grobs, function(x) x$name) == "guide-box")]]

    p4a = p4a + theme(legend.position = "none") + labs(tag = "A")
    p4b = p4b + theme(legend.position = "none") + labs(tag = "B")

    # Create combined figure with panels A and B only (patient-impact and
    # timeline panels C/D removed from the main-text figure)
    fig4_combined <- (p4a | p4b) / wrap_elements(top_legend) +
      plot_layout(heights = c(1, .2))

    ggsave("figures/fig4_combined.pdf", fig4_combined, width = 14, height = 6)
    ggsave("figures/fig4_combined.png", fig4_combined, width = 14, height = 6, dpi = 300)
    cat("  Saved: figures/fig4_combined.pdf (panels A and B)\n")
  }

} else {
  cat("  Warning: Could not load design results for panels 4C and 4D\n")
  cat("  Missing files:\n")
  if (is.null(sa_optimal)) cat("    - ", sa_optimal_path, "\n")
  if (is.null(ma_admissible)) cat("    - ", ma_admissible_path, "\n")
}

# Also keep combined version for backwards compatibility
if (nrow(singlearm_core) > 0 && nrow(multiarm_core) > 0) {
  combined_df <- bind_rows(
    singlearm_core %>% mutate(panel = "A. Single-Arm (vs Historical Control)"),
    multiarm_core %>% mutate(panel = "B. Between-Arm (Randomized Comparison)")
  )

  p6_combined <- ggplot(combined_df, aes(x = EN_null, y = n_max, color = philosophy, shape = philosophy)) +
    geom_point(size = 4) +
    ggrepel::geom_label_repel(
      aes(label = toupper(substr(philosophy, 1, 3))),
      size = 3, fontface = "bold", show.legend = FALSE,
      box.padding = 0.5, point.padding = 0.3,
      min.segment.length = 0, segment.color = "gray50"
    ) +
    facet_wrap(~panel, scales = "free") +
    scale_color_manual(values = PHILOSOPHY_COLORS, labels = PHILOSOPHY_LABELS) +
    scale_shape_manual(values = PHILOSOPHY_SHAPES, labels = PHILOSOPHY_LABELS) +
    labs(
      x = expression(E[0]*"[N]"),
      y = expression(N[max]),
      color = "Philosophy",
      shape = "Philosophy"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      strip.text = element_text(face = "bold", size = 11),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))

  ggsave("figures/fig6_philosophy.pdf", p6_combined, width = 12, height = 5)
  ggsave("figures/fig6_philosophy.png", p6_combined, width = 12, height = 5, dpi = 300)
  cat("  Saved: figures/fig6_philosophy.pdf (combined, backwards compatible)\n")
}

# Bar Chart: Operating Characteristics Comparison
cat("Figure: Operating characteristics bar comparison...\n")

if (nrow(singlearm_core) > 0) {
  # Compute efficiency = 1 - (EN_null / n_max)
  # This represents fraction of max capacity saved by early stopping
  bar_data <- singlearm_core %>%
    mutate(
      efficiency = 1 - (EN_null / n_max),
      # Order: Fleming, Optimal, Admissible, Minimax (left to right)
      philosophy = factor(philosophy, levels = c("fleming", "optimal", "admissible", "minimax"))
    ) %>%
    select(philosophy, power, type1, efficiency) %>%
    pivot_longer(cols = c(power, type1, efficiency),
                 names_to = "metric", values_to = "value") %>%
    mutate(metric = factor(metric,
                           levels = c("power", "type1", "efficiency"),
                           labels = c("Power", "Type I Error", "Efficiency (null)")))

  # Add dummy points to force y-axis to include 0 and 1 for Efficiency panel
  dummy_data <- data.frame(
    philosophy = rep(singlearm_core$philosophy[1], 2),
    metric = factor(rep("Efficiency (null)", 2),
                    levels = c("Power", "Type I Error", "Efficiency (null)")),
    value = c(0, 1)
  )

  p_bar <- ggplot(bar_data, aes(x = philosophy, y = value, fill = philosophy)) +
    geom_col(position = "dodge", width = 0.7) +
    geom_blank(data = dummy_data, aes(x = philosophy, y = value)) +
    # Add value labels on top of bars
    geom_text(aes(label = sprintf("%.2f", value)),
              vjust = -0.3, size = 3, color = "gray30") +
    geom_hline(data = data.frame(metric = factor(c("Power", "Type I Error"),
                                                  levels = c("Power", "Type I Error", "Efficiency (null)")),
                                  threshold = c(0.80, 0.10)),
               aes(yintercept = threshold), linetype = "dashed", color = "red") +
    facet_wrap(~metric, scales = "free_y", ncol = 3) +
    scale_fill_manual(values = PHILOSOPHY_COLORS) +
    scale_x_discrete(labels = function(x) toupper(substr(x, 1, 3))) +
    labs(
      title = "Operating Characteristics by Design Philosophy",
      subtitle = "Single-arm: Cohort B ER+/HER2-",
      x = "Design Philosophy",
      y = "Value",
      fill = "Philosophy"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position = "none",
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(face = "bold")
    )

  ggsave("figures/philosophy_bar_comparison.pdf", p_bar, width = 10, height = 5)
  ggsave("figures/philosophy_bar_comparison.png", p_bar, width = 10, height = 5, dpi = 300)
  cat("  Saved: figures/philosophy_bar_comparison.pdf\n")
  cat("  Saved: figures/philosophy_bar_comparison.png\n")
}

# Pareto Frontier
cat("Figure 2: Pareto frontier...\n")

if (nrow(singlearm_core) > 0) {
  # Compute Pareto front
  pareto_pts <- singlearm_core %>%
    arrange(EN_null) %>%
    mutate(is_pareto = {
      pareto <- rep(FALSE, n())
      best_nmax <- Inf
      for (i in seq_len(n())) {
        if (n_max[i] < best_nmax) {
          pareto[i] <- TRUE
          best_nmax <- n_max[i]
        }
      }
      pareto
    })

  pareto_line <- pareto_pts %>% filter(is_pareto) %>% arrange(EN_null)

  p2 <- ggplot(singlearm_core, aes(x = EN_null, y = n_max)) +
    geom_line(data = pareto_line, color = "gray50", linetype = "dashed", linewidth = 0.8) +
    geom_point(aes(color = philosophy), size = 5) +
    geom_text(aes(label = toupper(substr(philosophy, 1, 3)), color = philosophy),
              vjust = -1.2, size = 3, fontface = "bold", show.legend = FALSE) +
    scale_color_manual(values = PHILOSOPHY_COLORS, labels = PHILOSOPHY_LABELS) +
    labs(
      title = "Pareto Frontier: Capacity vs Efficiency Trade-off",
      subtitle = "Dashed line shows Pareto-optimal designs",
      x = expression(E[0]*"[N] - Expected Sample Size Under Null"),
      y = expression(N[max]*" - Maximum Sample Size"),
      color = "Philosophy"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "right",
      plot.title = element_text(face = "bold")
    )

  ggsave("figures/fig2_pareto.pdf", p2, width = 10, height = 6)
  cat("  Saved: figures/fig2_pareto.pdf\n")
}

# =============================================================================
# Save Updated Philosophy Results
# =============================================================================

cat("\nSaving updated philosophy comparison data...\n")
write_csv(all_results, "results/design_philosophy/philosophy_comparison_latest.csv")
cat("  Saved: results/design_philosophy/philosophy_comparison_latest.csv\n")

# =============================================================================
# Summary
# =============================================================================

cat("\n=============================================================\n")
cat("FIGURE UPDATE COMPLETE\n")
cat("=============================================================\n\n")

cat("Generated figures:\n")
for (f in list.files("figures", pattern = "\\.pdf$")) {
  cat("  ", f, "\n")
}

cat("\nSingle-arm results summary:\n")
print(singlearm_df %>% select(philosophy, n_max, EN_null, power, type1, PET_null))

cat("\nMulti-arm results summary:\n")
print(multiarm_df %>% select(philosophy, n_max, EN_null, power, type1, PET_null))
