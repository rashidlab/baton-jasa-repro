#!/usr/bin/env Rscript
# create_fig5_seamless_design.R
#
# Creates Figure 5: Seamless Two-Stage (SA->BA) Design Calibration
#   Panel A: Pareto frontier showing E_0[N] vs N_max trade-off
#   Panel B: Decision pathway flow diagram
#
# Reads from: results/pipeline_v04_nosnap/cohortB_hybrid (historical, default)
#   With --recal <dir> (e.g. --recal results/recal_stageII): the recalibrated Stage II designs
#   (Weibull model; f4_recal.csv certification + selected.csv design vectors), written to
#   figures/fig5_recal_*.{pdf,png} and <dir>/seamless_recal_summary.csv. The historical
#   outputs below are left untouched in that mode.
# Outputs (historical mode):
#   figures/fig5a_seamless_pareto.pdf
#   figures/fig5b_seamless_flow.pdf
#   results/design_philosophy/seamless_design_summary.csv

cat("=============================================================\n")
cat("Creating Figure 5: Seamless Two-Stage Design\n")
cat("=============================================================\n\n")

library(tidyverse)
library(ggplot2)
library(ggrepel)
library(patchwork)

# Try to load DiagrammeR for flow diagram, with fallback
has_diagrammer <- requireNamespace("DiagrammeR", quietly = TRUE)
if (has_diagrammer) {
  library(DiagrammeR)
  cat("DiagrammeR loaded for flow diagram\n")
} else {
  cat("DiagrammeR not available - will create alternative Panel B\n")
}

# Source JASA theme if available
if (file.exists("R/jasa_theme.R")) source("R/jasa_theme.R")

dir.create("figures", showWarnings = FALSE)
dir.create("results/design_philosophy", showWarnings = FALSE)

# =============================================================================
# Load Seamless Design Results from hybrid_production
# =============================================================================

cat("\nLoading seamless design results from hybrid_production...\n")

.args <- commandArgs(trailingOnly = TRUE)
.i <- match("--results_base", .args)
results_base <- if (is.na(.i) || .i == length(.args)) "results/pipeline_v04_nosnap" else .args[.i + 1]
results_dir <- file.path(results_base, "cohortB_hybrid")
.j <- match("--recal", .args)
recal_dir <- if (is.na(.j) || .j == length(.args)) NULL else .args[.j + 1]
out_prefix <- if (is.null(recal_dir)) "figures/fig5" else "figures/fig5_recal"
# Post-fix recalibration (evolveTrial 0.0.0.9001, 2026-05-21). The earlier
# results/hybrid_production designs (2026-02-19) were calibrated on the pre-fix
# hybrid simulator (before the 2026-05-20 BA-futility/comparator fixes) and are
# superseded; see docs/plans/2026-06-04-seamless-simulator-drift-diagnosis.md.
# This v04 dir has no combined summary CSV, so operating characteristics are read
# directly from each scenario's best_design.csv and feasibility is computed from
# the hybrid constraints.

# CohortB scenarios for the main figure and table (canonical philosophies plus
# Balanced-EN reference and H1-Optimal). Admissible weight variants are reported
# in Web Appendix G.5, not in the seamless figure.
cohortB_scenarios <- c(
  "cohortB_hybrid_H0_bidir",
  "cohortB_hybrid_minimax_bidir",
  "cohortB_hybrid_balanced_bidir",
  "cohortB_hybrid_H1_bidir",
  "cohortB_hybrid_admissible"
)

# Philosophy mapping: scenario_id -> philosophy / label / objective_family
# (objective_family per scenarios/cohortB_hybrid_production.csv).
philosophy_map <- tribble(
  ~scenario_id,                       ~philosophy,           ~philosophy_label,      ~objective_family,
  "cohortB_hybrid_H0_bidir",          "H0_optimal",          "H₀-Optimal",           "H0_optimal",
  "cohortB_hybrid_minimax_bidir",     "minimax",             "Minimax",              "minimax",
  "cohortB_hybrid_balanced_bidir",    "balanced_EN",         "Balanced-EN",          "balanced_EN",
  "cohortB_hybrid_H1_bidir",          "H1_optimal",          "H₁-Optimal",           "H1_optimal",
  "cohortB_hybrid_admissible",        "admissible_50_50",    "Admissible (50/50)",   "H0_optimal"
)

# Hybrid feasibility constraints (globals.yml hybrid + Web Appendix B.2):
#   power >= 0.80, type1 <= 0.10, type1_between <= 0.10,
#   P(convert|H0) <= 0.10, P(convert|H1) >= 0.50
HYB <- list(power_min = 0.80, type1_max = 0.10, type1_between_max = 0.10,
            pconv_null_max = 0.10, pconv_alt_min = 0.50)

# Read OCs + design params from a scenario's best_design.csv and compute feasibility
read_seamless_design <- function(scenario_id, dir) {
  best_file <- file.path(dir, scenario_id, paste0(scenario_id, "_best_design.csv"))
  if (!file.exists(best_file)) {
    warning("Best design file not found: ", best_file)
    return(NULL)
  }
  bd <- read_csv(best_file, show_col_types = FALSE)
  gv <- function(p, ty = "operating_characteristic") {
    v <- bd$value[bd$parameter == p & bd$type == ty]
    if (length(v) > 0) v[1] else NA_real_
  }
  nmax_sa <- gv("nmax_sa", "design_parameter")
  n_add_ba <- gv("n_add_ba", "design_parameter")
  power <- gv("power"); type1 <- gv("type1"); t1b <- gv("type1_between")
  pcn <- gv("P_conversion_null"); pca <- gv("P_conversion")
  feasible <- !is.na(power) && power >= HYB$power_min &&
              type1 <= HYB$type1_max && t1b <= HYB$type1_between_max &&
              pcn <= HYB$pconv_null_max && pca >= HYB$pconv_alt_min
  tibble(
    scenario_id = scenario_id,
    nmax_sa = nmax_sa, n_add_ba = n_add_ba,
    # Enforced cap (S7, 2026-10-20): the wrapper truncates n_add_ba (as.integer), so the per-arm cap is
    # nmax_sa + trunc(n_add_ba) and the trial maximum is twice that. ceiling() overstated it by 2.
    max_N = 2 * (nmax_sa + trunc(n_add_ba)),
    EN_null = gv("EN_null"), EN_alt = gv("EN_alt"),
    power = power, type1 = type1, type1_between = t1b,
    P_convert_null = pcn, P_convert_alt = pca,
    feasible = feasible
  )
}

# Build output data frame with standardized column names
seamless_data <- map_dfr(cohortB_scenarios, read_seamless_design, dir = results_dir) %>%
  left_join(philosophy_map, by = "scenario_id") %>%
  transmute(
    philosophy,
    philosophy_label,
    scenario_id,
    objective_family,
    nmax_sa,
    n_add_ba,
    max_N,
    EN_null,
    EN_alt,
    power,
    type1,
    type1_between,
    P_convert_null,
    P_convert_alt,
    feasible
  )

# Recalibrated mode: replace the historical designs with the four Stage II designs. Operating
# characteristics are the pooled certification estimates (seeds 48001-48005, n = 50,000 per
# hypothesis); design vectors come from the frozen selection.
if (!is.null(recal_dir)) {
  .f4 <- read_csv(file.path(recal_dir, "f4_recal.csv"), show_col_types = FALSE)
  .sel <- read_csv(file.path(recal_dir, "selected.csv"), show_col_types = FALSE)
  .map <- tribble(
    ~philosophy, ~phil_std,     ~philosophy_label,
    "minimax",   "minimax",     "Minimax",
    "H0",        "H0_optimal",  "H₀-Optimal",
    "balanced",  "balanced_EN", "Fleming-style balanced",
    "H1",        "H1_optimal",  "H₁-Optimal")
  .rc <- inner_join(.sel, .f4, by = c("philosophy", "N_max")) %>% left_join(.map, by = "philosophy")
  stopifnot(nrow(.rc) == 4, !anyNA(.rc$phil_std),
            all(.rc$N_max == 2 * (.rc$nmax_sa + trunc(.rc$n_add_ba))))
  seamless_data <- .rc %>% transmute(
    philosophy = phil_std, philosophy_label, scenario_id, objective_family = phil_std,
    nmax_sa, n_add_ba, max_N = N_max, EN_null = E0N, EN_alt = E1N,
    power, type1, type1_between = t1b,
    P_convert_null = Pc_H0, P_convert_alt = Pc_H1,
    feasible = verdict == "certified")
}

cat("Loaded", nrow(seamless_data), "CohortB seamless design scenarios\n\n")
print(seamless_data %>% select(philosophy_label, EN_null, max_N, power, type1, P_convert_null, P_convert_alt, feasible))

# =============================================================================
# Identify convergences and unique designs for plotting
# =============================================================================

# Feasible designs only for plotting
feasible_designs <- seamless_data %>% filter(feasible == TRUE)

# Identify converged pairs by checking identical design parameters
# H0-Optimal and Balanced-EN converged to the same design
# Minimax and Admissible-N converged to the same design
# We'll plot unique designs and annotate convergences

# Create plot data with combined labels for converged pairs
plot_data <- feasible_designs %>%
  # De-duplicate by rounding key metrics to identify identical designs
  mutate(design_key = paste(round(nmax_sa), round(n_add_ba, 2), sep = "_")) %>%
  arrange(scenario_id) %>%  # deterministic order before first()
  group_by(design_key) %>%
  summarise(
    EN_null = first(EN_null),
    max_N = first(max_N),
    power = first(power),
    type1 = first(type1),
    philosophy_label = if (n() > 1) {
      paste(philosophy_label, collapse = " /\n")
    } else {
      first(philosophy_label)
    },
    n_designs = n(),
    .groups = "drop"
  )

cat("\nUnique feasible designs for plotting:", nrow(plot_data), "\n")
print(plot_data %>% select(philosophy_label, EN_null, max_N))

# =============================================================================
# Color Palette
# =============================================================================

# Map combined labels to primary philosophy colors (consistent with Fig 4)
# Fig 4 colors: optimal=#1f77b4, minimax=#ff7f0e, admissible=#2ca02c,
#               admissible_EN=#98df8a, admissible_N=#006400, fleming=#d62728, alt_optimal=#9467bd
plot_data <- plot_data %>%
  arrange(EN_null) %>%
  mutate(
    point_id = row_number(),
    primary_color = case_when(
      grepl("H₀-Optimal", philosophy_label) ~ "#d62728",      # Fleming/H0-Optimal → red
      grepl("Admissible-EN", philosophy_label) ~ "#ff7f0e",    # Admissible-EN → orange
      grepl("Admissible \\(50", philosophy_label) ~ "#2ca02c", # Admissible 50/50 → green
      grepl("Minimax", philosophy_label) ~ "#1f77b4",          # Minimax → blue
      !is.null(recal_dir) & grepl("balanced", philosophy_label) ~ "#8c564b",
      TRUE ~ "#9467bd"
    )
  )

POINT_COLORS <- setNames(plot_data$primary_color, as.character(plot_data$point_id))
# Dynamic shape palette keyed by point_id (like POINT_COLORS): the number of
# unique feasible designs varies with the calibration. Under the no-snap tree,
# designs that previously snapped to identical K no longer collapse, so there
# can be 5+ distinct points where the old hardcoded c(16,15,18,17) gave only 4
# (ggplot2 4.0 hard-errors on an under-provisioned manual scale).
POINT_SHAPES <- setNames(
  rep(c(16, 15, 18, 17, 25, 23, 8), length.out = nrow(plot_data)),
  as.character(plot_data$point_id)
)

# =============================================================================
# Panel A: Pareto Frontier
# =============================================================================

cat("\nCreating Panel A: Pareto frontier...\n")

# Pareto-efficient frontier = lower-left convex hull (minimize both E0[N] and N_max).
# The non-dominated "staircase" can include weakly-efficient points that sit above
# the convex trade-off line -- e.g. a design with marginally lower N_max but much
# higher E0[N] (Fleming-style balanced here). Those are NOT drawn on the frontier;
# only convex-hull vertices are connected.
.pf <- plot_data %>% arrange(EN_null, max_N)
.dom <- vapply(seq_len(nrow(.pf)), function(i)
  any(.pf$EN_null <= .pf$EN_null[i] & .pf$max_N <= .pf$max_N[i] &
      (.pf$EN_null < .pf$EN_null[i] | .pf$max_N < .pf$max_N[i])), logical(1))
nd <- .pf[!.dom, , drop = FALSE] %>% arrange(EN_null)
# Drop any interior vertex lying above the chord joining its neighbours.
repeat {
  if (nrow(nd) < 3) break
  drop_i <- NA_integer_
  for (i in 2:(nrow(nd) - 1)) {
    ychord <- nd$max_N[i - 1] + (nd$EN_null[i] - nd$EN_null[i - 1]) /
      (nd$EN_null[i + 1] - nd$EN_null[i - 1]) * (nd$max_N[i + 1] - nd$max_N[i - 1])
    if (nd$max_N[i] > ychord + 1e-9) { drop_i <- i; break }
  }
  if (is.na(drop_i)) break
  nd <- nd[-drop_i, , drop = FALSE]
}
pareto_line <- nd %>% arrange(EN_null)

# H1-Optimal is feasible under the post-fix calibration (a normal point in
# plot_data). Retain its best power for the caption/summary text.
h1_bd <- read_csv(file.path(results_dir, "cohortB_hybrid_H1_bidir",
                            "cohortB_hybrid_H1_bidir_best_design.csv"),
                  show_col_types = FALSE)
h1_best_power <- h1_bd$value[h1_bd$parameter == "power" &
                             h1_bd$type == "operating_characteristic"][1]
if (!is.null(recal_dir)) h1_best_power <- seamless_data$power[seamless_data$philosophy == "H1_optimal"]

fig5a <- ggplot(plot_data, aes(x = EN_null, y = max_N)) +
  # Pareto frontier line
  geom_line(data = pareto_line, aes(x = EN_null, y = max_N),
            color = "#1976D2", linewidth = 1.2, linetype = "dashed", alpha = 0.7) +
  # Feasible points (all five philosophies are feasible post-fix)
  geom_point(aes(color = factor(point_id), shape = factor(point_id)), size = 5) +
  # Labels for designs
  geom_label_repel(
    aes(label = philosophy_label, color = factor(point_id)),
    size = 3.5, fontface = "bold", show.legend = FALSE,
    box.padding = 0.7, point.padding = 0.5,
    min.segment.length = 0, segment.color = "gray50",
    lineheight = 0.85
  ) +
  scale_color_manual(values = POINT_COLORS) +
  scale_shape_manual(values = POINT_SHAPES) +
  coord_cartesian(
    xlim = c(min(plot_data$EN_null) - 5, max(plot_data$EN_null) + 10),
    ylim = c(min(plot_data$max_N) - 20, max(plot_data$max_N) + 20)
  ) +
  labs(
    x = expression(E[0] * "[N]"),
    y = expression(N[max])
  ) +
  theme_minimal(base_size = 22) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

ggsave(paste0(out_prefix, "a_seamless_pareto.pdf"), fig5a, width = 6, height = 5, device = if (isTRUE(capabilities("cairo"))) cairo_pdf else pdf)
ggsave(paste0(out_prefix, "a_seamless_pareto.png"), fig5a, width = 6, height = 5, dpi = 300)
cat("  Saved: figures/fig5a_seamless_pareto.pdf\n")

# =============================================================================
# Panel B: Flow Diagram
# =============================================================================

cat("Creating Panel B: Decision pathway flow diagram...\n")

# Use Admissible (50/50) as representative design
# (recalibrated mode: Minimax, the minimum-capacity design; Admissible was not recalibrated)
rep_phil <- if (is.null(recal_dir)) "admissible_50_50" else "minimax"
rep_design <- seamless_data %>% filter(philosophy == rep_phil)
stopifnot(nrow(rep_design) == 1)

# Extract values for flow diagram
p_conv_null <- rep_design$P_convert_null
p_conv_alt <- rep_design$P_convert_alt
p_stop_null <- 1 - p_conv_null
p_stop_alt <- 1 - p_conv_alt
power_val <- rep_design$power
type1_val <- rep_design$type1
nmax_sa_val <- rep_design$nmax_sa
n_add_ba_val <- rep_design$n_add_ba

# Calculate conditional probabilities for Stage 2 outcomes
# P(claim|convert, H0) = type1 / P_convert_null (approximately)
# P(claim|convert, H1) = power / P_convert_alt (approximately)
p_claim_given_conv_null <- min(type1_val / p_conv_null, 1)
p_claim_given_conv_alt <- min(power_val / p_conv_alt, 1)
p_reject_given_conv_null <- 1 - p_claim_given_conv_null
p_reject_given_conv_alt <- 1 - p_claim_given_conv_alt

cat(sprintf("  Representative design (Admissible 50/50):\n"))
cat(sprintf("    Stage 1 n_max: %.0f\n", nmax_sa_val))
cat(sprintf("    Stage 2 n_add: %.0f\n", n_add_ba_val))
cat(sprintf("    P(convert|H0): %.1f%%\n", p_conv_null * 100))
cat(sprintf("    P(convert|H1): %.1f%%\n", p_conv_alt * 100))
cat(sprintf("    Power: %.1f%%\n", power_val * 100))
cat(sprintf("    Type I: %.1f%%\n", type1_val * 100))

if (has_diagrammer) {
  # Create flow diagram using DiagrammeR

  # Format percentages for display - use 1 decimal for marginals, 0 decimal for conditionals
  fmt_pct <- function(x) sprintf("%.1f%%", x * 100)
  fmt_pct_cond <- function(x) {
    val <- x * 100
    if (val > 99.5) return(sprintf("%.0f%%", val))  # Avoid misleading 100.0%
    if (val < 0.5) return(sprintf("%.0f%%", val))
    sprintf("%.1f%%", val)
  }

  graph_spec <- sprintf('
  digraph seamless_flow {
    # Graph attributes — increased font sizes for print readability
    graph [rankdir=TB, splines=ortho, nodesep=0.5, ranksep=0.6]
    node [fontname="Helvetica", fontsize=12]
    edge [fontname="Helvetica", fontsize=10]

    # Layer 1: Entry
    stage1 [label="STAGE 1\\nSA vs Historical Control\\n(n per arm = %.0f)",
            shape=box, style="rounded,filled", fillcolor="#E3F2FD", width=2.8, fontsize=13]

    # Layer 2: Hypothesis split
    H0 [label="Under H\\u2080\\n(ineffective)", shape=box, style="rounded,filled", fillcolor="#FFEBEE", width=1.8]
    H1 [label="Under H\\u2081\\n(effective)", shape=box, style="rounded,filled", fillcolor="#E8F5E9", width=1.8]

    # Layer 3: Conversion decision (4 boxes)
    stop_H0 [label="STOP\\nStage 1\\n%s", shape=box, style="rounded,filled", fillcolor="#FFCDD2", width=1.4]
    conv_H0 [label="CONVERT\\nto BA\\n%s", shape=box, style="rounded,filled", fillcolor="#FFF9C4", width=1.4]
    stop_H1 [label="STOP\\nStage 1\\n%s", shape=box, style="rounded,filled", fillcolor="#FFCDD2", width=1.4]
    conv_H1 [label="CONVERT\\nto BA\\n%s", shape=box, style="rounded,filled", fillcolor="#C8E6C9", width=1.4]

    # Layer 4: Outcomes
    futility [label="Futility\\n(correct)", shape=box, style="rounded", width=1.3]
    stage2_H0 [label="STAGE 2\\nBA comparison\\n(+%.0f patients)", shape=box, style="rounded,filled", fillcolor="#FFF9C4", width=1.6]
    missed [label="Missed\\n(Type II in SA)", shape=box, style="rounded", width=1.3]
    stage2_H1 [label="STAGE 2\\nBA comparison\\n(+%.0f patients)", shape=box, style="rounded,filled", fillcolor="#C8E6C9", width=1.6]

    # Layer 5: Final outcomes — clarified labels
    reject_H0 [label="No claim\\n%s", shape=ellipse, width=1.1]
    claim_H0 [label="False claim\\n%s\\n(Type I error)", shape=ellipse, style=filled, fillcolor="#FFCDD2", width=1.3]
    reject_H1 [label="No claim\\n%s\\n(Type II error)", shape=ellipse, width=1.1]
    claim_H1 [label="True claim\\n%s\\n(Power)", shape=ellipse, style=filled, fillcolor="#A5D6A7", width=1.3]

    # Edges
    stage1 -> H0
    stage1 -> H1

    H0 -> stop_H0
    H0 -> conv_H0
    H1 -> stop_H1
    H1 -> conv_H1

    stop_H0 -> futility
    conv_H0 -> stage2_H0
    stop_H1 -> missed
    conv_H1 -> stage2_H1

    stage2_H0 -> reject_H0
    stage2_H0 -> claim_H0
    stage2_H1 -> reject_H1
    stage2_H1 -> claim_H1

    # Alignment
    {rank=same; H0; H1}
    {rank=same; stop_H0; conv_H0; stop_H1; conv_H1}
    {rank=same; futility; stage2_H0; missed; stage2_H1}
    {rank=same; reject_H0; claim_H0; reject_H1; claim_H1}
  }
  ', nmax_sa_val,
     fmt_pct(p_stop_null), fmt_pct(p_conv_null),
     fmt_pct(p_stop_alt), fmt_pct(p_conv_alt),
     n_add_ba_val, n_add_ba_val,
     fmt_pct_cond(p_reject_given_conv_null), fmt_pct_cond(p_claim_given_conv_null),
     fmt_pct_cond(p_reject_given_conv_alt), fmt_pct_cond(p_claim_given_conv_alt))

  # Create the graph
  flow_graph <- grViz(graph_spec)

  # Export to PDF using DiagrammeRsvg if available
  if (requireNamespace("DiagrammeRsvg", quietly = TRUE) &&
      requireNamespace("rsvg", quietly = TRUE)) {
    svg_content <- DiagrammeRsvg::export_svg(flow_graph)
    rsvg::rsvg_pdf(charToRaw(svg_content), paste0(out_prefix, "b_seamless_flow.pdf"), width = 700)
    rsvg::rsvg_png(charToRaw(svg_content), paste0(out_prefix, "b_seamless_flow.png"), width = 700)
    cat("  Saved: figures/fig5b_seamless_flow.pdf\n")
  } else {
    # Save as HTML and inform user
    htmlwidgets::saveWidget(flow_graph, paste0(out_prefix, "b_seamless_flow.html"), selfcontained = TRUE)
    cat("  Saved: figures/fig5b_seamless_flow.html (install DiagrammeRsvg + rsvg for PDF)\n")
  }

} else {
  cat("  DiagrammeR not available — Panel B will use ggplot fallback only\n")
}

# Always build a ggplot Panel B for the combined figure. The DiagrammeR branch
# above produces a richer standalone Panel B PDF; here we build the simpler
# 4-bar conversion-pathway chart, which is what the manuscript caption describes
# and what gets composed into fig5_combined.pdf via patchwork below.
flow_data <- tibble(
  Hypothesis = c("H₀ (ineffective)", "H₀ (ineffective)", "H₁ (effective)", "H₁ (effective)"),
  Decision = c("No BA conversion", "Convert to BA", "No BA conversion", "Convert to BA"),
  Probability = c(p_stop_null, p_conv_null, p_stop_alt, p_conv_alt),
  Outcome = c("Futility (correct)", "Risk of Type I", "Missed (Type II)", "Path to Power")
)

fig5b <- ggplot(flow_data, aes(x = Decision, y = Probability, fill = Hypothesis)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", Probability * 100)),
            position = position_dodge(width = 0.7), vjust = -0.3, size = 5) +
  scale_fill_manual(values = c("H₀ (ineffective)" = "#E69F00", "H₁ (effective)" = "#56B4E9")) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(
    x = "Stage 1 Decision",
    y = "Probability"
  ) +
  theme_minimal(base_size = 22) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    legend.position = "bottom",
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 16)

  )

if (!has_diagrammer) {
  ggsave(paste0(out_prefix, "b_seamless_flow.pdf"), fig5b, width = 6, height = 5, device = if (isTRUE(capabilities("cairo"))) cairo_pdf else pdf)
  ggsave(paste0(out_prefix, "b_seamless_flow.png"), fig5b, width = 6, height = 5, dpi = 300)
  cat("  Saved: figures/fig5b_seamless_flow.pdf\n")
}

# =============================================================================
# Combined Figure (if both panels successful)
# =============================================================================

cat("\nNote: Combine panels using patchwork or LaTeX layout in manuscript\n")

# =============================================================================
# Generate Caption Data
# =============================================================================

cat("\n=== FIGURE 5 CAPTION ===\n\n")

# Use H0-Optimal for optimal references, minimax for minimax
opt_row <- seamless_data %>% filter(philosophy == "H0_optimal")
min_row <- seamless_data %>% filter(philosophy == "minimax")

# Data-driven collapse / feasibility notes (post-fix: all feasible; Minimax and
# Admissible collapse to one design).
n_feasible <- sum(seamless_data$feasible, na.rm = TRUE)
collapsed <- plot_data %>% filter(n_designs > 1)
collapse_note <- if (nrow(collapsed) > 0) {
  paste0(gsub("\\s*/?\\n\\s*", " and ", collapsed$philosophy_label[1]),
         " converged to the same design.")
} else {
  "No two philosophies converged to the same design."
}

caption_text <- sprintf(
'**Figure 5.** Seamless two-stage (SA->BA) design calibration for Cohort B with
progression-free survival (PFS) as primary endpoint. All designs are BATON-calibrated
using loss functions corresponding to classical design philosophies.
**(A)** Pareto frontier showing trade-off between E_0[N] and N_max; the dashed line
traces the Pareto-efficient frontier. H0-Optimal achieves lowest E_0[N] (%.1f) at
N_max = %.0f, while Minimax achieves lowest capacity (N_max = %.0f) at higher
expected enrollment (%.1f). All %d philosophies are feasible; %s
**(B)** Decision pathway for representative Admissible (50/50) design showing
Stage 1 screening efficiency. Under the null, %.1f%% of trials stop at Stage 1
(correct futility), while %.1f%% of effective treatments correctly convert to
Stage 2.',
  opt_row$EN_null, opt_row$max_N,
  min_row$max_N, min_row$EN_null,
  n_feasible, collapse_note,
  p_stop_null * 100, p_conv_alt * 100
)

cat(caption_text)

library(patchwork)

g <- ggplotGrob(fig5b)
legend <- g$grobs[[which(sapply(g$grobs, function(x) x$name) == "guide-box")]]
fig5b = fig5b + theme(legend.position = "none") + labs(tag = "B")
fig5_combined = fig5a + labs(tag = "A") | (fig5b / legend) +
  plot_layout(heights = c(1, .005))

ggsave(paste0(out_prefix, "_combined.pdf"), fig5_combined, width = 14, height = 6, device = if (isTRUE(capabilities("cairo"))) cairo_pdf else pdf)
ggsave(paste0(out_prefix, "_combined.png"), fig5_combined, width = 14, height = 6, dpi = 300)


# =============================================================================
# Summary Table for Manuscript
# =============================================================================

cat("\n\n=== TABLE: SEAMLESS DESIGN COMPARISON ===\n\n")

table_data <- seamless_data %>%
  filter(feasible == TRUE) %>%
  arrange(EN_null) %>%
  select(
    Philosophy = philosophy_label,
    `N_max` = max_N,
    `E0[N]` = EN_null,
    Power = power,
    `Type I` = type1,
    `Type I (BA)` = type1_between,
    `P(conv|H0)` = P_convert_null,
    `P(conv|H1)` = P_convert_alt
  )

print(table_data)

# =============================================================================
# Save CSV for manuscript consumption
# =============================================================================

.summary_out <- if (is.null(recal_dir)) "results/design_philosophy/seamless_design_summary.csv" else
  file.path(recal_dir, "seamless_recal_summary.csv")
write_csv(seamless_data, .summary_out)
cat("\n  Saved:", .summary_out, "\n")

# =============================================================================
# Summary
# =============================================================================

cat("\n=============================================================\n")
cat("FIGURE 5 GENERATION COMPLETE\n")
cat("=============================================================\n\n")

cat("Generated files:\n")
cat("  figures/fig5a_seamless_pareto.pdf  - Panel A: Pareto frontier\n")
cat("  figures/fig5b_seamless_flow.pdf    - Panel B: Decision pathway\n\n")

cat("Key findings (post-fix recalibration, evolveTrial 0.0.0.9001):\n")
cat(sprintf("  - H0-Optimal: E0[N]=%.1f, N_max=%.0f\n", opt_row$EN_null, opt_row$max_N))
cat(sprintf("  - Minimax: E0[N]=%.1f, N_max=%.0f (lowest capacity)\n",
            min_row$EN_null, min_row$max_N))
cat(sprintf("  - %d of 5 philosophies feasible; H1-Optimal best power = %.1f%%\n",
            n_feasible, h1_best_power * 100))
cat(sprintf("  - Collapse: %s\n", collapse_note))
cat(sprintf("  - Stage 1 screens %.1f%% of ineffective treatments (Admissible 50/50)\n",
            p_stop_null * 100))
cat(sprintf("  - Preserves %.1f%% sensitivity for effective treatments\n",
            p_conv_alt * 100))
