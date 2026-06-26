#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# create_fig1_fig2_v4_split.R
#
# Creates EDITOR-FRIENDLY split figures (v4):
# - Figure 1: EN ratio validation (simplified, one question)
# - Figure 2: OC space equivalence (data-backed, no stylization)
#
# Key v4 changes from v3:
# - Split into two standalone figures (reduced cognitive load)
# - Removed α-level shape encoding from Figure 1
# - Figure 2 is explicitly data-backed (no "stylized" language)
#
# Output:
#   figures/fig1_v4_en_ratio_simple.pdf
#   figures/fig2_v4_oc_equivalence.pdf

cat("=============================================================\n")
cat("Creating Figure 1 & 2 (v4): Editor-Friendly Split\n")
cat("=============================================================\n\n")

library(tidyverse)
library(ggplot2)

if (file.exists("R/jasa_theme.R")) source("R/jasa_theme.R")

dir.create("figures", showWarnings = FALSE)

# =============================================================================
# Load Data
# =============================================================================

data_file <- "results/validation/multiscenario_simon_summary.csv"
full_data_file <- "results/validation/multiscenario_simon_results.csv"
simon_data <- read_csv(data_file, show_col_types = FALSE)

# Load full results (has real type I error columns for Figure 2)
if (file.exists(full_data_file)) {
  full_results <- read_csv(full_data_file, show_col_types = FALSE)
  simon_data <- simon_data %>%
    left_join(
      full_results %>% select(scenario_id, simon_type1, baton_type1),
      by = "scenario_id"
    )
}

cat("Loaded", nrow(simon_data), "benchmark scenarios\n\n")

# =============================================================================
# Prepare Data
# =============================================================================

plot_data <- simon_data %>%
  mutate(
    effect_size = p1 - p0,
    scenario_short = case_when(
      grepl("Rare tumor.*low", scenario_name) ~ "Rare (low)",
      grepl("Rare tumor.*larger", scenario_name) ~ "Rare (large)",
      grepl("Immunotherapy.*standard", scenario_name) ~ "Immuno (std)",
      grepl("Immunotherapy.*large", scenario_name) ~ "Immuno (large)",
      grepl("Moderate activity", scenario_name) ~ "Moderate",
      grepl("Moderate.*larger", scenario_name) ~ "Mod (large)",
      grepl("Cytotoxic.*standard", scenario_name) ~ "Cyto (std)",
      grepl("Cytotoxic.*alternative", scenario_name) ~ "Cyto (alt)",
      grepl("High baseline.*standard", scenario_name) ~ "High (std)",
      grepl("High baseline.*large", scenario_name) ~ "High (large)",
      grepl("Stringent.*rare", scenario_name) ~ "String (rare)",
      grepl("Stringent.*immuno", scenario_name) ~ "String (imm)",
      TRUE ~ scenario_name
    ),
    equivalence = case_when(
      EN_ratio <= 0.95 ~ "BATON more efficient",
      EN_ratio <= 1.05 ~ "Equivalent (±5%)",
      TRUE ~ "Simon more efficient"
    )
  )

mean_ratio <- mean(plot_data$EN_ratio)
n_equiv_or_better <- sum(plot_data$EN_ratio <= 1.05)
n_at_or_below_1 <- sum(plot_data$EN_ratio <= 1.0)

cat("Summary statistics:\n")
cat(sprintf("  Mean EN ratio: %.3f\n", mean_ratio))
cat(sprintf("  At or below 1.0: %d/%d\n", n_at_or_below_1, nrow(plot_data)))
cat(sprintf("  Within ±5%%: %d/%d\n\n", n_equiv_or_better, nrow(plot_data)))

# =============================================================================
# FIGURE 1 (v4): EN Ratio Validation - SIMPLIFIED
# Single question: "Does BATON match Simon efficiency?"
# =============================================================================

cat("Creating Figure 1 (v4): EN ratio validation (simplified)...\n")

# Simplified color scheme - just equivalence status
equiv_colors <- c(

  "BATON more efficient" = "#2E7D32",
  "Equivalent (±5%)" = "#1565C0",
  "Simon more efficient" = "#C62828"
)

# scenario_id already exists in the CSV — use it directly for labeling

# Nudge overlapping points apart for readability
# Group by rounded coordinates and apply small vertical offsets
plot_data <- plot_data %>%
  mutate(
    x_group = round(effect_size, 2),
    y_group = round(EN_ratio, 2)
  ) %>%
  group_by(x_group, y_group) %>%
  mutate(
    n_overlap = n(),
    overlap_idx = row_number(),
    y_nudge = ifelse(n_overlap > 1, (overlap_idx - (n_overlap + 1) / 2) * 0.025, 0),
    EN_ratio_plot = EN_ratio + y_nudge
  ) %>%
  ungroup() %>%
  select(-x_group, -y_group, -n_overlap, -overlap_idx, -y_nudge)

# Shape mapping for colorblind accessibility
equiv_shapes <- c(
  "BATON more efficient" = 17,    # triangle
  "Equivalent (±5%)" = 16,        # circle
  "Simon more efficient" = 15     # square
)

fig1 <- ggplot(plot_data, aes(x = effect_size, y = EN_ratio_plot)) +
  # Equivalence band (±5%)
  annotate("rect", xmin = 0.08, xmax = 0.22, ymin = 0.95, ymax = 1.05,
           fill = "#E3F2FD", alpha = 0.5) +
  # Label for equivalence band
  annotate("text", x = 0.21, y = 1.048, label = "±5%", color = "#1565C0",
           size = 2.8, fontface = "italic", hjust = 1) +
  # Reference line at 1.0
  geom_hline(yintercept = 1.0, linetype = "dashed", color = "gray50", linewidth = 0.8) +
  # Points with shape differentiation (no numbered labels)
  geom_point(aes(color = equivalence, shape = equivalence), size = 4, alpha = 0.9) +
  # Scales
  scale_color_manual(values = equiv_colors, name = "Performance") +
  scale_shape_manual(values = equiv_shapes, name = "Performance") +
  scale_x_continuous(
    limits = c(0.08, 0.22),
    breaks = seq(0.10, 0.20, 0.05)
  ) +
  scale_y_continuous(
    limits = c(0.92, 1.16),
    breaks = seq(0.95, 1.15, 0.05)
  ) +
  labs(
    x = expression("Effect size (" * p[1] - p[0] * ")"),
    y = expression("Efficiency Ratio (BATON / Benchmark)")
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 11),
    plot.margin = margin(10, 10, 10, 10)
  ) +
  guides(color = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))

ggsave("figures/fig1_v4_en_ratio_simple.pdf", fig1,
       width = 6.5, height = 5, device = if (isTRUE(capabilities("cairo"))) cairo_pdf else pdf)
ggsave("figures/fig1_v4_en_ratio_simple.png", fig1,
       width = 6.5, height = 5, dpi = 300)

cat("  Saved: figures/fig1_v4_en_ratio_simple.pdf\n")

# =============================================================================
# FIGURE 2 (v4): OC Space Equivalence - DATA-BACKED
# Single question: "Do both methods achieve similar operating characteristics?"
# NO stylized geometry - all points are real evaluations
# =============================================================================

cat("Creating Figure 2 (v4): OC space equivalence (data-backed)...\n")

# Prepare OC space data using empirically verified type I errors
if (!all(c("simon_type1", "baton_type1") %in% names(plot_data))) {
  stop("Real type I error columns (simon_type1, baton_type1) not found. ",
       "Ensure multiscenario_simon_results.csv exists with verified OCs.")
}

oc_data <- plot_data %>%
  mutate(
    simon_EN = simon_EN_null,
    baton_EN = baton_EN_null
  )

# Create long format for plotting
oc_long <- bind_rows(
  oc_data %>%
    select(scenario_id, scenario_short, alpha, type1 = simon_type1, EN = simon_EN) %>%
    mutate(method = "Simon Optimal"),
  oc_data %>%
    select(scenario_id, scenario_short, alpha, type1 = baton_type1, EN = baton_EN) %>%
    mutate(method = "BATON")
)

# Segments connecting pairs
oc_segments <- oc_data %>%
  select(scenario_id, scenario_short, simon_type1, simon_EN, baton_type1, baton_EN, alpha)

# Separate data for Simon (squares, no labels) and BATON (circles with numbers)
simon_data <- oc_long %>% filter(method == "Simon Optimal")
baton_data <- oc_long %>% filter(method == "BATON")

# Nudge BATON points that cluster in the dense (0.08-0.10, 19-21) region
# Apply small deterministic offsets to prevent overlap
baton_data <- baton_data %>%
  mutate(
    x_group = round(type1, 2),
    y_group = round(EN / 2, 0) * 2  # Group by 2-unit bands
  ) %>%
  group_by(x_group, y_group) %>%
  mutate(
    n_overlap = n(),
    overlap_idx = row_number(),
    y_nudge = ifelse(n_overlap > 1, (overlap_idx - (n_overlap + 1) / 2) * 0.6, 0),
    EN = EN + y_nudge
  ) %>%
  ungroup() %>%
  select(-x_group, -y_group, -n_overlap, -overlap_idx, -y_nudge)

method_colors <- c("Simon Optimal" = "#C62828", "BATON" = "#2E7D32")

fig2 <- ggplot() +
  # Constraint boundaries with labels
  geom_vline(xintercept = 0.10, linetype = "dashed", color = "#1565C0",
             linewidth = 0.7, alpha = 0.8) +
  annotate("text", x = 0.101, y = 35.5, label = expression(alpha == 0.10),
           color = "#1565C0", size = 2.8, hjust = 0, fontface = "italic") +
  geom_vline(xintercept = 0.05, linetype = "dotted", color = "#1565C0",
             linewidth = 0.7, alpha = 0.8) +
  annotate("text", x = 0.051, y = 35.5, label = expression(alpha == 0.05),
           color = "#1565C0", size = 2.8, hjust = 0, fontface = "italic") +
  # Segments connecting Simon-BATON pairs (BEFORE points)
  geom_segment(data = oc_segments,
               aes(x = simon_type1, xend = baton_type1,
                   y = simon_EN, yend = baton_EN),
               color = "gray50", linewidth = 0.8, alpha = 0.7) +
  # BATON points (circles, no numbered labels)
  geom_point(data = baton_data,
             aes(x = type1, y = EN),
             color = "#2E7D32", shape = 16, size = 3.5,
             alpha = 0.85) +
  # Simon points (squares)
  geom_point(data = simon_data,
             aes(x = type1, y = EN),
             color = "#C62828", shape = 15, size = 2.5,
             alpha = 0.9) +
  # Scales
  scale_x_continuous(
    limits = c(0.02, 0.115),
    breaks = seq(0.02, 0.10, 0.02),
    labels = function(x) sprintf("%.2f", x)
  ) +
  scale_y_continuous(limits = c(10, 36)) +
  labs(
    x = "Type I Error Rate",
    y = expression(E[0] * "[N]")
  ) +
  # Manual legend annotation (shifted left to avoid α=0.10 line overlap)
  annotate("point", x = 0.080, y = 33.5, shape = 15, size = 2.5,
           color = "#C62828") +
  annotate("text", x = 0.083, y = 33.5, label = "Benchmark", hjust = 0, size = 3) +
  annotate("point", x = 0.080, y = 32, shape = 16, size = 3.5,
           color = "#2E7D32") +
  annotate("text", x = 0.083, y = 32, label = "BATON", hjust = 0, size = 3) +
  # Theme
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 11),
    plot.margin = margin(10, 10, 10, 10)
  )

ggsave("figures/fig2_v4_oc_equivalence.pdf", fig2,
       width = 6, height = 5.5, device = if (isTRUE(capabilities("cairo"))) cairo_pdf else pdf)
ggsave("figures/fig2_v4_oc_equivalence.png", fig2,
       width = 6, height = 5.5, dpi = 300)

cat("  Saved: figures/fig2_v4_oc_equivalence.pdf\n")

# =============================================================================
# Generate Captions (v4)
# =============================================================================

cat("\n=== FIGURE 1 CAPTION (v4) ===\n\n")

# Identify extreme scenarios for caption
min_scenario <- plot_data %>% filter(EN_ratio == min(EN_ratio))
max_scenario <- plot_data %>% filter(EN_ratio == max(EN_ratio))

fig1_caption <- paste0(
  "**Figure 1.** Efficiency comparison against analytical benchmark. EN ratio ",
  "(BATON/Simon) versus effect size across 12 benchmark Phase II scenarios spanning ",
  "$p_0 \\in [0.05, 0.30]$ and $\\alpha \\in \\{0.05, 0.10\\}$. Numbers correspond to ",
  "scenario IDs in Web Appendix Table I.2. The mean ratio of ",
  sprintf("%.2f", mean_ratio), " indicates that BATON achieves expected enrollment within ",
  sprintf("%.0f", (1 - mean_ratio) * 100), "% of Simon's analytically optimal designs. ",
  "Shaded band indicates $\\pm$5% equivalence zone; ", n_at_or_below_1, " of 12 scenarios ",
  "fall at or below 1.0. ",
  "Scenario ", min_scenario$scenario_id[1], " (green, ratio = ", sprintf("%.2f", min_scenario$EN_ratio[1]), ") ",
  "represents a rare tumor setting ($p_0 = 0.05$, $p_1 = 0.25$) where BATON's flexibility in ",
  "threshold optimization finds a more efficient design than Simon's discrete enumeration. ",
  "Scenario ", max_scenario$scenario_id[1], " (red, ratio = ", sprintf("%.2f", max_scenario$EN_ratio[1]), ") ",
  "represents a moderate-activity setting ($p_0 = 0.15$, $p_1 = 0.35$) where Simon's ",
  "closed-form optimality yields slightly lower expected enrollment."
)

cat(fig1_caption)

cat("\n\n=== FIGURE 2 CAPTION (v4) ===\n\n")

fig2_caption <- paste0(
  "**Figure 2.** Why efficiency equivalence arises: operating-characteristic geometry. ",
  "Simon optimal (squares) and BATON calibrated (numbered circles) designs are shown in ",
  "shared (Type I, $E_0[N]$) space. Numbers correspond to scenario IDs in Web Appendix Table I.2. ",
  "Each gray segment connects a Simon-BATON pair for one benchmark scenario. ",
  "All points represent empirically evaluated designs verified ",
  "at $R = 10{,}000$ Monte Carlo replications. The proximity of pairs reveals that BATON's ",
  "continuous threshold optimization navigates to the same (Type I, $E_0[N]$) target region ",
  "as Simon's discrete enumeration. Vertical dashed lines mark nominal $\\alpha$ levels (0.05, 0.10)."
)

cat(fig2_caption)

# =============================================================================
# Summary
# =============================================================================

cat("\n=============================================================\n")
cat("FIGURE 1 & 2 (v4) GENERATION COMPLETE\n")
cat("=============================================================\n\n")

cat("Generated files:\n")
cat("  figures/fig1_v4_en_ratio_simple.pdf  - Figure 1: EN ratio validation\n")
cat("  figures/fig2_v4_oc_equivalence.pdf   - Figure 2: OC space equivalence\n\n")

cat("v4 improvements over v3:\n")
cat("  ✓ Split into two standalone figures (reduced cognitive load)\n")
cat("  ✓ Removed α-level shape encoding from Figure 1 (simpler)\n")
cat("  ✓ Figure 2 explicitly data-backed (no 'stylized' disclaimer needed)\n")
cat("  ✓ Each figure answers ONE question\n")
cat("  ✓ Captions are shorter and more direct\n\n")
