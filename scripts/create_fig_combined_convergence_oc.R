#!/usr/bin/env Rscript
# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# create_fig_combined_convergence_oc.R
#
# Combines convergence (A, left) and OC equivalence (B, right) into one figure
# using cowplot.
#
# Sources:
#   Panel A: fig3_v4_convergence — reproducibility trajectories
#   Panel B: fig2_v4_oc_equivalence — Simon vs BATON in (Type I, E0[N]) space
#
# Output:
#   figures/fig_combined_convergence_oc.pdf
#   figures/fig_combined_convergence_oc.png

library(tidyverse)
library(ggplot2)
library(patchwork)

dir.create("figures", showWarnings = FALSE)

# =============================================================================
# PANEL A: Convergence (from create_fig3_v4_convergence.R)
# =============================================================================

set.seed(2025)

repro_file <- "results/validation/reproducibility_trajectories.csv"
if (!file.exists(repro_file)) {
  stop("Reproducibility data not found at: ", repro_file,
       "\nRun scripts/run_reproducibility_analysis.R first.")
}

repro_data <- read_csv(repro_file, show_col_types = FALSE)
n_runs <- length(unique(repro_data$run))

conv_plot_data <- repro_data %>%
  filter(run <= 3) %>%
  mutate(run = factor(run, labels = paste("Rep.", 1:min(3, n_runs))))

conv_summary <- repro_data %>%
  group_by(iter) %>%
  summarise(
    mean_EN  = mean(best_feasible_EN, na.rm = TRUE),
    lower_EN = quantile(best_feasible_EN, 0.1, na.rm = TRUE),
    upper_EN = quantile(best_feasible_EN, 0.9, na.rm = TRUE),
    .groups = "drop"
  )

final_EN <- mean(
  conv_plot_data %>%
    group_by(run) %>%
    filter(iter == max(iter)) %>%
    pull(best_feasible_EN),
  na.rm = TRUE
)
delivered_EN <- round(final_EN, 1)

run_colors    <- c("Rep. 1" = "#13294B", "Rep. 2" = "#4B9CD3", "Rep. 3" = "#505962")
run_linetypes <- c("Rep. 1" = "solid",   "Rep. 2" = "dashed",  "Rep. 3" = "dotted")

panel_a <- ggplot() +
  geom_ribbon(data = conv_summary %>% filter(!is.na(mean_EN)),
              aes(x = iter, ymin = lower_EN, ymax = upper_EN),
              fill = "#4B9CD3", alpha = 0.2) +
  geom_line(data = conv_plot_data %>% filter(!is.na(best_feasible_EN)),
            aes(x = iter, y = best_feasible_EN, color = run, linetype = run),
            linewidth = 0.8, alpha = 0.8) +
  geom_hline(yintercept = delivered_EN, linetype = "dashed",
             color = "#E41A1C", linewidth = 0.8) +
  annotate("text", x = 220, y = delivered_EN + 1.5,
           label = sprintf("Converged to %.1f patients", delivered_EN),
           color = "#C62828", size = 3.5, hjust = 0.5, vjust = 0, fontface = "bold") +
  annotate("text", x = 50, y = max(conv_summary$upper_EN, na.rm = TRUE) - 2,
           label = paste0("Shaded: 80% interval\nacross ", n_runs, " runs"),
           color = "#1565C0", size = 3.5, hjust = 0, fontface = "italic") +
  scale_color_manual(values = run_colors, name = NULL) +
  scale_linetype_manual(values = run_linetypes, name = NULL) +
  scale_x_continuous(breaks = seq(0, 300, 50)) +
  coord_cartesian(ylim = c(min(conv_summary$lower_EN, na.rm = TRUE) - 2,
                            max(conv_summary$upper_EN, na.rm = TRUE) + 3)) +
  labs(
    x = "Optimization Iteration",
    y = expression("Best feasible " * E[0] * "[N]")
  ) +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid.minor  = element_blank(),
    legend.position   = c(0.85, 0.85),
    legend.background = element_rect(fill = "white", color = "gray80"),
    legend.key.width  = unit(1.2, "cm")
  )

# =============================================================================
# PANEL B: OC equivalence (from create_fig1_fig2_v4_split.R)
# =============================================================================

data_file      <- "results/validation/multiscenario_simon_summary.csv"
full_data_file <- "results/validation/multiscenario_simon_results.csv"

simon_summary <- read_csv(data_file, show_col_types = FALSE)

if (file.exists(full_data_file)) {
  full_results  <- read_csv(full_data_file, show_col_types = FALSE)
  simon_summary <- simon_summary %>%
    left_join(
      full_results %>% select(scenario_id, simon_type1, baton_type1),
      by = "scenario_id"
    )
}

if (!all(c("simon_type1", "baton_type1") %in% names(simon_summary))) {
  stop("Real type I error columns (simon_type1, baton_type1) not found.")
}

oc_data <- simon_summary %>%
  mutate(simon_EN = simon_EN_null, baton_EN = baton_EN_null)

oc_long <- bind_rows(
  oc_data %>%
    select(scenario_id, alpha, type1 = simon_type1, EN = simon_EN) %>%
    mutate(method = "Simon Optimal"),
  oc_data %>%
    select(scenario_id, alpha, type1 = baton_type1, EN = baton_EN) %>%
    mutate(method = "BATON")
)

oc_segments <- oc_data %>%
  select(scenario_id, simon_type1, simon_EN, baton_type1, baton_EN)

simon_pts <- oc_long %>% filter(method == "Simon Optimal")
baton_pts <- oc_long %>% filter(method == "BATON") %>%
  mutate(
    x_group = round(type1, 2),
    y_group = round(EN / 2, 0) * 2
  ) %>%
  group_by(x_group, y_group) %>%
  mutate(
    n_overlap   = n(),
    overlap_idx = row_number(),
    y_nudge     = ifelse(n_overlap > 1, (overlap_idx - (n_overlap + 1) / 2) * 0.6, 0),
    EN          = EN + y_nudge
  ) %>%
  ungroup() %>%
  select(-x_group, -y_group, -n_overlap, -overlap_idx, -y_nudge)

panel_b <- ggplot() +
  geom_vline(xintercept = 0.10, linetype = "dashed", color = "#1565C0",
             linewidth = 0.7, alpha = 0.8) +
  annotate("text", x = 0.101, y = 35.5, label = expression(alpha == "0.10"),
           color = "#1565C0", size = 3.5, hjust = 0, fontface = "italic") +
  geom_vline(xintercept = 0.05, linetype = "dotted", color = "#1565C0",
             linewidth = 0.7, alpha = 0.8) +
  annotate("text", x = 0.051, y = 35.5, label = expression(alpha == 0.05),
           color = "#1565C0", size = 3.5, hjust = 0, fontface = "italic") +
  geom_segment(data = oc_segments,
               aes(x = simon_type1, xend = baton_type1,
                   y = simon_EN,    yend = baton_EN),
               color = "gray50", linewidth = 0.8, alpha = 0.7) +
  geom_point(data = baton_pts,
             aes(x = type1, y = EN),
             color = "#2E7D32", shape = 16, size = 3.5, alpha = 0.85) +
  geom_point(data = simon_pts,
             aes(x = type1, y = EN),
             color = "#C62828", shape = 15, size = 2.5, alpha = 0.9) +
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
  annotate("point", x = 0.080, y = 35, shape = 15, size = 2.5, color = "#C62828") +
  annotate("text",  x = 0.083, y = 35, label = "Benchmark", hjust = 0, size = 3.5) +
  annotate("point", x = 0.080, y = 33.5,   shape = 16, size = 3.5, color = "#2E7D32") +
  annotate("text",  x = 0.083, y = 33.5,   label = "BATON",     hjust = 0, size = 3.5) +
  theme_minimal(base_size = 16) +
  theme(
    legend.position  = "none",
    panel.grid.minor = element_blank(),
    plot.margin      = margin(10, 10, 10, 10)
  )

# =============================================================================
# Combine with patchwork
# =============================================================================

combined <- (panel_a | panel_b) +
  plot_annotation(tag_levels = "A") +
  plot_layout(widths = c(1.1, 1))

ggsave("figures/fig_combined_convergence_oc.pdf", combined,
       width = 13, height = 5.5, device = if (isTRUE(capabilities("cairo"))) cairo_pdf else pdf)
ggsave("figures/fig_combined_convergence_oc.png", combined,
       width = 13, height = 5.5, dpi = 300)

cat("Saved: figures/fig_combined_convergence_oc.pdf\n")
cat("Saved: figures/fig_combined_convergence_oc.png\n")
