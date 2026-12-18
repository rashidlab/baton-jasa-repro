#!/usr/bin/env Rscript
# create_fig1_tier1.R -- main-text Figure 1 (figures/fig4_combined.pdf and .png) from the final
# certified designs (Tier 1, PI rulings 2026-10-22a and 2026-10-26d, Scenario B Admissible R24 = T17).
# Panels A and B plot N_max
# against E0[N] for the H0-Optimal, Admissible and Minimax designs of Tables 3 and 4, with the same
# styling as panels A and B of scripts/update_manuscript_figures.R, which no longer writes the combined
# figure. The dashed line is a visual guide through the three designs in order of E0[N], not a frontier.
#
# Data: results/retune_xphil/final_summary_designs.csv (scripts/build_final_designs.R), the same file
# the manuscript's Tables 3-4 read. Run from the repository root:
#   Rscript scripts/create_fig1_tier1.R

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})

d <- utils::read.csv("results/retune_xphil/final_summary_designs.csv", stringsAsFactors = FALSE)
stopifnot(d$task[d$design == "R24"] == "T17")
design_map <- data.frame(
  design = c("R01", "R02", "R03", "R23", "R24", "R25"),
  panel = c("A", "A", "A", "B", "B", "B"),
  philosophy = rep(c("optimal", "admissible", "minimax"), 2),
  stringsAsFactors = FALSE)
fig <- merge(design_map, d[, c("design", "sid", "N_max", "E0N", "certified")], by = "design")
stopifnot(nrow(fig) == 6, all(fig$certified),
          all(grepl("^cohortA_", fig$sid[fig$panel == "A"])),
          all(grepl("^doublet_triplet_", fig$sid[fig$panel == "B"])))
names(fig)[names(fig) == "N_max"] <- "n_max"
names(fig)[names(fig) == "E0N"] <- "EN_null"
# Path order: increasing E0[N] within each panel (panel A: H0-Optimal, Admissible, Minimax)
fig <- fig[order(fig$panel, fig$EN_null), ]
stopifnot(identical(fig$philosophy[fig$panel == "A"], c("optimal", "admissible", "minimax")))

# Styling as in scripts/update_manuscript_figures.R (panels 4A and 4B)
philosophy_colors <- c(optimal = "#1f77b4", minimax = "#ff7f0e", admissible = "#2ca02c")
philosophy_shapes <- c(optimal = 16, minimax = 17, admissible = 15)
philosophy_labels <- c(
  optimal    = expression(H[0] * "-Optimal" ~ "(min" ~ E[0] * "[N])"),
  minimax    = expression("Minimax" ~ "(min" ~ N[max] * ")"),
  admissible = expression("Admissible" ~ "(" * w[N] == 0.5 * ")"))

make_panel <- function(x, x_pad, label_args) {
  ggplot(x, aes(x = EN_null, y = n_max)) +
    geom_path(color = "#1976D2", linewidth = 1.2, linetype = "dashed", alpha = 0.7) +
    geom_point(aes(color = philosophy, shape = philosophy), size = 5) +
    do.call(ggrepel::geom_label_repel, c(list(
      mapping = aes(label = toupper(substr(philosophy, 1, 3)), color = philosophy),
      size = 5, fontface = "bold", show.legend = FALSE,
      min.segment.length = 0, segment.color = "gray50", seed = 1), label_args)) +
    scale_color_manual(values = philosophy_colors, labels = philosophy_labels,
                       breaks = c("optimal", "minimax", "admissible")) +
    scale_shape_manual(values = philosophy_shapes, labels = philosophy_labels,
                       breaks = c("optimal", "minimax", "admissible")) +
    coord_cartesian(
      xlim = c(min(x$EN_null) - x_pad[1], max(x$EN_null) + x_pad[2]),
      ylim = c(min(x$n_max) - 5, max(x$n_max) + 8)) +
    labs(x = expression(E[0] * "[N]"), y = expression(N[max]),
         color = "Sample-size criterion", shape = "Sample-size criterion") +
    theme_minimal(base_size = 22) +
    theme(
      legend.position = "bottom",
      legend.background = element_rect(fill = "white", color = "gray80", linewidth = 0.3),
      legend.key.size = unit(0.5, "cm"),
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16),
      panel.grid.minor = element_blank()) +
    guides(color = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5),
           shape = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5))
}

p4a <- make_panel(fig[fig$panel == "A", ], c(2, 3),
                  list(box.padding = 0.6, point.padding = 0.4))
p4b <- make_panel(fig[fig$panel == "B", ], c(3, 8),
                  list(box.padding = 0.7, point.padding = 0.5, force = 3, max.overlaps = 20))

g <- ggplotGrob(p4a)
top_legend <- g$grobs[[which(sapply(g$grobs, function(x) x$name) == "guide-box")]]
p4a <- p4a + theme(legend.position = "none") + labs(tag = "A")
p4b <- p4b + theme(legend.position = "none") + labs(tag = "B")
fig4_combined <- (p4a | p4b) / wrap_elements(top_legend) + plot_layout(heights = c(1, .2))

ggsave("figures/fig4_combined.pdf", fig4_combined, width = 14, height = 6)
ggsave("figures/fig4_combined.png", fig4_combined, width = 14, height = 6, dpi = 300)
cat("Saved figures/fig4_combined.pdf and .png from the final designs:\n")
print(fig[, c("panel", "design", "philosophy", "n_max", "EN_null")], row.names = FALSE)
