# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# jasa_theme.R
# JASA publication styling constants and theme functions
# For "Constrained Bayesian Optimization for Calibration of Bayesian Adaptive Clinical Trials"

library(ggplot2)

# =============================================================================
# Color Palettes
# =============================================================================

#' JASA-compatible color palette (colorblind-safe)
JASA_COLORS <- list(

primary = "#1f77b4",
  # Blue
  secondary = "#ff7f0e",   # Orange
  tertiary = "#2ca02c",    # Green
  quaternary = "#d62728",  # Red
  purple = "#9467bd",      # Purple
  brown = "#8c564b",       # Brown
  pink = "#e377c2",        # Pink
  gray = "#7f7f7f",        # Gray

  # Semantic colors
  feasible = "#2E7D32",    # Dark green
  infeasible = "#D32F2F",  # Dark red
  constraint = "#9467bd",  # Purple (for constraint boundaries)
  optimal = "#1f77b4",     # Blue
  baseline = "#7f7f7f"     # Gray
)

#' Design philosophy colors
PHILOSOPHY_COLORS <- c(
  "optimal" = "#E41A1C",           # Red - Simon Optimal
  "minimax" = "#377EB8",           # Blue - Simon Minimax
  "alt_optimal" = "#4DAF4A",          # Green - Alternative Optimal
  "fleming" = "#984EA3",           # Purple - Fleming Balanced
  "admissible" = "#FF7F00"         # Orange - Admissible
)

#' Design philosophy labels (for legends)
PHILOSOPHY_LABELS <- c(
  "optimal" = "Simon Optimal",
  "minimax" = "Simon Minimax",
  "alt_optimal" = "Alt-Optimal",
  "fleming" = "Fleming Balanced",
  "admissible" = "Admissible"
)

#' Fidelity level colors (grayscale for print compatibility)
FIDELITY_COLORS <- c(
  low = "#d9d9d9",   # Light gray
  med = "#969696",   # Medium gray
  high = "#252525"   # Dark gray
)

#' Fidelity level labels
FIDELITY_LABELS <- c(
  low = "Low (R=500)",
  med = "Medium (R=2000)",
  high = "High (R=5000)"
)

#' Method comparison colors
METHOD_COLORS <- c(
  "BO" = "#1f77b4",
  "Bayesian Optimization" = "#1f77b4",
  "Grid Search" = "#ff7f0e",
  "Random Search" = "#2ca02c",

  "Heuristic" = "#d62728",
  "Fixed-Sample" = "#7f7f7f",
  "Default" = "#9467bd"
)

# =============================================================================
# Figure Dimensions (JASA specifications)
# =============================================================================

#' JASA figure dimensions (in inches)
JASA_DIMS <- list(
  single_column = list(width = 3.5, height = 3),
  double_column = list(width = 7, height = 5),
  full_page = list(width = 7, height = 9),
  square = list(width = 5, height = 5),
  wide = list(width = 7, height = 4)
)

#' Default resolution for figures
JASA_DPI <- 300

# =============================================================================
# Typography
# =============================================================================

JASA_FONT <- list(
  base_size = 10,
  title_size = 12,
  subtitle_size = 10,
  axis_title_size = 10,
  axis_text_size = 9,
  legend_title_size = 10,
  legend_text_size = 9,
  caption_size = 8
)

# =============================================================================
# Theme Functions
# =============================================================================
#' JASA publication theme for ggplot2
#'
#' @param base_size Base font size (default 10)
#' @param base_family Base font family (default "")
#' @return A ggplot2 theme object
#' @export
theme_jasa <- function(base_size = 10, base_family = "") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      # Title and subtitle
      plot.title = element_text(
        face = "bold",
        size = base_size + 2,
        hjust = 0,
        margin = margin(b = 8)
      ),
      plot.subtitle = element_text(
        size = base_size,
        hjust = 0,
        margin = margin(b = 8)
      ),
      plot.caption = element_text(
        size = base_size - 2,
        hjust = 1,
        color = "gray40"
      ),

      # Axis titles and text
      axis.title = element_text(
        size = base_size,
        face = "bold"
      ),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      axis.text = element_text(size = base_size - 1),

      # Legend
      legend.title = element_text(
        size = base_size,
        face = "bold"
      ),
      legend.text = element_text(size = base_size - 1),
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.margin = margin(t = 8),

      # Panel
      panel.grid.major = element_line(color = "gray90", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "gray70", fill = NA, linewidth = 0.5),

      # Facets
      strip.text = element_text(
        face = "bold",
        size = base_size,
        margin = margin(b = 4, t = 4)
      ),
      strip.background = element_rect(fill = "gray95", color = NA),

      # Plot margins
      plot.margin = margin(10, 10, 10, 10)
    )
}

#' JASA theme variant for presentations (larger text)
#'
#' @param base_size Base font size (default 14)
#' @return A ggplot2 theme object
#' @export
theme_jasa_presentation <- function(base_size = 14) {
  theme_jasa(base_size = base_size) +
    theme(
      legend.position = "right"
    )
}

#' JASA theme variant for supplementary materials
#'
#' @param base_size Base font size (default 9)
#' @return A ggplot2 theme object
#' @export
theme_jasa_supplement <- function(base_size = 9) {
  theme_jasa(base_size = base_size)
}

# =============================================================================
# Scale Functions
# =============================================================================

#' JASA-compatible discrete color scale
#'
#' @param palette Which palette to use: "main", "philosophy", "fidelity", "method"
#' @param ... Additional arguments passed to scale_color_manual
#' @return A ggplot2 scale object
#' @export
scale_color_jasa <- function(palette = "main", ...) {
  pal <- switch(palette,
    "main" = unlist(JASA_COLORS[1:8]),
    "philosophy" = PHILOSOPHY_COLORS,
    "fidelity" = FIDELITY_COLORS,
    "method" = METHOD_COLORS,
    unlist(JASA_COLORS[1:8])
  )
  scale_color_manual(values = pal, ...)
}

#' JASA-compatible discrete fill scale
#'
#' @param palette Which palette to use: "main", "philosophy", "fidelity", "method"
#' @param ... Additional arguments passed to scale_fill_manual
#' @return A ggplot2 scale object
#' @export
scale_fill_jasa <- function(palette = "main", ...) {
  pal <- switch(palette,
    "main" = unlist(JASA_COLORS[1:8]),
    "philosophy" = PHILOSOPHY_COLORS,
    "fidelity" = FIDELITY_COLORS,
    "method" = METHOD_COLORS,
    unlist(JASA_COLORS[1:8])
  )
  scale_fill_manual(values = pal, ...)
}

# =============================================================================
# Helper Functions
# =============================================================================

#' Save a ggplot with JASA-compatible settings
#'
#' @param plot A ggplot object
#' @param filename Output filename (with extension)
#' @param type Figure type: "single", "double", "full", "square", "wide"
#' @param dpi Resolution (default 300)
#' @param ... Additional arguments passed to ggsave
#' @return The filename (invisibly)
#' @export
ggsave_jasa <- function(plot, filename, type = "double", dpi = JASA_DPI, ...) {
  dims <- JASA_DIMS[[paste0(type, "_column")]]
  if (is.null(dims)) dims <- JASA_DIMS[[type]]
  if (is.null(dims)) dims <- JASA_DIMS$double_column

  ggsave(
    filename = filename,
    plot = plot,
    width = dims$width,
    height = dims$height,
    dpi = dpi,
    ...
  )
  invisible(filename)
}

#' Format p-values for tables
#'
#' @param p P-value
#' @param digits Number of digits (default 3)
#' @return Formatted string
#' @export
format_pvalue <- function(p, digits = 3) {
  if (p < 0.001) {
    return("<0.001")
  } else {
    return(sprintf(paste0("%.", digits, "f"), p))
  }
}

#' Format percentages for tables
#'
#' @param x Proportion (0-1)
#' @param digits Number of digits (default 1)
#' @return Formatted string
#' @export
format_pct <- function(x, digits = 1) {
  sprintf(paste0("%.", digits, "f%%"), x * 100)
}

#' Format confidence intervals
#'
#' @param lower Lower bound
#' @param upper Upper bound
#' @param digits Number of digits (default 2)
#' @return Formatted string
#' @export
format_ci <- function(lower, upper, digits = 2) {
  sprintf(paste0("[%.", digits, "f, %.", digits, "f]"), lower, upper)
}

# =============================================================================
# Mathematical Expression Helpers
# =============================================================================

#' Common mathematical expressions for axis labels
MATH_LABELS <- list(
  EN_null = expression(E[0]*"[N]"),
  EN_alt = expression(E[1]*"[N]"),
  EN = expression(E*"[N]"),
  N_max = expression(N[max]),
  power = "Power",
  type1 = "Type I Error",
  PET = "P(Early Termination)",
  p_eff = expression(P[eff]),
  p_fut = expression(P[fut]),
  theta_eff = expression(theta[eff]),
  theta_fut = expression(theta[fut])
)

cat("JASA theme loaded. Use theme_jasa() for publication-quality figures.\n")
