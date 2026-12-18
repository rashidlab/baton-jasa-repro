#!/usr/bin/env Rscript
# create_figS_baton_workflow.R
#
# Supplementary Figure S1, modular architecture of BATON (two panels).
# The artwork is drawn in TikZ: the source of truth is figures/figS_baton_workflow.tex (natural width
# exactly 6.5 in, so it is never scaled). This script is a thin wrapper that compiles that file,
# rasterizes it, and renders a manuscript-scale preview (figure at 6.5 in on a US letter page
# with 1 in margins and the caption below it in 12 pt serif, 150 dpi).
# The previous grid/ragg generator is in git history.
#
# The figure carries no numbers from results, so this script reads no data and runs no simulation.
#
# Requires pdflatex (TinyTeX: standalone, tikz, helvet, array, graphicx) and pdftoppm (poppler).
# Usage, from the repo root: Rscript scripts/create_figS_baton_workflow.R
# Output: figures/figS_baton_workflow.pdf (vector, fonts embedded)
#         figures/figS_baton_workflow.png (300 dpi)
#         figures/figS_baton_workflow_textwidth_preview.png (150 dpi, manuscript scale)

args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("^--file=", "", args[grepl("^--file=", args)])
repo <- if (length(script_path)) normalizePath(file.path(dirname(script_path), "..")) else getwd()
fig_dir <- file.path(repo, "figures")
stem <- "figS_baton_workflow"

for (tool in c("pdflatex", "pdftoppm")) {
  if (!nzchar(Sys.which(tool))) stop(tool, " not found on PATH")
}

run_latex <- function(dir, file) {
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  st <- system2("pdflatex", c("-interaction=nonstopmode", "-halt-on-error", file),
                stdout = FALSE, stderr = FALSE)
  if (st != 0) stop("pdflatex failed on ", file.path(dir, file))
  unlink(paste0(sub("\\.tex$", "", file), c(".aux", ".log")))
}

# 1. Figure: vector PDF and 300 dpi PNG
run_latex(fig_dir, paste0(stem, ".tex"))
pdf_out <- file.path(fig_dir, paste0(stem, ".pdf"))
st <- system2("pdftoppm", c("-png", "-r", "300", "-singlefile", pdf_out, file.path(fig_dir, stem)))
if (st != 0) stop("pdftoppm failed")

# 2. Manuscript-scale preview (two-panel figure and caption as approved by the PI, 2026-12-11)
caption <- paste(
  "Supplementary Figure S1: Modular architecture of BATON. (A) Calibration workflow comprising",
  "constrained Bayesian optimization, candidate selection, and independent statistical",
  "verification. The candidate-selection procedures illustrated are those used in the primary",
  "single-arm and between-arm calibrations. (B) Investigator-supplied evaluator. BATON passes a",
  "candidate design, replication level, and seed to the evaluator, while the investigator",
  "specifies the calibration scenarios and fixed trial parameters. The evaluator runs $R$",
  "independent simulated trials per scenario and aggregates trial-level outcomes into named",
  "estimates returned to BATON, with Monte Carlo variances when available. Within each trial,",
  "data generation, statistical analysis, and adaptive decisions repeat until termination.",
  "These components represent conceptual functions and need not be separate software modules.",
  "The connector indicates that the same evaluator is used throughout the calibration workflow",
  "for a given calibration problem. Different evaluators can be supplied without modifying the",
  "optimization framework. Implementation details, replication counts, and design-specific",
  "calibration procedures are provided in Supplementary Appendices C and E.")
tmp <- tempfile("figS1_preview_")
dir.create(tmp)
file.copy(pdf_out, file.path(tmp, "fig.pdf"))
writeLines(c(
  "\\documentclass[12pt]{article}",
  "\\usepackage[letterpaper, margin=1in]{geometry}",
  "\\usepackage{graphicx}",
  "\\pagestyle{empty}",
  "\\begin{document}",
  "\\noindent\\includegraphics[width=6.5in]{fig.pdf}\\par\\medskip",
  "\\noindent", caption,
  "\\end{document}"), file.path(tmp, "preview.tex"))
run_latex(tmp, "preview.tex")
st <- system2("pdftoppm", c("-png", "-r", "150", "-singlefile", "-f", "1", "-l", "1",
                            file.path(tmp, "preview.pdf"),
                            file.path(fig_dir, paste0(stem, "_textwidth_preview"))))
if (st != 0) stop("pdftoppm failed on preview")
pages <- system2("pdfinfo", file.path(tmp, "preview.pdf"), stdout = TRUE)
if (any(grepl("^Pages:\\s+[2-9]", pages))) warning("preview overflows one letter page")
unlink(tmp, recursive = TRUE)

cat("Wrote", pdf_out, "and the 300 dpi PNG and text-width preview in", fig_dir, "\n")
