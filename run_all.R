#!/usr/bin/env Rscript
# =============================================================================
# run_all.R -- tier orchestrator for the BATON JASA reproduction repo.
#
# Three reproduction tiers, selected by environment variables:
#
#   Tier 1 (DEFAULT):  Reproduce all paper outputs from the PRECOMPUTED result
#                      CSVs. No BATON / evolveTrial / HPC required. Sources the
#                      figure scripts, then renders reproduce.qmd (which writes
#                      tables/*.csv, tables/*.tex and prints inline numbers).
#
#   Tier 2 (QUICK_MODE=1):  Low-fidelity REGENERATION of the calibration results
#                      via the targets pipeline at reduced fidelity. Requires
#                      BATON + evolveTrial. Documented switch; falls back to
#                      Tier 1 if the packages / pipeline are unavailable.
#
#   Tier 3 (FULL=1):   Full-fidelity calibration via the targets pipeline. This
#                      is the multi-hour/HPC production run and is DOCUMENTED
#                      ONLY here -- run_all.R will not launch it automatically.
#
# Usage:
#   Rscript run_all.R                 # Tier 1
#   QUICK_MODE=1 Rscript run_all.R    # Tier 2 (documented; needs BATON)
#   FULL=1 Rscript run_all.R          # Tier 3 (documented only)
# =============================================================================

quick_mode <- Sys.getenv("QUICK_MODE", "0") == "1"
full_mode  <- Sys.getenv("FULL", "0") == "1"

# Always run from the repo root (this script's directory). Under `Rscript`,
# sys.frame(1)$ofile is NULL, so resolve the path from the --file= argument and
# fall back to getwd() (which requires the user to run from the repo root).
.args <- commandArgs(trailingOnly = FALSE)
.file_arg <- sub("^--file=", "", .args[grep("^--file=", .args)])
this_file <- if (length(.file_arg) == 1) tryCatch(normalizePath(.file_arg), error = function(e) NA) else
             tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA)
repo_root <- if (!is.na(this_file)) dirname(this_file) else getwd()
setwd(repo_root)
message("Repo root: ", getwd())

run_tier1 <- function() {
  message("\n===== TIER 1: reproduce from precomputed results =====\n")

  fig_scripts <- c(
    "scripts/create_fig1_fig2_v4_split.R",
    "scripts/create_fig3_v4_convergence.R",
    "scripts/create_fig_combined_convergence_oc.R",
    "scripts/update_manuscript_figures.R",
    "scripts/create_fig5_seamless_design.R"
  )
  for (s in fig_scripts) {
    message("Sourcing figure script: ", s)
    res <- tryCatch({ sys.source(s, envir = new.env(parent = globalenv())); "OK" },
                    error = function(e) paste("ERROR:", conditionMessage(e)))
    message("  -> ", res)
  }

  message("\nRendering reproduce.qmd ...")
  if (Sys.which("quarto") == "") {
    stop("`quarto` was not found on PATH. Install Quarto (>= 1.4) from ",
         "https://quarto.org and ensure it is on PATH, then re-run.")
  }
  status <- system2("quarto", c("render", "reproduce.qmd"))
  if (status != 0) stop("quarto render failed (exit ", status, ")")
  message("\nTier 1 complete. See reproduce.html, tables/, and figures/.")
}

run_tier2 <- function() {
  message("\n===== TIER 2: low-fidelity regeneration (QUICK_MODE=1) =====\n")
  message("Tier 2 re-runs the calibration via the targets pipeline at REDUCED")
  message("fidelity (QUICK_MODE=1). This requires the BATON and evolveTrial")
  message("packages and may take tens of minutes to a few hours locally.\n")

  have_pkgs <- requireNamespace("targets", quietly = TRUE) &&
               requireNamespace("BATON", quietly = TRUE) &&
               requireNamespace("evolveTrial", quietly = TRUE)
  if (!have_pkgs) {
    message("BATON / evolveTrial / targets not installed -- cannot regenerate.")
    message("Falling back to Tier 1 (precomputed results).")
    return(run_tier1())
  }

  Sys.setenv(QUICK_MODE = "1")
  # Force local (sequential/crew-local) execution. _targets.R defaults to the
  # Slurm controller; without TAR_LOCAL a laptop user (Tier 2 is billed
  # "laptop-only") would be routed onto the HPC path.
  Sys.setenv(TAR_LOCAL = "1")
  message("QUICK_MODE + TAR_LOCAL set. Invoking targets::tar_make() locally at reduced fidelity ...")
  targets::tar_make()
  message("\nTier 2 regeneration complete. Now rendering the notebook on the")
  message("regenerated results:")
  run_tier1()
}

run_tier3_doc <- function() {
  message("\n===== TIER 3: full production calibration (FULL=1) =====\n")
  message("Tier 3 is the FULL-fidelity calibration campaign. It is intentionally")
  message("NOT executed by run_all.R because it is a multi-hour, HPC-scale job.")
  message("To run it yourself (requires BATON + evolveTrial + adequate compute):")
  message("")
  message("    Rscript -e 'targets::tar_make()'")
  message("")
  message("or, on Longleaf via the project Makefile in the source repo:")
  message("")
  message("    make calibrate")
  message("")
  message("Full-fidelity replications come from globals.yml (fidelity$levels).")
  message("After the pipeline completes, re-run Tier 1 to rebuild tables/figures:")
  message("")
  message("    Rscript run_all.R")
  message("")
  message("No calibration was launched.")
}

if (full_mode) {
  run_tier3_doc()
} else if (quick_mode) {
  run_tier2()
} else {
  run_tier1()
}
