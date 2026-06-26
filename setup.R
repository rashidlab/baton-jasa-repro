# One-time environment setup for reproducing the BATON paper results.
#
# Tier 1 (the default `Rscript run_all.R`) reproduces every figure and table
# from the precomputed results and needs ONLY the CRAN packages below -- it does
# NOT need BATON or evolveTrial. Those two companion packages are required only
# for Tier 2/3 (re-running the calibration). This script attempts to install
# them but does NOT fail if it cannot (e.g., no compiler toolchain or a
# restricted network); see the README for a manual install.
#
#   Rscript setup.R
#
repos <- getOption("repos")
if (is.null(repos[["CRAN"]]) || repos[["CRAN"]] %in% c("@CRAN@", "")) {
  repos <- c(CRAN = "https://cloud.r-project.org")
}
options(repos = repos)

if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")

# --- CRAN dependencies (everything in Imports except the two companions) ------
desc <- read.dcf("DESCRIPTION")
imports <- if ("Imports" %in% colnames(desc)) {
  trimws(gsub("\\s*\\(.*\\)", "", strsplit(desc[, "Imports"], ",")[[1]]))
} else character(0)
cran <- setdiff(imports[nzchar(imports)], c("BATON", "evolveTrial"))
need <- cran[!vapply(cran, requireNamespace, logical(1), quietly = TRUE)]
if (length(need)) install.packages(need)

# --- Companion packages (BATON, evolveTrial): Tier 2/3 only, non-fatal --------
# Installed from the sources in the Remotes field of DESCRIPTION.
companions_ok <- tryCatch({
  remotes::install_deps(dependencies = TRUE, upgrade = "never")
  all(vapply(c("BATON", "evolveTrial"), requireNamespace, logical(1), quietly = TRUE))
}, error = function(e) {
  message("  companion install skipped: ", conditionMessage(e)); FALSE
})

if (companions_ok) {
  for (p in c("BATON", "evolveTrial")) {
    message(sprintf("  %-12s %s", p, as.character(utils::packageVersion(p))))
  }
  message("\nSetup complete. Run `Rscript run_all.R` to reproduce results, figures, and tables.")
} else {
  message(
    "\nNOTE: BATON / evolveTrial are not installed, but Tier 1 does not need them.\n",
    "Run `Rscript run_all.R` now to reproduce every result, figure, and table from\n",
    "the precomputed outputs. To run Tier 2/3 (re-calibration), install the two\n",
    "companion packages from the source archives linked in the README, then re-run."
  )
}
