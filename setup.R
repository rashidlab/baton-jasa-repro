# One-time environment setup for reproducing the BATON paper results.
#
# Installs the two pinned local packages (BATON, evolveTrial) from their tagged
# rashidlab releases via the Remotes field in DESCRIPTION, plus all CRAN
# dependencies. Requires R (>= 4.2) and the 'remotes' package.
#
#   Rscript setup.R
#
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes", repos = "https://cloud.r-project.org")
}
remotes::install_deps(dependencies = TRUE, upgrade = "never")

# Sanity check that the two key packages loaded.
for (pkg in c("BATON", "evolveTrial")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' failed to install; check the Remotes tag in DESCRIPTION.", pkg))
  }
  message(sprintf("  %-12s %s", pkg, as.character(utils::packageVersion(pkg))))
}
message("\nSetup complete. Run `Rscript run_all.R` to reproduce results, figures, and tables.")
