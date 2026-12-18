# install_cran.R -- CRAN dependencies of BATON v0.4.0, evolveTrial (7565a17 / 422eb40) and the F0 code path, from the
# Posit Package Manager snapshot of 2026-02-06 (the shared university cluster library's CRAN packages were built 2026-02-05/07).
# Packages whose compiled code enters the simulator or the GP surrogate are built from source with the image's
# GCC 12.2.0 (as on the shared university cluster); the rest are snapshot binaries for bookworm. Fails if any recorded the shared university cluster version
# differs.
SNAP <- "2026-02-06"
bin <- sprintf("https://packagemanager.posit.co/cran/__linux__/bookworm/%s", SNAP)
src <- sprintf("https://packagemanager.posit.co/cran/%s", SNAP)
options(HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])),
        Ncpus = parallel::detectCores())
lib <- .Library.site[1]; if (is.na(lib) || !nzchar(lib)) lib <- file.path(R.home(), "site-library")
dir.create(lib, showWarnings = FALSE, recursive = TRUE)
need <- c("tidyverse", "DiceKriging", "lhs", "randtoolbox", "hetGP", "data.table", "yaml", "Rcpp", "RcppArmadillo",
          "progress", "magrittr", "tidyselect", "ggplot2", "dplyr", "purrr", "tibble", "tidyr", "rlang")
install.packages(need, lib = lib, repos = bin, dependencies = c("Depends", "Imports", "LinkingTo"))
from_source <- c("Rcpp", "RcppArmadillo", "data.table", "DiceKriging", "hetGP", "lhs", "rngWELL", "randtoolbox")
install.packages(from_source, lib = lib, repos = src, type = "source")
want <- c(DiceKriging = "1.6.1", hetGP = "1.1.8", lhs = "1.2.0", randtoolbox = "2.0.5", dplyr = "1.2.0", tibble = "3.3.1",
          Rcpp = "1.1.1", RcppArmadillo = "15.2.3.1", data.table = "1.18.2.1", yaml = "2.3.12")
got <- vapply(names(want), function(p) as.character(packageVersion(p, lib.loc = lib)), "")
bad <- got != want
print(data.frame(package = names(want), cluster = want, image = got, row.names = NULL))
if (any(bad)) stop("version mismatch vs the shared university cluster: ", paste(names(want)[bad], collapse = ", "))
miss <- setdiff(c(need, from_source), rownames(installed.packages(lib.loc = lib)))
if (length(miss)) stop("not installed: ", paste(miss, collapse = ", "))
