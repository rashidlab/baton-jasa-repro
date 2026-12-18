# p6rep_protocol.R -- P6 protocol for the 10 reported designs (p6-reported-designs-prelaunch-2026-10-20.md Section 3.2).
# Reuses the E2 recert protocol unchanged (p6r_protocol.R, sourced read-only from harness_p6recert, md5 recorded per
# row) and overrides one helper: p6r_hypothesis(), which in E2 recognised only the two-arm (between-arm) null as
# equal true medians. Single-arm designs (Scenario A) simulate one arm against a historical median; their null is
# weibull_median_true_arms == null_median_arms (F0 create_singlearm_scenarios). The two-arm branch is the E2 code.
# The override is looked up by name at call time from the global environment by the E2 interim_check wrapper, and
# FORK workers inherit it.
source(file.path(Sys.getenv("P6R_E2_HARNESS"), "R", "p6r_protocol.R"))

p6r_hypothesis <- function(fr) {
  m <- tryCatch(get("weibull_median_true_arms", envir = fr, inherits = TRUE), error = function(e) NULL)
  if (is.null(m)) return("unknown")
  if (length(m) == 2L) return(if (isTRUE(all.equal(unname(m[1]), unname(m[2])))) "null" else "alt")
  if (length(m) == 1L) {
    h <- tryCatch(get("null_median_arms", envir = fr, inherits = TRUE), error = function(e) NULL)
    if (is.null(h) || length(h) != 1L) return("unknown")
    return(if (isTRUE(all.equal(unname(m[1]), unname(h[1])))) "null" else "alt")
  }
  "unknown"
}
