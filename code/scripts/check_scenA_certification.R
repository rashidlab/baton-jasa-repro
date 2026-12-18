#!/usr/bin/env Rscript
# check_scenA_certification.R -- recompute the certification status of every run of the Scenario A optimizer
# comparison (main-text Section 4.3, Supplementary Appendices D.1, D.6.1, D.6.2 and D.7) from the pooled certification counts,
# and check the loss summaries the paper reports. Runs no simulation.
#
#   Rscript scripts/check_scenA_certification.R [results dir, default results/comparators] [output csv]
#
# Inputs: scenA_F7d_summary.csv (PSO, GA, SA, random search; 123 search evaluations), scenA_F7_baton_summary.csv
# (BATON), scenA_F7c_first_pass_record.csv (the first comparator runs at 111 evaluations, not reported).
# The stored `status` column is the pointwise rule of pilot/R/certify.R and is used only as a cross-check:
# every status below is recomputed from counts = stored estimate x pooled replicates.
#
# Two rules, same counts:
#   pointwise     one-sided 95% normal bound per statement (estimate -/+ 1.645 SE), fixed before the runs
#   simultaneous  exact one-sided Clopper-Pearson limits at level 0.05/m, m = 2 statements x designs
# Status under the simultaneous limits: certified (both limits meet the targets), unresolved (both point
# estimates meet the targets, a limit does not), not certified (a point estimate misses its target).
# Family sizes: 50 = the 25 reported runs; 92 = these plus the 20 first-pass runs and one further BATON design
# certified at seed 1004 under another selection policy; 160 = the divisor of the Scenario B comparison.

args <- commandArgs(trailingOnly = TRUE)
dir <- if (length(args) >= 1) args[1] else "results/comparators"
out <- if (length(args) >= 2) args[2] else NA_character_
POWER_MIN <- 0.80; TYPE1_MAX <- 0.10; ALPHA <- 0.05; Z <- 1.645
rd <- function(f) read.csv(file.path(dir, f), stringsAsFactors = FALSE)
cmp <- rd("scenA_F7d_summary.csv"); bat <- rd("scenA_F7_baton_summary.csv")
first <- rd("scenA_F7c_first_pass_record.csv")
keep <- c("run_id", "method", "seed", "n_evals", "loss", "power", "type1", "status", "cert_N")
d <- rbind(bat[keep], cmp[keep])
stopifnot(nrow(d) == 25, !anyDuplicated(d$run_id), all(table(d$method) == 5), all(d$cert_N == 50000))

# Integer counts
kp <- d$power * d$cert_N; kt <- d$type1 * d$cert_N
stopifnot(max(abs(kp - round(kp)), abs(kt - round(kt))) < 1e-6)
d$k_power <- as.integer(round(kp)); d$k_type1 <- as.integer(round(kt))

# Pointwise rule
se <- function(p, n) sqrt(p * (1 - p) / n)
d$pw_lower_power <- d$power - Z * se(d$power, d$cert_N)
d$pw_upper_type1 <- d$type1 + Z * se(d$type1, d$cert_N)
d$status_pointwise <- ifelse(d$pw_lower_power >= POWER_MIN & d$pw_upper_type1 <= TYPE1_MAX, "certified", "not certified")

# Simultaneous exact limits, computed two ways (beta quantiles and binom.test) and required to agree
sim <- function(m) {
  lo <- qbeta(ALPHA / m, d$k_power, d$cert_N - d$k_power + 1)
  hi <- qbeta(1 - ALPHA / m, d$k_type1 + 1, d$cert_N - d$k_type1)
  lo2 <- mapply(function(k, n) binom.test(k, n, alternative = "greater", conf.level = 1 - ALPHA / m)$conf.int[1],
                d$k_power, d$cert_N)
  hi2 <- mapply(function(k, n) binom.test(k, n, alternative = "less", conf.level = 1 - ALPHA / m)$conf.int[2],
                d$k_type1, d$cert_N)
  stopifnot(max(abs(lo - lo2)) < 1e-9, max(abs(hi - hi2)) < 1e-9)
  st <- ifelse(lo >= POWER_MIN & hi <= TYPE1_MAX, "certified",
               ifelse(d$power >= POWER_MIN & d$type1 <= TYPE1_MAX, "unresolved", "not certified"))
  list(lo = lo, hi = hi, status = st)
}
n_first <- nrow(first); n_extra_baton <- 1L
fam <- c(reported = 2L * nrow(d), with_first_pass = 2L * (nrow(d) + n_first + n_extra_baton), scenario_B = 160L)
stopifnot(identical(unname(fam), c(50L, 92L, 160L)))
for (nm in names(fam)) {
  s <- sim(fam[[nm]])
  d[[paste0("lower_power_m", fam[[nm]])]] <- s$lo
  d[[paste0("upper_type1_m", fam[[nm]])]] <- s$hi
  d[[paste0("status_m", fam[[nm]])]] <- s$status
}

ok <- TRUE
chk <- function(label, cond) { cat(sprintf("%-4s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", label)); if (!isTRUE(cond)) ok <<- FALSE }
un <- d[d$status_m50 != "certified", ]
mean_by <- function(col) sapply(c("baton", "pso", "ga", "random", "sa"),
                                function(m) mean(d$loss[d$method == m & d[[col]] == "certified"]))
best_by <- function(col) sapply(c("baton", "sa"), function(m) min(d$loss[d$method == m & d[[col]] == "certified"]))
ms <- mean_by("status_m50"); mp <- mean_by("status_pointwise")

chk("stored status column equals the recomputed pointwise status", all(d$status == d$status_pointwise))
chk("pointwise rule: 25 of 25 runs pass", all(d$status_pointwise == "certified"))
chk("simultaneous limits, family of 50: 24 of 25 runs certified", sum(d$status_m50 == "certified") == 24)
chk("the one other run is SA seed 1001, unresolved (not a constraint violation)",
    nrow(un) == 1 && un$run_id == "PSA-sa-1001" && un$status_m50 == "unresolved")
chk("that run: 40,199 of 50,000 efficacy declarations, loss 9.76, lowest loss of the comparison",
    nrow(un) == 1 && un$k_power == 40199L && sprintf("%.2f", un$loss) == "9.76" && un$loss == min(d$loss))
chk("its limits: pointwise 0.8011, simultaneous 0.7984 (m = 50), 0.7981 (m = 92), 0.7978 (m = 160)",
    nrow(un) == 1 && identical(sprintf("%.4f", c(un$pw_lower_power, un$lower_power_m50, un$lower_power_m92, un$lower_power_m160)),
                               c("0.8011", "0.7984", "0.7981", "0.7978")))
chk("statuses identical at families of 50, 92 and 160", identical(d$status_m50, d$status_m92) && identical(d$status_m50, d$status_m160))
chk("certified runs: BATON, PSO, GA, random search 5 of 5, SA 4 of 5",
    identical(as.integer(table(factor(d$method[d$status_m50 == "certified"], c("baton", "pso", "ga", "random", "sa")))), c(5L, 5L, 5L, 5L, 4L)))
chk("mean certified loss 11.16 (BATON), 14.09 (PSO), 17.20 (GA), 16.77 (random search), 13.06 (SA)",
    identical(sprintf("%.2f", ms), c("11.16", "14.09", "17.20", "16.77", "13.06")))
chk("SA mean over its five runs under the pointwise rule 12.40", sprintf("%.2f", mp[["sa"]]) == "12.40")
chk("BATON has the lowest mean under either rule", names(which.min(ms)) == "baton" && names(which.min(mp)) == "baton")
chk("best certified loss: SA 10.52, BATON 10.76", identical(sprintf("%.2f", best_by("status_m50")), c("10.76", "10.52")))
chk("BATON worst certified loss 11.74, random search best certified loss 13.60",
    sprintf("%.2f", max(d$loss[d$method == "baton"])) == "11.74" &&
      sprintf("%.2f", min(d$loss[d$method == "random" & d$status_m50 == "certified"])) == "13.60")
chk("comparator budget 123 = BATON's largest search count",
    length(unique(cmp$n_evals)) == 1 && unique(cmp$n_evals) == 123 && max(bat$n_evals) == 123)
# First pass (recorded estimates are rounded to four decimals, so only its recorded pointwise result is checked)
fl <- first$power - Z * se(first$power, first$cert_N); fh <- first$type1 + Z * se(first$type1, first$cert_N)
chk("first pass: 20 runs at 111 evaluations, all meeting the pointwise rule",
    n_first == 20 && all(first$n_evals == 111) && all(first$status_pointwise == "certified") &&
      all(fl >= POWER_MIN & fh <= TYPE1_MAX))

if (!is.na(out)) write.csv(d, out, row.names = FALSE)
cat(if (ok) "\nSCENARIO A CERTIFICATION CHECK PASSED\n" else "\nSCENARIO A CERTIFICATION CHECK FAILED\n")
quit(status = if (ok) 0 else 1)
