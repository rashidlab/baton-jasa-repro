# test_e2c_cp_rule.R -- unit tests of the E2c certification rule (e2c_pool_and_classify), desktop, no simulator.
#   Rscript test_e2c_cp_rule.R <pilot root>
root <- commandArgs(TRUE)[1]
Sys.setenv(PILOT_E2C_FREEZE = file.path(root, "e2c", "E2C_FREEZE.md"))
`%||%` <- function(x, y) if (is.null(x)) y else x
CERT_Z <- 1.645
source(file.path(root, "e2c", "R", "e2c_engine.R"))
cn <- data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.8, 0.1), stringsAsFactors = FALSE)
mk <- function(xp, xt, n = 10000, k = 10, err = FALSE) data.frame(power = xp / n, type1 = xt / n, objective = 60, objective_se = 0.1,
  n_rep = n, error_flag = c(err, rep(FALSE, k - 1)))[seq_len(k), ]
nfail <- 0; chk <- function(cond, what) { cat(if (cond) "PASS" else "FAIL", what, "\n"); if (!cond) nfail <<- nfail + 1 }
al <- 0.05 / 160
chk(abs(e2c_freeze()$alpha - al) < 1e-15 && e2c_freeze()$m == 160 && identical(e2c_freeze()$cert_seeds, 940001:940010), "freeze: m 160, alpha 0.05/160, seeds 940001-940010")
r <- e2c_pool_and_classify(mk(8100, 900), cn); chk(r$status == "certified" && r$N == 1e5, "power 0.81 / type I 0.09 at N 100,000 -> certified")
lo <- qbeta(al, 81000, 1e5 - 81000 + 1); chk(abs(r$constraints$cp_bound[1] - lo) < 1e-12, "power bound = qbeta(alpha, x, n - x + 1)")
hi <- qbeta(1 - al, 9001, 1e5 - 9000); chk(abs(r$constraints$cp_bound[2] - hi) < 1e-12, "type I bound = qbeta(1 - alpha, x + 1, n - x)")
r <- e2c_pool_and_classify(mk(8030, 900), cn); chk(r$status == "unresolved", "power 0.803 (point ok, LL < 0.80) -> unresolved")
chk(r$constraints$normal_ok[1] && !r$constraints$cp_ok[1], "power 0.803: the pointwise normal rule would certify, the simultaneous CP rule does not")
r <- e2c_pool_and_classify(mk(8100, 980), cn); chk(r$status == "unresolved", "type I 0.098 (point ok, UL > 0.10) -> unresolved")
r <- e2c_pool_and_classify(mk(7900, 500), cn); chk(r$status == "not certified", "power 0.79 -> not certified")
r <- e2c_pool_and_classify(mk(8100, 900, err = TRUE), cn); chk(r$status == "not certified" && r$n_errored == 1, "an errored seed -> not certified")
x <- mk(8100, 900); x$power[1] <- 0.81005; e <- tryCatch(e2c_pool_and_classify(x, cn), error = function(e) e); chk(inherits(e, "error"), "non-integer count -> error (fail closed)")
# boundary: the smallest power count certified at N 100,000 and the largest type I count
xs <- 80000:81000; ok <- vapply(xs, function(x) qbeta(al, x, 1e5 - x + 1) >= 0.8, TRUE); xp_min <- xs[which(ok)[1]]
xs <- 9000:10000; ok <- vapply(xs, function(x) qbeta(1 - al, x + 1, 1e5 - x) <= 0.1, TRUE); xt_max <- xs[max(which(ok))]
cat(sprintf("composed acceptance at N 100,000: power >= %d/100000 = %.5f, type I <= %d/100000 = %.5f\n", xp_min, xp_min / 1e5, xt_max, xt_max / 1e5))
chk(e2c_pool_and_classify(mk(xp_min, 9000, n = 1e5, k = 1), cn)$status == "certified" && e2c_pool_and_classify(mk(xp_min - 1, 9000, n = 1e5, k = 1), cn)$status == "unresolved", "boundary power count (pooled N 100,000)")
chk(e2c_pool_and_classify(mk(85000, xt_max, n = 1e5, k = 1), cn)$status == "certified" && e2c_pool_and_classify(mk(85000, xt_max + 1, n = 1e5, k = 1), cn)$status == "unresolved", "boundary type I count (pooled N 100,000)")
x <- mk(8100, 900); x$power[1] <- 1.2; e <- tryCatch(e2c_pool_and_classify(x, cn), error = function(e) e); chk(inherits(e, "error"), "rate above 1 -> error (fail closed)")
cat(sprintf("CP RULE TESTS: %d failure(s)\n", nfail)); quit(status = nfail > 0)
