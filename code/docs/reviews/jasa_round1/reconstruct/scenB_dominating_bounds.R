# Scenario B dominating-design verification: pooled counts and simultaneous bounds.
# Usage: Rscript scenB_dominating_bounds.R <combined_per_seed.csv> <summary_out.csv> [--selftest]
# Family: for each of 2 designs, power >= 0.80 and type I <= 0.10 (m = 4). Exact one-sided
# Clopper-Pearson limits from the pooled counts only: pointwise at 0.05 and Bonferroni at 0.05/m.
args <- commandArgs(trailingOnly = TRUE)
R_seed <- 10000L; seeds <- 4025:4029; alpha <- 0.05
designs <- c("doublet_triplet_balanced_fut", "doublet_triplet_admissible_N_fut")
type1_max <- 0.10; power_min <- 0.80
cnt <- function(p) {
  if (any(is.na(p))) stop("NA metric in per-seed file")
  x <- p * R_seed
  if (max(abs(x - round(x))) > 1e-6) stop("per-seed rate is not k / 10000")
  as.integer(round(x))
}
cp <- function(x, n, a, dir) if (dir == "upper") qbeta(1 - a, x + 1, n - x) else qbeta(a, x, n - x + 1)
ok <- function(b, t, dir) ifelse(dir == "upper", b <= t, b >= t)
bounds <- function(x, ids = designs, sd = seeds) {
  rows <- list()
  for (id in ids) {
    z <- x[x$scenario_id == id, ]
    if (nrow(z) != length(sd) || !setequal(z$seed, sd)) stop("seed set wrong for ", id)
    for (k in list(c("type1", "upper", type1_max), c("power", "lower", power_min))) {
      n <- length(sd) * R_seed; xk <- sum(cnt(z[[k[1]]]))
      rows[[length(rows) + 1]] <- data.frame(design = id, constraint = k[1], direction = k[2],
        target = as.numeric(k[3]), seeds = paste0(min(sd), "-", max(sd)), n_seeds = length(sd),
        R_pooled = n, count = xk, estimate = xk / n, mcse = sqrt((xk / n) * (1 - xk / n) / n),
        stringsAsFactors = FALSE)
    }
  }
  v <- do.call(rbind, rows); m <- nrow(v)
  v$m_family <- m; v$alpha_family <- alpha
  v$cp_pointwise95 <- mapply(cp, v$count, v$R_pooled, alpha, v$direction)
  v$cp_simultaneous <- mapply(cp, v$count, v$R_pooled, alpha / m, v$direction)
  v$meets_pointwise <- ok(v$cp_pointwise95, v$target, v$direction)
  v$meets_simultaneous <- ok(v$cp_simultaneous, v$target, v$direction)
  v
}
if ("--selftest" %in% args) {  # fabricated counts, no simulation
  fake <- data.frame(scenario_id = rep(designs, each = 5), seed = rep(seeds, 2),
    power = c(.8033, .8033, .8033, .8033, .8033, .8043, .8043, .8043, .8043, .8043),
    type1 = c(.0903, .0903, .0903, .0903, .0903, .0838, .0838, .0838, .0838, .0838))
  v <- bounds(fake)
  stopifnot(nrow(v) == 4, v$count[v$design == designs[1] & v$constraint == "type1"] == 4515)
  # independent check of one limit: simultaneous upper = qbeta(1 - .0125, 4516, 45485)
  stopifnot(abs(v$cp_simultaneous[1] - qbeta(1 - 0.0125, 4516, 50000 - 4515)) < 1e-12)
  # if the true rates equal the gate values: type I clears 0.10 for both; power clears 0.80 only for admissible_N (balanced, 0.8033, falls just short at alpha/4)
  stopifnot(all(v$meets_simultaneous[v$constraint == "type1"]),
            !v$meets_simultaneous[v$design == designs[1] & v$constraint == "power"],
            v$meets_simultaneous[v$design == designs[2] & v$constraint == "power"])
  print(v[, c("design", "constraint", "count", "estimate", "mcse", "cp_pointwise95", "cp_simultaneous", "meets_simultaneous")], digits = 5)
  fake$power <- 0.8150; stopifnot(all(bounds(fake)$meets_simultaneous))
  bad <- fake; bad$type1[bad$scenario_id == designs[2]] <- 0.0990   # upper bound must exceed 0.10
  bad$power[bad$scenario_id == designs[1]] <- 0.8010                # lower bound must fall below 0.80
  vb <- bounds(bad); stopifnot(!vb$meets_simultaneous[vb$design == designs[2] & vb$constraint == "type1"],
                              !vb$meets_simultaneous[vb$design == designs[1] & vb$constraint == "power"])
  cat("selftest ok\n"); quit(status = 0)
}
if (length(args) < 2) stop("usage: scenB_dominating_bounds.R in.csv out.csv")
x <- read.csv(args[1]); v <- bounds(x)
# theta check: reported total_n, beat, K must equal the stored best design (no silent drift)
st <- list(doublet_triplet_balanced_fut = c(101, 4.61631913082441, 13),
           doublet_triplet_admissible_N_fut = c(98, 10.4794116226281, 15))
for (id in designs) {
  z <- x[x$scenario_id == id, ]
  if (any(z$total_n != st[[id]][1]) || any(abs(z$beat - st[[id]][2]) > 1e-9) || any(z$K != st[[id]][3]))
    stop("design vector echoed by the run differs from the stored best design for ", id)
}
write.csv(v, args[2], row.names = FALSE)
print(v[, c("design", "constraint", "count", "estimate", "mcse", "cp_pointwise95", "cp_simultaneous", "meets_simultaneous")], digits = 5, row.names = FALSE)
for (id in designs) cat(id, ":", if (all(v$meets_simultaneous[v$design == id])) "CERTIFIED (both simultaneous bounds meet targets)" else "NOT CERTIFIED (report as such; no replacement search)", "\n")
cat("m =", nrow(v), "\n")
