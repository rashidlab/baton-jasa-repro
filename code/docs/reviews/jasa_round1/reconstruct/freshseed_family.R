# Fresh-seed simultaneous verification (JASA round 1, R3.9; PI sixth and seventh rulings).
# Reads the seed-3025-3029 per-seed files for the 10 headline designs, forms pooled
# counts (5 seeds x R = 10,000 = 50,000 per design and scenario), and computes exact
# one-sided Clopper-Pearson limits, pointwise (95%) and Bonferroni-simultaneous at
# family level 0.05 over the m constraints in the family.
# Run from the repo root: Rscript docs/reviews/jasa_round1/reconstruct/freshseed_family.R
d <- "docs/reviews/jasa_round1/reconstruct"
out <- "results/pipeline_v04_nosnap/freshseed_simultaneous_summary.csv"
src <- list(
  list(f = "f6_cohortA_H0_fut_RECONSTRUCTED_2026-10_seeds3025-3029.csv",
       ids = "cohortA_H0_fut", tab = "Table 3"),
  list(f = "f6_cohortA_admissible_minimax_fut_FRESHSEED_2026-10_seeds3025-3029.csv",
       ids = c("cohortA_admissible_fut", "cohortA_minimax_fut"), tab = "Table 3"),
  list(f = "f6_betweenarm_LOCALFROZEN_2026-10_seeds3025-3029.csv",
       ids = c("doublet_triplet_H0_fut", "doublet_triplet_admissible_fut"), tab = "Table 4"),
  list(f = "f6_doublet_triplet_minimax_fut_FRESHSEED_2026-10_seeds3025-3029.csv",
       ids = "doublet_triplet_minimax_fut", tab = "Table 4"),
  list(f = "table5_seamless_CORRECTED_hrmargin_2026-10_seeds3025-3029.csv",
       ids = c("cohortB_hybrid_H0_bidir", "cohortB_hybrid_minimax_bidir",
               "cohortB_hybrid_balanced_bidir", "cohortB_hybrid_H1_bidir"),
       tab = "Web Table H.3"))
R_seed <- 10000L; seeds <- 3025:3029; alpha <- 0.05
type1_max <- 0.10; power_min <- 0.80; t1b_max <- 0.10
cnt <- function(p) {               # per-seed rate -> integer count, fail loudly
  if (any(is.na(p))) stop("NA metric in per-seed file")
  x <- p * R_seed
  if (max(abs(x - round(x))) > 1e-6) stop("per-seed rate is not k / 10000")
  as.integer(round(x))
}
rows <- list()
for (s in src) {
  x <- read.csv(file.path(d, s$f))
  for (id in s$ids) {
    z <- x[x$scenario_id == id, ]
    if (nrow(z) != 5 || !setequal(z$seed, seeds)) stop("seed set wrong for ", id)
    cons <- list(c("type1", "upper", type1_max), c("power", "lower", power_min))
    if (grepl("hybrid", id)) cons <- c(cons, list(c("type1_between", "upper", t1b_max)))
    for (k in cons) {
      n <- 5L * R_seed; xk <- sum(cnt(z[[k[1]]]))
      rows[[length(rows) + 1]] <- data.frame(
        design = id, reported_in = s$tab, constraint = k[1], direction = k[2],
        target = as.numeric(k[3]), seeds = "3025-3029", n_seeds = 5L, R_pooled = n,
        count = xk, estimate = xk / n, source_file = s$f, stringsAsFactors = FALSE)
    }
  }
}
v <- do.call(rbind, rows)
stopifnot(length(unique(v$design)) == 10)
m <- nrow(v)
cp <- function(x, n, a, dir) if (dir == "upper") qbeta(1 - a, x + 1, n - x) else qbeta(a, x, n - x + 1)
v$m_family <- m; v$alpha_family <- alpha
v$cp_pointwise95 <- mapply(cp, v$count, v$R_pooled, alpha, v$direction)
v$cp_simultaneous <- mapply(cp, v$count, v$R_pooled, alpha / m, v$direction)
ok <- function(b, t, dir) ifelse(dir == "upper", b <= t, b >= t)
v$meets_pointwise <- ok(v$cp_pointwise95, v$target, v$direction)
v$meets_simultaneous <- ok(v$cp_simultaneous, v$target, v$direction)
write.csv(v, out, row.names = FALSE)
print(v[, c("design", "constraint", "count", "estimate", "cp_pointwise95", "cp_simultaneous",
            "meets_simultaneous")], digits = 5, row.names = FALSE)
cat("m =", m, " all simultaneous bounds meet target:", all(v$meets_simultaneous), "\n")
