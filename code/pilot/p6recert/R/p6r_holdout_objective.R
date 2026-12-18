# Holdout objective correction (coordinator, 2026-10-20). The recert driver built pilot_problem("P-B") for all 32
# designs, but HOLDB-*-8001 (D29-D32) were searched and certified on P-TUNE-B. The two F0 scenario rows differ only
# in w_N (0.5 vs 0) and labels; bounds and nominal constraints are asserted identical by make_b_problem, so the
# simulated trials, power, type I, EN and the P6 status are unaffected. This script recomputes only the objective,
# deterministically through the F0 objective block with the P-TUNE-B wrapper's weights. No simulation.
# Check first: the same path with P-B weights must reproduce every stored P-B row objective.
# Usage: Rscript p6r_holdout_objective.R <p6 out dir> <designs.rds> <out.csv>
args <- commandArgs(TRUE); p6dir <- args[1]; dfile <- args[2]; ofile <- args[3]
for (f in c("evaluator.R", "problems.R", "certify.R")) source(file.path(Sys.getenv("PILOT_ROOT"), "R", f))
pb <- pilot_problem("P-B", 1L); pt <- pilot_problem("P-TUNE-B", 1L)
stopifnot(isTRUE(all.equal(pb$bounds, pt$bounds)), isTRUE(all.equal(pb$constraints_nominal, pt$constraints_nominal)))
cat("weights P-B w_N", environment(pb$wrapper)$w_N, " P-TUNE-B w_N", environment(pt$wrapper)$w_N, "\n")
D <- readRDS(dfile)$designs
E2 <- "/proj/LAB/USER/e2_ll/results"
out <- list(); maxdev <- 0
for (i in seq_len(nrow(D))) {
  if (!grepl("^HOLDB-", D$run_id[i])) next
  id <- sprintf("D%02d", i)
  pf <- list.files(file.path(p6dir, id), pattern = "^row_.*\\.rds$", recursive = TRUE, full.names = TRUE)
  if (length(pf) != 5) stop(id, ": expected 5 rows")
  L <- read.csv(file.path(E2, D$run_id[i], "sim_ledger.csv")); L <- L[L$purpose == "cert" & L$R == 10000, ]
  for (f in pf) {
    r <- readRDS(f); th <- r$theta; en0 <- r$res[["EN_null"]]; en1 <- r$res[["EN_alt"]]
    ob_pb <- f0_objective(f0_theta_with_weights(pb$wrapper, th), en0, en1)[["weighted_EN_N"]]
    maxdev <- max(maxdev, abs(ob_pb - r$row$objective))
    ob_pt <- f0_objective(f0_theta_with_weights(pt$wrapper, th), en0, en1)[["weighted_EN_N"]]
    fz <- L$objective[L$seed == r$row$seed & abs(L$theta_total_n - th$total_n) < 1e-9 & abs(L$theta_beat - th$beat) < 1e-9]
    if (length(fz) != 1) stop(id, " seed ", r$row$seed, ": frozen row not found exactly once")
    out[[length(out) + 1]] <- data.frame(design_id = id, run_id = D$run_id[i], seed = r$row$seed,
      objective_PB_stored = r$row$objective, objective_PB_recomputed = ob_pb, objective_PTUNEB = ob_pt,
      frozen_objective_PTUNEB = fz, d = ob_pt - fz)
  }
}
R <- do.call(rbind, out)
if (maxdev > 1e-8) stop("P-B recomputation does not reproduce stored objectives (max dev ", maxdev, ")")
cat("P-B recomputation reproduces all stored row objectives (max abs dev ", signif(maxdev, 3), ")\n", sep = "")
write.csv(R, ofile, row.names = FALSE)
A <- do.call(rbind, lapply(split(R, R$design_id), function(x) data.frame(design_id = x$design_id[1], run_id = x$run_id[1],
  p6_objective = mean(x$objective_PTUNEB), frozen_objective = mean(x$frozen_objective_PTUNEB),
  d_objective = mean(x$d), se_paired = sd(x$d) / sqrt(nrow(x)))))
print(A, row.names = FALSE, digits = 5)
