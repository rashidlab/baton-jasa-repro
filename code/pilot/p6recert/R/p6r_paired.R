# Paired frozen-vs-P6 comparison for the Option B recertification (PI ruling Section 18).
# For each of the 32 designs: per-seed differences d_s = P6_s - frozen_s (seeds 9001-9005, R = 10,000 each, 19
# workers in both), mean difference and seed-level paired SE sd(d)/sqrt(5), next to the unpaired SE.
# Frozen rows: the run's E2 sim_ledger.csv, purpose "cert", theta matched to the design (PB-sa-1003 from the
# certification recovery root). Read-only. Holdout designs (HOLDB, P-TUNE-B) take their P6 objective from the
# deterministic weight correction (p6r_holdout_objective.R output, required 4th argument).
# Usage: Rscript p6r_paired.R <p6 out dir> <designs.rds> <out.csv> <holdout_objective.csv>
args <- commandArgs(TRUE)
p6dir <- args[1]; dfile <- args[2]; ofile <- args[3]
HO <- read.csv(args[4])
E2 <- "/proj/LAB/USER/e2_ll/results"; REC <- "/proj/LAB/USER/e2_ll/results_certrecovery"
D <- readRDS(dfile)$designs
pn <- c("total_n", "eff", "fut", "ev", "beat", "margin", "hr_margin", "prior_strength", "n_intervals")
met <- c("power", "type1", "objective")
rows <- list()
for (i in seq_len(nrow(D))) {
  id <- sprintf("D%02d", i); run <- D$run_id[i]
  root <- if (run == "PB-sa-1003") REC else E2
  L <- read.csv(file.path(root, run, "sim_ledger.csv"))
  L <- L[L$purpose == "cert" & L$R == 10000 & L$seed %in% 9001:9005, ]
  th <- paste0("theta_", pn)
  hit <- Reduce(`&`, lapply(seq_along(pn), function(k) abs(L[[th[k]]] - D[[pn[k]]][i]) < 1e-9))
  F0 <- L[hit, ]
  if (nrow(F0) != 5 || anyDuplicated(F0$seed)) stop(id, ": expected 5 frozen cert rows, found ", nrow(F0))
  pf <- list.files(file.path(p6dir, id), pattern = "^row_.*\\.rds$", recursive = TRUE, full.names = TRUE)
  P <- do.call(rbind, lapply(pf, function(f) { r <- readRDS(f); data.frame(seed = r$row$seed,
    power = r$res[["power"]], type1 = r$res[["type1"]], objective = r$row$objective) }))
  if (nrow(P) != 5 || anyDuplicated(P$seed)) stop(id, ": expected 5 P6 rows, found ", nrow(P))
  if (grepl("^HOLDB-", run)) {
    h <- HO[HO$design_id == id, ]
    if (nrow(h) != 5 || !setequal(h$seed, P$seed)) stop(id, ": holdout objective correction rows missing")
    P$objective <- h$objective_PTUNEB[match(P$seed, h$seed)]
  }
  M <- merge(F0[, c("seed", met)], P, by = "seed", suffixes = c(".f", ".p"))
  if (nrow(M) != 5) stop(id, ": seed match failed")
  out <- data.frame(design_id = id, run_id = run)
  for (m in met) {
    d <- M[[paste0(m, ".p")]] - M[[paste0(m, ".f")]]
    out[[paste0("d_", m)]] <- mean(d)
    out[[paste0("se_paired_", m)]] <- sd(d) / sqrt(5)
    out[[paste0("se_unpaired_", m)]] <- sqrt(var(M[[paste0(m, ".p")]]) / 5 + var(M[[paste0(m, ".f")]]) / 5)
  }
  rows[[i]] <- out
}
R <- do.call(rbind, rows)
write.csv(R, ofile, row.names = FALSE)
cat("paired rows", nrow(R), "\n")
print(within(R, { for (v in grep("^(d_|se_)", names(R), value = TRUE)) assign(v, signif(get(v), 3)) }), row.names = FALSE)
