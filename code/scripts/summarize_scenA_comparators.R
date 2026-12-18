#!/usr/bin/env Rscript
# Scenario A (problem P-SA) optimizer comparison: one row per run, from the run ledgers.
#
# Inputs (read-only; copies of the shared university cluster outputs, see results/comparators/README.md):
#   arg 1: directory of the comparator runs, family F7d (123 search evaluations per run),
#          PSA-<method>-<seed>/{sim_ledger.csv, charge_ledger.csv}, methods pso, ga, sa, random,
#          seeds 1001-1005 (the shared university cluster /proj/LAB/USER/rerun093/out/b040_e58/F7d/)
#   arg 2: directory of the BATON 0.4.0 runs, family F7, same engine and seeds
#          (the shared university cluster /proj/LAB/USER/rerun093/out/b040_e58/F7/)
#   arg 3: output directory (default results/comparators)
# Outputs: scenA_F7d_summary.csv (comparators) and scenA_F7_baton_summary.csv (BATON).
#
# Design columns: N_max (theta_total_n), e_min (theta_ev), K (theta_n_intervals), dt = look interval
# Delta t in months (theta_beat), as in main-text Table 1.
# Selected design per run: the design certified under the primary selection policy P1-k10 (top-10
# re-screen at R = 10,000), identified by the cert sim_rows of that policy in charge_ledger.csv. One
# BATON run (seed 1004) certified two designs under different policies; only the P1-k10 one is kept.
# Certification: the rule of pilot/R/certify.R (pool_and_classify; pooled over seeds 9001-9005,
# R = 10,000 each, one-sided 95% normal bounds against power >= 0.80 and type I <= 0.10).
# Search-feasible draws use the stored P-SA search constraints asserted in pilot/R/problems.R
# (power >= 0.8115, type I <= 0.0885). Engine: evolveTrial 58a4850 (arm b040_e58).
# Base R only.

args <- commandArgs(TRUE)
scratch <- "/tmp/claude-1000/-home-USER-Downloads-adaptive-trial-bo-paper/561b2ea9-798e-4467-8a02-748faa2ad834/scratchpad"
dir_cmp <- if (length(args) >= 1) args[1] else file.path(scratch, "scenA_results_123")
dir_bat <- if (length(args) >= 2) args[2] else file.path(scratch, "scenA_baton_F7")
dir_out <- if (length(args) >= 3) args[3] else "results/comparators"
stopifnot(dir.exists(dir_cmp), dir.exists(dir_bat))
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

source("pilot/R/certify.R")
cons_nominal <- data.frame(metric = c("power", "type1"), dir = c(">=", "<="), bound = c(0.80, 0.10),
                           stringsAsFactors = FALSE)
cons_search <- c(power = 0.8115, type1 = 0.0885)
policy <- "P1-k10"
seeds <- 1001:1005

summarize_run <- function(d, family) {
  sl <- read.csv(file.path(d, "sim_ledger.csv"), stringsAsFactors = FALSE)
  cl <- read.csv(file.path(d, "charge_ledger.csv"), stringsAsFactors = FALSE)
  run_id <- basename(d)
  stopifnot(length(unique(sl$run_id)) == 1, unique(sl$run_id) == run_id,
            !any(sl$error_flag %in% TRUE))
  cp <- cl[cl$policy == policy, ]
  rows <- as.integer(strsplit(cp$sim_rows[cp$item == "cert"], ";")[[1]])
  stopifnot(length(rows) == 5)
  ce <- sl[match(rows, sl$row_id), ]
  stopifnot(all(ce$purpose == "cert"), setequal(ce$seed, 9001:9005), all(ce$R == 10000),
            nrow(unique(ce[, grep("^theta_", names(ce))])) == 1)
  res <- pool_and_classify(ce, cons_nominal)
  pw <- res$constraints$estimate[res$constraints$metric == "power"]
  t1 <- res$constraints$estimate[res$constraints$metric == "type1"]
  sr <- sl[sl$purpose == "search", ]
  feas <- sr$power >= cons_search[["power"]] & sr$type1 <= cons_search[["type1"]]
  tun <- cp$replicates[cp$item == "tuning_offset"]
  stopifnot(length(tun) == 1)
  # Target-problem spend under the selection policy: the P1-k10 cumulative cost in charge_ledger.csv,
  # net of the tuning offset (sim_ledger.csv also holds rows charged only to other policies)
  spend <- cp$cum_cost[nrow(cp)] - tun
  stopifnot(spend == sum(cp$replicates[cp$item != "tuning_offset"]))
  data.frame(run_id = run_id, method = sl$method[1], seed = sl$search_seed[1], family = family,
             engine = "58a4850", policy = policy, n_evals = nrow(sr),
             N_max = ce$theta_total_n[1], e_min = ce$theta_ev[1], K = ce$theta_n_intervals[1],
             dt = ce$theta_beat[1],
             loss = res$objective, loss_mcse = res$objective_se, power = pw, type1 = t1,
             status = res$status, cert_N = res$N,
             target_spend = spend, tuning_offset = tun,
             n_search_feasible = sum(feas), min_search_loss = min(sr$objective),
             min_search_feasible_loss = if (any(feas)) min(sr$objective[feas]) else NA_real_,
             stringsAsFactors = FALSE)
}

cmp_dirs <- file.path(dir_cmp, as.vector(outer(paste0("PSA-", c("pso", "ga", "sa", "random"), "-"), seeds, paste0)))
bat_dirs <- file.path(dir_bat, paste0("PSA-baton-", seeds))
stopifnot(all(dir.exists(cmp_dirs)), all(dir.exists(bat_dirs)))
cmp <- do.call(rbind, lapply(cmp_dirs, summarize_run, family = "F7d"))
bat <- do.call(rbind, lapply(bat_dirs, summarize_run, family = "F7"))
cmp <- cmp[order(match(cmp$method, c("pso", "ga", "sa", "random")), cmp$seed), ]

# Checks against the run record (SCENA_COMPARATORS_2026-11-01.md, second pass)
stopifnot(nrow(cmp) == 20, all(cmp$n_evals == 123), all(cmp$target_spend == 519000),
          all(table(cmp$method) == 5), nrow(bat) == 5,
          max(bat$n_evals) == unique(cmp$n_evals),
          all(abs(round(bat$loss, 2) - c(10.76, 11.74, 11.08, 11.05, 11.19)) < 1e-9),
          all(bat$tuning_offset == 0),
          all(tapply(cmp$tuning_offset, cmp$method, function(x) length(unique(x))) == 1))

write.csv(cmp, file.path(dir_out, "scenA_F7d_summary.csv"), row.names = FALSE)
write.csv(bat, file.path(dir_out, "scenA_F7_baton_summary.csv"), row.names = FALSE)
cat("wrote", file.path(dir_out, c("scenA_F7d_summary.csv", "scenA_F7_baton_summary.csv")), sep = "\n")
