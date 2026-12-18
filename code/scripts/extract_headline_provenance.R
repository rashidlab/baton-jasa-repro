#!/usr/bin/env Rscript
# Extract calibration provenance for the main-text headline designs (Tables 3-5)
# from the stored BATON run objects (gitignored *_warmstart_result.rds) into one
# tracked CSV read by both manuscript documents.
# Usage: Rscript scripts/extract_headline_provenance.R   (run from repo root)
# Output: results/pipeline_v04_nosnap/headline_provenance.csv
# Field definitions: docs/reviews/jasa_round1/gate1-fidelity-diagnosis.md Section 7;
# runtimes (rt_*_min) are BATON stage timers in summary_df; cpus/mem_gb are the
# Slurm allocation read from the headline submit scripts (batch 2, 2026-10-17).

base <- "results/pipeline_v04_nosnap"
globals <- yaml::read_yaml("globals.yml")
fidelity_low <- globals$fidelity$levels$low
fidelity_med <- globals$fidelity$levels$med
fidelity_high <- globals$fidelity$levels$high

runs <- c(
  file.path("cohortB_singlearm", paste0("cohortA_", c("H0", "admissible", "minimax"), "_fut")),
  file.path("cohortB_multiarm", paste0("doublet_triplet_", c("H0", "admissible", "minimax"), "_fut")),
  file.path("cohortB_hybrid", paste0("cohortB_hybrid_", c("H0", "minimax", "balanced", "H1"), "_bidir")))

stage_rt <- function(sdf, pattern) {
  v <- sdf$runtime_min[grepl(pattern, sdf$stage)]
  if (length(v) != 1) stop("summary_df stage not unique: ", pattern)
  as.numeric(v)
}

# Slurm allocation for the headline runs. The three submit scripts launched the
# Table 5 seamless runs (pipeline_v04, May 2026), the no-snap runs and the
# cross-philosophy warm-start re-runs (June 2026); stop if they disagree.
slurm_scripts <- file.path("scripts/cluster", c("submit_v04_production.sh",
  "submit_recal_nosnap.sh", "submit_cross_phil_warmstart_nosnap.sh"))
sb <- lapply(slurm_scripts, readLines)
sb_val <- function(key) unique(unlist(lapply(sb, function(l)
  sub(paste0("^#SBATCH --", key, "="), "", grep(paste0("^#SBATCH --", key, "="), l, value = TRUE)))))
hw <- list(cpus = as.integer(sb_val("cpus-per-task")), mem_gb = as.integer(sub("G$", "", sb_val("mem"))))
if (length(hw$cpus) != 1 || length(hw$mem_gb) != 1 || anyNA(unlist(hw)))
  stop("Slurm allocations differ across headline submit scripts")

prov <- do.call(rbind, lapply(runs, function(r) {
  f <- file.path(base, r, paste0(basename(r), "_warmstart_result.rds"))
  if (!file.exists(f)) stop("Missing run object: ", f)
  x <- readRDS(f)
  h <- x$history_combined
  cons <- x$fit_stage1$constraints
  n_gate <- nrow(x$diagnostics$validation$validation_history)
  data.frame(
    run = basename(r), group = dirname(r),
    n_lhs = sum(h$iter == 0),                              # Latin-hypercube initial design
    n_gate = n_gate,                                       # validation-gate re-simulations at R_high
    n_donor = sum(h$n_rep == fidelity_high) - n_gate,      # seed designs evaluated at R_high
    n_search = sum(h$n_rep == fidelity_low),               # search evaluations at R_low
    n_med = sum(h$n_rep == fidelity_med),                  # evaluations at R_med (expected 0)
    n_total = nrow(h),
    budget = x$fit_stage1$policies$budget,
    exit = x$early_exit_reason,
    buffer = attr(cons, "buffer_value"),
    t1b_search = if ("type1_between" %in% names(cons)) as.numeric(cons$type1_between[2]) else NA_real_,
    # Wall-clock minutes per phase, from the run object's summary_df (BATON stage timers)
    rt_search_min = stage_rt(x$summary_df, "^Stage 1"),
    rt_gate_min = stage_rt(x$summary_df, "^Validation$"),
    rt_total_min = stage_rt(x$summary_df, "^TOTAL$"),
    cpus = hw$cpus, mem_gb = hw$mem_gb,
    stringsAsFactors = FALSE)
}))

out <- file.path(base, "headline_provenance.csv")
write.csv(prov, out, row.names = FALSE)
cat("Wrote", out, "(", nrow(prov), "rows )\n")

# Replaced between-arm Admissible candidate (first choice, seed 2028; failed
# five-seed verification, batch 5): stored stage timer, in a separate tracked CSV
# so the 10-row headline table keeps its shape.
rep_f <- "results/scenarioB_variance/doublet_triplet_admissible_fut__seed2028/doublet_triplet_admissible_fut__seed2028_summary.csv"
if (!file.exists(rep_f)) stop("Missing replaced-candidate summary: ", rep_f)
rep_sdf <- read.csv(rep_f, stringsAsFactors = FALSE)
rep_out <- file.path(base, "replaced_candidate_provenance.csv")
write.csv(data.frame(run = "doublet_triplet_admissible_fut__seed2028",
                     rt_total_min = stage_rt(rep_sdf, "^TOTAL$")), rep_out, row.names = FALSE)
cat("Wrote", rep_out, "\n")
