# Local check (run in ~/Downloads/atbo-r1-fix with R_LIBS=~/R_libs_frozen/jasa_r1_v040, SLURM_CPUS_PER_TASK=2): frozen fresh-seed code path at R 500, seed 3025, for comparison with the shared university cluster harness frozen mode.
# Frozen fresh-seed code path (atbo-r1-fix e54c5bb1 multiseed_sensitivity.R) at R = 500, 2 workers, seed 3025
suppressPackageStartupMessages({ library(dplyr); library(tibble); library(readr); library(purrr) })
source("R/warmstart_wrappers.R")
ex <- parse("scripts/multiseed_sensitivity.R")
for (e in ex) { txt <- paste(deparse(e), collapse = " ")
  if (grepl("^(theta_names_by_type|load_design|detect_trial_type|build_wrapper) <-", txt)) eval(e, globalenv()) }
base <- "/home/USER/Downloads/adaptive-trial-bo-paper/results/pipeline_v04_nosnap"
for (sid in c("cohortA_H0_fut", "doublet_triplet_admissible_fut")) {
  tt <- detect_trial_type(sid); th <- load_design(sid, file.path(base, if (tt == "single_arm") "cohortB_singlearm" else "cohortB_multiarm"), tt)
  w <- build_wrapper(sid); we <- environment(w); fl <- we$fidelity_levels; fl[["high"]] <- 500
  e <- new.env(parent = we); assign("fidelity_levels", fl, envir = e); environment(w) <- e
  r <- w(th, fidelity = "high", seed = 3025)
  cat(sprintf("%s cached_workers %s: power %.10f type1 %.10f EN_null %.10f EN_alt %.10f PET_fut_null %.10f n_rep %s\n", sid,
    format(we$cached_num_workers), r[["power"]], r[["type1"]], r[["EN_null"]], r[["EN_alt"]], r[["PET_fut_null"]], format(attr(r, "n_rep"))))
}
