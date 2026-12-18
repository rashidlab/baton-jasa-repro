#!/usr/bin/env Rscript
# Production runner for BATON v0.4.0 — calibrate-then-verify pipeline
# applied across all production scenarios.
#
# Phase 1 (per scenario): run the existing 3-stage warmstart calibration via
#   run_warmstart_scenarios.R to produce a calibrated design.
# Phase 2 (per scenario): multi-seed verify the calibrated design at 5 seeds
#   x R = 10,000 each at high fidelity. Flag MULTI_SEED_PASS / MULTI_SEED_FAIL.
# Phase 3 (per scenario, on FAIL): if Phase 2 fails, recalibrate with cross-
#   philosophy warmstart from a sibling philosophy's design (e.g., recalibrate
#   Optimal warmstarted from Fleming's design).
# Phase 4 (aggregation): build a single v04_verdict.csv documenting per-scenario
#   adopted designs + verdicts + provenance.
#
# This wrapper does not require modifying run_three_stage_warmstart() or any
# existing scripts. It composes them.
#
# CLI usage:
#   Rscript scripts/run_v04_production.R \
#     --csv scenarios/cohortB_singlearm_production.csv \
#     --filter-ids cohortA_H0_bidir,cohortA_balanced_bidir,cohortA_H1_bidir \
#     --results-base results/pipeline_v04 \
#     --multi-seed-n 5 \
#     --multi-seed-reps 10000 \
#     --enable-cross-phil-warmstart
#
# Designed for invocation by submit_v04_production.sh on the shared university cluster, where each
# Slurm array task processes one scenario.

suppressPackageStartupMessages({
  library(tidyverse)
  library(BATON)
})

args <- commandArgs(trailingOnly = TRUE)

get_arg <- function(flag, default = NULL, is_flag = FALSE) {
  i <- match(flag, args)
  if (is.na(i)) return(default)
  if (is_flag) return(TRUE)
  if (i == length(args)) {
    stop(sprintf("Flag %s requires a value", flag))
  }
  args[i + 1]
}

csv_file <- get_arg("--csv")
filter_ids <- get_arg("--filter-ids", "")
results_base <- get_arg("--results-base", "results/pipeline_v04")
multi_seed_n <- as.integer(get_arg("--multi-seed-n", "5"))
multi_seed_reps <- as.integer(get_arg("--multi-seed-reps", "10000"))
enable_cphil_ws <- !is.null(get_arg("--enable-cross-phil-warmstart",
                                     is_flag = TRUE))
seed <- as.integer(get_arg("--seed", "2025"))

if (is.null(csv_file) || !file.exists(csv_file)) {
  stop("--csv <path> required and must exist")
}

cat("=================================================================\n")
cat("  BATON v0.4.0 production runner\n")
cat(sprintf("  CSV:                  %s\n", csv_file))
cat(sprintf("  Filter IDs:           %s\n",
            ifelse(nchar(filter_ids) > 0, filter_ids, "<all>")))
cat(sprintf("  Results base:         %s\n", results_base))
cat(sprintf("  Multi-seed N:         %d\n", multi_seed_n))
cat(sprintf("  Multi-seed reps:      %d\n", multi_seed_reps))
cat(sprintf("  Cross-phil warmstart: %s\n",
            ifelse(enable_cphil_ws, "enabled", "disabled")))
cat(sprintf("  Base seed:            %d\n", seed))
cat("=================================================================\n\n")

# ----------------------------------------------------------------------
# Phase 1: 3-stage calibration via run_warmstart_scenarios.R
# ----------------------------------------------------------------------
cat("[Phase 1] Running 3-stage calibration via run_warmstart_scenarios.R...\n")

phase1_args <- c(
  csv_file,
  "--results-dir", results_base
)
if (nchar(filter_ids) > 0) {
  phase1_args <- c(phase1_args, "--filter-ids", filter_ids)
}

phase1_cmd <- c("Rscript", "scripts/run_warmstart_scenarios.R", phase1_args)
cat("  Command:", paste(phase1_cmd, collapse = " "), "\n")
phase1_status <- system2("Rscript",
                         args = c("scripts/run_warmstart_scenarios.R",
                                  phase1_args),
                         stdout = "", stderr = "")
if (phase1_status != 0) {
  cat(sprintf("  Phase 1 exit status %d — calibration failed\n",
              phase1_status))
  quit(status = phase1_status, save = "no")
}
cat("[Phase 1] Calibration complete.\n\n")

# ----------------------------------------------------------------------
# Phase 1.5: normalize flat per-scenario outputs into nested <sid>/ subdirs.
# run_warmstart_scenarios writes <results_base>/<sid>_<artifact> (flat), but
# Phase 2 (multi-seed), Phase 4 (verdict, line ~220), and the downstream
# aggregation all expect <results_base>/<sid>/<sid>_<artifact>. Move the four
# per-scenario artifacts into the per-scenario subdir; aggregate files
# (best_designs_summary.csv, all_feasible_designs_combined.csv, etc.) stay at
# the base. Idempotent: skips when already nested.
# ----------------------------------------------------------------------
if (nchar(filter_ids) > 0) {
  .renest_ids <- strsplit(filter_ids, ",", fixed = TRUE)[[1]]
} else {
  .renest_ids <- unique(readr::read_csv(csv_file, show_col_types = FALSE)$scenario_id)
}
.renest_suffixes <- c("_best_design.csv", "_summary.csv",
                      "_feasible_designs.csv", "_warmstart_result.rds")
.renest_n <- 0L
for (sid in .renest_ids) {
  for (suf in .renest_suffixes) {
    flat_f <- file.path(results_base, paste0(sid, suf))
    if (file.exists(flat_f)) {
      dir.create(file.path(results_base, sid), showWarnings = FALSE, recursive = TRUE)
      dest_f <- file.path(results_base, sid, paste0(sid, suf))
      # The freshly-written flat artifact supersedes any stale nested one from a
      # prior run (Phase 3a recovery / resubmitted task), so always overwrite.
      # Hard-fail on a failed remove/rename rather than silently leaving a stale
      # or missing nested design for Phase 2/4 to verify.
      if (file.exists(dest_f) && !file.remove(dest_f))
        stop(sprintf("Phase 1.5: failed to remove stale nested artifact %s", dest_f))
      if (!file.rename(flat_f, dest_f))
        stop(sprintf("Phase 1.5: failed to move %s -> %s", flat_f, dest_f))
      .renest_n <- .renest_n + 1L
    }
  }
}
if (.renest_n > 0) cat(sprintf("[Phase 1.5] Re-nested %d per-scenario artifact(s) into <sid>/ subdirs.\n\n", .renest_n))

# ----------------------------------------------------------------------
# Phase 2: multi-seed verification of each calibrated design
# ----------------------------------------------------------------------
cat("[Phase 2] Running multi-seed verification...\n")

if (nchar(filter_ids) > 0) {
  scenario_ids <- strsplit(filter_ids, ",", fixed = TRUE)[[1]]
} else {
  scenarios_df <- readr::read_csv(csv_file, show_col_types = FALSE)
  scenario_ids <- unique(scenarios_df$scenario_id)
}

phase2_args <- c(
  "--scenarios", paste(scenario_ids, collapse = ","),
  "--results_base", results_base,
  "--out", file.path(results_base, "v04_multiseed_summary.csv")
)
phase2_status <- system2("Rscript",
                         args = c("scripts/multiseed_sensitivity.R",
                                  phase2_args),
                         stdout = "", stderr = "")
if (phase2_status != 0) {
  cat(sprintf("  Phase 2 exit status %d — multi-seed verification failed\n",
              phase2_status))
  quit(status = phase2_status, save = "no")
}
cat("[Phase 2] Multi-seed verification complete.\n\n")

# ----------------------------------------------------------------------
# Phase 3: aggregate verdicts and identify recalibration candidates
# ----------------------------------------------------------------------
cat("[Phase 3] Aggregating verdicts...\n")

ms_summary_path <- file.path(results_base, "v04_multiseed_summary_summary.csv")
if (!file.exists(ms_summary_path)) {
  ms_summary_path <- file.path(results_base, "v04_multiseed_summary.csv")
}
if (file.exists(ms_summary_path)) {
  ms <- readr::read_csv(ms_summary_path, show_col_types = FALSE)
  pass <- ms[ms$strict_feas_pct == 100, , drop = FALSE]
  fail <- ms[ms$strict_feas_pct < 100, , drop = FALSE]

  cat(sprintf("  Multi-seed PASS: %d / %d scenarios\n",
              nrow(pass), nrow(ms)))
  cat(sprintf("  Multi-seed FAIL: %d / %d scenarios\n",
              nrow(fail), nrow(ms)))

  if (nrow(fail) > 0) {
    cat("  Failed scenarios:\n")
    for (i in seq_len(nrow(fail))) {
      cat(sprintf("    - %s (type1=%.4f, power=%.4f, strict=%.0f%%)\n",
                  fail$scenario_id[i], fail$type1_mean[i],
                  fail$power_mean[i], fail$strict_feas_pct[i]))
    }
  }

  # Cross-philosophy warmstart recalibration for failed scenarios
  if (enable_cphil_ws && nrow(fail) > 0) {
    cat("\n[Phase 3a] Cross-philosophy warmstart recalibration for ",
        nrow(fail), " failed scenarios...\n")

    # Identify donor scenario for each failed recipient.
    # Heuristic: for *_H0_bidir → use *_balanced_bidir; for *_H1_bidir →
    # use *_balanced_bidir; for *_balanced_bidir → use *_H0_bidir; for
    # *_minimax → use *_admissible. Generalize via name suffix matching.
    donor_for <- function(sid) {
      if (grepl("_H0_bidir$", sid)) {
        return(sub("_H0_bidir$", "_balanced_bidir", sid))
      }
      if (grepl("_H1_bidir$", sid)) {
        return(sub("_H1_bidir$", "_balanced_bidir", sid))
      }
      if (grepl("_balanced_bidir$", sid)) {
        return(sub("_balanced_bidir$", "_H0_bidir", sid))
      }
      if (grepl("_H0_fut$", sid)) {
        return(sub("_H0_fut$", "_admissible_fut", sid))
      }
      if (grepl("_minimax", sid)) {
        return(sub("_minimax", "_admissible", sid))
      }
      return(NA_character_)
    }

    for (i in seq_len(nrow(fail))) {
      sid <- fail$scenario_id[i]
      donor <- donor_for(sid)
      if (is.na(donor) ||
          !file.exists(file.path(results_base, donor,
                                 paste0(donor, "_best_design.csv")))) {
        cat(sprintf("    %s: no donor available, skipping\n", sid))
        next
      }
      cat(sprintf("    %s: recalibrating with warmstart from %s\n",
                  sid, donor))
      cphil_args <- c(
        "scripts/run_cross_philosophy_warmstart.R",
        "--scenario", sid,
        "--donor-scenario", donor,
        "--results-base", results_base,
        "--out-suffix", "_v04_recal"
      )
      cphil_status <- system2("Rscript", args = cphil_args,
                              stdout = "", stderr = "")
      if (cphil_status != 0) {
        cat(sprintf("    %s: recalibration exit %d\n", sid, cphil_status))
      }
    }
  }
} else {
  cat(sprintf("  Multi-seed summary not found at %s — skipping aggregation\n",
              ms_summary_path))
}

# ----------------------------------------------------------------------
# Phase 4: write final v04 verdict CSV
# ----------------------------------------------------------------------
cat("\n[Phase 4] Writing v04_verdict.csv...\n")

verdict_rows <- list()
for (sid in scenario_ids) {
  bd_path <- file.path(results_base, sid, paste0(sid, "_best_design.csv"))
  recal_bd_path <- file.path(results_base,
                              paste0(sid, "_v04_recal"),
                              paste0(sid, "_v04_recal_best_design.csv"))
  used_recal <- file.exists(recal_bd_path)
  bd_to_use <- if (used_recal) recal_bd_path else bd_path
  if (!file.exists(bd_to_use)) {
    verdict_rows[[sid]] <- data.frame(
      scenario_id = sid, total_n = NA, type1 = NA, power = NA,
      multi_seed_strict_feas = NA, recalibrated = used_recal,
      verdict = "MISSING_BEST_DESIGN", stringsAsFactors = FALSE
    )
    next
  }
  bd <- readr::read_csv(bd_to_use, show_col_types = FALSE)
  pivot <- function(name) {
    rows <- bd[bd$parameter == name, ]
    if (nrow(rows) == 0) return(NA_real_)
    as.numeric(rows$value[1])
  }
  ms_match <- if (exists("ms")) ms[ms$scenario_id == sid, , drop = FALSE]
              else data.frame()
  strict <- if (nrow(ms_match) > 0) ms_match$strict_feas_pct[1] else NA
  verdict_rows[[sid]] <- data.frame(
    scenario_id = sid,
    total_n = pivot("total_n"),
    type1 = pivot("type1"),
    power = pivot("power"),
    multi_seed_strict_feas = strict,
    recalibrated = used_recal,
    verdict = if (is.na(strict)) "UNVERIFIED" else
              if (strict == 100) "MULTI_SEED_PASS" else
              "MULTI_SEED_FAIL",
    stringsAsFactors = FALSE
  )
}
verdict_df <- do.call(rbind, verdict_rows)
out_path <- file.path(results_base, "v04_verdict.csv")
readr::write_csv(verdict_df, out_path)
cat(sprintf("  Wrote %s (%d rows)\n", out_path, nrow(verdict_df)))

cat("\n=================================================================\n")
cat("  BATON v0.4.0 production runner complete\n")
cat(sprintf("  PASS:    %d\n", sum(verdict_df$verdict == "MULTI_SEED_PASS",
                                    na.rm = TRUE)))
cat(sprintf("  FAIL:    %d\n", sum(verdict_df$verdict == "MULTI_SEED_FAIL",
                                    na.rm = TRUE)))
cat(sprintf("  Recal:   %d\n", sum(verdict_df$recalibrated, na.rm = TRUE)))
cat("=================================================================\n")
