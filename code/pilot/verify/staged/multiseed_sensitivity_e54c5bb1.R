#!/usr/bin/env Rscript
# Multi-seed sensitivity check for any list of (scenario_id, design) pairs.
#
# For each calibrated design, re-evaluate at 5 independent seeds at HF
# (R=10,000) and report mean/SD of power, type1, EN_null, EN_alt across
# seeds. Output is a CSV suitable for Web Appendix robustness disclosure.
#
# Usage:
#   # Default: hits the 6 admissible warm-started designs + 6 W3 admissibles
#   Rscript scripts/multiseed_sensitivity.R
#
#   # Custom (e.g., supp bidir knife-edge designs):
#   Rscript scripts/multiseed_sensitivity.R --scenarios doublet_triplet_gen_optimal,doublet_triplet_gen_admissible
#
#   # Custom result base (for warmstart designs):
#   Rscript scripts/multiseed_sensitivity.R --scenarios cohortB_admissible_fut --results_base results/pipeline_warmstart

suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(readr); library(purrr)
})

source("R/warmstart_wrappers.R")

# ---- Parse CLI args ----
args <- commandArgs(trailingOnly = TRUE)
parse_arg <- function(flag, default) {
  i <- which(args == flag)
  if (length(i) == 0) return(default)
  args[i + 1]
}
scenarios_arg <- parse_arg("--scenarios",
  paste(c(
    "cohortA_admissible_fut", "cohortA_admissible_N_fut", "cohortA_admissible_EN_fut",
    "cohortB_admissible_fut", "cohortB_admissible_N_fut", "cohortB_admissible_EN_fut",
    "doublet_triplet_admissible_fut", "doublet_triplet_admissible_N_fut",
    "doublet_triplet_admissible_EN_fut"
  ), collapse = ","))
scenario_ids <- strsplit(scenarios_arg, ",", fixed = TRUE)[[1]]
results_base <- parse_arg("--results_base", "results/pipeline")
seeds <- as.integer(strsplit(parse_arg("--seeds", "2025,2026,2027,2028,2029"), ",")[[1]])
out_csv <- parse_arg("--out", "results/diagnostics/multiseed_sensitivity.csv")
# Optional --csv arg lets the caller pass the exact scenario CSV path,
# bypassing the auto-detection in build_wrapper. Added 2026-05-12 to
# eliminate the recurring "missing CSV in candidate list" bug class
# (cohortA_ma_*, cohortB_hybrid_*, summit_tnbc_*, cohortB_protocol_*,
# etc. — each new scenario family needed a multiseed_sensitivity.R
# update). Now run_v04_per_scenario.R can pass --csv from the manifest
# directly, making the auto-detect path a fallback only.
csv_override <- parse_arg("--csv", NULL)

dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)

# Theta parameter names by trial type.
# Hybrid trials use sub-arm-specific parameter names (eff_sa, fut_sa,
# nmax_sa, eff_ba, fut_ba, etc.) that differ from single-arm/multi-arm.
# Previously this list was single-arm-flavored only, which meant hybrid
# best_design.csvs would pivot to NA on every key — the wrapper then
# fell back to row defaults (CSV's nmax_sa or hardcoded 40), measuring
# an entirely different design than what BO had calibrated.
# Bug fix 2026-05-13: trial-type-aware theta_names selection.
theta_names_by_type <- list(
  # Single-arm theta now includes margin_E/margin_F to support the
  # rule_variant="dual_margin" branch in create_singlearm_wrapper_simple,
  # which uses separate efficacy/futility margins instead of `margin`.
  # For non-dual-margin scenarios, margin_E/margin_F pivot to NA and
  # the wrapper falls back to `margin` per its rule_variant logic.
  # Added 2026-05-13 after dual_margin verdicts were found invalid for
  # the same bug class as hybrid theta_names mismatch.
  single_arm = c("total_n","eff","fut","ev","beat","margin",
                  "margin_E","margin_F",
                  "hr_margin","prior_strength","n_intervals"),
  multi_arm  = c("total_n","eff","fut","ev","beat","margin",
                  "margin_E","margin_F",
                  "hr_margin","prior_strength","n_intervals"),
  hybrid     = c("nmax_sa","eff_sa","fut_sa","ev_sa","hr_threshold_sa",
                  "pp_go","pp_nogo",
                  "eff_ba","fut_ba","ev_ba","n_add_ba",
                  # hr_margin added 2026-10 (JASA R1): BO-calibrated in the
                  # seamless designs; omitting it made the wrapper fall back
                  # to 0.05 instead of the calibrated delta_HR.
                  "hr_margin",
                  "prior_strength","n_intervals")
)

# ---- Detect trial_type from CSV row (preferred) or scenario_id (fallback) ----
detect_trial_type <- function(scenario_id, csv_override = NULL) {
  if (!is.null(csv_override) && nzchar(csv_override) && file.exists(csv_override)) {
    scenarios_df <- tryCatch(read_csv(csv_override, show_col_types = FALSE, comment = "#"),
                              error = function(e) NULL)
    if (!is.null(scenarios_df) && "trial_type" %in% names(scenarios_df)) {
      matches <- scenarios_df %>% dplyr::filter(scenario_id == !!scenario_id)
      if (nrow(matches) == 1) {
        tt <- as.character(matches$trial_type[1])
        if (tt %in% c("hybrid", "multi_arm", "single_arm")) return(tt)
      }
    }
  }
  if (grepl("_hybrid_", scenario_id)) "hybrid"
  else if (grepl("_ma_|^doublet_triplet", scenario_id)) "multi_arm"
  else "single_arm"
}

# ---- Helper: read a calibrated design's theta from best_design.csv ----
load_design <- function(scenario_id, base, trial_type = "single_arm") {
  f <- file.path(base, scenario_id, paste0(scenario_id, "_best_design.csv"))
  if (!file.exists(f)) return(NULL)
  d <- read_csv(f, show_col_types = FALSE)
  pivot <- function(name) {
    rows <- d[d$parameter == name & d$type == "design_parameter", ]
    if (nrow(rows) == 0) {
      rows <- d[d$parameter == name, ]
    }
    if (nrow(rows) == 0) return(NA_real_)
    as.numeric(rows$value[1])
  }
  theta_names <- theta_names_by_type[[trial_type]]
  if (is.null(theta_names)) theta_names <- theta_names_by_type$single_arm
  setNames(lapply(theta_names, pivot), theta_names)
}

# ---- Helper: build the appropriate wrapper for a scenario ----
# 2026-05-12: refactored to accept optional --csv override from caller.
# When --csv is supplied, skip auto-detection entirely and read the
# specified CSV directly. The auto-detect fallback is preserved for
# standalone invocations that don't pass --csv.
build_wrapper <- function(scenario_id, csv_override = NULL) {
  # Trial-type detection (only used when no --csv override):
  #   *_hybrid_*          -> hybrid trial
  #   cohortA_ma_*        -> multi-arm
  #   doublet_triplet_*   -> multi-arm
  #   everything else     -> single-arm
  trial_type <- if (grepl("_hybrid_", scenario_id)) "hybrid"
                else if (grepl("_ma_|^doublet_triplet", scenario_id)) "multi_arm"
                else "single_arm"

  if (!is.null(csv_override) && nzchar(csv_override)) {
    candidate_csvs <- csv_override
  } else {
    # Auto-detect candidate CSVs (fallback for standalone invocations).
    candidate_csvs <- switch(trial_type,
      hybrid     = c("scenarios/cohortB_hybrid_production.csv",
                     "scenarios/cohortB_hybrid_test_production.csv"),
      multi_arm  = c("scenarios/cohortB_multiarm_production.csv",
                     "scenarios/cohortB_multiarm_simon_production.csv"),
      single_arm = c("scenarios/cohortB_singlearm_production.csv",
                     "scenarios/cohortB_singlearm_simon_production.csv")
    )
  }

  row <- NULL
  for (csv_file in candidate_csvs) {
    if (!file.exists(csv_file)) next
    scenarios_df <- read_csv(csv_file, show_col_types = FALSE, comment = "#")
    matches <- scenarios_df %>% dplyr::filter(scenario_id == !!scenario_id)
    if (nrow(matches) == 1) { row <- matches; break }
  }
  if (is.null(row)) {
    stop("Could not find scenario row: ", scenario_id,
         " (searched: ", paste(candidate_csvs, collapse = ", "), ")")
  }

  # Re-detect trial_type from the CSV row when --csv is supplied (the
  # CSV might be e.g. summit_tnbc_*.csv with all single-arm scenarios,
  # which scenario_id pattern matching alone can't infer).
  if (!is.null(csv_override) && "trial_type" %in% names(row)) {
    csv_trial_type <- as.character(row$trial_type[1])
    if (csv_trial_type %in% c("hybrid", "multi_arm", "single_arm")) {
      trial_type <- csv_trial_type
    }
  }

  if (trial_type == "hybrid") {
    create_hybrid_wrapper_simple(row)
  } else if (trial_type == "multi_arm") {
    create_multiarm_wrapper_simple(row)
  } else {
    create_singlearm_wrapper_simple(row)
  }
}

# ---- Run multi-seed evaluation for each design ----
all_results <- list()
overall_t0 <- Sys.time()

for (sid in scenario_ids) {
  # Detect trial_type FIRST so load_design uses the right parameter names.
  trial_type <- detect_trial_type(sid, csv_override)
  theta <- load_design(sid, results_base, trial_type)
  if (is.null(theta)) {
    cat(sprintf("SKIP (no design): %s\n", sid)); next
  }
  # Print a trial-type-aware summary (hybrid has nmax_sa not total_n).
  if (trial_type == "hybrid") {
    cat(sprintf("\n=== %s [hybrid] (nmax_sa=%g, eff_sa=%.3f, K=%g) ===\n",
                sid, theta$nmax_sa %||% NA, theta$eff_sa %||% NA,
                theta$n_intervals %||% NA))
  } else {
    cat(sprintf("\n=== %s (N=%g, beat=%.2f, K=%g) ===\n",
                sid, theta$total_n %||% NA, theta$beat %||% NA,
                theta$n_intervals %||% NA))
  }

  wrapper <- tryCatch(build_wrapper(sid, csv_override), error = function(e) {
    cat("  Wrapper build failed: ", e$message, "\n"); NULL
  })
  if (is.null(wrapper)) next

  for (sd in seeds) {
    t0 <- Sys.time()
    res <- tryCatch(
      wrapper(theta, fidelity = "high", seed = sd),
      error = function(e) { cat("  seed=", sd, " ERROR: ", e$message, "\n"); NULL }
    )
    if (is.null(res)) next
    dt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    EN0 <- as.numeric(res[["EN_null"]]); EN1 <- as.numeric(res[["EN_alt"]])
    pow <- as.numeric(res[["power"]]);   t1  <- as.numeric(res[["type1"]])
    # type1_between and its variance (hybrid only; NA otherwise). Added 2026-10.
    t1b <- if ("type1_between" %in% names(res)) as.numeric(res[["type1_between"]]) else NA_real_
    var_attr <- attr(res, "variance")
    var_t1b <- if (!is.null(var_attr) && "type1_between" %in% names(var_attr))
      as.numeric(var_attr[["type1_between"]]) else NA_real_
    cat(sprintf("  seed=%d: EN0=%.2f EN1=%.2f pow=%.4f t1=%.4f [%.0fs]\n",
                sd, EN0, EN1, pow, t1, dt))
    # For hybrid, "total_n" reported is nmax_sa (the SA-arm cap, primary
    # philosophy-objective axis). Beat doesn't exist in hybrid; use NA.
    total_n_report <- if (trial_type == "hybrid")
      (theta$nmax_sa %||% NA) else (theta$total_n %||% NA)
    beat_report <- if (trial_type == "hybrid") NA_real_ else (theta$beat %||% NA)
    all_results[[length(all_results)+1]] <- tibble(
      scenario_id = sid, seed = sd,
      total_n = total_n_report, beat = beat_report,
      K = theta$n_intervals %||% NA,
      EN_null = EN0, EN_alt = EN1, power = pow, type1 = t1,
      type1_between = t1b, var_type1_between = var_t1b,
      runtime_s = dt
    )
  }
}

dt_min <- as.numeric(difftime(Sys.time(), overall_t0, units = "mins"))
out <- bind_rows(all_results)
write_csv(out, out_csv)
cat(sprintf("\nTotal wall time: %.1f min. Wrote %s\n", dt_min, out_csv))

# Defensive guard: if no rows were collected (e.g., wrapper build failed
# for every scenario), skip the summary block. Previously this fell
# through to group_by() on a 0-column tibble and crashed cryptically.
if (nrow(out) == 0) {
  cat("\nNo rows collected — summary skipped. Verify build_wrapper succeeded for each scenario.\n")
  # Write an empty summary CSV so downstream readers see *something*.
  summary_csv <- sub("\\.csv$", "_summary.csv", out_csv)
  write_csv(tibble(scenario_id = character(0), total_n = integer(0),
                   n_seeds = integer(0), strict_feas_pct = numeric(0)),
            summary_csv)
  cat(sprintf("Empty summary CSV: %s\n", summary_csv))
  quit(status = 2, save = "no")
}

# ---- Summary across seeds per scenario ----
cat("\n========== SUMMARY (mean ± SD across seeds) ==========\n")
summ <- out %>% group_by(scenario_id, total_n) %>% summarise(
  n_seeds = dplyr::n(),
  power_mean = mean(power), power_sd = sd(power),
  type1_mean = mean(type1), type1_sd = sd(type1),
  EN_null_mean = mean(EN_null), EN_null_sd = sd(EN_null),
  EN_alt_mean = mean(EN_alt), EN_alt_sd = sd(EN_alt),
  strict_feas_pct = mean(power >= 0.80 & type1 <= 0.10) * 100,
  comfort_feas_pct = mean(power >= 0.804 & type1 <= 0.097) * 100,
  .groups = "drop"
)
print(as.data.frame(summ), digits = 4, row.names = FALSE)
write_csv(summ, sub("\\.csv$", "_summary.csv", out_csv))
cat(sprintf("\nSummary CSV: %s\n", sub("\\.csv$", "_summary.csv", out_csv)))
