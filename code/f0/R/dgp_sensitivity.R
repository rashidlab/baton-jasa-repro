# R/dgp_sensitivity.R
#
# Standalone functions for DGP misspecification sensitivity analysis.
#
# PURPOSE: Evaluate how OCs of a fixed calibrated theta* change when the true
# DGP differs from what was assumed during calibration. theta* is held fixed;
# only the DGP context (psi) is varied.
#
# ARCHITECTURE NOTE (revised after Step 1):
#   DGP perturbation works by modifying a scenario CSV row, then calling
#   create_singlearm_wrapper_simple(row_perturbed) to rebuild the simulator
#   wrapper. This reuses the existing production wrapper factory and avoids
#   manual base_args reconstruction.
#
# ISOLATION: Do NOT source() this file from _targets.R or any production
# pipeline. It reads calibrated results and scenario CSVs but never modifies
# them. New functions only — no changes to existing R/ files.
#
# DEPENDENCIES (all read-only):
#   R/warmstart_wrappers.R          create_singlearm_wrapper_simple()
#   R/globals_loader.R              load_globals()
#   scripts/sim_fun_evolveTrial_unified.R
#   Standard packages: tidyverse, jsonlite

# ============================================================================
# build_psi_grid()
# ============================================================================

#' Build a univariate perturbation grid for one DGP component
#'
#' Returns a data.frame of perturbed psi values to evaluate. The nominal value
#' (factor = 1.00 or absolute nominal for accrual) is always included.
#'
#' @param component Character: one of "null_median", "hr_true",
#'   "weibull_shape", "accrual_rate"
#' @param psi_nominal Numeric: nominal (calibration-assumed) value
#' @param factors Numeric vector: multiplicative factors applied to psi_nominal
#'   for null_median, hr_true, weibull_shape. Default: 7-point grid ±30%.
#' @param shape_factors Numeric vector: multiplicative factors for weibull_shape.
#'   Default: 5-point grid ±30% (coarser — shape affects dynamics smoothly).
#' @param accrual_grid Numeric vector: absolute values for accrual_rate sweep.
#'   Multiplicative scaling is inappropriate here (bounded below by 0).
#'   Default: 0.5 to 3.5 patients/month in 0.5 steps.
#'
#' @return data.frame with columns:
#'   component, psi_nominal, psi_perturbed, psi_factor
#'   psi_factor is NA for accrual_rate (absolute grid, not multiplicative).
#'
#' @examples
#' build_psi_grid("null_median", psi_nominal = 6.0)
#' build_psi_grid("accrual_rate", psi_nominal = 2.0)
#' build_psi_grid("weibull_shape", psi_nominal = 1.3)
build_psi_grid <- function(
    component,
    psi_nominal,
    factors       = c(0.70, 0.80, 0.90, 1.00, 1.10, 1.20, 1.30),
    shape_factors = c(0.70, 0.85, 1.00, 1.15, 1.30),
    accrual_grid  = seq(0.5, 3.5, by = 0.5)
) {
  stopifnot(
    component %in% c("null_median", "hr_true", "weibull_shape", "accrual_rate"),
    is.numeric(psi_nominal), length(psi_nominal) == 1, psi_nominal > 0
  )

  if (component == "accrual_rate") {
    psi_vec <- accrual_grid
    fac_vec <- rep(NA_real_, length(psi_vec))
  } else if (component == "weibull_shape") {
    psi_vec <- shape_factors * psi_nominal
    fac_vec <- shape_factors
  } else {
    psi_vec <- factors * psi_nominal
    fac_vec <- factors
  }

  # Ensure nominal value is included (floating-point safe)
  if (component != "accrual_rate") {
    if (!any(abs(fac_vec - 1.0) < 1e-9)) {
      warning("Factor 1.00 (nominal) not found in grid — appending it.")
      psi_vec <- c(psi_vec, psi_nominal)
      fac_vec <- c(fac_vec, 1.0)
      ord     <- order(psi_vec)
      psi_vec <- psi_vec[ord]
      fac_vec <- fac_vec[ord]
    }
  } else {
    if (!any(abs(psi_vec - psi_nominal) < 1e-9)) {
      warning("Nominal accrual value not in grid — appending it.")
      psi_vec <- sort(c(psi_vec, psi_nominal))
      fac_vec <- rep(NA_real_, length(psi_vec))
    }
  }

  data.frame(
    component     = component,
    psi_nominal   = psi_nominal,
    psi_perturbed = psi_vec,
    psi_factor    = fac_vec,
    stringsAsFactors = FALSE
  )
}


# ============================================================================
# perturb_scenario_row()
# ============================================================================

#' Return a modified copy of a scenario CSV row with one DGP component perturbed
#'
#' Works with create_singlearm_wrapper_simple() — perturb the row, pass to
#' wrapper factory, call the resulting wrapper at fixed theta*.
#'
#' @param row data.frame: one-row scenario CSV row (from cohortB_singlearm_production.csv)
#' @param component Character: which DGP component to perturb
#' @param psi_perturbed Numeric: new value for this component
#'
#' @return data.frame: modified one-row copy (original is not mutated)
#'
#' @details
#'   Component → row field mapping:
#'
#'   "null_median"   → row$null_median shifted; row$median_true rescaled to
#'                     preserve the assumed HR (alt_median = null_median / hr_true).
#'                     Both null and alternative medians shift together, modelling
#'                     "the historical control was wrong".
#'
#'   "hr_true"       → row$hr_true shifted; row$median_true = null_median / hr_new.
#'                     null_median held fixed. Models "treatment effect differs
#'                     from assumption".
#'
#'   "weibull_shape" → row$weibull_shape shifted only.
#'
#'   "accrual_rate"  → row$accrual_rate shifted only.
#'
#' @note For hr_true perturbation: HR > hr_true_nominal means a weaker true
#'   effect (closer to 1). HR < hr_true_nominal means a stronger true effect.
#'
perturb_scenario_row <- function(row, component, psi_perturbed) {
  stopifnot(
    is.data.frame(row), nrow(row) == 1,
    component %in% c("null_median", "hr_true", "weibull_shape", "accrual_rate"),
    is.numeric(psi_perturbed), length(psi_perturbed) == 1, psi_perturbed > 0
  )

  row_p <- row  # copy (data.frames copy on modify in R)

  if (component == "null_median") {
    hr_assumed        <- as.numeric(row$hr_true)
    row_p$null_median <- psi_perturbed
    row_p$median_true <- psi_perturbed / hr_assumed   # preserve assumed HR

  } else if (component == "hr_true") {
    null_med          <- as.numeric(row$null_median)
    row_p$hr_true     <- psi_perturbed
    row_p$median_true <- null_med / psi_perturbed     # null held fixed

  } else if (component == "weibull_shape") {
    row_p$weibull_shape <- psi_perturbed

  } else if (component == "accrual_rate") {
    row_p$accrual_rate <- psi_perturbed
  }

  row_p
}


# ============================================================================
# load_theta_star()
# ============================================================================

#' Load calibrated theta* from a BATON warmstart result RDS
#'
#' @param result_path Character: path to the *_warmstart_result.rds file
#'
#' @return Named list: calibrated design parameters (e.g. eff, fut, ev, ...)
#'
load_theta_star <- function(result_path) {
  stopifnot(file.exists(result_path))
  obj <- readRDS(result_path)
  if (!"best_theta" %in% names(obj))
    stop("No $best_theta found in: ", result_path)
  obj$best_theta
}


# ============================================================================
# run_dgp_sensitivity_sweep()
# ============================================================================

#' Run a full univariate DGP sensitivity sweep for one scenario + one component
#'
#' Iterates over all perturbed psi values in psi_grid, evaluating OCs at the
#' fixed calibrated theta* for each. Saves a checkpoint RDS after every row
#' so the run is safely resumable if interrupted.
#'
#' @param scenario_id  Character: e.g. "cohortB_H0_bidir"
#' @param philosophy   Character: e.g. "H0_optimal"
#' @param component    Character: one of "null_median","hr_true",
#'   "weibull_shape","accrual_rate"
#' @param theta_star   Named list: calibrated design parameters (fixed)
#' @param row          data.frame: one-row scenario CSV row at nominal psi
#' @param psi_grid     data.frame: from build_psi_grid()
#' @param fidelity     Character: "low" (500), "med" (2000), or "high" (5000)
#' @param base_seed    Integer: per-row seed = base_seed + row_index
#' @param output_dir   Character: directory for checkpoint RDS files
#' @param overwrite    Logical: if FALSE (default), skip already-completed rows
#'
#' @return data.frame (invisibly): all sweep rows with OC estimates and flags
#'
run_dgp_sensitivity_sweep <- function(
    scenario_id,
    philosophy,
    component,
    theta_star,
    row,
    psi_grid,
    fidelity   = "low",
    base_seed  = 2026L,
    output_dir = "results/dgp_sensitivity",
    overwrite  = FALSE
) {
  stopifnot(fidelity %in% c("low", "med", "high"))
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

  out_path <- file.path(output_dir,
    sprintf("%s_%s_%s_sweep.rds", scenario_id, component, fidelity))

  # Load existing checkpoint rows for resume
  existing <- if (!overwrite && file.exists(out_path)) readRDS(out_path) else NULL

  results <- vector("list", nrow(psi_grid))

  for (i in seq_len(nrow(psi_grid))) {
    psi_val  <- psi_grid$psi_perturbed[i]
    psi_fac  <- psi_grid$psi_factor[i]
    row_seed <- as.integer(base_seed) + i

    # Resume: skip if this psi_perturbed value already computed
    if (!is.null(existing)) {
      matched <- existing[abs(existing$psi_perturbed - psi_val) < 1e-9, , drop = FALSE]
      if (nrow(matched) > 0) {
        message(sprintf("  [%s | %s] psi=%.4f — skipping (cached)", component, scenario_id, psi_val))
        results[[i]] <- matched[1L, , drop = FALSE]
        next
      }
    }

    message(sprintf("  [%s | %s | %s] row %d/%d  psi=%.4f",
                    scenario_id, component, philosophy, i, nrow(psi_grid), psi_val))

    # Perturb the scenario row and build a wrapper for this psi
    row_p   <- perturb_scenario_row(row, component, psi_val)
    wrapper <- tryCatch(
      create_singlearm_wrapper_simple(row_p),
      error = function(e) {
        warning(sprintf("  Wrapper creation failed at psi=%.4f: %s", psi_val, e$message))
        NULL
      }
    )

    if (is.null(wrapper)) {
      oc <- list(type1 = NA_real_, power = NA_real_,
                 en_null = NA_real_, n_reps = NA_integer_)
    } else {
      oc <- tryCatch({
        res <- wrapper(theta_star, fidelity = fidelity, seed = row_seed)
        n_reps_used <- switch(fidelity, low = 500L, med = 2000L, high = 5000L)
        list(
          type1  = unname(res["type1"]),
          power  = unname(res["power"]),
          en_null = unname(res["EN_null"]),
          n_reps = n_reps_used
        )
      }, error = function(e) {
        warning(sprintf("  Simulation failed at psi=%.4f: %s", psi_val, e$message))
        list(type1 = NA_real_, power = NA_real_,
             en_null = NA_real_, n_reps = NA_integer_)
      })
    }

    # Monte Carlo SEs for proportions: sqrt(p*(1-p)/R)
    se_type1 <- if (!is.na(oc$type1) && !is.na(oc$n_reps))
      sqrt(oc$type1 * (1 - oc$type1) / oc$n_reps) else NA_real_
    se_power <- if (!is.na(oc$power) && !is.na(oc$n_reps))
      sqrt(oc$power * (1 - oc$power) / oc$n_reps) else NA_real_

    results[[i]] <- data.frame(
      scenario_id     = scenario_id,
      philosophy      = philosophy,
      component       = component,
      psi_nominal     = psi_grid$psi_nominal[i],
      psi_perturbed   = psi_val,
      psi_factor      = psi_fac,
      n_reps          = oc$n_reps,
      type1_est       = oc$type1,
      power_est       = oc$power,
      en_null_est     = oc$en_null,
      type1_mcse      = se_type1,
      power_mcse      = se_power,
      type1_violation = !is.na(oc$type1) && oc$type1 > 0.10,
      power_violation = !is.na(oc$power) && oc$power < 0.80,
      seed            = row_seed,
      fidelity        = fidelity,
      run_date        = format(Sys.Date()),
      stringsAsFactors = FALSE
    )

    # Checkpoint after every row
    completed <- do.call(rbind, results[!sapply(results, is.null)])
    saveRDS(completed, out_path)
  }

  out <- do.call(rbind, results[!sapply(results, is.null)])
  saveRDS(out, out_path)
  message(sprintf("  Sweep complete. Saved: %s", out_path))
  invisible(out)
}


# ============================================================================
# aggregate_dgp_sensitivity_results()
# ============================================================================

#' Aggregate all sweep RDS files into a single summary data.frame
#'
#' Reads all *_sweep.rds files in output_dir, adds delta columns relative to
#' the nominal psi (factor == 1.00, or closest absolute value for accrual),
#' and optionally writes a summary CSV.
#'
#' @param output_dir Character: directory containing *_sweep.rds files
#' @param write_csv  Logical: if TRUE, write dgp_sensitivity_summary.csv
#'
#' @return data.frame with all sweep rows and added columns:
#'   delta_type1, delta_power, delta_en_null
#'
aggregate_dgp_sensitivity_results <- function(
    output_dir = "results/dgp_sensitivity",
    fidelity   = NULL,   # if set, read only files matching this fidelity level
    write_csv  = TRUE
) {
  pattern <- if (!is.null(fidelity)) {
    stopifnot(fidelity %in% c("low", "med", "high"))
    sprintf("_%s_sweep\\.rds$", fidelity)
  } else {
    "_sweep\\.rds$"
  }
  rds_files <- list.files(output_dir, pattern = pattern, full.names = TRUE)
  if (length(rds_files) == 0)
    stop("No matching *_sweep.rds files found in: ", output_dir)

  all_sweeps <- lapply(rds_files, readRDS)
  df <- do.call(rbind, all_sweeps)
  rownames(df) <- NULL

  # For each (scenario_id, philosophy, component), compute delta vs nominal
  df_list <- lapply(
    split(df, list(df$scenario_id, df$philosophy, df$component), drop = TRUE),
    function(grp) {
      # Nominal row: factor == 1.00 for multiplicative, or psi closest to psi_nominal
      if (all(is.na(grp$psi_factor))) {
        nom_idx <- which.min(abs(grp$psi_perturbed - grp$psi_nominal))
      } else {
        nom_idx <- which.min(abs(grp$psi_factor - 1.0))
      }
      grp$delta_type1  <- grp$type1_est  - grp$type1_est[nom_idx]
      grp$delta_power  <- grp$power_est  - grp$power_est[nom_idx]
      grp$delta_en_null <- grp$en_null_est - grp$en_null_est[nom_idx]
      grp
    }
  )
  out <- do.call(rbind, df_list)
  rownames(out) <- NULL
  out <- out[order(out$scenario_id, out$component, out$psi_perturbed), ]

  if (write_csv) {
    csv_path <- file.path(output_dir, "dgp_sensitivity_summary.csv")
    write.csv(out, csv_path, row.names = FALSE)
    message("Summary CSV written: ", csv_path)

    # Separate violation flag file for quick reference
    violations <- out[!is.na(out$type1_violation) &
                        (out$type1_violation | out$power_violation), ]
    write.csv(violations,
              file.path(output_dir, "dgp_sensitivity_violation_flags.csv"),
              row.names = FALSE)
  }

  out
}


# ============================================================================
# plot_dgp_sensitivity_lines()
# ============================================================================

#' Line plot of OC vs. DGP perturbation level
#'
#' One facet panel per DGP component (or a single panel if only one component
#' is present in the data). x-axis is psi_factor for multiplicative components
#' and psi_perturbed for accrual_rate. ±2 MCSE ribbon shown.
#'
#' @param summary_df  data.frame: from aggregate_dgp_sensitivity_results()
#' @param scenario_id Character: filter to one scenario
#' @param oc          Character: "type1" or "power"
#' @param philosophies Character vector: philosophy labels to include.
#'   NULL (default) includes all present in the data.
#' @param threshold   Numeric: constraint threshold line. Default: 0.10 for
#'   type1, 0.80 for power.
#'
#' @return ggplot object
#'
plot_dgp_sensitivity_lines <- function(
    summary_df,
    scenario_id,
    oc          = c("type1", "power"),
    philosophies = NULL,
    threshold   = NULL
) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("ggplot2 is required for plotting.")

  oc        <- match.arg(oc)
  threshold <- threshold %||% if (oc == "type1") 0.10 else 0.80
  oc_col    <- paste0(oc, "_est")
  se_col    <- paste0(oc, "_mcse")
  oc_label  <- if (oc == "type1") "Type I Error" else "Power"

  df_sub <- summary_df[summary_df$scenario_id == scenario_id, ]
  if (!is.null(philosophies))
    df_sub <- df_sub[df_sub$philosophy %in% philosophies, ]
  if (nrow(df_sub) == 0)
    stop("No rows found for scenario_id='", scenario_id, "'.")

  # hr_true is an alternative-hypothesis parameter: it controls median_true but
  # does not enter the null simulation. Showing it on a type I error plot would
  # be misleading — any apparent variation is pure Monte Carlo noise.
  if (oc == "type1" && "hr_true" %in% df_sub$component) {
    df_sub <- df_sub[df_sub$component != "hr_true", ]
    message("Note: hr_true excluded from type I error plot (alternative-only parameter).")
  }

  # x-axis: always use actual perturbed value in physical units
  df_sub$x_val <- df_sub$psi_perturbed

  # Component-specific x-axis labels (units make the axis self-explanatory)
  x_axis_labels <- c(
    null_median   = "Null Median PFS (months)",
    hr_true       = "Hazard Ratio",
    weibull_shape = "Weibull Shape (\u03ba)",
    accrual_rate  = "Accrual Rate (patients/month)"
  )

  # Facet panel labels (shown above each panel in multi-component plots)
  comp_labels <- c(
    null_median   = "Null Median PFS",
    hr_true       = "Hazard Ratio",
    weibull_shape = "Weibull Shape",
    accrual_rate  = "Accrual Rate"
  )
  df_sub$panel <- comp_labels[df_sub$component]
  df_sub$panel <- factor(df_sub$panel, levels = comp_labels)

  # Nominal reference value per component (for vertical line)
  nom_vals <- tapply(df_sub$psi_nominal, df_sub$component, `[`, 1)

  philosophy_colours <- c(
    H0_optimal  = "#1B6CA8",
    minimax     = "#E07B39",
    balanced_EN = "#2E9B4E",
    H1_optimal  = "#9B2E85"
  )

  n_components <- length(unique(df_sub$component))

  # Build x-axis label: specific when one component, generic when multiple
  x_lab <- if (n_components == 1) {
    x_axis_labels[unique(df_sub$component)]
  } else {
    "Perturbed DGP Value (component-specific units)"
  }

  gg <- ggplot2::ggplot(df_sub,
    ggplot2::aes(
      x      = x_val,
      y      = .data[[oc_col]],
      colour = philosophy,
      fill   = philosophy
    )
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = .data[[oc_col]] - 2 * .data[[se_col]],
        ymax = .data[[oc_col]] + 2 * .data[[se_col]]
      ),
      alpha = 0.15, colour = NA
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::geom_hline(
      yintercept = threshold,
      linetype   = "dashed",
      colour     = "firebrick",
      linewidth  = 0.7
    ) +
    # Vertical reference line at the nominal psi value
    ggplot2::geom_vline(
      data = data.frame(
        panel    = factor(comp_labels[names(nom_vals)], levels = comp_labels),
        nom_val  = as.numeric(nom_vals)
      ),
      ggplot2::aes(xintercept = nom_val),
      linetype  = "dotted",
      colour    = "grey40",
      linewidth = 0.6,
      inherit.aes = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = philosophy_colours, name = "Philosophy",
      na.value = "grey50"
    ) +
    ggplot2::scale_fill_manual(
      values = philosophy_colours, name = "Philosophy",
      na.value = "grey50"
    ) +
    ggplot2::labs(
      x       = x_lab,
      y       = oc_label,
      title   = sprintf("DGP Sensitivity: %s (%s)", oc_label, scenario_id),
      caption = sprintf(
        "Ribbons: \u00b12 MCSE (%d reps). Dashed red line: constraint threshold (%.2f). Dotted grey line: nominal (calibration-assumed) value.",
        df_sub$n_reps[1], threshold
      )
    ) +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::theme(legend.position = "bottom")

  # Only add facet when there are multiple components
  if (n_components > 1) {
    gg <- gg + ggplot2::facet_wrap(~ panel, scales = "free_x")
  }

  gg
}
