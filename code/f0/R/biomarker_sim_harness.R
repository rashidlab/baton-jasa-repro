##############################################################################
# biomarker_sim_harness.R
#
# Core simulation functions for the biomarker promotion factorial experiment.
# Provides the inner interim analysis loop (simulate_one_rep), calendar-time
# data slicing, and cell-level wrapper (simulate_one_cell) that applies
# strategies A and B to identical patient data.
#
# Updated 2026-02-14: Dropped Strategy C (CS diagnostic — degenerate at
# small n). Added embedded UQ metrics (U1: prior sensitivity, U2: CI width).
# Reparametrized simulate_one_cell() by (n_total, prevalence) instead of
# n_b_pos, with optional misclassification error (U3).
#
# Dependencies:
#   - R/biomarker_utils.R (ADAPT_PARAMS, PPOS_DEFAULTS, scenarios, UQ grids)
#   - scripts/biomarker_promotion/sim_biomarker_data.R (simulate_biomarker_scenario_ntotal, apply_misclassification)
#   - scripts/biomarker_promotion/compute_ppos.R (compute_ppos_biomarker, compute_posterior_futility, compute_posterior_ci_width)
#   - scripts/biomarker_promotion/safety_layers.R (compute_conformal_evalue)
#
# Usage:
#   source("R/biomarker_sim_harness.R")
#   result <- simulate_one_rep(trial_data, n_b_pos_target, interim_times, thresholds)
#   cell <- simulate_one_cell("strong", n_total = 60, prevalence = 0.30,
#                             n_reps = 100, seed = 2025,
#                             interim_times = INTERIM_SCHEDULE$interim_times,
#                             thresholds = PPOS_DEFAULTS)
##############################################################################

# --- Source dependencies ---
source("R/biomarker_utils.R")
source("scripts/biomarker_promotion/sim_biomarker_data.R")
source("scripts/biomarker_promotion/compute_ppos.R")
source("scripts/biomarker_promotion/safety_layers.R")

# --- Constants ---

#' Interim analysis schedule
#'
#' Calendar-time interims at 3-month intervals, up to 72 months max monitoring.
#' 24 total interims (72 / 3 = 24).
INTERIM_SCHEDULE <- list(
  interval_months   = 3,
  max_calendar_time = 72,
  interim_times     = seq(3, 72, by = 3)
)

#' Minimum B+ patients required for interim analysis
MIN_BPOS_FOR_ANALYSIS <- 5L

#' Master seed for reproducibility
MASTER_SEED <- 2025


# --- Core Functions ---

#' Slice trial data at a calendar time point
#'
#' Filters trial data to patients enrolled by calendar_time, then re-computes
#' observed_time and event_status based on the calendar snapshot. This is
#' CRITICAL: we use the latent event_time (truth), not the pre-censored
#' observed_time from Phase 1 data generation.
#'
#' @param trial_data Data.frame with columns: id, biomarker_status, enroll_time,
#'   event_time, event_status, observed_time.
#' @param calendar_time Numeric calendar time (months from trial start).
#'
#' @return Data.frame with same columns, filtered to enrolled patients with
#'   re-computed observed_time and event_status. May have 0 rows if no patients
#'   enrolled by calendar_time.
slice_data_at_calendar_time <- function(trial_data, calendar_time) {
  stopifnot(
    is.data.frame(trial_data),
    all(c("id", "biomarker_status", "enroll_time", "event_time") %in% names(trial_data)),
    is.numeric(calendar_time), length(calendar_time) == 1L, calendar_time > 0
  )

  # Filter to patients enrolled by calendar_time
  enrolled <- trial_data[trial_data$enroll_time <= calendar_time, ]

  if (nrow(enrolled) == 0L) {
    return(enrolled)
  }

  # Re-compute time-on-study for each patient
  time_on_study <- calendar_time - enrolled$enroll_time

  # Re-compute observed_time and event_status from latent event_time
  # CRITICAL: Use event_time (truth), NOT the pre-censored observed_time
  enrolled$observed_time <- pmin(enrolled$event_time, time_on_study)
  enrolled$event_status  <- as.integer(enrolled$event_time <= time_on_study)

  # Apply informative censoring if marked (survives slicing via stored column)
  # The informative_censor_time column is set by apply_informative_censoring()
  # and stores the time-on-study at which informative dropout occurs.
  if ("informative_censor_time" %in% names(enrolled)) {
    ic_mask <- !is.infinite(enrolled$informative_censor_time) &
               enrolled$informative_censor_time < enrolled$observed_time
    if (any(ic_mask)) {
      enrolled$observed_time[ic_mask] <- enrolled$informative_censor_time[ic_mask]
      enrolled$event_status[ic_mask]  <- 0L
    }
  }

  enrolled
}


#' Run a single replication through interim analysis
#'
#' Applies requested strategies (A and/or B) to the same trial data, running
#' through sequential interim analyses at calendar_times. Each strategy
#' terminates independently (GO or NO-GO), and continues only if still in
#' CONSIDER zone.
#'
#' @param trial_data Data.frame from simulate_biomarker_scenario().
#' @param n_b_pos_target Target B+ enrollment for PPoS computation.
#' @param interim_times Numeric vector of calendar times for interim analyses.
#' @param thresholds Named list with: theta_go, theta_consider, theta_stop, pi_stop.
#' @param record_trajectory Logical; if TRUE, return per-interim trajectory as attribute.
#' @param strategies Character vector of strategies to evaluate. Default c("A","B").
#'   Use "A" alone for BO calibration (skips conformal gate).
#' @param enable_rmst_disc Logical; if TRUE, compute RMST dual-criterion
#'   at interims where PPoS is GO or CONSIDER. Default FALSE (backward compat).
#' @param rmst_thresholds Named list with tau, delta, theta_disc for RMST.
#'   Default: RMST_DEFAULTS. Only used when enable_rmst_disc = TRUE.
#'
#' @return Data.frame with one row per strategy, columns:
#'   strategy, decision, reason, interim_stopped, calendar_time, ppos_final,
#'   post_futility, n_b_pos_at_decision, conformal_veto,
#'   ppos_prior_low, ppos_prior_mid, ppos_prior_high, prior_agree, ci_width.
#'   When enable_rmst_disc = TRUE, adds: post_rmst_floor, post_rmst_disc,
#'   rmst_disc_pass, rmst_bpos_mean, rmst_bneg_mean.
#'   If record_trajectory = TRUE, attr(result, "trajectory") contains per-interim details.
simulate_one_rep <- function(
    trial_data,
    n_b_pos_target,
    interim_times,
    thresholds,
    record_trajectory = FALSE,
    strategies = c("A", "B"),
    calibrator_c = 2,
    enable_rmst_disc = FALSE,
    rmst_thresholds = RMST_DEFAULTS
) {
  stopifnot(
    is.data.frame(trial_data),
    is.numeric(n_b_pos_target), length(n_b_pos_target) == 1L, n_b_pos_target > 0,
    is.numeric(interim_times), length(interim_times) >= 1L,
    is.list(thresholds),
    all(c("theta_go", "theta_stop") %in% names(thresholds)),
    # pi_stop only required when RMST is disabled (legacy PPoS-only path)
    enable_rmst_disc || "pi_stop" %in% names(thresholds)
  )

  # Extract thresholds
  theta_go   <- thresholds$theta_go
  theta_stop <- thresholds$theta_stop
  pi_stop    <- thresholds$pi_stop  # NULL when RMST-only (unused in that path)

  # --- Strategy tracking state ---
  strategies <- match.arg(strategies, c("A", "B"), several.ok = TRUE)
  n_strat    <- length(strategies)
  compute_conformal <- "B" %in% strategies

  terminated         <- rep(FALSE, n_strat)
  decision           <- rep(NA_character_, n_strat)
  reason             <- rep(NA_character_, n_strat)
  interim_stopped    <- rep(NA_integer_, n_strat)
  calendar_at_stop   <- rep(NA_real_, n_strat)
  ppos_final         <- rep(NA_real_, n_strat)
  post_futility_final <- rep(NA_real_, n_strat)
  n_b_pos_at_stop    <- rep(NA_integer_, n_strat)
  conformal_veto_flag <- rep(FALSE, n_strat)
  # Cache terminal snapshots to avoid re-slicing in post-hoc UQ loop
  terminal_snapshots  <- vector("list", n_strat)

  names(terminated) <- names(decision) <- names(reason) <- strategies
  names(interim_stopped) <- names(calendar_at_stop) <- names(ppos_final) <- strategies
  names(post_futility_final) <- names(n_b_pos_at_stop) <- names(conformal_veto_flag) <- strategies

  # --- RMST tracking state (only when enabled) ---
  rmst_floor_final   <- rep(NA_real_, n_strat)
  rmst_disc_final    <- rep(NA_real_, n_strat)
  rmst_disc_pass_flag <- rep(NA, n_strat)
  rmst_bpos_mean_final <- rep(NA_real_, n_strat)
  rmst_bneg_mean_final <- rep(NA_real_, n_strat)
  names(rmst_floor_final) <- names(rmst_disc_final) <- strategies
  names(rmst_disc_pass_flag) <- names(rmst_bpos_mean_final) <- names(rmst_bneg_mean_final) <- strategies

  # --- Trajectory storage ---
  trajectory_rows <- if (record_trajectory) list() else NULL

  # --- Interim analysis loop ---
  n_interims <- length(interim_times)

  for (k in seq_len(n_interims)) {

    # Skip if all strategies have terminated
    if (all(terminated)) break

    t_cal <- interim_times[k]

    # Slice data at this calendar time
    snapshot <- slice_data_at_calendar_time(trial_data, t_cal)

    # Count B+ patients enrolled
    n_b_pos_enrolled <- sum(snapshot$biomarker_status == "pos")

    # --- Insufficient data: record NA and continue ---
    if (n_b_pos_enrolled < MIN_BPOS_FOR_ANALYSIS) {
      if (record_trajectory) {
        traj_row_insuff <- data.frame(
          interim          = k,
          calendar_time    = t_cal,
          n_enrolled       = nrow(snapshot),
          n_b_pos          = n_b_pos_enrolled,
          ppos             = NA_real_,
          post_futility    = NA_real_,
          conformal_gate   = NA_character_,
          conformal_evalue = NA_real_,
          conformal_pval   = NA_real_,
          decision_A       = NA_character_,
          decision_B       = NA_character_,
          stringsAsFactors = FALSE
        )
        if (enable_rmst_disc) {
          traj_row_insuff$post_rmst_floor <- NA_real_
          traj_row_insuff$post_rmst_disc  <- NA_real_
          traj_row_insuff$rmst_disc_pass  <- NA
          traj_row_insuff$rmst_bpos_mean  <- NA_real_
          traj_row_insuff$rmst_bneg_mean  <- NA_real_
        }
        trajectory_rows[[k]] <- traj_row_insuff
      }
      next
    }

    # --- Compute shared quantities ONCE (not per-strategy) ---
    ppos     <- compute_ppos_biomarker(snapshot, n_b_pos_target)
    # Draw B+ posterior median samples ONCE; reuse for futility and CI width
    bpos_median_draws <- draw_bpos_median_posterior(snapshot)
    post_fut <- compute_posterior_futility(snapshot, median_draws = bpos_median_draws)

    # --- RMST dual-criterion (always computed when enabled for floor decisions) ---
    rmst_result <- NULL
    if (enable_rmst_disc) {
      # Save RNG state so RMST draws don't shift the stream for
      # subsequent conformal/trajectory computations
      rng_state <- .Random.seed
      rmst_result <- compute_dual_criterion(
        snapshot,
        tau            = rmst_thresholds$tau,
        delta          = rmst_thresholds$delta,
        theta_disc     = rmst_thresholds$theta_disc,
        rmst_null      = if (!is.null(rmst_thresholds$rmst_null)) rmst_thresholds$rmst_null else RMST_NULL,
        prior_strength = if (!is.null(rmst_thresholds$prior_strength)) rmst_thresholds$prior_strength else PPOS_DEFAULTS$prior_strength
      )
      .Random.seed <<- rng_state
    }

    # Compute conformal e-value for Strategy B (skip if B not requested)
    if (compute_conformal) {
      conformal <- tryCatch(
        compute_conformal_evalue(
          patient_data  = snapshot,
          analysis_time = t_cal,
          seed          = MASTER_SEED + k,
          calibrator_c  = calibrator_c
        ),
        error = function(e) {
          list(gate_decision = NA_character_, e_value = NA_real_,
               conformal_pval = NA_real_, log_e_value = NA_real_)
        }
      )
      conformal_decision <- conformal$gate_decision
    } else {
      conformal_decision <- NA_character_
    }

    # --- Apply decision logic per strategy ---
    interim_decisions <- rep(NA_character_, n_strat)
    names(interim_decisions) <- strategies

    for (s in strategies) {
      if (terminated[s]) {
        interim_decisions[s] <- "ALREADY_DONE"
        next
      }

      # --- Determine floor zone ---
      if (enable_rmst_disc && !is.null(rmst_result)) {
        # RMST-based floor
        rmst_floor_go   <- rmst_thresholds$theta_floor_go
        rmst_floor_stop <- rmst_thresholds$theta_floor_stop
        rmst_floor_val  <- rmst_result$post_rmst_floor
        # NA floor (insufficient PFS events for RMST) → CONSIDER (skip this interim)
        floor_go   <- !is.na(rmst_floor_val) && rmst_floor_val >= rmst_floor_go
        floor_nogo <- !is.na(rmst_floor_val) && rmst_floor_val < rmst_floor_stop
      } else {
        # Legacy PPoS-based floor
        floor_go   <- ppos >= theta_go
        floor_nogo <- ppos < theta_stop
      }

      # --- Check GO condition ---
      ppos_go <- floor_go

      if (s == "B" && ppos_go) {
        # Strategy B: GO requires conformal PASS (veto only applies when floor GO)
        if (!is.na(conformal_decision) && conformal_decision == "VETO") {
          # Conformal VETO overrides floor GO
          ppos_go <- FALSE
          conformal_veto_flag[s] <- TRUE
          # This is NOT a terminal NO-GO, just blocks this interim's GO
          # Trial continues to next interim
        }
      }

      # RMST discrimination gate: floor GO requires disc pass
      if (ppos_go && enable_rmst_disc && !is.null(rmst_result)) {
        dual <- classify_dual_decision("GO", rmst_result$disc_pass)
        if (dual$decision != "GO") {
          # Discrimination gate blocks GO -> CONSIDER
          ppos_go <- FALSE
          # Record RMST values but don't terminate
        }
      }

      if (ppos_go) {
        # GO is terminal
        s_idx <- match(s, strategies)
        terminated[s]          <- TRUE
        decision[s]            <- "GO"
        reason[s]              <- if (enable_rmst_disc) "go_dual_pass" else "go_ppos"
        interim_stopped[s]     <- k
        calendar_at_stop[s]    <- t_cal
        ppos_final[s]          <- ppos
        post_futility_final[s] <- post_fut
        n_b_pos_at_stop[s]     <- n_b_pos_enrolled
        terminal_snapshots[[s_idx]] <- snapshot
        if (enable_rmst_disc && !is.null(rmst_result)) {
          rmst_floor_final[s]     <- rmst_result$post_rmst_floor
          rmst_disc_final[s]      <- rmst_result$post_rmst_disc
          rmst_disc_pass_flag[s]  <- rmst_result$disc_pass
          rmst_bpos_mean_final[s] <- rmst_result$rmst_bpos_mean
          rmst_bneg_mean_final[s] <- rmst_result$rmst_bneg_mean
        }
        interim_decisions[s]   <- "GO"
        next
      }

      # --- Check NO-GO futility conditions (OR logic) ---
      if (enable_rmst_disc && !is.null(rmst_result)) {
        # RMST floor replaces PPoS floor; pi_stop belt-and-suspenders disabled
        ppos_futility <- floor_nogo
        pi_futility   <- FALSE
      } else {
        # Legacy: PPoS < theta_stop OR posterior futility > pi_stop
        ppos_futility <- ppos < theta_stop
        pi_futility   <- post_fut > pi_stop
      }

      if (ppos_futility) {
        s_idx <- match(s, strategies)
        terminated[s]          <- TRUE
        decision[s]            <- "NO-GO"
        reason[s]              <- if (enable_rmst_disc) "nogo_rmst_floor" else "nogo_ppos_futility"
        interim_stopped[s]     <- k
        calendar_at_stop[s]    <- t_cal
        ppos_final[s]          <- ppos
        post_futility_final[s] <- post_fut
        n_b_pos_at_stop[s]     <- n_b_pos_enrolled
        terminal_snapshots[[s_idx]] <- snapshot
        if (enable_rmst_disc && !is.null(rmst_result)) {
          rmst_floor_final[s]     <- rmst_result$post_rmst_floor
          rmst_disc_final[s]      <- rmst_result$post_rmst_disc
          rmst_disc_pass_flag[s]  <- rmst_result$disc_pass
          rmst_bpos_mean_final[s] <- rmst_result$rmst_bpos_mean
          rmst_bneg_mean_final[s] <- rmst_result$rmst_bneg_mean
        }
        interim_decisions[s]   <- "NO-GO"
        next
      }

      if (pi_futility) {
        s_idx <- match(s, strategies)
        terminated[s]          <- TRUE
        decision[s]            <- "NO-GO"
        reason[s]              <- "nogo_pi_futility"
        interim_stopped[s]     <- k
        calendar_at_stop[s]    <- t_cal
        ppos_final[s]          <- ppos
        post_futility_final[s] <- post_fut
        n_b_pos_at_stop[s]     <- n_b_pos_enrolled
        terminal_snapshots[[s_idx]] <- snapshot
        interim_decisions[s]   <- "NO-GO"
        next
      }

      # --- CONSIDER: continue monitoring ---
      interim_decisions[s] <- "CONSIDER"
    }

    # --- Record trajectory ---
    if (record_trajectory) {
      traj_row <- data.frame(
        interim        = k,
        calendar_time  = t_cal,
        n_enrolled     = nrow(snapshot),
        n_b_pos        = n_b_pos_enrolled,
        ppos           = ppos,
        post_futility  = post_fut,
        conformal_gate = if (is.na(conformal_decision)) NA_character_ else conformal_decision,
        conformal_evalue = if (compute_conformal && !is.null(conformal$e_value)) conformal$e_value else NA_real_,
        conformal_pval   = if (compute_conformal && !is.null(conformal$conformal_pval)) conformal$conformal_pval else NA_real_,
        decision_A     = if ("A" %in% strategies) interim_decisions["A"] else NA_character_,
        decision_B     = if ("B" %in% strategies) interim_decisions["B"] else NA_character_,
        stringsAsFactors = FALSE
      )
      # Add RMST columns when enabled
      if (enable_rmst_disc) {
        traj_row$post_rmst_floor <- if (!is.null(rmst_result)) rmst_result$post_rmst_floor else NA_real_
        traj_row$post_rmst_disc  <- if (!is.null(rmst_result)) rmst_result$post_rmst_disc else NA_real_
        traj_row$rmst_disc_pass  <- if (!is.null(rmst_result)) rmst_result$disc_pass else NA
        traj_row$rmst_bpos_mean  <- if (!is.null(rmst_result)) rmst_result$rmst_bpos_mean else NA_real_
        traj_row$rmst_bneg_mean  <- if (!is.null(rmst_result)) rmst_result$rmst_bneg_mean else NA_real_
      }
      trajectory_rows[[k]] <- traj_row
    }
  }

  # --- Default NO-GO at max interims for strategies still running ---
  for (s in strategies) {
    if (!terminated[s]) {
      s_idx <- match(s, strategies)
      terminated[s]          <- TRUE
      decision[s]            <- "NO-GO"
      reason[s]              <- "nogo_max_interims"
      interim_stopped[s]     <- n_interims
      calendar_at_stop[s]    <- interim_times[n_interims]
      # Use last available snapshot values
      last_snapshot <- slice_data_at_calendar_time(trial_data, interim_times[n_interims])
      terminal_snapshots[[s_idx]] <- last_snapshot
      n_b_pos_last  <- sum(last_snapshot$biomarker_status == "pos")
      if (n_b_pos_last >= MIN_BPOS_FOR_ANALYSIS) {
        bpos_med_last <- draw_bpos_median_posterior(last_snapshot)
        ppos_final[s]          <- compute_ppos_biomarker(last_snapshot, n_b_pos_target)
        post_futility_final[s] <- compute_posterior_futility(last_snapshot, median_draws = bpos_med_last)
        if (enable_rmst_disc) {
          rng_state <- .Random.seed
          rmst_last <- compute_dual_criterion(
            last_snapshot,
            tau            = rmst_thresholds$tau,
            delta          = rmst_thresholds$delta,
            theta_disc     = rmst_thresholds$theta_disc,
            rmst_null      = if (!is.null(rmst_thresholds$rmst_null)) rmst_thresholds$rmst_null else RMST_NULL,
            prior_strength = if (!is.null(rmst_thresholds$prior_strength)) rmst_thresholds$prior_strength else PPOS_DEFAULTS$prior_strength
          )
          .Random.seed <<- rng_state
          rmst_floor_final[s]     <- rmst_last$post_rmst_floor
          rmst_disc_final[s]      <- rmst_last$post_rmst_disc
          rmst_disc_pass_flag[s]  <- rmst_last$disc_pass
          rmst_bpos_mean_final[s] <- rmst_last$rmst_bpos_mean
          rmst_bneg_mean_final[s] <- rmst_last$rmst_bneg_mean
        }
      }
      n_b_pos_at_stop[s]     <- n_b_pos_last
    }
  }

  # --- Post-hoc UQ metrics at decision point ---
  # Computed ONLY once at termination (not every interim) for performance.
  ppos_prior_low   <- rep(NA_real_, n_strat)
  ppos_prior_mid   <- rep(NA_real_, n_strat)
  ppos_prior_high  <- rep(NA_real_, n_strat)
  prior_agree_flag <- rep(NA_integer_, n_strat)
  ci_width_val     <- rep(NA_real_, n_strat)

  for (s_idx in seq_along(strategies)) {
    s <- strategies[s_idx]
    # Reuse cached terminal snapshot (avoids redundant slice_data_at_calendar_time)
    snap <- terminal_snapshots[[s_idx]]
    if (is.null(snap)) next
    n_bpos_snap <- sum(snap$biomarker_status == "pos")
    if (n_bpos_snap < MIN_BPOS_FOR_ANALYSIS) next

    # U1: PPoS under 3 prior strengths
    ppos_vals <- vapply(PRIOR_SENSITIVITY_GRID, function(ps) {
      compute_ppos_biomarker(snap, n_b_pos_target, prior_strength = ps)
    }, numeric(1))
    ppos_prior_low[s_idx]  <- ppos_vals[1]
    ppos_prior_mid[s_idx]  <- ppos_vals[2]
    ppos_prior_high[s_idx] <- ppos_vals[3]

    # Agreement: all 3 priors produce same three-zone decision
    decisions_u1 <- vapply(ppos_vals, function(p) {
      classify_decision(p, theta_go, thresholds$theta_consider, theta_stop)
    }, character(1))
    prior_agree_flag[s_idx] <- as.integer(length(unique(decisions_u1)) == 1L)

    # U2: Posterior CI width — draw once, reuse median draws
    uq_median_draws <- draw_bpos_median_posterior(snap)
    ci_width_val[s_idx] <- compute_posterior_ci_width(snap, median_draws = uq_median_draws)
  }

  # --- Assemble result ---
  result <- data.frame(
    strategy            = strategies,
    decision            = decision,
    reason              = reason,
    interim_stopped     = interim_stopped,
    calendar_time       = calendar_at_stop,
    ppos_final          = ppos_final,
    post_futility       = post_futility_final,
    n_b_pos_at_decision = n_b_pos_at_stop,
    conformal_veto      = conformal_veto_flag,
    ppos_prior_low      = ppos_prior_low,
    ppos_prior_mid      = ppos_prior_mid,
    ppos_prior_high     = ppos_prior_high,
    prior_agree         = prior_agree_flag,
    ci_width            = ci_width_val,
    stringsAsFactors    = FALSE
  )

  # Add RMST columns when enabled (backward compat: absent when disabled)
  if (enable_rmst_disc) {
    result$post_rmst_floor <- rmst_floor_final
    result$post_rmst_disc  <- rmst_disc_final
    result$rmst_disc_pass  <- rmst_disc_pass_flag
    result$rmst_bpos_mean  <- rmst_bpos_mean_final
    result$rmst_bneg_mean  <- rmst_bneg_mean_final
  }

  # Attach trajectory if requested
  if (record_trajectory && length(trajectory_rows) > 0) {
    trajectory <- do.call(rbind, trajectory_rows)
    rownames(trajectory) <- NULL
    attr(result, "trajectory") <- trajectory
  }

  result
}


#' Simulate all replications for a single (truth, n_total, prevalence) cell
#'
#' Generates n_reps replications, applying requested strategies to identical
#' patient data per rep. Also selects exemplar reps spanning outcome types
#' and re-runs them with trajectory recording.
#'
#' @param truth_name One of "null", "weak", "threshold", "strong".
#' @param n_total Total arm enrollment (new parametrization).
#' @param prevalence Biomarker prevalence (new parametrization).
#' @param n_reps Number of replications.
#' @param seed Master seed for this cell (each rep uses seed * 10000 + rep_id).
#' @param interim_times Numeric vector of calendar times for interim analyses.
#' @param thresholds Named list with decision thresholds.
#' @param n_exemplars Maximum number of exemplar reps to collect trajectories for.
#' @param strategies Character vector of strategies. Default c("A", "B").
#' @param classification_error Biomarker misclassification rate (U3). Default 0.
#'
#' @return Named list with:
#'   \item{rep_results}{Data.frame with n_reps * n_strategies rows.}
#'   \item{trajectories}{List of trajectory data.frames for exemplar reps.}
simulate_one_cell <- function(
    truth_name,
    n_total,
    prevalence,
    n_reps,
    seed,
    interim_times,
    thresholds,
    n_exemplars = 10,
    strategies = c("A", "B"),
    classification_error = 0.0,
    enable_rmst_disc = FALSE,
    rmst_thresholds = RMST_DEFAULTS
) {
  stopifnot(
    is.character(truth_name), length(truth_name) == 1L,
    truth_name %in% names(BIOMARKER_SCENARIOS),
    is.numeric(n_total), length(n_total) == 1L, n_total > 0,
    is.numeric(prevalence), length(prevalence) == 1L,
    prevalence > 0, prevalence < 1,
    is.numeric(n_reps), length(n_reps) == 1L, n_reps >= 1,
    is.numeric(seed), length(seed) == 1L,
    is.numeric(interim_times), length(interim_times) >= 1L,
    is.list(thresholds),
    is.numeric(n_exemplars), length(n_exemplars) == 1L, n_exemplars >= 0,
    is.numeric(classification_error), length(classification_error) == 1L,
    classification_error >= 0, classification_error < 1
  )

  # n_b_pos_target for PPoS = expected B+ count under this design
  n_b_pos_target <- round(n_total * prevalence)

  # --- Run all reps (without trajectory) ---
  rep_seeds <- seed * 10000 + seq_len(n_reps)

  n_cores <- as.integer(Sys.getenv("MC_CORES", "1"))
  run_one <- function(rep_id) {
    rep_seed <- rep_seeds[rep_id]
    set.seed(rep_seed)
    trial_data <- simulate_biomarker_scenario_ntotal(
      truth_name, n_total = n_total, prevalence = prevalence
    )

    # Apply misclassification if non-zero (U3)
    if (classification_error > 0) {
      trial_data <- apply_misclassification(
        trial_data, classification_error, seed = rep_seed + 900000L
      )
    }

    # Record actual realized B+ count (stochastic)
    n_b_pos_actual <- sum(trial_data$biomarker_status == "pos")

    rep_result <- simulate_one_rep(
      trial_data        = trial_data,
      n_b_pos_target    = n_b_pos_target,
      interim_times     = interim_times,
      thresholds        = thresholds,
      record_trajectory = FALSE,
      strategies        = strategies,
      enable_rmst_disc  = enable_rmst_disc,
      rmst_thresholds   = rmst_thresholds
    )
    rep_result$rep_id         <- rep_id
    rep_result$n_b_pos_actual <- n_b_pos_actual
    rep_result
  }

  if (n_cores > 1L) {
    all_results <- parallel::mclapply(seq_len(n_reps), run_one, mc.cores = n_cores)
  } else {
    all_results <- lapply(seq_len(n_reps), run_one)
  }

  # Combine all rep results
  rep_results <- do.call(rbind, all_results)
  rownames(rep_results) <- NULL

  # Add cell identifiers
  rep_results$truth                <- truth_name
  rep_results$n_total              <- n_total
  rep_results$prevalence           <- prevalence
  rep_results$classification_error <- classification_error

  # --- Select exemplar reps for trajectory collection ---
  # Goal: span outcome types (GO, early NO-GO, max interims) for reference strategy
  ref_strategy <- if ("A" %in% strategies) "A" else strategies[1]
  strategy_a <- rep_results[rep_results$strategy == ref_strategy, ]

  # Identify outcome categories
  go_reps       <- strategy_a$rep_id[strategy_a$decision == "GO"]
  early_nogo    <- strategy_a$rep_id[strategy_a$reason %in% c("nogo_ppos_futility", "nogo_pi_futility", "nogo_rmst_floor")]
  max_int_reps  <- strategy_a$rep_id[strategy_a$reason == "nogo_max_interims"]

  # Sample up to n_exemplars / 3 from each category
  n_per_cat <- max(1, floor(n_exemplars / 3))

  exemplar_ids <- c(
    if (length(go_reps) > 0) head(sample(go_reps), min(n_per_cat, length(go_reps))) else integer(0),
    if (length(early_nogo) > 0) head(sample(early_nogo), min(n_per_cat, length(early_nogo))) else integer(0),
    if (length(max_int_reps) > 0) head(sample(max_int_reps), min(n_per_cat, length(max_int_reps))) else integer(0)
  )
  exemplar_ids <- unique(exemplar_ids)

  # Cap at n_exemplars
  if (length(exemplar_ids) > n_exemplars) {
    exemplar_ids <- head(exemplar_ids, n_exemplars)
  }

  # --- Re-run exemplar reps with trajectory recording ---
  trajectories <- vector("list", length(exemplar_ids))
  names(trajectories) <- paste0("rep_", exemplar_ids)

  for (i in seq_along(exemplar_ids)) {
    rep_id   <- exemplar_ids[i]
    rep_seed <- rep_seeds[rep_id]

    # Re-generate same data
    set.seed(rep_seed)
    trial_data <- simulate_biomarker_scenario_ntotal(
      truth_name, n_total = n_total, prevalence = prevalence
    )
    if (classification_error > 0) {
      trial_data <- apply_misclassification(
        trial_data, classification_error, seed = rep_seed + 900000L
      )
    }

    # Re-run with trajectory
    rep_result <- simulate_one_rep(
      trial_data        = trial_data,
      n_b_pos_target    = n_b_pos_target,
      interim_times     = interim_times,
      thresholds        = thresholds,
      record_trajectory = TRUE,
      strategies        = strategies,
      enable_rmst_disc  = enable_rmst_disc,
      rmst_thresholds   = rmst_thresholds
    )

    traj <- attr(rep_result, "trajectory")
    if (!is.null(traj)) {
      traj$rep_id <- rep_id
      traj$truth  <- truth_name
      trajectories[[i]] <- traj
    }
  }

  # Remove NULL trajectories
  trajectories <- trajectories[!vapply(trajectories, is.null, logical(1))]

  list(
    rep_results  = rep_results,
    trajectories = trajectories
  )
}
