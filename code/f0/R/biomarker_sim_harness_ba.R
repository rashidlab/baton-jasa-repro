##############################################################################
# biomarker_sim_harness_ba.R
#
# Core simulation functions for the between-arm (BA) biomarker promotion
# experiment. Provides calendar-time data slicing (preserving arm column),
# the inner interim analysis loop (simulate_one_rep_ba), and cell-level
# wrapper (simulate_one_cell_ba).
#
# Only runs Strategy A (interaction PPoS → three-zone decision). No conformal
# gate for BA (not meaningful for interaction tests).
#
# Dependencies:
#   - R/biomarker_utils_ba.R (BA_SCENARIOS, BA_INTERIM_SCHEDULE, BA_PRIOR_DEFAULTS,
#     MIN_EVENTS_FOR_INTERACTION, MIN_PATIENTS_PER_CELL, BA_PRIOR_SENSITIVITY_GRID)
#   - scripts/biomarker_promotion/sim_biomarker_data_ba.R (simulate_ba_scenario)
#   - scripts/biomarker_promotion/compute_interaction_ppos.R
#     (compute_interaction_ppos, classify_interaction_decision,
#      compute_interaction_ppos_sensitivity)
#
# Usage:
#   source("R/biomarker_sim_harness_ba.R")
#   result <- simulate_one_rep_ba(trial_data, n_per_arm_target = 65,
#                                  prevalence = 0.30,
#                                  interim_times = BA_INTERIM_SCHEDULE$interim_times,
#                                  thresholds = BA_PRIOR_DEFAULTS)
##############################################################################

# --- Null-coalescing operator (standalone scripts) ---
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# --- Source dependencies ---
source("R/biomarker_utils_ba.R")
source("scripts/biomarker_promotion/sim_biomarker_data_ba.R")
source("scripts/biomarker_promotion/compute_interaction_ppos.R")

# --- Constants ---

#' Master seed for reproducibility (same as SA)
BA_MASTER_SEED <- 2025


# --- Core Functions ---

#' Slice BA trial data at a calendar time point
#'
#' Filters trial data to patients enrolled by calendar_time, then re-computes
#' observed_time and event_status based on the calendar snapshot. Preserves
#' the arm column (required for interaction model fitting).
#'
#' @param trial_data Data.frame with columns: id, arm, biomarker_status,
#'   enroll_time, event_time, event_status, observed_time.
#' @param calendar_time Numeric calendar time (months from trial start).
#'
#' @return Data.frame with same columns, filtered to enrolled patients with
#'   re-computed observed_time and event_status. May have 0 rows.
slice_ba_data_at_calendar_time <- function(trial_data, calendar_time) {
  stopifnot(
    is.data.frame(trial_data),
    all(c("id", "arm", "biomarker_status", "enroll_time", "event_time") %in%
          names(trial_data)),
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
  enrolled$observed_time <- pmin(enrolled$event_time, time_on_study)
  enrolled$event_status  <- as.integer(enrolled$event_time <= time_on_study)

  enrolled
}


#' Check minimum data requirements for interaction model
#'
#' Verifies that there are enough total events and patients per cell
#' to fit a Cox PH interaction model without separation.
#'
#' @param snapshot Data.frame slice at calendar time.
#'
#' @return Logical; TRUE if data requirements are met.
.check_ba_data_requirements <- function(snapshot) {
  n_events <- sum(snapshot$event_status)
  if (n_events < MIN_EVENTS_FOR_INTERACTION) return(FALSE)

  # Check patients per cell
  cells <- table(snapshot$arm, snapshot$biomarker_status)
  if (any(dim(cells) < 2L)) return(FALSE)  # Missing arm or biomarker level
  if (any(cells < MIN_PATIENTS_PER_CELL)) return(FALSE)

  TRUE
}


#' Run a single BA replication through interim analysis
#'
#' Applies the interaction PPoS decision rule at each interim analysis.
#' Terminates with GO (PPoS >= theta_go) or NO-GO (PPoS < theta_stop).
#' Continues in CONSIDER zone until terminal decision or max interims.
#'
#' @param trial_data Data.frame from simulate_ba_scenario().
#' @param n_per_arm_target Target per-arm enrollment for PPoS computation.
#' @param prevalence Biomarker prevalence for PPoS computation.
#' @param interim_times Numeric vector of calendar times for interim analyses.
#' @param thresholds Named list with: theta_go, theta_stop.
#' @param record_trajectory Logical; if TRUE, return per-interim trajectory
#'   as attribute.
#'
#' @return Data.frame with one row, columns:
#'   decision, reason, interim_stopped, calendar_time, ppos_final,
#'   n_events_at_decision,
#'   ppos_prior_low, ppos_prior_mid, ppos_prior_high, prior_agree.
#'   If record_trajectory = TRUE, attr(result, "trajectory") contains details.
simulate_one_rep_ba <- function(
    trial_data,
    n_per_arm_target,
    prevalence,
    interim_times,
    thresholds,
    record_trajectory = FALSE
) {
  stopifnot(
    is.data.frame(trial_data),
    is.numeric(n_per_arm_target), length(n_per_arm_target) == 1L,
    n_per_arm_target > 0,
    is.numeric(prevalence), length(prevalence) == 1L,
    prevalence > 0, prevalence < 1,
    is.numeric(interim_times), length(interim_times) >= 1L,
    is.list(thresholds),
    all(c("theta_go", "theta_stop") %in% names(thresholds))
  )

  # Extract thresholds
  theta_go   <- thresholds$theta_go
  theta_stop <- thresholds$theta_stop
  theta_consider <- thresholds$theta_consider %||%
    ((theta_go + theta_stop) / 2)

  # --- Tracking state ---
  terminated       <- FALSE
  decision         <- NA_character_
  reason           <- NA_character_
  interim_stopped  <- NA_integer_
  calendar_at_stop <- NA_real_
  ppos_final       <- NA_real_
  n_events_at_stop <- NA_integer_

  # --- Trajectory storage ---
  trajectory_rows <- if (record_trajectory) list() else NULL

  # --- Interim analysis loop ---
  n_interims <- length(interim_times)

  for (k in seq_len(n_interims)) {
    if (terminated) break

    t_cal <- interim_times[k]

    # Slice data at this calendar time
    snapshot <- slice_ba_data_at_calendar_time(trial_data, t_cal)

    # Check minimum data requirements
    data_ok <- nrow(snapshot) > 0L && .check_ba_data_requirements(snapshot)

    if (!data_ok) {
      if (record_trajectory) {
        trajectory_rows[[k]] <- data.frame(
          interim       = k,
          calendar_time = t_cal,
          n_enrolled    = nrow(snapshot),
          n_events      = if (nrow(snapshot) > 0L) sum(snapshot$event_status) else 0L,
          ppos          = NA_real_,
          decision      = NA_character_,
          stringsAsFactors = FALSE
        )
      }
      next
    }

    # --- Compute interaction PPoS ---
    ppos <- compute_interaction_ppos(
      trial_data       = snapshot,
      n_per_arm_target = n_per_arm_target,
      prevalence       = prevalence
    )

    n_events_snapshot <- sum(snapshot$event_status)

    # Handle PPoS computation failure (model non-convergence)
    if (is.na(ppos)) {
      if (record_trajectory) {
        trajectory_rows[[k]] <- data.frame(
          interim       = k,
          calendar_time = t_cal,
          n_enrolled    = nrow(snapshot),
          n_events      = n_events_snapshot,
          ppos          = NA_real_,
          decision      = "INSUFFICIENT_DATA",
          stringsAsFactors = FALSE
        )
      }
      next
    }

    # --- Decision logic ---
    if (ppos >= theta_go) {
      terminated       <- TRUE
      decision         <- "GO"
      reason           <- "go_interaction_ppos"
      interim_stopped  <- k
      calendar_at_stop <- t_cal
      ppos_final       <- ppos
      n_events_at_stop <- n_events_snapshot
    } else if (ppos < theta_stop) {
      terminated       <- TRUE
      decision         <- "NO-GO"
      reason           <- "nogo_interaction_ppos"
      interim_stopped  <- k
      calendar_at_stop <- t_cal
      ppos_final       <- ppos
      n_events_at_stop <- n_events_snapshot
    }
    # else: CONSIDER zone, continue monitoring

    if (record_trajectory) {
      trajectory_rows[[k]] <- data.frame(
        interim       = k,
        calendar_time = t_cal,
        n_enrolled    = nrow(snapshot),
        n_events      = n_events_snapshot,
        ppos          = ppos,
        decision      = if (terminated) decision else "CONSIDER",
        stringsAsFactors = FALSE
      )
    }
  }

  # --- Default NO-GO at max interims if still running ---
  if (!terminated) {
    terminated       <- TRUE
    decision         <- "NO-GO"
    reason           <- "nogo_max_interims"
    interim_stopped  <- n_interims
    calendar_at_stop <- interim_times[n_interims]

    last_snapshot <- slice_ba_data_at_calendar_time(trial_data,
                                                     interim_times[n_interims])
    n_events_at_stop <- sum(last_snapshot$event_status)
    if (.check_ba_data_requirements(last_snapshot)) {
      ppos_final <- compute_interaction_ppos(
        trial_data       = last_snapshot,
        n_per_arm_target = n_per_arm_target,
        prevalence       = prevalence
      )
    }
  }

  # --- Post-hoc UQ: prior sensitivity at decision point ---
  ppos_prior_low   <- NA_real_
  ppos_prior_mid   <- NA_real_
  ppos_prior_high  <- NA_real_
  prior_agree_flag <- NA_integer_

  snap_final <- slice_ba_data_at_calendar_time(trial_data, calendar_at_stop)
  if (nrow(snap_final) > 0L && .check_ba_data_requirements(snap_final)) {
    uq <- compute_interaction_ppos_sensitivity(
      trial_data       = snap_final,
      n_per_arm_target = n_per_arm_target,
      prevalence       = prevalence,
      theta_go         = theta_go,
      theta_consider   = theta_consider,
      theta_stop       = theta_stop
    )
    ppos_prior_low   <- uq$ppos_values[1]
    ppos_prior_mid   <- uq$ppos_values[2]
    ppos_prior_high  <- uq$ppos_values[3]
    prior_agree_flag <- as.integer(uq$prior_agree)
  }

  # --- Assemble result ---
  result <- data.frame(
    decision            = decision,
    reason              = reason,
    interim_stopped     = interim_stopped,
    calendar_time       = calendar_at_stop,
    ppos_final          = ppos_final,
    n_events_at_decision = n_events_at_stop,
    ppos_prior_low      = ppos_prior_low,
    ppos_prior_mid      = ppos_prior_mid,
    ppos_prior_high     = ppos_prior_high,
    prior_agree         = prior_agree_flag,
    stringsAsFactors    = FALSE
  )

  # Attach trajectory if requested
  if (record_trajectory && length(trajectory_rows) > 0) {
    trajectory <- do.call(rbind, trajectory_rows)
    rownames(trajectory) <- NULL
    attr(result, "trajectory") <- trajectory
  }

  result
}


#' Simulate all replications for a single (truth, n_per_arm, prevalence) cell
#'
#' Generates n_reps replications and runs simulate_one_rep_ba() on each.
#' Also selects exemplar reps spanning outcome types and re-runs them with
#' trajectory recording.
#'
#' @param truth_name One of "null", "weak", "strong".
#' @param n_per_arm Number of patients per treatment arm.
#' @param prevalence Biomarker prevalence.
#' @param n_reps Number of replications.
#' @param seed Master seed for this cell.
#' @param interim_times Numeric vector of calendar times for interim analyses.
#' @param thresholds Named list with decision thresholds.
#' @param n_exemplars Maximum number of exemplar reps for trajectories.
#'
#' @return Named list with:
#'   \item{rep_results}{Data.frame with n_reps rows.}
#'   \item{trajectories}{List of trajectory data.frames for exemplar reps.}
simulate_one_cell_ba <- function(
    truth_name,
    n_per_arm,
    prevalence,
    n_reps,
    seed,
    interim_times,
    thresholds,
    n_exemplars = 10
) {
  stopifnot(
    is.character(truth_name), length(truth_name) == 1L,
    truth_name %in% names(BA_SCENARIOS),
    is.numeric(n_per_arm), length(n_per_arm) == 1L, n_per_arm > 0,
    is.numeric(prevalence), length(prevalence) == 1L,
    prevalence > 0, prevalence < 1,
    is.numeric(n_reps), length(n_reps) == 1L, n_reps >= 1,
    is.numeric(seed), length(seed) == 1L,
    is.numeric(interim_times), length(interim_times) >= 1L,
    is.list(thresholds),
    is.numeric(n_exemplars), length(n_exemplars) == 1L, n_exemplars >= 0
  )

  # --- Run all reps ---
  rep_seeds <- seed * 10000 + seq_len(n_reps)

  n_cores <- as.integer(Sys.getenv("MC_CORES", "1"))
  run_one <- function(rep_id) {
    rep_seed <- rep_seeds[rep_id]
    set.seed(rep_seed)
    trial_data <- simulate_ba_scenario(
      truth_name, n_per_arm = n_per_arm, prevalence = prevalence
    )

    rep_result <- simulate_one_rep_ba(
      trial_data       = trial_data,
      n_per_arm_target = n_per_arm,
      prevalence       = prevalence,
      interim_times    = interim_times,
      thresholds       = thresholds,
      record_trajectory = FALSE
    )
    rep_result$rep_id <- rep_id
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
  rep_results$truth      <- truth_name
  rep_results$n_per_arm  <- n_per_arm
  rep_results$prevalence <- prevalence

  # --- Select exemplar reps for trajectory collection ---
  go_reps      <- rep_results$rep_id[rep_results$decision == "GO"]
  early_nogo   <- rep_results$rep_id[rep_results$reason == "nogo_interaction_ppos"]
  max_int_reps <- rep_results$rep_id[rep_results$reason == "nogo_max_interims"]

  n_per_cat <- max(1, floor(n_exemplars / 3))

  exemplar_ids <- c(
    if (length(go_reps) > 0) head(sample(go_reps), min(n_per_cat, length(go_reps)))
    else integer(0),
    if (length(early_nogo) > 0) head(sample(early_nogo), min(n_per_cat, length(early_nogo)))
    else integer(0),
    if (length(max_int_reps) > 0) head(sample(max_int_reps), min(n_per_cat, length(max_int_reps)))
    else integer(0)
  )
  exemplar_ids <- unique(exemplar_ids)
  if (length(exemplar_ids) > n_exemplars) {
    exemplar_ids <- head(exemplar_ids, n_exemplars)
  }

  # --- Re-run exemplar reps with trajectory recording ---
  trajectories <- vector("list", length(exemplar_ids))
  names(trajectories) <- paste0("rep_", exemplar_ids)

  for (i in seq_along(exemplar_ids)) {
    rep_id   <- exemplar_ids[i]
    rep_seed <- rep_seeds[rep_id]

    set.seed(rep_seed)
    trial_data <- simulate_ba_scenario(
      truth_name, n_per_arm = n_per_arm, prevalence = prevalence
    )

    rep_result <- simulate_one_rep_ba(
      trial_data        = trial_data,
      n_per_arm_target  = n_per_arm,
      prevalence        = prevalence,
      interim_times     = interim_times,
      thresholds        = thresholds,
      record_trajectory = TRUE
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
