#' Option B: Group Sequential PP Monitoring for Hybrid Trials
#'
#' EXPERIMENTAL/LEGACY: This file implements an alternative R-based hybrid trial
#' simulation for comparison/validation purposes. Production code uses
#' evolveTrial::compute_hybrid_oc_rcpp().
#'
#' SAMPLE SIZE SEMANTICS (aligned with evolveTrial canonical definitions):
#' - nmax_sa: Per-arm cap during SA (single-arm) monitoring phase
#' - nmax_ba: ABSOLUTE per-arm cap in BA (between-arm) phase
#'            This means nmax_ba must be >= nmax_sa
#' - n_add_ba: User-facing alias = nmax_ba - nmax_sa (additional patients per arm)
#'
#' This implements the alternative design where:
#' - PP(Exp > Ref) is monitored continuously from ev_sa onwards
#' - GO decision based on PP threshold (not SA efficacy)
#' - SA efficacy tracked for fallback success
#' - Multiple chances for PP to cross threshold

library(tidyverse)

#' Compute maximum total patients from per-arm cap and randomization probabilities
#' @param nmax_ba Per-arm cap (absolute, not additional)
#' @param randomization_probs Vector of randomization probabilities (default 1:1)
#' @return Integer total patient capacity
compute_max_total_n_local <- function(nmax_ba, randomization_probs = c(0.5, 0.5)) {
  if (is.null(randomization_probs) || length(randomization_probs) == 0) {
    randomization_probs <- c(0.5, 0.5)
  }
  as.integer(ceiling(nmax_ba / min(randomization_probs)))
}

#' Simulate a single hybrid trial under Option B
#'
#' @param theta Design parameters (must include pp_go, pp_futility, pp_go_final)
#' @param base_args Base trial configuration
#' @param scenario_params Scenario parameters (medians, etc.)
#' @param scenario_type One of "alternative", "null_global", "null_between"
#' @param seed Random seed
#'
#' @return List with trial outcome and metrics
simulate_hybrid_option_b <- function(theta, base_args, scenario_params,
                                      scenario_type = "alternative",
                                      seed = NULL) {

  if (!is.null(seed)) set.seed(seed)


  # Extract thresholds with defaults
  pp_go <- theta$pp_go %||% 0.80
  pp_go_final <- theta$pp_go_final %||% 0.70
  pp_futility <- theta$pp_futility %||% 0.15
  eff_sa <- theta$eff_sa %||% 0.90
  fut_sa <- theta$fut_sa %||% 0.10
  eff_ba <- theta$eff_ba %||% 0.95
  fut_ba <- theta$fut_ba %||% 0.05
  ev_sa <- theta$ev_sa %||% 15
  ev_ba <- theta$ev_ba %||% 20
  nmax_sa <- theta$nmax_sa %||% 80

  # Support both nmax_ba (absolute cap) and n_add_ba (additional patients) with precedence
  n_add_ba <- theta$n_add_ba
  nmax_ba_raw <- theta$nmax_ba

  if (!is.null(n_add_ba) && !is.na(n_add_ba)) {
    # n_add_ba provided - compute nmax_ba
    nmax_ba <- as.integer(nmax_sa + n_add_ba)
    # Check for conflict
    if (!is.null(nmax_ba_raw) && !is.na(nmax_ba_raw)) {
      if (as.integer(nmax_ba_raw) != nmax_ba) {
        stop(sprintf(
          "Conflict: n_add_ba=%d implies nmax_ba=%d, but nmax_ba=%d was also provided.",
          n_add_ba, nmax_ba, nmax_ba_raw
        ))
      }
    }
  } else if (!is.null(nmax_ba_raw) && !is.na(nmax_ba_raw)) {
    # Only nmax_ba provided - use directly
    nmax_ba <- as.integer(nmax_ba_raw)
  } else {
    # Neither provided - use default
    nmax_ba <- 150L
  }

  # VALIDATION: nmax_ba must be >= nmax_sa (it's an absolute cap, not additional)
  if (nmax_ba < nmax_sa) {
    stop(sprintf(
      "Invalid sample size: nmax_ba (%d) < nmax_sa (%d). %s%s",
      nmax_ba, nmax_sa,
      "nmax_ba is the ABSOLUTE per-arm cap in BA phase and must be >= nmax_sa. ",
      "If you want to specify additional patients, use n_add_ba parameter."
    ))
  }

  # hr_threshold_sa: SA efficacy requires median > hist_median/hr_threshold
  # Default 0.8 means 25% improvement required (matches Rcpp implementation)
  hr_threshold_sa <- theta$hr_threshold_sa %||% 0.8

  # ev_conversion: SEPARATE information threshold for conversion consideration
  # This is the key innovation - decouple conversion timing from SA efficacy
  # Default to 1.5x ev_sa to ensure enough information for reliable PP
ev_conversion <- theta$ev_conversion %||% ceiling(ev_sa * 1.5)

  # Get true medians based on scenario
  historical_median <- scenario_params$historical_median %||% 6
  weibull_shape <- scenario_params$weibull_shape %||% 1

  if (scenario_type == "null_global") {
    # null_global: exp = HC (no treatment effect), ref = standard of care
    # This aligns with the Rcpp implementation after the 2024-12-24 fix
    ref_median <- scenario_params$ref_median %||% 9
    exp_median <- historical_median
  } else if (scenario_type == "null_between") {
    improvement <- scenario_params$null_between_improvement %||% 1.25
    ref_median <- historical_median * improvement
    exp_median <- historical_median * improvement
  } else {
    ref_median <- scenario_params$ref_median %||% 9
    exp_median <- scenario_params$exp_median %||% 9
  }

  # Generate patient data

  # FIXED: Use nmax_ba as absolute per-arm cap (not additive)
  # compute_max_total_n_local() generalizes for unequal randomization
  randomization_probs <- base_args$randomization_probs %||% c(0.5, 0.5)
  n_max_total <- compute_max_total_n_local(nmax_ba, randomization_probs)
  accrual_rate <- base_args$overall_accrual_rate %||% 5

  # Enrollment times
  enrollment_times <- cumsum(rexp(n_max_total, rate = accrual_rate))

  # Arm assignments using configured randomization probabilities
  # FIXED: Honor randomization_probs instead of hardcoded 1:1
  arm_assignments <- sample(c("Reference", "Experimental"), n_max_total, replace = TRUE,
                            prob = randomization_probs)

  # Generate survival times using Weibull
  calc_scale <- function(median, shape) median / (log(2)^(1/shape))

  survival_times <- sapply(1:n_max_total, function(i) {
    if (arm_assignments[i] == "Reference") {
      rweibull(1, shape = weibull_shape, scale = calc_scale(ref_median, weibull_shape))
    } else {
      rweibull(1, shape = weibull_shape, scale = calc_scale(exp_median, weibull_shape))
    }
  })

  # Event times (absolute)
  event_times <- enrollment_times + survival_times

  # Historical hazard for SA comparison
  hist_hazard <- log(2) / historical_median

  # Track state
  sa_efficacy_reached <- FALSE
  sa_efficacy_time <- NA
  converted <- FALSE
  conversion_time <- NA
  pp_at_conversion <- NA
  ba_efficacy <- FALSE
  ba_futility <- FALSE
  final_outcome <- NA
  stop_reason <- NA

  n_enrolled_ref <- 0
  n_enrolled_exp <- 0
  current_time <- 0

  # SA Phase: Group sequential PP monitoring
  look_interval <- 1  # months between looks
  max_sa_time <- nmax_sa / (accrual_rate / 2)  # approximate time to enroll nmax_sa per arm

  sa_phase_complete <- FALSE

  while (!sa_phase_complete && current_time < max_sa_time * 2) {
    current_time <- current_time + look_interval

    # Who is enrolled by now?
    enrolled_mask <- enrollment_times <= current_time
    n_enrolled_ref <- sum(enrolled_mask & arm_assignments == "Reference")
    n_enrolled_exp <- sum(enrolled_mask & arm_assignments == "Experimental")

    # Check if we've hit nmax_sa per arm
    if (n_enrolled_ref >= nmax_sa && n_enrolled_exp >= nmax_sa) {
      # Cap enrollment
      n_enrolled_ref <- nmax_sa
      n_enrolled_exp <- nmax_sa
    }

    # Count events by current time
    events_ref <- sum(enrolled_mask & arm_assignments == "Reference" &
                       event_times <= current_time)
    events_exp <- sum(enrolled_mask & arm_assignments == "Experimental" &
                       event_times <= current_time)
    total_events <- events_ref + events_exp

    # Need ev_sa events to start decision making
    if (total_events < ev_sa) next

    # Compute SA efficacy (Exp vs Historical) - for tracking/fallback
    # Using Bayesian posterior with Gamma-Poisson model
    if (events_exp > 0 && n_enrolled_exp > 0) {
      # Exposure time for experimental arm (person-time at risk)
      enrolled_exp_mask <- enrolled_mask & arm_assignments == "Experimental"
      time_at_risk <- pmin(
        survival_times[enrolled_exp_mask],
        current_time - enrollment_times[enrolled_exp_mask]
      )
      time_at_risk <- pmax(time_at_risk, 0)  # Ensure non-negative
      exp_exposure <- sum(time_at_risk)

      if (exp_exposure > 0) {
        # Posterior for lambda_exp: Gamma(a + events, b + exposure)
        # Prior: Gamma(0.1, 0.1) - weakly informative
        prior_a <- 0.1
        prior_b <- 0.1
        post_a <- prior_a + events_exp
        post_b <- prior_b + exp_exposure

        # P(HR < hr_threshold_sa) = P(lambda_exp < hist_hazard * hr_threshold_sa)
        # lambda_exp ~ Gamma(post_a, post_b)
        # With hr_threshold_sa = 0.8, we require 25% improvement in median
        # (matches Rcpp implementation)
        p_sa_eff <- pgamma(hist_hazard * hr_threshold_sa, shape = post_a, rate = post_b)

        if (p_sa_eff >= eff_sa && !sa_efficacy_reached) {
          sa_efficacy_reached <- TRUE
          sa_efficacy_time <- current_time
        }
      }
    }

    # Compute PP(Exp beats Ref) - the key decision metric
    # Using Bayesian posterior comparison
    if (events_ref > 0 && events_exp > 0) {
      # Compute exposure times properly
      enrolled_ref_mask <- enrolled_mask & arm_assignments == "Reference"
      enrolled_exp_mask <- enrolled_mask & arm_assignments == "Experimental"

      ref_time_at_risk <- pmin(
        survival_times[enrolled_ref_mask],
        current_time - enrollment_times[enrolled_ref_mask]
      )
      ref_time_at_risk <- pmax(ref_time_at_risk, 0)
      ref_exposure <- sum(ref_time_at_risk)

      exp_time_at_risk <- pmin(
        survival_times[enrolled_exp_mask],
        current_time - enrollment_times[enrolled_exp_mask]
      )
      exp_time_at_risk <- pmax(exp_time_at_risk, 0)
      exp_exposure <- sum(exp_time_at_risk)

      if (ref_exposure > 0 && exp_exposure > 0) {
        # Posterior parameters
        prior_a <- 0.1
        prior_b <- 0.1

        post_a_ref <- prior_a + events_ref
        post_b_ref <- prior_b + ref_exposure
        post_a_exp <- prior_a + events_exp
        post_b_exp <- prior_b + exp_exposure

        # P(lambda_exp < lambda_ref) via Monte Carlo
        n_mc <- 2000
        lambda_ref_samples <- rgamma(n_mc, shape = post_a_ref, rate = post_b_ref)
        lambda_exp_samples <- rgamma(n_mc, shape = post_a_exp, rate = post_b_exp)
        p_exp_better <- mean(lambda_exp_samples < lambda_ref_samples)

        # PP: Predictive probability of success at end of trial
        # Use current posterior P as approximation, with information adjustment
        # More events = more certainty = PP closer to current P
        expected_final_events <- nmax_ba * 2 * 0.7
        info_frac <- min(1, total_events / expected_final_events)

        # PP calculation: current estimate with uncertainty reduction
        # If p_exp_better > 0.5, PP will be higher (trending toward 1)
        # If p_exp_better < 0.5, PP will be lower (trending toward 0)
        # At info_frac = 1, PP = p_exp_better
        # At info_frac = 0.5, PP is more moderate

        # Simple predictive model: PP = f(current_p, info_frac)
        # Using beta-binomial predictive approximation
        if (info_frac > 0.1) {
          # Effective sample size
          eff_n <- total_events
          future_n <- max(1, expected_final_events - total_events)

          # Beta posterior approximation for p_exp_better
          alpha_post <- p_exp_better * eff_n + 1
          beta_post <- (1 - p_exp_better) * eff_n + 1

          # Predictive probability: P(final_p > 0.5 | current data)
          # Using beta CDF
          pp_go_current <- 1 - pbeta(0.5, alpha_post, beta_post)
        } else {
          pp_go_current <- 0.5  # Not enough info
        }
      } else {
        p_exp_better <- 0.5
        pp_go_current <- 0.5
      }

      # Determine threshold based on information
      at_nmax <- (n_enrolled_ref >= nmax_sa && n_enrolled_exp >= nmax_sa)
      current_pp_go_threshold <- if (at_nmax) pp_go_final else pp_go

      # KEY CHANGE: Only consider conversion when we have enough information
      # ev_conversion is the tunable information threshold, separate from SA efficacy
      if (total_events < ev_conversion && !at_nmax) {
        # Not enough information yet - continue accumulating
        # SA efficacy is still tracked above, but conversion decision waits
        next
      }

      # Decision logic (only reached when total_events >= ev_conversion or at_nmax)
      if (pp_go_current >= current_pp_go_threshold) {
        # GO to BA phase
        converted <- TRUE
        conversion_time <- current_time
        pp_at_conversion <- pp_go_current
        sa_phase_complete <- TRUE
      } else if (pp_go_current <= pp_futility) {
        # Futility for BA comparison
        if (sa_efficacy_reached) {
          # Fallback: beat HC but can't beat Ref
          final_outcome <- "sa_success_nogo"
          stop_reason <- sprintf("PP=%.3f < futility, but SA efficacy reached", pp_go_current)
        } else {
          final_outcome <- "futility"
          stop_reason <- sprintf("PP=%.3f < futility, no SA efficacy", pp_go_current)
        }
        sa_phase_complete <- TRUE
      } else if (at_nmax) {
        # At max N, must decide
        if (sa_efficacy_reached) {
          final_outcome <- "sa_success_nogo"
          stop_reason <- sprintf("At nmax_sa, PP=%.3f < pp_go_final, SA efficacy reached", pp_go_current)
        } else {
          final_outcome <- "max_n_no_decision"
          stop_reason <- sprintf("At nmax_sa, PP=%.3f in gray zone, no SA efficacy", pp_go_current)
        }
        sa_phase_complete <- TRUE
      }
      # else: continue enrolling
    }

    # Safety check: if at nmax without enough events, wait or stop
    if (n_enrolled_ref >= nmax_sa && n_enrolled_exp >= nmax_sa && !sa_phase_complete) {
      if (current_time > max_sa_time * 1.5) {
        final_outcome <- "max_time_sa"
        stop_reason <- "Max time in SA without decision"
        sa_phase_complete <- TRUE
      }
    }
  }

  # BA Phase (if converted)
  if (converted) {
    # Continue enrolling up to nmax_ba per arm
    ba_start_time <- conversion_time
    max_ba_time <- ba_start_time + nmax_ba / (accrual_rate / 2)

    ba_phase_complete <- FALSE

    while (!ba_phase_complete && current_time < max_ba_time * 2) {
      current_time <- current_time + look_interval

      # Who is enrolled by now?
      enrolled_mask <- enrollment_times <= current_time
      n_enrolled_ref_total <- min(sum(enrolled_mask & arm_assignments == "Reference"), nmax_ba)
      n_enrolled_exp_total <- min(sum(enrolled_mask & arm_assignments == "Experimental"), nmax_ba)

      # Count events
      events_ref <- sum(enrolled_mask & arm_assignments == "Reference" &
                         event_times <= current_time &
                         cumsum(arm_assignments == "Reference")[enrolled_mask & arm_assignments == "Reference"] <= nmax_ba)
      events_exp <- sum(enrolled_mask & arm_assignments == "Experimental" &
                         event_times <= current_time &
                         cumsum(arm_assignments == "Experimental")[enrolled_mask & arm_assignments == "Experimental"] <= nmax_ba)

      total_events_ba <- events_ref + events_exp

      if (total_events_ba < ev_ba) next

      # Compute P(Exp beats Ref)
      if (events_ref > 0 && events_exp > 0) {
        # Simple log-rank style comparison
        log_hr <- log(events_exp / events_ref)  # Simplified
        se_log_hr <- sqrt(1/events_exp + 1/events_ref)
        p_exp_better <- pnorm(-log_hr / se_log_hr)

        if (p_exp_better >= eff_ba) {
          ba_efficacy <- TRUE
          final_outcome <- "ba_efficacy"
          stop_reason <- sprintf("BA efficacy: P(Exp>Ref)=%.3f >= %.3f", p_exp_better, eff_ba)
          ba_phase_complete <- TRUE
        } else if (p_exp_better <= fut_ba) {
          ba_futility <- TRUE
          final_outcome <- "ba_futility"
          stop_reason <- sprintf("BA futility: P(Exp>Ref)=%.3f <= %.3f", p_exp_better, fut_ba)
          ba_phase_complete <- TRUE
        }
      }

      # Check if at max N
      if (n_enrolled_ref_total >= nmax_ba && n_enrolled_exp_total >= nmax_ba) {
        if (!ba_phase_complete) {
          # Final analysis
          if (events_ref > 0 && events_exp > 0) {
            log_hr <- log(events_exp / events_ref)
            se_log_hr <- sqrt(1/events_exp + 1/events_ref)
            p_exp_better <- pnorm(-log_hr / se_log_hr)

            if (p_exp_better >= eff_ba) {
              ba_efficacy <- TRUE
              final_outcome <- "ba_efficacy"
              stop_reason <- "BA efficacy at final analysis"
            } else {
              final_outcome <- "ba_max_n_no_efficacy"
              stop_reason <- sprintf("BA max N reached, P(Exp>Ref)=%.3f < %.3f", p_exp_better, eff_ba)
            }
          }
          ba_phase_complete <- TRUE
        }
      }
    }
  }

  # Determine success
  is_success <- (final_outcome == "ba_efficacy") ||
    (final_outcome == "sa_success_nogo")

  is_ba_success <- (final_outcome == "ba_efficacy")

  list(
    scenario_type = scenario_type,
    is_success = is_success,
    is_ba_success = is_ba_success,
    sa_efficacy_reached = sa_efficacy_reached,
    converted = converted,
    pp_at_conversion = pp_at_conversion,
    ba_efficacy = ba_efficacy,
    ba_futility = ba_futility,
    final_outcome = final_outcome,
    stop_reason = stop_reason,
    n_enrolled_ref = n_enrolled_ref,
    n_enrolled_exp = n_enrolled_exp,
    total_n = n_enrolled_ref + n_enrolled_exp,
    conversion_time = conversion_time,
    final_time = current_time
  )
}


#' Run multiple simulations and compute operating characteristics
#'
#' @param theta Design parameters
#' @param base_args Base configuration
#' @param scenario_params Scenario parameters
#' @param n_sims Number of simulations
#' @param seed Random seed
#'
#' @return List with operating characteristics for each scenario
run_option_b_simulations <- function(theta, base_args, scenario_params,
                                      n_sims = 500, seed = 12345,
                                      parallel = TRUE, n_cores = NULL) {

  if (is.null(n_cores)) n_cores <- parallel::detectCores() - 1

  scenarios <- c("alternative", "null_global", "null_between")

  results <- list()

  for (scenario in scenarios) {
    cat(sprintf("  Running %d sims for %s scenario...\n", n_sims, scenario))

    if (parallel && n_cores > 1) {
      cl <- parallel::makeCluster(n_cores)
      on.exit(parallel::stopCluster(cl), add = TRUE)

      parallel::clusterExport(cl, c("simulate_hybrid_option_b", "theta",
                                     "base_args", "scenario_params", "scenario"),
                               envir = environment())
      parallel::clusterEvalQ(cl, library(tidyverse))

      sim_results <- parallel::parLapply(cl, 1:n_sims, function(i) {
        simulate_hybrid_option_b(theta, base_args, scenario_params,
                                  scenario_type = scenario,
                                  seed = seed + i)
      })

      parallel::stopCluster(cl)
      on.exit(NULL)
    } else {
      sim_results <- lapply(1:n_sims, function(i) {
        simulate_hybrid_option_b(theta, base_args, scenario_params,
                                  scenario_type = scenario,
                                  seed = seed + i)
      })
    }

    # Aggregate results
    df <- bind_rows(sim_results)

    results[[scenario]] <- list(
      success_rate = mean(df$is_success),
      ba_success_rate = mean(df$is_ba_success),
      conversion_rate = mean(df$converted),
      sa_efficacy_rate = mean(df$sa_efficacy_reached),
      mean_n = mean(df$total_n),
      mean_time = mean(df$final_time),
      outcomes = table(df$final_outcome)
    )
  }

  # Summary
  list(
    power = results$alternative$success_rate,
    type1 = results$null_global$success_rate,
    type1_between = results$null_between$ba_success_rate,
    P_conversion_alt = results$alternative$conversion_rate,
    P_conversion_null = results$null_global$conversion_rate,
    P_conversion_null_between = results$null_between$conversion_rate,
    EN_alt = results$alternative$mean_n,
    EN_null = results$null_global$mean_n,
    results_by_scenario = results
  )
}
