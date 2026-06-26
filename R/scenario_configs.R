# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

#' scenario_configs.R
#' Centralized bounds, constraints, and adaptive transition logic for warmstart scenarios
#'
#' This module provides:
#' - Pre-specified bounds progression for different scenario types
#' - Adaptive bounds refinement based on previous stage results
#' - Constraint specifications for different calibration strategies
#' - Stage transition decision logic with zero-feasible handling
#'
#' NOTE: Bounds and configuration now flow from globals.yml (single source of truth).
#' See R/globals_loader.R for the loading logic.

library(tidyverse)

# Shared warmstart helpers
source("R/warmstart_utils.R")
source("R/dimension_scaling.R")
source("R/globals_loader.R")

# Load transition config from globals.yml (with fallback to hardcoded defaults)
.transition_config_from_globals <- get_transition_config_from_globals()

# Configurable parameters for stage transitions
# NOTE: These values are now loaded from globals.yml
TRANSITION_CONFIG <- list(
  # Clustering threshold: if param range < this fraction of bounds, fix it
  clustering_threshold = .transition_config_from_globals$clustering_threshold,

  # Default fixed parameters for trial types (from globals.yml)
  defaults = .transition_config_from_globals$defaults,

  # IQR expansion factor for adaptive bounds
  iqr_expansion = .transition_config_from_globals$iqr_expansion,

  # Minimum range as percentage of original bounds
  min_range_pct = .transition_config_from_globals$min_range_pct,

  # Zero-feasible handling
  zero_feasible = .transition_config_from_globals$zero_feasible
)

#' Get default weights and objective for scenario type
#'
#' A GENERAL TWO-STAGE DESIGN FRAMEWORK with unified loss function.
#'
#' This framework generalizes classical phase II design philosophies using a
#' unified loss function that separates sample size optimization from stopping
#' structure:
#'
#'   L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
#'
#' CONSTRAINT: When w_N < 1, require w_null + w_alt = 1
#'
#' The loss function has two components:
#' - w_N: Weight on maximum sample size (minimax-like behavior)
#' - (1 - w_N): Weight on expected sample size, distributed between:
#'   - w_null: Weight on EN under null hypothesis (ethical stopping)
#'   - w_alt: Weight on EN under alternative hypothesis (efficiency)
#'
#' STOPPING STRUCTURE (separate from objective):
#' The stopping_structure parameter controls interim stopping behavior:
#' - "futility_only": Only futility stopping (Simon's original)
#' - "bidirectional": Both futility AND efficacy stopping (Fleming's extension)
#'
#' OBJECTIVE FAMILIES AND THEIR WEIGHTS:
#'
#' 1. H0_OPTIMAL (Simon 1989): w_N=0.0, w_null=1.0, w_alt=0.0
#'    - Minimizes EN(p0) only (expected sample size under null)
#'    - Ethical rationale: "The ethical imperative for early termination occurs
#'      when the drug has low activity" (Simon, 1989)
#'    - Original Simon: futility_only stopping structure
#'
#' 2. MINIMAX (Simon 1989): w_N=1.0, w_null=NA, w_alt=NA
#'    - Minimizes maximum sample size N_max among all feasible designs
#'    - EN weights are irrelevant (set to NA) since w_N=1.0
#'    - Stopping structure can be either futility_only or bidirectional
#'
#' 3. BALANCED_EN: w_N=0.5, w_null=1.0, w_alt=0.0 (default)
#'    - Pareto balance between EN and max sample size
#'    - Jung et al. (2004) admissible designs concept
#'    - Default w_null=1.0 gives null-focused EN (like Simon)
#'    - Can adjust w_null/w_alt for different EN tradeoffs
#'
#' 4. H1_OPTIMAL (Mander & Thompson 2010): w_N=0.0, w_null=0.0, w_alt=1.0
#'    - Minimizes EN(p1) (expected sample size under alternative)
#'    - Useful when many novel agents are truly active
#'    - Substantial savings when drug effective, moderate cost under null
#'
#' LEGACY NAME MAPPING (for backward compatibility):
#' - "optimal" -> "H0_optimal"
#' - "admissible" -> "balanced_EN"
#' - "fleming" -> "balanced_EN" with stopping_structure="bidirectional"
#' - "alternative_optimal" -> "H1_optimal"
#'
#' @param scenario_type Character: "H0_optimal", "minimax", "balanced_EN", "H1_optimal"
#'   Legacy names also supported: "optimal", "admissible", "fleming", "alternative_optimal"
#' @param stopping_structure Character: "futility_only" or "bidirectional" (default)
#' @return List with w_N, w_null, w_alt, objective, use_soft_constraints,
#'   disable_interim_eff_stop, literature_anchor, description
#'
#' @references
#' - Simon R (1989). Optimal Two-Stage Designs for Phase II Clinical Trials.
#'   Controlled Clinical Trials 10:1-10.
#' - Fleming TR (1982). One-sample multiple testing procedure for phase II
#'   clinical trials. Biometrics 38:143-151.
#' - Jung SH et al. (2004). Admissible two-stage designs for phase II cancer
#'   clinical trials. Statistics in Medicine 23:561-569.
#' - Mander AP, Thompson SG (2010). Two-stage designs optimal under the
#'   alternative hypothesis for phase II cancer clinical trials.
#'   Contemporary Clinical Trials 31:572-578.
#'
get_scenario_defaults <- function(scenario_type = "optimal",
                                   stopping_structure = "bidirectional") {

 # ===========================================================================
 # LEGACY NAME HANDLING
 # Support both legacy names and new canonical names
 # Legacy names preserve their ORIGINAL weight configurations for backward compatibility
 # ===========================================================================

 # Validate inputs - accept BOTH legacy and new names
 valid_types <- c(
   # New canonical names
   "H0_optimal", "minimax", "balanced_EN", "H1_optimal",
   # Legacy names (preserved for backward compatibility)
   "optimal", "admissible", "fleming", "alternative_optimal"
 )
 scenario_type <- match.arg(scenario_type, valid_types)
 stopping_structure <- match.arg(stopping_structure, c("futility_only", "bidirectional"))

 # Fleming implies bidirectional stopping structure
 if (scenario_type == "fleming") {
   stopping_structure <- "bidirectional"
 }

 # Derive disable_interim_eff_stop from stopping_structure
 disable_interim_eff_stop <- (stopping_structure == "futility_only")

 # ===========================================================================
 # UNIFIED LOSS FUNCTION FRAMEWORK
 #
 # L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
 #
 # CONSTRAINT: When w_N < 1, require w_null + w_alt = 1
 #
 # NOTE: objective = "weighted_EN_N" for compatibility with existing simulators
 # The weights (w_N, w_null, w_alt) parameterize the computation.
 # ===========================================================================

 # Base configuration shared by all types
 base <- list(
   objective = "weighted_EN_N",  # Use existing metric name for compatibility
   use_soft_constraints = TRUE,
   disable_interim_eff_stop = disable_interim_eff_stop,
   stopping_structure = stopping_structure
 )

 # -------------------------------------------------------------------------
 # NEW CANONICAL NAMES (preferred for new scenarios)
 # -------------------------------------------------------------------------

 if (scenario_type == "H0_optimal") {
   # SIMON'S OPTIMAL (1989) - minimize EN(p0)
   return(modifyList(base, list(
     w_N = 0.0, w_null = 1.0, w_alt = 0.0,
     # Legacy compatibility: objective_weights for existing pipeline
     objective_weights = c(EN = 1.0, total_n = 0.0),
     literature_anchor = "Simon 1989",
     description = "H0-Optimal: minimize EN(p0)"
   )))

 } else if (scenario_type == "minimax") {
   # SIMON'S MINIMAX (1989) - minimize max N
   return(modifyList(base, list(
     w_N = 1.0, w_null = 0.5, w_alt = 0.5,  # EN weights don't matter when w_N=1
     objective_weights = c(EN = 0.0, total_n = 1.0),
     literature_anchor = "Simon 1989",
     description = "Minimax: minimize max N"
   )))

 } else if (scenario_type == "balanced_EN") {
   # NEW: Null-focused admissible (Jung's original definition)
   return(modifyList(base, list(
     w_N = 0.5, w_null = 1.0, w_alt = 0.0,
     objective_weights = c(EN = 0.5, total_n = 0.5),
     literature_anchor = "Jung et al. 2004",
     description = "Balanced-EN: Pareto EN(p0) vs N_max"
   )))

 } else if (scenario_type == "H1_optimal") {
   # MANDER-THOMPSON (2010) - minimize EN(p1)
   return(modifyList(base, list(
     w_N = 0.0, w_null = 0.0, w_alt = 1.0,
     objective_weights = c(EN = 1.0, total_n = 0.0),
     literature_anchor = "Mander & Thompson 2010",
     description = "H1-Optimal: minimize EN(p1)"
   )))

 # -------------------------------------------------------------------------
 # LEGACY NAMES (preserve original weight configurations)
 # -------------------------------------------------------------------------

 } else if (scenario_type == "optimal") {
   # Legacy: Simon's optimal
   return(modifyList(base, list(
     w_N = 0.0, w_null = 1.0, w_alt = 0.0,
     objective_weights = c(EN = 1.0, total_n = 0.0),
     literature_anchor = "Simon 1989",
     description = "Simon Optimal: minimize EN(p0)"
   )))

 } else if (scenario_type == "admissible") {
   # Legacy: BALANCED EN weighting (w_null=0.5, w_alt=0.5) - preserves original behavior
   return(modifyList(base, list(
     w_N = 0.5, w_null = 0.5, w_alt = 0.5,  # Original admissible used balanced EN
     objective_weights = c(EN = 0.5, total_n = 0.5),
     literature_anchor = "Jung et al. 2004",
     description = "Admissible: Pareto frontier [balanced EN]"
   )))

 } else if (scenario_type == "fleming") {
   # Legacy: Balanced EN with bidirectional stopping
   return(modifyList(base, list(
     w_N = 0.0, w_null = 0.5, w_alt = 0.5,  # Original fleming used balanced EN, no N weight
     objective_weights = c(EN = 1.0, total_n = 0.0),
     literature_anchor = "Fleming 1982",
     description = "Fleming: balanced EN with bidirectional stopping"
   )))

 } else if (scenario_type == "alternative_optimal") {
   # Legacy: Mander-Thompson
   return(modifyList(base, list(
     w_N = 0.0, w_null = 0.0, w_alt = 1.0,
     objective_weights = c(EN = 1.0, total_n = 0.0),
     literature_anchor = "Mander & Thompson 2010",
     description = "Alternative-Optimal: minimize EN(p1)"
   )))
 }

 stop("Invalid scenario_type: ", scenario_type)
}

#' Validate design weights
#'
#' Enforces constraint: when w_N < 1, require w_null + w_alt = 1
#'
#' @param w_N Weight on max sample size
#' @param w_null Weight on EN under null
#' @param w_alt Weight on EN under alternative
#' @return TRUE if valid, error otherwise
validate_design_weights <- function(w_N, w_null, w_alt) {
  if (w_N == 1.0) {
    # Minimax: EN weights are ignored
    return(TRUE)
  }

  if (is.na(w_null) || is.na(w_alt)) {
    stop("w_null and w_alt must be specified when w_N < 1")
  }

  if (abs(w_null + w_alt - 1.0) > 1e-12) {
    stop(sprintf("w_null + w_alt must equal 1.0, got %.6f + %.6f = %.6f",
                 w_null, w_alt, w_null + w_alt))
  }

  TRUE
}

#' Symmetric w_N regularizer for under-specified loss-function corners
#'
#' The loss L = w_N N_max + (1 - w_N)(w_0 E_0 + w_1 E_1) is under-specified
#' at both endpoints: at w_N = 0 the optimizer has no signal on N_max; at
#' w_N = 1 it has no signal on (E_0, E_1). In both cases, on flat ridges of
#' the active term, the calibrated value of the inert term reflects
#' search-path artifacts rather than philosophy intent. We clamp w_N to
#' [WN_REGULARIZER_MIN, 1 - WN_REGULARIZER_MIN] so that a small but non-zero
#' weight always exists on each axis. The value is calibrated to exceed
#' Monte Carlo noise on EN estimates by 3-4x at high-fidelity verification
#' (R = 5,000) while staying an order of magnitude below the smallest
#' admissible variant (w_N = 0.25). See Web Appendix D.2 of the paper.
WN_REGULARIZER_MIN <- 0.01

#' Apply the symmetric w_N regularizer
#'
#' Clamps w_N to [WN_REGULARIZER_MIN, 1 - WN_REGULARIZER_MIN]. NA/NULL
#' inputs default to 0 first, then are clamped up. Minimax (CSV w_N = 1)
#' is regularized to 1 - WN_REGULARIZER_MIN = 0.99, leaving 1% weight on
#' (w_0 E_0 + w_1 E_1) to break ties on the (eff, fut, beat, margin)
#' decision-rule tuple at the calibrated minimum N_max.
#'
#' For minimax CSV rows with w_0 = w_1 = NA (per the validity rule),
#' downstream callers in warmstart_wrappers.R already default these to 0.5
#' via the %||% operator, so no additional defaulting is needed here.
#'
#' @param w_N numeric, raw w_N from scenario CSV
#' @return numeric in [WN_REGULARIZER_MIN, 1 - WN_REGULARIZER_MIN]
apply_wn_regularizer <- function(w_N) {
  if (is.null(w_N) || is.na(w_N)) w_N <- 0
  pmin(pmax(w_N, WN_REGULARIZER_MIN), 1 - WN_REGULARIZER_MIN)
}

#' Compute design loss function
#'
#' L = w_N * N_max + (1 - w_N) * [w_null * EN(p0) + w_alt * EN(p1)]
#'
#' Applies apply_wn_regularizer() to w_N before evaluating the loss, so callers
#' with raw w_N from CSV automatically get the regularized value.
#'
#' @param EN_null Expected sample size under null
#' @param EN_alt Expected sample size under alternative
#' @param N_max Maximum sample size
#' @param w_N Weight on max sample size (regularized internally)
#' @param w_null Weight on EN under null (within EN term)
#' @param w_alt Weight on EN under alternative (within EN term)
#' @return Scalar loss value
compute_design_loss <- function(EN_null, EN_alt, N_max, w_N, w_null, w_alt) {
  w_N <- apply_wn_regularizer(w_N)
  # Note: with the symmetric regularizer, w_N is now strictly in
  # [WN_REGULARIZER_MIN, 1 - WN_REGULARIZER_MIN], so the prior
  # `if (w_N == 1.0) return(N_max)` minimax shortcut is unreachable.
  weighted_EN <- w_null * EN_null + w_alt * EN_alt
  loss <- w_N * N_max + (1 - w_N) * weighted_EN

  loss
}

#' Get bounds progression for a scenario type
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming",
#'   or "alternative_optimal"
#' @param trial_type Character: "single_arm" or "multi_arm"
#' @return List with stage1_bounds, stage2_bounds, stage3_bounds
#'
get_bounds_progression <- function(scenario_type, trial_type = "single_arm") {

  # Validate inputs - accept BOTH legacy and new canonical names
  valid_types <- c(
    # Legacy names
    "optimal", "minimax", "admissible", "fleming", "alternative_optimal",
    # New canonical names
    "H0_optimal", "H1_optimal", "balanced_EN"
  )
  scenario_type <- match.arg(scenario_type, valid_types)
  trial_type <- match.arg(trial_type, c("single_arm", "multi_arm"))

  # Map new canonical names to legacy names for bounds lookup
  # (bounds are defined using legacy names internally)
  canonical_to_legacy <- list(
    "H0_optimal" = "optimal",
    "H1_optimal" = "alternative_optimal",
    "balanced_EN" = "admissible"
  )
  if (scenario_type %in% names(canonical_to_legacy)) {
    scenario_type <- canonical_to_legacy[[scenario_type]]
  }

  # Map to bounds template
  # fleming and alternative_optimal use admissible bounds
  if (scenario_type %in% c("fleming", "alternative_optimal")) {
    scenario_type <- "admissible"
  }

  if (trial_type == "single_arm") {
    get_single_arm_bounds(scenario_type)
  } else {
    get_multi_arm_bounds(scenario_type)
  }
}

#' Single-arm bounds progression
#'
#' @details
#' BOUNDS WIDENED (2025-12-10): Union of Dec 7-8 and Dec 9 bounds.
#' Taking min(lower bounds) and max(upper bounds) for maximum flexibility.
#' Key insight: camhi scenarios need ev up to 30 and prior_strength down to 0.15
#' to achieve power >= 0.82 with type1 <= 0.08.
#'
#' Union bounds (all scenario types):
#' - total_n: [30, 120]
#' - eff: [0.85, 0.99]
#' - fut: [0.03, 0.40] (widened from 0.35, Jan 2026)
#' - ev: [5, 30] (optimal/admissible) or [8, 30] (minimax)
#' - beat: [2.0, 8.0]
#' - margin: [0.03, 0.40] (widened from 0.35, Jan 2026)
#' - prior_strength: [0.15, 0.60]
#' - n_intervals: [3, 10]
#'
get_single_arm_bounds <- function(scenario_type) {

  # Load bounds from globals.yml (single source of truth)
  # Falls back to hardcoded defaults if globals.yml unavailable
  # Note: Scenario-type adjustments (e.g., minimax ev lower bound) are
  # handled in get_bounds_from_globals() via apply_scenario_adjustments()
  get_bounds_from_globals(
    trial_type = "single_arm",
    scenario_type = scenario_type
  )
}

#' Multi-arm bounds progression
#'
#' Note: Parameter names (eff, fut, ev) match the unified simulator expectations
#' in sim_fun_evolveTrial_unified.R. Do not change these names without updating
#' the simulator mapping as well.
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming",
#'   or "alternative_optimal" (currently unused - bounds are same across types)
#'
#' @details
#' BOUNDS UPDATE (2025-12-09): Updated default bounds based on feasibility analysis
#' of 4,291 evaluations across 14 scenarios:
#' - Type I error is the dominant constraint (~48% fail rate)
#' - eff has r=-0.65 with type1 (most important for type I control)
#' - ev has r=-0.35 with type1 (second most important)
#'
#' Key changes from original bounds:
#' - eff: [0.95, 0.99] (was 0.90) - Higher threshold for type I control
#' - ev:  [8, 25] (was 20-35, then 10-25) - Lowered to enable early stopping
#' - fut: [0.20, 0.80] (was 0.25-0.70) - Wider range based on feasible region
#' - hr_margin: [0.00, 0.25] (was 0.00-0.20) - Widened, alt_optimal hit 0.190
#' - total_n: [80, 150] default, but can be overridden via CSV total_n_max column
#'   for weak effect scenarios (HR > 0.72) that need larger samples
#'
#' NOTE: For weak effect scenarios (HR > 0.72), set total_n_max=300 in CSV.
#'
get_multi_arm_bounds <- function(scenario_type) {

  # Load bounds from globals.yml (single source of truth)
  # Falls back to hardcoded defaults if globals.yml unavailable
  #
  # Parameter names (eff, fut, ev) must match sim_fun_evolveTrial_unified.R expectations.
  # CSV total_n_max can override for weak effect scenarios (HR > 0.72).
  get_bounds_from_globals(
    trial_type = "multi_arm",
    scenario_type = scenario_type
  )
}

#' Get constraints for scenario type
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming",
#'   or "alternative_optimal"
#' @param use_soft_constraints Logical: if TRUE (default), returns only regulatory
#'   constraints (power/type1) and relies on weighted objective for PET behavior.
#'   If FALSE, adds hard PET constraints for early stopping requirements.
#' @param use_buffer Logical: if TRUE (default), applies a buffer to constraints
#'   to improve high-fidelity verification success. Buffer is added to "ge"
#'   constraints (power, PET) and subtracted from "le" constraints (type1).
#' @param buffer Numeric: base buffer value (default 0.02 = 2%). This is the
#'   buffer applied at 500 reps. If fidelity_reps is provided, buffer scales
#'   with sqrt(500/fidelity_reps).
#' @param fidelity_reps Integer: number of Monte Carlo reps at low fidelity.
#'   If provided, buffer is scaled proportionally to SE (which is ~1/sqrt(n)).
#'   At 500 reps with buffer=0.02, this gives ~1 SE margin.
#'   At 200 reps, buffer becomes ~0.032; at 2000 reps, buffer becomes ~0.01.
#' @return Named list of constraints for bo_calibrate() with buffer info as attributes.
#'
#' @details
#' ## Constraint Buffering
#' To improve high-fidelity verification success, constraints are internally
#' tightened by a buffer amount. For reporting, use nominal targets
#' (power >= 0.80, type1 <= 0.10). The buffer accounts for Monte Carlo
#' variance at low fidelity:
#' - At 500 reps: SE(power) ≈ sqrt(0.8*0.2/500) ≈ 0.018
#' - Buffer of 0.02 provides ~1 SE margin
#'
#' ## Soft vs Hard Constraints
#' When use_soft_constraints = TRUE (default):
#'   - Returns only regulatory constraints: power >= 0.80+buffer, type1 <= 0.10-buffer
#'   - PET behavior is implicitly encouraged through the weighted EN/total_n objective
#'   - This aligns with regulatory requirements (only power/type1 matter for approval)
#'   - ALL design philosophies face the same constraints for fair comparison
#'
#' When use_soft_constraints = FALSE:
#'   - Returns regulatory constraints PLUS hard PET constraints:
#'     - PET_fut_null >= 0.30+buffer (reasonable futility stopping under null)
#'     - PET_eff_alt >= 0.30+buffer (reasonable efficacy stopping under alternative)
#'   - Use this mode for PET-constrained reruns after design philosophy comparison
#'
get_constraints <- function(scenario_type,
                            use_soft_constraints = TRUE,
                            use_buffer = NULL,
                            buffer = NULL,
                            fidelity_reps = NULL) {

  valid_types <- c("optimal", "minimax", "admissible", "fleming", "alternative_optimal")
  scenario_type <- match.arg(scenario_type, valid_types)

  # Check environment variables for buffer settings
  # BO_USE_BUFFER: "TRUE" or "FALSE" (default: FALSE - BPM smooths MC noise, buffer less needed)
  # BO_CONSTRAINT_BUFFER: numeric buffer value (default: 0.02)
  if (is.null(use_buffer)) {
    use_buffer <- as.logical(Sys.getenv("BO_USE_BUFFER", "FALSE"))
    # Handle invalid environment variable (e.g., "yes" instead of "TRUE")
    # Default to FALSE since BPM incumbent method smooths Monte Carlo variance
    if (is.na(use_buffer)) {
      warning("Invalid BO_USE_BUFFER environment variable, defaulting to FALSE")
      use_buffer <- FALSE
    }
  }
  if (is.null(buffer)) {
    buffer <- as.numeric(Sys.getenv("BO_CONSTRAINT_BUFFER", "0.02"))
    # Handle invalid environment variable (e.g., "invalid" instead of numeric)
    if (is.na(buffer)) {
      warning("Invalid BO_CONSTRAINT_BUFFER environment variable, defaulting to 0.02")
      buffer <- 0.02
    }
  }

  # Compute buffer based on fidelity if provided
  # SE for binomial proportion: sqrt(p(1-p)/n)
  # At p=0.5 (worst case): SE = 0.5/sqrt(n)
  # Buffer = k * SE where k is number of SEs (default ~1 SE for buffer=0.02 at 500 reps)
  # Validate fidelity_reps to prevent division by zero
  if (!is.null(fidelity_reps) && (fidelity_reps <= 0 || !is.finite(fidelity_reps))) {
    warning("fidelity_reps must be a positive finite number, got: ", fidelity_reps, ". Using default buffer.")
    fidelity_reps <- NULL  # Disable fidelity-based scaling
  }
  if (use_buffer && !is.null(fidelity_reps)) {
    # Scale buffer with sqrt(n_reps) relative to reference of 1000 reps
    # At 1000 reps: SE ≈ 0.016, so buffer=0.02 is ~1.3 SE
    # At 2000 reps: SE ≈ 0.011, so buffer should be ~0.014
    # At 5000 reps: SE ≈ 0.007, so buffer should be ~0.009
    reference_reps <- 1000
    buffer <- buffer * sqrt(reference_reps / fidelity_reps)
    buffer <- min(buffer, 0.05)  # Cap at 5% to avoid overly conservative constraints
  }

  # Apply buffer if enabled
  buffer_power <- if (use_buffer) buffer else 0
  buffer_type1 <- if (use_buffer) buffer else 0

  # Core regulatory constraints
  # Buffer accounts for Monte Carlo variance at low fidelity
  # Note: For reporting, use nominal targets (power >= 0.80, type1 <= 0.10)
  # These buffered targets are internal optimization goals only
  constraints <- list(
    power = c("ge", 0.80 + buffer_power),  # "ge" constraint: add buffer
    type1 = c("le", 0.10 - buffer_type1)   # "le" constraint: subtract buffer
  )

  # Add hard PET constraints only when use_soft_constraints = FALSE
  # This is used for PET-constrained reruns, not the initial design philosophy comparison
  if (!use_soft_constraints) {
    # PET constraints for explicit early stopping requirements
    # These ensure designs have reasonable stopping behavior:
    # - PET_fut_null: probability of stopping for futility under null (want high)
    # - PET_eff_alt: probability of stopping for efficacy under alternative (want high)
    # Apply same buffer logic: "ge" constraints get buffer added
    constraints$PET_fut_null <- c("ge", 0.30 + buffer_power)
    constraints$PET_eff_alt <- c("ge", 0.30 + buffer_power)
  }

  # Store buffer info as attribute for reference
  attr(constraints, "buffer_applied") <- use_buffer
  attr(constraints, "buffer_value") <- if (use_buffer) buffer else 0
  attr(constraints, "fidelity_reps") <- fidelity_reps

  constraints
}

#' Remove buffer from constraints to get original targets
#'
#' Reverses the buffer applied by get_constraints() to recover the original
#' nominal constraint values (e.g., power >= 0.80, type1 <= 0.10).
#' This is useful for high-fidelity validation where MC noise is minimal.
#'
#' @param constraints List of constraints with buffer_applied and buffer_value attributes
#' @return List of constraints with buffer removed
#'
#' @examples
#' # Get buffered constraints (power >= 0.82, type1 <= 0.08)
#' buffered <- get_constraints("admissible", fidelity_reps = 500)
#'
#' # Remove buffer for high-fidelity validation (power >= 0.80, type1 <= 0.10)
#' original <- unbuffer_constraints(buffered)
#'
unbuffer_constraints <- function(constraints) {
  buffer_applied <- attr(constraints, "buffer_applied", exact = TRUE)
  buffer_value <- attr(constraints, "buffer_value", exact = TRUE)

  # If no buffer was applied, return as-is
  if (is.null(buffer_applied) || !buffer_applied || is.null(buffer_value) || buffer_value == 0) {
    return(constraints)
  }

  # Create unbuffered copy
  unbuffered <- constraints

  for (name in names(constraints)) {
    constraint <- constraints[[name]]
    if (length(constraint) >= 2) {
      direction <- constraint[1]
      value <- as.numeric(constraint[2])

      # Reverse the buffer application
      if (direction == "ge") {
        # "ge" constraints had buffer added, so subtract it
        unbuffered[[name]] <- c(direction, as.character(value - buffer_value))
      } else if (direction == "le") {
        # "le" constraints had buffer subtracted, so add it back
        unbuffered[[name]] <- c(direction, as.character(value + buffer_value))
      }
      # Other constraint types (eq, etc.) pass through unchanged
    }
  }

  # Mark as unbuffered
  attr(unbuffered, "buffer_applied") <- FALSE
  attr(unbuffered, "buffer_value") <- 0
  attr(unbuffered, "fidelity_reps") <- NULL
  attr(unbuffered, "unbuffered_from") <- buffer_value  # Track original buffer for reference

  unbuffered
}

#' Analyze boundary-hitting and suggest bound widenings
#'
#' When Stage 1 finds 0 feasible designs, analyze where near-feasible designs
#' cluster and suggest widening bounds in promising directions.
#'
#' @param history Stage 1 history tibble with theta column
#' @param bounds Current bounds (named list)
#' @param constraints Constraint specifications
#' @param boundary_threshold Fraction of designs near bound to trigger widening (default 0.25)
#' @param top_k Number of near-feasible designs to analyze (default 20)
#' @param widen_pct Percentage to widen by (default 0.30 = 30%)
#' @param verbose Print diagnostics
#'
#' @return List with:
#'   - widened_bounds: Updated bounds with widenings applied
#'   - widenings: List of widening actions taken
#'   - diagnostics: Details about boundary analysis
#'
analyze_boundary_hitting <- function(
    history,
    bounds,
    constraints,
    boundary_threshold = 0.25,
    top_k = 20,
    widen_pct = 0.30,
    verbose = TRUE
) {

  widenings <- list()
  diagnostics <- list()

  if (nrow(history) == 0) {
    return(list(
      widened_bounds = bounds,
      widenings = widenings,
      diagnostics = list(skipped = TRUE, reason = "empty_history")
    ))
  }

  # Get near-feasible designs: sort by power (high) then type1 (low)
  near_feasible <- history %>%
    dplyr::arrange(dplyr::desc(power), type1) %>%
    utils::head(top_k)

  # Analyze each parameter
  for (param in names(bounds)) {
    lb <- bounds[[param]][1]
    ub <- bounds[[param]][2]
    range <- ub - lb

    # Extract parameter values from theta
    if ("theta" %in% names(near_feasible)) {
      values <- sapply(near_feasible$theta, function(t) {
        if (!is.null(t[[param]])) t[[param]] else NA_real_
      })
    } else if (param %in% names(near_feasible)) {
      values <- near_feasible[[param]]
    } else {
      next
    }

    values <- values[!is.na(values)]
    if (length(values) == 0) next

    # Check for boundary-hitting (within 10% of range from boundary)
    near_lb <- sum(values < lb + 0.10 * range) / length(values)
    near_ub <- sum(values > ub - 0.10 * range) / length(values)

    diagnostics[[param]] <- list(
      near_lb_frac = near_lb,
      near_ub_frac = near_ub,
      mean_value = mean(values),
      min_value = min(values),
      max_value = max(values)
    )

    # Suggest widening if many near-feasible designs hit boundary
    if (near_ub > boundary_threshold) {
      # Widen upper bound
      new_ub <- ub + widen_pct * range
      widenings[[param]] <- list(
        direction = "upper",
        old_bound = ub,
        new_bound = new_ub,
        reason = sprintf("%.0f%% of top-%d designs near upper bound", 100 * near_ub, top_k)
      )
      bounds[[param]] <- c(lb, new_ub)

      if (verbose) {
        cat(sprintf("  %s: Widening upper bound %.2f -> %.2f (%.0f%% near boundary)\n",
                    param, ub, new_ub, 100 * near_ub))
      }
    }

    if (near_lb > boundary_threshold) {
      # Widen lower bound (but respect natural minimums for some params)
      min_allowed <- switch(param,
        total_n = 20,   # Minimum reasonable sample size
        ev = 3,         # Minimum events
        0               # Default: can go to 0
      )
      new_lb <- max(min_allowed, lb - widen_pct * range)

      if (new_lb < lb) {
        widenings[[param]] <- list(
          direction = "lower",
          old_bound = lb,
          new_bound = new_lb,
          reason = sprintf("%.0f%% of top-%d designs near lower bound", 100 * near_lb, top_k)
        )
        bounds[[param]] <- c(new_lb, bounds[[param]][2])

        if (verbose) {
          cat(sprintf("  %s: Widening lower bound %.2f -> %.2f (%.0f%% near boundary)\n",
                      param, lb, new_lb, 100 * near_lb))
        }
      }
    }
  }

  # Special case: If power constraint is failing and total_n is in bounds,
  # consider widening total_n upper bound (more sample size generally helps power)
  power_constraint <- constraints[["power"]]
  if (!is.null(power_constraint) && length(power_constraint) >= 2) {
    power_target <- as.numeric(power_constraint[2])
    avg_power <- mean(near_feasible$power, na.rm = TRUE)

    if (avg_power < power_target && is.null(widenings[["total_n"]])) {
      # Power is low, suggest widening total_n upward
      if ("total_n" %in% names(bounds)) {
        old_ub <- bounds[["total_n"]][2]
        new_ub <- old_ub * (1 + widen_pct)

        widenings[["total_n"]] <- list(
          direction = "upper",
          old_bound = old_ub,
          new_bound = new_ub,
          reason = sprintf("Power (%.2f) below target (%.2f); larger N may help",
                          avg_power, power_target)
        )
        bounds[["total_n"]] <- c(bounds[["total_n"]][1], new_ub)

        if (verbose) {
          cat(sprintf("  total_n: Widening upper bound %.0f -> %.0f (power=%.2f < target=%.2f)\n",
                      old_ub, new_ub, avg_power, power_target))
        }
      }
    }
  }

  list(
    widened_bounds = bounds,
    widenings = widenings,
    diagnostics = diagnostics
  )
}

#' Adaptive stage transition with top-K bounds refinement
#'
#' Uses dimension-aware top-K selection to compute refined bounds:
#' 1. Select K best designs (feasible by objective, near-feasible by violation score)
#' 2. Compute per-parameter ranges from top-K with padding
#' 3. Apply minimum range constraints to prevent over-narrowing
#'
#' @param history Data frame from previous stage with columns: parameter names, objective, feasible
#' @param current_bounds List of current bounds (each element is c(lower, upper))
#' @param constraints Named list of constraints for violation scoring (e.g., list(power = c("ge", 0.80)))
#' @param trial_type Character: "single_arm" or "multi_arm"
#' @param config List: TRANSITION_CONFIG or custom override
#' @param profile Character: dimension scaling profile ("LITE" or "STRICT")
#' @param verbose Logical: print diagnostics?
#'
#' @return List with:
#'   - refined_bounds: narrowed bounds for next stage
#'   - fixed_params: named list of parameters to fix (if clustered)
#'   - diagnostics: analysis details
#'
adaptive_stage_transition <- function(history,
                                       current_bounds,
                                       constraints = NULL,
                                       trial_type = "single_arm",
                                       config = TRANSITION_CONFIG,
                                       profile = "LITE",
                                       verbose = TRUE) {

  # CRITICAL: Ensure theta is unpacked into parameter columns
  param_names <- names(current_bounds)
  history <- ensure_theta_unpacked(history, param_names, verbose = verbose)

  # Dimension scaling for top-K
  d <- length(param_names)
  thresholds <- compute_dimension_thresholds(d, profile)
  k_base <- thresholds$k_topk

  # Default constraints if not provided (with buffer for verification)
  if (is.null(constraints)) {
    constraints <- list(power = c("ge", 0.82), type1 = c("le", 0.08))
  } else {
    # CRITICAL: Flatten stage-specific constraints to flat format
    # Stage-specific format: list(stage1 = list(...), stage2 = list(...))
    # Flat format: list(power = c("ge", 0.80), type1 = c("le", 0.10))
    # The violation scoring functions expect flat format.
    constraints <- flatten_constraints(constraints)
  }

  # Count feasible designs
  n_feasible <- sum(history$feasible, na.rm = TRUE)

  # Initialize results
  refined_bounds <- current_bounds
  fixed_params <- list()
  diagnostics <- list(
    n_feasible = n_feasible,
    n_total = nrow(history),
    dimension = d,
    profile = profile,
    k_base = k_base,
    param_analysis = list()
  )

  # Case 1: Zero feasible designs
  if (n_feasible == 0) {
    if (verbose) {
      cat("\n⚠️  No feasible designs found. Using near-feasible designs for hints...\n")
    }

    # Use top-K selection with near-feasible designs
    top_k <- select_top_k_designs(
      history = history,
      constraints = constraints,
      k = k_base,
      near_feasible_threshold = 0.5  # More lenient for zero-feasible case
    )

    if (!is.null(top_k) && nrow(top_k) > 0) {
      refined_bounds <- refine_bounds_from_designs(
        designs = top_k,
        current_bounds = current_bounds,
        config = config,
        verbose = verbose
      )
      diagnostics$zero_feasible_strategy <- "top_k_near_feasible"
      diagnostics$n_designs_used <- nrow(top_k)
    } else {
      if (verbose) cat("  No near-feasible designs found. Keeping bounds unchanged.\n")
      diagnostics$zero_feasible_strategy <- "keep_bounds"
    }

    # CRITICAL: Ensure refined_bounds retains ALL parameters from current_bounds
    # This defensive check catches cases where refine_bounds_from_designs()
    # only processed a subset of parameters (e.g., if history didn't have all param columns)
    missing_bounds <- setdiff(param_names, names(refined_bounds))
    if (length(missing_bounds) > 0) {
      if (verbose) {
        cat("  Restoring missing bounds for:", paste(missing_bounds, collapse = ", "), "\n")
      }
      for (param in missing_bounds) {
        refined_bounds[[param]] <- current_bounds[[param]]
      }
      # Reorder to match original parameter order for downstream normalization
      refined_bounds <- refined_bounds[param_names]
    }

    return(list(
      refined_bounds = refined_bounds,
      fixed_params = fixed_params,
      diagnostics = diagnostics
    ))
  }

  # Case 2: Some feasible designs - use top-K selection
  # K = max(k_base, 2 × n_feasible) to ensure robust refinement
  k <- max(k_base, min(2 * n_feasible, nrow(history)))

  if (verbose) {
    cat(sprintf("\n  Selecting top %d designs from %d total (%d feasible, %dD problem)\n",
                k, nrow(history), n_feasible, d))
  }

  top_k <- select_top_k_designs(
    history = history,
    constraints = constraints,
    k = k
  )

  if (is.null(top_k) || nrow(top_k) == 0) {
    if (verbose) cat("  No designs selected. Keeping bounds unchanged.\n")
    return(list(
      refined_bounds = current_bounds,
      fixed_params = fixed_params,
      diagnostics = diagnostics
    ))
  }

  n_feasible_in_topk <- sum(top_k$feasible, na.rm = TRUE)
  diagnostics$n_designs_used <- nrow(top_k)
  diagnostics$n_feasible_in_topk <- n_feasible_in_topk

  if (verbose) {
    cat(sprintf("  Top-%d: %d feasible, %d near-feasible\n",
                nrow(top_k), n_feasible_in_topk, nrow(top_k) - n_feasible_in_topk))
  }

  # Refine bounds using top-K designs
  refined_bounds <- refine_bounds_from_designs(
    designs = top_k,
    current_bounds = current_bounds,
    config = config,
    verbose = verbose
  )

  # Check for parameter clustering (to fix parameters)
  for (param in param_names) {
    if (!param %in% names(top_k)) next

    values <- top_k[[param]]
    values <- values[!is.na(values)]
    if (length(values) == 0) next

    bound_range <- diff(current_bounds[[param]])
    value_range <- diff(range(values))
    clustering_frac <- value_range / bound_range

    diagnostics$param_analysis[[param]] <- list(
      range = value_range,
      bound_range = bound_range,
      clustering_frac = clustering_frac,
      mean = mean(values),
      median = median(values)
    )

    # Fix if clustered
    if (clustering_frac < config$clustering_threshold) {
      fixed_value <- median(values)
      fixed_params[[param]] <- fixed_value

      if (verbose) {
        cat(sprintf("  %s: FIXED at %.3f (range %.1f%% of bounds)\n",
                    param, fixed_value, 100 * clustering_frac))
      }
    }
  }

  # Add default fixed parameters if not already determined
  defaults <- config$defaults[[trial_type]]
  for (param_name in names(defaults)) {
    if (!param_name %in% names(fixed_params) && !param_name %in% names(refined_bounds)) {
      fixed_params[[param_name]] <- defaults[[param_name]]
      if (verbose) {
        cat(sprintf("  %s: FIXED at default %.3f\n", param_name, defaults[[param_name]]))
      }
    }
  }

  # Defensive: ensure refined_bounds retains all parameters from current_bounds
  missing_bounds <- setdiff(param_names, names(refined_bounds))
  if (length(missing_bounds) > 0) {
    if (verbose) {
      cat("  Restoring missing bounds for:", paste(missing_bounds, collapse = ", "), "\n")
    }
    for (param in missing_bounds) {
      refined_bounds[[param]] <- current_bounds[[param]]
    }
    # Reorder to match original parameter order for downstream normalization
    refined_bounds <- refined_bounds[param_names]
  }

  list(
    refined_bounds = refined_bounds,
    fixed_params = fixed_params,
    diagnostics = diagnostics
  )
}

#' Refine bounds from a set of designs (helper)
#'
#' @param designs Data frame of designs
#' @param current_bounds Current bounds
#' @param config Transition config
#' @param verbose Print progress
#' @return Refined bounds
#'
refine_bounds_from_designs <- function(designs, current_bounds, config, verbose = TRUE) {
  refined_bounds <- current_bounds

  for (param in names(current_bounds)) {
    if (!param %in% names(designs)) next

    values <- designs[[param]]
    values <- values[!is.na(values)]
    if (length(values) == 0) next

    # Compute range from designs
    param_min <- min(values)
    param_max <- max(values)
    param_range <- param_max - param_min

    # Original range for minimum constraint
    orig_lower <- current_bounds[[param]][1]
    orig_upper <- current_bounds[[param]][2]
    orig_range <- orig_upper - orig_lower

    # For capacity parameters, prefer lowering upper bound
    is_capacity_param <- param %in% c("total_n", "nmax", "n_max", "max_n", "max_total_n")

    # Apply IQR expansion as padding
    padding <- config$iqr_expansion * param_range

    if (is_capacity_param) {
      # Keep original lower, narrow from above
      new_lower <- orig_lower
      new_upper <- min(orig_upper, param_max + padding)
    } else {
      # Symmetric narrowing with padding
      new_lower <- max(orig_lower, param_min - padding)
      new_upper <- min(orig_upper, param_max + padding)
    }

    # Enforce minimum range
    new_range <- new_upper - new_lower
    min_range <- config$min_range_pct * orig_range

    if (new_range < min_range) {
      if (is_capacity_param) {
        new_upper <- min(orig_upper, new_lower + min_range)
      } else {
        center <- (param_min + param_max) / 2
        half_min <- min_range / 2
        new_lower <- max(orig_lower, center - half_min)
        new_upper <- min(orig_upper, center + half_min)
      }
      new_range <- new_upper - new_lower
    }

    refined_bounds[[param]] <- c(new_lower, new_upper)

    if (verbose) {
      reduction <- 100 * (1 - new_range / orig_range)
      cat(sprintf("  %s: [%.3f, %.3f] → [%.3f, %.3f] (%.0f%% reduction)\n",
                  param, orig_lower, orig_upper, new_lower, new_upper, reduction))
    }
  }

  refined_bounds
}

#' Handle zero feasible designs case
#'
#' Analyzes infeasible designs to provide hints for bounds refinement.
#' Strategies:
#' 1. Find "nearly feasible" designs (violated by small margins)
#' 2. Cluster infeasible designs and identify promising regions
#' 3. Analyze which constraints are most violated
#'
#' @return List with refined_bounds, strategy, violation_analysis
#'
handle_zero_feasible <- function(history, current_bounds, trial_type, config, verbose) {

  # Strategy 1: Find nearly feasible designs
  # For each constraint, compute violation margin
  constraint_cols <- grep("^(power|type1|PET_)", names(history), value = TRUE)

  if (length(constraint_cols) == 0) {
    if (verbose) cat("  No constraint columns found. Keeping bounds unchanged.\n")
    return(list(
      refined_bounds = current_bounds,
      strategy = "no_constraints_detected",
      violation_analysis = NULL
    ))
  }

  # Compute violation scores (higher = worse violation)
  violation_scores <- rep(0, nrow(history))
  violation_details <- list()

  for (col in constraint_cols) {
    # Assume constraints are encoded as attributes or we use heuristics
    # Power/PET should be >= threshold (violation if below)
    # Type1 should be <= threshold (violation if above)

    if (grepl("power|PET", col)) {
      # Want high values - assume threshold around 0.80 for power, 0.30 for PET
      threshold <- ifelse(grepl("power", col), 0.80, 0.30)
      violations <- pmax(0, threshold - history[[col]])
    } else if (grepl("type1", col)) {
      # Want low values - assume threshold 0.10
      threshold <- 0.10
      violations <- pmax(0, history[[col]] - threshold)
    } else {
      violations <- rep(0, nrow(history))
    }

    violation_scores <- violation_scores + violations
    violation_details[[col]] <- violations
  }

  # Find designs with smallest violations
  best_infeasible_idx <- order(violation_scores)[1:min(10, nrow(history))]
  best_infeasible <- history[best_infeasible_idx, , drop = FALSE]

  if (verbose) {
    cat(sprintf("  Analyzing %d least-violated designs...\n", nrow(best_infeasible)))
    cat(sprintf("  Mean violation score: %.3f\n", mean(violation_scores[best_infeasible_idx])))
  }

  # Note: Theta unpacking is NO LONGER needed here because adaptive_stage_transition()
  # now unpacks theta at the start (Bug #11 fix). Parameter columns are already present.
  param_names <- names(current_bounds)

  # Strategy 2: Cluster these designs and narrow bounds
  refined_bounds <- current_bounds

  for (param in param_names) {
    if (!param %in% names(best_infeasible)) next

    values <- best_infeasible[[param]]

    # Use more aggressive clustering threshold
    value_range <- diff(range(values, na.rm = TRUE))
    bound_range <- diff(current_bounds[[param]])
    clustering_frac <- value_range / bound_range

    if (clustering_frac < config$zero_feasible$cluster_threshold) {
      # Clustered infeasible hints - narrow aggressively
      param_mean <- mean(values, na.rm = TRUE)
      param_sd <- sd(values, na.rm = TRUE)

      new_lower <- max(current_bounds[[param]][1], param_mean - 1 * param_sd)
      new_upper <- min(current_bounds[[param]][2], param_mean + 1 * param_sd)

      refined_bounds[[param]] <- c(new_lower, new_upper)

      if (verbose) {
        cat(sprintf("  %s: Narrowed based on infeasible hints [%.3f, %.3f]\n",
                    param, new_lower, new_upper))
      }
    }
  }

  # SIMPLIFIED: Return refined bounds without complex violation_analysis
  # This avoids vctrs dimension mismatches when combining with other data
  list(
    refined_bounds = refined_bounds,
    fixed_params = list(),  # No parameters fixed in zero-feasible case
    strategy = "infeasible_hints",
    diagnostics = list(
      mean_violation = mean(violation_scores[best_infeasible_idx]),
      n_analyzed = length(best_infeasible_idx)
    )
  )
}

#' Flatten stage-specific constraints to a single constraint list
#'
#' Stage-specific constraints have the format:
#'   list(stage1 = list(power = ...), stage2 = list(...), stage3 = list(...))
#'
#' Flat constraints have the format:
#'   list(power = c("ge", 0.80), type1 = c("le", 0.10))
#'
#' This function detects stage-specific format and extracts Stage 1 constraints,
#' which are the core constraints used for violation scoring during transitions.
#'
#' @param constraints Named list of constraints (stage-specific or flat)
#' @return Flat constraint list suitable for compute_violation_score()
#'
flatten_constraints <- function(constraints) {
  if (is.null(constraints)) {
    return(NULL)
  }

  # Detect stage-specific format by checking if top-level names are stage keys
  stage_keys <- c("stage1", "stage2", "stage3")
  is_stage_specific <- any(stage_keys %in% names(constraints))

  if (is_stage_specific) {
    # Extract Stage 1 constraints (core constraints)
    # Fall back to stage2 or stage3 if stage1 is missing
    flat <- constraints$stage1 %||% constraints$stage2 %||% constraints$stage3

    if (is.null(flat)) {
      warning("[flatten_constraints] Stage-specific format detected but no valid stage found",
              immediate. = TRUE, call. = FALSE)
      return(NULL)
    }

    return(flat)
  }

  # Already flat - return as-is
  constraints
}

#' Get stage transition function factory
#'
#' Returns a closure that captures scenario-specific configuration.
#'
#' @param trial_type Character: "single_arm" or "multi_arm"
#' @param constraints Named list of constraints (e.g., list(power = c("ge", 0.80)))
#'   Can be flat or stage-specific format (automatically flattened for transitions)
#' @param config List: TRANSITION_CONFIG or custom override
#' @param profile Character: dimension scaling profile ("LITE" or "STRICT")
#'
#' @return Function with signature: function(history, current_bounds, verbose)
#'
get_stage_transition_fn <- function(
  trial_type = "single_arm",
  constraints = NULL,
  config = TRANSITION_CONFIG,
  profile = "LITE"
) {
  # Flatten stage-specific constraints to use Stage 1 constraints for transitions
  # This ensures compute_violation_score() receives the correct flat format
  flat_constraints <- flatten_constraints(constraints)

  function(history, current_bounds, verbose = TRUE) {
    adaptive_stage_transition(
      history = history,
      current_bounds = current_bounds,
      constraints = flat_constraints,
      trial_type = trial_type,
      config = config,
      profile = profile,
      verbose = verbose
    )
  }
}

# ==============================================================================
# HYBRID TRIAL BOUNDS AND CONSTRAINTS
# ==============================================================================

#' Get bounds progression for hybrid single-arm to between-arm trials
#'
#' Hybrid trials have parameters for:
#' - Phase 1 (Single-Arm): eff_sa, fut_sa, ev_sa, nmax_sa
#' - Conversion: pp_go, pp_nogo
#' - Phase 2 (Between-Arm): eff_ba, fut_ba, ev_ba, nmax_ba, hr_margin
#' - Structural: prior_strength, n_intervals
#' Note (Task 1.6): hr_threshold_sa is no longer calibrated (fixed at 1.0 in
#' the wrapper); hr_margin (delta_HR, the between-arm futility margin) is
#' calibrated in its place.
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming"
#' @return List with stage1_bounds, stage2_bounds, stage3_bounds
#'
#' @export
get_hybrid_bounds <- function(scenario_type = "optimal") {

  # Load bounds from globals.yml (single source of truth)
  # Falls back to hardcoded defaults if globals.yml unavailable
  #
  # SAMPLE SIZE SEMANTICS:
  # - nmax_sa: Per-arm cap during SA monitoring phase
  # - n_add_ba: ADDITIONAL patients per arm beyond SA (preferred)
  #   Mapped to nmax_ba = nmax_sa + n_add_ba before calling evolveTrial.
  #   Using n_add_ba avoids the implicit constraint nmax_ba >= nmax_sa in BO.
  # - nmax_ba: Absolute per-arm cap in BA phase (computed, not directly calibrated)
  #
  # Total trial size: max_N_total = 2 * (nmax_sa + n_add_ba)
  get_bounds_from_globals(
    trial_type = "hybrid",
    scenario_type = scenario_type
  )
}

#' Get constraints for hybrid trial calibration
#'
#' Hybrid trials have unique constraints:
#' - power: Overall power (SA or BA success)
#' - type1: Overall Type I error under global null
#' - type1_between: BA Type I error under null_between scenario
#' - P_conversion: Probability of proceeding to BA phase
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming"
#' @param use_soft_constraints Logical: if TRUE, only regulatory constraints
#' @param use_buffer Logical: if TRUE, applies buffer for MC variance
#' @param buffer Numeric: base buffer value (default 0.02)
#' @param fidelity_reps Integer: number of MC reps for buffer scaling
#' @param conversion_min Numeric: minimum P(conversion) constraint (default 0.10)
#'
#' @return Named list of constraints
#'
#' @export
get_hybrid_constraints <- function(scenario_type = "optimal",
                                    use_soft_constraints = TRUE,
                                    use_buffer = NULL,
                                    buffer = NULL,
                                    fidelity_reps = NULL,
                                    conversion_min = 0.50,
                                    P_convert_null_max = 0.10) {

  valid_types <- c("optimal", "minimax", "admissible", "fleming", "alternative_optimal")
  scenario_type <- match.arg(scenario_type, valid_types)

  # Check environment variables for buffer settings
  # NOTE (2025-12-24): Buffer disabled by default for hybrid trials because:
  # - Max achievable power is ~0.82, buffer pushes requirement to 0.82
  # - This leaves 0-1 feasible designs instead of 5-12
  # - Use BO_USE_BUFFER=TRUE to re-enable if needed
  if (is.null(use_buffer)) {
    use_buffer <- as.logical(Sys.getenv("BO_USE_BUFFER", "FALSE"))  # Changed default to FALSE
    if (is.na(use_buffer)) use_buffer <- FALSE
  }
  if (is.null(buffer)) {
    buffer <- as.numeric(Sys.getenv("BO_CONSTRAINT_BUFFER", "0.02"))
    if (is.na(buffer)) buffer <- 0.02
  }

  # Scale buffer with fidelity if provided
  if (use_buffer && !is.null(fidelity_reps) && fidelity_reps > 0) {
    reference_reps <- 1000
    buffer <- buffer * sqrt(reference_reps / fidelity_reps)
    buffer <- min(buffer, 0.05)
  }

  buffer_power <- if (use_buffer) buffer else 0
  buffer_type1 <- if (use_buffer) buffer else 0

  # Core constraints for hybrid trials
  # UPDATED 2026-02-17: Standardized constraints across all hybrid production runs:
  #   power >= 0.80 (was 0.78), type1_between <= 0.10 (was 0.08),
  #   P_conversion >= 0.50 (was 0.10), P_conversion_null <= 0.10 (was 0.50)
  constraints <- list(
    # Overall power (SA or BA success under alternative)
    power = c("ge", 0.80 + buffer_power),

    # Overall Type I error under global null
    type1 = c("le", 0.10 - buffer_type1),

    # BA-specific Type I error under null_between
    # (when both arms beat historical but are equal)
    # NOTE: Relaxed from 0.05 to 0.10 (2026-02-17) - allows more practical eff_ba
    type1_between = c("le", 0.10 - buffer_type1 / 2),

    # Minimum probability of conversion to BA phase
    # Ensures design meaningfully evaluates BA comparison
    P_conversion = c("ge", conversion_min + buffer_power),

    # Maximum probability of converting under null
    # Strict control: prevents wasting resources on BA when ineffective
    P_conversion_null = c("le", P_convert_null_max - buffer_type1)
  )

  # Additional constraints for non-soft mode
  if (!use_soft_constraints) {
    # SA stopping constraints
    constraints$P_eff_sa = c("le", 0.40)  # Don't exit SA too aggressively
    constraints$P_fut_sa_null = c("ge", 0.20 + buffer_power)  # Reasonable futility under null
  }

  # Store buffer info
  attr(constraints, "buffer_applied") <- use_buffer
  attr(constraints, "buffer_value") <- if (use_buffer) buffer else 0
  attr(constraints, "fidelity_reps") <- fidelity_reps

  constraints
}

#' Get hybrid scenario defaults for objective optimization
#'
#' @param scenario_type Character: "optimal", "minimax", "admissible", "fleming"
#' @return List with objective settings
#'
#' @export
get_hybrid_scenario_defaults <- function(scenario_type = "optimal") {

  valid_types <- c("optimal", "minimax", "admissible", "fleming", "alternative_optimal")
  scenario_type <- match.arg(scenario_type, valid_types)

  if (scenario_type == "optimal") {
    # Minimize expected total N under alternative
    list(
      w_null = 0.3,
      w_alt = 0.7,
      objective = "EN_total",
      objective_weights = c(EN = 1.0, total_n = 0.0),
      use_soft_constraints = TRUE,
      conversion_penalty_weight = 0.1,  # Penalize unnecessary conversions
      description = "Hybrid Optimal: minimize E[N_total] with alt-focus"
    )

  } else if (scenario_type == "minimax") {
    # Minimize maximum sample size (nmax_ba)
    list(
      w_null = 0.5,
      w_alt = 0.5,
      objective = "weighted_EN_N",
      objective_weights = c(EN = 0.0, total_n = 1.0),
      use_soft_constraints = TRUE,
      conversion_penalty_weight = 0.0,
      description = "Hybrid Minimax: minimize max sample size"
    )

  } else if (scenario_type == "fleming") {
    # Balanced EN across null and alternative
    list(
      w_null = 0.5,
      w_alt = 0.5,
      objective = "EN_total",
      objective_weights = c(EN = 1.0, total_n = 0.0),
      use_soft_constraints = TRUE,
      conversion_penalty_weight = 0.05,
      description = "Hybrid Fleming: balanced EN optimization"
    )

  } else if (scenario_type == "alternative_optimal") {
    # Minimize EN under alternative (maximize efficiency when effective)
    list(
      w_null = 0.0,
      w_alt = 1.0,
      objective = "EN_total",
      objective_weights = c(EN = 1.0, total_n = 0.0),
      use_soft_constraints = TRUE,
      conversion_penalty_weight = 0.0,
      description = "Hybrid Alt-Optimal: minimize EN(alt)"
    )

  } else {
    # Admissible - Pareto balance
    list(
      w_null = 0.5,
      w_alt = 0.5,
      objective = "weighted_EN_N",
      objective_weights = c(EN = 0.5, total_n = 0.5),
      use_soft_constraints = TRUE,
      conversion_penalty_weight = 0.1,
      description = "Hybrid Admissible: Pareto-optimal balance"
    )
  }
}

#' Extended get_bounds_progression for all trial types
#'
#' @param scenario_type Character: scenario type
#' @param trial_type Character: "single_arm", "multi_arm", or "hybrid"
#' @return List with stage1_bounds, stage2_bounds, stage3_bounds
#'
#' @export
get_bounds_progression_extended <- function(scenario_type, trial_type = "single_arm") {

  trial_type <- match.arg(trial_type, c("single_arm", "multi_arm", "hybrid"))

  if (trial_type == "hybrid") {
    get_hybrid_bounds(scenario_type)
  } else {
    get_bounds_progression(scenario_type, trial_type)
  }
}

#' Extended get_constraints for all trial types
#'
#' @param scenario_type Character: scenario type
#' @param trial_type Character: "single_arm", "multi_arm", or "hybrid"
#' @param ... Additional arguments passed to type-specific constraint function
#' @return Named list of constraints
#'
#' @export
get_constraints_extended <- function(scenario_type,
                                      trial_type = "single_arm",
                                      ...) {

  trial_type <- match.arg(trial_type, c("single_arm", "multi_arm", "hybrid"))

  if (trial_type == "hybrid") {
    get_hybrid_constraints(scenario_type, ...)
  } else {
    get_constraints(scenario_type, ...)
  }
}
