# apply_constraint_buffer.R
# Helper function to apply constraint buffering for high-fidelity robustness
#
# Motivation: Low-fidelity simulations often underestimate Type I error and
# overestimate power. By internally optimizing to stricter targets, we increase
# the probability that the design will satisfy constraints at high fidelity.

#' Apply constraint buffering
#'
#' Adjusts constraint targets to account for fidelity bias. By default:
#' - Type I error: tightened by 2% (e.g., 0.10 -> 0.08)
#' - Power: increased by 2% (e.g., 0.80 -> 0.82)
#' - Other constraints: optionally buffered
#'
#' @param constraints Named list of constraints in bo_calibrate format
#' @param buffer_power Additive buffer for power constraint (default 0.02)
#' @param buffer_type1 Additive buffer for type1 constraint (default -0.02, i.e., subtract 2%)
#' @param buffer_pet Additive buffer for PET constraints (default 0.02)
#' @param verbose Logical; print buffering summary
#'
#' @return Modified constraints list with buffered targets
#' @export
apply_constraint_buffer <- function(constraints,
                                    buffer_power = 0.02,
                                    buffer_type1 = -0.02,
                                    buffer_pet = 0.02,
                                    verbose = TRUE) {

  buffered <- constraints
  original_targets <- list()

  # Apply buffer to power constraint
  if ("power" %in% names(constraints)) {
    original_targets$power <- as.numeric(constraints$power[2])
    buffered$power[2] <- as.numeric(constraints$power[2]) + buffer_power
    if (verbose) {
      cat("Power constraint buffered:", original_targets$power, "->", buffered$power[2],
          "(+", buffer_power, ")\n")
    }
  }

  # Apply buffer to Type I constraint
  if ("type1" %in% names(constraints)) {
    original_targets$type1 <- as.numeric(constraints$type1[2])
    buffered$type1[2] <- as.numeric(constraints$type1[2]) + buffer_type1  # buffer_type1 is negative
    if (verbose) {
      cat("Type I constraint buffered:", original_targets$type1, "->", buffered$type1[2],
          "(", buffer_type1, ")\n")
    }
  }

  # Apply buffer to PET constraints
  for (pet_name in c("PET_fut_null", "PET_eff_alt", "PET_fut_alt", "PET_eff_null")) {
    if (pet_name %in% names(constraints)) {
      original_targets[[pet_name]] <- as.numeric(constraints[[pet_name]][2])

      # Only buffer "ge" constraints (increase target)
      if (constraints[[pet_name]][1] == "ge") {
        buffered[[pet_name]][2] <- as.numeric(constraints[[pet_name]][2]) + buffer_pet
        if (verbose) {
          cat(pet_name, "constraint buffered:", original_targets[[pet_name]], "->",
              buffered[[pet_name]][2], "(+", buffer_pet, ")\n")
        }
      }
    }
  }

  if (verbose) {
    cat("\nBuffering applied to increase high-fidelity robustness.\n")
    cat("Targets shown are internal optimization goals; report original targets in manuscript.\n\n")
  }

  attr(buffered, "original_targets") <- original_targets
  attr(buffered, "buffers_applied") <- list(
    power = buffer_power,
    type1 = buffer_type1,
    pet = buffer_pet
  )

  return(buffered)
}

#' Get original (unbuffered) constraint targets
#'
#' Extracts the original constraint targets before buffering was applied.
#' Useful for reporting in manuscripts and validation.
#'
#' @param buffered_constraints Constraints list with buffering applied
#' @return List of original constraint targets
#' @export
get_original_targets <- function(buffered_constraints) {
  attr(buffered_constraints, "original_targets")
}

#' Example usage
#'
#' @examples
#' \dontrun{
#' # Original regulatory constraints
#' constraints_orig <- list(
#'   power = c("ge", 0.80),
#'   type1 = c("le", 0.10),
#'   PET_fut_null = c("ge", 0.60),
#'   PET_eff_alt = c("ge", 0.70)
#' )
#'
#' # Apply buffering (use these for bo_calibrate)
#' constraints_buffered <- apply_constraint_buffer(
#'   constraints_orig,
#'   buffer_power = 0.02,   # Power >= 0.82 internally
#'   buffer_type1 = -0.02,  # Type I <= 0.08 internally
#'   buffer_pet = 0.02      # PET >= 0.62, 0.72 internally
#' )
#'
#' # Run calibration with buffered constraints
#' fit <- bo_calibrate(
#'   sim_fun = my_sim,
#'   bounds = my_bounds,
#'   objective = "EN",
#'   constraints = constraints_buffered,  # Use buffered version
#'   ...
#' )
#'
#' # For reporting, use original targets
#' original_targets <- get_original_targets(constraints_buffered)
#' cat("Design calibrated to satisfy power >=", original_targets$power, "\n")
#' }
#' @name constraint_buffering
NULL
