# Copyright (c) 2026. For not-for-profit research and educational use only; all
# other rights reserved. See the LICENSE file for full terms.

# Helper wrappers for sim_fun_evolveTrial
# Source this file before using the simulator in BO calibration

# Dual-scenario wrapper: runs both null and alternative
# Use this for calibrations with both power and type1 constraints
sim_fun_dual <- function(theta, fidelity = "low", seed = 2025, ...) {
  r_null <- sim_fun_evolveTrial(theta,
                                fidelity = fidelity,
                                scenario = "null",
                                seed = seed,
                                ...)
  r_alt <- sim_fun_evolveTrial(theta,
                               fidelity = fidelity,
                               scenario = "hr070",
                               seed = seed + 1000,
                               ...)

  combined <- c(
    power = unname(r_alt["power"]),
    type1 = unname(r_null["type1"]),
    EN = mean(c(r_null["EN"], r_alt["EN"])),
    ET = mean(c(r_null["ET"], r_alt["ET"]))
  )

  var_null <- attr(r_null, "variance")
  var_alt <- attr(r_alt, "variance")

  attr(combined, "variance") <- c(
    power = unname(var_alt["power"]),
    type1 = unname(var_null["type1"]),
    EN = mean(c(var_null["EN"], var_alt["EN"])),
    ET = mean(c(var_null["ET"], var_alt["ET"]))
  )
  attr(combined, "n_rep") <- attr(r_null, "n_rep")

  combined
}

# Alternative-only wrapper: for power-focused calibrations
sim_fun_power <- function(theta, fidelity = "low", seed = 2025, ...) {
  sim_fun_evolveTrial(theta,
                      fidelity = fidelity,
                      scenario = "hr070",
                      seed = seed,
                      ...)
}

# Null-only wrapper: for type1-focused calibrations
sim_fun_type1 <- function(theta, fidelity = "low", seed = 2025, ...) {
  sim_fun_evolveTrial(theta,
                      fidelity = fidelity,
                      scenario = "null",
                      seed = seed,
                      ...)
}
