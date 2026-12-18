# quick_mode_config.R
# Configuration system for quick testing vs standard production runs
#
# Usage:
#   config <- get_run_config()
#   bo_calibrate(..., budget = config$budget, fidelity_levels = config$fidelity_levels, ...)

#' Get run configuration based on environment variables
#'
#' Detects QUICK_MODE environment variable or specific BO_* variables
#' to determine whether to use quick testing configuration or standard production.
#'
#' @return List with configuration parameters:
#'   - mode: "quick" or "standard"
#'   - budget: Number of BO evaluations
#'   - n_init: Number of initial design points
#'   - batch_size: Batch size for parallel evaluations
#'   - fidelity_levels: Named vector of Monte Carlo replications
#'   - fidelity_costs: Named vector of relative costs
#'   - validation_reps: High-fidelity validation replications
#'   - bootstrap_samples: Number of bootstrap samples for CIs
#'   - benchmark_replicates: Number of replicates for benchmark comparisons
#'   - grid_size: Grid search size for benchmarks
#'   - reliability_calibrations: Number of calibrations for reliability analysis
#'   - reliability_validation: Validation replications for reliability
#'   - sobol_samples: Monte Carlo samples for Sobol indices
#'
#' @export
get_run_config <- function() {

  # Detect mode
  quick_mode <- Sys.getenv("QUICK_MODE", "0") == "1"

  if (quick_mode) {
    # QUICK MODE: Fast testing (8-12 hours for full pipeline)
    config <- list(
      mode = "quick",

      # Bayesian optimization settings
      budget = as.integer(Sys.getenv("BO_BUDGET", "100")),
      n_init = as.integer(Sys.getenv("BO_N_INIT", "20")),
      batch_size = as.integer(Sys.getenv("BO_BATCH_SIZE", "5")),

      # Multi-fidelity settings
      fidelity_levels = c(
        low = as.integer(Sys.getenv("BO_LOW_REPS", "100")),
        med = as.integer(Sys.getenv("BO_MED_REPS", "300")),
        high = as.integer(Sys.getenv("BO_HIGH_REPS", "1000"))
      ),
      fidelity_costs = c(
        low = 0.1,
        med = 0.5,
        high = 1.0
      ),

      # Fidelity promotion thresholds (v0.3.0+)
      fidelity_cv_threshold = as.numeric(Sys.getenv("BO_CV_THRESHOLD", "0.10")),  # More lenient for quick mode
      fidelity_prob_range = c(
        as.numeric(Sys.getenv("BO_PROB_MIN", "0.2")),
        as.numeric(Sys.getenv("BO_PROB_MAX", "0.8"))
      ),

      # Constraint buffering (for high-fidelity robustness)
      constraint_buffer_power = as.numeric(Sys.getenv("BO_BUFFER_POWER", "0.02")),
      constraint_buffer_type1 = as.numeric(Sys.getenv("BO_BUFFER_TYPE1", "-0.02")),

      # Verification and validation
      validation_reps = 1000,      # High-fidelity validation
      bootstrap_samples = 100,      # Bootstrap CI samples

      # Benchmark comparison settings
      benchmark_replicates = 10,    # Replicates per method
      grid_size = 50,               # Grid search size
      random_samples = 50,          # Random search samples

      # Reliability analysis
      reliability_calibrations = 5,    # Number of repeated calibrations
      reliability_validation = 1000,   # Validation replications

      # Sensitivity analysis
      sobol_samples = 1000,         # Monte Carlo samples for Sobol
      n_sensitivity_runs = 5,       # Replicates for sensitivity

      # Ablation studies
      ablation_replicates = 10,     # Fidelity strategy replicates
      ablation_budget = 30          # Budget per replicate
    )

    cat("=======================================================\n")
    cat("  QUICK MODE ENABLED (for testing)\n")
    cat("=======================================================\n")
    cat("  Budget:", config$budget, "evaluations\n")
    cat("  Fidelity: low =", config$fidelity_levels["low"],
        ", med =", config$fidelity_levels["med"],
        ", high =", config$fidelity_levels["high"], "\n")
    cat("  Expected pipeline runtime: 8-12 hours\n")
    cat("=======================================================\n\n")

  } else {
    # STANDARD MODE: Production runs (days to weeks)
    config <- list(
      mode = "standard",

      # Bayesian optimization settings
      budget = as.integer(Sys.getenv("BO_BUDGET", "400")),
      n_init = as.integer(Sys.getenv("BO_N_INIT", "90")),
      batch_size = as.integer(Sys.getenv("BO_BATCH_SIZE", "8")),

      # Multi-fidelity settings
      fidelity_levels = c(
        low = as.integer(Sys.getenv("BO_LOW_REPS", "2000")),
        med = as.integer(Sys.getenv("BO_MED_REPS", "4000")),
        high = as.integer(Sys.getenv("BO_HIGH_REPS", "5000"))
      ),
      fidelity_costs = c(
        low = 0.2,
        med = 1.0,
        high = 5.0
      ),

      # Fidelity promotion thresholds (v0.3.0+)
      fidelity_cv_threshold = as.numeric(Sys.getenv("BO_CV_THRESHOLD", "0.05")),
      fidelity_prob_range = c(
        as.numeric(Sys.getenv("BO_PROB_MIN", "0.2")),
        as.numeric(Sys.getenv("BO_PROB_MAX", "0.8"))
      ),

      # Constraint buffering (for high-fidelity robustness)
      constraint_buffer_power = as.numeric(Sys.getenv("BO_BUFFER_POWER", "0.02")),    # add 2% to power target
      constraint_buffer_type1 = as.numeric(Sys.getenv("BO_BUFFER_TYPE1", "-0.02")),   # subtract 2% from type1 limit

      # Verification and validation
      validation_reps = 50000,      # High-fidelity validation
      bootstrap_samples = 1000,     # Bootstrap CI samples

      # Benchmark comparison settings
      benchmark_replicates = 50,    # Replicates per method
      grid_size = 500,              # Grid search size (reduced from 2000 for tractability)
      random_samples = 500,         # Random search samples

      # Reliability analysis
      reliability_calibrations = 20,    # Number of repeated calibrations
      reliability_validation = 10000,   # Validation replications

      # Sensitivity analysis
      sobol_samples = 5000,         # Monte Carlo samples for Sobol
      n_sensitivity_runs = 10,      # Replicates for sensitivity

      # Ablation studies
      ablation_replicates = 40,     # Fidelity strategy replicates
      ablation_budget = 120         # Budget per replicate
    )

    cat("=======================================================\n")
    cat("  STANDARD MODE (production runs)\n")
    cat("=======================================================\n")
    cat("  Budget:", config$budget, "evaluations\n")
    cat("  Fidelity: low =", config$fidelity_levels["low"],
        ", med =", config$fidelity_levels["med"],
        ", high =", config$fidelity_levels["high"], "\n")
    cat("  Expected runtime: days to weeks (analysis-dependent)\n")
    cat("=======================================================\n\n")
  }

  return(config)
}

#' Print configuration summary
#'
#' @param config Configuration list from get_run_config()
#' @export
print_config <- function(config) {
  cat("\n")
  cat("Run Configuration Summary:\n")
  cat(rep("-", 50), "\n", sep = "")
  cat("Mode:                  ", config$mode, "\n")
  cat("Budget:                ", config$budget, "\n")
  cat("Initial points:        ", config$n_init, "\n")
  cat("Batch size:            ", config$batch_size, "\n")
  cat("Fidelity (low/med/high):",
      paste(config$fidelity_levels, collapse = " / "), "\n")
  cat("Validation reps:       ", config$validation_reps, "\n")
  cat("Bootstrap samples:     ", config$bootstrap_samples, "\n")
  cat(rep("-", 50), "\n", sep = "")
  cat("\n")
}

#' Check if running in quick mode
#'
#' @return Logical
#' @export
is_quick_mode <- function() {
  Sys.getenv("QUICK_MODE", "0") == "1"
}

#' Get config value with fallback
#'
#' Utility function to get a configuration value with a fallback default
#'
#' @param config Configuration list
#' @param key Key name
#' @param default Default value if key not found
#' @return Value from config or default
#' @export
get_config_value <- function(config, key, default = NULL) {
  if (key %in% names(config)) {
    return(config[[key]])
  } else {
    return(default)
  }
}
