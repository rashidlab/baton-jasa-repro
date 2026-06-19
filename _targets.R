#' _targets.R
#' Main targets pipeline for adaptive trial BO calibration
#'
#' This pipeline orchestrates:
#' 1. Loading configuration from globals.yml
#' 2. Parsing scenario specifications from CSV files
#' 3. Running calibrations via Slurm (dynamic branching)
#' 4. Consolidating results into summary tables
#' 5. Generating figures
#' 6. Rendering the manuscript
#'
#' Usage:
#'   targets::tar_make()             # Run full pipeline
#'   targets::tar_make(calibration_results)  # Run all calibrations
#'   targets::tar_make(calibration_sa)       # Single-arm only
#'   targets::tar_make(calibration_ma)       # Multi-arm only
#'   targets::tar_make(calibration_hybrid)   # Hybrid only
#'   targets::tar_make(manuscript_pdf)       # Render manuscript only
#'   targets::tar_visnetwork()       # Visualize dependency graph
#'
#' @author Adaptive Trial BO Paper
#' @date 2026-01-30

# =============================================================================
# Load packages
# =============================================================================

library(targets)
library(tarchetypes)
library(tidyverse)

# =============================================================================
# Campaign-variant env vars (CURR baseline vs OPT4 rule-variant rerun)
# =============================================================================
# A parallel campaign (e.g., OPT4 — no_margin decision rule) runs the same
# pipeline logic but reads scenarios from a different directory, writes
# calibration results to a different base, and uses a separate targets
# metadata store so it doesn't clobber the CURR run.
#
#   BATON_SCENARIOS_DIR  (default: "scenarios")
#   BATON_RESULTS_BASE   (default: "results/pipeline")
#
# For the OPT4 campaign, scripts/longleaf/submit_calibration_controller_opt4.sh
# sets BATON_SCENARIOS_DIR=scenarios_opt4 and BATON_RESULTS_BASE=results/pipeline_opt4,
# and passes store="_targets_opt4" directly to tar_make() so CURR's _targets/
# metadata is not touched.
baton_scenarios_dir <- Sys.getenv("BATON_SCENARIOS_DIR", "scenarios")
baton_results_base  <- Sys.getenv("BATON_RESULTS_BASE",  "results/pipeline")
# Note: to use a separate targets metadata store for a rule-variant campaign,
# pass `store = "<path>"` to tar_make() in the submit script. We deliberately
# do NOT call tar_config_set() here because it persists into _targets.yaml
# and would stick between runs; store selection should be per-invocation.

# =============================================================================
# Source helper functions
# =============================================================================
# Note: targets auto-sources R/*.R but we source explicitly for clarity
# and to ensure functions are available during pipeline definition

source("R/tar_functions.R")

# Check for crew.cluster (optional - Slurm support)
has_crew_cluster <- requireNamespace("crew.cluster", quietly = TRUE)
has_crew <- requireNamespace("crew", quietly = TRUE)

# =============================================================================
# Load globals configuration
# =============================================================================

# Source globals loader
source("R/globals_loader.R")

# Load configuration
globals <- load_globals()

# Extract Slurm settings
slurm_config <- globals$slurm %||% list(
  partition = "general",
  cpus_per_task = 4,
  mem_per_task = "8G"
)
# Use longleaf partition if available, fall back to top-level, then default
if (!is.null(globals$slurm$longleaf$partition)) {
  slurm_config$partition <- globals$slurm$longleaf$partition
}

# =============================================================================
# Configure Slurm controller (if available)
# =============================================================================

# Create Slurm controller if crew.cluster is installed
# Set TAR_LOCAL=1 to force sequential local execution (e.g., when importing cached results)
force_local <- nzchar(Sys.getenv("TAR_LOCAL", ""))
slurm_controller <- if (has_crew && has_crew_cluster && !force_local) {

 # Create logs directory
  if (!dir.exists("logs")) {
    dir.create("logs", recursive = TRUE)
  }

  # =============================================================================
  # Resource-Aware Configuration
  # =============================================================================
  # Each worker runs as a Slurm job on a cluster node.
  # Parallelism is at the evolveTrial level (simulation replicates).
  #
  # Environment variables (all configurable):
  # - TAR_WORKERS: Number of concurrent Slurm jobs (default: 5)
  # - TAR_CPUS: CPUs per job (default: 3)
  # - TAR_MEM: Memory per job in GB (default: 8)
  #
  # Recommended settings by calibration type:
  #   Single-arm (lightest):  TAR_WORKERS=5 TAR_CPUS=3 TAR_MEM=8
  #   Multi-arm (medium):     TAR_WORKERS=5 TAR_CPUS=3 TAR_MEM=8
  #   Hybrid (heaviest):      TAR_WORKERS=4 TAR_CPUS=4 TAR_MEM=8
  #
  # Note: High-fidelity stages (5000 reps) with GP surrogate fitting
  # require 4-6GB. 2GB causes OOM kills at Stage 3.
  #
  # CRITICAL: Never run multiple controllers simultaneously for overlapping
  # targets (e.g., calibration_ma while calibration_results is running).
  # This causes jobs with mismatched resource settings. See CLAUDE.md.
  # =============================================================================

  # Total available CPUs (reserve 1 for system)
  total_cpus <- 19

  # Maximum concurrent workers (default: 5)
  max_workers <- as.integer(Sys.getenv("TAR_WORKERS", "5"))

  # CPUs per job (default: 3)
  cpus_override <- Sys.getenv("TAR_CPUS", "")
  cpus_per_job <- if (nzchar(cpus_override)) {
    as.integer(cpus_override)
  } else {
    3L  # Default: 3 CPUs per worker
  }

  # Memory per job in GB (default: 8)
  # High-fidelity stages (5000 reps) with GP fitting need 4-6GB; 2GB OOM kills
  mem_override <- Sys.getenv("TAR_MEM", "")
  mem_gb <- if (nzchar(mem_override)) {
    as.integer(mem_override)
  } else {
    8L  # Default: 8GB per worker (matches globals.yml slurm.local.mem_per_task)
  }

  # Time limit per job (default 24 hours, override with TAR_TIME_MINUTES)
  time_minutes <- as.integer(Sys.getenv("TAR_TIME_MINUTES", "1440"))

  message(sprintf("Slurm config: %d CPUs/job, %dGB/job, max %d workers, %d min timeout",
                  cpus_per_job, mem_gb, max_workers, time_minutes))

  # =========================================================================
  # Resource sanity check
  # =========================================================================
  # Each crew worker runs as a separate Slurm job on cluster nodes, so
  # per-worker memory is enforced by Slurm, not limited by the submit host.
  # We only check that per-job requests are reasonable.

  if (mem_gb > 64) {
    stop(sprintf("TAR_MEM=%dGB seems too large for a single worker. Max recommended: 64GB.", mem_gb))
  }
  if (cpus_per_job > 32) {
    stop(sprintf("TAR_CPUS=%d seems too large for a single worker. Max recommended: 32.", cpus_per_job))
  }

  # Create SLURM options using the new API (crew.cluster >= 0.3.2)
  slurm_options <- crew.cluster::crew_options_slurm(
    partition = slurm_config$partition,
    cpus_per_task = cpus_per_job,
    memory_gigabytes_required = mem_gb,
    time_minutes = time_minutes,
    log_output = "logs/slurm_%A_%a.out",
    log_error = "logs/slurm_%A_%a.err"
  )

  crew.cluster::crew_controller_slurm(
    name = "slurm_calibration",
    workers = max_workers,
    options_cluster = slurm_options
  )

} else {
  # Fall back to sequential execution
  message("Note: crew.cluster not available. Using sequential execution.")
  message("Install with: install.packages('crew.cluster')")
  NULL
}

# =============================================================================
# Set global target options
# =============================================================================

tar_option_set(
  # Use Slurm controller if available
  controller = slurm_controller,

  # Continue on individual target failures
  error = "continue",

  # Store large objects on workers (reduces memory on main process)
  storage = if (!is.null(slurm_controller)) "worker" else "main",

  # Enable garbage collection between targets
  garbage_collection = TRUE,

  # Default packages for all targets
  packages = c("tidyverse", "BATON")
)

# =============================================================================
# Define pipeline
# =============================================================================

list(

  # ---------------------------------------------------------------------------
  # Stage 1: Configuration
  # ---------------------------------------------------------------------------

  # Track globals.yml for changes
  tar_target(
    globals_file,
    "globals.yml",
    format = "file"
  ),

  # Load globals (re-runs when globals.yml changes)
  tar_target(
    config,
    load_globals(globals_path = globals_file)
  ),

  # ---------------------------------------------------------------------------
  # Stage 2: Scenario Parsing (split by trial type)
  # ---------------------------------------------------------------------------

  # Track scenario CSV files by trial type (changes trigger re-parsing)
  # NOTE: All *_production.csv files are included (main + Simon futility-only variants)
  # Simon CSVs were unified into pipeline in commit 1357dcb (2026-02-01)
  # Scenario directory is parameterized via BATON_SCENARIOS_DIR for rule-variant campaigns.
  tar_target(
    scenario_files_sa,
    list.files(baton_scenarios_dir, pattern = "singlearm.*_production\\.csv$", full.names = TRUE),
    format = "file"
  ),

  tar_target(
    scenario_files_ma,
    list.files(baton_scenarios_dir, pattern = "multiarm.*_production\\.csv$", full.names = TRUE),
    format = "file"
  ),

  tar_target(
    scenario_files_hybrid,
    list.files(baton_scenarios_dir, pattern = "hybrid_production\\.csv$", full.names = TRUE),
    format = "file"
  ),

  # Parse enabled scenarios by trial type
  tar_target(
    scenarios_sa,
    {
      force(scenario_files_sa)
      parse_all_scenarios(
        csv_dir = baton_scenarios_dir,
        csv_pattern = "singlearm.*_production\\.csv$",
        verbose = TRUE
      )
    }
  ),

  tar_target(
    scenarios_ma,
    {
      force(scenario_files_ma)
      parse_all_scenarios(
        csv_dir = baton_scenarios_dir,
        csv_pattern = "multiarm.*_production\\.csv$",
        verbose = TRUE
      )
    }
  ),

  tar_target(
    scenarios_hybrid,
    {
      force(scenario_files_hybrid)
      parse_all_scenarios(
        csv_dir = baton_scenarios_dir,
        csv_pattern = "hybrid_production\\.csv$",
        verbose = TRUE
      )
    }
  ),

  # ---------------------------------------------------------------------------
  # Stage 3: Calibration (Dynamic Branching by Trial Type)
  # ---------------------------------------------------------------------------
  # Split into three targets so each trial type can be run selectively
  # with different resource configurations (TAR_WORKERS, TAR_CPUS, TAR_MEM).
  #
  # Usage (defaults are now sensible, override only if needed):
  #   Rscript -e "targets::tar_make(calibration_sa)"      # Uses defaults: 5 workers, 3 CPUs, 2GB
  #   Rscript -e "targets::tar_make(calibration_ma)"      # Uses defaults: 5 workers, 3 CPUs, 2GB
  #   TAR_WORKERS=4 TAR_CPUS=4 Rscript -e "targets::tar_make(calibration_hybrid)"  # Hybrid is heavier
  #   Rscript -e "targets::tar_make(calibration_results)"  # All three

  # Single-arm calibrations
  tar_target(
    calibration_sa,
    run_scenario_calibration(
      scenario_row = scenarios_sa,
      results_base = baton_results_base,
      verbose = TRUE
    ),
    pattern = map(scenarios_sa),
    deployment = if (!is.null(slurm_controller)) "worker" else "main",
    iteration = "list"
  ),

  # Multi-arm calibrations
  tar_target(
    calibration_ma,
    run_scenario_calibration(
      scenario_row = scenarios_ma,
      results_base = baton_results_base,
      verbose = TRUE
    ),
    pattern = map(scenarios_ma),
    deployment = if (!is.null(slurm_controller)) "worker" else "main",
    iteration = "list"
  ),

  # Hybrid calibrations
  tar_target(
    calibration_hybrid,
    run_scenario_calibration(
      scenario_row = scenarios_hybrid,
      results_base = baton_results_base,
      verbose = TRUE
    ),
    pattern = map(scenarios_hybrid),
    deployment = if (!is.null(slurm_controller)) "worker" else "main",
    iteration = "list"
  ),

  # Combine all calibration results for downstream targets
  # This preserves the interface: consolidated_results, diagnostics, figures,
  # and manuscript targets all depend on calibration_results unchanged.
  tar_target(
    calibration_results,
    c(calibration_sa, calibration_ma, calibration_hybrid)
  ),

  # ---------------------------------------------------------------------------
  # Stage 4: Results Consolidation
  # ---------------------------------------------------------------------------

  # Consolidate all calibration results
  tar_target(
    consolidated_results,
    consolidate_calibration_results(
      results = calibration_results,
      output_dir = baton_results_base
    )
  ),

  # Extract summary for downstream use
  tar_target(
    summary_df,
    consolidated_results$summary_df
  ),

  # Extract best designs for downstream use
  tar_target(
    best_designs_df,
    consolidated_results$best_designs_df
  ),

  # ---------------------------------------------------------------------------
  # Stage 5: Post-Scenario Diagnostics
  # ---------------------------------------------------------------------------

  # Run diagnostics for each calibration result (dynamic branching)
  # This analyzes boundary hits, convergence, and constraint satisfaction
  # Note: Uses get_diagnostic_thresholds() to respect SKIP_DIAGNOSTICS env var
  tar_target(
    scenario_diagnostics,
    {
      # Source diagnostics to get threshold function
      source("R/diagnostics.R", local = TRUE)
      # Use get_diagnostic_thresholds() which checks SKIP_DIAGNOSTICS
      thresholds <- get_diagnostic_thresholds(globals)
      run_scenario_diagnostics(
        calibration_result = calibration_results,
        thresholds = thresholds,
        verbose = TRUE
      )
    },
    pattern = map(calibration_results),
    deployment = if (!is.null(slurm_controller)) "worker" else "main",
    iteration = "list"
  ),

  # Consolidate all scenario diagnostics into summary tables
  tar_target(
    diagnostics_summary,
    consolidate_diagnostics(
      diagnostics_list = scenario_diagnostics,
      output_dir = baton_results_base
    )
  ),

  # ---------------------------------------------------------------------------
  # Stage 6: Unit/Integration Tests
  # ---------------------------------------------------------------------------

  # Run simulator validation tests
  tar_target(
    test_simulator_results,
    run_simulator_tests()
  ),

  # Run integration tests
  tar_target(
    test_integration_results,
    run_integration_tests()
  ),

  # ---------------------------------------------------------------------------
  # Stage 7: Binary Simon Benchmark Validation
  # ---------------------------------------------------------------------------
  # These are standalone validation scripts that compare BATON against
  # analytical Simon designs. They do NOT use scenario CSVs.
  # See docs/plans/2026-01-29-factorial-design-taxonomy.md Section 10.

  # Run 12-scenario Simon benchmark validation (produces data for Figures 1-2)
  tar_target(
    simon_benchmark_results,
    {
      message("Running binary Simon benchmark validation (12 scenarios)...")
      output_file <- "results/validation/multiscenario_simon_summary.csv"

      # Source and run the validation script
      # This runs BATON vs clinfun::ph2simon() on 12 benchmark scenarios
      source("scripts/run_multiscenario_simon_validation.R", local = TRUE)

      # Return output path for downstream dependencies
      output_file
    },
    format = "file"
  ),

  # Run reproducibility analysis (produces data for Figure 3)
  tar_target(
    reproducibility_results,
    {
      message("Running reproducibility analysis (10 independent runs)...")
      output_file <- "results/validation/reproducibility_10runs.csv"

      # Source and run the reproducibility analysis
      source("scripts/run_reproducibility_analysis.R", local = TRUE)

      # Return output path for downstream dependencies
      output_file
    },
    format = "file"
  ),

  # Run random search comparison (for inline manuscript stats)
  tar_target(
    random_search_results,
    {
      message("Running random search analysis (2000 configurations)...")
      output_file <- "results/validation/random_search_summary.csv"

      # Check if already exists (expensive to run)
      if (!file.exists(output_file)) {
        source("scripts/run_random_search_analysis.R", local = TRUE)
      } else {
        message("  -> Using cached results from ", output_file)
      }

      output_file
    },
    format = "file"
  ),

  # ---------------------------------------------------------------------------
  # Stage 8: Figure Generation
  # ---------------------------------------------------------------------------

  # Generate Figures 1-2 from Simon benchmark data
  tar_target(
    figures_1_2,
    {
      # Depend on Simon benchmark results
      force(simon_benchmark_results)

      message("Generating Figures 1-2 (EN ratio and OC space)...")
      source("scripts/create_fig1_fig2_v4_split.R", local = TRUE)

      # Return output paths
      c("figures/fig1_v4_en_ratio_simple.pdf",
        "figures/fig2_v4_oc_equivalence.pdf")
    },
    format = "file"
  ),

  # Generate Figure 3 from reproducibility data
  tar_target(
    figure_3,
    {
      # Depend on reproducibility results
      force(reproducibility_results)

      message("Generating Figure 3 (convergence trajectories)...")
      source("scripts/create_fig3_v4_convergence.R", local = TRUE)

      # Return output path
      "figures/fig3_v4_convergence.pdf"
    },
    format = "file"
  ),

  # Generate philosophy comparison figures (Figure 4) from calibration results
  tar_target(
    figure_philosophy,
    {
      # Depend on consolidated calibration results
      force(consolidated_results)

      message("Generating Figure 4 (philosophy comparison)...")

      # Check if update script exists and run it
      if (file.exists("scripts/update_manuscript_figures.R")) {
        source("scripts/update_manuscript_figures.R", local = TRUE)
      } else {
        message("  -> scripts/update_manuscript_figures.R not found, skipping")
      }

      # Return expected output paths
      c("figures/fig4a_singlearm_philosophy.pdf",
        "figures/fig4b_multiarm_philosophy.pdf")
    },
    format = "file"
  ),

  # Generate Figure 5 (seamless SA→BA design) from hybrid calibration results
  tar_target(
    figure_seamless,
    {
      # Depend on consolidated calibration results (includes hybrid)
      force(consolidated_results)

      message("Generating Figure 5 (seamless SA→BA design)...")

      # Check if script exists and run it
      if (file.exists("scripts/create_fig5_seamless_design.R")) {
        source("scripts/create_fig5_seamless_design.R", local = TRUE)
      } else {
        message("  -> scripts/create_fig5_seamless_design.R not found, skipping")
      }

      # Return expected output paths
      c("figures/fig5a_seamless_pareto.pdf",
        "figures/fig5b_seamless_flow.pdf")
    },
    format = "file"
  ),

  # ---------------------------------------------------------------------------
  # Stage 9: Manuscript Rendering
  # ---------------------------------------------------------------------------

  # Track results and figures for manuscript invalidation
  # This target forces manuscript to re-render when upstream data changes
  tar_target(
    manuscript_dependencies,
    {
      # Force dependency on all upstream targets that produce manuscript inputs
      force(consolidated_results)
      force(simon_benchmark_results)
      force(reproducibility_results)
      force(random_search_results)
      force(figures_1_2)
      force(figure_3)
      force(figure_philosophy)
      force(figure_seamless)

      # Return list of tracked files
      list(
        results = list.files("results", pattern = "\\.csv$",
                             recursive = TRUE, full.names = TRUE),
        figures = list.files("figures", pattern = "\\.(pdf|png)$",
                             full.names = TRUE),
        timestamp = Sys.time()
      )
    }
  ),

  # Render manuscript PDF (depends on consolidated results)
  tar_target(
    manuscript_pdf,
    {
      # Force dependency on manuscript_dependencies
      force(manuscript_dependencies)

      # Render using quarto
      quarto::quarto_render("manuscript/jasa_manuscript_reduced.qmd")

      # Return output path
      "manuscript/jasa_manuscript_reduced.pdf"
    },
    format = "file"
  )
)
