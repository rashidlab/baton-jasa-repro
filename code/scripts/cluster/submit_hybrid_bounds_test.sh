#!/bin/bash
# ==============================================================================
# Quick Hybrid Bounds Test: Do Jan 30 Original Bounds Work With Bug Fix?
#
# Runs 3 representative hybrid scenarios with:
#   - Jan 30 original bounds (NOT the Feb 7-8 widened bounds from the CSV)
#   - Reduced budget: S1=150 only (skip S2/S3) for ~2-4h runtime
#   - Standard fidelity: low=1000
#
# Test scenarios:
#   1. cohortB_hybrid_H0_bidir   — hardest (weak effect, H0-optimal)
#   2. cohortB_hybrid_minimax_bidir — minimax variant
#   3. cohortA_hybrid_H0_bidir   — easier (strong effect)
#
# Success criteria: BO finds feasible designs (feasibility rate > 5%)
#                   and best objective is finite (not Inf)
#
# Usage:
#   bash scripts/cluster/submit_hybrid_bounds_test.sh
# ==============================================================================

set -euo pipefail

ONYEN=$(whoami)
PROJ_BASE="/proj/LAB/${ONYEN}"
REPO_DIR="${PROJ_BASE}/adaptive-trial-bo-paper"
R_LIB_USER="${PROJ_BASE}/R_libs/4.5"

cd "${REPO_DIR}"
mkdir -p logs

CPUS=16
MEM="12g"
TIME="06:00:00"

echo "============================================="
echo "Hybrid Bounds Test: Jan 30 Original Bounds"
echo "============================================="

# Common R code template — override bounds to Jan 30 originals, reduced budget
read -r -d '' R_TEMPLATE << 'REOF' || true
source('R/scenario_parser.R')
source('R/warmstart_wrappers.R', local = FALSE)
source('R/warmstart_core.R', local = FALSE)
source('scripts/sim_fun_evolveTrial_unified.R', local = FALSE)

slurm_cpus <- Sys.getenv('SLURM_CPUS_PER_TASK', '')
if (nzchar(slurm_cpus)) { options(mc.cores = as.integer(slurm_cpus)) }

scenarios <- parse_warmstart_scenarios('scenarios/cohortB_hybrid_production.csv',
                                       filter_enabled = TRUE, verbose = TRUE)
spec <- scenarios[['SCENARIO_ID_PLACEHOLDER']]
if (is.null(spec)) stop('Scenario not found: SCENARIO_ID_PLACEHOLDER')

# Override bounds to Jan 30 originals (NOT the Feb 7-8 widened CSV values)
jan30_bounds <- list(
  eff_sa = c(0.75, 0.95),
  fut_sa = c(0.15, 0.40),
  hr_threshold_sa = c(0.65, 0.90),
  ev_sa = c(15, 30),
  nmax_sa = c(30, 50),
  pp_go = c(0.55, 0.85),
  pp_nogo = c(0.15, 0.35),
  eff_ba = c(0.80, 0.95),
  fut_ba = c(0.01, 0.10),
  ev_ba = c(15, 35),
  n_add_ba = c(10, 40),
  prior_strength = c(0.20, 0.80),
  n_intervals = c(5, 10)
)

results_dir <- 'results/pipeline/RESULTS_DIR_PLACEHOLDER'
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

cat('\nJan 30 original bounds:\n')
cat('  nmax_sa:', jan30_bounds$nmax_sa, '\n')
cat('  n_add_ba:', jan30_bounds$n_add_ba, '\n')
cat('  eff_ba:', jan30_bounds$eff_ba, '\n')
cat('  Budget: S1=150 only (quick test)\n\n')

start_time <- Sys.time()
result <- run_three_stage_warmstart(
  wrapper = spec$wrapper,
  objective = spec$objective,
  constraints = spec$constraints,
  bounds_stage1 = jan30_bounds,
  bounds_stage2 = NULL,
  bounds_stage3 = NULL,
  stage_transition_fn = spec$stage_transition_fn,
  budget_s1 = 150,
  budget_s2 = 100,
  budget_s3 = 75,
  n_init = 60,
  batch_size = spec$batch_size,
  fidelity_levels = spec$fidelity_levels,
  fidelity_costs = spec$fidelity_costs,
  verify_fidelity = 'high',
  results_dir = results_dir,
  scenario_name = 'RESULTS_DIR_PLACEHOLDER',
  scenario_config = spec$scenario_config,
  seed = 2025,
  verbose = TRUE
)
elapsed <- as.numeric(difftime(Sys.time(), start_time, units = 'mins'))

cat('\n========================================\n')
cat('RESULTS: SCENARIO_ID_PLACEHOLDER (Jan 30 bounds)\n')
cat('========================================\n')
cat('Runtime:', round(elapsed, 1), 'min\n')
cat('Best objective:', result$best_objective, '\n')
cat('Best theta:\n'); print(result$best_theta)
n_feasible <- sum(result$history$feasible, na.rm = TRUE)
cat('Feasibility:', n_feasible, '/', nrow(result$history),
    sprintf('(%.1f%%)\n', 100 * n_feasible / nrow(result$history)))
cat('========================================\n')
REOF

# --- Job 1: cohortB_hybrid_H0_bidir (hardest) ---
R_CODE_1=$(echo "${R_TEMPLATE}" | sed 's/SCENARIO_ID_PLACEHOLDER/cohortB_hybrid_H0_bidir/g; s/RESULTS_DIR_PLACEHOLDER/hybrid_test_cohortB_H0/g')

JOB_1=$(sbatch \
  --job-name="hyb_test_B_H0" \
  --ntasks=1 \
  --cpus-per-task=${CPUS} \
  --mem=${MEM} \
  --time=${TIME} \
  --output=logs/hybrid_test_cohortB_H0_%j.out \
  --error=logs/hybrid_test_cohortB_H0_%j.err \
  --mail-type=END,FAIL \
  --mail-user=anonymous@example.org \
  --wrap="
module purge && module load gcc/12.2.0 && module load r/4.5.0
export R_LIBS_USER='${R_LIB_USER}'
cd '${REPO_DIR}'
Rscript -e \"${R_CODE_1}\"
" 2>&1)
JOB_1_ID=$(echo "${JOB_1}" | grep -oP '\d+' | tail -1)
echo "Job 1 (cohortB_hybrid_H0_bidir):      ${JOB_1_ID}"

# --- Job 2: cohortB_hybrid_minimax_bidir ---
R_CODE_2=$(echo "${R_TEMPLATE}" | sed 's/SCENARIO_ID_PLACEHOLDER/cohortB_hybrid_minimax_bidir/g; s/RESULTS_DIR_PLACEHOLDER/hybrid_test_cohortB_minimax/g')

JOB_2=$(sbatch \
  --job-name="hyb_test_B_mm" \
  --ntasks=1 \
  --cpus-per-task=${CPUS} \
  --mem=${MEM} \
  --time=${TIME} \
  --output=logs/hybrid_test_cohortB_minimax_%j.out \
  --error=logs/hybrid_test_cohortB_minimax_%j.err \
  --mail-type=END,FAIL \
  --mail-user=anonymous@example.org \
  --wrap="
module purge && module load gcc/12.2.0 && module load r/4.5.0
export R_LIBS_USER='${R_LIB_USER}'
cd '${REPO_DIR}'
Rscript -e \"${R_CODE_2}\"
" 2>&1)
JOB_2_ID=$(echo "${JOB_2}" | grep -oP '\d+' | tail -1)
echo "Job 2 (cohortB_hybrid_minimax_bidir):  ${JOB_2_ID}"

# --- Job 3: cohortA_hybrid_H0_bidir (easier) ---
R_CODE_3=$(echo "${R_TEMPLATE}" | sed 's/SCENARIO_ID_PLACEHOLDER/cohortA_hybrid_H0_bidir/g; s/RESULTS_DIR_PLACEHOLDER/hybrid_test_cohortA_H0/g')

JOB_3=$(sbatch \
  --job-name="hyb_test_A_H0" \
  --ntasks=1 \
  --cpus-per-task=${CPUS} \
  --mem=${MEM} \
  --time=${TIME} \
  --output=logs/hybrid_test_cohortA_H0_%j.out \
  --error=logs/hybrid_test_cohortA_H0_%j.err \
  --mail-type=END,FAIL \
  --mail-user=anonymous@example.org \
  --wrap="
module purge && module load gcc/12.2.0 && module load r/4.5.0
export R_LIBS_USER='${R_LIB_USER}'
cd '${REPO_DIR}'
Rscript -e \"${R_CODE_3}\"
" 2>&1)
JOB_3_ID=$(echo "${JOB_3}" | grep -oP '\d+' | tail -1)
echo "Job 3 (cohortA_hybrid_H0_bidir):      ${JOB_3_ID}"

echo ""
echo "============================================="
echo "3 hybrid bounds tests submitted"
echo "============================================="
echo ""
echo "  Budget: S1=150, S2=100, S3=75 (quick test)"
echo "  Bounds: Jan 30 originals (nmax_sa [30,50], n_add_ba [10,40])"
echo ""
echo "  Job 1 (cohortB H0):      ${JOB_1_ID}"
echo "  Job 2 (cohortB minimax):  ${JOB_2_ID}"
echo "  Job 3 (cohortA H0):      ${JOB_3_ID}"
echo ""
echo "Monitor:"
echo "  tail -f logs/hybrid_test_cohortB_H0_${JOB_1_ID}.out"
echo "  tail -f logs/hybrid_test_cohortB_minimax_${JOB_2_ID}.out"
echo "  tail -f logs/hybrid_test_cohortA_H0_${JOB_3_ID}.out"
echo ""
echo "Success criteria:"
echo "  - Feasibility rate > 5%"
echo "  - Best objective is finite (not Inf)"
echo "  - If cohortA works but cohortB fails: bounds OK for cohortA,"
echo "    may need modest widening for cohortB only"
echo "============================================="
