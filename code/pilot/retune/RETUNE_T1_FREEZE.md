# RETUNE_T1_FREEZE -- tier 1 (main-text) retune (frozen before any run)

Governing: `docs/reviews/jasa_round1/rev2-now/RETUNE-ALL-MANIFEST.md` (eb05ef6c) Sections 1-5; PI rulings
`docs/reviews/jasa_round1/2026-10-21k-pi-ruling-retune-scope.md`, `2026-10-21l-pi-ruling-corrected-model-switch.md`,
`2026-10-21m-pi-ruling-retune-execution-cloud.md` (D1 P6 with dropout off, D2 five restarts with the original selection
rule, no chunking, 16 workers for searches and 19 for certification, tier 1 cap 3,400 core-h on its own ledger). Build
report: `docs/reviews/jasa_round1/rev2-now/RETUNE-T1-BUILD.md`. Nothing here has been run on the shared university cluster or in the cloud.
Edits after the first production submission are not allowed except the ledger; any change to a line below needs a new
freeze and a note in the build report.

## 1. Inputs

- `staged/t1_tasks.tsv`: 24 searches, seed 1000001 + 20000 k (k = 0..23), the F0 scenario row, the historical protocol
  reproduced (rws, bws, xphil), donor task of each probe, the historical run each replaces. Built by `R/stage_t1.R`.
- `staged/cohortB_singlearm_t1.csv`, `staged/cohortB_multiarm_t1.csv`: F0 (1863cecb) rows, byte-identical (audit copy);
  the drivers parse the F0 CSVs as the historical runners did. `staged/f0_files.md5`: every F0 file sourced or read.

## 2. Search (one uninterrupted process per task, `R/retune_run.R --phase search`)

BATON 0.4.0 inside F0 `run_three_stage_warmstart()` (sequential, no future plan; evolveTrial FORK workers). Engine in the
same process before any evaluation: `verify_m4_install("off")` then `p6r_install("p6", "probe")`. Settings of F0
`config/recal_nosnap.yml`: R 3,000 search (fixed per stage: Stage 1 low only), R 10,000 top-10 gate (tiers 5,5,
min_stop 10, gate seeds seed + 15001..15010), budgets 700 / 300 / 200, buffer 0.02 / sqrt(3) on power and type I,
K-snap off. n_init: 60 (rws), 90 (bws), none (xphil). Probes (xphil, ruling 2026-10-21n D5): the coordinates of the donor
base search's top-3 feasible high-fidelity designs (this retune only), re-evaluated in the probe process with the
target wrapper at R 10,000, seeds probe seed + 16001..16003, recorded with BATON:::record_evaluation; no donor
outcome is imported. Scenario B restarts and #27/#28 have no warm start. Objective weighted_EN_N with (w_N, w_null, w_alt):
H0 (0.01, 1, 0), admissible (0.5, 1, 0), minimax (0.99, 0.5, 0.5), admissible_N (0.75, 1, 0), balanced (0.01, 0.5,
0.5), asserted in every task. 16 workers. Atomic-theta gate rows are passed as a list with the same values and logged
(decision 10.1, line RETUNE_COERCE_THETA: 1).

## 3. Selection (frozen with md5 before any certification job, `R/retune_select.R`)

Five-seed check of every search's design: one common five-seed set per design for all its candidates (decision
10.2: 1480001 + 10 j + 0..4, j = R01 R02 R03 R23 R24 R25 R27 R28 -> 0..7), R 10,000, 16 workers, strict feasibility at every
seed. Scenario A: merge rule (min weighted_EN_N among gate-feasible base + probes; probe must improve by > 1e-6).
Scenario B: nearest restart to the five-restart mean on SD-standardized (N_max, E0[N]) among five-seed-feasible
restarts. #27, #28: the single search. A Scenario A or #27/#28 design that fails the five-seed check blocks the
selection (to the PI). Between-restart variability reported (variability.csv, SELECTION.md).

## 4. Certification (`R/retune_run.R --phase certify`, readout `R/retune_readout.R`)

P6 + dropout off, 19 workers, one job per (design, seed), R 10,000 per seed per hypothesis. Seeds 900001-900005
(Scenario A, R 50,000) and 900001-900010 (Scenario B incl. #27, #28; R 100,000). Simultaneous-verification families
(defined here before any certification, P6 / Stage B convention, VERIFY_FREEZE.md Section 6): F1' = the six retuned
main-text Table 3-4 designs R01 R02 R03 R23 R24 R25, two one-sided checks each (power under the alternative >= 0.80,
type I under the null <= 0.10), m = 24 as P6 and Stage B fixed it for F1 (12 statements are tested; m = 24 is the
conservative carried convention), alpha = 0.05 / 24 = 0.0020833; F2' = #27 (R27) and #28 (R28), the same two checks,
m = 4, alpha = 0.0125. No seamless design and no conversion constraint is in tier 1 (the seamless family F4 belongs to
the Stage II recalibration). Each family's familywise error over its statements is at most 0.05 (Bonferroni). Exact one-sided Clopper-Pearson on pooled counts, alpha 0.05 / m: certified iff power
LL >= 0.80 and type I UL <= 0.10. Dominance #27 vs #25 and #28 vs #24 (P6 rule). Single look; one logged rerun of a
certification task for an infrastructure failure. --time per design: ceil(1.5 x max five-seed-check wall per seed x
16 / 19 / 60) + 1 minutes, at least 2.

## 5. Machine-readable lines (budget library and tasks)

STAGEV_TOTAL_CAP_CORE_H: 3400.0
STAGEV_ADMIT_MARGIN_CORE_H: 5.00
STAGEV_KILLWAIT_MAX_S: 30
STAGEV_SBATCH_TIMEOUT_S: 30
STAGEV_PRECOUNTED_JOBS: NONE
RETUNE_SMOKE_CPUS: 4
RETUNE_SMOKE_TIME_MIN: 30
RETUNE_SEARCH_WORKERS: 16
RETUNE_SEARCH_TIME_MIN_A: 240
RETUNE_SEARCH_TIME_MIN_B: 600
RETUNE_SELCHECK_TIME_MIN_A: 15
RETUNE_SELCHECK_TIME_MIN_B: 45
RETUNE_CERT_WORKERS: 19
RETUNE_COERCE_THETA: 1
RETUNE_BATON_VERSION: 0.4.0
RETUNE_STAGED_MD5: 1087e3a61c6bcb753c703529eb7d0f8d
RETUNE_RUN_MD5: 6e2a3905c9827523ace6dadb57467027
RETUNE_P6R_PROTOCOL_MD5: 52d2b43cf69feccffeca53a9924d4b80
RETUNE_M4_SWITCH_MD5: 405f7d60e1a4be532821e3ba603227bc

Admission worst cases (tasks x CPUs x (time + 30 s)): smoke 4.067; search 448.933 (Scenario A, 7 x 240 min) +
2722.267 (Scenario B, 17 x 600 min) = 3171.200; five-seed checks 28.933 + 206.267 = 235.200; certification set by the
--time rule (about 85-170). The a-priori sum exceeds 3,400 by about 100-180 core-h; every step is admitted on actual
spend, so a step is refused only if earlier steps actually used their worst case.
