# RECAL_FREEZE -- Stage II seamless recalibration (frozen before any run)

Governing: PI rulings `docs/reviews/jasa_round1/2026-10-21j-pi-ruling-stageB-seamless-recal.md` (second text) and
`2026-10-21k-pi-ruling-retune-scope.md` (Stage II approved as costed, cap 250 core-h, own ledger); plan
`docs/reviews/jasa_round1/rev2-now/SEAMLESS-FEASIBILITY-PLAN.md` Sections 1, 3.1, 4, 7, 8. Nothing here has been run on
the shared university cluster. Edits after the first the shared university cluster submission are not allowed except the job-id/ledger record; any change to a
line below needs a new freeze and a note in RECAL-BUILD.md.

## 1. Inputs

- `staged/cohortB_hybrid_recal.csv`: F0 (1863cecb) `scenarios/cohortB_hybrid_production.csv` rows
  cohortB_hybrid_{minimax,H0,balanced,H1}_bidir, unchanged, plus `seed` (read at F0 `R/scenario_parser.R:659`):
  minimax 50001, H0 51001, balanced 52001, H1 53001. Built by `R/stage_inputs.R`.
- `staged/warm_start.csv`: all 300 Stage I screen evaluations (status ok, echo weibull; none excluded), each with its
  Stage I Weibull outcome (R 3,000, seed 46000 + point_id; Stage I screen readout `select_scr1/screen_scored.csv` md5
  9615f66fc50eaa8900a2b53f9d07a20e): 100 historical LHS points re-evaluated, 100 new LHS points, 96 PERT points, the
  four frozen vectors. It stands in for the n_init 100 LHS (coordinator decision 2+3). No historical exponential
  outcome.

## 2. Search (per philosophy, one Slurm task, `R/recal_search.R`)

BATON 0.4.0 through F0 `run_three_stage_warmstart()` (sequential, in-process), Weibull switch installed in the same
process; R 3,000 / 5,000 / 10,000; budgets 700 / 300 / 200; buffer 0.02 (stored constraints power >= 0.8115, type1 <=
0.0885, type1_between <= 0.0942, P_conversion >= 0.5115, P_conversion_null <= 0.0885); gate tiers 5,5, min_stop 10
(top-10 re-screen at R 10,000) at nominal constraints with type1_between <= 0.10; eci, q 3, pool 2000; warm start as
Section 1 (replaces the LHS initial design in BATON 0.4.0; up to 400 BO evaluations); objective EN_total (H0, balanced, H1) or weighted_EN_N
(minimax) with weights minimax (0.99, 0.5, 0.5), H0 (0.01, 1, 0), balanced (0.01, 0.5, 0.5), H1 (0.01, 0, 1) as
(w_N, w_null, w_alt). Evaluation seeds: BATON seed + eval counter (301..700); gate seeds BATON seed + 15000 + rank.

## 3. Selection and certification

- Selected design per philosophy (coordinator decision 6): the search succeeds if a gate passes at any F0 stage within
  --time; the selected design is the one F0 reports from that pass (Stage 1 top-10 re-screen or F0's validated
  fallback; after Stages 2/3, F0's final R 10,000 verification meeting the nominal constraints). No gate pass by
  --time is a failed search (reported, not certified, not rerun). Written with md5 before any certification job.
- Certification: each selected design x seeds 48001-48005 x R 10,000 per scenario (alternative, global null,
  between-arm null), 19 CPUs, Stage I driver `seamless_screen.R` (historical build_wrapper path, Weibull switch).
- F4-R readout (ruling 21n, defined before certification): m = 20 (4 designs x 5 constraints: power, type I, between-arm type I, Pr(convert | H1) >= 0.50, Pr(convert | H0) <= 0.10), alpha = 0.05/20, exact one-sided Clopper-Pearson on pooled counts (round(estimate x 10,000)
  per seed); certified iff power LL >= 0.80, type I UL <= 0.10, between-arm type I UL <= 0.10, Pr(convert | H1) LL >= 0.50
  and Pr(convert | H0) UL <= 0.10, all at alpha 0.05/20. Pointwise one-sided 95% limits are also reported, and
  Pr(convert | H0) against 0.50.
- Single look. An infrastructure failure (job lost, no outcome read) of a certification task may be rerun once on the
  same seeds, logged. A search that reaches --time is a failed search, not extended.

## 4. Machine-readable lines (budget library and workers)

STAGEV_TOTAL_CAP_CORE_H: 250.0
STAGEV_ADMIT_MARGIN_CORE_H: 2.00
STAGEV_KILLWAIT_MAX_S: 30
STAGEV_SBATCH_TIMEOUT_S: 30
STAGEV_PRECOUNTED_JOBS: NONE
RECAL_SMOKE_CPUS: 4
RECAL_SMOKE_TIME_MIN: 15
RECAL_SEARCH_TASKS: 4
RECAL_SEARCH_CPUS: 19
RECAL_SEARCH_TIME_MIN: 180
RECAL_CERT_CPUS: 19
RECAL_CERT_TIME_MIN: 10
RECAL_CERT_R: 10000
RECAL_SCEN_MD5: beb254dbc4748ac391f42c32396709cc
RECAL_WARM_MD5: 3506aa90f60bcc273cba438760a29912

Admission worst case (tasks x CPUs x (time + 30 s)): smoke 1.033, search 228.633, certify (4 tasks) 13.300; total
242.967 core-h.

## 5. Identity (md5 at freeze)

See RECAL-BUILD.md (recorded after the last local test).
