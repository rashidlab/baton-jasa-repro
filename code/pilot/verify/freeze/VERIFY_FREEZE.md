# Corrective-verification program: freeze (Stages 0, A and B)

Frozen 2026-10-21, before any outcome of the corrected models is seen. Governing documents: PI ruling
`docs/reviews/jasa_round1/2026-10-21d-pi-ruling-verification-program.md` (its amendments override the plan) and
`docs/reviews/jasa_round1/rev2-now/CORRECTIVE-VERIFICATION-PLAN.md` Sections 1-8, 10, 12, with the corrections of
commit 60d826c7 (between-chunk MCSE, Stage A seed allowlist, events band reported and not gating, deterministic
pre-divergence events check). Nothing here has been submitted. Stage B is not runnable: it needs the PI's explicit
release after reading the Stage A report (ruling, execution item 4) and Stage B scripts written and reviewed against
Section 6.

Any change to this file after Stage A outcomes are read is a protocol deviation and must be reported to the PI. Stage A
outcomes do not change Stage B seeds, R or criteria.

## 1. Intended models (D1 approved as recommended)

**M4 (ten single-arm and between-arm designs).** The P6 simulator (evolveTrial 7565a17, `min_follow_up_at_final`
0 -> 6, `evolveTrial.looks_stop_at_final = TRUE`; harness `pilot/p6recert/R/p6r_protocol.R` mode p6) with the
per-patient random dropout removed and every other rule unchanged: Weibull shape 1.3 event times at the stated medians,
administrative censoring at each data cut, the 120-month cap (nonbinding), final analysis at T* = min(last enrollment +
6, 72). Kept as executed (plan Section 1.1 table): arrival-placed looks (M5), pooled-event rebalancing at 50 (M6), the
3-month median follow-up gate (M9; its quantity changes with dropout off, attributed to the dropout effect), simple
randomization (M8), the Laplace posterior (M21), the futility sign 1 - delta_HR (M7).

**M1 (four Scenario B seamless designs).** The 422eb40 hybrid C++ engine with Weibull shape 1.3 event times at the
stated medians, scale = median / log(2)^(1/1.3): alternative reference 6, experimental 9; null (global) reference 6,
experimental 6 (historical); null between-arm 7.5 and 7.5. Matched medians, so the true hazard ratio in the alternative
is (6/9)^1.3 = 0.590, not the CSV's 0.67. The historical comparator `lambda_hist` and the predictive-gate forecasts
stay exponential (analysis model). Every other seamless rule unchanged (M2, M3, M10-M13 as executed).

## 2. Design membership

| Id | Scenario id | Engine | Parameter file md5 (first 12) | Stage B family |
|---|---|---|---|---|
| R01 | cohortA_H0_fut | M4 | 35fea2a655b9 | F1 |
| R02 | cohortA_admissible_fut | M4 | 5cc09f665b60 | F1 |
| R03 | cohortA_minimax_fut | M4 | 8e94b628a77e | F1 |
| R23 | doublet_triplet_H0_fut | M4 | 6b476076e576 | F1 |
| R24 | doublet_triplet_admissible_fut | M4 | 9f4e3187d878 | F1 |
| R25 | doublet_triplet_minimax_fut | M4 | 6fa1d7086ffa | F1 |
| R27 (#27) | doublet_triplet_admissible_N_fut | M4 | f36640c71ec1 | F2 |
| R28 (#28) | doublet_triplet_balanced_fut | M4 | 882e429fe1cf | F2 |
| R04 | cohortA_admissible_EN_fut | M4 | 2a4d4729faff | F3 |
| R26 | doublet_triplet_admissible_EN_fut | M4 | 4469975ca651 | F3 |
| S1 | cohortB_hybrid_minimax_bidir | M1 | 9b169910d765 | F4 |
| S2 | cohortB_hybrid_H0_bidir | M1 | 80dc99ebd629 | F4 |
| S3 | cohortB_hybrid_balanced_bidir | M1 | 69688c7d8e16 | F4 |
| S4 | cohortB_hybrid_H1_bidir | M1 | f620415e2ad6 | F4 |

M4 designs are simulated by `pilot/p6recert/R/p6rep.R` (unchanged) on each design's own F0 1863cecb scenario row
with the P6 staging record. M1 designs are simulated on the historical evaluation path of the stored seamless rows
(`multiseed_sensitivity.R` at atbo-r1-fix e54c5bb1: `build_wrapper` + `load_design`, staged copy), from the F0 worktree.

## 3. Engines and switches

| Branch (local, uncommitted: no commit authorized) | Base | Switch | Off-default behavior |
|---|---|---|---|
| `verify/p6-nodropout` | 7565a17c625573d2a697d0d4a85efb2fa6c58ad9 | formal `random_dropout` (last formal, default TRUE). FALSE: the per-patient `runif(1, 0, censor_max_time_sim)` is still drawn, then the stored value is set to Inf | default TRUE executes the 7565a17 statements unchanged |
| `verify/hybrid-weibull` | 422eb40 | `scenario_params$event_model` ("exponential" default, "weibull" explicit; never inferred from `weibull_shape`). Weibull: t = scale (-log u)^(1/shape) on the single `R::runif` the PWE path uses | absent field: the existing PWE line runs; result list unchanged (echo fields only when the switch is passed) |

Harness injection (D10): no paper-repo, CSV or wrapper edit. M4: a `run_scenarios` namespace wrapper sets
`base_args$random_dropout` (switch off/on) or passes nothing (default), and refuses a build without the formal; every
worker reports the value it simulated with. M1: an `evolveTrial::compute_hybrid_oc_rcpp` namespace wrapper sets
`scenario_params$event_model` and checks the engine's echo.

## 4. the shared university cluster environment and simulator equivalence check (D4 amended)

Run on the shared university cluster after the library gate and before any Stage A task (`verify_submit.sh equiv`, then `equivcheck`,
`R/verify_equivcheck.R`). All must pass, else Stage A is refused and the program returns to the PI.

- E1 (equiv tasks 1-4; R = 200, 2 CPUs, seed 3025, four seamless designs): the M1 library with no `event_model`
  equals the E2 frozen 422eb40 library on the shared university cluster, `identical()` on the whole result; with `event_model =
  "exponential"` explicitly, identical on every frozen field, echo "exponential".
- E2 (equiv tasks 5-8; R = 10,000, 19 CPUs, seed 3025, instrument on): the M1 library, default, reproduces the stored
  rows `table5_seamless_CORRECTED_hrmargin_2026-10_seeds3025-3029.csv` (produced locally, R 4.6.0, 19 workers): power,
  type I and between-arm type I counts out of 10,000 equal; E0[N] and E1[N] equal to 1e-9. These four runs are also
  the exponential arm of Stage A seamless.
- E3 (equiv tasks 9-10 = plan T-R2): the M4 library, switch default, R25 seed 3025 and R27 seed 4025 at R = 10,000 and
  19 CPUs, reproduce the stored P6 rows (`p6rep_R10k_rows_all.csv`): counts equal, other outcome columns to relative
  1e-12; nothing passed, every worker saw TRUE.

## 5. Stage A (diagnostic; not a clinical claim)

Runs (task table `freeze/verify_tasks.tsv`, 19 CPUs, paired by seed and worker count):

- M4: all ten designs, seed 43001, R = 2,000 per hypothesis, dropout on (explicit TRUE) and off, per-trial
  instrument on (20 tasks).
- M1: four designs, seed 3025, R = 10,000 per scenario, Weibull, instrument on (4 tasks), paired with E2.

### 5.1 Entry conditions (all required before `verify_submit.sh stageA`)

Engineering: local deterministic tests and mutations all as expected (`tests/run_tests.sh`, log under
`tests/out/`); fresh independent review PASS (reviewer wrote none of the code); the budget library pinned to commit 9de74d7d
(round 5b, md5 64d3b1c289cc0f9fdaed0c63e50fb689; done 2026-10-21) and unchanged since;
the full results-tree seed-column scan (plan Section 5, `freshseed_logs/csvseed.R` style) finds none of 41001-41010,
42001-42010, 43001; `VERIFY_DESIGNS_SRC_MD5` filled with the md5 of the deployed `designs_reported.rds`; library gate
`GATE-verify-lib: PASS`; Section 4 E1-E3 PASS. Statistical: Section 6 frozen here with its md5 recorded in the
release token at Stage B; the Pr(convert | H1) threshold transcribed from Web Appendix B.2: >= 0.50 (manuscript/supplementary_material_s1_reduced.qmd:973; transcribed by the coordinator 2026-10-21 before any Stage A outcome on the shared university cluster).

### 5.2 Measured and reported (readout `R/verify_readout.R`)

Model-change effects (off - on; Weibull - exponential) for power, type I, E0[N], E1[N], PET futility and efficacy;
seamless also between-arm type I, Pr(convert | H0), Pr(convert | H1) and route shares. MCSE of each difference from
the between-chunk variance of chunk-total differences (chunks = worker chunks; ratio-estimator form), with the number
of chunks. Pairing: aligned-start trials (RNG state at trial start identical in both runs) and decisions changed on
that subset and on all trials; for M1 outcome-record differences only (Weibull changes every event time). Final
events per arm and the relative change against the closed-form 3.6 to 8.2 percent (reported, not gating). Margins of
the Stage A estimates to the thresholds (diagnostic). Actual vs projected compute.

### 5.3 Engineering pass conditions (frozen; a failure stops the program and returns to the PI)

1. E1-E3 PASS (T-R2 and T-C1 on the shared university cluster).
2. Zero patients censored before a data cut other than administratively, in every analysis of every trial, with
   dropout off; and at least one with dropout on (positive control).
3. Deterministic pre-divergence events check: in every aligned-start trial, at every analysis up to the first one
   whose RNG digest or time differs between the runs, the number of patients with follow-up is equal and the events
   with dropout off are at least the events with dropout on (identical data except censoring).
4. Weibull runs differ from exponential for all four seamless designs (positive control).

## 6. Stage B criteria and certification families (frozen; D3, D4, D5 amended)

Corrected models only: M4 dropout off, M1 Weibull. Fresh seeds, 10,000 replicates per seed per hypothesis or scenario,
19 CPUs. Exact one-sided Clopper-Pearson limits on pooled counts (the P6 convention, `p6rep_summarize.R:33-34, 85-92`):
power lower limit `qbeta(alpha, x, n - x + 1)` and type I upper limit `qbeta(1 - alpha, x + 1, n - x)`, alpha = 0.05 / m.

Existing P6 families, unchanged (D5; the criterion for #27 is not relaxed):

- F1 = R01, R02, R03, R23, R24, R25 (main-text Tables 3-4), power >= 0.80 and type I <= 0.10, m = 24 (as P6 and
  MAIN:654-656, :1027 state it), alpha = 0.05/24 = 0.0020833.
- F2 = #27 (R27) and #28 (R28), power >= 0.80 and type I <= 0.10, m = 4, alpha = 0.0125. #27 is certified only if its
  type I upper limit at alpha = 0.0125 is <= 0.10 (and its power lower limit >= 0.80), exactly as P6.
- F3 = R04 and R26, power >= 0.80 and type I <= 0.10, m = 4, alpha = 0.0125.
- Dominance, as P6 (`p6rep_summarize.R:125-131`): A dominates B if both certified, N_max(A) <= N_max(B) and
  E0[N](A) <= E0[N](B) on point estimates, one strict; reported with the E0[N] difference and unpaired MCSE. Pairs #27
  vs #25 and #28 vs #24.

New seamless family F4 (prespecified, distinct from F1-F3):

| Check | Operating characteristic | Bound | Limit | Designs |
|---|---|---|---|---|
| 1-4 | power under the alternative (ref 6, exp 9; Weibull 1.3) | >= 0.80 | lower CP limit at alpha_F4 | S1-S4 |
| 5-8 | unconditional type I under the global null (ref 6, exp 6) | <= 0.10 | upper CP limit at alpha_F4 | S1-S4 |
| 9-12 | between-arm type I under the null between-arm scenario (7.5, 7.5) | <= 0.10 | upper CP limit at alpha_F4 | S1-S4 |

Arithmetic: m = 4 designs x 3 checks = 12; Bonferroni alpha_F4 = 0.05 / 12 = 0.0041667, so the familywise error of the
12 one-sided statements is at most 0.05. n = 50,000 per check (seeds 42001-42005 x 10,000; D4 amended from 100,000).
z(1 - 0.05/12) = 2.638; the approximate half-width at the historical minimax power 0.8132 is 2.638 x sqrt(0.8132 x
0.1868 / 50,000) = 0.0046. A design is certified under M1 iff its three checks pass. Pr(convert | H0) <= 0.50
(`R/hybrid_dual_configs.R:80`) and Pr(convert | H1) >= 0.50 (Web Appendix B.2, supplement line 973) are reported pointwise, outside F4.

R and seeds (D3 full scope): R = 100,000 (41001-41010) for R25 and R27; R = 50,000 (41001-41005) for R01, R02, R03,
R04, R23, R24, R26, R28; seamless R = 50,000 (42001-42005). Single look: no extension, no added seeds, no rerun after
outcomes are seen; an infrastructure failure (job lost, no outcome read) may be rerun once on the same seeds, logged.

## 7. Seeds (seed lock, `R/verify_policy.R`, enforced before any simulation)

| Stage | Model, switch | Admitted seeds |
|---|---|---|
| A | M4 off or on (explicit) | 43001, all ten designs |
| A | M4 default (T-R2) | R25 3025, R27 4025 only (allowlist) |
| A | M1 default, exponential, Weibull | 3025, four seamless designs (allowlist) |
| B | M4 off | 41001-41005; 41001-41010 for R25 and R27 |
| B | M1 Weibull | 42001-42005 |

Everything else is refused: every historical seed for a corrected run, Stage B seeds in Stage A, 43001 in Stage B,
dropout on or default in Stage B, 42006-42010 (reserved by the plan, unused under D4).

## 8. Budget (D6: 85.0 core-h cumulative ceiling for Stages 0, A and B; Stage V and robustness excluded)

Enforced by the reviewed Stage V budget library sourced from a pinned copy (`cluster/stageV_budget_lib.pinned.sh`,
byte-identical to `pilot/stageV/cluster/stageV_budget_lib.sh` at commit 9de74d7d, md5 in Section 9), unchanged; this program's ledger is `$VERIFY/ledger.tsv`. Spend = `stagev_spent` (sacct -X -D
CPUTimeRAW over ledger and pre-counted jobs, max with squeue elapsed x CPUs, fail closed). Admission per phase: spent +
worst case <= cap - STAGEV_ADMIT_MARGIN_CORE_H, worst case = sum over the phase's tasks of CPUs x (--time + KillWait).
No watchdog: every task's frozen --time is a hard bound (OverTimeLimit = 0 and KillWait <= 30 s checked live).

| Phase | Tasks | Expected (core-h) | Worst case (core-h) |
|---|---|---|---|
| build | 1 x 2 CPUs x 20 min | 0.2 | 0.683 |
| equiv (E1 4 x 2 CPUs x 6 min; E2 4 x 19 x 5 min; E3 2 x 19 x 6 min) | 10 | 3.6 | 11.950 |
| stageA_m4 (20 x 19 CPUs, 4-6 min each) | 20 | 5.4 | 31.667 |
| stageA_m1 (4 x 19 CPUs x 5 min) | 4 | 0.9 | 6.967 |
| Stages 0 + A | 35 | 10.1 | 51.267 |
| Stage B (full scope, 50k seamless; not scripted) | | 38.1 | admitted per phase on actual spend |

Stage A worst case 51.3 leaves 33.7 core-h of margin under the ceiling. Program expected about 48 core-h. Stage B will
be admitted in phases on actual spend; with Stage A at its expected 10.1, Stage B phases may reserve up to about 73 in
total, so Stage B time limits must be set (when it is scripted) so that each phase's worst case fits.

STAGEV_TOTAL_CAP_CORE_H: 85.0
STAGEV_ADMIT_MARGIN_CORE_H: 2.00
STAGEV_KILLWAIT_MAX_S: 30
STAGEV_SBATCH_TIMEOUT_S: 30
STAGEV_PRECOUNTED_JOBS: NONE
VERIFY_PROJ_STAGE0A_CORE_H: 10.1
VERIFY_DESIGNS_SRC_MD5: b46b598ebd47f6854ac8b1e7ee2591ba

## 9. Identity (md5)

VERIFY_SRC_MD5_7565a17: bd4f22ef6f04a2d6d87eb705b2d0744b
VERIFY_SRC_MD5_422eb40: c94e1e3758bbca82ff7284dec06ffc8e
VERIFY_MD5_R_verify_equivcheck_R: 4714c3782ebbcde74341ef7b45c20191
VERIFY_MD5_R_verify_m1_switch_R: 3d6767acdccd845b0ce1dcb164cb6a1d
VERIFY_MD5_R_verify_m4_run_R: 8343152f907e641f235df5e4439e4c6f
VERIFY_MD5_R_verify_m4_switch_R: 405f7d60e1a4be532821e3ba603227bc
VERIFY_MD5_R_verify_policy_R: 2da1288d643a8503c0be944639a59cab
VERIFY_MD5_R_verify_readout_R: e538525fcca27b0bcb847525073f0670
VERIFY_MD5_R_verify_seamless_R: 71a51918b43c7ec3770f49c30a35602f
VERIFY_MD5_cluster_stageB_refuse_sh: 30ffbe3a9a23a2ed50ef71b42456b092
VERIFY_MD5_cluster_stageV_budget_lib_pinned_sh: 64d3b1c289cc0f9fdaed0c63e50fb689
VERIFY_MD5_cluster_verify_build_lib_sbatch: c79ed9c1dfc2d2734dfbce914fdb8cf3
VERIFY_MD5_cluster_verify_env_sh: 8cab1f5c4b8034a9dd315d4a8c11ee6b
VERIFY_MD5_cluster_verify_sbatch: ed748f7566c3417e8ad46b9d0b302ff1
VERIFY_MD5_cluster_verify_submit_sh: 130f6da41286cd6d03ef1eb2fca246a5
VERIFY_MD5_engine_build_verify_source_sh: 547de29ec2085e906dc7c7b6cd372243
VERIFY_MD5_engine_m1_hybrid_weibull_patch: d12a0e20901ab56f23b675ea91ed56e9
VERIFY_MD5_engine_m4_nodropout_patch: 83de2c8b2de1902630eddf00c334b508
VERIFY_MD5_tests_compare_R: fe432e974c7546d4fb0fd035bcec92a4
VERIFY_MD5_tests_unit_tests_R: 43731a59dfc4ec88b32969d3a3d264e8
VERIFY_MD5_tests_verify_local_m4_R: 5fa26b776f5acaf121247d6ac5f7b2c8
VERIFY_MD5_tests_budget_test_sh: 2f1e52fdfb80ca42f709d9b0f2e11ec8
VERIFY_MD5_tests_mutations_sh: c63cf479a32ab900d5c50546658a7eea
VERIFY_MD5_tests_run_tests_sh: defa07290415babbcca19d0d414d7a52
VERIFY_MD5_freeze_verify_tasks_tsv: a69fa0240ca0d14aeb078360960e6557
