# FEAS_FREEZE -- Stage I seamless feasibility screen (frozen before any run)

Governing: PI ruling `docs/reviews/jasa_round1/2026-10-21j-pi-ruling-stageB-seamless-recal.md` (second text);
plan `docs/reviews/jasa_round1/rev2-now/SEAMLESS-FEASIBILITY-PLAN.md` at commit 6f35fbfa, Sections 1-3 and 8.
Frozen 2026-10-21. Nothing here has been run on the shared university cluster. Edits after the first the shared university cluster submission are not allowed
except the job-id/ledger record; any change to a line below needs a new freeze and a note in FEAS-BUILD.md.

## 1. Design set

- `design/design_300.csv`, built by `R/build_design.R` (local; reproducible, rerun gives the same md5).
  Sets: H-LHS 1-100 (historical iter == 0, all four runs identical), N-LHS 101-200 (maximin LHS, seed 45001),
  PERT-grid 201-248, PERT-local 249-296 (seeds 45101-45104 for minimax, H0, balanced, H1), ANCHOR 297-300.
  Original bounds (RDS `bounds$stage1`, nmax_sa [20, 100]); clipped; nmax_sa, ev_sa, ev_ba, n_intervals rounded;
  n_add_ba continuous (the wrapper truncates it, as in the search); hr_threshold_sa = 1.0 fixed in the driver.
- `design/smoke_4.csv`: the four ANCHOR rows with smoke seeds 45201-45204 (smoke only, R = 200, not evidence).

## 2. Decision rule (plan Section 3.3, verbatim)

> Step 1, screen-feasible (R = 3,000, point estimates, historical buffer b = 0.0115, about 1.6 MCSE for power at 0.80):
> power >= 0.8115, type1 <= 0.0885, type1_between <= 0.0885 (full buffer, correcting the historical half buffer),
> P_conversion >= 0.5115, P_conversion_null <= 0.0885.
> 
> Step 2, select candidates. Rank screen-feasible points by their smallest standardized margin over the five
> constraints (margin / binomial MCSE at R = 3,000), descending, with ties broken by E0[N]. Take up to K = 10. Selection
> is frozen (rows written and hashed) before any confirmatory run.
> 
> Step 3, confirm. Each candidate is run once at R = 10,000 per scenario on fresh seeds **47001-47010**. Exact
> Clopper-Pearson one-sided limits at alpha = 0.05/(5K) (Bonferroni over 5 constraints x K candidates; with K = 10,
> alpha = 0.001). A candidate passes if
> - the power lower limit is >= 0.80 (point estimate about 0.813 or above at R = 10,000)
> - the type1 and type1_between upper limits are <= 0.10
> - the P_conversion lower limit is >= 0.50
> - the P_conversion_null upper limit is <= 0.10 (also reported against 0.50)
> 
> Outcomes:
> - **FEASIBLE**: at least one candidate passes Step 3. This demonstrates that the original architecture and bounds
>   contain a design meeting all five constraints under Weibull 1.3. It is evidence for launching Stage II. It is not
>   a certification (Stage II certifies).
> - **INFEASIBLE**: no screen-feasible point among the 300. This means a mechanism-directed screen of the original space
>   found no design meeting the constraints. Report the empirical frontier: the maximum power among points meeting the
>   four other constraints, and the closest-to-feasible vector with its margins. This is evidence, not proof, that the
>   architecture cannot meet power >= 0.80 under Weibull 1.3 at these bounds. Per the ruling, no extended search is
>   launched. The question returns to the PI.
> - **INCONCLUSIVE**: screen-feasible points exist but none passes Step 3 (winner's curse or thin margins). Report
>   with margins and return to the PI. No automatic rerun or added seeds.
> 
> Single look. No extension, no added points, no rerun after outcomes are seen. An infrastructure failure (job lost, no
> outcome read) may be rerun once on the same seeds, logged.

Implementation choices where the text is silent (see FEAS-BUILD.md): the standardized margin in Step 2 is the
signed distance to the NOMINAL bound (0.80, 0.10, 0.10, 0.50, 0.10) divided by the binomial MCSE at that bound,
sqrt(b(1 - b)/3,000); the frontier's "closest to feasible" uses the same standardization against the Step 1 (buffered)
thresholds. Clopper-Pearson counts are round(estimate x 10,000). A candidate with no confirm row gives NO OUTCOME
(infrastructure), not INCONCLUSIVE.

## 3. Constants

- Seeds: screen 46001-46300 (eval_seed = 46000 + point_id); confirm 47001-47010 (rank k gets 47000 + k);
  smoke 45201-45204; design generation 45001, 45101-45104.
- R per scenario: smoke 200, screen 3,000, confirm 10,000.
- Pr(convert | H0): bound 0.10 (as searched, plan Section 8 item 1); also reported against 0.50.
- Cap: 55.0 core-h on the separate ledger `$FEAS/ledger.tsv` (expected about 18).
- Engine: Weibull 1.3 through `pilot/verify/R/verify_m1_switch.R` (md5 3d6767acdccd845b0ce1dcb164cb6a1d, sourced from
  `$VERIFY/R` on the shared university cluster), library `$E2/R_libs_verify_m1` (VerifyM1PatchMD5 d12a0e20901ab56f23b675ea91ed56e9),
  F0 worktree 1863cecb, staged `multiseed_sensitivity_e54c5bb1.R` (md5 004d3c7a3050cae52f1444120ad46a04).
- Stage A M1 smoke references (saC1021, seed 3025, R 10,000): power 0.7097 / 0.7161 / 0.6935 / 0.7133 (minimax, H0,
  balanced, H1), within 4 MCSE at R 200.

## 4. Machine-readable lines (budget library and workers)

STAGEV_TOTAL_CAP_CORE_H: 55.0
STAGEV_ADMIT_MARGIN_CORE_H: 2.00
STAGEV_KILLWAIT_MAX_S: 30
STAGEV_SBATCH_TIMEOUT_S: 30
STAGEV_PRECOUNTED_JOBS: NONE
FEAS_SMOKE_CPUS: 2
FEAS_SMOKE_TIME_MIN: 10
FEAS_SCREEN_TASKS: 10
FEAS_SCREEN_POINTS_PER_TASK: 30
FEAS_SCREEN_CPUS: 19
FEAS_SCREEN_TIME_MIN: 14
FEAS_SCREEN_R: 3000
FEAS_CONFIRM_CPUS: 19
FEAS_CONFIRM_TIME_MIN: 10
FEAS_CONFIRM_R: 10000
FEAS_K_MAX: 10
FEAS_DESIGN_MD5: 88987cb201e05c0cd0850d6b2017fea8
FEAS_SMOKE_MD5: 2383629fbc78f1e3a93d2d5b2b5653ba

Admission worst case (tasks x CPUs x (time + 30 s)): smoke 0.350, screen 45.917, confirm (2 tasks) 6.650; total 52.917 core-h.

## 5. Identity (md5 at freeze)

- `R/build_design.R`: 40f1fbcd3354f2d7dfec12e75ad5a6d0
- `R/seamless_screen.R`: 1261a15cb3cb70a17243e55499a8495f
- `R/select_and_readout.R`: 32f6ed192c96ddb3acf8c1b89d5855ca
- `cluster/feas_env.sh`: cd999101195682aab848b6b5cbe9f5ab
- `cluster/feas.sbatch`: 5d6b1d1a956e5eac678006b02cbb3447
- `cluster/feas_submit.sh`: f0c7ea23805d2c4a9ad2b9b82e1c4dff
- `tests/synthetic_readout.R`: d534b7fc3fa932f6fd7c7bf96a6217b4
