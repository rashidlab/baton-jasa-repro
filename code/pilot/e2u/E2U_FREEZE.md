# E2U_FREEZE -- unconstrained PSO/GA/SA ablation on Scenario B (FROZEN 2026-10-24 after SMOKE PASS s2, before any production submission)

Governing: PI ruling 2026-10-24 (`docs/reviews/jasa_round1/HANDOFF-2026-10-24.md` Section 8); plan and breakage inventory
`docs/reviews/jasa_round1/rev2-now/E2U-PLAN-2026-10-24.md`; the E2c freeze `pilot/e2c/E2C_FREEZE.md` (unchanged, md5 below).
Build report: `docs/reviews/jasa_round1/rev2-now/E2U-BUILD.md`. Status FROZEN (smoke s2 passed 2026-10-24 11:58, harness core sha256 43407d5d...; was DRAFT for the smoke; production
submission refuses it until the coordinator sets E2U_FREEZE_STATUS to FROZEN and commits this file (plan Section E step 4).
Any change to a line below after the first E2u production submission needs a new freeze and a PI note.

Label (ruling): an additional analysis motivated by the completed constrained comparison, not part of the prespecified
E2c campaign. The constrained E2c comparison stays the primary benchmark. This is an ablation, not a retuned benchmark.

## 1. What is the same as E2c (everything except the comparators' handling of the constraints)

The E2c harness and engine with PILOT_E2C=1 (E2C_FREEZE.md Sections 1 and 2, read from the md5-checked E2c freeze below):
corrected simulator (Tier 1 library, e2c_activate(), echo check on every run_scenarios call), problem P-B (9 coordinates
and bounds, objective weighted_EN_N with w_N 0.5, w_0 1, w_1 0), comparator budget n_match_B 282 (E2's B_match_PB.json,
sha256 below), search seeds 1001-1005 and every derived stream (evaluation search_seed x 1e5 + i, SA restarts
seed + 100003 k), stopping rules (budget tracker, dedup, stall guard, restarts), R 3,000 search (no re-screen under
P0u only, Section 3), configurations pso-8, ga-4, sa-s3 (`tuning_choice_ext.json`, no retuning), tuning
offsets (`tuning_offsets_B.json`), workers 16 (search) and 19 (certification), CPU binding `--hint=nomultithread
--constraint=amd`, general partition, modules gcc/12.2.0 r/4.5.0, F0 worktree at 1863cecb, comparator library
/proj/LAB/USER/pilot_ll/R_libs_comp. BATON and cBO are not run (the BATON comparison reads the E2c primary
readout, `docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24/`).

E2U_FREEZE_STATUS: FROZEN
E2U_E2C_FREEZE_MD5: 0b6a1cc0810abe68dfdb8e63d627ad78
E2U_INPUT_SHA256_B_MATCH_PB: 45150b653fdc153ac4c03617f462d39f10033e656428093f64ea1dc176999f61
E2U_INPUT_SHA256_TUNING_CHOICE_EXT: 62ab6da968a588b4154f528ced9d6eccee891ccad21d5cdecbccacfa638585a8
E2U_INPUT_SHA256_TUNING_OFFSETS_B: 68caaee4cd04593238c4614e9621b9cd09984264af8277cd084631d541effece
E2U_METHODS: pso,ga,sa
E2U_CONFIG_PSO: pso-8
E2U_CONFIG_GA: ga-4
E2U_CONFIG_SA: sa-s3
E2U_N_MATCH_B: 282
E2U_SEARCH_SEEDS: 1001-1005

## 2. The change (ruling): raw objective, no constraint handling

In every E2u process (PILOT_E2U=1, which requires PILOT_E2C=1), `pilot/e2u/R/e2u_mode.R` replaces, in that process only:
the budget tracker's Deb-consistent penalty `tr$penalized` (used by PSO, GA fitness and SA) by the raw objective, a
non-finite objective scoring E2U_ERROR_SCORE (error handling, not constraint handling; the error gate of 2% still
applies); the GA postFitness Deb scalarization is not passed to GA::ga (GA maximizes minus the raw objective); the fixed
penalty-anchor assertion is off (no penalty ordering exists to protect). Every evaluation still records the constraint
check at the R 3,000 search buffer (power >= 0.811547, type I <= 0.088453) in the history column `point_feasible`
(= `search_feasible`), for reporting only.

E2U_ERROR_SCORE: 1000000

## 3. Selection (PI ruling 2026-10-24: P0u only)

P0u: the lowest R 3,000 raw objective over all non-errored search evaluations, point feasibility playing no role, no
rescue from the history. It is the only policy: no R 10,000 re-screen is run (no re-screen rows, replicates or charges),
and P1-k3, P1-k10 and P-BATON are not run. In the run state the policy keeps the harness key P0 (charge ledger,
checkpoints); the selection carries policy = "P0u".

E2U_POLICIES: P0u

## 4. Certification (plan Section B items 4-5)

The selected design of every run (one per run, 15 runs, at most 15) is certified in the run's certification job
(cert_policy all) by E2c's rule: seeds 940001-940010, R 10,000 each (pooled 100,000), P6 + dropout off, 19 workers, exact
one-sided Clopper-Pearson on the pooled counts. E2u is its own family: m = 30 (15 designs x 2 checks), alpha = 0.05 / 30;
fewer designs leave m at 30. Certified iff power lower limit >= 0.80 and type I upper limit <= 0.10; unresolved
iff both pooled point estimates meet nominal but a limit does not; not certified otherwise. The certification seeds are
E2c's, reused deliberately (handoff Section 8), so E2u, E2c and E2c-BATON share certification noise (paired). Reported
for every design, failures included: pooled power, type I, E0[N] and E1[N] (captured per simulator call, see Section 7),
loss, verdict, power shortfall max(0, 0.80 - power) and type I excess max(0, type I - 0.10).

E2U_CERT_SEEDS: 940001-940010
E2U_CERT_R: 10000
E2U_FAMILY_M: 30
E2U_ALPHA: 0.00166666666666667

## 5. Budget, ledger, time limits (machine-readable lines read by the pinned budget library)

Own ledger /proj/LAB/USER/e2_ll/e2u/ledger.tsv, cap 1,500 core-h (PI ruling 2026-10-24, replaces the proposed 1,200), job names e2u_*, --no-requeue,
state and results under /proj/LAB/USER/e2_ll/e2u/ only. Admission as E2c: measured spend (pinned library,
sacct + squeue) + the remaining worst case of every unfinished ledger job (CPUs x (time limit - elapsed) + KillWait) +
the unit's worst case <= cap - margin. Admission unit: one run (its search and its dependent certification), as built
under the 1,200 proposal, where tranche-level admission failed in every order. Under 1,500 tranche-level admission is
feasible in the order SA, GA, PSO at E2c's cost (build report, revision section; open item for the coordinator). A unit
refused once no E2u job is running is REFUSED BY THE CAP and reported, never a raised cap.

Time limits (plan B.6, from E2c's measured walls; E2c run_records.csv and sim ledgers, PB-pso-1003 and PB-sa-1004 from
the recovery tree): search = ceil(1.5 x max E2c search wall of the method): PSO 17,542.6 s, GA 21,998.4 s, SA
24,713.3 s; certification = ceil(1.5 x 10 seeds x 1 design (P0u only; 2 under the superseded P0u + P1u-k10 build) x the method's
slowest E2c certification evaluation at R 10,000 and 19 workers): PSO 273.0 s (PB-pso-1004 seed 940002), GA 170.3 s (PB-ga-1001 seed 940003), SA 222.8 s
(PB-sa-1001 seed 940010).

STAGEV_TOTAL_CAP_CORE_H: 1500.0
STAGEV_ADMIT_MARGIN_CORE_H: 5.00
STAGEV_KILLWAIT_MAX_S: 30
STAGEV_SBATCH_TIMEOUT_S: 30
STAGEV_PRECOUNTED_JOBS: NONE
E2U_ADMISSION_UNIT: run
E2U_RUN_ORDER: sa,ga,pso
E2U_SEARCH_TIME_MIN_PSO: 439
E2U_SEARCH_TIME_MIN_GA: 550
E2U_SEARCH_TIME_MIN_SA: 618
E2U_CERT_TIME_MIN_PSO: 69
E2U_CERT_TIME_MIN_GA: 43
E2U_CERT_TIME_MIN_SA: 56
E2U_SMOKE_CPUS: 4
E2U_SMOKE_SEARCH_TIME_MIN: 45
E2U_SMOKE_CERT_TIME_MIN: 60

Unit worst cases (16 x (search + 30 s) + 19 x (certification + 30 s)): PSO 139.2, GA 160.6, SA 182.8 core-h; tranche
(5 units) PSO 696.0, GA 802.9, SA 914.1; sum of the 15 unit worst cases 2,413.0. Projection (`cluster/e2u_admission_dryrun.R`)
at E2c's measured cost of the same method and seed (1,046.3 core-h for the 15 runs; E2c certified up to 3 policies' designs
per run, so its certification cost overstates E2u's one design), plus the smoke (assumed 5; worst case 21.2): per-run
admission in the order SA, GA, PSO admits 15 of 15 at 1.00 x (projected 1,051.3 core-h, smallest headroom 9.4) and at
1.25 x (1,312.8, smallest headroom 6.0); 13 of 15 at 1.50 x; all 15 up to 1.35 x E2c's cost.

## 6. Authorization

`docs/reviews/jasa_round1/rev2-now/E2U_AUTHORIZATION.md` must hold the exact line
"E2u ablation authorization: APPROVED (PI ruling 2026-10-24, HANDOFF-2026-10-24 Section 8)"; every production
submission checks it.

## 7. Harness changes for E2u (additive or default off; E2 and E2c code paths unchanged with PILOT_E2U unset)

pilot/bin/run_pilot_run.R (source e2u_mode.R and e2u_activate() only when PILOT_E2U=1; state$meta$e2u only when
e2u_mode.R defined e2u_state_meta, i.e. after activation), pilot/R/run_driver.R (driver_select: the policy list passes
through e2u_policy_filter, and the re-screen depth through e2u_rescreen_k, only when those functions exist, i.e. after
activation; under E2u the list is P0 and the depth 0), pilot/R/opt_ga.R (postFitness is NULL
only when the tracker carries e2u_raw = TRUE, set only by e2u_mode.R; one line changed, otherwise unchanged).
In-process replacements by e2u_activate() (nothing on disk is edited): make_budget_tracker (wrapped), rank_candidates,
select_p0, rescreen_designs (stops if reached: no re-screen), pool_and_classify (E2c's rule at the E2u family), pilot_problem (wrapped: the simulator call
appends EN_null and EN_alt per call to <results>/<run_id>/e2u_en_capture.csv, because the harness ledger does not carry
E0[N] or E1[N]), driver_search (wrapped: method, seed, n_evals and configuration guards).
New: pilot/e2u/ (this freeze, R/e2u_mode.R, analysis_e2u.R, cluster/, tests/).

## 8. Protocol deviation D1 (PI ruling 2026-10-25): rerun of PBU-ga-1003

PBU-ga-1003 (search job 6446604, ledger label unit_ga_1003) was killed at its 550 min search limit after 221 of 282
evaluations, and its certification job 6446605 was cancelled by the dependency. No resume exists. The PI ruled on
2026-10-25 that GA seed 1003 is rerun from scratch as a protocol deviation, with the cap raised from 1,500 to 1,600
core-h and a search limit of 900 min for this unit only. Every other limit is unchanged, including the GA certification
limit of 43 min (E2U_CERT_TIME_MIN_GA). The killed run is historical evidence. Its result directory and its run record are
moved, never deleted, into the archive directory named below under the results root, and the ledger rows of 6446604 and
6446605 are kept. The rerun keeps run_id PBU-ga-1003, seed 1003, configuration ga-4 and every derived stream, so it
repeats the frozen run with a longer limit. Its ledger label is unit_ga_1003r.

The lines of Sections 1 to 7 are unchanged, and STAGEV_TOTAL_CAP_CORE_H stays 1500.0 for the 14 completed units. The
pinned budget library reads exactly one cap line and refuses a second one, so the raised cap is the separate line
E2U_DEVIATION_CAP_CORE_H, read only by the deviation steps of submit_e2u.sh (devadmitcheck, devunit). The regular steps
admitcheck and unit are closed by this deviation, because the harness and freeze identity checks of `preflight prod` no
longer match the smoke. The deviation steps run `preflight dev`, which keeps every other guard and replaces the two
identity checks by these. (1) The harness manifest without the freeze, the authorization and submit_e2u.sh hashes to
E2U_DEVIATION_CORE_SHA256, computed on 2026-10-25 from the staged manifest whose full core sha256 is the smoke-tested
43407d5d... (SMOKE-PASS.txt). So every file a job runs is the smoke-tested file. (2) The machine-readable lines without
E2U_FREEZE_STATUS and without the E2U_DEVIATION_ lines hash to the smoke's freeze_lines_sha256 3192ab68... So no frozen
line changed. Both edited files carry new sha256 values in the staged HARNESS_MANIFEST, with a comment line naming this
deviation.

Unit worst case: 16 x (900 min + 30 s) + 19 x (43 min + 30 s) = 240.133 + 13.775 = 253.908 core-h. Spend on 2026-10-25
1,319.943 core-h with no E2u job unfinished, so 1,573.851 <= 1,600 - 5 (headroom 21.149).

E2U_DEVIATION_ID: D1
E2U_DEVIATION_RERUN_UNIT: ga-1003
E2U_DEVIATION_LEDGER_LABEL: unit_ga_1003r
E2U_DEVIATION_CAP_CORE_H: 1600.0
E2U_DEVIATION_SEARCH_TIME_MIN: 900
E2U_DEVIATION_ARCHIVE: archive_D1_PBU-ga-1003_killed_6446604
E2U_DEVIATION_CORE_SHA256: 5ec794c7ab52979aedfb9beb4b72232445754ea4f9a1d256c47d5923a4f588aa

## 9. Protocol deviation D2 (PI ruling 2026-10-25): certification-only rerun of PBU-ga-1003

The D1 rerun search 6609678 completed (282 evaluations, 52.160 core-h, node c151416). Its first 221 search rows equal
the killed run's on every design coordinate, objective, power and type I value. Its certification 6609679 was killed at the
frozen 43 min limit (E2U_CERT_TIME_MIN_GA) after 2 of 10 seeds, at 1,022 s and 1,275 s per seed on node c151408, against
60 to 270 s per seed in the other four GA certifications (GA 1001, same N_max 80, at most 270 s). The two seeds give
pooled power 0.209 with exact upper limit 0.218 at the freeze's alpha 0.05/30, so the outcome is not in doubt, but the
rule pools 100,000 replicates. The PI ruled on 2026-10-25 that the certification alone is rerun, all 10 seeds from
scratch, with a 300 min limit for this job only, under the D1 cap. Search, seeds, R, workers and rule are unchanged.
The killed certification is historical evidence. Its record, logs and the two certification rows of `sim_ledger.csv`
and `e2u_en_capture.csv` are moved into the archive directory named below. The live run directory is cut back to its
282 search rows (the first 283 lines of each file, a byte prefix), so the certification job sees the state the search
left, as in the E2c recovery of PB-sa-1004. Seeds 940001 and 940002 are rerun, and their values must equal the
archived ones. Ledger label unit_ga_1003c.

Worst case: 19 x (300 min + 30 s) = 95.158 core-h. Spend on 2026-10-25 1,385.000 core-h with no E2u job unfinished, so
1,480.158 <= 1,600 - 5.

E2U_DEVIATION_CERT_ID: D2
E2U_DEVIATION_CERT_LABEL: unit_ga_1003c
E2U_DEVIATION_CERT_TIME_MIN: 300
E2U_DEVIATION_CERT_ARCHIVE: archive_D2_CERT-PBU-ga-1003_killed_6609679
