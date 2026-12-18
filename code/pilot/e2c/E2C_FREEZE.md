# E2C_FREEZE -- optimizer comparison under the corrected model (frozen before any E2c search)

Governing: PI ruling `docs/reviews/jasa_round1/2026-10-23b-pi-ruling-e2-corrected-model.md` (E2c); frozen E2 manifest
`docs/reviews/jasa_round1/e2-scenB-manifest.md` (frozen at 002003a7, recorded values at HEAD); Tier 1 engine
`pilot/retune/RETUNE_T1_FREEZE.md` Sections 2 and 4. Build report: `docs/reviews/jasa_round1/rev2-now/E2C-BUILD.md`.
Field-by-field E2 vs E2c comparison: `pilot/e2c/manifest/e2_vs_e2c_fields.tsv`. Written 2026-10-23, before any E2c
search. Any change to a line below after the first E2c production submission needs a new freeze and a PI note.

## 1. What is the same as E2 (everything except the simulator and the certification rule the ruling sets)

Harness: the E2 pilot tree (job.sbatch, run_pilot_run.R, run_driver.R, problems.R, the optimizer adapters, select.R,
certify.R, analysis.R, analysis_e2.R) with additive, default-off E2c hooks only (Section 6). Methods and configurations:
BATON 0.4.0 F0 three-stage (F0-CONF, n_init 90, budgets 700/300/200, gate tiers 5,5, min stop 10, buffer 0.02), cBO
cbo-5, PSO pso-8, GA ga-4, SA sa-s3 (`tuning_choice_ext.json`, pilot `tuning_choice.json`); problem P-B
(`doublet_triplet_admissible_fut`, F0 1863cecb row, 9 coordinates and bounds of manifest Section 2, constraints power
>= 0.80 and type I <= 0.10, search buffer 0.011547, objective weighted_EN_N with w_N 0.5, w_0 1, w_1 0); comparator
budget n_match_B 282 (`B_match_PB.json`, E2's recorded value: the ruling fixes budgets, so E2c does not recompute it
from its own BATON arm); tuning offsets `tuning_offsets_B.json` (E2's, no tuning rerun); search seeds 1001-1005 and every
derived stream (evaluation search_seed x 1e5 + i, re-screen (seed + 50000) x 1000 + j, BATON root 1e9 + seed x 1e5);
stopping rules; selection policies P0, P1-k3, P1-k10, P-BATON; R 3,000 search and 10,000 re-screen; workers 16
(search) and 19 (certification); CPU binding `--hint=nomultithread --constraint=amd`; the shared university cluster general partition,
modules gcc/12.2.0 r/4.5.0; F0 worktree /proj/LAB/USER/pilot_ll/f0 at 1863cecb; comparator library
/proj/LAB/USER/pilot_ll/R_libs_comp (GA 3.2.5, globpso 1.3.1). E2 inputs copied into the E2c state directory
and checked by sha256 before every submission:

E2C_INPUT_SHA256_B_MATCH_PB: 45150b653fdc153ac4c03617f462d39f10033e656428093f64ea1dc176999f61
E2C_INPUT_SHA256_TUNING_CHOICE_EXT: 62ab6da968a588b4154f528ced9d6eccee891ccad21d5cdecbccacfa638585a8
E2C_INPUT_SHA256_TUNING_OFFSETS_B: 68caaee4cd04593238c4614e9621b9cd09984264af8277cd084631d541effece

## 2. Simulator (the one change; Tier 1 corrected model)

Library /proj/LAB/USER/e2_ll/R_libs_verify_m4 (Tier 1's): byte-identical to the E2 library R_libs_frozen in
every package except evolveTrial, which is 7565a17 + m4_nodropout.patch (checked by `submit_e2c.sh libcheck`). In every
E2c process, before any evaluation: verify_m4_install("off") then p6r_install("p6", "probe") (Tier 1 order), from the
deployed Tier 1 files whose md5 are below (= RETUNE_T1_FREEZE.md), with an echo check on every run_scenarios call
(`pilot/e2c/R/e2c_engine.R`).

E2C_LIB: /proj/LAB/USER/e2_ll/R_libs_verify_m4
E2C_ET_SHA: 7565a17c625573d2a697d0d4a85efb2fa6c58ad9
E2C_M4_PATCH_MD5: 83de2c8b2de1902630eddf00c334b508
E2C_BATON_VERSION: 0.4.0
E2C_F0_SHA: 1863cecb928eca56d4e52fe202542630568a5f35
E2C_P6R_PROTOCOL_MD5: 52d2b43cf69feccffeca53a9924d4b80
E2C_M4_SWITCH_MD5: 405f7d60e1a4be532821e3ba603227bc

## 3. Certification (ruling: as in Tier 1)

Every distinct design selected by any policy in any E2c run is certified in the run's certification job (E2's job
structure, cert_policy all), at R 10,000 per seed on each of ten fresh seeds (R 100,000 pooled, as Tier 1 certified
its Scenario B designs, RETUNE_T1_FREEZE.md Section 4), P6 + dropout off, 19 workers. Decision: exact one-sided
Clopper-Pearson on the pooled counts at alpha = 0.05 / m: certified iff power lower limit >= 0.80 and type I upper
limit <= 0.10; unresolved iff both pooled point estimates meet nominal but a limit does not; not certified otherwise.

Family (defined here, before any search): every certification statement of E2c, two one-sided checks per certified
design, at most 80 designs (20 comparator runs x P0, P1-k3, P1-k10 and 5 BATON runs x P0, P1-k3, P1-k10, P-BATON), so
m = 160 is fixed now; fewer distinct designs leave m at 160 (conservative). Bonferroni: familywise error over the
E2c statements at most 0.05. Composed acceptance at R 100,000: pooled power >= about 0.8043 and pooled type I <= about
0.0968 (computed from the exact limits; the search buffer 0.011547 at R 3,000 is unchanged from E2).

Seeds 940001-940010 are disjoint from: Tier 1 certification 900001-900010 and five-seed checks 1480001+10j+0..4;
Tier 2a 910001-910005; Tier 1 / xphil search seeds 1000001 + 20000k and their gate (+15001..15010) and warm-start
(+16001..16003) seeds; E2 certification 9001-9005, tuning and held-out 8001-8003, search 1001-1005 and the derived
E2/E2c streams above (none in 900000-999999: evaluation seeds >= 100100001, re-screen >= 51001001, SA restarts
seed + 100003k never equal 94000x, BATON >= 1.1e9); historical-rerun seeds (2025-2036, 3025-3029, 4025-4029,
7700001-7700016, 9001-9005, 12345, 99999 and the E2 streams); smoke and test seeds 6001-6999.

E2C_CERT_SEEDS: 940001-940010
E2C_CERT_R: 10000
E2C_FAMILY_M: 160
E2C_ALPHA: 0.0003125

## 4. Budget, ledger, time limits (machine-readable lines read by the pinned budget library)

Own ledger /proj/LAB/USER/e2_ll/e2c/ledger.tsv, cap 2,500 core-h (ruling), job names e2c_*, --no-requeue.
Admission per tranche (one tranche = the five searches of a method and their five dependent certification jobs):
measured spend (pinned library, sacct + squeue) + the remaining worst case of every unfinished ledger job (CPUs x
(time limit - elapsed) + KillWait) + the tranche's worst case <= cap - margin. A tranche that cannot be admitted once
no E2c job is running is REFUSED BY THE CAP and reported, not worked around (ruling). Tranche order: BATON, GA, SA,
PSO, then cBO (the four reported methods first; cBO is internal and not reported, ruling).

Time limits (E2's rule, manifest Section 12 item 2: the Slurm limit is the per-job stop at 1.5 x the pessimistic plan;
the plan is now E2's measured wall): search = ceil(1.5 x max E2 search wall of the method) (E2 run_records.csv);
certification = ceil(1.5 x 10 seeds x 2 designs x the method's slowest E2 certification evaluation at R 10,000 and 19
workers) (E2 sim ledgers, PB-sa-1003 from the recovery tree; 2 = the most distinct designs any E2 run certified; the
per-design wall varied fourfold across E2 designs, so the job-level E2 maximum doubled would be too tight for a run
that certifies two slow designs). For reference, Tier 1's five R24 restarts (this problem, corrected model, BATON 0.4.0,
n_init 90, 16 workers) took 2.8-3.5 h, inside the BATON search limit.

STAGEV_TOTAL_CAP_CORE_H: 2500.0
STAGEV_ADMIT_MARGIN_CORE_H: 5.00
STAGEV_KILLWAIT_MAX_S: 30
STAGEV_SBATCH_TIMEOUT_S: 30
STAGEV_PRECOUNTED_JOBS: NONE
E2C_TRANCHE_ORDER: baton,ga,sa,pso,cbo
E2C_SEARCH_TIME_MIN_BATON: 574
E2C_SEARCH_TIME_MIN_SA: 939
E2C_SEARCH_TIME_MIN_GA: 619
E2C_SEARCH_TIME_MIN_PSO: 734
E2C_SEARCH_TIME_MIN_CBO: 1214
E2C_CERT_TIME_MIN_BATON: 192
E2C_CERT_TIME_MIN_SA: 164
E2C_CERT_TIME_MIN_GA: 239
E2C_CERT_TIME_MIN_PSO: 93
E2C_CERT_TIME_MIN_CBO: 436
E2C_SMOKE_CPUS: 4
E2C_SMOKE_SEARCH_TIME_MIN: 30
E2C_SMOKE_BATON_TIME_MIN: 45
E2C_SMOKE_CERT_TIME_MIN: 40

Tranche worst cases (5 x 16 x (search + 30 s) + 5 x 19 x (certification + 30 s)): BATON 1070.8, SA 1513.1, GA 1205.2,
PSO 1127.4, cBO 2310.5 core-h. Projection at E2's measured cost (certification doubled): BATON 393.7, SA 444.9, GA
446.9, PSO 434.5, cBO 861.2, smoke about 7; reported four 1,720 + smoke, all five about 2,588 (> 2,500).

## 5. Authorization

`docs/reviews/jasa_round1/rev2-now/E2C_AUTHORIZATION.md` must hold the exact line
"E2c campaign authorization: APPROVED (PI ruling 2026-10-23b)"; every production submission checks it.

## 6. Harness changes for E2c (additive; default off; E2 code paths unchanged)

pilot/bin/run_pilot_run.R (source e2c_engine.R and e2c_activate() only when PILOT_E2C=1; E2c smoke labels),
pilot/cluster/ll_env.sh (LL_FROZEN from PILOT_LL_FROZEN when set), pilot/cluster/job.sbatch (forward the PILOT_E2C_*
variables only when PILOT_E2C=1), pilot/e2/analysis_e2.R (certification seed count and R per seed read from
E2_CERT_SEEDS and the new E2_CERT_R = 10000 instead of the literals 5, 50,000 and 10,000: identical values for E2).
New: pilot/e2c/ (this freeze, R/e2c_engine.R, analysis_e2c.R, cluster/, manifest/, tests/).
