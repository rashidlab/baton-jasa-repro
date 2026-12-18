# Tier 1 retune certification readout

Generated 2026-10-22 08:24:04 from /proj/LAB/USER/e2_ll/harness_retune/out/c1a, /proj/LAB/USER/e2_ll/harness_retune/out/c1a_r; selection /proj/LAB/USER/e2_ll/harness_retune/out/select_t1a.

## 1. Verdicts (P6, dropout off; pooled counts, simultaneous one-sided CP)

| design | task | family | alpha | tasks_ok | n_pooled | power | power_LL | power_margin | type1 | type1_UL | type1_margin | N_max | E0N | E0N_mcse | verdict |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| R01 | T04 | F1p | 0.00208333 |  5 | 5e+04 | 0.82138 | 0.816425 | 0.01642460 | 0.01406 | 0.0156361 | 0.08436390 |  32 | 11.2223 | 0.0212061 | certified |
| R02 | T07 | F1p | 0.00208333 |  5 | 5e+04 | 0.86090 | 0.856414 | 0.05641380 | 0.01540 | 0.0170451 | 0.08295490 |  30 | 13.2804 | 0.0259028 | certified |
| R03 | T03 | F1p | 0.00208333 |  5 | 5e+04 | 0.96052 | 0.957961 | 0.15796100 | 0.01232 | 0.0138012 | 0.08619880 |  30 | 21.4467 | 0.0138438 | certified |
| R23 | T11 | F1p | 0.00208333 | 10 | 1e+05 | 0.80446 | 0.800844 | 0.00084371 | 0.08235 | 0.0848701 | 0.01512990 | 103 | 59.2282 | 0.0866673 | certified |
| R24 | T17 | F1p | 0.00208333 | 10 | 1e+05 | 0.81008 | 0.806503 | 0.00650305 | 0.08629 | 0.0888633 | 0.01113670 |  91 | 63.8694 | 0.0446716 | certified |
| R25 | T22 | F1p | 0.00208333 | 10 | 1e+05 | 0.81671 | 0.813181 | 0.01318100 | 0.09373 | 0.0963994 | 0.00360057 |  86 | 70.8033 | 0.0482754 | certified |
| R27 | T23 | F2p | 0.01250000 | 10 | 1e+05 | 0.81452 | 0.811748 | 0.01174840 | 0.09349 | 0.0955734 | 0.00442656 |  87 | 74.2236 | 0.0329053 | certified |
| R28 | T24 | F2p | 0.01250000 | 10 | 1e+05 | 0.81168 | 0.808892 | 0.00889237 | 0.09486 | 0.0969569 | 0.00304311 |  85 | 66.8567 | 0.0489641 | certified |

Every design resolved.

## 2. Dominance (P6 rule, point estimates; E0[N] difference with unpaired MCSE)

Scope (PI ruling 2026-10-21n D3): comparisons among the tier 1 searches' certified designs only; 'dominates' means
non-dominated or dominating among evaluated designs, not global optimality. Earlier #27/#28 conclusions are not carried over.

| pair | N_max | N_max_comp | E0N | E0N_comp | E0N_diff | E0N_diff_mcse | dominates_points | design_certified | comparator_certified | state |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| R27 vs R25 | 87 | 86 | 74.2236 | 70.8033 | 3.42029 | 0.0584232 | FALSE | TRUE | TRUE | S2 certified, does not dominate |
| R28 vs R24 | 85 | 91 | 66.8567 | 63.8694 | 2.98734 | 0.0662800 | FALSE | TRUE | TRUE | S2 certified, does not dominate |

## 3. Between-restart variability (Scenario B, from the frozen selection)

| design | restarts | N_max_mean | N_max_sd | N_max_min | N_max_max | E0N_mean | E0N_sd | E0N_min | E0N_max | obj_mean | obj_sd | five_seed_feasible |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| R23 | 5 | 101.8 | 9.73139 | 88 | 115 | 59.2268 | 1.48272 | 58.0605 | 61.7331 | 59.1459 | 1.36213 | 3 |
| R24 | 5 |  88.4 | 4.09878 | 83 |  92 | 65.8687 | 3.05175 | 63.2802 | 69.7535 | 50.1610 | 2.52589 | 4 |
| R25 | 5 |  84.8 | 1.64317 | 82 |  86 | 72.9069 | 3.03149 | 70.7628 | 77.7473 | 85.1750 | 1.62773 | 2 |

## 4. Compute

- Actual allocation to date on this ledger (passed in): 1213.299 core-h
- Certification rows, wall x CPUs: 37.093 core-h
