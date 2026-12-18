# Tier 1 retune selection (frozen)

Generated 2026-10-22 06:20:43 from /proj/LAB/USER/e2_ll/harness_retune/out/t1a; BATON 0.4.0.

## Selected designs

| design | task | rule | N_max | EN_null | power | type1 | weighted_EN_N | sel_feasible |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| R01 | T04 | merge rule (min weighted_EN_N among gate-feasible base + probes) |  32 | 11.359 | 0.8188 | 0.0143 | 11.355 | 5 |
| R02 | T07 | merge rule (min weighted_EN_N among gate-feasible base + probes) |  30 | 13.202 | 0.8571 | 0.0147 | 11.101 | 5 |
| R03 | T03 | merge rule (min weighted_EN_N among gate-feasible base + probes) |  30 | 21.536 | 0.9572 | 0.0136 | 30.173 | 5 |
| R23 | T11 | nearest to the five-restart mean among five-seed-feasible restarts (distance rank 1) | 103 | 58.846 | 0.8129 | 0.0789 | 58.784 | 5 |
| R24 | T17 | nearest to the five-restart mean among five-seed-feasible restarts (distance rank 1) |  91 | 63.954 | 0.8089 | 0.0900 | 50.821 | 5 |
| R25 | T22 | nearest to the five-restart mean among five-seed-feasible restarts (distance rank 3) |  86 | 70.763 | 0.8172 | 0.0920 | 86.359 | 5 |
| R27 | T23 | single search |  87 | 74.240 | 0.8166 | 0.0905 | 95.343 | 5 |
| R28 | T24 | single search |  85 | 66.950 | 0.8157 | 0.0954 | 72.879 | 5 |

## Between-restart variability, Scenario B (gate values, five restarts)

| design | restarts | N_max_mean | N_max_sd | N_max_min | N_max_max | E0N_mean | E0N_sd | E0N_min | E0N_max | obj_mean | obj_sd | five_seed_feasible |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| R23 | 5 | 101.8 | 9.7314 | 88 | 115 | 59.227 | 1.4827 | 58.060 | 61.733 | 59.146 | 1.3621 | 3 |
| R24 | 5 |  88.4 | 4.0988 | 83 |  92 | 65.869 | 3.0517 | 63.280 | 69.754 | 50.161 | 2.5259 | 4 |
| R25 | 5 |  84.8 | 1.6432 | 82 |  86 | 72.907 | 3.0315 | 70.763 | 77.747 | 85.175 | 1.6277 | 2 |

| design | task | restart | N_max | EN_null | weighted_EN_N | dist | rank | sel_feasible |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| R23 | T11 | 4 | 103 | 58.846 | 58.784 | 0.28468 | 1 | 5 |
| R23 | T08 | 1 |  99 | 59.270 | 59.154 | 0.28920 | 2 | 5 |
| R23 | T09 | 2 | 104 | 58.060 | 58.019 | 0.81847 | 3 | 4 |
| R23 | T12 | 5 | 115 | 58.224 | 58.317 | 1.51570 | 4 | 5 |
| R23 | T10 | 3 |  88 | 61.733 | 61.455 | 2.20640 | 5 | 3 |
| R24 | T17 | 5 |  91 | 63.954 | 50.821 | 0.89229 | 1 | 5 |
| R24 | T13 | 1 |  91 | 63.280 | 50.485 | 1.05920 | 2 | 5 |
| R24 | T14 | 2 |  85 | 63.770 | 46.996 | 1.07760 | 3 | 5 |
| R24 | T15 | 3 |  92 | 68.586 | 53.760 | 1.25080 | 4 | 5 |
| R24 | T16 | 4 |  83 | 69.754 | 48.743 | 1.83200 | 5 | 2 |
| R25 | T21 | 4 |  85 | 71.154 | 85.365 | 0.59077 | 1 | 3 |
| R25 | T20 | 3 |  86 | 70.820 | 86.359 | 1.00360 | 2 | 4 |
| R25 | T22 | 5 |  86 | 70.763 | 86.359 | 1.01660 | 3 | 5 |
| R25 | T19 | 2 |  85 | 77.747 | 85.394 | 1.60130 | 4 | 5 |
| R25 | T18 | 1 |  82 | 74.050 | 82.398 | 1.74520 | 5 | 2 |

Historical reference (RECAL_NOSNAP_RUNBOOK.md 6.2, 422eb40 with dropout): Minimax N_max 99.4 +/- 2.7, E0[N] 82.9 +/- 3.7;
Admissible 103.4 +/- 1.1, 72.7 +/- 0.9; Optimal 133.8 +/- 14.4, 65.9 +/- 2.6.

## Notes

- R01 (cohortA_H0_fut): candidates T01[base, obj 11.4547, gate feasible], T04[probe, obj 11.3551, gate feasible], T05[probe, obj 11.7838, gate feasible]; winner T04 (weighted_EN_N 11.3551; base 11.4547)
- R02 (cohortA_admissible_fut): candidates T02[base, obj 11.3886, gate feasible], T06[probe, obj 11.7581, gate feasible], T07[probe, obj 11.1008, gate feasible]; winner T07 (weighted_EN_N 11.1008; base 11.3886)
- R03 (cohortA_minimax_fut): candidates T03[base, obj 30.1726, gate feasible]; winner T03 (weighted_EN_N 30.1726; base 30.1726)
- R23: mean N_max 101.80 (SD 9.73), mean E0[N] 59.23 (SD 1.48); order by distance T11(r4, d=0.285, 5-seed 5/5) T08(r1, d=0.289, 5-seed 5/5) T09(r2, d=0.818, 5-seed 4/5) T12(r5, d=1.516, 5-seed 5/5) T10(r3, d=2.206, 5-seed 3/5)
- R24: mean N_max 88.40 (SD 4.10), mean E0[N] 65.87 (SD 3.05); order by distance T17(r5, d=0.892, 5-seed 5/5) T13(r1, d=1.059, 5-seed 5/5) T14(r2, d=1.078, 5-seed 5/5) T15(r3, d=1.251, 5-seed 5/5) T16(r4, d=1.832, 5-seed 2/5)
- R25: mean N_max 84.80 (SD 1.64), mean E0[N] 72.91 (SD 3.03); order by distance T21(r4, d=0.591, 5-seed 3/5) T20(r3, d=1.004, 5-seed 4/5) T22(r5, d=1.017, 5-seed 5/5) T19(r2, d=1.601, 5-seed 5/5) T18(r1, d=1.745, 5-seed 2/5)

cert_design.csv: 65 rows (design x certification seed), md5 1e1997bbfa44b232fced57f9d619d533
