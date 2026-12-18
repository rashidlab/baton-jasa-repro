# E2 analysis (E2c PRIMARY analysis (corrected model), 2026-10-24T08:17:21-0400)

INTERIM QC ARTIFACT: counts and logic only; no scientific interpretation (PI ruling Section 15).
Primary = prespecified pilot/R/analysis.R functions on the E2 allow-list; supplementary tables are labelled S1, S2.

Allow-listed runs: 25; complete: 20 (of which no certifiable design: 0); not complete: PB-cbo-1001 = pending (not started); PB-cbo-1002 = pending (not started); PB-cbo-1003 = pending (not started); PB-cbo-1004 = pending (not started); PB-cbo-1005 = pending (not started).
Search incomplete: none.
Excluded directories under the live root: jobs, production.

## Reconciliation

| item | expected | observed | match | note |
|---|---|---|---|---|
| allow-listed runs (manifest 5 methods x 5 seeds) | 25 | 25 | TRUE |  |
| runs complete (job records: search complete; certification complete or no certifiable design) | 25 | 20 | FALSE | not complete: PB-cbo-1001 = pending (not started); PB-cbo-1002 = pending (not started); PB-cbo-1003 = pending (not started); PB-cbo-1004 = pending (not started); PB-cbo-1005 = pending (not started) |
| complete runs, baton | 5 | 5 | TRUE |  |
| complete runs, cbo | 5 | 0 | FALSE |  |
| complete runs, pso | 5 | 5 | TRUE |  |
| complete runs, ga | 5 | 5 | TRUE |  |
| complete runs, sa | 5 | 5 | TRUE |  |
| search incomplete (time limit or failure; FLAG, kept out of comparisons) | 0 runs | 0 runs | TRUE |  |
| complete with no certifiable design (informational; unsuccessful in denominators) | 0 runs | 0 runs | TRUE |  |
| run_state meta (method, problem P-B, search seed) equals the allow-list | 0 mismatches | 0 mismatches | TRUE |  |
| run-policy rows (3 per comparator run, 4 per BATON run) | 65 | 65 | TRUE |  |
| each run carries exactly its manifest policies | 0 runs off | 0 runs off | TRUE |  |
| run-policy rows at P0 | 20 | 20 | TRUE |  |
| run-policy rows at P1-k3 | 20 | 20 | TRUE |  |
| run-policy rows at P1-k10 | 20 | 20 | TRUE |  |
| run-policy rows at P-BATON | 5 | 5 | TRUE |  |
| validator PASS (complete runs) | 20 | 20 | TRUE |  |
| cert rows = 10 x distinct selected designs | 220 | 220 | TRUE |  |
| each (run, policy) certified design has seeds 940001-940010 once each | 0 off | 0 off | TRUE |  |
| charge ledger: certification = 100,000 per (run, policy) | 0 off | 0 off | TRUE |  |
| comparator search evaluations = n_match_B 282 (S_match_B 846,000), tolerance 0 | 0 runs off | 0 runs off | TRUE |  |
| run_records (search + CERT job, status complete) replicates = sim ledger search / rescreen / cert | 0 runs off | 0 runs off | TRUE |  |

## Certification validity

| run_id | source | validator | n_cert_rows | n_designs | reasons |
|---|---|---|---|---|---|
| PB-baton-1001 | live | PASS | 10 | 1 |  |
| PB-baton-1002 | live | PASS | 20 | 2 |  |
| PB-baton-1003 | live | PASS | 10 | 1 |  |
| PB-baton-1004 | live | PASS | 10 | 1 |  |
| PB-baton-1005 | live | PASS | 10 | 1 |  |
| PB-pso-1001 | live | PASS | 10 | 1 |  |
| PB-pso-1002 | live | PASS | 10 | 1 |  |
| PB-pso-1003 | recovery | PASS | 10 | 1 |  |
| PB-pso-1004 | live | PASS | 10 | 1 |  |
| PB-pso-1005 | live | PASS | 10 | 1 |  |
| PB-ga-1001 | live | PASS | 10 | 1 |  |
| PB-ga-1002 | live | PASS | 10 | 1 |  |
| PB-ga-1003 | live | PASS | 20 | 2 |  |
| PB-ga-1004 | live | PASS | 10 | 1 |  |
| PB-ga-1005 | live | PASS | 10 | 1 |  |
| PB-sa-1001 | live | PASS | 10 | 1 |  |
| PB-sa-1002 | live | PASS | 10 | 1 |  |
| PB-sa-1003 | live | PASS | 10 | 1 |  |
| PB-sa-1004 | recovery | PASS | 10 | 1 |  |
| PB-sa-1005 | live | PASS | 10 | 1 |  |

## Cost ordering (frozen, tuning-inclusive; written before quality)

| problem | policy | method | n_A | n_BATON | C_A_min | C_A_max | C_BATON_min | C_BATON_max | ordering |
|---|---|---|---|---|---|---|---|---|---|
| P-B | P0 | pso | 5 | 5 | 5822000 | 5822000 | 758000 | 947000 | A costs more |
| P-B | P0 | ga | 5 | 5 | 5112000 | 5112000 | 758000 | 947000 | A costs more |
| P-B | P0 | sa | 5 | 5 | 5894000 | 5894000 | 758000 | 947000 | A costs more |
| P-B | P1-k3 | pso | 5 | 5 | 5852000 | 5852000 | 788000 | 977000 | A costs more |
| P-B | P1-k3 | ga | 5 | 5 | 5142000 | 5142000 | 788000 | 977000 | A costs more |
| P-B | P1-k3 | sa | 5 | 5 | 5924000 | 5924000 | 788000 | 977000 | A costs more |
| P-B | P1-k10 | pso | 5 | 5 | 5922000 | 5922000 | 858000 | 1047000 | A costs more |
| P-B | P1-k10 | ga | 5 | 5 | 5212000 | 5212000 | 858000 | 1047000 | A costs more |
| P-B | P1-k10 | sa | 5 | 5 | 5994000 | 5994000 | 858000 | 1047000 | A costs more |

## Cost ordering (amendment 2026-10-19: target-problem only, tuning excluded)

| problem | policy | method | n_A | n_BATON | C_A_min | C_A_max | C_BATON_min | C_BATON_max | ordering |
|---|---|---|---|---|---|---|---|---|---|
| P-B | P0 | pso | 5 | 5 | 946000 | 946000 | 758000 | 947000 | overlapping |
| P-B | P0 | ga | 5 | 5 | 946000 | 946000 | 758000 | 947000 | overlapping |
| P-B | P0 | sa | 5 | 5 | 946000 | 946000 | 758000 | 947000 | overlapping |
| P-B | P1-k3 | pso | 5 | 5 | 976000 | 976000 | 788000 | 977000 | overlapping |
| P-B | P1-k3 | ga | 5 | 5 | 976000 | 976000 | 788000 | 977000 | overlapping |
| P-B | P1-k3 | sa | 5 | 5 | 976000 | 976000 | 788000 | 977000 | overlapping |
| P-B | P1-k10 | pso | 5 | 5 | 1046000 | 1046000 | 858000 | 1047000 | overlapping |
| P-B | P1-k10 | ga | 5 | 5 | 1046000 | 1046000 | 858000 | 1047000 | overlapping |
| P-B | P1-k10 | sa | 5 | 5 | 1046000 | 1046000 | 858000 | 1047000 | overlapping |

## Per run and policy

| run_id | policy | status | flag | harness_status | validator | cert_source | certified_objective | total_workflow | tuning_offset | search | selection | certification | report |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| PB-baton-1001 | P0 | certified |  | certified | PASS | live | 53.98 | 929000 | 0 | 729000 | 100000 | 100000 | 0 |
| PB-baton-1001 | P1-k3 | certified |  | certified | PASS | live | 53.98 | 959000 | 0 | 729000 | 130000 | 100000 | 0 |
| PB-baton-1001 | P1-k10 | certified |  | certified | PASS | live | 53.98 | 1029000 | 0 | 729000 | 200000 | 100000 | 0 |
| PB-baton-1001 | P-BATON | certified |  | certified | PASS | live | 53.98 | 929000 | 0 | 729000 | 100000 | 100000 | 0 |
| PB-baton-1002 | P0 | not certified |  | not certified | PASS | live | NA | 794000 | 0 | 594000 | 100000 | 100000 | 0 |
| PB-baton-1002 | P1-k3 | certified |  | certified | PASS | live | 51.7 | 824000 | 0 | 594000 | 130000 | 100000 | 0 |
| PB-baton-1002 | P1-k10 | certified |  | certified | PASS | live | 51.7 | 894000 | 0 | 594000 | 200000 | 100000 | 0 |
| PB-baton-1002 | P-BATON | certified |  | certified | PASS | live | 51.7 | 794000 | 0 | 594000 | 100000 | 100000 | 0 |
| PB-baton-1003 | P0 | certified |  | certified | PASS | live | 48.17 | 938000 | 0 | 738000 | 100000 | 100000 | 0 |
| PB-baton-1003 | P1-k3 | certified |  | certified | PASS | live | 48.17 | 968000 | 0 | 738000 | 130000 | 100000 | 0 |
| PB-baton-1003 | P1-k10 | certified |  | certified | PASS | live | 48.17 | 1038000 | 0 | 738000 | 200000 | 100000 | 0 |
| PB-baton-1003 | P-BATON | certified |  | certified | PASS | live | 48.17 | 938000 | 0 | 738000 | 100000 | 100000 | 0 |
| PB-baton-1004 | P0 | certified |  | certified | PASS | live | 53.09 | 947000 | 0 | 747000 | 100000 | 100000 | 0 |
| PB-baton-1004 | P1-k3 | certified |  | certified | PASS | live | 53.09 | 977000 | 0 | 747000 | 130000 | 100000 | 0 |
| PB-baton-1004 | P1-k10 | certified |  | certified | PASS | live | 53.09 | 1047000 | 0 | 747000 | 200000 | 100000 | 0 |
| PB-baton-1004 | P-BATON | certified |  | certified | PASS | live | 53.09 | 947000 | 0 | 747000 | 100000 | 100000 | 0 |
| PB-baton-1005 | P0 | certified |  | certified | PASS | live | 49.45 | 758000 | 0 | 558000 | 100000 | 100000 | 0 |
| PB-baton-1005 | P1-k3 | certified |  | certified | PASS | live | 49.45 | 788000 | 0 | 558000 | 130000 | 100000 | 0 |
| PB-baton-1005 | P1-k10 | certified |  | certified | PASS | live | 49.45 | 858000 | 0 | 558000 | 200000 | 100000 | 0 |
| PB-baton-1005 | P-BATON | certified |  | certified | PASS | live | 49.45 | 758000 | 0 | 558000 | 100000 | 100000 | 0 |
| PB-pso-1001 | P0 | certified |  | certified | PASS | live | 56.14 | 5822000 | 4876000 | 846000 | 0 | 100000 | 0 |
| PB-pso-1001 | P1-k3 | certified |  | certified | PASS | live | 56.14 | 5852000 | 4876000 | 846000 | 30000 | 100000 | 0 |
| PB-pso-1001 | P1-k10 | certified |  | certified | PASS | live | 56.14 | 5922000 | 4876000 | 846000 | 100000 | 100000 | 0 |
| PB-pso-1002 | P0 | certified |  | certified | PASS | live | 52.68 | 5822000 | 4876000 | 846000 | 0 | 100000 | 0 |
| PB-pso-1002 | P1-k3 | certified |  | certified | PASS | live | 52.68 | 5852000 | 4876000 | 846000 | 30000 | 100000 | 0 |
| PB-pso-1002 | P1-k10 | certified |  | certified | PASS | live | 52.68 | 5922000 | 4876000 | 846000 | 100000 | 100000 | 0 |
| PB-pso-1003 | P0 | certified |  | certified | PASS | recovery | 56.09 | 5822000 | 4876000 | 846000 | 0 | 100000 | 0 |
| PB-pso-1003 | P1-k3 | certified |  | certified | PASS | recovery | 56.09 | 5852000 | 4876000 | 846000 | 30000 | 100000 | 0 |
| PB-pso-1003 | P1-k10 | certified |  | certified | PASS | recovery | 56.09 | 5922000 | 4876000 | 846000 | 100000 | 100000 | 0 |
| PB-pso-1004 | P0 | certified |  | certified | PASS | live | 52.84 | 5822000 | 4876000 | 846000 | 0 | 100000 | 0 |
| PB-pso-1004 | P1-k3 | certified |  | certified | PASS | live | 52.84 | 5852000 | 4876000 | 846000 | 30000 | 100000 | 0 |
| PB-pso-1004 | P1-k10 | certified |  | certified | PASS | live | 52.84 | 5922000 | 4876000 | 846000 | 100000 | 100000 | 0 |
| PB-pso-1005 | P0 | certified |  | certified | PASS | live | 55.86 | 5822000 | 4876000 | 846000 | 0 | 100000 | 0 |
| PB-pso-1005 | P1-k3 | certified |  | certified | PASS | live | 55.86 | 5852000 | 4876000 | 846000 | 30000 | 100000 | 0 |
| PB-pso-1005 | P1-k10 | certified |  | certified | PASS | live | 55.86 | 5922000 | 4876000 | 846000 | 100000 | 100000 | 0 |
| PB-ga-1001 | P0 | certified |  | certified | PASS | live | 52.96 | 5112000 | 4166000 | 846000 | 0 | 100000 | 0 |
| PB-ga-1001 | P1-k3 | certified |  | certified | PASS | live | 52.96 | 5142000 | 4166000 | 846000 | 30000 | 100000 | 0 |
| PB-ga-1001 | P1-k10 | certified |  | certified | PASS | live | 52.96 | 5212000 | 4166000 | 846000 | 100000 | 100000 | 0 |
| PB-ga-1002 | P0 | certified |  | certified | PASS | live | 57.49 | 5112000 | 4166000 | 846000 | 0 | 100000 | 0 |
| PB-ga-1002 | P1-k3 | certified |  | certified | PASS | live | 57.49 | 5142000 | 4166000 | 846000 | 30000 | 100000 | 0 |
| PB-ga-1002 | P1-k10 | certified |  | certified | PASS | live | 57.49 | 5212000 | 4166000 | 846000 | 100000 | 100000 | 0 |
| PB-ga-1003 | P0 | certified |  | certified | PASS | live | 63.81 | 5112000 | 4166000 | 846000 | 0 | 100000 | 0 |
| PB-ga-1003 | P1-k3 | certified |  | certified | PASS | live | 63.52 | 5142000 | 4166000 | 846000 | 30000 | 100000 | 0 |
| PB-ga-1003 | P1-k10 | certified |  | certified | PASS | live | 63.52 | 5212000 | 4166000 | 846000 | 100000 | 100000 | 0 |
| PB-ga-1004 | P0 | certified |  | certified | PASS | live | 57.17 | 5112000 | 4166000 | 846000 | 0 | 100000 | 0 |
| PB-ga-1004 | P1-k3 | certified |  | certified | PASS | live | 57.17 | 5142000 | 4166000 | 846000 | 30000 | 100000 | 0 |
| PB-ga-1004 | P1-k10 | certified |  | certified | PASS | live | 57.17 | 5212000 | 4166000 | 846000 | 100000 | 100000 | 0 |
| PB-ga-1005 | P0 | certified |  | certified | PASS | live | 55.61 | 5112000 | 4166000 | 846000 | 0 | 100000 | 0 |
| PB-ga-1005 | P1-k3 | certified |  | certified | PASS | live | 55.61 | 5142000 | 4166000 | 846000 | 30000 | 100000 | 0 |
| PB-ga-1005 | P1-k10 | certified |  | certified | PASS | live | 55.61 | 5212000 | 4166000 | 846000 | 100000 | 100000 | 0 |
| PB-sa-1001 | P0 | certified |  | certified | PASS | live | 53.13 | 5894000 | 4948000 | 846000 | 0 | 100000 | 0 |
| PB-sa-1001 | P1-k3 | certified |  | certified | PASS | live | 53.13 | 5924000 | 4948000 | 846000 | 30000 | 100000 | 0 |
| PB-sa-1001 | P1-k10 | certified |  | certified | PASS | live | 53.13 | 5994000 | 4948000 | 846000 | 100000 | 100000 | 0 |
| PB-sa-1002 | P0 | unresolved |  | unresolved | PASS | live | NA | 5894000 | 4948000 | 846000 | 0 | 100000 | 0 |
| PB-sa-1002 | P1-k3 | unresolved |  | unresolved | PASS | live | NA | 5924000 | 4948000 | 846000 | 30000 | 100000 | 0 |
| PB-sa-1002 | P1-k10 | unresolved |  | unresolved | PASS | live | NA | 5994000 | 4948000 | 846000 | 100000 | 100000 | 0 |
| PB-sa-1003 | P0 | certified |  | certified | PASS | live | 56.34 | 5894000 | 4948000 | 846000 | 0 | 100000 | 0 |
| PB-sa-1003 | P1-k3 | certified |  | certified | PASS | live | 56.34 | 5924000 | 4948000 | 846000 | 30000 | 100000 | 0 |
| PB-sa-1003 | P1-k10 | certified |  | certified | PASS | live | 56.34 | 5994000 | 4948000 | 846000 | 100000 | 100000 | 0 |
| PB-sa-1004 | P0 | not certified |  | not certified | PASS | recovery | NA | 5894000 | 4948000 | 846000 | 0 | 100000 | 0 |
| PB-sa-1004 | P1-k3 | not certified |  | not certified | PASS | recovery | NA | 5924000 | 4948000 | 846000 | 30000 | 100000 | 0 |
| PB-sa-1004 | P1-k10 | not certified |  | not certified | PASS | recovery | NA | 5994000 | 4948000 | 846000 | 100000 | 100000 | 0 |
| PB-sa-1005 | P0 | certified |  | certified | PASS | live | 49.65 | 5894000 | 4948000 | 846000 | 0 | 100000 | 0 |
| PB-sa-1005 | P1-k3 | certified |  | certified | PASS | live | 49.65 | 5924000 | 4948000 | 846000 | 30000 | 100000 | 0 |
| PB-sa-1005 | P1-k10 | certified |  | certified | PASS | live | 49.65 | 5994000 | 4948000 | 846000 | 100000 | 100000 | 0 |
| PB-cbo-1001 | P0 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1001 | P1-k3 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1001 | P1-k10 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1002 | P0 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1002 | P1-k3 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1002 | P1-k10 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1003 | P0 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1003 | P1-k3 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1003 | P1-k10 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1004 | P0 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1004 | P1-k3 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1004 | P1-k10 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1005 | P0 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1005 | P1-k3 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |
| PB-cbo-1005 | P1-k10 | pending (not started) |  | NA | NA | live | NA | NA | NA | NA | NA | NA | NA |

## Summary per method and policy (prespecified)

| problem | method | policy | n_runs | yield | n_unresolved | certified_objective_median_range | cost_median_range | cost_at_certified_median_range | first_certified_cost_median_range | rank1_false_feasible | errored | invalid | frac_total_n_le_32 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| P-B | baton | P-BATON | 5 | 5/5 | 0 | 51.7 [48.17, 53.98] | 9.29e+05 [7.58e+05, 9.47e+05] | 9.29e+05 [7.58e+05, 9.47e+05] | 9.29e+05 [7.58e+05, 9.47e+05] | 1/5 | 0 | 0 | 0 |
| P-B | baton | P0 | 5 | 4/5 | 0 | 51.27 [48.17, 53.98] | 9.29e+05 [7.58e+05, 9.47e+05] | 9.335e+05 [7.58e+05, 9.47e+05] | 9.335e+05 [7.58e+05, 9.47e+05] | 1/5 | 0 | 0 | 0 |
| P-B | ga | P0 | 5 | 5/5 | 0 | 57.17 [52.96, 63.81] | 5.112e+06 [5.112e+06, 5.112e+06] | 5.112e+06 [5.112e+06, 5.112e+06] | 5.112e+06 [5.112e+06, 5.112e+06] | 0/5 | 0 | 0 | 0 |
| P-B | pso | P0 | 5 | 5/5 | 0 | 55.86 [52.68, 56.14] | 5.822e+06 [5.822e+06, 5.822e+06] | 5.822e+06 [5.822e+06, 5.822e+06] | 5.822e+06 [5.822e+06, 5.822e+06] | 0/5 | 0 | 0 | 0 |
| P-B | sa | P0 | 5 | 3/5 | 1 | 53.13 [49.65, 56.34] | 5.894e+06 [5.894e+06, 5.894e+06] | 5.894e+06 [5.894e+06, 5.894e+06] | 5.894e+06 [5.894e+06, 5.894e+06] | 0/5 | 0 | 0 | 0 |
| P-B | baton | P1-k10 | 5 | 5/5 | 0 | 51.7 [48.17, 53.98] | 1.029e+06 [8.58e+05, 1.047e+06] | 1.029e+06 [8.58e+05, 1.047e+06] | 1.029e+06 [8.58e+05, 1.047e+06] | 1/5 | 0 | 0 | 0 |
| P-B | ga | P1-k10 | 5 | 5/5 | 0 | 57.17 [52.96, 63.52] | 5.212e+06 [5.212e+06, 5.212e+06] | 5.212e+06 [5.212e+06, 5.212e+06] | 5.212e+06 [5.212e+06, 5.212e+06] | 0/5 | 0 | 0 | 0 |
| P-B | pso | P1-k10 | 5 | 5/5 | 0 | 55.86 [52.68, 56.14] | 5.922e+06 [5.922e+06, 5.922e+06] | 5.922e+06 [5.922e+06, 5.922e+06] | 5.922e+06 [5.922e+06, 5.922e+06] | 0/5 | 0 | 0 | 0 |
| P-B | sa | P1-k10 | 5 | 3/5 | 1 | 53.13 [49.65, 56.34] | 5.994e+06 [5.994e+06, 5.994e+06] | 5.994e+06 [5.994e+06, 5.994e+06] | 5.994e+06 [5.994e+06, 5.994e+06] | 0/5 | 0 | 0 | 0 |
| P-B | baton | P1-k3 | 5 | 5/5 | 0 | 51.7 [48.17, 53.98] | 9.59e+05 [7.88e+05, 9.77e+05] | 9.59e+05 [7.88e+05, 9.77e+05] | 9.59e+05 [7.88e+05, 9.77e+05] | 1/5 | 0 | 0 | 0 |
| P-B | ga | P1-k3 | 5 | 5/5 | 0 | 57.17 [52.96, 63.52] | 5.142e+06 [5.142e+06, 5.142e+06] | 5.142e+06 [5.142e+06, 5.142e+06] | 5.142e+06 [5.142e+06, 5.142e+06] | 0/5 | 0 | 0 | 0 |
| P-B | pso | P1-k3 | 5 | 5/5 | 0 | 55.86 [52.68, 56.14] | 5.852e+06 [5.852e+06, 5.852e+06] | 5.852e+06 [5.852e+06, 5.852e+06] | 5.852e+06 [5.852e+06, 5.852e+06] | 0/5 | 0 | 0 | 0 |
| P-B | sa | P1-k3 | 5 | 3/5 | 1 | 53.13 [49.65, 56.34] | 5.924e+06 [5.924e+06, 5.924e+06] | 5.924e+06 [5.924e+06, 5.924e+06] | 5.924e+06 [5.924e+06, 5.924e+06] | 0/5 | 0 | 0 | 0 |

## Comparisons with BATON (prespecified reading rules; frozen cost ordering)

| problem | policy | method | n_A | n_BATON | yield_A | yield_BATON | yield_diff_ci_lo | yield_diff_ci_hi | mean_obj_A | mean_obj_BATON | diff_obj | pooled_mcse | seed_boot_se | obj_within_noise | yield_within_noise | cost_ordering | reading |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| P-B | P0 | pso | 5 | 5 | 5 | 4 | 0 | 0.6 | 54.72 | 51.17 | 3.55 | 0.01434 | 1.421 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P0 | ga | 5 | 5 | 5 | 4 | 0 | 0.6 | 57.41 | 51.17 | 6.234 | 0.01468 | 1.962 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P0 | sa | 5 | 5 | 3 | 4 | -0.8 | 0.4 | 53.04 | 51.17 | 1.865 | 0.0129 | 1.968 | TRUE | TRUE | A costs more | no detectable difference |
| P-B | P1-k3 | pso | 5 | 5 | 5 | 5 | 0 | 0 | 54.72 | 51.28 | 3.445 | 0.01393 | 1.17 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k3 | ga | 5 | 5 | 5 | 5 | 0 | 0 | 57.35 | 51.28 | 6.07 | 0.01394 | 1.806 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k3 | sa | 5 | 5 | 3 | 5 | -0.8 | 0 | 53.04 | 51.28 | 1.76 | 0.01243 | 1.851 | TRUE | TRUE | A costs more | no detectable difference |
| P-B | P1-k10 | pso | 5 | 5 | 5 | 5 | 0 | 0 | 54.72 | 51.28 | 3.445 | 0.01393 | 1.17 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k10 | ga | 5 | 5 | 5 | 5 | 0 | 0 | 57.35 | 51.28 | 6.07 | 0.01394 | 1.806 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k10 | sa | 5 | 5 | 3 | 5 | -0.8 | 0 | 53.04 | 51.28 | 1.76 | 0.01243 | 1.851 | TRUE | TRUE | A costs more | no detectable difference |

## Section 11 classification (prespecified)

| item | problem | class | evidence |
|---|---|---|---|
| pso vs BATON at P0: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 3.55, pooled MCSE 0.0143, seed-bootstrap SE 1.42, yield 5 vs 4 |
| ga vs BATON at P0: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 6.234, pooled MCSE 0.0147, seed-bootstrap SE 1.96, yield 5 vs 4 |
| pso vs BATON at P1-k3: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 3.445, pooled MCSE 0.0139, seed-bootstrap SE 1.17, yield 5 vs 5 |
| ga vs BATON at P1-k3: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 6.07, pooled MCSE 0.0139, seed-bootstrap SE 1.81, yield 5 vs 5 |
| pso vs BATON at P1-k10: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 3.445, pooled MCSE 0.0139, seed-bootstrap SE 1.17, yield 5 vs 5 |
| ga vs BATON at P1-k10: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 6.07, pooled MCSE 0.0139, seed-bootstrap SE 1.81, yield 5 vs 5 |
| sa at P1-k10: 3 of 5 runs certified | P-B | Monte Carlo uncertainty | statuses: certified, unresolved, certified, not certified, certified |

## Fixed-budget readout at B_match_B

| run_id | method | policy | n_search_evals | n_evals_budget | search_replicates | selection | status | certified_objective | n_match_B | S_match_B | B_match_B | search_plus_rescreen_le_B_match |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| PB-baton-1001 | baton | P0 | 243 | NA | 729000 | 100000 | certified | 53.98 | 282 | 846000 | 946000 | NA |
| PB-baton-1001 | baton | P1-k3 | 243 | NA | 729000 | 130000 | certified | 53.98 | 282 | 846000 | 946000 | NA |
| PB-baton-1001 | baton | P1-k10 | 243 | NA | 729000 | 200000 | certified | 53.98 | 282 | 846000 | 946000 | NA |
| PB-baton-1002 | baton | P0 | 198 | NA | 594000 | 100000 | not certified | NA | 282 | 846000 | 946000 | NA |
| PB-baton-1002 | baton | P1-k3 | 198 | NA | 594000 | 130000 | certified | 51.7 | 282 | 846000 | 946000 | NA |
| PB-baton-1002 | baton | P1-k10 | 198 | NA | 594000 | 200000 | certified | 51.7 | 282 | 846000 | 946000 | NA |
| PB-baton-1003 | baton | P0 | 246 | NA | 738000 | 100000 | certified | 48.17 | 282 | 846000 | 946000 | NA |
| PB-baton-1003 | baton | P1-k3 | 246 | NA | 738000 | 130000 | certified | 48.17 | 282 | 846000 | 946000 | NA |
| PB-baton-1003 | baton | P1-k10 | 246 | NA | 738000 | 200000 | certified | 48.17 | 282 | 846000 | 946000 | NA |
| PB-baton-1004 | baton | P0 | 249 | NA | 747000 | 100000 | certified | 53.09 | 282 | 846000 | 946000 | NA |
| PB-baton-1004 | baton | P1-k3 | 249 | NA | 747000 | 130000 | certified | 53.09 | 282 | 846000 | 946000 | NA |
| PB-baton-1004 | baton | P1-k10 | 249 | NA | 747000 | 200000 | certified | 53.09 | 282 | 846000 | 946000 | NA |
| PB-baton-1005 | baton | P0 | 186 | NA | 558000 | 100000 | certified | 49.45 | 282 | 846000 | 946000 | NA |
| PB-baton-1005 | baton | P1-k3 | 186 | NA | 558000 | 130000 | certified | 49.45 | 282 | 846000 | 946000 | NA |
| PB-baton-1005 | baton | P1-k10 | 186 | NA | 558000 | 200000 | certified | 49.45 | 282 | 846000 | 946000 | NA |
| PB-pso-1001 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 56.14 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1001 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 56.14 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1001 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 56.14 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1002 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 52.68 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1002 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 52.68 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1002 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 52.68 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1003 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 56.09 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1003 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 56.09 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1003 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 56.09 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1004 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 52.84 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1004 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 52.84 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1004 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 52.84 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1005 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 55.86 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1005 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 55.86 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1005 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 55.86 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1001 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 52.96 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1001 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 52.96 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1001 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 52.96 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1002 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 57.49 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1002 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 57.49 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1002 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 57.49 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1003 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 63.81 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1003 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 63.52 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1003 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 63.52 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1004 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 57.17 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1004 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 57.17 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1004 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 57.17 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1005 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 55.61 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1005 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 55.61 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1005 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 55.61 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1001 | sa | P0 | 282 | 282 | 846000 | 0 | certified | 53.13 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1001 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 53.13 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1001 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 53.13 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1002 | sa | P0 | 282 | 282 | 846000 | 0 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1002 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1002 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1003 | sa | P0 | 282 | 282 | 846000 | 0 | certified | 56.34 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1003 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 56.34 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1003 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 56.34 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1004 | sa | P0 | 282 | 282 | 846000 | 0 | not certified | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1004 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | not certified | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1004 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | not certified | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1005 | sa | P0 | 282 | 282 | 846000 | 0 | certified | 49.65 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1005 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 49.65 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1005 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 49.65 | 282 | 846000 | 946000 | TRUE |

## the shared university cluster allocated core-h (run_records)

| run_id | search_core_h | search_wall_h | cert_core_h | cert_wall_h | cert_source | failed_cert_attempt_core_h | search_source | failed_search_attempt_core_h |
|---|---|---|---|---|---|---|---|---|
| PB-baton-1001 | 97.73 | 6.108 | 10.17 | 0.5353 | live | 0 | live | 0 |
| PB-baton-1002 | 57.74 | 3.609 | 18.61 | 0.9793 | live | 0 | live | 0 |
| PB-baton-1003 | 116.6 | 7.285 | 14.79 | 0.7785 | live | 0 | live | 0 |
| PB-baton-1004 | 58.89 | 3.68 | 9.819 | 0.5168 | live | 0 | live | 0 |
| PB-baton-1005 | 45.73 | 2.858 | 5.64 | 0.2968 | live | 0 | live | 0 |
| PB-pso-1001 | 60.68 | 3.792 | 6.668 | 0.351 | live | 0 | live | 0 |
| PB-pso-1002 | 77.97 | 4.873 | 4.725 | 0.2487 | live | 0 | live | 0 |
| PB-pso-1003 | 52.29 | 3.268 | 3.125 | 0.1645 | recovery | 0 | recovery | 0.04118 |
| PB-pso-1004 | 67.49 | 4.218 | 12.41 | 0.6532 | live | 0 | live | 0 |
| PB-pso-1005 | 48.71 | 3.044 | 3.256 | 0.1714 | live | 0 | live | 0 |
| PB-ga-1001 | 97.77 | 6.111 | 6.566 | 0.3456 | live | 0 | live | 0 |
| PB-ga-1002 | 56.53 | 3.533 | 3.804 | 0.2002 | live | 0 | live | 0 |
| PB-ga-1003 | 61.51 | 3.845 | 8.331 | 0.4385 | live | 0 | live | 0 |
| PB-ga-1004 | 49.29 | 3.081 | 3.747 | 0.1972 | live | 0 | live | 0 |
| PB-ga-1005 | 70.75 | 4.422 | 4.966 | 0.2614 | live | 0 | live | 0 |
| PB-sa-1001 | 109.8 | 6.865 | 9.239 | 0.4863 | live | 0 | live | 0 |
| PB-sa-1002 | 38.28 | 2.392 | 6.607 | 0.3477 | live | 0 | live | 0 |
| PB-sa-1003 | 46.9 | 2.931 | 3.02 | 0.1589 | live | 0 | live | 0 |
| PB-sa-1004 | 59.3 | 3.706 | 8.167 | 0.4298 | recovery | 0.01752 | live | 0 |
| PB-sa-1005 | 61.23 | 3.827 | 3.084 | 0.1623 | live | 0 | live | 0 |

## SUPPLEMENTARY S1: shared certification randomness across designs

| metric | n_designs | n_seeds | F_seed | df1 | df2 | p_seed | mean_pairwise_cor | share_of_within_design_var |
|---|---|---|---|---|---|---|---|---|
| objective | 22 | 10 | 1.254 | 9 | 189 | 0.2647 | 0.00178 | 0.05635 |
| power | 22 | 10 | 1.237 | 9 | 189 | 0.2748 | 0.02304 | 0.05562 |
| type1 | 22 | 10 | 0.6237 | 9 | 189 | 0.7759 | -0.01936 | 0.02885 |

## SUPPLEMENTARY S2: certification-noise MCSE under common certification seeds

| policy | method | n_A | n_BATON | diff_obj | diff_from_seeds | crn_mcse | indep_mcse_empirical | pooled_mcse_analysisR | seed_boot_se_analysisR |
|---|---|---|---|---|---|---|---|---|---|
| P0 | pso | 5 | 4 | 3.55 | 3.55 | 0.02037 | 0.01843 | 0.01434 | 1.421 |
| P0 | ga | 5 | 4 | 6.234 | 6.234 | 0.02462 | 0.02188 | 0.01468 | 1.962 |
| P0 | sa | 3 | 4 | 1.865 | 1.865 | 0.02031 | 0.02165 | 0.0129 | 1.968 |
| P1-k3 | pso | 5 | 5 | 3.445 | 3.445 | 0.01767 | 0.01606 | 0.01393 | 1.17 |
| P1-k3 | ga | 5 | 5 | 6.07 | 6.07 | 0.02652 | 0.02303 | 0.01394 | 1.806 |
| P1-k3 | sa | 3 | 5 | 1.76 | 1.76 | 0.01739 | 0.01967 | 0.01243 | 1.851 |
| P1-k10 | pso | 5 | 5 | 3.445 | 3.445 | 0.01767 | 0.01606 | 0.01393 | 1.17 |
| P1-k10 | ga | 5 | 5 | 6.07 | 6.07 | 0.02652 | 0.02303 | 0.01394 | 1.806 |
| P1-k10 | sa | 3 | 5 | 1.76 | 1.76 | 0.01739 | 0.01967 | 0.01243 | 1.851 |


## E2 (frozen, original simulator) vs E2c (corrected model): method ranking by median best certified loss

E2 values: e2-primary-analysis-2026-10-20/summary.csv (422eb40, pointwise normal-bound certification at 9001-9005).
E2c values: this analysis (P6 + dropout off, exact one-sided Clopper-Pearson certification at 940001-940010).

| policy | method | yield_E2 | median_certified_loss_E2 | rank_E2 | yield_E2c | median_certified_loss_E2c | rank_E2c | rank_changed | note |
|---|---|---|---|---|---|---|---|---|---|
| P-BATON | baton | 5/5 | 61.03 | 1 | 5/5 | 51.7 | 1 | FALSE |  |
| P0 | baton | 5/5 | 61.03 | 1 | 4/5 | 51.27 | 1 | FALSE |  |
| P0 | sa | 3/5 | 67.46 | 3 | 3/5 | 53.13 | 2 | TRUE |  |
| P0 | pso | 3/5 | 66.49 | 2 | 5/5 | 55.86 | 3 | TRUE |  |
| P0 | ga | 5/5 | 73.84 | 4 | 5/5 | 57.17 | 4 | FALSE |  |
| P0 | cbo | 5/5 | 57.47 | NA | NA | NA | NA | NA | cBO: internal diagnostic, not reported, unranked |
| P1-k10 | baton | 5/5 | 61.03 | 1 | 5/5 | 51.7 | 1 | FALSE |  |
| P1-k10 | sa | 4/5 | 67.04 | 2 | 3/5 | 53.13 | 2 | FALSE |  |
| P1-k10 | pso | 4/5 | 67.86 | 3 | 5/5 | 55.86 | 3 | FALSE |  |
| P1-k10 | ga | 5/5 | 73.84 | 4 | 5/5 | 57.17 | 4 | FALSE |  |
| P1-k10 | cbo | 5/5 | 57.47 | NA | NA | NA | NA | NA | cBO: internal diagnostic, not reported, unranked |
| P1-k3 | baton | 5/5 | 61.03 | 1 | 5/5 | 51.7 | 1 | FALSE |  |
| P1-k3 | sa | 4/5 | 67.04 | 2 | 3/5 | 53.13 | 2 | FALSE |  |
| P1-k3 | pso | 4/5 | 67.86 | 3 | 5/5 | 55.86 | 3 | FALSE |  |
| P1-k3 | ga | 5/5 | 73.84 | 4 | 5/5 | 57.17 | 4 | FALSE |  |
| P1-k3 | cbo | 5/5 | 57.47 | NA | NA | NA | NA | NA | cBO: internal diagnostic, not reported, unranked |

