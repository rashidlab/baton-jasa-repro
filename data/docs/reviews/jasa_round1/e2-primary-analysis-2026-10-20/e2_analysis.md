# E2 analysis (E2 PRIMARY analysis, all 25 runs, read once 2026-10-20, 2026-10-20T09:45:10-0400)

INTERIM QC ARTIFACT: counts and logic only; no scientific interpretation (PI ruling Section 15).
Primary = prespecified pilot/R/analysis.R functions on the E2 allow-list; supplementary tables are labelled S1, S2.

Allow-listed runs: 25; complete: 25 (of which no certifiable design: 0); not complete: none.
Search incomplete: none.
Excluded directories under the live root: HOLDB-cbo-8001, HOLDB-ga-8001, HOLDB-pso-8001, HOLDB-sa-8001, jobs, pilot_tuning_import, production, TUNE-ga-ga-1-8001, TUNE-ga-ga-1-8002, TUNE-ga-ga-1-8003, TUNE-ga-ga-2-8001, TUNE-ga-ga-2-8002, TUNE-ga-ga-2-8003, TUNE-ga-ga-3-8001, TUNE-ga-ga-3-8002, TUNE-ga-ga-3-8003, TUNE-ga-ga-4-8001, TUNE-ga-ga-4-8002, TUNE-ga-ga-4-8003, TUNE-ga-ga-5-8001, TUNE-ga-ga-5-8002, TUNE-ga-ga-5-8003, TUNE-ga-ga-6-8001, TUNE-ga-ga-6-8002, TUNE-ga-ga-6-8003, TUNE-ga-ga-7-8001, TUNE-ga-ga-7-8002, TUNE-ga-ga-7-8003, TUNE-ga-ga-8-8001, TUNE-ga-ga-8-8002, TUNE-ga-ga-8-8003, TUNE-sa-sa-s1-8001, TUNE-sa-sa-s1-8002, TUNE-sa-sa-s1-8003, TUNE-sa-sa-s2-8001, TUNE-sa-sa-s2-8002, TUNE-sa-sa-s2-8003, TUNE-sa-sa-s3-8001, TUNE-sa-sa-s3-8002, TUNE-sa-sa-s3-8003, TUNE-sa-sa-s4-8001, TUNE-sa-sa-s4-8002, TUNE-sa-sa-s4-8003, TUNE-sa-sa-s5-8001, TUNE-sa-sa-s5-8002, TUNE-sa-sa-s5-8003, TUNE-sa-sa-s6-8001, TUNE-sa-sa-s6-8002, TUNE-sa-sa-s6-8003, TUNE-sa-sa-s7-8001, TUNE-sa-sa-s7-8002, TUNE-sa-sa-s7-8003, TUNE-sa-sa-s8-8001, TUNE-sa-sa-s8-8002, TUNE-sa-sa-s8-8003.

## Reconciliation

| item | expected | observed | match | note |
|---|---|---|---|---|
| allow-listed runs (manifest 5 methods x 5 seeds) | 25 | 25 | TRUE |  |
| runs complete (job records: search complete; certification complete or no certifiable design) | 25 | 25 | TRUE | not complete: |
| complete runs, baton | 5 | 5 | TRUE |  |
| complete runs, cbo | 5 | 5 | TRUE |  |
| complete runs, pso | 5 | 5 | TRUE |  |
| complete runs, ga | 5 | 5 | TRUE |  |
| complete runs, sa | 5 | 5 | TRUE |  |
| search incomplete (time limit or failure; FLAG, kept out of comparisons) | 0 runs | 0 runs | TRUE |  |
| complete with no certifiable design (informational; unsuccessful in denominators) | 0 runs | 0 runs | TRUE |  |
| run_state meta (method, problem P-B, search seed) equals the allow-list | 0 mismatches | 0 mismatches | TRUE |  |
| run-policy rows (3 per comparator run, 4 per BATON run) | 80 | 80 | TRUE |  |
| each run carries exactly its manifest policies | 0 runs off | 0 runs off | TRUE |  |
| run-policy rows at P0 | 25 | 25 | TRUE |  |
| run-policy rows at P1-k3 | 25 | 25 | TRUE |  |
| run-policy rows at P1-k10 | 25 | 25 | TRUE |  |
| run-policy rows at P-BATON | 5 | 5 | TRUE |  |
| validator PASS (complete runs) | 25 | 25 | TRUE |  |
| cert rows = 5 x distinct selected designs | 140 | 140 | TRUE |  |
| each (run, policy) certified design has seeds 9001-9005 once each | 0 off | 0 off | TRUE |  |
| charge ledger: certification = 50,000 per (run, policy) | 0 off | 0 off | TRUE |  |
| comparator search evaluations = n_match_B 282 (S_match_B 846,000), tolerance 0 | 0 runs off | 0 runs off | TRUE |  |
| run_records (search + CERT job, status complete) replicates = sim ledger search / rescreen / cert | 0 runs off | 0 runs off | TRUE |  |

## Certification validity

| run_id | source | validator | n_cert_rows | n_designs | reasons |
|---|---|---|---|---|---|
| PB-baton-1001 | live | PASS | 5 | 1 |  |
| PB-baton-1002 | live | PASS | 5 | 1 |  |
| PB-baton-1003 | live | PASS | 5 | 1 |  |
| PB-baton-1004 | live | PASS | 5 | 1 |  |
| PB-baton-1005 | live | PASS | 5 | 1 |  |
| PB-cbo-1001 | live | PASS | 5 | 1 |  |
| PB-cbo-1002 | live | PASS | 5 | 1 |  |
| PB-cbo-1003 | live | PASS | 5 | 1 |  |
| PB-cbo-1004 | live | PASS | 5 | 1 |  |
| PB-cbo-1005 | live | PASS | 5 | 1 |  |
| PB-pso-1001 | live | PASS | 5 | 1 |  |
| PB-pso-1002 | live | PASS | 10 | 2 |  |
| PB-pso-1003 | live | PASS | 5 | 1 |  |
| PB-pso-1004 | live | PASS | 5 | 1 |  |
| PB-pso-1005 | live | PASS | 5 | 1 |  |
| PB-ga-1001 | live | PASS | 5 | 1 |  |
| PB-ga-1002 | live | PASS | 5 | 1 |  |
| PB-ga-1003 | live | PASS | 5 | 1 |  |
| PB-ga-1004 | live | PASS | 5 | 1 |  |
| PB-ga-1005 | live | PASS | 10 | 2 |  |
| PB-sa-1001 | live | PASS | 5 | 1 |  |
| PB-sa-1002 | live | PASS | 5 | 1 |  |
| PB-sa-1003 | recovery | PASS | 5 | 1 |  |
| PB-sa-1004 | live | PASS | 5 | 1 |  |
| PB-sa-1005 | live | PASS | 10 | 2 |  |

## Cost ordering (frozen, tuning-inclusive; written before quality)

| problem | policy | method | n_A | n_BATON | C_A_min | C_A_max | C_BATON_min | C_BATON_max | ordering |
|---|---|---|---|---|---|---|---|---|---|
| P-B | P0 | cbo | 5 | 5 | 4079000 | 4079000 | 627000 | 996000 | A costs more |
| P-B | P0 | pso | 5 | 5 | 5772000 | 5772000 | 627000 | 996000 | A costs more |
| P-B | P0 | ga | 5 | 5 | 5062000 | 5062000 | 627000 | 996000 | A costs more |
| P-B | P0 | sa | 5 | 5 | 5844000 | 5844000 | 627000 | 996000 | A costs more |
| P-B | P1-k3 | cbo | 5 | 5 | 4109000 | 4109000 | 657000 | 1026000 | A costs more |
| P-B | P1-k3 | pso | 5 | 5 | 5802000 | 5802000 | 657000 | 1026000 | A costs more |
| P-B | P1-k3 | ga | 5 | 5 | 5092000 | 5092000 | 657000 | 1026000 | A costs more |
| P-B | P1-k3 | sa | 5 | 5 | 5874000 | 5874000 | 657000 | 1026000 | A costs more |
| P-B | P1-k10 | cbo | 5 | 5 | 4179000 | 4179000 | 727000 | 1096000 | A costs more |
| P-B | P1-k10 | pso | 5 | 5 | 5872000 | 5872000 | 727000 | 1096000 | A costs more |
| P-B | P1-k10 | ga | 5 | 5 | 5162000 | 5162000 | 727000 | 1096000 | A costs more |
| P-B | P1-k10 | sa | 5 | 5 | 5944000 | 5944000 | 727000 | 1096000 | A costs more |

## Cost ordering (amendment 2026-10-19: target-problem only, tuning excluded)

| problem | policy | method | n_A | n_BATON | C_A_min | C_A_max | C_BATON_min | C_BATON_max | ordering |
|---|---|---|---|---|---|---|---|---|---|
| P-B | P0 | cbo | 5 | 5 | 896000 | 896000 | 627000 | 996000 | overlapping |
| P-B | P0 | pso | 5 | 5 | 896000 | 896000 | 627000 | 996000 | overlapping |
| P-B | P0 | ga | 5 | 5 | 896000 | 896000 | 627000 | 996000 | overlapping |
| P-B | P0 | sa | 5 | 5 | 896000 | 896000 | 627000 | 996000 | overlapping |
| P-B | P1-k3 | cbo | 5 | 5 | 926000 | 926000 | 657000 | 1026000 | overlapping |
| P-B | P1-k3 | pso | 5 | 5 | 926000 | 926000 | 657000 | 1026000 | overlapping |
| P-B | P1-k3 | ga | 5 | 5 | 926000 | 926000 | 657000 | 1026000 | overlapping |
| P-B | P1-k3 | sa | 5 | 5 | 926000 | 926000 | 657000 | 1026000 | overlapping |
| P-B | P1-k10 | cbo | 5 | 5 | 996000 | 996000 | 727000 | 1096000 | overlapping |
| P-B | P1-k10 | pso | 5 | 5 | 996000 | 996000 | 727000 | 1096000 | overlapping |
| P-B | P1-k10 | ga | 5 | 5 | 996000 | 996000 | 727000 | 1096000 | overlapping |
| P-B | P1-k10 | sa | 5 | 5 | 996000 | 996000 | 727000 | 1096000 | overlapping |

## Per run and policy

| run_id | policy | status | flag | harness_status | validator | cert_source | certified_objective | total_workflow | tuning_offset | search | selection | certification | report |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| PB-baton-1001 | P0 | certified |  | certified | PASS | live | 60.76 | 627000 | 0 | 477000 | 100000 | 50000 | 0 |
| PB-baton-1001 | P1-k3 | certified |  | certified | PASS | live | 60.76 | 657000 | 0 | 477000 | 130000 | 50000 | 0 |
| PB-baton-1001 | P1-k10 | certified |  | certified | PASS | live | 60.76 | 727000 | 0 | 477000 | 200000 | 50000 | 0 |
| PB-baton-1001 | P-BATON | certified |  | certified | PASS | live | 60.76 | 627000 | 0 | 477000 | 100000 | 50000 | 0 |
| PB-baton-1002 | P0 | certified |  | certified | PASS | live | 64.26 | 807000 | 0 | 657000 | 100000 | 50000 | 0 |
| PB-baton-1002 | P1-k3 | certified |  | certified | PASS | live | 64.26 | 837000 | 0 | 657000 | 130000 | 50000 | 0 |
| PB-baton-1002 | P1-k10 | certified |  | certified | PASS | live | 64.26 | 907000 | 0 | 657000 | 200000 | 50000 | 0 |
| PB-baton-1002 | P-BATON | certified |  | certified | PASS | live | 64.26 | 807000 | 0 | 657000 | 100000 | 50000 | 0 |
| PB-baton-1003 | P0 | certified |  | certified | PASS | live | 61.03 | 996000 | 0 | 846000 | 100000 | 50000 | 0 |
| PB-baton-1003 | P1-k3 | certified |  | certified | PASS | live | 61.03 | 1026000 | 0 | 846000 | 130000 | 50000 | 0 |
| PB-baton-1003 | P1-k10 | certified |  | certified | PASS | live | 61.03 | 1096000 | 0 | 846000 | 200000 | 50000 | 0 |
| PB-baton-1003 | P-BATON | certified |  | certified | PASS | live | 61.03 | 996000 | 0 | 846000 | 100000 | 50000 | 0 |
| PB-baton-1004 | P0 | certified |  | certified | PASS | live | 60.62 | 798000 | 0 | 648000 | 100000 | 50000 | 0 |
| PB-baton-1004 | P1-k3 | certified |  | certified | PASS | live | 60.62 | 828000 | 0 | 648000 | 130000 | 50000 | 0 |
| PB-baton-1004 | P1-k10 | certified |  | certified | PASS | live | 60.62 | 898000 | 0 | 648000 | 200000 | 50000 | 0 |
| PB-baton-1004 | P-BATON | certified |  | certified | PASS | live | 60.62 | 798000 | 0 | 648000 | 100000 | 50000 | 0 |
| PB-baton-1005 | P0 | certified |  | certified | PASS | live | 63.55 | 771000 | 0 | 621000 | 100000 | 50000 | 0 |
| PB-baton-1005 | P1-k3 | certified |  | certified | PASS | live | 63.55 | 801000 | 0 | 621000 | 130000 | 50000 | 0 |
| PB-baton-1005 | P1-k10 | certified |  | certified | PASS | live | 63.55 | 871000 | 0 | 621000 | 200000 | 50000 | 0 |
| PB-baton-1005 | P-BATON | certified |  | certified | PASS | live | 63.55 | 771000 | 0 | 621000 | 100000 | 50000 | 0 |
| PB-cbo-1001 | P0 | certified |  | certified | PASS | live | 58.23 | 4079000 | 3183000 | 846000 | 0 | 50000 | 0 |
| PB-cbo-1001 | P1-k3 | certified |  | certified | PASS | live | 58.23 | 4109000 | 3183000 | 846000 | 30000 | 50000 | 0 |
| PB-cbo-1001 | P1-k10 | certified |  | certified | PASS | live | 58.23 | 4179000 | 3183000 | 846000 | 100000 | 50000 | 0 |
| PB-cbo-1002 | P0 | certified |  | certified | PASS | live | 58.14 | 4079000 | 3183000 | 846000 | 0 | 50000 | 0 |
| PB-cbo-1002 | P1-k3 | certified |  | certified | PASS | live | 58.14 | 4109000 | 3183000 | 846000 | 30000 | 50000 | 0 |
| PB-cbo-1002 | P1-k10 | certified |  | certified | PASS | live | 58.14 | 4179000 | 3183000 | 846000 | 100000 | 50000 | 0 |
| PB-cbo-1003 | P0 | certified |  | certified | PASS | live | 55.86 | 4079000 | 3183000 | 846000 | 0 | 50000 | 0 |
| PB-cbo-1003 | P1-k3 | certified |  | certified | PASS | live | 55.86 | 4109000 | 3183000 | 846000 | 30000 | 50000 | 0 |
| PB-cbo-1003 | P1-k10 | certified |  | certified | PASS | live | 55.86 | 4179000 | 3183000 | 846000 | 100000 | 50000 | 0 |
| PB-cbo-1004 | P0 | certified |  | certified | PASS | live | 57.47 | 4079000 | 3183000 | 846000 | 0 | 50000 | 0 |
| PB-cbo-1004 | P1-k3 | certified |  | certified | PASS | live | 57.47 | 4109000 | 3183000 | 846000 | 30000 | 50000 | 0 |
| PB-cbo-1004 | P1-k10 | certified |  | certified | PASS | live | 57.47 | 4179000 | 3183000 | 846000 | 100000 | 50000 | 0 |
| PB-cbo-1005 | P0 | certified |  | certified | PASS | live | 56.5 | 4079000 | 3183000 | 846000 | 0 | 50000 | 0 |
| PB-cbo-1005 | P1-k3 | certified |  | certified | PASS | live | 56.5 | 4109000 | 3183000 | 846000 | 30000 | 50000 | 0 |
| PB-cbo-1005 | P1-k10 | certified |  | certified | PASS | live | 56.5 | 4179000 | 3183000 | 846000 | 100000 | 50000 | 0 |
| PB-pso-1001 | P0 | certified |  | certified | PASS | live | 66.49 | 5772000 | 4876000 | 846000 | 0 | 50000 | 0 |
| PB-pso-1001 | P1-k3 | certified |  | certified | PASS | live | 66.49 | 5802000 | 4876000 | 846000 | 30000 | 50000 | 0 |
| PB-pso-1001 | P1-k10 | certified |  | certified | PASS | live | 66.49 | 5872000 | 4876000 | 846000 | 100000 | 50000 | 0 |
| PB-pso-1002 | P0 | not certified |  | not certified | PASS | live | NA | 5772000 | 4876000 | 846000 | 0 | 50000 | 0 |
| PB-pso-1002 | P1-k3 | certified |  | certified | PASS | live | 73.36 | 5802000 | 4876000 | 846000 | 30000 | 50000 | 0 |
| PB-pso-1002 | P1-k10 | certified |  | certified | PASS | live | 73.36 | 5872000 | 4876000 | 846000 | 100000 | 50000 | 0 |
| PB-pso-1003 | P0 | unresolved |  | unresolved | PASS | live | NA | 5772000 | 4876000 | 846000 | 0 | 50000 | 0 |
| PB-pso-1003 | P1-k3 | unresolved |  | unresolved | PASS | live | NA | 5802000 | 4876000 | 846000 | 30000 | 50000 | 0 |
| PB-pso-1003 | P1-k10 | unresolved |  | unresolved | PASS | live | NA | 5872000 | 4876000 | 846000 | 100000 | 50000 | 0 |
| PB-pso-1004 | P0 | certified |  | certified | PASS | live | 64.06 | 5772000 | 4876000 | 846000 | 0 | 50000 | 0 |
| PB-pso-1004 | P1-k3 | certified |  | certified | PASS | live | 64.06 | 5802000 | 4876000 | 846000 | 30000 | 50000 | 0 |
| PB-pso-1004 | P1-k10 | certified |  | certified | PASS | live | 64.06 | 5872000 | 4876000 | 846000 | 100000 | 50000 | 0 |
| PB-pso-1005 | P0 | certified |  | certified | PASS | live | 69.22 | 5772000 | 4876000 | 846000 | 0 | 50000 | 0 |
| PB-pso-1005 | P1-k3 | certified |  | certified | PASS | live | 69.22 | 5802000 | 4876000 | 846000 | 30000 | 50000 | 0 |
| PB-pso-1005 | P1-k10 | certified |  | certified | PASS | live | 69.22 | 5872000 | 4876000 | 846000 | 100000 | 50000 | 0 |
| PB-ga-1001 | P0 | certified |  | certified | PASS | live | 73.84 | 5062000 | 4166000 | 846000 | 0 | 50000 | 0 |
| PB-ga-1001 | P1-k3 | certified |  | certified | PASS | live | 73.84 | 5092000 | 4166000 | 846000 | 30000 | 50000 | 0 |
| PB-ga-1001 | P1-k10 | certified |  | certified | PASS | live | 73.84 | 5162000 | 4166000 | 846000 | 100000 | 50000 | 0 |
| PB-ga-1002 | P0 | certified |  | certified | PASS | live | 73.06 | 5062000 | 4166000 | 846000 | 0 | 50000 | 0 |
| PB-ga-1002 | P1-k3 | certified |  | certified | PASS | live | 73.06 | 5092000 | 4166000 | 846000 | 30000 | 50000 | 0 |
| PB-ga-1002 | P1-k10 | certified |  | certified | PASS | live | 73.06 | 5162000 | 4166000 | 846000 | 100000 | 50000 | 0 |
| PB-ga-1003 | P0 | certified |  | certified | PASS | live | 68.92 | 5062000 | 4166000 | 846000 | 0 | 50000 | 0 |
| PB-ga-1003 | P1-k3 | certified |  | certified | PASS | live | 68.92 | 5092000 | 4166000 | 846000 | 30000 | 50000 | 0 |
| PB-ga-1003 | P1-k10 | certified |  | certified | PASS | live | 68.92 | 5162000 | 4166000 | 846000 | 100000 | 50000 | 0 |
| PB-ga-1004 | P0 | certified |  | certified | PASS | live | 83.06 | 5062000 | 4166000 | 846000 | 0 | 50000 | 0 |
| PB-ga-1004 | P1-k3 | certified |  | certified | PASS | live | 83.06 | 5092000 | 4166000 | 846000 | 30000 | 50000 | 0 |
| PB-ga-1004 | P1-k10 | certified |  | certified | PASS | live | 83.06 | 5162000 | 4166000 | 846000 | 100000 | 50000 | 0 |
| PB-ga-1005 | P0 | certified |  | certified | PASS | live | 76.35 | 5062000 | 4166000 | 846000 | 0 | 50000 | 0 |
| PB-ga-1005 | P1-k3 | certified |  | certified | PASS | live | 76.08 | 5092000 | 4166000 | 846000 | 30000 | 50000 | 0 |
| PB-ga-1005 | P1-k10 | certified |  | certified | PASS | live | 76.08 | 5162000 | 4166000 | 846000 | 100000 | 50000 | 0 |
| PB-sa-1001 | P0 | certified |  | certified | PASS | live | 67.79 | 5844000 | 4948000 | 846000 | 0 | 50000 | 0 |
| PB-sa-1001 | P1-k3 | certified |  | certified | PASS | live | 67.79 | 5874000 | 4948000 | 846000 | 30000 | 50000 | 0 |
| PB-sa-1001 | P1-k10 | certified |  | certified | PASS | live | 67.79 | 5944000 | 4948000 | 846000 | 100000 | 50000 | 0 |
| PB-sa-1002 | P0 | unresolved |  | unresolved | PASS | live | NA | 5844000 | 4948000 | 846000 | 0 | 50000 | 0 |
| PB-sa-1002 | P1-k3 | unresolved |  | unresolved | PASS | live | NA | 5874000 | 4948000 | 846000 | 30000 | 50000 | 0 |
| PB-sa-1002 | P1-k10 | unresolved |  | unresolved | PASS | live | NA | 5944000 | 4948000 | 846000 | 100000 | 50000 | 0 |
| PB-sa-1003 | P0 | certified |  | certified | PASS | recovery | 66.62 | 5844000 | 4948000 | 846000 | 0 | 50000 | 0 |
| PB-sa-1003 | P1-k3 | certified |  | certified | PASS | recovery | 66.62 | 5874000 | 4948000 | 846000 | 30000 | 50000 | 0 |
| PB-sa-1003 | P1-k10 | certified |  | certified | PASS | recovery | 66.62 | 5944000 | 4948000 | 846000 | 100000 | 50000 | 0 |
| PB-sa-1004 | P0 | certified |  | certified | PASS | live | 67.46 | 5844000 | 4948000 | 846000 | 0 | 50000 | 0 |
| PB-sa-1004 | P1-k3 | certified |  | certified | PASS | live | 67.46 | 5874000 | 4948000 | 846000 | 30000 | 50000 | 0 |
| PB-sa-1004 | P1-k10 | certified |  | certified | PASS | live | 67.46 | 5944000 | 4948000 | 846000 | 100000 | 50000 | 0 |
| PB-sa-1005 | P0 | unresolved |  | unresolved | PASS | live | NA | 5844000 | 4948000 | 846000 | 0 | 50000 | 0 |
| PB-sa-1005 | P1-k3 | certified |  | certified | PASS | live | 64.41 | 5874000 | 4948000 | 846000 | 30000 | 50000 | 0 |
| PB-sa-1005 | P1-k10 | certified |  | certified | PASS | live | 64.41 | 5944000 | 4948000 | 846000 | 100000 | 50000 | 0 |

## Summary per method and policy (prespecified)

| problem | method | policy | n_runs | yield | n_unresolved | certified_objective_median_range | cost_median_range | cost_at_certified_median_range | first_certified_cost_median_range | rank1_false_feasible | errored | invalid | frac_total_n_le_32 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| P-B | baton | P-BATON | 5 | 5/5 | 0 | 61.03 [60.62, 64.26] | 7.98e+05 [6.27e+05, 9.96e+05] | 7.98e+05 [6.27e+05, 9.96e+05] | 7.98e+05 [6.27e+05, 9.96e+05] | 0/5 | 0 | 0 | 0 |
| P-B | baton | P0 | 5 | 5/5 | 0 | 61.03 [60.62, 64.26] | 7.98e+05 [6.27e+05, 9.96e+05] | 7.98e+05 [6.27e+05, 9.96e+05] | 7.98e+05 [6.27e+05, 9.96e+05] | 0/5 | 0 | 0 | 0 |
| P-B | cbo | P0 | 5 | 5/5 | 0 | 57.47 [55.86, 58.23] | 4.079e+06 [4.079e+06, 4.079e+06] | 4.079e+06 [4.079e+06, 4.079e+06] | 4.079e+06 [4.079e+06, 4.079e+06] | 0/5 | 0 | 0 | 0 |
| P-B | ga | P0 | 5 | 5/5 | 0 | 73.84 [68.92, 83.06] | 5.062e+06 [5.062e+06, 5.062e+06] | 5.062e+06 [5.062e+06, 5.062e+06] | 5.062e+06 [5.062e+06, 5.062e+06] | 0/5 | 0 | 0 | 0 |
| P-B | pso | P0 | 5 | 3/5 | 1 | 66.49 [64.06, 69.22] | 5.772e+06 [5.772e+06, 5.772e+06] | 5.772e+06 [5.772e+06, 5.772e+06] | 5.772e+06 [5.772e+06, 5.772e+06] | 1/5 | 0 | 0 | 0 |
| P-B | sa | P0 | 5 | 3/5 | 2 | 67.46 [66.62, 67.79] | 5.844e+06 [5.844e+06, 5.844e+06] | 5.844e+06 [5.844e+06, 5.844e+06] | 5.844e+06 [5.844e+06, 5.844e+06] | 1/5 | 0 | 0 | 0 |
| P-B | baton | P1-k10 | 5 | 5/5 | 0 | 61.03 [60.62, 64.26] | 8.98e+05 [7.27e+05, 1.096e+06] | 8.98e+05 [7.27e+05, 1.096e+06] | 8.98e+05 [7.27e+05, 1.096e+06] | 0/5 | 0 | 0 | 0 |
| P-B | cbo | P1-k10 | 5 | 5/5 | 0 | 57.47 [55.86, 58.23] | 4.179e+06 [4.179e+06, 4.179e+06] | 4.179e+06 [4.179e+06, 4.179e+06] | 4.179e+06 [4.179e+06, 4.179e+06] | 0/5 | 0 | 0 | 0 |
| P-B | ga | P1-k10 | 5 | 5/5 | 0 | 73.84 [68.92, 83.06] | 5.162e+06 [5.162e+06, 5.162e+06] | 5.162e+06 [5.162e+06, 5.162e+06] | 5.162e+06 [5.162e+06, 5.162e+06] | 0/5 | 0 | 0 | 0 |
| P-B | pso | P1-k10 | 5 | 4/5 | 1 | 67.86 [64.06, 73.36] | 5.872e+06 [5.872e+06, 5.872e+06] | 5.872e+06 [5.872e+06, 5.872e+06] | 5.872e+06 [5.872e+06, 5.872e+06] | 1/5 | 0 | 0 | 0 |
| P-B | sa | P1-k10 | 5 | 4/5 | 1 | 67.04 [64.41, 67.79] | 5.944e+06 [5.944e+06, 5.944e+06] | 5.944e+06 [5.944e+06, 5.944e+06] | 5.944e+06 [5.944e+06, 5.944e+06] | 1/5 | 0 | 0 | 0 |
| P-B | baton | P1-k3 | 5 | 5/5 | 0 | 61.03 [60.62, 64.26] | 8.28e+05 [6.57e+05, 1.026e+06] | 8.28e+05 [6.57e+05, 1.026e+06] | 8.28e+05 [6.57e+05, 1.026e+06] | 0/5 | 0 | 0 | 0 |
| P-B | cbo | P1-k3 | 5 | 5/5 | 0 | 57.47 [55.86, 58.23] | 4.109e+06 [4.109e+06, 4.109e+06] | 4.109e+06 [4.109e+06, 4.109e+06] | 4.109e+06 [4.109e+06, 4.109e+06] | 0/5 | 0 | 0 | 0 |
| P-B | ga | P1-k3 | 5 | 5/5 | 0 | 73.84 [68.92, 83.06] | 5.092e+06 [5.092e+06, 5.092e+06] | 5.092e+06 [5.092e+06, 5.092e+06] | 5.092e+06 [5.092e+06, 5.092e+06] | 0/5 | 0 | 0 | 0 |
| P-B | pso | P1-k3 | 5 | 4/5 | 1 | 67.86 [64.06, 73.36] | 5.802e+06 [5.802e+06, 5.802e+06] | 5.802e+06 [5.802e+06, 5.802e+06] | 5.802e+06 [5.802e+06, 5.802e+06] | 1/5 | 0 | 0 | 0 |
| P-B | sa | P1-k3 | 5 | 4/5 | 1 | 67.04 [64.41, 67.79] | 5.874e+06 [5.874e+06, 5.874e+06] | 5.874e+06 [5.874e+06, 5.874e+06] | 5.874e+06 [5.874e+06, 5.874e+06] | 1/5 | 0 | 0 | 0 |

## Comparisons with BATON (prespecified reading rules; frozen cost ordering)

| problem | policy | method | n_A | n_BATON | yield_A | yield_BATON | yield_diff_ci_lo | yield_diff_ci_hi | mean_obj_A | mean_obj_BATON | diff_obj | pooled_mcse | seed_boot_se | obj_within_noise | yield_within_noise | cost_ordering | reading |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| P-B | P0 | cbo | 5 | 5 | 5 | 5 | 0 | 0 | 57.24 | 62.04 | -4.803 | 0.01971 | 0.8015 | FALSE | TRUE | A costs more | better at higher cost (A); not cost-matched superiority |
| P-B | P0 | pso | 5 | 5 | 3 | 5 | -0.8 | 0 | 66.59 | 62.04 | 4.547 | 0.02356 | 1.438 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P0 | ga | 5 | 5 | 5 | 5 | 0 | 0 | 75.05 | 62.04 | 13 | 0.0238 | 2.158 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P0 | sa | 5 | 5 | 3 | 5 | -0.8 | 0 | 67.29 | 62.04 | 5.243 | 0.02466 | 0.7543 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k3 | cbo | 5 | 5 | 5 | 5 | 0 | 0 | 57.24 | 62.04 | -4.803 | 0.01971 | 0.8015 | FALSE | TRUE | A costs more | better at higher cost (A); not cost-matched superiority |
| P-B | P1-k3 | pso | 5 | 5 | 4 | 5 | -0.6 | 0 | 68.28 | 62.04 | 6.238 | 0.02142 | 1.834 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k3 | ga | 5 | 5 | 5 | 5 | 0 | 0 | 74.99 | 62.04 | 12.95 | 0.02389 | 2.151 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k3 | sa | 5 | 5 | 4 | 5 | -0.6 | 0 | 66.57 | 62.04 | 4.524 | 0.02309 | 0.9587 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k10 | cbo | 5 | 5 | 5 | 5 | 0 | 0 | 57.24 | 62.04 | -4.803 | 0.01971 | 0.8015 | FALSE | TRUE | A costs more | better at higher cost (A); not cost-matched superiority |
| P-B | P1-k10 | pso | 5 | 5 | 4 | 5 | -0.6 | 0 | 68.28 | 62.04 | 6.238 | 0.02142 | 1.834 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k10 | ga | 5 | 5 | 5 | 5 | 0 | 0 | 74.99 | 62.04 | 12.95 | 0.02389 | 2.151 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |
| P-B | P1-k10 | sa | 5 | 5 | 4 | 5 | -0.6 | 0 | 66.57 | 62.04 | 4.524 | 0.02309 | 0.9587 | FALSE | TRUE | A costs more | BATON at least as good at lower cost: a BATON cost-and-quality advantage |

## Section 11 classification (prespecified)

| item | problem | class | evidence |
|---|---|---|---|
| cbo vs BATON at P0: better at higher cost (A); not cost-matched superiority | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff -4.803, pooled MCSE 0.0197, seed-bootstrap SE 0.801, yield 5 vs 5 |
| pso vs BATON at P0: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Monte Carlo uncertainty | diff 4.547, pooled MCSE 0.0236, seed-bootstrap SE 1.44, yield 3 vs 5 |
| ga vs BATON at P0: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 13, pooled MCSE 0.0238, seed-bootstrap SE 2.16, yield 5 vs 5 |
| sa vs BATON at P0: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Monte Carlo uncertainty | diff 5.243, pooled MCSE 0.0247, seed-bootstrap SE 0.754, yield 3 vs 5 |
| cbo vs BATON at P1-k3: better at higher cost (A); not cost-matched superiority | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff -4.803, pooled MCSE 0.0197, seed-bootstrap SE 0.801, yield 5 vs 5 |
| pso vs BATON at P1-k3: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Monte Carlo uncertainty | diff 6.238, pooled MCSE 0.0214, seed-bootstrap SE 1.83, yield 4 vs 5 |
| ga vs BATON at P1-k3: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 12.95, pooled MCSE 0.0239, seed-bootstrap SE 2.15, yield 5 vs 5 |
| sa vs BATON at P1-k3: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Monte Carlo uncertainty | diff 4.524, pooled MCSE 0.0231, seed-bootstrap SE 0.959, yield 4 vs 5 |
| cbo vs BATON at P1-k10: better at higher cost (A); not cost-matched superiority | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff -4.803, pooled MCSE 0.0197, seed-bootstrap SE 0.801, yield 5 vs 5 |
| pso vs BATON at P1-k10: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Monte Carlo uncertainty | diff 6.238, pooled MCSE 0.0214, seed-bootstrap SE 1.83, yield 4 vs 5 |
| ga vs BATON at P1-k10: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Optimizer behaviour or Genuine finding (trajectory review required; not decided by script) | diff 12.95, pooled MCSE 0.0239, seed-bootstrap SE 2.15, yield 5 vs 5 |
| sa vs BATON at P1-k10: BATON at least as good at lower cost: a BATON cost-and-quality advantage | P-B | Monte Carlo uncertainty | diff 4.524, pooled MCSE 0.0231, seed-bootstrap SE 0.959, yield 4 vs 5 |
| pso at P1-k10: 4 of 5 runs certified | P-B | Monte Carlo uncertainty | statuses: certified, certified, unresolved, certified, certified |
| sa at P1-k10: 4 of 5 runs certified | P-B | Monte Carlo uncertainty | statuses: certified, unresolved, certified, certified, certified |

## Fixed-budget readout at B_match_B

| run_id | method | policy | n_search_evals | n_evals_budget | search_replicates | selection | status | certified_objective | n_match_B | S_match_B | B_match_B | search_plus_rescreen_le_B_match |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| PB-baton-1001 | baton | P0 | 159 | NA | 477000 | 100000 | certified | 60.76 | 282 | 846000 | 946000 | NA |
| PB-baton-1001 | baton | P1-k3 | 159 | NA | 477000 | 130000 | certified | 60.76 | 282 | 846000 | 946000 | NA |
| PB-baton-1001 | baton | P1-k10 | 159 | NA | 477000 | 200000 | certified | 60.76 | 282 | 846000 | 946000 | NA |
| PB-baton-1002 | baton | P0 | 219 | NA | 657000 | 100000 | certified | 64.26 | 282 | 846000 | 946000 | NA |
| PB-baton-1002 | baton | P1-k3 | 219 | NA | 657000 | 130000 | certified | 64.26 | 282 | 846000 | 946000 | NA |
| PB-baton-1002 | baton | P1-k10 | 219 | NA | 657000 | 200000 | certified | 64.26 | 282 | 846000 | 946000 | NA |
| PB-baton-1003 | baton | P0 | 282 | NA | 846000 | 100000 | certified | 61.03 | 282 | 846000 | 946000 | NA |
| PB-baton-1003 | baton | P1-k3 | 282 | NA | 846000 | 130000 | certified | 61.03 | 282 | 846000 | 946000 | NA |
| PB-baton-1003 | baton | P1-k10 | 282 | NA | 846000 | 200000 | certified | 61.03 | 282 | 846000 | 946000 | NA |
| PB-baton-1004 | baton | P0 | 216 | NA | 648000 | 100000 | certified | 60.62 | 282 | 846000 | 946000 | NA |
| PB-baton-1004 | baton | P1-k3 | 216 | NA | 648000 | 130000 | certified | 60.62 | 282 | 846000 | 946000 | NA |
| PB-baton-1004 | baton | P1-k10 | 216 | NA | 648000 | 200000 | certified | 60.62 | 282 | 846000 | 946000 | NA |
| PB-baton-1005 | baton | P0 | 207 | NA | 621000 | 100000 | certified | 63.55 | 282 | 846000 | 946000 | NA |
| PB-baton-1005 | baton | P1-k3 | 207 | NA | 621000 | 130000 | certified | 63.55 | 282 | 846000 | 946000 | NA |
| PB-baton-1005 | baton | P1-k10 | 207 | NA | 621000 | 200000 | certified | 63.55 | 282 | 846000 | 946000 | NA |
| PB-cbo-1001 | cbo | P0 | 282 | 282 | 846000 | 0 | certified | 58.23 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1001 | cbo | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 58.23 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1001 | cbo | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 58.23 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1002 | cbo | P0 | 282 | 282 | 846000 | 0 | certified | 58.14 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1002 | cbo | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 58.14 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1002 | cbo | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 58.14 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1003 | cbo | P0 | 282 | 282 | 846000 | 0 | certified | 55.86 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1003 | cbo | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 55.86 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1003 | cbo | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 55.86 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1004 | cbo | P0 | 282 | 282 | 846000 | 0 | certified | 57.47 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1004 | cbo | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 57.47 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1004 | cbo | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 57.47 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1005 | cbo | P0 | 282 | 282 | 846000 | 0 | certified | 56.5 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1005 | cbo | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 56.5 | 282 | 846000 | 946000 | TRUE |
| PB-cbo-1005 | cbo | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 56.5 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1001 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 66.49 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1001 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 66.49 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1001 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 66.49 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1002 | pso | P0 | 282 | 282 | 846000 | 0 | not certified | NA | 282 | 846000 | 946000 | TRUE |
| PB-pso-1002 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 73.36 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1002 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 73.36 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1003 | pso | P0 | 282 | 282 | 846000 | 0 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-pso-1003 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-pso-1003 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-pso-1004 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 64.06 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1004 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 64.06 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1004 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 64.06 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1005 | pso | P0 | 282 | 282 | 846000 | 0 | certified | 69.22 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1005 | pso | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 69.22 | 282 | 846000 | 946000 | TRUE |
| PB-pso-1005 | pso | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 69.22 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1001 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 73.84 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1001 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 73.84 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1001 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 73.84 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1002 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 73.06 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1002 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 73.06 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1002 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 73.06 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1003 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 68.92 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1003 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 68.92 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1003 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 68.92 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1004 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 83.06 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1004 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 83.06 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1004 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 83.06 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1005 | ga | P0 | 282 | 282 | 846000 | 0 | certified | 76.35 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1005 | ga | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 76.08 | 282 | 846000 | 946000 | TRUE |
| PB-ga-1005 | ga | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 76.08 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1001 | sa | P0 | 282 | 282 | 846000 | 0 | certified | 67.79 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1001 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 67.79 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1001 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 67.79 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1002 | sa | P0 | 282 | 282 | 846000 | 0 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1002 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1002 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1003 | sa | P0 | 282 | 282 | 846000 | 0 | certified | 66.62 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1003 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 66.62 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1003 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 66.62 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1004 | sa | P0 | 282 | 282 | 846000 | 0 | certified | 67.46 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1004 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 67.46 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1004 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 67.46 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1005 | sa | P0 | 282 | 282 | 846000 | 0 | unresolved | NA | 282 | 846000 | 946000 | TRUE |
| PB-sa-1005 | sa | P1-k3 | 282 | 282 | 846000 | 30000 | certified | 64.41 | 282 | 846000 | 946000 | TRUE |
| PB-sa-1005 | sa | P1-k10 | 282 | 282 | 846000 | 100000 | certified | 64.41 | 282 | 846000 | 946000 | TRUE |

## the shared university cluster allocated core-h (run_records)

| run_id | search_core_h | search_wall_h | cert_core_h | cert_wall_h | cert_source | failed_cert_attempt_core_h |
|---|---|---|---|---|---|---|
| PB-baton-1001 | 41.45 | 2.59 | 8.63 | 0.4542 | live | 0 |
| PB-baton-1002 | 102 | 6.372 | 9.834 | 0.5176 | live | 0 |
| PB-baton-1003 | 59.28 | 3.705 | 2.041 | 0.1074 | live | 0 |
| PB-baton-1004 | 81.86 | 5.116 | 4.215 | 0.2219 | live | 0 |
| PB-baton-1005 | 51.09 | 3.193 | 4.351 | 0.229 | live | 0 |
| PB-cbo-1001 | 215.8 | 13.49 | 15.13 | 0.7963 | live | 0 |
| PB-cbo-1002 | 185.1 | 11.57 | 16.32 | 0.8588 | live | 0 |
| PB-cbo-1003 | 109.1 | 6.822 | 7.303 | 0.3844 | live | 0 |
| PB-cbo-1004 | 90.95 | 5.685 | 3.059 | 0.161 | live | 0 |
| PB-cbo-1005 | 132.2 | 8.261 | 22.2 | 1.169 | live | 0 |
| PB-pso-1001 | 62.76 | 3.923 | 2.342 | 0.1232 | live | 0 |
| PB-pso-1002 | 60.61 | 3.788 | 8.956 | 0.4713 | live | 0 |
| PB-pso-1003 | 130.4 | 8.147 | 2.557 | 0.1346 | live | 0 |
| PB-pso-1004 | 70.94 | 4.434 | 2.345 | 0.1234 | live | 0 |
| PB-pso-1005 | 73.1 | 4.569 | 2.151 | 0.1132 | live | 0 |
| PB-ga-1001 | 109.9 | 6.869 | 3.369 | 0.1773 | live | 0 |
| PB-ga-1002 | 55.95 | 3.497 | 1.965 | 0.1034 | live | 0 |
| PB-ga-1003 | 52.73 | 3.295 | 6.584 | 0.3465 | live | 0 |
| PB-ga-1004 | 52.66 | 3.291 | 2.144 | 0.1129 | live | 0 |
| PB-ga-1005 | 105.4 | 6.588 | 21.08 | 1.11 | live | 0 |
| PB-sa-1001 | 64.48 | 4.03 | 2.776 | 0.1461 | live | 0 |
| PB-sa-1002 | 50.17 | 3.136 | 2.5 | 0.1316 | live | 0 |
| PB-sa-1003 | 166.9 | 10.43 | 2.922 | 0.1538 | recovery | 0.07 |
| PB-sa-1004 | 45.35 | 2.834 | 2.283 | 0.1202 | live | 0 |
| PB-sa-1005 | 75.79 | 4.737 | 10.63 | 0.5594 | live | 0 |

## SUPPLEMENTARY S1: shared certification randomness across designs

| metric | n_designs | n_seeds | F_seed | df1 | df2 | p_seed | mean_pairwise_cor | share_of_within_design_var |
|---|---|---|---|---|---|---|---|---|
| objective | 28 | 5 | 0.7085 | 4 | 108 | 0.5878 | -0.01176 | 0.02557 |
| power | 28 | 5 | 0.07315 | 4 | 108 | 0.9901 | -0.03639 | 0.002702 |
| type1 | 28 | 5 | 1.378 | 4 | 108 | 0.2463 | 0.006165 | 0.04856 |

## SUPPLEMENTARY S2: certification-noise MCSE under common certification seeds

| policy | method | n_A | n_BATON | diff_obj | diff_from_seeds | crn_mcse | indep_mcse_empirical | pooled_mcse_analysisR | seed_boot_se_analysisR |
|---|---|---|---|---|---|---|---|---|---|
| P0 | cbo | 5 | 5 | -4.803 | -4.803 | 0.03095 | 0.02478 | 0.01971 | 0.8015 |
| P0 | pso | 3 | 5 | 4.547 | 4.547 | 0.02374 | 0.02284 | 0.02356 | 1.438 |
| P0 | ga | 5 | 5 | 13 | 13 | 0.01388 | 0.01765 | 0.0238 | 2.158 |
| P0 | sa | 3 | 5 | 5.243 | 5.243 | 0.03464 | 0.02612 | 0.02466 | 0.7543 |
| P1-k3 | cbo | 5 | 5 | -4.803 | -4.803 | 0.03095 | 0.02478 | 0.01971 | 0.8015 |
| P1-k3 | pso | 4 | 5 | 6.238 | 6.238 | 0.02581 | 0.02425 | 0.02142 | 1.834 |
| P1-k3 | ga | 5 | 5 | 12.95 | 12.95 | 0.02599 | 0.02941 | 0.02389 | 2.151 |
| P1-k3 | sa | 4 | 5 | 4.524 | 4.524 | 0.02944 | 0.0225 | 0.02309 | 0.9587 |
| P1-k10 | cbo | 5 | 5 | -4.803 | -4.803 | 0.03095 | 0.02478 | 0.01971 | 0.8015 |
| P1-k10 | pso | 4 | 5 | 6.238 | 6.238 | 0.02581 | 0.02425 | 0.02142 | 1.834 |
| P1-k10 | ga | 5 | 5 | 12.95 | 12.95 | 0.02599 | 0.02941 | 0.02389 | 2.151 |
| P1-k10 | sa | 4 | 5 | 4.524 | 4.524 | 0.02944 | 0.0225 | 0.02309 | 0.9587 |

