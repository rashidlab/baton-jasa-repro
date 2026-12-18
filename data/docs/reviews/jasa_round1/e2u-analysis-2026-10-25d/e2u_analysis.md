# E2u ablation readout (raw objective, no constraint handling)

Freeze E2U_FREEZE.md (status FROZEN): certification family m = 30, alpha = 0.00166667, seeds 940001-940010 at R 10000.
Runs 15, run-policy rows 15 (complete 15, failure rows 0).

## Summary by method and policy

| method | policy | n_runs | n_complete | n_failure_rows | n_certified | n_unresolved | n_not_certified | yield | n_selected_point_feasible | n_power_below_0.80 | median_power_shortfall | max_power_shortfall | n_type1_above_0.10 | median_type1_excess | max_type1_excess | n_both_violated | certified_loss_median | certified_loss_min | certified_loss_max | search_frac_point_feasible_median |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| pso | P0u |     5 |     5 |     0 |     0 |     0 |     5 | 0/5 |     0 |     5 | 0.6114 | 0.6771 |     0 | NA | NA |     0 | NA | NA | NA | 0.1099 |
| ga | P0u |     5 |     5 |     0 |     0 |     0 |     5 | 0/5 |     0 |     5 | 0.5086 | 0.5857 |     0 | NA | NA |     0 | NA | NA | NA | 0.05674 |
| sa | P0u |     5 |     5 |     0 |     0 |     0 |     5 | 0/5 |     0 |     5 | 0.6259 | 0.6595 |     0 | NA | NA |     0 | NA | NA | NA |     0 |

## Run x policy

| run_id | policy | status | selected_eval_index | search_objective | search_point_feasible | verdict | cert_power | cert_type1 | cert_E0N | cert_E1N | cert_loss | power_shortfall | type1_excess |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| PBU-pso-1001 | P0u | complete |   265 | 26.93 | FALSE | not certified | 0.1267 | 0.00239 | 30.02 | 38.17 | 27.01 | 0.6733 |     0 |
| PBU-pso-1002 | P0u | complete |   245 | 27.46 | FALSE | not certified | 0.2391 | 0.00813 |  31.2 | 43.88 |  27.6 | 0.561 |     0 |
| PBU-pso-1003 | P0u | complete |   261 | 27.27 | FALSE | not certified | 0.1886 | 0.00462 | 30.78 | 41.92 | 27.39 | 0.6114 |     0 |
| PBU-pso-1004 | P0u | complete |   210 | 27.15 | FALSE | not certified | 0.1229 | 0.00253 | 30.36 | 38.11 | 27.18 | 0.6771 |     0 |
| PBU-pso-1005 | P0u | complete |   260 | 27.28 | FALSE | not certified | 0.1946 | 0.00631 |  30.5 | 41.06 | 27.25 | 0.6054 |     0 |
| PBU-ga-1001 | P0u | complete |   269 | 29.46 | FALSE | not certified | 0.4001 | 0.02338 | 34.86 | 52.17 | 29.43 |   0.4 |     0 |
| PBU-ga-1002 | P0u | complete |   244 | 31.95 | FALSE | not certified | 0.2914 | 0.01035 | 34.84 | 50.15 | 31.91 | 0.5086 |     0 |
| PBU-ga-1003 | P0u | complete |   282 | 28.28 | FALSE | not certified | 0.2142 | 0.00634 | 32.68 | 44.16 | 28.34 | 0.5857 |     0 |
| PBU-ga-1004 | P0u | complete |   264 |  35.5 | FALSE | not certified | 0.5324 | 0.02941 | 45.64 |  64.9 | 35.44 | 0.2676 |     0 |
| PBU-ga-1005 | P0u | complete |   245 | 28.26 | FALSE | not certified | 0.2595 | 0.00662 | 33.04 | 48.41 | 28.52 | 0.5405 |     0 |
| PBU-sa-1001 | P0u | complete |   129 | 26.94 | FALSE | not certified | 0.1405 | 0.00365 | 30.06 | 38.42 | 27.03 | 0.6595 |     0 |
| PBU-sa-1002 | P0u | complete |   220 | 27.05 | FALSE | not certified | 0.1413 | 0.00303 | 30.22 | 39.05 | 27.11 | 0.6587 |     0 |
| PBU-sa-1003 | P0u | complete |   279 | 29.28 | FALSE | not certified | 0.2147 | 0.00769 | 34.55 | 44.59 | 29.27 | 0.5853 |     0 |
| PBU-sa-1004 | P0u | complete |   221 | 26.89 | FALSE | not certified | 0.1747 | 0.0057 | 30.36 | 40.21 | 27.18 | 0.6253 |     0 |
| PBU-sa-1005 | P0u | complete |    88 |  27.1 | FALSE | not certified | 0.1741 | 0.00497 | 30.29 | 40.12 | 27.14 | 0.6259 |     0 |

## Search histories (point feasibility at the R 3,000 search buffer, reporting only)

| run_id | method | seed | n_search_evals | n_errored | n_point_feasible | frac_point_feasible | stop_reason | min_raw_objective |
|---|---|---|---|---|---|---|---|---|
| PBU-pso-1001 | pso |  1001 |   282 |     0 |    31 | 0.1099 | n_evals_reached | 26.93 |
| PBU-pso-1002 | pso |  1002 |   282 |     0 |    19 | 0.06738 | n_evals_reached | 27.46 |
| PBU-pso-1003 | pso |  1003 |   282 |     0 |    37 | 0.1312 | n_evals_reached | 27.27 |
| PBU-pso-1004 | pso |  1004 |   282 |     0 |    27 | 0.09574 | n_evals_reached | 27.15 |
| PBU-pso-1005 | pso |  1005 |   282 |     0 |    32 | 0.1135 | n_evals_reached | 27.28 |
| PBU-ga-1001 | ga |  1001 |   282 |     0 |    16 | 0.05674 | n_evals_reached | 29.46 |
| PBU-ga-1002 | ga |  1002 |   282 |     0 |    13 | 0.0461 | n_evals_reached | 31.95 |
| PBU-ga-1003 | ga |  1003 |   282 |     0 |    19 | 0.06738 | n_evals_reached | 28.28 |
| PBU-ga-1004 | ga |  1004 |   282 |     0 |    15 | 0.05319 | n_evals_reached |  35.5 |
| PBU-ga-1005 | ga |  1005 |   282 |     0 |    18 | 0.06383 | n_evals_reached | 28.26 |
| PBU-sa-1001 | sa |  1001 |   282 |     0 |    19 | 0.06738 | n_evals_reached | 26.94 |
| PBU-sa-1002 | sa |  1002 |   282 |     0 |     0 |     0 | n_evals_reached | 27.05 |
| PBU-sa-1003 | sa |  1003 |   282 |     0 |     0 |     0 | n_evals_reached | 29.28 |
| PBU-sa-1004 | sa |  1004 |   282 |     0 |     1 | 0.003546 | n_evals_reached | 26.89 |
| PBU-sa-1005 | sa |  1005 |   282 |     0 |     0 |     0 | n_evals_reached |  27.1 |

## E2c BATON (not rerun; docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24/run_policy.csv, 20 rows, 5 runs)

| policy | yield | certified_loss_median |
|---|---|---|
| P-BATON | 5/5 |  51.7 |
| P0 | 4/5 | 51.27 |
| P1-k10 | 5/5 |  51.7 |
| P1-k3 | 5/5 |  51.7 |

