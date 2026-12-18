# E2u readout, 15 runs (supersedes the 14-run `../e2u-analysis-2026-10-25/`, kept)

Same plan, freeze and script as `../e2u-analysis-2026-10-25/README.md`. Inputs fetched 2026-10-25 22:50 EDT into
`~/pilot_r1/e2u/results_live_2026-10-25d/` (no `jobs/engine/`, SHA256SUMS.local over 428 files). Command:

    Rscript pilot/e2u/analysis_e2u.R ~/pilot_r1/e2u/results_live_2026-10-25d docs/reviews/jasa_round1/e2u-analysis-2026-10-25d \
      pilot/e2u/E2U_FREEZE.md docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24

15 runs, 15 run-policy rows, 15 complete, 0 failure rows, 0 certified. PBU-ga-1003 is the deviation D1 search rerun
(6609678, 282 evaluations; its first 221 rows equal the killed run's) with the deviation D2 certification rerun
(6639690, 10 seeds, 18 min 52 s; seeds 940001 and 940002 equal the killed certification's rows). Its selected design
(N_max 80, 8 intervals) has pooled power 0.21425 (exact upper limit 0.218 at alpha 0.05/30), type I 0.00634, loss
28.34, not certified. Across the 15 runs power is 0.12 to 0.53 and 13 of 15 sit at N_max 80 (the others at 81 and 84).

Coordinator check: pooled power and type I of PBU-ga-1003 recomputed from its `sim_ledger.csv` (10 certification rows)
equal `e2u_run_policy.csv`.
