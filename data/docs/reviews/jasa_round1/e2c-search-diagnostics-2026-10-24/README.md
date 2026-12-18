# E2c search-history diagnostics (P-B), 2026-10-24

Diagnostics read from the finished E2c ledgers for problem P-B (Scenario B
multi-arm calibration), methods baton, pso, ga, sa, seeds 1001-1005. No
simulation was run. cBO was not run in E2c and is not included.

## Command

```
Rscript pilot/e2c/search_diagnostics_e2c.R ~/pilot_r1/e2c/results_live \
  ~/pilot_r1/e2c/results_certrecovery \
  docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24 \
  docs/reviews/jasa_round1/e2c-search-diagnostics-2026-10-24
```

PB-sa-1004 and PB-pso-1003 are read from `results_certrecovery`, all other
runs from `results_live`. Certification verdicts are `final_selection_status`
in `e2c-primary-analysis-2026-10-24/run_policy.csv`, not recomputed. The
selected design per policy is read from `run_state.rds$selections` (every run
has one checkpoint).

## Definitions

Nominal constraints are power >= 0.80 and type1 <= 0.10. The loss is the
ledger column `objective` (lower is better). Rows with purpose "report" and
errored rows (NA objective, power or type1, or error_flag TRUE) are excluded
from every metric and counted.

M1, infeasible evaluation rate (search rows, R = 3000).

- `share_infeasible`: share of search evaluations whose point estimates
  violate at least one constraint. `share_power_violating` and
  `share_type1_violating` give each constraint separately.
- `share_clearly_infeasible`: power + 2 power_se < 0.80 or
  type1 - 2 type1_se > 0.10.
- `share_near_boundary`: |power - 0.80| <= 2 power_se or
  |type1 - 0.10| <= 2 type1_se.
- `median_power_shortfall` (0.80 - power) among power-violating evaluations,
  `median_type1_excess` (type1 - 0.10) among type1-violating evaluations.
- `by_third.csv`: the same shares within the first, middle and last third of
  each run's search rows in evaluation order (row i of n falls in third
  ceiling(3i/n)), with the evaluation-index range and the cumulative search
  replicates at the end of each third.

M2, false feasibility.

- Rescreen level: each rescreen row is matched to search rows by exact
  equality of all nine theta_* columns (compared at 17 significant digits,
  which is exact for doubles). `resc_rows_search_feasible` counts rescreen
  rows whose matched search row was point-feasible at R = 3000, and
  `resc_rows_search_feasible_then_infeasible` counts those that were
  point-infeasible at R = 10000. The `resc_designs_*` columns give the same at
  design level (a design is counted when any of its rescreen rows is
  infeasible).
- Certification level (`false_feasibility.csv`): one row per run and policy
  (P0, P1-k3, P1-k10, and P-BATON for baton). It gives the selected design's
  first search row, whether it was point-feasible at search, whether all of
  its rescreen rows were point-feasible at R = 10000, the verdict, and
  `feasible_search_and_rescreen_not_certified` (point-feasible at search and
  at rescreen but not certified or unresolved).

M3, time to feasibility, in search evaluation index and in cumulative search
replicates (running sum of R over search rows).

- (a) `ttf_a_*`: first search evaluation that is point-feasible at R = 3000.
- (b) `ttf_b_*`: first search evaluation of a design that is point-feasible at
  R = 10000 in all of that run's rescreen rows for it. This is conditional on
  the method's own rescreen set. Only rescreened designs have high-fidelity
  evidence, and there is no common high-fidelity check of every design, so
  (b) is not a common yardstick across methods.
- (c) `ttf_c_*`: first search evaluation of the design selected under P1-k10,
  with its verdict in `p1k10_verdict`.

Progress at spend (`progress_at_spend.csv`): the best objective among
point-feasible search evaluations whose cumulative search replicates are at
most 25%, 50%, 75% and 100% of the run's own total search replicates
(`scale = own_total`, as specified). Because BATON runs used fewer search
replicates (558,000 to 747,000) than the comparators (846,000), these marks
are not the same absolute spend across methods, so the file also gives the
same quantity at the common absolute marks 211,500, 423,000, 634,500 and
846,000 (`scale = common_846000`). For BATON the absolute marks above its own
total equal its final value.

`per_method.csv` and the `run_id = ALL` rows of `by_third.csv` and
`progress_at_spend.csv` give the median and [min, max] over the five seeds.

## Row counts and verification

20 runs read. No row had purpose "report" and no row was errored in the files
used, so nothing was excluded. Every rescreen row matched exactly one search
row (0 unmatched, 0 multiple matches). For every P0, P1-k3 and P1-k10
selection, the matched first search row equals `selected_eval_index` in the
run state. The P1-k10 verdicts used agree with `summary.csv`: baton 5/5,
pso 5/5, ga 5/5, sa 3/5 with 1 unresolved (PB-sa-1002) and 1 not certified
(PB-sa-1004).

| run_id | source | ledger rows | search | rescreen | cert | excl. report | excl. errored | rescreen unmatched | P1-k10 verdict |
|---|---|---|---|---|---|---|---|---|---|
| PB-baton-1001 | results_live | 273 | 243 | 20 | 10 | 0 | 0 | 0 | certified |
| PB-baton-1002 | results_live | 238 | 198 | 20 | 20 | 0 | 0 | 0 | certified |
| PB-baton-1003 | results_live | 276 | 246 | 20 | 10 | 0 | 0 | 0 | certified |
| PB-baton-1004 | results_live | 279 | 249 | 20 | 10 | 0 | 0 | 0 | certified |
| PB-baton-1005 | results_live | 216 | 186 | 20 | 10 | 0 | 0 | 0 | certified |
| PB-pso-1001 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-pso-1002 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-pso-1003 | results_certrecovery | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-pso-1004 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-pso-1005 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-ga-1001 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-ga-1002 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-ga-1003 | results_live | 312 | 282 | 10 | 20 | 0 | 0 | 0 | certified |
| PB-ga-1004 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-ga-1005 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-sa-1001 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-sa-1002 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | unresolved |
| PB-sa-1003 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |
| PB-sa-1004 | results_certrecovery | 302 | 282 | 10 | 10 | 0 | 0 | 0 | not certified |
| PB-sa-1005 | results_live | 302 | 282 | 10 | 10 | 0 | 0 | 0 | certified |

## Notes on the data

- BATON search row counts vary from 186 to 249 per run (BATON stops early on
  validation success), so its total search replicates vary from 558,000 to
  747,000. Comparators have 282 search rows and 846,000 replicates each.
- BATON runs carry 20 rescreen rows that are the same 10 designs rescreened
  twice (BATON's internal top-10 re-screen, then the harness P1 rescreen of the
  same designs). Rescreen row counts in M2 therefore count each BATON design
  twice, and the design-level columns count it once.
- Runs with 20 cert rows (PB-baton-1002, PB-ga-1003) certified two different
  designs because the P0 and P1 selections differed.
- Selection theta values in `run_state.rds` are held at full precision, while
  the ledger CSV holds 15 significant digits, so selections are matched to
  search rows by the harness 15-digit key (`theta_key` in
  `pilot/R/opt_common.R`). Rescreen-to-search matching is exact.

## Limitations

- Five seeds per method.
- Search-fidelity Monte Carlo noise at R = 3000 is about +/-0.007 SE for power
  near 0.80, so point feasibility at search is a noisy classification near the
  boundary.
- Time to feasibility (b) is conditional on each method's own rescreen set.

## Coordinator verification and one caveat (2026-10-24)

Independent recomputation from the raw ledgers (separate script, not this one) reproduced the per-method medians:
infeasible share 0.57 / 0.51 / 0.26 / 0.56 (baton / pso / ga / sa); time to (b) 54k / 186k / 462k / 165k
replicates; best point-feasible search objective by 846k replicates 46.9 / 45.6 / 56.8 / 48.8 (pso 45.7 here:
rounding).

Caveat for (b): BATON's first 90 search evaluations (270,000 replicates) are its space-filling initial design
(F0-CONF, n_init 90, E2C_FREEZE.md), not acquisition-driven. BATON's time to (b) falls inside that initial design
in 3 of 5 seeds (6k, 18k, 54k) and just after it in 2 (273k, 285k). It is therefore not evidence about BATON's
acquisition function. Within BATON's acquisition phase (evaluations 91 onward) the infeasible share is 0.49-0.60
and 51-64% of evaluations lie within 2 SE of a constraint boundary.
