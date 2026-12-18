# E2 P6 recertification (Option B): provenance record

Run: Slurm array 5856636 (32 tasks, one design each, all COMPLETED 0:0; see `sacct_5856636.psv`, 163.75 allocated core-h).
Production directory (the shared university cluster): `/proj/LAB/USER/e2_ll/harness_p6recert/out/optB_p6_R10k/` (tag `optB_p6_R10k`;
the `dry_*` directories are not used). 32 designs (D01-D32) x seeds 9001-9005 = 160 `row_*.rds`, R = 10,000 per row, 19 workers,
mode p6, instrument split, `test_R` FALSE, `error_flag` FALSE for all rows. Library `R_libs_p6recert`, evolveTrial
7565a17c6255 (all rows carry `et_build` = 7565a17c...; one distinct `src_md5` vector across all rows). P6 values reproduce only
at 19 workers (evolveTrial derives chunk seeds from the worker count).

## Files
| File | What |
|---|---|
| `optB_p6_R10k_summary.csv` | per-design pooled P6 result (regenerated locally; byte-identical to the shared university cluster file). Its holdout `objective` column (D29-D32) is SUPERSEDED, see below |
| `optB_p6_R10k_holdout_objective.csv` | per-seed deterministic objective correction for D29-D32 (P-TUNE-B weights), `objective_PTUNEB` |
| `optB_p6_R10k_paired.csv` | seed-level paired P6 - frozen differences; holdout objectives already use `objective_PTUNEB` |
| `e2p6_R10k_rows_all.csv` | one record per design x seed (160), single header, numeric counts (`power_count`, `type1_count`, futility-split counts) |
| `sacct_5856636.psv` | sacct -X -P for the array |
| `MANIFEST.md5` | md5 of staged files and the remote md5 of every raw RDS, ledger, log and stored F0 result they derive from |

Supersession for holdouts: for D29-D32 the objective in `optB_p6_R10k_holdout_objective.csv` (`objective_PTUNEB`) and the
`d_objective` / `se_paired_objective` columns of the paired CSV supersede the `objective` (and `objective_se` paired
inputs) in the summary CSV and in `e2p6_R10k_rows_all.csv` (`objective`), which were computed with the P-B weight (w_N 0.5)
instead of P-TUNE-B (w_N 0.01). Power, type I, EN and status are unaffected. Summary `frozen_objective` for D29-D32 is the
P-TUNE-B frozen value.

Reviewer-facing reads: these files are the internal record and retain the cBO rows (D06-D10, D29 `HOLDB-cbo-8001`).
cBO is an internal BATON diagnostic and never a manuscript benchmark; filter `run_ids` containing `cbo` before any
reviewer-facing table.

## Reproduce (from raw rows; raw RDS kept off-repo in the shared university cluster output directory)
Scripts (git last-change commit): `p6r_summarize.R` 49161d3a, `p6r_paired.R` a4b6894e, `p6r_holdout_objective.R` b6ad0483,
`p6recert.sbatch` 49161d3a, `p6r_env.sh` 49161d3a, `p6recert.R` 49161d3a. the shared university cluster copies of the three R scripts and of
`certify.R`, `evaluator.R`, `problems.R` (PILOT_ROOT = `e2_ll/harness/pilot`) are md5-identical to the committed versions.
```
# production (the shared university cluster, from harness_p6recert/)
sbatch ... --array=1-32 cluster/p6recert.sbatch p6 split 10000 9001,9002,9003,9004,9005 array optB_p6_R10k
Rscript R/p6r_summarize.R --dirs out/optB_p6_R10k --designs all --seeds 9001,9002,9003,9004,9005 --R 10000 \
  --mode p6 --designs-file out/designs.rds --certify /proj/LAB/USER/e2_ll/harness/pilot/R/certify.R \
  --write out/optB_p6_R10k_summary.csv
Rscript R/p6r_holdout_objective.R out/optB_p6_R10k out/designs.rds out/optB_p6_R10k_holdout_objective.csv
Rscript R/p6r_paired.R out/optB_p6_R10k out/designs.rds out/optB_p6_R10k_paired.csv out/optB_p6_R10k_holdout_objective.csv
```
Local regeneration used PILOT_ROOT = a scratch tree whose `pilot` is a symlink to this checkout, PILOT_F0_DIR = `~/Downloads/atbo-f0`
(HEAD 1863cecb, clean), the two stored F0 `*_warmstart_result.rds` pulled from the shared university cluster, and scratch copies of
`p6r_paired.R` / `p6r_holdout_objective.R` with only the two hardcoded `/proj/.../results*` ledger roots redirected to the
pulled ledgers (the committed scripts are unchanged). `p6r_summarize.R` ran unmodified. See
`wp-reports/E2P6-provenance-report.md`.
