# E2c primary analysis (corrected model), recovered runs joined

PI ruling 2026-10-24: PB-sa-1004 (certification rerun) and PB-pso-1003 (search and certification rerun) join the
primary analysis; both failed on port collisions before any simulation and were rerun once with the same seeds and
arguments (`../rev2-now/E2C-CERT-SA-1004-RECOVERY.md`). Command (inputs in `~/pilot_r1/e2c/`, SHA256SUMS):

    Rscript pilot/e2c/analysis_e2c.R <results_live> <results_live>/production <out> pilot/e2c/E2C_FREEZE.md \
      docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/summary.csv --recovery <results_certrecovery>

20 of 25 complete (cBO refused by the cap, internal); reconciliation mismatches 2, both cBO. Safeguards checked:
PB-sa-1004 search rows 1-292 byte-identical to the live search, all 10 cert rows from job 6401609; PB-pso-1003 all
302 rows from jobs 6406254/6406255 (ports 11754/11755), none of the failed attempt's 282 errored rows. The
live-only analysis is kept in `../e2c-analysis-18run-live-only-2026-10-24/`.
