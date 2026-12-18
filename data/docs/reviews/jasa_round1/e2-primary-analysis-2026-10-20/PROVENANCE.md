# Provenance

- Script: pilot/e2/analysis_e2.R sha256 e515d911d6c3; pilot/R/analysis.R 9c8c8238c5f8; pilot/R/validate_cert.R 4c8d510841df; worktree HEAD e74bca3a (cluster-pilot).
- Inputs: read-only rsync copy of LL/results (live) and LL/results_certrecovery (recovery) taken 2026-10-20; 857 files, count equal to the shared university cluster source. No write to the shared university cluster.
- Call: analysis_e2_run(list(live, recovery), live/production, out, label = 'E2 PRIMARY analysis, all 25 runs, read once 2026-10-20'), via Rscript -e (the CLI entry has no label argument).
- Console: E2 ANALYSIS: 25 allow-listed, 25 complete, 80 run-policy rows (80 evaluable), 12 comparisons, 14 classified; reconciliation mismatches 0.
- Note: e2_analysis.md line 3 still prints the hard-coded 'INTERIM QC ARTIFACT' banner from analysis_e2.R:382; this run is the prespecified primary analysis. Script not edited.
- Frozen 422eb40 certifications only. P6 recertification values are in e2-p6-recert-results-2026-10-20.md and are reported separately in the integrated assessment.
