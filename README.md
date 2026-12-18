# Reproducibility materials

Code, data and reference outputs for the main-text tables, Figure 1 and the reported numbers of the manuscript
"BATON: Constrained Bayesian Optimization for Calibrating Adaptive Trials". The layout follows the JASA
reproducibility template.

Comments in archived scripts, the frozen evaluator files and stored run records keep the earlier label
"Web Appendix", which refers to the Supplementary Appendices of the manuscript.

| Folder | Contents |
|---|---|
| `code/` | Scripts, the manuscript source (`code/manuscript/jasa_manuscript_blinded.qmd`), the search and certification harnesses (`code/pilot/`), and the frozen evaluator files at commit 1863cecb (`code/f0/`) |
| `data/` | Precomputed inputs the manuscript reads, at their repository paths (`data/results/`, `data/docs/`, `data/scenarios/`, `data/globals.yml`), and the per-seed and per-search output files of the Tier 1 and seamless Stage II campaigns (`data/retune_t1_raw/`, `data/recal_stageII_raw/`), and the run stores of the E2c and E2u optimizer comparisons (`data/e2c_raw/`, `data/e2u_raw/`) |
| `output/` | Reference outputs that level (a) regenerates and checks: the Tier 1 summaries, Figure 1, the manuscript PDF, the Scenario A certification check, and `sessionInfo.txt` |
| `SHA256SUMS` | Checksums of every file in the package |

Every file under `code/` and `data/` sits at its path in the authors' repository, so `make stage` merges the two
folders into `work/` and the scripts run there unchanged.

## What reproduces from where

| Level | Needs | What it does |
|---|---|---|
| (a) tables and figure | this package only (minutes, no cluster) | From the per-seed certification rows and the per-search records, rebuilds the Tier 1 summaries behind Tables 3 and 4 (with the script's exact-reproduction checks against the certification readout), rebuilds the seamless Stage II certification readout, redraws Figure 1, renders the manuscript, and compares every regenerated file with the shipped reference (`make`) |
| (a) supporting checks | this package only (seconds) | `make figconv` redraws the Supplementary Appendix D.3 convergence figure from its shipped trajectory file and compares its text with the shipped figure. `make f0check` verifies the shipped evaluator files against their md5 list |
| (a) optimizer comparisons | this package only (about a minute) | Table 5 compares BATON with particle swarm optimization (PSO), a genetic algorithm (GA) and simulated annealing (SA) on the corrected simulator (the E2c comparison, same evolveTrial build as Tier 1). Simulated annealing is the SANN method of the R function `optim` in the survival-design comparisons (E2c, E2u and Scenario A) and the GenSA package in the Simon benchmark columns of Table 5. Supplementary Appendix D.6.3 reports the same comparators run without constraint handling (the E2u comparison). The package ships both run stores (per-run search, simulation, charge and certification ledgers, run states, job logs, and the source SHA256SUMS of each store) in `data/e2c_raw/` and `data/e2u_raw/`. `make stage comparators` reruns both readouts (`pilot/e2c/analysis_e2c.R`, `pilot/e2u/analysis_e2u.R`, which source `pilot/R/analysis.R`) and compares them with the shipped readouts. The earlier comparison on the original simulator (E2) is shipped as its readout only (see Historical) |
| (a) Scenario A certification check | this package only (seconds) | `make stage scenA` runs `scripts/check_scenA_certification.R` on `results/comparators/` and requires its output to be byte-identical to `output/results/comparators/scenA_certification_check.csv`. The script recomputes the status of all 25 runs of the Scenario A optimizer comparison (Section 4.3) from the integer counts (stored estimate times 50,000 pooled replicates), under the pointwise rule and under simultaneous exact Clopper-Pearson limits for families of 50, 92 and 160 statements. It computes the exact limits two independent ways (beta quantiles and `binom.test`) and requires them to agree. It uses the stored `status` column only as a cross-check against the recomputed pointwise status. It also checks the loss summaries the paper reports and the first-pass record, prints one PASS or FAIL line per check and exits nonzero on any failure |
| (b) full re-certification | a Slurm cluster (or the container in `code/pilot/cloud/`) and the evaluator files exactly as listed in `code/pilot/retune/staged/f0_files.md5` | Reruns the Tier 1 searches, the five-seed selection checks, the frozen selection and the certification, and the same for the seamless Stage II designs. These are the exact commands that produced the reported designs. They need about 1,200 core-hours (Tier 1) and about 35 core-hours (Stage II) |
| Historical | the authors' repository layout, the original simulator (evolveTrial 422eb40) and, for the calibrations, a Slurm cluster | Results computed before the corrected simulator (the original comparison, the Simon benchmark, the submitted calibrations and their verification). They are shipped as computed with their scripts for reference and are not rerun by `make` |

## Requirements

- R (level (a) was built with R 4.6.2; `output/sessionInfo.txt` lists every package version) with ggplot2,
  patchwork, ggrepel, jsonlite, tidyverse (dplyr, readr, tidyr, purrr, stringr, tibble, forcats), knitr,
  kableExtra and yaml; `make comparators` also needs digest and jsonlite.
- Quarto 1.4 or later (built with 1.8.25) and a LaTeX distribution with LuaLaTeX (built with TeX Live 2023).
- `pdftotext` and `pdfinfo` (poppler-utils) for the PDF checks, GNU make, bash.

Level (b) additionally needs BATON 0.4.0, the evolveTrial build described below, and a Slurm cluster or the
container recipe in `code/pilot/cloud/`.

## Level (a): commands

```bash
make            # = make stage tier1 stageII fig1 render check
```

| Target | What it does | Writes (in `work/`) |
|---|---|---|
| `stage` | merges `code/` and `data/` into `work/` | `work/` |
| `tier1` | `Rscript scripts/build_tier1_summary.R retune_t1_raw` | `results/retune_t1/t1_summary_designs.csv`, `t1_cert_seeds.csv`, `t1_search_summary.csv`, `t1_restart_variability.csv`, `t1_provenance.csv` |
| `stageII` | `Rscript pilot/recal/R/recal_select_readout.R --phase readout --cert recal_stageII_raw/rcert1 --select recal_stageII_raw/select_rsrch1 --out recal_stageII_readout` | `recal_stageII_readout/f4_recal.csv`, `F4-READOUT.md` |
| `fig1` | `Rscript scripts/create_fig1_tier1.R` | `figures/fig4_combined.pdf`, `.png` (Figure 1) |
| `render` | `quarto render manuscript/jasa_manuscript_blinded.qmd --to jasa-pdf` | `manuscript/jasa_manuscript_blinded.pdf` |
| `check` | compares the regenerated files with `output/` and with `data/results/recal_stageII/` | prints PASS or FAIL per file |

`build_tier1_summary.R` stops unless the pooled power and type I error counts, rates, Clopper-Pearson limits,
E0[N], its Monte Carlo standard error, E1[N], N_max, seeds and family sizes recomputed from the 65 per-seed rows
equal `results/retune_t1/t1_cert_designs.csv` (the certification readout), and unless the between-restart
variability equals the frozen selection record. The check then requires the five summaries, the Stage II readout
`f4_recal.csv` and the Figure 1 PNG to be byte-identical to the references, the Figure 1 PDF to be identical apart
from its creation date and the R version string in its header, and the manuscript PDF to have the same page count and the same extracted text. On the
build machine the whole of level (a) runs in under a minute.

The manuscript reads the regenerated Tier 1 files and Figure 1. Tables 3 and 4 and Figure 1 show the final designs
in `results/retune_xphil/final_summary_designs.csv`, which equal the Tier 1 rows for all eight designs. That file is
shipped as computed from the Tier 1 records, and the manuscript checks its rows
against the regenerated `t1_summary_designs.csv` when it renders. Its other inputs are the precomputed files in
`data/` (see the map below). `data/retune_t1_raw/` holds the files of the Tier 1 output tree that the summary
script reads (per-seed certification rows, evaluation records and manifests, per-search records, five-seed checks,
search logs and the frozen selection), 348 files of the 1.3 GB tree. The search-state files (`search_result.rds`)
and the per-evaluation engine traces are omitted, since level (a) does not read them.

## Level (b): Tier 1 search, selection and certification

Software. BATON 0.4.0. evolveTrial commit 7565a17c625573d2a697d0d4a85efb2fa6c58ad9 with
`code/pilot/verify/engine/m4_nodropout.patch` (patch md5 83de2c8b2de1902630eddf00c334b508, built by
`code/pilot/verify/engine/build_verify_source.sh`). At run time the harness switches dropout off
(`random_dropout = FALSE`) and sets the final-analysis rule (`min_follow_up_at_final = 6`, `looks_stop_at_final = TRUE`)
and checks both on every evaluation. The evaluator is the authors' repository at commit
1863cecb928eca56d4e52fe202542630568a5f35, of which the harness reads the 42 files in `code/f0/` (md5 list
`code/pilot/retune/staged/f0_files.md5`). These values are recorded in every certification manifest and in
`output/results/retune_t1/t1_provenance.csv`. `code/pilot/cloud/Dockerfile` builds the same environment (R 4.5.0,
OpenBLAS 0.3.27, GCC 12.2.0) as a container.

Settings. Searches use 16 workers, R = 3,000 replicates per evaluation, a top-10 re-screen at R = 10,000, budgets
700/300/200, constraint buffer 0.02, 90 initial points, and BO seed 1000001 + 20000 k for task k = 0, ..., 23
(T01 = 1000001, ..., T24 = 1460001). Five-seed checks use seeds 1480001-1480075 at R = 10,000. Certification uses
19 workers and seeds 900001-900010 (five per Scenario A design, ten per Scenario B design) at R = 10,000 per seed and
hypothesis. Frozen values are in `code/pilot/retune/RETUNE_T1_FREEZE.md`, the task table in
`code/pilot/retune/staged/t1_tasks.tsv`.

Platform-neutral commands (one process each; environment variables as documented at the top of
`code/pilot/retune/R/retune_run.R`: `RETUNE_ROOT=code/pilot/retune`, `RETUNE_F0_DIR` = the evaluator tree,
`RETUNE_EXPECTED_LIB` = the library holding the patched evolveTrial, `RETUNE_P6R_PROTOCOL=code/pilot/p6recert/R/p6r_protocol.R`,
`RETUNE_M4_SWITCH=code/pilot/verify/R/verify_m4_switch.R`):

```bash
H=code/pilot/retune
# 24 searches (T04-T07 are cross-criterion probes that read their donor search, column 13 of t1_tasks.tsv)
Rscript $H/R/retune_run.R --baton-version 0.4.0 --phase search --task T01 --workers 16 --out out/t1a/search_T01
Rscript $H/R/retune_run.R --baton-version 0.4.0 --phase search --task T04 --workers 16 --out out/t1a/search_T04 \
  --donor out/t1a/search_T02
# five-seed check of each search's design
Rscript $H/R/retune_run.R --baton-version 0.4.0 --phase selcheck --task T01 --workers 16 --out out/t1a/selcheck_T01 \
  --search out/t1a/search_T01
# frozen selection (writes cert_design.csv and its md5 before any certification)
Rscript $H/R/retune_select.R --runs out/t1a --tasks $H/staged/t1_tasks.tsv --out out/select_t1a
# one certification process per row of out/select_t1a/cert_design.csv (65 rows)
Rscript $H/R/retune_run.R --baton-version 0.4.0 --phase certify --design R23 --seed 900001 --workers 19 \
  --out out/c1a/certify_<row> --select out/select_t1a
# readout (pooled counts, simultaneous one-sided Clopper-Pearson)
Rscript $H/R/retune_readout.R --cert out/c1a --select out/select_t1a --spend <core-hours> --out out/readout_c1a
```

On the cluster the same steps ran through `code/pilot/retune/cluster/retune_submit.sh` (budget admission, ledger,
per-task time limits), in this order and with these tags:

```bash
S=code/pilot/retune/cluster/retune_submit.sh
bash $S libcheck; bash $S smoke rtsmk1; bash $S smokecheck rtsmk1
bash $S search t1a; bash $S selcheck t1a; bash $S select t1a
bash $S certify c1a t1a
bash code/pilot/retune/cluster/retune_rerun_c1a.sh submit     # tasks 21 and 50 hit a node time limit and were rerun
bash code/pilot/retune/cluster/retune_rerun_c1a.sh readout c1a_r
```

Cost on the cluster ledger: 1,213 core-hours in total. The 24 searches took 1,096 core-hours (wall time times 16
workers, longest search 9.4 hours), certification 37.1 core-hours, and the smoke runs and five-seed checks the
remainder. After rerunning, `data/retune_t1_raw/`-style outputs feed level (a) unchanged:
`Rscript scripts/build_tier1_summary.R <output tree>`.

## Level (b): seamless Stage II designs (Supplementary Appendix E)

Software. BATON 0.4.0, evolveTrial 422eb40 with `code/pilot/verify/engine/m1_hybrid_weibull.patch` (Weibull shape
1.3, seamless timing), evaluator commit 1863cecb as a git worktree (`recal_search.R` checks its HEAD and a clean
tree). Searches: warm start from the 300 Stage I evaluations (`code/pilot/recal/staged/warm_start.csv`), budget 700,
19 workers, seeds 50001 (Minimax), 51001 (H0-Optimal), 52001 (balanced), 53001 (H1-Optimal). Certification: seeds
48001-48005, R = 10,000, family of 20 checks at alpha 0.05/20.

```bash
S=code/pilot/recal/cluster/recal_submit.sh
bash $S libcheck; bash $S smoke rsmk1; bash $S smokecheck rsmk1
bash $S search rsrch1; bash $S select rsrch1
bash $S certify rcert1 rsrch1; bash $S readout rcert1 rsrch1
```

The platform-neutral search command is `Rscript code/pilot/recal/R/recal_search.R --scenario <scenario id> --out <dir>`
and the selection `Rscript code/pilot/recal/R/recal_select_readout.R --phase select --search <dir> --out <dir>`.
Pre-registered cap 250 core-hours. The four searches ran 13 to 30 minutes each on 19 workers (about 30
core-hours) and certification took 2.4 core-hours. Level (a) reproduces the readout from `data/recal_stageII_raw/`.

## Map of tables, figures and reported numbers

Paths are relative to `code/` (scripts) and `data/` or `output/` (files). "Level (a)" marks what `make` regenerates.
"Shipped readout" marks a readout computed by the listed command from off-package run ledgers.

| Item | Produced by | From | Level |
|---|---|---|---|
| Table 1 (calibration inputs) | inline R in the manuscript | `globals.yml`, `scenarios/cohortB_singlearm_production.csv`, `scenarios/cohortB_multiarm_production.csv` | rendered |
| Table 2 (criterion weights) | manuscript text | none | rendered |
| Table 3 (single-arm, Scenario A) | `scripts/build_tier1_summary.R`, then inline R | `retune_t1_raw/`, `results/retune_t1/t1_cert_designs.csv`, `cert_design.csv`, `t1_cert_tasks.csv`; `results/retune_xphil/final_summary_designs.csv`; base rows `results/design_philosophy/philosophy_comparison_heritage.csv` | (a) |
| Table 4 (between-arm, Scenario B) | as Table 3 | as Table 3, plus `results/retune_xphil/scenB_criteria.csv`, `final_search_selected.csv` | (a) |
| Figure 1 | `scripts/create_fig1_tier1.R` | `results/retune_xphil/final_summary_designs.csv` | (a) |
| Table 5 (optimizer comparison), Scenario B rows (E2c) | `pilot/e2c/analysis_e2c.R e2c_raw/results_live e2c_raw/results_live/production <out> pilot/e2c/E2C_FREEZE.md docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/summary.csv --recovery e2c_raw/results_certrecovery` (`make comparators`) | `docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24/` (`summary.csv`, `run_policy.csv`, `comparisons.csv`, `cost_ordering.csv`, `cost_ordering_target_problem.csv`), `e2c-search-diagnostics-2026-10-24/per_run.csv`. Build: BATON 0.4.0, evolveTrial 7565a17c625573d2a697d0d4a85efb2fa6c58ad9 with `m4_nodropout.patch` (md5 83de2c8b2de1902630eddf00c334b508), evaluator 1863cecb928eca56d4e52fe202542630568a5f35 (record: `pilot/e2c/E2C_FREEZE.md`, Section 2) | (a), `make comparators` |
| Scenario A optimizer comparison (Section 4.3 sentences, Supplementary Appendices D.1, D.6.1, D.6.2 and D.7) | `scripts/summarize_scenA_comparators.R <F7d dir> <F7 dir>` from the run ledgers (`sim_ledger.csv`, `charge_ledger.csv`) of the comparator family F7d (PSO, GA, SA, random search) and the BATON 0.4.0 family F7. `scripts/check_scenA_certification.R` (`make scenA`) recomputes every status and the reported loss summaries | `results/comparators/scenA_F7d_summary.csv`, `scenA_F7_baton_summary.csv` (one row per run), `scenA_F7c_first_pass_record.csv` (first pass, estimates to four decimals), README in that folder. Search: five methods, search seeds 1001-1005, selection policy P1-k10, comparator budget 123 search evaluations (BATON's largest search count). Build: evolveTrial commit 58a4850, which is commit 7565a17 with `m4_nodropout.patch` applied (md5 of `git diff 7565a17 58a4850` 83de2c8b2de1902630eddf00c334b508), the same build as the reported designs, and evaluator commit 1863cecb. Certification: seeds 9001-9005 at R = 10,000 replicates per hypothesis and seed, pooled to 50,000. The pilot manifest specifies 19 workers and the comparator certification ledgers record 19. The BATON certification ledgers were not available for inspection. Two rules on the same counts: the pointwise rule, fixed before the runs, requires a one-sided 95% normal bound (estimate minus or plus 1.645 standard errors) of at least 0.80 for power and at most 0.10 for type I error, and all 25 runs pass it. The stored `status` column is this rule. The simultaneous rule, applied afterward, uses exact one-sided Clopper-Pearson limits at level 0.05/m with m = 50 (25 designs times 2 statements). Under it 24 runs are certified and one SA run (seed 1001, 40,199 of 50,000 efficacy declarations, loss 9.76) is unresolved. Both of its point estimates meet the targets and its power lower limit is 0.7984. Statuses are identical at m = 92 and at m = 160 (the family of the Scenario B comparison). First pass: PSO, GA, SA and random search first ran at 111 search evaluations (20 runs, all meeting the pointwise rule, 483,000 target-problem replicates per run) and were repeated at 123 to satisfy the budget-matching rule. The paper reports the 123-evaluation runs and discloses the first pass in Supplementary Appendix D.6.1. The family of 92 counts 2 statements for each of 46 designs (the 25 reported designs, the 20 first-pass designs and one further BATON design certified at seed 1004 under another selection policy). The run ledgers are not shipped. The rules of the comparison and its verification are stated in `results/comparators/SCENA_COMPARISON_SPECIFICATION.md`. The supplement's guards on the pointwise rule read the authors' planning record, which is kept in the authors' archive and is not shipped (the package does not render the supplement) | historical (summaries), (a) `make scenA` (statuses) |
| Supplementary Appendix D.6.3 (unconstrained comparators, E2u) | `pilot/e2u/analysis_e2u.R e2u_raw/results_live_2026-10-25d <out> pilot/e2u/E2U_FREEZE.md docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24` (`make comparators`) | `docs/reviews/jasa_round1/e2u-analysis-2026-10-25d/` (`e2u_summary.csv`, `e2u_run_policy.csv`, `e2u_search.csv`). Build: the corrected simulator of E2c (record: `pilot/e2u/E2U_FREEZE.md`, which freezes E2c's settings by md5); the BATON rows are read from the E2c readout | (a), `make comparators` |
| Earlier comparison on the original simulator (E2) and its re-certification, from which Supplementary Appendix D.1 reads the certification seeds and the tuning-transfer holdout check | `pilot/e2/analysis_e2.R` (sources `pilot/R/analysis.R`), `docs/reviews/jasa_round1/rev2-now/w4/f7_tables.R`; re-certification `pilot/p6recert/R/p6r_summarize.R`, `p6r_paired.R`, `p6r_holdout_objective.R` | `docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/`, `rev2-now/w4/f7_scenB_*.csv`; `e2-p6-recert-results/` (evolveTrial 7565a17c6255, record: that folder's README) | historical |
| Table 5, Simon rows | `pilot/R/analysis_simon_corrected.R`, `f7_tables.R` | `docs/reviews/jasa_round1/pilot-simon-corrected/`, `docs/reviews/jasa_round1/rev2-now/w4/f7_simon.csv` | historical |
| Tier 1 evaluation counts, run times, restart variability (abstract and Results) | `scripts/build_tier1_summary.R` | `retune_t1_raw/` | (a) |
| Seamless Stage II designs (Results; Supplementary Appendix E.2, Supplementary Tables S20 to S22) | `pilot/recal/R/recal_select_readout.R` | `recal_stageII_raw/`; `results/recal_stageII/` (`f4_recal.csv`, `selected.csv`, `certify_*_rows.csv`, `search_*_summary.csv`); `pilot/recal/staged/warm_start.csv`. Build: BATON 0.4.0, evolveTrial 422eb40 with the hybrid Weibull patch (md5 d12a0e20901ab56f23b675ea91ed56e9), harness commits 6d6fa5bf and 86a14e9a (record: `results/recal_stageII/README.md`) | (a) for the readout |
| Historical seamless designs and their verification | `scripts/create_fig5_seamless_design.R`, `scripts/multiseed_sensitivity.R` via `docs/reviews/jasa_round1/reconstruct/driver.sh` | `results/design_philosophy/seamless_design_summary.csv`, `results/pipeline_v04*/cohortB_hybrid/`, `results/diagnostics/multiseed_postfix_*`, `docs/reviews/jasa_round1/reconstruct/*seamless*` | historical |
| Fresh-seed verification of the submitted designs | `docs/reviews/jasa_round1/reconstruct/freshseed_family.R`, `f6drv.sh`; `scripts/cluster/submit_multiseed_headline.sh` | `results/pipeline_v04_nosnap/freshseed_simultaneous_summary.csv`, `docs/reviews/jasa_round1/reconstruct/f6_*`, `results/diagnostics/multiseed_headline_*`, `docs/reviews/jasa_round1/p6-reported-results/p6rep_R10k_summary_designs.csv` | historical |
| Scenario B fresh-seed verification of the two dominating designs (seeds 4025-4029) | `docs/reviews/jasa_round1/reconstruct/scenB_dominating_verify.sh` (bounds by `scenB_dominating_bounds.R`; see the section below) | `docs/reviews/jasa_round1/reconstruct/scenB_dominating_FRESHSEED_2026-10_seeds4025-4029.csv`, `..._summary.csv`, `scenB_dominating_logs/` | historical |
| Search budgets, evaluation counts and run times of the submitted calibrations | `scripts/extract_headline_provenance.R` | `results/pipeline_v04_nosnap/headline_provenance.csv`, `replaced_candidate_provenance.csv` | historical |
| Bidirectional against futility-only capacity cost | `scripts/regenerate_stopping_structure_comparison.R` | `results/design_philosophy/stopping_structure_comparison.csv` | historical |
| Seed variation of the comparison runs | `docs/reviews/jasa_round1/closure-2026-10-20/addendum/item2/item2_seed_variation.R` | `item2_per_design_table.csv`, `item2_pairwise_loss_vs_design_distance.csv` | historical |
| Supplementary Appendix D.3 convergence figure (`figures/fig_convergence_with_bands.pdf`) | `archive/deprecated_scripts/old-figure-scripts/generate_convergence_plots.R` (run from a directory holding `results/validation/`; `make figconv`) | `results/validation/reproducibility_trajectories.csv` (best feasible E0[N] by iteration for the 10 runs, written by `scripts/run_reproducibility_analysis.R`) | (a) supporting check |
| Simon benchmark, reproducibility runs, random search, grid-search cost | `scripts/run_multiscenario_simon_validation.R`, `run_simon_pareto_validation.R`, `run_reproducibility_analysis.R`, `run_random_search_analysis.R`, `run_ablation_study.R` | `results/validation/*.csv`, `results/ablation/ablation_summary.csv` | historical |

`make figconv` redraws the convergence figure in `work/figconv/` and requires its extracted text (title, axis
labels and tick values, the run count and the reference line label) to equal that of the shipped figure. The PDF bytes
differ with the ggplot2 and font versions. On the build machine the redrawn figure matched the shipped one pixel for
pixel apart from anti-aliasing. The script's fallbacks that synthesize trajectories when the trajectory file is
missing are never reached, since the file is shipped.

"Historical" files are shipped as computed. Their scripts are included for reference and ran in the authors'
repository layout with the original simulator (evolveTrial 422eb40). They are not rerun by `make`. The run store of the original-simulator
comparison (E2, 349 MB) is not included. Its readout and the per-design certification rows that Supplementary Appendix D.1 reads
are shipped in `data/docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/`.

`make comparators` requires every regenerated E2c and E2u readout file to be byte-identical to the shipped one, except
for the run timestamp (in `cost_ordering.csv`, `cost_ordering_target_problem.csv`, the first line of
`cost_ordering.provenance.txt` and of `e2_analysis.md`) and the absolute input directory (column 5 of
`resolution.csv`). `run_policy.csv` is compared without its column `n_evals_expected`, which the analysis code gained
after the shipped readout was made, and every other column must be identical. The sha256 of every charge ledger in `cost_ordering.provenance.txt` matches. In
`data/e2u_raw/`, `results_live_2026-10-25d/` is the input of the reported E2u readout (15 runs). `results_live/` is
an earlier copy of the same store, taken while one run (PBU-ga-1003) was being rerun, and is kept as an execution
record.

## Historical cluster-scale step: production calibrations

The submitted calibrations were produced on the cluster by `scripts/run_v04_production.R` (BATON 0.4.0, original
simulator), one Slurm array task per scenario file through `scripts/cluster/submit_v04_production.sh`. The runner
requires `--csv`; the invocation each array task ran is

```bash
Rscript scripts/run_v04_production.R --csv scenarios/cohortB_singlearm_production.csv \
  --results-base results/pipeline_v04/<subdir> --multi-seed-n 5 --multi-seed-reps 10000 \
  --enable-cross-phil-warmstart [--filter-ids <scenario ids>]
```

It needs the authors' repository layout (`scripts/run_warmstart_scenarios.R` and its helpers, which are not in this
package) and is listed for reference only. Its multi-seed verification step calls `scripts/multiseed_sensitivity.R`
with that script's own seeds (2025 to 2029) at its high-fidelity replicate count. The runner's `--seed`,
`--multi-seed-n` and `--multi-seed-reps` options are printed in its header but not passed on, so the stored
verification results correspond to those defaults (five seeds), which equal the values the array tasks set.

## Scenario B fresh-seed verification (seeds 4025-4029)

The two Scenario B designs that dominate reported designs in the pooled set of stored runs (between-arm
Fleming-style balanced and Admissible-N, futility-only) were rerun at five fresh seeds, 4025 to 4029, at
R = 10,000 per seed and hypothesis on 19 workers, with pooled counts and one-sided Clopper-Pearson limits
(pointwise and Bonferroni over four checks). Build: BATON 0.4.0 (commit 504ea163e7555f67a3499795c82d969d22436b2e)
and evolveTrial 0.0.0.9001 at 422eb40fe6d6bcec89ae0f57ccd0583eadf1d87e, with `BATON_DISABLE_KSNAP=1` (record:
`docs/reviews/jasa_round1/local-frozen-verification.md` in the authors' repository, and
`scenarioB-dominating-verification-plan.md` for the design files and seeds). The driver checks the md5 of both
stored design files and of the run wrapper (`docs/reviews/jasa_round1/reconstruct/freshseed_logs/run_local_port.sh`)
before it starts.

```bash
# from the repository root, frozen library first on R_LIBS (2.9 allocated core-hours on 19 workers, scenB_dominating_logs/timing.csv)
bash docs/reviews/jasa_round1/reconstruct/scenB_dominating_verify.sh
# dry run of the control flow with a fake simulator (no simulation)
DRY_RUN=1 OUTDIR=/tmp/scenB_dry bash docs/reviews/jasa_round1/reconstruct/scenB_dominating_verify.sh
sha256sum docs/reviews/jasa_round1/reconstruct/scenB_dominating_FRESHSEED_2026-10_seeds4025-4029*.csv
# 3e65e7a393f3c17ea038c75e69a7d0492f1ee7964f0cad96227171eb705c22ba  ..._seeds4025-4029.csv
# 1236d3cac38e7c9bab515a60e5e48b27444f050dc5b352884d6c04ab362d4414  ..._seeds4025-4029_summary.csv
```

The driver hard-codes the authors' repository and library paths at its top (`REPO`, `RUNS`), which are to be set
to the local copies.

## Internal diagnostic comparator

The archive also contains exploratory results from an internal diagnostic comparator that was not included in the
reported benchmark analysis. Its rows carry the method label `cbo` in these files (`CBO` in
`scenA-investigation/oc-evaluation.csv`), with run identifiers such as `PB-cbo-1001`. Every chunk of the manuscript
and supplement that reads one of these files either removes the rows with this label (and asserts that none
remain) or selects the rows of other methods by name, so no reported number uses them. They stay in the archived
files so that each file is a complete record of what was run.

| Files (under `data/docs/reviews/jasa_round1/`) | What the rows hold | Complete or partial |
|---|---|---|
| `e2-primary-analysis-2026-10-20/` (`run_policy.csv`, `summary.csv`, `supp_cert_rows.csv` and the other readout files) | comparison on the original simulator, Scenario B | searches for 5 seeds (1001-1005), all 5 certified under each of the three selection policies |
| `e2-p6-recert-results/` (four CSV files) and `closure-2026-10-20/addendum/item2/item2_per_design_table.csv` | those 5 selected designs and one holdout design (`HOLDB-cbo-8001`) re-certified on the corrected simulator (seeds 9001-9005, R = 10,000) | 6 designs, 3 certified (D06, D07, D29) and 3 not certified |
| `e2c-primary-analysis-2026-10-24/` (`run_policy.csv`, `resolution.csv`, `e2_vs_e2c_ranking.csv`) | comparison on the corrected simulator | 5 runs listed (seeds 1001-1005), none started (refused by the compute cap), so no results |
| `pilot-simon-corrected/` (`simon_run_level.csv` and the summaries built from it) | Simon benchmark | 30 runs (three scenarios, five seeds, exact and Monte Carlo modes), the same grid as the reported methods, certification as recorded per run |
| `rev2-now/w4/f7_scenB_yield_loss.csv` | yield and loss summary of the original-simulator comparison | 2 rows (policies P0 and P1-k10) |
| `scenA-investigation/oc-evaluation.csv`, `scenA-investigation/reconstruction/d1_impact.csv` | Scenario A investigation of the final-analysis rule | 5 designs evaluated, 12 rows for one design |

Its implementation is `code/pilot/R/opt_cbo.R`.

## Anonymization

This copy is prepared for double-anonymous review. Local paths, account and host names and e-mail addresses in
code, logs and manifests are replaced by placeholders (`/proj/LAB/USER`, `USER`, `<node>.cluster`,
`anonymous@example.org`), and program and trial names by generic terms, as in the blinded manuscript. The
replacements change no value that any script reads: level (a) reproduces the committed outputs byte for byte. They
do change the bytes of the code files that carried a replaced string (paths, account names, comments, description
strings, e-mail fields). `code/REDACTED_FILES.tsv` lists every
such file with its md5 before redaction (the value in the authors' repository) and as shipped. Five of them are among
the 42 evaluator files of `code/f0/`, and one is the Stage II Weibull patch. Two more are the evolveTrial source
archives of `code/pilot/verify/staged/src/`. The replacements are made in the files inside them, and four items that
are not package source are left out (`CLAUDE.md`, `AGENTS.md`, the check log directory `..Rcheck/` and the built copy
`evolveTrial_0.0.0.9000.tar.gz`). The level (b) harnesses check these
files against their original md5 values (`code/pilot/retune/staged/f0_files.md5`, the md5 values of the two archives
in `code/pilot/verify/freeze/VERIFY_FREEZE.md`, and the patch md5 that the engine
build scripts check and the Stage II records hold), which are left unchanged because they are the values the reported runs recorded. Level (b)
therefore needs the unredacted files, which the authors provide with the public release.

The E2c and E2u run stores (`data/e2c_raw/`, `data/e2u_raw/`) are redacted by a separate, reversible rule set of
literal replacements (cluster e-mail address to `anonymous@example.org`, project directory to `/proj/LAB/USER`,
cluster home directory to `/nas/anoncluster/home/USER`, compute-node domain to `.cluster`, local account name to
`LOCALUSER`, any remaining cluster account name to `CLUSTERUSER`, and the cluster name, in any capitalization, to
`anoncluster`). None of the placeholders occurs in the
unredacted files, so reversing the replacements restores them exactly. In `.rds` run states only character strings
(library paths, host names) are replaced; numbers and structure are untouched. The build checks every file by
reversal: text files reversed must have the sha256 of the source, and `.rds` objects reversed must equal the source
objects. `data/LEDGER_REDACTION.tsv` lists every file of both stores with its sha256 in the run store, its sha256 as
shipped, the number of replacements and the result of that check. The source checksum lists are shipped as
`SOURCE_SHA256SUMS` in each store. The charge, simulation-count and certification values that the readouts use are
not changed, and `make comparators` reproduces the shipped readouts from the redacted stores.

The checks that run from this copy are level (a), `make comparators`, `make figconv`, `make scenA` and `make f0check`. The last
verifies all 42 shipped evaluator files against `code/f0/f0_files_shipped.md5` and reports that 37 equal the F0
originals.

Code repositories: BATON https://anonymous.4open.science/r/BATON-5F70, evolveTrial
https://anonymous.4open.science/r/evolveTrial-1997.
