# Scenario A optimizer comparison: specification of the comparison and its verification

This file states the rules under which the Scenario A comparison (main text Section 4.3, Web Appendices D.0, D.5.1, D.5.2 and D.6) was run and verified. The rules marked "fixed before the runs" are quoted from the authors' planning record for the comparison campaign, which is kept in the authors' archive and is not part of this package.

## Fixed before the runs

- **Problem.** The single-arm Admissible design problem of main-text Table 3 (problem P-SA), with the search bounds, constraints and search buffer common to every method.
- **Methods and seeds.** BATON 0.4.0, particle swarm optimization, a genetic algorithm, simulated annealing and random search, five runs each at search seeds 1001 to 1005. Comparator settings were tuned on separate problems and used without retuning.
- **Search and selection.** Search evaluations at R = 3,000 replicates, ten re-screens at R = 10,000, selection policy P1-k10. No search, re-screening or selection step reads a verification result.
- **Budget-matching rule.** "Using the maximum means no comparator receives less than any BATON run received." The comparator budget is BATON's largest realized search budget over its five runs.
- **Verification.** Each selected design is simulated at certification seeds 9001 to 9005 with R = 10,000 replicates per hypothesis at each seed, pooled to 50,000, "at a fixed, recorded worker count (19 workers)".
- **Verification rule.** "pooled type I + 1.645 SE <= nominal alpha AND pooled power - 1.645 SE >= nominal power", with power at least 0.80 and type I error at most 0.10. "Level stated: level (i), pointwise." The rule makes no simultaneous claim.

## As run

- **Simulator.** evolveTrial commit 58a4850, which is commit 7565a17 with the dropout-switch patch applied (md5 of the difference 83de2c8b2de1902630eddf00c334b508), the build of the reported designs.
- **Budgets.** BATON's five runs used 87, 87, 102, 102 and 123 search evaluations. The four comparators were first run at 111 evaluations, which is below 123, and were repeated at 123 evaluations. The paper reports the 123-evaluation runs. The first runs are recorded in `scenA_F7c_first_pass_record.csv`.
- **Workers.** The planning record specifies 19 workers and the comparator certification records show 19. The BATON certification records were not available for inspection.

## Applied after the runs

- **Simultaneous limits.** Certification status in the paper uses exact one-sided Clopper-Pearson limits on the same pooled counts at level 0.05/m. The family of the reported comparison has m = 50 statements (25 designs, 2 statements each). The expanded family has m = 92 statements. It adds the 20 designs of the first comparator runs and one further BATON design certified at search seed 1004 under another selection policy. Neither family was fixed before the runs.
- **Check.** `scripts/check_scenA_certification.R` recomputes every status from the integer counts at m = 50, 92 and 160 and checks the reported loss summaries.
