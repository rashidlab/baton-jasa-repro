# Workflow cost statement (plan D.1 to D.3), 2026-10-27

No new simulation, no commits, no manuscript, supplement or letter edits. the shared university cluster access was one read-only `sacct`.

## Files (results/ is gitignored, so these need `git add -f`)
- `results/retune_t1/acceptance_check_rows.csv` (Tier 1, 24 files, 120 rows) and `acceptance_check_rows_xphil_probes.csv` (X03-X09, 7 files, 35 rows). Rows in 155, out 155. A `source_path` column was added. The X-probe copy goes beyond the brief; it is needed for the 34 core-h of probe checks, which are not otherwise in a committed file.
- `results/retune_t1/PROVENANCE_acceptance_checks.md` (md5 of all 31 sources).
- `results/retune_t1/sacct_pull_2026-10-27.tsv` (117 jobs, raw `sacct -P -X` output, one read-only call).
- `scripts/build_workflow_cost.R` -> `results/retune_t1/workflow_cost.csv`.

## D.1 reproduction
All five rows match the plan to the printed digit (asserted in the script): core-h 99.9 / 360.9 / 274.4 / 366.7 / 64.7, serial 6.2 / 22.4 / 17.1 / 22.9 / 4.0 h, critical path 2.2 / 6.4 / 3.8 / 9.5 / 3.8 h. Component sum 1,203.2 (needs R27, 36.7 core-h, which is on the ledger but not in the table), sacct 1,213.3, T1-READOUT 1,213.299. Gap 10.1 core-h = 2 smoke jobs plus scheduler allocation.

Definitions inferred (the plan does not state them; please confirm): search core-h = wall_min x 16 workers; check and certification core-h = `alloc_core_s`; critical path = longest (search + its 5-seed check) plus the longest single certification seed, and for Scenario A the longest base chain plus the longest probe chain.

## Reverted xphil probes (reported separately)
Search 332.1 core-h (20.8 h serial, longest 4.7 h), checks 33.7 core-h. Matches the plan's 332 and 34. The 7 probes are in `final_search_selected`/`xphil_probe_summary`, not in the Tier 1 ledger.

## Certification
37.1 core-h over 65 seeds (matches 37.093).

## Scheduler observations (measured, shared the shared university cluster; no cloud performance measured)
Queue wait Submit to Start: median 0.31 h, max 1.35 h over 117 jobs. Calendar span first Submit to last End: 13.4 h (2026-10-21 18:56 to the end of certification). This span may include idle gaps between staged submissions and is not a projection of a fresh run.

## Gaps and conflicts
- Two certification jobs (6177145, 6177174) ended TIMEOUT in sacct, consistent with the c1a_r reruns (R23, R27 each have one c1a_r seed). Their core-h are in the sacct total.
- No xphil job ledger exists (find found none), so the queue wait and calendar span cover Tier 1 only. The probe job ids would have to be recovered from the shared university cluster logs or `sacct --name` to extend this.
- The X06-recertification (2026-10-26) and any later fresh-seed jobs are not in these numbers.
- Tuning and development remain unmeasured, as D.1 says.

## To add to the reproducibility manifests (not edited)
- `reproducibility/manifest_output.txt`: `results/retune_t1/workflow_cost.csv`.
- `reproducibility/manifest_data.txt`: `results/retune_t1/acceptance_check_rows.csv`, `acceptance_check_rows_xphil_probes.csv`, `sacct_pull_2026-10-27.tsv`, `PROVENANCE_acceptance_checks.md`, and the inputs it reads (`xphil_probe_summary.csv`).
- `reproducibility/manifest_code.txt`: `scripts/build_workflow_cost.R`.
- Sacct job ids and user fields may need `reproducibility/redact_ledgers.R` / `ledger_redaction_map.tsv` treatment before the anonymous push (check the 2026-10-26b ledger ruling). The script reads only repository files.
