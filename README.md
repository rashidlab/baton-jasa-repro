# BATON paper reproducibility materials

Code, data, and workflow to reproduce all tables and figures in the manuscript
and supplement on constrained Bayesian optimization for calibrating Bayesian
adaptive clinical trials.

The methods live in two companion packages, installed from pinned releases:
`BATON` (the constrained Bayesian optimization engine) and `evolveTrial` (the
trial simulator). This repository contains only the inputs, code, precomputed
results, and reproduction workflow needed to regenerate the paper's outputs.

## Setup

```bash
Rscript setup.R     # installs BATON, evolveTrial (pinned tags), and CRAN deps
```

Requires R (>= 4.2), Quarto (>= 1.4), and pandoc. Run every command below from
the repository root. Tier 1 needs no LaTeX (the notebook renders to HTML) and no
HPC.

The `VAR=1 Rscript ...` environment-variable prefix used below is bash/zsh syntax
(Linux/macOS). On Windows, set the variable first:

```powershell
# PowerShell
$env:QUICK_MODE = "1"; Rscript run_all.R
```

```bat
REM cmd.exe
set QUICK_MODE=1 && Rscript run_all.R
```

For byte-stable CRAN dependency versions, install from a dated snapshot before
running `setup.R`, e.g. set
`options(repos = "https://packagemanager.posit.co/cran/2026-06-01")`.

## Three reproduction tiers

| Tier | Command | Time | What it does |
|------|---------|------|--------------|
| 1. Rebuild from precomputed results | `Rscript run_all.R` | ~15 min | Regenerates every figure and table from the shipped result CSVs. No HPC, no LaTeX. |
| 2. QUICK_MODE | `QUICK_MODE=1 Rscript run_all.R` | minutes–hours | Re-runs the calibration locally at REDUCED fidelity (automatically sets `TAR_LOCAL=1` so it never dispatches to Slurm), then rebuilds figures/tables. Requires `BATON` and `evolveTrial`. Laptop-only. |
| 3. Full calibration (documented) | `FULL=1 Rscript run_all.R` | n/a | PRINTS the full high-fidelity calibration recipe (targets pipeline, HPC/Slurm). It does **not** launch the campaign; follow the printed instructions and run `Rscript -e 'targets::tar_make()'` on an HPC node. |

## Layout

```
globals.yml        single source of truth (fidelity, bounds, constraints)
scenarios/         production scenario specifications (CSV)
R/                 helper functions on the reproduction dependency path
scripts/           figure generation, validation studies, calibration/sim
results/           precomputed result CSVs the paper consumes (Tier 1 inputs)
figures/           generated figures
_targets.R         full calibration pipeline (Tier 3)
reproduce.qmd      reproduction notebook: regenerates tables (CSV + LaTeX) and
                   figures, and prints every reported inline number
```

## Mapping to the JASA reproducibility template

This repository uses a flat layout (so the scripts' relative paths work
unmodified). The JASA `code/ data/ output/` convention maps as:

- `code/`   -> `R/`, `scripts/`, `_targets.R`, `reproduce.qmd`
- `data/`   -> `scenarios/`, `globals.yml`
- `output/` -> `results/`, `figures/`, `tables/`

## Notes

- Two figure assets are hand-authored schematics, not code-generated, and are
  shipped as-is (`figures/workflow_schematic.pdf` and the hybrid-trial workflow
  diagram).
- No patient-level data are used; all results derive from simulation under the
  scenarios in `scenarios/` and the configuration in `globals.yml`.

## License

Copyright (c) 2026, The University of North Carolina at Chapel Hill. For
not-for-profit research and educational use only; all other rights reserved.
See LICENSE. For commercial licensing, contact otc@unc.edu.
