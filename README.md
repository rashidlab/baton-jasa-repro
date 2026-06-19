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

Requires R (>= 4.2), Quarto (>= 1.4), and pandoc.

## Three reproduction tiers

| Tier | Command | Time | What it does |
|------|---------|------|--------------|
| 1. Rebuild from precomputed results | `Rscript run_all.R` | ~15 min | Regenerates every figure and table from the shipped result CSVs. No HPC. |
| 2. QUICK_MODE | `QUICK_MODE=1 Rscript run_all.R` | minutes–hours | Regenerates low-fidelity approximations of the calibration results, then rebuilds figures/tables. Laptop-only. |
| 3. Full calibration | `FULL=1 Rscript run_all.R` | ~11–12 h | Full high-fidelity calibration via the targets pipeline (HPC/Slurm recommended), then Tier-1 rebuild. |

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
