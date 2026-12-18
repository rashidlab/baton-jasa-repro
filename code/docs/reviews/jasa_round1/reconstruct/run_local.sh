#!/bin/bash
# Local frozen-environment wrapper for scripts/multiseed_sensitivity.R (JASA R1).
# Args: SCENARIOS RESULTS_BASE SEEDS OUT
set -uo pipefail
cd /home/USER/Downloads/atbo-r1-fix
export R_LIBS=/home/USER/R_libs_frozen/jasa_r1_v040   # ~/.Renviron pins R_LIBS_USER, so R_LIBS is what puts the frozen lib first
export BATON_DISABLE_KSNAP=1
export SLURM_CPUS_PER_TASK=19
echo "host=$(hostname) date=$(date) HEAD=$(git rev-parse HEAD) dirty=$(git status --porcelain | wc -l) R=$(R --version | head -1)"
Rscript -e 'cat(.libPaths()[1],"\n"); for(p in c("BATON","evolveTrial")) cat(p, as.character(packageVersion(p)), packageDescription(p)$Built, find.package(p), "\n")'
CMD=(Rscript scripts/multiseed_sensitivity.R --scenarios "$1" --results_base "$2" --seeds "$3" --out "$4")
echo "CMD: ${CMD[*]}"
/usr/bin/time -v "${CMD[@]}"
rc=$?
echo "exit=$rc date=$(date)"
exit $rc
