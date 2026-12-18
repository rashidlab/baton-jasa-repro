#!/bin/bash
# As run_local.sh plus a distinct R_PARALLEL_PORT per process (t1-timing-preflight hazard). Args: SCENARIOS RESULTS_BASE SEEDS OUT PORT
set -uo pipefail
cd /home/USER/Downloads/atbo-r1-fix
export R_LIBS=/home/USER/R_libs_frozen/jasa_r1_v040
export BATON_DISABLE_KSNAP=1
export SLURM_CPUS_PER_TASK=19
export R_PARALLEL_PORT="$5"
echo "host=$(hostname) date=$(date) HEAD=$(git rev-parse HEAD) dirty=$(git status --porcelain | wc -l) R=$(R --version | head -1) R_PARALLEL_PORT=$R_PARALLEL_PORT KSNAP=$BATON_DISABLE_KSNAP CPUS=$SLURM_CPUS_PER_TASK"
Rscript -e 'cat(.libPaths()[1],"\n"); for(p in c("BATON","evolveTrial")) cat(p, as.character(packageVersion(p)), packageDescription(p)$Built, find.package(p), "\n")'
CMD=(Rscript scripts/multiseed_sensitivity.R --scenarios "$1" --results_base "$2" --seeds "$3" --out "$4")
echo "CMD: ${CMD[*]}"
/usr/bin/time -v "${CMD[@]}"
rc=$?
echo "exit=$rc date=$(date)"
exit $rc
