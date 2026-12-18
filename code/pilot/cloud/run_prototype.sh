#!/bin/bash
# run_prototype.sh -- the whole portability prototype inside the image: equivalence cases, gate, throughput benchmark.
#   docker run --rm -v <the shared university cluster verify_stageA copy>:/ref:ro -v <out>:/out atbo-cloud:proto \
#     bash /opt/atbo/harness/pilot/cloud/run_prototype.sh <tag> [equiv|bench|all]
# /ref = ~/pilot_r1/verify_stageA (the shared university cluster reference outputs eqC1021/, saC1021/). Results: /out/<tag>/.
# Worker counts come from the frozen task table (19 for R = 10,000 / Stage A, 2 for R = 200) and 16 for the search
# benchmark; they do not depend on the machine's core count.
set -euo pipefail
TAG=${1:?tag}; WHAT=${2:-all}; HERE=$(cd "$(dirname "$0")" && pwd)
mkdir -p "/out/$TAG/logs"
{ echo "host $(hostname) nproc $(nproc) $(grep -m1 'model name' /proc/cpuinfo)"; free -g | head -2; date -Is; } > "/out/$TAG/platform.txt"
cp /opt/atbo/MANIFEST.txt "/out/$TAG/MANIFEST.txt"
if [ "$WHAT" = equiv ] || [ "$WHAT" = all ]; then
  for t in 1 2 3 4 5 6 7 8; do
    bash "$HERE/run_case.sh" equiv "$t" "$TAG" > "/out/$TAG/logs/equiv_$t.log" 2>&1 || echo "equiv $t rc $?"
  done
  for t in 9 10; do
    bash "$HERE/run_case.sh" equiv "$t" "$TAG" "/ref/eqC1021/equiv_$t/designs_verify.rds" > "/out/$TAG/logs/equiv_$t.log" 2>&1 || echo "equiv $t rc $?"
  done
  for t in 2 10 14 18; do     # R01, R23, R25, R27 with dropout off
    bash "$HERE/run_case.sh" stageA_m4 "$t" "$TAG" "/ref/saC1021/stageA_m4_$t/designs_verify.rds" > "/out/$TAG/logs/stageA_m4_$t.log" 2>&1 || echo "stageA_m4 $t rc $?"
  done
  env -i PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 Rscript "$HERE/compare_equiv.R" "/out/$TAG" /ref "/out/$TAG/equiv_report.tsv" \
    > "/out/$TAG/EQUIV-RESULT.txt" 2>&1; GATE_RC=$?
  tail -3 "/out/$TAG/EQUIV-RESULT.txt"
  [ "$GATE_RC" = 0 ] || { echo "equivalence gate FAILED (rc $GATE_RC)"; exit "$GATE_RC"; }
fi
if [ "$WHAT" = bench ] || [ "$WHAT" = all ]; then
  H=/opt/atbo/harness/pilot; LIB=/opt/lib/m4
  for spec in R23:1 R23:2 R23:3 R01:1 R01:2 R01:3; do
    id=${spec%%:*}; k=${spec#*:}; OUT=/out/$TAG/bench/${id}_$k; mkdir -p "$OUT"; TMPD=$(mktemp -d)
    PORT=$((13800 + k)); echo "$PORT cloudbench active $(hostname -s) $(date -Is)" > "$TMPD/ports.reg"
    env -i PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 Rscript "$HERE/prep_designs.R" \
      /ref/saC1021/stageA_m4_2/designs_verify.rds "$TMPD/designs_reported.rds" > /dev/null
    env -i HOME=/root PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD" \
      R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null BATON_DISABLE_KSNAP=1 SLURM_CPUS_PER_TASK=16 SLURM_JOB_ID=cloudbench \
      VERIFY_ROOT="$H/verify" R_LIBS="$LIB" R_LIBS_USER="$LIB" R_PARALLEL_PORT="$PORT" P6R_PORT_REG="$TMPD/ports.reg" \
      PILOT_ROOT="$H" PILOT_F0_DIR=/opt/atbo/f0 PILOT_RESULTS="$TMPD/unused" P6R_ROOT="$H/p6recert" P6R_E2_HARNESS="$H/p6recert" \
      P6R_EXPECTED_LIB="$LIB" VERIFY_DESIGNS_SRC="$TMPD/designs_reported.rds" \
      Rscript "$HERE/bench_eval.R" --switch off --out "$OUT" --designs-file "$OUT/designs_verify.rds" --mode p6 --instrument split \
        --designs "$id" --R 3000 --seeds 43001 --row own --allow-test-R 1 > "/out/$TAG/logs/bench_${id}_$k.log" 2>&1 || echo "bench $id $k rc $?"
    rm -rf "$TMPD"
    grep -h "seed 43001" "/out/$TAG/logs/bench_${id}_$k.log" || true
  done
fi
