#!/bin/bash
# launch_e2u.sh -- coordinator 2026-10-24: submit the 15 frozen E2u units in E2U_RUN_ORDER (sa, ga, pso) x seeds 1001-1005,
# each when submit_e2u.sh admitcheck admits it. A unit not admissible while no E2u job runs is REFUSED BY THE CAP (stop).
cd /proj/LAB/USER/e2_ll/e2u/harness/pilot || exit 2
for m in sa ga pso; do for s in 1001 1002 1003 1004 1005; do
  until bash e2u/anoncluster/submit_e2u.sh admitcheck $m $s; do
    if [ "$(squeue -u CLUSTERUSER -h -o %j | grep -c "^e2u_")" = 0 ]; then echo "$(date -Is) REFUSED BY THE CAP: $m $s"; exit 3; fi
    sleep 300
  done
  bash e2u/anoncluster/submit_e2u.sh unit $m $s || { echo "$(date -Is) UNIT SUBMIT FAILED: $m $s"; exit 4; }
  echo "$(date -Is) SUBMITTED $m $s"
done; done
echo "$(date -Is) ALL 15 UNITS SUBMITTED"
