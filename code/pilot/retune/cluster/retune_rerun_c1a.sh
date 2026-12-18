#!/bin/bash
# One-off infrastructure rerun of two tier 1 certification tasks (PI decision 2026-10-22). Tasks 21 (R23, seed 900006)
# and 50 (R27, seed 900005) of c1a hit TIME LIMIT on node c151407 (frozen limits 9 and 3 min; the other 9 seeds of each
# design finished). Same frozen selection and seeds, limit doubled (18 and 6 min, a recorded departure from the frozen
# --time rule), node c151407 excluded, tag c1a_r. The readout passes c1a,c1a_r (one logged rerun per task).
#   retune_rerun_c1a.sh submit | readout <out tag>
set -euo pipefail
. "${RETUNE_ENV:-/proj/LAB/USER/e2_ll/harness_retune/cluster/retune_env.sh}"
verify_budget_lib || exit 2
mode=${1:?submit|readout}; TAG=c1a_r; ST=t1a
step=certify; [ "$mode" = readout ] && step=readout
# helpers (pm .. newtag) exactly as in retune_submit.sh
eval "$(sed -n '/^pm() /,/^newtag() /p' "$RETUNE/cluster/retune_submit.sh")"
R() { p6r_modules >/dev/null 2>&1 || true; Rscript "$@"; }
SB=$RETUNE/cluster/retune.sbatch
case "$mode" in
  submit) newtag; C=$(pm RETUNE_CERT_WORKERS); idle; slurmcfg
          TM=$'21 18\n50 6'
          W=$(echo "$TM" | awk -v c="$C" -v k="$(pm STAGEV_KILLWAIT_MAX_S)" 'NF == 2 {w += c * ($2 * 60 + k) / 3600} END {printf "%.3f\n", w}')
          admit "$W"; mkdir -p "$RETUNE/out/$TAG"; echo "$TM" > "$RETUNE/out/$TAG/cert_time_min.txt"
          echo "$TM" | while read -r t m; do
            sub certify --time="$(stagev_tstr "$m")" --exclude=c151407 --cpus-per-task="$C" \
              -o "$RETUNE/logs/certify_${t}_%j.log" "$SB" certify "$t" "$TAG" "$ST"
          done;;
  readout) O=${2:?out tag}; idle; S=$(spent); echo "spent $S core-h of $(stagev_cap)"
          R "$RETUNE/R/retune_readout.R" --cert "$RETUNE/out/c1a,$RETUNE/out/$TAG" --select "$RETUNE/out/select_$ST" \
            --spend "$S" --out "$RETUNE/out/readout_$O";;
  *) exit 2;;
esac
