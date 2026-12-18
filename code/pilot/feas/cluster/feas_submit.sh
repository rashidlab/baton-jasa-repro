#!/bin/bash
# feas_submit.sh -- the only submission path of the Stage I seamless feasibility screen (login node). NOT RUN.
#   feas_submit.sh smoke <tag>                 1 job, 2 CPUs, 4 anchors at R 200
#   feas_submit.sh smokecheck <tag>            (no job) SMOKE readout -> out/SMOKE-PASS.txt
#   feas_submit.sh screen <tag>                10 jobs x 19 CPUs x 30 points, R 3,000 (needs SMOKE-PASS)
#   feas_submit.sh select <screen tag>         (no job) Steps 1-2: out/select_<tag>/candidates.csv + .md5, frozen
#                                              before any confirm job; or INFEASIBLE (no confirm phase)
#   feas_submit.sh confirm <tag> <screen tag>  ceil(K/5) jobs x 19 CPUs x <=5 candidates, R 10,000, seeds 47001..
#   feas_submit.sh readout <tag> <screen tag>  (no job) Step 3: FEASIBLE / INCONCLUSIVE
#   feas_submit.sh spent                       (no job) spend on this ledger
# Budget: the pinned Stage V budget library (verify_budget_lib, md5 checked), unchanged, with THIS program's freeze
# (FEAS_FREEZE.md, STAGEV_TOTAL_CAP_CORE_H: 55.0) and ledger ($FEAS/ledger.tsv). Each phase is admitted on actual
# spend: spent + worst case of the phase (tasks x CPUs x (--time + KillWait)) <= cap - margin. No new guard layers.
set -euo pipefail
. "${FEAS_ENV:-/proj/LAB/USER/e2_ll/harness_feas/cluster/feas_env.sh}"
verify_budget_lib || exit 2
step=${1:?smoke|smokecheck|screen|select|confirm|readout|spent}; TAG=${2:-}; ST=${3:-}
for x in "$TAG" "$ST"; do [ -z "$x" ] || [[ "$x" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad tag" >&2; exit 2; }; done
pm() { stagev_param "$1" || exit 2; }
MK=$FEAS/out/SUBMIT-UNRECONCILED.txt; mkdir -p "$FEAS/logs" "$FEAS/out"
[ ! -e "$MK" ] || { echo "refused: $MK exists (reconcile feasI jobs with the ledger by hand, then remove it)" >&2; exit 2; }
case "$step" in screen|select) export STAGEV_REQUIRE_LABELS="smoke";; confirm|readout) export STAGEV_REQUIRE_LABELS="smoke screen";; esac
spent() { stagev_spent || { echo "spend unavailable (fail closed)" >&2; exit 2; }; }
idle() { local a rc=0; a=$(stagev_active) || rc=$?; [ $rc = 0 ] || { echo "refused: ledger jobs still active or query failed (rc $rc): $a" >&2; exit 2; }; }
slurmcfg() { local c kw ot; c=$(timeout -k 2 20 scontrol show config 2>/dev/null) || { echo "scontrol failed" >&2; exit 2; }
  kw=$(echo "$c" | awk '$1 == "KillWait" {print $3}'); ot=$(echo "$c" | awk '$1 == "OverTimeLimit" {print $3}')
  [[ "$kw" =~ ^[0-9]+$ ]] && [ "$kw" -le "$(pm STAGEV_KILLWAIT_MAX_S)" ] || { echo "refused: KillWait '$kw'" >&2; exit 2; }
  [ "$ot" = 0 ] || { echo "refused: OverTimeLimit '$ot'" >&2; exit 2; }; }
admit() { local W=$1 s c m; s=$(spent); c=$(stagev_cap) || exit 2; m=$(pm STAGEV_ADMIT_MARGIN_CORE_H)
  awk -v s="$s" -v w="$W" -v c="$c" -v m="$m" 'BEGIN {exit !(s + w <= c - m)}' \
    && echo "budget OK: spent $s + worst case $W <= cap $c - margin $m" \
    || { echo "budget REFUSED: spent $s + worst case $W > cap $c - margin $m" >&2; exit 1; }; }
sub() { local label=$1 t j; shift; t=$(pm STAGEV_SBATCH_TIMEOUT_S)
  printf '%s %s pending sbatch (label %s)\n' "$(date -Is)" "$$" "$label" > "$MK" || exit 2
  j=$(timeout -k 2 "$t" sbatch --parsable --no-requeue "$@") || { echo "sbatch ($label) failed or timed out; $MK left in place" >&2; exit 2; }
  j=${j%%;*}; [[ "$j" =~ ^[0-9]+$ ]] || { echo "sbatch returned '$j'; $MK left in place" >&2; exit 2; }
  printf '%s\t%s\t%s\n' "$j" "$label" "$(date -Is)" >> "$STAGEV_LEDGER" || { timeout -k 2 20 scancel "$j"; echo "ledger write failed: $j cancelled; $MK left" >&2; exit 2; }
  rm -f -- "$MK"; echo "$j"; }
newtag() { [ -n "$TAG" ] && [ ! -e "$FEAS/out/$TAG" ] || { echo "refused: tag missing or $FEAS/out/$TAG exists" >&2; exit 2; }; }
R() { module load r/4.5.0 >/dev/null 2>&1 || true; Rscript "$@"; }
case "$step" in
  smoke)  newtag; idle; slurmcfg; C=$(pm FEAS_SMOKE_CPUS); M=$(pm FEAS_SMOKE_TIME_MIN); admit "$(stagev_worst 1 "$C" "$M")"
          sub smoke --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$FEAS/logs/smoke_%j.log" "$FEAS/cluster/feas.sbatch" smoke 1 "$TAG";;
  smokecheck) [ -n "$TAG" ] || exit 2; idle
          R "$FEAS/R/select_and_readout.R" --phase smoke --rows "$FEAS/out/$TAG" --out "$FEAS/out/$TAG/readout" \
            && { echo "SMOKE PASS $(date -Is) tag $TAG" > "$FEAS/out/SMOKE-PASS.txt"; cat "$FEAS/out/SMOKE-PASS.txt"; };;
  screen) newtag; [ -f "$FEAS/out/SMOKE-PASS.txt" ] || { echo "smoke not PASS" >&2; exit 2; }
          idle; slurmcfg; N=$(pm FEAS_SCREEN_TASKS); C=$(pm FEAS_SCREEN_CPUS); M=$(pm FEAS_SCREEN_TIME_MIN)
          admit "$(stagev_worst "$N" "$C" "$M")"
          for t in $(seq 1 "$N"); do
            sub screen --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$FEAS/logs/screen_${t}_%j.log" "$FEAS/cluster/feas.sbatch" screen "$t" "$TAG" >/dev/null
          done; echo "submitted screen x $N under tag $TAG";;
  select) [ -n "$TAG" ] || exit 2; idle
          R "$FEAS/R/select_and_readout.R" --phase screen --rows "$FEAS/out/$TAG" --design "$FEAS/design/design_300.csv" \
            --K "$(pm FEAS_K_MAX)" --out "$FEAS/out/select_$TAG";;
  confirm) newtag; [ -n "$ST" ] || exit 2; CF=$FEAS/out/select_$ST/candidates.csv
          [ -f "$CF" ] && [ "$(md5sum < "$CF" | cut -c1-32)" = "$(cut -d' ' -f1 "$FEAS/out/select_$ST/candidates.md5")" ] \
            || { echo "no frozen candidates for $ST (or md5 mismatch)" >&2; exit 2; }
          K=$(( $(wc -l < "$CF") - 1 )); N=$(( (K + 4) / 5 )); C=$(pm FEAS_CONFIRM_CPUS); M=$(pm FEAS_CONFIRM_TIME_MIN)
          idle; slurmcfg; admit "$(stagev_worst "$N" "$C" "$M")"
          for t in $(seq 1 "$N"); do
            sub confirm --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$FEAS/logs/confirm_${t}_%j.log" "$FEAS/cluster/feas.sbatch" confirm "$t" "$TAG" "$ST" >/dev/null
          done; echo "submitted confirm x $N (K = $K) under tag $TAG";;
  readout) [ -n "$TAG" ] && [ -n "$ST" ] || exit 2; idle; echo "spent $(spent) core-h of $(stagev_cap)"
          R "$FEAS/R/select_and_readout.R" --phase confirm --candidates "$FEAS/out/select_$ST/candidates.csv" \
            --rows "$FEAS/out/$TAG" --out "$FEAS/out/readout_$TAG";;
  spent)  echo "spent $(spent) core-h of $(stagev_cap)";;
  *) echo "unknown step" >&2; exit 2;;
esac
