#!/bin/bash
# retune_submit.sh -- the only the shared university cluster submission path of the tier 1 retune (login node). NOT RUN.
#   retune_submit.sh libcheck                  (no job) BATON (version RETUNE_BATON_VERSION from RETUNE_BATON_LIB), the M4 evolveTrial build and tidyverse resolve in the job env
#   retune_submit.sh smoke <tag>               2 jobs x 4 CPUs (T01 Scenario A, T08 Scenario B), R 200, n_init 12, 6 BO evaluations
#   retune_submit.sh smokecheck <tag>          (no job) tests/smoke_check.R on both: P6 + dropout-off echo on every call,
#                                              weights, objective formula, seeds -> out/SMOKE-PASS.txt
#   retune_submit.sh search <tag>              24 jobs x 16 CPUs: 20 searches now (T01-T03, T08-T24) and the 4 Scenario A
#                                              probes (T04-T07) with --dependency=afterok on their donor search
#                                              (--kill-on-invalid-dep=yes); one admission covers all 24 (needs SMOKE-PASS)
#   retune_submit.sh selcheck <tag>            24 jobs x 16 CPUs: five-seed check (R 10,000) of every search's design;
#                                              refused while any ledger job is active
#   retune_submit.sh select <tag>              (no job) frozen selection out/select_<tag>/ (cert_design.csv + md5) before any certification
#   retune_submit.sh certify <ctag> <tag>      65 jobs x 19 CPUs, one per (design, certification seed) row of the frozen
#                                              cert_design.csv; --time per design from its five-seed-check walls (rule below)
#   retune_submit.sh readout <ctag> <tag>      (no job) out/readout_<ctag>/T1-READOUT.md
#   retune_submit.sh spent                     (no job) spend on this ledger
# Budget: the pinned Stage V budget library (verify_budget_lib, md5 checked), unchanged, with THIS program's freeze
# (RETUNE_T1_FREEZE.md, STAGEV_TOTAL_CAP_CORE_H: 3400.0) and ledger ($RETUNE/ledger.tsv). Each step is admitted on
# actual spend: spent + worst case of the step (tasks x CPUs x (--time + KillWait)) <= cap - margin.
# Certification --time rule (frozen before any outcome, as Stage B set --time from P6 walls): per design,
# ceil(1.5 x max five-seed-check wall per seed x 16 / 19 / 60) + 1 minutes, at least 2.
set -euo pipefail
. "${RETUNE_ENV:-/proj/LAB/USER/e2_ll/harness_retune/cluster/retune_env.sh}"
verify_budget_lib || exit 2
step=${1:?libcheck|smoke|smokecheck|search|selcheck|select|certify|readout|spent}; TAG=${2:-}; ST=${3:-}
for x in "$TAG" "$ST"; do [ -z "$x" ] || [[ "$x" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad tag" >&2; exit 2; }; done
pm() { stagev_param "$1" || exit 2; }
MK=$RETUNE/out/SUBMIT-UNRECONCILED.txt; mkdir -p "$RETUNE/logs" "$RETUNE/out"
[ ! -e "$MK" ] || { echo "refused: $MK exists (reconcile rt1 jobs with the ledger by hand, then remove it)" >&2; exit 2; }
case "$step" in search) export STAGEV_REQUIRE_LABELS="smoke";; selcheck|select) export STAGEV_REQUIRE_LABELS="smoke search";;
  certify) export STAGEV_REQUIRE_LABELS="smoke search selcheck";; readout) export STAGEV_REQUIRE_LABELS="smoke search selcheck certify";; esac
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
newtag() { [ -n "$TAG" ] && [ ! -e "$RETUNE/out/$TAG" ] || { echo "refused: tag missing or $RETUNE/out/$TAG exists" >&2; exit 2; }; }
R() { p6r_modules >/dev/null 2>&1 || true; Rscript "$@"; }
TT=$RETUNE/staged/t1_tasks.tsv
col() { awk -F'\t' -v t="$1" -v c="$2" 'NR > 1 && $1 == t {print $c}' "$TT"; }   # 8 scenario, 11 protocol, 13 donor, 6 group
SB=$RETUNE/cluster/retune.sbatch
case "$step" in
  libcheck) p6r_modules
          env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null \
            R_LIBS="$RETUNE_LIB${RETUNE_EXTRA_LIBS:+:$RETUNE_EXTRA_LIBS}" R_LIBS_USER="$RETUNE_LIB" L="$RETUNE_LIB" BL="$RETUNE_BATON_LIB" \
            BV="$(verify_freeze_str RETUNE_BATON_VERSION)" Rscript -e '
            L <- normalizePath(Sys.getenv("L")); w <- function(p) dirname(normalizePath(find.package(p)))
            BL <- normalizePath(Sys.getenv("BL")); loadNamespace("evolveTrial", lib.loc = L)
            suppressPackageStartupMessages({ library(tidyverse); library(BATON, lib.loc = BL) })
            for (p in c("BATON", "evolveTrial", "tidyverse", "dplyr", "jsonlite", "DiceKriging", "lhs")) cat(sprintf("%s %s @ %s\n", p, packageVersion(p), w(p)))
            d <- utils::packageDescription("evolveTrial")
            ok <- as.character(packageVersion("BATON")) == Sys.getenv("BV") && w("BATON") == BL && w("evolveTrial") == L &&
              identical(d$VerifyM4PatchMD5, "83de2c8b2de1902630eddf00c334b508") &&
              identical(d$P6RecertEvolveTrialSHA, "7565a17c625573d2a697d0d4a85efb2fa6c58ad9") &&
              "random_dropout" %in% names(formals(evolveTrial:::run_simulation_pure)) &&
              "looks_stop_at_final" %in% names(formals(evolveTrial:::run_simulation_pure))
            cat(if (ok) "LIBCHECK: PASS\n" else "LIBCHECK: FAIL\n"); quit(status = if (ok) 0 else 1)';;
  smoke)  newtag; idle; slurmcfg; C=$(pm RETUNE_SMOKE_CPUS); M=$(pm RETUNE_SMOKE_TIME_MIN); admit "$(stagev_worst 2 "$C" "$M")"
          for t in T01 T08; do sub smoke --job-name=rt1smk --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$RETUNE/logs/smoke_${t}_%j.log" "$SB" smoke "$t" "$TAG" >/dev/null; done
          echo "submitted smoke T01, T08 under tag $TAG";;
  smokecheck) [ -n "$TAG" ] || exit 2; idle
          R "$RETUNE/tests/smoke_check.R" "$RETUNE/out/$TAG/smoke_T01" "$RETUNE/out/$TAG/smoke_T08" \
            && { echo "SMOKE PASS $(date -Is) tag $TAG" > "$RETUNE/out/SMOKE-PASS.txt"; cat "$RETUNE/out/SMOKE-PASS.txt"; };;
  search) newtag; [ -f "$RETUNE/out/SMOKE-PASS.txt" ] || { echo "smoke not PASS" >&2; exit 2; }
          idle; slurmcfg; C=$(pm RETUNE_SEARCH_WORKERS); MA=$(pm RETUNE_SEARCH_TIME_MIN_A); MB=$(pm RETUNE_SEARCH_TIME_MIN_B)
          NA_=$(awk -F'\t' 'NR > 1 && $6 == "A"' "$TT" | wc -l); NB_=$(awk -F'\t' 'NR > 1 && $6 == "B"' "$TT" | wc -l)
          [ "$NA_" = 7 ] && [ "$NB_" = 17 ] || { echo "task table is not 7 + 17" >&2; exit 2; }
          admit "$(awk -v a="$(stagev_worst 7 "$C" "$MA")" -v b="$(stagev_worst 17 "$C" "$MB")" 'BEGIN {printf "%.3f\n", a + b}')"
          mkdir -p "$RETUNE/out/$TAG"; declare -A JOB
          for t in $(awk -F'\t' 'NR > 1 && $11 != "xphil" {print $1}' "$TT"); do
            M=$MA; [ "$(col "$t" 6)" = B ] && M=$MB
            JOB[$t]=$(sub search --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$RETUNE/logs/search_${t}_%j.log" "$SB" search "$t" "$TAG")
          done
          for t in $(awk -F'\t' 'NR > 1 && $11 == "xphil" {print $1}' "$TT"); do
            d=$(col "$t" 13); [ -n "${JOB[$d]:-}" ] || { echo "probe $t: donor $d not submitted" >&2; exit 2; }
            sub search --dependency="afterok:${JOB[$d]}" --kill-on-invalid-dep=yes --time="$(stagev_tstr "$MA")" --cpus-per-task="$C" \
              -o "$RETUNE/logs/search_${t}_%j.log" "$SB" search "$t" "$TAG" >/dev/null
          done; echo "submitted 20 searches and 4 dependent probes under tag $TAG";;
  selcheck) [ -n "$TAG" ] && [ -d "$RETUNE/out/$TAG" ] || exit 2; idle; slurmcfg
          C=$(pm RETUNE_SEARCH_WORKERS); MA=$(pm RETUNE_SELCHECK_TIME_MIN_A); MB=$(pm RETUNE_SELCHECK_TIME_MIN_B)
          L=(); for t in $(awk -F'\t' 'NR > 1 {print $1}' "$TT"); do [ -f "$RETUNE/out/$TAG/search_$t/candidate.csv" ] && L+=("$t"); done
          na=0; nb=0; for t in "${L[@]}"; do [ "$(col "$t" 6)" = A ] && na=$((na + 1)) || nb=$((nb + 1)); done
          echo "searches with a candidate: ${#L[@]} of 24 (A $na, B $nb)"
          admit "$(awk -v a="$(stagev_worst "$na" "$C" "$MA")" -v b="$(stagev_worst "$nb" "$C" "$MB")" 'BEGIN {printf "%.3f\n", a + b}')"
          for t in "${L[@]}"; do M=$MA; [ "$(col "$t" 6)" = B ] && M=$MB
            sub selcheck --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$RETUNE/logs/selcheck_${t}_%j.log" "$SB" selcheck "$t" "$TAG" >/dev/null
          done; echo "submitted ${#L[@]} five-seed checks under tag $TAG";;
  select) [ -n "$TAG" ] || exit 2; idle
          R "$RETUNE/R/retune_select.R" --runs "$RETUNE/out/$TAG" --tasks "$TT" --out "$RETUNE/out/select_$TAG";;
  certify) newtag; [ -n "$ST" ] || exit 2; SEL=$RETUNE/out/select_$ST; CF=$SEL/cert_design.csv
          [ -f "$CF" ] && [ "$(md5sum < "$CF" | cut -c1-32)" = "$(cut -d' ' -f1 "$SEL/cert_design.md5")" ] \
            || { echo "no frozen selection for $ST (or md5 mismatch)" >&2; exit 2; }
          C=$(pm RETUNE_CERT_WORKERS); idle; slurmcfg
          TM=$(R -e 'a <- commandArgs(TRUE); cd <- read.csv(a[1]); for (i in seq_len(nrow(cd))) {
              r <- read.csv(file.path(a[2], paste0("selcheck_", cd$task[i]), "rows.csv"))
              m <- max(2, ceiling(1.5 * max(r$wall_s) * 16 / 19 / 60) + 1); cat(cd$cert_task[i], m, "\n") }' "$CF" "$RETUNE/out/$ST") || exit 2
          W=$(echo "$TM" | awk -v c="$C" -v k="$(pm STAGEV_KILLWAIT_MAX_S)" 'NF == 2 {w += c * ($2 * 60 + k) / 3600} END {printf "%.3f\n", w}')
          admit "$W"; mkdir -p "$RETUNE/out/$TAG"; echo "$TM" > "$RETUNE/out/$TAG/cert_time_min.txt"
          echo "$TM" | while read -r t m; do [ -n "$t" ] || continue
            sub certify --time="$(stagev_tstr "$m")" --cpus-per-task="$C" -o "$RETUNE/logs/certify_${t}_%j.log" "$SB" certify "$t" "$TAG" "$ST" >/dev/null
          done; echo "submitted $(echo "$TM" | grep -c .) certification tasks under tag $TAG";;
  readout) [ -n "$TAG" ] && [ -n "$ST" ] || exit 2; idle; S=$(spent); echo "spent $S core-h of $(stagev_cap)"
          R "$RETUNE/R/retune_readout.R" --cert "$RETUNE/out/$TAG" --select "$RETUNE/out/select_$ST" --spend "$S" --out "$RETUNE/out/readout_$TAG";;
  spent)  echo "spent $(spent) core-h of $(stagev_cap)";;
  *) echo "unknown step" >&2; exit 2;;
esac
