#!/bin/bash
# recal_submit.sh -- the only submission path of the Stage II seamless recalibration (login node). NOT RUN.
#   recal_submit.sh libcheck                    (no job) BATON 0.4.0, evolveTrial (M1) and tidyverse resolve in the job env
#   recal_submit.sh smoke <tag>                 1 job, 4 CPUs, H0 at R 200: warm start + 6 BO evaluations + gate
#   recal_submit.sh smokecheck <tag>            (no job) every call echoed weibull, BO and gate ran -> out/SMOKE-PASS.txt
#   recal_submit.sh search <tag>                4 jobs x 19 CPUs, --time 3 h (needs SMOKE-PASS)
#   recal_submit.sh select <search tag>         (no job) frozen selection: out/select_<tag>/selected.csv, cert_design.csv
#                                               and md5, written before any certify job; failed searches reported
#   recal_submit.sh certify <tag> <search tag>  one job per selected design x 19 CPUs, 5 seeds x R 10,000 (48001-48005)
#   recal_submit.sh readout <tag> <search tag>  (no job) F4 readout -> out/readout_<tag>/F4-READOUT.md
#   recal_submit.sh spent                       (no job) spend on this ledger
# Budget: the pinned Stage V budget library (verify_budget_lib, md5 checked), unchanged, with THIS program's freeze
# (RECAL_FREEZE.md, STAGEV_TOTAL_CAP_CORE_H: 250.0) and ledger ($RECAL/ledger.tsv). Each phase is admitted on actual
# spend: spent + worst case of the phase (tasks x CPUs x (--time + KillWait)) <= cap - margin. No new guard layers.
set -euo pipefail
. "${RECAL_ENV:-/proj/LAB/USER/e2_ll/harness_recal/cluster/recal_env.sh}"
verify_budget_lib || exit 2
step=${1:?libcheck|smoke|smokecheck|search|select|certify|readout|spent}; TAG=${2:-}; ST=${3:-}
for x in "$TAG" "$ST"; do [ -z "$x" ] || [[ "$x" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad tag" >&2; exit 2; }; done
pm() { stagev_param "$1" || exit 2; }
MK=$RECAL/out/SUBMIT-UNRECONCILED.txt; mkdir -p "$RECAL/logs" "$RECAL/out"
[ ! -e "$MK" ] || { echo "refused: $MK exists (reconcile recalII jobs with the ledger by hand, then remove it)" >&2; exit 2; }
case "$step" in search|select) export STAGEV_REQUIRE_LABELS="smoke";; certify) export STAGEV_REQUIRE_LABELS="smoke search";;
  readout) export STAGEV_REQUIRE_LABELS="smoke search certify";; esac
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
newtag() { [ -n "$TAG" ] && [ ! -e "$RECAL/out/$TAG" ] || { echo "refused: tag missing or $RECAL/out/$TAG exists" >&2; exit 2; }; }
R() { module load r/4.5.0 >/dev/null 2>&1 || true; Rscript "$@"; }
case "$step" in
  libcheck) p6r_modules
          env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null \
            R_LIBS="$VERIFY_LIB_M1${RECAL_EXTRA_LIBS:+:$RECAL_EXTRA_LIBS}" R_LIBS_USER="$VERIFY_LIB_M1" L="$VERIFY_LIB_M1" PM1="$VERIFY_M1_PATCH_MD5" Rscript -e '
            L <- normalizePath(Sys.getenv("L")); w <- function(p) dirname(normalizePath(find.package(p)))
            suppressPackageStartupMessages({ library(tidyverse); library(BATON) }); loadNamespace("evolveTrial")
            for (p in c("BATON", "evolveTrial", "tidyverse", "dplyr", "DiceKriging", "hetGP", "lhs")) cat(sprintf("%s %s @ %s\n", p, packageVersion(p), w(p)))
            ok <- packageVersion("BATON") == "0.4.0" && w("BATON") == L && w("evolveTrial") == L &&
              identical(utils::packageDescription("evolveTrial")$VerifyM1PatchMD5, Sys.getenv("PM1")) &&
              exists("hybrid_dgp_times_test_cpp", envir = asNamespace("evolveTrial"))
            cat(if (ok) "LIBCHECK: PASS\n" else "LIBCHECK: FAIL\n"); quit(status = if (ok) 0 else 1)';;
  smoke)  newtag; idle; slurmcfg; C=$(pm RECAL_SMOKE_CPUS); M=$(pm RECAL_SMOKE_TIME_MIN); admit "$(stagev_worst 1 "$C" "$M")"
          sub smoke --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$RECAL/logs/smoke_%j.log" "$RECAL/cluster/recal.sbatch" smoke 1 "$TAG";;
  smokecheck) [ -n "$TAG" ] || exit 2; idle
          R "$RECAL/R/recal_select_readout.R" --phase smokecheck --search "$RECAL/out/$TAG/smoke_1" --out "$RECAL/out/$TAG/readout" \
            && { echo "SMOKE PASS $(date -Is) tag $TAG" > "$RECAL/out/SMOKE-PASS.txt"; cat "$RECAL/out/SMOKE-PASS.txt"; };;
  search) newtag; [ -f "$RECAL/out/SMOKE-PASS.txt" ] || { echo "smoke not PASS" >&2; exit 2; }
          idle; slurmcfg; N=$(pm RECAL_SEARCH_TASKS); C=$(pm RECAL_SEARCH_CPUS); M=$(pm RECAL_SEARCH_TIME_MIN)
          admit "$(stagev_worst "$N" "$C" "$M")"
          for t in $(seq 1 "$N"); do
            sub search --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$RECAL/logs/search_${t}_%j.log" "$RECAL/cluster/recal.sbatch" search "$t" "$TAG" >/dev/null
          done; echo "submitted search x $N under tag $TAG";;
  select) [ -n "$TAG" ] || exit 2; idle
          R "$RECAL/R/recal_select_readout.R" --phase select --search "$RECAL/out/$TAG" --out "$RECAL/out/select_$TAG";;
  certify) newtag; [ -n "$ST" ] || exit 2; SEL=$RECAL/out/select_$ST; CF=$SEL/cert_design.csv
          [ -f "$CF" ] && [ "$(md5sum < "$CF" | cut -c1-32)" = "$(cut -d' ' -f1 "$SEL/cert_design.md5")" ] \
            || { echo "no frozen selection for $ST (or md5 mismatch)" >&2; exit 2; }
          N=$(( ($(wc -l < "$CF") - 1) / 5 )); C=$(pm RECAL_CERT_CPUS); M=$(pm RECAL_CERT_TIME_MIN)
          idle; slurmcfg; admit "$(stagev_worst "$N" "$C" "$M")"
          for t in $(seq 1 "$N"); do
            sub certify --time="$(stagev_tstr "$M")" --cpus-per-task="$C" -o "$RECAL/logs/certify_${t}_%j.log" "$RECAL/cluster/recal.sbatch" certify "$t" "$TAG" "$ST" >/dev/null
          done; echo "submitted certify x $N under tag $TAG";;
  readout) [ -n "$TAG" ] && [ -n "$ST" ] || exit 2; idle; echo "spent $(spent) core-h of $(stagev_cap)"
          R "$RECAL/R/recal_select_readout.R" --phase readout --cert "$RECAL/out/$TAG" --select "$RECAL/out/select_$ST" --out "$RECAL/out/readout_$TAG";;
  spent)  echo "spent $(spent) core-h of $(stagev_cap)";;
  *) echo "unknown step" >&2; exit 2;;
esac
