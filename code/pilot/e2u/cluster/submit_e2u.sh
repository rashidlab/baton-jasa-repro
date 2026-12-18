#!/bin/bash
# submit_e2u.sh -- the only the shared university cluster submission path of E2u (login node). PI ruling 2026-10-24; freeze pilot/e2u/E2U_FREEZE.md.
# Adapted from pilot/e2c/cluster/submit_e2c.sh (same budget library, ledger discipline, preflight and admission arithmetic).
#   libcheck            (no job) the E2u library = E2c's (E2 library except evolveTrial 7565a17 + M4), BATON 0.4.0 -> out/LIBCHECK-PASS.txt
#   preflight [prod]    (no job) every guard of a submission; prints PREFLIGHT PASS or the reasons (exit 2)
#   print               (no job) every production job: name, CPUs, --time, dependency, driver args with placeholders resolved
#   dryrun              (no job) unit and tranche worst cases from the freeze, and whether tranches fit the cap in sequence
#   smoke <tag>         6 non-production jobs (3 searches + 3 certifications, 4 CPUs, R 300/1,000, test seeds) under scratch/smoke_<tag>
#   smokecheck <tag>    (no job) tests/e2u_smoke_check.R on the smoke -> out/SMOKE-PASS.txt (records the core harness sha256 and
#                       the freeze-lines sha256; production refuses a different harness or freeze apart from the status line)
#   admitcheck <m> <s>  (no job) exit 0 iff unit (method m, seed s) is admissible now (prints the arithmetic); exit 1 if not
#   unit <m> <s>        1 search (16 CPUs) + 1 dependent certification (19 CPUs, afterok) of method m, seed s, if admitted
#   committed | spent | status
#   devadmitcheck|devunit <m> <s>  protocol deviation D1 (PI ruling 2026-10-25, freeze Section 8): the one rerun unit named
#                       by E2U_DEVIATION_RERUN_UNIT, ledger label E2U_DEVIATION_LEDGER_LABEL, search limit
#                       E2U_DEVIATION_SEARCH_TIME_MIN, cap E2U_DEVIATION_CAP_CORE_H; preflight dev; old run archived first
#   devcertcheck|devcert <m> <s>  protocol deviation D2 (PI ruling 2026-10-25, freeze Section 9): certification only of the
#                       D1 unit, label E2U_DEVIATION_CERT_LABEL, limit E2U_DEVIATION_CERT_TIME_MIN, D1 cap; killed
#                       certification archived and the run directory cut back to its search rows first
# Admission unit = one run (E2U_ADMISSION_UNIT: run): measured spend + remaining worst case of every unfinished ledger job +
# the unit's worst case <= cap - margin. A unit refused once no E2u job is running is REFUSED BY THE CAP, never a raised cap.
set -euo pipefail
HERE=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
. "$HERE/e2u_env.sh"
e2u_budget_lib || exit 2
step=${1:?libcheck|preflight|print|dryrun|smoke|smokecheck|admitcheck|unit|committed|spent|status}; ARG=${2:-}; ARG2=${3:-}
for x in "$ARG" "$ARG2"; do [ -z "$x" ] || [[ "$x" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad argument" >&2; exit 2; }; done
pm() { stagev_param "$1" || exit 2; }
fz() { e2u_fz "$1" || exit 2; }
fzc() { e2u_fz "$1" "$PILOT_E2C_FREEZE" || exit 2; }
RES=$LL_RESULTS; STATE=$RES/production; JOBF=$LL_PILOT/e2u/cluster/job_e2u.sbatch
mkdir -p "$E2U_OUT" "$RES/jobs" "$STATE"
MK=$E2U_OUT/SUBMIT-UNRECONCILED.txt
[ ! -e "$MK" ] || { echo "refused: $MK exists (reconcile e2u jobs with the ledger by hand, then remove it)" >&2; exit 2; }
SEEDS="1001 1002 1003 1004 1005"
METHODS="pso ga sa"
UP() { echo "$1" | tr a-z A-Z; }
cfg_of() { fz "E2U_CONFIG_$(UP "$1")"; }
search_args() { local m=$1 s=$2
  echo "phase=search_select method=$m problem=P-B seed=$s run_id=PBU-$m-$s workers=16 n_evals=@NMB@ cert=none config_id=$(cfg_of "$m") tuning_offset=@OB_$m@"; }
cert_args() { echo "phase=certify run_id=PBU-$1-$2 workers=19 cert_policy=all"; }
unit_worst() { local m=$1 ls lc
  ls=$(pm "E2U_SEARCH_TIME_MIN_$(UP "$m")"); lc=$(pm "E2U_CERT_TIME_MIN_$(UP "$m")")
  awk -v a="$(stagev_worst 1 16 "$ls")" -v b="$(stagev_worst 1 19 "$lc")" 'BEGIN {printf "%.3f\n", a + b}'; }

modules() { ll_modules >/dev/null 2>&1 || ll_modules; }
RS() { modules; env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null \
  R_LIBS="$LL_FROZEN:$LL_COMP" R_LIBS_USER="$LL_FROZEN" PILOT_ROOT="$LL_PILOT" Rscript "$@"; }

# Jobs named e2u* that the ledger does not hold (an sbatch that hung after slurmctld accepted it): fail closed.
unrecorded() { local q ids; q=$(timeout -k 2 20 squeue -u "$USER" -h -t all -o "%F %j" 2>/dev/null) || { echo "squeue failed"; return 0; }
  ids=$(echo "$q" | awk '$2 ~ /^e2u/ {print $1}' | sort -u)
  for j in $ids; do awk -F'\t' -v j="$j" '$1 == j {f = 1} END {exit !f}' "$STAGEV_LEDGER" 2>/dev/null || echo "unrecorded e2u job $j"; done; }

slurmcfg_bad() { local c kw ot; c=$(timeout -k 2 20 scontrol show config 2>/dev/null) || { echo "scontrol failed"; return; }
  kw=$(echo "$c" | awk '$1 == "KillWait" {print $3}'); ot=$(echo "$c" | awk '$1 == "OverTimeLimit" {print $3}')
  [[ "$kw" =~ ^[0-9]+$ ]] && [ "$kw" -le "$(pm STAGEV_KILLWAIT_MAX_S)" ] || echo "KillWait '$kw' > freeze"
  [ "$ot" = 0 ] || echo "OverTimeLimit '$ot' != 0"; }

jget() { python3 -c 'import json,sys
d=json.load(open(sys.argv[1]))
for k in sys.argv[2].split("."): d=d[k]
print(d)' "$1" "$2"; }

# Deviation D1 identities: e2u_core_sha without submit_e2u.sh, e2u_fzlines_sha without the E2U_DEVIATION_ lines.
dev_core_sha() { grep -v '^#' "$LL_HARNESS/HARNESS_MANIFEST" | grep -v -e ' pilot/e2u/E2U_FREEZE.md$' -e ' docs/reviews/jasa_round1/rev2-now/E2U_AUTHORIZATION.md$' \
  -e ' pilot/e2u/cluster/submit_e2u.sh$' | sha256sum | cut -c1-64; }
dev_fzlines_sha() { grep -E '^(E2U|STAGEV)_[A-Z0-9_]+: ' "$PILOT_E2U_FREEZE" | grep -v -e '^E2U_FREEZE_STATUS:' -e '^E2U_DEVIATION_' | sha256sum | cut -c1-64; }

preflight() { local bad="" f want got h prod=${1:-}
  (cd "$LL_HARNESS" && grep -v '^#' HARNESS_MANIFEST | sha256sum -c --quiet >/dev/null 2>&1) || bad="$bad harness manifest does not verify;"
  [ "$(md5sum < "$PILOT_E2C_FREEZE" | cut -c1-32)" = "$(fz E2U_E2C_FREEZE_MD5)" ] || bad="$bad staged E2c freeze md5 != E2U_E2C_FREEZE_MD5;"
  [ "$(git -C "$LL_F0" rev-parse HEAD 2>/dev/null)" = "$F0_SHA" ] || bad="$bad f0 HEAD != $F0_SHA;"
  [ "$(git -C "$LL_F0" status --porcelain --untracked-files=no | wc -l)" -eq 0 ] || bad="$bad f0 dirty;"
  [ "$F0_SHA" = "$(fzc E2C_F0_SHA)" ] || bad="$bad F0 != E2c freeze;"
  [ "$(readlink -f "$LL_FROZEN")" = "$(readlink -f "$(fzc E2C_LIB)")" ] || bad="$bad library $LL_FROZEN != E2c freeze E2C_LIB;"
  [ -s "$E2U_OUT/LIBCHECK-PASS.txt" ] || bad="$bad libcheck not PASS;"
  [ "$(md5sum < "$PILOT_E2C_P6R" | cut -c1-32)" = "$(fzc E2C_P6R_PROTOCOL_MD5)" ] || bad="$bad p6r_protocol.R md5;"
  [ "$(md5sum < "$PILOT_E2C_M4S" | cut -c1-32)" = "$(fzc E2C_M4_SWITCH_MD5)" ] || bad="$bad verify_m4_switch.R md5;"
  [ "$(fz E2U_ADMISSION_UNIT)" = run ] || bad="$bad E2U_ADMISSION_UNIT != run;"
  for f in B_match_PB.json:B_MATCH_PB tuning_choice_ext.json:TUNING_CHOICE_EXT tuning_offsets_B.json:TUNING_OFFSETS_B; do
    want=$(fz "E2U_INPUT_SHA256_${f#*:}"); got=$(sha256sum "$STATE/${f%%:*}" 2>/dev/null | cut -d' ' -f1)
    [ "$got" = "$want" ] || bad="$bad input ${f%%:*} sha256 ${got:-absent} != freeze;"; done
  if [ -s "$STATE/tuning_choice_ext.json" ]; then
    [ "$(jget "$STATE/tuning_choice_ext.json" methods.ga.chosen)" = "$(fz E2U_CONFIG_GA)" ] || bad="$bad GA choice != E2U_CONFIG_GA;"
    [ "$(jget "$STATE/tuning_choice_ext.json" methods.sa.chosen)" = "$(fz E2U_CONFIG_SA)" ] || bad="$bad SA choice != E2U_CONFIG_SA;"
  fi
  [ -s "$STATE/B_match_PB.json" ] && { [ "$(jget "$STATE/B_match_PB.json" n_match)" = "$(fz E2U_N_MATCH_B)" ] || bad="$bad n_match_B != E2U_N_MATCH_B;"; }
  h=$(slurmcfg_bad); [ -z "$h" ] || bad="$bad $h;"
  h=$(unrecorded); [ -z "$h" ] || bad="$bad $(echo $h);"
  if [ "$prod" = prod ] || [ "$prod" = dev ]; then
    [ "$(fz E2U_FREEZE_STATUS)" = FROZEN ] || bad="$bad E2U_FREEZE_STATUS is not FROZEN;"
    grep -qxF "$E2U_AUTH_LINE" "$E2U_AUTH" 2>/dev/null || bad="$bad authorization line absent from $E2U_AUTH;"
    [ -s "$E2U_OUT/SMOKE-PASS.txt" ] || bad="$bad smoke not PASS;"
  fi
  if [ "$prod" = prod ]; then
    grep -q "harness_core_sha256 $(e2u_core_sha)" "$E2U_OUT/SMOKE-PASS.txt" 2>/dev/null || bad="$bad harness differs from the smoke-tested harness;"
    grep -q "freeze_lines_sha256 $(e2u_fzlines_sha)" "$E2U_OUT/SMOKE-PASS.txt" 2>/dev/null || bad="$bad freeze lines differ from the smoke-tested freeze;"
  elif [ "$prod" = dev ]; then   # deviation D1 (freeze Section 8): same identity, submit_e2u.sh and the E2U_DEVIATION_ lines excepted
    [ "$(dev_core_sha)" = "$(fz E2U_DEVIATION_CORE_SHA256)" ] || bad="$bad harness (without submit_e2u.sh) != E2U_DEVIATION_CORE_SHA256;"
    grep -q "freeze_lines_sha256 $(dev_fzlines_sha)" "$E2U_OUT/SMOKE-PASS.txt" 2>/dev/null || bad="$bad frozen lines (without E2U_DEVIATION_) differ from the smoke-tested freeze;"
  fi
  echo "$bad"; }

# committed = measured spend + remaining worst case of unfinished ledger jobs (CPUs x (limit - elapsed) + KillWait).
committed() { local s ids q rem kw
  s=$(stagev_spent) || return 2
  ids=$(stagev_ids) || return 2; kw=$(pm STAGEV_KILLWAIT_MAX_S); rem=0.000
  if [ -n "$ids" ]; then
    q=$(timeout -k 2 20 sacct -j "$(echo "$ids" | sort -u | paste -sd,)" -X -n -P -o JobID,State,AllocCPUS,ReqCPUS,TimelimitRaw,ElapsedRaw 2>/dev/null) || { echo "sacct failed" >&2; return 2; }
    rem=$(echo "$q" | awk -F'|' -v kw="$kw" 'NF >= 6 && $2 !~ /^(COMPLETED|FAILED|CANCELLED|TIMEOUT|OUT_OF_MEMORY|NODE_FAIL|PREEMPTED|BOOT_FAIL|DEADLINE|REQUEUED)/ {
        c = ($3 > 0) ? $3 : $4; if ($5 !~ /^[0-9]+$/ || c !~ /^[0-9]+$/) bad = 1; r = $5 * 60 - $6; if (r < 0) r = 0; t += c * (r + kw)}
        END {if (bad) exit 1; printf "%.3f", t / 3600}') || { echo "unparseable sacct line (fail closed)" >&2; return 2; }
  fi
  awk -v s="$s" -v r="$rem" 'BEGIN {printf "%.3f %.3f %.3f\n", s + r, s, r}'; }

admit() { local W=$1 c cap=${2:-} m tot s r   # optional 2nd argument: the deviation D1 cap (devadmitcheck/devunit only)
  c=$(committed) || exit 2; read -r tot s r <<< "$c"; [ -n "$cap" ] || { cap=$(stagev_cap) || exit 2; }; m=$(pm STAGEV_ADMIT_MARGIN_CORE_H)
  if awk -v t="$tot" -v w="$W" -v c="$cap" -v m="$m" 'BEGIN {exit !(t + w <= c - m)}'; then
    echo "budget OK: spent $s + remaining worst case $r + unit worst case $W = $(awk -v t="$tot" -v w="$W" 'BEGIN{printf "%.3f", t + w}') <= cap $cap - margin $m"; return 0
  fi
  echo "budget REFUSED: spent $s + remaining worst case $r + unit worst case $W = $(awk -v t="$tot" -v w="$W" 'BEGIN{printf "%.3f", t + w}') > cap $cap - margin $m"; return 1; }

sub() { local label=$1 t j; shift; t=$(pm STAGEV_SBATCH_TIMEOUT_S)
  printf '%s %s pending sbatch (label %s)\n' "$(date -Is)" "$$" "$label" > "$MK" || exit 2
  j=$(timeout -k 2 "$t" sbatch --parsable --no-requeue "$@") || { echo "sbatch ($label) failed or timed out; $MK left in place" >&2; exit 2; }
  j=${j%%;*}; [[ "$j" =~ ^[0-9]+$ ]] || { echo "sbatch returned '$j'; $MK left in place" >&2; exit 2; }
  printf '%s\t%s\t%s\n' "$j" "$label" "$(date -Is)" >> "$STAGEV_LEDGER" || { timeout -k 2 20 scancel "$j"; echo "ledger write failed: $j cancelled; $MK left" >&2; exit 2; }
  rm -f -- "$MK"; echo "$j"; }

tstr() { stagev_tstr "$1" || exit 2; }
resolve_print() { local a=$1 nb; nb=$(jget "$STATE/B_match_PB.json" n_match)
  a=${a//@NMB@/$nb}; for m in cbo pso ga sa; do a=${a//@OB_$m@/$(jget "$STATE/tuning_offsets_B.json" $m)}; done; printf '%s' "$a"; }
valid_unit() { case "$1" in pso|ga|sa) ;; *) echo "unknown method $1" >&2; exit 2;; esac
  case " $SEEDS " in *" $2 "*) ;; *) echo "seed $2 not in $SEEDS" >&2; exit 2;; esac; }

case "$step" in
libcheck)
  F=$PILOT_LL_LIBROOT/R_libs_frozen; L=$LL_FROZEN; out=$E2U_OUT/libcheck_$(date +%Y%m%dT%H%M%S).txt; ok=1
  { echo "libcheck $(date -Is): E2u $L vs E2 $F"
    a=$(ls "$L" | sort); b=$(ls "$F" | sort)
    if [ "$a" = "$b" ]; then echo "package sets equal ($(echo "$a" | wc -l) packages)"; else echo "PACKAGE SETS DIFFER"; diff <(echo "$a") <(echo "$b") | head; fi
    for p in $a; do [ "$p" = evolveTrial ] && continue
      x=$(cd "$L/$p" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 md5sum | md5sum | cut -c1-32)
      y=$(cd "$F/$p" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 md5sum | md5sum | cut -c1-32)
      [ "$x" = "$y" ] || echo "DIFFERS: $p"; done
    echo "evolveTrial: $(grep -E '^(Version|P6RecertEvolveTrialSHA|VerifyM4PatchMD5|Built):' "$L/evolveTrial/DESCRIPTION" | tr '\n' ' ')"
  } > "$out" 2>&1
  grep -q '^package sets equal' "$out" || ok=0; grep -q '^DIFFERS\|^PACKAGE SETS DIFFER' "$out" && ok=0
  grep -q "P6RecertEvolveTrialSHA: $(fzc E2C_ET_SHA)" "$out" || ok=0; grep -q "VerifyM4PatchMD5: $(fzc E2C_M4_PATCH_MD5)" "$out" || ok=0
  RS -e 'L <- Sys.getenv("R_LIBS_USER"); loadNamespace("evolveTrial", lib.loc = L); f <- names(formals(evolveTrial:::run_simulation_pure))
    ok <- all(c("random_dropout", "looks_stop_at_final") %in% f) && as.character(packageVersion("BATON", lib.loc = L)) == "0.4.0" &&
      dirname(normalizePath(find.package("BATON"))) == normalizePath(L) && dirname(normalizePath(find.package("evolveTrial"))) == normalizePath(L) &&
      all(c("GA", "globpso") %in% rownames(installed.packages()))
    cat("formals random_dropout/looks_stop_at_final, BATON 0.4.0, both from the E2u library, GA/globpso resolvable:", ok, "\n"); quit(status = if (ok) 0 else 1)' >> "$out" 2>&1 || ok=0
  cat "$out"
  if [ $ok = 1 ]; then echo "LIBCHECK PASS $(date -Is) $out" > "$E2U_OUT/LIBCHECK-PASS.txt"; echo "LIBCHECK: PASS"; else echo "LIBCHECK: FAIL"; exit 1; fi;;
preflight)
  b=$(preflight "$ARG"); if [ -z "$b" ]; then echo "PREFLIGHT PASS"; else echo "PREFLIGHT FAIL:$b"; exit 2; fi;;
print)
  tot=0; for m in $(fz E2U_RUN_ORDER | tr ',' ' '); do
    ls=$(pm "E2U_SEARCH_TIME_MIN_$(UP "$m")"); lc=$(pm "E2U_CERT_TIME_MIN_$(UP "$m")"); W=$(unit_worst "$m")
    echo "METHOD $m: search --time $(tstr "$ls") x16 CPUs, certification --time $(tstr "$lc") x19 CPUs; unit worst case $W core-h"
    for s in $SEEDS; do
      printf 'e2u_PBU-%s-%s\trun PBU-%s-%s pair %d %s 16\t%s\n' "$m" "$s" "$m" "$s" "$((s - 1000))" "$m" "$(resolve_print "$(search_args "$m" "$s")")"
      printf 'e2u_CERT-PBU-%s-%s\trun CERT-PBU-%s-%s pair %d cert 19 (afterok search)\t%s\n' "$m" "$s" "$m" "$s" "$((s - 1000))" "$(cert_args "$m" "$s")"
      tot=$(awk -v a="$tot" -v b="$W" 'BEGIN{printf "%.3f", a + b}'); done; done
  echo "sum of unit worst cases $tot core-h (cap $(stagev_cap)); admission per unit; binding $(echo "${E2U_BIND[*]}")";;
dryrun)
  cap=$(stagev_cap); mg=$(pm STAGEV_ADMIT_MARGIN_CORE_H)
  for m in $METHODS; do W=$(unit_worst "$m"); T=$(awk -v w="$W" 'BEGIN{printf "%.3f", 5 * w}')
    echo "$m: unit worst case $W core-h; tranche (5 units) $T core-h; tranche alone fits cap - margin: $(awk -v t="$T" -v c="$cap" -v m="$mg" 'BEGIN{print (t <= c - m) ? "yes" : "NO"}')"; done
  echo "measured-cost projection: Rscript pilot/e2u/cluster/e2u_admission_dryrun.R (local, reads the E2c readout)";;
smoke)
  [ -n "$ARG" ] || exit 2; b=$(preflight); [ -z "$b" ] || { echo "REFUSED:$b" >&2; exit 2; }
  SR=$LL_SCRATCH/smoke_$ARG; [ ! -e "$SR" ] || { echo "refused: $SR exists" >&2; exit 2; }
  C=$(pm E2U_SMOKE_CPUS); TS=$(pm E2U_SMOKE_SEARCH_TIME_MIN); TC=$(pm E2U_SMOKE_CERT_TIME_MIN)
  W=$(awk -v a="$(stagev_worst 3 "$C" "$TS")" -v c="$(stagev_worst 3 "$C" "$TC")" 'BEGIN{printf "%.3f", a + c}')
  admit "$W" || exit 1
  mkdir -p "$SR/jobs" "$SR/production"; cp -p "$STATE"/B_match_PB.json "$STATE"/tuning_choice_ext.json "$STATE"/tuning_offsets_B.json "$SR/production/"
  EXP="$E2U_EXP_BASE,LL_RES=$SR,LL_DRY=0,LL_PROD=0,PILOT_E2C_TEST_R=1"
  sm() { local rid=$1 t=$2 dep=$3; shift 3; local d=(); [ -n "$dep" ] && d=(--dependency=afterok:$dep --kill-on-invalid-dep=yes)
    sub smoke --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2u_smk_$rid" --cpus-per-task="$C" --ntasks=1 --nodes=1 --mem=24G \
      --time="$(tstr "$t")" --signal=B:USR1@120 "${E2U_BIND[@]}" "${d[@]}" --output="$SR/jobs/slurm_%j_$rid.out" --export="$EXP" \
      "$JOBF" smoke "$rid" diag NA smoke "$C" $(resolve_print "$*"); }   # kind smoke does not resolve placeholders: done here
  # Three searches submitted together (item 10: concurrent jobs, free-port check), each with its dependent certification.
  jp=$(sm S-pso-6621 "$TS" "" bin/run_pilot_run.R method=pso problem=P-B seed=6621 run_id=S-pso-6621 workers=$C n_evals=12 config_id=$(cfg_of pso) cert=none tuning_offset=@OB_pso@)
  jg=$(sm S-ga-6622 "$TS" "" bin/run_pilot_run.R method=ga problem=P-B seed=6622 run_id=S-ga-6622 workers=$C n_evals=12 config_id=$(cfg_of ga) cert=none tuning_offset=@OB_ga@)
  js=$(sm S-sa-6623 "$TS" "" bin/run_pilot_run.R method=sa problem=P-B seed=6623 run_id=S-sa-6623 workers=$C n_evals=12 config_id=$(cfg_of sa) cert=none tuning_offset=@OB_sa@)
  k1=$(sm CERT-S-pso-6621 "$TC" "$jp" bin/run_pilot_run.R phase=certify run_id=S-pso-6621 workers=$C cert_policy=all cert_seeds_test=6901:6910)
  k2=$(sm CERT-S-ga-6622 "$TC" "$jg" bin/run_pilot_run.R phase=certify run_id=S-ga-6622 workers=$C cert_policy=all cert_seeds_test=6901:6910)
  k3=$(sm CERT-S-sa-6623 "$TC" "$js" bin/run_pilot_run.R phase=certify run_id=S-sa-6623 workers=$C cert_policy=all cert_seeds_test=6901:6910)
  echo "smoke $ARG: pso $jp ga $jg sa $js cert-pso $k1 cert-ga $k2 cert-sa $k3; root $SR; worst case $W core-h";;
smokecheck)
  [ -n "$ARG" ] || exit 2; SR=$LL_SCRATCH/smoke_$ARG; a=$(stagev_active) || { echo "refused: ledger jobs still active: $a" >&2; exit 2; }
  RS "$LL_PILOT/e2u/tests/e2u_smoke_check.R" "$SR" "$PILOT_E2C_FREEZE" "$PILOT_E2U_FREEZE" "$LL_HARNESS/docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24" \
    && { echo "SMOKE PASS $(date -Is) tag $ARG root $SR harness_core_sha256 $(e2u_core_sha) freeze_lines_sha256 $(e2u_fzlines_sha)" > "$E2U_OUT/SMOKE-PASS.txt"
         cat "$E2U_OUT/SMOKE-PASS.txt"; };;
admitcheck|unit)
  m=$ARG; s=$ARG2; valid_unit "$m" "$s"
  b=$(preflight prod); [ -z "$b" ] || { echo "REFUSED:$b" >&2; exit 2; }
  grep -qP "\tunit_${m}_${s}\t" "$STAGEV_LEDGER" 2>/dev/null && { echo "refused: unit $m $s already submitted" >&2; exit 2; }
  [ -e "$RES/PBU-$m-$s" ] && { echo "refused: $RES/PBU-$m-$s exists" >&2; exit 2; }
  W=$(unit_worst "$m"); echo "$(date -Is) $step $m $s: $(admit "$W" || true)" >> "$E2U_OUT/admission.log"
  admit "$W" || exit 1
  [ "$step" = admitcheck ] && exit 0
  ls=$(pm "E2U_SEARCH_TIME_MIN_$(UP "$m")"); lc=$(pm "E2U_CERT_TIME_MIN_$(UP "$m")"); k=$((s - 1000))
  EXP="$E2U_EXP_BASE,LL_RES=$RES,LL_DRY=0,LL_PROD=1"
  j=$(sub "unit_${m}_${s}" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2u_PBU-$m-$s" --cpus-per-task=16 --ntasks=1 --nodes=1 --mem=48G \
      --time="$(tstr "$ls")" --signal=B:USR1@120 "${E2U_BIND[@]}" --output="$RES/jobs/slurm_%j_PBU-$m-$s.out" --export="$EXP" \
      "$JOBF" run "PBU-$m-$s" pair "$k" "$m" 16 $(search_args "$m" "$s"))
  c=$(sub "unit_${m}_${s}" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2u_CERT-PBU-$m-$s" --cpus-per-task=19 --ntasks=1 --nodes=1 --mem=48G \
      --time="$(tstr "$lc")" --signal=B:USR1@120 "${E2U_BIND[@]}" --dependency="afterok:$j" --kill-on-invalid-dep=yes \
      --output="$RES/jobs/slurm_%j_CERT-PBU-$m-$s.out" --export="$EXP" "$JOBF" run "CERT-PBU-$m-$s" pair "$k" cert 19 $(cert_args "$m" "$s"))
  echo "PBU-$m-$s search $j (--time $(tstr "$ls")) certification $c (--time $(tstr "$lc"), afterok $j)"
  echo "$(date -Is) unit $m $s submitted (2 jobs: $j $c)" | tee -a "$E2U_OUT/admission.log";;
devadmitcheck|devunit)   # protocol deviation D1 (PI ruling 2026-10-25; freeze Section 8): rerun of one killed unit
  m=$ARG; s=$ARG2; valid_unit "$m" "$s"
  [ "$m-$s" = "$(fz E2U_DEVIATION_RERUN_UNIT)" ] || { echo "refused: $m $s is not E2U_DEVIATION_RERUN_UNIT" >&2; exit 2; }
  L=$(fz E2U_DEVIATION_LEDGER_LABEL); [ "$L" = "unit_${m}_${s}r" ] || { echo "refused: E2U_DEVIATION_LEDGER_LABEL $L != unit_${m}_${s}r" >&2; exit 2; }
  A=$RES/$(fz E2U_DEVIATION_ARCHIVE); dcap=$(pm E2U_DEVIATION_CAP_CORE_H); ls=$(pm E2U_DEVIATION_SEARCH_TIME_MIN)
  [[ "$ls" =~ ^[0-9]+$ ]] || { echo "E2U_DEVIATION_SEARCH_TIME_MIN '$ls' is not whole minutes" >&2; exit 2; }
  b=$(preflight dev); [ -z "$b" ] || { echo "REFUSED:$b" >&2; exit 2; }
  grep -qP "\tunit_${m}_${s}\t" "$STAGEV_LEDGER" 2>/dev/null || { echo "refused: original unit_${m}_${s} not in the ledger (not a rerun)" >&2; exit 2; }
  grep -qP "\t${L}\t" "$STAGEV_LEDGER" 2>/dev/null && { echo "refused: $L already submitted" >&2; exit 2; }
  [ -e "$RES/PBU-$m-$s" ] && { echo "refused: $RES/PBU-$m-$s exists (archive it first, freeze Section 8)" >&2; exit 2; }
  for r in PBU-$m-$s CERT-PBU-$m-$s; do [ ! -e "$STATE/records/$r.csv" ] || { echo "refused: record $STATE/records/$r.csv exists (archive it first)" >&2; exit 2; }; done
  [ -s "$A/PBU-$m-$s/sim_ledger.csv" ] && [ -s "$A/records/PBU-$m-$s.csv" ] || { echo "refused: archived killed run absent under $A" >&2; exit 2; }
  lc=$(pm "E2U_CERT_TIME_MIN_$(UP "$m")"); k=$((s - 1000))
  W=$(awk -v a="$(stagev_worst 1 16 "$ls")" -v b="$(stagev_worst 1 19 "$lc")" 'BEGIN {printf "%.3f\n", a + b}')
  echo "$(date -Is) $step $m $s (deviation D1, label $L): $(admit "$W" "$dcap" || true)" >> "$E2U_OUT/admission.log"
  admit "$W" "$dcap" || exit 1
  [ "$step" = devadmitcheck ] && exit 0
  EXP="$E2U_EXP_BASE,LL_RES=$RES,LL_DRY=0,LL_PROD=1"
  j=$(sub "$L" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2u_PBU-$m-$s" --cpus-per-task=16 --ntasks=1 --nodes=1 --mem=48G \
      --time="$(tstr "$ls")" --signal=B:USR1@120 "${E2U_BIND[@]}" --output="$RES/jobs/slurm_%j_PBU-$m-$s.out" --export="$EXP" \
      "$JOBF" run "PBU-$m-$s" pair "$k" "$m" 16 $(search_args "$m" "$s"))
  c=$(sub "$L" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2u_CERT-PBU-$m-$s" --cpus-per-task=19 --ntasks=1 --nodes=1 --mem=48G \
      --time="$(tstr "$lc")" --signal=B:USR1@120 "${E2U_BIND[@]}" --dependency="afterok:$j" --kill-on-invalid-dep=yes \
      --output="$RES/jobs/slurm_%j_CERT-PBU-$m-$s.out" --export="$EXP" "$JOBF" run "CERT-PBU-$m-$s" pair "$k" cert 19 $(cert_args "$m" "$s"))
  echo "PBU-$m-$s (deviation D1) search $j (--time $(tstr "$ls")) certification $c (--time $(tstr "$lc"), afterok $j)"
  echo "$(date -Is) devunit $m $s submitted as $L (deviation D1; 2 jobs: $j $c)" | tee -a "$E2U_OUT/admission.log";;
devcertcheck|devcert)   # protocol deviation D2 (PI ruling 2026-10-25; freeze Section 9): certification-only rerun of the D1 unit
  m=$ARG; s=$ARG2; valid_unit "$m" "$s"
  [ "$m-$s" = "$(fz E2U_DEVIATION_RERUN_UNIT)" ] || { echo "refused: $m $s is not E2U_DEVIATION_RERUN_UNIT" >&2; exit 2; }
  L=$(fz E2U_DEVIATION_CERT_LABEL); [ "$L" = "unit_${m}_${s}c" ] || { echo "refused: E2U_DEVIATION_CERT_LABEL $L != unit_${m}_${s}c" >&2; exit 2; }
  A=$RES/$(fz E2U_DEVIATION_CERT_ARCHIVE); dcap=$(pm E2U_DEVIATION_CAP_CORE_H); lc=$(pm E2U_DEVIATION_CERT_TIME_MIN)
  [[ "$lc" =~ ^[0-9]+$ ]] || { echo "E2U_DEVIATION_CERT_TIME_MIN '$lc' is not whole minutes" >&2; exit 2; }
  b=$(preflight dev); [ -z "$b" ] || { echo "REFUSED:$b" >&2; exit 2; }
  grep -qP "\t$(fz E2U_DEVIATION_LEDGER_LABEL)\t" "$STAGEV_LEDGER" 2>/dev/null || { echo "refused: D1 unit not in the ledger" >&2; exit 2; }
  grep -qP "\t${L}\t" "$STAGEV_LEDGER" 2>/dev/null && { echo "refused: $L already submitted" >&2; exit 2; }
  [ "$(awk -F, 'NR==2{print $9}' "$STATE/records/PBU-$m-$s.csv" 2>/dev/null)" = complete ] || { echo "refused: search record PBU-$m-$s is not complete" >&2; exit 2; }
  [ ! -e "$STATE/records/CERT-PBU-$m-$s.csv" ] || { echo "refused: record CERT-PBU-$m-$s exists (archive it first, freeze Section 9)" >&2; exit 2; }
  [ -s "$A/records/CERT-PBU-$m-$s.csv" ] || { echo "refused: archived killed certification absent under $A" >&2; exit 2; }
  D=$RES/PBU-$m-$s; ns=$(grep -c ',"search",' "$D/sim_ledger.csv" || true)
  [ "$ns" -gt 0 ] && ! grep -q ',"cert",' "$D/sim_ledger.csv" && [ "$(wc -l < "$D/sim_ledger.csv")" -eq $((ns + 1)) ] \
    && [ "$(wc -l < "$D/e2u_en_capture.csv")" -eq $((ns + 1)) ] || { echo "refused: $D is not cut back to its $ns search rows" >&2; exit 2; }
  k=$((s - 1000)); W=$(stagev_worst 1 19 "$lc")
  echo "$(date -Is) $step $m $s (deviation D2, label $L): $(admit "$W" "$dcap" || true)" >> "$E2U_OUT/admission.log"
  admit "$W" "$dcap" || exit 1
  [ "$step" = devcertcheck ] && exit 0
  EXP="$E2U_EXP_BASE,LL_RES=$RES,LL_DRY=0,LL_PROD=1"
  c=$(sub "$L" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2u_CERT-PBU-$m-$s" --cpus-per-task=19 --ntasks=1 --nodes=1 --mem=48G \
      --time="$(tstr "$lc")" --signal=B:USR1@120 "${E2U_BIND[@]}" \
      --output="$RES/jobs/slurm_%j_CERT-PBU-$m-$s.out" --export="$EXP" "$JOBF" run "CERT-PBU-$m-$s" pair "$k" cert 19 $(cert_args "$m" "$s"))
  echo "CERT-PBU-$m-$s (deviation D2) certification $c (--time $(tstr "$lc"))"
  echo "$(date -Is) devcert $m $s submitted as $L (deviation D2; 1 job: $c)" | tee -a "$E2U_OUT/admission.log";;
committed) c=$(committed) || exit 2; echo "committed spent+remaining: $c (cap $(stagev_cap))";;
spent) echo "spent $(stagev_spent || echo FAIL) core-h of $(stagev_cap)";;
status)
  ids=$(stagev_ids) || exit 2; [ -n "$ids" ] || { echo "no E2u job yet"; exit 0; }
  timeout -k 2 20 sacct -j "$(echo "$ids" | sort -u | paste -sd,)" -X -n -P -o JobID,JobName%40,State,Elapsed,Timelimit,AllocCPUS | sort -t'|' -k1,1n
  a=$(stagev_active || true); echo "active: $(echo "$a" | grep -c . || true)";;
*) echo "unknown step" >&2; exit 2;;
esac
