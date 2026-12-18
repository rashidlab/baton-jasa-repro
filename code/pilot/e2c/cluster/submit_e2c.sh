#!/bin/bash
# submit_e2c.sh -- the only the shared university cluster submission path of E2c (login node). PI ruling 2026-10-23b; freeze pilot/e2c/E2C_FREEZE.md.
#   libcheck            (no job) E2c library = E2 library except evolveTrial (7565a17 + M4), BATON 0.4.0 -> out/LIBCHECK-PASS.txt
#   preflight [prod]    (no job) every guard of a submission; prints PREFLIGHT PASS or the reasons (exit 2)
#   print               (no job) every production job: name, CPUs, --time, dependency, driver args with E2 placeholders resolved
#   smoke <tag>         7 non-production jobs (4 CPUs, R 300/500/1,000, test seeds) under scratch/smoke_<tag>
#   smokecheck <tag>    (no job) tests/e2c_smoke_check.R + the E2c analysis on the smoke -> out/SMOKE-PASS.txt (records the
#                       harness manifest sha256; production refuses a different harness)
#   admitcheck <m>      (no job) exit 0 iff tranche <m> is admissible now (prints the arithmetic); exit 1 if not
#   tranche <m>         5 searches (16 CPUs) + 5 dependent certifications (19 CPUs, afterok) of method m, if admitted
#   committed | spent | status
# Budget: the pinned Stage V library (md5-checked) with this program's freeze and ledger. Admission of a tranche:
# measured spend + remaining worst case of every unfinished ledger job + the tranche's worst case <= cap - margin.
set -euo pipefail
HERE=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
. "$HERE/e2c_env.sh"
e2c_budget_lib || exit 2
step=${1:?libcheck|preflight|print|smoke|smokecheck|admitcheck|tranche|committed|spent|status}; ARG=${2:-}
[ -z "$ARG" ] || [[ "$ARG" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad argument" >&2; exit 2; }
pm() { stagev_param "$1" || exit 2; }
fz() { e2c_fz "$1" || exit 2; }
RES=$LL_RESULTS; STATE=$RES/production; JOBF=$LL_PILOT/cluster/job.sbatch
mkdir -p "$E2C_OUT" "$RES/jobs" "$STATE"
MK=$E2C_OUT/SUBMIT-UNRECONCILED.txt
[ ! -e "$MK" ] || { echo "refused: $MK exists (reconcile e2c jobs with the ledger by hand, then remove it)" >&2; exit 2; }
SEEDS="1001 1002 1003 1004 1005"
UP() { echo "$1" | tr a-z A-Z; }
cfg_of() { case $1 in cbo) echo cbo-5;; pso) echo pso-8;; ga) echo @GA@;; sa) echo @SA@;; esac; }
search_args() { local m=$1 s=$2
  if [ "$m" = baton ]; then echo "phase=search_select method=baton problem=P-B seed=$s run_id=PB-baton-$s workers=16 cert=none"
  else echo "phase=search_select method=$m problem=P-B seed=$s run_id=PB-$m-$s workers=16 n_evals=@NMB@ cert=none config_id=$(cfg_of "$m") tuning_offset=@OB_$m@"; fi; }
cert_args() { echo "phase=certify run_id=PB-$1-$2 workers=19 cert_policy=all"; }
tranche_worst() { local m=$1 ls lc
  ls=$(pm "E2C_SEARCH_TIME_MIN_$(UP "$m")"); lc=$(pm "E2C_CERT_TIME_MIN_$(UP "$m")")
  awk -v a="$(stagev_worst 5 16 "$ls")" -v b="$(stagev_worst 5 19 "$lc")" 'BEGIN {printf "%.3f\n", a + b}'; }

modules() { ll_modules >/dev/null 2>&1 || ll_modules; }
RS() { modules; env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null \
  R_LIBS="$LL_FROZEN:$LL_COMP" R_LIBS_USER="$LL_FROZEN" PILOT_ROOT="$LL_PILOT" Rscript "$@"; }

# Jobs named e2c* that the ledger does not hold (an sbatch that hung after slurmctld accepted it): fail closed.
unrecorded() { local q ids; q=$(timeout -k 2 20 squeue -u "$USER" -h -t all -o "%F %j" 2>/dev/null) || { echo "squeue failed"; return 0; }
  ids=$(echo "$q" | awk '$2 ~ /^e2c/ {print $1}' | sort -u)
  for j in $ids; do awk -F'\t' -v j="$j" '$1 == j {f = 1} END {exit !f}' "$STAGEV_LEDGER" 2>/dev/null || echo "unrecorded e2c job $j"; done; }

slurmcfg_bad() { local c kw ot; c=$(timeout -k 2 20 scontrol show config 2>/dev/null) || { echo "scontrol failed"; return; }
  kw=$(echo "$c" | awk '$1 == "KillWait" {print $3}'); ot=$(echo "$c" | awk '$1 == "OverTimeLimit" {print $3}')
  [[ "$kw" =~ ^[0-9]+$ ]] && [ "$kw" -le "$(pm STAGEV_KILLWAIT_MAX_S)" ] || echo "KillWait '$kw' > freeze"
  [ "$ot" = 0 ] || echo "OverTimeLimit '$ot' != 0"; }

preflight() { local bad="" f h want got prod=${1:-}
  (cd "$LL_HARNESS" && grep -v '^#' HARNESS_MANIFEST | sha256sum -c --quiet >/dev/null 2>&1) || bad="$bad harness manifest does not verify;"
  [ "$(git -C "$LL_F0" rev-parse HEAD 2>/dev/null)" = "$F0_SHA" ] || bad="$bad f0 HEAD != $F0_SHA;"
  [ "$(git -C "$LL_F0" status --porcelain --untracked-files=no | wc -l)" -eq 0 ] || bad="$bad f0 dirty;"
  [ "$F0_SHA" = "$(fz E2C_F0_SHA)" ] || bad="$bad F0 != freeze;"
  [ "$(readlink -f "$LL_FROZEN")" = "$(readlink -f "$(fz E2C_LIB)")" ] || bad="$bad library $LL_FROZEN != freeze E2C_LIB;"
  [ -s "$E2C_OUT/LIBCHECK-PASS.txt" ] || bad="$bad libcheck not PASS;"
  [ "$(md5sum < "$PILOT_E2C_P6R" | cut -c1-32)" = "$(fz E2C_P6R_PROTOCOL_MD5)" ] || bad="$bad p6r_protocol.R md5;"
  [ "$(md5sum < "$PILOT_E2C_M4S" | cut -c1-32)" = "$(fz E2C_M4_SWITCH_MD5)" ] || bad="$bad verify_m4_switch.R md5;"
  grep -qxF "$E2C_AUTH_LINE" "$E2C_AUTH" 2>/dev/null || bad="$bad authorization line absent from $E2C_AUTH;"
  for f in B_match_PB.json:B_MATCH_PB tuning_choice_ext.json:TUNING_CHOICE_EXT tuning_offsets_B.json:TUNING_OFFSETS_B; do
    want=$(fz "E2C_INPUT_SHA256_${f#*:}"); got=$(sha256sum "$STATE/${f%%:*}" 2>/dev/null | cut -d' ' -f1)
    [ "$got" = "$want" ] || bad="$bad input ${f%%:*} sha256 ${got:-absent} != freeze;"; done
  h=$(slurmcfg_bad); [ -z "$h" ] || bad="$bad $h;"
  h=$(unrecorded); [ -z "$h" ] || bad="$bad $(echo $h);"
  if [ "$prod" = prod ]; then
    [ -s "$E2C_OUT/SMOKE-PASS.txt" ] || bad="$bad smoke not PASS;"
    h=$(sha256sum "$LL_HARNESS/HARNESS_MANIFEST" | cut -c1-64)
    grep -q "harness_manifest_sha256 $h" "$E2C_OUT/SMOKE-PASS.txt" 2>/dev/null || bad="$bad harness differs from the smoke-tested harness;"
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

admit() { local W=$1 c cap m tot s r
  c=$(committed) || exit 2; read -r tot s r <<< "$c"; cap=$(stagev_cap) || exit 2; m=$(pm STAGEV_ADMIT_MARGIN_CORE_H)
  if awk -v t="$tot" -v w="$W" -v c="$cap" -v m="$m" 'BEGIN {exit !(t + w <= c - m)}'; then
    echo "budget OK: spent $s + remaining worst case $r + tranche worst case $W = $(awk -v t="$tot" -v w="$W" 'BEGIN{printf "%.3f", t + w}') <= cap $cap - margin $m"; return 0
  fi
  echo "budget REFUSED: spent $s + remaining worst case $r + tranche worst case $W = $(awk -v t="$tot" -v w="$W" 'BEGIN{printf "%.3f", t + w}') > cap $cap - margin $m"; return 1; }

sub() { local label=$1 t j; shift; t=$(pm STAGEV_SBATCH_TIMEOUT_S)
  printf '%s %s pending sbatch (label %s)\n' "$(date -Is)" "$$" "$label" > "$MK" || exit 2
  j=$(timeout -k 2 "$t" sbatch --parsable --no-requeue "$@") || { echo "sbatch ($label) failed or timed out; $MK left in place" >&2; exit 2; }
  j=${j%%;*}; [[ "$j" =~ ^[0-9]+$ ]] || { echo "sbatch returned '$j'; $MK left in place" >&2; exit 2; }
  printf '%s\t%s\t%s\n' "$j" "$label" "$(date -Is)" >> "$STAGEV_LEDGER" || { timeout -k 2 20 scancel "$j"; echo "ledger write failed: $j cancelled; $MK left" >&2; exit 2; }
  rm -f -- "$MK"; echo "$j"; }

tstr() { stagev_tstr "$1" || exit 2; }
jget() { python3 -c 'import json,sys
d=json.load(open(sys.argv[1]))
for k in sys.argv[2].split("."): d=d[k]
print(d)' "$1" "$2"; }
resolve_print() { local a=$1 nb; nb=$(jget "$STATE/B_match_PB.json" n_match)
  a=${a//@NMB@/$nb}; a=${a//@GA@/$(jget "$STATE/tuning_choice_ext.json" methods.ga.chosen)}; a=${a//@SA@/$(jget "$STATE/tuning_choice_ext.json" methods.sa.chosen)}
  for m in cbo pso ga sa; do a=${a//@OB_$m@/$(jget "$STATE/tuning_offsets_B.json" $m)}; done; printf '%s' "$a"; }

case "$step" in
libcheck)
  F=$PILOT_LL_LIBROOT/R_libs_frozen; L=$LL_FROZEN; out=$E2C_OUT/libcheck_$(date +%Y%m%dT%H%M%S).txt; ok=1
  { echo "libcheck $(date -Is): E2c $L vs E2 $F"
    a=$(ls "$L" | sort); b=$(ls "$F" | sort)
    if [ "$a" = "$b" ]; then echo "package sets equal ($(echo "$a" | wc -l) packages)"; else echo "PACKAGE SETS DIFFER"; diff <(echo "$a") <(echo "$b") | head; fi
    for p in $a; do [ "$p" = evolveTrial ] && continue
      x=$(cd "$L/$p" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 md5sum | md5sum | cut -c1-32)
      y=$(cd "$F/$p" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 md5sum | md5sum | cut -c1-32)
      [ "$x" = "$y" ] || echo "DIFFERS: $p"; done
    echo "evolveTrial: $(grep -E '^(Version|P6RecertEvolveTrialSHA|VerifyM4PatchMD5|Built):' "$L/evolveTrial/DESCRIPTION" | tr '\n' ' ')"
  } > "$out" 2>&1
  grep -q '^package sets equal' "$out" || ok=0; grep -q '^DIFFERS\|^PACKAGE SETS DIFFER' "$out" && ok=0
  grep -q "P6RecertEvolveTrialSHA: $(fz E2C_ET_SHA)" "$out" || ok=0; grep -q "VerifyM4PatchMD5: $(fz E2C_M4_PATCH_MD5)" "$out" || ok=0
  RS -e 'L <- Sys.getenv("R_LIBS_USER"); loadNamespace("evolveTrial", lib.loc = L); f <- names(formals(evolveTrial:::run_simulation_pure))
    ok <- all(c("random_dropout", "looks_stop_at_final") %in% f) && as.character(packageVersion("BATON", lib.loc = L)) == "0.4.0" &&
      dirname(normalizePath(find.package("BATON"))) == normalizePath(L) && dirname(normalizePath(find.package("evolveTrial"))) == normalizePath(L) &&
      all(c("GA", "globpso") %in% rownames(installed.packages()))
    cat("formals random_dropout/looks_stop_at_final, BATON 0.4.0, both from the E2c library, GA/globpso resolvable:", ok, "\n"); quit(status = if (ok) 0 else 1)' >> "$out" 2>&1 || ok=0
  cat "$out"
  if [ $ok = 1 ]; then echo "LIBCHECK PASS $(date -Is) $out" > "$E2C_OUT/LIBCHECK-PASS.txt"; echo "LIBCHECK: PASS"; else echo "LIBCHECK: FAIL"; exit 1; fi;;
preflight)
  b=$(preflight "$ARG"); if [ -z "$b" ]; then echo "PREFLIGHT PASS"; else echo "PREFLIGHT FAIL:$b"; exit 2; fi;;
print)
  tot=0; for m in $(fz E2C_TRANCHE_ORDER | tr ',' ' '); do
    ls=$(pm "E2C_SEARCH_TIME_MIN_$(UP "$m")"); lc=$(pm "E2C_CERT_TIME_MIN_$(UP "$m")"); W=$(tranche_worst "$m")
    echo "TRANCHE $m: search --time $(tstr "$ls") x16 CPUs, certification --time $(tstr "$lc") x19 CPUs; worst case $W core-h"
    for s in $SEEDS; do k=$((s - 1000))
      printf 'e2c_PB-%s-%s\trun PB-%s-%s pair %d %s 16\t%s\n' "$m" "$s" "$m" "$s" "$k" "$m" "$(resolve_print "$(search_args "$m" "$s")")"
      printf 'e2c_CERT-PB-%s-%s\trun CERT-PB-%s-%s pair %d cert 19 (afterok search)\t%s\n' "$m" "$s" "$m" "$s" "$k" "$(cert_args "$m" "$s")"
    done; tot=$(awk -v a="$tot" -v b="$W" 'BEGIN{printf "%.3f", a + b}'); done
  echo "sum of tranche worst cases $tot core-h (cap $(stagev_cap)); binding $(echo "${E2C_BIND[*]}")";;
smoke)
  [ -n "$ARG" ] || exit 2; b=$(preflight); [ -z "$b" ] || { echo "REFUSED:$b" >&2; exit 2; }
  SR=$LL_SCRATCH/smoke_$ARG; [ ! -e "$SR" ] || { echo "refused: $SR exists" >&2; exit 2; }
  C=$(pm E2C_SMOKE_CPUS); TS=$(pm E2C_SMOKE_SEARCH_TIME_MIN); TB=$(pm E2C_SMOKE_BATON_TIME_MIN); TC=$(pm E2C_SMOKE_CERT_TIME_MIN)
  W=$(awk -v a="$(stagev_worst 4 "$C" "$TS")" -v b="$(stagev_worst 1 "$C" "$TB")" -v c="$(stagev_worst 2 "$C" "$TC")" 'BEGIN{printf "%.3f", a + b + c}')
  admit "$W" || exit 1
  mkdir -p "$SR/jobs" "$SR/production"; cp -p "$STATE"/B_match_PB.json "$STATE"/tuning_choice_ext.json "$STATE"/tuning_offsets_B.json "$SR/production/"
  EXP="$E2C_EXP_BASE,LL_RES=$SR,LL_DRY=0,LL_PROD=0,PILOT_E2C_TEST_R=1"
  sm() { local rid=$1 t=$2 dep=$3 extra=$4; shift 4; local d=(); [ -n "$dep" ] && d=(--dependency=afterok:$dep --kill-on-invalid-dep=yes)
    sub smoke --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2c_smk_$rid" --cpus-per-task="$C" --ntasks=1 --nodes=1 --mem=24G \
      --time="$(tstr "$t")" --signal=B:USR1@120 "${E2C_BIND[@]}" "${d[@]}" --output="$SR/jobs/slurm_%j_$rid.out" --export="$EXP$extra" \
      "$JOBF" smoke "$rid" diag NA smoke "$C" $(resolve_print "$*"); }   # kind smoke does not resolve placeholders: done here
  jb=$(sm S-baton-6601 "$TB" "" ",PILOT_E2C_SMOKE_BATON=17:3:3" bin/run_pilot_run.R method=baton problem=P-B seed=6601 run_id=S-baton-6601 workers=$C cert=none baton_n_init=11)
  jc=$(sm S-cbo-6602 "$TS" "" "" bin/run_pilot_run.R method=cbo problem=P-B seed=6602 run_id=S-cbo-6602 workers=$C n_evals=7 smoke_n_init=4 config_id=cbo-5 rescreen_k_max=1 cert=none tuning_offset=@OB_cbo@)
  jp=$(sm S-pso-6603 "$TS" "" "" bin/run_pilot_run.R method=pso problem=P-B seed=6603 run_id=S-pso-6603 workers=$C n_evals=7 config_id=pso-8 rescreen_k_max=1 cert=none tuning_offset=@OB_pso@)
  jg=$(sm S-ga-6604 "$TS" "" "" bin/run_pilot_run.R method=ga problem=P-B seed=6604 run_id=S-ga-6604 workers=$C n_evals=7 config_id=@GA@ rescreen_k_max=1 cert=none tuning_offset=@OB_ga@)
  js=$(sm S-sa-6605 "$TS" "" "" bin/run_pilot_run.R method=sa problem=P-B seed=6605 run_id=S-sa-6605 workers=$C n_evals=7 config_id=@SA@ rescreen_k_max=1 cert=none tuning_offset=@OB_sa@)
  k1=$(sm CERT-S-baton-6601 "$TC" "$jb" "" bin/run_pilot_run.R phase=certify run_id=S-baton-6601 workers=$C cert_policy=all cert_seeds_test=6901:6910)
  k2=$(sm CERT-S-pso-6603 "$TC" "$jp" "" bin/run_pilot_run.R phase=certify run_id=S-pso-6603 workers=$C cert_policy=all cert_seeds_test=6901:6910)
  echo "smoke $ARG: baton $jb cbo $jc pso $jp ga $jg sa $js cert-baton $k1 cert-pso $k2; root $SR; worst case $W core-h";;
smokecheck)
  [ -n "$ARG" ] || exit 2; SR=$LL_SCRATCH/smoke_$ARG; a=$(stagev_active) || { echo "refused: ledger jobs still active: $a" >&2; exit 2; }
  RS "$LL_PILOT/e2c/tests/e2c_smoke_check.R" "$SR" "$PILOT_E2C_FREEZE" "$LL_HARNESS/docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/summary.csv" \
    && { echo "SMOKE PASS $(date -Is) tag $ARG root $SR harness_manifest_sha256 $(sha256sum "$LL_HARNESS/HARNESS_MANIFEST" | cut -c1-64)" > "$E2C_OUT/SMOKE-PASS.txt"
         cat "$E2C_OUT/SMOKE-PASS.txt"; };;
admitcheck|tranche)
  m=$ARG; case "$m" in baton|sa|ga|pso|cbo) ;; *) echo "unknown method $m" >&2; exit 2;; esac
  b=$(preflight prod); [ -z "$b" ] || { echo "REFUSED:$b" >&2; exit 2; }
    grep -qP "\ttranche_$m\t" "$STAGEV_LEDGER" 2>/dev/null && { echo "refused: tranche $m already submitted" >&2; exit 2; }
  ls -d "$RES"/PB-"$m"-* >/dev/null 2>&1 && { echo "refused: $RES/PB-$m-* exist" >&2; exit 2; }
  W=$(tranche_worst "$m"); echo "$(date -Is) $step $m: $(admit "$W" || true)" >> "$E2C_OUT/admission.log"
  admit "$W" || exit 1
  [ "$step" = admitcheck ] && exit 0
  ls=$(pm "E2C_SEARCH_TIME_MIN_$(UP "$m")"); lc=$(pm "E2C_CERT_TIME_MIN_$(UP "$m")")
  EXP="$E2C_EXP_BASE,LL_RES=$RES,LL_DRY=0,LL_PROD=1"
  for s in $SEEDS; do k=$((s - 1000))
    j=$(sub "tranche_$m" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2c_PB-$m-$s" --cpus-per-task=16 --ntasks=1 --nodes=1 --mem=48G \
        --time="$(tstr "$ls")" --signal=B:USR1@120 "${E2C_BIND[@]}" --output="$RES/jobs/slurm_%j_PB-$m-$s.out" --export="$EXP" \
        "$JOBF" run "PB-$m-$s" pair "$k" "$m" 16 $(search_args "$m" "$s"))
    c=$(sub "tranche_$m" --account="$LL_ACCOUNT" --partition="$LL_PARTITION" --job-name="e2c_CERT-PB-$m-$s" --cpus-per-task=19 --ntasks=1 --nodes=1 --mem=48G \
        --time="$(tstr "$lc")" --signal=B:USR1@120 "${E2C_BIND[@]}" --dependency="afterok:$j" --kill-on-invalid-dep=yes \
        --output="$RES/jobs/slurm_%j_CERT-PB-$m-$s.out" --export="$EXP" "$JOBF" run "CERT-PB-$m-$s" pair "$k" cert 19 $(cert_args "$m" "$s"))
    echo "PB-$m-$s search $j (--time $(tstr "$ls")) certification $c (--time $(tstr "$lc"), afterok $j)"
  done
  echo "$(date -Is) tranche $m submitted (10 jobs)" | tee -a "$E2C_OUT/admission.log";;
committed) c=$(committed) || exit 2; echo "committed spent+remaining: $c (cap $(stagev_cap))";;
spent) echo "spent $(stagev_spent || echo FAIL) core-h of $(stagev_cap)";;
status)
  ids=$(stagev_ids) || exit 2; [ -n "$ids" ] || { echo "no E2c job yet"; exit 0; }
  timeout -k 2 20 sacct -j "$(echo "$ids" | sort -u | paste -sd,)" -X -n -P -o JobID,JobName%40,State,Elapsed,Timelimit,AllocCPUS | sort -t'|' -k1,1n
  a=$(stagev_active || true); echo "active: $(echo "$a" | grep -c . || true)";;
*) echo "unknown step" >&2; exit 2;;
esac
