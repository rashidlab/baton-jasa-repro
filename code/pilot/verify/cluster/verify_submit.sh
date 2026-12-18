#!/bin/bash
# verify_submit.sh -- the ONLY submission path of the verification program (login node). NOT RUN.
#   verify_submit.sh build                  library build + gate (1 job, 2 CPUs)
#   verify_submit.sh equiv <tag>            the shared university cluster environment and simulator equivalence tasks (equiv 1-10)
#   verify_submit.sh equivcheck <tag>       (no job) R/verify_equivcheck.R -> out/EQUIV-PASS.txt or a FAIL report
#   verify_submit.sh stageA <tag>           Stage A tasks (stageA_m4 1-20, stageA_m1 1-4); needs EQUIV-PASS
#   verify_submit.sh readout <tag> <equiv tag> (no job) Stage A readout with the spend computed here (not typed)
#   verify_submit.sh stageB_m4 <tag>        Stage B M4 tasks (stageB_m4 1-60, dropout off); needs a valid PI release token
#   verify_submit.sh stageB_m1 <tag>        Stage B seamless tasks (stageB_m1 1-20, Weibull 1.3); after stageB_m4 (ledger label)
#   verify_submit.sh readoutB <m4 tag[,rerun tag]> <m1 tag[,rerun tag]>  (no job) Stage B readout R/verify_readout_B.R
#   verify_submit.sh stageB_rerun <tag> <phase> <task,task,...> <minutes>  one logged rerun of Stage B tasks lost to
#     infrastructure (time limit, no outcome read), same seeds and R, longer --time (freeze Section 6 single-look rule)
# Stage B (PI ruling 2026-10-21j): every Stage B step first runs stageB_refuse.sh, which refuses unless the release
# token is valid for the current freeze; the workers repeat that check and the Stage B seed lock on the compute node.
# Stage B phases are admitted one at a time on actual spend (freeze Section 8); stageB_m1 requires the stageB_m4
# ledger label, because the M4 phase's worst case only fits before the seamless phase has spent anything.
# Budget: the pinned Stage V budget library (verify_env.sh verify_budget_lib, md5 checked), unchanged, with this
# program's freeze (STAGEV_TOTAL_CAP_CORE_H: 85.0) and ledger. Per phase, WORST-CASE admission: refused unless
#   spent + sum over the phase's tasks of stagev_worst(1, cpus, time_min) <= cap - STAGEV_ADMIT_MARGIN_CORE_H,
# with spent = stagev_spent (one spend definition: sacct -X -D CPUTimeRAW over ledger + pre-counted jobs, squeue
# cross-check, fail closed). Every task runs under its frozen --time and --no-requeue, so the reservation is a hard
# bound and no watchdog is needed. No submission while a ledger job is pending or running (stagev_active), or when
# the live KillWait exceeds STAGEV_KILLWAIT_MAX_S or OverTimeLimit != 0. Every sbatch is bounded by
# STAGEV_SBATCH_TIMEOUT_S behind an intent marker (out/SUBMIT-UNRECONCILED.txt) that is removed only after the job id
# is in the ledger; a ledger write failure cancels the job. Steps after the first submission require the ledger to
# hold every earlier phase label (STAGEV_REQUIRE_LABELS), so a lost ledger never reads as zero spend.
set -euo pipefail
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
verify_budget_lib || exit 2
step=${1:?build|equiv|equivcheck|stageA|readout|stageB_m4|stageB_m1|readoutB}; TAG=${2:-}
[ -z "$TAG" ] || [[ "$TAG" =~ ^[A-Za-z0-9_.,-]+$ ]] || { echo "bad tag" >&2; exit 2; }
[ "$step" = readoutB ] || [[ "$TAG" != *,* ]] || { echo "bad tag" >&2; exit 2; }
pm() { stagev_param "$1" || exit 2; }
TT=$VERIFY/freeze/verify_tasks.tsv; MK=$VERIFY/out/SUBMIT-UNRECONCILED.txt
mkdir -p "$VERIFY/logs" "$VERIFY/out"
case "$step" in stageB*|readoutB) bash "$VERIFY/cluster/stageB_refuse.sh" || exit 2;; esac
[ ! -e "$MK" ] || { echo "refused: $MK exists (reconcile stageV* jobs with the ledger by hand, then remove it)" >&2; exit 2; }
case "$step" in
  equiv) export STAGEV_REQUIRE_LABELS="build";; stageA) export STAGEV_REQUIRE_LABELS="build equiv";;
  readout|stageB_m4) export STAGEV_REQUIRE_LABELS="build equiv stageA";;
  stageB_m1|stageB_rerun) export STAGEV_REQUIRE_LABELS="build equiv stageA stageB_m4";;
  readoutB) export STAGEV_REQUIRE_LABELS="build equiv stageA stageB_m4 stageB_m1";;
esac
spent() { stagev_spent || { echo "spend unavailable (fail closed)" >&2; exit 2; }; }
idle() { local a rc=0; a=$(stagev_active) || rc=$?; [ $rc = 0 ] || { echo "refused: ledger jobs still active or query failed (rc $rc): $a" >&2; exit 2; }; }
slurmcfg() { local c kw ot; c=$(timeout -k 2 20 scontrol show config 2>/dev/null) || { echo "scontrol failed" >&2; exit 2; }
  kw=$(echo "$c" | awk '$1 == "KillWait" {print $3}'); ot=$(echo "$c" | awk '$1 == "OverTimeLimit" {print $3}')
  [[ "$kw" =~ ^[0-9]+$ ]] && [ "$kw" -le "$(pm STAGEV_KILLWAIT_MAX_S)" ] || { echo "refused: KillWait '$kw'" >&2; exit 2; }
  [ "$ot" = 0 ] || { echo "refused: OverTimeLimit '$ot'" >&2; exit 2; }; }
# worst case (core-h) of the tasks of the given phases in the frozen task table
worst() { local tot=0 c t w; while IFS=$'\t' read -r c t; do w=$(stagev_worst 1 "$c" "$t") || exit 2; tot=$(awk -v a="$tot" -v b="$w" 'BEGIN{printf "%.3f", a + b}'); done \
  < <(awk -F'\t' -v ps=" $* " 'NR > 1 && index(ps, " " $1 " ") {print $10 "\t" $11}' "$TT"); echo "$tot"; }
# worst case (core-h) of "cpus<TAB>minutes" lines on stdin (stageB_rerun)
worst_stdin() { local tot=0 c t w; while IFS=$'\t' read -r c t; do w=$(stagev_worst 1 "$c" "$t") || exit 2; tot=$(awk -v a="$tot" -v b="$w" 'BEGIN{printf "%.3f", a + b}'); done; echo "$tot"; }
admit() { local W=$1 s c m; s=$(spent); c=$(stagev_cap) || exit 2; m=$(pm STAGEV_ADMIT_MARGIN_CORE_H)
  awk -v s="$s" -v w="$W" -v c="$c" -v m="$m" 'BEGIN {exit !(s + w <= c - m)}' \
    && echo "budget OK: spent $s + worst case $W <= cap $c - margin $m" \
    || { echo "budget REFUSED: spent $s + worst case $W > cap $c - margin $m" >&2; exit 1; }; }
# sub <label> <sbatch args...>: marker, bounded sbatch, ledger, unmark
sub() { local label=$1 t j; shift; t=$(pm STAGEV_SBATCH_TIMEOUT_S)
  printf '%s %s pending sbatch (label %s)\n' "$(date -Is)" "$$" "$label" > "$MK" || exit 2
  j=$(timeout -k 2 "$t" sbatch --parsable --no-requeue "$@") || { echo "sbatch ($label) failed or timed out; $MK left in place" >&2; exit 2; }
  j=${j%%;*}; [[ "$j" =~ ^[0-9]+$ ]] || { echo "sbatch returned '$j'; $MK left in place" >&2; exit 2; }
  printf '%s\t%s\t%s\n' "$j" "$label" "$(date -Is)" >> "$STAGEV_LEDGER" || { timeout -k 2 20 scancel "$j"; echo "ledger write failed: $j cancelled; $MK left" >&2; exit 2; }
  rm -f -- "$MK"; echo "$j"; }
tasks() { awk -F'\t' -v p="$1" 'NR > 1 && $1 == p {print $2 "\t" $10 "\t" $11}' "$TT"; }
case "$step" in
  build) idle; slurmcfg; admit "$(worst build)"
         T=$(awk -F'\t' '$1 == "build" {print $11}' "$TT")
         sub build --time="$(stagev_tstr "$T")" -o "$VERIFY/logs/build_%j.log" "$VERIFY/cluster/verify_build_lib.sbatch";;
  equiv|stageA|stageB_m4|stageB_m1) [ -n "$TAG" ] || exit 2
         [ ! -e "$VERIFY/out/$TAG" ] || { echo "refused: tag $TAG exists" >&2; exit 2; }
         grep -q '^GATE-verify-lib: PASS' "$VERIFY/out/GATE-verify-lib.txt" || { echo "library gate not PASS" >&2; exit 2; }
         P="equiv"; [ "$step" = equiv ] || { [ -f "$VERIFY/out/EQUIV-PASS.txt" ] || { echo "equivalence check not PASS" >&2; exit 2; }; }
         [ "$step" = stageA ] && P="stageA_m4 stageA_m1"; [[ "$step" = stageB_* ]] && P=$step
         idle; slurmcfg; admit "$(worst $P)"
         for p in $P; do while IFS=$'\t' read -r t c m; do
           sub "$step" --time="$(stagev_tstr "$m")" --cpus-per-task="$c" -o "$VERIFY/logs/${p}_${t}_%j.log" "$VERIFY/cluster/verify.sbatch" "$p" "$t" "$TAG" >/dev/null
         done < <(tasks "$p"); done
         echo "submitted phase(s) $P under tag $TAG";;
  stageB_rerun) [ -n "$TAG" ] || exit 2; PH=${3:?phase}; TL=${4:?tasks}; MIN=${5:?minutes}
         [[ "$PH" =~ ^stageB_m[14]$ && "$TL" =~ ^[0-9]+(,[0-9]+)*$ && "$MIN" =~ ^[0-9]+$ ]] || { echo "bad rerun args" >&2; exit 2; }
         [ ! -e "$VERIFY/out/$TAG" ] || { echo "refused: tag $TAG exists" >&2; exit 2; }
         RT=$(mktemp); IFS=, read -r -a TS <<< "$TL"
         for t in "${TS[@]}"; do grep -q "^$PH task $t " "$VERIFY/out/RERUN-LOG.txt" 2>/dev/null && { echo "refused: $PH task $t already rerun once" >&2; exit 2; }
           c=$(awk -F'\t' -v p="$PH" -v t="$t" '$1 == p && $2 == t {print $10}' "$TT"); [ -n "$c" ] || { echo "no task $PH $t" >&2; exit 2; }
           printf '%s\t%s\t%s\n' "$t" "$c" "$MIN" >> "$RT"; done
         idle; slurmcfg; admit "$(awk -F'\t' '{print $2 "\t" $3}' "$RT" | worst_stdin)"
         while IFS=$'\t' read -r t c m; do
           sub "$step" --time="$(stagev_tstr "$m")" --cpus-per-task="$c" -o "$VERIFY/logs/${PH}_${t}_rerun_%j.log" "$VERIFY/cluster/verify.sbatch" "$PH" "$t" "$TAG" >/dev/null
           printf '%s task %s minutes %s tag %s %s\n' "$PH" "$t" "$m" "$TAG" "$(date -Is)" >> "$VERIFY/out/RERUN-LOG.txt"
         done < "$RT"; rm -f "$RT"; echo "submitted rerun $PH tasks $TL ($MIN min) under tag $TAG";;
  equivcheck) [ -n "$TAG" ] || exit 2; module load r/4.5.0 >/dev/null 2>&1 || true
         Rscript "$VERIFY/R/verify_equivcheck.R" "$VERIFY/out/$TAG" "$VERIFY/staged" \
           && { echo "EQUIV PASS $(date -Is) tag $TAG" > "$VERIFY/out/EQUIV-PASS.txt"; cat "$VERIFY/out/EQUIV-PASS.txt"; };;
  readout) [ -n "$TAG" ] || exit 2; idle; SP=$(spent); module load r/4.5.0 >/dev/null 2>&1 || true
         Rscript "$VERIFY/R/verify_readout.R" --stageA "$VERIFY/out/$TAG" --equiv "$VERIFY/out/${3:?equiv tag}" \
           --tasks "$TT" --freeze "$STAGEV_FREEZE" --spend "$SP" --out "$VERIFY/out/readout_$TAG";;
  readoutB) [ -n "$TAG" ] || exit 2; idle; SP=$(spent); module load r/4.5.0 >/dev/null 2>&1 || true
         M1T=${3:?m1 tag}; [[ "$M1T" =~ ^[A-Za-z0-9_.,-]+$ ]] || { echo "bad tag" >&2; exit 2; }
         ds() { local o="" x; IFS=, read -r -a xs <<< "$1"; for x in "${xs[@]}"; do o="$o${o:+,}$VERIFY/out/$x"; done; echo "$o"; }
         Rscript "$VERIFY/R/verify_readout_B.R" --m4 "$(ds "$TAG")" --m1 "$(ds "$M1T")" \
           --tasks "$TT" --freeze "$STAGEV_FREEZE" --spend "$SP" --out "$VERIFY/out/readoutB_${TAG%%,*}";;
  *) echo "unknown step" >&2; exit 2;;
esac
