#!/bin/bash
#SBATCH --job-name=rt1
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --mem=32G
#SBATCH --no-requeue
#SBATCH --hint=nomultithread
# retune.sbatch -- one tier 1 retune task. COMPUTE NODE ONLY. NOT SUBMITTED. Submitted only by retune_submit.sh
# (admission on $RETUNE/ledger.tsv, cap 3,400 core-h; --time and --cpus-per-task from RETUNE_T1_FREEZE.md).
# Job name rt1, NOT stageV*: the pinned budget library treats any stageV* job missing from its ledger as unrecorded.
# The task itself is the platform-neutral command `Rscript R/retune_run.R ...` (the same command runs in a container).
#   sbatch ... retune.sbatch smoke    <T01|T08> <tag>                 R 200, n_init 12, 6 BO evaluations, gate
#   sbatch ... retune.sbatch search   <T01..T24> <tag>                one uninterrupted search (probes read the donor
#                                                                     search $RETUNE/out/<tag>/search_<donor task>)
#   sbatch ... retune.sbatch selcheck <T01..T24> <tag>                five-seed check of $RETUNE/out/<tag>/search_<T>
#   sbatch ... retune.sbatch certify  <cert_task> <tag> <select tag>  one (design, seed) row of the frozen cert_design.csv
# Cross-philosophy probes of PI ruling 2026-10-22d (retune_xphil_submit.sh, env retune_xphil_env.sh) use the same file
# with three optional variables, unset in the Tier 1 env (then every line below behaves exactly as before):
#   RETUNE_TASK_ROOT        task root passed to the driver as RETUNE_ROOT (staged/ with t1_tasks.tsv), default $RETUNE
#   RETUNE_DONOR_TAG        tag holding the donor searches of xphil tasks, default the job's own tag
#   RETUNE_SMOKE_DONOR_TAG  tag holding the smoke donor (smoke_<donor>) of smoke rows XS<n>; no default
# Output $RETUNE/out/<tag>/<phase>_<task>/; refuses to reuse it.
set -euo pipefail
. "${RETUNE_ENV:-/proj/LAB/USER/e2_ll/harness_retune/cluster/retune_env.sh}"
PHASE=${1:?phase}; T=${2:?task}; TAG=${3:?tag}; X=${4:-}
JID=${SLURM_JOB_ID:?not a Slurm job}; CPUS=${SLURM_CPUS_PER_TASK:?}
[[ "$TAG" =~ ^[A-Za-z0-9_.-]+$ ]] && [[ "$T" =~ ^(T|X|XS)?[0-9]+$ ]] && { [ -z "$X" ] || [[ "$X" =~ ^[A-Za-z0-9_.-]+$ ]]; } || { echo "bad tag or task" >&2; exit 2; }
verify_budget_lib || exit 2
pm() { stagev_param "$1" || exit 2; }
fz() { verify_freeze_str "$1" || exit 2; }
TR=${RETUNE_TASK_ROOT:-$RETUNE}
for f in "$TR/staged/STAGED.md5:RETUNE_STAGED_MD5" "$RETUNE/R/retune_run.R:RETUNE_RUN_MD5"; do p=${f%%:*}
  [ "$(md5sum < "$p" | cut -c1-32)" = "$(fz "${f##*:}")" ] || { echo "${p#"$TR/"} md5 != frozen (fail closed)" >&2; exit 2; }
done
[ "$(md5sum < "$RETUNE_P6R_PROTOCOL" | cut -c1-32)" = "$(fz RETUNE_P6R_PROTOCOL_MD5)" ] || { echo "p6r_protocol.R md5 != frozen" >&2; exit 2; }
[ "$(md5sum < "$RETUNE_M4_SWITCH" | cut -c1-32)" = "$(fz RETUNE_M4_SWITCH_MD5)" ] || { echo "verify_m4_switch.R md5 != frozen" >&2; exit 2; }
[ "${SLURM_CPUS_ON_NODE:-unset}" = "$CPUS" ] || { echo "cpus on node ${SLURM_CPUS_ON_NODE:-unset} != $CPUS" >&2; exit 2; }
case "$PHASE" in
  smoke|search|selcheck) [ "$CPUS" = "$(pm RETUNE_SEARCH_WORKERS)" ] || [ "$PHASE" = smoke ] || { echo "search workers must be $(pm RETUNE_SEARCH_WORKERS)" >&2; exit 2; };;
  certify) [ "$CPUS" = "$(pm RETUNE_CERT_WORKERS)" ] || { echo "certification workers must be $(pm RETUNE_CERT_WORKERS)" >&2; exit 2; };;
  *) echo "bad phase" >&2; exit 2;;
esac
OUT=$RETUNE/out/$TAG/${PHASE}_$T
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$(dirname "$OUT")" "$RETUNE/ports"
LIBS=$RETUNE_LIB${RETUNE_EXTRA_LIBS:+:$RETUNE_EXTRA_LIBS}
p6r_modules
TMPD=$(mktemp -d "/tmp/retune_${JID}.XXXXXX")
# fixed port for the evolveTrial FORK cluster, registry per host (range 14000-14499: disjoint from E2 12000-12999,
# p6rep 12500-12999, Stage V 13000-13499, verification and rebalancing 13500-13999)
HOST=$(hostname -s); REG=$RETUNE/ports/$HOST.reg; touch "$REG"; PORT=""
exec 9>"$REG.lock"; flock 9
for ((i = 0; i < 500; i++)); do p=$((14000 + (JID + i) % 500))
  if [ -z "$(ss -Htan "( sport = :$p )" 2>/dev/null)" ] && ! awk -v p="$p" '$1==p && $3=="active"{f=1} END{exit !f}' "$REG"; then PORT=$p; break; fi; done
[ -n "$PORT" ] && echo "$PORT $JID active $HOST $(date -Is)" >> "$REG"
flock -u 9
[ -n "$PORT" ] || { echo "no free port" >&2; exit 2; }
trap '( flock 9; sed -i "s/^$PORT $JID active /$PORT $JID released /" "$REG" ) 9>"$REG.lock"; rm -rf "$TMPD"' EXIT
run() { env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD" \
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID" R_PARALLEL_PORT="$PORT" \
  R_LIBS="$LIBS" R_LIBS_USER="$RETUNE_LIB" RETUNE_ROOT="$TR" RETUNE_F0_DIR="$E2_F0" RETUNE_EXPECTED_LIB="$RETUNE_LIB" \
  RETUNE_BATON_LIB="$RETUNE_BATON_LIB" RETUNE_P6R_PROTOCOL="$RETUNE_P6R_PROTOCOL" RETUNE_M4_SWITCH="$RETUNE_M4_SWITCH" \
  Rscript "$RETUNE/R/retune_run.R" --baton-version "$BV" "$@"; }
BV=$(fz RETUNE_BATON_VERSION)                   # single explicit optimizer parameter (with RETUNE_BATON_LIB); checked by the driver
COERCE=$(pm RETUNE_COERCE_THETA)
echo "$(date -Is) job $JID host $HOST cpus $CPUS port $PORT $PHASE/$T tag $TAG out $OUT libs $LIBS coerce_theta $COERCE BATON $BV from $RETUNE_BATON_LIB"
case "$PHASE" in
  smoke)    case "$T" in T01|T08) DS=();; XS[0-9]*) DON=$(awk -F'\t' -v t="$T" 'NR > 1 && $1 == t && $5 == "smoke" && $11 == "xphil" {print $13}' "$TR/staged/t1_tasks.tsv")
                D=$RETUNE/out/${RETUNE_SMOKE_DONOR_TAG:?}/smoke_$DON; [ -n "$DON" ] && [ -f "$D/search_result.rds" ] || { echo "smoke donor $D missing" >&2; exit 2; }
                DS=(--donor "$D");; *) exit 2;; esac
            run --phase search --task "$T" --workers "$CPUS" --out "$OUT" --smoke-R 200 --smoke-extra 6 --smoke-n-init 12 --coerce-theta "$COERCE" ${DS[@]+"${DS[@]}"};;
  search)   PROT=$(awk -F'\t' -v t="$T" 'NR > 1 && $1 == t {print $11}' "$TR/staged/t1_tasks.tsv")
            DON=$(awk -F'\t' -v t="$T" 'NR > 1 && $1 == t {print $13}' "$TR/staged/t1_tasks.tsv")
            [ -n "$PROT" ] || { echo "no task $T" >&2; exit 2; }
            if [ "$PROT" = xphil ]; then
              [ -n "$DON" ] || exit 2
              D=$RETUNE/out/${RETUNE_DONOR_TAG:-$TAG}/search_$DON; [ -f "$D/search_result.rds" ] || { echo "donor $D missing" >&2; exit 2; }
              run --phase search --task "$T" --workers "$CPUS" --out "$OUT" --donor "$D" --coerce-theta "$COERCE"
            else run --phase search --task "$T" --workers "$CPUS" --out "$OUT" --coerce-theta "$COERCE"; fi;;
  selcheck) run --phase selcheck --task "$T" --workers "$CPUS" --out "$OUT" --search "$RETUNE/out/$TAG/search_$T";;
  certify)  [ -n "$X" ] || exit 2; SEL=$RETUNE/out/select_$X; CF=$SEL/cert_design.csv
            [ "$(md5sum < "$CF" | cut -c1-32)" = "$(cut -d' ' -f1 "$SEL/cert_design.md5")" ] || { echo "$CF md5 != frozen (fail closed)" >&2; exit 2; }
            DES=$(Rscript -e 'a <- commandArgs(TRUE); d <- read.csv(a[1]); r <- d[d$cert_task == as.integer(a[2]), ]; if (nrow(r) != 1) quit(status = 2); cat(r$design, r$cert_seed)' "$CF" "$T") || exit 2
            set -- $DES
            run --phase certify --design "$1" --seed "$2" --workers "$CPUS" --out "$OUT" --select "$SEL";;
esac
