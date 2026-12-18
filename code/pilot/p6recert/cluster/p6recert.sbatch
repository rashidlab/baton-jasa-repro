#!/bin/bash
#SBATCH --job-name=p6r
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --cpus-per-task=4
#SBATCH --mem=16G
#SBATCH --time=01:00:00
#SBATCH --hint=nomultithread
# p6recert.sbatch -- one E2 P6 recertification job (e2-p6-recert-plan.md). COMPUTE NODE ONLY. Submit with
#   sbatch -o $P6R/logs/p6r_%j.log [--cpus-per-task=N --time=..] [--array=1-32] $P6R/cluster/p6recert.sbatch \
#     <mode p6|p6false|frozen> <instrument split|probe|none> <R> <seeds e.g. 9001 or 9002,9003> <designs D01,D02|all|array> <tag>
# designs = array: one design per array task, D%02d of SLURM_ARRAY_TASK_ID (1-32).
# Output: $P6R/out/<tag>/<design-or-job>/ (rows.csv, row_*.rds, events/). Refuses to reuse an output directory.
# R != 10000 is passed to the driver as a TEST-ONLY run (--allow-test-R 1) and capped here at 500.
# Port (breakage 5): first port in 12000-12499 that `ss` shows free on this node and that no active line of this
# node's registry ($P6R/ports/<host>.reg) holds, chosen under flock; released on exit.
set -euo pipefail
. /proj/LAB/USER/e2_ll/harness_p6recert/cluster/p6r_env.sh
MODE=${1:?mode}; INSTR=${2:?instrument}; R=${3:?R}; SEEDS=${4:?seeds}; DES=${5:?designs}; TAG=${6:?tag}
JID=${SLURM_JOB_ID:?not a Slurm job}; CPUS=${SLURM_CPUS_PER_TASK:?}
case "$MODE" in p6|p6false) LIB=$P6R_LIB;; frozen) LIB=$E2_FROZEN_LIB;; *) echo "bad mode $MODE" >&2; exit 2;; esac
[[ "$TAG" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad tag" >&2; exit 2; }
TESTR=0; if [ "$R" != 10000 ]; then [ "$R" -le 500 ] || { echo "refusing: test R $R > 500" >&2; exit 2; }; TESTR=1; fi
if [ "$MODE" != frozen ]; then grep -q '^GATE-lib: PASS' "$P6R/out/GATE-lib.txt" || { echo "library gate not PASS" >&2; exit 2; }; fi
if [ "$DES" = array ]; then DES=$(printf 'D%02d' "${SLURM_ARRAY_TASK_ID:?array mode needs an array job}"); SUB=$DES; else SUB=j$JID; fi
OUT=$P6R/out/$TAG/$SUB
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$OUT" "$P6R/ports"
p6r_modules
HOST=$(hostname -s); REG=$P6R/ports/$HOST.reg; touch "$REG"
PORT=""
exec 9>"$REG.lock"; flock 9
for ((i = 0; i < 500; i++)); do p=$((12000 + (JID + i) % 500))
  if [ -z "$(ss -Htan "( sport = :$p )" 2>/dev/null)" ] && ! awk -v p="$p" '$1==p && $3=="active"{f=1} END{exit !f}' "$REG"; then
    PORT=$p; break; fi; done
[ -n "$PORT" ] && echo "$PORT $JID active $HOST $(date -Is)" >> "$REG"
flock -u 9
[ -n "$PORT" ] || { echo "no free port in 12000-12499" >&2; exit 2; }
release() { ( flock 9; sed -i "s/^$PORT $JID active /$PORT $JID released /" "$REG" ) 9>"$REG.lock"; rm -rf "${TMPD:-/nonexistent}"; }
TMPD=$(mktemp -d "/tmp/p6r_${JID}.XXXXXX"); trap release EXIT
echo "$(date -Is) job $JID host $HOST cpus $CPUS mode $MODE instr $INSTR R $R seeds $SEEDS designs $DES port $PORT lib $LIB out $OUT"
TA=(); [ "$TESTR" = 1 ] && TA=(--allow-test-R 1)
env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD" \
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null R_LIBS="$LIB" R_LIBS_USER="$LIB" BATON_DISABLE_KSNAP=1 \
  SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID" R_PARALLEL_PORT="$PORT" P6R_PORT_REG="$REG" \
  PILOT_ROOT="$E2_PILOT" PILOT_F0_DIR="$E2_F0" PILOT_RESULTS="$TMPD/pilot_results_unused" \
  P6R_ROOT="$P6R" P6R_EXPECTED_LIB="$LIB" \
  Rscript "$P6R/R/p6recert.R" --designs-file "$P6R/out/designs.rds" --out "$OUT" --mode "$MODE" --instrument "$INSTR" \
    --designs "$DES" --R "$R" --seeds "$SEEDS" "${TA[@]}"
