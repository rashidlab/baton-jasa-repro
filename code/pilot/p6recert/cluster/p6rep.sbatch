#!/bin/bash
#SBATCH --job-name=p6rep
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --cpus-per-task=2
#SBATCH --mem=16G
#SBATCH --time=01:00:00
#SBATCH --hint=nomultithread
# p6rep.sbatch -- one P6 verification job for the 10 reported designs. COMPUTE NODE ONLY. Submit with
#   sbatch -o $P6REP/logs/p6rep_%j.log [--cpus-per-task=N --time=..] [--array=1-10] $P6REP/cluster/p6rep.sbatch \
#     <mode p6|p6false|frozen> <instrument split|probe|none> <R> <seeds own|3025,3026> <designs R01,R24|all|array> <tag> [own|ref]
# designs = array: one design per array task, P6REP_DESIGN_ORDER[task - 1] (tasks 1-10).
# Output: $P6REP/out/<tag>/<design-or-job>/. Refuses to reuse an output directory. R != 10000 is a TEST-ONLY run
# (--allow-test-R 1), capped here at 500. Port: as the E2 sbatch, range 12500-12999 (disjoint from E2's 12000-12499).
set -euo pipefail
. /proj/LAB/USER/e2_ll/harness_p6reported/cluster/p6rep_env.sh
MODE=${1:?mode}; INSTR=${2:?instrument}; R=${3:?R}; SEEDS=${4:?seeds}; DES=${5:?designs}; TAG=${6:?tag}; ROW=${7:-own}
JID=${SLURM_JOB_ID:?not a Slurm job}; CPUS=${SLURM_CPUS_PER_TASK:?}
case "$MODE" in p6|p6false) LIB=$P6R_LIB;; frozen) LIB=$E2_FROZEN_LIB;; *) echo "bad mode $MODE" >&2; exit 2;; esac
[[ "$TAG" =~ ^[A-Za-z0-9_.-]+$ ]] || { echo "bad tag" >&2; exit 2; }
TESTR=0; if [ "$R" != 10000 ]; then [ "$R" -le 500 ] || { echo "refusing: test R $R > 500" >&2; exit 2; }; TESTR=1; fi
if [ "$MODE" != frozen ]; then grep -q '^GATE-lib: PASS' "$P6R_E2_HARNESS/out/GATE-lib.txt" || { echo "library gate not PASS" >&2; exit 2; }; fi
[ -f "$P6REP/out/designs_reported.rds" ] || { echo "no staging record" >&2; exit 2; }
if [ "$DES" = array ]; then
  T=${SLURM_ARRAY_TASK_ID:?array mode needs an array job}
  [ "$T" -ge 1 ] && [ "$T" -le 10 ] || { echo "array task $T outside 1-10" >&2; exit 2; }
  DES=${P6REP_DESIGN_ORDER[$((T - 1))]}; SUB=$DES
else SUB=j$JID; fi
OUT=$P6REP/out/$TAG/$SUB
[ ! -e "$OUT" ] || { echo "refusing: $OUT exists" >&2; exit 2; }
mkdir -p "$OUT" "$P6REP/ports"
p6r_modules
HOST=$(hostname -s); REG=$P6REP/ports/$HOST.reg; touch "$REG"
PORT=""
exec 9>"$REG.lock"; flock 9
for ((i = 0; i < 500; i++)); do p=$((12500 + (JID + i) % 500))
  if [ -z "$(ss -Htan "( sport = :$p )" 2>/dev/null)" ] && ! awk -v p="$p" '$1==p && $3=="active"{f=1} END{exit !f}' "$REG"; then
    PORT=$p; break; fi; done
[ -n "$PORT" ] && echo "$PORT $JID active $HOST $(date -Is)" >> "$REG"
flock -u 9
[ -n "$PORT" ] || { echo "no free port in 12500-12999" >&2; exit 2; }
release() { ( flock 9; sed -i "s/^$PORT $JID active /$PORT $JID released /" "$REG" ) 9>"$REG.lock"; rm -rf "${TMPD:-/nonexistent}"; }
TMPD=$(mktemp -d "/tmp/p6rep_${JID}.XXXXXX"); trap release EXIT
echo "$(date -Is) job $JID host $HOST cpus $CPUS mode $MODE instr $INSTR R $R seeds $SEEDS designs $DES row $ROW port $PORT lib $LIB out $OUT"
TA=(); [ "$TESTR" = 1 ] && TA=(--allow-test-R 1)
env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York TMPDIR="$TMPD" \
  R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null R_LIBS="$LIB" R_LIBS_USER="$LIB" BATON_DISABLE_KSNAP=1 \
  SLURM_CPUS_PER_TASK="$CPUS" SLURM_JOB_ID="$JID" R_PARALLEL_PORT="$PORT" P6R_PORT_REG="$REG" \
  PILOT_ROOT="$E2_PILOT" PILOT_F0_DIR="$E2_F0" PILOT_RESULTS="$TMPD/pilot_results_unused" \
  P6R_ROOT="$P6REP" P6R_E2_HARNESS="$P6R_E2_HARNESS" P6R_EXPECTED_LIB="$LIB" \
  Rscript "$P6REP/R/p6rep.R" --designs-file "$P6REP/out/designs_reported.rds" --out "$OUT" --mode "$MODE" --instrument "$INSTR" \
    --designs "$DES" --R "$R" --seeds "$SEEDS" --row "$ROW" "${TA[@]}"
