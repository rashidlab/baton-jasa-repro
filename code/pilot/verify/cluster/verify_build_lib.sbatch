#!/bin/bash
#SBATCH --job-name=stageV-verify-build
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --cpus-per-task=2
#SBATCH --mem=8G
#SBATCH --no-requeue
# verify_build_lib.sbatch -- the two verification libraries. COMPUTE NODE ONLY. NOT SUBMITTED. Submitted only by
# verify_submit.sh build (--time from the task table, worst case reserved by the budget admission).
#   $VERIFY_LIB_M4 = cp -a $P6R_LIB, evolveTrial replaced by 7565a17 + m4_nodropout.patch
#   $VERIFY_LIB_M1 = cp -a $E2_FROZEN_LIB, evolveTrial replaced by 422eb40 + m1_hybrid_weibull.patch
# Sources: staged/src/evolveTrial_{7565a17,422eb40}.tar.gz (git archive; md5 in the freeze), assembled by
# engine/build_verify_source.sh (md5 checks of every edited file). Gate -> $VERIFY/out/GATE-verify-lib.txt:
#   (1)(2) each copy equals its source library outside evolveTrial;
#   (3) M4 installed evolveTrial differs from the P6 library's only in run_simulation_pure (E2 fhash.R);
#   (4) M1 installed evolveTrial differs from the frozen library's only in compute_hybrid_oc_rcpp and the new
#       test hook hybrid_dgp_times_test_cpp;
#   (5) DESCRIPTION fields and formals: P6RecertEvolveTrialSHA + VerifyM4PatchMD5 (M4), VerifyM1PatchMD5 (M1),
#       random_dropout default TRUE.
set -euo pipefail
. /proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh
[ -n "${SLURM_JOB_ID:-}" ] || { echo "refusing: not a Slurm job" >&2; exit 2; }
[ "${SLURM_CPUS_ON_NODE:-unset}" = 2 ] || { echo "allocated cpus ${SLURM_CPUS_ON_NODE:-unset} != 2 (fail closed)" >&2; exit 2; }
p6r_modules
W=$(mktemp -d /tmp/verify_build.XXXXXX); trap 'rm -rf "$W"' EXIT
renv() { env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York MAKEFLAGS=-j2 \
  TMPDIR="$W" R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null R_LIBS="$LIB" R_LIBS_USER="$LIB" "$@"; }
for L in "$VERIFY_LIB_M4" "$VERIFY_LIB_M1"; do [ ! -e "$L" ] || [ -z "$(ls -A "$L")" ] || { echo "refusing: $L not empty" >&2; exit 2; }; done
mkdir -p "$W/pristine"
for c in 7565a17 422eb40; do
  f=$VERIFY/staged/src/evolveTrial_$c.tar.gz; want=$(verify_freeze_str "VERIFY_SRC_MD5_$c") || exit 2
  [ "$(md5sum < "$f" | cut -c1-32)" = "$want" ] || { echo "$f md5 mismatch" >&2; exit 2; }
  tar -xzf "$f" -C "$W/pristine"
done
"$VERIFY/engine/build_verify_source.sh" "$W/pristine" "$W/src"
mkdir -p "$VERIFY_LIB_M4" "$VERIFY_LIB_M1"
cp -a "$P6R_LIB/." "$VERIFY_LIB_M4/"; cp -a "$E2_FROZEN_LIB/." "$VERIFY_LIB_M1/"; chmod -R u+w "$VERIFY_LIB_M4" "$VERIFY_LIB_M1"
rm -rf "$VERIFY_LIB_M4/evolveTrial" "$VERIFY_LIB_M1/evolveTrial" "$VERIFY_LIB_M4"/00LOCK* "$VERIFY_LIB_M1"/00LOCK*
LIB=$VERIFY_LIB_M4 renv R CMD INSTALL --no-multiarch -l "$VERIFY_LIB_M4" "$W/src/evolveTrial_m4" > "$VERIFY/out/install_m4.log" 2>&1 || { echo "M4 install failed" >&2; exit 3; }
LIB=$VERIFY_LIB_M1 renv R CMD INSTALL --no-multiarch -l "$VERIFY_LIB_M1" "$W/src/evolveTrial_m1" > "$VERIFY/out/install_m1.log" 2>&1 || { echo "M1 install failed" >&2; exit 3; }
chmod -R a-w "$VERIFY_LIB_M4" "$VERIFY_LIB_M1"
FH=$E2_PILOT/cluster/fhash.R
hash() { LIB=$1 renv Rscript "$FH" installed evolveTrial | sed 's/ *\t */\t/; s/ *$//' | LC_ALL=C sort; }
fl() { (cd "$1" && find . -path ./evolveTrial -prune -o -type f -printf '%P %s\n' | LC_ALL=C sort | md5sum | cut -d' ' -f1); }
dif() { LC_ALL=C join -t $'\t' -a1 -a2 -e NA -o 0,1.2,2.2 "$1" "$2" | awk -F'\t' '$2!=$3{print $1}' | tr '\n' ' '; }
{
  echo "# GATE-verify-lib $(date -Is) host $(hostname -s) job $SLURM_JOB_ID"
  [ "$(fl "$P6R_LIB")" = "$(fl "$VERIFY_LIB_M4")" ] && echo "PASS copy M4 = P6 library outside evolveTrial" || echo "FAIL copy M4"
  [ "$(fl "$E2_FROZEN_LIB")" = "$(fl "$VERIFY_LIB_M1")" ] && echo "PASS copy M1 = frozen library outside evolveTrial" || echo "FAIL copy M1"
  hash "$P6R_LIB" > "$W/h.p6"; hash "$VERIFY_LIB_M4" > "$W/h.m4"; hash "$E2_FROZEN_LIB" > "$W/h.fz"; hash "$VERIFY_LIB_M1" > "$W/h.m1"
  d=$(dif "$W/h.p6" "$W/h.m4"); [ "$d" = "run_simulation_pure " ] && echo "PASS M4 differs from P6 only in run_simulation_pure" || echo "FAIL M4 function diff [$d]"
  d=$(dif "$W/h.fz" "$W/h.m1"); [ "$d" = "compute_hybrid_oc_rcpp hybrid_dgp_times_test_cpp " ] && echo "PASS M1 differs from frozen only in compute_hybrid_oc_rcpp + test hook" || echo "FAIL M1 function diff [$d]"
  LIB=$VERIFY_LIB_M4 renv L1="$VERIFY_LIB_M1" PM4="$VERIFY_M4_PATCH_MD5" PM1="$VERIFY_M1_PATCH_MD5" Rscript -e '
    d4 <- utils::packageDescription("evolveTrial", lib.loc = Sys.getenv("R_LIBS")); d1 <- utils::packageDescription("evolveTrial", lib.loc = Sys.getenv("L1"))
    f <- formals(evolveTrial::run_simulation_pure)
    ok <- identical(d4$P6RecertEvolveTrialSHA, "7565a17c625573d2a697d0d4a85efb2fa6c58ad9") && identical(d4$VerifyM4PatchMD5, Sys.getenv("PM4")) &&
      identical(d1$VerifyM1PatchMD5, Sys.getenv("PM1")) && is.null(d1$P6RecertEvolveTrialSHA) && identical(f$random_dropout, TRUE)
    cat(sprintf("%s build fields and random_dropout default\n", if (ok) "PASS" else "FAIL"))'
} > "$W/gate.txt" 2>&1 || true
nf=$(grep -c '^FAIL\|Error' "$W/gate.txt" || true); np=$(grep -c '^PASS' "$W/gate.txt" || true)
{ cat "$W/gate.txt"; [ "$nf" = 0 ] && [ "$np" = 5 ] && echo "GATE-verify-lib: PASS ($np checks)" || echo "GATE-verify-lib: FAIL ($np pass, $nf fail)"; } > "$VERIFY/out/GATE-verify-lib.txt"
cat "$VERIFY/out/GATE-verify-lib.txt"; grep -q '^GATE-verify-lib: PASS' "$VERIFY/out/GATE-verify-lib.txt"
