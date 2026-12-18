# verify_env.sh -- paths and constants of the corrective-verification program (PI ruling 2026-10-21d). NOT DEPLOYED.
# Reuses the P6 verification harness read-only (p6rep_env.sh -> p6r_env.sh: P6 library, E2 frozen library, F0
# worktree, staging record). Writes ONLY under $VERIFY and the two new libraries.
. /proj/LAB/USER/e2_ll/harness_p6reported/cluster/p6rep_env.sh
VERIFY=$E2/harness_verify                       # this harness (pilot/verify copied here): R/, engine/, cluster/, freeze/, staged/, out/, logs/, ports/
VERIFY_LIB_M4=$E2/R_libs_verify_m4              # copy of $P6R_LIB with evolveTrial = 7565a17 + m4_nodropout.patch
VERIFY_LIB_M1=$E2/R_libs_verify_m1              # copy of $E2_FROZEN_LIB with evolveTrial = 422eb40 + m1_hybrid_weibull.patch
VERIFY_M4_PATCH_MD5=83de2c8b2de1902630eddf00c334b508
VERIFY_M1_PATCH_MD5=d12a0e20901ab56f23b675ea91ed56e9
VERIFY_DESIGNS_SRC=$P6REP/out/designs_reported.rds   # md5 is recorded in the freeze (VERIFY_DESIGNS_SRC_MD5, filled before Stage A)
# Budget: the reviewed Stage V library, sourced from a PINNED copy, with this program's own freeze file and ledger.
# The library reads STAGEV_* names; here they point at the verification program's files, never at Stage V's.
STAGEV=$VERIFY                                   # the library's root variable (it reads $STAGEV/freeze/stageV_tasks.tsv only in functions this program does not call)
STAGEV_FREEZE=$VERIFY/freeze/VERIFY_FREEZE.md    # budget lines "STAGEV_<NAME>: <value>" of THIS program (85.0 core-h ceiling)
STAGEV_LEDGER=$VERIFY/ledger.tsv                 # every verification-program Slurm job id
VERIFY_BUDGET_LIB=$VERIFY/cluster/stageV_budget_lib.pinned.sh
VERIFY_BUDGET_LIB_MD5=64d3b1c289cc0f9fdaed0c63e50fb689   # = pilot/stageV/cluster/stageV_budget_lib.sh at commit 9de74d7d (round 5b, committed); copy is byte-identical
VERIFY_RELEASE_TOKEN=$VERIFY/freeze/STAGEB_PI_RELEASE.txt  # does not exist; written only after the PI releases Stage B
VERIFY_CPUS=19
verify_budget_lib() {
  [ "$(md5sum < "$VERIFY_BUDGET_LIB" | cut -c1-32)" = "$VERIFY_BUDGET_LIB_MD5" ] || { echo "pinned budget library md5 mismatch (fail closed)" >&2; return 2; }
  . "$VERIFY_BUDGET_LIB"
}
# Non-numeric freeze value: exactly one line "<NAME>: <token>" (token without spaces) in the freeze; prints it.
verify_freeze_str() {
  local n v; n=$(grep -c "^${1:?name}:" "$STAGEV_FREEZE" || true)
  [ "$n" = 1 ] || { echo "freeze has $n $1 lines (need 1)" >&2; return 2; }
  v=$(sed -n "s/^${1}:[[:space:]]*\([^[:space:]][^[:space:]]*\)[[:space:]]*\$/\1/p" "$STAGEV_FREEZE")
  [ -n "$v" ] && [ "$v" != TBD ] || { echo "freeze $1 not filled in (fail closed)" >&2; return 2; }
  echo "$v"
}
