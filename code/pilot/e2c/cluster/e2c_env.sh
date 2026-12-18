# e2c_env.sh -- paths and constants of E2c on the shared university cluster (PI ruling 2026-10-23b; pilot/e2c/E2C_FREEZE.md). Sourced by
# submit_e2c.sh (login node). E2c lives in its own tree /proj/LAB/USER/e2_ll/e2c (harness copy, results, scratch,
# ledger) and reuses BY PATH, read-only: the F0 worktree, comparator library and git sources of pilot_ll (as E2), the
# Tier 1 library R_libs_verify_m4, and the two deployed Tier 1 engine files.
E2=/proj/LAB/USER/e2_ll
E2C=$E2/e2c
export PILOT_LL=$E2C
export PILOT_LL_LIBROOT=/proj/LAB/USER/pilot_ll
export PILOT_LL_CEILING=2500
export PILOT_LL_FROZEN=$E2/R_libs_verify_m4          # = E2C_LIB (freeze); preflight asserts it
E2C_HERE=$(CDPATH= cd -- "$(dirname "${BASH_SOURCE[0]}")" && pwd)
. "$E2C_HERE/../../cluster/ll_env.sh"               # LL=$E2C, LL_PILOT=$E2C/harness/pilot, LL_FROZEN=$PILOT_LL_FROZEN, ...
export PILOT_E2C=1
export PILOT_E2C_FREEZE=$LL_PILOT/e2c/E2C_FREEZE.md
export PILOT_E2C_P6R=$E2/harness_p6recert/R/p6r_protocol.R     # Tier 1 RETUNE_P6R_PROTOCOL (md5 in the freeze)
export PILOT_E2C_M4S=$E2/harness_verify/R/verify_m4_switch.R   # Tier 1 RETUNE_M4_SWITCH (md5 in the freeze)
E2C_AUTH=$LL_HARNESS/docs/reviews/jasa_round1/rev2-now/E2C_AUTHORIZATION.md
E2C_AUTH_LINE='E2c campaign authorization: APPROVED (PI ruling 2026-10-23b)'
E2C_OUT=$E2C/out                                     # LIBCHECK-PASS.txt, SMOKE-PASS.txt, submission marker, admission log
# Budget: the reviewed Stage V library from its pinned copy (as Tier 1), with THIS program's freeze and ledger.
STAGEV=$E2C
STAGEV_FREEZE=$PILOT_E2C_FREEZE
STAGEV_LEDGER=$E2C/ledger.tsv
export STAGEV STAGEV_FREEZE STAGEV_LEDGER
E2C_BUDGET_LIB=$E2/harness_verify/cluster/stageV_budget_lib.pinned.sh
E2C_BUDGET_LIB_MD5=64d3b1c289cc0f9fdaed0c63e50fb689    # = VERIFY_BUDGET_LIB_MD5 (verify_env.sh), used by Tier 1
e2c_budget_lib() {
  [ "$(md5sum < "$E2C_BUDGET_LIB" | cut -c1-32)" = "$E2C_BUDGET_LIB_MD5" ] || { echo "pinned budget library md5 mismatch (fail closed)" >&2; return 2; }
  . "$E2C_BUDGET_LIB"
}
# Non-numeric freeze value (verify_env.sh verify_freeze_str): exactly one "<NAME>: <token>" line.
e2c_fz() {
  local n v; n=$(grep -c "^${1:?name}:" "$STAGEV_FREEZE" || true)
  [ "$n" = 1 ] || { echo "freeze has $n $1 lines (need 1)" >&2; return 2; }
  v=$(sed -n "s/^${1}:[[:space:]]*\([^[:space:]][^[:space:]]*\)[[:space:]]*\$/\1/p" "$STAGEV_FREEZE")
  [ -n "$v" ] || { echo "freeze $1 empty (fail closed)" >&2; return 2; }
  echo "$v"
}
# CPU binding of every E2c job = E2's (manifest Section 1, Task A benchmark).
E2C_BIND=(--hint=nomultithread --constraint=amd)
E2C_EXP_BASE="PILOT_LL=$PILOT_LL,PILOT_LL_LIBROOT=$PILOT_LL_LIBROOT,PILOT_LL_CEILING=$PILOT_LL_CEILING,PILOT_LL_FROZEN=$PILOT_LL_FROZEN,PILOT_E2C=1,PILOT_E2C_FREEZE=$PILOT_E2C_FREEZE,PILOT_E2C_P6R=$PILOT_E2C_P6R,PILOT_E2C_M4S=$PILOT_E2C_M4S"
