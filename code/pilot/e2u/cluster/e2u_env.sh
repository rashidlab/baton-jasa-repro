# e2u_env.sh -- paths and constants of E2u on the shared university cluster (PI ruling 2026-10-24; pilot/e2u/E2U_FREEZE.md). Sourced by
# submit_e2u.sh (login node). E2u lives in its own tree /proj/LAB/USER/e2_ll/e2u (harness copy, results, scratch,
# ledger) and reuses BY PATH, read-only, exactly what E2c reuses (e2c_env.sh): the F0 worktree, comparator library and git
# sources of pilot_ll, the Tier 1 library R_libs_verify_m4, and the two deployed Tier 1 engine files. Nothing under e2_ll/e2c
# is read or written.
E2=/proj/LAB/USER/e2_ll
E2U=$E2/e2u
export PILOT_LL=$E2U
export PILOT_LL_LIBROOT=/proj/LAB/USER/pilot_ll
export PILOT_LL_CEILING=1200
export PILOT_LL_FROZEN=$E2/R_libs_verify_m4          # = E2C_LIB (E2c freeze); preflight asserts it
E2U_HERE=$(CDPATH= cd -- "$(dirname "${BASH_SOURCE[0]}")" && pwd)
. "$E2U_HERE/../../cluster/ll_env.sh"               # LL=$E2U, LL_PILOT=$E2U/harness/pilot, LL_FROZEN=$PILOT_LL_FROZEN, ...
# E2c engine (E2u requires PILOT_E2C=1): the staged copy of the E2c freeze, unchanged (md5 = E2U_E2C_FREEZE_MD5).
export PILOT_E2C=1
export PILOT_E2C_FREEZE=$LL_PILOT/e2c/E2C_FREEZE.md
export PILOT_E2C_P6R=$E2/harness_p6recert/R/p6r_protocol.R     # Tier 1 RETUNE_P6R_PROTOCOL (md5 in the E2c freeze)
export PILOT_E2C_M4S=$E2/harness_verify/R/verify_m4_switch.R   # Tier 1 RETUNE_M4_SWITCH (md5 in the E2c freeze)
export PILOT_E2U=1
export PILOT_E2U_FREEZE=$LL_PILOT/e2u/E2U_FREEZE.md
E2U_AUTH=$LL_HARNESS/docs/reviews/jasa_round1/rev2-now/E2U_AUTHORIZATION.md
E2U_AUTH_LINE='E2u ablation authorization: APPROVED (PI ruling 2026-10-24, HANDOFF-2026-10-24 Section 8)'
E2U_OUT=$E2U/out                                     # LIBCHECK-PASS.txt, SMOKE-PASS.txt, submission marker, admission log
# Budget: the reviewed Stage V library from its pinned copy (as E2c), with THIS program's freeze and ledger.
STAGEV=$E2U
STAGEV_FREEZE=$PILOT_E2U_FREEZE
STAGEV_LEDGER=$E2U/ledger.tsv
export STAGEV STAGEV_FREEZE STAGEV_LEDGER
E2U_BUDGET_LIB=$E2/harness_verify/cluster/stageV_budget_lib.pinned.sh
E2U_BUDGET_LIB_MD5=64d3b1c289cc0f9fdaed0c63e50fb689    # = E2C_BUDGET_LIB_MD5 (e2c_env.sh)
e2u_budget_lib() {
  [ "$(md5sum < "$E2U_BUDGET_LIB" | cut -c1-32)" = "$E2U_BUDGET_LIB_MD5" ] || { echo "pinned budget library md5 mismatch (fail closed)" >&2; return 2; }
  . "$E2U_BUDGET_LIB"
}
# Non-numeric freeze value: exactly one "<NAME>: <token>" line in <file> (default the E2u freeze).
e2u_fz() {
  local f=${2:-$STAGEV_FREEZE} n v; n=$(grep -c "^${1:?name}:" "$f" || true)
  [ "$n" = 1 ] || { echo "freeze $f has $n $1 lines (need 1)" >&2; return 2; }
  v=$(sed -n "s/^${1}:[[:space:]]*\([^[:space:]][^[:space:]]*\)[[:space:]]*\$/\1/p" "$f")
  [ -n "$v" ] || { echo "freeze $1 empty (fail closed)" >&2; return 2; }
  echo "$v"
}
# CPU binding of every E2u job = E2c's.
E2U_BIND=(--hint=nomultithread --constraint=amd)
E2U_EXP_BASE="PILOT_LL=$PILOT_LL,PILOT_LL_LIBROOT=$PILOT_LL_LIBROOT,PILOT_LL_CEILING=$PILOT_LL_CEILING,PILOT_LL_FROZEN=$PILOT_LL_FROZEN,PILOT_E2C=1,PILOT_E2C_FREEZE=$PILOT_E2C_FREEZE,PILOT_E2C_P6R=$PILOT_E2C_P6R,PILOT_E2C_M4S=$PILOT_E2C_M4S,PILOT_E2U=1,PILOT_E2U_FREEZE=$PILOT_E2U_FREEZE"
# Smoke-pass identity: the harness manifest without the two files the coordinator edits after the smoke (the freeze's status
# line, the authorization), and the freeze's machine-readable lines without E2U_FREEZE_STATUS. Production requires both to
# equal the smoke-tested values.
e2u_core_sha() { grep -v '^#' "$LL_HARNESS/HARNESS_MANIFEST" | grep -v -e ' pilot/e2u/E2U_FREEZE.md$' -e ' docs/reviews/jasa_round1/rev2-now/E2U_AUTHORIZATION.md$' | sha256sum | cut -c1-64; }
e2u_fzlines_sha() { grep -E '^(E2U|STAGEV)_[A-Z0-9_]+: ' "$PILOT_E2U_FREEZE" | grep -v '^E2U_FREEZE_STATUS:' | sha256sum | cut -c1-64; }
