# retune_env.sh -- paths of the tier 1 retune (RETUNE-ALL-MANIFEST.md eb05ef6c; PI rulings 2026-10-21k, 21l, 21m).
# NOT DEPLOYED. Sources the verification program's env read-only (M4 library, F0 worktree, pinned budget library,
# p6r_modules, P6 harness), then points the budget library at THIS program's freeze and ledger.
# Deploy: pilot/retune copied to $E2/harness_retune (R/, cluster/, staged/, tests/, RETUNE_T1_FREEZE.md); writes only
# under $RETUNE. Engine files are sourced unchanged from the deployed harnesses: $P6R/R/p6r_protocol.R (E2 recert
# harness) and $VERIFY/R/verify_m4_switch.R (verification harness); md5 checked against the freeze by every task.
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
RETUNE=$E2/harness_retune
RETUNE_LIB=$VERIFY_LIB_M4                       # evolveTrial 7565a17 + m4_nodropout.patch; BATON 0.4.0 expected here (libcheck)
RETUNE_BATON_LIB=${RETUNE_BATON_LIB:-$RETUNE_LIB}   # library BATON loads from; its version must equal the freeze line
                                                # RETUNE_BATON_VERSION (default 0.4.0, ruling 21n Decision A; ruling 21o may change both)
RETUNE_P6R_PROTOCOL=$P6R/R/p6r_protocol.R
RETUNE_M4_SWITCH=$VERIFY/R/verify_m4_switch.R
RETUNE_EXTRA_LIBS=${RETUNE_EXTRA_LIBS:-}        # empty unless `retune_submit.sh libcheck` shows tidyverse is not resolvable
                                                # (then /proj/LAB/USER/pilot_ll/R_libs_comp, appended AFTER the M4 library)
STAGEV=$RETUNE
STAGEV_FREEZE=$RETUNE/RETUNE_T1_FREEZE.md       # STAGEV_TOTAL_CAP_CORE_H: 3400.0 and the phase sizes
STAGEV_LEDGER=$RETUNE/ledger.tsv                # own ledger; never another program's
export STAGEV STAGEV_FREEZE STAGEV_LEDGER
