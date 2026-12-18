# feas_env.sh -- paths of the Stage I seamless feasibility screen (ruling 2026-10-21j; SEAMLESS-FEASIBILITY-PLAN.md
# Section 3). NOT DEPLOYED. Sources the verification program's env (Stage A M1 library, F0 worktree, pinned budget
# library, p6r_modules) read-only, then points the budget library at THIS program's freeze and ledger.
# Deploy: pilot/feas copied to $E2/harness_feas (R/, cluster/, design/, FEAS_FREEZE.md); writes only under $FEAS.
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
FEAS=$E2/harness_feas
STAGEV=$FEAS
STAGEV_FREEZE=$FEAS/FEAS_FREEZE.md        # STAGEV_TOTAL_CAP_CORE_H: 55.0 and the phase sizes
STAGEV_LEDGER=$FEAS/ledger.tsv            # separate ledger; never the verification program's
export STAGEV STAGEV_FREEZE STAGEV_LEDGER
