# recal_env.sh -- paths of the Stage II seamless recalibration (SEAMLESS-FEASIBILITY-PLAN.md Section 4; rulings
# 2026-10-21j and 2026-10-21k). NOT DEPLOYED. Sources the verification program's env (M1 library, F0 worktree, pinned
# budget library, p6r_modules) read-only, then points the budget library at THIS program's freeze and ledger.
# Deploy: pilot/recal copied to $E2/harness_recal (R/, cluster/, staged/, tests/, RECAL_FREEZE.md); writes only under
# $RECAL. Certification reuses the Stage I driver $FEAS/R/seamless_screen.R read-only (harness_feas, deployed).
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
RECAL=$E2/harness_recal
FEAS=$E2/harness_feas                      # Stage I harness: R/seamless_screen.R (certification driver), read-only
STAGEV=$RECAL
STAGEV_FREEZE=$RECAL/RECAL_FREEZE.md       # STAGEV_TOTAL_CAP_CORE_H: 250.0 and the phase sizes
STAGEV_LEDGER=$RECAL/ledger.tsv            # separate ledger; never the verification or feasibility program's
RECAL_EXTRA_LIBS=${RECAL_EXTRA_LIBS:-}     # empty unless `recal_submit.sh libcheck` shows tidyverse is not resolvable
export STAGEV STAGEV_FREEZE STAGEV_LEDGER
