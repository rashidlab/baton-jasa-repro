#!/bin/bash
# stageB_refuse.sh -- Stage B release gate (login node), called by verify_submit.sh before any Stage B step. PI ruling
# 2026-10-21j released Stage B; the refusal stays for a missing, malformed or stale release token. Exit 0 only when
# verify_policy.R verify_release_check() accepts $VERIFY_RELEASE_TOKEN against the current freeze (the same check
# the Stage B workers repeat on the compute node); exit 2 otherwise.
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
if [ ! -f "$VERIFY_RELEASE_TOKEN" ]; then echo "Stage B REFUSED: no PI release token ($VERIFY_RELEASE_TOKEN)" >&2; exit 2; fi
command -v Rscript > /dev/null 2>&1 || module load r/4.5.0 > /dev/null 2>&1 || true
VR="$VERIFY" TK="$VERIFY_RELEASE_TOKEN" FZ="$STAGEV_FREEZE" Rscript -e 'source(file.path(Sys.getenv("VR"), "R", "verify_policy.R"))' \
        -e 'verify_release_check(Sys.getenv("TK"), Sys.getenv("FZ"))' > /dev/null \
  || { echo "Stage B REFUSED: release token not valid for the current freeze ($VERIFY_RELEASE_TOKEN)" >&2; exit 2; }
echo "Stage B release token valid: $(cat "$VERIFY_RELEASE_TOKEN")"
