#!/bin/bash
# write_release_token.sh -- writes the Stage B PI release token $VERIFY/freeze/STAGEB_PI_RELEASE.txt (login node).
# Authority: PI ruling 2026-10-21j (docs/reviews/jasa_round1/2026-10-21j-pi-ruling-stageB-seamless-recal.md), which
# released Stage B for the ten single-arm/between-arm designs and the four seamless designs. Run by the coordinator
# only, after the Stage B build is deployed and its freeze is final: the token binds the md5 of the freeze as it is now,
# so any later freeze edit invalidates it (verify_policy.R verify_release_check). The token is one line:
#   PI-RELEASE stageB freeze_md5=<md5 of VERIFY_FREEZE.md> date=<YYYY-MM-DD>
# Refuses to overwrite an existing token.
set -euo pipefail
. "${VERIFY_ENV:-/proj/LAB/USER/e2_ll/harness_verify/cluster/verify_env.sh}"
[ ! -e "$VERIFY_RELEASE_TOKEN" ] || { echo "refused: $VERIFY_RELEASE_TOKEN exists ($(cat "$VERIFY_RELEASE_TOKEN"))" >&2; exit 2; }
M=$(md5sum < "$STAGEV_FREEZE" | cut -c1-32)
[[ "$M" =~ ^[0-9a-f]{32}$ ]] || { echo "freeze md5 unavailable" >&2; exit 2; }
printf 'PI-RELEASE stageB freeze_md5=%s date=%s\n' "$M" "$(date +%F)" > "$VERIFY_RELEASE_TOKEN"
cat "$VERIFY_RELEASE_TOKEN"
