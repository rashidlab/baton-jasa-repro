#!/bin/bash
# stage_e2u.sh -- run LOCALLY (no R, no job): stage the E2u tree /proj/LAB/USER/e2_ll/e2u on the shared university cluster (as stage_e2c.sh).
#   pilot/e2u/cluster/stage_e2u.sh
# Writes ONLY under e2_ll/e2u: harness/pilot (PILOT_ROOT; includes pilot/e2c, whose freeze must be byte-identical to the
# committed E2c freeze, md5 = E2U_E2C_FREEZE_MD5), harness/docs (ruling, plan, E2u authorization if present, E2c primary
# readout), harness/results (stored F0 runs read by problems.R, copied on the shared university cluster from the E2 harness and sha256-checked
# against the local main tree), harness/HARNESS_MANIFEST, results/production (E2's three recorded inputs, sha256 = the
# freeze), out/, logs/, scratch/. Refuses any target outside e2_ll/e2u (breakage item 11) and refuses once any production
# unit is in the E2u ledger (the harness is then frozen). Never writes to e2_ll/e2c, the E2 trees, pilot_ll, the libraries
# or the live checkout.
set -euo pipefail
HERE=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
WT=$(CDPATH= cd -- "$HERE/../../.." && pwd)
MAIN=/home/USER/Downloads/adaptive-trial-bo-paper
HOST=anonymous@example.org; SSH=(ssh -o BatchMode=yes "$HOST"); RSH="ssh -o BatchMode=yes"
E2=/proj/LAB/USER/e2_ll; E2U=$E2/e2u; H=$E2U/harness
say() { echo "$(date -Is) stage_e2u: $*"; }
[ "$WT" != "$MAIN" ] || { echo "refusing: stage from the worktree, not the main tree" >&2; exit 2; }
# Item 11: every write target is under e2_ll/e2u and none is under e2_ll/e2c.
for t in "$E2U" "$H" "$E2U/results/production" "$E2U/scratch" "$E2U/out" "$E2U/logs"; do
  case "$t" in "$E2"/e2u|"$E2"/e2u/*) ;; *) echo "refusing: target $t outside $E2/e2u" >&2; exit 2;; esac
  case "$t" in *"/e2c"|*"/e2c/"*) echo "refusing: target $t under e2c" >&2; exit 2;; esac
done
FZ=$WT/pilot/e2u/E2U_FREEZE.md
want_c=$(sed -n 's/^E2U_E2C_FREEZE_MD5: //p' "$FZ")
[ "$(md5sum < "$WT/pilot/e2c/E2C_FREEZE.md" | cut -c1-32)" = "$want_c" ] || { echo "refusing: pilot/e2c/E2C_FREEZE.md md5 != E2U_E2C_FREEZE_MD5" >&2; exit 2; }
git -C "$WT" diff --quiet HEAD -- pilot/e2c/E2C_FREEZE.md || { echo "refusing: E2c freeze differs from HEAD" >&2; exit 2; }
"${SSH[@]}" "! grep -qP '\tunit_' $E2U/ledger.tsv 2>/dev/null" || { echo "refusing: a production unit is in $E2U/ledger.tsv" >&2; exit 2; }
DOCS=(docs/reviews/jasa_round1/HANDOFF-2026-10-24.md docs/reviews/jasa_round1/rev2-now/E2U-PLAN-2026-10-24.md
      docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24/run_policy.csv
      docs/reviews/jasa_round1/e2c-primary-analysis-2026-10-24/core_hours.csv)
[ -e "$WT/docs/reviews/jasa_round1/rev2-now/E2U_AUTHORIZATION.md" ] && DOCS+=(docs/reviews/jasa_round1/rev2-now/E2U_AUTHORIZATION.md)
"${SSH[@]}" "mkdir -p $H/pilot $H/results $E2U/results/production $E2U/scratch $E2U/out $E2U/logs"
rsync -a --delete -e "$RSH" --exclude 'results' --exclude 'results/' --exclude 'cluster/GATE-*' "$WT/pilot/" "$HOST:$H/pilot/"
for f in "${DOCS[@]}"; do "${SSH[@]}" "mkdir -p $H/$(dirname "$f")"; rsync -a -e "$RSH" "$WT/$f" "$HOST:$H/$f"; done
MAN=$(mktemp)
{
  echo "# HARNESS_MANIFEST (E2u) $(date -Is)"
  echo "# source worktree $WT"
  echo "# source HEAD $(git -C "$WT" rev-parse HEAD) branch $(git -C "$WT" rev-parse --abbrev-ref HEAD)"
  echo "# uncommitted pilot/ and docs changes vs HEAD (sha256 below are the record):"
  git -C "$WT" status --porcelain -- pilot "${DOCS[@]}" | sed 's/^/#   /'
  (cd "$WT" && { find pilot -path pilot/results -prune -o -type f ! -name 'GATE-*' -print; printf '%s\n' "${DOCS[@]}"; } | LC_ALL=C sort | xargs sha256sum)
} > "$MAN"
rsync -a -e "$RSH" "$MAN" "$HOST:$H/HARNESS_MANIFEST"; rm -f "$MAN"
"${SSH[@]}" "cd $H && grep -v '^#' HARNESS_MANIFEST | sha256sum -c --quiet && echo 'harness manifest verified on the shared university cluster:' \$(grep -vc '^#' HARNESS_MANIFEST) files, manifest sha256 \$(sha256sum HARNESS_MANIFEST | cut -c1-16)"
say "harness staged at $H"
STORED=(
  results/pipeline_v04_nosnap/cohortB_singlearm/cohortA_admissible_fut/cohortA_admissible_fut_warmstart_result.rds
  results/pipeline_v04_nosnap/cohortB_singlearm/cohortA_H0_fut/cohortA_H0_fut_warmstart_result.rds
  results/pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_admissible_fut/doublet_triplet_admissible_fut_warmstart_result.rds
  results/pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_admissible_fut/doublet_triplet_admissible_fut_feasible_designs.csv
  results/pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_admissible_fut/doublet_triplet_admissible_fut_summary.csv
  results/pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_admissible_fut/doublet_triplet_admissible_fut_best_design.csv
  results/pipeline_v04_nosnap/cohortB_multiarm/doublet_triplet_H0_fut/doublet_triplet_H0_fut_warmstart_result.rds
)
for f in "${STORED[@]}"; do
  want=$(sha256sum "$MAIN/$f" | cut -d' ' -f1)
  got=$("${SSH[@]}" "mkdir -p $H/$(dirname "$f") && cp -p $E2/harness/$f $H/$f && sha256sum $H/$f | cut -d' ' -f1")
  [ "$got" = "$want" ] || { echo "sha256 mismatch after staging $f" >&2; exit 3; }
  say "stored input $f sha256 ${want:0:16}"
done
for p in B_match_PB.json:B_MATCH_PB tuning_choice_ext.json:TUNING_CHOICE_EXT tuning_offsets_B.json:TUNING_OFFSETS_B; do
  f=${p%%:*}; want=$(sed -n "s/^E2U_INPUT_SHA256_${p#*:}: //p" "$FZ")
  got=$("${SSH[@]}" "[ -e $E2U/results/production/$f ] || cp -p $E2/results/production/$f $E2U/results/production/$f; sha256sum $E2U/results/production/$f | cut -d' ' -f1")
  [ "$got" = "$want" ] || { echo "E2 input $f sha256 $got != freeze $want" >&2; exit 3; }
  say "E2 input $f sha256 ${want:0:16} (= freeze)"
done
"${SSH[@]}" bash -s <<EOS
set -euo pipefail
h=\$(git -C /proj/LAB/USER/pilot_ll/f0 rev-parse HEAD); [ "\$h" = 1863cecb928eca56d4e52fe202542630568a5f35 ] || { echo "f0 HEAD \$h" >&2; exit 3; }
d=\$(git -C /proj/LAB/USER/pilot_ll/f0 status --porcelain --untracked-files=no | wc -l); [ "\$d" -eq 0 ] || { echo "f0 dirty" >&2; exit 3; }
echo "reused by path: f0 HEAD \$h clean; library $E2/R_libs_verify_m4; comparators /proj/LAB/USER/pilot_ll/R_libs_comp"
EOS
say done
