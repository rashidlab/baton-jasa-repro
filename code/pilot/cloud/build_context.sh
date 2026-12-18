#!/bin/bash
# build_context.sh -- assemble the Docker build context for the cloud portability prototype (PI ruling 2026-10-21m
# Part 2). Reads only; writes only under <ctx dir> (default ~/pilot_r1/cloud/ctx, outside the repo).
#   build_context.sh [ctx dir]
# Contents (every item is checked by md5 or git sha; any mismatch stops):
#   engine/      evolveTrial_p6, evolveTrial_m4, evolveTrial_m1 from pilot/verify/engine/build_verify_source.sh (the
#                exact script the shared university cluster's verify_build_lib.sbatch ran), plus evolveTrial_422eb40 (pristine, for the
#                E2 frozen library used by equiv 1-4)
#   BATON/       git archive of BATON tag v0.4.0 (R/, src/, NAMESPACE identical to 4f313af, the commit the frozen
#                the shared university cluster library matches 108/108 by function hash)
#   f0/          a git repository whose HEAD is the F0 commit 1863cecb (shallow fetch), clean worktree
#   harness/     git archive HEAD of pilot/R, pilot/p6recert, pilot/verify, pilot/cloud (md5 of every file the
#                the shared university cluster runs recorded is checked below), plus pilot/p6recert/staged/params (the ten staged parameter
#                files, located locally by the md5 the P6 staging record holds)
set -euo pipefail
CTX=${1:-$HOME/pilot_r1/cloud/ctx}
REPO=$HOME/Downloads/atbo-cluster
ET=$HOME/research/evolveTrial
BATON=$HOME/research/BATON
PAPER=$HOME/Downloads/adaptive-trial-bo-paper
F0_SHA=1863cecb928eca56d4e52fe202542630568a5f35
[ ! -e "$CTX" ] || { echo "refusing: $CTX exists" >&2; exit 2; }
mkdir -p "$CTX"/{engine,BATON,harness}
m() { md5sum < "$1" | cut -c1-32; }

# 1. evolveTrial engines, exactly as on the shared university cluster
"$REPO/pilot/verify/engine/build_verify_source.sh" "$ET" "$CTX/engine"
mkdir -p "$CTX/engine/evolveTrial_422eb40"; git -C "$ET" archive 422eb40 | tar -x -C "$CTX/engine/evolveTrial_422eb40"
rm -f "$CTX/engine/evolveTrial_422eb40/SMOKE_ET_SHA"
# the m4 tree must equal branch verify/p6-nodropout (58a4850) in every source file except DESCRIPTION build fields
d=$(mktemp -d); git -C "$ET" archive 58a4850 | tar -x -C "$d"; rm -f "$d/SMOKE_ET_SHA"
n=$({ diff -rq "$d" "$CTX/engine/evolveTrial_m4" || true; } | { grep -v DESCRIPTION || true; } | wc -l)
[ "$n" = 0 ] || { echo "m4 tree differs from verify/p6-nodropout 58a4850 outside DESCRIPTION ($n files)" >&2; exit 3; }
rm -rf "$d"

# 2. BATON v0.4.0
git -C "$BATON" archive v0.4.0 | tar -x -C "$CTX/BATON"
for p in R src NAMESPACE DESCRIPTION; do
  [ -z "$(git -C "$BATON" diff --stat 4f313af v0.4.0 -- "$p")" ] || { echo "BATON v0.4.0 differs from 4f313af in $p" >&2; exit 3; }
done
rm -f "$CTX/BATON"/*.tar.gz; rm -rf "$CTX/BATON/..Rcheck"

# 3. F0 worktree at 1863cecb (a real git repo so f0_check_worktree's rev-parse/status checks run unchanged)
git init -q "$CTX/f0"
git -C "$CTX/f0" fetch -q --depth 1 "file://$PAPER" "$F0_SHA"
GIT_LFS_SKIP_SMUDGE=1 git -C "$CTX/f0" -c advice.detachedHead=false checkout -q FETCH_HEAD   # LFS objects (archived results) stay pointers; the simulator code does not read them
[ "$(git -C "$CTX/f0" rev-parse HEAD)" = "$F0_SHA" ] || { echo "F0 HEAD mismatch" >&2; exit 3; }

# 4. harness files (committed versions) and their the shared university cluster md5s (verify_manifest.txt and rows.csv src_md5)
git -C "$REPO" archive HEAD pilot/R pilot/p6recert pilot/verify | tar -x -C "$CTX/harness"
cp -a "$REPO/pilot/cloud" "$CTX/harness/pilot/cloud"          # this prototype (uncommitted by rule)
H=$CTX/harness/pilot
while read -r f want; do
  [ "$(m "$H/$f")" = "$want" ] || { echo "harness $f md5 $(m "$H/$f") != the shared university cluster $want" >&2; exit 3; }
done <<'EOF'
p6recert/R/p6rep.R cdf8deecd23d1e39a5373985e7a3fd8d
verify/R/verify_m4_run.R 8343152f907e641f235df5e4439e4c6f
verify/R/verify_m4_switch.R 405f7d60e1a4be532821e3ba603227bc
verify/R/verify_policy.R 2da1288d643a8503c0be944639a59cab
verify/engine/m4_nodropout.patch 83de2c8b2de1902630eddf00c334b508
EOF
while read -r f want; do                                   # 8-character prefixes recorded in the shared university cluster rows.csv
  [ "$(m "$H/$f" | cut -c1-8)" = "$want" ] || { echo "harness $f md5 prefix != the shared university cluster $want" >&2; exit 3; }
done <<'EOF'
R/job_header.R 3b91203d
R/evaluator.R ae04bd54
R/problems.R cca455a3
p6recert/R/p6r_protocol.R 52d2b43c
p6recert/R/p6rep_protocol.R e364089f
EOF
mkdir -p "$H/p6recert/staged/params"
while read -r sid want; do
  src=$(find "$PAPER/results" "$HOME/Downloads/atbo-r1-fix/results" -name "${sid}_best_design.csv" -print0 2>/dev/null |
        xargs -0 md5sum | awk -v w="$want" '$1==w && !f{print $2; f=1}')
  [ -n "$src" ] || { echo "no local ${sid}_best_design.csv with md5 $want" >&2; exit 3; }
  cp "$src" "$H/p6recert/staged/params/${sid}_best_design.csv"; echo "params $sid <- $src"
done <<'EOF'
cohortA_H0_fut 35fea2a655b91bc4d3cd7d8a011f11d8
cohortA_admissible_fut 5cc09f665b606ddbff2503b66dd13a8f
cohortA_minimax_fut 8e94b628a77e30fef8a09ef0ea47827a
cohortA_admissible_EN_fut 2a4d4729faff26889726673669c861fe
doublet_triplet_H0_fut 6b476076e576facc99bafd5774ced963
doublet_triplet_admissible_fut 9f4e3187d8788a0c1931d930af6cb219
doublet_triplet_minimax_fut 6fa1d7086ffadf2106497b233f1e4449
doublet_triplet_admissible_EN_fut 4469975ca6514c91488a36b739c1a818
doublet_triplet_admissible_N_fut f36640c71ec1db10c686ca8942628222
doublet_triplet_balanced_fut 882e429fe1cfdd2ae603a113996227be
EOF
{ echo "# build context provenance $(date -Is)"
  echo "evolveTrial_p6/m4 base 7565a17c625573d2a697d0d4a85efb2fa6c58ad9; m4 = + m4_nodropout.patch $(m "$H/verify/engine/m4_nodropout.patch") (= verify/p6-nodropout 58a4850)"
  echo "evolveTrial_m1 422eb40 + m1_hybrid_weibull.patch $(m "$H/verify/engine/m1_hybrid_weibull.patch"); evolveTrial_422eb40 pristine"
  echo "BATON v0.4.0 $(git -C "$BATON" rev-parse v0.4.0^{commit}) (R/ src/ NAMESPACE DESCRIPTION identical to 4f313af)"
  echo "F0 $F0_SHA"
  echo "harness atbo-cluster HEAD $(git -C "$REPO" rev-parse HEAD) (pilot/R, pilot/p6recert, pilot/verify); pilot/cloud working copy"
  echo "m4 evolveTrial/R/simulation_driver.R $(m "$CTX/engine/evolveTrial_m4/R/simulation_driver.R")"
} > "$CTX/CONTEXT_PROVENANCE.txt"
cat "$CTX/CONTEXT_PROVENANCE.txt"
