#!/bin/bash
# build_verify_source.sh -- assemble the verification engines from pristine evolveTrial commits plus the reviewed
# switch patches (branches verify/p6-nodropout and verify/hybrid-weibull hold the same diffs uncommitted; no commit
# is authorized). Writes only under <out-dir>.
#   build_verify_source.sh <evolveTrial git dir, or a dir holding pristine evolveTrial_7565a17/ and evolveTrial_422eb40/> <out-dir>
# Output trees (install each with R CMD INSTALL --no-multiarch -l <lib> <tree>):
#   evolveTrial_p6    7565a17 unchanged + P6RecertEvolveTrialSHA (the P6 library build; local reference only)
#   evolveTrial_m4    7565a17 + m4_nodropout.patch + P6RecertEvolveTrialSHA (so the frozen p6rep.R accepts it)
#                     + VerifyM4PatchMD5 + VerifyM4DriverMD5
#   evolveTrial_m1    422eb40 + m1_hybrid_weibull.patch + VerifyM1PatchMD5 (no P6 field: 422eb40 lineage)
set -euo pipefail
SRC=${1:?source}; OUT=${2:?out dir}; HERE=$(cd "$(dirname "$0")" && pwd)
P6_SHA=7565a17c625573d2a697d0d4a85efb2fa6c58ad9; FZ_SHA=422eb40
P6_DRIVER_MD5=dd36eaf7d58a1066721d06a1e77b268d          # R/simulation_driver.R at 7565a17
M4_DRIVER_MD5=54763b77b65793392c016d07c14acd7d          # after m4_nodropout.patch
M1_HTS_MD5=287a414977a3fd55ac07194b54e192fa             # src/hybrid_trial_sim.cpp after m1_hybrid_weibull.patch
M1_HSR_MD5=420fdfe61031b77f01a5995bd09a10aa             # R/hybrid_sim_rcpp.R after m1_hybrid_weibull.patch
for d in p6 m4 m1; do [ ! -e "$OUT/evolveTrial_$d" ] || { echo "refusing: $OUT/evolveTrial_$d exists" >&2; exit 2; }; mkdir -p "$OUT/evolveTrial_$d"; done
if git -C "$SRC" rev-parse --git-dir >/dev/null 2>&1; then
  for d in p6 m4; do git -C "$SRC" archive "$P6_SHA" | tar -x -C "$OUT/evolveTrial_$d"; done
  git -C "$SRC" archive "$FZ_SHA" | tar -x -C "$OUT/evolveTrial_m1"
else
  for d in p6 m4; do cp -a "$SRC/evolveTrial_7565a17/." "$OUT/evolveTrial_$d/"; done
  cp -a "$SRC/evolveTrial_422eb40/." "$OUT/evolveTrial_m1/"
fi
rm -f "$OUT"/evolveTrial_*/SMOKE_ET_SHA
m() { md5sum < "$1" | cut -c1-32; }
[ "$(m "$OUT/evolveTrial_p6/R/simulation_driver.R")" = "$P6_DRIVER_MD5" ] || { echo "base driver is not 7565a17" >&2; exit 3; }
(cd "$OUT/evolveTrial_m4" && patch -p1 --quiet < "$HERE/m4_nodropout.patch")
(cd "$OUT/evolveTrial_m1" && patch -p1 --quiet < "$HERE/m1_hybrid_weibull.patch")
[ "$(m "$OUT/evolveTrial_m4/R/simulation_driver.R")" = "$M4_DRIVER_MD5" ] || { echo "M4 driver md5 mismatch" >&2; exit 3; }
[ "$(m "$OUT/evolveTrial_m1/src/hybrid_trial_sim.cpp")" = "$M1_HTS_MD5" ] || { echo "M1 C++ md5 mismatch" >&2; exit 3; }
[ "$(m "$OUT/evolveTrial_m1/R/hybrid_sim_rcpp.R")" = "$M1_HSR_MD5" ] || { echo "M1 R wrapper md5 mismatch" >&2; exit 3; }
n=$({ diff -rq "$OUT/evolveTrial_p6" "$OUT/evolveTrial_m4" || true; } | wc -l)
[ "$n" = 1 ] || { echo "M4 tree: expected 1 differing file (driver; DESCRIPTION Version kept at 0.0.0.9001 for the P6 job header), found $n" >&2; exit 3; }
printf 'P6RecertEvolveTrialSHA: %s\n' "$P6_SHA" >> "$OUT/evolveTrial_p6/DESCRIPTION"
printf 'P6RecertEvolveTrialSHA: %s\nVerifyM4PatchMD5: %s\nVerifyM4DriverMD5: %s\n' "$P6_SHA" "$(m "$HERE/m4_nodropout.patch")" "$M4_DRIVER_MD5" >> "$OUT/evolveTrial_m4/DESCRIPTION"
printf 'VerifyM1PatchMD5: %s\nVerifyM1HtsMD5: %s\n' "$(m "$HERE/m1_hybrid_weibull.patch")" "$M1_HTS_MD5" >> "$OUT/evolveTrial_m1/DESCRIPTION"
echo "built p6 (7565a17), m4 (7565a17 + patch $(m "$HERE/m4_nodropout.patch")), m1 (422eb40 + patch $(m "$HERE/m1_hybrid_weibull.patch")) under $OUT"
