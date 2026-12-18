#!/bin/bash
#SBATCH --job-name=p6r_build
#SBATCH --account=rc_ACCOUNT_pi
#SBATCH --partition=general
#SBATCH --nice=0
#SBATCH --cpus-per-task=4
#SBATCH --mem=8G
#SBATCH --time=01:00:00
# build_lib.sbatch -- E2 P6 recert library. COMPUTE NODE ONLY:
#   sbatch -o $P6R/logs/build_%j.log $P6R/cluster/build_lib.sbatch
# cp -a the frozen E2 library (BATON 0.4.0 + evolveTrial 422eb40) -> R_libs_p6recert; delete its evolveTrial;
# R CMD INSTALL evolveTrial 7565a17 with DESCRIPTION field P6RecertEvolveTrialSHA appended to a temporary copy.
# Gate -> $P6R/out/GATE-lib.txt: (1) copy equals frozen outside evolveTrial; (2) BATON installed function hashes
# identical to the frozen library's (0.4.0); (3) evolveTrial installed == git 7565a17 R/ (all functions);
# (4) new evolveTrial differs from frozen 422eb40 only in run_simulation_pure; (5) versions, build field, formals.
set -euo pipefail
. /proj/LAB/USER/e2_ll/harness_p6recert/cluster/p6r_env.sh
[ -n "${SLURM_JOB_ID:-}" ] || { echo "refusing: not a Slurm job" >&2; exit 2; }
[ "$(cat "$P6R_ET_SRC/SMOKE_ET_SHA")" = "$P6_ET_SHA" ] || { echo "staged source is not $P6_ET_SHA" >&2; exit 2; }
p6r_modules
W=$(mktemp -d /tmp/p6r_build.XXXXXX); trap 'rm -rf "$W"' EXIT
renv() { env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 TZ=America/New_York MAKEFLAGS=-j4 \
  TMPDIR="$W" R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null R_LIBS="$LIB" R_LIBS_USER="$LIB" "$@"; }

if [ -e "$P6R_LIB" ] && [ -n "$(ls -A "$P6R_LIB" 2>/dev/null)" ]; then echo "refusing: $P6R_LIB not empty" >&2; exit 2; fi
mkdir -p "$P6R_LIB"; cp -a "$E2_FROZEN_LIB/." "$P6R_LIB/"
rm -rf "$P6R_LIB/evolveTrial" "$P6R_LIB"/00LOCK*
cp -a "$P6R_ET_SRC" "$W/evolveTrial"; rm -f "$W/evolveTrial/SMOKE_ET_SHA"
printf 'P6RecertEvolveTrialSHA: %s\n' "$P6_ET_SHA" >> "$W/evolveTrial/DESCRIPTION"
LIB=$P6R_LIB renv R CMD INSTALL --no-multiarch -l "$P6R_LIB" "$W/evolveTrial" > "$W/install_ET.log" 2>&1 \
  || { tail -40 "$W/install_ET.log" >&2; echo "evolveTrial install failed" >&2; exit 3; }
cp "$W/install_ET.log" "$P6R/out/install_evolveTrial_7565a17.log"
chmod -R a-w "$P6R_LIB"   # read-only from here on (breakage 2: nothing may reinstall into it)

FH=$E2_PILOT/cluster/fhash.R
hash() { LIB=$1 renv Rscript "$FH" "$2" "$3" | sed 's/ *\t */\t/; s/ *$//' | LC_ALL=C sort; }
{
  echo "# GATE-lib $(date -Is) host $(hostname) job $SLURM_JOB_ID lib $P6R_LIB from $E2_FROZEN_LIB + evolveTrial $P6_ET_SHA"
  a=$(cd "$E2_FROZEN_LIB" && find . -path ./evolveTrial -prune -o -type f -printf '%P %s %T@\n' | LC_ALL=C sort | md5sum | cut -d' ' -f1)
  b=$(cd "$P6R_LIB" && find . -path ./evolveTrial -prune -o -type f -printf '%P %s %T@\n' | LC_ALL=C sort | md5sum | cut -d' ' -f1)
  [ "$a" = "$b" ] && echo "PASS copy: R_libs_p6recert equals frozen outside evolveTrial" || echo "FAIL copy: $b != $a"
  hash "$E2_FROZEN_LIB" installed BATON > "$W/B.frozen"; hash "$P6R_LIB" installed BATON > "$W/B.new"
  n=$(wc -l < "$W/B.new"); cmp -s "$W/B.frozen" "$W/B.new" && [ "$n" -gt 0 ] && echo "PASS hash BATON: $n functions identical to frozen 0.4.0" || echo "FAIL hash BATON vs frozen"
  hash "$P6R_LIB" installed evolveTrial > "$W/E.inst"; hash "$P6R_LIB" source "$P6R_ET_SRC/R" > "$W/E.src"
  ni=$(wc -l < "$W/E.inst"); ns=$(wc -l < "$W/E.src"); m=$(LC_ALL=C join -t $'\t' "$W/E.inst" "$W/E.src" | awk -F'\t' '$2==$3' | wc -l)
  [ "$ni" -gt 0 ] && [ "$m" -eq "$ns" ] && [ "$ni" -eq "$ns" ] && echo "PASS hash evolveTrial: installed $ni, source 7565a17 $ns, matched $m" || echo "FAIL hash evolveTrial: installed $ni source $ns matched $m"
  hash "$E2_FROZEN_LIB" installed evolveTrial > "$W/E.frozen"
  dif=$(LC_ALL=C join -t $'\t' -a1 -a2 -e NA -o 0,1.2,2.2 "$W/E.frozen" "$W/E.inst" | awk -F'\t' '$2!=$3{print $1}' | tr '\n' ' ')
  [ "$dif" = "run_simulation_pure " ] && echo "PASS diff vs frozen 422eb40: only run_simulation_pure differs" || echo "FAIL diff vs frozen: [$dif]"
  cp "$W/E.inst" "$P6R/out/GATE-hash-evolveTrial-installed.tsv"; cp "$W/B.new" "$P6R/out/GATE-hash-BATON-installed.tsv"
  LIB=$P6R_LIB renv Rscript -e '
    lib <- Sys.getenv("R_LIBS"); de <- utils::packageDescription("evolveTrial", lib.loc = lib); db <- utils::packageDescription("BATON", lib.loc = lib)
    f <- formals(evolveTrial::run_simulation_pure)
    ok <- identical(de$P6RecertEvolveTrialSHA, "7565a17c625573d2a697d0d4a85efb2fa6c58ad9") && identical(de$Version, "0.0.0.9001") &&
      identical(db$Version, "0.4.0") && "looks_stop_at_final" %in% names(f) &&
      dirname(find.package("evolveTrial")) == normalizePath(lib) && dirname(find.package("BATON")) == normalizePath(lib)
    cat(sprintf("%s versions: evolveTrial %s build %s @ %s; BATON %s @ %s; looks_stop_at_final default %s\n", if (ok) "PASS" else "FAIL",
      de$Version, de$P6RecertEvolveTrialSHA, find.package("evolveTrial"), db$Version, find.package("BATON"), deparse(f$looks_stop_at_final)))'
} > "$W/gate.txt" 2>&1 || true
FAIL=0; grep -q '^FAIL\|Error' "$W/gate.txt" && FAIL=1
n_pass=$(grep -c '^PASS' "$W/gate.txt" || true)
{ cat "$W/gate.txt"; [ $FAIL -eq 0 ] && echo "GATE-lib: PASS ($n_pass checks) evolveTrial $P6_ET_SHA BATON 0.4.0 (frozen copy)" || echo "GATE-lib: FAIL"; } > "$P6R/out/GATE-lib.txt"
cat "$P6R/out/GATE-lib.txt"
exit $FAIL
