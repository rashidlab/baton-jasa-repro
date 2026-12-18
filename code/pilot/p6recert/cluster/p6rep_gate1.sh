#!/bin/bash
# Gate 1 (p6-reported-designs-prelaunch Section 6.1): the recert library as it is NOW, read-only checks only.
#   (a) build field 7565a17 and looks_stop_at_final default; (b) installed evolveTrial function hashes equal the
#   7565a17 source hashes and the hashes recorded at the library gate (GATE-hash-evolveTrial-installed.tsv);
#   BATON installed hashes equal the recorded ones and the frozen 0.4.0 copy; (c) no writable file or dir in the library.
# Output: $P6REP/out/GATE1-lib.txt
set -uo pipefail
. /proj/LAB/USER/e2_ll/harness_p6reported/cluster/p6rep_env.sh
p6r_modules
O=$P6REP/out/GATE1-lib.txt; W=$(mktemp -d); FH=$E2_PILOT/cluster/fhash.R
renv() { env -i HOME="$HOME" PATH="$PATH" LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" LANG=C.UTF-8 R_ENVIRON_USER=/dev/null R_PROFILE_USER=/dev/null R_LIBS="$LIB" R_LIBS_USER="$LIB" "$@"; }
hash() { LIB=$1 renv Rscript "$FH" "$2" "$3" | sed 's/ *\t */\t/; s/ *$//' | LC_ALL=C sort; }
{
echo "# GATE1-lib $(date -Is) host $(hostname -s) lib $P6R_LIB"
b=$(LIB=$P6R_LIB renv Rscript -e 'd <- packageDescription("evolveTrial"); cat(d$P6RecertEvolveTrialSHA, deparse(formals(evolveTrial::run_simulation_pure)$looks_stop_at_final), find.package("evolveTrial"))')
case "$b" in "$P6_ET_SHA getOption(\"evolveTrial.looks_stop_at_final\", FALSE) $P6R_LIB/evolveTrial") echo "PASS build field: $b";; *) echo "FAIL build field: $b";; esac
hash "$P6R_LIB" installed evolveTrial > $W/E.now; hash "$P6R_LIB" source "$P6R_ET_SRC/R" > $W/E.src
LC_ALL=C sort $P6R/out/GATE-hash-evolveTrial-installed.tsv | sed 's/ *\t */\t/; s/ *$//' > $W/E.rec
n=$(wc -l < $W/E.now)
cmp -s $W/E.now $W/E.rec && echo "PASS evolveTrial installed hashes now = recorded at library gate ($n functions)" || echo "FAIL evolveTrial installed hashes differ from GATE record"
m=$(LC_ALL=C join -t $'\t' $W/E.now $W/E.src | awk -F'\t' '$2==$3' | wc -l); ns=$(wc -l < $W/E.src)
[ "$m" -eq "$n" ] && [ "$n" -eq "$ns" ] && echo "PASS evolveTrial installed = 7565a17 source: $m of $ns" || echo "FAIL evolveTrial vs source: matched $m, installed $n, source $ns"
hash "$P6R_LIB" installed BATON > $W/B.now; hash "$E2_FROZEN_LIB" installed BATON > $W/B.frz
LC_ALL=C sort $P6R/out/GATE-hash-BATON-installed.tsv | sed 's/ *\t */\t/; s/ *$//' > $W/B.rec
cmp -s $W/B.now $W/B.rec && cmp -s $W/B.now $W/B.frz && echo "PASS BATON installed hashes = recorded = frozen 0.4.0 ($(wc -l < $W/B.now))" || echo "FAIL BATON hashes"
wr=$(find "$P6R_LIB" -perm /222 2>/dev/null | wc -l)
[ "$wr" = 0 ] && echo "PASS read-only: no writable file or directory under $P6R_LIB" || echo "FAIL read-only: $wr writable entries"
for f in $P6REP/R/p6rep.R $P6REP/R/p6rep_protocol.R $P6R_E2_HARNESS/R/p6r_protocol.R $P6REP/cluster/p6rep.sbatch; do echo "md5 $(md5sum $f)"; done
} > $W/out 2>&1
np=$(grep -c '^PASS' $W/out); nf=$(grep -c '^FAIL' $W/out)
cat $W/out > "$O"; echo "GATE1-lib: $([ "$nf" = 0 ] && [ "$np" = 5 ] && echo PASS || echo FAIL) ($np pass, $nf fail)" >> "$O"; cat "$O"; rm -rf $W
