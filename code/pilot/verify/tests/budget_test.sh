#!/bin/bash
# budget_test.sh -- budget guard wiring of verify_submit.sh against mocked Slurm (sbatch, sacct, squeue, scontrol,
# scancel on PATH). Uses a copy of the harness under <work dir>; never touches the shared university cluster. Prints "PASS budget ..." /
# "FAIL budget ..." lines.
#   budget_test.sh <work dir>
set -u
W=${1:?work dir}; HERE=$(CDPATH= cd -- "$(dirname -- "$0")" >/dev/null && pwd); VR=$(dirname "$HERE")
rm -rf "$W"; mkdir -p "$W/bin" "$W/e2"; V=$W/verify; cp -a "$VR" "$V"; rm -rf "$V/tests/out"
sed -e "s#^\. /proj.*#E2=$W/e2; P6REP=$W/e2/p6rep; P6R_LIB=$W/e2/p6lib; E2_FROZEN_LIB=$W/e2/fz; p6r_modules() { :; }#" \
    -e "s#^VERIFY=.*#VERIFY=$V#" "$VR/cluster/verify_env.sh" > "$W/env.sh"
export VERIFY_ENV=$W/env.sh PATH="$W/bin:$PATH" MOCK=$W
cat > "$W/bin/sbatch" <<'EOF'
#!/bin/bash
n=$(cat "$MOCK/next_id" 2>/dev/null || echo 7000); echo $((n + 1)) > "$MOCK/next_id"; echo "$n $*" >> "$MOCK/sbatch_calls"; echo "$n"
EOF
cat > "$W/bin/sacct" <<'EOF'
#!/bin/bash
[ -e "$MOCK/sacct_fail" ] && exit 1
ids=$(echo "$*" | sed -n 's/.*-j \([0-9,]*\).*/\1/p'); f=$(echo "$*" | sed -n 's/.*-o \([A-Za-z,]*\).*/\1/p')
for j in ${ids//,/ }; do
  if [ "$f" = JobID,State ]; then echo "$j|$(cat "$MOCK/state" 2>/dev/null || echo COMPLETED)"; else echo "$j|$(cat "$MOCK/cpu_s" 2>/dev/null || echo 60)"; fi
done
EOF
cat > "$W/bin/squeue" <<'EOF'
#!/bin/bash
cat "$MOCK/squeue_out" 2>/dev/null; exit 0
EOF
cat > "$W/bin/scontrol" <<'EOF'
#!/bin/bash
echo "KillWait                = 30 sec"; echo "OverTimeLimit           = 0 min"
EOF
printf '#!/bin/bash\necho "$*" >> "$MOCK/scancel_calls"\n' > "$W/bin/scancel"
chmod +x "$W/bin/"*
S="bash $V/cluster/verify_submit.sh"
t() { local want=$1 d=$2; shift 2; "$@" > "$W/last.out" 2>&1; local rc=$?
  local good=0; if [ "$want" = ok ]; then [ $rc = 0 ] && good=1; else [ $rc = "$want" ] && good=1; fi
  if [ $good = 1 ]; then echo "PASS budget $d (rc $rc)"; else echo "FAIL budget $d (rc $rc, want $want): $(tail -2 "$W/last.out" | tr '\n' ' ')"; fi; }
calls() { [ -f "$W/sbatch_calls" ] && wc -l < "$W/sbatch_calls" || echo 0; }
t ok "build admitted at zero spend (worst 0.683 <= 85 - 2), recorded in the ledger" $S build
[ "$(calls)" = 1 ] && grep -q $'\tbuild\t' "$V/ledger.tsv" && [ ! -e "$V/out/SUBMIT-UNRECONCILED.txt" ] && grep -q -- '--time=00:20:00' "$W/sbatch_calls" \
  && echo "PASS budget build: one sbatch with the frozen --time 00:20:00, ledger line, marker removed" || echo "FAIL budget build bookkeeping"
t 2 "equiv refused without the library gate" $S equiv e1
mkdir -p "$V/out"; echo "GATE-verify-lib: PASS (5 checks)" > "$V/out/GATE-verify-lib.txt"
echo 299000 > "$W/cpu_s"
t 1 "equiv refused when spent (83.06) + worst case (11.95) > 85 - 2" $S equiv e1
echo 60 > "$W/cpu_s"
t ok "equiv admitted at small spend" $S equiv e1
[ "$(calls)" = 11 ] && [ "$(grep -c $'\tequiv\t' "$V/ledger.tsv")" = 10 ] && grep -q 'cpus-per-task=19.*verify.sbatch equiv 5 e1' "$W/sbatch_calls" \
  && grep -q -- '--time=00:06:00 --cpus-per-task=2 .*verify.sbatch equiv 1 e1' "$W/sbatch_calls" \
  && echo "PASS budget equiv: 10 jobs, per-task --time and CPUs from the task table, all in the ledger" || echo "FAIL budget equiv bookkeeping"
t 2 "stageA refused without EQUIV-PASS" $S stageA a1
echo "EQUIV PASS" > "$V/out/EQUIV-PASS.txt"
echo RUNNING > "$W/state"; t 2 "stageA refused while a ledger job is still running" $S stageA a1; rm -f "$W/state"
echo "999|RUNNING|1:00|19|999|stageV-verify" > "$W/squeue_out"; t 2 "stageA refused: stageV* job in squeue not in the ledger (fail closed)" $S stageA a1; rm -f "$W/squeue_out"
touch "$W/sacct_fail"; t 2 "stageA refused when sacct fails (spend unavailable)" $S stageA a1; rm -f "$W/sacct_fail"
echo "x" > "$V/out/SUBMIT-UNRECONCILED.txt"; t 2 "stageA refused while the submit marker exists" $S stageA a1; rm -f "$V/out/SUBMIT-UNRECONCILED.txt"
mv "$V/ledger.tsv" "$W/ledger.bak"; t 2 "stageA refused when the ledger is missing after earlier submissions" $S stageA a1; mv "$W/ledger.bak" "$V/ledger.tsv"
sed -i 's/^STAGEV_TOTAL_CAP_CORE_H:.*/STAGEV_TOTAL_CAP_CORE_H: 40.0/' "$V/freeze/VERIFY_FREEZE.md"
t 1 "stageA refused when spent + worst case (38.63) > cap 40 - 2 (cap read from the freeze, not hard-coded)" $S stageA a1
sed -i 's/^STAGEV_TOTAL_CAP_CORE_H:.*/STAGEV_TOTAL_CAP_CORE_H: 85.0/' "$V/freeze/VERIFY_FREEZE.md"
t ok "stageA admitted (worst 38.63 at small spend)" $S stageA a1
[ "$(grep -c $'\tstageA\t' "$V/ledger.tsv")" = 24 ] && echo "PASS budget stageA: 24 jobs in the ledger" || echo "FAIL budget stageA bookkeeping"
# Stage B (PI ruling 2026-10-21j): refused without a valid release token; with one, admitted per phase on actual spend
TKF=$V/freeze/STAGEB_PI_RELEASE.txt
t 2 "stageB_m4 refused without a release token" $S stageB_m4 b4
t 2 "stageB_m1 refused without a release token" $S stageB_m1 b1
t 2 "readoutB refused without a release token" $S readoutB b4 b1
echo "PI-RELEASE stageB" > "$TKF"; t 2 "stageB_m4 refused with a malformed token" $S stageB_m4 b4; rm -f "$TKF"
t ok "write_release_token.sh writes the token" bash "$V/cluster/write_release_token.sh"
[ "$(wc -l < "$TKF")" = 1 ] && grep -qx "PI-RELEASE stageB freeze_md5=$(md5sum < "$V/freeze/VERIFY_FREEZE.md" | cut -c1-32) date=$(date +%F)" "$TKF" \
  && echo "PASS budget token: one line, current freeze md5, today's date" || echo "FAIL budget token format"
t 2 "write_release_token.sh refuses to overwrite an existing token" bash "$V/cluster/write_release_token.sh"
cp "$V/freeze/VERIFY_FREEZE.md" "$W/fz.bak"; echo "# edited" >> "$V/freeze/VERIFY_FREEZE.md"
t 2 "stageB_m4 refused with a stale token (freeze edited after the token)" $S stageB_m4 b4; cp "$W/fz.bak" "$V/freeze/VERIFY_FREEZE.md"
t 2 "stageB_m1 refused before stageB_m4 is in the ledger (valid token)" $S stageB_m1 b1
grep -q "stageB_m4" "$W/last.out" && echo "PASS budget stageB_m1 refusal names the missing stageB_m4 ledger label" || echo "FAIL budget stageB_m1 refusal reason: $(tail -1 "$W/last.out")"
n0=$(calls); echo 1080 > "$W/cpu_s"
t 1 "stageB_m4 refused when spent (35 jobs x 1080 s = 10.50) + worst case (72.83) > 85 - 2" $S stageB_m4 b4
echo 60 > "$W/cpu_s"
t 2 "stageB_m4 refused with a comma in the tag" $S stageB_m4 b4,x
t ok "stageB_m4 admitted with a valid token (worst 72.83 at small spend)" $S stageB_m4 b4
[ "$(grep -c $'\tstageB_m4\t' "$V/ledger.tsv")" = 60 ] && [ "$(($(calls) - n0))" = 60 ] \
  && grep -q -- '--time=00:06:00 --cpus-per-task=19 .*verify.sbatch stageB_m4 21 b4' "$W/sbatch_calls" \
  && grep -q -- '--time=00:02:00 --cpus-per-task=19 .*verify.sbatch stageB_m4 1 b4' "$W/sbatch_calls" \
  && echo "PASS budget stageB_m4: 60 jobs in the ledger, per-task --time and 19 CPUs from the task table" || echo "FAIL budget stageB_m4 bookkeeping"
mkdir -p "$V/out/b4"; t 2 "stageB_m4 refused for an existing tag (out/b4 exists)" $S stageB_m4 b4
t ok "stageB_m1 admitted after stageB_m4 (worst 15.83)" $S stageB_m1 b1
[ "$(grep -c $'\tstageB_m1\t' "$V/ledger.tsv")" = 20 ] && grep -q -- '--time=00:02:00 --cpus-per-task=19 .*verify.sbatch stageB_m1 20 b1' "$W/sbatch_calls" \
  && echo "PASS budget stageB_m1: 20 jobs in the ledger" || echo "FAIL budget stageB_m1 bookkeeping"
rm -f "$TKF"
t 2 "readout refused when sacct fails (no spend, no readout)" bash -c "touch $W/sacct_fail; $S readout a1 e1; rc=\$?; rm -f $W/sacct_fail; [ ! -e $V/out/readout_a1 ] && exit \$rc || exit 9"
echo "# tampered" >> "$V/cluster/stageV_budget_lib.pinned.sh"; t 2 "every step refused when the pinned budget library md5 differs" $S build
echo "== budget_test done"
