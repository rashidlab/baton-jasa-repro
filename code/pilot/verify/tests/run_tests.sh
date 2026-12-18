#!/bin/bash
# run_tests.sh -- all deterministic local tests of the verification build (laptop, no Slurm), plan Section 4, plus one
# mutation per switch. Writes only under <work dir>.
#   run_tests.sh <work dir> [--skip-full]
# Requires ~/research/evolveTrial (7565a17, 422eb40), ~/Downloads/atbo-f0 at 1863cecb, the frozen library
# ~/R_libs_frozen/jasa_r1_v040 (BATON 0.4.0 + evolveTrial 422eb40, the library of the stored seamless rows).
set -uo pipefail
W=${1:?work dir}; SKIPFULL=${2:-}; HERE=$(CDPATH= cd -- "$(dirname -- "$0")" >/dev/null && pwd); VR=$(dirname "$HERE"); export VERIFY_ROOT=$VR
FZL=/home/USER/R_libs_frozen/jasa_r1_v040
mkdir -p "$W/c"; LOG=$W/tests.log; : > "$LOG"
NP=0; NF=0
rec() { local rc=$1; shift; if [ "$rc" = 0 ]; then NP=$((NP + 1)); else NF=$((NF + 1)); echo "  ^^ NOT AS EXPECTED" | tee -a "$LOG"; fi; }
chk() { "$@" 2>&1 | grep -E '^(PASS|FAIL|==)' | tee -a "$LOG"; rec "${PIPESTATUS[0]}"; }
# a unit-test file counts its own PASS lines
unit() { local out; out=$("$@" 2>&1); echo "$out" | grep -E '^(PASS|FAIL|==)' >> "$LOG"; echo "$out" | grep -E '^(FAIL|==)'
  NP=$((NP + $(echo "$out" | grep -c '^PASS'))); NF=$((NF + $(echo "$out" | grep -c '^FAIL'))); }
say() { echo "$*" | tee -a "$LOG"; }
ok_if() { local d=$1; shift; if "$@"; then NP=$((NP + 1)); say "PASS $d"; else NF=$((NF + 1)); say "FAIL $d"; fi; }
say "== verify tests $(date -Is) host $(hostname) $(R --version | head -1)"
if [ ! -d "$W/lib_m1/evolveTrial" ]; then
  rm -rf "$W/src"; bash "$VR/engine/build_verify_source.sh" "$HOME/research/evolveTrial" "$W/src" | tee -a "$LOG" || exit 2
  for v in p6 m4 m1; do mkdir -p "$W/lib_$v"; MAKEFLAGS=-j8 R CMD INSTALL --no-multiarch -l "$W/lib_$v" "$W/src/evolveTrial_$v" > "$W/install_$v.log" 2>&1 || { echo "install $v failed" >&2; exit 2; }; done
fi
git -C "$HOME/research/evolveTrial" show 422eb40:src/hybrid_trial_sim.cpp > "$W/hts422.cpp"
# distinct R_PARALLEL_PORT per local run: run 1 hit a transient FORK-cluster socket failure (NA result, flagged by the
# tests and by the readout fail-closed path); production jobs use registered ports
PN=0; M4C() { PN=$((PN + 1)); R_PARALLEL_PORT=$((11700 + PN)) Rscript "$HERE/verify_local_m4.R" "$@" 2>&1 | grep -E '^R[0-9]' >> "$LOG"; }
M1C() { local L=$1; shift; env R_LIBS="$L:$FZL" BATON_DISABLE_KSNAP=1 VERIFY_F0_DIR="$HOME/Downloads/atbo-f0" VERIFY_EXPECTED_LIB="$L" \
  Rscript "$VR/R/verify_seamless.R" "$@" 2>&1 | grep -E '^cohortB' >> "$LOG"; }

say "-- unit tests: seed lock and release token; scripted registry (T-R3, T-R6); M4 formal"
unit Rscript "$HERE/unit_tests.R" policy
unit Rscript "$HERE/unit_tests.R" m4 "$W/lib_m4"

say "-- M4 T-R1 default-off bitwise identity (10 designs, both hypotheses, R = 200, 2 FORK workers), T-R5 instrument neutrality, wiring, T-R4 pairing"
SA=$W/stageA; mkdir -p "$SA"
t=0
for d in R01 R02 R03 R04 R23 R24 R25 R26 R27 R28; do
  s=3025; case $d in R27|R28) s=4025;; esac
  C=$W/c/$d; rm -f "$C"_*.rds
  M4C --lib "$W/lib_p6" --design $d --R 200 --seed $s --workers 2 --switch none --instrument 0 --out "${C}_p6.rds"
  M4C --lib "$W/lib_m4" --design $d --R 200 --seed $s --workers 2 --switch default --instrument 0 --out "${C}_default.rds"
  M4C --lib "$W/lib_m4" --design $d --R 200 --seed $s --workers 2 --switch on --instrument 0 --out "${C}_on.rds"
  t=$((t + 1)); rm -rf "$SA/stageA_m4_$t"; mkdir -p "$SA/stageA_m4_$t"
  M4C --lib "$W/lib_m4" --design $d --R 200 --seed $s --workers 2 --switch on --instrument 1 --out "${C}_on_ins.rds" --outdir "$SA/stageA_m4_$t"
  t=$((t + 1)); rm -rf "$SA/stageA_m4_$t"; mkdir -p "$SA/stageA_m4_$t"
  M4C --lib "$W/lib_m4" --design $d --R 200 --seed $s --workers 2 --switch off --instrument 1 --out "${C}_off_ins.rds" --outdir "$SA/stageA_m4_$t"
  chk Rscript "$HERE/compare.R" identical "${C}_p6.rds" "${C}_default.rds"
  chk Rscript "$HERE/compare.R" identical "${C}_p6.rds" "${C}_on.rds"
  chk Rscript "$HERE/compare.R" identical "${C}_on.rds" "${C}_on_ins.rds"
  chk Rscript "$HERE/compare.R" different "${C}_on.rds" "${C}_off_ins.rds"
  for sw in default on; do chk Rscript "$HERE/compare.R" m4wiring "${C}_$sw.rds" $sw; done
  chk Rscript "$HERE/compare.R" m4wiring "${C}_off_ins.rds" off
  chk Rscript "$HERE/compare.R" m4pair "${C}_on_ins.rds" "${C}_off_ins.rds"
  # the shared university cluster order (M4 switch under the P6 protocol wrapper): the probe must still read the simulating frame's value.
  for sw in default off; do
    M4C --lib "$W/lib_m4" --design $d --R 200 --seed $s --workers 2 --switch $sw --instrument 0 --order m4first --out "${C}_${sw}_m4first.rds"
    chk Rscript "$HERE/compare.R" m4wiring "${C}_${sw}_m4first.rds" $sw
  done
  chk Rscript "$HERE/compare.R" identical "${C}_p6.rds" "${C}_default_m4first.rds"
done

say "-- M1 T-C1 default-off bitwise identity at R = 200 (4 designs, 2 workers), instrument neutrality, positive control"
EQ=$W/equiv; i=0
for sid in cohortB_hybrid_minimax_bidir cohortB_hybrid_H0_bidir cohortB_hybrid_balanced_bidir cohortB_hybrid_H1_bidir; do
  i=$((i + 1)); B=$EQ/equiv_$i; rm -rf "$B"
  export SLURM_CPUS_PER_TASK=2
  M1C "$FZL" --stage test --design $sid --seed 3025 --R 200 --mode none --instrument 0 --out "$B/frozen_frozen"
  M1C "$W/lib_m1" --stage test --design $sid --seed 3025 --R 200 --mode default --instrument 0 --out "$B/default_m1"
  M1C "$W/lib_m1" --stage test --design $sid --seed 3025 --R 200 --mode exponential --instrument 0 --out "$B/exponential_m1"
  M1C "$W/lib_m1" --stage test --design $sid --seed 3025 --R 200 --mode weibull --instrument 0 --out "$W/c/m1_wb_$i"
  M1C "$W/lib_m1" --stage test --design $sid --seed 3025 --R 200 --mode weibull --instrument 1 --out "$W/c/m1_wbins_$i"
  chk Rscript "$HERE/compare.R" identical "$B/frozen_frozen/result.rds" "$B/default_m1/result.rds"
  chk Rscript "$HERE/compare.R" frozen_fields "$B/frozen_frozen/result.rds" "$B/exponential_m1/result.rds"
  chk Rscript "$HERE/compare.R" identical "$W/c/m1_wb_$i/result.rds" "$W/c/m1_wbins_$i/result.rds"
  chk Rscript "$HERE/compare.R" different "$B/frozen_frozen/result.rds" "$W/c/m1_wb_$i/result.rds"
  unset SLURM_CPUS_PER_TASK
done
say "-- M1 unit tests T-C2 to T-C6 (inverse CDF, scales incl. echoed, shape 1, stream alignment, forecast untouched)"
unit Rscript "$HERE/unit_tests.R" m1 "$W/lib_m1" "$W/hts422.cpp" "$W/src/evolveTrial_m1/src/hybrid_trial_sim.cpp" "$W/c/m1_wb_1/switch_calls.tsv"

if [ "$SKIPFULL" != --skip-full ]; then
  say "-- M1 T-C1 full R = 10,000 at seed 3025, 19 workers, local: default reproduces the stored rows (equivcheck E1 + E2), and Weibull Stage A layout"
  i=0
  for sid in cohortB_hybrid_minimax_bidir cohortB_hybrid_H0_bidir cohortB_hybrid_balanced_bidir cohortB_hybrid_H1_bidir; do
    i=$((i + 1)); export SLURM_CPUS_PER_TASK=19
    rm -rf "$EQ/equiv_$((i + 4))" "$SA/stageA_m1_$i"
    M1C "$W/lib_m1" --stage A --design $sid --seed 3025 --R 10000 --mode default --instrument 1 --out "$EQ/equiv_$((i + 4))/default_m1"
    M1C "$W/lib_m1" --stage A --design $sid --seed 3025 --R 10000 --mode weibull --instrument 1 --out "$SA/stageA_m1_$i/weibull_m1"
    unset SLURM_CPUS_PER_TASK
  done
  Rscript "$VR/R/verify_equivcheck.R" "$EQ" "$VR/staged" --only E1,E2 2>&1 | tee -a "$LOG" | grep -E '^(FAIL|EQUIV)'
  n=$(grep -c '^PASS E[12]' "$LOG"); f=$(grep -c '^FAIL E[12]' "$LOG"); NP=$((NP + n)); NF=$((NF + f))

  say "-- Stage A readout on the local layout (M4 at R = 200, M1 at R = 10,000), then fail-closed cases"
  RO=$W/readout; rm -rf "$RO"*
  Rscript "$VR/R/verify_readout.R" --stageA "$SA" --equiv "$EQ" --tasks "$VR/freeze/verify_tasks.tsv" --freeze "$VR/freeze/VERIFY_FREEZE.md" --spend 0.000 --out "$RO" 2>&1 | tail -2 | tee -a "$LOG"
  ok_if "readout produced STAGE-A-READOUT.md and no NO-VERDICT on the complete local layout" test -s "$RO/STAGE-A-READOUT.md" -a ! -e "$RO/NO-VERDICT.txt"
  ok_if "local readout: engineering pass conditions all met (Overall: PASS)" grep -q 'Overall: PASS' "$RO/STAGE-A-READOUT.md"
  RA=(--equiv "$EQ" --tasks "$VR/freeze/verify_tasks.tsv" --freeze "$VR/freeze/VERIFY_FREEZE.md")
  nov() { local o=$1; shift; Rscript "$VR/R/verify_readout.R" "$@" --out "$o" > /dev/null 2>&1; [ $? = 2 ] && [ -e "$o/NO-VERDICT.txt" ] && [ ! -e "$o/STAGE-A-READOUT.md" ]; }
  ok_if "readout with spend NA: NO VERDICT, no results" nov "${RO}_nospend" --stageA "$SA" "${RA[@]}" --spend NA
  ok_if "readout with spend missing (empty): NO VERDICT, no results" nov "${RO}_nospend2" --stageA "$SA" "${RA[@]}" --spend ""
  rm -rf "$W/stageA_gap"; cp -a "$SA" "$W/stageA_gap"; rm -f "$(ls "$W/stageA_gap/stageA_m4_7/trials/"*.tsv | head -1)"
  ok_if "readout with one M4 worker-chunk file missing: NO VERDICT, no results" nov "${RO}_gap" --stageA "$W/stageA_gap" "${RA[@]}" --spend 1.0
  rm -rf "$W/stageA_gap2"; cp -a "$SA" "$W/stageA_gap2"; rm -rf "$W/stageA_gap2/stageA_m1_3"
  ok_if "readout with one seamless task missing: NO VERDICT, no results" nov "${RO}_gap2" --stageA "$W/stageA_gap2" "${RA[@]}" --spend 1.0
  rm -rf "$W/stageA_gap3"; cp -a "$SA" "$W/stageA_gap3"; rm -f "$(ls "$W/stageA_gap3/stageA_m1_2/weibull_m1/trials/"*.rds | head -1)"
  ok_if "readout with one seamless worker chunk missing: NO VERDICT, no results" nov "${RO}_gap3" --stageA "$W/stageA_gap3" "${RA[@]}" --spend 1.0
fi

say "-- Stage B worker gates (release token, then seed lock, then R; each refusal before any simulation)"
G=$W/stageB_gate; rm -rf "$G"; mkdir -p "$G"; cp "$VR/freeze/VERIFY_FREEZE.md" "$G/freeze.md"; TK=$G/token.txt
gate() { local want=$1 d=$2; shift 2; local out; out=$(env VERIFY_ROOT="$VR" VERIFY_F0_DIR=/nonexistent VERIFY_EXPECTED_LIB=/nonexistent \
    P6R_EXPECTED_LIB=/nonexistent VERIFY_RELEASE_TOKEN="$TK" VERIFY_FREEZE="$G/freeze.md" Rscript "$@" 2>&1); local rc=$?
  ok_if "$d" bash -c '[ "$1" != 0 ] && grep -q -- "$2" <<< "$3"' _ "$rc" "$want" "$out"; }
S1=("$VR/R/verify_seamless.R" --stage B --design cohortB_hybrid_H0_bidir --mode weibull --instrument 0 --out "$G/s")
S4=("$VR/R/verify_m4_run.R" --stage B --switch off --vinstrument none --designs R01 --designs-file "$G/m/designs_verify.rds" --out "$G/m" --mode p6 --instrument split --row own)
gate "no PI release token" "seamless worker stage B without a token: refused" "${S1[@]}" --seed 42001 --R 10000
gate "no PI release token" "M4 worker stage B without a token: refused" "${S4[@]}" --seeds 41001 --R 10000
echo "PI-RELEASE stageB freeze_md5=$(md5sum < "$G/freeze.md" | cut -c1-32) date=2026-10-21" > "$TK"
gate "seed lock REFUSED" "seamless worker stage B, valid token, Stage A seed 3025: seed lock refuses" "${S1[@]}" --seed 3025 --R 10000
gate "seed lock REFUSED" "M4 worker stage B, valid token, Stage A seed 43001: seed lock refuses" "${S4[@]}" --seeds 43001 --R 10000
gate "R per seed is 10,000" "seamless worker stage B, valid token, seed 42001: passes token and seed lock (stops at the R check)" "${S1[@]}" --seed 42001 --R 200
gate "R must be 10000" "M4 worker stage B, valid token, seed 41001: passes token and seed lock (stops at the R check)" "${S4[@]}" --seeds 41001 --R 2000
echo "# edited" >> "$G/freeze.md"
gate "release token names freeze md5" "seamless worker stage B, token stale after a freeze edit: refused" "${S1[@]}" --seed 42001 --R 10000

say "-- Stage B readout on a toy layout (CP limits against qbeta, verdicts, missing task -> unresolved)"
unit Rscript "$HERE/unit_tests.R" readoutB "$W/readoutB"

say "-- budget guard wiring (pinned Stage V library, mocked Slurm)"
bash "$HERE/budget_test.sh" "$W/bud" 2>&1 | tee -a "$LOG" | grep -E '^(FAIL|==)'
NP=$((NP + $(grep -c '^PASS budget' "$LOG"))); NF=$((NF + $(grep -c '^FAIL budget' "$LOG")))

say "-- mutations (one per switch; each must make its designated test fail)"
bash "$HERE/mutations.sh" "$W" 2>&1 | tee -a "$LOG" | grep -E '^(CAUGHT|MISSED|==)'
NP=$((NP + $(grep -c '^CAUGHT' "$LOG"))); NF=$((NF + $(grep -c '^MISSED' "$LOG")))
say "== verify tests: $NP as expected, $NF not as expected"
exit $([ "$NF" = 0 ] && echo 0 || echo 1)
