#!/bin/bash
# mutations.sh -- one mutation per switch, on scratch copies of the assembled source trees (needs <work dir>/src from
# run_tests.sh). Each must make its designated test fail. Prints CAUGHT / MISSED.
#   M4-a  switch ignored: the "if (!random_dropout) t_random_censor <- Inf" line deleted -> T-R4 pairing test
#         (zero non-administrative censoring with dropout off) must fail.
#   M1-a  exponent shape in place of 1/shape in the Weibull inverse CDF -> T-C2 must fail.
set -u
W=${1:?work dir}; HERE=$(CDPATH= cd -- "$(dirname -- "$0")" >/dev/null && pwd); export VERIFY_ROOT=$(dirname "$HERE")
M=$W/mut; rm -rf "$M"; mkdir -p "$M"
cp -a "$W/src/evolveTrial_m4" "$M/m4a"; cp -a "$W/src/evolveTrial_m1" "$M/m1a"
n=$(grep -c 'if (!random_dropout) t_random_censor <- Inf' "$M/m4a/R/simulation_driver.R"); sed -i '/if (!random_dropout) t_random_censor <- Inf/d' "$M/m4a/R/simulation_driver.R"
k=$(grep -c 'std::pow(-std::log(u), 1.0 / shape)' "$M/m1a/src/hybrid_trial_sim.cpp"); sed -i 's#std::pow(-std::log(u), 1.0 / shape)#std::pow(-std::log(u), shape)#' "$M/m1a/src/hybrid_trial_sim.cpp"
[ "$n" = 1 ] && [ "$k" = 1 ] || { echo "MISSED mutation sites not found exactly once ($n, $k)"; exit 1; }
for v in m4a m1a; do mkdir -p "$M/lib_$v"; MAKEFLAGS=-j8 R CMD INSTALL --no-multiarch -l "$M/lib_$v" "$M/$v" > "$M/install_$v.log" 2>&1 || { echo "MISSED install $v failed"; exit 1; }; done
for sw in on off; do Rscript "$HERE/verify_local_m4.R" --lib "$M/lib_m4a" --design R27 --R 200 --seed 4025 --workers 2 --switch $sw --instrument 1 --out "$M/m4a_$sw.rds" > /dev/null 2>&1; done
if Rscript "$HERE/compare.R" m4pair "$M/m4a_on.rds" "$M/m4a_off.rds" > "$M/m4a.out" 2>&1; then echo "MISSED M4-a switch ignored: $(cat "$M/m4a.out")"
else echo "CAUGHT M4-a switch ignored -> $(grep -o 'non-admin censored off [0-9]*' "$M/m4a.out")"; fi
if Rscript "$HERE/unit_tests.R" m1 "$M/lib_m1a" > "$M/m1a.out" 2>&1; then echo "MISSED M1-a exponent shape"
else echo "CAUGHT M1-a exponent shape -> $(grep -c '^FAIL T-C2' "$M/m1a.out") T-C2 failures"; fi
echo "== mutations done"
