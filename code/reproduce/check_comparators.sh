#!/usr/bin/env bash
# check_comparators.sh -- rerun the E2c (Table 5) and E2u (Supplementary Appendix D.6.3) readouts from the shipped run stores in
# work/ (after `make stage`) and compare them with the shipped readouts. Files must be byte-identical, except that the
# run timestamp (cost_ordering*.csv, cost_ordering.provenance.txt line 1, e2_analysis.md line 1) and the absolute
# input directory (resolution.csv column 5) record where and when the analysis ran, and that run_policy.csv is
# compared without its column n_evals_expected, which the analysis code gained after the shipped readout was made
# (every other column must be identical).
set -euo pipefail
CDPATH= cd -- "$(dirname "$0")/../../work"
RS=${RSCRIPT:-Rscript}; J=docs/reviews/jasa_round1; fail=0
rm -rf comparators && mkdir comparators
$RS pilot/e2c/analysis_e2c.R e2c_raw/results_live e2c_raw/results_live/production comparators/e2c pilot/e2c/E2C_FREEZE.md \
  $J/e2-primary-analysis-2026-10-20/summary.csv --recovery e2c_raw/results_certrecovery > comparators/e2c.log 2>&1
$RS pilot/e2u/analysis_e2u.R e2u_raw/results_live_2026-10-25d comparators/e2u pilot/e2u/E2U_FREEZE.md \
  $J/e2c-primary-analysis-2026-10-24 > comparators/e2u.log 2>&1
ts() { sed -E 's/"?20[0-9]{2}-[0-9]{2}-[0-9]{2}T[0-9:]{8}[-+][0-9]{4}"?//g' "$1"; }
cmp_dir() {  # <new> <ref>
  local f
  for f in $(ls "$2"); do
    [ "$f" = README.md ] && continue
    [ -f "$1/$f" ] || { echo "  FAIL $f (not regenerated)"; fail=1; continue; }
    case "$f" in
      resolution.csv) diff -q <(cut -d, -f1-4,6- "$1/$f") <(cut -d, -f1-4,6- "$2/$f") > /dev/null ;;
      cost_ordering*|e2_analysis.md) diff -q <(ts "$1/$f") <(ts "$2/$f") > /dev/null ;;
      run_policy.csv) $RS -e 'a <- commandArgs(TRUE); x <- read.csv(a[1], check.names = FALSE); y <- read.csv(a[2], check.names = FALSE); x$n_evals_expected <- NULL; quit(status = as.integer(!identical(x, y)))' "$1/$f" "$2/$f" ;;
      *) cmp -s "$1/$f" "$2/$f" ;;
    esac && echo "  PASS $f" || { echo "  FAIL $f"; fail=1; }
  done
}
echo "E2c: $(tail -1 comparators/e2c.log)"; cmp_dir comparators/e2c $J/e2c-primary-analysis-2026-10-24
echo "E2u: $(tail -1 comparators/e2u.log)"; cmp_dir comparators/e2u $J/e2u-analysis-2026-10-25d
[ "$fail" = 0 ] && echo "comparators: PASS" || { echo "comparators: FAIL"; exit 1; }
