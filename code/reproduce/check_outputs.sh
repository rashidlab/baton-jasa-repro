#!/usr/bin/env bash
# check_outputs.sh -- compare level (a) outputs in work/ with the shipped references. CSV files must be
# byte-identical. Figure 1 PDF: identical after removing the CreationDate and ModDate entries the PDF device writes.
# Figure 1 PNG: byte-identical. Manuscript PDF: same page count and identical extracted text (pdftotext -layout).
set -uo pipefail
CDPATH= cd -- "$(dirname "$0")/../.."
fail=0
ok() { echo "  PASS  $1"; }
bad() { echo "  FAIL  $1"; fail=1; }
for f in t1_summary_designs t1_cert_seeds t1_search_summary t1_restart_variability t1_provenance; do
  p=results/retune_t1/$f.csv; cmp -s "work/$p" "output/$p" && ok "$p byte-identical" || bad "$p differs"
done
cmp -s work/recal_stageII_readout/f4_recal.csv data/results/recal_stageII/f4_recal.csv \
  && ok "Stage II f4_recal.csv byte-identical to results/recal_stageII/f4_recal.csv" || bad "Stage II f4_recal.csv differs"
cmp -s data/recal_stageII_raw/select_rsrch1/selected.csv data/results/recal_stageII/selected.csv \
  && ok "Stage II frozen selection = results/recal_stageII/selected.csv" || bad "Stage II selection differs"
strip() { LC_ALL=C sed -E '/\/(CreationDate|ModDate|Producer) /d' "$1"; }  # Producer holds the R version
cmp -s <(strip work/figures/fig4_combined.pdf) <(strip output/figures/fig4_combined.pdf) \
  && ok "figures/fig4_combined.pdf identical apart from creation dates and the R version string" || bad "figures/fig4_combined.pdf differs"
cmp -s work/figures/fig4_combined.png output/figures/fig4_combined.png \
  && ok "figures/fig4_combined.png byte-identical" || bad "figures/fig4_combined.png differs (check fonts and graphics device)"
m=manuscript/jasa_manuscript_blinded.pdf
if [ -f "output/$m" ]; then
  pg() { pdfinfo "$1" | awk '/^Pages/ {print $2}'; }
  [ "$(pg "work/$m")" = "$(pg "output/$m")" ] && ok "$m $(pg "work/$m") pages" || bad "$m page count differs"
  cmp -s <(pdftotext -layout "work/$m" -) <(pdftotext -layout "output/$m" -) && ok "$m text identical" || bad "$m text differs"
fi
[ "$fail" = 0 ] && echo "LEVEL (a) CHECK PASSED" || { echo "LEVEL (a) CHECK FAILED"; exit 1; }
