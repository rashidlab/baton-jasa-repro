#!/usr/bin/env bash
# stage.sh -- build work/ by merging code/ and data/ into the repository layout the scripts and the manuscript
# expect (scripts/, R/, pilot/, manuscript/, results/, docs/, scenarios/, globals.yml). output/ is not copied:
# every file that level (a) checks is regenerated in work/. Refuses a path present in both code/ and data/.
set -euo pipefail
CDPATH= cd -- "$(dirname "$0")/../.."
dup=$(LC_ALL=C comm -12 <(find code -type f | sed "s|^code/||" | LC_ALL=C sort) <(find data -type f | sed "s|^data/||" | LC_ALL=C sort))
[ -z "$dup" ] || { echo "path in both code/ and data/: $dup" >&2; exit 2; }
rm -rf work; mkdir work
cp -a code/. work/; cp -a data/. work/; mkdir -p work/figures
for f in results/retune_t1/t1_summary_designs.csv results/retune_t1/t1_search_summary.csv figures/fig4_combined.pdf; do
  [ ! -e "work/$f" ] || { echo "work/$f exists before regeneration" >&2; exit 2; }
done
echo "work/ staged: $(find work -type f | wc -l) files"
