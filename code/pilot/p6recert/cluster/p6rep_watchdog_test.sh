#!/bin/bash
# Dry-mode test of p6rep_watchdog.sh against mock Slurm commands (no real job is touched). Scenarios:
#   A spend crosses 85 with tasks pending -> hold; crosses 93 -> cancel, retried until no task listed -> exit 3
#   B sacct fails every poll -> hold at failure 4, cancel at failure 12
#   C array finishes under budget -> exit 0, no hold, no cancel
#   D SIGTERM while running -> fail-closed hold
#   E sacct hangs -> each call killed by the query timeout and counted as a failed poll -> hold at 4, cancel at 12
# Usage: p6rep_watchdog_test.sh <outdir>
set -u
WD=$(cd "$(dirname "$0")" && pwd)/p6rep_watchdog.sh; OUT=${1:?outdir}; mkdir -p "$OUT"
mk_mocks() {  # $1 dir, $2 scenario
  local d=$1; mkdir -p "$d/bin"; echo 0 > "$d/n"; echo "$2" > "$d/scen"; : > "$d/actions"
  cat > "$d/bin/sacct" <<'M'
#!/bin/bash
D=$(dirname "$(dirname "$0")"); n=$(cat "$D/n"); n=$((n + 1)); echo $n > "$D/n"; s=$(cat "$D/scen")
case $s in
  A) h=$((n * 10)); [ -f "$D/cancelled" ] && h=$(cat "$D/cancelled");;   # 10 core-h per poll
  B) exit 1;;
  C) h=$((n * 5)); [ $n -ge 4 ] && echo 4 > "$D/finished";;
  D) h=5;;
  E) sleep 30; h=1;;                                                       # hung accounting query
esac
echo "777_1|RUNNING|$((h * 3600 / 2))"; echo "777_1.batch|RUNNING|999999999"; echo "777_2|RUNNING|$((h * 3600 / 2))"
M
  cat > "$d/bin/squeue" <<'M'
#!/bin/bash
D=$(dirname "$(dirname "$0")"); s=$(cat "$D/scen")
if [ -f "$D/cancelled" ] || [ -f "$D/finished" ]; then
  [ -f "$D/cancel_count" ] && [ "$(cat "$D/cancel_count")" -lt 2 ] && echo RUNNING; exit 0; fi
echo RUNNING; echo RUNNING; echo PENDING; echo PENDING
M
  cat > "$d/bin/scontrol" <<'M'
#!/bin/bash
D=$(dirname "$(dirname "$0")"); echo "scontrol $*" >> "$D/actions"
M
  cat > "$d/bin/scancel" <<'M'
#!/bin/bash
D=$(dirname "$(dirname "$0")"); echo "scancel $*" >> "$D/actions"
c=0; [ -f "$D/cancel_count" ] && c=$(cat "$D/cancel_count"); echo $((c + 1)) > "$D/cancel_count"
[ -f "$D/cancelled" ] || echo 95 > "$D/cancelled"
M
  chmod +x "$d/bin/"*
}
rc_all=0
for S in A B C D E; do
  d=$OUT/$S; rm -rf "$d"; mk_mocks "$d" "$S"
  if [ $S = D ]; then
    PATH="$d/bin:$PATH" P6REP_WD_LOG=$d/wd.log bash "$WD" 777 85 93 0.2 & pid=$!; sleep 1.5; kill -TERM $pid; wait $pid; rc=$?
  else
    PATH="$d/bin:$PATH" P6REP_WD_LOG=$d/wd.log timeout 30 bash "$WD" 777 85 93 0.2 1; rc=$?
  fi
  echo "== scenario $S exit $rc; actions: $(tr '\n' ';' < "$d/actions")"
  grep -E "HOLD|CANCEL|finished|cancel confirmed|SIGTERM|failure (4|12)\b" "$d/wd.log" | head -8 | sed 's/^/   /'
  case $S in
    A) [ $rc = 3 ] && grep -q "HOLD unstarted tasks: used=90" "$d/wd.log" && grep -q "CANCEL at used=100" "$d/wd.log" && ! grep -q "used=8[0-9].*HOLD" "$d/wd.log" || { echo "   A FAILED"; rc_all=1; };;
    B) [ $rc = 3 ] || [ $rc = 124 ] ; grep -q "HOLD unstarted tasks: monitoring failed 4 polls" "$d/wd.log" && grep -q "CANCEL requested: monitoring failed 12 polls" "$d/wd.log" && ! grep -q "failed [1-3] polls" "$d/wd.log" || { echo "   B FAILED"; rc_all=1; };;
    C) [ $rc = 0 ] && [ ! -s "$d/actions" ] || { echo "   C FAILED"; rc_all=1; };;
    E) grep -q "HOLD unstarted tasks: monitoring failed 4 polls" "$d/wd.log" && grep -q "CANCEL requested: monitoring failed 12 polls" "$d/wd.log" || { echo "   E FAILED"; rc_all=1; };;
    D) grep -q "scontrol hold 777" "$d/actions" && grep -q "watchdog exiting before array end" "$d/wd.log" || { echo "   D FAILED"; rc_all=1; };;
  esac
done
echo "WATCHDOG DRY TEST: $([ $rc_all = 0 ] && echo PASS || echo FAIL)"; exit $rc_all
