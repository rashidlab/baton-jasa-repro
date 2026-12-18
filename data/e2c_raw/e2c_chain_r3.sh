#!/bin/bash
# e2c_chain.sh -- detached E2c production chain (laptop), as the Tier 1 chains. Started with
#   nohup bash e2c_chain.sh >> e2c_chain.log 2>&1 &
# Steps, each logged; the chain HALTS (CHAIN-HALTED.txt, no further submission) on any failed step:
#   1. for each method in the freeze's tranche order (baton, ga, sa, pso, cbo): wait until submit_e2c.sh admitcheck admits
#      the tranche, then submit it (5 searches + 5 dependent certifications). A tranche that is not admissible while no
#      E2c job is running is REFUSED BY THE CAP: logged and reported, never worked around (ruling 23b); the chain moves on.
#   2. any E2c job ending FAILED / TIMEOUT / CANCELLED / OOM / NODE_FAIL -> HALT (the coordinator applies manifest
#      Section 10: a run stopped at its limit is a failed run, rerun once with the same seed; not automated here).
#   3. when every E2c job has ended: copy the E2c results tree to the laptop and run the E2c analysis on the copy.
set -uo pipefail
SCR=/tmp/claude-1000/-home-LOCALUSER-Downloads-adaptive-trial-bo-paper/f08789b6-b867-4ea1-aa00-710b9c994bf2/scratchpad
WT=/home/LOCALUSER/Downloads/atbo-anoncluster
E2C=/proj/LAB/USER/e2_ll/e2c
SUB=$E2C/harness/pilot/e2c/anoncluster/submit_e2c.sh
HALTF=$SCR/e2c/CHAIN-HALTED.txt
POLL=${E2C_CHAIN_POLL_S:-600}
ORDER=(cbo)   # restart 2026-10-24 00:0x after the PB-pso-1003 halt: baton, ga, sa, pso already submitted
# superseded failed job (rerun once on results_certrecovery, as E2 CERT-PB-sa-1003): 6369900 port collision -> 6401609
# 6403424 PB-pso-1003 search, port collision at start -> rerun 6406254; 6403425 its certification, cancelled by dependency -> 6406255
SUPERSEDED="6369900 6403424 6403425"
log() { echo "$(date -Is) [e2c-chain] $*"; }
halt() { log "HALT: $*"; echo "HALT $(date -Is): $*" > "$HALTF"; exit 1; }
RR() { ssh -o BatchMode=yes -o ConnectTimeout=30 -o ServerAliveInterval=60 anonymous@example.org "$@"; }
# read-only query with retries (network blips over a day-long chain); prints output, returns the remote status
q() { local i out rc; for i in 1 2 3 4 5; do out=$(RR "$@" 2>&1); rc=$?; [ $rc -ne 255 ] && { printf '%s\n' "$out"; return $rc; }
  log "ssh failed (attempt $i), retrying in 60 s"; sleep 60; done; printf '%s\n' "$out"; return 255; }
failed_jobs() { q "bash $SUB status" | awk -F'|' -v sup="$SUPERSEDED" 'BEGIN {n = split(sup, a, " "); for (i = 1; i <= n; i++) S[a[i]] = 1} NF >= 6 && !($1 in S) && $2 ~ /e2c_(CERT-)?PB-/ && $3 ~ /^(FAILED|TIMEOUT|CANCELLED|OUT_OF_MEMORY|NODE_FAIL|PREEMPTED|BOOT_FAIL|DEADLINE)/'; }
n_active() { q "bash $SUB status" | sed -n 's/^active: \([0-9][0-9]*\)$/\1/p'; }

[ ! -e "$HALTF" ] || { echo "refusing: $HALTF exists" >&2; exit 2; }
log "start; order ${ORDER[*]}; poll ${POLL}s"
out=$(q "bash $SUB preflight prod"); rc=$?; log "preflight: $out"; [ $rc -eq 0 ] || halt "preflight failed (rc $rc)"
log "print: $(q "bash $SUB print" | grep -E '^(TRANCHE|sum)' | tr '\n' ';')"
REFUSED=()
for m in "${ORDER[@]}"; do
  while :; do
    f=$(failed_jobs); [ -z "$f" ] || halt "failed E2c job(s): $(echo "$f" | tr '\n' ';')"
    out=$(q "bash $SUB admitcheck $m"); rc=$?
    if [ $rc -eq 0 ]; then
      log "admitcheck $m: $(echo "$out" | tail -1)"
      out=$(RR "bash $SUB tranche $m" 2>&1); rc=$?
      log "tranche $m (rc $rc):"; echo "$out" | sed 's/^/    /'
      [ $rc -eq 0 ] || halt "tranche $m submission failed (rc $rc)"
      break
    elif [ $rc -eq 1 ] && echo "$out" | grep -q 'budget REFUSED'; then
      a=$(n_active); [[ "$a" =~ ^[0-9]+$ ]] || halt "cannot read the number of active E2c jobs"
      if [ "$a" -eq 0 ]; then
        log "REFUSED BY THE CAP (no E2c job running): tranche $m -- $(echo "$out" | grep 'budget REFUSED')"
        REFUSED+=("$m"); break
      fi
      log "tranche $m waits: $(echo "$out" | grep 'budget REFUSED'); $a active E2c job(s)"; sleep "$POLL"
    else
      halt "admitcheck $m failed (rc $rc): $(echo "$out" | tail -3 | tr '\n' ' ')"
    fi
  done
done
log "all tranches decided; refused by the cap: ${REFUSED[*]:-none}"
while :; do
  f=$(failed_jobs); [ -z "$f" ] || halt "failed E2c job(s): $(echo "$f" | tr '\n' ';')"
  a=$(n_active); [[ "$a" =~ ^[0-9]+$ ]] || halt "cannot read the number of active E2c jobs"
  [ "$a" -eq 0 ] && break
  log "waiting: $a active E2c job(s); $(q "bash $SUB committed")"; sleep "$POLL"
done
log "all E2c jobs ended; $(q "bash $SUB spent")"
CP=$SCR/e2c/e2c_results_copy; AN=$SCR/e2c/e2c_analysis
rm -rf "$CP"; mkdir -p "$CP"
rsync -a -e "ssh -o BatchMode=yes" --exclude 'jobs/engine/' "anonymous@example.org:$E2C/results/" "$CP/" || halt "rsync of the E2c results failed"
want=$(q "grep ' pilot/e2c/analysis_e2c.R\$' $E2C/harness/HARNESS_MANIFEST" | cut -d' ' -f1)
[ "$(sha256sum "$WT/pilot/e2c/analysis_e2c.R" | cut -d' ' -f1)" = "$want" ] || halt "local analysis_e2c.R differs from the staged harness"
Rscript "$WT/pilot/e2c/analysis_e2c.R" "$CP" "$CP/production" "$AN" "$WT/pilot/e2c/E2C_FREEZE.md" \
  "$WT/docs/reviews/jasa_round1/e2-primary-analysis-2026-10-20/summary.csv" > "$SCR/e2c/e2c_analysis.log" 2>&1 \
  || halt "E2c analysis failed (see $SCR/e2c/e2c_analysis.log)"
log "analysis: $(grep '^E2C ANALYSIS' "$SCR/e2c/e2c_analysis.log")"
log "DONE; refused by the cap: ${REFUSED[*]:-none}; analysis in $AN"
