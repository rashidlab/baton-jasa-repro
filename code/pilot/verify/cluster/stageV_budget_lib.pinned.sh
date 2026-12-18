# stageV_budget_lib.sh -- shared budget functions for stageV_budget.sh, stageV_submit.sh, stageV_watchdog.sh and
# stageV.sbatch (sourced, not run). Requires STAGEV_FREEZE and STAGEV_LEDGER (from stageV_env.sh).
# ONE source for every budget number: the machine-readable "STAGEV_<NAME>: <value>" lines of the freeze file
# (Section 8): the TOTAL cap (PI ruling 2026-10-20 rebalancing/budget15: 15.0 core-h, replaces 12.0), the margins,
# every phase's Slurm --time, the watchdog lifetime, the poll and timeout constants and the main-array concurrency.
# ONE spend definition: the sum over every Stage V job (ledger jobs, the freeze's pre-counted external jobs
# STAGEV_PRECOUNTED_JOBS, and job ids passed explicitly; deduplicated, minus ids excluded) of sacct -X -D CPUTimeRAW
# (= AllocCPUS x Elapsed of each allocation; -D: every requeued attempt is a separate record and is counted; array
# tasks are separate records; running jobs to the moment of the query; pending records contribute 0), CROSS-CHECKED
# against squeue (review F1, slurmdbd start-record lag): every job or array task that squeue lists as allocated (any
# state but PENDING) counts at least squeue elapsed x allocated CPUs, i.e. max(sacct, squeue) per task, so a task
# whose start has not reached slurmdbd (sacct PENDING / 0 / no record) is not read as 0.
# Every external call is "timeout -k 2 <s>" (review F3: SIGKILL 2 s after SIGTERM; bound per call <s> + 2 s).
# Fails closed: return 2 on any unreadable parameter, sacct or squeue error/timeout, unparseable squeue output, a
# malformed pre-counted line, or a job sacct does not know.

# Parameter: exactly one line "STAGEV_<NAME>: <non-negative number>" in the freeze file; prints the number.
stagev_param() {
  local name=${1:?parameter name} v n
  [ -r "${STAGEV_FREEZE:-}" ] || { echo "freeze file not readable: ${STAGEV_FREEZE:-unset}" >&2; return 2; }
  n=$(grep -c "^${name}:" "$STAGEV_FREEZE" || true)
  [ "$n" = 1 ] || { echo "freeze file has $n $name lines (need exactly 1)" >&2; return 2; }
  v=$(sed -n "s/^${name}:[[:space:]]*\([0-9][0-9]*\(\.[0-9][0-9]*\)\{0,1\}\)[[:space:]]*\$/\1/p" "$STAGEV_FREEZE")
  [ -n "$v" ] || { echo "bad $name value in $STAGEV_FREEZE" >&2; return 2; }
  echo "$v"
}
# Cap: as stagev_param, and strictly positive.
stagev_cap() {
  local v; v=$(stagev_param STAGEV_TOTAL_CAP_CORE_H) || return 2
  awk -v v="$v" 'BEGIN {exit !(v > 0)}' || { echo "bad STAGEV_TOTAL_CAP_CORE_H value in $STAGEV_FREEZE" >&2; return 2; }
  echo "$v"
}
# Worst-case allocation (core-h, 3 decimals) of <tasks> x <cpus> jobs that run to their --time of <minutes>, plus the
# Slurm KillWait allowance (STAGEV_KILLWAIT_MAX_S, checked against the live config by stageV_submit.sh) per job.
stagev_worst() {
  local nt=${1:?tasks} cp=${2:?cpus} mins=${3:?minutes} k
  k=$(stagev_param STAGEV_KILLWAIT_MAX_S) || return 2
  awk -v n="$nt" -v c="$cp" -v m="$mins" -v k="$k" 'BEGIN {printf "%.3f\n", n * c * (m * 60 + k) / 3600}'
}
# Slurm time string for <minutes> (integer): HH:MM:00.
stagev_tstr() { awk -v m="${1:?minutes}" 'BEGIN {if (m !~ /^[0-9]+$/ || m < 1) exit 1; printf "%02d:%02d:00\n", int(m / 60), m % 60}'; }
# Task-table facts (freeze/stageV_tasks.tsv): number of tasks of <phase>; their (single) cpus value.
stagev_ntasks() { awk -F'\t' -v p="${1:?phase}" 'NR > 1 && $1 == p {n++} END {print n + 0}' "$STAGEV/freeze/stageV_tasks.tsv"; }
stagev_cpus() {
  local c; c=$(awk -F'\t' -v p="${1:?phase}" 'NR > 1 && $1 == p {print $10}' "$STAGEV/freeze/stageV_tasks.tsv" | sort -u)
  [[ "$c" =~ ^[0-9]+$ ]] || { echo "phase $1: cpus not one integer in the task table ($c)" >&2; return 2; }
  echo "$c"
}

# Pre-counted external jobs (PI ruling 2026-10-21 item 1: the one-seed rebalancing diagnostic, separate Slurm jobs run
# before Stage V, counts toward the 15.0 total). Exactly one freeze line "STAGEV_PRECOUNTED_JOBS: <id>[,<id>...]" or
# "STAGEV_PRECOUNTED_JOBS: NONE" (the explicit token for "no pre-counted job"); prints the ids one per line (nothing
# for NONE). Round 5 (review D5): an EMPTY value is not "none" but "not filled in", and fails closed (return 2), so a
# forgotten line can never read as zero pre-counted spend. Missing, duplicated or malformed (anything but NONE or
# comma-separated integers, no spaces inside, no empty element) -> return 2 (fail closed).
stagev_precounted() {
  local n v
  [ -r "${STAGEV_FREEZE:-}" ] || { echo "freeze file not readable: ${STAGEV_FREEZE:-unset}" >&2; return 2; }
  n=$(grep -c '^STAGEV_PRECOUNTED_JOBS:' "$STAGEV_FREEZE" || true)
  [ "$n" = 1 ] || { echo "freeze file has $n STAGEV_PRECOUNTED_JOBS lines (need exactly 1)" >&2; return 2; }
  v=$(sed -n 's/^STAGEV_PRECOUNTED_JOBS://p' "$STAGEV_FREEZE" | sed 's/^[[:space:]]*//; s/[[:space:]]*$//')
  [ -n "$v" ] || { echo "STAGEV_PRECOUNTED_JOBS is empty in $STAGEV_FREEZE: fill in the job ids or NONE (fail closed, review D5)" >&2; return 2; }
  [ "$v" = NONE ] && return 0
  [[ "$v" =~ ^[0-9]+(,[0-9]+)*$ ]] || { echo "malformed STAGEV_PRECOUNTED_JOBS value '$v' in $STAGEV_FREEZE" >&2; return 2; }
  echo "$v" | tr ',' '\n'
}
# Every Stage V job id to count: ledger ids, then pre-counted ids (not deduplicated here). Return 2 on a bad freeze line.
# Round 5 (review D1; PI ruling 2026-10-21b item 3, missing accounting data is never zero spend): the ledger is read
# ONCE (one cat; a last line without a trailing newline counts); return 2 if it exists but is unreadable, the read
# fails, or a non-empty line does not start with an integer job id. STAGEV_REQUIRE_LABELS (space-separated ledger
# labels, set by the caller for every step after the first submission: stageV_submit.sh pre/full/main/readout, the
# watchdog) makes a MISSING ledger, or one without a job of each label, an error too (return 2): the earlier
# submissions it would have recorded happened, so their spend must not read as 0. STAGEV_REQUIRE_JOB (a job id) must
# also be in the ledger (the watchdog: its own array, recorded before the watchdog was submitted). With neither set
# (build, the first submission) a missing or empty ledger means no Stage V job yet.
stagev_ids() {
  local L=${STAGEV_LEDGER:-} c="" l p
  [ -n "$L" ] || { echo "STAGEV_LEDGER unset (fail closed)" >&2; return 2; }
  if [ -e "$L" ]; then
    [ -r "$L" ] || { echo "ledger $L exists but is not readable (fail closed: its jobs would read as 0)" >&2; return 2; }
    c=$(cat -- "$L") || { echo "ledger $L read failed (fail closed)" >&2; return 2; }
    printf '%s\n' "$c" | awk -F'\t' 'NF && $1 !~ /^[0-9]+$/ {bad = 1} END {exit bad}' \
      || { echo "ledger $L has a line without an integer job id (fail closed)" >&2; return 2; }
  elif [ -n "${STAGEV_REQUIRE_LABELS:-}${STAGEV_REQUIRE_JOB:-}" ]; then
    echo "ledger $L missing after a Stage V submission (needs: ${STAGEV_REQUIRE_LABELS:-} ${STAGEV_REQUIRE_JOB:-}; fail closed)" >&2; return 2
  fi
  for l in ${STAGEV_REQUIRE_LABELS:-}; do
    printf '%s\n' "$c" | awk -F'\t' -v l="$l" '$2 == l {f = 1} END {exit !f}' \
      || { echo "ledger $L has no '$l' job (fail closed: that phase's spend would read as 0)" >&2; return 2; }
  done
  if [ -n "${STAGEV_REQUIRE_JOB:-}" ]; then
    printf '%s\n' "$c" | awk -F'\t' -v j="$STAGEV_REQUIRE_JOB" '$1 == j {f = 1} END {exit !f}' \
      || { echo "ledger $L does not hold job $STAGEV_REQUIRE_JOB (fail closed)" >&2; return 2; }
  fi
  [ -z "$c" ] || printf '%s\n' "$c" | awk -F'\t' 'NF {print $1}'
  p=$(stagev_precounted) || return 2
  [ -z "$p" ] || echo "$p"
}
# squeue terminal states (a job in any other state, or an unknown one, is treated as active: conservative).
STAGEV_SQ_TERMINAL='^(COMPLETED|FAILED|CANCELLED|TIMEOUT|OUT_OF_MEMORY|NODE_FAIL|PREEMPTED|BOOT_FAIL|DEADLINE|SPECIAL_EXIT|REVOKED)$'
# Allocations seen by squeue (F1). stdin: squeue -h -r -o "%i %T %M %C" lines (job or array task id, state, elapsed
# [D-][H:]M:SS, allocated CPUs). stdout: "<id> <elapsed s> <cpus>" for every line not PENDING (RUNNING, COMPLETING,
# CONFIGURING, SUSPENDED, and terminal records still in slurmctld memory: a superset of RUNNING, conservative under
# max()). Return 2 on any line that does not parse (fail closed).
stagev_sq_alloc() {
  awk 'function secs(s,   d, n, a, i, t) { d = 0
         if (s ~ /^[0-9]+-/) { d = s; sub(/-.*/, "", d); sub(/^[0-9]+-/, "", s) }
         if (s !~ /^[0-9]+(:[0-9]+)(:[0-9]+)?$/) return -1
         n = split(s, a, ":"); t = 0; for (i = 1; i <= n; i++) t = t * 60 + a[i]; return d * 86400 + t }
       NF == 0 {next}
       NF != 4 || $4 !~ /^[0-9]+$/ {bad = 1; exit}
       $2 == "PENDING" {next}
       {e = secs($3); if (e < 0) {bad = 1; exit}; print $1, e, $4}
       END {exit bad}' || { echo "squeue output not parseable" >&2; return 2; }
}
# The same, queried for every job of the submitting user (squeue -u, all states still in memory: -t all), for spend
# computations outside the watchdog (admission check, spent, readout). The caller filters to Stage V ids.
# Round 5 (review D4): the same single squeue call also lists each record's base job id and name (%F %j); any job
# named stageV* (stageV, stageV_build, stageV_watchdog) whose base id is neither in the ledger nor pre-counted is an
# unrecorded Stage V job (an sbatch that hung or was interrupted after slurmctld accepted it): return 2 (fail closed),
# so every admission check, `spent` and the readout refuse until it is reconciled. Residual [I]: a job slurmctld has
# already purged (MinJobAge after its end) is not listed; the submit-path marker (stageV_submit.sh) covers that case.
stagev_running() {
  local qt=${STAGEV_QT:-20} q known un
  known=$(stagev_ids) || return 2
  # Round 5b: explicit "|" delimiter (a job name of any other user job may contain spaces); the name is fields 6..NF
  # rejoined with "|", so a "|" inside a name cannot break the parse. Fewer than 6 fields on a non-blank line: fail closed.
  q=$(timeout -k 2 "$qt" squeue -h -r -t all -u "${USER:-$(id -un)}" -o "%i|%T|%M|%C|%F|%j" 2>/dev/null) || { echo "squeue failed" >&2; return 2; }
  printf '%s\n' "$q" | awk -F'|' '$0 !~ /^[ \t]*$/ && NF < 6 {bad = 1} END {exit bad}' || { echo "squeue output not parseable" >&2; return 2; }
  un=$(printf '%s\n' "$q" | awk -F'|' -v k="$(printf '%s\n' "$known" | paste -sd, -)" 'BEGIN {n = split(k, a, ","); for (i = 1; i <= n; i++) if (a[i] != "") kn[a[i]] = 1}
         NF >= 6 { nm = $6; for (i = 7; i <= NF; i++) nm = nm "|" $i }
         NF >= 6 && nm ~ /^stageV/ && !($5 in kn) {print $5 " (" nm ")"}' | sort -u | paste -sd' ' -)
  [ -z "$un" ] || { echo "unrecorded Stage V job(s) in squeue, not in the ledger or pre-counted: $un (fail closed, review D4)" >&2; return 2; }
  printf '%s\n' "$q" | awk -F'|' 'NF >= 6 {print $1, $2, $3, $4}' | stagev_sq_alloc
}

# Spent (core-h, 3 decimals) over ledger jobs + pre-counted jobs + extra job ids given as arguments, minus ids given as
# "-<id>". ONE sacct call for all ids (so a poll costs at most one query timeout); every requested id must appear in
# the output (its allocation record(s), or its array task records "<id>_<n>"). squeue cross-check (F1): the
# allocations come from STAGEV_ALLOC ("<id> <elapsed s> <cpus>" lines, from the caller's own squeue call) when
# STAGEV_ALLOC_GIVEN=1 (the watchdog), else from one stagev_running call (made before sacct; it also reconciles squeue
# against the ledger, D4). Per allocated task t of a counted job:
# added max(0, elapsed_t x cpus_t - smallest sacct CPUTimeRAW record of t (0 if sacct has none)), so the task counts at
# least max(sacct, squeue); never less than the sacct sum. A positive addition is reported on stderr.
stagev_spent() {
  local ids=() ex=() j s qt=${STAGEV_QT:-20} list run="" out
  list=$(stagev_ids) || return 2
  # Outside the watchdog the squeue call (cross-check and the D4 reconciliation) is made FIRST, so it runs even when no
  # job is recorded yet (build admission): an unrecorded stageV* job blocks the first submission too.
  if [ "${STAGEV_ALLOC_GIVEN:-0}" = 1 ]; then run=${STAGEV_ALLOC:-}; else run=$(stagev_running) || return 2; fi
  [ -z "$list" ] || while read -r j; do ids+=("$j"); done <<< "$list"
  for j in "$@"; do case "$j" in -*) ex+=("${j#-}");; '') ;; *) ids+=("$j");; esac; done
  [ ${#ids[@]} -gt 0 ] || { echo 0.000; return 0; }
  list=$(printf '%s\n' "${ids[@]}" | sort -u)
  for j in "${ex[@]}"; do list=$(echo "$list" | awk -v x="$j" '$0 != x'); done
  [ -n "$list" ] || { echo 0.000; return 0; }
  for j in $list; do [[ "$j" =~ ^[0-9]+$ ]] || { echo "bad job id '$j'" >&2; return 2; }; done
  s=$(timeout -k 2 "$qt" sacct -j "$(echo $list | tr ' ' ',')" -X -D -n -P -o JobID,CPUTimeRAW 2>/dev/null) || { echo "sacct failed" >&2; return 2; }
  for j in $list; do
    echo "$s" | awk -F'|' -v j="$j" '$1 == j || index($1, j "_") == 1 {f=1} END {exit !f}' || { echo "sacct knows nothing of job $j" >&2; return 2; }
  done
  echo "$s" | awk -F'|' '$2 !~ /^[0-9]+$/ {bad=1} END {exit bad}' || { echo "non-numeric CPUTimeRAW" >&2; return 2; }
  out=$( { [ -z "$run" ] || printf '%s\n' "$run" | sed 's/^/R /'; printf '%s\n' "$s" | sed 's/^/S|/'; } |
    awk -v ids="$(echo $list | tr ' ' ',')" '
      BEGIN {n = split(ids, a, ",")}
      function want(x,   i) {for (i = 1; i <= n; i++) if (x == a[i] || index(x, a[i] "_") == 1) return 1; return 0}
      substr($0, 1, 2) == "R " {split($0, f, " "); if (f[4] !~ /^[0-9]+$/ || f[3] !~ /^[0-9]+$/) {bad = 1; exit}
                                if (want(f[2])) {v = f[3] * f[4]; if (!(f[2] in sq) || v > sq[f[2]]) sq[f[2]] = v}; next}
      substr($0, 1, 2) == "S|" {split($0, f, "|"); t += f[3]; if (!(f[2] in mn) || f[3] + 0 < mn[f[2]]) mn[f[2]] = f[3] + 0; next}
      END {if (bad) exit 1; add = 0; na = 0
           for (k in sq) {m = (k in mn) ? mn[k] : 0; if (sq[k] > m) {add += sq[k] - m; na++}}
           printf "%.3f %.4f %d\n", (t + add) / 3600, add / 3600, na}') || { echo "squeue cross-check failed" >&2; return 2; }
  set -- $out
  [ "$3" = 0 ] || echo "squeue cross-check: +$2 core-h for $3 allocated task(s) that sacct under-reports (slurmdbd lag)" >&2
  echo "$1"
}

# Ledger and pre-counted jobs not yet in a terminal state (sacct -X -D State; a REQUEUED record is an ended attempt, the next attempt
# has its own record); prints them; returns 1 if any, 2 on query failure.
stagev_active() {
  local j s qt=${STAGEV_QT:-20} list
  list=$(stagev_ids) || return 2               # ledger + pre-counted: a pre-counted job still running blocks admission
  [ -n "$list" ] || return 0
  for j in $list; do [[ "$j" =~ ^[0-9]+$ ]] || { echo "bad job id '$j'" >&2; return 2; }; done
  s=$(timeout -k 2 "$qt" sacct -j "$(echo "$list" | sort -u | paste -sd,)" -X -D -n -P -o JobID,State 2>/dev/null) || { echo "sacct failed" >&2; return 2; }
  s=$(echo "$s" | awk -F'|' 'NF >= 2 && $2 !~ /^(COMPLETED|FAILED|CANCELLED|TIMEOUT|OUT_OF_MEMORY|NODE_FAIL|PREEMPTED|BOOT_FAIL|DEADLINE|REQUEUED)/')
  [ -z "$s" ] || { echo "$s"; return 1; }
}

# Watchdog heartbeat check (used by every main task at start and every STAGEV_HB_CHECK_S while it runs).
# Heartbeat file: one line "<beat epoch> <deadline epoch>", rewritten by the watchdog on every loop; deadline = the
# time at which the counted total could first reach cap - cancel margin if the array spent at its maximum rate from
# the watchdog's last successful measurement. OK iff readable, well formed, now - beat <= <stale s>, now < deadline.
# The read is bounded (F3): timeout -k 2 <qt> (3rd argument, default STAGEV_QT, else 8); a read that fails or times out
# is "no heartbeat". "now" is taken AFTER the read, so a slow read cannot make an expired deadline look current.
stagev_hb_ok() {
  local f=${1:?heartbeat file} st=${2:?stale s} qt=${3:-${STAGEV_QT:-8}} line now b d
  line=$(timeout -k 2 "$qt" head -n 1 -- "$f" 2>/dev/null) || { echo "no watchdog heartbeat $f (missing, unreadable or read timed out)"; return 1; }
  now=$(date +%s)
  read -r b d <<< "$line"
  [[ "$b" =~ ^[0-9]+$ && "$d" =~ ^[0-9]+$ ]] || { echo "malformed watchdog heartbeat $f"; return 1; }
  [ $((now - b)) -le "$st" ] || { echo "watchdog heartbeat stale ($((now - b)) s > $st s)"; return 1; }
  [ "$now" -lt "$d" ] || { echo "budget deadline reached (now $now >= deadline $d)"; return 1; }
}
