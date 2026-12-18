#!/bin/bash
# Lock-protected R_PARALLEL_PORT registry (breakage 16).
#   port_registry.sh alloc <owner_pid> <class> <job_name>   -> prints the port
#   port_registry.sh release <owner_pid>
#   port_registry.sh live-class <class>                       -> prints live entries of that class
#   port_registry.sh list
# Registry lines: "<port> <owner_pid> <class> <job_name> <timestamp>". Entries whose
# owner pid is dead are pruned on every locked operation. A port is handed out only
# if no registry entry holds it and nothing listens on it (ss). At most one live
# entry of class 'sim' (never two simulator jobs at once): alloc exits 3 otherwise.
set -euo pipefail
PILOT_DIR=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
REG=${PILOT_PORT_REGISTRY:-$(readlink -f "$PILOT_DIR/results")/port_registry}
LOCK="$REG.lock"
PORT_LO=${PILOT_PORT_LO:-11500}
PORT_HI=${PILOT_PORT_HI:-11999}
touch "$REG"

prune() {
  local tmp; tmp=$(mktemp "$REG.XXXX")
  while read -r port pid rest; do
    [ -z "${port:-}" ] && continue
    if kill -0 "$pid" 2>/dev/null; then echo "$port $pid $rest"; fi
  done < "$REG" > "$tmp"
  mv "$tmp" "$REG"
}

cmd=${1:-}
case "$cmd" in
  alloc)
    owner=$2; class=$3; name=$4
    exec 9>"$LOCK"; flock -w 60 9
    prune
    if [ "$class" = "sim" ] && awk '$3 == "sim" {f = 1} END {exit !f}' "$REG"; then
      echo "another sim-class pilot job is live:" >&2; awk '$3 == "sim"' "$REG" >&2; exit 3
    fi
    for ((p = PORT_LO; p <= PORT_HI; p++)); do
      if awk -v p="$p" '$1 == p {f = 1} END {exit !f}' "$REG"; then continue; fi
      if [ -n "$(ss -Htan "( sport = :$p )" 2>/dev/null)" ]; then continue; fi
      echo "$p $owner $class $name $(date -Is)" >> "$REG"
      echo "$p"
      exit 0
    done
    echo "no free port in $PORT_LO-$PORT_HI" >&2; exit 1 ;;
  release)
    owner=$2
    exec 9>"$LOCK"; flock -w 60 9
    tmp=$(mktemp "$REG.XXXX")
    awk -v o="$owner" '$2 != o' "$REG" > "$tmp" || true
    mv "$tmp" "$REG"
    prune ;;
  live-class)
    class=$2
    exec 9>"$LOCK"; flock -w 60 9
    prune
    awk -v c="$class" '$3 == c' "$REG" ;;
  list)
    exec 9>"$LOCK"; flock -w 60 9
    prune; cat "$REG" ;;
  *) echo "usage: $0 alloc|release|live-class|list ..." >&2; exit 2 ;;
esac
