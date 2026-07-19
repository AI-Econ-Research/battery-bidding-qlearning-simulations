#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 1 ]]; then
  echo "Usage: bash scripts/run_group_parallel.sh <group_list.txt> [workers]"
  exit 1
fi

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
LIST_FILE="$1"
[[ "$LIST_FILE" = /* ]] || LIST_FILE="$ROOT/$LIST_FILE"
WORKERS="${2:-4}"

if [[ ! -f "$LIST_FILE" ]]; then
  echo "Group file not found: $LIST_FILE" >&2
  exit 1
fi
if ! [[ "$WORKERS" =~ ^[1-9][0-9]*$ ]]; then
  echo "workers must be a positive integer" >&2
  exit 1
fi
command -v Rscript >/dev/null 2>&1 || { echo "Rscript not found" >&2; exit 1; }

cd "$ROOT"
LOG_ROOT="outputs/_group_logs/$(basename "$LIST_FILE" .txt)"
mkdir -p "$LOG_ROOT"

run_one() {
  local cfg="$1"
  local name
  name="$(basename "$cfg" .R)"
  echo "START $(date -Is) $cfg" >>"$LOG_ROOT/${name}.out"
  Rscript R/run_experiment.R "$cfg" >>"$LOG_ROOT/${name}.out" 2>>"$LOG_ROOT/${name}.err"
  echo "END $(date -Is) $cfg" >>"$LOG_ROOT/${name}.out"
}
export -f run_one
export LOG_ROOT

mapfile -t CONFIGS < <(grep -vE '^[[:space:]]*(#|$)' "$LIST_FILE")
if [[ ${#CONFIGS[@]} -eq 0 ]]; then
  echo "No configs found in $LIST_FILE" >&2
  exit 1
fi
printf '%s\0' "${CONFIGS[@]}" | xargs -0 -r -n1 -P "$WORKERS" bash -c 'run_one "$0"'
