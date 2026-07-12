#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 1 ]]; then
  echo "Usage: bash scripts/status_group.sh <group_list.txt>"
  exit 1
fi
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
LIST_FILE="$1"
[[ "$LIST_FILE" = /* ]] || LIST_FILE="$ROOT/$LIST_FILE"
[[ -f "$LIST_FILE" ]] || { echo "Group file not found: $LIST_FILE" >&2; exit 1; }

cd "$ROOT"
while IFS= read -r cfg; do
  [[ "$cfg" =~ ^[[:space:]]*(#|$) ]] && continue
  run_id="$(grep -E '^[[:space:]]*run_id[[:space:]]*=' "$cfg" | head -1 | sed -E 's/.*"([^"]+)".*/\1/')"
  if [[ -f "outputs/$run_id/COMPLETED.ok" ]]; then
    status="COMPLETED"
  elif [[ -f "outputs/$run_id/INVALID_FINAL_POLICY.flag" ]]; then
    status="INVALID_FINAL"
  elif [[ -f "outputs/$run_id/checkpoints/checkpoint_latest.rds" || -f "outputs/$run_id/checkpoints/checkpoint_latest.rds.previous" ]]; then
    status="RESUMABLE"
  elif [[ -f "outputs/$run_id/logs/run_log.txt" ]]; then
    status="STARTED_NO_CHECKPOINT"
  else
    status="PENDING"
  fi
  printf '%-22s %s\n' "$status" "$run_id"
done < "$LIST_FILE"
