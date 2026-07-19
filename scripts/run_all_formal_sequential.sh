#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
LIST_FILE="${1:-$ROOT/configs/groups/all_66.txt}"
[[ "$LIST_FILE" = /* ]] || LIST_FILE="$ROOT/$LIST_FILE"
command -v Rscript >/dev/null 2>&1 || { echo "Rscript not found" >&2; exit 1; }
[[ -f "$LIST_FILE" ]] || { echo "Group file not found: $LIST_FILE" >&2; exit 1; }

cd "$ROOT"
mapfile -t CONFIGS < <(grep -vE '^[[:space:]]*(#|$)' "$LIST_FILE")
for CONFIG in "${CONFIGS[@]}"; do
  echo "Running $CONFIG"
  Rscript R/run_experiment.R "$CONFIG"
done
