#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"
DEST="${1:-outputs_download}"
rm -rf "$DEST" "${DEST}.tar.gz"
mkdir -p "$DEST"
printf 'run_id,status\n' > "$DEST/manifest.csv"

for run_dir in outputs/*; do
  [[ -d "$run_dir" ]] || continue
  run_id="$(basename "$run_dir")"
  [[ "$run_id" == _* ]] && continue
  status="INCOMPLETE"
  [[ -f "$run_dir/COMPLETED.ok" ]] && status="COMPLETED"
  [[ -f "$run_dir/INVALID_FINAL_POLICY.flag" ]] && status="INVALID_FINAL"
  printf '%s,%s\n' "$run_id" "$status" >> "$DEST/manifest.csv"
  mkdir -p "$DEST/$run_id"
  for item in COMPLETED.ok INVALID_FINAL_POLICY.flag; do
    [[ -f "$run_dir/$item" ]] && cp "$run_dir/$item" "$DEST/$run_id/"
  done
  for sub in config tables figures logs; do
    [[ -d "$run_dir/$sub" ]] && cp -a "$run_dir/$sub" "$DEST/$run_id/"
  done
done

if [[ -d "outputs/_group_logs" ]]; then
  cp -a "outputs/_group_logs" "$DEST/_group_logs"
fi

tar -czf "${DEST}.tar.gz" "$DEST"
echo "Created ${DEST}.tar.gz (checkpoints excluded; group logs included)"
