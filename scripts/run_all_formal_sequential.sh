#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
while IFS= read -r CONFIG; do
  [ -z "$CONFIG" ] && continue
  echo "Running $CONFIG"
  Rscript R/run_experiment.R "$CONFIG"
done < <(find configs/generated -maxdepth 1 -type f -name '*.R' | sort)
