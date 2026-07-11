#!/usr/bin/env bash
set -euo pipefail
if [ "$#" -lt 1 ]; then
  echo "Usage: bash scripts/run_cloud.sh <config_file>"
  exit 1
fi
cd "$(dirname "$0")/.."
CONFIG="$1"
Rscript R/run_experiment.R "$CONFIG"
