#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"
command -v Rscript >/dev/null 2>&1 || { echo "Rscript not found" >&2; exit 1; }

echo "[1/2] Repository/config/input/GAMS checks"
Rscript scripts/validate_repository.R

echo "[2/2] Model semantics checks"
Rscript tests/model_semantics_test.R

echo "PREFLIGHT PASS"
