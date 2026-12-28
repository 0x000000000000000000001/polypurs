#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

echo "========================================================================"
echo "  purs-prettier Test & Prettier 3.9.4 Differential Parity Suite"
echo "========================================================================"

echo ""
echo "[1/3] Building & running PureScript conformance, idempotency, AST & stress suite..."
timeout 120 spago build >/dev/null
TEST_OUT="$(timeout 60 spago test 2>&1)"
printf '%s\n' "$TEST_OUT"
grep -q "PURS_PRETTIER_TEST_STATUS=PASS" <<< "$TEST_OUT"

echo ""
echo "[2/3] Running differential byte-for-byte parity check vs Prettier 3.9.4..."
timeout 60 node test/verify_prettier_parity.mjs

echo ""
echo "[3/3] Verifying Main deterministic workload checksums..."
MAIN_OUT="$(timeout 30 node -e 'import("./output/Main/index.js").then(m => m.main())')"
printf '%s\n' "$MAIN_OUT"
if grep -q "=ERR:" <<< "$MAIN_OUT"; then
  echo "ERROR: Main workload reported formatting error" >&2
  exit 1
fi

echo ""
echo "All purs-prettier tests passed."
