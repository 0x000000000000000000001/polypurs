#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

PY_PKGS="${POLYPURS_PY_PKGS:-}"
BENCH_PY="${POLYPURS_UPSTREAM_REFS:-/tmp/polypurs-upstream-refs}/py-black/bench_black.py"

echo "========================================================================"
echo "  purs-black Test & Differential Oracle Suite"
echo "========================================================================"

echo ""
echo "[1/3] Building & running PureScript unit smoke suite..."
spago build >/dev/null
spago test

echo ""
echo "[2/3] Running 105-case differential oracle vs CPython black 25.11.0..."
PYTHONPATH="$PY_PKGS" /usr/bin/python3 test/diff_black.py

echo ""
echo "[3/3] Verifying 85.3 KB realistic Python codebase byte-for-byte parity..."
PYTHONPATH="$PY_PKGS" /usr/bin/python3 "$BENCH_PY" \
  verify fixtures/bench_app.py 88 \
  node -e 'import("./output/Main/index.js").then(m => m.main())' --

echo ""
echo "All purs-black tests passed."
