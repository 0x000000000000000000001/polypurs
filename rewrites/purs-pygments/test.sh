#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

PY_PKGS="${POLYPURS_PY_PKGS:-}"
BENCH_PY="${POLYPURS_UPSTREAM_REFS:-/tmp/polypurs-upstream-refs}/py-pygments/bench_pygments.py"

echo "========================================================================"
echo "  purs-pygments Test & Differential Oracle Suite"
echo "========================================================================"

echo ""
echo "[1/3] Building & running PureScript unit smoke suite..."
spago build >/dev/null
spago test

echo ""
echo "[2/3] Running 80-case differential oracle vs CPython Pygments 2.21.1..."
PYTHONPATH="$PY_PKGS" /usr/bin/python3 test/diff_pygments.py

echo ""
echo "[3/3] Verifying 100.7 KB multi-file corpus (627,776 HTML bytes) byte-for-byte parity..."
PYTHONPATH="$PY_PKGS" /usr/bin/python3 "$BENCH_PY" \
  verify fixtures/manifest.json \
  node -e 'import("./output/Main/index.js").then(m => m.main())' --

echo ""
echo "All purs-pygments tests passed."
