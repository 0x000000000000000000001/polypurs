#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

PY_PKGS="${POLYPURS_PY_PKGS:-}"
BENCH_PY="${POLYPURS_UPSTREAM_REFS:-/tmp/polypurs-upstream-refs}/py-jinja/bench_jinja.py"

echo "========================================================================"
echo "  purs-jinja Test & Differential Oracle Suite"
echo "========================================================================"

echo ""
echo "[1/3] Building & running PureScript unit smoke suite..."
spago build >/dev/null
spago test

echo ""
echo "[2/3] Running 130-case differential oracle vs CPython Jinja2 3.1.6..."
PYTHONPATH="$PY_PKGS" /usr/bin/python3 test/diff_jinja.py

echo ""
echo "[3/3] Verifying 151.5 KB realistic multi-template catalog HTML byte-for-byte parity..."
PYTHONPATH="$PY_PKGS" /usr/bin/python3 "$BENCH_PY" \
  verify fixtures/bench_templates.json catalog.html fixtures/bench_context.json \
  node -e 'import("./output/Main/index.js").then(m => m.main())' --

echo ""
echo "All purs-jinja tests passed."
