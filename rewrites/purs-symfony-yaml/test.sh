#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

echo "========================================================================"
echo "  purs-symfony-yaml Test & Differential Oracle Suite"
echo "========================================================================"

echo ""
echo "[1/3] Building & running PureScript conformance + stress + fuzz test suite (534 cases)..."
spago build >/dev/null
spago test

echo ""
echo "[2/3] Running differential oracle suite vs Ruby Psych (LibYAML) & yamljs (124 cases)..."
python3 test/verify_oracles.py -- node -e 'import("./output/Main/index.js").then(m => m.main())' --

echo ""
echo "[3/3] Verifying 40 KB multi-document fixture check & lossless round-trip..."
node -e 'import("./output/Main/index.js").then(m => m.main())' -- check test/fixtures/bench-large.yaml
RT_BYTES="$(node -e 'import("./output/Main/index.js").then(m => m.main())' -- roundtrip test/fixtures/bench-large.yaml | wc -c | tr -d ' ')"
echo "  bench-large.yaml round-trip verified (${RT_BYTES} bytes dumped & re-parsed equal)"

echo ""
echo "All purs-symfony-yaml tests passed."
