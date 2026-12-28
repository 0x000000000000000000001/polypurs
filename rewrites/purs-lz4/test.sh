#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

export CARGO_BUILD_JOBS=2
export GOMAXPROCS=2
export RAYON_NUM_THREADS=2

echo "=== [1/3] Compiling purs-lz4 with official purs ==="
spago build --offline

echo "=== [2/3] Running pure PureScript conformance + edge-case + fuzz suite (Test.Main) ==="
node -e "import('./output/Test.Main/index.js').then(m => m.main())"

echo "=== [3/3] Running bidirectional interoperability suite vs /opt/homebrew/bin/lz4 ==="
python3 test/interop_lz4.py --cmd node bin/purs-lz4-node.mjs

echo "ALL TESTS PASSED!"
