#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

echo "=== 1. spago build + spago test (selftest + 318 JSONTestSuite + 22 test_transform) ==="
spago test

echo ""
echo "=== 2. Build Rust serde_json reference oracle (offline, float_roundtrip) ==="
if [ ! -x build/serde_ref_target/debug/serde_ref ] && [ ! -x build/serde_ref_target/release/serde_ref ]; then
  (cd test/serde_ref && cargo build --offline --target-dir ../../build/serde_ref_target)
fi
SERDE_BIN="build/serde_ref_target/debug/serde_ref"
if [ -x build/serde_ref_target/release/serde_ref ]; then
  SERDE_BIN="build/serde_ref_target/release/serde_ref"
fi
"$SERDE_BIN" suite fixtures/JSONTestSuite/test_parsing

echo ""
echo "=== 3. 3-way engine check + Stage-1/Stage-2 tape CLI on real-world corpora ==="
for corpus in fixtures/corpora/twitter.json fixtures/corpora/citm_catalog.json fixtures/corpora/canada.json; do
  node -e "import('./output/Main/index.js').then(m => m.main())" check "$corpus"
  node -e "import('./output/Main/index.js').then(m => m.main())" tape "$corpus"
done
node -e "import('./output/Main/index.js').then(m => m.main())" parse-direct fixtures/JSONTestSuite/test_parsing/y_string_utf8.json >/dev/null

echo ""
echo "=== 4. Differential conformance + 500-case fuzzing vs Node.js, Python json, and Rust serde_json ==="
node test/diff_oracle.mjs

echo ""
echo "ALL TESTS PASSED."
