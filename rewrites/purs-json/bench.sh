#!/usr/bin/env bash
# Ready-to-run quiet sequential benchmark script comparing purs-json across
# PureScript backends (purs JS, purjs, gopurs, purust, phpurs, pypurs --dev)
# against upstream native engines (Rust serde_json, Node.js V8 JSON, Python json).
#
# Methodology:
# - Section A (bench-dom): apples-to-apples 1 parse + 1 compact UTF-8 stringify
#   per iteration (ensure_ascii=False in Python, exact iters in serde_ref).
# - Section B (bench-tape): simdjson-style Stage-2 zero-copy tape indexing only.
#
# Run on a quiet machine with no competing CPU loads:
#   ./bench.sh [iterations]
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

ITERS="${1:-10}"
HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
PYTHON312="$(command -v python3.13 || command -v python3.12 || command -v python3)"

CORPORA=(
  "fixtures/corpora/twitter.json"
  "fixtures/corpora/citm_catalog.json"
  "fixtures/corpora/canada.json"
)

echo "=== Building release artifacts (sequential) ==="
spago build >/dev/null
"$HTDOCS/purjs/bin/purjs" --release --main Main --output build/purjs-mod --jobs 2 >/dev/null
if [ ! -x build/purs-json-go ] \
  || [ ! -x build/purs-json-rs ] \
  || [ ! -f build/ws-phpurs/output/Main/main.bundle.php ] \
  || [ ! -f build/ws-pypurs/output/Main/main.bundle.py ]; then
  ./test-backends.sh --release >/dev/null
fi
(cd test/serde_ref && cargo build --release --offline --target-dir ../../build/serde_ref_target >/dev/null 2>&1)

SERDE_BIN="build/serde_ref_target/release/serde_ref"

measure_ms() {
  local label="$1"
  shift
  local start end elapsed_ms
  start="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  "$@" >/dev/null
  end="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  elapsed_ms="$("$PYTHON312" -c "print(f'{($end - $start)/1e6:.2f}')")"
  printf "  %-32s %10s ms  (%d iters)\n" "$label" "$elapsed_ms" "$ITERS"
}

for corpus in "${CORPORA[@]}"; do
  size="$(wc -c < "$corpus" | tr -d ' ')"
  echo ""
  echo "=== Corpus: $corpus ($size bytes, $ITERS iters DOM parse+stringify) ==="
  measure_ms "serde_json (Rust native)" "$SERDE_BIN" bench "$corpus" "$ITERS"
  measure_ms "Node.js V8 JSON (native)" node -e '
    const fs = require("fs");
    const raw = fs.readFileSync(process.argv[1], "utf8");
    const iters = Number(process.argv[2]);
    let acc = 0;
    for (let i = 0; i < iters; i++) {
      const v = JSON.parse(raw);
      acc = (acc + JSON.stringify(v).length) % 65521;
    }
    if (acc < 0) process.exit(1);
  ' "$corpus" "$ITERS"
  measure_ms "Python json (native C)" "$PYTHON312" -c '
import json, sys
raw = open(sys.argv[1], "rb").read().decode("utf-8")
iters = int(sys.argv[2])
acc = 0
for _ in range(iters):
    v = json.loads(raw)
    acc = (acc + len(json.dumps(v, ensure_ascii=False, separators=(",", ":")))) % 65521
assert acc >= 0
' "$corpus" "$ITERS"
  measure_ms "purs-json (purust release)" ./build/purs-json-rs bench-dom "$corpus" "$ITERS"
  measure_ms "purs-json (gopurs release)" ./build/purs-json-go bench-dom "$corpus" "$ITERS"
  measure_ms "purs-json (purjs release)" node build/purjs-mod/Main/main.mjs bench-dom "$corpus" "$ITERS"
  measure_ms "purs-json (purs JS)" node -e "import('./output/Main/index.js').then(m => m.main())" bench-dom "$corpus" "$ITERS"
  measure_ms "purs-json (phpurs release)" php -d memory_limit=512M -d precision=-1 build/ws-phpurs/output/Main/main.bundle.php bench-dom "$corpus" "$ITERS"
  measure_ms "purs-json (pypurs --dev)" "$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py bench-dom "$corpus" "$ITERS"

  echo "--- Corpus: $corpus ($size bytes, $ITERS iters Stage-2 Tape indexBytes) ---"
  measure_ms "purs-json tape (purust release)" ./build/purs-json-rs bench-tape "$corpus" "$ITERS"
  measure_ms "purs-json tape (gopurs release)" ./build/purs-json-go bench-tape "$corpus" "$ITERS"
  measure_ms "purs-json tape (purjs release)" node build/purjs-mod/Main/main.mjs bench-tape "$corpus" "$ITERS"
  measure_ms "purs-json tape (purs JS)" node -e "import('./output/Main/index.js').then(m => m.main())" bench-tape "$corpus" "$ITERS"
  measure_ms "purs-json tape (phpurs release)" php -d memory_limit=512M -d precision=-1 build/ws-phpurs/output/Main/main.bundle.php bench-tape "$corpus" "$ITERS"
  measure_ms "purs-json tape (pypurs --dev)" "$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py bench-tape "$corpus" "$ITERS"
done
