#!/usr/bin/env bash
# Ready-to-run quiet sequential benchmark script comparing purs-csv across
# all 6 PureScript backends (purust, gopurs, purjs, purs JS, phpurs, pypurs)
# against native Go stdlib `encoding/csv` and Python C `_csv`.
#
# Run on a quiet machine with no competing CPU loads:
#   ./bench.sh [iterations]
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

ITERS="${1:-5}"
HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
PYTHON312="$(command -v python3.13 || command -v python3.12 || command -v python3)"

mkdir -p fixtures/generated build
CORPUS="fixtures/generated/bench_4mb.csv"

echo "=== Generating deterministic 4 MB CSV benchmark corpus ==="
"$PYTHON312" - "$CORPUS" <<'PY'
import sys, hashlib
path = sys.argv[1]
regions = ["us-east", "eu-west", "ap-northeast", "latam-south"]
names = ['"Alice, M."', '"José ""El"" Niño"', '"太郎 日本語"', '"Rocket 🚀 Ops"']
notes = [
    '"plain note ok"',
    '"line1\nline2 with,comma"',
    '"quoted ""inner"" value"',
    '"café €99.50"',
]
currencies = ["USD", "EUR", "JPY", "GBP"]
buf = ["id,region,name,notes,amount,currency\r\n"]
for i in range(60000):
    buf.append(
        f"{i+1},{regions[i%4]},{names[(i*3)%4]},{notes[(i*5)%4]},"
        f"{(i*137)%100000}.{i%100},{currencies[(i*7)%4]}\r\n"
    )
data = "".join(buf).encode("utf-8")
with open(path, "wb") as fh:
    fh.write(data)
sha = hashlib.sha256(data).hexdigest()[:16]
print(f"  corpus={path} bytes={len(data)} rows=60000 sha256={sha}...")
PY

echo ""
echo "=== Building release artifacts (sequential) ==="
spago build >/dev/null
(cd test/go_oracle && go build -o ../../build/go_oracle .)
needs_rebuild() {
  local art
  for art in \
    build/purs-csv-go \
    build/purs-csv-rs \
    build/purjs-mod/Main/main.mjs \
    build/ws-phpurs/output/Main/main.bundle.php \
    build/ws-pypurs/output/Main/main.bundle.py; do
    if [ ! -e "$art" ]; then
      return 0
    fi
    if [ -n "$(find src -type f -newer "$art" 2>/dev/null | head -n 1)" ]; then
      return 0
    fi
  done
  return 1
}

if needs_rebuild; then
  ./test-backends.sh --release >/dev/null
fi

measure_ms() {
  local label="$1"
  shift
  local start end elapsed_ms
  start="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  "$@" >/dev/null
  end="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  elapsed_ms="$("$PYTHON312" -c "print(f'{($end - $start)/1e6:.2f}')")"
  printf "  %-34s %10s ms  (%d iters)\n" "$label" "$elapsed_ms" "$ITERS"
}

SIZE="$(wc -c < "$CORPUS" | tr -d ' ')"

echo ""
echo "=== Section A: Full parse ($CORPUS, $SIZE bytes, $ITERS iters) ==="
measure_ms "Go encoding/csv (native)" ./build/go_oracle bench "$CORPUS" "$ITERS"
measure_ms "Python _csv (native C)" "$PYTHON312" -c '
import csv, io, sys
raw = open(sys.argv[1], "r", encoding="utf-8", newline="").read()
iters = int(sys.argv[2])
total = 0
for _ in range(iters):
    for row in csv.reader(io.StringIO(raw, newline="")):
        total += len(row)
assert total > 0
' "$CORPUS" "$ITERS"
measure_ms "purs-csv (purust release)" ./build/purs-csv-rs bench "$CORPUS" "$ITERS"
measure_ms "purs-csv (gopurs release)" ./build/purs-csv-go bench "$CORPUS" "$ITERS"
measure_ms "purs-csv (purjs release)" node build/purjs-mod/Main/main.mjs bench "$CORPUS" "$ITERS"
measure_ms "purs-csv (purs JS)" node -e "import('./output/Main/index.js').then(m => m.main())" bench "$CORPUS" "$ITERS"
measure_ms "purs-csv (phpurs release)" php -d memory_limit=1G build/ws-phpurs/output/Main/main.bundle.php bench "$CORPUS" "$ITERS"
measure_ms "purs-csv (pypurs)" "$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py bench "$CORPUS" "$ITERS"

echo ""
echo "=== Section B: Streaming 64 KiB chunks ($CORPUS, $SIZE bytes, $ITERS iters) ==="
measure_ms "purs-csv stream (purust release)" ./build/purs-csv-rs bench-stream "$CORPUS" 65536 "$ITERS"
measure_ms "purs-csv stream (gopurs release)" ./build/purs-csv-go bench-stream "$CORPUS" 65536 "$ITERS"
measure_ms "purs-csv stream (purjs release)" node build/purjs-mod/Main/main.mjs bench-stream "$CORPUS" 65536 "$ITERS"
measure_ms "purs-csv stream (purs JS)" node -e "import('./output/Main/index.js').then(m => m.main())" bench-stream "$CORPUS" 65536 "$ITERS"
measure_ms "purs-csv stream (phpurs release)" php -d memory_limit=1G build/ws-phpurs/output/Main/main.bundle.php bench-stream "$CORPUS" 65536 "$ITERS"
measure_ms "purs-csv stream (pypurs)" "$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py bench-stream "$CORPUS" 65536 "$ITERS"
