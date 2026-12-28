#!/usr/bin/env bash
# Ready-to-run quiet sequential benchmark script for purs-cmark.
# Run on an idle machine (NOT concurrently with heavy builds) for clean wall-time measurements.
#
# Compares:
#   - purs JS (Node.js V8)
#   - purjs --release (Node.js V8)
#   - gopurs --release (Go native binary)
#   - purust --release (Rust native binary)
#   - phpurs --dev (PHP 8.x OPcache JIT; see COMPILER_BOTTLENECKS.md for --release STArray.peek bug)
#   - pypurs --release (Python 3.12+)
#   - Optional upstream native references if installed in PATH: cmark, cmark-gfm, pulldown-cmark, marked, goldmark
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
CORPUS="$ROOT/bench/corpus.md"
ITERS="${ITERS:-20}"
ROUNDS="${ROUNDS:-5}"
MODE_FLAG=""

while [ "$#" -gt 0 ]; do
  case "$1" in
    --iters) ITERS="$2"; shift 2 ;;
    --rounds) ROUNDS="$2"; shift 2 ;;
    --gfm) MODE_FLAG="--gfm-mode"; shift ;;
    --corpus) CORPUS="$2"; shift 2 ;;
    *) echo "Usage: $0 [--iters N] [--rounds N] [--gfm] [--corpus path]" >&2; exit 2 ;;
  esac
done

PYTHON_BIN=""
for cand in /opt/homebrew/bin/python3.13 /opt/homebrew/bin/python3.12 python3.13 python3.12 python3; do
  if command -v "$cand" >/dev/null 2>&1; then
    if "$cand" -c "import sys; assert sys.version_info >= (3, 12)" 2>/dev/null; then
      PYTHON_BIN="$cand"
      break
    fi
  fi
done
if [ -z "$PYTHON_BIN" ]; then
  echo "ERROR: Python 3.12+ not found (required for pypurs and benchmark timing)" >&2
  exit 1
fi

if [ ! -f "$CORPUS" ]; then
  echo "ERROR: corpus file not found: $CORPUS" >&2
  exit 1
fi

CORPUS_BYTES=$(wc -c < "$CORPUS" | tr -d ' ')
echo "=== purs-cmark Sequential Benchmark ==="
echo "Corpus: $CORPUS ($CORPUS_BYTES bytes), iters/round=$ITERS, rounds=$ROUNDS, mode=${MODE_FLAG:-commonmark}"
echo ""

# Ensure all targets are built and parity-verified first
"$ROOT/test-backends.sh" --release-matrix

ORACLE_LINE=""

bench_cmd() {
  local label="$1"
  shift
  # Warmup + deterministic correctness oracle check
  local out
  out=$("$@" --bench "$CORPUS" --iters "$ITERS" $MODE_FLAG)
  if [ -z "$ORACLE_LINE" ]; then
    ORACLE_LINE="$out"
  elif [ "$out" != "$ORACLE_LINE" ]; then
    echo "ERROR [$label]: bench oracle mismatch! expected '$ORACLE_LINE', got '$out'" >&2
    exit 1
  fi

  "$PYTHON_BIN" - "$label" "$ROUNDS" "$CORPUS_BYTES" "$ITERS" "$@" --bench "$CORPUS" --iters "$ITERS" $MODE_FLAG <<'PY'
import statistics, subprocess, sys, time

label = sys.argv[1]
rounds = int(sys.argv[2])
corpus_bytes = int(sys.argv[3])
iters = int(sys.argv[4])
cmd = [a for a in sys.argv[5:] if a]

times_ms = []
for _ in range(rounds):
    t0 = time.perf_counter()
    subprocess.run(cmd, check=True, stdout=subprocess.DEVNULL)
    t1 = time.perf_counter()
    times_ms.append((t1 - t0) * 1000.0)

med = statistics.median(times_ms)
mn = min(times_ms)
mx = max(times_ms)
total_mb = (corpus_bytes * iters) / (1024.0 * 1024.0)
mb_s = total_mb / (med / 1000.0) if med > 0 else 0.0
print(f"  {label:<20s} median={med:8.2f} ms  (min={mn:7.2f}, max={mx:7.2f})  throughput={mb_s:6.2f} MB/s")
PY
}

echo "--- PureScript Backends ---"
bench_cmd "purs-js (Node)" node "$ROOT/build/purs-js/run.mjs"
bench_cmd "purjs (Node)" node "$ROOT/build/purjs-parity---release/Test.Main/main.mjs"
bench_cmd "gopurs (Go)" "$ROOT/build/purs-cmark-go---release"
if [ -x "$ROOT/build/purs-cmark-rust---release" ]; then
  bench_cmd "purust (Rust rel)" "$ROOT/build/purs-cmark-rust---release"
elif [ -x "$ROOT/build/purs-cmark-rust---dev" ]; then
  bench_cmd "purust (Rust dev)" "$ROOT/build/purs-cmark-rust---dev"
fi
bench_cmd "phpurs (PHP JIT)" php -d xdebug.mode=off -d memory_limit=512M -d opcache.enable_cli=1 -d opcache.jit_buffer_size=128M -d opcache.jit=1254 "$ROOT/build/phpurs---dev/Test.Main/main.mod.php"
bench_cmd "pypurs (Python)" "$PYTHON_BIN" "$ROOT/build/pypurs---release/Test.Main/main.py"
echo "  Oracle verified across all 6 backends: $ORACLE_LINE"

echo ""
echo "--- Optional Upstream Native References ---"
FOUND_REF=0
for ref in cmark cmark-gfm pulldown-cmark marked; do
  if command -v "$ref" >/dev/null 2>&1; then
    FOUND_REF=1
    "$PYTHON_BIN" - "$ref" "$ROUNDS" "$CORPUS_BYTES" "$ITERS" "$CORPUS" <<'PY'
import statistics, subprocess, sys, time
ref, rounds, corpus_bytes, iters, corpus = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]), int(sys.argv[4]), sys.argv[5]
data = open(corpus, 'rb').read()
times_ms = []
for _ in range(rounds):
    t0 = time.perf_counter()
    for _ in range(iters):
        subprocess.run([ref], input=data, check=True, stdout=subprocess.DEVNULL)
    t1 = time.perf_counter()
    times_ms.append((t1 - t0) * 1000.0)
med = statistics.median(times_ms)
total_mb = (corpus_bytes * iters) / (1024.0 * 1024.0)
print(f"  {ref:<20s} median={med:8.2f} ms  throughput={total_mb/(med/1000.0):6.2f} MB/s (incl. process spawn)")
PY
  fi
done
if [ "$FOUND_REF" -eq 0 ]; then
  echo "  (No upstream cmark/cmark-gfm/pulldown-cmark/marked binary installed in PATH)"
fi
