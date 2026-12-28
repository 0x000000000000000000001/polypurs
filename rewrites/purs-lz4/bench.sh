#!/usr/bin/env bash
# Quiet sequential benchmark comparing purs-lz4 across PureScript backends and native /opt/homebrew/bin/lz4.
# Run this script on an idle machine for clean wall-time measurements.
set -euo pipefail
cd "$(dirname "$0")"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

SIZE_KB="${1:-512}"
ITERS="${2:-5}"
LEVEL="${3:-1}"
HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
BENCH_DIR="$PWD/.build/bench"
mkdir -p "$BENCH_DIR"

echo "=== purs-lz4 Sequential Benchmark (size=${SIZE_KB} KiB, iters=${ITERS}, level=${LEVEL}) ==="
echo "Note: Run on an idle machine for accurate wall-time throughput."
echo ""

# Generate shared deterministic payload matching Main.genBenchPayload
PAYLOAD_FILE="$BENCH_DIR/payload_${SIZE_KB}k.bin"
python3 - "$SIZE_KB" "$PAYLOAD_FILE" <<'PY'
import sys
size_kb = int(sys.argv[1])
out_path = sys.argv[2]
n = size_kb * 1024
buf = bytearray(n)
s = 0x12345678
for i in range(n):
    m = i & 63
    if m < 44:
        v = (((i >> 6) * 7 + m * 13) & 0x3F)
        buf[i] = 32 + v
    else:
        s = (s * 1664525 + 1013904223) & 0xFFFFFFFF
        buf[i] = (s >> 24) & 0xFF
with open(out_path, "wb") as f:
    f.write(buf)
PY

time_cmd() {
  local label="$1"
  shift
  python3 - "$label" "$@" <<'PY'
import subprocess, sys, time
label = sys.argv[1]
cmd = sys.argv[2:]
t0 = time.perf_counter()
r = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
dt = (time.perf_counter() - t0) * 1000.0
if r.returncode != 0:
    print(f"| {label:<16} | FAIL (rc={r.returncode}) | - | {r.stderr.decode(errors='replace').strip()[:60]} |")
    sys.exit(0)
out = r.stdout.decode(errors="replace").strip().splitlines()
summary = out[-1] if out else "ok"
print(f"| {label:<16} | {dt:10.2f} ms | {summary} |")
PY
}

echo "| Target           |   Total Time | Output / Oracle |"
echo "|------------------|--------------|-----------------|"

# 1. Native upstream /opt/homebrew/bin/lz4 (file compress + decompress loop)
if command -v /opt/homebrew/bin/lz4 >/dev/null 2>&1; then
  python3 - "$PAYLOAD_FILE" "$ITERS" "$LEVEL" "$BENCH_DIR" <<'PY'
import hashlib, subprocess, sys, time
src, iters, level, bdir = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]), sys.argv[4]
lz4_out = f"{bdir}/ref.lz4"
dec_out = f"{bdir}/ref.dec"
orig_sha = hashlib.sha256(open(src, "rb").read()).hexdigest()
comp_sum = 0
t0 = time.perf_counter()
for _ in range(iters):
    subprocess.run(["/opt/homebrew/bin/lz4", f"-{level}", "-f", "-q", src, lz4_out], check=True)
    subprocess.run(["/opt/homebrew/bin/lz4", "-d", "-f", "-q", lz4_out, dec_out], check=True)
    comp_sum += len(open(lz4_out, "rb").read())
dt = (time.perf_counter() - t0) * 1000.0
assert hashlib.sha256(open(dec_out, "rb").read()).hexdigest() == orig_sha
print(f"| {'lz4 (C native)':<16} | {dt:10.2f} ms | OK compBytes={comp_sum} sha256={orig_sha[:12]} |")
PY
fi

# 2. Official purs JS (Node V8)
if [[ -f output/Main/index.js ]]; then
  time_cmd "purs JS (Node)" node bin/purs-lz4-node.mjs bench "$SIZE_KB" "$ITERS" "$LEVEL"
fi

# 3. purjs (Node V8)
if [[ -f "$PWD/.build/backends/purjs/output/Main/main.mjs" ]]; then
  time_cmd "purjs (Node)" node "$PWD/.build/backends/purjs/output/Main/main.mjs" bench "$SIZE_KB" "$ITERS" "$LEVEL"
fi

# 4. gopurs (Go native)
if [[ -x "$PWD/.build/backends/gopurs/app" ]]; then
  time_cmd "gopurs (Go)" "$PWD/.build/backends/gopurs/app" bench "$SIZE_KB" "$ITERS" "$LEVEL"
fi

# 5. purust (Rust native)
if [[ -x "$PWD/.build/backends/purust/app" ]]; then
  time_cmd "purust (Rust)" "$PWD/.build/backends/purust/app" bench "$SIZE_KB" "$ITERS" "$LEVEL"
fi

# 6. phpurs (PHP 8.4)
if [[ -f "$PWD/.build/backends/phpurs/output/Main/main.mod.php" ]]; then
  time_cmd "phpurs (PHP)" php "$PWD/.build/backends/phpurs/output/Main/main.mod.php" bench "$SIZE_KB" "$ITERS" "$LEVEL"
fi

# 7. pypurs (Python 3.12+)
PY312=""
for cand in /opt/homebrew/bin/python3.13 /opt/homebrew/bin/python3.12 python3.13 python3.12 python3; do
  if command -v "$cand" >/dev/null 2>&1; then
    if "$cand" -c 'import sys; sys.exit(0 if sys.version_info >= (3, 12) else 1)' 2>/dev/null; then
      PY312="$cand"
      break
    fi
  fi
done
if [[ -f "$PWD/.build/backends/pypurs/output/Main/main.py" && -n "$PY312" ]]; then
  time_cmd "pypurs (Python)" "$PY312" "$PWD/.build/backends/pypurs/output/Main/main.py" bench "$SIZE_KB" "$ITERS" "$LEVEL"
fi
