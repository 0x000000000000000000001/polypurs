#!/usr/bin/env bash
# Quiet sequential benchmark harness for purs-deflate across PureScript backends
# and native C reference implementations (libdeflate, system zlib, Node.js zlib).
#
# Methodology:
# - Section 1 runs ALL codecs (C libdeflate, C zlib, Node.js zlib, and all 6
#   PureScript backends) as in-process memory loops (file read once into RAM,
#   zero fork/exec or disk I/O per iteration, full gzip compress + decompress +
#   CRC-32 round-trip verification).
# - Section 2 (opt-in via BENCH_INCLUDE_CLI=1) runs CLI subprocess loops for
#   libdeflate-gzip/gunzip and /usr/bin/gzip, clearly separated because subprocess
#   startup and temp-file I/O dominate on small corpora.
#
# Run on an unloaded machine for accurate wall-time measurements.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

ITERS="${BENCH_ITERS:-10}"
LEVEL="${BENCH_LEVEL:-6}"
CORPUS="${BENCH_CORPUS:-/Users/0x1/Documents/htdocs/octopurs/README.md}"
INCLUDE_CLI="${BENCH_INCLUDE_CLI:-0}"
PYTHON312="/opt/homebrew/bin/python3.12"
if [[ ! -x "$PYTHON312" ]]; then
  PYTHON312="$(command -v python3)"
fi

if ! [[ "$LEVEL" =~ ^[0-6]$ ]]; then
  echo "ERROR: BENCH_LEVEL must be an integer in 0..6 (got '$LEVEL'). purs-deflate supports levels 0..6." >&2
  exit 2
fi

if ! [[ "$ITERS" =~ ^[1-9][0-9]*$ ]]; then
  echo "ERROR: BENCH_ITERS must be a positive integer >= 1 (got '$ITERS')." >&2
  exit 2
fi

if [[ ! -f "$CORPUS" ]]; then
  echo "ERROR: Corpus file not found: $CORPUS" >&2
  exit 1
fi

TMPDIR="$(mktemp -d /tmp/purs-deflate-bench.XXXXXX)"
trap 'rm -rf "$TMPDIR"' EXIT

# Ensure official purs JS build artifact exists
if [[ ! -f "$ROOT/output/Main/index.js" ]]; then
  echo "Building official purs JS output via spago build --offline..."
  spago build --offline
fi

# Build cross-backend release artifacts if missing
if [[ ! -x "$ROOT/.build/gopurs/cli-bin" \
   || ! -x "$ROOT/.build/purust/cli-bin-rel" \
   || ! -f "$ROOT/.build/purjs-cli/Main/main.mjs" \
   || ! -f "$ROOT/.build/phpurs/output-cli-dev/Main/main.mod.php" \
   || ! -f "$ROOT/.build/pypurs/output-cli/Main/main.py" ]]; then
  echo "Building backend artifacts via ./test-backends.sh..."
  "$ROOT/test-backends.sh"
fi

BYTES="$(wc -c < "$CORPUS" | tr -d ' ')"

bench_cmd() {
  local name="$1"
  shift
  local start_ns end_ns elapsed_ms per_iter out
  start_ns="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  out="$("$@")"
  end_ns="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  elapsed_ms="$("$PYTHON312" -c "print(f'{($end_ns - $start_ns)/1e6:.2f}')")"
  per_iter="$("$PYTHON312" -c "print(f'{($end_ns - $start_ns)/1e6/$ITERS:.2f}')")"
  printf "%-26s %12s %14s %s\n" "$name" "$elapsed_ms" "$per_iter" "$out"
}

echo "=========================================================================="
echo "purs-deflate Sequential Benchmark (In-Process Memory Loops)"
echo "Corpus: $CORPUS ($BYTES bytes) | Level: $LEVEL | Iterations: $ITERS"
echo "=========================================================================="
printf "%-26s %12s %14s %s\n" "Backend" "Total (ms)" "Per-iter (ms)" "Status"
printf "%-26s %12s %14s %s\n" "--------------------------" "------------" "--------------" "------"

# 1. Native libdeflate (C, in-process memory loop)
if command -v cc >/dev/null 2>&1 && [[ -f /opt/homebrew/include/libdeflate.h ]]; then
  cat <<'EOF' > "$TMPDIR/bench_libdeflate.c"
#include <libdeflate.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
  if (argc != 4) return 2;
  int level = atoi(argv[1]);
  int iters = atoi(argv[2]);
  FILE *f = fopen(argv[3], "rb");
  if (!f) return 1;
  fseek(f, 0, SEEK_END);
  long sz = ftell(f);
  fseek(f, 0, SEEK_SET);
  uint8_t *in = (uint8_t *)malloc((size_t)(sz > 0 ? sz : 1));
  if (!in) return 1;
  if (sz > 0 && fread(in, 1, (size_t)sz, f) != (size_t)sz) return 1;
  fclose(f);

  struct libdeflate_compressor *c = libdeflate_alloc_compressor(level);
  struct libdeflate_decompressor *d = libdeflate_alloc_decompressor();
  if (!c || !d) return 1;

  size_t bound = libdeflate_gzip_compress_bound(c, (size_t)sz);
  uint8_t *comp = (uint8_t *)malloc(bound > 0 ? bound : 1);
  uint8_t *decomp = (uint8_t *)malloc((size_t)(sz > 0 ? sz : 1));
  if (!comp || !decomp) return 1;

  uint32_t expected_crc = libdeflate_crc32(0, in, (size_t)sz);
  size_t last_out = 0;
  for (int i = 0; i < iters; i++) {
    size_t csz = libdeflate_gzip_compress(c, in, (size_t)sz, comp, bound);
    if (csz == 0) return 1;
    size_t actual_out = 0;
    enum libdeflate_result r = libdeflate_gzip_decompress(d, comp, csz, decomp, (size_t)sz, &actual_out);
    if (r != LIBDEFLATE_SUCCESS || actual_out != (size_t)sz) return 1;
    if (libdeflate_crc32(0, decomp, actual_out) != expected_crc) return 1;
    last_out = csz;
  }
  printf("BENCH_OK fmt=gzip level=%d iters=%d in=%ld out=%zu crc32=%08x\n",
         level, iters, sz, last_out, expected_crc);
  free(in); free(comp); free(decomp);
  libdeflate_free_compressor(c);
  libdeflate_free_decompressor(d);
  return 0;
}
EOF
  if cc -O3 "$TMPDIR/bench_libdeflate.c" -I/opt/homebrew/include -L/opt/homebrew/lib -Wl,-rpath,/opt/homebrew/lib -ldeflate -o "$TMPDIR/bench_libdeflate" 2>/dev/null; then
    # Untimed warmup avoids one-time macOS dyld/AMFI check on freshly compiled binaries
    "$TMPDIR/bench_libdeflate" "$LEVEL" 1 "$CORPUS" >/dev/null
    bench_cmd "libdeflate (C in-proc)" "$TMPDIR/bench_libdeflate" "$LEVEL" "$ITERS" "$CORPUS"
  fi
fi

# 2. System zlib (C, in-process memory loop via -lz)
if command -v cc >/dev/null 2>&1; then
  cat <<'EOF' > "$TMPDIR/bench_zlib.c"
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <zlib.h>

int main(int argc, char **argv) {
  if (argc != 4) return 2;
  int level = atoi(argv[1]);
  int iters = atoi(argv[2]);
  FILE *f = fopen(argv[3], "rb");
  if (!f) return 1;
  fseek(f, 0, SEEK_END);
  long sz = ftell(f);
  fseek(f, 0, SEEK_SET);
  uint8_t *in = (uint8_t *)malloc((size_t)(sz > 0 ? sz : 1));
  if (!in) return 1;
  if (sz > 0 && fread(in, 1, (size_t)sz, f) != (size_t)sz) return 1;
  fclose(f);

  uLong bound = compressBound((uLong)sz) + 64;
  uint8_t *comp = (uint8_t *)malloc((size_t)bound);
  uint8_t *decomp = (uint8_t *)malloc((size_t)(sz > 0 ? sz : 1));
  if (!comp || !decomp) return 1;

  uLong expected_crc = crc32(0L, in, (uInt)sz);
  size_t last_out = 0;
  for (int i = 0; i < iters; i++) {
    z_stream zs = {0};
    if (deflateInit2(&zs, level, Z_DEFLATED, 15 + 16, 8, Z_DEFAULT_STRATEGY) != Z_OK) return 1;
    zs.next_in = in;
    zs.avail_in = (uInt)sz;
    zs.next_out = comp;
    zs.avail_out = (uInt)bound;
    if (deflate(&zs, Z_FINISH) != Z_STREAM_END) return 1;
    size_t csz = (size_t)zs.total_out;
    deflateEnd(&zs);

    z_stream is = {0};
    if (inflateInit2(&is, 15 + 16) != Z_OK) return 1;
    is.next_in = comp;
    is.avail_in = (uInt)csz;
    is.next_out = decomp;
    is.avail_out = (uInt)sz;
    if (inflate(&is, Z_FINISH) != Z_STREAM_END || is.total_out != (uLong)sz) return 1;
    inflateEnd(&is);

    if (crc32(0L, decomp, (uInt)sz) != expected_crc) return 1;
    last_out = csz;
  }
  printf("BENCH_OK fmt=gzip level=%d iters=%d in=%ld out=%zu crc32=%08lx\n",
         level, iters, sz, last_out, expected_crc);
  free(in); free(comp); free(decomp);
  return 0;
}
EOF
  if cc -O3 "$TMPDIR/bench_zlib.c" -lz -o "$TMPDIR/bench_zlib" 2>/dev/null; then
    "$TMPDIR/bench_zlib" "$LEVEL" 1 "$CORPUS" >/dev/null
    bench_cmd "zlib (C in-proc)" "$TMPDIR/bench_zlib" "$LEVEL" "$ITERS" "$CORPUS"
  fi
fi

# 3. Node.js zlib (C zlib via V8 binding, in-process loop)
bench_cmd "Node.js zlib (C in-proc)" node -e "
  const fs = require('node:fs');
  const zlib = require('node:zlib');
  const data = fs.readFileSync(process.argv[1]);
  const iters = Number(process.argv[2]);
  const level = Number(process.argv[3]);
  const expectedCrc = zlib.crc32(data) >>> 0;
  let outLen = 0;
  for (let i = 0; i < iters; i++) {
    const c = zlib.gzipSync(data, { level });
    const d = zlib.gunzipSync(c);
    if (d.length !== data.length || (zlib.crc32(d) >>> 0) !== expectedCrc) process.exit(1);
    outLen = c.length;
  }
  console.log('BENCH_OK fmt=gzip level=' + level + ' iters=' + iters + ' in=' + data.length + ' out=' + outLen + ' crc32=' + expectedCrc.toString(16).padStart(8, '0'));
" "$CORPUS" "$ITERS" "$LEVEL"

# 4. PureScript backends (in-process compress + decompress + CRC-32 verification loop)
bench_cmd "purust (Rust --release)" "$ROOT/.build/purust/cli-bin-rel" bench gzip "$LEVEL" "$ITERS" "$CORPUS"
bench_cmd "gopurs (Go)" "$ROOT/.build/gopurs/cli-bin" bench gzip "$LEVEL" "$ITERS" "$CORPUS"
bench_cmd "purjs (JS/V8)" node "$ROOT/.build/purjs-cli/Main/main.mjs" bench gzip "$LEVEL" "$ITERS" "$CORPUS"
bench_cmd "purs JS (JS/V8)" node -e "import('./output/Main/index.js').then(m => m.main())" -- bench gzip "$LEVEL" "$ITERS" "$CORPUS"
bench_cmd "phpurs (PHP --dev)" php -d memory_limit=512M "$ROOT/.build/phpurs/output-cli-dev/Main/main.mod.php" bench gzip "$LEVEL" "$ITERS" "$CORPUS"
bench_cmd "pypurs (Python 3.12)" "$PYTHON312" "$ROOT/.build/pypurs/output-cli/Main/main.py" bench gzip "$LEVEL" "$ITERS" "$CORPUS"

# Optional Section 2: CLI subprocess comparison (explicitly separated from in-process timings)
if [[ "$INCLUDE_CLI" == "1" ]]; then
  echo ""
  echo "=========================================================================="
  echo "CLI Subprocess Comparison (includes 2*iters OS fork/exec + temp-file I/O)"
  echo "=========================================================================="
  printf "%-26s %12s %14s %s\n" "CLI Binary" "Total (ms)" "Per-iter (ms)" "Status"
  printf "%-26s %12s %14s %s\n" "--------------------------" "------------" "--------------" "------"

  if [[ -x /opt/homebrew/bin/libdeflate-gzip && -x /opt/homebrew/bin/libdeflate-gunzip ]]; then
    bench_cmd "libdeflate-gzip (CLI)" bash -c "
      for ((i=0; i<$ITERS; i++)); do
        /opt/homebrew/bin/libdeflate-gzip -${LEVEL} -c \"$CORPUS\" > \"$TMPDIR/ld.gz\"
        /opt/homebrew/bin/libdeflate-gunzip -c \"$TMPDIR/ld.gz\" > \"$TMPDIR/ld.out\"
      done
      cmp -s \"$CORPUS\" \"$TMPDIR/ld.out\"
      echo \"CLI_OK out=\$(wc -c < \"$TMPDIR/ld.gz\" | tr -d ' ')\"
    "
  fi
  if [[ -x /usr/bin/gzip ]]; then
    bench_cmd "/usr/bin/gzip (CLI)" bash -c "
      for ((i=0; i<$ITERS; i++)); do
        /usr/bin/gzip -${LEVEL} -c \"$CORPUS\" > \"$TMPDIR/sys.gz\"
        /usr/bin/gzip -dc \"$TMPDIR/sys.gz\" > \"$TMPDIR/sys.out\"
      done
      cmp -s \"$CORPUS\" \"$TMPDIR/sys.out\"
      echo \"CLI_OK out=\$(wc -c < \"$TMPDIR/sys.gz\" | tr -d ' ')\"
    "
  fi
fi
