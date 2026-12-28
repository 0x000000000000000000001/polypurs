#!/usr/bin/env bash
set -euo pipefail

# Quiet sequential benchmark runner for purs-lodepng.
# Run on an unloaded machine (e.g., BENCH_ITERS=20 ./bench.sh) for clean wall-time numbers.
# Every target (C libpng, Go image/png, and all 6 PureScript backends) reports:
#   - in-process RAM loop time (encode + decode + CRC-32 verify, excluding startup/file I/O)
#   - total process wall time (including binary/VM startup + fixture load + loop)

export CARGO_BUILD_JOBS=2
export GOMAXPROCS=2
export RAYON_NUM_THREADS=2

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

BENCH_WIDTH="${BENCH_WIDTH:-256}"
BENCH_HEIGHT="${BENCH_HEIGHT:-256}"
BENCH_ITERS="${BENCH_ITERS:-10}"
BENCH_LEVEL="${BENCH_LEVEL:-6}"
BENCH_FILTER="${BENCH_FILTER:-adaptive}"
BENCH_INTERLACE="${BENCH_INTERLACE:-none}"

PYTHON312="/opt/homebrew/bin/python3.12"
if [[ ! -x "$PYTHON312" ]]; then
  PYTHON312="$(command -v python3)"
fi

if ! [[ "$BENCH_WIDTH" =~ ^[1-9][0-9]*$ && "$BENCH_HEIGHT" =~ ^[1-9][0-9]*$ ]]; then
  echo "ERROR: BENCH_WIDTH and BENCH_HEIGHT must be positive integers" >&2
  exit 2
fi
if ! [[ "$BENCH_ITERS" =~ ^[1-9][0-9]*$ ]]; then
  echo "ERROR: BENCH_ITERS must be an integer >= 1 (got '$BENCH_ITERS')" >&2
  exit 2
fi
if ! [[ "$BENCH_LEVEL" =~ ^[0-6]$ ]]; then
  echo "ERROR: BENCH_LEVEL must be an integer in 0..6 (got '$BENCH_LEVEL')" >&2
  exit 2
fi
LIBPNG_FILTER_MASK=248
case "$BENCH_FILTER" in
  auto|adaptive) LIBPNG_FILTER_MASK=248 ;; # PNG_ALL_FILTERS (0xF8)
  none)          LIBPNG_FILTER_MASK=8 ;;   # PNG_FILTER_NONE (0x08)
  sub)           LIBPNG_FILTER_MASK=16 ;;  # PNG_FILTER_SUB  (0x10)
  up)            LIBPNG_FILTER_MASK=32 ;;  # PNG_FILTER_UP   (0x20)
  avg|average)   LIBPNG_FILTER_MASK=64 ;;  # PNG_FILTER_AVG  (0x40)
  paeth)         LIBPNG_FILTER_MASK=128 ;; # PNG_FILTER_PAETH(0x80)
  *) echo "ERROR: BENCH_FILTER must be auto|adaptive|none|sub|up|avg|paeth (got '$BENCH_FILTER')" >&2; exit 2 ;;
esac
case "$BENCH_INTERLACE" in
  none|adam7) ;;
  *) echo "ERROR: BENCH_INTERLACE must be none|adam7 (got '$BENCH_INTERLACE')" >&2; exit 2 ;;
esac

if [[ ! -f "$ROOT/output/Main/index.js" ]]; then
  echo "ERROR: missing output/Main/index.js; run ./test.sh or ./test-backends.sh first." >&2
  exit 1
fi

TMPDIR="$(mktemp -d /tmp/purs-lodepng-bench.XXXXXX)"
trap 'rm -rf "$TMPDIR"' EXIT

# 1. Build native C libpng in-memory benchmark & fixture generator
cat > "$TMPDIR/libpng_bench.c" <<'EOF'
#include <png.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

typedef struct {
    uint8_t *data;
    size_t len;
    size_t cap;
    size_t pos;
} MemBuf;

static void mem_write_fn(png_structp png_ptr, png_bytep data, png_size_t length) {
    MemBuf *b = (MemBuf *)png_get_io_ptr(png_ptr);
    if (b->len + length > b->cap) {
        size_t ncap = b->cap ? b->cap * 2 : 4096;
        while (ncap < b->len + length) ncap *= 2;
        b->data = (uint8_t *)realloc(b->data, ncap);
        b->cap = ncap;
    }
    memcpy(b->data + b->len, data, length);
    b->len += length;
}

static void mem_flush_fn(png_structp png_ptr) { (void)png_ptr; }

static void mem_read_fn(png_structp png_ptr, png_bytep data, png_size_t length) {
    MemBuf *b = (MemBuf *)png_get_io_ptr(png_ptr);
    if (b->pos + length > b->len) png_error(png_ptr, "unexpected eof");
    memcpy(data, b->data + b->pos, length);
    b->pos += length;
}

static uint32_t crc32_buf(const uint8_t *buf, size_t n) {
    uint32_t crc = 0xFFFFFFFFu;
    for (size_t i = 0; i < n; i++) {
        crc ^= buf[i];
        for (int k = 0; k < 8; k++)
            crc = (crc & 1) ? ((crc >> 1) ^ 0xEDB88320u) : (crc >> 1);
    }
    return crc ^ 0xFFFFFFFFu;
}

static double now_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec * 1000.0 + (double)ts.tv_nsec / 1e6;
}

int main(int argc, char **argv) {
    if (argc != 8) {
        fprintf(stderr, "usage: libpng_bench <w> <h> <iters> <level> <filter_mask> <interlace 0|1> <out_fixture.png>\n");
        return 2;
    }
    int w = atoi(argv[1]);
    int h = atoi(argv[2]);
    int iters = atoi(argv[3]);
    int level = atoi(argv[4]);
    int filter_mask = atoi(argv[5]);
    int interlace = atoi(argv[6]);
    const char *fixture_path = argv[7];

    size_t raw_len = (size_t)w * (size_t)h * 4;
    uint8_t *raw = (uint8_t *)malloc(raw_len);
    uint8_t *dec = (uint8_t *)malloc(raw_len);
    png_bytep *src_rows = (png_bytep *)malloc(sizeof(png_bytep) * (size_t)h);
    png_bytep *dst_rows = (png_bytep *)malloc(sizeof(png_bytep) * (size_t)h);
    for (int y = 0; y < h; y++) {
        src_rows[y] = raw + (size_t)y * (size_t)w * 4;
        dst_rows[y] = dec + (size_t)y * (size_t)w * 4;
        for (int x = 0; x < w; x++) {
            size_t off = ((size_t)y * (size_t)w + (size_t)x) * 4;
            raw[off + 0] = (uint8_t)((x * 7 + y * 3) & 255);
            raw[off + 1] = (uint8_t)((x * 2 + y * 11 + 17) & 255);
            raw[off + 2] = (uint8_t)(((x * x + y * 5) >> 1) & 255);
            raw[off + 3] = (uint8_t)(((x + y) % 7 == 0) ? 128 : 255);
        }
    }
    uint32_t expected_crc = crc32_buf(raw, raw_len);

    MemBuf mb = { NULL, 0, 0, 0 };
    double t0 = now_ms();
    for (int it = 0; it < iters; it++) {
        mb.len = 0;
        mb.pos = 0;
        png_structp wp = png_create_write_struct(PNG_LIBPNG_VER_STRING, NULL, NULL, NULL);
        png_infop wi = png_create_info_struct(wp);
        png_set_write_fn(wp, &mb, mem_write_fn, mem_flush_fn);
        png_set_compression_level(wp, level);
        png_set_IHDR(wp, wi, (png_uint_32)w, (png_uint_32)h, 8, PNG_COLOR_TYPE_RGBA,
                     interlace ? PNG_INTERLACE_ADAM7 : PNG_INTERLACE_NONE,
                     PNG_COMPRESSION_TYPE_DEFAULT, PNG_FILTER_TYPE_DEFAULT);
        png_set_filter(wp, PNG_FILTER_TYPE_BASE, filter_mask);
        png_write_info(wp, wi);
        png_write_image(wp, src_rows);
        png_write_end(wp, NULL);
        png_destroy_write_struct(&wp, &wi);

        mb.pos = 0;
        png_structp rp = png_create_read_struct(PNG_LIBPNG_VER_STRING, NULL, NULL, NULL);
        png_infop ri = png_create_info_struct(rp);
        png_set_read_fn(rp, &mb, mem_read_fn);
        png_read_info(rp, ri);
        png_set_interlace_handling(rp);
        png_read_update_info(rp, ri);
        png_read_image(rp, dst_rows);
        png_read_end(rp, NULL);
        png_destroy_read_struct(&rp, &ri, NULL);

        if (crc32_buf(dec, raw_len) != expected_crc) {
            fprintf(stderr, "libpng roundtrip mismatch\n");
            return 1;
        }
    }
    double elapsed = now_ms() - t0;

    FILE *fp = fopen(fixture_path, "wb");
    fwrite(mb.data, 1, mb.len, fp);
    fclose(fp);

    printf("BENCH_OK png=%zu loop_ms=%.6f crc32=%08x\n", mb.len, elapsed, expected_crc);

    free(mb.data);
    free(raw);
    free(dec);
    free(src_rows);
    free(dst_rows);
    return 0;
}
EOF

cc -O3 \
  -I/opt/homebrew/opt/libpng/include \
  -L/opt/homebrew/opt/libpng/lib \
  -Wl,-rpath,/opt/homebrew/opt/libpng/lib \
  "$TMPDIR/libpng_bench.c" \
  -lpng16 \
  -o "$TMPDIR/libpng_bench"

INTER_BIT=0
if [[ "$BENCH_INTERLACE" == "adam7" ]]; then
  INTER_BIT=1
fi

FIXTURE="$TMPDIR/fixture.png"

format_bench_line() {
  local label="$1"
  local wall_t0="$2"
  local wall_t1="$3"
  local out="$4"
  "$PYTHON312" - "$label" "$wall_t0" "$wall_t1" "$BENCH_ITERS" "$out" <<'PY'
import re, sys
label, t0, t1, iters, out = sys.argv[1], float(sys.argv[2]), float(sys.argv[3]), int(sys.argv[4]), sys.argv[5]
m_png = re.search(r"png=(\d+)", out)
m_crc = re.search(r"crc32=([0-9a-fA-F]+)", out)
m_loop = re.search(r"loop_ms=([0-9]+(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?)", out)
if not (m_png and m_crc and m_loop):
    sys.stderr.write(f"ERROR: unexpected benchmark output for {label}: {out!r}\n")
    sys.exit(1)
png_sz = m_png.group(1)
crc = m_crc.group(1)
loop_ms = float(m_loop.group(1))
wall_ms = (t1 - t0) * 1000.0
print(f"{label:<30}: {loop_ms:8.2f} ms loop | {loop_ms/iters:7.2f} ms/iter | wall={wall_ms:8.2f} ms | png={png_sz} B | crc32={crc}")
PY
}

run_and_report() {
  local label="$1"
  shift
  local t0 t1 out
  t0="$("$PYTHON312" -c 'import time; print(time.perf_counter())')"
  out="$("$@")"
  t1="$("$PYTHON312" -c 'import time; print(time.perf_counter())')"
  format_bench_line "$label" "$t0" "$t1" "$out"
}

echo "======================================================================================================"
echo "purs-lodepng Benchmark (${BENCH_WIDTH}x${BENCH_HEIGHT} RGBA8, level=${BENCH_LEVEL}, filter=${BENCH_FILTER}, interlace=${BENCH_INTERLACE}, iters=${BENCH_ITERS})"
echo "Primary metric: in-process RAM loop time (encode + decode + CRC-32 verify); wall= includes startup+I/O."
echo "======================================================================================================"

run_and_report "libpng (C -O3, in-RAM)" \
  "$TMPDIR/libpng_bench" "$BENCH_WIDTH" "$BENCH_HEIGHT" "$BENCH_ITERS" "$BENCH_LEVEL" "$LIBPNG_FILTER_MASK" "$INTER_BIT" "$FIXTURE"

# 2. Native Go image/png in-memory benchmark (non-interlaced only; Go png.Encode only emits non-interlaced)
if command -v go >/dev/null 2>&1 && [[ "$BENCH_INTERLACE" == "none" ]]; then
  cat > "$TMPDIR/go_bench.go" <<'EOF'
package main
import (
	"bytes"
	"fmt"
	"hash/crc32"
	"image"
	"image/png"
	"os"
	"strconv"
	"time"
)
func mapLevel(lvl int) png.CompressionLevel {
	switch lvl {
	case 0:
		return png.NoCompression
	case 1:
		return png.BestSpeed
	default:
		return png.DefaultCompression
	}
}
func main() {
	iters, _ := strconv.Atoi(os.Args[1])
	level, _ := strconv.Atoi(os.Args[2])
	data, err := os.ReadFile(os.Args[3])
	if err != nil { panic(err) }
	img, err := png.Decode(bytes.NewReader(data))
	if err != nil { panic(err) }
	nrgba := img.(*image.NRGBA)
	wantCrc := crc32.ChecksumIEEE(nrgba.Pix)
	enc := png.Encoder{CompressionLevel: mapLevel(level)}
	var buf bytes.Buffer
	t0 := time.Now()
	lastLen := 0
	for i := 0; i < iters; i++ {
		buf.Reset()
		if err := enc.Encode(&buf, nrgba); err != nil { panic(err) }
		lastLen = buf.Len()
		dec, err := png.Decode(bytes.NewReader(buf.Bytes()))
		if err != nil { panic(err) }
		if crc32.ChecksumIEEE(dec.(*image.NRGBA).Pix) != wantCrc { panic("mismatch") }
	}
	ms := float64(time.Since(t0).Nanoseconds()) / 1e6
	fmt.Printf("BENCH_OK png=%d loop_ms=%.6f crc32=%08x\n", lastLen, ms, wantCrc)
}
EOF
  go build -o "$TMPDIR/go_bench" "$TMPDIR/go_bench.go"
  GO_LABEL="Go image/png (stdlib, lvl=${BENCH_LEVEL})"
  if [[ "$BENCH_LEVEL" -ge 2 && "$BENCH_LEVEL" -le 5 ]]; then
    GO_LABEL="Go image/png (Default~lvl6)"
  fi
  if [[ "$BENCH_LEVEL" -ne 0 && "$BENCH_FILTER" != "adaptive" && "$BENCH_FILTER" != "auto" ]]; then
    GO_LABEL="Go image/png (lvl=${BENCH_LEVEL},adapt*)"
    echo "  [note] Go stdlib image/png has no fixed-filter flag; it uses its built-in adaptive filter for level > 0."
  fi
  run_and_report "$GO_LABEL" "$TMPDIR/go_bench" "$BENCH_ITERS" "$BENCH_LEVEL" "$FIXTURE"
fi

time_backend() {
  local label="$1"
  shift
  run_and_report "$label" "$@" bench "$BENCH_ITERS" "$FIXTURE" "$BENCH_LEVEL" "$BENCH_FILTER" "$BENCH_INTERLACE"
}

if [[ -x "$ROOT/.build/purust/cli-bin-rel" ]]; then
  time_backend "purust (--release --no-gpu)" "$ROOT/.build/purust/cli-bin-rel"
fi
if [[ -x "$ROOT/.build/gopurs/cli-bin" ]]; then
  time_backend "gopurs (--release)" "$ROOT/.build/gopurs/cli-bin"
fi
if [[ -f "$ROOT/.build/purjs-cli-dev/Main/main.mjs" ]]; then
  time_backend "purjs (--dev, Node.js)" node "$ROOT/.build/purjs-cli-dev/Main/main.mjs"
fi
time_backend "purs JS (0.15.15, Node.js)" node -e "import('./output/Main/index.js').then(m => m.main())" --
if [[ -f "$ROOT/.build/phpurs/output-cli-dev/Main/main.mod.php" ]]; then
  time_backend "phpurs (--dev, PHP 8.5)" php -d memory_limit=512M "$ROOT/.build/phpurs/output-cli-dev/Main/main.mod.php"
fi
if [[ -f "$ROOT/.build/pypurs/output-cli/Main/main.py" ]]; then
  time_backend "pypurs (--release, Python)" "$PYTHON312" "$ROOT/.build/pypurs/output-cli/Main/main.py"
fi

echo "======================================================================================================"
