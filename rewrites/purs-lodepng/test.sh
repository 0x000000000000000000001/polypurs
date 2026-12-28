#!/usr/bin/env bash
set -euo pipefail

export CARGO_BUILD_JOBS=2
export GOMAXPROCS=2
export RAYON_NUM_THREADS=2

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

EXPECTED_PASS=325

echo "=== 1. Build with spago (official purs JS) ==="
spago build --offline

echo "=== 2. Run pure PureScript conformance suite (Test.Main) ==="
out="$(node -e "import('./output/Test.Main/index.js').then(m => m.main())")"
echo "$out"
if ! echo "$out" | grep -Eq "^PASS=${EXPECTED_PASS} FAIL=0 DIGEST=[0-9a-f]{8}$"; then
  echo "ERROR: PureScript conformance suite did not match expected PASS=${EXPECTED_PASS} FAIL=0" >&2
  exit 1
fi

echo "=== 3. Run libpng + Go image/png + PHP GD + ImageMagick + sips interop suite ==="
node test/interop.mjs

echo "=== 4. Verify CLI end-to-end (happy paths + strict error exit codes) ==="
TMPDIR="$(mktemp -d /tmp/purs-lodepng-cli.XXXXXX)"
trap 'rm -rf "$TMPDIR"' EXIT

cc -O2 \
  -I/opt/homebrew/opt/libpng/include \
  -L/opt/homebrew/opt/libpng/lib \
  -Wl,-rpath,/opt/homebrew/opt/libpng/lib \
  "$ROOT/test/libpng_oracle.c" \
  -lpng16 \
  -o "$TMPDIR/libpng_oracle"

# Generate a libpng fixture (RGBA8 37x29 Adam7) and RGBA16 19x13 fixture
"$TMPDIR/libpng_oracle" gen "$TMPDIR/ref_rgba8.png" 37 29 6 8 1 248 0
"$TMPDIR/libpng_oracle" decode8 "$TMPDIR/ref_rgba8.png" "$TMPDIR/ref_rgba8.raw"
"$TMPDIR/libpng_oracle" gen "$TMPDIR/ref_rgba16.png" 19 13 6 16 1 248 0
"$TMPDIR/libpng_oracle" decode16 "$TMPDIR/ref_rgba16.png" "$TMPDIR/ref_rgba16.raw16"

run_cli() {
  node -e "import('./output/Main/index.js').then(m => m.main())" -- "$@"
}

expect_cli_exit() {
  local want="$1"
  local label="$2"
  shift 2
  local rc=0
  run_cli "$@" >/dev/null 2>&1 || rc=$?
  if [[ "$rc" -ne "$want" ]]; then
    echo "ERROR: CLI [$label] expected exit $want, got $rc" >&2
    exit 1
  fi
}

run_cli info "$TMPDIR/ref_rgba8.png"
run_cli decode "$TMPDIR/ref_rgba8.png" "$TMPDIR/dec8.raw"
cmp -s "$TMPDIR/ref_rgba8.raw" "$TMPDIR/dec8.raw"

run_cli decode16 "$TMPDIR/ref_rgba16.png" "$TMPDIR/dec16.raw16"
cmp -s "$TMPDIR/ref_rgba16.raw16" "$TMPDIR/dec16.raw16"

run_cli encode 37 29 "$TMPDIR/dec8.raw" "$TMPDIR/enc.png" 6 adaptive none
"$TMPDIR/libpng_oracle" decode8 "$TMPDIR/enc.png" "$TMPDIR/enc_back.raw"
cmp -s "$TMPDIR/ref_rgba8.raw" "$TMPDIR/enc_back.raw"

run_cli reencode "$TMPDIR/ref_rgba16.png" "$TMPDIR/reenc16.png" 6 paeth adam7
"$TMPDIR/libpng_oracle" decode16 "$TMPDIR/reenc16.png" "$TMPDIR/reenc16_back.raw16"
cmp -s "$TMPDIR/ref_rgba16.raw16" "$TMPDIR/reenc16_back.raw16"

run_cli bench 2 "$TMPDIR/ref_rgba8.png" 6 adaptive none

# Negative CLI validation & corrupt-PNG exit code checks
printf 'not-a-png-file' > "$TMPDIR/corrupt.png"
expect_cli_exit 1 "corrupt info" info "$TMPDIR/corrupt.png"
expect_cli_exit 1 "corrupt decode" decode "$TMPDIR/corrupt.png" "$TMPDIR/bad.raw"
expect_cli_exit 1 "corrupt decode16" decode16 "$TMPDIR/corrupt.png" "$TMPDIR/bad.raw"
expect_cli_exit 1 "corrupt reencode" reencode "$TMPDIR/corrupt.png" "$TMPDIR/bad.png"
expect_cli_exit 1 "encode wrong buffer len" encode 10 10 "$TMPDIR/corrupt.png" "$TMPDIR/bad.png"
expect_cli_exit 2 "unknown subcommand" bogus
expect_cli_exit 2 "leading bogus arg" bogus info "$TMPDIR/ref_rgba8.png"
expect_cli_exit 2 "invalid level 9" encode 37 29 "$TMPDIR/dec8.raw" "$TMPDIR/bad.png" 9
expect_cli_exit 2 "invalid filter" encode 37 29 "$TMPDIR/dec8.raw" "$TMPDIR/bad.png" 6 badfilt
expect_cli_exit 2 "invalid interlace" encode 37 29 "$TMPDIR/dec8.raw" "$TMPDIR/bad.png" 6 adaptive bogus
expect_cli_exit 2 "invalid bench iters 0" bench 0 "$TMPDIR/ref_rgba8.png"
expect_cli_exit 0 "--help flag" --help
echo "  [CLI] happy paths (6/6) + error-path & arg validation checks (12/12) passed"

echo "=== ALL TESTS PASSED ==="
