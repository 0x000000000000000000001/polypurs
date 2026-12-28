#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

EXPECTED_PASS=215

echo "=== 1. Build with spago (official purs JS) ==="
spago build --offline

echo "=== 2. Run pure PureScript conformance suite (Test.Main) ==="
out="$(node -e "import('./output/Test.Main/index.js').then(m => m.main())")"
echo "$out"
if ! echo "$out" | grep -Eq "^PASS=${EXPECTED_PASS} FAIL=0 DIGEST=[0-9a-f]{8}$"; then
  echo "ERROR: PureScript conformance suite did not match expected PASS=${EXPECTED_PASS} FAIL=0" >&2
  exit 1
fi

echo "=== 3. Run Node.js zlib + system gzip + libdeflate bidirectional interop suite ==="
node test/interop.mjs

echo "=== 4. Verify CLI end-to-end (happy paths + error exit codes) ==="
TMPDIR="$(mktemp -d /tmp/purs-deflate-cli.XXXXXX)"
trap 'rm -rf "$TMPDIR"' EXIT

SRC_FILE="/Users/0x1/Documents/htdocs/octopurs/README.md"
if [[ ! -f "$SRC_FILE" ]]; then
  SRC_FILE="$ROOT/src/Codec/Deflate/Deflate.purs"
fi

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

run_cli compress gzip 6 "$SRC_FILE" "$TMPDIR/out.gz"
run_cli decompress gzip "$TMPDIR/out.gz" "$TMPDIR/round.bin"
cmp -s "$SRC_FILE" "$TMPDIR/round.bin"

if [[ -x /usr/bin/gzip ]]; then
  /usr/bin/gzip -dc "$TMPDIR/out.gz" > "$TMPDIR/sys.bin"
  cmp -s "$SRC_FILE" "$TMPDIR/sys.bin"
fi

if [[ -x /opt/homebrew/bin/libdeflate-gunzip ]]; then
  /opt/homebrew/bin/libdeflate-gunzip -c "$TMPDIR/out.gz" > "$TMPDIR/libd.bin"
  cmp -s "$SRC_FILE" "$TMPDIR/libd.bin"
fi

run_cli compress zlib 6 "$SRC_FILE" "$TMPDIR/out.zlib"
run_cli decompress zlib "$TMPDIR/out.zlib" "$TMPDIR/round_zlib.bin"
cmp -s "$SRC_FILE" "$TMPDIR/round_zlib.bin"

run_cli compress raw 6 "$SRC_FILE" "$TMPDIR/out.raw"
run_cli decompress raw "$TMPDIR/out.raw" "$TMPDIR/round_raw.bin"
cmp -s "$SRC_FILE" "$TMPDIR/round_raw.bin"

run_cli checksum "$SRC_FILE"

# Negative CLI validation & corrupt-stream exit code checks
printf 'not a valid gzip stream' > "$TMPDIR/corrupt.gz"
expect_cli_exit 1 "corrupt gzip decompress" decompress gzip "$TMPDIR/corrupt.gz" "$TMPDIR/bad.out"
expect_cli_exit 1 "corrupt zlib decompress" decompress zlib "$TMPDIR/corrupt.gz" "$TMPDIR/bad.out"
expect_cli_exit 1 "corrupt raw decompress" decompress raw "$TMPDIR/corrupt.gz" "$TMPDIR/bad.out"
expect_cli_exit 2 "unknown subcommand" bogus
expect_cli_exit 2 "leading bogus arg before valid cmd" bogus checksum "$SRC_FILE"
expect_cli_exit 2 "invalid format" compress badfmt 6 "$SRC_FILE" "$TMPDIR/bad.out"
expect_cli_exit 2 "out-of-range level 9" compress gzip 9 "$SRC_FILE" "$TMPDIR/bad.out"
expect_cli_exit 2 "unparseable level" compress gzip abc "$SRC_FILE" "$TMPDIR/bad.out"
expect_cli_exit 2 "invalid block mode" compress gzip 6 "$SRC_FILE" "$TMPDIR/bad.out" badmode
expect_cli_exit 2 "invalid bench iters 0" bench gzip 6 0 "$SRC_FILE"
expect_cli_exit 0 "--help flag" --help
echo "  [CLI] error-path & argument validation checks: 11/11 passed"

echo "=== ALL TESTS PASSED ==="
