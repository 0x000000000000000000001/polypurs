#!/usr/bin/env bash
# Cross-compile and verify bit-exact parity across:
#   purs JS (oracle), purjs, gopurs, purust, phpurs, pypurs.
set -uo pipefail
cd "$(dirname "$0")"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

HTDOCS="/Users/0x1/Documents/htdocs"
PURJS_BIN="$HTDOCS/purjs/bin/purjs"
GOPURS_BIN="$HTDOCS/gopurs/gopurs/bin/gopurs"
PURUST_BIN="$HTDOCS/purust/purust/bin/purust"
PHPURS_BIN="$HTDOCS/phpurs/phpurs/bin/phpurs"
PYPURS_BIN="$HTDOCS/pypurs/pypurs/bin/pypurs"

# pypurs targets Python 3.12+ (macOS /usr/bin/python3 is 3.9).
PY312=""
for cand in /opt/homebrew/bin/python3.13 /opt/homebrew/bin/python3.12 python3.13 python3.12 python3; do
  if command -v "$cand" >/dev/null 2>&1; then
    if "$cand" -c 'import sys; sys.exit(0 if sys.version_info >= (3, 12) else 1)' 2>/dev/null; then
      PY312="$cand"
      break
    fi
  fi
done
PY312="${PY312:-python3}"

PROFILE="${1:---release}"
if [[ "$PROFILE" != "--dev" && "$PROFILE" != "--release" ]]; then
  echo "Usage: $0 [--dev|--release] [backends...]" >&2
  exit 2
fi
if [[ $# -gt 0 ]]; then shift; fi

if [[ $# -gt 0 ]]; then
  SELECTED=("$@")
else
  SELECTED=(purs-js purjs gopurs purust phpurs pypurs)
fi

ROOT_DIR="$PWD"
BUILD_ROOT="$ROOT_DIR/.build/backends"
mkdir -p "$BUILD_ROOT"

# Generate a backend-specific spago.yaml pointing extraPackages at read-only native stdlib checkouts.
prepare_workspace() {
  local name="$1"
  local pkg_root="$2"
  local pkg_prefix="$3"
  local ws="$BUILD_ROOT/$name"
  mkdir -p "$ws"
  ln -sfn "$ROOT_DIR/src" "$ws/src"
  ln -sfn "$ROOT_DIR/test" "$ws/test"

  if [[ -z "$pkg_root" ]]; then
    cp "$ROOT_DIR/spago.yaml" "$ws/spago.yaml"
    cp "$ROOT_DIR/spago.lock" "$ws/spago.lock"
    if [[ ! -d "$ws/.spago" && -d "$ROOT_DIR/.spago" ]]; then
      ln -sfn "$ROOT_DIR/.spago" "$ws/.spago"
    fi
    return 0
  fi

  {
    cat <<'YAML'
package:
  name: purs-lz4
  dependencies:
    - arrays
    - console
    - effect
    - either
    - exceptions
    - foldable-traversable
    - integers
    - maybe
    - node-buffer
    - node-fs
    - node-process
    - partial
    - prelude
    - refs
    - st
    - strings
    - tuples
    - unfoldable
  test:
    main: Test.Main
    dependencies: []
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
YAML
    for d in "$pkg_root"/"$pkg_prefix"-*; do
      [[ -d "$d" ]] || continue
      local pkg="${d##*/"$pkg_prefix"-}"
      # Skip non-package directories (examples, starters, registries, bundles)
      if [[ -f "$d/spago.yaml" || -f "$d/purs.json" || -d "$d/src" ]]; then
        case "$pkg" in
          registry|starter|bundle-example|spec-discovery|spec-node|sqlite3) continue ;;
        esac
        printf '    %s:\n      path: "%s"\n' "$pkg" "$d"
      fi
    done
  } > "$ws/spago.yaml"

  (cd "$ws" && spago fetch --offline >/dev/null 2>&1 || spago fetch >/dev/null 2>&1)
}

# Run a small deterministic CLI parity check (compress -> lz4 -d, lz4 -> decompress, xxh32, bench)
verify_cli_parity() {
  local label="$1"
  local oracle_bench="$2"
  local oracle_lz4_sha="$3"
  shift 3
  local cmd=("$@")
  local tmpd="$BUILD_ROOT/cli-check-$label"
  rm -rf "$tmpd" && mkdir -p "$tmpd"

  # 1. Deterministic bench output parity
  local bench_out
  if ! bench_out="$("${cmd[@]}" bench 64 2 1 2>&1)"; then
    echo "  [CLI FAIL] $label bench failed: $bench_out" >&2
    return 1
  fi
  local bench_line
  bench_line="$(printf '%s\n' "$bench_out" | grep '^BENCH OK' | tail -n 1 || true)"
  if [[ "$bench_line" != "$oracle_bench" ]]; then
    echo "  [CLI FAIL] $label bench parity mismatch:" >&2
    echo "    expected: $oracle_bench" >&2
    echo "    actual:   $bench_line" >&2
    return 1
  fi

  # 2. Binary file compress/decompress & bit-exact output parity vs oracle + /opt/homebrew/bin/lz4
  python3 - "$tmpd/sample.bin" <<'PY'
import sys
data = (b"LZ4_CROSS_BACKEND_PARITY_TEST_0123456789_" * 500) + bytes(range(256)) * 20
open(sys.argv[1], "wb").write(data)
PY
  if ! "${cmd[@]}" compress "$tmpd/sample.bin" "$tmpd/out.lz4" --block-size 64k --dependent --block-checksum --content-size; then
    echo "  [CLI FAIL] $label compress failed" >&2
    return 1
  fi
  local lz4_sha
  lz4_sha="$(shasum -a 256 "$tmpd/out.lz4" | awk '{print $1}')"
  if [[ -n "$oracle_lz4_sha" && "$lz4_sha" != "$oracle_lz4_sha" ]]; then
    echo "  [CLI FAIL] $label compressed frame SHA mismatch: $lz4_sha != $oracle_lz4_sha" >&2
    return 1
  fi
  if ! /opt/homebrew/bin/lz4 -t -q "$tmpd/out.lz4"; then
    echo "  [CLI FAIL] $label compressed frame rejected by /opt/homebrew/bin/lz4 -t" >&2
    return 1
  fi
  if ! "${cmd[@]}" decompress "$tmpd/out.lz4" "$tmpd/roundtrip.bin"; then
    echo "  [CLI FAIL] $label decompress failed" >&2
    return 1
  fi
  if ! cmp -s "$tmpd/sample.bin" "$tmpd/roundtrip.bin"; then
    echo "  [CLI FAIL] $label roundtrip bytes differ" >&2
    return 1
  fi
  local xxh_out
  xxh_out="$("${cmd[@]}" xxh32 0 "$tmpd/sample.bin" | tr -d '[:space:]')"
  local ref_lz4="$tmpd/ref.lz4"
  /opt/homebrew/bin/lz4 -f -q "$tmpd/sample.bin" "$ref_lz4"
  local ref_xxh
  ref_xxh="$(python3 -c 'import struct,sys; d=open(sys.argv[1],"rb").read(); print("%08x" % struct.unpack("<I", d[-4:])[0])' "$ref_lz4")"
  if [[ "$xxh_out" != "$ref_xxh" ]]; then
    echo "  [CLI FAIL] $label xxh32 mismatch: $xxh_out != $ref_xxh" >&2
    return 1
  fi

  # 3. Unsigned 32-bit xxh32 seed + raw compress-block/decompress-block + CLI error-exit parity
  local xxh_u32
  xxh_u32="$("${cmd[@]}" xxh32 2654435761 "$tmpd/sample.bin" | tr -d '[:space:]')"
  if [[ "$xxh_u32" != "$ORACLE_XXH_U32" ]]; then
    echo "  [CLI FAIL] $label unsigned-seed xxh32 mismatch: $xxh_u32 != $ORACLE_XXH_U32" >&2
    return 1
  fi
  if ! "${cmd[@]}" compress-block "$tmpd/sample.bin" "$tmpd/blk.lz4b" --hc 9; then
    echo "  [CLI FAIL] $label compress-block failed" >&2
    return 1
  fi
  local blk_sha
  blk_sha="$(shasum -a 256 "$tmpd/blk.lz4b" | awk '{print $1}')"
  if [[ "$blk_sha" != "$ORACLE_BLK_SHA" ]]; then
    echo "  [CLI FAIL] $label compress-block SHA mismatch: $blk_sha != $ORACLE_BLK_SHA" >&2
    return 1
  fi
  if ! "${cmd[@]}" decompress-block "$tmpd/blk.lz4b" "$tmpd/blk_dec.bin" 100000; then
    echo "  [CLI FAIL] $label decompress-block failed" >&2
    return 1
  fi
  if ! cmp -s "$tmpd/sample.bin" "$tmpd/blk_dec.bin"; then
    echo "  [CLI FAIL] $label block roundtrip bytes differ" >&2
    return 1
  fi
  if "${cmd[@]}" bogus >/dev/null 2>&1; then
    echo "  [CLI FAIL] $label unknown command unexpectedly exited 0" >&2
    return 1
  fi
  if "${cmd[@]}" compress-block "$tmpd/sample.bin" "$tmpd/blk2.lz4b" --bogus >/dev/null 2>&1; then
    echo "  [CLI FAIL] $label compress-block --bogus unexpectedly exited 0" >&2
    return 1
  fi
  if "${cmd[@]}" bench -1 1 1 >/dev/null 2>&1; then
    echo "  [CLI FAIL] $label bench -1 unexpectedly exited 0" >&2
    return 1
  fi

  echo "  [CLI OK] $label: bench exact match, frame sha256=${lz4_sha:0:12}, blk sha256=${blk_sha:0:12}, xxh32=$xxh_out"
  return 0
}

echo "=== purs-lz4 Cross-Backend Parity Matrix (profile=$PROFILE) ==="

# Establish reference oracle from official purs JS first
echo "--- [oracle] purs JS ---"
spago build --offline >/dev/null
ORACLE_TEST="$(node -e "import('./output/Test.Main/index.js').then(m => m.main())" | grep '^TESTS ' | tail -n 1)"
ORACLE_BENCH="$(node bin/purs-lz4-node.mjs bench 64 2 1 | grep '^BENCH OK' | tail -n 1)"
mkdir -p "$BUILD_ROOT/oracle"
python3 - "$BUILD_ROOT/oracle/sample.bin" <<'PY'
import sys
data = (b"LZ4_CROSS_BACKEND_PARITY_TEST_0123456789_" * 500) + bytes(range(256)) * 20
open(sys.argv[1], "wb").write(data)
PY
node bin/purs-lz4-node.mjs compress "$BUILD_ROOT/oracle/sample.bin" "$BUILD_ROOT/oracle/out.lz4" --block-size 64k --dependent --block-checksum --content-size
ORACLE_LZ4_SHA="$(shasum -a 256 "$BUILD_ROOT/oracle/out.lz4" | awk '{print $1}')"
node bin/purs-lz4-node.mjs compress-block "$BUILD_ROOT/oracle/sample.bin" "$BUILD_ROOT/oracle/blk.lz4b" --hc 9
ORACLE_BLK_SHA="$(shasum -a 256 "$BUILD_ROOT/oracle/blk.lz4b" | awk '{print $1}')"
ORACLE_XXH_U32="$(node bin/purs-lz4-node.mjs xxh32 2654435761 "$BUILD_ROOT/oracle/sample.bin" | tr -d '[:space:]')"
echo "  Oracle Test.Main: $ORACLE_TEST"
echo "  Oracle Bench:     $ORACLE_BENCH"
echo "  Oracle Frame SHA: ${ORACLE_LZ4_SHA:0:16}..."
echo "  Oracle Block SHA: ${ORACLE_BLK_SHA:0:16}... (xxh32[P1]=$ORACLE_XXH_U32)"

PASS_LIST=()
FAIL_LIST=()

for backend in "${SELECTED[@]}"; do
  echo ""
  echo "=== Backend: $backend ($PROFILE) ==="
  case "$backend" in
    purs-js)
      if verify_cli_parity "purs-js" "$ORACLE_BENCH" "$ORACLE_LZ4_SHA" node "$ROOT_DIR/bin/purs-lz4-node.mjs"; then
        PASS_LIST+=("purs-js")
      else
        FAIL_LIST+=("purs-js")
      fi
      ;;

    purjs)
      prepare_workspace purjs "" ""
      ws="$BUILD_ROOT/purjs"
      if (cd "$ws" && "$PURJS_BIN" "$PROFILE" --jobs 2 --spago-test --main Test.Main --output "$ws/output-test") \
        && (cd "$ws" && "$PURJS_BIN" "$PROFILE" --jobs 2 --main Main --output "$ws/output"); then
        got="$(node "$ws/output-test/Test.Main/main.mjs" | grep '^TESTS ' | tail -n 1)"
        echo "  Test.Main: $got"
        if [[ "$got" == "$ORACLE_TEST" ]] && verify_cli_parity "purjs" "$ORACLE_BENCH" "$ORACLE_LZ4_SHA" node "$ws/output/Main/main.mjs"; then
          PASS_LIST+=("purjs")
        else
          echo "  [FAIL] purjs parity mismatch (expected: $ORACLE_TEST)" >&2
          FAIL_LIST+=("purjs")
        fi
      else
        echo "  [BUILD FAIL] purjs" >&2
        FAIL_LIST+=("purjs")
      fi
      ;;

    gopurs)
      prepare_workspace gopurs "$HTDOCS/gopurs" "gopurs"
      ws="$BUILD_ROOT/gopurs"
      if (cd "$ws" && "$GOPURS_BIN" "$PROFILE" --spago-test --main Test.Main --output "$ws/output-test" -o "$ws/test-app") \
        && (cd "$ws" && "$GOPURS_BIN" "$PROFILE" --main Main --output "$ws/output" -o "$ws/app"); then
        got="$("$ws/test-app" | grep '^TESTS ' | tail -n 1)"
        echo "  Test.Main: $got"
        if [[ "$got" == "$ORACLE_TEST" ]] && verify_cli_parity "gopurs" "$ORACLE_BENCH" "$ORACLE_LZ4_SHA" "$ws/app"; then
          PASS_LIST+=("gopurs")
        else
          echo "  [FAIL] gopurs parity mismatch (expected: $ORACLE_TEST)" >&2
          FAIL_LIST+=("gopurs")
        fi
      else
        echo "  [BUILD FAIL] gopurs" >&2
        FAIL_LIST+=("gopurs")
      fi
      ;;

    purust)
      prepare_workspace purust "$HTDOCS/purust" "purust"
      ws="$BUILD_ROOT/purust"
      if (cd "$ws" && "$PURUST_BIN" "$PROFILE" --spago-test --main Test.Main --output "$ws/output-test" -o "$ws/test-app") \
        && rm -rf "$ws/output-test/purust_output/target" \
        && (cd "$ws" && "$PURUST_BIN" "$PROFILE" --main Main --output "$ws/output" -o "$ws/app") \
        && rm -rf "$ws/output/purust_output/target"; then
        got="$("$ws/test-app" | grep '^TESTS ' | tail -n 1)"
        echo "  Test.Main: $got"
        if [[ "$got" == "$ORACLE_TEST" ]] && verify_cli_parity "purust" "$ORACLE_BENCH" "$ORACLE_LZ4_SHA" "$ws/app"; then
          PASS_LIST+=("purust")
        else
          echo "  [FAIL] purust parity mismatch (expected: $ORACLE_TEST)" >&2
          FAIL_LIST+=("purust")
        fi
      else
        echo "  [BUILD FAIL] purust" >&2
        FAIL_LIST+=("purust")
      fi
      ;;

    phpurs)
      prepare_workspace phpurs "$HTDOCS/phpurs" "phpurs"
      ws="$BUILD_ROOT/phpurs"
      if (cd "$ws" && "$PHPURS_BIN" "$PROFILE" --spago-test --main Test.Main --output "$ws/output-test") \
        && (cd "$ws" && "$PHPURS_BIN" "$PROFILE" --main Main --output "$ws/output"); then
        got="$(php "$ws/output-test/Test.Main/main.mod.php" | grep '^TESTS ' | tail -n 1)"
        echo "  Test.Main: $got"
        if [[ "$got" == "$ORACLE_TEST" ]] && verify_cli_parity "phpurs" "$ORACLE_BENCH" "$ORACLE_LZ4_SHA" php "$ws/output/Main/main.mod.php"; then
          PASS_LIST+=("phpurs")
        else
          echo "  [FAIL] phpurs parity mismatch (expected: $ORACLE_TEST)" >&2
          FAIL_LIST+=("phpurs")
        fi
      else
        echo "  [BUILD FAIL] phpurs" >&2
        FAIL_LIST+=("phpurs")
      fi
      ;;

    pypurs)
      prepare_workspace pypurs "$HTDOCS/pypurs" "pypurs"
      ws="$BUILD_ROOT/pypurs"
      if (cd "$ws" && "$PYPURS_BIN" "$PROFILE" --jobs 2 --spago-test --main Test.Main --output "$ws/output-test") \
        && (cd "$ws" && "$PYPURS_BIN" "$PROFILE" --jobs 2 --main Main --output "$ws/output"); then
        got="$("$PY312" "$ws/output-test/Test.Main/main.py" | grep '^TESTS ' | tail -n 1)"
        echo "  Test.Main: $got"
        if [[ "$got" == "$ORACLE_TEST" ]] && verify_cli_parity "pypurs" "$ORACLE_BENCH" "$ORACLE_LZ4_SHA" "$PY312" "$ws/output/Main/main.py"; then
          PASS_LIST+=("pypurs")
        else
          echo "  [FAIL] pypurs parity mismatch (expected: $ORACLE_TEST)" >&2
          FAIL_LIST+=("pypurs")
        fi
      else
        echo "  [BUILD FAIL] pypurs" >&2
        FAIL_LIST+=("pypurs")
      fi
      ;;

    *)
      echo "Unknown backend: $backend" >&2
      exit 2
      ;;
  esac
done

echo ""
echo "=== PARITY SUMMARY ==="
echo "PASSED (${#PASS_LIST[@]}): ${PASS_LIST[*]:-none}"
echo "FAILED (${#FAIL_LIST[@]}): ${FAIL_LIST[*]:-none}"
[[ ${#FAIL_LIST[@]} -eq 0 ]]
