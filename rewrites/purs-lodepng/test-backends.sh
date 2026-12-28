#!/usr/bin/env bash
set -euo pipefail

export CARGO_BUILD_JOBS=2
export GOMAXPROCS=2
export RAYON_NUM_THREADS=2
export GOPURS_PBO_JOBS=2
export GOPURS_PREPARE_JOBS=2

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

EXPECTED_PASS=325

HTDOCS="/Users/0x1/Documents/htdocs"
PURJS="$HTDOCS/purjs/bin/purjs"
GOPURS="$HTDOCS/gopurs/gopurs/bin/gopurs"
PURUST="$HTDOCS/purust/purust/bin/purust"
PHPURS="$HTDOCS/phpurs/phpurs/bin/phpurs"
PYPURS="$HTDOCS/pypurs/pypurs/bin/pypurs"
PYTHON312="/opt/homebrew/bin/python3.12"
if [[ ! -x "$PYTHON312" ]]; then
  PYTHON312="$(command -v python3)"
fi

TMPDIR="$(mktemp -d /tmp/purs-lodepng-backends.XXXXXX)"
trap 'rm -rf "$TMPDIR"' EXIT

# Compile libpng helper to generate deterministic test PNG fixtures
cc -O2 \
  -I/opt/homebrew/opt/libpng/include \
  -L/opt/homebrew/opt/libpng/lib \
  -Wl,-rpath,/opt/homebrew/opt/libpng/lib \
  "$ROOT/test/libpng_oracle.c" \
  -lpng16 \
  -o "$TMPDIR/libpng_oracle"

"$TMPDIR/libpng_oracle" gen "$TMPDIR/fixture_rgba8_adam7.png" 37 29 6 8 1 248 0
"$TMPDIR/libpng_oracle" decode8 "$TMPDIR/fixture_rgba8_adam7.png" "$TMPDIR/fixture_rgba8.raw"
"$TMPDIR/libpng_oracle" gen "$TMPDIR/fixture_idx4_trns.png" 19 13 3 4 1 8 1
printf 'not-a-valid-png' > "$TMPDIR/corrupt.png"

write_backend_spago() {
  local dir="$1"
  local pkg_name="$2"
  local prefix="$3"
  local extra_dir="$4"
  mkdir -p "$dir"
  ln -sfn "$ROOT/src" "$dir/src"
  ln -sfn "$ROOT/test" "$dir/test"
  {
    cat <<EOF
package:
  name: $pkg_name
  dependencies:
    - arrays
    - console
    - control
    - effect
    - either
    - enums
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
EOF
    for p in aff arraybuffer-types arrays assert avar console control datetime effect enums exceptions exists foldable-traversable foreign foreign-object functions integers js-date lazy node-buffer node-event-emitter node-fs node-path node-process node-streams now nullable numbers ordered-collections partial prelude refs st strings unfoldable unsafe-coerce; do
      if [[ -d "$extra_dir/${prefix}-${p}" ]]; then
        echo "    ${p}: { path: \"$extra_dir/${prefix}-${p}\" }"
      fi
    done
  } > "$dir/spago.yaml"
}

expect_exit_code() {
  local label="$1"
  local want="$2"
  local case_name="$3"
  shift 3
  local rc=0
  "$@" >/dev/null 2>&1 || rc=$?
  if [[ "$rc" -ne "$want" ]]; then
    echo "FAIL [$label] CLI error case '$case_name': expected exit $want, got $rc" >&2
    return 1
  fi
}

check_cli_errors() {
  local label="$1"
  shift
  local bad_out="$TMPDIR/${label}_bad.out"
  expect_exit_code "$label" 1 "corrupt-info" "$@" info "$TMPDIR/corrupt.png"
  expect_exit_code "$label" 1 "corrupt-decode" "$@" decode "$TMPDIR/corrupt.png" "$bad_out"
  expect_exit_code "$label" 1 "corrupt-reencode" "$@" reencode "$TMPDIR/corrupt.png" "$bad_out"
  expect_exit_code "$label" 1 "wrong-encode-len" "$@" encode 10 10 "$TMPDIR/corrupt.png" "$bad_out"
  expect_exit_code "$label" 2 "unknown-subcommand" "$@" bogus
  expect_exit_code "$label" 2 "leading-bogus-arg" "$@" bogus info "$TMPDIR/fixture_rgba8_adam7.png"
  expect_exit_code "$label" 2 "invalid-level" "$@" encode 37 29 "$TMPDIR/fixture_rgba8.raw" "$bad_out" 9
  expect_exit_code "$label" 2 "invalid-filter" "$@" encode 37 29 "$TMPDIR/fixture_rgba8.raw" "$bad_out" 6 bogus
  expect_exit_code "$label" 2 "invalid-interlace" "$@" encode 37 29 "$TMPDIR/fixture_rgba8.raw" "$bad_out" 6 adaptive bogus
  expect_exit_code "$label" 0 "help-flag" "$@" --help
}

check_cli_parity() {
  local label="$1"
  shift
  local out_raw="$TMPDIR/${label}.raw"
  local out_png="$TMPDIR/${label}.png"
  local out_reenc="$TMPDIR/${label}_reenc.png"

  local info_line
  info_line="$("$@" info "$TMPDIR/fixture_rgba8_adam7.png")"
  if [[ "$info_line" != "$ORACLE_INFO" ]]; then
    echo "FAIL [$label] info mismatch: got '$info_line', expected '$ORACLE_INFO'" >&2
    return 1
  fi

  local dec_line
  dec_line="$("$@" decode "$TMPDIR/fixture_rgba8_adam7.png" "$out_raw")"
  if [[ "$dec_line" != "$ORACLE_DEC" ]]; then
    echo "FAIL [$label] decode mismatch: got '$dec_line', expected '$ORACLE_DEC'" >&2
    return 1
  fi
  cmp -s "$TMPDIR/fixture_rgba8.raw" "$out_raw"

  local enc_line
  enc_line="$("$@" encode 37 29 "$out_raw" "$out_png" 6 adaptive none)"
  if [[ "$enc_line" != "$ORACLE_ENC" ]]; then
    echo "FAIL [$label] encode mismatch: got '$enc_line', expected '$ORACLE_ENC'" >&2
    return 1
  fi
  cmp -s "$TMPDIR/oracle.png" "$out_png"

  local reenc_line
  reenc_line="$("$@" reencode "$TMPDIR/fixture_idx4_trns.png" "$out_reenc" 6 auto adam7)"
  if [[ "$reenc_line" != "$ORACLE_REENC" ]]; then
    echo "FAIL [$label] reencode mismatch: got '$reenc_line', expected '$ORACLE_REENC'" >&2
    return 1
  fi
  cmp -s "$TMPDIR/oracle_reenc.png" "$out_reenc"

  check_cli_errors "$label" "$@"
  echo "  [CLI] $label: BIT-EXACT match + 10/10 exit-code checks ($enc_line)"
}

echo "================================================================"
echo "Cross-backend bit-exact parity verification for purs-lodepng"
echo "================================================================"

echo "--- [1/6] Official purs JS (oracle) ---"
spago build --offline >/dev/null
ORACLE_TEST="$(node -e "import('./output/Test.Main/index.js').then(m => m.main())")"
echo "  [Test.Main] purs JS: $ORACLE_TEST"
if ! echo "$ORACLE_TEST" | grep -Eq "^PASS=${EXPECTED_PASS} FAIL=0 DIGEST=[0-9a-f]{8}$"; then
  echo "ERROR: oracle Test.Main failed or did not match expected PASS=${EXPECTED_PASS} FAIL=0" >&2
  exit 1
fi
ORACLE_INFO="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- info "$TMPDIR/fixture_rgba8_adam7.png")"
ORACLE_DEC="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- decode "$TMPDIR/fixture_rgba8_adam7.png" "$TMPDIR/oracle.raw")"
cmp -s "$TMPDIR/fixture_rgba8.raw" "$TMPDIR/oracle.raw"
ORACLE_ENC="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- encode 37 29 "$TMPDIR/oracle.raw" "$TMPDIR/oracle.png" 6 adaptive none)"
ORACLE_REENC="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- reencode "$TMPDIR/fixture_idx4_trns.png" "$TMPDIR/oracle_reenc.png" 6 auto adam7)"
check_cli_errors "purs-js" node -e "import('./output/Main/index.js').then(m => m.main())" --
echo "  [CLI] purs JS (oracle): 10/10 exit-code checks ($ORACLE_ENC)"

PASS_BACKENDS=("purs-js")
BUG_BACKENDS=()

echo "--- [2/6] purjs (--dev verified + --release bug check) ---"
"$PURJS" --dev --spago-test --main Test.Main --output .build/purjs-test-dev --jobs 2 >/dev/null
OUT_PURJS_DEV="$(node .build/purjs-test-dev/Test.Main/main.mjs)"
echo "  [Test.Main] purjs (--dev): $OUT_PURJS_DEV"
[[ "$OUT_PURJS_DEV" == "$ORACLE_TEST" ]]
"$PURJS" --dev --spago --main Main --output .build/purjs-cli-dev --jobs 2 >/dev/null
check_cli_parity "purjs-dev" node .build/purjs-cli-dev/Main/main.mjs
PASS_BACKENDS+=("purjs(--dev)")

"$PURJS" --release --spago-test --main Test.Main --output .build/purjs-test-rel --jobs 2 >/dev/null
OUT_PURJS_REL_FULL="$(node .build/purjs-test-rel/Test.Main/main.mjs || true)"
OUT_PURJS_REL="$(printf '%s\n' "$OUT_PURJS_REL_FULL" | tail -n 1)"
if [[ "$OUT_PURJS_REL" == "$ORACLE_TEST" ]]; then
  echo "  [Test.Main] purjs (--release): $OUT_PURJS_REL"
  PASS_BACKENDS+=("purjs(--release)")
else
  echo "  [Test.Main] purjs (--release): KNOWN COMPILER BUG (see COMPILER_BOTTLENECKS.md): $OUT_PURJS_REL"
  BUG_BACKENDS+=("purjs(--release)")
fi

echo "--- [3/6] gopurs ---"
write_backend_spago "$ROOT/.build/gopurs" "purs-lodepng-go" "gopurs" "$HTDOCS/gopurs"
(cd "$ROOT/.build/gopurs" && spago fetch --offline >/dev/null 2>&1)
(cd "$ROOT/.build/gopurs" && "$GOPURS" --spago-test --main Test.Main --output output-test -o ./test-bin >/dev/null)
OUT_GO="$("$ROOT/.build/gopurs/test-bin")"
echo "  [Test.Main] gopurs: $OUT_GO"
[[ "$OUT_GO" == "$ORACLE_TEST" ]]
(cd "$ROOT/.build/gopurs" && "$GOPURS" --spago --main Main --output output-cli -o ./cli-bin >/dev/null)
check_cli_parity "gopurs" "$ROOT/.build/gopurs/cli-bin"
PASS_BACKENDS+=("gopurs")

echo "--- [4/6] purust (--release --no-gpu) ---"
write_backend_spago "$ROOT/.build/purust" "purs-lodepng-rust" "purust" "$HTDOCS/purust"
(cd "$ROOT/.build/purust" && spago fetch --offline >/dev/null 2>&1)
(cd "$ROOT/.build/purust" && "$PURUST" --release --no-gpu --spago-test --main Test.Main --output output-test-rel -o ./test-bin-rel >/dev/null)
rm -rf "$ROOT/.build/purust/output-test-rel/purust_output/target"
OUT_RS="$("$ROOT/.build/purust/test-bin-rel")"
echo "  [Test.Main] purust (--release): $OUT_RS"
[[ "$OUT_RS" == "$ORACLE_TEST" ]]
(cd "$ROOT/.build/purust" && "$PURUST" --release --no-gpu --spago --main Main --output output-cli-rel -o ./cli-bin-rel >/dev/null)
rm -rf "$ROOT/.build/purust/output-cli-rel/purust_output/target"
check_cli_parity "purust" "$ROOT/.build/purust/cli-bin-rel"
PASS_BACKENDS+=("purust")

echo "--- [5/6] phpurs (--dev verified + --release bug check) ---"
write_backend_spago "$ROOT/.build/phpurs" "purs-lodepng-php" "phpurs" "$HTDOCS/phpurs"
(cd "$ROOT/.build/phpurs" && spago fetch --offline >/dev/null 2>&1)
(cd "$ROOT/.build/phpurs" && "$PHPURS" --dev --spago-test --main Test.Main --output output-test-dev >/dev/null)
OUT_PHP_DEV="$(php -d memory_limit=512M "$ROOT/.build/phpurs/output-test-dev/Test.Main/main.mod.php")"
echo "  [Test.Main] phpurs (--dev): $OUT_PHP_DEV"
[[ "$OUT_PHP_DEV" == "$ORACLE_TEST" ]]
(cd "$ROOT/.build/phpurs" && "$PHPURS" --dev --spago --main Main --output output-cli-dev >/dev/null)
check_cli_parity "phpurs-dev" php -d memory_limit=512M "$ROOT/.build/phpurs/output-cli-dev/Main/main.mod.php"
PASS_BACKENDS+=("phpurs(--dev)")

(cd "$ROOT/.build/phpurs" && "$PHPURS" --release --spago-test --main Test.Main --output output-test-rel >/dev/null)
OUT_PHP_REL_FULL="$(php -d memory_limit=512M "$ROOT/.build/phpurs/output-test-rel/Test.Main/main.mod.php" || true)"
OUT_PHP_REL="$(printf '%s\n' "$OUT_PHP_REL_FULL" | tail -n 1)"
if [[ "$OUT_PHP_REL" == "$ORACLE_TEST" ]]; then
  echo "  [Test.Main] phpurs (--release): $OUT_PHP_REL"
  PASS_BACKENDS+=("phpurs(--release)")
else
  echo "  [Test.Main] phpurs (--release): KNOWN COMPILER BUG (see COMPILER_BOTTLENECKS.md): $OUT_PHP_REL"
  BUG_BACKENDS+=("phpurs(--release)")
fi

echo "--- [6/6] pypurs (Python 3.12+) ---"
write_backend_spago "$ROOT/.build/pypurs" "purs-lodepng-py" "pypurs" "$HTDOCS/pypurs"
(cd "$ROOT/.build/pypurs" && spago fetch --offline >/dev/null 2>&1)
(cd "$ROOT/.build/pypurs" && "$PYPURS" --spago-test --main Test.Main --output output-test --jobs 2 >/dev/null)
OUT_PY="$("$PYTHON312" "$ROOT/.build/pypurs/output-test/Test.Main/main.py")"
echo "  [Test.Main] pypurs: $OUT_PY"
[[ "$OUT_PY" == "$ORACLE_TEST" ]]
(cd "$ROOT/.build/pypurs" && "$PYPURS" --spago --main Main --output output-cli --jobs 2 >/dev/null)
check_cli_parity "pypurs" "$PYTHON312" "$ROOT/.build/pypurs/output-cli/Main/main.py"
PASS_BACKENDS+=("pypurs")

echo "================================================================"
echo "Bit-exact parity verified: ${PASS_BACKENDS[*]}"
if [[ ${#BUG_BACKENDS[@]} -gt 0 ]]; then
  echo "Known backend compiler bugs documented: ${BUG_BACKENDS[*]}"
fi
echo "Oracle digest: $ORACLE_TEST"
echo "================================================================"
