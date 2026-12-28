#!/usr/bin/env bash
set -euo pipefail

export CARGO_BUILD_JOBS=2
export GOMAXPROCS=2
export RAYON_NUM_THREADS=2
export GOPURS_PBO_JOBS=2
export GOPURS_PREPARE_JOBS=2

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

EXPECTED_PASS=215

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

CORPUS="$HTDOCS/octopurs/README.md"
if [[ ! -f "$CORPUS" ]]; then
  CORPUS="$ROOT/src/Codec/Deflate/Deflate.purs"
fi

TMPDIR="$(mktemp -d /tmp/purs-deflate-backends.XXXXXX)"
trap 'rm -rf "$TMPDIR"' EXIT

printf 'not-a-valid-gzip-stream' > "$TMPDIR/corrupt.gz"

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
  expect_exit_code "$label" 1 "corrupt-decompress" "$@" decompress gzip "$TMPDIR/corrupt.gz" "$bad_out"
  expect_exit_code "$label" 2 "unknown-subcommand" "$@" bogus
  expect_exit_code "$label" 2 "leading-bogus-arg" "$@" bogus checksum "$CORPUS"
  expect_exit_code "$label" 2 "invalid-format" "$@" compress badfmt 6 "$CORPUS" "$bad_out"
  expect_exit_code "$label" 2 "level-out-of-range" "$@" compress gzip 9 "$CORPUS" "$bad_out"
  expect_exit_code "$label" 2 "level-unparseable" "$@" compress gzip abc "$CORPUS" "$bad_out"
  expect_exit_code "$label" 2 "invalid-mode" "$@" compress gzip 6 "$CORPUS" "$bad_out" badmode
  expect_exit_code "$label" 0 "help-flag" "$@" --help
}

check_cli_parity() {
  local label="$1"
  shift
  local out_gz="$TMPDIR/${label}.gz"
  local out_raw="$TMPDIR/${label}.out"
  local chk_line
  chk_line="$("$@" checksum "$CORPUS")"
  if [[ "$chk_line" != "$ORACLE_CHK" ]]; then
    echo "FAIL [$label] checksum mismatch: got '$chk_line', expected '$ORACLE_CHK'" >&2
    return 1
  fi
  local comp_line
  comp_line="$("$@" compress gzip 6 "$CORPUS" "$out_gz")"
  if [[ "$comp_line" != "$ORACLE_COMP" ]]; then
    echo "FAIL [$label] compress mismatch: got '$comp_line', expected '$ORACLE_COMP'" >&2
    return 1
  fi
  cmp -s "$TMPDIR/oracle.gz" "$out_gz"
  local decomp_line
  decomp_line="$("$@" decompress gzip "$out_gz" "$out_raw")"
  if [[ "$decomp_line" != "$ORACLE_DECOMP" ]]; then
    echo "FAIL [$label] decompress mismatch: got '$decomp_line', expected '$ORACLE_DECOMP'" >&2
    return 1
  fi
  cmp -s "$CORPUS" "$out_raw"
  check_cli_errors "$label" "$@"
  echo "  [CLI] $label: BIT-EXACT match + 8/8 exit-code checks ($comp_line)"
}

echo "================================================================"
echo "Cross-backend bit-exact parity verification for purs-deflate"
echo "================================================================"

echo "--- [1/6] Official purs JS (oracle) ---"
spago build --offline >/dev/null
ORACLE_TEST="$(node -e "import('./output/Test.Main/index.js').then(m => m.main())")"
echo "  [Test.Main] purs JS: $ORACLE_TEST"
if ! echo "$ORACLE_TEST" | grep -Eq "^PASS=${EXPECTED_PASS} FAIL=0 DIGEST=[0-9a-f]{8}$"; then
  echo "ERROR: oracle Test.Main failed or did not match expected PASS=${EXPECTED_PASS} FAIL=0" >&2
  exit 1
fi
ORACLE_CHK="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- checksum "$CORPUS")"
ORACLE_COMP="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- compress gzip 6 "$CORPUS" "$TMPDIR/oracle.gz")"
ORACLE_DECOMP="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- decompress gzip "$TMPDIR/oracle.gz" "$TMPDIR/oracle.out")"
cmp -s "$CORPUS" "$TMPDIR/oracle.out"
check_cli_errors "purs-js" node -e "import('./output/Main/index.js').then(m => m.main())" --
echo "  [CLI] purs JS (oracle): 8/8 exit-code checks ($ORACLE_COMP)"

PASS_BACKENDS=("purs-js")
FAIL_BACKENDS=()

echo "--- [2/6] purjs ---"
"$PURJS" --spago-test --main Test.Main --output .build/purjs-test --jobs 2 >/dev/null
OUT_PURJS="$(node .build/purjs-test/Test.Main/main.mjs)"
echo "  [Test.Main] purjs: $OUT_PURJS"
[[ "$OUT_PURJS" == "$ORACLE_TEST" ]]
"$PURJS" --spago --main Main --output .build/purjs-cli --jobs 2 >/dev/null
check_cli_parity "purjs" node .build/purjs-cli/Main/main.mjs
PASS_BACKENDS+=("purjs")

echo "--- [3/6] gopurs ---"
write_backend_spago "$ROOT/.build/gopurs" "purs-deflate-go" "gopurs" "$HTDOCS/gopurs"
(cd "$ROOT/.build/gopurs" && spago fetch --offline >/dev/null 2>&1)
(cd "$ROOT/.build/gopurs" && "$GOPURS" --spago-test --main Test.Main --output output-test -o ./test-bin >/dev/null)
OUT_GO="$("$ROOT/.build/gopurs/test-bin")"
echo "  [Test.Main] gopurs: $OUT_GO"
[[ "$OUT_GO" == "$ORACLE_TEST" ]]
(cd "$ROOT/.build/gopurs" && "$GOPURS" --spago --main Main --output output-cli -o ./cli-bin >/dev/null)
check_cli_parity "gopurs" "$ROOT/.build/gopurs/cli-bin"
PASS_BACKENDS+=("gopurs")

echo "--- [4/6] purust (--release --no-gpu) ---"
write_backend_spago "$ROOT/.build/purust" "purs-deflate-rust" "purust" "$HTDOCS/purust"
(cd "$ROOT/.build/purust" && spago fetch --offline >/dev/null 2>&1)
(cd "$ROOT/.build/purust" && "$PURUST" --release --no-gpu --spago-test --main Test.Main --output output-test-rel -o ./test-bin-rel >/dev/null)
OUT_RS="$("$ROOT/.build/purust/test-bin-rel")"
echo "  [Test.Main] purust (--release): $OUT_RS"
[[ "$OUT_RS" == "$ORACLE_TEST" ]]
(cd "$ROOT/.build/purust" && "$PURUST" --release --no-gpu --spago --main Main --output output-cli-rel -o ./cli-bin-rel >/dev/null)
check_cli_parity "purust" "$ROOT/.build/purust/cli-bin-rel"
PASS_BACKENDS+=("purust")

echo "--- [5/6] phpurs (--dev verified + --release bug check) ---"
write_backend_spago "$ROOT/.build/phpurs" "purs-deflate-php" "phpurs" "$HTDOCS/phpurs"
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
  FAIL_BACKENDS+=("phpurs(--release)")
fi

echo "--- [6/6] pypurs (Python 3.12+) ---"
write_backend_spago "$ROOT/.build/pypurs" "purs-deflate-py" "pypurs" "$HTDOCS/pypurs"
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
if [[ ${#FAIL_BACKENDS[@]} -gt 0 ]]; then
  echo "Known backend compiler bugs documented: ${FAIL_BACKENDS[*]}"
fi
echo "Oracle digest: $ORACLE_TEST"
echo "================================================================"
