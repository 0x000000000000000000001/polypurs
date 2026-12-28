#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
PURJS_BIN="$HTDOCS/purjs/bin/purjs"
GOPURS_BIN="$HTDOCS/gopurs/gopurs/bin/gopurs"
PURUST_BIN="$HTDOCS/purust/purust/bin/purust"
PHPURS_BIN="$HTDOCS/phpurs/phpurs/bin/phpurs"
PYPURS_BIN="$HTDOCS/pypurs/pypurs/bin/pypurs"
PYTHON312="$(command -v python3.13 || command -v python3.12 || command -v python3)"

PROFILE="${1:---release}"
if [ "$PROFILE" != "--dev" ] && [ "$PROFILE" != "--release" ]; then
  echo "usage: $0 [--release|--dev]" >&2
  exit 2
fi

mkdir -p build

make_backend_workspace() {
  local b="$1"
  local dir="$ROOT_DIR/build/ws-$b"
  mkdir -p "$dir"
  ln -sfn "$ROOT_DIR/src" "$dir/src"
  ln -sfn "$ROOT_DIR/test" "$dir/test"
  cat > "$dir/spago.yaml" <<EOF
package:
  name: purs-json
  dependencies:
    - arrays
    - console
    - control
    - effect
    - either
    - enums
    - exceptions
    - foldable-traversable
    - integers
    - maybe
    - node-buffer
    - node-fs
    - node-process
    - numbers
    - partial
    - prelude
    - refs
    - st
    - strings
    - tuples
    - unfoldable
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
EOF
  for pkg in aff arrays assert avar console datetime effect enums exceptions foldable-traversable foreign foreign-object free functions integers js-date lazy node-buffer node-event-emitter node-fs node-path node-process node-streams now nullable numbers ordered-collections partial prelude refs st strings unfoldable unsafe-coerce arraybuffer-types control; do
    if [ -d "$HTDOCS/$b/$b-$pkg" ]; then
      printf "    %s:\n      path: \"%s/%s/%s-%s\"\n" "$pkg" "$HTDOCS" "$b" "$b" "$pkg" >> "$dir/spago.yaml"
    fi
  done
  if [ ! -f "$dir/spago.lock" ]; then
    (cd "$dir" && spago ls packages >/dev/null 2>&1 || true)
  fi
}

echo "=== [1/6] purs JS (reference oracle) ==="
spago build
PURS_SELF="$(node -e "import('./output/Main/index.js').then(m => m.main())" selftest)"
PURS_SUITE="$(node -e "import('./output/Main/index.js').then(m => m.main())" suite fixtures/JSONTestSuite/test_parsing)"
PURS_PARITY="$(node -e "import('./output/Main/index.js').then(m => m.main())" parity fixtures/JSONTestSuite/test_parsing)"
PURS_TW="$(node -e "import('./output/Main/index.js').then(m => m.main())" check fixtures/corpora/twitter.json)"
PURS_TW_TAPE="$(node -e "import('./output/Main/index.js').then(m => m.main())" tape fixtures/corpora/twitter.json)"
PURS_CI="$(node -e "import('./output/Main/index.js').then(m => m.main())" check fixtures/corpora/citm_catalog.json)"
PURS_CA="$(node -e "import('./output/Main/index.js').then(m => m.main())" check fixtures/corpora/canada.json)"
echo "  $PURS_SELF"
echo "  $PURS_SUITE"
echo "  $PURS_PARITY"
echo "  $PURS_TW"
echo "  $PURS_TW_TAPE"
echo "  $PURS_CI"
echo "  $PURS_CA"

assert_eq() {
  local label="$1"
  local expected="$2"
  local actual="$3"
  if [ "$expected" != "$actual" ]; then
    echo "PARITY FAILURE [$label]:" >&2
    echo "  expected: $expected" >&2
    echo "  actual:   $actual" >&2
    exit 1
  fi
}

echo ""
echo "=== [2/6] purjs ($PROFILE, modular ESM) ==="
"$PURJS_BIN" "$PROFILE" --main Main --output build/purjs-mod --jobs 2
OUT_SELF="$(node build/purjs-mod/Main/main.mjs selftest)"
OUT_SUITE="$(node build/purjs-mod/Main/main.mjs suite fixtures/JSONTestSuite/test_parsing)"
OUT_PARITY="$(node build/purjs-mod/Main/main.mjs parity fixtures/JSONTestSuite/test_parsing)"
OUT_TW="$(node build/purjs-mod/Main/main.mjs check fixtures/corpora/twitter.json)"
OUT_TW_TAPE="$(node build/purjs-mod/Main/main.mjs tape fixtures/corpora/twitter.json)"
OUT_CI="$(node build/purjs-mod/Main/main.mjs check fixtures/corpora/citm_catalog.json)"
OUT_CA="$(node build/purjs-mod/Main/main.mjs check fixtures/corpora/canada.json)"
assert_eq "purjs selftest" "$PURS_SELF" "$OUT_SELF"
assert_eq "purjs suite" "$PURS_SUITE" "$OUT_SUITE"
assert_eq "purjs parity" "$PURS_PARITY" "$OUT_PARITY"
assert_eq "purjs twitter" "$PURS_TW" "$OUT_TW"
assert_eq "purjs twitter tape" "$PURS_TW_TAPE" "$OUT_TW_TAPE"
assert_eq "purjs citm_catalog" "$PURS_CI" "$OUT_CI"
assert_eq "purjs canada" "$PURS_CA" "$OUT_CA"
echo "  EXACT PARITY (selftest + 318 suite + edges + tape CLI + 3 corpora)"

echo ""
echo "=== [3/6] gopurs ($PROFILE) ==="
make_backend_workspace gopurs
(cd build/ws-gopurs && "$GOPURS_BIN" "$PROFILE" --force --main Main -o "$ROOT_DIR/build/purs-json-go")
OUT_SELF="$(./build/purs-json-go selftest)"
OUT_SUITE="$(./build/purs-json-go suite fixtures/JSONTestSuite/test_parsing)"
OUT_PARITY="$(./build/purs-json-go parity fixtures/JSONTestSuite/test_parsing)"
OUT_TW="$(./build/purs-json-go check fixtures/corpora/twitter.json)"
OUT_TW_TAPE="$(./build/purs-json-go tape fixtures/corpora/twitter.json)"
OUT_CI="$(./build/purs-json-go check fixtures/corpora/citm_catalog.json)"
OUT_CA="$(./build/purs-json-go check fixtures/corpora/canada.json)"
assert_eq "gopurs selftest" "$PURS_SELF" "$OUT_SELF"
assert_eq "gopurs suite" "$PURS_SUITE" "$OUT_SUITE"
assert_eq "gopurs parity" "$PURS_PARITY" "$OUT_PARITY"
assert_eq "gopurs twitter" "$PURS_TW" "$OUT_TW"
assert_eq "gopurs twitter tape" "$PURS_TW_TAPE" "$OUT_TW_TAPE"
assert_eq "gopurs citm_catalog" "$PURS_CI" "$OUT_CI"
assert_eq "gopurs canada" "$PURS_CA" "$OUT_CA"
echo "  EXACT PARITY (selftest + 318 suite + edges + tape CLI + 3 corpora)"

echo ""
echo "=== [4/6] purust ($PROFILE) ==="
make_backend_workspace purust
if [ "$PROFILE" = "--release" ]; then
  rm -rf build/ws-purust/output/purust_output/target/debug
else
  rm -rf build/ws-purust/output/purust_output/target/release
fi
(cd build/ws-purust && "$PURUST_BIN" "$PROFILE" --no-gpu --no-auto-par --main Main -o "$ROOT_DIR/build/purs-json-rs")
OUT_SELF="$(./build/purs-json-rs selftest)"
OUT_SUITE="$(./build/purs-json-rs suite fixtures/JSONTestSuite/test_parsing)"
OUT_PARITY="$(./build/purs-json-rs parity fixtures/JSONTestSuite/test_parsing)"
OUT_TW="$(./build/purs-json-rs check fixtures/corpora/twitter.json)"
OUT_TW_TAPE="$(./build/purs-json-rs tape fixtures/corpora/twitter.json)"
OUT_CI="$(./build/purs-json-rs check fixtures/corpora/citm_catalog.json)"
OUT_CA="$(./build/purs-json-rs check fixtures/corpora/canada.json)"
assert_eq "purust selftest" "$PURS_SELF" "$OUT_SELF"
assert_eq "purust suite" "$PURS_SUITE" "$OUT_SUITE"
assert_eq "purust parity" "$PURS_PARITY" "$OUT_PARITY"
assert_eq "purust twitter" "$PURS_TW" "$OUT_TW"
assert_eq "purust twitter tape" "$PURS_TW_TAPE" "$OUT_TW_TAPE"
assert_eq "purust citm_catalog" "$PURS_CI" "$OUT_CI"
assert_eq "purust canada" "$PURS_CA" "$OUT_CA"
echo "  EXACT PARITY (selftest + 318 suite + edges + tape CLI + 3 corpora)"

echo ""
echo "=== [5/6] pypurs (--dev bit-exact + --release bug probe, $PYTHON312) ==="
make_backend_workspace pypurs
(cd build/ws-pypurs && "$PYPURS_BIN" --dev --main Main --bundle-only --jobs 2)
OUT_SELF="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py selftest)"
OUT_SUITE="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py suite fixtures/JSONTestSuite/test_parsing)"
OUT_PARITY="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py parity fixtures/JSONTestSuite/test_parsing)"
OUT_TW="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py check fixtures/corpora/twitter.json)"
OUT_TW_TAPE="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py tape fixtures/corpora/twitter.json)"
OUT_CI="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py check fixtures/corpora/citm_catalog.json)"
OUT_CA="$("$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py check fixtures/corpora/canada.json)"
assert_eq "pypurs selftest" "$PURS_SELF" "$OUT_SELF"
assert_eq "pypurs suite" "$PURS_SUITE" "$OUT_SUITE"
assert_eq "pypurs parity" "$PURS_PARITY" "$OUT_PARITY"
assert_eq "pypurs twitter" "$PURS_TW" "$OUT_TW"
assert_eq "pypurs twitter tape" "$PURS_TW_TAPE" "$OUT_TW_TAPE"
assert_eq "pypurs citm_catalog" "$PURS_CI" "$OUT_CI"
assert_eq "pypurs canada" "$PURS_CA" "$OUT_CA"
echo "  pypurs --dev: EXACT PARITY (selftest + 318 suite + edges + tape CLI + 3 corpora)"
if [ "$PROFILE" = "--release" ]; then
  (cd build/ws-pypurs && "$PYPURS_BIN" --release --main Main --output output-rel --bundle-only --jobs 2)
  PY_REL_SELF="$("$PYTHON312" build/ws-pypurs/output-rel/Main/main.bundle.py selftest 2>&1 || true)"
  PY_REL_SUITE="$("$PYTHON312" build/ws-pypurs/output-rel/Main/main.bundle.py suite fixtures/JSONTestSuite/test_parsing)"
  assert_eq "pypurs --release suite" "$PURS_SUITE" "$PY_REL_SUITE"
  echo "  pypurs --release known compiler bug probe (if neg then -0.0 else 0.0 collapsed to -0.0; see COMPILER_BOTTLENECKS.md):"
  echo "$PY_REL_SELF" | tail -n 14 | sed 's/^/    /'
fi

echo ""
echo "=== [6/6] phpurs ($PROFILE) ==="
make_backend_workspace phpurs
(cd build/ws-phpurs && "$PHPURS_BIN" "$PROFILE" --main Main --bundle-only)
PHP_CMD=(php -d memory_limit=512M -d precision=-1 build/ws-phpurs/output/Main/main.bundle.php)
OUT_SUITE="$("${PHP_CMD[@]}" suite fixtures/JSONTestSuite/test_parsing)"
OUT_TW="$("${PHP_CMD[@]}" check fixtures/corpora/twitter.json)"
OUT_TW_TAPE="$("${PHP_CMD[@]}" tape fixtures/corpora/twitter.json)"
OUT_CI="$("${PHP_CMD[@]}" check fixtures/corpora/citm_catalog.json)"
OUT_CA="$("${PHP_CMD[@]}" check fixtures/corpora/canada.json)"
assert_eq "phpurs suite" "$PURS_SUITE" "$OUT_SUITE"
assert_eq "phpurs twitter" "$PURS_TW" "$OUT_TW"
assert_eq "phpurs twitter tape" "$PURS_TW_TAPE" "$OUT_TW_TAPE"
assert_eq "phpurs citm_catalog" "$PURS_CI" "$OUT_CI"
assert_eq "phpurs canada" "$PURS_CA" "$OUT_CA"
PHP_SELF_OUT="$("${PHP_CMD[@]}" selftest 2>&1 || true)"
PHP_PARITY="$("${PHP_CMD[@]}" parity fixtures/JSONTestSuite/test_parsing)"
echo "  JSONTestSuite 318/318 + 3 corpora EXACT PARITY (with -d memory_limit=512M -d precision=-1)"
echo "  phpurs known compiler bug probe (literal -0.0 emitted as 0.0; see COMPILER_BOTTLENECKS.md):"
echo "$PHP_SELF_OUT" | sed 's/^/    /'
echo "    $PHP_PARITY (oracle: $PURS_PARITY)"

echo ""
echo "CROSS-BACKEND PARITY VERIFICATION COMPLETE (5/6 100% bit-exact, 6/6 318/318 JSONTestSuite + 3 corpora exact)."
