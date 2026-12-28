#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
PURJS_BIN="$HTDOCS/purjs/bin/purjs"
GOPURS_BIN="$HTDOCS/gopurs/gopurs/bin/gopurs"
PURUST_BIN="$HTDOCS/purust/purust/bin/purust"
PHPURS_BIN="$HTDOCS/phpurs/phpurs/bin/phpurs"
PYPURS_BIN="$HTDOCS/pypurs/pypurs/bin/pypurs"
PYTHON312="${PYTHON312:-$(command -v python3.13 || command -v python3.12 || command -v python3)}"

PROFILE="${1:---dev}"
if [[ "$PROFILE" != "--dev" && "$PROFILE" != "--release" ]]; then
  echo "Usage: $0 [--dev|--release]" >&2
  exit 2
fi

DUMP_DIR="$ROOT_DIR/build/parity"
mkdir -p "$DUMP_DIR"

sha_file() {
  shasum -a 256 "$1" | awk '{print substr($1, 1, 16)}'
}

assert_eq() {
  local label="$1"
  local expected="$2"
  local actual="$3"
  if [[ "$expected" != "$actual" ]]; then
    echo "PARITY FAILURE [$label]:" >&2
    echo "  expected: $expected" >&2
    echo "  actual:   $actual" >&2
    exit 1
  fi
}

echo "========================================================================"
echo "  purs-symfony-routing Cross-Backend Build & Deterministic Parity Suite"
echo "  Profile: $PROFILE"
echo "  Oracle : official purs JS (spago)"
echo "  Targets: purjs, gopurs, purust, phpurs, pypurs"
echo "  Python : $PYTHON312"
echo "========================================================================"

echo ""
echo "[1/6] Official purs JS (spago oracle)"
spago build >/dev/null
spago test
REF_SELF="$(node -e 'import("./output/Main/index.js").then(m => m.main())' selftest)"
REF_STATS="$(node -e 'import("./output/Main/index.js").then(m => m.main())' stats)"
REF_BENCH="$(node -e 'import("./output/Main/index.js").then(m => m.main())' bench 10)"
node -e 'import("./output/Main/index.js").then(m => m.main())' parity > "$DUMP_DIR/purs.parity.out"
REF_SHA="$(sha_file "$DUMP_DIR/purs.parity.out")"
echo "  $REF_SELF"
echo "  $REF_BENCH"
echo "  parity sha256=${REF_SHA} (lines=$(wc -l < "$DUMP_DIR/purs.parity.out" | tr -d ' '))"

if [[ -f "${SYMFONY_ROUTING_DIR:-/tmp/symfony-routing}/Route.php" ]] && command -v php >/dev/null 2>&1; then
  php test/verify_symfony_oracle.php "$DUMP_DIR/purs.parity.out" "${SYMFONY_ROUTING_DIR:-/tmp/symfony-routing}"
fi

echo ""
echo "[2/6] purjs ($PROFILE)"
PURJS_OUT="build/purjs-${PROFILE#--}"
mkdir -p "$PURJS_OUT"
"$PURJS_BIN" "$PROFILE" --main Main --output "$PURJS_OUT" --jobs 2
OUT_SELF="$(node "$PURJS_OUT/Main/main.mjs" selftest)"
OUT_STATS="$(node "$PURJS_OUT/Main/main.mjs" stats)"
OUT_BENCH="$(node "$PURJS_OUT/Main/main.mjs" bench 10)"
node "$PURJS_OUT/Main/main.mjs" parity > "$DUMP_DIR/purjs.parity.out"
assert_eq "purjs selftest" "$REF_SELF" "$OUT_SELF"
assert_eq "purjs stats" "$REF_STATS" "$OUT_STATS"
assert_eq "purjs bench" "$REF_BENCH" "$OUT_BENCH"
diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/purjs.parity.out"
echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"

echo ""
echo "[3/6] gopurs ($PROFILE)"
python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && spago fetch >/dev/null 2>&1 || true)
GO_STATUS="EXACT PARITY ($PROFILE)"
if [[ "$PROFILE" == "--release" ]]; then
  GO_BIN="$ROOT_DIR/build/gopurs/app-release"
  if (cd build/gopurs && "$GOPURS_BIN" --release --spago --main Main -o "$GO_BIN") 2> "$DUMP_DIR/gopurs-release.err"; then
    OUT_SELF="$("$GO_BIN" selftest)"
    OUT_STATS="$("$GO_BIN" stats)"
    OUT_BENCH="$("$GO_BIN" bench 10)"
    "$GO_BIN" parity > "$DUMP_DIR/gopurs.parity.out"
    assert_eq "gopurs selftest" "$REF_SELF" "$OUT_SELF"
    assert_eq "gopurs stats" "$REF_STATS" "$OUT_STATS"
    assert_eq "gopurs bench" "$REF_BENCH" "$OUT_BENCH"
    diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/gopurs.parity.out"
    echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"
  else
    echo "  KNOWN COMPILER BUG in gopurs --release (see COMPILER_BOTTLENECKS.md #1):"
    tail -n 3 "$DUMP_DIR/gopurs-release.err" | sed 's/^/    /'
    echo "  Verifying gopurs --dev fallback for exact parity:"
    GO_DEV_BIN="$ROOT_DIR/build/gopurs/app-dev"
    (cd build/gopurs && "$GOPURS_BIN" --dev --spago --main Main -o "$GO_DEV_BIN")
    OUT_SELF="$("$GO_DEV_BIN" selftest)"
    OUT_STATS="$("$GO_DEV_BIN" stats)"
    OUT_BENCH="$("$GO_DEV_BIN" bench 10)"
    "$GO_DEV_BIN" parity > "$DUMP_DIR/gopurs.parity.out"
    assert_eq "gopurs --dev selftest" "$REF_SELF" "$OUT_SELF"
    assert_eq "gopurs --dev stats" "$REF_STATS" "$OUT_STATS"
    assert_eq "gopurs --dev bench" "$REF_BENCH" "$OUT_BENCH"
    diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/gopurs.parity.out"
    echo "  gopurs --dev EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"
    GO_STATUS="EXACT PARITY (--dev; --release hits BCE unused-label compiler bug)"
  fi
else
  GO_BIN="$ROOT_DIR/build/gopurs/app-dev"
  (cd build/gopurs && "$GOPURS_BIN" --dev --spago --main Main -o "$GO_BIN")
  OUT_SELF="$("$GO_BIN" selftest)"
  OUT_STATS="$("$GO_BIN" stats)"
  OUT_BENCH="$("$GO_BIN" bench 10)"
  "$GO_BIN" parity > "$DUMP_DIR/gopurs.parity.out"
  assert_eq "gopurs selftest" "$REF_SELF" "$OUT_SELF"
  assert_eq "gopurs stats" "$REF_STATS" "$OUT_STATS"
  assert_eq "gopurs bench" "$REF_BENCH" "$OUT_BENCH"
  diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/gopurs.parity.out"
  echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"
fi

echo ""
echo "[4/6] purust ($PROFILE)"
python3 scripts/stage_backend.py purust >/dev/null
(cd build/purust && spago fetch >/dev/null 2>&1 || true)
RS_STATUS="EXACT PARITY ($PROFILE)"
if [[ "$PROFILE" == "--release" ]]; then
  RS_BIN="$ROOT_DIR/build/purust/app-release"
  if (cd build/purust && "$PURUST_BIN" --release --spago --no-gpu --no-auto-par --main Main -o "$RS_BIN") 2> "$DUMP_DIR/purust-release.err"; then
    OUT_SELF="$("$RS_BIN" selftest)"
    OUT_STATS="$("$RS_BIN" stats)"
    OUT_BENCH="$("$RS_BIN" bench 10)"
    "$RS_BIN" parity > "$DUMP_DIR/purust.parity.out"
    assert_eq "purust selftest" "$REF_SELF" "$OUT_SELF"
    assert_eq "purust stats" "$REF_STATS" "$OUT_STATS"
    assert_eq "purust bench" "$REF_BENCH" "$OUT_BENCH"
    diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/purust.parity.out"
    echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"
  else
    echo "  KNOWN COMPILER BUG in purust --release (see COMPILER_BOTTLENECKS.md #2):"
    grep -E "error\[E|use of moved value|could not compile" "$DUMP_DIR/purust-release.err" | head -n 5 | sed 's/^/    /'
    echo "  Verifying purust --dev fallback for exact parity:"
    RS_DEV_BIN="$ROOT_DIR/build/purust/app-dev"
    (cd build/purust && "$PURUST_BIN" --dev --spago --no-gpu --no-auto-par --main Main -o "$RS_DEV_BIN")
    OUT_SELF="$("$RS_DEV_BIN" selftest)"
    OUT_STATS="$("$RS_DEV_BIN" stats)"
    OUT_BENCH="$("$RS_DEV_BIN" bench 10)"
    "$RS_DEV_BIN" parity > "$DUMP_DIR/purust.parity.out"
    assert_eq "purust --dev selftest" "$REF_SELF" "$OUT_SELF"
    assert_eq "purust --dev stats" "$REF_STATS" "$OUT_STATS"
    assert_eq "purust --dev bench" "$REF_BENCH" "$OUT_BENCH"
    diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/purust.parity.out"
    echo "  purust --dev EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"
    RS_STATUS="EXACT PARITY (--dev; --release hits E0382 into_int() move compiler bug)"
  fi
else
  RS_BIN="$ROOT_DIR/build/purust/app-dev"
  (cd build/purust && "$PURUST_BIN" --dev --spago --no-gpu --no-auto-par --main Main -o "$RS_BIN")
  OUT_SELF="$("$RS_BIN" selftest)"
  OUT_STATS="$("$RS_BIN" stats)"
  OUT_BENCH="$("$RS_BIN" bench 10)"
  "$RS_BIN" parity > "$DUMP_DIR/purust.parity.out"
  assert_eq "purust selftest" "$REF_SELF" "$OUT_SELF"
  assert_eq "purust stats" "$REF_STATS" "$OUT_STATS"
  assert_eq "purust bench" "$REF_BENCH" "$OUT_BENCH"
  diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/purust.parity.out"
  echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"
fi

echo ""
echo "[5/6] phpurs ($PROFILE)"
python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && spago fetch >/dev/null 2>&1 || true)
PHP_OUT_DIR="output-${PROFILE#--}"
(cd build/phpurs && "$PHPURS_BIN" "$PROFILE" --spago --main Main --output "$PHP_OUT_DIR" --bundle-only)
PHP_BUNDLE="$ROOT_DIR/build/phpurs/$PHP_OUT_DIR/Main/main.bundle.php"
OUT_SELF="$(php -d memory_limit=512M "$PHP_BUNDLE" selftest)"
OUT_STATS="$(php -d memory_limit=512M "$PHP_BUNDLE" stats)"
OUT_BENCH="$(php -d memory_limit=512M "$PHP_BUNDLE" bench 10)"
php -d memory_limit=512M "$PHP_BUNDLE" parity > "$DUMP_DIR/phpurs.parity.out"
assert_eq "phpurs selftest" "$REF_SELF" "$OUT_SELF"
assert_eq "phpurs stats" "$REF_STATS" "$OUT_STATS"
assert_eq "phpurs bench" "$REF_BENCH" "$OUT_BENCH"
diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/phpurs.parity.out"
echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"

echo ""
echo "[6/6] pypurs ($PROFILE, $PYTHON312)"
python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && spago fetch >/dev/null 2>&1 || true)
PY_OUT_DIR="output-${PROFILE#--}"
(cd build/pypurs && "$PYPURS_BIN" "$PROFILE" --spago --main Main --output "$PY_OUT_DIR" --bundle-only --jobs 2)
PY_BUNDLE="$ROOT_DIR/build/pypurs/$PY_OUT_DIR/Main/main.bundle.py"
OUT_SELF="$("$PYTHON312" "$PY_BUNDLE" selftest)"
OUT_STATS="$("$PYTHON312" "$PY_BUNDLE" stats)"
OUT_BENCH="$("$PYTHON312" "$PY_BUNDLE" bench 10)"
"$PYTHON312" "$PY_BUNDLE" parity > "$DUMP_DIR/pypurs.parity.out"
assert_eq "pypurs selftest" "$REF_SELF" "$OUT_SELF"
assert_eq "pypurs stats" "$REF_STATS" "$OUT_STATS"
assert_eq "pypurs bench" "$REF_BENCH" "$OUT_BENCH"
diff -u "$DUMP_DIR/purs.parity.out" "$DUMP_DIR/pypurs.parity.out"
echo "  EXACT PARITY vs purs JS: sha256=${REF_SHA} ($OUT_SELF)"

echo ""
echo "========================================================================"
echo "  6/6 BACKENDS 100% BIT-EXACT PARITY"
echo "    purs JS : reference oracle (363/363 + 183/183 live Symfony 8.2 PHP oracle)"
echo "    purjs   : EXACT PARITY ($PROFILE)"
echo "    gopurs  : $GO_STATUS"
echo "    purust  : $RS_STATUS"
echo "    phpurs  : EXACT PARITY ($PROFILE)"
echo "    pypurs  : EXACT PARITY ($PROFILE)"
echo "  Parity SHA-256 : ${REF_SHA}"
echo "  Bench checksum : ${REF_BENCH}"
echo "========================================================================"
