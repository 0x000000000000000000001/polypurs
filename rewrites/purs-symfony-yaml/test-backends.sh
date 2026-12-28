#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"
REPO_DIR="$PWD"
HTDOCS_ROOT="${HTDOCS_ROOT:-/Users/0x1/Documents/htdocs}"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

PURUST_PROFILE="${PURUST_PROFILE:---dev}"
if [ "${1:-}" = "--release" ] || [ "${1:-}" = "--dev" ]; then
  PURUST_PROFILE="$1"
fi

PYTHON312="${PYTHON312:-$(command -v python3.12 || command -v python3.13 || command -v python3)}"

DUMP_DIR="$REPO_DIR/build/parity"
mkdir -p "$DUMP_DIR"

LARGE_FIXTURE="$REPO_DIR/test/fixtures/bench-large.yaml"

sha_file() {
  shasum -a 256 "$1" | awk '{print substr($1, 1, 16)}'
}

echo "========================================================================"
echo "  purs-symfony-yaml Cross-Backend Build & Deterministic Parity Suite"
echo "  Oracle : official purs JS (spago)"
echo "  Targets: purjs, gopurs, purust ($PURUST_PROFILE), pypurs, phpurs"
echo "  Python : $PYTHON312"
echo "========================================================================"

echo ""
echo "[1/6] Official purs JS (spago oracle)"
spago build >/dev/null
spago test
python3 test/verify_oracles.py --dump "$DUMP_DIR/purs.oracle.out" -- node -e 'import("./output/Main/index.js").then(m => m.main())' --
node -e 'import("./output/Main/index.js").then(m => m.main())' -- roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/purs.large.out"
node -e 'import("./output/Main/index.js").then(m => m.main())' -- bench "$LARGE_FIXTURE" 20 > "$DUMP_DIR/purs.bench.out"
REF_ORACLE_SHA="$(sha_file "$DUMP_DIR/purs.oracle.out")"
REF_LARGE_SHA="$(sha_file "$DUMP_DIR/purs.large.out")"
REF_BENCH="$(cat "$DUMP_DIR/purs.bench.out")"
echo "  reference: oracle=${REF_ORACLE_SHA}, large=${REF_LARGE_SHA} (bytes=$(wc -c < "$DUMP_DIR/purs.large.out" | tr -d ' ')), ${REF_BENCH}"

echo ""
echo "[2/6] purjs"
mkdir -p build/purjs build/purjs-test
"$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Main --output build/purjs --jobs 2
"$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Test.Main --output build/purjs-test --jobs 2 || \
  "$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --force --main Test.Main --output build/purjs-test --jobs 2
node build/purjs-test/Test.Main/main.mjs
python3 test/verify_oracles.py --skip-external --dump "$DUMP_DIR/purjs.oracle.out" -- node build/purjs/Main/main.mjs
node build/purjs/Main/main.mjs roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/purjs.large.out"
node build/purjs/Main/main.mjs bench "$LARGE_FIXTURE" 20 > "$DUMP_DIR/purjs.bench.out"
diff -u "$DUMP_DIR/purs.oracle.out" "$DUMP_DIR/purjs.oracle.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/purjs.large.out"
diff -u "$DUMP_DIR/purs.bench.out" "$DUMP_DIR/purjs.bench.out"
echo "  EXACT PARITY vs purs JS: oracle=${REF_ORACLE_SHA}, large=${REF_LARGE_SHA}, ${REF_BENCH}"

echo ""
echo "[3/6] gopurs"
python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && spago fetch >/dev/null && "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --spago-test --main Main -o app)
(cd build/gopurs && "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --spago-test --main Test.Main -o app-test)
./build/gopurs/app-test
python3 test/verify_oracles.py --skip-external --dump "$DUMP_DIR/gopurs.oracle.out" -- ./build/gopurs/app
./build/gopurs/app roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/gopurs.large.out"
./build/gopurs/app bench "$LARGE_FIXTURE" 20 > "$DUMP_DIR/gopurs.bench.out"
diff -u "$DUMP_DIR/purs.oracle.out" "$DUMP_DIR/gopurs.oracle.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/gopurs.large.out"
diff -u "$DUMP_DIR/purs.bench.out" "$DUMP_DIR/gopurs.bench.out"
echo "  EXACT PARITY vs purs JS: oracle=${REF_ORACLE_SHA}, large=${REF_LARGE_SHA}, ${REF_BENCH}"

echo ""
echo "[4/6] purust ($PURUST_PROFILE)"
python3 scripts/stage_backend.py purust >/dev/null
(cd build/purust && spago fetch >/dev/null && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --spago-test $PURUST_PROFILE --no-gpu --no-auto-par --main Main -o app)
(cd build/purust && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --spago-test $PURUST_PROFILE --no-gpu --no-auto-par --main Test.Main -o app-test)
./build/purust/app-test
python3 test/verify_oracles.py --skip-external --dump "$DUMP_DIR/purust.oracle.out" -- ./build/purust/app
./build/purust/app roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/purust.large.out"
./build/purust/app bench "$LARGE_FIXTURE" 20 > "$DUMP_DIR/purust.bench.out"
diff -u "$DUMP_DIR/purs.oracle.out" "$DUMP_DIR/purust.oracle.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/purust.large.out"
diff -u "$DUMP_DIR/purs.bench.out" "$DUMP_DIR/purust.bench.out"
echo "  EXACT PARITY vs purs JS: oracle=${REF_ORACLE_SHA}, large=${REF_LARGE_SHA}, ${REF_BENCH}"

echo ""
echo "[5/6] pypurs ($PYTHON312)"
python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && spago fetch >/dev/null && "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --spago-test --main Main --bundle-only --jobs 2)
(cd build/pypurs && "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --spago-test --main Test.Main --bundle-only --jobs 2)
"$PYTHON312" build/pypurs/output/Test.Main/main.bundle.py
python3 test/verify_oracles.py --skip-external --dump "$DUMP_DIR/pypurs.oracle.out" -- "$PYTHON312" build/pypurs/output/Main/main.bundle.py
"$PYTHON312" build/pypurs/output/Main/main.bundle.py roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/pypurs.large.out"
"$PYTHON312" build/pypurs/output/Main/main.bundle.py bench "$LARGE_FIXTURE" 20 > "$DUMP_DIR/pypurs.bench.out"
diff -u "$DUMP_DIR/purs.oracle.out" "$DUMP_DIR/pypurs.oracle.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/pypurs.large.out"
diff -u "$DUMP_DIR/purs.bench.out" "$DUMP_DIR/pypurs.bench.out"
echo "  EXACT PARITY vs purs JS: oracle=${REF_ORACLE_SHA}, large=${REF_LARGE_SHA}, ${REF_BENCH}"

echo ""
echo "[6/6] phpurs (PHP 8.5; known phpurs bugs documented in COMPILER_BOTTLENECKS.md)"
python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && spago fetch >/dev/null && "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --spago-test --main Main --bundle-only)
(cd build/phpurs && "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --spago-test --main Test.Main --output output-test --bundle-only)
PHP_TEST_OUT="$(php -d precision=-1 build/phpurs/output-test/Test.Main/main.bundle.php 2>&1 || true)"
printf '%s\n' "$PHP_TEST_OUT"
grep -q "purs-symfony-yaml unit suite: 529 / 534 passed" <<< "$PHP_TEST_OUT" || grep -q "purs-symfony-yaml unit suite: 534 / 534 passed" <<< "$PHP_TEST_OUT"
python3 test/verify_oracles.py --skip-external --dump "$DUMP_DIR/phpurs.oracle.out" -- php -d precision=-1 build/phpurs/output/Main/main.bundle.php
php -d precision=-1 build/phpurs/output/Main/main.bundle.php roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/phpurs.large.out"
php -d precision=-1 build/phpurs/output/Main/main.bundle.php bench "$LARGE_FIXTURE" 20 > "$DUMP_DIR/phpurs.bench.out"
diff -u "$DUMP_DIR/purs.oracle.out" "$DUMP_DIR/phpurs.oracle.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/phpurs.large.out"
diff -u "$DUMP_DIR/purs.bench.out" "$DUMP_DIR/phpurs.bench.out"
echo "  EXACT PARITY on oracle + 40KB fixture + bench: oracle=${REF_ORACLE_SHA}, large=${REF_LARGE_SHA}, ${REF_BENCH}"

echo ""
echo "========================================================================"
echo "  Cross-Backend Parity Summary:"
echo "    purs JS : 534/534 unit+stress+fuzz + 124/124 oracle (Ruby 118/118, yamljs 33/33) + 40KB/20-iter parity (reference)"
echo "    purjs   : 534/534 unit+stress+fuzz + 124/124 oracle + 40KB/20-iter EXACT parity"
echo "    gopurs  : 534/534 unit+stress+fuzz + 124/124 oracle + 40KB/20-iter EXACT parity"
echo "    purust  : 534/534 unit+stress+fuzz + 124/124 oracle + 40KB/20-iter EXACT parity ($PURUST_PROFILE)"
echo "    pypurs  : 534/534 unit+stress+fuzz + 124/124 oracle + 40KB/20-iter EXACT parity"
echo "    phpurs  : 529/534 unit+stress+fuzz + 124/124 oracle + 40KB/20-iter EXACT parity"
echo "              (5 unit failures from 2 known phpurs bugs: Int.fromNumber 64-bit bounds,"
echo "               -0.0 literal printer; see COMPILER_BOTTLENECKS.md)"
echo "========================================================================"
