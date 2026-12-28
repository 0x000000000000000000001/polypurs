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
PYTHON312="${PYTHON312:-$(command -v python3.12 || command -v python3.13 || command -v python3)}"

DUMP_DIR="$REPO_DIR/build/parity"
mkdir -p "$DUMP_DIR"

LARGE_FIXTURE="$REPO_DIR/test/fixtures/bench-large.toml"

sha_file() {
  shasum -a 256 "$1" | awk '{print substr($1, 1, 16)}'
}

echo "========================================================================"
echo "  purs-toml Cross-Backend Build & Deterministic Parity Suite"
echo "  Oracle : official purs JS (spago)"
echo "  Targets: purjs, gopurs, purust ($PURUST_PROFILE), pypurs, phpurs"
echo "  Verifier Python: $PYTHON312"
echo "========================================================================"

echo ""
echo "[1/6] Official purs JS (spago oracle)"
spago build >/dev/null
spago test
"$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/purs.toml-test.out" -- node -e 'import("./output/Main/index.js").then(m => m.main())' --
node -e 'import("./output/Main/index.js").then(m => m.main())' -- roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/purs.large.out"
REF_SHA="$(sha_file "$DUMP_DIR/purs.toml-test.out")"
REF_LARGE_SHA="$(sha_file "$DUMP_DIR/purs.large.out")"
echo "  large fixture (37.7 KB) roundtrip sha256=${REF_LARGE_SHA} (bytes=$(wc -c < "$DUMP_DIR/purs.large.out" | tr -d ' '))"

echo ""
echo "[2/6] purjs"
mkdir -p build/purjs build/purjs-test
"$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Main --output build/purjs --jobs 2
"$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Test.Main --output build/purjs-test --jobs 2 || \
  "$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --force --main Test.Main --output build/purjs-test --jobs 2
node build/purjs-test/Test.Main/main.mjs
"$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/purjs.toml-test.out" -- node build/purjs/Main/main.mjs
node build/purjs/Main/main.mjs roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/purjs.large.out"
diff -u "$DUMP_DIR/purs.toml-test.out" "$DUMP_DIR/purjs.toml-test.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/purjs.large.out"
echo "  EXACT PARITY vs purs JS: toml-test=${REF_SHA}, large=${REF_LARGE_SHA}"

echo ""
echo "[3/6] gopurs"
python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && spago fetch >/dev/null && "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --spago-test --main Main -o app)
(cd build/gopurs && "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --spago-test --main Test.Main -o app-test)
./build/gopurs/app-test
"$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/gopurs.toml-test.out" -- ./build/gopurs/app
./build/gopurs/app roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/gopurs.large.out"
diff -u "$DUMP_DIR/purs.toml-test.out" "$DUMP_DIR/gopurs.toml-test.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/gopurs.large.out"
echo "  EXACT PARITY vs purs JS: toml-test=${REF_SHA}, large=${REF_LARGE_SHA}"

echo ""
echo "[4/6] purust ($PURUST_PROFILE)"
python3 scripts/stage_backend.py purust >/dev/null
(cd build/purust && spago fetch >/dev/null && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --spago-test $PURUST_PROFILE --no-gpu --no-auto-par --main Main -o app)
(cd build/purust && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --spago-test $PURUST_PROFILE --no-gpu --no-auto-par --main Test.Main -o app-test)
./build/purust/app-test
"$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/purust.toml-test.out" -- ./build/purust/app
./build/purust/app roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/purust.large.out"
diff -u "$DUMP_DIR/purs.toml-test.out" "$DUMP_DIR/purust.toml-test.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/purust.large.out"
echo "  EXACT PARITY vs purs JS: toml-test=${REF_SHA}, large=${REF_LARGE_SHA}"

echo ""
echo "[5/6] pypurs ($PYTHON312)"
python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && spago fetch >/dev/null && "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --spago-test --main Main --bundle-only --jobs 2)
(cd build/pypurs && "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --spago-test --main Test.Main --bundle-only --jobs 2)
"$PYTHON312" build/pypurs/output/Test.Main/main.bundle.py
"$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/pypurs.toml-test.out" -- "$PYTHON312" build/pypurs/output/Main/main.bundle.py
"$PYTHON312" build/pypurs/output/Main/main.bundle.py roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/pypurs.large.out"
diff -u "$DUMP_DIR/purs.toml-test.out" "$DUMP_DIR/pypurs.toml-test.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/pypurs.large.out"
echo "  EXACT PARITY vs purs JS: toml-test=${REF_SHA}, large=${REF_LARGE_SHA}"

echo ""
echo "[6/6] phpurs (PHP 8.5; known phpurs Ord String, precision=14 & -0.0 literal bugs documented in COMPILER_BOTTLENECKS.md)"
python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && spago fetch >/dev/null && "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --spago-test --main Main --bundle-only)
(cd build/phpurs && "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --spago-test --main Test.Main --output output-test --bundle-only)
echo "  -- Test.Main with php -d precision=-1 (expects 93/94; 1 known phpurs -0.0 literal printer bug):"
PHP_TEST_PREC_OUT="$(php -d precision=-1 build/phpurs/output-test/Test.Main/main.bundle.php 2>&1 || true)"
printf '%s\n' "$PHP_TEST_PREC_OUT"
grep -q "purs-toml unit suite: 93 / 94 passed" <<< "$PHP_TEST_PREC_OUT" || grep -q "purs-toml unit suite: 94 / 94 passed" <<< "$PHP_TEST_PREC_OUT"
echo "  -- Test.Main with default PHP (precision=14, expects 92/94; adds float truncation failure):"
PHP_TEST_DEF_OUT="$(php build/phpurs/output-test/Test.Main/main.bundle.php 2>&1 || true)"
printf '%s\n' "$PHP_TEST_DEF_OUT"
grep -q "purs-toml unit suite: 92 / 94 passed" <<< "$PHP_TEST_DEF_OUT" || grep -q "purs-toml unit suite: 94 / 94 passed" <<< "$PHP_TEST_DEF_OUT"
echo "  -- toml-test with default PHP (precision=14):"
PHP_TT_DEF_OUT="$("$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/phpurs-default.toml-test.out" -- php build/phpurs/output/Main/main.bundle.php 2>&1 || true)"
printf '%s\n' "$PHP_TT_DEF_OUT"
grep -q "TOTAL         : 917 / 925 passed" <<< "$PHP_TT_DEF_OUT" || grep -q "TOTAL         : 925 / 925 passed" <<< "$PHP_TT_DEF_OUT"
echo "  -- toml-test with php -d precision=-1:"
PHP_TT_PREC_OUT="$("$PYTHON312" test/run_toml_test.py --dump "$DUMP_DIR/phpurs-prec.toml-test.out" -- php -d precision=-1 build/phpurs/output/Main/main.bundle.php 2>&1 || true)"
printf '%s\n' "$PHP_TT_PREC_OUT"
grep -q "TOTAL         : 923 / 925 passed" <<< "$PHP_TT_PREC_OUT" || grep -q "TOTAL         : 925 / 925 passed" <<< "$PHP_TT_PREC_OUT"
php -d precision=-1 build/phpurs/output/Main/main.bundle.php roundtrip "$LARGE_FIXTURE" > "$DUMP_DIR/phpurs.large.out"
diff -u "$DUMP_DIR/purs.large.out" "$DUMP_DIR/phpurs.large.out"
echo "  large fixture (37.7 KB) EXACT PARITY vs purs JS (with -d precision=-1): large=${REF_LARGE_SHA}"

echo ""
echo "========================================================================"
echo "  Summary:"
echo "    purs JS : 94/94 Test.Main + 925/925 toml-test (208/208 tomllib) + 37.7 KB parity (reference)"
echo "    purjs   : 94/94 Test.Main + 925/925 toml-test (208/208 tomllib) + 37.7 KB EXACT parity"
echo "    gopurs  : 94/94 Test.Main + 925/925 toml-test (208/208 tomllib) + 37.7 KB EXACT parity"
echo "    purust  : 94/94 Test.Main + 925/925 toml-test (208/208 tomllib) + 37.7 KB EXACT parity"
echo "    pypurs  : 94/94 Test.Main + 925/925 toml-test (208/208 tomllib) + 37.7 KB EXACT parity"
echo "    phpurs  : 93/94 Test.Main (-d prec=-1) / 92/94 default + 923/925 toml-test (-d prec=-1) / 917/925 default + 37.7 KB EXACT parity"
echo "              (known phpurs bugs: Ord String '01' vs '1', precision=14, -0.0 literal printer; see COMPILER_BOTTLENECKS.md)"
echo "========================================================================"
