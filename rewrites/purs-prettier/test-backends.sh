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

PYTHON_BIN=""
for cand in /opt/homebrew/bin/python3.13 /opt/homebrew/bin/python3.12 python3.13 python3.12 python3; do
  if command -v "$cand" >/dev/null 2>&1; then
    if "$cand" -c "import sys; assert sys.version_info >= (3, 12)" 2>/dev/null; then
      PYTHON_BIN="$cand"
      break
    fi
  fi
done
if [ -z "$PYTHON_BIN" ]; then
  echo "ERROR: Python 3.12+ not found for pypurs" >&2
  exit 1
fi

DUMP_DIR="$REPO_DIR/build/parity"
mkdir -p "$DUMP_DIR"

echo "========================================================================"
echo "  purs-prettier Cross-Backend Build & Deterministic Parity Suite"
echo "  Oracle : official purs JS (spago) + Prettier 3.9.4"
echo "  Targets: purjs, gopurs, purust ($PURUST_PROFILE), phpurs, pypurs"
echo "  Python : $PYTHON_BIN"
echo "========================================================================"

echo ""
echo "[1/6] Official purs JS (spago oracle)"
timeout 120 spago build >/dev/null
timeout 60 node -e 'import("./output/Test.Main/index.js").then(m => m.main())' > "$DUMP_DIR/purs.test.out"
cat "$DUMP_DIR/purs.test.out"
grep -q "PURS_PRETTIER_TEST_STATUS=PASS" "$DUMP_DIR/purs.test.out"
timeout 60 node -e 'import("./output/Main/index.js").then(m => m.main())' > "$DUMP_DIR/purs.main.out"
cat "$DUMP_DIR/purs.main.out"
timeout 60 node test/verify_prettier_parity.mjs

echo ""
echo "[2/6] purjs"
mkdir -p build/purjs build/purjs-test
timeout 180 "$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Main --output build/purjs --jobs 2
timeout 180 "$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Test.Main --output build/purjs-test --jobs 2 || \
  timeout 180 "$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --force --main Test.Main --output build/purjs-test --jobs 2
timeout 60 node build/purjs-test/Test.Main/main.mjs > "$DUMP_DIR/purjs.test.out"
timeout 60 node build/purjs/Main/main.mjs > "$DUMP_DIR/purjs.main.out"
diff -u "$DUMP_DIR/purs.test.out" "$DUMP_DIR/purjs.test.out"
diff -u "$DUMP_DIR/purs.main.out" "$DUMP_DIR/purjs.main.out"
echo "  EXACT PARITY vs purs JS (Test.Main + W1..W5)"

echo ""
echo "[3/6] gopurs"
python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && timeout 120 spago fetch >/dev/null && timeout 240 "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --spago-test --main Main -o app)
(cd build/gopurs && timeout 240 "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --spago-test --main Test.Main -o app-test)
timeout 60 ./build/gopurs/app-test > "$DUMP_DIR/gopurs.test.out"
timeout 60 ./build/gopurs/app > "$DUMP_DIR/gopurs.main.out"
diff -u "$DUMP_DIR/purs.test.out" "$DUMP_DIR/gopurs.test.out"
diff -u "$DUMP_DIR/purs.main.out" "$DUMP_DIR/gopurs.main.out"
echo "  EXACT PARITY vs purs JS (Test.Main + W1..W5)"

echo ""
echo "[4/6] purust ($PURUST_PROFILE)"
python3 scripts/stage_backend.py purust >/dev/null
(cd build/purust && timeout 120 spago fetch >/dev/null && timeout 360 "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --spago-test $PURUST_PROFILE --no-gpu --no-auto-par --main Main -o app)
(cd build/purust && timeout 360 "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --spago-test $PURUST_PROFILE --no-gpu --no-auto-par --main Test.Main -o app-test)
timeout 60 ./build/purust/app-test > "$DUMP_DIR/purust.test.out"
timeout 60 ./build/purust/app > "$DUMP_DIR/purust.main.out"
diff -u "$DUMP_DIR/purs.test.out" "$DUMP_DIR/purust.test.out"
diff -u "$DUMP_DIR/purs.main.out" "$DUMP_DIR/purust.main.out"
echo "  EXACT PARITY vs purs JS (Test.Main + W1..W5)"

echo ""
echo "[5/6] phpurs"
python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && timeout 120 spago fetch >/dev/null && timeout 240 "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --spago-test --main Main --bundle-only)
(cd build/phpurs && timeout 240 "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --spago-test --main Test.Main --output output-test --bundle-only)
timeout 120 php -d memory_limit=512M build/phpurs/output-test/Test.Main/main.bundle.php > "$DUMP_DIR/phpurs.test.out"
timeout 120 php -d memory_limit=512M build/phpurs/output/Main/main.bundle.php > "$DUMP_DIR/phpurs.main.out"
diff -u "$DUMP_DIR/purs.test.out" "$DUMP_DIR/phpurs.test.out"
diff -u "$DUMP_DIR/purs.main.out" "$DUMP_DIR/phpurs.main.out"
echo "  EXACT PARITY vs purs JS (Test.Main + W1..W5)"

echo ""
echo "[6/6] pypurs ($PYTHON_BIN)"
python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && timeout 120 spago fetch >/dev/null && timeout 240 "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --spago-test --main Main --bundle-only --jobs 2)
(cd build/pypurs && timeout 240 "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --spago-test --main Test.Main --bundle-only --jobs 2)
timeout 120 "$PYTHON_BIN" build/pypurs/output/Test.Main/main.bundle.py > "$DUMP_DIR/pypurs.test.out"
timeout 120 "$PYTHON_BIN" build/pypurs/output/Main/main.bundle.py > "$DUMP_DIR/pypurs.main.out"
diff -u "$DUMP_DIR/purs.test.out" "$DUMP_DIR/pypurs.test.out"
diff -u "$DUMP_DIR/purs.main.out" "$DUMP_DIR/pypurs.main.out"
echo "  EXACT PARITY vs purs JS (Test.Main + W1..W5)"

echo ""
echo "========================================================================"
echo "  ALL 6 BACKENDS MATCHED EXACTLY (Test.Main + 5/5 Workloads)!"
echo "  Backends: purs JS, purjs, gopurs, purust ($PURUST_PROFILE), phpurs, pypurs"
echo "========================================================================"
