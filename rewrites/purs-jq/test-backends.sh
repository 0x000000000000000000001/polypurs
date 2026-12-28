#!/usr/bin/env bash
set -euo pipefail

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
SPAGO_P="${SPAGO_P:-$HTDOCS/polypurs/run/bak/js/spago/p}"
WORK_DIR="${WORK_DIR:-${TMPDIR:-/tmp}/purs-jq-backends}"
PROFILE_FLAG="${PROFILE_FLAG:---dev}"
PYTHON_BIN="${PYTHON_BIN:-/opt/homebrew/bin/python3.12}"

if ! [[ -x "$PYTHON_BIN" ]]; then
  PYTHON_BIN="$(command -v python3)"
fi

mkdir -p "$WORK_DIR"

PURE_PKGS=(
  bifunctors-6.1.0 const-6.0.0 contravariant-6.0.0 control-6.0.0
  distributive-6.0.0 either-6.1.0 exists-6.0.0 functors-5.0.0
  gen-4.0.0 identity-6.0.0 invariant-6.0.0 lists-7.0.0
  maybe-6.0.0 newtype-5.0.0 nonempty-7.0.0 orders-6.0.0
  profunctor-6.0.1 safe-coerce-2.0.0 tailrec-6.1.0 transformers-6.1.0
  tuples-7.0.0 type-equality-4.0.1
)
FFI_PKGS=(
  prelude arrays strings integers numbers effect console
  foldable-traversable unfoldable enums partial functions
  unsafe-coerce st refs ordered-collections lazy exceptions
)

ORACLE_OUT="$WORK_DIR/purs.stdout"
OVERALL_FAIL=0

record_result() {
  local name="$1"
  local stdout_file="$2"
  local sha
  sha="$(shasum -a 256 "$stdout_file" | awk '{print $1}')"
  local summary
  summary="$(grep '^PURS_JQ_TEST_SUMMARY ' "$stdout_file" || true)"
  local fuzz_summary
  fuzz_summary="$(grep '^PURS_JQ_FUZZ_SUMMARY ' "$stdout_file" || true)"
  local status
  status="$(grep '^PURS_JQ_TEST_STATUS=' "$stdout_file" || true)"
  if [[ "$name" == "purs" ]]; then
    echo "[PASS] $name | sha256=${sha:0:16} | $summary | $fuzz_summary"
  else
    if diff -u "$ORACLE_OUT" "$stdout_file" > "$WORK_DIR/${name}.diff" 2>&1; then
      echo "[PASS] $name | EXACT PARITY vs purs JS | sha256=${sha:0:16} | $summary | $fuzz_summary"
    else
      echo "[FAIL] $name | OUTPUT MISMATCH vs purs JS | status=$status | $summary | $fuzz_summary" >&2
      head -n 30 "$WORK_DIR/${name}.diff" >&2
      OVERALL_FAIL=1
    fi
  fi
}

echo "=== [1/6] Official purs JS (oracle) ==="
PURS_SRCS=("$ROOT/src/**/*.purs" "$ROOT/test/**/*.purs")
for p in "$SPAGO_P"/*; do PURS_SRCS+=("$p/src/**/*.purs"); done
purs compile "${PURS_SRCS[@]}" -o "$WORK_DIR/purs-out" > "$WORK_DIR/purs.compile.log" 2>&1
node --input-type=module -e "import('$WORK_DIR/purs-out/Test.Main/index.js').then(m => m.main())" > "$ORACLE_OUT"
if ! grep -q '^PURS_JQ_TEST_STATUS=PASS$' "$ORACLE_OUT"; then
  cat "$ORACLE_OUT" >&2
  echo "[FAIL] purs oracle failed tests!" >&2
  exit 1
fi
record_result "purs" "$ORACLE_OUT"

echo "=== [2/6] purjs ($PROFILE_FLAG) ==="
PURJS_ARGS=(--main Test.Main "$PROFILE_FLAG" --bundle-only --jobs 2 --output "$WORK_DIR/purjs-out" --sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs")
for p in "$SPAGO_P"/*; do PURJS_ARGS+=(--sources "$p/src/**/*.purs"); done
if "$HTDOCS/purjs/bin/purjs" "${PURJS_ARGS[@]}" > "$WORK_DIR/purjs.compile.log" 2>&1; then
  if node "$WORK_DIR/purjs-out/Test.Main/main.bundle.mjs" > "$WORK_DIR/purjs.stdout" 2> "$WORK_DIR/purjs.stderr"; then
    record_result "purjs" "$WORK_DIR/purjs.stdout"
  else
    echo "[FAIL] purjs runtime error:" >&2
    tail -n 30 "$WORK_DIR/purjs.stderr" >&2
    OVERALL_FAIL=1
  fi
else
  echo "[FAIL] purjs compile error:" >&2
  tail -n 30 "$WORK_DIR/purjs.compile.log" >&2
  OVERALL_FAIL=1
fi

echo "=== [3/6] gopurs ($PROFILE_FLAG) ==="
GO_ARGS=(--main Test.Main "$PROFILE_FLAG" --no-gpu -o "$WORK_DIR/go-test-bin" --output "$WORK_DIR/go-out" --sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs")
for p in "${PURE_PKGS[@]}"; do GO_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do GO_ARGS+=(--sources "$HTDOCS/gopurs/gopurs-$p/src/**/*.purs"); done
if "$HTDOCS/gopurs/gopurs/bin/gopurs" "${GO_ARGS[@]}" > "$WORK_DIR/gopurs.compile.log" 2>&1; then
  if "$WORK_DIR/go-test-bin" > "$WORK_DIR/gopurs.stdout" 2> "$WORK_DIR/gopurs.stderr"; then
    record_result "gopurs" "$WORK_DIR/gopurs.stdout"
  else
    echo "[FAIL] gopurs runtime error:" >&2
    tail -n 30 "$WORK_DIR/gopurs.stderr" >&2
    OVERALL_FAIL=1
  fi
else
  echo "[FAIL] gopurs compile error:" >&2
  tail -n 30 "$WORK_DIR/gopurs.compile.log" >&2
  OVERALL_FAIL=1
fi

echo "=== [4/6] phpurs ($PROFILE_FLAG) ==="
PHP_ARGS=(--main Test.Main "$PROFILE_FLAG" --bundle-only --output "$WORK_DIR/php-out" --sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs")
for p in "${PURE_PKGS[@]}"; do PHP_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do PHP_ARGS+=(--sources "$HTDOCS/phpurs/phpurs-$p/src/**/*.purs"); done
if "$HTDOCS/phpurs/phpurs/bin/phpurs" "${PHP_ARGS[@]}" > "$WORK_DIR/phpurs.compile.log" 2>&1; then
  if php -d memory_limit=512M "$WORK_DIR/php-out/Test.Main/main.bundle.php" > "$WORK_DIR/phpurs.stdout" 2> "$WORK_DIR/phpurs.stderr"; then
    record_result "phpurs" "$WORK_DIR/phpurs.stdout"
  else
    echo "[FAIL] phpurs runtime error:" >&2
    tail -n 30 "$WORK_DIR/phpurs.stderr" >&2
    OVERALL_FAIL=1
  fi
else
  echo "[FAIL] phpurs compile error:" >&2
  tail -n 30 "$WORK_DIR/phpurs.compile.log" >&2
  OVERALL_FAIL=1
fi

echo "=== [5/6] pypurs ($PROFILE_FLAG) ==="
PY_ARGS=(--main Test.Main "$PROFILE_FLAG" --bundle-only --jobs 2 --output "$WORK_DIR/py-out" --sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs")
for p in "${PURE_PKGS[@]}"; do PY_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do PY_ARGS+=(--sources "$HTDOCS/pypurs/pypurs-$p/src/**/*.purs"); done
if "$HTDOCS/pypurs/pypurs/bin/pypurs" "${PY_ARGS[@]}" > "$WORK_DIR/pypurs.compile.log" 2>&1; then
  if "$PYTHON_BIN" "$WORK_DIR/py-out/Test.Main/main.bundle.py" > "$WORK_DIR/pypurs.stdout" 2> "$WORK_DIR/pypurs.stderr"; then
    record_result "pypurs" "$WORK_DIR/pypurs.stdout"
  else
    echo "[FAIL] pypurs runtime error:" >&2
    tail -n 30 "$WORK_DIR/pypurs.stderr" >&2
    OVERALL_FAIL=1
  fi
else
  echo "[FAIL] pypurs compile error:" >&2
  tail -n 30 "$WORK_DIR/pypurs.compile.log" >&2
  OVERALL_FAIL=1
fi

echo "=== [6/6] purust ($PROFILE_FLAG) ==="
RS_ARGS=(--main Test.Main "$PROFILE_FLAG" --no-gpu --no-auto-par -o "$WORK_DIR/rs-test-bin" --output "$WORK_DIR/rs-out" --sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs")
for p in "${PURE_PKGS[@]}"; do RS_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do RS_ARGS+=(--sources "$HTDOCS/purust/purust-$p/src/**/*.purs"); done
if "$HTDOCS/purust/purust/bin/purust" "${RS_ARGS[@]}" > "$WORK_DIR/purust.compile.log" 2>&1; then
  if "$WORK_DIR/rs-test-bin" > "$WORK_DIR/purust.stdout" 2> "$WORK_DIR/purust.stderr"; then
    record_result "purust" "$WORK_DIR/purust.stdout"
  else
    echo "[FAIL] purust runtime error:" >&2
    tail -n 30 "$WORK_DIR/purust.stderr" >&2
    OVERALL_FAIL=1
  fi
else
  echo "[FAIL] purust compile error:" >&2
  tail -n 30 "$WORK_DIR/purust.compile.log" >&2
  OVERALL_FAIL=1
fi

if [[ "$OVERALL_FAIL" -ne 0 ]]; then
  echo "[test-backends.sh] ONE OR MORE BACKENDS FAILED (logs in $WORK_DIR)." >&2
  exit 1
fi
echo "[test-backends.sh] ALL 6 BACKENDS ACHIEVED EXACT SHA-256 OUTPUT PARITY!"
