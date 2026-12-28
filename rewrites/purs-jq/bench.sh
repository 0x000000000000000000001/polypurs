#!/usr/bin/env bash
# Sequential benchmark script for purs-jq vs native jq (and gojq if installed).
# Run this on a quiet machine (no competing parallel builds) for accurate timings.
set -euo pipefail

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
SPAGO_P="${SPAGO_P:-$HTDOCS/polypurs/run/bak/js/spago/p}"
WORK_DIR="${WORK_DIR:-${TMPDIR:-/tmp}/purs-jq-bench}"
ITERS="${ITERS:-5}"
PYTHON_BIN="${PYTHON_BIN:-/opt/homebrew/bin/python3.12}"

if ! [[ -x "$PYTHON_BIN" ]]; then
  PYTHON_BIN="$(command -v python3)"
fi

mkdir -p "$WORK_DIR/fixtures"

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

echo "[bench.sh] Building release artifacts in $WORK_DIR..."

# 1. purs JS
PURS_SRCS=("$ROOT/src/**/*.purs")
for p in "$SPAGO_P"/*; do PURS_SRCS+=("$p/src/**/*.purs"); done
purs compile "${PURS_SRCS[@]}" -o "$WORK_DIR/purs-out" >/dev/null

# 2. purjs --release
PURJS_ARGS=(--main Main --release --bundle-only --jobs 2 --output "$WORK_DIR/purjs-out" --sources "$ROOT/src/**/*.purs")
for p in "$SPAGO_P"/*; do PURJS_ARGS+=(--sources "$p/src/**/*.purs"); done
"$HTDOCS/purjs/bin/purjs" "${PURJS_ARGS[@]}" >/dev/null 2>&1

# 3. gopurs --release
GO_ARGS=(--main Main --release --no-gpu -o "$WORK_DIR/go-bench-bin" --output "$WORK_DIR/go-out" --sources "$ROOT/src/**/*.purs")
for p in "${PURE_PKGS[@]}"; do GO_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do GO_ARGS+=(--sources "$HTDOCS/gopurs/gopurs-$p/src/**/*.purs"); done
"$HTDOCS/gopurs/gopurs/bin/gopurs" "${GO_ARGS[@]}" >/dev/null 2>&1

# 4. purust --release
RS_ARGS=(--main Main --release --no-gpu --no-auto-par -o "$WORK_DIR/rs-bench-bin" --output "$WORK_DIR/rs-out" --sources "$ROOT/src/**/*.purs")
for p in "${PURE_PKGS[@]}"; do RS_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do RS_ARGS+=(--sources "$HTDOCS/purust/purust-$p/src/**/*.purs"); done
"$HTDOCS/purust/purust/bin/purust" "${RS_ARGS[@]}" >/dev/null 2>&1

# 5. phpurs --release
PHP_ARGS=(--main Main --release --bundle-only --output "$WORK_DIR/php-out" --sources "$ROOT/src/**/*.purs")
for p in "${PURE_PKGS[@]}"; do PHP_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do PHP_ARGS+=(--sources "$HTDOCS/phpurs/phpurs-$p/src/**/*.purs"); done
"$HTDOCS/phpurs/phpurs/bin/phpurs" "${PHP_ARGS[@]}" >/dev/null 2>&1

# 6. pypurs --release
PY_ARGS=(--main Main --release --bundle-only --jobs 2 --output "$WORK_DIR/py-out" --sources "$ROOT/src/**/*.purs")
for p in "${PURE_PKGS[@]}"; do PY_ARGS+=(--sources "$SPAGO_P/$p/src/**/*.purs"); done
for p in "${FFI_PKGS[@]}"; do PY_ARGS+=(--sources "$HTDOCS/pypurs/pypurs-$p/src/**/*.purs"); done
"$HTDOCS/pypurs/pypurs/bin/pypurs" "${PY_ARGS[@]}" >/dev/null 2>&1

# Export exact JSON fixtures and jq queries for native jq/gojq comparison
node --input-type=module -e "
import fs from 'node:fs';
import * as M from '$WORK_DIR/purs-out/Main/index.js';
fs.writeFileSync('$WORK_DIR/fixtures/orders.json', M.genOrdersJson(160));
fs.writeFileSync('$WORK_DIR/fixtures/tree.json', M.genTreeJson(4));
fs.writeFileSync('$WORK_DIR/fixtures/nums.json', M.genIntArrayJson(120));
fs.writeFileSync('$WORK_DIR/fixtures/q1.jq', M.q1FilterGroupAgg);
fs.writeFileSync('$WORK_DIR/fixtures/q2.jq', M.q2WalkTree);
fs.writeFileSync('$WORK_DIR/fixtures/q3.jq', M.q3VmQsortReduce);
fs.writeFileSync('$WORK_DIR/fixtures/q4.jq', M.q4UpdatePaths);
"

run_native_jq() {
  local bin="$1"
  printf 'W1_orders_agg=%s\n' "$("$bin" -c -f "$WORK_DIR/fixtures/q1.jq" "$WORK_DIR/fixtures/orders.json")"
  printf 'W2_tree_walk=%s\n' "$("$bin" -c -f "$WORK_DIR/fixtures/q2.jq" "$WORK_DIR/fixtures/tree.json")"
  printf 'W3_vm_qsort=%s\n' "$("$bin" -c -f "$WORK_DIR/fixtures/q3.jq" "$WORK_DIR/fixtures/nums.json")"
  printf 'W4_update_paths=%s\n' "$("$bin" -c -f "$WORK_DIR/fixtures/q4.jq" "$WORK_DIR/fixtures/orders.json")"
}

ORACLE="$WORK_DIR/oracle.stdout"
node --input-type=module -e "import('$WORK_DIR/purs-out/Main/index.js').then(m => m.main())" > "$ORACLE"

echo "[bench.sh] Verifying exact workload parity across all targets..."
if command -v jq >/dev/null 2>&1; then
  run_native_jq "$(command -v jq)" > "$WORK_DIR/jq.stdout"
  diff -u "$ORACLE" "$WORK_DIR/jq.stdout"
  echo "  [OK] native jq matches purs-jq oracle"
fi
if command -v gojq >/dev/null 2>&1; then
  run_native_jq "$(command -v gojq)" > "$WORK_DIR/gojq.stdout"
  diff -u "$ORACLE" "$WORK_DIR/gojq.stdout"
  echo "  [OK] native gojq matches purs-jq oracle"
fi

bench_cmd() {
  local label="$1"
  shift
  local out_file="$WORK_DIR/${label}.stdout"
  "$@" > "$out_file"
  diff -u "$ORACLE" "$out_file"
  "$PYTHON_BIN" - "$label" "$ITERS" "$@" <<'PY'
import statistics, subprocess, sys, time
label = sys.argv[1]
iters = int(sys.argv[2])
cmd = sys.argv[3:]
times = []
for _ in range(iters):
    t0 = time.perf_counter()
    subprocess.run(cmd, check=True, stdout=subprocess.DEVNULL)
    times.append((time.perf_counter() - t0) * 1000.0)
med = statistics.median(times)
mn = min(times)
mx = max(times)
print(f"  {label:14s} median={med:8.2f} ms  min={mn:8.2f} ms  max={mx:8.2f} ms  (n={iters})")
PY
}

echo "[bench.sh] Running sequential benchmarks ($ITERS iterations each)..."
bench_cmd "purs-js" node --input-type=module -e "import('$WORK_DIR/purs-out/Main/index.js').then(m => m.main())"
bench_cmd "purjs" node "$WORK_DIR/purjs-out/Main/main.bundle.mjs"
bench_cmd "gopurs" "$WORK_DIR/go-bench-bin"
bench_cmd "purust" "$WORK_DIR/rs-bench-bin"
bench_cmd "phpurs" php -d memory_limit=512M -d opcache.enable_cli=1 -d opcache.jit=1254 -d opcache.jit_buffer_size=64M "$WORK_DIR/php-out/Main/main.bundle.php"
bench_cmd "pypurs" "$PYTHON_BIN" "$WORK_DIR/py-out/Main/main.bundle.py"

if command -v jq >/dev/null 2>&1; then
  bench_cmd "native-jq" bash -c "
    printf 'W1_orders_agg=%s\n' \"\$(jq -c -f '$WORK_DIR/fixtures/q1.jq' '$WORK_DIR/fixtures/orders.json')\"
    printf 'W2_tree_walk=%s\n' \"\$(jq -c -f '$WORK_DIR/fixtures/q2.jq' '$WORK_DIR/fixtures/tree.json')\"
    printf 'W3_vm_qsort=%s\n' \"\$(jq -c -f '$WORK_DIR/fixtures/q3.jq' '$WORK_DIR/fixtures/nums.json')\"
    printf 'W4_update_paths=%s\n' \"\$(jq -c -f '$WORK_DIR/fixtures/q4.jq' '$WORK_DIR/fixtures/orders.json')\"
  "
fi
if command -v gojq >/dev/null 2>&1; then
  bench_cmd "native-gojq" bash -c "
    printf 'W1_orders_agg=%s\n' \"\$(gojq -c -f '$WORK_DIR/fixtures/q1.jq' '$WORK_DIR/fixtures/orders.json')\"
    printf 'W2_tree_walk=%s\n' \"\$(gojq -c -f '$WORK_DIR/fixtures/q2.jq' '$WORK_DIR/fixtures/tree.json')\"
    printf 'W3_vm_qsort=%s\n' \"\$(gojq -c -f '$WORK_DIR/fixtures/q3.jq' '$WORK_DIR/fixtures/nums.json')\"
    printf 'W4_update_paths=%s\n' \"\$(gojq -c -f '$WORK_DIR/fixtures/q4.jq' '$WORK_DIR/fixtures/orders.json')\"
  "
fi
