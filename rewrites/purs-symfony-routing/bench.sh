#!/usr/bin/env bash
# Ready-to-run quiet sequential benchmark script comparing purs-symfony-routing
# across all 6 PureScript backends (purust, gopurs, purjs, purs JS, phpurs, pypurs)
# against upstream PHP symfony/routing v8.2.2 (CompiledUrlMatcher + UrlGenerator).
#
# Workload per iteration:
#   - 500-route table compiled once (186 static + 314 dynamic across 12 prefix trees)
#   - 33 match queries (static, dynamic, Unicode, host, scheme, 405, redirect, catch-all)
#   - 5 reverse URL generations (with UTF-8 encoding, query params, host/scheme upgrade)
#   - Exact deterministic checksum verified across all engines!
#
# Run on a quiet machine with no competing CPU loads:
#   ./bench.sh [iterations]
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

ITERS="${1:-200}"
SYMFONY_ROUTING_DIR="${SYMFONY_ROUTING_DIR:-/tmp/symfony-routing}"
PYTHON312="${PYTHON312:-$(command -v python3.13 || command -v python3.12 || command -v python3)}"

echo "=== Ensuring backend artifacts are built (sequential) ==="
if [[ ! -f output/Main/index.js ]]; then
  spago build >/dev/null
fi
if [[ ! -f build/purjs-release/Main/main.mjs ]] \
  || [[ ! -f build/phpurs/output-release/Main/main.bundle.php ]] \
  || [[ ! -f build/pypurs/output-release/Main/main.bundle.py ]] \
  || ([[ ! -x build/gopurs/app-release ]] && [[ ! -x build/gopurs/app-dev ]]) \
  || ([[ ! -x build/purust/app-release ]] && [[ ! -x build/purust/app-dev ]]); then
  ./test-backends.sh --release >/dev/null
fi

GO_BIN="build/gopurs/app-release"
GO_LABEL="purs-symfony-routing (gopurs rel)"
if [[ ! -x "$GO_BIN" ]]; then
  GO_BIN="build/gopurs/app-dev"
  GO_LABEL="purs-symfony-routing (gopurs dev)"
fi

RS_BIN="build/purust/app-release"
RS_LABEL="purs-symfony-routing (purust rel)"
if [[ ! -x "$RS_BIN" ]]; then
  RS_BIN="build/purust/app-dev"
  RS_LABEL="purs-symfony-routing (purust dev)"
fi

EXPECTED_CHECKSUM=""
ENGINES_VERIFIED=0

measure_ms() {
  local label="$1"
  shift
  local start end elapsed_ms out cksum
  start="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  out="$("$@")"
  end="$("$PYTHON312" -c 'import time; print(time.perf_counter_ns())')"
  elapsed_ms="$("$PYTHON312" -c "print(f'{($end - $start)/1e6:.2f}')")"
  printf "  %-36s %10s ms  | %s\n" "$label" "$elapsed_ms" "$out"
  cksum="$(printf '%s\n' "$out" | sed -n 's/.*checksum=\([0-9][0-9]*\).*/\1/p')"
  if [[ -z "$cksum" ]]; then
    echo "ERROR: missing checksum in output for $label: $out" >&2
    exit 1
  fi
  if [[ -z "$EXPECTED_CHECKSUM" ]]; then
    EXPECTED_CHECKSUM="$cksum"
  elif [[ "$cksum" != "$EXPECTED_CHECKSUM" ]]; then
    echo "CHECKSUM MISMATCH for $label: expected=$EXPECTED_CHECKSUM actual=$cksum" >&2
    exit 1
  fi
  ENGINES_VERIFIED=$((ENGINES_VERIFIED + 1))
}

echo ""
echo "=== 500-Route Match + Generate Benchmark ($ITERS iters = $((ITERS * 38)) ops) ==="

if [[ -f "$SYMFONY_ROUTING_DIR/Route.php" ]] && command -v php >/dev/null 2>&1; then
  measure_ms "symfony/routing 8.2 (PHP JIT OFF)" php -d opcache.enable_cli=0 test/bench_symfony.php "$ITERS" "$SYMFONY_ROUTING_DIR"
  measure_ms "symfony/routing 8.2 (PHP JIT ON)" php -d opcache.enable_cli=1 -d opcache.jit=tracing -d opcache.jit_buffer_size=64M test/bench_symfony.php "$ITERS" "$SYMFONY_ROUTING_DIR"
else
  echo "  [skipped upstream PHP symfony/routing: set SYMFONY_ROUTING_DIR=/path/to/symfony/routing]"
fi

measure_ms "$RS_LABEL" "./$RS_BIN" bench "$ITERS"
measure_ms "$GO_LABEL" "./$GO_BIN" bench "$ITERS"
measure_ms "purs-symfony-routing (purjs rel)" node build/purjs-release/Main/main.mjs bench "$ITERS"
measure_ms "purs-symfony-routing (purs JS)" node -e 'import("./output/Main/index.js").then(m => m.main())' bench "$ITERS"
measure_ms "purs-symfony-routing (phpurs rel)" php -d memory_limit=512M build/phpurs/output-release/Main/main.bundle.php bench "$ITERS"
measure_ms "purs-symfony-routing (pypurs rel)" "$PYTHON312" build/pypurs/output-release/Main/main.bundle.py bench "$ITERS"

echo ""
echo "=== Cross-engine checksum verified: $ENGINES_VERIFIED engines matched checksum=$EXPECTED_CHECKSUM ==="
