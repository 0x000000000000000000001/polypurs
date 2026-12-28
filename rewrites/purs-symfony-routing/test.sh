#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

SYMFONY_ROUTING_DIR="${SYMFONY_ROUTING_DIR:-/tmp/symfony-routing}"

echo "=== Building purs-symfony-routing with official purs (spago) ==="
spago build

echo "=== Running PureScript conformance & edge-case suite (363 tests) ==="
spago test

echo "=== Running CLI selftest, stats, parity dump, and bench smoke test ==="
mkdir -p build/parity
node -e 'import("./output/Main/index.js").then(m => m.main())' selftest
node -e 'import("./output/Main/index.js").then(m => m.main())' stats
node -e 'import("./output/Main/index.js").then(m => m.main())' parity > build/parity/purs.parity.out
node -e 'import("./output/Main/index.js").then(m => m.main())' bench 10

if [[ -f "$SYMFONY_ROUTING_DIR/Route.php" ]] && command -v php >/dev/null 2>&1; then
  echo "=== Verifying live differential oracle against upstream symfony/routing ($SYMFONY_ROUTING_DIR) ==="
  php test/verify_symfony_oracle.php build/parity/purs.parity.out "$SYMFONY_ROUTING_DIR"
else
  echo "=== Skipping live PHP symfony/routing oracle (not present at $SYMFONY_ROUTING_DIR) ==="
fi
