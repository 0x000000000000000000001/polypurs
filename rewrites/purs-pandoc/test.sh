#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT"

echo "=== 1. spago build (0 warnings / 0 errors) ==="
spago build

echo "=== 2. spago test ==="
spago test

HS_BIN="${POLYPURS_PANDOC_BIN:-pandoc-bench}"
if [[ -x "$HS_BIN" ]]; then
  echo "=== 3. Byte-for-byte HTML5 parity vs upstream Haskell pandoc-3.15 (GHC 9.10.3 -O2) ==="
  count=0
  for f in fixtures/*.md; do
    diff -u <("$HS_BIN" render --no-filters "$f") <(node -e 'import("./output/Main/index.js").then(m => m.main())' -- render --no-filters "$f")
    diff -u <("$HS_BIN" render "$f") <(node -e 'import("./output/Main/index.js").then(m => m.main())' -- render "$f")
    count=$((count + 1))
  done
  echo "OK: $count/$count fixtures 100% byte-identical in both --no-filters and 4-pass filtered modes!"
fi
