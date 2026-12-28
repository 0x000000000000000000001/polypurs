#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

PYTHON312="$(command -v python3.13 || command -v python3.12 || command -v python3)"

echo "=== 1. spago test (477/477 RFC 4180 + rust-csv + streaming + regressions + 250 round-trip fuzz cases) ==="
spago test

echo ""
echo "=== 2. CLI fixture checks & 2.07 MB multi-chunk streaming parity ==="
node -e "import('./output/Main/index.js').then(m => m.main())" selftest
node -e "import('./output/Main/index.js').then(m => m.main())" parse fixtures/rfc4180_complex.csv strict
node -e "import('./output/Main/index.js').then(m => m.main())" stream fixtures/rfc4180_complex.csv 7 strict
node -e "import('./output/Main/index.js').then(m => m.main())" roundtrip fixtures/rfc4180_complex.csv strict
OUT_64K="$(node -e "import('./output/Main/index.js').then(m => m.main())" stream-stress 30000 65536)"
OUT_4K="$(node -e "import('./output/Main/index.js').then(m => m.main())" stream-stress 30000 4096)"
echo "$OUT_64K"
echo "$OUT_4K"
DIG_64K="$(echo "$OUT_64K" | sed -E 's/.*digest=//')"
DIG_4K="$(echo "$OUT_4K" | sed -E 's/.*digest=//')"
if [ "$DIG_64K" != "$DIG_4K" ]; then
  echo "STREAMING DIGEST MISMATCH: 64k=$DIG_64K vs 4k=$DIG_4K" >&2
  exit 1
fi

echo ""
echo "=== 3. 3-way differential oracle vs Python C _csv & Go encoding/csv (172 cases) ==="
"$PYTHON312" test/diff_oracle.py

echo ""
echo "ALL TESTS PASSED (477 core/regression/fuzz + 172 differential/CLI + 2.07 MB streaming)."
