#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

echo "[1/2] Building purs-hadolint (spago build)..."
spago build

echo "[2/2] Running PureScript unit test suite (spago test)..."
spago test

HS_BIN="${POLYPURS_HADOLINT_BIN:-hadolint}"
if [ -x "$HS_BIN" ]; then
  echo "[3/3] Checking 100% diagnostic parity against GHC 9.10.3 -O2 hadolint on fixtures/*.Dockerfile..."
  python3 - "$HS_BIN" << 'PYEOF'
import subprocess, sys
from pathlib import Path

hs_bin = sys.argv[1]
fix = sorted(Path("fixtures").glob("*.Dockerfile"))
total = 0
for f in fix:
    hs = subprocess.run([hs_bin, "--no-color", str(f)], capture_output=True, text=True)
    ps = subprocess.run(
        ["node", "--input-type=module", "-e",
         "import { main } from './output/Main/index.js'; main();",
         "--", "--no-color", str(f)],
        capture_output=True, text=True
    )
    hs_lines = sorted(l for l in hs.stdout.splitlines() if l.strip())
    ps_lines = sorted(l for l in ps.stdout.splitlines() if l.strip())
    if hs_lines != ps_lines:
        print(f"PARITY MISMATCH in {f}:")
        print("  HS:", hs_lines)
        print("  PS:", ps_lines)
        sys.exit(1)
    total += len(hs_lines)
print(f"PARITY_OK: {len(fix)} files, {total} diagnostics match GHC 9.10.3 -O2 hadolint 100% exactly.")
PYEOF
fi
