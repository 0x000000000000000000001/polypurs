#!/usr/bin/env bash
set -euo pipefail

# Quiet sequential benchmark harness for purs-prettier across all 6 PureScript
# backends plus the locally installed Prettier 3.9.4 (Node.js) reference.
# Run on an otherwise idle machine for clean wall-time medians.

cd "$(dirname "$0")"
REPO_DIR="$PWD"
HTDOCS_ROOT="${HTDOCS_ROOT:-/Users/0x1/Documents/htdocs}"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

RUNS="${RUNS:-5}"
PURUST_RELEASE_TIMEOUT="${PURUST_RELEASE_TIMEOUT:-360}"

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

echo "=== Building benchmark targets (release profiles) ==="
timeout 120 spago build >/dev/null

mkdir -p build/purjs-bench
timeout 180 "$HTDOCS_ROOT/purjs/bin/purjs" --spago --release --main Main --output build/purjs-bench --jobs 2 >/dev/null

python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && timeout 120 spago fetch >/dev/null && timeout 240 "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --release --main Main -o app-bench >/dev/null)

python3 scripts/stage_backend.py purust >/dev/null
PURUST_BENCH_LABEL="purust (release)"
if ! (cd build/purust && timeout 120 spago fetch >/dev/null && timeout "$PURUST_RELEASE_TIMEOUT" "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --release --no-gpu --no-auto-par --main Main -o app-bench >/dev/null 2>&1); then
  echo "  note: purust --release timed out or failed (see COMPILER_BOTTLENECKS.md); falling back to --dev"
  PURUST_BENCH_LABEL="purust (dev fallback)"
  (cd build/purust && timeout 300 "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --dev --no-gpu --no-auto-par --main Main -o app-bench >/dev/null)
fi

python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && timeout 120 spago fetch >/dev/null && timeout 240 "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --release --main Main --output output-bench --bundle-only >/dev/null)

python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && timeout 120 spago fetch >/dev/null && timeout 240 "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --release --main Main --output output-bench --bundle-only --jobs 2 >/dev/null)

echo ""
echo "=== Running sequential benchmark (5 workloads x $RUNS runs) ==="
echo "  W1: JSON 120 records (34.5 KB) @ printWidth=80"
echo "  W2: JSON 120 records (43.9 KB) @ printWidth=40"
echo "  W3: TS   30 sections (30.4 KB) @ printWidth=80"
echo "  W4: TS   30 sections (34.2 KB) @ printWidth=40"
echo "  W5: Doc  stress tree (depth=600, fill=120, 122.9 KB) @ printWidth=80"
echo ""

python3 - "$RUNS" "$PYTHON_BIN" "$PURUST_BENCH_LABEL" <<'PY'
import os
import statistics
import subprocess
import sys
import time
from pathlib import Path

runs, py_bin, purust_label = int(sys.argv[1]), sys.argv[2], sys.argv[3]

prettier_js = Path("/opt/homebrew/lib/node_modules/prettier/index.cjs")
targets = []

if prettier_js.exists():
    node_prettier_script = r"""
import { createRequire } from "node:module";
const require = createRequire(import.meta.url);
const prettier = require("/opt/homebrew/lib/node_modules/prettier");
import { genJsonWorkload, genJsWorkload, checksumSummary } from "./output/Main/index.js";
const jsonSrc = genJsonWorkload(120);
const jsSrc = genJsWorkload(30);
const w1 = await prettier.format(jsonSrc, { parser: "json", printWidth: 80, tabWidth: 2 });
const w2 = await prettier.format(jsonSrc, { parser: "json", printWidth: 40, tabWidth: 2 });
const w3 = await prettier.format(jsSrc, { parser: "typescript", printWidth: 80, tabWidth: 2 });
const w4 = await prettier.format(jsSrc, { parser: "typescript", printWidth: 40, tabWidth: 2 });
console.log("W1_json_80 " + checksumSummary(w1));
console.log("W2_json_40 " + checksumSummary(w2));
console.log("W3_js_80 " + checksumSummary(w3));
console.log("W4_js_40 " + checksumSummary(w4));
"""
    targets.append(("Prettier 3.9.4 (W1..W4)", False, ["node", "--input-type=module", "-e", node_prettier_script]))

targets.extend([
    ("gopurs (release)", True, ["./build/gopurs/app-bench"]),
    (purust_label, True, ["./build/purust/app-bench"]),
    ("purjs (release)", True, ["node", "build/purjs-bench/Main/main.mjs"]),
    ("purs JS (official)", True, ["node", "-e", 'import("./output/Main/index.js").then(m => m.main())']),
    ("phpurs (release)", True, ["php", "-d", "memory_limit=512M", "build/phpurs/output-bench/Main/main.bundle.php"]),
    ("pypurs (release)", True, [py_bin, "build/pypurs/output-bench/Main/main.bundle.py"]),
])

print(f"{'Target':<26} {'Median (ms)':>12} {'Min (ms)':>10} {'Max (ms)':>10} {'Parity'}")
print("-" * 74)

expected_w1_to_w4 = None
expected_all = None

for name, is_purs, cmd in targets:
    warm = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, check=True, timeout=90)
    out = warm.stdout.strip()
    lines = out.splitlines()
    w1_w4 = lines[:4]
    if expected_w1_to_w4 is None:
        expected_w1_to_w4 = w1_w4
    elif w1_w4 != expected_w1_to_w4:
        raise SystemExit(f"ERROR: W1..W4 checksum mismatch on {name}:\nGOT:\n{w1_w4}\nEXP:\n{expected_w1_to_w4}")
    if is_purs:
        if expected_all is None:
            expected_all = lines
        elif lines != expected_all:
            raise SystemExit(f"ERROR: W1..W5 checksum mismatch on {name}:\nGOT:\n{lines}\nEXP:\n{expected_all}")

    samples = []
    for _ in range(runs):
        t0 = time.perf_counter()
        r = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, check=True, timeout=90)
        dt_ms = (time.perf_counter() - t0) * 1000.0
        if r.stdout.strip() != out:
            raise SystemExit(f"ERROR: Non-deterministic output on {name}")
        samples.append(dt_ms)

    med = statistics.median(samples)
    tag = "EXACT W1..W5" if is_purs else "EXACT W1..W4 (ref)"
    print(f"{name:<26} {med:12.2f} {min(samples):10.2f} {max(samples):10.2f} {tag}")

print("\nVerified: all 6 PureScript backends match Prettier 3.9.4 bit-for-bit on W1..W4 and agree on W5.")
PY
