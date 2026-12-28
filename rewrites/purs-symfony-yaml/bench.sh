#!/usr/bin/env bash
set -euo pipefail

# Quiet sequential benchmark script for purs-symfony-yaml across all 6 PureScript
# backends plus locally installed reference YAML parsers (Ruby Psych/LibYAML and yamljs).
# Run this on an otherwise idle machine (not under concurrent multi-agent load)
# for clean wall-time medians.

cd "$(dirname "$0")"
REPO_DIR="$PWD"
HTDOCS_ROOT="${HTDOCS_ROOT:-/Users/0x1/Documents/htdocs}"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"
export GOPURS_PBO_JOBS="${GOPURS_PBO_JOBS:-2}"
export GOPURS_PREPARE_JOBS="${GOPURS_PREPARE_JOBS:-2}"

FIXTURE="${FIXTURE:-$REPO_DIR/test/fixtures/bench-large.yaml}"
ITERS="${ITERS:-20}"
RUNS="${RUNS:-5}"
PYTHON312="${PYTHON312:-$(command -v python3.12 || command -v python3.13 || command -v python3)}"

echo "=== Building benchmark targets (release profiles) ==="
spago build >/dev/null

mkdir -p build/purjs-bench
"$HTDOCS_ROOT/purjs/bin/purjs" --spago --release --main Main --output build/purjs-bench --jobs 2 >/dev/null

python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && spago fetch >/dev/null && "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --release --main Main -o app-bench >/dev/null)

python3 scripts/stage_backend.py purust >/dev/null
PURUST_BENCH_LABEL="purust (release)"
if ! (cd build/purust && spago fetch >/dev/null && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --release --no-gpu --no-auto-par --main Main -o app-bench >/dev/null 2>&1); then
  echo "  note: purust --release hit known __into E0425 bug (see COMPILER_BOTTLENECKS.md §1.4); falling back to --dev"
  PURUST_BENCH_LABEL="purust (dev fallback)"
  (cd build/purust && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --dev --no-gpu --no-auto-par --main Main -o app-bench >/dev/null)
fi

python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && spago fetch >/dev/null && "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --release --main Main --bundle-only >/dev/null)

python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && spago fetch >/dev/null && "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --release --main Main --bundle-only --jobs 2 >/dev/null)

echo ""
echo "=== Running sequential benchmark: $FIXTURE ($ITERS parse+dump iters x $RUNS runs) ==="

python3 - "$FIXTURE" "$ITERS" "$RUNS" "$PYTHON312" "$PURUST_BENCH_LABEL" <<'PY'
import shutil
import statistics
import subprocess
import sys
import time
from pathlib import Path

fixture, iters, runs, py312, purust_label = sys.argv[1], sys.argv[2], int(sys.argv[3]), sys.argv[4], sys.argv[5]

targets = []

# External native/reference YAML implementations (if installed locally)
if shutil.which("ruby"):
    ruby_script = (
        "require 'yaml'; require 'date'; "
        # LibYAML 0.2.1 bundled with macOS Ruby 2.6 only accepts YAML 1.1 headers
        "src = File.read(ARGV[0]).gsub(/^%YAML 1\\.2\\r?\\n/, ''); n = ARGV[1].to_i; acc = 0; "
        "n.times { docs = YAML.load_stream(src); dumped = YAML.dump_stream(*docs); "
        "acc = (acc * 31 + dumped.bytesize) % 10000007 }; "
        "puts \"checksum=#{acc}\""
    )
    targets.append(("Ruby Psych (LibYAML C)", False, ["ruby", "-e", ruby_script, fixture, iters]))

yamljs_dir = Path("/opt/homebrew/lib/node_modules/yamljs")
if yamljs_dir.is_dir() and shutil.which("node"):
    node_script = (
        "const fs = require('fs'); const Y = require('/opt/homebrew/lib/node_modules/yamljs'); "
        "const src = fs.readFileSync(process.argv[1], 'utf8').split(/^\\.\\.\\.$/m)[0]; "
        "const n = parseInt(process.argv[2], 10); let acc = 0; "
        "for (let i = 0; i < n; i++) { const v = Y.parse(src); const d = Y.stringify(v, 4, 2); "
        "acc = (acc * 31 + d.length) % 10000007; } "
        "console.log('checksum=' + acc);"
    )
    targets.append(("yamljs (Node, doc1 only)", False, ["node", "-e", node_script, fixture, iters]))

targets.extend([
    ("gopurs (release)", True, ["./build/gopurs/app-bench", "bench", fixture, iters]),
    (purust_label, True, ["./build/purust/app-bench", "bench", fixture, iters]),
    ("purjs (release)", True, ["node", "build/purjs-bench/Main/main.mjs", "bench", fixture, iters]),
    ("purs JS (official)", True, ["node", "-e", 'import("./output/Main/index.js").then(m => m.main())', "--", "bench", fixture, iters]),
    ("phpurs (PHP -d prec=-1)", True, ["php", "-d", "precision=-1", "build/phpurs/output/Main/main.bundle.php", "bench", fixture, iters]),
    ("pypurs (Python 3.12)", True, [py312, "build/pypurs/output/Main/main.bundle.py", "bench", fixture, iters]),
])

def parse_checksum(name: str, output: str) -> int:
    if not output.startswith("checksum="):
        raise SystemExit(f"ERROR: malformed bench output on {name}: {output!r}")
    try:
        val = int(output.split("=", 1)[1])
    except ValueError as exc:
        raise SystemExit(f"ERROR: non-integer checksum on {name}: {output!r}") from exc
    if val <= 0:
        raise SystemExit(f"ERROR: parse failure or invalid checksum on {name}: {output!r}")
    return val

print(f"{'Target':<28} {'Median (ms)':>12} {'Min (ms)':>10} {'Max (ms)':>10} {'Output'}")
print("-" * 80)
expected_purs_checksum = None
for name, is_purs, cmd in targets:
    w = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, check=True)
    out = w.stdout.strip()
    ck = parse_checksum(name, out)
    if is_purs:
        if expected_purs_checksum is None:
            expected_purs_checksum = ck
        elif ck != expected_purs_checksum:
            raise SystemExit(
                f"ERROR: PureScript checksum mismatch on {name}: got {ck}, expected {expected_purs_checksum}"
            )
    samples = []
    for _ in range(runs):
        t0 = time.perf_counter()
        r = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, check=True)
        dt_ms = (time.perf_counter() - t0) * 1000.0
        if r.stdout.strip() != out:
            raise SystemExit(f"ERROR: Non-deterministic checksum on {name}: {r.stdout.strip()!r} != {out!r}")
        samples.append(dt_ms)
    med = statistics.median(samples)
    print(f"{name:<28} {med:12.2f} {min(samples):10.2f} {max(samples):10.2f} {out}")

print(f"\nVerified: all 6 PureScript backends agree on checksum={expected_purs_checksum}")
PY
