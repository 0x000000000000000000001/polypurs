#!/usr/bin/env bash
set -euo pipefail

# Quiet sequential benchmark script for purs-toml vs upstream pelletier/go-toml/v2.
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

FIXTURE="${FIXTURE:-$REPO_DIR/test/fixtures/bench-large.toml}"
ITERS="${ITERS:-50}"
RUNS="${RUNS:-5}"
PYTHON312="${PYTHON312:-$(command -v python3.12 || command -v python3.13 || command -v python3)}"

echo "=== Building benchmark targets (release profiles) ==="
spago build >/dev/null

mkdir -p build/purjs
"$HTDOCS_ROOT/purjs/bin/purjs" --spago --spago-test --main Main --output build/purjs --release >/dev/null

python3 scripts/stage_backend.py gopurs >/dev/null
(cd build/gopurs && spago fetch >/dev/null && "$HTDOCS_ROOT/gopurs/gopurs/bin/gopurs" --spago --release --main Main -o app-bench >/dev/null)

python3 scripts/stage_backend.py purust >/dev/null
(cd build/purust && spago fetch >/dev/null && "$HTDOCS_ROOT/purust/purust/bin/purust" --spago --release --no-gpu --no-auto-par --main Main -o app-bench >/dev/null)

python3 scripts/stage_backend.py phpurs >/dev/null
(cd build/phpurs && spago fetch >/dev/null && "$HTDOCS_ROOT/phpurs/phpurs/bin/phpurs" --spago --release --main Main --bundle-only >/dev/null)

python3 scripts/stage_backend.py pypurs >/dev/null
(cd build/pypurs && spago fetch >/dev/null && "$HTDOCS_ROOT/pypurs/pypurs/bin/pypurs" --spago --release --main Main --bundle-only >/dev/null)

mkdir -p build/go-toml-ref
if command -v go >/dev/null 2>&1; then
  (cd bench/go-toml-ref && go build -o "$REPO_DIR/build/go-toml-ref/go-toml-ref" .)
fi

echo ""
echo "=== Running sequential benchmark: $FIXTURE ($ITERS parse+encode iters x $RUNS runs) ==="

python3 - "$FIXTURE" "$ITERS" "$RUNS" "$PYTHON312" <<'PY'
import statistics
import subprocess
import sys
import time
from pathlib import Path

fixture, iters, runs, py312 = sys.argv[1], sys.argv[2], int(sys.argv[3]), sys.argv[4]
targets = []
if Path("build/go-toml-ref/go-toml-ref").is_file():
    targets.append(("go-toml/v2 (Go ref)", False, ["./build/go-toml-ref/go-toml-ref", "bench", fixture, iters]))
targets.extend([
    ("gopurs (release)", True, ["./build/gopurs/app-bench", "bench", fixture, iters]),
    ("purust (release)", True, ["./build/purust/app-bench", "bench", fixture, iters]),
    ("purjs (release)", True, ["node", "build/purjs/Main/main.mjs", "bench", fixture, iters]),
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

print(f"{'Target':<26} {'Median (ms)':>12} {'Min (ms)':>10} {'Max (ms)':>10} {'Output'}")
print("-" * 78)
expected_purs_checksum = None
for name, is_purs, cmd in targets:
    # 1 warmup run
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
    print(f"{name:<26} {med:12.2f} {min(samples):10.2f} {max(samples):10.2f} {out}")

print(f"\nVerified: all PureScript backends agree on checksum={expected_purs_checksum}")
PY
