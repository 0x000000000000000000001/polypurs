#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

echo "[1/2] spago build (0 warnings / 0 errors)..."
spago build --strict

echo "[2/2] Running pure zero-FFI unit & parity tests..."
spago test
