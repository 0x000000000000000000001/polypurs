#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

PYTHON312="${PYTHON312:-$(command -v python3.12 || command -v python3.13 || command -v python3)}"

echo "=== Building purs-toml with official purs (spago) ==="
spago build

echo "=== Running PureScript unit & edge-case suite ==="
spago test

echo "=== Running official toml-test v1.0.0 corpus (925 checks: 208 valid + 509 invalid + 208 encoder) ==="
"$PYTHON312" test/run_toml_test.py -- node -e 'import("./output/Main/index.js").then(m => m.main())' --

if [[ -x "/tmp/toml-test-bin" ]]; then
  echo "=== Running upstream Go toml-test binary directly ==="
  tmp_dec="$(mktemp)"
  tmp_enc="$(mktemp)"
  trap 'rm -f "$tmp_dec" "$tmp_enc"' EXIT
  cat << 'EOF' > "$tmp_dec"
#!/usr/bin/env bash
t=$(mktemp)
cat > "$t"
node -e 'import("./output/Main/index.js").then(m => m.main())' -- decode "$t"
rc=$?
rm -f "$t"
exit $rc
EOF
  cat << 'EOF' > "$tmp_enc"
#!/usr/bin/env bash
t=$(mktemp)
cat > "$t"
node -e 'import("./output/Main/index.js").then(m => m.main())' -- encode "$t"
rc=$?
rm -f "$t"
exit $rc
EOF
  chmod +x "$tmp_dec" "$tmp_enc"
  /tmp/toml-test-bin test -toml=1.0 -decoder="$tmp_dec" -encoder="$tmp_enc"
fi
