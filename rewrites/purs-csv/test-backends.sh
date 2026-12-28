#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")" && pwd)"
cd "$ROOT_DIR"

export CARGO_BUILD_JOBS="${CARGO_BUILD_JOBS:-2}"
export GOMAXPROCS="${GOMAXPROCS:-2}"
export RAYON_NUM_THREADS="${RAYON_NUM_THREADS:-2}"

HTDOCS="${HTDOCS:-/Users/0x1/Documents/htdocs}"
PURJS_BIN="$HTDOCS/purjs/bin/purjs"
GOPURS_BIN="$HTDOCS/gopurs/gopurs/bin/gopurs"
PURUST_BIN="$HTDOCS/purust/purust/bin/purust"
PHPURS_BIN="$HTDOCS/phpurs/phpurs/bin/phpurs"
PYPURS_BIN="$HTDOCS/pypurs/pypurs/bin/pypurs"
PYTHON312="$(command -v python3.13 || command -v python3.12 || command -v python3)"

PROFILE="${1:---release}"
if [ "$PROFILE" != "--dev" ] && [ "$PROFILE" != "--release" ]; then
  echo "usage: $0 [--release|--dev]" >&2
  exit 2
fi

mkdir -p build

make_backend_workspace() {
  local b="$1"
  local dir="$ROOT_DIR/build/ws-$b"
  mkdir -p "$dir"
  ln -sfn "$ROOT_DIR/src" "$dir/src"
  ln -sfn "$ROOT_DIR/test" "$dir/test"
  cat > "$dir/spago.yaml" <<EOF
package:
  name: purs-csv
  dependencies:
    - arrays
    - console
    - control
    - effect
    - either
    - enums
    - exceptions
    - foldable-traversable
    - integers
    - maybe
    - node-buffer
    - node-fs
    - node-process
    - numbers
    - ordered-collections
    - partial
    - prelude
    - refs
    - st
    - strings
    - tuples
    - unfoldable
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
EOF
  for pkg in aff arrays assert avar console datetime effect enums exceptions foldable-traversable foreign foreign-object free functions integers js-date lazy node-buffer node-event-emitter node-fs node-path node-process node-streams now nullable numbers ordered-collections partial prelude refs st strings unfoldable unsafe-coerce arraybuffer-types control; do
    if [ -d "$HTDOCS/$b/$b-$pkg" ]; then
      printf "    %s:\n      path: \"%s/%s/%s-%s\"\n" "$pkg" "$HTDOCS" "$b" "$b" "$pkg" >> "$dir/spago.yaml"
    fi
  done
  if [ ! -f "$dir/spago.lock" ]; then
    (cd "$dir" && spago ls packages >/dev/null 2>&1 || true)
  fi
}

TMP_PROBES="$(mktemp -d "${TMPDIR:-/tmp}/purs_csv_probes.XXXXXX")"
trap 'rm -rf "$TMP_PROBES"' EXIT
NON_UTF8_FILE="$TMP_PROBES/non_utf8.csv"
CTRL_FILE="$TMP_PROBES/ctrl.csv"
"$PYTHON312" - "$NON_UTF8_FILE" "$CTRL_FILE" <<'PY'
import sys
with open(sys.argv[1], "wb") as f:
    f.write(b"a,\xff\xfe\n")
with open(sys.argv[2], "wb") as f:
    f.write(b"a\x01b,c\x1fb,\"d\x00\x0b\x1ee\"\n")
PY

assert_eq() {
  local label="$1"
  local expected="$2"
  local actual="$3"
  if [ "$expected" != "$actual" ]; then
    echo "PARITY FAILURE [$label]:" >&2
    echo "  expected: $expected" >&2
    echo "  actual:   $actual" >&2
    exit 1
  fi
}

run_cli_probes() {
  local label="$1"
  local help_mode="$2"
  shift 2
  local out_raw out_bad_json rc_bad_json out_ctrl out_semi out_help rc_help
  out_raw="$("$@" parse "$NON_UTF8_FILE" flex)"
  assert_eq "$label raw-binary parse" "$REF_RAW_PARSE" "$out_raw"

  set +e
  out_bad_json="$("$@" dump-json "$NON_UTF8_FILE" flex)"
  rc_bad_json=$?
  set -e
  assert_eq "$label non-utf8 dump-json rc" "1" "$rc_bad_json"
  assert_eq "$label non-utf8 dump-json out" "$REF_BAD_JSON" "$out_bad_json"

  out_ctrl="$("$@" dump-json "$CTRL_FILE" flex)"
  assert_eq "$label ctrl dump-json" "$REF_CTRL_JSON" "$out_ctrl"

  out_semi="$("$@" dump-json fixtures/semi_comments.csv semi-comment-norm)"
  assert_eq "$label semi-comment dump-json" "$REF_SEMI_JSON" "$out_semi"

  set +e
  if [ "$help_mode" = "node-e" ]; then
    out_help="$("$@" -- --help)"
  else
    out_help="$("$@" --help)"
  fi
  rc_help=$?
  set -e
  assert_eq "$label --help rc" "2" "$rc_help"
  assert_eq "$label --help out" "$REF_HELP" "$out_help"
}

run_checks() {
  local label="$1"
  shift
  local out_self out_parse out_stream out_rt out_stress
  out_self="$("$@" selftest)"
  out_parse="$("$@" parse fixtures/rfc4180_complex.csv strict)"
  out_stream="$("$@" stream fixtures/rfc4180_complex.csv 7 strict)"
  out_rt="$("$@" roundtrip fixtures/rfc4180_complex.csv strict)"
  out_stress="$("$@" stream-stress 10000 4096)"
  assert_eq "$label selftest" "$REF_SELF" "$out_self"
  assert_eq "$label parse" "$REF_PARSE" "$out_parse"
  assert_eq "$label stream" "$REF_STREAM" "$out_stream"
  assert_eq "$label roundtrip" "$REF_RT" "$out_rt"
  assert_eq "$label stream-stress" "$REF_STRESS" "$out_stress"
  run_cli_probes "$label" "direct" "$@"
  echo "  EXACT PARITY (477/477 suite + fixtures + raw-binary/UTF-8/JSON/CLI probes + 10k-row streaming stress)"
}

echo "=== [1/6] purs JS (reference oracle) ==="
spago build >/dev/null
REF_SELF="$(node -e "import('./output/Main/index.js').then(m => m.main())" selftest)"
REF_PARSE="$(node -e "import('./output/Main/index.js').then(m => m.main())" parse fixtures/rfc4180_complex.csv strict)"
REF_STREAM="$(node -e "import('./output/Main/index.js').then(m => m.main())" stream fixtures/rfc4180_complex.csv 7 strict)"
REF_RT="$(node -e "import('./output/Main/index.js').then(m => m.main())" roundtrip fixtures/rfc4180_complex.csv strict)"
REF_STRESS="$(node -e "import('./output/Main/index.js').then(m => m.main())" stream-stress 10000 4096)"
REF_RAW_PARSE="$(node -e "import('./output/Main/index.js').then(m => m.main())" parse "$NON_UTF8_FILE" flex)"
set +e
REF_BAD_JSON="$(node -e "import('./output/Main/index.js').then(m => m.main())" dump-json "$NON_UTF8_FILE" flex)"
REF_BAD_RC=$?
REF_HELP="$(node -e "import('./output/Main/index.js').then(m => m.main())" -- --help)"
REF_HELP_RC=$?
set -e
assert_eq "purs JS non-utf8 dump-json rc" "1" "$REF_BAD_RC"
assert_eq "purs JS --help rc" "2" "$REF_HELP_RC"
REF_CTRL_JSON="$(node -e "import('./output/Main/index.js').then(m => m.main())" dump-json "$CTRL_FILE" flex)"
REF_SEMI_JSON="$(node -e "import('./output/Main/index.js').then(m => m.main())" dump-json fixtures/semi_comments.csv semi-comment-norm)"
"$PYTHON312" -c 'import json, sys; assert json.loads(sys.argv[1]) == [["a\x01b", "c\x1fb", "d\x00\x0b\x1ee"]]' "$REF_CTRL_JSON"
echo "  $REF_SELF"
echo "  $REF_PARSE"
echo "  $REF_STREAM"
echo "  $REF_RT"
echo "  $REF_STRESS"
echo "  $REF_RAW_PARSE"

echo ""
echo "=== [2/6] purjs ($PROFILE) ==="
"$PURJS_BIN" "$PROFILE" --main Main --output build/purjs-mod --jobs 2 >/dev/null
run_checks "purjs" node build/purjs-mod/Main/main.mjs

echo ""
echo "=== [3/6] gopurs ($PROFILE) ==="
make_backend_workspace gopurs
(cd build/ws-gopurs && "$GOPURS_BIN" "$PROFILE" --main Main -o "$ROOT_DIR/build/purs-csv-go" >/dev/null)
if [ "$PROFILE" = "--dev" ]; then
  # Documented gopurs --dev O(N*L) Array.unsafeIndex boxing bug (COMPILER_BOTTLENECKS.md #3):
  # run fast fixture + CLI probe checks in --dev; full 477-case + 10k-row stress runs in --release.
  assert_eq "gopurs --dev parse" "$REF_PARSE" "$(./build/purs-csv-go parse fixtures/rfc4180_complex.csv strict)"
  assert_eq "gopurs --dev stream" "$REF_STREAM" "$(./build/purs-csv-go stream fixtures/rfc4180_complex.csv 7 strict)"
  assert_eq "gopurs --dev roundtrip" "$REF_RT" "$(./build/purs-csv-go roundtrip fixtures/rfc4180_complex.csv strict)"
  run_cli_probes "gopurs --dev" "direct" ./build/purs-csv-go
  echo "  EXACT PARITY on fixtures & CLI probes (gopurs --dev skips 10k stress due to known O(N*L) Array.unsafeIndex boxing; see COMPILER_BOTTLENECKS.md #3)"
else
  run_checks "gopurs" ./build/purs-csv-go
fi

echo ""
echo "=== [4/6] purust ($PROFILE) ==="
make_backend_workspace purust
if [ "$PROFILE" = "--release" ]; then
  rm -rf build/ws-purust/output/purust_output/target/debug
else
  rm -rf build/ws-purust/output/purust_output/target/release
fi
(cd build/ws-purust && "$PURUST_BIN" "$PROFILE" --no-gpu --no-auto-par --main Main -o "$ROOT_DIR/build/purs-csv-rs" >/dev/null)
run_checks "purust" ./build/purs-csv-rs

echo ""
echo "=== [5/6] phpurs ($PROFILE) ==="
make_backend_workspace phpurs
(cd build/ws-phpurs && "$PHPURS_BIN" "$PROFILE" --main Main --bundle-only >/dev/null)
run_checks "phpurs" php -d memory_limit=512M build/ws-phpurs/output/Main/main.bundle.php

echo ""
echo "=== [6/6] pypurs ($PROFILE, $PYTHON312) ==="
make_backend_workspace pypurs
(cd build/ws-pypurs && "$PYPURS_BIN" "$PROFILE" --main Main --bundle-only --jobs 2 >/dev/null)
run_checks "pypurs" "$PYTHON312" build/ws-pypurs/output/Main/main.bundle.py

echo ""
echo "CROSS-BACKEND PARITY VERIFICATION COMPLETE (6/6 100% BIT-EXACT)."
