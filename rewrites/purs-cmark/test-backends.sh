#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
HTDOCS="/Users/0x1/Documents/htdocs"
JS_PKGS="$HTDOCS/purjs/.spago/p"

PURS="/opt/homebrew/bin/purs"
PURJS="$HTDOCS/purjs/bin/purjs-native"
GOPURS="$HTDOCS/gopurs/gopurs/bin/gopurs-native"
PURUST="$HTDOCS/purust/purust/bin/purust-native"
PHPURS="$HTDOCS/phpurs/phpurs/bin/phpurs-native"
PYPURS="$HTDOCS/pypurs/pypurs/bin/pypurs-native"

# Pick Python 3.12+ for pypurs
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

PROFILE="matrix"
ONLY=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --release) PROFILE="--release"; shift ;;
    --dev) PROFILE="--dev"; shift ;;
    --release-matrix|--matrix) PROFILE="matrix"; shift ;;
    --only) ONLY="$2"; shift 2 ;;
    *) echo "Unknown flag: $1" >&2; exit 2 ;;
  esac
done

profile_for() {
  local backend="$1"
  if [ "$PROFILE" = "matrix" ]; then
    case "$backend" in
      phpurs) echo "--dev" ;;    # phpurs --release hits STArray.peek fusion bug (see COMPILER_BOTTLENECKS.md)
      *) echo "--release" ;;
    esac
  else
    echo "$PROFILE"
  fi
}

should_run() {
  [ -z "$ONLY" ] || [ "$ONLY" = "$1" ]
}

collect_js_globs() {
  JS_GLOBS=()
  for d in "$JS_PKGS"/*; do
    name=$(basename "$d")
    case "$name" in
      argonaut*|dodo-*|language-*|profunctor-lenses*|free-*|catenable-lists*|debug-*|now-*) continue ;;
    esac
    [ -d "$d/src" ] && JS_GLOBS+=("$d/src/**/*.purs")
  done
}

collect_backend_sources() {
  local backend="$1"
  local bdir="$HTDOCS/$backend"
  BACKEND_SRCS=()
  for d in "$JS_PKGS"/*; do
    name=$(basename "$d")
    case "$name" in
      argonaut*|dodo-*|language-*|profunctor-lenses*|free-*|catenable-lists*|debug-*|now-*) continue ;;
    esac
    pkg="${name%-*}"
    if [ -d "$bdir/$backend-$pkg/src" ]; then
      BACKEND_SRCS+=(--sources "$bdir/$backend-$pkg/src/**/*.purs")
    elif [ -d "$d/src" ]; then
      BACKEND_SRCS+=(--sources "$d/src/**/*.purs")
    fi
  done
  BACKEND_SRCS+=(--sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs")
}

mkdir -p "$ROOT/build/parity"
SAMPLE_MD="$ROOT/build/parity/sample.md"
cat > "$SAMPLE_MD" <<'EOF'
# CommonMark + GFM Parity Check 😀

Paragraph with *emphasis*, **strong**, ~~strikethrough~~, `code span`, and [link](/f&ouml;&ouml; "title").

| Left | Center | Right |
| :--- | :----: | ----: |
| Café ☕ | **€12** | `a\|b` |
| [ẞ] | https://example.com/a(b). | foo@bar.baz |

[ss]: /eszett "German"

- [x] Done item 🚀
  - [ ] Nested task
- [ ] Open item

> Block quote with
> lazy continuation
>
> ```purescript
> main = pure unit
> ```
EOF

ORACLE_PARITY=""
ORACLE_SHA=""
FAILURES=0

check_result() {
  local name="$1"
  local parity_out="$2"
  local render_sha="$3"
  echo "  [$name] parity: $parity_out"
  echo "  [$name] render sha256: $render_sha"
  if [ -z "$ORACLE_PARITY" ]; then
    ORACLE_PARITY="$parity_out"
    ORACLE_SHA="$render_sha"
  else
    if [ "$parity_out" != "$ORACLE_PARITY" ]; then
      echo "  ERROR [$name]: parity mismatch! expected '$ORACLE_PARITY', got '$parity_out'"
      FAILURES=$((FAILURES + 1))
    fi
    if [ "$render_sha" != "$ORACLE_SHA" ]; then
      echo "  ERROR [$name]: render sha256 mismatch! expected '$ORACLE_SHA', got '$render_sha'"
      FAILURES=$((FAILURES + 1))
    fi
  fi
}

export CARGO_BUILD_JOBS=2
export GOMAXPROCS=2
export RAYON_NUM_THREADS=2

echo "=== Cross-Backend Parity Verification (profile: $PROFILE) ==="

if should_run purs; then
  echo "--- 1. Official purs JS (oracle) ---"
  collect_js_globs
  "$PURS" compile --output "$ROOT/build/purs-js" "${JS_GLOBS[@]}" "$ROOT/src/**/*.purs" "$ROOT/test/**/*.purs" >/dev/null
  cat > "$ROOT/build/purs-js/run.mjs" <<'EOF'
import { main } from "./Test.Main/index.js";
main();
EOF
  OUT=$(node "$ROOT/build/purs-js/run.mjs" --parity "$ROOT/spec.json")
  SHA=$(node "$ROOT/build/purs-js/run.mjs" --render "$SAMPLE_MD" --gfm-mode | shasum -a 256 | awk '{print $1}')
  check_result "purs-js" "$OUT" "$SHA"
fi

if should_run purjs; then
  P=$(profile_for purjs)
  echo "--- 2. purjs ($P) ---"
  collect_js_globs
  PURJS_SRCS=()
  for g in "${JS_GLOBS[@]}"; do PURJS_SRCS+=(--sources "$g"); done
  "$PURJS" $P --main Test.Main --output "$ROOT/build/purjs-parity-$P" \
    "${PURJS_SRCS[@]}" --sources "$ROOT/src/**/*.purs" --sources "$ROOT/test/**/*.purs"
  OUT=$(node "$ROOT/build/purjs-parity-$P/Test.Main/main.mjs" --parity "$ROOT/spec.json")
  SHA=$(node "$ROOT/build/purjs-parity-$P/Test.Main/main.mjs" --render "$SAMPLE_MD" --gfm-mode | shasum -a 256 | awk '{print $1}')
  check_result "purjs" "$OUT" "$SHA"
fi

if should_run gopurs; then
  P=$(profile_for gopurs)
  echo "--- 3. gopurs ($P) ---"
  collect_backend_sources gopurs
  "$GOPURS" $P --main Test.Main --output "$ROOT/build/gopurs-$P" \
    -o "$ROOT/build/purs-cmark-go-$P" "${BACKEND_SRCS[@]}"
  OUT=$("$ROOT/build/purs-cmark-go-$P" --parity "$ROOT/spec.json")
  SHA=$("$ROOT/build/purs-cmark-go-$P" --render "$SAMPLE_MD" --gfm-mode | shasum -a 256 | awk '{print $1}')
  check_result "gopurs" "$OUT" "$SHA"
fi

if should_run phpurs; then
  P=$(profile_for phpurs)
  echo "--- 4. phpurs ($P) ---"
  collect_backend_sources phpurs
  "$PHPURS" $P --main Test.Main --output "$ROOT/build/phpurs-$P" "${BACKEND_SRCS[@]}"
  OUT=$(php -d memory_limit=512M "$ROOT/build/phpurs-$P/Test.Main/main.mod.php" --parity "$ROOT/spec.json")
  SHA=$(php -d memory_limit=512M "$ROOT/build/phpurs-$P/Test.Main/main.mod.php" --render "$SAMPLE_MD" --gfm-mode | shasum -a 256 | awk '{print $1}')
  check_result "phpurs" "$OUT" "$SHA"
fi

if should_run pypurs; then
  P=$(profile_for pypurs)
  echo "--- 5. pypurs ($P) ---"
  collect_backend_sources pypurs
  "$PYPURS" $P --main Test.Main --output "$ROOT/build/pypurs-$P" "${BACKEND_SRCS[@]}"
  OUT=$("$PYTHON_BIN" "$ROOT/build/pypurs-$P/Test.Main/main.py" --parity "$ROOT/spec.json")
  SHA=$("$PYTHON_BIN" "$ROOT/build/pypurs-$P/Test.Main/main.py" --render "$SAMPLE_MD" --gfm-mode | shasum -a 256 | awk '{print $1}')
  check_result "pypurs" "$OUT" "$SHA"
fi

if should_run purust; then
  P=$(profile_for purust)
  echo "--- 6. purust ($P) ---"
  collect_backend_sources purust
  "$PURUST" $P --main Test.Main --output "$ROOT/build/purust-$P" \
    -o "$ROOT/build/purs-cmark-rust-$P" "${BACKEND_SRCS[@]}"
  OUT=$("$ROOT/build/purs-cmark-rust-$P" --parity "$ROOT/spec.json")
  SHA=$("$ROOT/build/purs-cmark-rust-$P" --render "$SAMPLE_MD" --gfm-mode | shasum -a 256 | awk '{print $1}')
  check_result "purust" "$OUT" "$SHA"
fi

echo "=== Summary ==="
if [ "$FAILURES" -eq 0 ]; then
  echo "ALL VERIFIED BACKENDS MATCHED EXACTLY!"
else
  echo "FAILED: $FAILURES parity mismatch(es) detected."
  exit 1
fi
