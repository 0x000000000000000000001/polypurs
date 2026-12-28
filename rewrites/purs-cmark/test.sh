#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
JS_PKGS="/Users/0x1/Documents/htdocs/purjs/.spago/p"
PURJS="/Users/0x1/Documents/htdocs/purjs/bin/purjs-native"

SRCS=()
for d in "$JS_PKGS"/*; do
  name=$(basename "$d")
  case "$name" in
    argonaut*|dodo-*|language-*|profunctor-lenses*|free-*|catenable-lists*|debug-*|now-*) continue ;;
  esac
  [ -d "$d/src" ] && SRCS+=(--sources "$d/src/**/*.purs")
done

CARGO_BUILD_JOBS=2 GOMAXPROCS=2 RAYON_NUM_THREADS=2 \
  "$PURJS" --dev --main Test.Main --output "$ROOT/build/purjs" \
  "${SRCS[@]}" \
  --sources "$ROOT/src/**/*.purs" \
  --sources "$ROOT/test/**/*.purs"

if [ "$#" -gt 0 ]; then
  exec node "$ROOT/build/purjs/Test.Main/main.mjs" "$@"
fi

echo "=== Running CommonMark 0.31.2 Spec (652 tests) ==="
node "$ROOT/build/purjs/Test.Main/main.mjs" --spec "$ROOT/spec.json" --verbose --limit 25
echo "=== Running GFM Extension Suite ==="
node "$ROOT/build/purjs/Test.Main/main.mjs"
