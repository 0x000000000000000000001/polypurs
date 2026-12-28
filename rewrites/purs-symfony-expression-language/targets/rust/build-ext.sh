#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PURUST_BIN="${PURUST_BIN:-$ROOT/../../../../../purust/purust/bin/purust}"

echo "=== 1. Generating Rust workspace via purust ==="
(cd "$ROOT" && "$PURUST_BIN" --spago --main Main --out output)

echo "=== 2. Building linux/arm64 staticlib (rustc -O3 + thin LTO) ==="
# Copy generated output + ext into a temporary staging dir inside core-api-cli-1 (linux/arm64 with rustc 1.96)
STAGE="/tmp/sfpurs-rust-ext-stage"
docker exec core-api-cli-1 rm -rf "$STAGE"
docker exec core-api-cli-1 mkdir -p "$STAGE/output" "$STAGE/ext"
tar -C "$ROOT/output" --exclude target -cf - . | docker exec -i core-api-cli-1 tar -C "$STAGE/output" -xf -
tar -C "$ROOT/ext" --exclude target --exclude '*.so' -cf - . | docker exec -i core-api-cli-1 tar -C "$STAGE/ext" -xf -
docker exec -w "$STAGE/ext" core-api-cli-1 cargo build --release --offline 2>&1 || \
  docker exec -w "$STAGE/ext" core-api-cli-1 cargo build --release

mkdir -p "$ROOT/ext/build"
docker cp "core-api-cli-1:$STAGE/ext/target/release/libsfpurs_el_rust_core.a" "$ROOT/ext/build/libsfpurs_el_rust_core.a"
docker exec core-api-cli-1 rm -rf "$STAGE"

echo "=== 3. Linking PHP 8.6 ZTS shared extension inside sfpurs-frankenphp ==="
docker run --rm -v "$ROOT/ext:/ext" -w /ext sfpurs-frankenphp sh -c '
  gcc -O3 -fPIC -shared -DZTS $(php-config --includes) \
    sfpurs_el_rust.c build/libsfpurs_el_rust_core.a \
    -lpthread -ldl -lm \
    -o build/sfpurs_el_rust.so
  frankenphp php-cli -d extension=/ext/build/sfpurs_el_rust.so -r '\''echo sfpurs_el_rust_ping("frankenphp-rust"), "\n";'\''
'
