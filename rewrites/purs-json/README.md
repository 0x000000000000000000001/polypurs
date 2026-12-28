# purs-json

High-speed, zero-FFI PureScript 0.15 strict RFC 8259 JSON parser, simdjson-style structural tape/SAX indexer, and canonical serializer targeting `serde-rs/json` and `simdjson`.

## Features

- **100% pure PureScript core** (`src/Json/*.purs`, zero manual FFI, minimal standard core dependencies).
- **Strict RFC 8259 UTF-8 byte parser** (`Json.BytesParser.parseBytes`):
  - Full RFC 3629 UTF-8 validation (rejects overlong sequences, UTF-8 encoded surrogates, lone continuation bytes, truncated sequences, values > `U+10FFFF`, and BOMs).
  - Strict `\uXXXX` + UTF-16 surrogate pair combining and lone-surrogate rejection.
  - Strict control-character rejection (`0x00..0x1F` unescaped forbidden; `0x7F` DEL allowed).
  - Strict RFC 8259 numbers (no leading zeros, no leading `+`, no trailing dot, no incomplete exponents, exact IEEE-754 binary64 parsing via Clinger fast path for `<= 15` significant digits and `-22 <= exp <= 22` + exact fallback, `-0.0` sign preservation, lossless 64-bit / arbitrary-precision integers via `JBigInt`).
  - Iterative heap container stack (zero native call-stack recursion; configurable `maxDepth`, default `512`).
- **String parsers** (`Json.Parser.parse` guaranteed `O(N)` via single-pass `CodePoints.toCodePointArray`, plus `Json.Parser.parseStringDirect` using direct `CodeUnits.charAt` + `CodeUnits.slice`).
- **simdjson-style Structural Tape & SAX Indexer** (`Json.Tape`):
  - Stage-1 structural byte offset scanner (`scanStructuralIndex`).
  - Stage-2 flat jump-linked tape (`indexBytes`) with zero-copy string/bigint spans, `O(1)` container skipping (`skipTapeValue`), streaming SAX fold (`foldSax`), and iterative DOM reconstruction (`tapeToJson`).
- **Canonical & Pretty Serializer** (`Json.Serializer`):
  - Iterative `STArray` linear builder (`stringify`, `stringifyPretty`, `stringifyWith`).
  - Fast escape-free string path, lone UTF-16 surrogate sanitization (`U+FFFD`), exact `-0.0` preservation option, ES/V8 canonical float normalization across all 6 backends, optional alphabetical key sorting (`sortKeys`), and `JSON.stringify`-compatible mode (`jsCompatFormatOptions`).

## Quick Start

```bash
# Run full conformance suite (441 unit/adversarial tests + 318 JSONTestSuite + 22 test_transform + 3 corpora + 500-case differential fuzzer)
./test.sh

# Cross-compile and verify parity across purs JS, purjs, gopurs, purust, pypurs, and phpurs
./test-backends.sh --release

# Run quiet sequential benchmark (fair bench-dom vs serde_json/Node/Python + Stage-2 bench-tape)
./bench.sh 10
```

## Documentation

- [SUMMARY.md](SUMMARY.md): Conformance counts, cross-backend parity matrix, LOC comparison vs upstream `serde_json`, and commit history.
- [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md): Concrete empirical compiler bugs, stdlib gaps, and generated-code analysis across all 6 backends.
