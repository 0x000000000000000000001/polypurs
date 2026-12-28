# `purs-toml`: Pure Zero-FFI PureScript TOML v1.0.0 Parser & Encoder

A complete, zero-FFI PureScript 0.15 rewrite of TOML v1.0.0 parsing and encoding (targeting `pelletier/go-toml` in the `polypurs` rewrite roadmap), verified against the official `toml-lang/toml-test` v1.0.0 conformance suite (925 checks) across 6 PureScript compilation backends.

## Features (Full TOML v1.0.0 Specification)

- **Strict UTF-8 byte validation (`Toml.Utf8`)**: pure PureScript RFC 3629 UTF-8 decoder rejecting overlong sequences, UTF-16 surrogates, out-of-range code points, truncated sequences, and UTF-16 BOMs.
- **Exact signed 64-bit integers (`Toml.Int64`)**: pure zero-FFI 4x16-bit limb `Int64` covering the exact signed range `[-9223372036854775808, 9223372036854775807]` with decimal, hex (`0x`), octal (`0o`), and binary (`0b`) parsing, underscore validation, and overflow rejection across 32-bit and 64-bit host runtimes.
- **Exact IEEE-754 floats**: decimal, fractional, scientific notation, underscores, `inf`, `+inf`, `-inf`, `nan`, `+nan`, `-nan`, and sign-preserving `-0.0` detection without division by zero.
- **All four TOML string forms**: basic, multiline basic (immediate newline trimming, line-ending backslash trimming, 1 to 5 quote handling), literal, and multiline literal strings, with full Unicode escapes (`\uXXXX`, `\UXXXXXXXX`) and strict control-character / bare-CR rejection.
- **RFC 3339 date/time types**: offset date-time, local date-time, local date, and local time with Gregorian leap-year validation and sub-nanosecond truncation (never rounding).
- **Full key & table semantics**: bare/quoted/dotted keys, standard tables (`[a.b]`), arrays of tables (`[[a.b]]`), frozen inline tables (`{ ... }` with TOML 1.0 single-line and no-trailing-comma enforcement), super-table reopening, and strict duplicate/redefinition rejection.
- **Canonical encoder (`Toml.Encoder`)** and **`toml-test` tagged JSON adapter (`Toml.Json`)**: both implemented in pure zero-FFI PureScript.
- **Stack-safe & DoS-hardened execution**: all linear byte/character/key/statement loops use `ST.while` and `tailRec` for O(1) call-stack depth across JS, Go, Rust, PHP, and Python, paired with a unified 256-level nesting depth guard across arrays, inline tables, dotted keys, standard/array table headers, combined paths, and tagged JSON.

## Repository Layout

```
src/
  Toml.purs            Public facade
  Toml/Int64.purs      Pure 64-bit signed integer (4x16-bit limbs)
  Toml/Utf8.purs       Strict RFC 3629 UTF-8 validator & code point converter
  Toml/Value.purs      AST types, RFC 3339 & float formatters
  Toml/Parser.purs     TOML v1.0.0 parser & table provenance tracker
  Toml/Encoder.purs    Canonical TOML v1.0.0 encoder
  Toml/Json.purs       Pure tagged JSON encoder/decoder for toml-test
  Main.purs            CLI (decode, encode, roundtrip, batch-decode, batch-encode, bench)
test/
  Test/Main.purs       94 unit, edge-case, mutation-regression, DoS-nesting, UTF-8, Int64, IEEE-754, round-trip & stress tests
  run_toml_test.py     Single-process official toml-test v1.0.0 verifier (with Python 3.11+ tomllib independent encoder check)
  toml-test/           Pinned official toml-lang/toml-test v1.0.0 corpus (717 files, 925 checks)
  fixtures/            Deterministic 37.7 KB multi-type benchmark fixture
bench/
  go-toml-ref/         Upstream pelletier/go-toml/v2 reference harness
scripts/
  stage_backend.py     Per-backend Spago staging helper
test.sh                Build & verify official purs JS (unit + 925 toml-test checks)
test-backends.sh       Cross-backend build & SHA-256 parity suite across all 6 backends
bench.sh               Quiet sequential benchmark comparing all backends vs pelletier/go-toml/v2
COMPILER_BOTTLENECKS.md Empirical compiler bugs, TCO findings & codegen analysis
SUMMARY.md             Conformance scoreboard, backend matrix, LOC comparison & commit log
```

## Quick Start

```bash
# Run official purs JS unit suite + 925 toml-test v1.0.0 checks
./test.sh

# Run cross-backend compilation & deterministic SHA-256 parity across all 6 backends
./test-backends.sh

# Run quiet sequential benchmark vs pelletier/go-toml/v2 (run on an idle machine)
./bench.sh
```
