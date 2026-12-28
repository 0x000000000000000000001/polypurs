# Summary: `purs-json` (Strict RFC 8259 JSON Parser, Structural Tape & Serializer)

Zero-FFI PureScript 0.15 rewrite targeting `serde-rs/json` and `simdjson` for the `polypurs` Rewrite Benchmark Roadmap.

## Architecture Overview

| Module | LOC | Responsibility |
| --- | ---: | --- |
| `src/Json/Types.purs` | 247 | `Json` ADT (`JNull`, `JBool`, `JInt`, `JBigInt`, `JNumber`, `JString`, `JArray`, `JObject`), `JsonError`, `ParseConfig`, `FormatOptions`, portable IEEE-754 `isNegZero` (`atan2`), iterative `exactEq`, finite-guarded `toNumber`, `lookupField` |
| `src/Json/Utf8.purs` | 194 | Strict RFC 3629 UTF-8 encoder/decoder (rejects overlong sequences, UTF-8 encoded surrogates, lone continuations, `> U+10FFFF`, negative/OOB offsets), hex nibble & UTF-16 surrogate-pair helpers |
| `src/Json/Number.purs` | 583 | Strict RFC 8259 number scanner, exact Clinger IEEE-754 fast path (`<= 15` significant digits, `-22 <= exp <= 22`), exact `Data.Number.fromString` fallback with safe exponent clamping & subnormal underflow handling, cross-backend canonical number formatter (`formatJsonNumber` + full ES/V8 fixed-vs-scientific cutoff normalization in `normalizeShowFloat`) |
| `src/Json/BytesParser.purs` | 443 | High-speed UTF-8 byte-array RFC 8259 parser (`parseBytes`), fast ASCII escape-free string path (`scanPlainAsciiEnd`), strict byte-range validation (`0..255`), iterative heap stack (no native recursion limit) |
| `src/Json/Parser.purs` | 802 | String-input RFC 8259 parsers: `parse` (guaranteed `O(N)` via single-pass `CodePoints.toCodePointArray` + zero-copy ASCII `CodeUnits.slice`) and `parseStringDirect` (direct `CodeUnits.charAt` + `slice`) |
| `src/Json/Tape.purs` | 909 | simdjson-style Stage-1 structural byte offset indexer (`scanStructuralIndex` with bracket matching, escape/control-char, and UTF-8 validation), Stage-2 flat jump-linked `Tape` (`indexBytes`) with zero-copy string/bigint spans, `O(1)` container skip (`skipTapeValue`), SAX fold (`foldSax`), strictly validated iterative `tapeToJson` |
| `src/Json/Serializer.purs` | 221 | Iterative linear `STArray` RFC 8259 serializer (`stringify`, `stringifyPretty`, `stringifyWith`) with fast escape-free string path, lone UTF-16 surrogate sanitization (`U+FFFD`), key sorting option, symmetric `-0.0` preservation, and `jsCompat` mode |
| `src/Json/Digest.purs` | 76 | Overflow-free portable Adler-32 digest for cross-backend bit-exact parity checks |
| `src/Json.purs` | 15 | Public umbrella re-export module |
| **Core Library Total** | **3,490** | **100% pure PureScript (zero manual FFI)** |
| `src/Main.purs` | 908 | Portable CLI & test/parity/benchmark runner (`selftest`, `suite`, `parse`, `parse-js`, `parse-str`, `parse-direct`, `tape`, `check`, `bench-dom`, `bench-tape`, `parity`) |
| `test/Test/Main.purs` | 112 | `spago test` entry point (unit tests + 318 JSONTestSuite + 22 `test_transform`) |
| `test/diff_oracle.mjs` | 471 | Differential oracle + 500-case deterministic fuzzer + JS lone-surrogate sanitization oracle vs Node.js `JSON.parse`/`JSON.stringify`, Python 3 `json`, and Rust `serde_json` |
| `test/serde_ref/src/main.rs` | 105 | Offline native Rust `serde_json 1.0.157` (`float_roundtrip`) oracle & apples-to-apples benchmark binary |

### LOC Comparison vs Upstream

- **`purs-json` core library:** 3,490 LOC across 9 `.purs` modules (includes UTF-8 byte parser, String parser, Stage-1/Stage-2 jump-linked tape + SAX stream, and iterative canonical/pretty serializer; 0 lines of manual FFI).
- **Upstream `serde_json 1.0.157` (`src/`):** 18,609 LOC across 37 `.rs` files (excluding `serde`, `ryu`, `itoa`, `memchr` crates).
- **Upstream `simdjson` (reference architecture):** ~30,000+ LOC C++20 SIMD + fallback implementations.

---

## Conformance, Differential & Mutation Test Results (`./test.sh`)

All deterministic conformance, roundtrip, tape-parity, differential fuzz, and targeted mutation checks pass:

| Test Suite | Passed / Total | Details |
| --- | --- | --- |
| Built-in unit & adversarial suite (`selftest`) | **441 / 441** | Primitives, `-0` / `-0.0` / `0.0`, symmetric `formatJsonNumber`, `NaN`/`±Inf` -> `"null"`, `exactEq(NaN, NaN)`, ES/V8 fixed-vs-scientific cutoff (`1e-7..1e21`), 32-bit/64-bit ints, Clinger & subnormal floats, full RFC 3629 1/2/3/4-byte UTF-8 boundaries (including 4-byte overlong `F0 8F BF BF`), negative/OOB byte integers & `decodeUtf8At` bounds, literal non-BMP UTF-8 + bigint/float/literals, `maxDepth` `0`/`4`/`5`/`512`/`513` (objects & arrays) across all 4 engines, `scanStructuralIndex` valid & invalid cases, malformed `tapeToJson` rejection, `O(1)` `skipTapeValue` (objects/arrays/empty/primitives/OOB), `lookupField`, `toNumber` (including `1e400` overflow), exact `stringifyPretty` layout & `sortKeys` |
| Official `nst/JSONTestSuite` `test_parsing` | **318 / 318** | **95/95 `y_*`** accepted (plus Stage-1 `scanStructuralIndex` verified), **188/188 `n_*`** rejected, **35/35 `i_*`** handled (`i_accept=6, i_reject=29`), **0** tape mismatches, **0** roundtrip mismatches |
| Official `nst/JSONTestSuite` `test_transform` | **22 / 22** | 16 accepted (exact 64-bit `i64`/`u64` integer preservation, duplicate keys, NFC/NFD, escaped NUL, `1e-999` underflow), 6 rejected (lone surrogates / invalid UTF-8), **0** failures |
| Real-world corpus `twitter.json` (631,515 B) | **PASS** | 29,573 tape entries, 30,318 Stage-1 structural offsets; 4-engine parity (`BytesParser == Parser == parseStringDirect == Tape -> DOM == roundtrip`) + `tape` CLI; verified against Node.js, Python `json`, Rust `serde_json`; digest `f74423d7:466906` |
| Real-world corpus `citm_catalog.json` (1,727,204 B) | **PASS** | 85,035 tape entries, 93,731 Stage-1 structural offsets; 4-engine parity + `tape` CLI; verified against Node.js, Python `json`, Rust `serde_json`; digest `44118e80:500299` |
| Real-world corpus `canada.json` (2,251,051 B) | **PASS** | 223,236 tape entries (111,080 floats), 223,235 Stage-1 structural offsets; 4-engine parity + `tape` CLI; verified against Node.js, Python `json`, Rust `serde_json` (`float_roundtrip`); digest `53750b18:2090234` |
| Deterministic differential fuzzer (`diff_oracle.mjs`) | **635 / 635** | **500/500** valid randomized JSON trees verified against Node.js `JSON.parse`, Python `json`, and Rust `serde_json`; **129/129** adversarial invalid mutations rejected by all 4 internal engines; **6/6** JS lone UTF-16 surrogate `JString` inputs sanitized to `U+FFFD` and verified across all parsers + `serde_json` |
| Targeted semantic mutation suite (isolated `/tmp`) | **12 / 12 KILLED** | All 12 targeted semantic mutations killed by `spago test` (3-byte & 4-byte overlong UTF-8, Clinger 15->17 digits, `NaN`/`Inf` serialization, `lookupField`, `scanStructuralIndex` no-op, `skipTapeValue` on `TStartArray`, int32 max boundary, `Tape` & `parseStringDirect` `maxDepth`, `stringifyPretty` indentation, `toNumber` on `JBigInt`) |

Note on `serde_json` comparison on `JSONTestSuite`: `serde_json 1.0.157` reports `y_pass=95/95 n_pass=188/188 i_accept=5 i_reject=30`. The single difference across all 318 files is `i_structure_500_nested_arrays.json`, which `serde_json` rejects at its default recursion limit of `128`, while `purs-json` accepts it cleanly via its iterative heap stack (default `maxDepth=512`).

---

## Cross-Backend Parity Matrix (`./test-backends.sh --release`)

Reference oracle digest (`purs 0.15.15` JS):
- `suite` (318 JSONTestSuite files): `e3ad7425:16498`
- `edges` (42 edge cases across all 4 engines including `parseStringDirect`, `-0.0`, `1e-5..1e21`, 64-bit ints, subnormals, literal non-BMP UTF-8, surrogates, depth 500/513, plus `formatJsonNumber` and `toNumber` checks): `ada114d4:1705`
- Corpora digests: `twitter.json` `f74423d7:466906` (`tape` CLI `stage1=30318 entries=29573`), `citm_catalog.json` `44118e80:500299`, `canada.json` `53750b18:2090234`

| Backend | Profile | `selftest` | `JSONTestSuite` (318) | `parity` Digest | `tape` CLI + 3 Corpora (4.6 MB) | Status / Notes |
| --- | --- | --- | --- | --- | --- | --- |
| `purs 0.15.15` (JS) | standard | **441/441** | **318/318** (`95y/188n/35i`) | **EXACT** | **EXACT** | Reference oracle |
| `purjs 1.0.2` (JS ESM) | `--release` | **441/441** | **318/318** (`95y/188n/35i`) | **EXACT** | **EXACT** | Modular ESM exact; `--bundle-only` blocked by `node-fs` `export { x as y }` bundler bug |
| `gopurs 1.8.0` (Go) | `--release` | **441/441** | **318/318** (`95y/188n/35i`) | **EXACT** | **EXACT** | 100% bit-exact parity across all suites, edges, tape CLI & corpora |
| `purust 1.1.0` (Rust) | `--release` | **441/441** | **318/318** (`95y/188n/35i`) | **EXACT** | **EXACT** | 100% bit-exact parity across all suites, edges, tape CLI & corpora |
| `pypurs 1.0.0` (Python 3.13) | `--dev` | **441/441** | **318/318** (`95y/188n/35i`) | **EXACT** | **EXACT** | 100% bit-exact in `--dev`; `--release` passes 318/318 suite and 429/441 `selftest` (12 failures from `if neg then -0.0 else 0.0` branch-collapse bug) |
| `phpurs 1.4.1` (PHP 8.5) | `--release` | 438/441 | **318/318** (`95y/188n/35i`) | differs solely on `-0.0` | **EXACT** | Needs `-d memory_limit=512M -d precision=-1`; `normalizeShowFloat` eliminates PHP's `1e-5`/`1e-6`/`1e17..1e20` cutoff drift; remaining 3 `selftest` & parity diffs are solely due to `phpurs` emitting literal `-0.0` as `0.0` |

See [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md) for verbatim generated Rust, Go, JS, PHP, and Python snippets and exact root-cause analyses of all documented compiler bugs, stdlib gaps, and codegen bottlenecks.
