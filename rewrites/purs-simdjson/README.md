# purs-simdjson

A 100% pure, zero-FFI PureScript rewrite of [`simdjson/simdjson`](https://github.com/simdjson/simdjson) implementing simdjson's two-stage / flat-tape structural JSON indexer architecture, verified bit-for-bit against Homebrew C++ `simdjson 3.13.0` (`-O3`) across official `purs`, `purjs`, `gopurs`, and `purust`.

## Architecture

Unlike tree-allocating JSON parsers that construct recursive boxed ADT nodes per value, `purs-simdjson` compiles JSON bytes directly into flat unboxed parallel arrays (a simdjson-style tape):

- **`SimdJson.Stage1`**: SWAR 4-byte bitmask helpers (`swarHasZeroByte`, `swarHasSpecialStringByte`) and Stage-1 structural byte offset indexer (`scanStructural` / `scanStructuralWith`).
- **`SimdJson.Tape`**: Compact 4-bit tag encoding (`0..15`) packing string byte lengths directly into the upper 27 bits of `tapeTags`, parallel `tapePayloads` (O(1) container open/close jump indices, string offsets, inline 32-bit ints, or float/int64 table indices), unboxed `tapeFloats :: Array Number`, `tapeInt64s :: Array Int` (exact 64-bit signed/unsigned pairs), and `strBuf :: Array Int` (decoded UTF-8 scratch buffer, untouched for zero-copy unescaped strings). Provides both reusable `TapeParser r` (mirroring `simdjson::dom::parser`) and one-shot immutable `Tape`.
- **`SimdJson.Parser`**: Strict RFC 8259 + RFC 3629 flat-tape parser with 8x unrolled SWAR whitespace skipping, 4x SWAR unescaped ASCII string scanning, 1-guard BCE zero-copy UTF-8 string validation, full `\uXXXX` UTF-16 surrogate pair decoding, UTF-8 BOM handling, and configurable nesting depth limit (`defaultParseConfig.maxDepth = 1024`).
- **`SimdJson.Number`**: Exact IEEE-754 binary64 and 64-bit signed/unsigned integer parser using 4-digit unrolled fractional scanning, exact Clinger + FMA-proof 26-bit Veltkamp-split double-double resolution (zero rounding error across ARM64/x86), four-limb exact `int64`/`uint64` decoding, and exact fallback for >18-digit or near-halfway inputs.
- **`SimdJson.Utf8`**: Zero-allocation RFC 3629 UTF-8 validation/decoding, 256-entry branchless hex nibble table, and UTF-16 surrogate helpers.
- **`SimdJson.Query`**: Flat-tape DOM traversal and query API: O(1) `skipValue`, `objectLookup`, `objectLength`, `arrayIndex`, `arrayLength`, `getString`, `getStringBytes`, `getInt32`, `getInt64Pair`, `getFloat`, `getBool`, `isNull`, `walkTapeStats`, `walkTapeViewStats`, and `walkTapeFullStrFnv`.

## Correctness & Differential Parity vs C++ `simdjson 3.13.0`

Verified identically across C++ `simdjson 3.13.0`, official `purs 0.15.15`, `fix-purjs`, `fix-gopurs`, and `fix-purust`:

- **Unit & API Self-Test (`selftest` / `spago test`)**: **86/86 PASS** (Stage-1 SWAR bitmasks & structural indexing, flat-tape queries, O(1) container skipping, surrogate pairs, lone surrogates, invalid UTF-8, `-0` vs `-0.0`, `INT64_MIN`/`INT64_MAX`/`UINT64_MAX`, overflow/underflow, BOM stripping, depth limits, `TapeParser` reuse).
- **JSONTestSuite (`test_parsing`, 318 files)**: **318/318 exact decision parity** with C++ `simdjson 3.13.0` (`y_pass=95/95`, `n_pass=188/188`, `i_acc=4`, `i_rej=31`, `sig=dfd0c3b2`, `reuse_mismatch=0`).
- **Standard simdjson Corpora (bit-exact counts, integer/string hashes, full decoded string FNV-1a, and IEEE-754 float sums)**:
  - `twitter.json` (631,515 B): `obj=1264 arr=1050 keys=13345 str=4754 kbytes=167201 sbytes=200716 int=2108 flt=1 true=345 false=2446 null=1946 ihash=80c2f58b shash=18b5f60a full_str_fnv=e30f11bc fsum=0.087000`
  - `citm_catalog.json` (1,727,204 B): `obj=10937 arr=10451 keys=25869 str=735 kbytes=204962 sbytes=16417 int=14392 flt=0 null=1263 ihash=89d2cadb shash=11b89de2 full_str_fnv=e55e6790`
  - `canada.json` (2,251,051 B): `obj=4 arr=56045 keys=8 str=4 kbytes=53 sbytes=37 int=46 flt=111080 ihash=0000000d shash=0001e379 full_str_fnv=770fb4a3 fsum=-1262274.108884 falt=-1328699.321492` (all 111,080 floats match C++ `simdjson 3.13.0` bit-for-bit).

## Benchmarks (Apple Silicon arm64, 50 iters x 5 rounds median, sequential)

Apples-to-apples comparison against C++ `simdjson 3.13.0` (`clang++ -O3 -std=c++17 -lsimdjson`) using reusable `TapeParser` / `simdjson::dom::parser`:

### Parse + Full DOM / Tape Checksum Walk (`bench`)

| Corpus | Size | C++ `simdjson 3.13.0` | `fix-purust` | `fix-gopurs` | `fix-purjs` (Node 24) |
|---|---:|---:|---:|---:|---:|
| `twitter.json` | 631 KB | 0.202 ms (3,126 MB/s) | **0.594 ms** (1,064 MB/s, **2.94x**) | 0.830 ms (761 MB/s, 4.11x) | 1.078 ms (586 MB/s, 5.34x) |
| `citm_catalog.json` | 1.73 MB | 0.474 ms (3,644 MB/s) | 1.453 ms (1,189 MB/s, 3.06x) | **1.442 ms** (1,198 MB/s, **3.04x**) | 2.048 ms (843 MB/s, 4.32x) |
| `canada.json` | 2.25 MB | 1.773 ms (1,270 MB/s) | **3.602 ms** (625 MB/s, **2.03x**) | 4.436 ms (508 MB/s, 2.50x) | 7.634 ms (295 MB/s, 4.31x) |
| **Geomean vs C++** | | **1.00x** | **2.63x** | **3.15x** | **4.63x** |

### Parse Only (`bench-parse`)

| Corpus | C++ `simdjson 3.13.0` | `fix-purust` | `fix-gopurs` | `fix-purjs` (Node 24) |
|---|---:|---:|---:|---:|
| `twitter.json` | 0.159 ms (3,972 MB/s) | **0.542 ms** (1,165 MB/s, 3.41x) | 0.736 ms (858 MB/s, 4.63x) | 0.973 ms (649 MB/s, 6.12x) |
| `citm_catalog.json` | 0.374 ms (4,618 MB/s) | 1.347 ms (1,282 MB/s, 3.60x) | **1.198 ms** (1,442 MB/s, 3.20x) | 1.811 ms (954 MB/s, 4.84x) |
| `canada.json` | 1.447 ms (1,556 MB/s) | **3.190 ms** (706 MB/s, 2.20x) | 4.089 ms (550 MB/s, 2.83x) | 7.135 ms (316 MB/s, 4.93x) |

### Fresh Allocation Per Iteration (`bench-fresh`, `parseTape` + `walkTapeStats`)

| Corpus | `fix-purust` | `fix-gopurs` | `fix-purjs` (Node 24) |
|---|---:|---:|---:|
| `twitter.json` | **0.653 ms** (967 MB/s) | 1.674 ms (377 MB/s) | 6.433 ms (98 MB/s) |
| `citm_catalog.json` | **1.603 ms** (1,077 MB/s) | 3.315 ms (521 MB/s) | 15.044 ms (115 MB/s) |
| `canada.json` | **3.799 ms** (593 MB/s) | 6.212 ms (362 MB/s) | 24.814 ms (91 MB/s) |

## Usage

```bash
spago test
spago run -- check path/to/file.json
spago run -- stage1 path/to/file.json
spago run -- suite path/to/JSONTestSuite/test_parsing
spago run -- bench path/to/file.json 50
spago run -- bench-parse path/to/file.json 50
spago run -- bench-fresh path/to/file.json 50
```
