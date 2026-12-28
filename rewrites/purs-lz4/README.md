# purs-lz4

A pure, zero-FFI PureScript 0.15 implementation of the **LZ4 Block**, **LZ4-HC**, **LZ4 Frame (v1.6.4)**, and **xxHash32** specification, targeting bit-exact bidirectional interoperability with upstream [`lz4/lz4`](https://github.com/lz4/lz4) (`lz4 v1.11.1`) and cross-compilation across all six PureScript backends (`purs` JS, `purjs`, `gopurs`, `purust`, `phpurs`, `pypurs`).

## Features

- **Pure PureScript `xxHash32`** (`Data.LZ4.XXHash32`):
  - One-shot (`xxh32`), zero-copy slice (`xxh32Slice`), and incremental streaming (`XXH32State`: `newState`, `update`, `updateSlice`, `updateSTSlice`, `digest`).
  - Exact 32-bit wrapping arithmetic across JS, Go, Rust, PHP, and Python.
  - Verified against official xxHash32 test vectors and `/opt/homebrew/bin/lz4` C checksums.
- **LZ4 Block Codec** (`Data.LZ4.Block`):
  - Fast hash-table match finder (4096-entry hash table, Knuth multiplicative hash `0x9E3779B1`, 64 KiB sliding window, `minmatch = 4`, last-5-bytes literal rule, `MFLIMIT = 12`, backward + forward match extension, acceleration skip heuristic, extended multi-byte length encoding).
  - High-compression **LZ4-HC** mode (levels 3..12, 16384-bucket hash table + 65536-entry hash chain + lazy matching).
  - Safe block decompressor supporting overlapping match copies (`offset < matchLen`, including `offset = 1` RLE), optional 64 KiB prefix dictionaries (including overlapping matches crossing dictionary boundaries), and strict rejection of zero/out-of-bounds offsets, truncated streams, missing or short (< 5) trailing literals after matches (`LASTLITERALS = 5`), negative output limits, and output-limit bombs.
- **Full LZ4 Frame Codec** (`Data.LZ4.Frame`):
  - Standard frame magic `0x184D2204`, `FLG`/`BD`/header checksum validation, reserved-bit checks, and version checks.
  - All block max sizes (`Block64KB`, `Block256KB`, `Block1MB`, `Block4MB`).
  - Both independent (`-BI`) and dependent (`-BD`, 64 KiB cross-block history) blocks.
  - Automatic uncompressed block fallback (bit 31 = `0x80000000`) for incompressible blocks.
  - Optional per-block xxHash32 checksums (`-BX`), content xxHash32 checksum, `DictID` header parsing, external dictionary decompression (`decompressFrameWithDict`, `decompressFrameWithDictAndLimit`), and 8-byte content size validation (`--content-size`).
  - Decoder support for concatenated frames and skippable frames (`0x184D2A50`..`0x184D2A5F`).
- **CLI Entry Point** (`Main`):
  - Binary file `compress`, `decompress`, `compress-block`, `decompress-block`, `xxh32` (signed decimal, unsigned 32-bit decimal, and `0x` hex seeds), and deterministic `bench` subcommands.

## Project Layout

- `src/Data/LZ4.purs`: Public API facade.
- `src/Data/LZ4/Bits.purs`: Portable 32-bit wrapping arithmetic, little-endian helpers, and hex utilities.
- `src/Data/LZ4/Error.purs`: Structured `LZ4Error` ADT.
- `src/Data/LZ4/XXHash32.purs`: One-shot, slice, and streaming xxHash32.
- `src/Data/LZ4/Block.purs`: Fast LZ4 + LZ4-HC compressor and safe decompressor.
- `src/Data/LZ4/Frame.purs`: LZ4 Frame v1.6.4 encoder and decoder.
- `src/Main.purs`: CLI wrapper using `node-fs`, `node-buffer`, and `node-process`.
- `test/Test/Main.purs`: Pure zero-Node-dependency conformance, edge-case, mutation-hardened, and seeded fuzz test suite (377 assertions).
- `test/interop_lz4.py`: Bidirectional interop and CLI harness vs `/opt/homebrew/bin/lz4` (300 assertions).
- `test.sh`: Builds and runs both `Test.Main` and `test/interop_lz4.py`.
- `test-backends.sh`: Cross-compiles and verifies bit-exact parity across `purs-js`, `purjs`, `gopurs`, `purust`, `phpurs`, and `pypurs`.
- `bench.sh`: Quiet sequential benchmark script comparing all PureScript backends against `/opt/homebrew/bin/lz4`.
- `COMPILER_BOTTLENECKS.md`: Empirical analysis of generated Rust, Go, JS, PHP, and Python code and backend gaps.
- `SUMMARY.md`: Complete verification summary, backend matrix, LOC comparison, and commit history.

## Usage

```bash
# Run pure PureScript conformance suite + bidirectional /opt/homebrew/bin/lz4 interop tests
./test.sh

# Cross-compile and verify bit-exact parity across all 6 backends (release profile)
./test-backends.sh --release

# Run quiet sequential benchmark (best on an idle machine)
./bench.sh 512 5 1
```
