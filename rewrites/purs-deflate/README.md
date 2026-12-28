# `purs-deflate`

Pure zero-FFI PureScript 0.15 implementation of **RFC 1951 (DEFLATE)**, **RFC 1950 (zlib)**, and **RFC 1952 (gzip)** compression and decompression, targeting the `polypurs` Rewrite Benchmark Roadmap (`libdeflate` / `zlib`).

## Features

- **Zero manual FFI** in the entire codec (`src/Codec/Deflate/`): 100% standard PureScript 0.15 using only core libraries (`prelude`, `arrays`, `integers`, `st`, `either`, `maybe`, `partial`).
- **Bitstreams (`Codec.Deflate.BitStream`)**: LSB-first `BitReader` and `BitWriter` with exact byte-alignment rewind (`totalBitsRead = pos * 8 - bitCount`) and strictly non-negative 23-bit accumulators for 32-bit / 64-bit cross-backend parity.
- **Canonical Huffman (`Codec.Deflate.Huffman`)**:
  - Exact optimal length-limited code-length construction via the **Package-Merge** algorithm (`maxBits = 15` for literal/length and distance trees, `maxBits = 7` for code-length precode trees).
  - Fast 2-level packed lookup-table decoding (`10`-bit primary table for literal/length, `9`-bit primary table for distance, `7`-bit for precode, plus flat secondary subtables) with strict Kraft-inequality validation.
- **DEFLATE Encoder & Decoder (`Codec.Deflate.Deflate`, `Codec.Deflate.Inflate`)**:
  - Stored blocks (type 0), Fixed Huffman (type 1), and Dynamic Huffman (type 2, including RFC 1951 RLE code-length symbols `16`, `17`, `18`).
  - Sliding 32 KiB window LZ77 hash-chain compressor with configurable levels `0..6` (greedy levels `1..3`, lazy matching levels `4..6`) and automatic per-block optimal Stored / Fixed / Dynamic selection.
- **Containers & Checksums (`Codec.Deflate.Zlib`, `Codec.Deflate.Gzip`, `Codec.Deflate.Checksum`)**:
  - ISO 3309 / IEEE 802.3 CRC-32 and overflow-safe chunked Adler-32.
  - Full RFC 1950 zlib header/FCHECK/Adler-32 validation.
  - Full RFC 1952 gzip support including `FTEXT`, `FHCRC` verification, `FEXTRA`, `FNAME`, `FCOMMENT`, CRC-32 + ISIZE verification, and concatenated multi-member streams.

## Quick Start

```bash
# Run full PureScript conformance + Node zlib / system gzip / libdeflate interop + CLI suite
./test.sh

# Cross-compile and verify bit-exact parity across purs JS, purjs, gopurs, purust, phpurs, pypurs
./test-backends.sh

# Run quiet sequential benchmark comparison against libdeflate, system gzip, and Node.js zlib
./bench.sh
```

See [SUMMARY.md](SUMMARY.md) for test counts, compression ratios, LOC metrics, and backend parity matrix, and [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md) for empirical codegen analysis and compiler bug reports.
