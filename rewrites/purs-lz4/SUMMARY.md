# Summary: `purs-lz4` (PureScript Rewrite of `lz4/lz4`)

## Overview

`purs-lz4` is a complete, zero-FFI PureScript 0.15 implementation of **xxHash32**, **LZ4 Block** (fast + HC levels 3..12 + safe decompressor with optional 64 KiB prefix dictionary), and **LZ4 Frame v1.6.4** (magic `0x184D2204`, FLG/BD/header checksum, independent and dependent blocks, uncompressed block fallback, block and content xxHash32 checksums, content size validation, EndMark, skippable frames, and concatenated frames).

On structured and random test corpora (including 64 KiB dependent-block streams), `purs-lz4` matches upstream `/opt/homebrew/bin/lz4` (`lz4 v1.11.1`) down to exact compressed frame sizes (for example, `171,070` input bytes: `purs-lz4` produces `171,097` bytes for `-BI -1`, `105,827` bytes for `-BD -1`, and `65,995` bytes for `-BD -9`, identical to the single byte with C `lz4 v1.11.1`).

---

## Test & Verification Counts

| Suite | Scope | Assertions Passed | Failed | Oracle |
|---|---|---:|---:|---|
| `Test.Main` (Pure PureScript) | xxHash32 official vectors + `updateSlice`/`updateSTSlice` partial-stripe & mid-stream digest tests + negative `len` guards + `mul32`/`hexToBytes` edge cases, LZ4 Block (0..32B, RLE/overlap offsets 1..255, ext lengths, 64 KiB window boundary, HC lazy-matching staircase, HC levels -1..15, non-byte Int masking, 70 KiB dict + dict-crossing overlaps, `LASTLITERALS = 5` conformance, negative/zero limits, 11 exact-error corrupt blocks), LZ4 Frame (flag matrix, multi-block dependent vs independent + `-BI` isolation, uncompressed 0-byte block, unaligned `[5,7,11,20,1]` multi-block `updateSTSlice`, `DictID` headers + `decompressFrameWithDict`, valid-HC header/content-size/block-CRC/BlockTooLarge exact-error checks, 2 GiB/4 GiB `UnsupportedContentSize`, skippable + concatenated frames), 40 seeded fuzz cases | **377** | **0** | Deterministic digest `1240d605` (identical across all 6 backends) |
| `test/interop_lz4.py` (`purs` JS) | Bidirectional vectors vs `/opt/homebrew/bin/lz4`: empty + 1..32B, 12 overlapping RLE/small-offset patterns, 10 ext-length boundaries, 8 random buffers up to 200 KiB, 16 frame flag combinations (`-B4..-B7`, `-BI/-BD`, `-BX`, `--content-size`, `--no-frame-crc`, `-1/-3/-6/-9/-12`), **3 multi-block 4.5 MiB frames** (up to 72 blocks), concatenated + skippable + unaligned multi-block frames, 15 corrupt frames (with recomputed valid HCs, `block-too-large`, `indep-cross-block-ref`, `match-trailing-4lits`, `bad-block-crc-nocrc`), 40 seeded fuzz vectors, plus 14 CLI subcommand & error-exit checks (`compress-block`, `decompress-block`, unsigned/hex `xxh32` seeds, unknown cmd/flags, `bench` bounds) | **300** | **0** | SHA-256 identity vs `/opt/homebrew/bin/lz4 -t` / `-d` / `-c` and exact trailing `XXH32` |
| `test/interop_lz4.py` (`purjs --release`) | Full bidirectional + CLI suite including 3 x 4.5 MiB frames | **300** | **0** | SHA-256 identity vs `/opt/homebrew/bin/lz4` |
| `test/interop_lz4.py` (`gopurs --release`) | Full bidirectional + CLI suite including 3 x 4.5 MiB frames | **300** | **0** | SHA-256 identity vs `/opt/homebrew/bin/lz4` |
| `test/interop_lz4.py` (`purust --release`) | Full bidirectional + CLI suite including 3 x 4.5 MiB frames | **300** | **0** | SHA-256 identity vs `/opt/homebrew/bin/lz4` |
| `test/interop_lz4.py --quick` (`phpurs --release`) | Full bidirectional + CLI suite (excluding 4.5 MiB frames) | **293** | **0** | SHA-256 identity vs `/opt/homebrew/bin/lz4` |
| `test/interop_lz4.py --quick` (`pypurs --release`) | Full bidirectional + CLI suite (excluding 4.5 MiB frames) | **293** | **0** | SHA-256 identity vs `/opt/homebrew/bin/lz4` |
| Mutation Testing (14 targeted mutants) | M01..M13 (all prior survivors: block CRC, content size, `BlockTooLarge`, FLG/BD reserved bits, version, `-BI` isolation, `updateSTSlice` `ms > 0`, content CRC, end-on-match, zero offset, HC lazy matching, invalid BD code) + M14 (`LASTLITERALS = 5`) | **14 / 14 killed** | **0 survived** | Isolated `/tmp` compile + `Test.Main` verification |
| `gopurs` Race Detector (`go build -race`) | Full `Test.Main` suite compiled with Go race detector | **377** | **0** | Zero races, digest `1240d605` |
| Cross-Backend CLI Parity (`./test-backends.sh --release`) | `Test.Main` + `bench 64 2 1` + `compress`/`decompress` + `compress-block --hc 9`/`decompress-block` + `xxh32` (`0` and `2654435761`) + negative CLI exit codes across all 6 backends | **6 / 6 backends** | **0** | Frame SHA-256 `409057bff3b2...`, Block SHA-256 `d789383ef8f5...`, `xxh32=1e65eefc`, `xxh32[P1]=cd91e6cc`, `compBytes=62794` |

Total verified assertions across the primary `./test.sh` run: **677 passed, 0 failed** (`377` pure PureScript + `300` bidirectional `/opt/homebrew/bin/lz4` & CLI interop checks). Across all backend interop + race + parity runs, **2,500+ assertions passed with 0 failures**.

---

## Cross-Backend Parity Matrix (`--release`)

| Backend | Compiler / Runtime | `Test.Main` (377 tests) | CLI Frame / Block SHA-256 | `xxh32` (`0` / `P1`) | `bench 64 2 1` Oracle | `lz4` Interop | Notes |
|---|---|---|---|---|---|---|---|
| `purs` JS (oracle) | `purs 0.15.15` / Node v24 | PASS (`1240d605`) | `409057bf...` / `d789383e...` | `1e65eefc` / `cd91e6cc` | PASS (`62794`) | PASS (300/300) | Zero `when` strict-eval hoists; safe `ST.for` block copy |
| `purjs` | `purjs 1.0.2` / Node v24 | PASS (`1240d605`) | `409057bf...` / `d789383e...` | `1e65eefc` / `cd91e6cc` | PASS (`62794`) | PASS (300/300) | Unboxes `STRef`s; `ST.Partial` peek/poke not inlined |
| `gopurs` | `gopurs 1.8.0` / Go 1.27 | PASS (`1240d605`) | `409057bf...` / `d789383e...` | `1e65eefc` / `cd91e6cc` | PASS (`62794`) | PASS (300/300) + `-race` PASS | `--dev` hits O(N^2) `Array.unsafeIndex` copy bug; `--release` builds 3.13 MiB binary cleanly |
| `purust` | `purust 1.1.0` / Rust Cargo | PASS (`1240d605`) | `409057bf...` / `d789383e...` | `1e65eefc` / `cd91e6cc` | PASS (`62794`) | PASS (300/300) | 1.76 MiB binary; `ST.Partial` breaks lock hoisting; `--threaded` auto-enabled by `Node.Stream` |
| `phpurs` | `phpurs 1.4.1` / PHP 8.4 | PASS (`1240d605`) | `409057bf...` / `d789383e...` | `1e65eefc` / `cd91e6cc` | PASS (`62794`) | PASS (293/293 `--quick`) | Warning on missing `phpurs-control`; `Node.Process.argv` offset 1 |
| `pypurs` | `pypurs 1.0.0` / Python 3.13 | PASS (`1240d605`) | `409057bf...` / `d789383e...` | `1e65eefc` / `cd91e6cc` | PASS (`62794`) | PASS (293/293 `--quick`) | Only backend inlining `ST.Partial` peek/poke; requires Python >= 3.12 |

See `COMPILER_BOTTLENECKS.md` for full generated-code evidence, minimal reproducers, and suggested compiler/PBO fixes.

---

## Lines of Code vs Upstream `lz4/lz4`

| Component | File(s) | LOC |
|---|---|---:|
| Public Facade | `src/Data/LZ4.purs` | 11 |
| 32-bit Wrapping & Endian Helpers | `src/Data/LZ4/Bits.purs` | 206 |
| Error Types | `src/Data/LZ4/Error.purs` | 49 |
| xxHash32 (One-Shot + Slice + Streaming) | `src/Data/LZ4/XXHash32.purs` | 346 |
| LZ4 Block (Fast + HC + Dict + Safe Decoder) | `src/Data/LZ4/Block.purs` | 652 |
| LZ4 Frame v1.6.4 (Encoder + Decoder + Dict + Skippable) | `src/Data/LZ4/Frame.purs` | 522 |
| **Total Core Pure Codec (`src/Data/`)** | **6 pure PureScript modules (0 FFI)** | **1,786** |
| CLI Runner | `src/Main.purs` | 391 |
| Pure PureScript Test Suite | `test/Test/Main.purs` | 924 |
| Bidirectional `lz4` Interop + CLI Harness | `test/interop_lz4.py` | 565 |
| **Upstream Reference (`lz4/lz4` `lib/`)** | `lz4.c`, `lz4hc.c`, `lz4frame.c`, `xxhash.c` + headers (approx. C library total) | ~12,000+ |

---

## Git Commit History

- `159e21e`: Implement pure PureScript xxHash32, LZ4 Block (fast + HC), and LZ4 Frame codec with test suite
- `fcf86c0`: Fix STArray.pushAll V8 stack overflow on 4 MiB blocks and add 139-vector lz4 interop, cross-backend parity, and bench scripts
- `0b14627`: Add empirical COMPILER_BOTTLENECKS.md, README.md, and release cross-backend parity updates
- `b2669c4`: Add SUMMARY.md with final verification matrix and LOC breakdown
- `f8aa8dc`: Harden codec strictness, LASTLITERALS=5 spec rule, defensive API/CLI edge cases, and mutation-killing tests
- *(final commit)*: Update SUMMARY.md, COMPILER_BOTTLENECKS.md, README.md, and test-backends.sh after Stage 3 hardening
