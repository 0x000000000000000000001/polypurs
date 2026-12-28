# `purs-lodepng` Rewrite Summary

Pure zero-FFI PureScript 0.15 rewrite of a complete PNG encoder and decoder (RFC 2083 / ISO/IEC 15948, targeting `lvandeve/lodepng` in the `polypurs` Rewrite Benchmark Roadmap), bundled with pure PureScript RFC 1951 (DEFLATE, including bounded decompression-bomb protection), RFC 1950 (zlib), ISO 3309 CRC-32, and Adler-32 modules so the repository is 100% standalone.

## 1. Test Results (Deterministic Oracles)

| Suite | Command | Passed | Failed | Scope |
| --- | --- | ---: | ---: | --- |
| Pure PureScript conformance (`Test.Main`) | `./test.sh` | **325** | **0** | Paeth predictor vectors & tie-breaking, geometry & Adam7 pass dimensions, all 5 scanline filters (`None`, `Sub`, `Up`, `Average`, `Paeth`) with exact emitted filter-byte verification, `FilterAdaptiveMinSum` signed-byte scoring & overflow-safe early exit, `FilterAuto` policy (`FilterNone` on Indexed/sub-byte, adaptive on 8/16-bit), all 15 valid `(colorType, bitDepth)` combinations x `{NoInterlace, Adam7}` with exact native + ground-truth `toRGBA8` & `toRGBA16` verification (Gray-1/2/4/8/16, RGB-8/16, Indexed-1/2/4/8, GrayAlpha-8/16, RGBA-8/16, high-byte selection, 8->16 byte replication, `tRNS` across all types), 18 odd/tiny dimensions (`1x1` through `17x13`) x Adam7, multi-`IDAT` splitting (`1`-byte and `7`-byte chunks), empty `IDAT`, ancillary chunks (`tEXt`) & optional `PLTE` (`PLTE->tRNS` valid, `tRNS->PLTE` rejected), sub-byte non-zero trailing padding bits, compression levels `0..6`, multi-block DEFLATE (`160x130` RGBA8, `83,330` filtered bytes > `65,535` + 32 KiB LZ77 window wraparound at levels `0`/`1`/`6` + Adam7), 200 KB decompression-bomb immediate abort (`OutputLimitExceeded` / `InvalidDecompressedLength` with `attempted <= 5 + 258`), strict out-of-range `tRNS` decode rejection & 0-byte Indexed `tRNS` normalization, `inspectChunks` structural framing checks, public `Codec.PNG.Pixel` & `encodePngWith` safety validation (`toRGBA8`/`toRGBA16`/`validatePaletteIndices`/`packSubByteRows` OOB/byte-range/boundary checks), and 100+ malformed/corrupt PNG rejections. All 19/19 non-equivalent mutation probes killed. Aggregate digest: `e2d16b89`. |
| Bidirectional external interop (`test/interop.mjs`) | `./test.sh` | **223** | **0** | Pixel-exact SHA-256 bidirectional parity against **5 independent PNG implementations**: C `libpng` (`libpng16`, 42 fixtures x 4 RGBA8/RGBA16 directions + 8 filter/Adam7 configs), Go stdlib `image/png` (palette alpha, 16-bit NRGBA64, Adam7, sub-byte, `tRNS`, non-zero padding bits, RGB `PLTE->tRNS`), PHP GD (truecolor+alpha, interlaced, palette+`tRNS`, `imagecreatefrompng`), ImageMagick `magick` (bidirectional plasma/gradient/interlaced/PNG8/16-bit gray), and macOS `sips`, plus compression size check vs `libpng`, exhaustive truncation at every prefix byte (`0..len-1`), single-bit-flip CRC/signature rejection at every byte position, 2,000,000-byte 1x1 decompression-bomb immediate abort, `16,777,216`-byte constant `0x80` wide-scanline `chooseAdaptiveFilter` Int32 overflow regression, and `160x130` multi-block incompressible noise parity across levels `0`/`1`/`6` x `{NoInterlace, Adam7}` vs `libpng`. |
| CLI end-to-end (`Main`) | `./test.sh` | **18** | **0** | 6 happy-path checks (`info`, `decode`, `decode16`, `encode`, `reencode`, `bench` reporting `loop_ms=...`, verified byte-for-byte via `cmp -s` against `libpng`) + 12 strict error/validation exit-code checks (corrupt PNG exits `1`; bad subcommand/args/level/filter/interlace/iters exit `2`; `--help` exits `0`). |
| Cross-backend parity (`./test-backends.sh`) | `./test-backends.sh` | **6 / 6 backends** | **0** (2 documented `--release` compiler bugs) | Bit-exact `Test.Main` digest (`e2d16b89`), bit-exact CLI `info`/`decode`/`encode`/`reencode` output (`354` B, CRC-32 `a14c8828`), and 10/10 CLI error exit-code checks verified across all 6 installed backends. |

**Total deterministic checks passing on oracle:** `325 + 223 + 18 = 566` assertions (`0` failures, `0` compiler warnings), plus `6` cross-compiled backend verifications.

## 2. Cross-Backend Verification Matrix

| Backend | Profile | `Test.Main` (`325` tests) | Digest | CLI (`info`/`decode`/`encode`/`reencode` + 10 exit checks) | Status |
| --- | --- | --- | --- | --- | --- |
| `purs` JS (`0.15.15`) | standard | `PASS=325 FAIL=0` | `e2d16b89` | `out=354 crc32=a14c8828` (`cmp -s` + 10/10 exit codes OK) | **PASS (oracle)** |
| `purjs` (`1.0.2`) | `--dev` | `PASS=325 FAIL=0` | `e2d16b89` | `out=354 crc32=a14c8828` (`cmp -s` + 10/10 exit codes OK) | **PASS (bit-exact)** |
| `purjs` (`1.0.2`) | `--release` | `PASS=161 FAIL=164` | `b819b7fb` | N/A (tail `if/else` in `emitFilteredRow` falls through) | **NEW COMPILER BUG** (drops `else` and `return;`; see `COMPILER_BOTTLENECKS.md`) |
| `gopurs` (`1.8.0`) | `--release` | `PASS=325 FAIL=0` | `e2d16b89` | `out=354 crc32=a14c8828` (`cmp -s` + 10/10 exit codes OK) | **PASS (bit-exact)** |
| `purust` (`1.1.0`) | `--release --no-gpu` | `PASS=325 FAIL=0` | `e2d16b89` | `out=354 crc32=a14c8828` (`cmp -s` + 10/10 exit codes OK) | **PASS (bit-exact)** |
| `phpurs` (`1.4.1`) | `--dev` | `PASS=325 FAIL=0` | `e2d16b89` | `out=354 crc32=a14c8828` (`cmp -s` + 10/10 exit codes OK) | **PASS (bit-exact)** |
| `phpurs` (`1.4.1`) | `--release` | `PASS=321 FAIL=4` | `67fc4fa3` | N/A (Stored DEFLATE blocks miscompiled) | **KNOWN COMPILER BUG** (`__ed_` inliner bug; see `COMPILER_BOTTLENECKS.md`) |
| `pypurs` (`1.0.0`) | `--release` (Python 3.12) | `PASS=325 FAIL=0` | `e2d16b89` | `out=354 crc32=a14c8828` (`cmp -s` + 10/10 exit codes OK) | **PASS (bit-exact)** |

## 3. Hardening & Security Fixes Completed

1. **Decompression-bomb DoS protection (`Codec.Deflate.Inflate`, `Codec.Deflate.Zlib`, `Codec.PNG`):** added `OutputLimitExceeded`, `inflateRawBounded`, `inflateRawFromBounded`, and `decompressZlibBounded` that abort before pushing a single byte beyond `maxBytes`. `decodePng` now calls `decompressZlibBounded expectedLen` and maps overflow to `InvalidDecompressedLength`, aborting 2 MB 1x1 PNG bombs immediately (`attempted <= 5 + 258`).
2. **Wide-scanline signed 32-bit Int overflow (`Codec.PNG.Filter.scoreRowFilter`):** added `bestScore <= 0` short-circuit and pre-addition overflow guard (`if bestScore - s <= delta`) so `scoreRowFilter` saturates cleanly at `bestScore` instead of wrapping negative on `16,777,216`-byte rows. Verified empirically on a `16,777,216`-byte constant `0x80` row where `chooseAdaptiveFilter` now selects `FilterSub` (`1`) over `FilterNone` (`0`).
3. **`tRNS` decode/encode spec alignment (`Codec.PNG.Chunks`):** `parsePngChunks` now strictly rejects out-of-range Grayscale/RGB `tRNS` values (`> maxSampleValue hdr.bitDepth`, per ISO/IEC 15948 11.3.2.1) and normalizes 0-byte Indexed `tRNS` to `NoTransparency` (while still tracking `hasTrnsRef` to reject duplicate `tRNS`), guaranteeing lossless `decodePng -> encodePng -> decodePng` invariant parity.
4. **Public API input validation & OOB safety (`Codec.PNG.Pixel`, `Codec.PNG`):** hardened `toRGBA8`, `toRGBA16`, `validatePaletteIndices`, `packSubByteRows` (now returning `Either PngError (Array Int)`), and `encodePngWith` to validate dimensions, `isValidBitDepth`, `computeRawImageBytes`, `computeFilteredBytes` (using `opts.interlace`), RGBA output Int32 bounds, palette/tRNS/`data` `0..255` byte ranges, and unmasked Indexed-8 bounds without `.&. 255` bypasses.
5. **Structural `inspectChunks` validation (`Codec.PNG.Chunks`):** enforces non-empty stream starting with `IHDR`, rejects duplicate `IHDR`, rejects non-empty `IEND` (`InvalidChunkLength`), and requires `IEND` presence (`MissingIEND`) before returning `Right`.
6. **Apples-to-apples `bench.sh` timing & flag parity (`src/Main.purs`, `bench.sh`):** CLI `bench` measures the in-process RAM loop via `Node.Process.uptime` (`loop_ms=...`) across all 6 backends so C `libpng`, Go `image/png`, and PureScript backends all report in-process RAM loop time alongside total process `wall=` time; `libpng_bench` honors `BENCH_FILTER` via `png_set_filter`; `go_bench` honors `BENCH_LEVEL` (`0 -> png.NoCompression`, `1 -> png.BestSpeed`, `6 -> png.DefaultCompression`).
7. **Mutation & multi-block coverage (`test/Test/Main.purs`, `test/interop.mjs`):** added 91 targeted PureScript assertions and 18 interop regressions, closing all 15 previously-surviving mutation blind spots (`19/19` non-equivalent mutants killed) and exercising multi-block DEFLATE (`> 65,535` filtered bytes) and 32 KiB LZ77 window wraparound.

## 4. Deterministic PNG Compression Size Parity (Level 6, Adaptive Filtering)

| Synthetic Fixture | Raw Pixel Bytes | `purs-lodepng` (all 6 backends) | C `libpng` (`-lpng16`) | Go `image/png` | Delta vs `libpng` |
| --- | ---: | ---: | ---: | ---: | ---: |
| `128x128` RGBA8 gradient (`bench.sh`) | 65,536 B | **2,480 B** | 2,480 B | 2,880 B | **0 B (0.00%)** |
| `128x96` RGBA8 gradient (`interop.mjs`) | 49,152 B | **1,985 B** | 1,988 B | N/A | **-3 B (-0.15%)** |
| `64x64` RGBA8 gradient, `filter=paeth` (`bench.sh`) | 16,384 B | **822 B** | 848 B | 1,026 B | **-26 B (-3.07%)** |
| `19x13` RGBA16 Adam7 (`test.sh`) | 1,976 B | **722 B** | 798 B | N/A | **-76 B (-9.52%)** |

## 5. Codebase Size (LOC) vs Upstream Reference Implementations

| File / Component | Lines (`wc -l`) | Role |
| --- | ---: | --- |
| `src/Codec/PNG/Types.purs` | 437 | Color types, interlace, filter strategies, `Transparency`, `PngError`, overflow-safe geometry |
| `src/Codec/PNG/Chunks.purs` | 565 | Signature, chunk parser/emitter, CRC-32 validation, ordering rules, `IHDR`/`PLTE`/`tRNS`/`IDAT`/`IEND` |
| `src/Codec/PNG/Filter.purs` | 287 | Paeth predictor, all 5 unfilters/filters, overflow-safe early-exit minimum-sum adaptive selector |
| `src/Codec/PNG/Adam7.purs` | 224 | Full 7-pass Adam7 interlace/deinterlace for byte-aligned and sub-byte 1/2/4-bit images |
| `src/Codec/PNG/Pixel.purs` | 687 | Palette/tRNS/byte-range validation, safe sub-byte bit-packing, `toRGBA8`, and lossless `toRGBA16` |
| `src/Codec/PNG.purs` | 198 | Public PNG encoder/decoder facade with bounded inflate and full encode validation |
| **PNG layer subtotal (`Codec.PNG.*`)** | **2,398** | Complete zero-FFI PNG encoder + decoder |
| **Bundled DEFLATE/zlib/CRC-32 (`Codec.Deflate.*`)** | **2,293** | Pure RFC 1951 (with bounded inflate) + RFC 1950 + CRC-32 + Adler-32 |
| **Total standalone zero-FFI codec** | **4,691** | Self-contained pure PureScript PNG + zlib + DEFLATE + CRC-32 |
| `src/Main.purs` | 447 | Cross-backend CLI (`info`, `decode`, `decode16`, `encode`, `reencode`, `bench` with `loop_ms`) |
| `test/Test/Main.purs` | 1,495 | Pure PureScript conformance, security, mutation-hardened, and deterministic digest suite |
| `test/interop.mjs` + `test/libpng_oracle.c` | 801 | 5-oracle external interop, multi-block noise, bomb/overflow probes, and truncation/bit-flip fuzzing |

Compared against upstream `lvandeve/lodepng` (`lodepng.cpp` + `lodepng.h` is ~8,700 LOC of C/C++ including its built-in zlib/DEFLATE) and `libpng` + `zlib` (~65,000+ LOC of C), the entire standalone pure PureScript PNG + zlib + DEFLATE codec is **4,691 LOC** (~1.9x smaller than `lodepng`, ~14x smaller than `libpng` + `zlib`).

## 6. Benchmarking Readiness

`./bench.sh` runs apples-to-apples in-RAM round-trips (`encode -> decode -> CRC-32 verify`) with zero per-iteration disk I/O across:
- Native C `libpng` (`-O3 -lpng16`, honoring `BENCH_LEVEL` and `BENCH_FILTER` via `png_set_filter`)
- Native Go stdlib `image/png` (honoring `BENCH_LEVEL` via `png.NoCompression` / `png.BestSpeed` / `png.DefaultCompression`)
- All 6 PureScript backends (`purust --release`, `gopurs`, `purjs --dev`, `purs` JS, `phpurs --dev`, `pypurs`), each timing the in-process RAM loop via `Node.Process.uptime` (`loop_ms`) alongside total process `wall=` time.

Smoke-tested end-to-end across `BENCH_LEVEL=0 BENCH_FILTER=none`, `BENCH_LEVEL=6 BENCH_FILTER=none`, `BENCH_LEVEL=6 BENCH_FILTER=paeth`, `BENCH_LEVEL=6 BENCH_FILTER=adaptive`, and invalid `BENCH_LEVEL=9` rejection (`exit=2`). Wall-time timings are intentionally excluded because this workspace ran concurrently under shared 12-agent CPU load; run `BENCH_ITERS=20 ./bench.sh` on a quiet machine for reproducible timings.

## 7. Key Compiler & Optimization Findings

Full standalone reproducers, generated JS/Go/Rust/PHP/Python extracts, and exact line counts are documented in [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md). Headline findings:

1. **New compiler correctness bug in `purjs --release` (`purjs 1.0.2`):** tail-position `if/else` chains ending in `ST.for` inside `Unit`-returning `ST` functions (`emitFilteredRow`) have both `else` and `return;` dropped, causing silent fallthrough (`164/325` failures; `purjs --dev` passes `325/325`). Verified with a 24-LOC standalone reproducer.
2. **Confirmed compiler bug in `phpurs --release` (`phpurs 1.4.1`):** `__ed_` inliner drops the true-branch literal on Stored DEFLATE blocks (`4/325` failures; `phpurs --dev` passes `325/325`).
3. **Highest-leverage shared PNG hot-loop gap:** `Data.Array.ST.Partial.peekImpl` / `pokeImpl` is un-inlined in `purust`, `gopurs`, `purjs`, and `phpurs` (only `pypurs` inlines it). In `purust --release`, `peekImpl` causes `STArray` mutex lock-hoisting to abort on Filters 1..4 (`Sub`, `Up`, `Average`, `Paeth`), regressing Paeth unfiltering from raw `Vec<i32>` access to 4 mutex lock/unlock cycles + 3 `Arc` clones per pixel byte.
4. **Severe `purust --release` codegen explosion in `Codec.PNG.Pixel`:** multiplicative 3-way slice cloning x 2-way `STArray` lock-hoisting across every `(colorType, bitDepth)` branch inflates generated Rust while still acquiring the `STArray` mutex per scanline and re-borrowing loop-invariant `img.transparency` per pixel.
5. **Other notable backend gaps:** per-scanline nested closure allocation (`_cap_N` / `_effN`) and redundant 32-bit sign-wrap on `& 255` byte math in `pypurs`; float-cast `Int` multiplication in `pypurs` and `phpurs`; per-pixel IIFE in `purjs` `scoreRowFilter`; and transitive `Node.Stream` forcing `--threaded` atomics in `purust` CLIs.
