# `purs-deflate` Rewrite Summary

Pure zero-FFI PureScript 0.15 rewrite of **RFC 1951 (DEFLATE)**, **RFC 1950 (zlib)**, and **RFC 1952 (gzip)** encoder and decoder targeting the `polypurs` Rewrite Benchmark Roadmap (`ebiggers/libdeflate` / `madler/zlib`).

## 1. Test Results (Deterministic Oracles)

| Suite | Command | Passed | Failed | Scope |
| --- | --- | --- | --- | --- |
| Pure PureScript conformance (`Test.Main`) | `./test.sh` | **215** | **0** | CRC-32 & Adler-32 vectors (including 6000x `0xFF` overflow boundary), bit reversal, Package-Merge Kraft-sum & max-length invariants (`maxBits = 7` and `15`), 2-level Huffman secondary table decode & truncation across all 8 bit alignments (`maxLen = 15`, hitting both secondary-prefix and secondary-table EOF guards), `buildDecodeTable` range/slice validation, empty/1-byte/RLE/overlapping (`dist = 1, 2, 3, 7`) copies, exact 32 KiB & 64 KiB boundaries (`32767..32769`, `65535..65537`), exact `dist = 32768 + len = 258` compression effectiveness & single-symbol `DistTree` decode, lazy-matching effectiveness (`L6 < L3`), incompressible PRNG fallback to Stored, levels `0..6`, modes `Auto`/`Stored`/`Fixed`/`Dynamic`, RFC 1951 `HLIT > 286` rejection, `HDIST = 31/32` (`libdeflate` parity) + decoded `dSym >= 30` rejection, Fixed invalid symbols `286/287` & distances `30/31`, Dynamic missing EOB (`litLens[256] = 0`), RLE code `16` at index `0`, RLE `16/17/18` overflow, RLE `16` crossing `HLIT -> HDIST`, empty `DistTree` match & 1-symbol unused code `1`, `inflateRawFrom` / `newBitReader` negative & past-end `startOffset` guards, rich RFC 1952 gzip headers (`FEXTRA`+`FNAME`+`FCOMMENT`+`FHCRC`), 2nd-member concatenated `FHCRC` (valid & corrupted, non-empty & empty fields), `CM != 8`, truncated `FEXTRA`/`FNAME`/`FCOMMENT`/`FHCRC`, and malformed-stream rejection checks. Aggregate digest: `5a02fc5c`. Kills 21/21 targeted single-point codec mutants. |
| Bidirectional interop (`test/interop.mjs`) | `./test.sh` | **309** | **0** | Bit-exact SHA-256 bidirectional parity against Node.js `zlib` (`deflateRaw`/`inflateRaw`/`deflate`/`inflate`/`gzip`/`gunzip`, levels 0/1/6/9 + strategies `DEFAULT`/`FILTERED`/`HUFFMAN_ONLY`/`RLE`/`FIXED`), `/usr/bin/gzip` (`-1`, `-6`, `-9`, `-dc`), and `/opt/homebrew/bin/libdeflate-gzip` (`-1`, `-6`, `-12`) / `libdeflate-gunzip` across 19 edge cases, all 7 encoder levels (`0..6`), 5 real-world corpora (up to 2.1 MiB), `HDIST = 31/32` parity vs `libdeflate-gunzip`, `inflateRawFrom` bounds, truncation at every prefix byte, and bit-flip integrity fuzzing. |
| CLI end-to-end (`Main`) | `./test.sh` | **18** | **0** | 7 happy-path checks (`compress`/`decompress` for `gzip`, `zlib`, and `raw` + `checksum` on `octopurs/README.md`, verified byte-for-byte via `cmp -s` against `/usr/bin/gzip -dc` and `/opt/homebrew/bin/libdeflate-gunzip -c`) + 11 strict validation & error exit-code checks (corrupt gzip/zlib/raw exit `1`; unknown subcommand, leading bogus arg, invalid format, out-of-range/unparseable level, invalid mode, invalid bench iters exit `2`; `--help` exits `0`). |
| Cross-backend parity (`./test-backends.sh`) | `./test-backends.sh` | **6 / 6 backends** | **0** (1 known `--release` bug in `phpurs`) | Bit-exact `Test.Main` digest (`5a02fc5c`), bit-exact CLI gzip output (`19673` bytes, CRC-32 `96e3450a`, round-trip CRC-32 `535cd5de`), and 8/8 CLI error exit-code checks verified across all 6 backends. |

**Total deterministic checks passing on oracle:** `215 + 309 + 18 = 542` assertions (`0` failures), plus `6` cross-compiled backend verifications.

## 2. Cross-Backend Verification Matrix

| Backend | Profile | `Test.Main` (`215` tests) | Digest | CLI (`octopurs/README.md`, L6 gzip + 8 error-exit checks) | Status |
| --- | --- | --- | --- | --- | --- |
| `purs` JS (`0.15.15`) | standard | `PASS=215 FAIL=0` | `5a02fc5c` | `out=19673 crc32=96e3450a` (`cmp -s` + 8/8 exit codes OK) | **PASS (oracle)** |
| `purjs` (`1.0.2`) | `--release` | `PASS=215 FAIL=0` | `5a02fc5c` | `out=19673 crc32=96e3450a` (`cmp -s` + 8/8 exit codes OK) | **PASS (bit-exact)** |
| `gopurs` (`1.8.0`) | `--release` | `PASS=215 FAIL=0` | `5a02fc5c` | `out=19673 crc32=96e3450a` (`cmp -s` + 8/8 exit codes OK) | **PASS (bit-exact)** |
| `purust` (`1.1.0`) | `--release --no-gpu` | `PASS=215 FAIL=0` | `5a02fc5c` | `out=19673 crc32=96e3450a` (`cmp -s` + 8/8 exit codes OK) | **PASS (bit-exact)** (note: `purust` E0382 bug documented in `COMPILER_BOTTLENECKS.md`) |
| `phpurs` (`1.4.1`) | `--dev` | `PASS=215 FAIL=0` | `5a02fc5c` | `out=19673 crc32=96e3450a` (`cmp -s` + 8/8 exit codes OK) | **PASS (bit-exact)** |
| `phpurs` (`1.4.1`) | `--release` | `PASS=180 FAIL=35` | `7cac0511` | N/A (Dynamic blocks pass; Stored blocks miscompiled) | **KNOWN COMPILER BUG** (`__ed_` inliner drops true-branch literal; see `COMPILER_BOTTLENECKS.md`) |
| `pypurs` (`1.0.0`) | `--release` (Python 3.12) | `PASS=215 FAIL=0` | `5a02fc5c` | `out=19673 crc32=96e3450a` (`cmp -s` + 8/8 exit codes OK) | **PASS (bit-exact)** |

## 3. Compression Ratio Parity (Deterministic, Level 6 Gzip)

| Corpus | Raw Size | `purs-deflate` (L6) | Node.js `zlib` (L6) | Delta vs `zlib` |
| --- | --- | --- | --- | --- |
| `octopurs/README.md` (Markdown + PS) | 49,980 B | 19,673 B (39.4%) | 19,660 B (39.3%) | +13 B (+0.07%) |
| `purs-deflate` PureScript sources | 87,582 B | 19,471 B (22.2%) | 19,359 B (22.1%) | +112 B (+0.58%) |
| `/usr/bin/gzip` (Mach-O binary) | 171,728 B | 47,833 B (27.9%) | 47,794 B (27.8%) | +39 B (+0.08%) |
| Structured JSON (`json-200kb`) | 219,264 B | 18,243 B (8.3%) | 17,630 B (8.0%) | +613 B (+3.48%) |
| Mixed 2.1 MiB corpus (`multi-mb-2.1MiB`) | 2,068,700 B | 957,856 B (46.3%) | 948,906 B (45.9%) | +8,950 B (+0.94%) |

For reference on `octopurs/README.md` at level 6: native `libdeflate-gzip -6` produces `19,553` B, `node-zlib -6` produces `19,660` B, system `/usr/bin/gzip -6` produces `19,670` B, and `purs-deflate` L6 produces `19,673` B.

## 4. Codebase Size (LOC) vs Upstream Reference Implementations

| File / Component | Lines (`wc -l`) | Role |
| --- | --- | --- |
| `src/Codec/Deflate/Types.purs` | 93 | Structured `DeflateError`, `BlockMode`, `DeflateOptions`, `Format` |
| `src/Codec/Deflate/Checksum.purs` | 98 | ISO 3309 CRC-32 & overflow-safe chunked Adler-32 |
| `src/Codec/Deflate/Tables.purs` | 178 | RFC 1951 length/distance/fixed tables + O(1) encoder code maps |
| `src/Codec/Deflate/BitStream.purs` | 265 | LSB-first `BitReader` (bounds-safe, exact rewind) & `BitWriter` |
| `src/Codec/Deflate/Huffman.purs` | 474 | Canonical codes, 2-level lookup table decoder, Package-Merge builder |
| `src/Codec/Deflate/Inflate.purs` | 299 | RFC 1951 inflater (stored, fixed, dynamic with `HDIST` 1..32, overlapping copies) |
| `src/Codec/Deflate/Deflate.purs` | 701 | RFC 1951 deflater (LZ77 hash chains, lazy matching, optimal block selection) |
| `src/Codec/Deflate/Zlib.purs` | 105 | RFC 1950 zlib framing & validation |
| `src/Codec/Deflate/Gzip.purs` | 262 | RFC 1952 gzip framing, optional headers, concatenated members |
| `src/Codec/Deflate.purs` | 15 | Public facade exports |
| **Core zero-FFI codec subtotal** | **2,490** | Complete RFC 1950 + 1951 + 1952 encoder + decoder |
| `src/Main.purs` | 298 | Cross-backend CLI (`compress`, `decompress`, `checksum`, `bench`) with strict arg validation |
| `test/Test/Main.purs` | 1,010 | Pure PureScript conformance, adversarial edge-case, and deterministic digest suite |
| `test/interop.mjs` | 471 | Node `zlib` + system `gzip` + `libdeflate` differential oracle |

Compared against upstream C implementations (`madler/zlib` core deflate/inflate/crc/adler/trees/inftrees/inffast is ~10,000+ LOC of C; `ebiggers/libdeflate` `lib/` core + arch code is ~14,000+ LOC of C), the entire pure zero-FFI PureScript codec is **2,490 LOC** (~4x to ~6x smaller while covering all three RFCs end-to-end with optimal Package-Merge trees and 2-level table decoding).

## 5. Benchmarking Readiness

`./bench.sh` has been normalized for apples-to-apples comparisons:
- **Section 1 (default):** runs ALL codecs in-process over RAM buffers (zero fork/exec or temp-file I/O per iteration, full gzip compress + decompress + CRC-32 round-trip check), covering native `libdeflate` (C via `libdeflate.h`), system `zlib` (C via `-lz`), Node.js `zlib` (C binding), and all 6 PureScript backends (`purust --release`, `gopurs`, `purjs`, `purs JS`, `phpurs --dev`, `pypurs`).
- **Section 2 (opt-in via `BENCH_INCLUDE_CLI=1`):** separates CLI subprocess measurements (`libdeflate-gzip`/`gunzip`, `/usr/bin/gzip`) from in-process timings.
- Strictly validates `BENCH_LEVEL` in `0..6` and `BENCH_ITERS >= 1`, and ensures both `output/Main/index.js` and `.build/*` artifacts exist.

`BENCH_ITERS=1 BENCH_INCLUDE_CLI=1 ./bench.sh` and `BENCH_LEVEL=9` rejection have been smoke-tested end-to-end. Wall-time figures are intentionally omitted here because this workspace ran concurrently under shared CPU load; execute `./bench.sh` (e.g. `BENCH_ITERS=20 ./bench.sh`) on an unloaded machine for reproducible timings.

## 6. Key Compiler & Optimization Findings

Full code snippets, standalone reproducers, and generated Rust/Go/JS/PHP/Python extracts are documented in [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md). Headline findings:

1. **Three real compiler/FFI bugs found and reproduced minimally:**
   - `purust` (`--dev` and `--release`): `E0382` use-of-moved-value when a boxed `STRef.read` binding is used twice in one expression.
   - `phpurs --release`: effect-direct (`__ed_`) inliner drops the true-branch literal assignment before `goto __ed_X_end_branch_Y`, silently corrupting Stored block `BFINAL` bits (`35/215` failures; `phpurs --dev` passes `215/215`).
   - `gopurs`, `phpurs`, and `pypurs` (`Node.Process.setExitCode`): `setExitCode` updates module-local state that is never checked on normal exit, returning exit code `0` instead of the requested non-zero code (unlike Node.js and `purust`). Resolved in `purs-deflate` by using `Node.Process.exit'`.
2. **Highest-leverage shared optimization gap:** `Data.Array.ST.Partial.peekImpl` / `pokeImpl` is NOT lowered to direct indexing in `purust`, `gopurs`, `purjs`, or `phpurs` (only `pypurs` inlines it!).
3. **Additional high-impact bottlenecks:** inner-loop TLS/`Arc::clone` table re-fetches (`purust`) and `sync.Once` getters (`gopurs`), incomplete `STRef` scalarization (`gopurs`, `pypurs`, and `while`-condition refs in `purust`), per-symbol `Either` heap boxing (`purust`, `gopurs`), and transitive `Node.Stream` forcing `--threaded` atomics in `purust` CLIs using `Node.FS.Sync`.

## 7. Git Commit History

Recorded checkpoints prior to the final documentation refresh:

```text
5be9589 fix: harden CLI exit codes/validation, bounds checks, HDIST=31/32, tests, and bench
805edab docs: add SUMMARY.md with test counts, backend parity matrix, and LOC metrics
f4358be docs: add cross-backend parity/bench scripts and compiler bottleneck analysis
9f07396 test: add pure PS conformance suite, CLI, and Node/gzip/libdeflate interop suite
f54d439 feat: implement RFC 1951 inflate/deflate, RFC 1950 zlib, and RFC 1952 gzip codecs
8c9676a feat: add types, CRC32/Adler-32, RFC 1951 tables, bitstream, and canonical Huffman
370dcc1 chore: scaffold purs-deflate spago project
```
