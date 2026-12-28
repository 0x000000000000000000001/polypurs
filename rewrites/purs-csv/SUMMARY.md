# `purs-csv` Rewrite Summary

Zero-FFI PureScript 0.15 RFC 4180 and BurntSushi `rust-csv` (`csv-core` + `csv`) compatible streaming CSV parser and writer.

## Test Counts & Deterministic Oracle Verification

All validation is driven by deterministic conformance suites, chunk-boundary invariance invariants, randomized round-trip fuzzing, and 3-way differential oracles:

| Suite | Cases | Status | Deterministic Digest / Result |
|---|---:|---|---|
| RFC 4180 Core Conformance (`src/Csv/Suite.purs` Sec. 1) | 20 | PASS | 20/20 |
| Empty Inputs, Blank Lines, Empty Fields & Trailing Delimiters (Sec. 2) | 24 | PASS | 24/24 |
| Quoting, Escaping & Malformed Quotes: Forgiving vs Strict (Sec. 3) | 29 | PASS | 29/29 |
| Custom Delimiters, Custom Terminators & Quoted Newline Normalization (Sec. 4) | 16 | PASS | 16/16 |
| Flexible vs Strict Field Counts & Error Positions (Sec. 5) | 14 | PASS | 14/14 |
| Comments (`#`, `%`, mid-field, quoted, line numbers) (Sec. 6) | 12 | PASS | 12/12 |
| Whitespace Trimming (`TrimNone`, `TrimHeaders`, `TrimFields`, `TrimAll`) (Sec. 7) | 14 | PASS | 14/14 |
| Header Indexing & Map/Assoc Lookup (Sec. 8) | 10 | PASS | 10/10 |
| UTF-8 Multibyte (2/3/4-byte), BOM, Invalid UTF-8 & NUL Bytes (Sec. 9) | 18 | PASS | 18/18 |
| Writer & `QuoteStyle` (`Necessary`, `Always`, `NonNumeric`, `Never`) (Sec. 10) | 20 | PASS | 20/20 |
| Streaming Chunk-Boundary (1..64 B) & `readRecordStep` Invariance (Sec. 11) | 16 | PASS | 16/16 |
| Large 5,000-Row Multi-Chunk Streaming Parity (1 KiB / 4 KiB / 64 KiB) (Sec. 13) | 2 | PASS | 2/2 |
| Deterministic PRNG Randomized Round-Trip Fuzzing incl. `WriteAny` (`parse(write(rows)) == rows`) (Sec. 12) | 250 | PASS | 250/250 |
| Adversarial Regressions, RFC 3629 Boundaries, `Terminator.Any` / BOM / Writer Pos & API Coverage (Sec. 14) | 32 | PASS | 32/32 |
| **Core PureScript Suite Subtotal (`spago test` / `Main selftest`)** | **477** | **PASS** | **`digest=38e38c75`** |
| 2.07 MB (30,000 rows, 180,000 fields) Streaming Parity (64 KiB vs 4 KiB) | 2 | PASS | `digest=ae794a10` |
| 3-Way Differential Oracle: Fixtures (`rfc4180_complex.csv`, `semi_comments.csv`) vs Python C `_csv` & Go `encoding/csv` | 3 | PASS | 3/3 |
| 3-Way Differential Oracle: Randomized Strict RFC 4180 vs Python `_csv` & Go `encoding/csv` | 100 | PASS | 100/100 |
| 2-Way Differential Oracle: Forgiving/Malformed Quotes vs Python C `_csv` | 50 | PASS | 50/50 |
| 2-Way Differential Oracle: Strict RFC 4180 Rejection vs Go `encoding/csv` | 15 | PASS | 15/15 |
| CLI Adversarial Probes (RFC 8259 control-char JSON, raw non-UTF-8 binary parse, strict `Utf8Error`, unknown subcommand exit 2) | 4 | PASS | 4/4 |
| **Total Independent Deterministic Checks (`./test.sh`)** | **651** | **PASS** | **Exit 0** |

Mutation verification (isolated copy in `/tmp`, removed after run): **17/17 non-equivalent mutants killed (0 survived)** across `Core.purs`, `Reader.purs`, `Writer.purs`, `Utf8.purs`, `Types.purs`, and `Digest.purs`.

## Cross-Backend Parity Matrix (`./test-backends.sh --release`)

All 6 installed PureScript backends compile cleanly and produce bit-exact identical output across the 477-case suite (`digest=38e38c75`), fixture strict parse/stream/roundtrip (`digest=fe57695f`), `semi_comments.csv` (`semi-comment-norm`), raw non-UTF-8 binary `parse` (`bytes=5`, `digest=eb5c2377`), strict non-UTF-8 `dump-json` (`exit 1`), control-character RFC 8259 `dump-json`, unknown subcommand / `--help` (`exit 2`), and the 10,000-row / 60,000-field 4 KiB streaming stress test (`digest=5f1c9106`):

| Backend | Version | Profile | Selftest (477) | Fixture Parse/Stream/RT | Raw Binary / CLI Probes | 10k-Row Stream Stress | Artifact Size | Notes |
|---|---|---|---|---|---|---|---|---|
| `purs` JS (Oracle) | `0.15.15` (Node `v24.8.0`) | default | `38e38c75` | `fe57695f` | `eb5c2377` / exact | `5f1c9106` | ESM `output/` | Reference oracle |
| `purjs` | `1.0.2` | `--release` | `38e38c75` | `fe57695f` | `eb5c2377` / exact | `5f1c9106` | `628` LOC `Csv.Core` | 13/13 `STRef`s unboxed to `let`; 0 `bindST` |
| `gopurs` | `1.8.0` (Go `1.27.0`) | `--release` | `38e38c75` | `fe57695f` | `eb5c2377` / exact | `5f1c9106` | `4.8 MB` native | 0 `bind_`, 0 `Rebox`; `--dev` has `O(N*L)` `unsafeIndex` bug |
| `purust` | `1.1.0` (rustc `1.96.0`) | `--release` | `38e38c75` | `fe57695f` | `eb5c2377` / exact | `5f1c9106` | `4.0 MB` native | 0 `Control_Bind_bind` (`2,810` LOC `Csv.Core`); auto `--threaded` + per-byte `classes.clone()` |
| `phpurs` | `1.4.1` (PHP `8.5.4`) | `--release` | `38e38c75` | `fe57695f` | `eb5c2377` / exact | `5f1c9106` | `4.2 MB` bundle | 0 `bindST`; `STRef`s remain `(object)["value"=>...]` |
| `pypurs` | `1.0.0` (Python `3.13`) | `--release` | `38e38c75` | `fe57695f` | `eb5c2377` / exact | `5f1c9106` | `1.3 MB` bundle | 0 `_fn` pyramid; `STRef`s remain `_rt.Ref(...)` |

Result: **6/6 backends 100% bit-exact in `--release`**.

## LOC Count vs Upstream BurntSushi `rust-csv`

| Component | File(s) | Lines |
|---|---|---:|
| Core Library: Types & `ByteRecord` | `src/Csv/Types.purs` | 319 |
| Core Library: Table-Driven Byte DFA (`csv-core`) | `src/Csv/Core.purs` | 834 |
| Core Library: Streaming & Header Reader | `src/Csv/Reader.purs` | 591 |
| Core Library: Streaming & Batch Writer | `src/Csv/Writer.purs` | 341 |
| Core Library: RFC 3629 UTF-8 & Numeric Classifier | `src/Csv/Utf8.purs` | 238 |
| Core Library: Cross-Backend 32-bit FNV-1a / Adler-32 | `src/Csv/Digest.purs` | 182 |
| Core Library: Public Facade | `src/Csv.purs` | 121 |
| **Core Library Total (Zero Manual FFI)** | `src/Csv*.purs` (excl. `Suite`) | **2,626** |
| CLI Entry Point | `src/Main.purs` | 378 |
| PureScript Conformance, Regression & Fuzz Suite | `src/Csv/Suite.purs`, `test/Test/Main.purs` | 1,730 |
| External Differential Oracles (Python + Go) | `test/diff_oracle.py`, `test/go_oracle/main.go` | 420 |
| **Project Total** | All source & test files | **5,154** |

Comparison with upstream BurntSushi `rust-csv` (`csv-core` + `csv` crate, excluding serde derive macros and doc-tests): upstream `csv-core` (~1,700 LOC Rust) + `csv` reader/writer/records/errors (~4,500 LOC Rust) totals ~6,200 LOC Rust. Our pure zero-FFI PureScript core library covers the streaming byte DFA, `ByteRecord`/`StringRecord`, RFC 3629 UTF-8 validation, flexible/strict validation, headers, comments, trimming, and full `QuoteStyle` writer in **2,626 LOC** (with zero manual FFI).

## Key Compiler Findings Highlighted (see `COMPILER_BOTTLENECKS.md`)

1. **PBO `maxHeuristicInlineWeight = 1200` ST-Flattening Cliff (all 5 optimizing backends):** Multi-state `ST.run do` DFAs exceeding 1,200 AST nodes block `Control.Bind.bind bindST` reduction, collapsing all 5 backends to 14-deep closure pyramids and boxed refs. Converting to a 63-entry table-driven DFA dropped below the cliff, cutting `purjs` LOC by `56.7%`, `purust` LOC by `59.4%`, and eliminating `100%` of unfused `bindST` calls and `198` Go `Rebox`/`unsafePartial` calls.
2. **`gopurs --release` Cold-Branch Codegen Bug (`ControlExprs.purs:815-865`):** `resolveColdBranchLocals` omits `context.directEffects`, emitting an undeclared identifier (`undefined: pushOne__3468630271_26_41`) when a lifted local ST helper is called inside an outlined branch.
3. **`gopurs --dev` $O(N \times L)$ `Array.unsafeIndex` Boxing Bug:** Inside `ST.for`, `gopurs --dev` wraps packed `[]int64` via `r_.ArrayValues(r_.IntArray(__cap_0))` on every byte read (~65 GB allocation on a 680 KB stream).
4. **`purust --release` Per-Byte `Arc::clone()` + Unintended `--threaded`:** `scanUnquotedRun` clones `classes: &UnknownType` on every byte inside the loop while `Node.FS.Sync` transitively pulls `Node.Stream`, auto-enabling atomic `Arc` refcounting across the whole binary.
5. **`gopurs --release` Hot-Guard Cold Outlining:** The 99.99%-hot `else` branch of `ST.while` (`p < endPos`) is outlined into a cross-package call passing `posRef`, causing `STRef` escape.
6. **`Node.Process.argv`, `Node.FS.Sync.readTextFile UTF8`, & `Data.String.CodeUnits` Divergences:** `gopurs`/`phpurs` expose user args at index 1 vs index 2 in `purjs`/`purust`/`pypurs`; `FS.readTextFile UTF8` replaces invalid UTF-8 with U+FFFD on JS/Rust/Python while passing raw bytes through on Go/PHP (fixed in `Main.purs` by using `FS.readFile` + `Node.Buffer.toArray`); `purust` `CodeUnits` uses Unicode scalars (`s.chars()`) rather than UTF-16 code units.

## Benchmark Script

`./bench.sh [iters]` is ready for a quiet sequential run (automatically detecting stale build artifacts when any file under `src/` is newer), deterministically generating a 4 MB (60,000-row, 360,000-field) mixed ASCII/quoted/multiline/UTF-8 CSV corpus and comparing all 6 PureScript backends (full parse + 64 KiB streaming parse) against native Go `encoding/csv` and Python C `_csv`.

## Git Commit Log

- `f47e4b3` `feat: initial zero-FFI streaming CSV DFA core, reader, writer, UTF-8, and digest`
- `adfb05f` `feat: add 445-case RFC 4180 / rust-csv conformance suite, round-trip fuzzer, and CLI`
- `c3ed6d5` `feat: table-driven DFA, 3-way differential oracle, 6-backend parity harness, and bottleneck report`
- `0ce2a26` `docs: add SUMMARY.md with exact test counts, 6-backend matrix, and LOC breakdown`
- `d1c7cb5` `fix: harden CLI raw bytes/JSON/argv, DFA edge cases, UTF-8 bounds, and add 32 regression tests`
- Final commit updates `README.md`, `SUMMARY.md`, and `COMPILER_BOTTLENECKS.md` with hardened verification numbers.
