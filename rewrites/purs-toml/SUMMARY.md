# `purs-toml` Summary Report

Pure zero-FFI PureScript 0.15 rewrite of TOML v1.0.0 parsing and encoding (targeting `pelletier/go-toml` in `polypurs/README.md`), validated against the official upstream `toml-lang/toml-test` v1.0.0 conformance suite (commit `96fd088448ec0f4d9f061c730ed7854399c46faf`), Python 3.12 stdlib `tomllib`, and upstream `pelletier/go-toml/v2`, and cross-verified across 6 PureScript compilation backends.

---

## 1. Conformance & Test Results

- **Official upstream `toml-lang/toml-test` v1.0.0 (`files-toml-1.0.0`, 925 checks total):**
  - Valid decoder tests: **208 / 208 passed (100.0%)**
  - Invalid rejection tests: **509 / 509 passed (100.0%)**
  - Encoder round-trip tests: **208 / 208 passed (100.0%)** with independent Python 3.12 stdlib `tomllib` semantic verification (**208 / 208 passed**) and sign-preserving `-0.0` float comparison in `test/run_toml_test.py`.
  - Verified both via single-process batch runner (`test/run_toml_test.py`) AND directly via the compiled upstream Go `toml-test` binary (`-decoder` and `-encoder`) against `purs` JS, `gopurs` (`--release`), and `purust` (`--release`).
- **PureScript unit, multi-type, adversarial DoS & mutation-regression suite (`test/Test/Main.purs`):**
  - **94 / 94 passed (100.0%)** on `purs` JS, `purjs`, `gopurs`, `purust`, and `pypurs` (all executed automatically in `./test-backends.sh`).
  - On `phpurs`: **93 / 94 passed** with `php -d precision=-1` (exposing a compiler bug where `phpurs` emits `0.0` for the PureScript `-0.0` source literal; see [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md)) and **92 / 94 passed** under default PHP `precision=14` (additionally catching float64 truncation of `-3.141592653589793`).
  - Covers `Int64` extremes (`-2^63`, `2^63-1`) and overflow rejection across dec/hex/oct/bin, IEEE-754 specials and direct string formatting assertions (`-0.0`, `-3.141592653589793`, `inf`, `-inf`, `nan`), strict RFC 3629 UTF-8 byte validation, Unicode escapes & surrogate rejection, multiline basic/literal CRLF preservation and bare-CR rejection, Gregorian leap years & sub-nanosecond truncation, TOML 1.0 table/implicit-to-dotted/inline-table rules, canonical `[[table]]` array-of-tables and empty-table encoding, tagged JSON escapes (`\/`, UTF-16 surrogate pairs) and full RFC 3339 date/time/offset range validation, 256-level nesting depth guards across arrays, inline tables, dotted keys, standard/array table headers, combined paths, and tagged JSON (tested up to 2,000 segments in `Test.Main` and 5,000 segments via CLI across all 6 backends), a 1,500-key document round-trip, and a 12,000-char basic string round-trip.
- **Mutation testing verification:**
  - All 5 mutants that previously survived Stage 2 adversarial review (`M01` `-0.0` float formatting, `M03` `TkImplicit -> TkDotted` promotion, `M10` CRLF preservation in multiline basic strings, `M11` JSON `\/` escape decoding, `M12` `[[table]]` array-of-tables header emission) were re-injected and confirmed **100% KILLED** (`M01` killed by both `Test.Main` and `run_toml_test.py`; `M03`, `M10`, `M11`, `M12` killed by `Test.Main`), bringing total kill rate on the 13-mutant suite to **13 / 13 (100%)**.
- **Bidirectional parity vs upstream `pelletier/go-toml/v2` (`v2.2.4`):**
  - **0 diff** on the 37.7 KB `test/fixtures/bench-large.toml` fixture (`37,741` bytes), and `bench.sh` verifies identical positive checksum (`checksum=38026` per iteration) across all 6 PureScript backends while rejecting parse-error sentinels.

---

## 2. Cross-Backend Verification Matrix

All 6 backends compiled the exact same pure PureScript source tree (`src/`) with zero manual FFI. Both `run_toml_test.py` (`output_sha256_prefix`) and `shasum -a 256` of the `--dump` file compute the identical SHA-256 prefix over the combined decode + encode + raw-TOML output stream.

| Backend | Official `toml-test` v1.0.0 (925 checks + 208 `tomllib`) | Output & Dump SHA-256 Prefix | 37.7 KB Large Round-Trip SHA-256 | Unit & Regression Suite (`Test.Main`) | Artifact Size | Parity Status |
|---|---:|---|---|---|---|---|
| **`purs` 0.15.15 JS** (official oracle) | **925 / 925** (208V / 509I / 208E) | `b339e2bb843d9513` | `5c6a2351135f441c` | **94 / 94** | 244 KB (`Toml*`+`Main` ESM) | Reference oracle |
| **`purjs` 1.0.2** | **925 / 925** (208V / 509I / 208E) | `b339e2bb843d9513` | `5c6a2351135f441c` | **94 / 94** | 227 KB (`Toml*`+`Main` ESM) | **EXACT byte-for-byte parity** |
| **`gopurs` 1.8.0** (dev & `--release`) | **925 / 925** (208V / 509I / 208E) | `b339e2bb843d9513` | `5c6a2351135f441c` | **94 / 94** | 3.8 MB native arm64 | **EXACT byte-for-byte parity** |
| **`purust` 1.1.0** (`--dev` & `--release`) | **925 / 925** (208V / 509I / 208E) | `b339e2bb843d9513` | `5c6a2351135f441c` | **94 / 94** | 2.6 MB (`--release`), 5.6 MB (`--dev`) | **EXACT byte-for-byte parity** |
| **`pypurs` 1.0.0** (Python 3.12) | **925 / 925** (208V / 509I / 208E) | `b339e2bb843d9513` | `5c6a2351135f441c` | **94 / 94** | 1.2 MB bundle (20,756 LOC) | **EXACT byte-for-byte parity** |
| **`phpurs` 1.4.1** (PHP 8.5 default) | **917 / 925** (204V / 509I / 204E) | `4f200eb9b0584e2e` | `5c6a2351135f441c` (`-d prec=-1`) | **92 / 94** | 4.0 MB bundle (87,595 LOC) | 3 documented `phpurs` bugs* |
| **`phpurs` 1.4.1** (`php -d precision=-1`) | **923 / 925** (207V / 509I / 207E) | `e503fe4b69f3e185` | `5c6a2351135f441c` | **93 / 94** | 4.0 MB bundle (87,595 LOC) | 2 remaining `phpurs` bugs* |

\* Documented `phpurs` compiler/stdlib bugs (not silently worked around, full repros in [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md)):
1. `phpurs` lowers `Ord String` (and `phpurs-prelude/src/Data/Ord.php`) using PHP's `<` / `>` operators instead of `\strcmp`, causing numeric strings `"01"` and `"1"` to compare equal inside `Data.Map` (`valid/key/numeric-08.toml`, 2 failures: 1 decoder + 1 encoder).
2. `phpurs-prelude/src/Data/Show.php` uses `(string)$n`, which truncates floats to 14 digits under PHP's default `precision=14` (6 `toml-test` failures + 1 `Test.Main` precision failure under default PHP; all pass with `php -d precision=-1`).
3. `phpurs/src/Phpurs/Printer/Expr.purs` prints PureScript float literals via `show n`, dropping the sign bit on `-0.0` literals and emitting `0.0` (1 `Test.Main` failure on `formatTomlFloat (-0.0)`, while runtime-parsed `-0.0` from TOML passes).

---

## 3. LOC Comparison vs Upstream `pelletier/go-toml/v2`

| Codebase | Scope | Lines of Code |
|---|---|---:|
| **`purs-toml` core library** (`src/Toml.purs`, `Value`, `Int64`, `Utf8`, `Parser`, `Encoder`) | Pure zero-FFI TOML v1.0.0 parser + encoder + Int64 + UTF-8 + RFC 3339 validators | **1,873 LOC** |
| **`purs-toml` tagged JSON adapter** (`src/Toml/Json.purs`) | Pure zero-FFI `toml-test` JSON codec (with depth & RFC 3339 guards) | **459 LOC** |
| **`purs-toml` CLI driver** (`src/Main.purs`) | CLI (`decode`, `encode`, `roundtrip`, `batch-*`, `bench`) | **151 LOC** |
| **`purs-toml` total `src/`** | Complete application | **2,483 LOC** |
| **`purs-toml` unit tests** (`test/Test/Main.purs`) | 94 unit, edge-case, mutation-regression, DoS-nesting & stress tests | **444 LOC** |
| **Upstream `pelletier/go-toml/v2`** (`686c980c`, all non-test `.go` excluding `cmd/` & `benchmark/`) | Full Go v2 library (parser, decoder, unmarshaler, marshaler, AST, edit) | **10,559 LOC** |

Per-file breakdown of `src/`:

- `src/Toml/Parser.purs`: 1,181 LOC
- `src/Toml/Json.purs`: 459 LOC
- `src/Toml/Value.purs`: 195 LOC
- `src/Toml/Int64.purs`: 181 LOC
- `src/Toml/Encoder.purs`: 152 LOC
- `src/Main.purs`: 151 LOC
- `src/Toml/Utf8.purs`: 137 LOC
- `src/Toml.purs`: 27 LOC

---

## 4. Key Compiler & Backend Findings (Summary)

Full details, generated-code excerpts, and minimal reproductions are documented in [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md):

1. **`mu` backtick infix precedence bug & `.mu-cache` `--spago-test` invalidation bug:** `mu` assigns backtick infix lower precedence than `infixl 10` (`(.|.)`), diverging from official `purs` 0.15.15; additionally, `.mu-cache` does not invalidate when switching between `--spago` and `--spago-test`.
2. **`phpurs` `Ord String`, `precision=14`, and `-0.0` literal bugs:** `Ord String` emits PHP `<` / `>` instead of `\strcmp`; `showNumberImpl` truncates floats under default `precision=14`; `Printer.Expr.printNumber` emits `0.0` for PureScript `-0.0` literals.
3. **Zero-arg `ST` recursion fails TCO across all 5 custom backends:** `loop :: ST r Unit` caused stack overflows on 19 KB files in `purs` JS, `purjs`, `phpurs`, and `pypurs`, and fell back to boxed closures / heap thunks in `gopurs` and `purust`; rewriting to `ST.while` + `tailRec` achieved native O(1)-stack loops across all 6 backends.
4. **PBO exponential continuation duplication in `parseHex4`:** 6 lines of chained `Maybe` binds expanded to 600 lines in `purjs`, 310 in `gopurs`, and 291 in `purust --dev` (while `purust --release` unboxed `Option<i64>` locally to 110 lines).
5. **Backend-specific scalar-replacement & pruning gaps:** `gopurs` boxes `STArray r Int` inside `ST.while` scalar replacement (`[]r_.Value{}` instead of `[]int64`); `purust --release` keeps `STRef r Boolean` boxed in `ST.while` and auto-enables `--threaded` (`Arc`) from `Node.FS.Sync`'s transitive `Node.Stream` import; `pypurs` keeps `_rt.Ref` wrappers and emits 32-bit wrap masks on bounded UTF-8 loop indices; `phpurs` (4.0 MB) and `pypurs` (1.2 MB) retain unused transitive modules due to module-level reachability pruning.

---

## 5. Git Commit Log

```
bd648dc fix: enforce nesting depth in key paths and JSON, validate RFC 3339 tagged JSON, and harden tests/harnesses
6826a94 docs: add SUMMARY.md with 925/925 toml-test scoreboard and 6-backend matrix
9f5753d feat: add 6-backend parity harness, go-toml/v2 benchmark script, and compiler bottleneck report
240647c refactor: convert ST and monadic parser loops to ST.while and tailRec for O(1) stack across all 6 backends
f2150ce feat: pure zero-FFI TOML v1.0.0 parser, encoder, and 925/925 toml-test suite
```
(Plus the final commit updating `test-backends.sh`, `bench.sh`, `SUMMARY.md`, `COMPILER_BOTTLENECKS.md`, and `README.md`.)
