# `purs-cmark`: Pure Zero-FFI PureScript CommonMark 0.31.2 + GFM Rewrite

A complete, pure PureScript 0.15 implementation of the **CommonMark 0.31.2** specification plus **GitHub Flavored Markdown (GFM)** extensions (tables, strikethrough, task list items, extended autolinks) with **zero manual FFI** in the core library.

This single rewrite targets four rows of the `polypurs` Rewrite Benchmark Roadmap:
- `league/commonmark` (PHP)
- `yuin/goldmark` (Go)
- `markedjs/marked` (JavaScript)
- `pulldown-cmark` (Rust)

---

## Conformance and Test Results

| Suite | Passed | Total | Pass Rate | Deterministic Checksum |
|---|---:|---:|---:|---|
| **Official CommonMark 0.31.2 `spec.json`** (all 26 sections) | **652** | **652** | **100.0%** | `6a6716-7b0e3` |
| **GFM Extensions + Spec Edge-Case Regression Suite** | **69** | **69** | **100.0%** | `28b75aa-78deb7` |
| **API / AST / Pathological DoS Stress Suite** | **19** | **19** | **100.0%** | `578a37-35d0a5` |
| **Combined Parity Suite (`--parity spec.json`)** | **740** | **740** | **100.0%** | `260f532-cbc299` |

### CommonMark 0.31.2 Coverage (26/26 sections, 652/652)
Tabs (11/11), Backslash escapes (13/13), Entity and numeric character references (17/17, full 2,125 WHATWG HTML5 named entities), Precedence (1/1), Thematic breaks (19/19), ATX headings (18/18), Setext headings (27/27), Indented code blocks (12/12), Fenced code blocks (29/29), HTML blocks types 1-7 (44/44), Link reference definitions with full Unicode 15.1 CaseFolding (27/27), Paragraphs (8/8), Blank lines (1/1), Block quotes (25/25), List items (48/48), Tight and loose lists (26/26), Inlines (1/1), Code spans (22/22), Emphasis and strong emphasis with Unicode 15.1 `P`/`S` punctuation and `Zs` whitespace (132/132), Links (90/90), Images (22/22), Autolinks (19/19), Raw HTML (20/20), Hard line breaks (15/15), Soft line breaks (2/2), Textual content (3/3).

### GFM Extension, Edge-Case, and Stress Coverage (69 + 19 = 88 tests)
- **Tables (GFM 4.10):** pipes, alignments (`left`, `center`, `right`, default), escaped pipes `\|`, escaped backslashes before pipes `\\|`, trailing escaped pipe vs backslash parity, link reference definitions preceding a table, no-pipe colon delimiters, inline formatting inside cells, uneven row padding/truncation, header-only tables, all 6 block interrupters (blockquote, ATX heading, fenced code, thematic break, HTML block, list), mismatched-column rejection.
- **Strikethrough (GFM 6.5):** `~` and `~~` delimiters, length-3+ exclusion, mismatched lengths, nesting inside emphasis/strong, `Del` flattening inside image `alt` text.
- **Task list items (GFM 5.3):** `[ ]`, `[x]`, `[X]` in tight, loose, nested, and ordered lists, newline after `[x]`, trailing space before nested sublist (`- [ ] \n  - sub`), invalid marker rejection (`[a]`, `[\t]`, escaped `\[x]`, missing whitespace).
- **Extended autolinks (GFM 6.9):** `www.`, `http://`, `https://`, `mailto:`, `xmpp:` (with optional resource), bare email addresses, all 8 trailing punctuation chars (`? ! . , : * _ ~`), preservation of trailing `'` and `"`, all 5 boundary chars (`( * _ ~ [`), unmatched-paren stripping, entity-like suffix stripping, real HTML5 entity (`&copy;`, `&amp;`, `&gt;`, `&lt;`) and backslash-escape isolation, post-inline boundary rejection (code spans, raw HTML, links), `ftp://user@example.com` non-linking, email trailing `-`/`_` rejection and `.` trimming, underscore domain validation, `Image` child autolinking AST check.
- **CommonMark 0.31.2 edge cases & limits:** blank lines inside blockquote HTML Block Type 4, empty list marker `-` after link reference definition, bare `\r` and `\r\n` line endings, surrogate/null/boundary numeric character references (`&#xD800;`, `&#xDFFF;`, `&#0;`, `&#x10FFFF;`, `&#x110000;`), 4-byte astral URI percent-encoding (`😀` -> `%F0%9F%98%80`), 2-codepoint HTML5 entities in `unescapeString` (dest, title, fenced info), 3-codepoint Unicode CaseFolding (`ﬃ` -> `ffi`), U+3000 ideographic whitespace, `<search>` Type 6 HTML block interruption, `</textarea>` Type 1 closing, and spec limits (32-paren link dest, 999-char link label, 63-char email domain label).
- **Selective API & linear-time DoS stress tests:** individual `renderHtmlWith` flags, `parseWith`/`renderBlocks`, 15K-char GFM table row, 12K-column GFM table, 2,500-delimiter `openersBottom` emphasis invalidation, 5,000 trailing GFM parens, 3,000 unclosed inline HTML comments / open tags / PIs / CDATA, 1,500 unmatched brackets + 1,000 links, and 150 distinct unmatched backtick run lengths.
- **Mutation verification:** 19/19 semantic mutations (covering Unicode `Zs`/`P`/`S`/CaseFolding, surrogates, 2-cp entities, bare `\r`, spec numeric limits, `<search>`, `</textarea>`, table interrupters, GFM trailing punct / boundaries / email rules / image autolinks, astral URI encoding, `Del` alt text) are killed by the parity suite.

---

## Cross-Backend Verification Matrix (6/6 Backends Verified)

All six installed PureScript backends compile the exact unmodified source and produce **bit-for-bit identical HTML output** across all 652 CommonMark spec tests, all 69 GFM/edge-case tests, all 19 API/AST/stress tests, the combined Unicode/GFM sample document (`./test-backends.sh`), and `bench/corpus.md` (115 KB) in both CommonMark (`hash=1a33ecc-f73559`) and GFM (`hash=26ba70c-a36e0e`) modes:

| Backend | Verified Profile | CommonMark 0.31.2 | GFM + Extra | Parity Checksum | Sample Render SHA-256 (prefix) | Binary Size | Notes |
|---|---|---:|---:|---|---|---|---|
| Official `purs` JS (oracle) | default | 652/652 | 69/69 + 19/19 | `260f532-cbc299` | `19ebad08fc79b5b9` | ESM JS | Reference oracle |
| `purjs` 1.0.2 | `--dev` & `--release` | 652/652 | 69/69 + 19/19 | `260f532-cbc299` | `19ebad08fc79b5b9` | ESM JS | Cleanest JS codegen |
| `gopurs` 1.8.0 | `--release` | 652/652 | 69/69 + 19/19 | `260f532-cbc299` | `19ebad08fc79b5b9` | 5.6 MB | `--dev` hits O(N^2) `r_.ArrayValues` bug (see `COMPILER_BOTTLENECKS.md`) |
| `purust` | `--dev` & `--release` | 652/652 | 69/69 + 19/19 | `260f532-cbc299` | `19ebad08fc79b5b9` | 5.4 MB | Full release optimization; 0 `unsafePartial` |
| `phpurs` 1.4.1 | `--dev` | 652/652 | 69/69 + 19/19 | `260f532-cbc299` | `19ebad08fc79b5b9` | PHP 8.4+ | `--release` hits `STArray.peek` fusion bug (see `COMPILER_BOTTLENECKS.md`) |
| `pypurs` 1.0.0 | `--dev` & `--release` | 652/652 | 69/69 + 19/19 | `260f532-cbc299` | `19ebad08fc79b5b9` | Python 3.13 | Requires Python 3.12+ |

---

## Architecture and LOC Comparison

### Repository Layout (`src/` and `test/`)

| File | LOC | Role |
|---|---:|---|
| `src/CMark.purs` | 32 | Public API (`parse`, `parseWith`, `renderBlocks`, `renderHtml`, `renderHtmlWith`, `renderGfmHtml`) |
| `src/CMark/AST.purs` | 89 | `Options`, `Block`, `Inline`, `Alignment`, `ListType`, `RefMap` |
| `src/CMark/Scanner.purs` | 617 | Code-point array scanning, line splitting, raw HTML recognizers (with quote-EOF memoization), link & autolink parsers |
| `src/CMark/Blocks.purs` | 1,470 | Two-phase CommonMark 0.31.2 block parser (arena tree, virtual tab columns, tight/loose lists, ref defs, iterative GFM tables & task lists) |
| `src/CMark/Inlines.purs` | 1,273 | CommonMark 0.31.2 inline parser (arena doubly-linked list, monotonic `openersBottom`, linear raw HTML/backtick/bracket memoization, raw-boundary GFM autolinks & strikethrough) |
| `src/CMark/Html.purs` | 383 | Buffered `STArray` HTML renderer, RFC-compliant URI percent-encoding, HTML escaping |
| `src/CMark/Unicode.purs` | 642 | Unicode 15.1 `P`/`S` punctuation ranges (335), `Zs` whitespace, full CaseFolding (1,504 entries) |
| `src/CMark/Entities.purs` | 740 | Complete WHATWG HTML5 named entities (2,125 entries), numeric character references, unescaping |
| **Total core library (`src/`)** | **5,246** | **(3,864 LOC core algorithm + 1,382 LOC generated Unicode/HTML5 tables)** |
| `test/Json.purs` | 260 | Zero-FFI JSON parser for `spec.json` |
| `test/GfmSpec.purs` | 493 | 69 GFM/CommonMark edge-case tests + 19 API/AST/DoS stress tests |
| `test/Main.purs` | 219 | CLI runner (`--spec`, `--parity`, `--render`, `--bench`, `--gfm-mode`) |
| **Total repo PureScript** | **6,218** | **Zero manual FFI files** |

### Comparison Against Upstream Reference Implementations

| Implementation | Language | Approximate Core LOC | Scope |
|---|---|---:|---|
| **`purs-cmark` (this repo)** | PureScript 0.15 (zero FFI) | **3,864** (+ 1,382 tables) | CommonMark 0.31.2 (652/652) + GFM (tables, strikethrough, task lists, autolinks) |
| `pulldown-cmark` | Rust | ~14,000 | CommonMark + GFM + footnotes + smart punctuation (pull parser) |
| `yuin/goldmark` | Go | ~12,000 | CommonMark + GFM + extensible AST/renderer |
| `league/commonmark` | PHP | ~15,000+ | CommonMark + GFM + full plugin/extension framework |
| `markedjs/marked` | JS/TS | ~3,500 | Regex-based Markdown + GFM (non-strict CommonMark) |

---

## Usage

```bash
# Run full CommonMark 0.31.2 (652 tests) + GFM/edge-case (69 tests) + API/AST/Stress (19 tests) via purjs
./test.sh

# Cross-compile and verify bit-for-bit parity across all 6 backends
./test-backends.sh

# Run quiet sequential benchmark on bench/corpus.md (115 KB, 10,634 lines)
./bench.sh --iters 20 --rounds 5
```

---

## Key Compiler Findings Summary

See [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md) for full reproduction snippets and generated code audits:
1. **`phpurs --release` miscompilation:** Effect-inlining `STArray.peek` omits the `Just` result assignment before `goto`, returning `null`.
2. **`gopurs --dev` O(N^2) hang:** `unsafePartial (Array.unsafeIndex)` inside `ST.for` emits `r_.ArrayValues(arr)` inside the loop, re-boxing 140K elements per iteration.
3. **`gopurs --release` OrdMap TCO emitter bug:** Transient `r_.OrdMapBeginInt` fusion replaces the loop return with `__ordTx.Finish()` while leaving the branch temporary `__tN` declared and assigned without any read, failing `go build` (`declared and not used: __t227`).
4. **Short-circuit `&&` + PBO rewrite-budget cliff:** `gopurs`, `phpurs --dev`, and `pypurs` eagerly evaluate the RHS of `&&` when PBO hits its per-binding rewrite budget on large functions (`parseInlines`), causing out-of-bounds panics/crashes and 6 closures per character in `gopurs --release`.
5. **`purust --release` hot-loop details:** Cleanly eliminates all `unsafePartial` and dynamic record lookups, but still clones `Arc<Vec<i32>>` per character in `findNextNonSpace` and spuriously enables `--threaded` (`Arc` instead of `Rc`) due to dead-code `Node.Stream` in `node-fs`.
6. **Cross-backend portability:** Recursive `ST` loops overflow call stacks unless written with `ST.for`/`ST.while`; `Node.Process.argv` arg offsets differ between (`purs` JS, `purjs`, `purust`, `pypurs`) and (`gopurs`, `phpurs`).

---

## Git Commit Log

```text
0cef01e Implement pure zero-FFI CommonMark 0.31.2 (652/652) + GFM parser and renderer
6fd3ae1 Enforce strict-dominance array guards, add 6-backend parity and bench scripts
7f8cb2d Document compiler bottlenecks and summary report
4b11db9 Fix block parser bugs: iterative table split, HTML4 in blockquote, refdef list/table, task lists
f426167 Fix GFM autolink spec bugs and O(N^2) DoS in emphasis, parens, raw HTML, backticks, brackets
363a039 Add comprehensive GFM, CommonMark, API/AST, and DoS stress regression tests; clean up spago.yaml and bench.sh
349fb4b Hoist backtick and raw HTML helpers out of parseInlines to avoid gopurs OrdMap TCO emitter bug
```
