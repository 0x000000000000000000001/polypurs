# `purs-prettier`

A pure, zero-FFI PureScript 0.15 rewrite of Prettier's Doc IR layout engine, iterative JSON formatter, and JS/TS formatter, cross-compiled across all 6 PureScript backends (`purs` JS, `purjs`, `gopurs`, `purust`, `phpurs`, and `pypurs`) with 100% byte-for-byte parity against Prettier 3.9.4.

## Features

- **Full Iterative Doc IR Engine (`Prettier.Doc`)**: Complete implementation of Prettier's Wadler-Lindig layout IR (`Group`, `ConditionalGroup`, `Fill`, `Indent`, `AlignSpaces`, `AlignString`, `Dedent`, `DedentToRoot`, `MarkAsRoot`, `IfBreak` with `GroupId`, `IndentIfBreak`, `LineSuffix`, `LineSuffixBoundary`, `Trim`, `BreakParent`, `Hardline`, `LiteralLine`, `Softline`, `Line`, `Label`), iterative `propagateBreaks`, iterative `fits` lookahead, O(1) incremental `makeIndent`, multiline `Text` column tracking, `useTabs` tab-flushing semantics, LF/CRLF/CR line endings, and Prettier-exact Unicode width (including emoji ZWJ/skin-tone/flag/keycap/VS16 clusters and East Asian Wide ranges).
- **Fully Iterative JSON Parser & Printer (`Prettier.Json`)**: Stack-safe RFC 8259 parser (O(N) pre-split code-unit scanning), iterative `jsonToDoc` printer, iterative structural `Eq` (handles 500+ nesting depth on both JSON arrays and JSON objects without stack overflow on Python 3.13 / `pypurs`), multiline object preservation (LF and CRLF), Prettier number normalization (`1.00 -> 1.0`, `1E-05 -> 1e-5`, `1e0 -> 1`), concise multi-column `Fill` numeric arrays, and nested container breaking.
- **JS/TS Lexer, Parser, Comment Attachment & Printer (`Prettier.Js`)**: Pure PureScript lexer/parser/printer supporting Unicode identifiers (`ID_Start`/`ID_Continue`), strict separator & ASI validation, ES/TS imports, exports, destructuring, interfaces, type aliases, generics (including TSX `<T,>` arrow disambiguation), classes, control flow (including braceless `if`/`else` and empty `switch`), arrow chains, ternaries, method chains, full Prettier operator precedence/associativity (including right-associative `**`, unary base checks, equality/relational right-nesting, and modulo clarity parens), context-sensitive expression parenthesization (`SExpr`, arrow bodies, IIFEs, numeric member targets), quote/number normalization, leading/trailing/dangling/array/mid-expression comment preservation, and blank-line collapsing.
- **Zero Manual FFI**: 18 PureScript modules (`8,071` LOC in `src/`), zero `.js`/`.go`/`.rs`/`.php`/`.py` FFI files.

## Usage

### Run the Conformance & Prettier 3.9.4 Parity Suite

```bash
./test.sh
```

Runs:
1. `spago build && spago test` (814 PureScript unit, idempotency, AST semantic preservation, invalid-input, multi-option matrix, Unicode/emoji width, and 500-2000 deep-nesting stress tests).
2. `node test/verify_prettier_parity.mjs` (727 direct byte-for-byte differential checks against Prettier 3.9.4 across printWidths 20, 40, 80, and 120, multi-option matrix, subtle Doc IR semantics, full realistic JSON and TypeScript workloads, and Doc IR stress trees).
3. `Main` deterministic 5-workload checksum verification (`W1_json_80`, `W2_json_40`, `W3_js_80`, `W4_js_40`, `W5_doc_stress`).

### Cross-Compile & Verify All 6 Backends

```bash
./test-backends.sh           # default: purust --dev (fast full parity check)
./test-backends.sh --release # release profile for purust
```

Verifies exact `diff -u` parity across `purs` JS, `purjs`, `gopurs`, `purust`, `phpurs`, and `pypurs` on both `Test.Main` (814/814) and `Main` (W1..W5).

### Run the Sequential Benchmark Harness

Run on an otherwise idle machine for clean wall-time medians:

```bash
./bench.sh
```

## Documentation

- [SUMMARY.md](SUMMARY.md): Architecture inventory, verification scoreboard, and hardening notes.
- [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md): Empirical compiler bugs, generated-code metrics, and backend optimization findings across all 6 backends.
