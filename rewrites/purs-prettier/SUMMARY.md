# `purs-prettier` Summary

Pure, zero-FFI PureScript 0.15 rewrite of Prettier's Wadler-Lindig Doc IR layout engine, fully iterative JSON parser/formatter, and JS/TS lexer/parser/comment-attacher/formatter, verified byte-for-byte against Prettier 3.9.4 and cross-compiled across all 6 PureScript backends.

---

## Architecture & Module Inventory

Total codebase: **8,071 LOC** in `src/` (18 `.purs` modules, **0 manual FFI files**) + **980 LOC** in `test/Test/Main.purs` (**9,051 LOC** total).

| Subsystem | Modules | LOC | Key Algorithms & Fidelity |
|---|---|---:|---|
| Doc IR Engine | `Prettier.Doc.{Types,Builders,Width,Utils,Printer}` + `Doc` | 1,994 | Full Prettier Doc IR (`Group`, `ConditionalGroup`, `Fill`, `Indent`, `AlignSpaces`, `AlignString`, `Dedent`, `DedentToRoot`, `MarkAsRoot`, `IfBreak` with `GroupId`, `IndentIfBreak`, `LineSuffix`, `LineSuffixBoundary`, `Trim`, `BreakParent`, `Hardline`, `LiteralLine`, `Softline`, `Line`, `Label`). Iterative `propagateBreaks`, iterative `fits` with lookahead stack and multiline `Text` handling, iterative `printDocToString` with O(1) incremental `makeIndent` and multiline `Text` column tracking, Prettier 3.9.4-exact `getStringWidth` (emoji ZWJ/skin-tone/flag/keycap/VS16 clusters, narrow-emoji set, East Asian Wide tables), top-level `stripTrailingHardline`, `useTabs` tab-flushing semantics, LF/CRLF/CR handling. |
| JSON Formatter | `Prettier.Json.{Ast,Parser,Printer}` + `Json` | 780 | Fully iterative RFC 8259 JSON parser (pre-split `CU.toCharArray` for guaranteed O(N) scanning across all runtimes, including >64 KB inputs on `phpurs`), iterative `STArray`-based `jsonToDoc` printer, iterative structural `Eq JsonValue` (handles 500+ nesting depth on both JSON arrays and JSON objects without stack overflow on Python 3.13 / `pypurs`), multiline object preservation (LF and CRLF), Prettier numeric normalization (`1.00 -> 1.0`, `1E-05 -> 1e-5`, `1e0 -> 1`), concise multi-column `Fill` numeric arrays, nested array/object break heuristics. |
| JS/TS Formatter | `Prettier.Js.{Token,Ast,Lexer,Parser,Printer}` + `Js` | 5,071 | Hand-written JS/TS lexer (templates, comments, escapes, Unicode `ID_Start`/`ID_Continue` identifiers, accurate cross-comment newline tracking, numbers, operators), recursive-descent JS/TS parser (strict object-property comma & ASI enforcement, unparenthesized unary-before-`**` rejection, imports/exports, destructuring, interfaces, type aliases, generics, classes, control flow, arrow chains, ternaries, member chains, leading/trailing/dangling/array/mid-expression comment attachment, blank-line preservation, empty-statement stripping in statement lists), Prettier 3.9.4-faithful Doc printer (general `shouldFlatten` & right-child operator parens, `LeftGuard` expression-start & arrow-body parenthesization, IIFE & numeric-member parens, decoded quote minimization, JS number normalization, braceless `if`/`else`, empty `switch`, generic arrow `<T,>`), AST semantic normalizer (`normalizeProgramForEq`). |
| Public API & Harness | `Prettier`, `Main` | 226 | Unified re-export module `Prettier`; deterministic 5-workload harness (`W1_json_80`, `W2_json_40`, `W3_js_80`, `W4_js_40`, `W5_doc_stress`) with pure 32-bit `fnv1a32` checksums matching across all 6 backends. |
| Test & Oracle Suite | `test/Test/Main.purs`, `test/verify_prettier_parity.mjs` | 980 (+JS oracle) | 814 PureScript tests (50 Doc IR conformance including M3/M4 mutation killers, 15 Doc utils/width including emoji clusters and bare `stripTrailingHardline`, 7 deep-nesting/large-fill stress tests including 500-deep JSON arrays & 500-deep JSON objects, 51 JSON x 4 printWidths idempotency + AST preservation, 10 invalid JSON, 127 JS/TS x 4 printWidths idempotency + AST preservation, 12 invalid JS/TS, 8 multi-option matrix tests) + 727 direct byte-for-byte Prettier 3.9.4 differential checks. |

---

## Deterministic Verification Results

### 1. `./test.sh` (PureScript Suite + Prettier 3.9.4 Differential Oracle)

- **PureScript test suite (`spago test`)**: **814 / 814 passed** (`PURS_PRETTIER_TEST_STATUS=PASS`, exits non-zero via `unsafeCrashWith` on any failure).
- **Prettier 3.9.4 byte-for-byte differential parity (`test/verify_prettier_parity.mjs`)**: **727 / 727 passed (100.0%)**:
  - JSON conformance (51 cases x printWidths 20, 40, 80, 120, including LF/CRLF multiline objects): **204 / 204**
  - JS/TS conformance (127 cases x printWidths 20, 40, 80, 120, including `**` associativity/unary base, right-nested equality/relational/arithmetic, required expression-statement/IIFE/arrow-body/numeric-member parens, multiline templates, escaped quote minimization, JS numeric formats, array & mid-expression comments, Unicode identifiers, CJK/ZWJ-emoji width straddling, braceless `if`/`else`, empty `switch`, generic arrows `<T,>`, empty-semicolon comment preservation): **508 / 508**
  - Full realistic workloads (`genJsonWorkload 120`, `genJsWorkload 30` at pw=80 & pw=40), `buildDocStress 120 120`, Doc IR M3/M4 parity checks, and multi-option matrix (`useTabs: true`, `tabWidth: 4`, `EolCRLF`, `printWidth: 0/1`): **15 / 15**
- **Mutation verification**: All previously surviving non-equivalent mutants (`M3_fill_mustBeFlat_false`, `M4_hardline_no_remeasure_in_flat`, `M5_isWideCodePoint_disabled`) are now empirically **KILLED** by both `Test.Main` and `verify_prettier_parity.mjs`.

### 2. `./test-backends.sh` (All 6 PureScript Backends)

All 6 backends compile cleanly from the exact same zero-FFI PureScript source and produce **byte-for-byte identical** output on both `Test.Main` (814/814) and `Main` (W1..W5):

| Backend | `Test.Main` | `W1_json_80` | `W2_json_40` | `W3_js_80` | `W4_js_40` | `W5_doc_stress` |
|---|---|---|---|---|---|---|
| Official `purs` JS (oracle) | 814/814 PASS | `len=34535 lines=1206 fnv=e9e2f26c` | `len=43855 lines=2401 fnv=231e3470` | `len=30357 lines=1262 fnv=5fe869bc` | `len=34243 lines=1931 fnv=c764bcd8` | `len=122943 lines=208 fnv=f3d1f3d3` |
| `purjs` | 814/814 EXACT | EXACT | EXACT | EXACT | EXACT | EXACT |
| `gopurs` | 814/814 EXACT | EXACT | EXACT | EXACT | EXACT | EXACT |
| `purust` (`--dev`) | 814/814 EXACT | EXACT | EXACT | EXACT | EXACT | EXACT |
| `phpurs` (PHP 8.5) | 814/814 EXACT | EXACT | EXACT | EXACT | EXACT | EXACT |
| `pypurs` (Python 3.13) | 814/814 EXACT | EXACT | EXACT | EXACT | EXACT | EXACT |

Note: `W1..W4` checksums also match Prettier 3.9.4 directly byte-for-byte (`e9e2f26c`, `231e3470`, `5fe869bc`, `c764bcd8`).

---

## Hardening & Recovery Issues Resolved

1. **JS/TS operator precedence, associativity & unary exponentiation base:** Implemented Prettier's general `shouldFlatten` rule, right-child same-precedence parenthesization (fixing `(a ** b) ** c`, `a ** (b ** c)`, `a === (b === c)`, `a < (b < c)`, `a in (b in c)`, `a instanceof (b instanceof c)`, `a + (b + c)`, `(a * b) / c`, `(a % b) % c`, `a + (b % c)`), left `EUnary`/`EAwait`/`EUpdate` parenthesization before `**` (`(-1) ** 2`, `(await a) ** b`, `(++a) ** b`), and parser rejection of unparenthesized `-1 ** 2`.
2. **JS/TS required expression parenthesization (`LeftGuard`):** Added compositional `LeftGuard` (`GuardNone | GuardArrowBody | GuardStmtStart`) plus IIFE callee and numeric member-object parenthesization, fixing `({ a: 1 });`, `({ a: 1 }).a;`, `({ a } = obj);`, `(function () { return 1; })();`, `const r = (function () { return 1; })();`, `const f = (x: number) => ({ a: x }).a;`, `(1).toString();`, `(1)?.toString();`, and anonymous `function ()` spacing.
3. **JS/TS parser strictness:** Enforced required commas in `parseObjPropList` (rejecting `{ a: 1 b: 2 }`), ECMAScript ASI rules in `consumeSemi` (with cross-comment newline tracking in `Lexer.purs`, rejecting `const x = 1 2;` and `if (a) foo() else bar();`), and interface field separators in `parseTypeFields`.
4. **JSON multiline objects & fully iterative `jsonToDoc`:** Added `multiline` tracking on `JObject` (preserving LF/CRLF newlines between `{` and the first key while keeping `Eq JsonValue` semantic), converted `jsonToDoc` to an explicit `STArray` worklist stack (eliminating `RecursionError` on `pypurs` at 500-deep JSON objects and arrays), and pre-split JSON input via `CU.toCharArray` to avoid `phpurs`'s >64 KB `strspn` O(N^2) cliff.
5. **Doc IR multiline `Text` tracking, `stripTrailingHardline`, O(1) `makeIndent`, and Prettier-exact Unicode width:** Reset `posRef` after the final newline in multiline `Text` and stop `fits` at the first newline; stripped bare `Hardline`/`LiteralLine` in `stripTrailingHardline`; added an O(1) incremental path in `makeIndent` (cutting `purust --dev` stress runtime from >60s to <1s); implemented emoji grapheme/ZWJ/skin-tone/flag/keycap/VS16/tag clustering matching Prettier 3.9.4's `src/utilities/get-string-width.js` (0/23 diffs vs Prettier 3.9.4, including `👨‍👩‍👧‍👦` -> 2, `👍🏽` -> 2, `🇺🇸` -> 2, `❤️` -> 2, `❤\uFE0E` -> 1, `1️⃣` -> 2, `👩‍💻` -> 2, `🏳️‍🌈` -> 2, and matching Prettier 3.9.4's width 1 on `U+200B` and `U+05B0`).
6. **JS/TS quotes, numbers, comments, Unicode identifiers & minor syntax parity:** Counted decoded unescaped + escaped quotes in `formatJsString` (with quote-invariant AST canonicalization); normalized `.5`, `1.`, `0XFF`, `0B10`, `0O77`, and underscore decimals in `formatJsNumber`; added `ArrayElem` and `ECommented` comment attachment for array and mid-expression comments; added Unicode `ID_Start`/`ID_Continue` identifier scanning; fixed braceless `if`/`else`/`while`/`for`, empty `switch (x) {\n}`, TSX generic arrow `<T,>`, and comment-preserving empty-semicolon stripping in `parseStmtList`.
7. **Cross-backend compiler findings (documented in [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md)):**
   - `gopurs` duplicate `__rslab_h_0 :=` codegen bug in auto-parallelized `map` (`r.ParForRanges`) when invoking two `___gopurs_rslab`-specialized helpers (mitigated via iterative `normLogicalAssoc`).
   - `phpurs` 65,536-byte ASCII cache cliff in `phpurs_cu_is_ascii_prefix` causing O(N^2) `strspn()` regression on strings > 64 KB (mitigated via one-shot `CU.toCharArray` in `Prettier.Json.Parser`).
   - Prior `gopurs` join-point thunk crash (`parseCaseBody`), `pypurs` derived recursive `Eq` stack overflow (`eqJsonIter`), and `purust` 49K-line `Purs_Prettier_Js_Parser` expansion.

---

## Scripts

- `./test.sh`: Builds with `spago`, runs all 814 PureScript tests, runs all 727 Prettier 3.9.4 differential parity checks, and verifies `Main` W1..W5 deterministic checksums.
- `./test-backends.sh [--dev|--release]`: Stages and compiles all 6 backends (`purs` JS, `purjs`, `gopurs`, `purust`, `phpurs`, `pypurs`), runs `Test.Main` and `Main` on every backend, and asserts `diff -u` exact parity against `purs` JS + Prettier 3.9.4.
- `./bench.sh`: Quiet sequential benchmark harness comparing Prettier 3.9.4 and all 6 PureScript backends in release mode with deterministic checksum verification (run on an idle machine for clean wall-time medians).
