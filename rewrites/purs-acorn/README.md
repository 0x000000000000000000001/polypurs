# purs-acorn

A 100% pure, zero-FFI PureScript rewrite of [`acornjs/acorn`](https://github.com/acornjs/acorn) (ECMAScript 2022 lexer and ESTree AST parser), built to target `purjs`, `gopurs`, and `purust` from a single PureScript codebase.

## Architecture

- **Zero custom FFI**: Uses only standard PureScript libraries available across `purjs`, `gopurs`, and `purust`.
- **Single-slice 30-bit packed lexer (`Acorn.Tokenizer`)**:
  - Converts UTF-16 source strings to flat unboxed `Array Int` code units via `Data.String.CodePoints.toCodePointArray` (with an exact UTF-16 surrogate-pair fallback for astral characters).
  - Scans whitespace, identifiers, keywords, numbers, strings, and punctuators in a self-recursive pure loop (`lexFast`) returning a 30-bit packed token descriptor (`kind`, `hadNl`, `extra`, `skipLen`, `tokLen`), avoiding per-token heap allocations while enabling pre-loop slice bounds-check elimination on native backends.
  - Handles all ES2022 lexical constructs: keywords and contextual keywords, `$`/`_`/Unicode-escape identifiers, decimal/hex/binary/octal/exponent/underscore/BigInt numeric literals, single/double quoted strings with full escape sequences, nested template literals, slash-vs-division regex literal rescanning, line/block comments, and all ES2022 punctuators with exact UTF-16 `start`/`end` offsets.
- **Flat stride-8 ESTree AST arena (`Acorn.Ast`)**:
  - Stores all 71 ESTree node kinds in a contiguous flat `Array Int` (`kind, start, end, flags, a, b, c, d`) plus a flat child-index pool, keeping parsing and traversal allocation-light and cache-friendly.
  - Provides both canonical ESTree JSON serialization (`Acorn.Json`) matching `acorn 8.19.2` and a zero-closure iterative DFS digest walker (`computeAstDigest`).
- **Explicit-stack Pratt and state-machine parser (`Acorn.Parser`, `Acorn.Parser.Core`, `Acorn.Parser.Expr`)**:
  - Full ES2022/ESM grammar: `Program`, declarations (`var`/`let`/`const`, functions, async/generator functions, classes with fields, methods, static blocks, private identifiers, `import`/`export`), statements (`if`, `for`/`for-in`/`for-of`, `while`, `do-while`, `switch`, `try`/`catch`/`finally`, `return`, `throw`, `break`, `continue`, labeled statements, ASI), expressions (full operator precedence and right-associativity for `**`, assignment, and conditional, optional chaining `?.`, nullish coalescing `??`, arrow functions with cover-grammar backtracking, destructuring patterns, default parameters, computed/shorthand properties, tagged/nested templates, `await`/`yield`, `import()`, `new.target`, `import.meta`), and syntax error reporting with exact offsets.

## Correctness & Differential Oracle Parity

Verified against real Node `acorn 8.19.2` (`acorn.parse(src, { ecmaVersion: 2022, sourceType: "module" })`):

- **Differential test suite (`test/diff_acorn.mjs`)**: **119/119 passed, 0 failed** (`106` valid ES2022/ESM programs + `13` syntax error cases) on all three backends (`purjs`, `gopurs`, `purust`), verifying 100% exact ESTree node types, offsets, operators, literals, and children structure.
- **Full bundle deep ESTree parity (`fixtures/bench_bundle.js`, 154,389 chars / 150.8 KB, 30,589 AST nodes)**: **31,135 AST objects verified, 0 diffs** against Node `acorn 8.19.2`, with byte-for-byte identical canonical ESTree JSON output (`2,392,595` bytes, SHA-256 `473880ecc451b56e9a41a121d6a318d3bbb6768366a2b6bd827de60f2e4a0ffa`) and digest (`nodes=30589 digest=436956`) across `purjs`, `gopurs`, and `purust`.

## Benchmark Results

7-round interleaved sequential benchmark parsing `fixtures/bench_bundle.js` (150.8 KB realistic ES2022 module bundle, `50` iterations per round = `350` full parses per runtime, verifying `nodes=30589 digest=436956` on every run):

| Implementation | Median (ms/iter) | Min (ms/iter) | Ratio vs Node `acorn 8.19.2` (median) | Speedup |
|---|---:|---:|---:|---:|
| Node `acorn 8.19.2` (upstream ref) | 6.287 ms | 6.183 ms | 1.000x | 1.00x |
| `purs-acorn` (`purjs` on Node) | **2.880 ms** | 2.840 ms | **0.458x** | **2.18x faster** |
| `purs-acorn` (`gopurs`, native Go) | **2.120 ms** | 2.060 ms | **0.337x** | **2.97x faster** |
| `purs-acorn` (`purust`, native Rust) | **1.240 ms** | 1.220 ms | **0.197x** | **5.07x faster** |

## Usage

```sh
# Typecheck
spago build

# Parse a JS/ESM file to canonical ESTree JSON
<binary> parse path/to/file.js

# Run benchmark (file + iterations)
<binary> bench fixtures/bench_bundle.js 50

# Run differential oracle against Node acorn 8.19.2
node test/diff_acorn.mjs <binary-or-mjs>
```
