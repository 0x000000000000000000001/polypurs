# purs-pygments

A 100% pure, zero-FFI PureScript rewrite of the Pygments 2.21.1 syntax highlighting engine (token hierarchy, stateful stack-based lexer engine, Python / JSON / JavaScript lexers, HTML formatter, and 256-color ANSI terminal formatter) compiling cleanly across `purjs` (JavaScript/V8), `gopurs` (Go), and `purust` (Rust).

## Architecture & Features

- **Token Hierarchy (`Pygments.Token`)**:
  - Complete standard Pygments 2.21.1 `STANDARD_TYPES` hierarchy (`Token`, `Text`, `Text.Whitespace`, `Escape`, `Error`, `Other`, `Keyword.*`, `Name.*`, `Literal.*`, `Literal.String.*`, `Literal.Number.*`, `Operator.*`, `Punctuation.*`, `Comment.*`, `Generic.*`) mapped to exact short CSS classes (`k`, `kc`, `kd`, `kn`, `kp`, `kr`, `kt`, `n`, `na`, `nb`, `bp`, `nc`, `nd`, `ne`, `nf`, `fm`, `nn`, `nx`, `nt`, `nv`, `vm`, `s`, `sa`, `sb`, `sd`, `s2`, `se`, `si`, `sr`, `s1`, `m`, `mb`, `mf`, `mh`, `mi`, `mo`, `o`, `ow`, `p`, `c`, `ch`, `cm`, `c1`, `w`, `err`, etc.).
  - Supports `shortClass`, `tokenName`, `parentToken`, `isTokenSubtype`, and `stringToTokenType`, backed by dense unboxed integer token IDs for zero-allocation lexing and table lookups.
- **Stateful Lexer Engine (`Pygments.Engine`)**:
  - Exact Pygments `Lexer._preprocess_lexer_input` normalization (UTF BOM stripping, CRLF/CR normalization, `stripnl`, `stripall`, `tabsize`, `ensurenl`) with a single-pass fast path.
  - Zero-allocation unboxed `StateStack` (`push`, `pop`, `popN`, `reset`) with cached top-of-stack state.
  - Decoupled packed unboxed span sink (`len * 128 + cid` in a single `STArray Int`, with negative escape sentinels for non-contiguous or oversized spans) that coalesces contiguous same-class runs during lexing and streams directly into a single `STArray String` HTML buffer using precomputed `<span>` opening/switching tables and a 128-entry static ASCII character table.
- **Multi-Language Lexers (`Pygments.Lexers.*`)**:
  - **Python (`Pygments.Lexers.Python`)**: full Pygments 2.21.1 `PythonLexer` state machine including module/indented docstrings, `#!` hashbang and `#` comments, `def`/`class`/`import`/`from`/`lazy import`/`lazy from` transitions, soft keywords (`match`/`case`/`_`), all 20 string/bytes/raw/f-string/t-string triple & single quote states, escapes (`\n`, `\x..`, `\u....`, `\U........`, `\N{...}`, octal), `%` and `{}` format string interpolation, nested f-string `{...}` expressions with debug `=` / conversions / format specs, underscore numeric literals (`0x`, `0b`, `0o`, float, scientific, `j`), decorators, 70 builtins, 67 exceptions, 96 magic methods, and 20 magic variables via integer-packed unboxed word dispatch.
  - **JSON (`Pygments.Lexers.Json`)**: exact Pygments 2.21.1 `JsonLexer` state machine with deferred key-vs-string lookahead queue (`Name.Tag` before `:`, `String.Double` otherwise), JSON escapes including `\uXXXX`, numbers (int/float/scientific), `true`/`false`/`null`, permissive error recovery, and `//` + `/* ... */` comments.
  - **JavaScript (`Pygments.Lexers.Javascript`)**: full Pygments 2.21.1 `JavascriptLexer` state machine including `slashstartsregex` / `badregex` disambiguation between regex literals and division, `#!` hashbang, `<!--` / `//` / `/* ... */` comments, template literals `` `...${...}...` ``, keywords, declarations, reserved words, constants, builtins, exceptions, BigInts, octal/hex/bin/float numbers, `#private` identifiers, method shorthand lookahead, and `\uXXXX` identifiers.
- **Formatters (`Pygments.Formatters.Html`, `Pygments.Formatters.Ansi`)**:
  - **`HtmlFormatter`**: exact Pygments 2.21.1 `<div class="highlight"><pre><span></span>...</pre></div>` output with line-aware span coalescing and exact HTML escaping (`&`, `<`, `>` matching `html.escape(val, quote=False)`).
  - **`Ansi` (`Terminal256Formatter`)**: exact Pygments 2.21.1 `DefaultStyle` 256-color ANSI SGR escape sequences with per-line color resets and optional line numbers.

## Verification

Run the complete test and differential oracle suite:

```bash
./test.sh
```

- PureScript unit smoke suite: **11 / 11 passed** (`0` warnings, `0` errors).
- Differential oracle (`test/diff_pygments.py`) against real CPython **Pygments 2.21.1**: **80 / 80 exact byte-for-byte matches** (HTML and Terminal256 ANSI across Python, JSON, and JavaScript) verified identically on `purjs`, `gopurs`, and `purust`.
- Realistic 100.7 KB multi-file benchmark corpus (`fixtures/manifest.json`: 3,239 lines across Python + JSON + JavaScript -> 627,776 bytes HTML): **100% byte-for-byte identical** (`sha256=b37314e3ae458a09`) across CPython Pygments 2.21.1, `purjs`, `gopurs`, and `purust`.

## Benchmark Results (100.7 KB Corpus -> 627,776 HTML Bytes)

Sequential 7-round median (`1` warmup + `7` timed rounds; 200 iters/round for `purs-pygments`, 15 iters/round for CPython):

| Implementation | Median ms/iter | Min ms/iter | Ratio vs CPython | Speedup |
|---|---:|---:|---:|---:|
| CPython `pygments 2.21.1` (loop) | 60.425 ms | 60.213 ms | 1.000x | 1.0x |
| `purjs` (Node/V8, wall) | 3.177 ms | 3.132 ms | 0.053x | 19.0x |
| `gopurs` (Go, wall) | 2.660 ms | 2.546 ms | 0.044x | 22.7x |
| `purust` (Rust, wall) | 2.609 ms | 2.594 ms | 0.043x | 23.2x |

## Multi-Backend Builds

Standard `spago.yaml` plus `build/{gopurs,purust}/spago.yaml` allow compiling directly with `purjs`, `gopurs`, and `purust` with zero custom FFI files.
