# purs-black

A 100% pure, zero-FFI PureScript rewrite of `psf/black` (matching `black 25.11.0`) compiling cleanly across `purjs` (JavaScript/V8), `gopurs` (Go), and `purust` (Rust).

## Architecture

- **Tokenizer (`Black.Tokenizer`)**: Full indentation-sensitive Python 3 lexer over code-unit arrays and O(1) `CodeUnits.slice` with zero-allocation TCO inner scanners (`INDENT`/`DEDENT` stack with dedent-aware standalone comment lifting, logical `NEWLINE` vs ignored newlines inside `()`/`[]`/`{}`, line continuations `\`, standalone and inline `# comments`, string literals `'...'`/`"..."`/`'''...'''`/`"""..."""` with all prefixes `r`/`R`/`f`/`F`/`b`/`B`/`u`/`U`/`rb`/`br`/`rf`/`fr` and nested f-string brace scanning, numeric literals including hex/bin/oct/float/scientific/imaginary/`_` separators, and all Python 3 keywords and operators).
- **CST / AST & Pratt Parser (`Black.Ast`, `Black.Parser`)**: Complete lossless Python 3 parser combining recursive-descent statements (`def`, `async def`, decorators, classes, `import`, `from ... import (...)`, `if`/`elif`/`else`, `for`/`async for`/`else`, `while`/`else`, `with`/`async with` including Python 3.10+ parenthesized context managers, `try`/`except`/`except*`/`else`/`finally`, `return`, `yield`, `yield from`, `raise ... from`, `assert`, `pass`, `break`, `continue`, `del`, `global`, `nonlocal`, plain/annotated/augmented/chained assignments, inline suites, semicolons) with a single-pass Pratt / precedence-climbing expression parser (calls, positional/keyword/star/kwstar args, slices, list/dict/set/tuple literals and comprehensions, generator expressions, lambdas, ternaries, walrus `:=`, `await`, chained comparisons, bitwise/shift/arithmetic/power ops) that preserves blank lines, magic trailing commas, and all interior/standalone/inline comments.
- **Literal & Comment Normalizer (`Black.Normalize`)**: Exact Black 25.11.0 normalization for string prefixes (`u`/`U` removal, `r`/`R` case preservation and canonical ordering), quote normalization (preferring `"` unless `'` strictly reduces escapes, preserving raw/f-string/triple-quote constraints), multi-line docstring indentation normalization, numeric literal normalization (`0xFF`, `0b`, `0o`, `0.5`, `5.0`, `1e5`, `j`), and comment spacing (`# `, preserving `##`, `#!`, `#:`, `#'`, and bare `#`).
- **Formatting & Line-Splitting Engine (`Black.Format`)**:
  - Automatic target-version feature detection (Python 3.6+ for trailing commas after `*`/`**` in `def`, Python 3.10+ for parenthesized multi-item `with`).
  - Exact Black 25.11.0 `EmptyLineTracker` (2 blank lines around top-level `def`/`class` including decorators and attached comments, 1 blank line inside classes and functions, docstring spacing, stub `...` collapsing, import transitions, and blank-line clamping).
  - Operator and punctuation spacing (spaces around binary ops and annotated parameter defaults `x: int = 1`, tight `=` for kwargs and unannotated defaults, tight `**` on simple operands with `-(x**2)` unary power parenthesization, simple vs complex slice `:` spacing, empty `class Foo():` paren removal, redundant outer paren removal).
  - Compact 6-field ADT `Leaf` lowering with cached token widths and packed bitflags, fast-pathing flat lines directly into a single `STArray String` output buffer, and running Black's recursive `right_hand_split`, `delimiter_split`, magic trailing comma, collection explosion, method-chain dot splitting, and comment attachment rules (configurable via `--line-length`, default `88`).

## Verification

Run the complete test, differential oracle, and byte-for-byte parity suite:

```bash
./test.sh
```

- PureScript unit smoke suite (`spago test`): **7 / 7 passed**
- Differential oracle (`test/diff_black.py`) against real CPython **`black 25.11.0`**: **105 / 105 exact byte-for-byte matches** across `purjs`, `gopurs`, and `purust` (covering default `line_length=88` and custom `40`/`60`/`100`, plus idempotence).
- Realistic 85.3 KB unformatted Python codebase (`fixtures/bench_app.py` -> 110,456 formatted bytes): **100% byte-for-byte identical** (`sha256=3a885939a69d17b6`) across CPython `black 25.11.0`, `purjs`, `gopurs`, and `purust`.

## Performance (85.3 KB `fixtures/bench_app.py`, `line_length=88`)

Sequential median across 5 rounds of 20 iterations (10 iterations x 3 rounds for CPython `black 25.11.0`):

| Engine | Median ms/iter | Ratio vs CPython `black 25.11.0` | Speedup |
|---|---:|---:|---:|
| CPython `black 25.11.0` | `609.066 ms` (min `493.807 ms`) | `1.0000x` | `1.0x` |
| `purust` (Rust native) | `5.947 ms` | `0.0098x` | `102.4x` |
| `purjs` (JavaScript / V8) | `8.340 ms` | `0.0137x` | `73.0x` |
| `gopurs` (Go native) | `16.223 ms` | `0.0266x` | `37.5x` |

## Building Multi-Backend Targets

Standard `spago.yaml` plus `build/{gopurs,purust}/spago.yaml` allow compiling directly with `purjs`, `gopurs`, and `purust` with zero custom FFI files.
