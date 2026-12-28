# purs-symfony-expression-language

**Write a Symfony component core once in strongly-typed PureScript -> Ship native Go (FrankenPHP) and Rust PHP extensions plus a pure-PHP fallback.**

As PHP adopts native Go and Rust extensions (via [FrankenPHP](https://frankenphp.dev) or C-ABI PHP extensions), maintaining high-performance native cores alongside pure-PHP fallbacks normally means writing and keeping **multiple separate implementations** in lockstep.

`purs-symfony-expression-language` (formerly the standalone `sfpurs-expression-language` repository, now consolidated inside `polypurs/rewrites/`) is a working, drop-in rewrite for [`symfony/expression-language`](https://github.com/symfony/expression-language) (`^8.2`): a single **1,941-line** PureScript core (zero PCRE regexes, zero runtime dependencies) compiled from a typed AST (`tcorefn`) to:

1. **A native Rust PHP 8.6 ZTS extension** via [`purust`](https://github.com/0x000000000000000000001/purust) (`targets/rust/`) : **3.63x to 5.04x faster** than Symfony's hand-written PHP (`0.20x` JIT OFF, `0.28x` JIT ON).
2. **A native FrankenPHP Go PHP extension** via [`gopurs`](https://github.com/0x000000000000000000001/gopurs) + `frankenphp extension-init` (`targets/go/`) : **2.59x to 3.45x faster** than Symfony's hand-written PHP (including the PHP <-> CGO <-> Go roundtrip).
3. **A pure PHP 8.4+ fallback** via [`phpurs`](https://github.com/0x000000000000000000001/phpurs) (`targets/php/`) : zero native extensions required, identical behavior on standard PHP-FPM / CLI.
4. **Standard JavaScript** via official `purs` (`targets/js/`) : used for cross-runtime verification and application benchmarking (**3.18x faster** in Go than V8 JIT).

```text
                src/Sfpurs/ExpressionLanguage/*.purs (1,941 LOC)
          Zero-regex UTF-8 Lexer · Precedence-Climbing Parser · Compiler
                        Dumper · Levenshtein Proposals
                                      │
                ┌─────────────────────┼─────────────────────┐
                ▼                     ▼                     ▼
             purust                gopurs                phpurs
                │                     │                     │
                ▼                     ▼                     ▼
      Unboxed AOT Rust crate   Unboxed AOT Go pkg    Pure PHP 8.4+ bundle
                │                     │                     │
                ▼                     ▼                     │
      Rust PHP 8.6 ZTS ext    FrankenPHP Go ext             │
      (sfpurs_el_rust.c)      (sfpurs_el.go)                │
                │                     │                     │
                └─────────────────────┼─────────────────────┘
                                      ▼
               Sfpurs\ExpressionLanguage\Engine (auto-detect)
            Drop-in SfpursExpressionLanguage / SfpursLexer / SfpursParser
```

---

## Drop-in Symfony 8.2 Compatibility

`SfpursExpressionLanguage` subclasses `Symfony\Component\ExpressionLanguage\ExpressionLanguage`, `SfpursLexer` subclasses `Lexer`, and `SfpursParser` subclasses `Parser`.

```php
use Sfpurs\ExpressionLanguage\DropIn\SfpursExpressionLanguage;
use Sfpurs\ExpressionLanguage\Engine;

// Automatically uses the Rust PHP extension, then FrankenPHP Go extension when loaded,
// and falls back transparently to pure PHP (phpurs) otherwise.
$el = new SfpursExpressionLanguage();

$phpCode = $el->compile(
    'user?.tier in ["gold", "platinum"] and cart.total >= 100',
    ['user', 'cart'],
);

$el->lint('a?.b ?? c', ['a', 'c']);
$result = $el->evaluate('price * (1 - discount)', ['price' => 200, 'discount' => 0.15]);

// Explicit backend selection (e.g. for testing or benchmarking):
$rustEl = new SfpursExpressionLanguage(mode: Engine::MODE_RUST);
$goEl = new SfpursExpressionLanguage(mode: Engine::MODE_FRANKENPHP);
$phpEl = new SfpursExpressionLanguage(mode: Engine::MODE_PHPURS);
```

Full Symfony 8.2 contract coverage:
- PSR-6 `CacheItemPoolInterface` caching with exact Symfony cache keys + 1024-entry LRU in-memory cache
- Function registration locking (`LogicException` after `parse()`, `compile()`, or `evaluate()`)
- Custom `ExpressionFunctionProviderInterface` & `ConstantFunctionProvider` support, plus Symfony 8.2 `constant()`/`enum()` deprecations
- Null-safe chaining (`?.`, `?.[]`), null-coalescing (`??`), short ternary (`?:`), `matches`, `starts with`, `ends with`, `contains`, `..`, `**`, `xor`, multiline comments, variable aliases, `getVariables()`, max nesting depth `256`, and Levenshtein `"Did you mean ...?"` syntax error suggestions

---

## Test Suite Parity

The standalone PHPUnit 13 suite (`php/tests/`) mirrors Symfony 8.2's official `LexerTest`, `ParserTest`, and `ExpressionLanguageTest` scenarios (including PSR-6 cache mocks, LRU eviction, Fibers, `ConstantFunctionProvider`, `TestProvider`, depth-limit rejections, and `compile()` / `dump()` / `eval()` roundtrips) and cross-checks directly against `vendor/symfony/expression-language` (`v8.2.0`).

| Backend | Runtime | Tests | Assertions | Time | Peak Memory |
| --- | --- | ---: | ---: | ---: | ---: |
| `phpurs` (pure PHP fallback) | PHP 8.5.4 (host) | **234 / 234** | 485 | `0.136s` | `42.00 MB` |
| **FrankenPHP Go (`gopurs`)** | PHP 8.6.0 ZTS (Docker) | **234 / 234** | 485 | **`0.153s`** | **`30.00 MB`** |
| **Rust PHP ext (`purust`)** | PHP 8.6.0 ZTS (Docker) | **234 / 234** | 485 | OK | OK |

Zero warnings, zero deprecations (`failOnWarning="true"`, `failOnDeprecation="true"`, `failOnPhpunitDeprecation="true"`).

---

## Performance Benchmarks

### 1. Inside FrankenPHP (`PHP 8.6.0 ZTS`) vs. Symfony 8.2 PHP

4 real-world Symfony workloads (`security`, `routing`, `pricing`, `complex`) x 2 operations (`compile`, `lint`) = **8 operations**, `2000` iterations each (after warmup and byte-for-byte output equivalence check against official Symfony), measured inside the same `sfpurs-frankenphp` container (Apple M4 Pro arm64):

#### OPcache JIT OFF (default PHP / FrankenPHP production profile)

| Operation (μs/op) | Symfony 8.2 PHP | `phpurs` (PHP) | FrankenPHP Go (`gopurs`) | **Rust PHP ext (`purust`)** |
| --- | ---: | ---: | ---: | ---: |
| `compile/security` | 21.31 μs | 79.83 μs | 5.76 μs | - |
| `compile/routing` | 26.86 μs | 99.38 μs | 9.97 μs | - |
| `compile/pricing` | 35.60 μs | 126.21 μs | 10.47 μs | - |
| `compile/complex` | 46.26 μs | 165.38 μs | 13.61 μs | - |
| `lint/security` | 18.07 μs | 69.36 μs | 3.89 μs | - |
| `lint/routing` | 22.20 μs | 74.71 μs | 4.88 μs | - |
| `lint/pricing` | 29.68 μs | 107.34 μs | 8.14 μs | - |
| `lint/complex` | 37.72 μs | 136.90 μs | 12.27 μs | - |
| **TOTAL (8 ops)** | **237.71 μs** | **859.11 μs** (`3.61x`) | **68.97 μs** (`0.29x`, **3.45x faster**) | **47.13 μs** (`0.20x`, **5.04x faster**) |

#### OPcache + Tracing JIT (`opcache.jit=1255`)

| Operation (μs/op) | Symfony 8.2 PHP | `phpurs` (PHP) | FrankenPHP Go (`gopurs`) | **Rust PHP ext (`purust`)** |
| --- | ---: | ---: | ---: | ---: |
| `compile/security` | 14.09 μs | 46.51 μs | 5.81 μs | - |
| `compile/routing` | 18.66 μs | 58.76 μs | 8.39 μs | - |
| `compile/pricing` | 24.96 μs | 74.75 μs | 9.69 μs | - |
| `compile/complex` | 32.79 μs | 100.06 μs | 12.48 μs | - |
| `lint/security` | 12.15 μs | 40.04 μs | 4.61 μs | - |
| `lint/routing` | 14.91 μs | 44.45 μs | 5.13 μs | - |
| `lint/pricing` | 20.48 μs | 63.41 μs | 7.37 μs | - |
| `lint/complex` | 26.81 μs | 83.56 μs | 10.09 μs | - |
| **TOTAL (8 ops)** | **164.85 μs** | **511.54 μs** (`3.10x`) | **63.57 μs** (`0.39x`, **2.59x faster**) | **45.46 μs** (`0.28x`, **3.63x faster**) |

> **Native Go (without CGO boundary):** The exact same 8 operations run in **`31.39 μs`** in standalone Go (`targets/go/bench_native.go`). Roughly ~`32-37 μs` of the `63-69 μs` total inside FrankenPHP is PHP <-> CGO <-> Go string marshaling across 8 calls (~`4 μs`/call). Full Rust extension benchmark details are archived in [`docs/benchmark-results/2026-12-15-purust-sfpurs-php-ext.json`](../../docs/benchmark-results/2026-12-15-purust-sfpurs-php-ext.json).

### 2. Standalone Application Benchmark: `gopurs` Go vs. Official PureScript JS (V8 JIT)

16 realistic Symfony expressions (verified 100% byte-identical to Symfony 8.2) x 1,000 iterations x 3 ops (`compile`, `lint`, `dump`) = **48,000 operations** / **4,408,000 output bytes** verified via FNV-1a checksum (`902571493`), median of 24 alternating fresh-process runs (`bin/benchmark/sfpurs-expression-language/measure.py`):

| Target | Median (24 runs) | Ratio `/JS` |
| --- | ---: | ---: |
| Official PureScript JS (`purs 0.15.16`, Node v24.8.0 V8 JIT) | `526.24 ms` | - |
| **`gopurs` Go (`purs 0.15.17` TAST, `go1.27.0`)** | **`165.54 ms`** | **`0.31x` (3.18x faster)** |

---

## Lines of Code Comparison

| Component | Files | LOC | Notes |
| --- | ---: | ---: | --- |
| **Shared PureScript Core** (`src/Sfpurs/ExpressionLanguage/*.purs`) | 8 | **1,941** | Zero-regex Lexer, Precedence-Climbing Parser, PHP Compiler, Dumper, Levenshtein, Wire API: compiles to **Rust, Go, PHP, and JS** |
| Target FFI (`Bytes.{php,go,js,rs}`, `Ast.{php,go,js,rs}`) | 8 | ~450 | Thin native byte & AST primitives for PHP, Go, JS, and Rust |
| FrankenPHP Go Extension (`targets/go/ext/sfpurs_el.go`) | 1 | 119 | 9 exported `sfpurs_el_*` PHP functions via `frankenphp extension-init` |
| Rust PHP Extension (`targets/rust/ext/{src/lib.rs,sfpurs_el_rust.c}`) | 2 | 358 | 9 exported `sfpurs_el_rust_*` PHP functions via C-ABI staticlib |
| PHP Adapter & Drop-In Classes (`php/src/**`) | 5 | 787 | `Engine`, `WireDecoder`, `SfpursExpressionLanguage`, `SfpursLexer`, `SfpursParser` |
| **Symfony 8.2 Equivalent Core** (`Lexer`, `Parser`, `Compiler`, `Token*`, `SyntaxError`, `Node/*`) | 18 | **2,090** | Single target (PHP only); full Symfony package excl. tests is **3,079 LOC** |

---

## Quick Start

### Install PHP dependencies & run tests

```bash
composer install

# Build PureScript targets (phpurs, gopurs) and custom FrankenPHP Docker image
./bin/build all          # or: php | go | frankenphp | js

# Build Rust PHP 8.6 ZTS extension (purust)
./targets/rust/build-ext.sh

# Run full 234-test PHPUnit suite on both phpurs and FrankenPHP Go
./bin/test               # or: ./bin/test phpurs | ./bin/test frankenphp

# Run reproducible comparative benchmark inside FrankenPHP (JIT OFF + JIT ON)
./bin/bench 2000
```

### Live FrankenPHP HTTP Worker Demo

Start a real FrankenPHP worker serving `SfpursExpressionLanguage` backed by the native Go extension:

```bash
docker run --rm -p 8080:8080 -v "$PWD:/workspace" -w /workspace sfpurs-frankenphp \
  frankenphp run --config /workspace/examples/frankenphp/Caddyfile
```

Then query it:

```bash
curl 'http://127.0.0.1:8080/?expr=user%3F.tier+in+%5B%22gold%22%2C+%22platinum%22%5D+and+cart.total+%3E%3D+100&names=user,cart'
```

```json
{
    "engine": "frankenphp",
    "expression": "user?.tier in [\"gold\", \"platinum\"] and cart.total >= 100",
    "names": ["user", "cart"],
    "compiled": "(\\in_array($user?->tier, [0 => \"gold\", 1 => \"platinum\"], true) && ($cart->total >= 100))",
    "duration_us": 8.42
}
```

---

## Project Layout

```text
purs-symfony-expression-language/
├── src/Sfpurs/ExpressionLanguage/
│   ├── Api.purs                     # Unboxed string-in/string-out public entrypoints
│   ├── Ast.purs/.php/.go/.js/.rs    # Flat ADTs (Tok, Expr, BinOp, UnaryOp, SyntaxErr)
│   ├── Bytes.purs/.php/.go/.js/.rs  # O(1) UTF-8 byte & numeric FFI primitives
│   ├── Compiler.purs                # Exact Symfony 8.2 PHP code generator
│   ├── Dumper.purs                  # Exact Symfony 8.2 Node::dump() serializer
│   ├── Levenshtein.purs             # Byte-level Levenshtein ("Did you mean ...?")
│   ├── Lexer.purs                   # Zero-regex tail-recursive UTF-8 byte scanner
│   └── Parser.purs                  # Precedence-climbing parser (depth limit 256)
├── targets/
│   ├── php/spago.yaml               # phpurs backend config
│   ├── go/
│   │   ├── spago.yaml               # gopurs backend config
│   │   ├── ext/sfpurs_el.go         # FrankenPHP Go PHP extension (9 exported functions)
│   │   ├── Dockerfile               # Builds custom sfpurs-frankenphp image
│   │   └── bench_native.go          # Standalone native Go benchmark
│   ├── rust/
│   │   ├── spago.yaml               # purust backend config
│   │   ├── build-ext.sh             # Builds PHP 8.6 ZTS Rust shared extension
│   │   └── ext/                     # Rust staticlib + C PHP extension bridge
│   └── js/spago.yaml                # Official PureScript JS target config
├── php/
│   ├── src/Engine.php               # Auto-detect Rust / FrankenPHP / phpurs dispatcher
│   ├── src/WireDecoder.php          # Reconstructs Symfony TokenStream & Node AST
│   ├── src/DropIn/                  # Drop-in SfpursLexer, SfpursParser, SfpursExpressionLanguage
│   └── tests/                       # Standalone 234-test Symfony 8.2 parity suite
├── examples/frankenphp/             # Live FrankenPHP worker Caddyfile + JSON endpoint
├── bench/bench.php                  # Comparative Symfony vs phpurs vs FrankenPHP vs Rust benchmark
└── bin/{build,test,bench}           # Build, test, and benchmark scripts
```

## License

MIT (see [LICENSE](LICENSE)).
