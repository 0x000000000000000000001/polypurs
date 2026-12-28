# `purs-symfony-yaml`

A pure, zero-FFI PureScript 0.15 YAML 1.2 parser and dumper targeting [`symfony/yaml`](https://github.com/symfony/yaml) for the `polypurs` Rewrite Benchmark Roadmap.

## Features

- **Zero manual FFI:** 100% pure PureScript using only core standard libraries (`prelude`, `arrays`, `strings`, `integers`, `numbers`, `maybe`, `either`, `tuples`, `lists`, `st`, `tailrec`, `enums`, `foldable-traversable`, and `node-fs`/`node-process` for the CLI wrapper).
- **Indentation-sensitive YAML 1.2 parser (`Data.Yaml.Parser`):**
  - Block sequences (`- item`, compact `- - nested`, compact `- a: 1`, indentless sequences under mapping keys) and block mappings (`key: value`, quoted/non-string keys, explicit complex keys `? key\n: value`, strict or last-wins duplicate key options).
  - Flow sequences (`[...]`) and flow mappings (`{...}`), trailing commas, multiline flow collections with comments, JSON-style `{"a":1}` without space after `:`, implicit null values (`{a:, b}`), and compact single-pair mappings in flow sequences (`[a: 1, b: 2]`).
  - Literal (`|`) and folded (`>`) block scalars with chomping indicators (clip, `-` strip, `+` keep), explicit indentation indicators (`1`..`9`) in either order, more-indented line preservation, and header comments.
  - Single-quoted (`''`) and double-quoted strings with full YAML 1.2 escape sequences (`\0`, `\a`, `\b`, `\t`, `\<TAB>`, `\n`, `\v`, `\f`, `\r`, `\e`, `\ `, `\"`, `\/`, `\\`, `\N`, `\_`, `\L`, `\P`, `\xXX`, `\uXXXX`, UTF-16 surrogate pairs, `\UXXXXXXXX`, and escaped line continuations).
  - Anchors (`&a`), aliases (`*a`), anchor shadowing, document-scoped anchor resets, and merge keys (`<<: *a`, `<<: [*a, *b]`, inline `<<: {k: v}`, with quoted `"<<"` / `'<<'` preserved as literal keys).
  - Multi-document streams (`---` / `...`), `%YAML 1.2` and `%TAG` directives, Core Schema tags (`!!str`, `!!null`, `!!bool`, `!!int`, `!!float`, `!!timestamp`, `!!seq`, `!!map`), non-specific `!`, local (`!service`, `!php/const`) and verbatim (`!<...>`) tags.
  - YAML 1.2 Core Schema typed scalars (null, bool without YAML 1.1 Norway problem, decimal/hex `0x`/octal `0o` ints, floats with `.inf`/`-.inf`/`.nan`/`-0.0`, validated ISO-8601 dates and timestamps).
  - Clear 1-based line and column parse error diagnostics (`YamlError { pos: { line, column }, message }`).
- **Symfony-style YAML 1.2 dumper (`Data.Yaml.Dumper`):**
  - Configurable `indent`, `inlineLevel` (matching `Yaml::dump($v, $inline, $indent)`), and `useLiteralBlocks`.
  - Safe round-trip quoting, special float formatting (`1.0`, `-0.0`, `.inf`, `-.inf`, `.nan`), complex key dumping (`? ...\n: ...`), custom tags, and multi-document dumping.
- **Stack-safe across all runtimes:** All unbounded loops use `ST.while`/`ST.for` and `tailRec`, avoiding stack overflows on official `purs` JS and Python (`pypurs`).

## Repository Layout

- `src/Data/Yaml/Types.purs` : AST (`YamlValue`, `YamlDate`, `YamlError`), IEEE-754-safe `deepEq`, canonical JSON encoder
- `src/Data/Yaml/Scalar.purs` : YAML 1.2 Core Schema scalar resolver, ISO-8601 calendar date/timestamp validator, tag coercion
- `src/Data/Yaml/Escape.purs` : Single/double-quoted string scanner, YAML 1.2 escaper, multiline folding
- `src/Data/Yaml/Parser.purs` : Indentation-sensitive cursor parser
- `src/Data/Yaml/Dumper.purs` : Block/flow YAML 1.2 & Symfony-compatible dumper
- `src/Data/Yaml.purs` : Public API re-exports
- `src/Main.purs` : CLI (`parse`, `multi`, `batch`, `dump`, `inline`, `roundtrip`, `check`, `bench`)
- `test/` : 534 PureScript unit/conformance/stress/fuzz tests, 124-case differential oracle verifier (`verify_oracles.py`), and 40 KB multi-document fixture (`test/fixtures/bench-large.yaml`)

## Running Tests & Parity Verification

```bash
# Run the full PureScript test suite (534 cases) + Ruby LibYAML / yamljs differential oracle (124 cases)
./test.sh

# Cross-compile and verify byte-for-byte parity across all 6 backends (dev profile)
./test-backends.sh

# Final release verification across all 6 backends
./test-backends.sh --release

# Quiet sequential benchmark (run on an idle machine)
./bench.sh
```

See [COMPILER_BOTTLENECKS.md](COMPILER_BOTTLENECKS.md) for detailed backend codegen findings and [SUMMARY.md](SUMMARY.md) for the full test and backend parity matrix.
