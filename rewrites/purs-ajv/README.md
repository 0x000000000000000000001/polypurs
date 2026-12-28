# purs-ajv

A complete, high-performance, 100% pure zero-FFI PureScript rewrite of [`ajv-validator/ajv`](https://github.com/ajv-validator/ajv) (JSON Schema Draft-07 compiler and validator), engineered to compile cleanly and run at native speed across `purjs` (JavaScript/V8), `gopurs` (Go), and `purust` (Rust).

## Highlights

- **100% Pure PureScript (Zero Custom FFI):** Uses only standard PureScript libraries supported by `purjs`, `gopurs`, and `purust`.
- **Full JSON Schema Draft-07 Core Coverage:** Compiles schemas once into a compact, pre-resolved flat Int32 bytecode IR (`CompiledSchema` / `CompiledBatch`) and validates either direct `JValue` trees or flat contiguous Int32 tape arenas (`JDoc` / `DocBatch`).
- **Pure-PureScript ECMA-262 Regex Engine (`Ajv.Regex`):** Automatically compiles JSON Schema `pattern` and `patternProperties` expressions into the fastest semantics-preserving execution plan: 4-byte-at-a-time SWAR fixed-length matchers, prefix-plus-range SWAR matchers, single-range delimiter matchers, ASCII class tables, pre-relocated zero-multiply equivalence-classed DFAs, or ReDoS-proof linear-time Thompson NFAs.
- **Exact Differential Parity vs Ajv v8.21.0:** `268/268` Draft-07 differential test cases (`0` mismatches) plus `15/15` built-in self-tests verified identically on `purjs`, `gopurs`, and `purust`.
- **Structured Error Reporting:** Both fail-fast boolean validation (`validate`, `validateDoc`, `validateBatchBits`) and full Draft-07 error collection (`validateErrors`) with RFC 6901 JSON Pointer `instancePath` and `keyword`.

## Architecture

| Module | Lines | Responsibility |
|---|---:|---|
| [`src/Ajv/Json.purs`](src/Ajv/Json.purs) | 1,519 | Fast pure-PureScript JSON parser preserving exact 32-bit integers vs IEEE-754 numbers, Unicode code-point counting, 4-byte ASCII word packing, sorted canonical object keys, and deep JSON equality. |
| [`src/Ajv/Regex.purs`](src/Ajv/Regex.purs) | 2,670 | ECMA-262 regex parser and multi-tier compiler (`RFixedAsciiSwar`, `RPrefixSingleRangeSwar`, `RRunDelimRun`, `RAllAsciiClass`, `RPrefixAsciiClass`, `RLeadAsciiClass`, pre-relocated `RDfa`, `RNfa`) with flat Int32 serialization. |
| [`src/Ajv/Schema.purs`](src/Ajv/Schema.purs) | 323 | Compact AST/bytecode IR definitions (`CompiledSchema`, `CompiledBatch`, `VmPools`, `ValidationError`) and RFC 6901 JSON Pointer escaping. |
| [`src/Ajv/Compiler.purs`](src/Ajv/Compiler.purs) | 2,353 | Draft-07 schema compiler and two-pass flat bytecode assembler: resolves `$ref` (`#/...`, `~0`/`~1`, `$id` anchors, recursive definitions), prunes no-op keywords, infers O(1) shape-dispatched `oneOf` and closed-object multi-shape tables (`2 <= opt <= 3`), merges regex length bounds, and links multi-schema registries into a single flat bytecode image (`compileSchemaBatch`). |
| [`src/Ajv/Validate.purs`](src/Ajv/Validate.purs) | 2,270 | Direct `JValue` bytecode interpreter and structured `validateErrors` engine. |
| [`src/Ajv/TapeData.purs`](src/Ajv/TapeData.purs) | 296 | Contiguous flat Int32 JSON tape builder (`toJDoc`, `toDocBatch`) combining tape nodes and packed ASCII word bytes into a single buffer with shared cold string/number pools. |
| [`src/Ajv/Tape.purs`](src/Ajv/Tape.purs) | 2,898 | High-speed flat-tape bytecode validator (`validateDoc`, `validateBatchBits`) with single-hoist tail-looping container validators, zero boxed `STRef`s in Go and Rust, zero `Data_Unit_unit()` calls in Rust, and zero per-document reference-count cloning in batch mode. |
| [`src/Ajv.purs`](src/Ajv.purs) | 32 | Public facade module. |
| [`src/Main.purs`](src/Main.purs) | 322 | CLI entrypoint (`selftest`, `validate`, `batch`, `bench`). |

## Draft-07 Keyword Coverage

- **Core & Combinators:** boolean schemas (`true`, `false`), `$ref` (JSON Pointer `#/...` with `~0`/`~1` unescaping, local `$id` anchors, recursive `definitions` / `$defs`), `allOf`, `anyOf`, `oneOf`, `not`, `if` / `then` / `else`.
- **Types & Values:** `type` (single type or union array across `null`, `boolean`, `integer`, `number`, `string`, `array`, `object`), `const`, `enum` (deep JSON equality, including `1 == 1.0` and object key-order invariance).
- **Numbers:** `minimum`, `maximum`, `exclusiveMinimum`, `exclusiveMaximum`, `multipleOf` (IEEE-754 semantics matching Ajv).
- **Strings:** `minLength`, `maxLength` (exact Unicode code point counting, including astral plane surrogate pairs), `pattern`.
- **Arrays:** `items` (single schema and tuple array form), `additionalItems` (boolean and schema), `minItems`, `maxItems`, `uniqueItems` (deep equality), `contains`.
- **Objects:** `properties`, `required`, `additionalProperties` (boolean and schema), `patternProperties`, `minProperties`, `maxProperties`, `propertyNames`, `dependencies` (property-array and subschema forms).

## Verification & Differential Parity

The differential oracle [`test/diff_ajv.mjs`](test/diff_ajv.mjs) runs both upstream Node `ajv` (`v8.21.0`) and `purs-ajv` over **268 Draft-07 test cases** (`148` valid, `120` invalid) covering every keyword, edge case, recursive `$ref` structure, Unicode length, numeric boundary, and combinator interaction:

| Backend | Built-in `selftest` | Differential Oracle vs Ajv v8.21.0 | Compiler Warnings |
|---|---:|---:|---:|
| `purjs` | `15/15` | `268/268` (`0` mismatches) | `0` |
| `gopurs` | `15/15` | `268/268` (`0` mismatches) | `0` |
| `purust` | `15/15` | `268/268` (`0` mismatches) | `0` |

## Benchmark Results

Workload: [`fixtures/bench_workload.json`](fixtures/bench_workload.json) (`858 KB`), containing **4 realistic schemas** (E-commerce Order with `$ref`, `oneOf`, `if`/`then`, `dependencies`, `pattern`, `enum`; User Profile with `allOf`/`not`, `uniqueItems`, `pattern`; Product Catalog with tuple `dimensions`, `contains`, `propertyNames`, `multipleOf: 0.01`; Recursive Expression AST with `$ref` and 5-branch `oneOf`) and **2,000 mixed valid/invalid documents** (`1,179` valid, `821` invalid per pass).

Methodology: Both Node `ajv` (`v8.21.0` on Node `v24.8.0`) and `purs-ajv` compile all 4 schemas once and parse all 2,000 documents once before the timed loop, run 1 warmup pass, and then time `iters=500` full passes (`1,000,000` document validations per run) in-process. Every engine verifies identical counts and per-document rolling checksum (`valid=589500`, `invalid=410500`, `checksum=14802968`). Measured across **1 warmup + 7 sequential interleaved rounds**:

| Engine | Median (`ms/iter`) | Min - Max (`ms/iter`) | Ratio vs Node `ajv` | Speedup |
|---|---:|---:|---:|---:|
| Node `ajv` `8.21.0` (`node v24.8.0`) | `1.2840` | `1.2490 - 1.3070` | `1.000x` | `1.00x` |
| `purs-ajv` (`purjs`) | **`0.6117`** | `0.5997 - 0.6206` | **`0.476x`** | **`2.10x`** |
| `purs-ajv` (`gopurs`) | **`0.4992`** | `0.4913 - 0.5024` | **`0.389x`** | **`2.57x`** |
| `purs-ajv` (`purust`) | **`0.3752`** | `0.3682 - 0.3818` | **`0.292x`** | **`3.42x`** |

## CLI Usage

```sh
# Built-in self-test (15 cases)
purs-ajv selftest

# Validate a JSON document against a Draft-07 schema (prints VALID or structured JSON Pointer errors)
purs-ajv validate schema.json data.json

# Run a differential batch file ([{ "schema": ..., "data": ... }, ...])
purs-ajv batch cases.json

# Run the in-process multi-schema benchmark
purs-ajv bench fixtures/bench_workload.json 500
```
