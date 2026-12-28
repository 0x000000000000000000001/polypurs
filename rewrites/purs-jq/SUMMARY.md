# `purs-jq` Summary

Pure zero-FFI PureScript 0.15 rewrite of the `jq` query language engine and backtracking bytecode VM (targeting `itchyny/gojq` on the `polypurs` Rewrite Benchmark Roadmap).

## Architecture & Scope

| Module | Total LOC | Code LOC | Responsibility |
|---|---:|---:|---|
| `src/Jq/Json.purs` | 1,268 | 1,132 | Dynamic `JValue` ADT, RFC 8259 JSON parser (with `\uXXXX` & UTF-16 surrogate pairs), pure PureScript Dragon4 shortest-round-trip IEEE-754 number formatter with `-0` preservation, double-rounding-free `jqRound`, Unicode code-point ordering, `jq` equality/relational/total ordering, O(N) `SC.joinWith` serializer with unescaped fast path, and O(K log K) `Map`-backed dedup for large objects |
| `src/Jq/Ast.purs` | 109 | 96 | Typed AST for `jq` expressions, hygienic `EBuiltin` internal calls, patterns, function definitions, object entries, and string interpolation |
| `src/Jq/Lexer.purs` | 495 | 464 | Unicode code-point tokenizer with `#` comments, leading-dot (`.5`) and trailing-dot (`1.`) floats, nested `"\(...)"` string interpolation stack, `@format` tokens, and whitespace-adjacency tracking |
| `src/Jq/Parser.purs` | 678 | 611 | Recursive-descent / precedence-climbing parser matching `jq` / `gojq` grammar (`def`, `label`/`break` in pipes/commas/`//`, `|`, `,`, `as`, `//`, non-associative updates, `or`, `and`, comparisons, arithmetic, unary `-`, `try`/`catch` unary precedence, `ExpD` object literal values with pipes, non-empty destructuring patterns, strict empty-parens call rejection) |
| `src/Jq/Bytecode.purs` | 163 | 146 | Two-level hot/cold bytecode IR (29 hot `Instr` ordered by frequency + 30 cold `CtrlInstr`, zero dead opcodes), arity-split `Builtin0` (44) and `Builtin1` (15) with zero dead entries, `PathSeg`, and `Program` |
| `src/Jq/Builtins.purs` | 1,504 | 1,351 | Binary/unary operators, guarded float indexing/slicing, full `getpath`/`setpath`/`delpaths` (including nested slices, `null` slice creation, and fractional negative index parity), `//`-fallback `from_entries`, arity-split `evalBuiltin0`/`evalBuiltin1` covering 75+ stdlib builtins, strict RFC 3629 UTF-8 / base64 codecs, and `@text`/`@json`/`@html`/`@uri`/`@csv`/`@tsv`/`@sh`/`@base64`/`@base64d` formatters |
| `src/Jq/Compiler.purs` | 1,116 | 984 | Bytecode compiler with compile-time `Int` symbol interning for variables and functions, collision-free `$`-prefixed internal thunks and temporaries, lexical `def` closure capture (multi-arity filter & `$val` params with `jq`/`gojq` dual binding), `jq`-ordered Cartesian evaluation for indexing/slicing/`setpath`, lexical `label`/`break` resolution, slot-addressed control frames, hygienic `EBuiltin` desugaring, unified `limit`/`nth` path-preserving compilation, `pick`, `walk`, `recurse`, `paths`, `del`, `*_by`, `combinations`, `while`/`until` |
| `src/Jq/VM.purs` | 1,246 | 1,106 | Nominal-ADT stack-safe fused `tailRec` backtracking stream VM (7-field `VMState` + 10-field `AuxState`), intrusive `Int`-keyed `Assoc` scope lists, direct stack pattern matching with zero-overhead `pathDepth == 0` fast path, full path tracking across `getpath`/`nth`/`limit`/`label`/`try`/`?`, O(1)-memory streaming `range`, and clean stack unwinding |
| `src/Jq.purs` | 51 | 45 | Public API (`compile`, `evalValue`, `run`, `runStream`) |
| `src/Main.purs` | 106 | 89 | 4 deterministic benchmark workloads (`W1_orders_agg`, `W2_tree_walk`, `W3_vm_qsort`, `W4_update_paths`) verified bit-for-bit against `/usr/bin/jq` |
| **Core `src/` Total** | **6,736** | **6,024** | **Zero manual FFI** (standard PureScript core libraries only) |
| `test/Test/Cases.purs` | 210 | 195 | Conformance tests part 1 (JSON, indexing, slicing, pipes, operators, booleans, `if`, `//`, `try`/`catch`) |
| `test/Test/Cases2.purs` | 260 | 247 | Conformance tests part 2 (variables, destructuring, `reduce`, `foreach`, `label`/`break`, `def`, updates, `path`/`del`, interpolation, formats, 70+ builtins, real-world pipelines) |
| `test/Test/Cases3.purs` | 413 | 374 | Wave 1 + Wave 2 adversarial, deep `gojq`/`jq` parity & mutation-killing regression suite (378 cases covering nested control frames, full path/slice/getpath/nth/pick semantics, multi-arity `def`, `ExpD` object values, `try`/`catch` precedence, Cartesian evaluation order, `jqRound`, `from_entries`, >16-key Map dedup, Dragon4 boundaries, cross-backend floats/Unicode/surrogates, compiler hygiene, unwinding, parser/lexer) |
| `test/Test/Fuzzer.purs` | 606 | 555 | Deterministic zero-FFI PRNG differential fuzzer generating **600 randomized JSON + query test cases** across 12 language & builtin families (50 per family) |
| `test/Test/Main.purs` | 330 | 305 | Portable zero-FFI runner executing all 757 conformance/API tests + all 600 randomized fuzz tests with dual overflow-safe modular digests |
| **Test `test/` Total** | **1,819** | **1,676** | **1,357 total verified tests (757 conformance/API + 600 differential fuzz)** |

**LOC comparison vs upstream**: Upstream `itchyny/gojq` core engine (Go parser, lexer, compiler, bytecode VM, builtins, encoder, CLI) is ~14,500 Go LOC (~10,000+ non-test engine LOC excluding generated yacc tables). `purs-jq` implements the JSON codec, Dragon4 IEEE-754 formatter, lexer, parser, bytecode compiler, backtracking VM, formatters, and 75+ builtins in **6,736 total LOC (6,024 code LOC)** of pure PureScript with zero FFI.

## Wave 2 Highlights: `gojq` Parity, Differential Fuzzing & VM Optimization

1. **Deep `gojq` / `jq` Language & Path Parity**:
   - **Full path & slice expressions**: Fixed `path(.[2:])` / `path(.[:2])` / `path(.[null:null])` to always emit both `"start"` and `"end"` keys (`null` when open), added strict slice object validation in `jValueToPath`, enabled full path tracking through `getpath` (`path(getpath(...))`, `getpath(...) |= ...`, `del(getpath(...))`), added `setpath` slice creation on `null` and recursive nested `setpath` / `|=` / `=` through array slices (`setpath([{"start":1,"end":3}, 5]; 99)`, `.[1:4][1] |= . + 100`, `.[1:5][1:3] |= [99]`), added simultaneous nested `delpaths` through array slices and slice-of-slices, and added hygienic `pick(pathexps)`.
   - **Path-preserving `nth(n; expr)` & unified `limit(n; expr)`**: Replaced `foreach`+variable desugaring of `nth/2` with a unified `LimitPoint { skip, rem }` VM frame (`CtrlLimitStart isNth slotId`), enabling `path(nth(1; .[]))`, `nth(1; .[]) |= . * 10`, `del(nth(1; .[]))`, fractional/multi-valued `n`, and short-circuiting with zero extra stacks.
   - **Multi-arity `def f(a; b)` & grammar parity**: Fixed `$val` parameters (`def f($x): ...`) to bind both `$x` and the 0-arg filter `x` matching `jq`/`gojq` (including `def f(x; $x)` and `def f($x; x)` left-to-right shadowing), rejected invalid empty `f()` call syntax, and enabled `def`/`label` in comma items and `//` right-hand sides (`[1, label $x | 2, break $x, 3]`, `[1, def f: 2; f, f + 1]`).
   - **Builtin semantics**: Fixed `transpose` with `null` rows (`[[1,2], null] | transpose`), `indices`/`index`/`rindex` on `null` and objects, `recurse(f)` (real `jq`/`gojq` `recurse/1` does not implicitly filter out `null`), `jqRound` IEEE-754 double rounding on `0.49999999999999994`, `-0.49999999999999994` (preserving `-0`), and `|n| >= 2^52`, `from_entries` `//`-fallback on falsy keys (`null`/`false`), and `delpaths` fractional negative indices in `(-1, 0)`.
   - **Grammar, hygiene & Cartesian evaluation parity**: Aligned `try`/`catch` handler precedence to `parseUnary` (`try 1 catch 2 + 3 == 4`), aligned object literal values with jq/gojq `ExpD` grammar (allowing pipes `{a: .items | length}` and unary `-`, while rejecting unparenthesized binary ops and `if`/`try`/`reduce`/`foreach`), rejected empty `[]`/`{}` destructuring patterns, prefixed all compiler-generated `$__vp_*` thunks and `freshName` symbols with `$` to prevent user `def`/`$var` collisions, and aligned multi-valued index, slice, and `setpath` Cartesian evaluation order (`index`/`start`/`end`/`val` outer, `base`/`path` inner, preserving path tracking).
2. **600-Query Deterministic Differential Fuzzer (`test/Test/Fuzzer.purs`)**:
   - Generates 600 randomized JSON documents + queries across 12 families (50 each): nested path expressions & `pick`, `setpath`/`delpaths`/`del`, update operators & `|= empty`, `label`/`break`/`limit`/`first`/`last`/`nth`/`range`, multi-arity `def` & closures/shadowing, `transpose`/`combinations`/`while`/`until`/`indices`/`index`/`rindex`, `reduce`/`foreach`/destructuring, arithmetic/comparisons/control flow, sorting/grouping/aggregation, strings/Unicode/interpolation/`@formats`, recursive tree traversals (`walk`/`recurse`/`..`/`paths`), and compound multi-stage pipelines + error parity.
   - Executed by **all 6 PureScript backends** inside `Test.Main` (verified via SHA-256 stdout digest) AND live-diffed against `/usr/bin/jq` in `./test.sh` (**600 / 600 matched, 0 diffs**).
3. **Pure PureScript VM Dispatch & Runtime Optimization (Zero FFI)**:
   - Converted `VMState` and all VM frames to nominal `data` ADTs with a 7-field hot `VMState` + 10-field cold `AuxState`, fused `stepVM` + 29 hot opcodes directly into `tailRec go` (30 cold opcodes in `execCtrl`), replaced `popVal` `Maybe`/`Tuple` boxing with direct stack matching and a zero-overhead `pathDepth == 0` fast path, interned variable and function symbols to compile-time `Int` IDs with intrusive `Assoc` lists, split builtins by arity (`Builtin0`/`Builtin1`), hoisted `nextPc = pc + 1`, eta-expanded lookup helpers, and replaced O(N^2) JSON/format string concatenation with O(N) `SC.joinWith` + unescaped-string fast path.
   - **Verified `--release` codegen wins** (details in [`COMPILER_BOTTLENECKS.md`](./COMPILER_BOTTLENECKS.md)):
     - `purjs`: hot VM loop fused into `while (true)` with `0` `Step.Loop` allocations and `0` `{...st}` spreads (down from 223), hot LOC `2,017 -> 741` (-63%).
     - `gopurs`: total Go LOC `93,611 -> 69,011`, `Jq.VM` LOC `26,755 -> 10,816` (-60%+), inline recursive `P_snap` structs `129 -> 0`, `Semiring Int` reboxes `74 -> 7` (-91%), `r.Apply` `23 -> 6` (-74%), plus 2,561 `__adt_pack_` fusions.
     - `purust`: `Purs_Jq_VM` LOC `8,625 -> 5,374` (-38%), `make_mut_in_value` `221 -> 2` (0 on `VMState`), `__purust_dyn_*_slow` `828 -> 12` (0 on `VMState`).
     - `phpurs`: hot VM loop fused into `goto tco_pure_loop_` (`0` `new Loop`), `clone $st` `266 -> 0`, `Maybe_Just`/`Tuple` `176/144 -> 15/3`, hot LOC `3,401 -> 1,259` (-63%).
     - `pypurs`: `{**st}` dict copies `261 -> 0`, `Maybe`/`Tuple` allocs `215 -> 45`, hot LOC `929 -> 448` (-52%).

## Conformance, Differential Fuzz & Live Oracle Verification

- **PureScript conformance & API suite (`./test.sh`)**: **757 / 757 passed** (`failed=0`, digest `85229:22560049`).
- **Deterministic differential fuzzer (`./test.sh`)**: **600 / 600 executed** (`ok=588 err=12`, digest `595812:31984878`).
- **Live raw-string differential verification vs `/usr/bin/jq` (`jq-1.7.1-apple`)**:
  - Conformance suite: **721 / 721 matched, 0 diffs** (23 `jq17Skip` strictly for documented jq 1.7 vs gojq/IEEE-754 differences such as decnum notation, `leaf_paths`, `add/1`, `toboolean`, `finites` on `nan`, lone-surrogate U+FFFD recovery, strict base64 padding, jq 1.7 `indices` UTF-8 byte offsets, jq 1.7 `try (break $x) catch` sentinel leak, and single-doc JSON rejection).
  - Randomized fuzz suite: **600 / 600 matched, 0 diffs** (0 skipped).
  - **Combined live `jq` parity: 1,321 / 1,321 matched, 0 diffs**.
- **Mutation verification**: All non-equivalent Wave 2 surviving mutants (nested `CtrlPathStart`, `overTopPath`, `expandSliceDel` `sliceLen = e - s`, >16-key `objFromPairs` Map dedup, Dragon4 unequal margins and `isEven` tie-to-even boundaries, and `setPath` NaN/Inf guards) are verified killed by permanent regression tests in `test/Test/Cases3.purs` (and `CtrlBreak` `sCatchS` was verified mathematically equivalent because `backtrack` immediately restores all 4 stacks from the popped `ForkPoint`'s `SavedSnapshot`, while `w2_break_unwind_catch_m12_gojq` still locks down `break` unwinding across inner `try`/`catch`).
- **Benchmark workload parity (`ITERS=1 ./bench.sh`)**: All 4 workloads (`W1_orders_agg`, `W2_tree_walk`, `W3_vm_qsort`, `W4_update_paths`) match `/usr/bin/jq` bit-for-bit across all 6 PureScript backends.

## Cross-Backend Parity Matrix (`./test-backends.sh`)

Every backend passed all **757 conformance/API tests + 600 randomized fuzz tests (1,357 total)** in both `--dev` and `--release` profiles (and all 4 `Main` benchmark workloads in `--release`):

| Backend | Compiler Version | Conformance + Fuzz (`--dev`) | Conformance + Fuzz (`--release`) | Output Parity vs `purs` JS (`sha256`) | Benchmark Parity (`Main` `--release`) |
|---|---|---|---|---|---|
| Official `purs` JS (oracle) | `purs 0.15.15` / Node v24.8.0 | 757 + 600 PASS | 757 + 600 PASS | `795913851132ab76` (oracle) | Exact match vs `jq` |
| `purjs` | `purjs 1.0.2` / Node v24.8.0 | 757 + 600 PASS | 757 + 600 PASS | `795913851132ab76` (EXACT) | Exact match vs `jq` |
| `gopurs` | `gopurs 1.8.0` / Go 1.27.0 | 757 + 600 PASS | 757 + 600 PASS | `795913851132ab76` (EXACT) | Exact match vs `jq` |
| `purust` | `purust 1.1.0` / Cargo | 757 + 600 PASS | 757 + 600 PASS | `795913851132ab76` (EXACT) | Exact match vs `jq` |
| `phpurs` | `phpurs 1.4.1` / PHP 8.5.4 | 757 + 600 PASS | 757 + 600 PASS | `795913851132ab76` (EXACT) | Exact match vs `jq` |
| `pypurs` | `pypurs 1.0.0` / Python 3.12 | 757 + 600 PASS | 757 + 600 PASS | `795913851132ab76` (EXACT) | Exact match vs `jq` |

## Key Compiler Bugs & Bottlenecks Logged in [`COMPILER_BOTTLENECKS.md`](./COMPILER_BOTTLENECKS.md)

1. **`phpurs` 1.4.1 `--release` LICM miscompilation (NEW in Wave 2)**: LICM hoists property reads of `*__phpurs_unboxed` pass-by-reference out-parameters (`$__phpurs_ru_*`) above fused `Array.foldl` `while` loops before the out-parameter is initialized, causing `Undefined variable` and corrupting loop state.
2. **`phpurs` 1.4.1 `EuclideanRing Int` `mod` bug**: Lowers Euclidean `mod` directly to PHP truncating `%` (`mod (-7) 3 == -1` instead of `2`).
3. **`purust` 1.1.0 remaining VM bottlenecks**: Single-constructor ADTs (`VMState`, `AuxState`) emit `__purust_take -> None` instead of in-place field mutation, `tailRec` still boxes `Step::Loop` in `Rc` (196 sites), enum dispatch uses `else if matches!` chains (224 sites) instead of `match`, and `JArr`/`JObj` payloads erase to `UnknownType`.
4. **`purjs` / `pypurs` / `gopurs` remaining VM bottlenecks**: `purjs` (87 hot `if` checks) and `pypurs` (124 hot `if` checks) lack dense-tag `switch`/`match` lowering; `purjs` skips `$trm` scalar replacement when a cold branch calls a non-inlined helper; `gopurs` and `pypurs` still box `Step::Loop` in `tailRec`, and `gopurs` retains 7 `Semiring Int` reboxes in cold `switch` arms.
5. **Stdlib divergences**: `phpurs-numbers` & `gopurs-numbers` `Data.Number.Format.toString`, `Ord String` UTF-16 vs UTF-8 ordering, lone surrogates in `CodePoint`, and non-finite `Int.floor`/`Int.ceil` (all mitigated portably in pure PureScript inside `purs-jq`).

## Scripts

- `./test.sh`: Compiles with official `purs`, runs all 757 conformance/API tests + 600 deterministic randomized fuzz tests, and executes strict raw-string live differential parity against `/usr/bin/jq` (with 5-second per-query timeout guard) across all 1,321 queries.
- `./test-backends.sh`: Compiles and executes all 757 conformance + 600 fuzz tests across all 6 backends (`PROFILE_FLAG=--dev` default; supports `PROFILE_FLAG=--release`) and enforces bit-for-bit SHA-256 stdout parity against official `purs` JS.
- `./bench.sh`: Builds `--release` artifacts for all 6 backends, exports deterministic JSON/jq fixtures, verifies exact output parity across all backends + native `jq` (and `gojq` if installed), and runs quiet sequential timing iterations (`ITERS=5` default).
