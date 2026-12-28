# Haskell Rewrites: Empirical `purust` Findings & Recommendations (for `purust v1.4.0+`)

- **Date:** 2026-12-28
- **Compiler profiled:** `purust` @ `044473d` (`--release --no-gpu --no-auto-par`, with `patched-ffi/purust-node-buffer`)
- **Upstream reference compiler:** `GHC 9.10.3 -O2` (Apple M4 Pro, quiet sequential runs, 100% exact parity verified on all 4 projects)
- **Scope boundary:** None of the 4 passes in `/Users/0x1/Documents/htdocs/purust/todo.md` section 6.2 (`STRef`/`STArray` record scalarization in `ST.while`/`ST.for`, `fromMaybe`/`STArray.peek`/`Array.index` fusion, `Deferred`/`Later` dictionary specialization, inline SSO `Ord PursString`) were duplicated in `purust`. This report logs **orthogonal** compiler bugs and general optimization opportunities discovered empirically across the 4 pure zero-FFI `From Haskell` rewrites (`purs-salmon`, `purs-hadolint`, `purs-dhall`, `purs-pandoc`).

---

## 1. Final Quiet Sequential Apple M4 Baselines (`fix-purust` @ `044473d` vs `GHC 9.10.3 -O2`)

*(Measured sequentially at calm load with upgraded `fix-purjs` @ `43bfada`, `fix-gopurs` @ `8c568257`, and provisional `fix-purust` @ `044473d`; full raw data in `reports/BENCHMARKS_HASKELL.md` / `reports/benchmarks_haskell.json`.)*

| Rewrite | Workload (100% exact parity) | GHC 9.10.3 `-O2` | `purjs` (`43bfada`) | `gopurs` (`8c568257`) | `purust` (`044473d`) | `purust` / GHC |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| `purs-salmon` (`round1`, same layout) | 8-graph suite (100k nodes, `dense32`) | 12,267.0 ms | *6/8 (SO 100k chain)* | **8,101.7 ms** (0.66x) | 11,767.7 ms | **0.96x** (`0.52x` on `chain 1M`) |
| `purs-salmon` (`DagCompact`, flat array) | 8-graph suite (100k nodes, `dense32`) | 12,267.0 ms | **2,185.9 ms** (0.18x) | 4,463.0 ms (0.36x) | 6,310.0 ms | **0.51x** (V8 beats `purust` 2.89x, Go 1.41x) |
| `purs-hadolint` (65 `DL*` rules) | 30 Dockerfiles (1 iter; 95.4 KB, 348 diags) | 138.19 ms (`dl-only`) / 941.04 ms (`full`) | 17.25 ms (0.12x) | 9.41 ms (0.07x) | **7.95 ms** | **0.06x** (`dl-only`) / **0.008x** (`full`) |
| `purs-dhall` (parse+typecheck+NbE+CBOR/SHA256) | 8 programs (1 iter; 5,527 B CBOR) | 18.06 ms | **2.47 ms** (0.14x) | 2.76 ms (0.15x) | 4.19 ms | **0.23x** (V8 & Go beat `purust`!) |
| `purs-pandoc` (MD->AST->4 filters->HTML5) | 12 docs (1 iter; 142.8 KB MD -> 364.8 KB HTML5) | 78.45 ms | 20.40 ms (0.26x) | **13.10 ms** (0.17x) | 14.20 ms | **0.18x** (Go beats `purust`) |

Notice three striking signals where `purjs` (V8) or `gopurs` beat `purust` (`044473d`) despite Rust `-O3 + ThinLTO`:
1. **`purs-dhall`**: `purust` (`4.19 ms`) lags both `purjs` (`2.47 ms`) and `gopurs` (`2.76 ms`) due to a single missing `is_ascii_fast()` propagation in `Data_String_CodeUnits_slice_eq` (~44% of CPU).
2. **`purs-salmon` `DagCompact`**: `purust` (`6.31 s`) lags `purjs` (`2.19 s`) and `gopurs` (`4.46 s`), especially on `dense32` (`2.93 s` vs `0.73 s` V8 / `1.85 s` Go), due to `Rc` heap boxing of flat scalar ADTs (`Fnv`, `U64`) + `thread_local! OnceCell` constant-array lookups in `hashText`, plus section 6.2 record-bundled `STArray` fields.
3. **`purs-pandoc`**: `purust` (`14.20 ms`) is slightly behind `gopurs` (`13.10 ms`) due to 169 unspecialized `Data_Foldable_foldMap` `Rc` closure allocations in `Pandoc.Walk` (~25% CPU) and dense Euclidean `mod` (`147` samples).

---

## 2. Compiler Correctness Bugs Uncovered (Ready to Fix in `v1.4.0`)

### Bug 1: `E0382` (use of moved value) on multi-use re-boxing of unboxed `Option<Value>` locals
- **Triggered by:** `purs-hadolint` `Main.dropRuntimeArgs` (result of `Data.Array.index` inspected across 3 branches).
- **Symptom:** Generated Rust re-boxed the unboxed `Option<Value>` local by move in multiple branches:
  ```rust
  match purs_local_2 { Some(__ub_v) => Rc::new(Maybe::Just(__ub_v)), None => ... }
  ```
  failing `rustc` with `E0382: use of moved value` (worked around in `purs-hadolint/src/Main.purs` via a small helper).
- **Recommended fix:** When an unboxed `Option<T>` local has >1 syntactic use (or non-last use), bind `Some(ref __ub_v)` and clone `__ub_v.clone()` during re-boxing instead of moving out of the `Option`.

### Bug 2: `E0599` (`.call_effect_ref()` on `&!`) in Effect/ST TCO (`__purust_etco_*`)
- **Triggered by:** `purs-pandoc` `findMatchingOpener` (a tail-recursive `ST` helper calling `go (i - 1)` inside an `ST` bind/branch).
- **Symptom:** Effect/ST TCO emitted `(&({ ... continue '__purust_etco_...; })).call_effect_ref()`, attempting to call `.call_effect_ref()` on Rust's never type `&!` (worked around in `purs-pandoc` by rewriting `findMatchingOpener` with `ST.while`).
- **Recommended fix:** In `EmitLoops` / `AppTcoEmit` / `Effects`, detect when a lowered subexpression ends in a `continue '__purust_etco_*` jump (divergent statement) and emit it directly without wrapping in `(&(...)).call_effect_ref()`.

### Bug 3 (Shared PBO Soundness Bug): Unsound `let` hoisting of `Array.unsafeIndex` across short-circuiting `&&`
- **Triggered by:** `purs-pandoc` (`hi > lo && isSpaceOrTab (unsafeIndex codes (hi - 1))` and `i + 1 < total && isJust (parseTableAlignments (unsafeIndex lines (i + 1)))`).
- **Symptom:** `purescript-backend-optimizer` floated the `unsafeIndex` binding created by inlining the RHS helper above the LHS bounds check `hi > lo` / `i + 1 < total`, causing out-of-bounds panics in `gopurs` (`index out of range [-1]`) and `TypeError` in `purjs`.
- **Recommended fix:** Treat `Data.Array.unsafeIndex` / `unsafeIndexImpl` / `OpArrayIndex` as partial (may trap on out-of-bounds) in PBO's purity/floating predicate so bindings containing unsafe indexing are never hoisted across guarding branches or short-circuit `&&` / `||`.

---

## 3. Orthogonal General Performance Passes (Not Covered by `todo.md` Section 6.2)

### P0 (`purs-dhall`, ~44% of active CPU): O(N^2) prefix ASCII rescan in `Data_String_CodeUnits_slice_eq`
- **Evidence (`sample` profile + `/tmp/hs-wave/purs-dhall/purust/purust_output/Purs_Dhall_Parser/src/lib.rs:206`):**
  - `Data_String_CodeUnits_slice_eq`: **527 samples** (+ 54 in `_platform_memcmp`) out of ~1,200 active samples (~44% of total runtime!).
  - `SCU.slice pos (pos + n) st.input == s` lowers to:
    ```rust
    Purs_Data_String_CodeUnits::Data_String_CodeUnits_slice_eq(__sl_b, __sl_e, __sl_s.as_str(), purs_local_1)
    ```
    even though `Data_String_CodeUnits_slice_eq_ascii` already exists in the prelude! Because `slice_eq` receives only `&str`, it executes `if bytes[..stop].is_ascii()` on every single parser lookahead, rescanning `0..pos` quadratically across the input string.
- **General fix:** Pass `&PursString` (or check `__sl_s.is_ascii_fast()`) at `slice_eq` lowering sites so ASCII inputs dispatch directly to `slice_eq_ascii` in O(needle.len()). Expected gain on `purs-dhall`: **~1.8x faster** (`437 ms -> ~240 ms`), plus broad gains on every PureScript string parser.

### P1 (`purs-hadolint`, >55% of active CPU): Legacy boxed `Data_String_CodeUnits_toCharArray` (`Vec<Value>`)
- **Evidence (`sample` profile + `/tmp/hs-wave/purs-hadolint/purust/purust_output/Purs_Hadolint_Parser/src/lib.rs:298,397,546`):**
  - `__purust_legacy_Data_String_CodeUnits_toCharArray`: **186 self samples** (#1 leaf symbol), driving `drop_in_place<Value>` (**189 samples**), `Value::clone` (**117 samples**), and `drop_perceus_slow`/`mi_malloc`/`mi_free` (**218 samples**).
  - `toCharArray` still allocates a boxed `Vec<Value>` of `Value::Char` elements (11 call sites in `Hadolint.Parser` alone).
- **General fix:** Add a compact `Value::CharArray` / `Vec<u16>` (or `Vec<u8>` ASCII fast path) representation for `Array Char` (analogous to `Value::ByteArray` / `Int32Array`), and fuse `toCharArray s` followed by `map`/`foldl`/indexed loops directly over `PursString::as_bytes()` when `s.is_ascii_fast()`.

### P2 (`purs-salmon` `dense32`, 1.94x slower than V8): Heap `Rc` boxing of flat scalar-field ADTs + `thread_local!` constant array lookups
- **Evidence (`/tmp/hs-wave/purs-salmon/purust/purust_output/Purs_Salmon_Op_Ref/src/lib.rs:132-142,172,473-482` and `Purs_Salmon_Internal_U64/src/lib.rs:198-206`):**
  - Every `mkRef` heap-allocates multiple `Rc<Fnv>` (inner loop returns `Rc<Fnv>` even inside `fnvString__unboxed`, and `hashText` wraps intermediate `Fnv` in `Rc::new(Fnv::Fnv(...))` at line 479), 3+ `Rc<U64>` inside `splitmix64`/`mul64` (because `splitmix64` has no unboxed variant), a boxed `Vec<Value>` of 11 chars for `fromCharArray`, AND performs 11 `thread_local! OnceCell` + `Rc::clone` lookups into `Salmon_Op_Ref_base64Digits` (`L132-142`).
- **General fix:**
  1. Unbox small non-recursive single-constructor scalar-field ADTs (all fields `Copy`: `i64`/`f64`/`bool`/`char`) as by-value Rust structs (`#[derive(Copy, Clone)]`, no `Rc`) across intra-module and cross-module unboxed workers.
  2. Emit constant literal arrays (`Array Char`, `Array Int`, `Array String`) as `static` Rust slices (`&'static [char]`, `&'static [i64]`) with direct bounds-checked indexing instead of `thread_local! OnceCell<Value>` + `Value::clone` on every element lookup.
  3. Specialize fixed-size `fromCharArray [c0, c1, ...]` directly into stack-buffered `PursString` construction without allocating a `Vec<Value>`.

### P3 (`purs-pandoc`, ~115 samples / ~25% CPU): Unspecialized `Data_Foldable_foldMap` on `Array` allocating `Func1::Shared` per AST node
- **Evidence (`sample` profile + `/tmp/hs-wave/purs-pandoc/purust/purust_output/Purs_Pandoc_Walk/src/lib.rs:126`):**
  - **169 call sites** in `Purs_Pandoc_Walk` emit `Data_Foldable_foldMap(Data_Foldable_foldableArray(), dict, Func1::Shared(Rc::new(move |a0| ...)))`, allocating a heap `Rc` closure on every `Emph`/`Strong`/`Link`/`Span`/`Para`/`Header` node in `queryBlock`/`queryInline`.
- **General fix:** Lower `Data.Foldable.foldMap` (and `foldl`/`foldr`) applied to `foldableArray` directly into an inline `for` loop over the array slice, and specialize `Monoid` dictionary calls (`mempty`, `append`) when the concrete `Monoid` instance is known at the call site (e.g. `DocMetrics`, `Array`, `Additive`, `String`).

### P4 (`purs-salmon` + `purs-pandoc` + `purs-dhall`): Higher-order `ST` iterator inlining & borrowed `&Func1` / `<F: Fn>` in recursive AST walks
- **Evidence:**
  - `Salmon_Op_DagCompact_adjacency__eff` (`Purs_Salmon_Op_DagCompact/src/lib.rs:653-775`): `eachEdge` is not inlined into `pack`, allocating 2 `Rc` closures per visit plus an `Rc` `ST` thunk per edge across 4 passes; `ST.while` in `among` (`L715`) allocates an `Rc` closure + `mk_typed_func` adapter on every condition check.
  - `Salmon_Op_Dag_foldDag` (`Purs_Salmon_Op_Dag/src/lib.rs:2215-2255`): `foldl forward ... preds` allocates a fresh `Func2::Shared(Rc::new(...))` on every visited node.
  - `Pandoc.Walk.walkInlineInInline`: clones `Func1::Shared` (`purs_local_0.clone()`) on every child recursion and allocates boxed `Value` arrays (`into_class_shared` + `Value::box_shared`) even for unchanged leaves.
- **General fix:** Inline small local higher-order `ST` iterators (`eachEdge`), pass loop-invariant non-escaping function parameters as `&Func1` / `<F: Fn(...)>` without cloning `Rc` per recursive step, and preserve typed `Vec<Inline>` / `Vec<Block>` fields inside monomorphic recursive ADTs instead of boxing to `Value::Array`.

### P5 (`purs-dhall` ~22% CPU + `purs-hadolint`): Boxed `Value` parser state records, `Array.span` `Record_a`, and `CodePoints.indexOf`
- **Evidence:**
  - `purs-dhall`: Parser `State { input, len, pos }` stays boxed `Value`, causing **118 `Value::clone` + 51 `mi_free` + 38 `drop_in_place<Value>`** and `try_unique_mut_in_value` on every cursor step; `Expr`/`Val` ADTs clone `Value` across recursive `eval`/`conv` calls instead of borrowing `&Expr`/`&Val`.
  - `purs-hadolint`: `Array.span` in `dropFlagArg` constructs a dynamic string-keyed `Record_a` (`set_field("init", ...)` + `__purust_dyn_get_slow("rest")`), constant string arrays re-allocate `mk_array(vec![...])` per call, and `Data.String.CodePoints.indexOf` spends 24 samples in `core::str::count::do_count_chars` even on ASCII strings (`is_ascii_fast()` makes byte offset == code point index in O(1)!).
- **General fix:** Keep known closed-shape records (`{ input, len, pos }`, `{ init, rest }`) in typed structs across module/helper boundaries; hoist constant literal arrays to `static`/CAF; add `is_ascii_fast()` O(1) short-circuit to `Data.String.CodePoints.indexOf`.

### P6 (`purs-pandoc`, 147 samples #1 leaf): Euclidean `mod` with positive constant divisors & `STArray<Value>` boxing
- **Evidence:** `Main_hashCodes__vborrow` spent **147 samples** (single hottest leaf in `purs-pandoc`) in signed Euclidean `mod` (`rem_euclid` / zero-divisor check) inside a tight loop; `scanAndResolveBrackets` spent **73 samples** pushing boxed values into `STArray<Value>`.
- **General fix:** For `mod x C` with known constant `C > 0` (and especially power-of-2 `C`, or known non-negative `x`), emit `x % C` with fast non-negative/bitmask path; extend `STArray` typed element unboxing to homogeneous closed-record/ADT `STArray`s.

---

## 4. Cross-Reference to `todo.md` Section 6.2 (Already Owned by `purust v1.4.0`)

The following hotspots observed in our benchmarks map directly to passes already planned in `/Users/0x1/Documents/htdocs/purust/todo.md` section 6.2 and were intentionally NOT implemented in `purust`:
1. **Record-bundled `STRef`/`STArray` scalarization in `ST.while`/`ST.for`**: Directly hits `purs-salmon` `DagCompact` (`table.slots`, `v.preds`, `v.start`, `v.next`, `v.first`, `v.mark`) and `purs-cmark` (`parseBlocksArena`, `matchOpenContainers`, `openNewBlocks`).
2. **`fromMaybe`/`STArray.peek`/`Array.index` fusion**: Directly hits `purs-salmon` `DagCompact` open-addressing probes (`peekInt`), `purs-cmark`, and `purs-dhall` (`Dhall.Sha256`/`Dhall.Binary` `array_get_opt_slow`).
3. **`Deferred`/`Later` dictionary specialization**: Directly hits `purs-salmon` `DagCompact` (`Later` monad) and `round1` (`Cofree`/`Lazy`).
4. **Inline SSO `Ord PursString` fast path**: Directly hits `purs-salmon` `round1` 11-byte `Ref` `Data.Map` comparisons and `purs-dhall` / `purs-hadolint` short identifier map lookups.
