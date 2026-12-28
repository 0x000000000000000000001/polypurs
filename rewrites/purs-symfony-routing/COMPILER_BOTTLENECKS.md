# Compiler Bottlenecks & Backend Findings (`purs-symfony-routing`)

All findings below are empirical observations from compiling and running `purs-symfony-routing` (zero-FFI PureScript 0.15 radix/prefix-tree URL router + PCRE-subset regex engine + RFC 3986 URL generator) across six backends: official `purs` JS (0.15.15), `purjs`, `gopurs`, `purust`, `phpurs`, and `pypurs`.

Every generated code excerpt was captured directly from compiler artifacts under `build/`. Hard compile errors (#1, #2) remain unworked-around in source code; runtime miscompilations (#3, #8, #9) are fully documented below alongside the clean idiomatic refactors that preserve 6/6 cross-backend parity.

---

## Summary Matrix

| # | Severity | Backend(s) | Profile | Category | Impact |
|---|---|---|---|---|---|
| 1 | Hard compile error | `gopurs` | `--release` | BCE cloner codegen bug | `go build` fails: `label end_branch_5_f0 defined and not used` |
| 2 | Hard compile error | `purust` | `--release` | Ownership / last-use bug | `rustc` fails: `E0382: use of moved value` on `array_get_opt` literal guard |
| 3 | Runtime crash / perf | `pypurs`, `phpurs`, `gopurs` | `--dev` & `--release` | `Either.bind` join-point non-TCO | `pypurs` hit `RecursionError` at ~330 routes; 2 closures/iter in PHP & Go |
| 4 | O(N^2) hot loop | `gopurs` | `--dev` | Unspecialized `Array.index` on `[]int64` | Re-boxes `[]int64 -> []int32 -> []Value` on every character in `scanNotSep` |
| 5 | Hot dispatch allocs | `purjs`, `gopurs`, `phpurs`, `pypurs`, `purust` | `--dev` & `--release` | String indexing (`CodeUnits.charAt`) & ASCII hoisting | Per-char substring/tuple/Maybe allocations and unhoisted ASCII checks |
| 6 | Hot dispatch overhead | `gopurs`, `purust` | `--dev` & `--release` | `newtype` record field lookup & `ST.run` boxing | Dynamic `RecordGet` per radix hop; `STArray` boxing before refactor |
| 7 | Packaging / runtime | `phpurs`, `purust`, all | all | Missing `phpurs-control`, `argv` prefix skew, `--threaded` | Warning on `Control.Extend`; 1-slot vs 2-slot `Node.Process.argv` |
| 8 | Silent miscompilation | `gopurs` | `--dev` & `--release` | `PrivateSTRegions` opaque thunk lowering | `STArray.unsafeThaw`/`length`/`pop`/`peek`/`poke` left as uninvoked `r.Func` thunks |
| 9 | Silent miscompilation | `purjs` | `--release` | Tail-position `ST.for` missing `return` | `case` branch ending in `ST.for` falls through to `$runtime.fail()` |

---

## 1. [BUG] `gopurs --release`: BCE Loop Cloner Emits Dangling Unused Go Label

- **Affected backend**: `gopurs` (`--release` only; `--dev` compiles and achieves 363/363 bit-exact parity).
- **Exact compiler error**:
  ```text
  # gopurs/output/purescript/p_2d81ee6968ca86008c8bb93ec0c81c4f
  purescript/p_2d81ee6968ca86008c8bb93ec0c81c4f/0_gopurs_package.go:9117:1: label end_branch_5_f0 defined and not used
  ```
- **Minimal PureScript reproduction** (`src/Symfony/Routing/Regex.purs`, `skipUntilChar`):
  ```purescript
  skipUntilChar :: Array Int -> Int -> Int -> Int -> Maybe Int
  skipUntilChar u len start target = go start
    where
    go i
      | i >= len = Nothing
      | Array.index u i == Just target = Just (i + 1)
      | otherwise = go (i + 1)
  ```
- **Observed generated Go code** (`0_gopurs_package.go`, lines 9085-9126):
  ```go
  func Call_Symfony_Routing_Regex_skipUntilChar(u_0 []int64, len_1 int64, start_2 int64, target_3 int64) struct{V0 int64; V1 bool} {
      var i_5_loop int64 = start_2
      if i_5_loop >= 0 && i_5_loop < len_1 && len_1 <= 2147483647 && len_1 <= int64(len(u_0)) {
          __st_sub_go__go_4_0_11_0 := u_0[:len_1]
          go__go_4_0_11_f0:
          for {
              var i_5 int64 = i_5_loop
              if (i_5) >= (len_1) {
                  return struct{V0 int64; V1 bool}{int64(0), false}
              }
              arrayIndex_res_4 := struct{V0 int64; V1 bool}{(__st_sub_go__go_4_0_11_0)[i_5], true}
              __local_var_6_1 := arrayIndex_res_4
              var __t5 bool
              {
              }
              {
                  __t5 = (__local_var_6_1.V1) && ((__local_var_6_1.V0) == (target_3))
              }
              end_branch_5_f0: // <-- UNUSED LABEL! Go compile error!
              if __t5 {
                  return struct{V0 int64; V1 bool}{(i_5) + (1), true}
              }
              i_5_loop = (i_5) + (1)
              continue go__go_4_0_11_f0
          }
      } else { ... }
  }
  ```
- **Root cause**: When the `gopurs --release` Bounds-Check Elimination (BCE) loop cloner emits the fast-path clone (`_f0`), it knows `arrayIndex_res_4.V1` is statically `true` and dead-code-eliminates the early-exit branch `if !__local_var_6_1.V1 { __t5 = false; goto end_branch_5_f0 }` to an empty block `{ }`, but still emits the label `end_branch_5_f0:` unconditionally. Go treats any unreferenced label as a fatal compile error.
- **Recommended compiler fix**: Track label reference counts (or run a post-clone dead-label pruning pass) before emitting `end_branch_*` labels in the BCE fast-path cloner.

---

## 2. [BUG] `purust --release`: Use-After-Move (`E0382`) in Fused `array_get_opt` Literal Pattern Guard

- **Affected backend**: `purust` (`--release` only; `--dev` compiles and achieves 363/363 bit-exact parity).
- **Exact compiler error**:
  ```text
  error[E0382]: use of moved value: `__purust_opt_purs_local_5`
      --> Purs_Symfony_Routing_Regex/src/lib.rs:3723:64
       |
  3721 | if let std::option::Option::Some(mut __purust_opt_purs_local_5) = purs_local_0.array_get_opt(...) {
       |                                  ----------------------------- move occurs because `__purust_opt_purs_local_5` has type `Value`, which does not implement the `Copy` trait
  3722 |     if ((__purust_opt_purs_local_5).into_int() == 125) {
       |                                     ---------- `__purust_opt_purs_local_5` moved due to this method call
  3723 |         __purust_opt_match = std::option::Option::Some(__purust_opt_purs_local_5);
       |                                                        ^^^^^^^^^^^^^^^^^^^^^^^^^ value used here after move
  ```
- **Minimal PureScript reproduction** (`src/Symfony/Routing/Regex.purs`, `tryParseBraces`):
  ```purescript
  case Array.index u (r1.next + 1) of
    Just 125 -> Just { lo: r1.val, hi: Nothing, next: r1.next + 2 }
    _ -> fallback
  ```
- **Observed generated Rust code** (`Purs_Symfony_Routing_Regex/src/lib.rs`, lines 3719-3727):
  ```rust
  let mut __purust_opt_match = std::option::Option::None;
  if let std::option::Option::Some(mut __purust_opt_purs_local_5) = purs_local_0.array_get_opt(...) {
      if ((__purust_opt_purs_local_5).into_int() == 125) {
          __purust_opt_match = std::option::Option::Some(__purust_opt_purs_local_5);
      }
  }
  if let std::option::Option::Some(mut __purust_opt_purs_local_5) = __purust_opt_match {
      ...
  }
  ```
- **Root cause**: On multi-branch `if`/`else if` literal checks on `array_get_opt` (literally 6 lines earlier at line 3716), `purust` correctly emits the borrowing `.unwrap_int()` (`&self`). For a single-branch literal guard lowered via the `__purust_opt_match` temporary, the last-use ownership analysis fails to count the subsequent `__purust_opt_match = Some(__purust_opt_purs_local_5)` move as a second use, emitting the consuming `.into_int()` (`self`) instead of `.unwrap_int()`. Even simpler: since the literal `125` is already matched and unused in the body, `__purust_opt_match` only needs a `bool` (or `.unwrap_int()` when keeping the `Option<Value>`).
- **Recommended compiler fix**: Always use borrowing `.unwrap_int()` (not consuming `.into_int()`) inside guard expressions when the scrutinee binding is moved into `__purust_opt_match`, or avoid moving the `Value` into `__purust_opt_match` when the match arm does not bind it.

---

## 3. [BOTTLENECK / CRASH] `Either.bind` Join-Point Closure Allocation Breaks TCO in `pypurs`, `phpurs`, and `gopurs`

- **Affected backends**: `pypurs` (crashed with `RecursionError` on 500 routes), `phpurs`, `gopurs`, `purjs --dev`. (Contrast: `purust` and `purjs --release` fully beta-reduced `Either.bind` into a flat loop with zero closures!)
- **Minimal PureScript reproduction** (initial `compileAllEntries` in `src/Symfony/Routing/Matcher.purs`):
  ```purescript
  compileAllEntries :: Array RouteEntry -> Int -> Array IndexedRoute -> Either CompileError (Array IndexedRoute)
  compileAllEntries entries idx acc
    | idx >= Array.length entries = Right acc
    | otherwise = case Array.index entries idx of
        Nothing -> Right acc
        Just e -> do
          cr <- compileRoute e.route
          compileAllEntries entries (idx + 1) (Array.snoc acc { order: idx, name: e.name, compiled: cr })
  ```
- **Observed generated code across backends**:
  - **`pypurs --dev`** (`main.bundle.py`, lines 14579-14588):
    ```python
    _2 = m_Symfony__Routing__Compiler.compileRoute((_1)["route"])
    if ((_2)[0] == 0):
        _3 = (_2)[1]
        _br = (lambda _unused4=None: (0, _3))
    elif ((_2)[0] == 1):
        _4 = (_2)[1]
        _br = (lambda f: f(_4))
    else:
        _br = _rt.fail()
    return _br((lambda cr: compileAllEntries_u(entries, ..., snoc_u(acc, ...))))
    ```
    Each route allocates **2 Python lambdas** and consumes **3 Python stack frames** (`compileAllEntries_u -> _br -> <lambda>`). Compiling a 500-route table requires ~1,500 stack frames, hitting Python's 1,000-frame `RecursionError`!
  - **`phpurs --dev`** (`main.bundle.php`, lines 73124-73150):
    ```php
    tco_loop_Symfony_Routing_Matcher_compileAllEntries:; // DEAD LABEL!
    ...
    if ($__local_var_5_3 instanceof \Data\Either\Data_Either_Right) {
      $__local_var_6_6 = ($__local_var_5_3)->{'value0'};
      $__t4 = function($f_7) use ($__local_var_6_6) { return $f_7($__local_var_6_6); };
    }
    ```
    Emits a dead `tco_loop_*:` label and allocates 2 PHP closures + 3 frames per route.
  - **`gopurs --dev`** (`0_gopurs_package.go`, lines 9157-9177):
    Unboxes `compileRoute`'s `Either` return struct `{V0, V1, V2}`, allocates 2 heap closures (`r.Func`), recurses without TCO, boxes the return into `&Constructor_Data_Either_Right{...}`, then immediately unboxes it back into `{V0, V1, V2}`!
  - **`purust` & `purjs --release`**: Correctly commuted the application into both `Left`/`Right` branches, emitting a flat `loop {}` / `while (true)` with zero closures.
- **Root cause**: PBO's inliner partially expands `bindEither` into a `case` returning a continuation lambda `(lambda f: f(x))` immediately applied to the continuation body, without performing the case-of-application / join-point beta-reduction `(case e of { L x -> \_ -> L x; R y -> \f -> f y }) k  ==>  case e of { L x -> L x; R y -> k y }`.
- **Recommended compiler fix**: Add a general case-application commutation pass in PBO before TCO so `(case e of alts) arg` pushes `arg` into every branch of `alts` (via a join-point if `arg` is non-trivial), unlocking zero-closure TCO for all `Either`/`Maybe`/`Except` loops across all backends.
- **Note on our codebase**: Refactoring `compileAllEntries` to `ST.run` + `STArray` with explicit `case` (eliminating both O(N^2) `Array.snoc` and `Either.bind` closures) improved route-table compilation complexity from O(N^2) to O(N) on every backend and brought `pypurs` to 264/264 bit-exact parity.

---

## 4. [BOTTLENECK] `gopurs`: O(N^2) Re-Boxing of Unboxed `[]int64` on Every `Data.Array.index`

- **Affected backend**: `gopurs` (`--dev`, and any non-BCE-cloned loop in `--release`).
- **PureScript source** (`src/Symfony/Routing/Regex.purs`, `scanNotSep`, called on every dynamic route parameter segment):
  ```purescript
  scanNotSep :: Int -> Array Int -> Int -> Int
  scanNotSep sep input start = go start
    where
    len = Array.length input
    go i
      | i >= len = i
      | otherwise = case Array.index input i of
          Just c -> if c == sep then i else go (i + 1)
          Nothing -> i
  ```
- **Observed generated Go code** (`0_gopurs_package.go`, lines 16525-16552):
  ```go
  func Call_Symfony_Routing_Regex_scanNotSep(sep_0 int64, input_1 []int64, start_2 int64) int64 {
      len_3_0 := int64(len(input_1))
      var i_5_loop int64 = start_2
      for {
          var i_5 int64 = i_5_loop
          if (i_5) >= (len_3_0) { return i_5 }
          __local_var_6_2 := g04508f.Call_Data_Array_index(r.ArrayValues(r.IntArray(input_1)), i_5)
          if __local_var_6_2.V1 {
              if (__local_var_6_2.V0.IntVal) == (sep_0) { return i_5 }
              i_5_loop = r.IntAdd(i_5, int64(1))
              continue
          } else {
              return i_5
          }
      }
  }
  ```
- **Runtime implementation** (`gopurs_runtime/runtime.go`, lines 573-583 & 745-752):
  For any slice with `len(input_1) > 16`:
  1. `r.IntArray(input_1)` allocates a fresh `[]int32` of length `N` and copies all `N` elements.
  2. `r.ArrayValues(...)` calls `//go:noinline arrayValuesSlow`, which allocates a **second** fresh `[]r.Value` of length `N` and copies all `N` elements into boxed `r.Value` structs.
  3. `Call_Data_Array_index` reads ONE element `out[i_5]` and discards both `N`-element slices!
- **Impact**: Turns an O(N) zero-allocation parameter scanner (`scanNotSep`, `scanNotTwoSeps`, `scanBitset`, `matchLiteralAt`, `evalNode`) into **O(N^2) time and 2N^2 heap allocations** for every path longer than 16 characters!
- **Recommended compiler fix**: Lower `Data.Array.index` directly on unboxed `[]int64` / `[]float64` / `[]string` slices as `if uint64(i) < uint64(len(xs)) { return xs[i], true }` instead of routing through the generic `Call_Data_Array_index([]r.Value, int64)` bridge.

---

## 5. [BOTTLENECK] String Slicing, `CodeUnits.charAt`, and ASCII Hoisting Across Backends

URL routing is dominated by prefix comparison (`matchesEdgeAt`), static-map hashing (`hashString`), and separator scanning. Inspecting the generated code for `hashString` and `lookupRadixCandidates` reveals distinct string-handling bottlenecks in every backend:

### 5a. `purjs --release`: 1-Char Substring Allocation Inside `charAt` + `toCharCode`
In `build/purjs-release/Symfony.Routing.RadixTree/index.js` (line 19):
```js
go$a1 = (Math.imul(h & 16777215, 31) + s.charAt(i).charCodeAt(0) | 0) & 536870911;
```
`purjs --release` cleanly eliminates `{ tag: "Just" }` Maybe boxing, but lowers `toCharCode <$> CU.charAt i s` to `s.charAt(i).charCodeAt(0)` instead of `s.charCodeAt(i)`. Fusing `toCharCode (charAt i s)` -> `s.charCodeAt(i)` eliminates the intermediate 1-character JS string on every loop iteration.

### 5b. `gopurs`: Unhoisted `StringIsCachedASCII` Check + 1-Byte Substring Slice
In `0_gopurs_package.go` (lines 11902-11906):
```go
if uint64(__cu_i_3) < uint64(len(__cu_s_3)) && r.StringIsCachedASCII(__cu_s_3) {
    __cu_c_3 = __cu_s_3[__cu_i_3:__cu_i_3+1]; __cu_ok_3 = true
} else {
    __cu_c_3, __cu_ok_3 = r.StringCharAtCU(__cu_i_3, __cu_s_3)
}
... + int32(r.CharCode(__local_var_5_2.V0))
```
Unlike `purust --release`, `gopurs` does not hoist an `isASCII(s)` specialization out of `for` loops, so every iteration executes two atomic pointer loads (`lastRecentASCII.Load()`, `lastDocASCII.Load()`), misses the 2-slot cache whenever alternating between path and edge strings in `matchesEdgeAt`, falls back to `r.StringCharAtCU`, and calls `r.CharCode(s[i:i+1])` instead of reading `int64(s[i])` directly.

### 5c. `phpurs --release`: Boxed `Maybe` on Binary Search & Unhoisted `edge` Length
`phpurs --release` (`output-release/Main/main.bundle.php`, lines 76695-76721) impressively hoists `$__cu_asc_trimmedPath_0` outside the `tco_loop` and indexes `$trimmedPath_0[$offset]` directly. Three bottlenecks remain in `lookupRadixCandidates`:
1. `findChildIndex` still allocates a heap object `new \Data\Maybe\Data_Maybe_Just($mid)` on every radix tree hop.
2. `\ord(($__cu_ch_4)[0])` creates a 1-byte PHP string `$trimmedPath_0[$offset]` to extract its byte value.
3. `$offset = $offset + \Data\String\CodeUnits\phpurs_cu_length($__ai_v_9->{'edge'})` calls the UTF-16 length helper on every matched edge instead of checking ASCII / caching length.

### 5d. `pypurs --release`: Per-Char `s.isascii()` + Tuple Boxing + In-Loop Nested `def` Creation
In `build/pypurs/output-release/Main/main.bundle.py`:
- Lines 18205-18208 (`hashString`):
  ```python
  _v0 = (((1, (s)[i]) if ((0 <= i) and (i < len(s))) else (0,)) if (s).isascii() else (m_Data__String__CodeUnits.charAt(i))(s))
  ```
  Re-checks `s.isascii()` (O(N) scan unless CPython's compact-ASCII header bit is cached) AND allocates a 2-tuple `(1, s[i])` on **every single character** of every static path lookup!
- Lines 18513-18526 (`lookupRadixCandidates_u`):
  When `pypurs --release` inlined `findChildIndex` inside `while True:`, it emitted `def _cap_0(_1, _2): def go_u(lo, hi): ...` **inside the `while True:` loop body**, allocating two new Python function objects on every radix tree node hop!

### 5e. `purust --dev` vs `--release`: Massive Specialization Gap + Redundant `Arc::clone`
- In `--dev`, `purust` leaves `Array Int` boxed as `UnknownType`, performing an `Arc::clone` of the entire array + heap allocation of `PerceusPtr<Maybe::Just>` on every iteration of `scanNotSep`.
- In `--release`, `purust` solves that completely via `int32_array_slice_now()` (`&[i32]`) and const-generic `<const __PURUST_ASCII_0: bool>` specialization of `lookupRadixCandidates__sborrow_ascii`.
- Remaining micro-bottlenecks in `purust --release` `lookupRadixCandidates__sborrow_ascii` (lines 1702-1710):
  1. Line 1702 clones the `children` `Value` (`__rr.children.as_ref().unwrap().clone()`) solely to pass `&children` by reference to `findChildIndex__unboxed`.
  2. Lines 1708 and 1710 call `(__purust_opt_purs_local_10).get_edge().into_purs_string()` twice per radix hop (once for `matchesEdgeAt__sborrow`, once for `Data_String_CodeUnits_length`).

---

## 6. [BOTTLENECK] `newtype`-Wrapped Record Field Lookups & `ST.run` Boxing

- In `src/Symfony/Routing/RadixTree.purs`, `newtype RadixNode = RadixNode { edge :: String, firstUnit :: Int, routes :: Array IndexedRoute, children :: Array RadixNode, minOrder :: Int }`:
  - `gopurs` erases `RadixNode` to `r.Value` and performs **3 string-keyed dynamic lookups** (`r.RecordGet(_arg4_5, "routes")`, `r.RecordGet(..., "children")`) per radix node hop without CSE-caching repeated `r.RecordGet(_arg4_5, "routes")` calls (lines 12892, 12901, 12906).
  - `purust --release` generates a typed `Record_children_edge_firstUnit_minOrder_routes` struct and borrows it, but still falls back to dynamic `get_edge()` / `borrow_from_value` checks on every node hop.
- In our initial `lookupRadixCandidates`, using `ST.run` + `STArray` to accumulate 0-2 route buckets caused `gopurs` to emit `STArrayNew` + `STArrayUnsafeFreeze` + `make([][]r.Value)` copy and `purust` to emit an `Arc::new(move |_| ...)` closure on every dynamic lookup. Switching to pure tail-recursive on-the-fly merging eliminated all `ST` allocations and lowered `lookupRadixCandidates` to a flat `for`/`loop`/`while`/`goto` in every backend.

---

## 7. [PACKAGING / RUNTIME] Cross-Backend Stdlib Gaps & CLI Differences

1. **`phpurs` missing `phpurs-control` package**:
   Compiling with `control` in `spago.yaml` emits:
   ```text
   [phpurs] warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.
   ```
   Because `Control.Extend` is dead-code-eliminated / unused by our router, the generated PHP bundle executes with 264/264 bit-exact parity, but any code invoking `Control.Extend` would fail on `phpurs`.
2. **`Node.Process.argv` slot prefix skew**:
   `purs` JS, `purjs`, `purust`, and `pypurs` populate `argv` with a 2-slot prefix (`[runtime, script, ...args]`), whereas `gopurs` and `phpurs` populate a 1-slot prefix (`[binary, ...args]`). `Main.extractCmdArgs` scans for the subcommand token to stay portable without backend-specific conditionals.
3. **`purust` `--threaded` auto-enablement**:
   Depending on `node-process` transitively references `Node.Stream`, causing `purust` to print `[purust] auto-enabled --threaded (Node.Stream detected)` and link thread-safe `Arc` reference counting even for single-threaded pure CPU routing code.

---

## 8. [BUG] `gopurs`: `PrivateSTRegions` Leaves `UncurriedEffectApp` Actions as Uninvoked `r.Func` Thunks

- **Affected backend**: `gopurs` (`--dev` and `--release`).
- **Symptom**: Inside `Symfony.Routing.Regex.evalSeq`, all 19 `RSeq`-based regex tests silently returned empty matches (`404`) in `gopurs --dev`, while passing in all 5 other backends (`purs` JS, `purjs`, `purust`, `phpurs`, `pypurs`).
- **Minimal PureScript reproduction** (`src/Symfony/Routing/Regex.purs`, `evalSeq` before extracting `emitUniquePos`):
  ```purescript
  ST.run do
    out <- STArray.new
    emitted <- STArray.unsafeThaw (Array.replicate stride false)
    stack <- STArray.unsafeThaw [ SeqFrame 0 startPos ]
    ST.while ((_ > 0) <$> STArray.length stack) do
      mTop <- STArray.pop stack
      ...
    STArray.unsafeFreeze out
  ```
- **Observed generated Go code** (`0_gopurs_package.go`, lines 2305-2365):
  ```go
  __st_array6 := []r.Value{}
  __st_value8 := r.Func(func(_ r.Value) r.Value {
      return r.STArrayUnsafeThaw(...)
  })
  __st_value12 := r.Func(func(_ r.Value) r.Value {
      return r.STArrayUnsafeThaw(...)
  })
  for {
      __st_value13 := r.Func(func(_ r.Value) r.Value {
          return r.Int(r.STArrayLength(__st_value12))
      })
      if !((__st_value13.IntVal) > (int64(0))) { // __st_value13 is TypeFunc, IntVal == 0!
          break
      }
      __st_value14 := r.Func(func(_ r.Value) r.Value {
          return ... r.STArrayPopValueMaybe(__st_value12) ...
      })
  ```
- **Root cause** (`gopurs/src/Gopurs/Opt/Linear/PrivateSTRegions.purs`, lines 213-216):
  When `PrivateSTRegions` admits an `ST.run` block (scalar-replacing `out <- STArray.new` into `__st_array6 := []r.Value{}`), any non-scalar-replaced `ST` action such as `UncurriedEffectApp` (`STArray.unsafeThaw`, `STArray.length`, `STArray.pop`, `STArray.peek`, `STArray.poke`) falls into the `Opaque expression` case:
  ```purescript
  let result = translate (context { options = { isTail: false, inEffectBlock: false } }) nextId expression
  in result { expr = executeIfOpaque expression (boxed result), exprType = TypeValue }
  ```
  Because `translate` is invoked with `inEffectBlock: false`, `UncurriedEffectApp` is emitted as a suspended `r.Func(func(_ r.Value) r.Value { ... })`. Then `executeIfOpaque` checks `expression` and assumes `UncurriedEffectApp` was already executed directly (which is only true under `inEffectBlock: true`), returning the uninvoked thunk! Reading `__st_value13.IntVal` on that `TypeFunc` yields `0`, immediately exiting the `for` loop on iteration 0.
- **Recommended compiler fix**: In `PrivateSTRegions.purs`, either pass `inEffectBlock: true` when translating `Opaque` effect actions or ensure `executeIfOpaque` invokes `r.Apply(..., unit)` on any `UncurriedEffectApp` translated with `inEffectBlock: false`.
- **Note on our codebase**: Extracting the shared `emitUniquePos` helper across `evalSeq`, `evalRepeatDfs`, and `dedupPositions` cleanly removes code duplication and keeps `evalSeq` on `gopurs`'s direct ST lowering path, restoring 363/363 bit-exact parity.

---

## 9. [BUG] `purjs --release`: Missing `return undefined;` After Tail-Position `ST.for` Falls Through to `$runtime.fail()`

- **Affected backend**: `purjs` (`--release` only; `--dev` compiles and executes cleanly).
- **Exact runtime error**:
  ```text
  Error: Failed pattern match
      at Module.fail (build/purjs-release/runtime.js:17:9)
      at emitPair$e (build/purjs-release/Symfony.Routing.Encoding/index.js:405:14)
      at Module.httpBuildQuery (build/purjs-release/Symfony.Routing.Encoding/index.js:410:7)
  ```
- **Minimal PureScript reproduction** (`src/Symfony/Routing/Encoding.purs`, `httpBuildQuery` / `emitPair`; also triggered in `Regex.purs`, `compileNfa` / `compileNode`):
  ```purescript
  emitPair rawKey qval = case qval of
    QNull -> pure unit
    QScalar s -> void (STArray.push (encKey <> "=" <> encVal) out)
    QList items -> do
      let n = Array.length items
      ST.for 0 n \idx -> ...
    QMap kvs -> do
      let n = Array.length kvs
      ST.for 0 n \idx -> ...
  ```
- **Observed generated JavaScript** (`build/purjs-release/Symfony.Routing.Encoding/index.js`, lines 387-406):
  ```js
  if (qval.tag === 2 /* QList */) {
    const $0 = qval._1;
    const $1 = $0.length;
    for (let idx = 0, $end = $1; idx < $end; idx = idx + 1 | 0) {
      if (idx >= 0 && idx < $0.length) {
        emitPair$e(rawKey + "[" + ("" + idx) + "]", $0[idx]);
      }
    }
    // MISSING `return undefined;` -> falls through to QMap check and `$runtime.fail()`!
  }
  if (qval.tag === 3 /* QMap */) {
    ...
    // MISSING `return undefined;` -> falls through to `$runtime.fail()`!
  }
  $runtime.fail();
  ```
- **Root cause**: When `purjs --release` lowers `Control.Monad.ST.Internal.for` into a native JavaScript `for` loop in tail position of a `case` branch, it emits the `for (...) { ... }` statement without appending `return undefined;`. Because `purjs` emits sequential `if (...) { ... }` guards followed by `$runtime.fail();` rather than `if / else if`, control falls straight out of the matched branch and crashes in `$runtime.fail()`.
- **Recommended compiler fix**: Always emit `return undefined;` (or `return;` / `else if`) after lowering a tail-position `ST.for` or `ST.while` statement in `purjs`'s effect statement emitter.
- **Note on our codebase**: Adding an explicit trailing `pure unit` after tail-position `ST.for` loops in `httpBuildQuery` (`QList`/`QMap`) and `compileNfa` (`RSeq`/`RAlt`/`RRepeat`) emits the missing `return undefined;` and restores 363/363 bit-exact parity in `purjs --release`.
