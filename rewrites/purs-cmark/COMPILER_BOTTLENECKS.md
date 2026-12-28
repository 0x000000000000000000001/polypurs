# Compiler Bottlenecks and Backend Findings (`purs-cmark`)

This report documents concrete compiler bugs, codegen regressions, optimization cliffs, and cross-backend stdlib/runtime divergences discovered while compiling and verifying `purs-cmark` (a pure zero-FFI CommonMark 0.31.2 + GFM parser and HTML renderer, 5,246 LOC in `src/`) across six PureScript toolchains:

- Official `purs` JS (oracle)
- `purjs` 1.0.2 (`purjs-native`)
- `gopurs` 1.8.0 (`gopurs-native`)
- `purust` (`purust-native`)
- `phpurs` 1.4.1 (`phpurs-native`)
- `pypurs` 1.0.0 (`pypurs-native`, Python 3.13)

Every finding below is grounded in observed failures, minimal standalone reproductions, and direct inspection of generated JS, Go, Rust, PHP, and Python code.

---

## 1. Critical Bug: `phpurs --release` `STArray.peek` Effect-Inlining Miscompilation

**Affected backend:** `phpurs` 1.4.1 (`--release` only; `--dev` passes 652/652 + 34/34).

### Symptom
Running `phpurs --release` on `purs-cmark` fails immediately with PHP runtime warnings and corrupted traversal:
```text
PHP Warning:  Attempt to read property "lastChild" on null in build/phpurs---release/CMark.Blocks/index.php on line 137
PHP Warning:  Attempt to read property "open" on null in build/phpurs---release/CMark.Blocks/index.php on line 157
PHP Warning:  Attempt to read property "kind" on null in build/phpurs---release/CMark.Blocks/index.php on line 291
```

### Root Cause
When `phpurs --release` effect-inlines an `ST` helper containing `m <- STArray.peek idx arr; case m of Just n -> pure n; Nothing -> do ...` into a caller (such as a TCO-lowered `ST` loop), the `STArray.peek` fusion pass computes `$__ed_0___st_v_1` and initializes `$__ed_0___t2 = null;`, but **omits `$__ed_0___t2 = $__ed_0___st_v_1;`** inside the `if ($__ed_0___st_ok_1)` branch before jumping to `__ed_0_end_branch_2`. Every successful `STArray.peek` therefore evaluates to `null`.

### Minimal Reproduction (20 LOC PureScript)
```purescript
module ReproPhpPeek2 where

import Prelude
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

getNode :: forall r. { nodes :: STArray r { x :: Int, next :: Int, sub :: STArray r Int } } -> Int -> ST r { x :: Int, next :: Int, sub :: STArray r Int }
getNode st idx = do
  m <- STArray.peek idx st.nodes
  case m of
    Just n -> pure n
    Nothing -> do
      s <- STArray.new
      pure { x: -1, next: -1, sub: s }

walk :: forall r. { nodes :: STArray r { x :: Int, next :: Int, sub :: STArray r Int } } -> Int -> Int -> ST r Int
walk st id acc = do
  n <- getNode st id
  if n.next == -1 then pure (acc + n.x)
  else walk st n.next (acc + n.x)

main :: Effect Unit
main = do
  let
    res = ST.run do
      nodes <- STArray.new
      s0 <- STArray.new
      void (STArray.push { x: 42, next: -1, sub: s0 } nodes)
      walk { nodes } 0 0
  log ("val=" <> show res)
```

- `phpurs --dev`: prints `val=42`.
- `phpurs --release`: infinite-loops printing `PHP Warning: Attempt to read property "next" on null`.

### Generated PHP (`phpurs --release`)
```php
function majRepromajPhpmajPeek2_walk__phpurs_eff($st_0, $id_1, $acc_2) {
  tco_loop_ReproPhpPeek2_walk:;
  $__ed_0___local_var_2_0 = ($st_0)->{'nodes'};
  $__ed_0___st_ok_1 = (($id_1 >= 0) && ($id_1 < \count(($__ed_0___local_var_2_0)->{'value'})));
  $__ed_0___st_v_1 = ($__ed_0___st_ok_1 ? (($__ed_0___local_var_2_0)->{'value'})[$id_1] : null);
  $__ed_0___t2 = null;
  if ($__ed_0___st_ok_1) {
    goto __ed_0_end_branch_2;; // BUG: missing `$__ed_0___t2 = $__ed_0___st_v_1;`
  };
  if (( ! $__ed_0___st_ok_1)) {
    $__ed_0_s_4_3 = (object)["value" => []];
    $__ed_0___t2 = (object)["x" => -1, "next" => -1, "sub" => $__ed_0_s_4_3];
    goto __ed_0_end_branch_2;;
  };
  throw new \Exception("Failed pattern match at " . __FILE__ . ":" . __LINE__);
  __ed_0_end_branch_2:;
  $n_4_0 = $__ed_0___t2; // Always null when peek succeeds!
```

### Recommended Fix in `phpurs`
Ensure the `STArray.peek` case-of-`Maybe` fusion emitter writes the result assignment (`$resultVar = $__st_v;`) in the `Just` branch when the branch body is a bare `pure v` referencing the `Just` binder.

---

## 2. Critical Performance Bug: `gopurs --dev` O(N^2) Array Re-Boxing Inside `ST.for`

**Affected backend:** `gopurs` 1.8.0 (`--dev` only; `--release` lowers to `r_.ArrayAccess`).

### Symptom
Running the `gopurs --dev` binary on `spec.json` (137 KB, 140,264 code points) hung for over 3 minutes during `Test.Json.parseSpecJson` -> `CMark.Scanner.toCodes`. Sending `SIGQUIT` revealed goroutine 1 spending ~100% of CPU inside `gopurs_runtime.arrayValuesSlow` with slice length `0x223e8` (140,264).

### Generated Go (`gopurs --dev`, `CMark.Scanner.toCodes`)
```go
func Call_CMark_Scanner_toCodes(s_0 string) []int64 {
    cps_1_0 := r_.Apply(Get_Data_String_CodePoints_toCodePointArray(), r_.Str(s_0))
    len_2_1 := int64(r_.ArrayLength(cps_1_0))
    buf_3_2 := r_.STArrayNew()
    for stFor_i_4 := int64(0); stFor_i_4 < len_2_1; stFor_i_4++ {
        __local_var_5_5 := r_.Apply(Get_Partial_Unsafe_unsafePartial(), r_.Func(func(_dollar_rdict_0_0_5 r_.Value) r_.Value {
            return g424086.Call_Data_Array_unsafeIndex(_dollar_rdict_0_0_5, r_.ArrayValues(cps_1_0), stFor_i_4)
        })).IntVal
        ...
    }
}
```

### Root Cause
`cps_1_0` is a packed `TypeInt64Array` (`[]int64`). Because `--dev` skips `unsafePartial`/`Array.unsafeIndex` lowering, the closure calls `Call_Data_Array_unsafeIndex`, whose parameter type is `[]r_.Value`. The emitter inserts `r_.ArrayValues(cps_1_0)` **inside the loop body**, allocating and boxing a brand-new 140,264-element `[]r_.Value` slice on every single iteration (140,264^2 = 19.6 billion boxed copies).

In `--release`, `gopurs` replaces this with `r_.ArrayAccess(cps_1_0, int(stFor_i_4)).IntVal`, which runs in O(1) per iteration.

### Recommended Fix in `gopurs`
Either lower `Array.unsafeIndex` to `r_.ArrayAccess` even in `--dev`, or hoist `r_.ArrayValues(arr)` out of loops / make `Call_Data_Array_unsafeIndex` accept `r_.Value` directly and dispatch to `r_.ArrayAccess`.

---

## 2b. Build-Breaking Bug: `gopurs --release` `OrdMapBeginInt` TCO Unused Temporary

**Affected backend:** `gopurs` 1.8.0 (`--release` only).

### Symptom
Compiling a tail-recursive loop inside `CMark.Inlines.parseInlines` that builds a `Data.Map.Map Int Int` via `Map.insert` fails Go compilation:
```text
purescript/p_efde9613f043a9ed3772bb8c854f72bd/0_gopurs_package.go:15230:5: declared and not used: __t227
```

### Root Cause
`gopurs --release` fuses the tail-recursive `Map Int Int` accumulator loop into a transient map builder (`__ordTx_acc_66 := r_.OrdMapBeginInt(acc_66_loop)`). In the base-case branch (`j >= len`), the branch emitter declares `var __t227 r_.Value` and assigns `__t227 = acc_66` before `goto end_branch_227`, but at `end_branch_227:` the transient map finalizer replaces `__loop_res_228 = __t227` with `__loop_res_228 = __ordTx_acc_66.Finish()`, leaving `__t227` declared and never read:
```go
var __t227 r_.Value
{
  ...
  if ((uint32(__t_tag_211.IntVal) == 1527465420)) != (true) {
    __t227 = acc_66
    goto end_branch_227
  }
}
...
end_branch_227:
__loop_res_228 = __ordTx_acc_66.Finish() // __t227 is never read!
goto __loop_done_228
```

### Workaround and Recommended Fix in `gopurs`
- **Workaround in `purs-cmark`:** Hoist `indexBackticksFromCodes` out of `parseInlines` and express the scan with `ST.while` + `STRef` instead of a pure TCO `Map` accumulator.
- **Fix in `gopurs`:** When the transient `OrdMap` TCO finalizer rewrites a loop exit to `__ordTx.Finish()`, suppress emitting the unused branch result temporary (or emit `_ = __tN`).

---

## 3. Optimization Cliff and Short-Circuit `&&` Divergence Across Backends

**Affected backends:** `gopurs` (`--dev` and `--release`), `pypurs` (`--dev` and `--release`), `phpurs` (`--dev`).
**Unaffected backends:** `purs` JS, `purjs`, `purust`.

### Symptom
In `CMark.Inlines.parseInlines`, an inner scanner helper originally wrote:
```purescript
countRun i ch = go i
  where
  go j
    | j < len && unsafePartial (Array.unsafeIndex codes j) == ch = go (j + 1)
    | otherwise = j - i
```
Before rewriting this guard to explicit dominance (`| j >= len = j - i`), compiling and running on `spec.json` produced:
- `purs` JS, `purjs`, `purust`: passed 652/652 (short-circuited `&&`).
- `gopurs --release`: runtime `panic: runtime error: index out of range [12] with length 12`.
- `pypurs --dev` and `pypurs --release`: runtime `IndexError: list index out of range`.
- `phpurs --dev`: emitted hundreds of `PHP Warning: Undefined array key N` lines (passing parity only because PHP returns `null` for missing keys).

### Root Cause (Two Coupled Issues)
1. **Strictness of `Data.HeytingAlgebra.conj` (`&&`) under ANF lowering:**
   In PureScript CoreFn, `(&&)` is a call to `conj heytingAlgebraBoolean a b`. Official `purs` JS and `purjs` lower `conj` on `Boolean` directly to JS short-circuit `a && b`. When `pypurs` and `phpurs` ANF-lift subexpressions into temporaries before the `if`, they evaluate the RHS unconditionally:
   ```python
   # pypurs --release (CMark.Inlines.countRun):
   while True:
       _1 = (j < len_ps)
       _2 = (codes)[j]     # evaluated even when j >= len_ps!
       _3 = (_2 == ch)
       if (_1 and _3): ...
   ```
   ```php
   // phpurs --dev (CMark.Inlines.countRun):
   $__local_var_13_7 = ($j_12_il_6_0 < $len_4_1);
   $__local_var_14_8 = \Partial\Unsafe\majPartial_majUnsafe_unsafemajPartial__phpurs_exact(
     function($_dollar_rdict_0_0_14) use ($codes_3_0, $j_12_il_6_0) {
       return \Data\Array\majData_majArray_unsafemajIndex__phpurs_exact($_dollar_rdict_0_0_14, $codes_3_0, $j_12_il_6_0);
     }
   );
   ```
2. **PBO rewrite-budget collapse inside large `ST.run` bindings (`gopurs --release`):**
   On a small standalone function (`ReproAnd2`, 20 LOC), `gopurs --release` and `pypurs --release` successfully rewrote `j < len && unsafeIndex ...` into short-circuiting control flow. Inside the ~400-line `parseInlines` binding, PBO exhausted its rewrite budget before reaching `countRun`. The generated `gopurs --release` hot loop fell all the way back to unoptimized dictionary dispatch and **6 heap closures per character**:
   ```go
   // gopurs --release (CMark.Inlines.countRun, lines 12415-12465):
   // 1. Dynamic Ord Int dictionary dispatch + tag hash check:
   var __t_tag_3 r_.Value = r_.Apply2(__local_var_13_1.V1, r_.Int(j_12), r_.Int(__cap_1))
   __local_var_16_2 := (uint32(__t_tag_3.IntVal) == 1527465420)
   // 2. Curried closure allocation for (&&):
   var Call_local_CMark_Inlines___local_var_17_4 func(r_.Value) bool = func(__local_var_17 r_.Value) bool {
       return (__local_var_16_2) && ((__local_var_17.IntVal) != (0))
   }
   // 3. Dynamic Eq Int + Rebox + heap closure for unsafePartial:
   __local_var_19_6 := Rebox_CMark_Inlines_3790796878_1053099733(...)
   __local_var_22_12 := r_.Apply(Get_Partial_Unsafe__unsafePartial(), __local_var_21_8).IntVal
   // 4. Another closure for (==), then strict call to && closure:
   if (__local_var_18_5(r_.Bool((__local_var_25_15(r_.Int(ch_10)).IntVal) != (0))).IntVal) != (0) { ... }
   ```

### Quantitative Codegen Audit of `gopurs --release` (`CMark.*`)
Across the 7 `CMark.*` modules in `build/gopurs---release/purescript/.../0_gopurs_package.go`:

| Pattern in generated Go | Count in `gopurs --release` | Impact |
|---|---:|---|
| `r_.Apply` | 380 | Dynamic curried closure dispatch |
| `r_.Func` | 366 | Heap closure allocations |
| `Rebox_` | 242 | Dictionary/struct reboxing wrappers |
| `Get_Data_Eq_eqInt` | 90 | Unspecialized `Int` equality dictionaries |
| `Get_Data_Ord_ordInt` | 30 | Unspecialized `Int` comparison dictionaries |
| `r_.ArrayValues` | 28 | Slice-wide element boxing conversions |
| `Get_Partial_Unsafe` | 12 | Uneliminated `unsafePartial` wrappers |

Additionally, `CMark.Scanner.fromCodes` (`CP.fromCodePointArray (map (toEnumWithDefaults bottom top) codes)`) generates a `[]r_.Value` intermediate slice and immediately unboxes it via `r_.UnboxIntArray` + `r_.IntArray`, even though `CodePoint` is a `newtype` over `Int`.

### Recommended Fixes
- **PBO:** Apply primitive operator lowering (`Ord Int`, `Eq Int`, `Semiring Int`, `conj`/`disj` to `Branch`, and `unsafePartial` elimination) in a dedicated linear pass that is **not** subject to the global per-binding rewrite budget.
- **`phpurs` / `pypurs`:** Lower `OpBooleanAnd` / `OpBooleanOr` to short-circuiting control flow (never ANF-hoist the RHS out of the guard) to match `purs` JS and `purjs` semantics.

---

## 4. `purust --release` Codegen Inspection: Strong Core Lowering, Three Actionable Hot-Loop Bottlenecks

### What Works Very Well in `purust --release`
Inspecting all 7 generated `Purs_CMark_*/src/lib.rs` crates under `--release` shows impressive specialization compared to `--dev`:

| Pattern in generated Rust (`Purs_CMark_*`) | `--dev` | `--release` |
|---|---:|---:|
| `Partial_Unsafe_unsafePartial` | many (every loop!) | **0** |
| `Data_Array_unsafeIndex` | many | **0** |
| `__purust_get_field` / `__purust_set_field` | many | **0** |
| `TlsScratchVec` (`STArray` fast path) | present | **10** |
| `Arc::new` / `Func1::Shared` | very high | **42** (14 Blocks, 21 Inlines, 7 Html) |

In `CMark.Scanner.toCodes`, `purust --release` hoists the `int32_array_slice_now()` check outside the `for` loop, indexing `__purust_isl_purs_local_1[i]` directly with zero boxing and pushing into `TlsScratchVec<i32>`. For the 2,125-entry `CMark.Entities.entityNames` static table, `purust` emits chunked `#[inline(never)]` initializers using `const { PursString::from_static_inline_ascii(...) }` inside a `module_values::Cell`.

### Three Remaining Bottlenecks in `purust --release`

#### 4.1 Per-Iteration `Arc::clone` Inside `CMark.Blocks.findNextNonSpace`
In `Purs_CMark_Blocks/src/lib.rs` line 232 (inside the tight whitespace-skipping loop):
```rust
let mut purs_local_4 = ({
    let __rb = purs_local_0;
    if let Option::Some(__rr) = Record_blank_codes_...::borrow_from_value(__rb) {
        __rr.codes.as_ref().unwrap().clone() // <-- clones Arc<Vec<i32>> on EVERY char!
    } else {
        __rb.__purust_dyn_get_slow("codes")
    }
}).array_get_int((purs_local_2) as usize);
```
Because `.array_get_int(...)` only needs `&Value`, cloning `__rr.codes` performs an atomic refcount increment and decrement on **every single leading space/tab** of every line. Also on line 212, `let mut _base = ((*purs_local_0).clone()).clone();` emits a redundant double `.clone()`.

#### 4.2 Spurious `--threaded` Auto-Enablement from Dead-Code `Node.Stream`
During compilation, `purust` logs:
```text
[purust] auto-enabled --threaded (Node.Stream detected)
```
`purs-cmark` is 100% single-threaded and only imports `Node.FS.Sync.readTextFile` and `Node.Process.argv` in `test/Main.purs`. Because `node-fs` transitively includes `Node.Stream` modules in the package sources, `purust` detects `Node.Stream` before tree-shaking and forces atomic `std::sync::Arc` everywhere instead of non-atomic `Rc` across all 42 closures and every AST / `PerceusPtr` allocation.

#### 4.3 Crate-Per-Module Build Footprint
`purust` generates 172 separate Cargo crates (one per PureScript module). Even for a 4,874-LOC library (5.0 MB final release binary), `build/purust---dev` consumes **695 MB** on disk (nearly exhausting disk space under parallel agent runs), and cold release compilation takes ~70 s with `CARGO_BUILD_JOBS=2`.

---

## 5. `purjs --release` and `pypurs --release` Hot-Loop Observations

### `purjs --release`
`purjs --release` produces the cleanest scanning code of the JS/scripting backends:
- `CMark.Scanner.toCodes` inlines `toCodePointArray` into a single tight `while ($cpi < $cpl) { $cp = $cps.codePointAt($cpi); ... }` loop followed by a plain `for` loop with direct `cps[i]`.
- `CMark.Blocks.findNextNonSpace` lowers `col mod 4` to `(col & 3)` and uses direct `cur.codes[i]`.
- **Minor codegen bloat:** Inside `CMark.Inlines.countRun` (line 1245), `purjs --release` emits an unnecessary immediately-invoked arrow function inside the hot `while (true)` loop:
  ```js
  if ((() => {
    const $0 = codes[j];
    return $0 === ch;
  })()) {
    go$a0 = j + 1 | 0;
    continue;
  }
  ```
  Flattening single-expression let-bindings inside `if` conditions would eliminate this per-iteration IIFE.

### `pypurs --release`
- **What works well:** Simple hot loops like `CMark.Html.escapeHtml` compile to clean Python (`for i in range(0, len_ps):`, direct `(codes)[i]`, direct `(chunks).append(...)`, and `i = (i + 1)` without 32-bit wraparound!).
- **Bottleneck 1 (Strict argument evaluation before `when`):** In `escapeHtml` line 109:
  ```python
  _v0 = ("" if (segStart >= i) else m_CMark__Scanner.fromCodes((codes)[slice(segStart, i)]))
  if (i > segStart):
      (chunks).append(_v0)
  ```
  `when (i > segStart) (void (STArray.push (sliceString codes segStart i) chunks))` evaluates `sliceString` eagerly before checking `if (i > segStart)`.
- **Bottleneck 2 (32-bit Int wraparound in unspecialized loops):** Inside `CMark.Inlines`, every integer increment emits `((((j + 1) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)` (4 extra ops per step).
- **Tooling constraint:** `pypurs-node-buffer` uses PEP 604 `bytes | bytearray` union annotations in `f_Node__Buffer__Immutable.py:46`, which fails on macOS default `/usr/bin/python3` (3.9) and requires Python 3.12+ (e.g. `/opt/homebrew/bin/python3.13`).

---

## 6. Cross-Backend Runtime and Stdlib Divergences

| Area | Observed Behavior | Affected Backends |
|---|---|---|
| **Recursive `ST` loops** | `go i = do ...; go (i + 1)` inside `ST.run` overflows the call stack on 140K-char input (`spec.json`) because `ST.bind` is not tail-call eliminated. Rewriting to `ST.for` / `ST.while` guarantees O(1) stack and unlocks `STArrayLoops` / `TlsScratchVec` fusion. | `purs` JS, `purjs`, `phpurs`, `pypurs` |
| **`Node.Process.argv` layout** | First CLI argument is at `argv[2]` (`[runtime, script, arg1]`) on `purs` JS, `purjs`, `purust`, and `pypurs`, but at `argv[1]` (`[binary, arg1]`) on `gopurs` and `phpurs`. CLI parsers must scan for flags instead of indexing a fixed position. | `gopurs`, `phpurs` vs `purs` JS, `purjs`, `purust`, `pypurs` |
| **`phpurs-control` FFI** | Compiling with standard `control-6.0.0` (pulled transitively by `either`/`maybe`/`ordered-collections`) emits `[MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.` | `phpurs` |
| **`CodeUnits.length` on astral Unicode** | Empirically verified on `"😀"` (U+1F600): all 6 backends (including `purust`, via internal PUA surrogate encoding) agree on `CodeUnits.length "😀" == 2` and `CodePoints.length "😀" == 1`. | All 6 consistent |
