# Compiler Bottlenecks & Backend Findings (`purs-lodepng`)

Empirical analysis of compiler correctness bugs, generated hot-loop code quality, and codegen expansion observed while compiling a pure zero-FFI PureScript PNG encoder and decoder (`Codec.PNG.*` + `Codec.Deflate.*`) across all 6 installed PureScript backends.

## Environment & Toolchain Versions

- `purs`: `0.15.15`, `spago`: `1.0.3`
- `purjs`: `1.0.2` (Node.js `v24.8.0`)
- `gopurs`: `1.8.0` (`go1.27.0 darwin/arm64`)
- `purust`: `1.1.0` (`rustc 1.96.0`)
- `phpurs`: `1.4.1` (`PHP 8.5.4`)
- `pypurs`: `1.0.0` (`Python 3.12.16`)

---

## 1. Compiler Correctness Bugs Discovered

### Bug 1 (NEW): `purjs --release` drops `else` AND `return;` in `Unit`-returning `ST` functions with tail `if/else` loops, causing silent fallthrough

- **Affected modes:** `purjs --release` (the default profile of `purjs 1.0.2`). `purjs --dev` passes `325 / 325` tests with bit-exact digest `e2d16b89`.
- **Impact on `purs-lodepng`:** `164 / 325` tests fail under `purjs --release` (`PASS=161 FAIL=164 DIGEST=b819b7fb`). Every encoded PNG scanline is emitted two or more times into the filtered buffer (for example, `37x29` RGBA8 `FilterNone` emits `8,761` bytes instead of `4,321`: every row runs the `fCode == 0` loop, then falls through and ALSO executes the final `else` Paeth loop, and row `y == 0` falls through inside the Paeth `if y == 0` check as well).
- **Root cause:** Inside a `Unit`-returning effectful function (`ST h Unit`), when a tail-position `if cond then <ST.for ...> else <ST.for ...>` chain is lowered:
  1. The early-return branch flattener strips the `else` keyword assuming the `if` branch exits via `return`.
  2. The `Unit` return-elision pass strips `return;` from the end of each `Unit`-returning branch.
  3. The two passes leave sequential `if (...) { for (...) {} }` blocks followed by the bare final `else` body with neither `else` nor `return;`, so every true branch falls straight through into subsequent branches.
  - Note: When statements follow the `if/else` (such as `pure out` in `Codec.PNG.Pixel.toRGBA8`) or when inside a `while`/`for` loop body (where `continue;` is emitted), `purjs --release` does NOT drop `else` or `continue;`.

#### Minimal Standalone Reproducer (24 LOC)

```purescript
module Main where

import Prelude
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Effect (Effect)
import Effect.Console (log)

emitTag :: forall h. Int -> STArray h Int -> ST h Unit
emitTag tag out =
  if tag == 0 then
    ST.for 0 2 \i -> void (STArray.push (10 + i) out)
  else
    ST.for 0 2 \i -> void (STArray.push (20 + i) out)

main :: Effect Unit
main = do
  let res = STArray.run do
        arr <- STArray.new
        emitTag 0 arr
        pure arr
  log (show res <> " len=" <> show (Array.length res))
```

#### Empirical Output

- `purjs --dev`: `[10,11] len=2` (correct)
- `purjs --release`: `[10,11,20,21] len=4` (wrong: executed both branches!)

#### Exact Miscompiled JS (`purjs --release`, `out-rel/Main/index.js`)

```js
const emitTag$e = (tag, out) => {
  if (tag === 0) {
    for (let i = 0, $end = 2; i < $end; i = i + 1 | 0) {
      out.push(10 + i | 0);
    }
  }
  for (let i = 0, $end = 2; i < $end; i = i + 1 | 0) {
    out.push(20 + i | 0);
  }
};
```

The exact same miscompilation occurs in `.build/purjs-test-rel/Codec.PNG.Filter/index.js` lines 221-265 (`emitFilteredRow$e` and `emitFilteredRow`).

#### Suggested Fix in `purjs`

Never elide `return;` inside a non-final branch of a flattened `if` chain (or emit explicit `else` blocks whenever the `then` branch terminates via statement fallthrough rather than `return`/`continue`/`break`/`throw`).

#### Status in `purs-lodepng`

No workaround was applied to `Codec.PNG.Filter.emitFilteredRow` so the bug remains transparently testable. `./test-backends.sh` verifies `purjs --dev` (`325/325` + CLI parity) and explicitly flags `purjs --release`.

---

### Bug 2: `phpurs --release` effect-direct (`__ed_`) inliner drops true-branch literal assignment on Stored DEFLATE blocks

- **Affected modes:** `phpurs --release` (`phpurs 1.4.1`). `phpurs --dev` passes `325 / 325` tests with bit-exact digest `e2d16b89`.
- **Impact on `purs-lodepng`:** `4 / 325` tests fail under `phpurs --release` (`PASS=321 FAIL=4 DIGEST=67fc4fa3`; `Indexed-8 NoInterlace`, `compression level 0`, `inflateRawBounded` stored exact-limit, and multi-block `160x130` level 0, all of which emit RFC 1951 Stored blocks where `writeStoredBlock` is inlined with `isFinal = true`).
- **Root cause:** Inside `Codec.Deflate.Deflate.writeStoredBlock`, `writeBits w (if isFinal then 1 else 0) 3` is inlined by `phpurs --release` (`$__ed_0_`) with `$__ed_0___t0 = null; if (true) { goto __ed_0_end_branch_0;; }; $__ed_0___t0 = 0;`, dropping `$__ed_0___t0 = 1;` and corrupting the `BFINAL` header bit. (Matches the finding documented in `purs-deflate/COMPILER_BOTTLENECKS.md`.)
- **Status in `purs-lodepng`:** `./test-backends.sh` verifies `phpurs --dev` (`325/325` + CLI parity) and explicitly flags `phpurs --release`.

---

## 2. PNG Hot-Loop Optimization Bottlenecks (Generated Code Analysis)

### Bottleneck 1: `Data.Array.ST.Partial.peekImpl` / `pokeImpl` defeats `STArray` unboxed/lock-hoisted loops across 4 of 5 backends

PNG scanline decoding (`Codec.PNG.Filter.unfilterPass`) reads `a = out[dstOff + x - bpp]`, `b = out[prevOff + x]`, and `c = out[prevOff + x - bpp]` via `STArrayP.peek` on EVERY pixel byte, and Adam7 deinterlacing (`Codec.PNG.Adam7.deinterlaceAdam7`) writes via `STArrayP.poke` on every pixel byte.

Static count of un-inlined `peekImpl` / `pokeImpl` calls remaining in generated code for `Codec.PNG.Filter` + `Codec.PNG.Adam7`:

| Backend | `peekImpl`/`pokeImpl` calls in `Filter` + `Adam7` | Effect in hot pixel loop |
| --- | ---: | --- |
| `pypurs` (`--release`) | **0** | Lowered directly to `(out)[idx]` |
| `purjs` (`--release`) | **14** (`9` + `5`) | Cross-module JS function call `$m$Data_$$Array_ST_Partial.peekImpl(idx, out)` per pixel byte |
| `phpurs` (`--release`) | **14** (`9` + `5`) | PHP function call per pixel byte |
| `gopurs` (`--release`) | **14** | `sync.Once` getter `Get_Data_Array_ST_Partial_peekImpl()` + `r_.UncurriedApp2(...)` + `r_.Int(...)` boxing per pixel byte |
| `purust` (`--release`) | **58** (`27` + `31`, multiplied by loop cloning) | **Bails out of `STArray` mutex lock-hoisting completely!** |

#### Concrete `purust --release` Contrast Inside `Codec_PNG_Filter_unfilterPass__unboxed`

In `Purs_Codec_PNG_Filter/src/lib.rs`:
- **Filter 0 (`None`, lines 173-190):** Only calls `STArray.push`. `purust --release` hoists the `STArray` lock once per scanline (`let mut __st_g_0 = __st_c_0.lock();`) and emits raw `__purust_starr_vec_purs_local_5.push(__st_v)` alongside raw `&[i32]` indexing `__purust_isl_purs_local_3[...]`.
- **Filters 1, 2, 3, 4 (`Sub`, `Up`, `Average`, `Paeth`, lines 242-270):** Because the loop body calls `STArrayP.peek` on `out`, `purust`'s `STArray` lock-hoisting pass does NOT recognize `Data_Array_ST_Partial_peekImpl` and aborts hoisting for the entire loop! Every single byte in a Paeth scanline therefore performs:
  - 3 calls to `(Data_Array_ST_Partial_peekImpl()).call_func2(crate::mk_int(...), purs_local_5.clone())` (3 `Arc` clones + 3 dynamic `Func2` dispatches + 3 `STArray` mutex lock/unlocks)
  - 1 call to `Data_Array_ST_push_ref_now(crate::mk_int(...), &purs_local_5)` (a 4th mutex lock/unlock!)

#### Concrete `gopurs` Generated Code (`p_3f74a7dd7310fa00f11a685763667852/0_gopurs_package.go`, lines 3953-3956)

```go
b_17_45 := r_.UncurriedApp2(g4288de.Get_Data_Array_ST_Partial_peekImpl(), r_.Int(__local_var_16_44), out_5_0).IntVal
__local_var_18_46 := r_.STArrayPushInt(out_5_0, int64(((int32(raw_15_41)) + (int32(b_17_45))) & (int32(255))))
_ = g1d9169.Get_Data_Unit_unit()
```

Notice that even `_ = g1d9169.Get_Data_Unit_unit()` (`sync.Once` check) is emitted on every single byte inside the `ST.for` loop!

**Recommendation:** Recognize `Data.Array.ST.Partial.peekImpl` and `pokeImpl` as first-class intrinsics in `purust` (participating in `STArray` lock-hoisting and `Vec<i32>` fast-path indexing), `gopurs` (direct `STArrayPeekInt`/`STArrayPokeInt`), `purjs` (`out[idx]` / `out[idx] = val`), and `phpurs` (`$out->value[$idx]`), and eliminate dead `Get_Data_Unit_unit()` calls inside `ST.for` bodies in `gopurs`.

---

### Bottleneck 2: `purust --release` combinatorial loop-cloning causes a `19.3x` codegen explosion in `Codec.PNG.Pixel`

Generated source sizes across the 5 `Codec.PNG.*` core modules (`1,938` PureScript LOC total):

| Module | PureScript LOC | `purjs` JS LOC | `pypurs` Py LOC | `phpurs` PHP LOC | `purust --release` Rust LOC | `purust` Ratio |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `Codec.PNG.Types` | 437 | 684 | 480 | 1,560 | 1,535 | 3.5x |
| `Codec.PNG.Chunks` | 523 | 687 | 632 | 1,057 | 2,265 | 4.3x |
| `Codec.PNG.Filter` | 279 | 361 | 347 | 674 | 2,016 | 7.2x |
| `Codec.PNG.Adam7` | 224 | 387 | 250 | 602 | 2,165 | 9.7x |
| `Codec.PNG.Pixel` | 475 | 461 | 635 | 829 | **9,158** | **19.3x** |
| **Total** | **1,938** | **2,580** | **2,344** | **4,722** | **17,139** | **8.8x** |

In `Purs_Codec_PNG_Pixel/src/lib.rs`, `toRGBA8` and `toRGBA16` dispatch across 5 `ColorType` branches x 2-3 `bitDepth` branches. Inside each branch, `purust --release` clones the outer `y` loop 3 ways (`int32_array_slice_now()` vs `cold_call` `int_array_slice_now()` vs generic fallback), and inside EACH of those 3 clones emits 2 copies of the inner `x` loop (lock-hoisted `Vec<i32>` vs fallback) for `out`, plus multiplicative cloning when reading `palette` and `trnsAlphas` in the `Indexed` branch.

Additionally:
- `purust` hoists `let mut __st_g_0 = __st_c_0.lock();` only around the **inner** `x` loop (`Purs_Codec_PNG_Pixel/src/lib.rs:300`) instead of the outer `y` loop, acquiring/releasing the mutex `height` times instead of once.
- `purust` re-borrows and downcasts the loop-invariant `img.transparency` record field twice per pixel inside `for x in 0..w` (`Purs_Codec_PNG_Pixel/src/lib.rs:315`).

**Recommendation:** Cap multiplicative slice-specialization cloning per function (or factor inner pixel loops into a small helper parameterized by `&[i32]`), hoist `STArray` locks to the outermost loop where the `STArray` does not escape, and run LICM (loop-invariant code motion) on immutable record-field borrows (`img.transparency`, `hdr.bitDepth`).

---

### Bottleneck 3: `pypurs` allocates per-scanline nested closures (`_cap_N` / `_effN`) in `unfilterPass` and wraps every byte arithmetic op in 32-bit sign-extension

In `.build/pypurs/output-test/_ps/m_Codec__PNG__Filter.py`:
1. **Per-scanline closure allocation (lines 80-179):** Inside `unfilterPass_u`, for filters `Up`, `Average`, and `Paeth`, the nested `if y == 0 then ST.for ... else ST.for ...` followed by `STRef.write (y + 1) yRef` is NOT flattened into inline `for` loops. Instead, `pypurs` defines and allocates two nested Python function objects (`def _cap_5(...): def _eff2(): ... return _eff2`) and immediately invokes `_br()` on **every single scanline**.
2. **Redundant 32-bit signed wrapping on `& 255` byte arithmetic (lines 62-246):** Every single index addition (`srcOff + x`), subtraction (`dstOff + x - bpp`), and byte sum (`(raw + a) & 255`) emits `((((x + y) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)` even when the result is immediately masked with `& 255`! It also emits double masking `((...) & 255) & 255` in `scoreRowFilter_u`.
3. **Float-cast `Int` multiplication (`pypurs` & `phpurs`):** Both `pypurs` (`int((float(y) * float(rowBytes)))`) and `phpurs` (`((( (int) (( (float) (($y << 32) >> 32)) * ( (float) (($rowBytes << 32) >> 32)))) << 32) >> 32)`) convert `Int` operands to IEEE-754 float and back on every row stride multiply (`y * rowBytes`).

**Recommendation:** Flatten statement-level `if/else` inside `ST` blocks in `pypurs` without thunk allocation; elide 32-bit sign-wrap when the outer expression immediately applies `& 255` (or another unsigned bitmask `<= 0x7FFFFFFF`); and use native integer multiplication (`(a * b)` with optional 32-bit mask) instead of float round-trips in `pypurs` and `phpurs`.

---

### Bottleneck 4: `purjs --release` emits an IIFE per pixel inside `scoreRowFilter`

In `.build/purjs-test-rel/Codec.PNG.Filter/index.js` lines 163-199 (`scoreRowFilter$u`, the hottest loop of adaptive PNG encoding, executed up to 5 times per scanline), the nested `if fCode == 0 ... else if fCode == 1 ...` expression inside `while (xRef < rowBytes)` is emitted as an immediately invoked arrow function `const b = (() => { ... })();` on **every single byte of every scanline**.

**Recommendation:** Lower pure multi-branch expressions inside loops to a `let b; if (...) { b = ...; } else ...` statement rather than an IIFE closure.

---

### Bottleneck 5: Transitive `Node.Stream` forces `--threaded` atomic reference counting in `purust` CLIs

Just as in `purs-deflate`, `src/Main.purs` imports only synchronous `Node.FS.Sync`, yet `node-fs` transitively compiles `Node.FS.Stream` -> `Node.Stream`, triggering `[purust] auto-enabled --threaded (Node.Stream detected)`. Every `PerceusPtr` in the single-threaded PNG CLI therefore pays atomic `Arc` refcount overhead (`lock xadd` / `ldaxr`/`stlxr`) and mutex locks on `STArray`s.

**Recommendation:** Determine `--threaded` from **reachable** modules after dead-code elimination rather than all modules compiled by `mu`.
