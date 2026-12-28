# Compiler & Stdlib Bottlenecks (`purs-lz4`)

This document records concrete, empirically verified compiler bugs, stdlib gaps, codegen bloat, and optimization bottlenecks observed while building and cross-compiling a zero-FFI PureScript LZ4 Block + LZ4 Frame + xxHash32 codec across all six installed backends:

- Official `purs 0.15.15` (JS / Node.js v24)
- `purjs 1.0.2` (JS / Node.js v24)
- `gopurs 1.8.0` (Go 1.27)
- `purust 1.1.0` (Rust / Cargo)
- `phpurs 1.4.1` (PHP 8.4)
- `pypurs 1.0.0` (Python 3.13)

Every finding below is backed by direct inspection of generated code and deterministic counters from `.build/backends/<backend>/` (`--release` unless explicitly noted as `--dev`).

---

## Deterministic Generated-Code Counters (`--release`)

| Backend | Target Module | Generated LOC | Size (bytes) | Key Empirical Hot-Loop Counters |
|---|---|---:|---:|---|
| `purs` JS | `Data.LZ4.Block` | 905 | 50,987 | Curried `unsafeIndex`, `ST.for`/`ST.while` thunks, `STRef` objects |
| `purjs` | `Data.LZ4.Block` | 771 | 27,755 | `peekImpl=6`, `pokeImpl=6` (not inlined), `Math.imul=18`, `ordInt=10` |
| `purjs` | `Data.LZ4.XXHash32` | 671 | 31,418 | `Math.imul=276` (3x bloat from missing `imul`), `peekImpl=12` |
| `gopurs` | LZ4 package (`0_gopurs_package.go`) | 5,071 | 205,466 | `NewSTRef=66`, `ReadSTRef=162`, `WriteSTRef=139`, `ST.Partial peek/poke=57`, `STArrayPushInt=33` |
| `purust` | `Data.LZ4.Block` | 1,937 | 97,729 | `ST.Partial peek/poke=13`, `array_get_int=53`, `lref i64=16`, `lref UnknownType=20`, `st_cblk=10` |
| `purust` | `Data.LZ4.XXHash32` | 1,221 | 107,893 | `array_get_int=40`, `lref i64=10`, `lref UnknownType=0` |
| `phpurs` | `Data.LZ4.Block` | 1,036 | 53,459 | `$GLOBALS[...peekImpl/pokeImpl]=11`, `phpurs_execute_effect=4` (dropped from 9 after removing `when`) |
| `pypurs` | `Data.LZ4.Block` | 540 | 31,264 | `peekImpl/pokeImpl=0` (inlined!), `_rt.Ref=34`, `i32 wrap (0x80000000)=220` |

Binary sizes (`--release` `Main` CLI): `gopurs` = 3.13 MiB, `purust` = 1.76 MiB.

---

## 1. Critical Bug: `gopurs --dev` Turns `Data.Array.unsafeIndex` Into O(N) Per Read (O(N^2) Loops)

**Severity:** Critical (hangs >180s on a 65 KiB input in `--dev`; finishes in milliseconds in `--release`).

### Reproduction Snippet
```purescript
import Data.Array as Array
import Partial.Unsafe (unsafePartial)

unsafeByteAt :: Array Int -> Int -> Int
unsafeByteAt arr i = unsafePartial (Array.unsafeIndex arr i)
```

### Observed Generated Go Code (`gopurs --dev`)
From `.build/backends/gopurs/output-test/purescript/p_a4434ac2.../0_gopurs_package.go`:
```go
func Call_Data_LZ4_Bits_unsafeByteAt(arr_0 []int64, i_1 int64) int64 {
    return r.Apply(Get_Partial_Unsafe_unsafePartial(), r.Func(func(_dollar_rdict_0_0_2 r.Value) r.Value {
        return g81cf0f.Call_Data_Array_unsafeIndex(_dollar_rdict_0_0_2, r.ArrayValues(r.IntArray(arr_0)), i_1)
    })).IntVal
}
```
Inside `gopurs_runtime/runtime.go`:
```go
func arrayValuesSlow(arr Value) []Value {
    ...
    if arr.Type == TypeIntArray {
        src := Int64Slice(arr)
        out := make([]Value, len(src))
        for i, v := range src {
            out[i] = Int(v)
        }
        return out
    }
}
```

### Impact & Diagnosis
In `--dev` profile, `gopurs` does not erase `unsafePartial` or lower `Data.Array.unsafeIndex` on unboxed `[]int64`. Every single byte read:
1. Allocates a Go closure (`r.Func(...)`) and invokes `Partial.Unsafe.unsafePartial`.
2. Boxes `arr_0` via `r.IntArray(arr_0)` and then calls `r.ArrayValues(...) -> arrayValuesSlow`, allocating a fresh `[]r.Value` slice of length `N` and copying all `N` elements.
3. For a 65,575-byte LZ4 block read 4 bytes at a time in `readU32LE`, this executes ~17 billion element copies (~100 GiB of allocations), causing `Test.Main` to hang indefinitely under `--dev`.

In `--release` profile, `gopurs` erases `unsafePartial` and lowers `Data.Array.unsafeIndex` directly to `((arrayUnsafe_source))[arrayUnsafe_index]`, making `Test.Main` finish in milliseconds.

**Suggested fix:** Lower `unsafePartial (Array.unsafeIndex xs i)` and direct `Array.unsafeIndex` calls on native typed slices (`[]int64`, `[]float64`, `[]string`) in `gopurs` codegen even in `--dev` mode, or provide an `IntArrayIndex` runtime helper instead of coercing via `r.ArrayValues`.

---

## 2. Critical Stdlib Bug: `Data.Array.ST.pushAll` Overflows V8 Call Stack on >100 KiB Blocks

**Severity:** Crash (`RangeError: Maximum call stack size exceeded`) on 4 MiB LZ4 blocks in `purs` JS (Node.js V8).

### Reproduction Snippet
```purescript
import Data.Array.ST as STArray

-- When `compressed` has > ~120,000 bytes (e.g. a 4 MiB LZ4 block):
_ <- STArray.pushAll compressed out
```

### Root Cause
Upstream `purescript-arrays` (`arrays-7.3.0/src/Data/Array/ST.js:25`):
```js
export const pushAllImpl = function (as, xs) {
  return xs.push.apply(xs, as);
};
```
`Function.prototype.apply` spreads every element of `as` onto the JavaScript call stack, crashing V8 with `RangeError` as soon as a single compressed LZ4 block exceeds ~100 KiB (triggered immediately by our 4.5 MiB `-B7` multi-block frame tests).

Note: `gopurs`, `purust`, `phpurs`, and `pypurs` implement `pushAllImpl` with native loops / `extend_from_slice` and do not crash. We replaced `STArray.pushAll` with an explicit `ST.for` push loop in `Data.LZ4.Frame` for cross-backend safety.

---

## 3. Universal Hot-Loop Bottleneck: `Data.Array.ST.Partial.{peek, poke}` Not Inlined (Except `pypurs`)

**Severity:** Major runtime throughput bottleneck across `purjs`, `gopurs`, `purust`, and `phpurs` in both the LZ4 hash-table match finder and the overlapping match-copy decompressor loop.

### Reproduction Snippet
```purescript
-- LZ4 decompressor overlapping match copy (offset < matchLen):
ST.for 0 matchLen \k -> do
  b <- unsafePartial (STPartial.peek (matchSrc + k) out)
  _ <- STArray.push b out
  pure unit

-- LZ4 compressor hash-table probe + update:
ref <- unsafePartial (STPartial.peek h hashTable)
unsafePartial (STPartial.poke h curIp hashTable)
```

### Side-by-Side Generated `--release` Code

1. **`purust` (`Purs_Data_LZ4_Block/src/lib.rs:681-684` and `:1666-1677`):**
   - Notice `purust` *does* hoist `CellLock` and `PurustSTBuf::Int32s` out of `ST.for` loops that only call `STArray.push` (see `emitSequence__eff`, `__purust_st_cblk_*`).
   - However, because `Data.Array.ST.Partial.peekImpl` and `pokeImpl` are *not* recognized by `purust`'s `STArray` lowering pass, the decompressor match-copy loop and hash-table loop fall completely off the fast path:
   ```rust
   for __purust_for_i in __purust_for_lo..__purust_for_hi {
       let mut purs_local_40_s1 = (((purs_local_38_s3.clone()) as i32).wrapping_add((purs_local_39_s2) as i32) as i64);
       let mut purs_local_41 = (Data_Array_ST_Partial_peekImpl()).call_func2(crate::mk_int(purs_local_40_s1), purs_local_5.clone());
       (Purs_Data_Array_ST::Data_Array_ST_push_ref_now(purs_local_41, &purs_local_5)).drop_fast();
   }
   ```
   - Per single match byte: constructs `Value::Func2`, calls `call_func2`, clones `PerceusPtr`, acquires `CellLock`, branches 6-way on `PurustSTBuf`, boxes `Value::Int`, releases `CellLock`, then acquires `CellLock` a second time inside `push_ref_now`.
   - Worse, because `Data_Array_ST_Partial_peekImpl().call_func2(...)` returns `crate::UnknownType`, any `STRef` written from `ref` (such as `matchRefPos`, `bRefRef`, `fRefRef`, `ipRef`, `anchorRef` in `compressBlockSlice`) loses its unboxed `i64` type and degrades into `let mut __purust_lref_*: crate::UnknownType` (**19 boxed `STRef`s in `Data.LZ4.Block`** vs 0 in `XXHash32`!).

2. **`gopurs` (`0_gopurs_package.go:522-524` and `:2201-2206`):**
   - `gopurs` specializes `STArray.push` into `r.STArrayPushInt(out_5, b_41_102)`, yet `ST.Partial.peek`/`poke` remain unspecialized dynamic `UncurriedApp2/3` calls boxing every index and value:
   ```go
   for stFor_i_100 := stFor_lo_100; stFor_i_100 < stFor_hi_100; stFor_i_100++ {
       __local_var_40_101 := r.IntAdd(matchSrc_38_98, stFor_i_100)
       b_41_102 := r.UncurriedApp2(g81cf0f.Get_Data_Array_ST_Partial_peekImpl(), r.Int(__local_var_40_101), out_5).IntVal
       _unused451_42_103 := r.STArrayPushInt(out_5, b_41_102)
   }
   ```

3. **`purjs` (`Data.LZ4.Block/index.js:144-145`):**
   - `purjs` inlines `Data.Array.unsafeIndex` to `buf[curIp]` and `STArray.push` to `out.push(...)`, yet leaves `ST.Partial.peek`/`poke` as cross-module calls:
   ```js
   const ref = $m$Data_$$Array_ST_Partial.peekImpl(h, hashTable);
   $m$Data_$$Array_ST_Partial.pokeImpl(h, curIp, hashTable);
   ```

4. **`phpurs` (`Data.LZ4.Block/index.php:236-237`):**
   - `STArray.push` lowers directly to `($out_5)->{'value'}[] = $b`, yet `ST.Partial.peek` performs a `$GLOBALS` lookup and invokes a PHP Closure on every match byte:
   ```php
   $b_41_61 = (($GLOBALS['Data_Array_ST_Partial_peekImpl'] ?? \Data\Array\ST\Partial\majData_majArray_majSmajT_majPartial_peekmajImpl()))($__local_var_40_60, $out_5);
   ($out_5)->{'value'}[] = $b_41_61;
   ```

5. **`pypurs` (`m_Data__LZ4__Block.py:146-147`):**
   - `pypurs` is the **only** backend that lowers `Data.Array.ST.Partial.{peek, poke}` directly to native indexing:
   ```python
   ref = (hashTable)[h]
   (hashTable)[h] = curIp
   ```

**Suggested fix:** Add `Data.Array.ST.Partial.{peekImpl, pokeImpl}` to the built-in `STArray` lowering / lock-hoisting passes in `purust`, `gopurs`, `purjs`, and `phpurs` (matching `pypurs` and matching how `STArray.push` is already lowered).

---

## 4. Missing Cross-Backend 32-Bit Wrapping Multiply (`Math.imul` / `wrapping_mul`)

**Severity:** 3x arithmetic overhead in every xxHash32 round and every LZ4 hash probe.

### Root Cause
PureScript's `Data.Semiring.intMul` (`*` on `Int`) specifies JavaScript `(a * b) | 0` float64 rounding semantics:
- `purs` JS (`prelude-6.0.2/src/Data/Semiring.js`): `return x * y | 0;` (loses low bits when `|x * y| >= 2^53`).
- `gopurs` (`gopurs-prelude/src/Data/Semiring.go`): faithfully emulates JS float64 rounding via `intMulSlow` IEEE-754 mantissa extraction!
- `phpurs` (`phpurs-prelude/src/Data/Semiring.php`): `((int)((float)$a * (float)$b) << 32) >> 32`.
- `pypurs` (`pypurs-prelude/src/Data/Semiring.py`): `_i32(int(float(x) * float(y)))`.
- `purust` (`purust-prelude/src/Data/Semiring.rs`): `a * b` on `i64` (exact in `i64`, wrapping `i32::wrapping_mul` when PBO emits inline `Int` ops).
- `purjs` (`--release`): emits `Math.imul(a, b)` (exact 32-bit wrapping multiply!).

Because xxHash32 (`PRIME32_1 = 0x9E3779B1`, `PRIME32_2 = 0x85EBCA77`, ...) and LZ4 `hash4` multiply arbitrary 32-bit values whose 64-bit products routinely exceed `2^53`, portable zero-FFI PureScript **cannot** use `*` directly without corrupting hashes on `purs` JS, `gopurs`, `phpurs`, and `pypurs`.

We therefore had to implement `mul32` via 16-bit half-word splitting:
```purescript
mul32 a b =
  let al = a .&. 0xFFFF
      ah = a `zshr` 16
      bl = b .&. 0xFFFF
      bh = b `zshr` 16
  in ((al * bl) + (((al * bh) + (ah * bl)) `shl` 16)) .|. 0
```
Empirically, in `purjs` `Data.LZ4.XXHash32`, this expands 90 logical 32-bit multiplies into **270 `Math.imul` instructions** (plus shifts and masks), and similarly emits 3 multiplies per `mul32` in Rust and Go.

**Suggested fix:** Add a standard exact 32-bit wrapping `imul :: Int -> Int -> Int` primitive to `Data.Int` (or `Data.Int.Bits`) lowering to `Math.imul` in JS, `int64(int32(a) * int32(b))` in Go, `(a as i32).wrapping_mul(b as i32) as i64` in Rust, `(($a * $b) << 32) >> 32` in PHP, and `_i32((a & 0xFFFFFFFF) * (b & 0xFFFFFFFF))` in Python.

---

## 5. `STRef` Scalar Replacement Gaps in `gopurs`, `phpurs`, and `pypurs`

In `Data.LZ4.XXHash32.xxh32Slice` and `Data.LZ4.Block.compressBlockSlice`, local loop cursors (`pRef`, `v1Ref..v4Ref`, `fwdRef`, `attemptsRef`, `bIpRef`, `fIpRef`) never escape their `ST.run` block:
- **`purjs` (`--release`)**: Fully scalar-replaces every non-escaping `STRef` into plain JS `let` variables (zero heap allocations).
- **`purust` (`--release`)**: Scalar-replaces non-escaping `STRef`s into stack `let mut __purust_lref_*: i64` (25/25 unboxed in `XXHash32`), unless tainted to `UnknownType` by an untyped FFI call (`Data.Array.ST.Partial.peekImpl`).
- **`gopurs` (`--release`)**: Does **not** scalar-replace `STRef`s at all (**60 `r.NewSTRef`**, **171 `r.ReadSTRef`**, **146 `r.WriteSTRef`** across the LZ4 package!). Inside `compressBlockSlice`'s outer match loop, `gopurs` heap-allocates **9 `STRef` structs per LZ4 sequence** (`fwdRef`, `attemptsRef`, `foundRef`, `matchIpRef`, `matchRefPos`, `bIpRef`, `bRefRef`, `fIpRef`, `fRefRef`).
- **`pypurs` (`--release`)**: Allocates **33 `_rt.Ref(...)`** heap objects in `Data.LZ4.Block`, including inside loops.
- **`phpurs` (`--release`)**: Allocates `(object)['value' => ...]` `stdClass` objects for every `STRef`.

**Suggested fix:** Implement a general non-escaping local `STRef` scalar-replacement pass in PBO / backend codegen for `gopurs`, `phpurs`, and `pypurs` (matching `purjs` and `purust`).

---

## 6. `purust`: `ST.while` Loops Miss Immutable Slice Hoisting (`array_get_int`) and Auto-Enabled `--threaded`

1. **No slice hoisting in `ST.while`:**
   In `Data.LZ4.Block.emitSequence__eff` (`ST.for` loop), `purust` hoists `(buf).int32_array_slice_now()` outside the loop and indexes `&[i32]` directly.
   In `Data.LZ4.XXHash32.xxh32Slice` and `Data.LZ4.Block.compressBlockSlice` (`ST.while` loops), `purust` does **not** hoist the slice, leaving **40** `array_get_int` dynamic enum-dispatch calls in `XXHash32` (16 per 16-byte stripe!) and **53** in `Data.LZ4.Block`.

2. **Unnecessary `--threaded` lock overhead on synchronous CLI:**
   Because `Node.FS.Sync` and `Node.Process` transitively reference `Node.Stream`, `purust` printed:
   ```
   [purust] auto-enabled --threaded (Node.Stream detected)
   ```
   Even though `Main` is 100% single-threaded synchronous I/O, `--threaded` upgrades `CellLock` inside every `STArray` access (`peek`, `poke`, `push`) from single-threaded `RefCell` to atomic/mutex synchronization.

---

## 7. `when` Strict Argument Evaluation Hoists Closures & Pure Reads Outside Guards (PBO / All Backends)

### Reproduction Snippet
```purescript
when (litLen >= 15) do
  emitExtLen (litLen - 15) out

when (matchEnd <= mflimitPos) do
  let p2 = matchEnd - 2
  let h2 = hash4 (readU32LE buf p2)
  unsafeSTPoke h2 p2 hashTable
```

### Observed Codegen (`purjs`, `gopurs`, `purust`, `phpurs`)
Because `Control.Applicative.when` is a regular function taking an evaluated `ST h Unit` action, PBO inlines `when` after binding its action argument strictly:
- **`purjs` (`Data.LZ4.Block/index.js:24-27`, `:172-178`):**
  ```js
  const $1 = emitExtLen(litLen - 15 | 0)(out); // allocated even when litLen < 15!
  if (litLen >= 15) { $1(); }
  ```
  And on lines 172-178, `readU32LE buf (matchEnd - 2)` and `hash4` execute **before** `if (matchEnd <= mflimitPos)`!
- **`gopurs` (`0_gopurs_package.go:371-394`, `:1906`):**
  Allocates `r.Func(...)` closure for `ST.for` before checking `if histStart < srcStart`, and calls `r.Apply(ST.newImpl, r.Bool(true))` before checking `if (token >>> 4) == 15` on every single LZ4 token.
- **`purust` (`Purs_Data_LZ4_Block/src/lib.rs:555-601`):**
  Constructs `Control_Monad_ST_Internal_for(..., Rc::new(...))` closure on the heap before checking `if histStart < srcStart`, and executes `readU32LE` + `hash4` before `if histStart == srcStart`.
- **`phpurs` (`Data.LZ4.Block/index.php:277-278`):**
  Calls `emitExtLen__phpurs_exact` (allocating a PHP closure) before `($litLen >= 15 ? phpurs_execute_effect(...) : unit)`.

**Hazards & Impact:** Beyond per-sequence closure allocation in hot loops, hoisting pure `let` expressions out of `when (boundsCheck) do let x = unsafeIndex arr i; ...` can cause **out-of-bounds memory panics** in Go/Rust whenever `boundsCheck` is false. In `Data.LZ4.Frame`, `when opts.blockChecksum do pushU32LE (XXH32.xxh32 0 compressed) out` also caused the full `XXH32` pass to execute unconditionally on every block even when `blockChecksum = false` (empirically observed in `purs` JS, `gopurs`, and `purust`).

**Workaround applied in `purs-lz4`:** Replaced every `when` call across `src/` (`Frame.purs`, `Block.purs`, `XXHash32.purs`, `Main.purs`) with explicit `if cond then ... else pure unit`. Post-fix inspection confirmed all `XXH32` passes in `Data.LZ4.Frame` are strictly guarded inside `if` across `purs` JS, `gopurs`, and `purust`, and `phpurs_execute_effect` calls in `Data.LZ4.Block` dropped from 9 to 4.

**Suggested fix:** Rewrite `when cond act` / `unless cond act` in PBO before strict-let floating into `if cond then act else pure unit` so the action body stays strictly inside the branch.

---

## 8. Lack of Unboxed Byte Arrays (`ByteArray` / `UInt8Array`) Across Backends

Pure zero-FFI PureScript has no portable unboxed byte array primitive (`ByteArray` / `STByteArray`) supported across all 6 backends, forcing binary codecs to represent byte streams as `Array Int` / `STArray h Int`:
- **`gopurs`**: `[]int64` = **8 bytes per byte** (8x RAM and cache footprint; a 4.5 MiB frame takes 36 MiB per buffer).
- **`purust`**: `Vec<i32>` = **4 bytes per byte** (4x RAM footprint).
- **`purs` / `purjs`**: JS SMI `Array` = **4-8 bytes per byte** (pointer-compressed V8 SMI array).
- **`phpurs` / `pypurs`**: Boxed PHP `zval` / Python `PyObject*` arrays = **16-28 bytes per byte** (plus `int` element masking `& 0xFF` and `readU32LE` byte-by-byte reconstruction instead of a single unaligned `u32::from_le_bytes` load).

---

## 9. Cross-Backend Runtime & Packaging Divergences Observed

1. **`Node.Process.argv` index mismatch across backends:**
   - `purs` JS, `purjs`, `purust`, and `pypurs` follow Node's `[execPath, scriptPath, ...userArgs]` convention (user arguments start at index **2**).
   - `gopurs` (`gopurs-node-process/src/Node/Process.go:88`: returns `os.Args`) and `phpurs` (`phpurs-node-process/src/Node/Process.php:35`: returns `$_SERVER['argv']`) return `[program, ...userArgs]` (user arguments start at index **1**).
   - Portable PureScript CLI tools using `Node.Process.argv` break on `gopurs`/`phpurs` unless they dynamically inspect leading entries.

2. **`phpurs` missing `phpurs-control` package:**
   - Every `phpurs` build prints:
     `warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.`
   - Because `htdocs/phpurs/phpurs-control` does not exist (unlike `pypurs-control`), any code touching `Control.Extend.arrayExtend` would fail at runtime on PHP (our codec does not call `arrayExtend`, so execution succeeded cleanly).

3. **`pypurs` Python version requirement (`>= 3.12`) & per-op 32-bit int wrapping:**
   - `pypurs` emits `zip(xs, ys, strict=False)` in `f_Data__Eq.py`, which raises `TypeError: zip() takes no keyword arguments` on macOS default `/usr/bin/python3` (Python 3.9). Running with `/opt/homebrew/bin/python3.13` (or `python3.12`) passes 100%.
   - `pypurs` emits **232** `((((x) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)` expressions in `Data.LZ4.Block` to emulate 32-bit signed wrapping arithmetic on Python arbitrary-precision `int`, even on provably bounded loop indices (`i + 1`, `curIp + 1`).

4. **`purjs` un-inlined `min`/`max` on `Int`:**
   - In `purjs --release` (`Data.LZ4.Block/index.js:90-101`), `min`/`max` on `Int` still dispatches through `$m$Data_Ord.ordInt.compare(a)(b)` plus an immediately-invoked arrow function (`ordInt=10` occurrences in `Data.LZ4.Block`), whereas `gopurs` lowers them to Go's built-in `min(...)` / `max(...)` and `pypurs` lowers them to `a if a <= b else b`.
