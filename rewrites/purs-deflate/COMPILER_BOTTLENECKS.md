# Compiler Bottlenecks & Backend Findings (`purs-deflate`)

Empirical analysis of generated code, compiler bugs, missing stdlib specializations, and hot-loop bottlenecks observed while compiling a pure zero-FFI PureScript RFC 1951 (DEFLATE) / RFC 1950 (zlib) / RFC 1952 (gzip) codec across all 6 installed PureScript backends.

## Environment & Compiler Versions

- `purs`: `0.15.15`, `spago`: `1.0.3`
- `purjs`: `1.0.2` (Node.js `v24.8.0`)
- `gopurs`: `1.8.0` (`go1.27.0 darwin/arm64`)
- `purust`: `1.1.0` (`rustc 1.96.0`)
- `phpurs`: `1.4.1` (`PHP 8.5.4`)
- `pypurs`: `1.0.0` (`Python 3.12.16`)

---

## 1. Compiler Correctness Bugs Discovered

### Bug 1: `purust` emits invalid Rust (`E0382` use-of-moved-value) on multi-use `STRef.read` values

- **Affected modes:** `purust --dev` and `purust --release`
- **Root cause:** `Control_Monad_ST_Internal_read_ref_now` returns a boxed `purust_core::Value` (which is not `Copy`). When the bound variable (`cnt`) is referenced twice inside one inlined expression (for example `(cnt - (cnt .&. 7)) \`zshr\` 3` in `BitStream.alignByte`), the Perceus ownership pass emits `.into_int()` (taking `self` by value) on both occurrences without `.clone()` or `.unwrap_int()` (which borrows `&self`).

#### Minimal Standalone Reproducer (17 LOC)

```purescript
module Main where
import Prelude
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Int.Bits ((.&.), zshr)
import Effect (Effect)
import Effect.Console (log)

align :: forall h. { cntRef :: STRef h Int, posRef :: STRef h Int } -> ST h Unit
align r = do
  cnt <- STRef.read r.cntRef
  let rem = cnt .&. 7
  let unread = (cnt - rem) `zshr` 3
  pos <- STRef.read r.posRef
  void (STRef.write (pos - unread) r.posRef)
```

#### Exact Compiler Output (`purust --dev` and `--release`)

```text
error[E0382]: use of moved value: `purs_local_2`
    --> Purs_Codec_Deflate_BitStream/src/lib.rs:245:197
     |
 240 | let mut purs_local_2 = Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_read_ref_now(&purs_local_1);
     |     ---------------- move occurs because `purs_local_2` has type `purust_core::Value`, which does not implement the `Copy` trait
 ...
 245 | ...((((((purs_local_2).into_int()) as i32).wrapping_sub((((((purs_local_2).into_int() as i32) & (7 as i32)) as i64)) ...
     |          ----------                                        ^^^^^^^^^^^^^^ value used here after move
note: `purust_core::Value::into_int` takes ownership of the receiver `self`, which moves `purs_local_2`
```

#### Transparent Status in `purs-deflate`

In `src/Codec/Deflate/BitStream.purs` (`alignByte`), `(cnt - (cnt .&. 7)) \`zshr\` 3` is mathematically identical to `cnt \`zshr\` 3` (since `0 <= cnt <= 23` and right-shifting by 3 discards the low 3 bits). Simplifying `alignByte` to `cnt \`zshr\` 3` both removes two redundant operations on every backend and allows `purust` to compile all 105 test crates and 170 CLI crates cleanly with zero patches to generated Rust. The bug itself remains present in `purust` whenever a boxed `STRef.read` result is used twice in an unboxed expression, as proven by the standalone reproducer above.

#### Suggested Fix in `purust`

Use `.unwrap_int()` (borrowing `&self`) instead of `.into_int()` (moving `self`) for non-last uses of a `Value` binding, or unbox `STRef.read` immediately into a `Copy` `i64` local when the typed IR knows the ref holds `Int`.

---

### Bug 2: `phpurs --release` effect-direct (`__ed_`) inliner drops the true-branch literal assignment

- **Affected modes:** `phpurs --release` ONLY (`phpurs --dev` passes 215/215 tests with bit-exact digest `5a02fc5c`).
- **Impact on `purs-deflate`:** `35 / 215` tests fail under `phpurs --release` (every test emitting a Stored block: level 0, `ForceStored`, incompressible random data falling back to Stored). `empty raw stored` emits `[0, 0, 0, 255, 255]` instead of `[1, 0, 0, 255, 255]` because `isFinal = true` is silently turned into `null` (which coerces to `0` under PHP bitwise `&`).
- **Root cause:** Inside `Codec.Deflate.Deflate.writeStoredBlock`:
  ```purescript
  writeBits w (if isFinal then 1 else 0) 3
  ```
  In the non-inlined function `writeStoredBlock__phpurs_eff`, `phpurs` emits correct code:
  ```php
  $__t0 = ($isFinal_1 ? 1 : 0);
  ```
  However, when `phpurs --release` inlines `writeStoredBlock__phpurs_eff` into `writeAllStoredBlocks__phpurs_eff` and `flushBlock__phpurs_eff` (prefix `$__ed_0_`, `$__ed_1_`), it rewrites the ternary into an `if (...) { goto ...; }` block and drops `$__ed_0___t0 = 1;` completely!

#### Exact Generated PHP (`Codec.Deflate.Deflate/index.php`, lines 621-627)

```php
$__ed_0___t0 = null;
if (true) {
  goto __ed_0_end_branch_0;;
};
$__ed_0___t0 = 0;
__ed_0_end_branch_0:;
\phpurs_execute_effect(\Codec\Deflate\BitStream\majCodec_majDeflate_majBitmajStream_writemajBits__phpurs_exact($__ed_0_w_0, $__ed_0___t0, 3));
```

#### Minimal Standalone Reproducer

`src/Helper.purs`:
```purescript
module Helper (putBit, putZero) where
import Prelude
import Control.Monad.ST (ST)
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Int.Bits ((.&.))

putBit :: forall h. STRef h Int -> Int -> ST h Unit
putBit ref v =
  if v == 999 then pure unit
  else do
    x <- STRef.read ref
    void (STRef.write (x + (v .&. 7)) ref)

putZero :: forall h. STRef h Int -> ST h Unit
putZero ref = do
  x <- STRef.read ref
  if x < 0 then void (STRef.write 0 ref) else pure unit
```

`src/Main.purs`:
```purescript
module Main where
import Prelude
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Effect (Effect)
import Effect.Console (log)
import Helper (putBit, putZero)

writeBlock :: forall h. STRef h Int -> Boolean -> Int -> ST h Unit
writeBlock ref isFinal len = do
  putBit ref (if isFinal then 1 else 0)
  putZero ref
  putBit ref len
  putZero ref

writeAll :: forall h. STRef h Int -> Boolean -> Int -> ST h Unit
writeAll ref isFinal n =
  if n == 0 then writeBlock ref true 0
  else do
    writeBlock ref isFinal n
    putZero ref

main :: Effect Unit
main = do
  let a = ST.run do
        r <- STRef.new 0
        writeAll r true 0
        STRef.read r
  let b = ST.run do
        r <- STRef.new 0
        writeAll r true 2
        STRef.read r
  log ("a=" <> show a <> " b=" <> show b)
```

#### Observed Output

```text
phpurs --dev:     a=1 b=3
phpurs --release: a=0 b=2
```

#### Transparent Status in `purs-deflate`

We intentionally did NOT contort `writeStoredBlock` to hide this bug. `./test-backends.sh` verifies `phpurs --dev` achieves full bit-exact parity (`PASS=215 FAIL=0 DIGEST=5a02fc5c`) and explicitly runs and reports `phpurs --release` (`PASS=180 FAIL=35 DIGEST=7cac0511`).

---

### Bug 3: `Node.Process.setExitCode` is silently ignored on normal return in `gopurs`, `phpurs`, and `pypurs`

- **Affected backends:** `gopurs` (`gopurs-node-process`), `phpurs` (`phpurs-node-process`), and `pypurs` (`pypurs-node-process`).
- **Working backends:** `purs` JS (Node.js native `process.exitCode`), `purjs` (Node.js native `process.exitCode`), and `purust` (`purust-node-process` wires `purust_core::microtasks::set_exit_code` into runtime shutdown).
- **Impact on `purs-deflate`:** When `Main.purs` called `Node.Process.setExitCode 1` on corrupt decompression or `BENCH_ERROR` and returned from `main`, the compiled `gopurs`, `phpurs`, and `pypurs` CLIs printed the error message and still exited with OS status `0` (masking failures in scripts running under `set -e`).
- **Root cause (verified directly in each backend's `Node.Process` FFI):**
  - `gopurs` (`gopurs-node-process/src/Node/Process.go:219-224`): `SetExitCodeImpl` updates package-level variables (`exitCodeVal = code; exitCodeSet = true`) that are only read by `Exit()` and `GetExitCodeImpl()`. The generated Go `main()` does not check `exitCodeSet` or call `os.Exit(int(exitCodeVal))` after `Main.main` finishes.
  - `phpurs` (`phpurs-node-process/src/Node/Process.php:140-143`): `setExitCodeImpl` stores `$code` in a static local variable inside `exitCodeState($code, true)` with no `register_shutdown_function` or post-`main` `exit(exitCodeState() ?? 0)` hook.
  - `pypurs` (`pypurs-node-process/src/Node/Process.py:124-125`): `setExitCodeImpl` writes `_EXIT_CODE[0] = code`, which is only read by `exit()` and `getExitCodeImpl()`, never applied at normal interpreter exit.

#### Minimal Standalone Reproducer (8 LOC)

```purescript
module Main where
import Prelude
import Effect (Effect)
import Node.Process as Process

main :: Effect Unit
main = Process.setExitCode 2
```

#### Observed Exit Codes (`echo $?`)

```text
purs JS:  2
purjs:    2
purust:   2
gopurs:   0  (BUG)
phpurs:   0  (BUG)
pypurs:   0  (BUG)
```

#### Transparent Status in `purs-deflate`

`src/Main.purs` and `test/Test/Main.purs` now use `Node.Process.exit'` (`exitImpl`), which calls `process.exit(code)` / `os.Exit(code)` / `std::process::exit(code)` / `exit($code)` / `sys.exit(code)` directly across all 6 backends. `./test-backends.sh` verifies exact exit codes (`1` on corrupt decompression, `2` on invalid CLI arguments/subcommands, `0` on `--help`) on all 6 backends.

#### Suggested Fix in `gopurs`, `phpurs`, and `pypurs`

Check the stored `Node.Process` exit code at the end of the generated entry point (or register a runtime shutdown hook, matching `purust_core::microtasks::exit_code()`) and exit with that code if `setExitCode` was called.

---

## 2. Missing Stdlib Specializations & Hot-Loop Bottlenecks

Inspection of the 4 hottest codec loops (`Checksum.crc32Slice`, `Huffman.decodeSymbol`, `Inflate.decodeHuffmanBlock`, `Deflate.findBestMatch`) revealed concrete, high-impact optimization gaps across all backends.

### Bottleneck 1 (Critical, 4 of 5 Backends): `Data.Array.ST.Partial.peek` / `poke` Not Lowered to Direct Indexing

`Data.Array.ST.Partial` is documented in PureScript core as *"particularly helpful when performance is very important"*. In DEFLATE, `stPeek`/`stPoke` sits at the center of:
- LZ77 hash-chain traversal (`prevTbl` in `findBestMatch`, `headTbl`/`prevTbl` in `insertHash`),
- LZ77 match byte copying (`out` in `decodeHuffmanBlock`),
- Canonical Huffman table construction and Package-Merge DP (`buildDecodeTable`, `buildCodeLengths`).

While `purust`, `gopurs`, `purjs`, and `phpurs` all specialize `Data.Array.ST.push` (and `Array.unsafeIndex`), **only `pypurs` inlines `Data.Array.ST.Partial.peekImpl`/`pokeImpl` to direct indexing**!

| Backend | Generated code for `stPeek (cand .&. 32767) prevTbl` / `stPeek (src + k) out` | Cost per element |
| --- | --- | --- |
| `purust` | `(Data_Array_ST_Partial_peekImpl()).call_func2(crate::mk_int(...), prevTbl.clone())` | Closure value construction + dynamic `call_func2` + `Value` boxing + `Rc`/`Arc` clone + `CellLock` lock/unlock |
| `gopurs` | `r.UncurriedApp2(g710844.Get_Data_Array_ST_Partial_peekImpl(), r.Int(...), out_1).IntVal` | Global getter + uncurried dynamic dispatch + `r.Int` box + slice type switch |
| `purjs` | `$m$Data_$$Array_ST_Partial.peekImpl(cand & 32767, prevTbl)` | Cross-module function call instead of `prevTbl[cand & 32767]` |
| `phpurs` | `(($GLOBALS['Data_Array_ST_Partial_peekImpl'] ?? ...))($h_4_0, $headTbl_1)` | `$GLOBALS` hash lookup + closure invocation per read/write |
| `pypurs` | `(prevTbl)[(cand & 32767)]` | Direct list indexing (optimal for Python) |

**Fix:** Lower `Data.Array.ST.Partial.peekImpl` and `pokeImpl` in PBO / backend codegen to direct array element access (matching `Data.Array.unsafeIndex` and `Data.Array.ST.push`), and hoist `STArray` slice borrows out of `ST.for`/`ST.while` loops in `purust` and `gopurs`.

---

### Bottleneck 2 (High, `purust` & `gopurs`): Module-Level Constant Lookup Tables Re-Fetched Inside Inner Loops

Top-level immutable `Array Int` lookup tables (`crc32Table`, `lengthBase`, `lengthExtra`, `distBase`, `distExtra`, `rev8Table`) are accessed on every byte or symbol.

- **`purust` (`Purs_Codec_Deflate_Checksum/src/lib.rs:183`):**
  ```rust
  for __purust_for_i in __purust_for_lo..__purust_for_hi {
      __purust_lref_purs_local_8 = ((((Codec_Deflate_Checksum_crc32Table())
          .array_get_int(...)) ...));
  }
  ```
  `Codec_Deflate_Checksum_crc32Table()` performs a `thread_local!` lookup, `Cell::get_or_init`, `Rc::clone()` (or atomic `Arc::clone()` when `--threaded` is active!), `array_get_int` tag dispatch, and `Drop` **on every single byte of CRC-32**. The same happens for `lengthBase`, `lengthExtra`, `distBase`, and `distExtra` inside `decodeHuffmanBlock__eff`.
- **`gopurs` (`p_f143.../0_gopurs_package.go:381`):**
  ```go
  for stFor_i_10 := stFor_lo_10; stFor_i_10 < stFor_hi_10; stFor_i_10++ {
      crc_10_11 := r.ReadSTRef(crcRef_8_7)
      arrayUnsafe_value_13 := Get_Codec_Deflate_Checksum_crc32Table()
      ... r.ArrayAccess(arrayUnsafe_value_13, int(arrayUnsafe_index_16)).IntVal ...
  }
  ```
  Calls `Get_Codec_Deflate_Checksum_crc32Table()` (`sync.Once` check) and dynamic `r.ArrayAccess` on every byte instead of hoisting a typed `[]int64` / `[]int32` slice before the loop.

**Fix:** Loop-invariant hoisting of top-level constant `Array Int` getters (binding the underlying `&[i32]` / `[]int64` slice once before the `for`/`while` loop).

---

### Bottleneck 3 (High, `gopurs`, `purust`, `pypurs`): `STRef` Scalarization Coverage Gaps

In tight bitstreams, checksums, and LZ77 loops, local `STRef h Int` and `STRef h Boolean` variables act as loop accumulators.

| Backend | `crc32Slice` (`ST.for` + 1 ref) | `findBestMatch` (`ST.while` + 6 refs) | Observations |
| --- | --- | --- | --- |
| `purjs` | Fully scalarized (`let crcRef = ...`) | All 6 refs scalarized to raw JS `let` | Best `STRef` scalarization of all 6 backends |
| `purust` | Scalarized (`let mut __purust_lref: i64`) | Mixed: `bestDistRef`, `stepsRef`, `mLenRef` are unboxed `i64`; **`bestLenRef`, `candRef`, `stopRef` stay boxed `Value`!** | Refs read inside `while` conditions or written from `STArray` reads lose `i64`/`bool` scalarization; `input` is also not hoisted to `int32_array_slice_now()` in `ST.while` (only `ST.for`) |
| `gopurs` | **Not scalarized** (`r.NewSTRef`, `r.ReadSTRef`, `r.WriteSTRef(crcRef, r.Int(...))`) | **None scalarized** (6 heap `STRef` allocations + boxed `r.Int`/`r.Bool` writes per iteration + cold-branch helper call inside `while` condition!) | Major GC/allocation overhead in Go; even `crc32Slice` calls `r.ReadSTRef` + `r.WriteSTRef` per byte |
| `phpurs` | Not scalarized (`(object)["value" => ...]`) | Not scalarized (`stdClass` object property reads/writes) | Every local ref allocates a PHP `stdClass` |
| `pypurs` | Not scalarized (`_rt.Ref(...)`) | Not scalarized (`_rt.Ref(...)` + `.value` attr lookup per op) | Plus 32-bit wrap `(((x + y) + 0x80000000) & 0xFFFFFFFF) - 0x80000000` on every loop index increment |
| `purs` JS | Not scalarized + closure per `ST.for` iteration | Curried closures allocated per `ST.while` iteration | Baseline unoptimized JS |

---

### Bottleneck 4 (High, `purust`, `gopurs`, `purjs`): Per-Symbol `Either DeflateError Int` Boxing in `decodeSymbol` / `readBits`

RFC 1951 decoding must propagate `DeflateError` cleanly on malformed/truncated bitstreams (`decodeSymbol :: BitReader h -> HuffTable -> ST h (Either DeflateError Int)`).

- **`purust`:** Every decoded byte heap-allocates `Rc::new(Either::Right(crate::mk_int(sym)))` wrapped in `Value::box_shared(...)`, and immediately unwraps it via `Rc::try_unwrap` in `decodeHuffmanBlock__eff`. One LZ77 match triggers 4 heap allocations (2x `decodeSymbol` + 2x `readBits`).
- **`gopurs`:** Every decoded byte heap-allocates `&Constructor_Data_Either_Right{...}` AND `decodeSymbol` was NOT lowered to `Exec_` (effect-direct), so `decodeHuffmanBlock` calls `r.Apply(Call_Codec_Deflate_Huffman_decodeSymbol(r_0, litLenTbl_2), r.Value{})` (closure allocation + indirect call per symbol!).
- **`purjs`:** Allocates `{ tag: 1, _1: entry >>> 5 }` per call. Additionally, in `decodeHuffmanBlock$e` (line 11), `purjs` hoisted the curried thunk `const $0 = decodeSymbol(r)(litLenTbl)` and called `$0()` in the loop instead of calling `decodeSymbol$e(r, litLenTbl)` directly (even though line 47 DID call `decodeSymbol$e(r, distTbl)` directly!).

**Fix:** Unbox `Either e Int` / `Maybe Int` return values on monomorphic `ST`/`Effect` helpers into stack-returned native enums (`Result<i64, Value>` in Rust, `(int64, Value, bool)` multi-return in Go), and ensure `decodeSymbol` receives effect-direct lowering in `gopurs` and `purjs`.

---

### Bottleneck 5 (Medium, `purust`): Synchronous `Node.FS.Sync` CLI Auto-Enables `--threaded` (`Arc` + Atomic Locks)

When compiling `Main.purs` (which uses only synchronous `Node.FS.Sync.readFile` / `writeFile`, `Node.Buffer`, and `Node.Process`), `purust` prints:

```text
[purust] auto-enabled --threaded (Node.Stream detected)
```

Because `node-fs` transitively mentions `Node.Stream`, `purust` switches the entire compiled binary from single-threaded `Rc` to thread-safe `Arc` + atomic `CellLock`s, even though zero threads or streams are reachable from `Main.main`. Combined with Bottlenecks #1, #2, and #4, this turns every `crc32Table` lookup, `stPeek`, and `Either::Right` box into atomic memory operations.

**Fix:** Base `--threaded` auto-detection on reachable bindings (e.g., actual calls to `Aff`/async stream/worker primitives) rather than mere module presence in transitive imports of `Node.FS.Sync`.

---

### Bottleneck 6 (Medium, `purjs`): `Data.Ord.min` / `max` on `Int` Not Specialized

In `Checksum.adler32Update` and `Deflate.findBestMatch`, `min 258 (n - pos)` and `max 0 (pos - 32768)` compile in `purjs` to:

```js
const $0 = n - pos | 0;
const $1 = $m$Data_Ord.ordInt.compare(258)($0);
const maxLen = (() => {
  if ($1 === 0 /* LT */) { return 258; }
  if ($1 === 2 /* EQ */) { return 258; }
  if ($1 === 1 /* GT */) { return $0; }
  $runtime.fail();
})();
```

`gopurs` already lowers these to native Go `min(int64(258), ...)` / `max(...)`, and `pypurs` lowers them to `(258 if (258 <= _v0) else _v0)`. `purjs` should emit `(258 <= $0 ? 258 : $0)`.

---

### Bottleneck 7 (Medium, `phpurs`): Missing `phpurs-control` FFI Warning, Non-Direct `writeBits`, and Redundant 32-Bit Shift Sign-Extension

1. **Missing `phpurs-control` package:** `htdocs/phpurs/` has no `phpurs-control` port (unlike `pypurs-control`), producing:
   ```text
   [phpurs] warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.
   ```
2. **`writeBits` not lowered to `__phpurs_eff`:** Inside `Deflate.writeEncodedTokens__phpurs_eff`, every Huffman code calls `\phpurs_execute_effect(\Codec\Deflate\BitStream\...writemajBits__phpurs_exact(...))`, allocating a PHP closure thunk per symbol emitted.
3. **Redundant `((... << 32) >> 32)` sign-extension:** Every bitwise op on already-masked 8-bit/15-bit unsigned values (`& 255`, `& 32767`) emits nested `((x << 32) >> 32)` pairs (for example `hash3` emits 8 nested shift pairs in one line).

---

### Bottleneck 8 (Medium, `pypurs`): Unelided 32-Bit Wrapping on Loop Counters and Known-Safe Offsets

In `m_Codec__Deflate__Deflate.py`, every `pos + 1`, `cand + ml`, and `steps + 1` inside the innermost LZ77 comparison loop emits:

```python
((((cand + ml) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)
```

Range analysis (or known-bounded loop indices) would eliminate 4-6 Python integer operations per inner-loop byte comparison.

---

## 3. Prioritized Compiler Action Plan

1. **Fix correctness bugs first:**
   - `phpurs --release`: fix `__ed_` effect-direct inliner dropping true-branch literal assignments before `goto __ed_X_end_branch_Y`.
   - `purust`: emit `.unwrap_int()` (borrow) instead of `.into_int()` (move) when a boxed `STRef.read` binding has multiple uses in one expression.
   - `gopurs`, `phpurs`, `pypurs`: honour `Node.Process.setExitCode` on normal process exit (matching Node.js and `purust`).
2. **Highest performance ROI across ALL native/JS backends:**
   - Lower `Data.Array.ST.Partial.peekImpl` / `pokeImpl` to direct slice/array indexing in `purust`, `gopurs`, `purjs`, and `phpurs`.
   - Hoist top-level constant `Array Int` getters (`crc32Table`, `lengthBase`, etc.) out of `ST.for`/`ST.while` loops in `purust` and `gopurs`.
   - Complete `STRef` scalarization in `gopurs` (all local `STRef`s) and `purust` (refs read in `ST.while` conditions), and hoist `int32_array_slice_now()` in `ST.while` loops in `purust`.
   - Unbox small 2-constructor return types (`Either e Int`, `Maybe Int`) in `purust` and `gopurs`, and make `decodeSymbol` effect-direct in `gopurs` and `purjs`.
   - Restrict `purust` `--threaded` auto-enablement to reachable concurrent primitives rather than transitive `Node.Stream` imports from `Node.FS.Sync`.
