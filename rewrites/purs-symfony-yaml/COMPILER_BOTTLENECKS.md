# Compiler Bottlenecks & Backend Gaps (`purs-symfony-yaml`)

This report documents every compiler correctness bug, stdlib mismatch, and generated-code performance bottleneck observed empirically while compiling and validating our zero-FFI PureScript 0.15 YAML 1.2 parser and dumper (`src/Data/Yaml/*.purs`, 3,690 LOC core + 213 LOC CLI) across all 6 backends:

- Official `purs` JS (spago reference oracle)
- `purjs`
- `gopurs`
- `purust`
- `pypurs` (Python 3.12)
- `phpurs` (PHP 8.5)

All findings below were verified directly against generated compiler artifacts in `output/` and `build/`.

---

## 1. Correctness Bugs Found

### 1.1 `gopurs`: Raw UTF-8 BOM (U+FEFF) Emitted Unescaped in Go String Literals

**Severity:** Compile-time failure (`go/parser` syntax error).

**Symptom:** Compiling any PureScript module containing a string literal with U+FEFF (such as `"\xFEFF" <> "a: 1\r\nb: 2\r\nc: 3\r"` in `test/Fixtures.purs`) fails during `gopurs` Go source optimization with:

```text
[gopurs] error: Go generated source optimization failed: generated.go:1451:1201: illegal byte order mark
```

**Minimal reproduction:**

```purescript
module ReproBom where

bomSample :: String
bomSample = "\xFEFF" <> "a: 1"
```

**Root cause:** The Go language specification forbids a raw UTF-8 BOM (`0xEF 0xBB 0xBF`) anywhere in a `.go` source file except byte 0. `gopurs`'s Go string-literal emitter prints U+FEFF verbatim inside double-quoted Go strings instead of escaping it as `"\ufeff"`.

**Impact & mitigation:** `Main` (which reads BOM-prefixed YAML files from disk at runtime) compiles and passes 100% of BOM tests on `gopurs`. In `test/Fixtures.purs`, `test/Fuzz.purs`, and `test/Main.purs`, U+FEFF is constructed dynamically via `CP.singleton (fromMaybe ... (toEnum 0xFEFF))` (explicitly documented in source comments) so all 534 unit + stress + fuzz tests can be compiled and verified on `gopurs`.

**Recommended fix in `gopurs`:** Escape `U+FEFF` (as well as non-printable format characters like `U+2028`, `U+2029`) as `\ufeff` in the Go string-literal emitter.

---

### 1.2 `phpurs-integers`: `Data.Int.fromNumber` Uses 64-Bit `PHP_INT_MAX` Instead of 32-Bit PureScript `Int` Bounds

**Severity:** Semantic divergence / silent 64-bit `Int` leak.

**Symptom:** `Test.Main` fails `scalar/int-overflow-to-float`:

```text
[PARSE] scalar/int-overflow-to-float mismatch:
  expected: 9999999999.0   (YFloat 9999999999.0)
  actual  : 9999999999     (YInt 9999999999)
```

**Minimal reproduction:**

```purescript
module ReproIntBounds where

import Data.Int as Int
import Data.Maybe (Maybe)

-- PureScript Int is strictly signed 32-bit [-2147483648, 2147483647].
-- Expected: Nothing. On phpurs (64-bit PHP): Just 9999999999.
check :: Maybe Int
check = Int.fromNumber 9999999999.0
```

**Root cause:** In `phpurs/phpurs-integers/src/Data/Int.php` lines 46-54:

```php
$fromNumberImpl = function ($just, $nothing, $n) {
    if (!is_numeric($n) || is_nan($n) || is_infinite($n)) {
        return $nothing;
    }
    if ($n < PHP_INT_MIN || $n > PHP_INT_MAX) {
        return $nothing;
    }
    return @intval($n) == $n ? $just(@intval($n)) : $nothing;
};
```

Directly above it on line 39, `fromStringAsImpl` correctly enforces PureScript's 32-bit signed range (`$i < -2147483648 || $i > 2147483647`), whereas `fromNumberImpl` checks 64-bit `PHP_INT_MIN` / `PHP_INT_MAX`.

**Recommended fix in `phpurs-integers`:** Replace `PHP_INT_MIN` / `PHP_INT_MAX` in `$fromNumberImpl` with `-2147483648` and `2147483647`.

---

### 1.3 `phpurs`: Negative Zero (`-0.0`) Float Literal Loses Its Sign Bit During Codegen

**Severity:** IEEE-754 semantic divergence (`-0.0` becomes `+0.0`).

**Symptom:** `Test.Main` fails `dump/special-floats`, `scalar/float-neg-zero` (expected literal `0.0` vs actual parsed `-0.0`), and the two negative `deepEq` assertions on literal `negate 0.0`:

```text
[PARSE] scalar/float-neg-zero mismatch:
  expected: 0.0
  actual  : {"$float":"-0.0"}
[DUMP] dump/special-floats mismatch:
  expected: "- 1.0\n- -0.0\n- .inf\n- -.inf\n- .nan"
  actual  : "- 1.0\n- 0.0\n- .inf\n- -.inf\n- .nan"
[ASSERT] deepEq/neg-zero-not-eq-pos-zero failed
[ASSERT] deepEq/pos-zero-not-eq-neg-zero failed
```

Note that runtime parsing of `"-0.0"` (`Data.Number.fromString "-0.0"` via `phpurs-numbers`) DOES preserve IEEE-754 `-0.0` once `Data.Yaml.Scalar.parseDecimalFloat` avoids replacing `n` with the constant-folded `negate 0.0` literal. All 124/124 oracle tests (including `scalars_neg_zero`) therefore achieve exact parity on `phpurs`.

**Minimal reproduction:**

```purescript
module ReproNegZero where

import Data.Number as Number

isNegZero :: Number -> Boolean
isNegZero x = x == 0.0 && Number.atan2 x (-1.0) < 0.0

-- Expected: true. On phpurs: false (constant-folded literal emitted as 0.0).
bug :: Boolean
bug = isNegZero (negate 0.0)
```

**Observed generated PHP** (`build/phpurs/output-test/Test.Main/main.bundle.php:74967`):

```php
new \Data\Yaml\Types\Data_Yaml_Types_YSeq([
  new \Data\Yaml\Types\Data_Yaml_Types_YFloat(1.0),
  new \Data\Yaml\Types\Data_Yaml_Types_YFloat(0.0), // originally YFloat (negate 0.0)
  ...
])
```

**Root cause:** Constant folding produces IEEE-754 `-0.0`, and the PHP float-literal printer formats `-0.0` as `"0.0"` without checking the sign bit (e.g., via `f64::is_sign_negative()` or `1.0 / v < 0.0`), emitting positive `0.0` into PHP source.

**Recommended fix in `phpurs`:** When printing a float literal `v == 0.0 && v.is_sign_negative()`, emit `(-0.0)`.

---

### 1.4 `purust --release`: String-Builder (`__into`) Pass Deletes Local Recursive Binding Still Referenced by Value (`E0425`)

**Severity:** Compile-time failure in `--release` mode (`rustc` error `E0425`) whenever a local recursive string accumulator is referenced in value position. (Replacing `spaces`'s local recursive string concatenation with `STArray` + `ST.for` bypassed this compiler bug in our codebase so `purust --release` now compiles and passes 534/534 + 124/124 + 40 KB parity cleanly, while the underlying `purust` bug remains reproducible with the snippet below.)

**Symptom:** Compiling `Main` with `purust --spago --release` fails in `Purs_Data_Yaml_Dumper`:

```text
error[E0425]: cannot find value `purs_local_5_rec_0` in this scope
   --> Purs_Data_Yaml_Dumper/src/lib.rs:802:33
    |
802 |     let mut purs_local_6_s1 = ((purs_local_5_rec_0).call_func2(...)).into_purs_string();
    |                                 ^^^^^^^^^^^^^^^^^^
```

**Minimal reproduction:**

```purescript
module ReproInto where

import Prelude
import Data.String as String

spaces :: Int -> String
spaces n = go n ""
  where
  go k acc
    | k <= 0 = acc
    | otherwise = go (k - 1) (acc <> " ")

renderBlock :: Int -> Array String -> String
renderBlock n lines =
  let pad = spaces n
  in "|\n" <> String.joinWith "\n" (map (\l -> pad <> l) lines)
```

**Observed generated Rust** (`build/purust/output/purust_output/Purs_Data_Yaml_Dumper/src/lib.rs:788-803`):

```rust
fn Data_Yaml_Dumper_dumpLiteralBlock__into(..., __purust_out: &mut String) {
    ...
    fn purs_local_5_rec_0__into(mut purs_local_6: i64, __purust_out: &mut String) {
        loop {
            if (purs_local_6 <= 0) { break; }
            else {
                let _tco_temp_0 = (((purs_local_6) as i32).wrapping_sub((1) as i32) as i64);
                __purust_out.push_str(" ");
                purs_local_6 = _tco_temp_0;
                continue;
            }
        }
    }
    {
        // Reference to original `purs_local_5_rec_0` was NOT rewritten to a local String + __into call,
        // yet the original definition of `purs_local_5_rec_0` was replaced by `purs_local_5_rec_0__into`!
        let mut purs_local_6_s1 = ((purs_local_5_rec_0).call_func2(...)).into_purs_string();
```

**Root cause:** In `--release` mode, `purust`'s destination-passing string-builder optimization (`__into`) transforms an inlined local recursive string accumulator (`spaces`'s `go`) into `purs_local_5_rec_0__into(..., &mut String)` and removes the original `purs_local_5_rec_0` definition, even when its call site needs the resulting `PursString` as a bound value (`linePad`) rather than appending directly into the enclosing `__purust_out`.

**Recommended fix in `purust`:** When converting a local recursive string helper to `foo__into`, either rewrite value-position call sites (`let mut __s = String::new(); foo__into(..., &mut __s); PursString::from(__s)`) or retain the non-`__into` definition whenever non-sink call sites remain.

---

### 1.5 `phpurs`: Inline `Data.EuclideanRing.intMod` Uses Truncating PHP `%` Instead of Euclidean `mod`

**Severity:** Semantic divergence on negative 32-bit dividends (breaks cross-backend checksums whenever signed 32-bit arithmetic wraps negative).

**Symptom:** When `Main.benchLoop` originally computed `(acc * 31 + delta) mod 1000000007`, signed 32-bit multiplication overflowed negative at iteration 5. With `ITERS=20`, official `purs` JS, `purjs`, `gopurs`, `purust`, and `pypurs` all produced `checksum=331744174`, whereas `phpurs` produced `checksum=-810109582`.

**Minimal reproduction:**

```purescript
module ReproIntMod where

import Prelude

-- PureScript Euclidean mod always returns a value in [0, |y| - 1].
-- Expected: 999999997. On phpurs (positive constant divisor): -10.
bug :: Int
bug = (-10) `mod` 1000000007
```

**Observed generated PHP** (`build/phpurs/output/Main/main.bundle.php` before hardening):

```php
$__sr_next_8 = (((((((($__sr_1_0 << 32) >> 32) * 31) << 32) >> 32) + ...) + $__al_acc_6) % 1000000007);
```

**Root cause:** `phpurs-prelude/src/Data/EuclideanRing.php` implements `intMod` properly as Euclidean `((($x % $yy) + $yy) % $yy)`. However, the `phpurs` compiler's inline intrinsic lowering for `Data.EuclideanRing.intMod` with a positive constant divisor bypasses `intMod` and emits PHP's truncating `%` operator directly, which returns a negative remainder whenever the dividend is negative (and also omits 32-bit sign-extension of the dividend before `%`).

**Mitigation in our codebase:** `Main.benchLoop` now uses an overflow-safe modulus `(acc * 31 + (delta mod 10000007)) mod 10000007` (max intermediate value `320,000,192 < 2^31 - 1`), and `test-backends.sh` verifies 20 iterations across all 6 backends (`checksum=4431783`).

**Recommended fix in `phpurs`:** Lower inline `intMod x c` (for constant `c > 0`) to `(((($x << 32) >> 32) % c) + c) % c` (or `$r = ((($x << 32) >> 32) % c); $r < 0 ? $r + c : $r`).

---

### 1.6 `phpurs`: Missing PHP FFI Warning for `Control.Extend`

**Symptom:** Every `phpurs` build prints:

```text
[phpurs] warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.
```

Because `Control.Extend` was not reached at runtime, this did not crash execution, but any codebase using `Control.Extend.arrayExtend` on `phpurs` would fail at runtime until `phpurs-control` provides the PHP FFI.

---

## 2. Stack Safety & Tail-Call Lowering Findings

### 2.1 Official `purs` JS & `pypurs`: Recursive `ST` Loops Overflow Call Stack on 40 KB Input

**Symptom:** Our initial implementation of `normalizeInput` in `Data.Yaml.Parser` used a local recursive helper inside `ST.run do`:

```purescript
ST.run do
  out <- STArray.new
  let go i | i >= rawLen = pure unit
           | otherwise = do ...; go (i + 1)
  go startIdx
```

On the 40,020-byte `test/fixtures/bench-large.yaml` fixture, official `purs` JS immediately crashed with:

```text
RangeError: Maximum call stack size exceeded
    at __do (output/Data.Yaml.Parser/index.js:716:41)
```

In `pypurs` (CPython default recursion limit = 1,000), any recursive scanner over > 1,000 characters or > 1,000 lines also overflows Python's call stack unless lowered via `ST.while`/`ST.for` or `tailRec`.

**Resolution in our codebase:** Rewrote all unbounded `ST` loops with `ST.while` / `ST.for`, replaced recursive string repeaters (`spaces`, `repeatStr`, `repeatChar`) with $O(n)$ `STArray` + `ST.for`, and converted all remaining unbounded pure loops (`parseDoubleQuoted`, `parseSingleQuoted`, `parseStream`, `parseDirectives`, `parseBlockPlainScalar`, `parseFlowPlainScalar`, `detectThenCollect`, `findLastContentLine`, `parseRadixInt`, `scanDigits`, `skipDoubleQuotedSameLine`, `skipSingleQuotedSameLine`, `skipFlowSameLine`) to `Control.Monad.Rec.Class.tailRec`. Ten dedicated stack-safety stress tests (up to 5,000 lines / 5,000 blank lines / 5,000-digit integers / 2,000 escapes / 1,500 documents) now pass on all 6 backends including official `purs` JS and Python 3.12 (`pypurs`).

---

### 2.2 Cross-Backend `tailRec` Lowering Gap (`purjs` vs `gopurs` vs `pypurs` vs `purust`)

Comparing generated code for the exact same `skipInlineSpaces` / `scanToNewline` `tailRec` loop reveals a stark optimization gap across backends:

| Backend | `tailRec` Lowering | Per-Iteration Heap Allocations |
|---|---|---|
| **`purjs`** | **Defunctionalized & unboxed** into flat `while (true)` loop (`$trm = i + 1 \| 0; continue;`) | **0** |
| **`gopurs`** | Lowered to `for {}` loop, **but keeps `Step` boxed** via slab-allocated `Constructor_Control_Monad_Rec_Class_Loop[r_.Value, r_.Value]{1, r_.Int(...)}` | Boxes every iteration step + boxes returned `ParserState` via `BoxRec_*` |
| **`pypurs`** | Lowered to `while True` loop, **but keeps `Step` boxed** as 2-tuple `_br = (0, i + 1)` with tag check `if (_dclause0)[0] == 0` | 1 Python tuple allocation per character |
| **`purust`** | **Does not inline `Control_Monad_Rec_Class_tailRec` at all!** Allocates an `Arc` closure AND allocates `adt_new(Step::Loop(mk_int(...)))` on every iteration | `Arc` closure + 1 `PerceusPtr<Step>` per character |

**Concrete `purust` generated excerpt** (`build/purust/output/purust_output/Purs_Data_Yaml_Parser/src/lib.rs:299-325`):

```rust
pub fn Data_Yaml_Parser_skipInlineSpaces(mut purs_local_0: crate::UnknownType) -> crate::UnknownType {
    Control_Monad_Rec_Class_tailRec({
        let mut purs_local_0 = purs_local_0.clone();
        purust_core::Func1::Shared(std::sync::Arc::new(move |mut _a0: crate::UnknownType|
            -> perceus_ptr::PerceusPtr<Purs_Control_Monad_Rec_Class::Step> {
            let mut purs_local_1 = (_a0).into_int();
            if (purs_local_1.clone() < (purs_local_0).__purust_get_field("len").expect(...).into_int())
                && ... {
                purust_core::adt_new(Purs_Control_Monad_Rec_Class::Step::Loop(
                    crate::mk_int((((purs_local_1) as i32).wrapping_add(1) as i64))
                ))
            } else { ... }
        }))
    }, (purs_local_0).__purust_get_field("pos").expect("Missing record field"))
}
```

**Recommended fix (PBO / `purust` / `gopurs` / `pypurs`):** Port `purjs`'s `tailRec` defunctionalization pass into `purescript-backend-optimizer` (or each backend's IR lowering) so `tailRec (\a -> if ... then Loop a' else Done r) init` lowers directly to a native `while`/`loop`/`for` with mutable loop variables and zero `Step` ADT allocations.

---

## 3. Data Representation, Boxing, and Codegen Bottlenecks

### 3.1 `Data.String.CodeUnits.charAt` Quadratic Scanning Trap in `purust` and `pypurs`

Inspecting the backend FFI overrides before designing the parser revealed why scanning raw `String` with `CodeUnits.charAt` is $O(n^2)$ on multiple backends:

- **`purust`** (`purust-strings/src/Data/String/CodeUnits.rs:25-32`): `Data_String_CodeUnits__charAt_fast` runs `bytes[..=idx].is_ascii()` from offset `0` on every call when the ASCII invariant is not hoisted, turning a linear scanner over an $n$-byte YAML file into $O(n^2)$.
- **`pypurs`** (`pypurs-strings/src/Data/String/CodeUnits.py:55-62`): Whenever a string contains any non-BMP character (such as an emoji `🚀` in `bench-large.yaml`), `_charAt` re-encodes the entire string to UTF-16 via `_to_units(s)` on every single index lookup ($O(n^2)$).

Our parser converts the input once to `Array CodePoint` (`O(n)`), giving guaranteed $O(1)$ random access and uniform Unicode scalar semantics (identical column numbers and emoji handling across UTF-16 JS and UTF-8 Go/Rust/PHP/Python).

---

### 3.2 `purust`: Four Compounding Hot-Path Bottlenecks

1. **9-field `ParserState` record erased to `crate::UnknownType` (`Value::Record`):**
   While `gopurs` unboxes `ParserState` into a concrete Go struct `GRec_Data_Yaml_Parser_2517766621`, `purust` erases `ParserState` across function signatures to `crate::UnknownType`, performing dynamic string-keyed field lookups (`__purust_get_field("pos")`, `__purust_get_field("cps")`) and dynamic record cloning (`__purust_set_field("pos", ...)`) on every parser cursor movement.
2. **`Array.index` inside `cpCodeAt` allocates `PerceusPtr<Maybe>` on every character read:**
   In `Purs_Data_Yaml_Parser/src/lib.rs:178-190`, `Data_Array_index(purs_local_0, purs_local_1)` returns a heap-allocated `PerceusPtr<Maybe>` that is immediately matched and unwrapped via `arc_try_unwrap_fast`. By contrast, `purjs` (`i >= 0 && i < raw.length ? raw[i] : -1`), `pypurs`, and `phpurs` (`$raw[$i] ?? null`) all fuse `case Array.index arr i of Just x -> ...; Nothing -> ...` into an unboxed bounds check.
3. **`ST.run` retains an `Arc::new(move |...|)` closure wrapper:**
   Even though `purust` impressively lowers `STArray` to `TlsScratchVec<i32>`, `STRef` to `let mut __purust_lref: i64`, and `ST.while` to a native `while` loop (`Purs_Data_Yaml_Parser/src/lib.rs:200-260`), `Control_Monad_ST_Internal_run(...)` still wraps the entire lowered block in a heap-allocated `Arc` closure.
4. **Spurious `--threaded` auto-enable from `Node.FS.Sync`:**
   Importing `Node.FS.Sync` (pure synchronous file read) transitively pulls in `Node.Stream`, causing `purust` to emit `[purust] auto-enabled --threaded (Node.Stream detected)`. This switches the entire pure CPU-bound YAML parser from non-atomic `Rc` to atomic `std::sync::Arc` refcounting on every AST node and string clone.

---

### 3.3 `gopurs`: Catastrophic `IntArray` / `BorrowIntArray` `TypeInt32Array` Ping-Pong & `STArray` Boxing

`gopurs` generates strong type-unboxed Go structs (`ParserState` -> `GRec_*`, `Array CodePoint` -> `[]int64`, `Either YamlError ParserState` -> unboxed multi-field Go struct), but empirical profiling on `bench-large.yaml` uncovered a severe runtime-level performance bug alongside two secondary overheads:

1. **Catastrophic `IntArray` -> `TypeInt32Array` -> `BorrowIntArray` -> `UnboxIntArray` ping-pong (`gopurs_runtime/runtime.go:591-607, 875-880`):**
   Whenever `ParserState` (holding the 40,000-element `cps :: []int64`) is boxed into a `tailRec` `Step` (`BoxRec_Data_Yaml_Parser_2517766621`), `r.IntArray(orig.P_cps)` sees `len(v) > 16`, **allocates a fresh `[]int32` slice**, narrows all 40,000 `int64` elements to `int32`, and tags the result as `TypeInt32Array`. Immediately afterwards, when the next `tailRec` step or return value unboxes `ParserState` (`UnboxRec_Data_Yaml_Parser_2517766621`), `r.BorrowIntArray(arr)` only fast-paths `arr.Type == TypeIntArray` (missing `TypeInt32Array`!) and falls back to `UnboxIntArray(arr)`, which **allocates a fresh 40,000-element `[]int64` slice** and widens all 40,000 elements back to `int64`.
   ```go
   // gopurs_runtime/runtime.go:591-607 (compacts []int64 -> TypeInt32Array for len > 16)
   func IntArray(v []int64) Value {
       if len(v) <= 16 { return Value{Type: TypeIntArray, ...} }
       compact := make([]int32, len(v))
       ...
       return Value{Type: TypeInt32Array, ...}
   }
   // gopurs_runtime/runtime.go:875-880 (only borrows TypeIntArray; copies everything else!)
   func BorrowIntArray(arr Value) []int64 {
       if arr.Type == TypeIntArray && arr.UnsafePtr != nil { ... }
       return UnboxIntArray(arr) // O(n) allocation + copy on TypeInt32Array!
   }
   ```
   Because `gopurs` keeps `tailRec` `Step` values boxed (section 2.2), every token-level `tailRec` call over `ParserState` (`skipBlankAndCommentLines`, `parseBlockMapping`, `parseBlockSequence`, `parseStream`, etc.) copies all 40,000 code points twice (~480 KB per call, gigabytes per 40 KB file). The same `BorrowIntArray` miss also affects `CP.toCodePointArray` slices passed into helper functions inside loops.
   **Recommended fix in `gopurs`:** (a) Defunctionalize `tailRec` so `ParserState` never boxes into `r.Value` per loop iteration; (b) stop compacting `IntArray` to `TypeInt32Array` on hot record boxing (or cache/keep `TypeIntArray` zero-copy borrowable so `BorrowIntArray` is $O(1)$).
2. **`STArray` for `Array CodePoint` falls back to `[]r.Value`:**
   Inside `normalizeInput`, `__st_array4 := []r.Value{}` boxes every pushed `CodePoint` (`r.Int(...)`) and copies `[]r.Value` on `STArray.unsafeFreeze`.
3. **Record update emits immediately-invoked closures:**
   `Call_Data_Yaml_Parser_advance` writes `return func() GRec_... { clone := st_0; clone.P_pos = ...; return clone }()`, relying on Go's inliner to eliminate the closure wrapper.

---

### 3.4 `phpurs`: `STRef` Boxing, Redundant Branch/Fallback Boilerplate, and 4.0 MB Bundle Size

Inspecting `build/phpurs/output/Main/main.bundle.php` revealed three concrete inefficiencies:

1. **Boxed `STRef` in `while` loops (lines 62895-62940):** `$idxRef_5_5 = (object)["value" => $startIdx_3_2]` allocates a `stdClass` object and performs dynamic property reads/writes on every character of `normalizeInput`, alongside dead `throw new \Exception("Failed pattern match...")` guards and `goto end_branch_N;;` jumps.
2. **No module/function-level dead-code elimination in `--bundle-only`:** `main.bundle.php` is **84,329 lines / 4.00 MB** across **218 PHP namespaces** (bundling transitive `Data.DateTime`, `Data.Interval`, `Effect.Aff`, `Foreign`, etc., even though the CLI only reads a file and writes stdout). By comparison, `pypurs`'s `main.bundle.py` is 20,452 lines / 1.31 MB across 165 modules.
3. **Immutable `ParserState` record updates clone `stdClass` on every step:** `advance` executes `$__obj0 = clone $st_0;` on every character consumed.

---

### 3.5 `pypurs`: Boxed `_rt.Ref` and Redundant 32-Bit Int Masking in Tight Loops

In `build/pypurs/output/Main/main.bundle.py:14573-14635`:

1. `STRef` remains boxed as `_rt.Ref(startIdx)` with `(idxRef).value` attribute access on every iteration of `normalizeInput`.
2. Loop index increments emit full signed-32-bit wraparound arithmetic (`((((i + 2) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)`) even when `i < len(raw)` proves `i + 2` cannot overflow 32-bit signed integers.
3. `skipInlineSpaces` duplicates the loop body once before `return go(_br)` and allocates `(0, i + 1)` tuples per iteration (section 2.2).

---

### 3.6 `purjs`: Per-Step Record Allocation & IIFE Wrappers for Inlined `tailRec`

`purjs` generates the cleanest JavaScript of all JS/scripting backends (unboxed `STRef`, `STArray`, fused `Array.index`, defunctionalized `tailRec` `while (true)` loops). Two remaining opportunities observed in `build/purjs/Data.Yaml.Parser/index.js:223-248`:

1. Inlining a `tailRec` helper (`scanSpaces`) into an expression position (`skipBlankAndCommentLines`) wraps the loop in an immediately-invoked arrow function `(() => { ... })()` on every call.
2. Pure immutable `ParserState` updates allocate a fresh 9-property JS object literal on every `advance` / `advanceBy`.

---

## 4. Artifact Size Comparison (Main CLI Build)

| Backend | Output Artifact | Size | Notes |
|---|---|---|---|
| `purs` JS (official) | `output/Data.Yaml.Parser/index.js` (single module) | 159 KB (3,635 lines) | Modular ESM output across `output/` |
| `purjs` | `build/purjs/Data.Yaml.Parser/index.js` (single module) | 182 KB | Unboxed `ST`/`tailRec`, modular ESM |
| `gopurs` | `build/gopurs/app` (native arm64 Mach-O) | 4.4 MB | Native Go binary |
| `purust` (`--release`) | `build/purust/app` (native arm64 Mach-O) | 3.5 MB | Release-optimized native Rust binary |
| `pypurs` | `build/pypurs/output/Main/main.bundle.py` | 1.2 MB (20,374 lines) | Single-file Python 3.12 bundle |
| `phpurs` | `build/phpurs/output/Main/main.bundle.php` | 3.8 MB (85,133 lines) | Single-file PHP 8.5 bundle (needs DCE) |
