# Compiler Bottlenecks & Backend Gaps Report (`purs-json`)

Empirical findings collected while building, testing (318/318 JSONTestSuite + 22 `test_transform` + 3 real-world corpora totaling 4.6 MB + 500-case differential fuzzing), and cross-compiling a zero-FFI RFC 8259 JSON parser, simdjson-style structural tape indexer, and canonical serializer across all 6 installed PureScript backends.

## Toolchain Versions Tested

- Official `purs`: `0.15.15` (`spago 1.0.3`, Node.js `v24.8.0`)
- `purjs`: `1.0.2`
- `gopurs`: `1.8.0` (Go `1.27.0` darwin/arm64)
- `purust`: `1.1.0` (Cargo / rustc `1.96.0`)
- `phpurs`: `1.4.1` (PHP `8.5.4` CLI)
- `pypurs`: `1.0.0` (Python `3.13`)

---

## 1. [SOUNDNESS BUG] Short-Circuit `&&` / `||` Violation via `Let`-Hoisting (`gopurs`, `phpurs`, `pypurs`)

**Severity:** Critical (runtime crash / out-of-bounds read on valid PureScript code).
**Affected backends:** `gopurs`, `phpurs`, `pypurs` (silently masked in JS because `arr[len]` yields `undefined`; unaffected in `purust` because Rust supports block expressions `{ let ...; ... }`).

### Minimal PureScript Reproduction

```purescript
isDigit :: Int -> Boolean
isDigit b = b >= 0x30 && b <= 0x39

checkLeadingZero :: Array Int -> Int -> Int -> Boolean
checkLeadingZero bytes len p1 =
  p1 < len && isDigit (unsafePartial (Array.unsafeIndex bytes p1))
```

When `bytes = [0x30]` (`len = 1`, `p1 = 1`), PureScript short-circuit semantics guarantee that `Array.unsafeIndex bytes 1` is NEVER evaluated because `p1 < len` is `false`.

### Actual Generated Code Observed

Because `isDigit` uses its parameter `b` twice, PBO inlines `isDigit (unsafeByteAt bytes p1)` into a `Let` inside the right-hand operand of `OpBooleanAnd`. Statement-flattening in `gopurs`, `phpurs`, and `pypurs` then hoists that `Let` **above** the `if` guard, breaking short-circuit evaluation:

- **Go (`gopurs`, `0_gopurs_package.go:2001`):**
  ```go
  p1_6_0 := r_.IntAdd(cold_arg_4, int64(1))
  _ = p1_6_0
  {
      __local_var_7_1 := Call_Json_Utf8_unsafeByteAt(cold_arg_0, p1_6_0) // PANIC: index out of range [1] with length 1!
      if ((p1_6_0) < (cold_arg_2)) && (((__local_var_7_1) >= (int64(48))) && ((__local_var_7_1) <= (int64(57)))) {
  ```
- **PHP (`phpurs`, `main.bundle.php:60144`):**
  ```php
  $p1_6_5 = ($p0_4_1 + 1);
  $__local_var_7_6 = \Json\Utf8\majJson_majUtf8_unsafemajBytemajAt__phpurs_exact($bytes_0, $p1_6_5); // Fatal TypeError: null returned!
  if ((($p1_6_5 < $len_1) && (($__local_var_7_6 >= 48) && ($__local_var_7_6 <= 57)))) {
  ```
- **Python (`pypurs`, `main.bundle.py:11239`):**
  ```python
  p1 = ((((p0 + 1) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)
  _v0 = m_Json__Utf8.unsafeByteAt_u(bytes_ps, p1) # IndexError: list index out of range!
  if ((p1 < len_ps) and ((_v0 >= 48) and (_v0 <= 57))):
  ```
- **Rust (`purust`, `Purs_Json_Number/src/lib.rs:570`, CORRECT):**
  ```rust
  if ((purs_local_6.clone() < purs_local_1.clone()) && {
      let mut purs_local_7 = Json_Utf8_unsafeByteAt(purs_local_0.clone(), purs_local_6.clone());
      ((purs_local_7.clone() >= 48) && (purs_local_7 <= 57))
  })
  ```

### Recommendation

In `gopurs`, `phpurs`, and `pypurs` statement lowering (or centrally in PBO): whenever the RHS of `OpBooleanAnd` or `OpBooleanOr` requires statement flattening (contains a `Let`, `Case`, or block), lower `a && b` into `var tmp bool; if a { <flatten b>; tmp = b_val }` instead of hoisting RHS bindings above the short-circuit branch.

Note: a second instance of this exact bug also surfaced in `gopurs --release` on `nextEsc + 6 <= len && unsafeByteAt bytes nextEsc == 0x5C && unsafeByteAt bytes (nextEsc + 1) == 0x75` inside `Json.BytesParser.decodeStringBytesSlow`, where `gopurs` hoisted both `bytes[nextEsc]` and `bytes[nextEsc + 1]` above the `nextEsc + 6 <= len` guard (panicking on `"\"\\uD800\""` with `index out of range [8] with length 8`). Converting all bounds-checked `&&` guards with `unsafeByteAt`/`unsafeCpAt`/`cuAt` to nested `if` expressions works around the compiler bug cleanly across all backends.

---

## 2. [CORRECTNESS BUG] IEEE-754 Negative Zero Literal `-0.0` Emitted as `0.0` (`phpurs`)

**Severity:** High (silent IEEE-754 sign-bit corruption).
**Affected backend:** `phpurs`.

### Reproduction

```purescript
isNegZero :: Number -> Boolean
isNegZero n = n == 0.0 && Number.atan2 n (-1.0) < 0.0

test :: Boolean
test = isNegZero (-0.0) -- Expected: true; phpurs evaluates to: false
```

### Actual Generated PHP (`main.bundle.php:78788-78794`)

```php
\phpurs_execute_effect(($checkParseOk_4_6)("neg zero int", "-0", new \Json\Types\Json_Types_JNumber(0.0)));
\phpurs_execute_effect(($check_3_3)("isNegZero(-0.0) is true", \Json\Types\majJson_majTypes_ismajNegmajZero__phpurs_exact(0.0)));
```

PHP 8.5 itself faithfully preserves `-0.0` (`php -r 'echo atan2(-0.0, -1.0);'` prints `-3.1415926535898`). However, `phpurs` formats literal `-0.0` without checking `f64::is_sign_negative()`, emitting `0.0`. This causes `y_number_minus_zero.json` and `y_number_negative_zero.json` to serialize as `[0.0]` instead of `[-0.0]` and fails 3 negative-zero assertions in `selftest`.

### Recommendation

When emitting float literals in `phpurs`, preserve `-0.0` explicitly via `if v == 0.0 && v.is_sign_negative() { "-0.0" }`.

---

## 2b. [MISCOMPILATION BUG] Identical-Branch Elimination Collapses `if neg then -0.0 else 0.0` into `-0.0` (`pypurs --release`)

**Severity:** Critical (silent IEEE-754 sign-bit corruption in `--release` only; `--dev` passes 258/258).
**Affected backend:** `pypurs 1.0.0 --release`.

### Minimal PureScript Reproduction

```purescript
signedZero :: Boolean -> Number
signedZero neg = if neg then -0.0 else 0.0
-- Expected: signedZero false == +0.0 (isNegZero == false)
-- pypurs --dev:     +0.0 (PASS)
-- pypurs --release: -0.0 (FAIL)
```

### Actual Generated Python (`build/ws-pypurs/output-rel/Main/main.bundle.py:13737-13749`)

```python
def finishFloatBytes_u(bytes_ps, start, end, neg, mant, sigDigits, hasNonZero, firstMag, sigFracLen, expVal):
    if (not hasNonZero):
        return (0, (4, (-0.0)), end)  # Collapsed `if neg then -0.0 else 0.0` into unconditional -0.0!
    ...
    if (sciExp < (-325)):
        return (0, (4, (-0.0)), end)  # Same miscompilation on underflow!
```

### Root Cause & Recommendation

The identical-branch folding pass compares floating-point literals with IEEE-754 `==` (`-0.0_f64 == 0.0_f64` evaluates to `true`), erroneously concluding that both arms of `if neg then -0.0 else 0.0` are equivalent and replacing the entire branch with the `then` arm (`-0.0`). This breaks `0.0`, `123e-10000000`, and `0e999999999` (12 of 441 selftest assertions fail under `pypurs --release`, while `pypurs --dev` passes 441/441 with bit-exact parity).

Fix: compare floating-point AST/IR constants by `f64::to_bits()` (structural bit equality) in all CSE, constant-folding, and identical-branch elimination passes so `+0.0` (`0x0000_0000_0000_0000`) and `-0.0` (`0x8000_0000_0000_0000`) are never conflated.

---

## 2c. [MISCOMPILATION BUG] `STRef.modify` Intrinsic Returns `_rt.UNIT` Instead of Updated Value (`pypurs`)

**Severity:** Critical (runtime `TypeError` whenever the return value of `STRef.modify :: (a -> a) -> STRef r a -> ST r a` is bound and used).
**Affected backend:** `pypurs 1.0.0` (both `--dev` and `--release`).

### Minimal PureScript Reproduction

```purescript
incAndCheck :: forall r. STRef r Int -> STRef r Int -> ST r Unit
incAndCheck curRef maxRef = do
  d <- STRef.modify (_ + 1) curRef
  md <- STRef.read maxRef
  when (d > md) (void (STRef.write d maxRef))
```

### Actual Generated Python (`build/ws-pypurs/output/Main/main.bundle.py:14301-14307`)

```python
_1 = (curDepthRef).value
(curDepthRef).value = ((((_1 + 1) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)
d = _rt.UNIT                  # BUG: should be d = (curDepthRef).value!
md = (maxDepthRef).value
if (d > md):                  # TypeError: '>' not supported between instances of '_UnitType' and 'int'
```

### Root Cause & Recommendation

While `pypurs-st`'s FFI `modifyImpl` correctly returns `t["value"]`, `pypurs`'s inlined `STRef.modify` intrinsic assigns `_rt.UNIT` to the result binding instead of the updated `(ref).value`. Fix: bind the computed new value `(ref).value` (not `_rt.UNIT`) as the result of the lowered `STRef.modify` (and `STRef.write`, which also returns `a` in PureScript's `st` library!).

---

## 3. [CORRECTNESS BUG] `phpurs-prelude` `showNumberImpl` Truncates IEEE-754 Floats to 14 Digits

**Severity:** High (breaks lossless JSON float roundtrip on default PHP settings).
**Affected package:** `phpurs-prelude/src/Data/Show.php`.

### Observed Behavior

`phpurs-prelude` implements `showNumberImpl(float $n)` using `(string) $n`, which respects PHP's default INI setting `precision = 14`:

- `show 0.30000000000000004` returns `"0.3"` under default `php` (losing the last ULP and failing `parse(stringify(v)) == v`), whereas JS, `purjs`, `gopurs`, `purust`, and `pypurs` return `"0.30000000000000004"`.
- `show 1e-6` returns `"1.0E-6"` and `show 1e20` returns `"1.0E+20"` (uppercase `E` and `[-4, 16]` fixed/exp cutoff vs JS `[-6, 20]` `"0.000001"` / `"100000000000000000000.0"`). `Json.Number.normalizeShowFloat` now normalizes scientific notation with exponent in `[-6, 20]` into ES/V8 fixed-point form so `phpurs` with `-d precision=-1` achieves exact float formatting parity on all finite non-`-0.0` values (`438/441` selftest, all 3 remaining failures solely from Section 2's literal `-0.0` bug).
- Passing `php -d precision=-1` activates PHP's shortest-roundtrip formatter, restoring exact parity on all 223,236 floats in `canada.json` (except literal `-0.0`, see Section 2).

### Recommendation

Implement `showNumberImpl` in `phpurs-prelude` using shortest-roundtrip serialization (e.g., `json_encode($n)` or explicit `serialize_precision=-1` formatting with JS exponent rules, matching `gopurs-prelude` and `pypurs-prelude`).

---

## 4. [CORRECTNESS BUG] `gopurs-numbers` `fromString` Rejects Subnormal Underflow to `0.0`

**Severity:** High (causes valid RFC 8259 inputs such as `123e-10000000` and `1e-324` to fail parsing).
**Affected package:** `gopurs-numbers/src/Data/Number.go:53-61`.

### Root Cause

```go
val, err := strconv.ParseFloat(str, 64)
if err != nil || !isFinite(val) {
    return nothing
}
```

In Go, `strconv.ParseFloat("1e-400", 64)` and `strconv.ParseFloat("1e-324", 64)` return `(0.0, strconv.ErrRange)` when a finite non-zero decimal underflows to `0.0`. Because `FromStringImpl` rejects any `err != nil`, `Data.Number.fromString "1e-400"` returns `Nothing` in `gopurs`, whereas JS, `purust`, `phpurs`, and `pypurs` all return `Just 0.0`.

### Recommendation

In `gopurs-numbers/src/Data/Number.go`, accept `errors.Is(err, strconv.ErrRange) && val == 0` (preserving `-0.0` when the input starts with `'-'`).

---

## 5. [BUNDLER BUG] `purjs --bundle-only` Fails on Aliased Re-Export in `Node.FS.Sync.js`

**Severity:** Medium (blocks single-file bundling whenever `node-fs` is imported).
**Affected backend:** `purjs 1.0.2`.

### Reproduction

```bash
purjs --main Main --bundle-only
node output/Main/main.bundle.mjs
# SyntaxError: Unexpected identifier 'as'
#   at accessSync as accessImpl,
```

`node-fs-9.2.0/src/Node/FS/Sync.js` uses `export { accessSync as accessImpl, ... } from "node:fs";`. `purjs --bundle-only` strips the outer `export` wrapper imperfectly, leaving bare `accessSync as accessImpl` inside the bundled module. Compiling without `--bundle-only` (modular ESM output `main.mjs`) works cleanly with zero errors.

---

## 6. [O(N^2) / BOXING BOTTLENECK] `purust-node-buffer` `toArray` Defeats `purust` Unboxed `&[i32]` Fast Path

**Severity:** High (CPU + 6x memory overhead on all byte-oriented parsers in `purust`).
**Affected package:** `purust-node-buffer/src/Node/Buffer/Immutable.rs:188-196`.

### Empirical Code Inspection

`purust --release` emits an aggressively specialized `&[i32]` fast path for tight byte-scanning loops (`Purs_Json_BytesParser/src/lib.rs:714-735`):

```rust
fn Json_BytesParser_skipWsBytes__vborrow(purs_local_0: &crate::UnknownType, mut purs_local_1: i64, mut purs_local_2: i64) -> i64 {
    if let std::option::Option::Some(__purust_isl_purs_local_0) = (purs_local_0).int32_array_slice_now() {
        // Hot unboxed &[i32] loop (no boxing, no refcounting)
        loop {
            break if (purs_local_2 >= purs_local_1) {
                (purs_local_2 as i64)
            } else {
                let mut purs_local_3 = (__purust_isl_purs_local_0[(purs_local_2) as usize] as i64);
                ...
            };
        }
    } else {
        purust_core::cold_call(|| {
            if let std::option::Option::Some(__purust_isl_purs_local_0) = (purs_local_0).int_array_slice_now() { ... }
            else { /* generic boxed Value::Array fallback */ }
        })
    }
}
```

However, `purust-node-buffer/src/Node/Buffer/Immutable.rs:188` constructs a **boxed** `Vec<Value>`:

```rust
pub fn Node_Buffer_Immutable_toArray(buffer: Rc<ImmutableBuffer>) -> crate::UnknownType {
    purust_core::mk_array(
        buffer.bytes().into_iter().map(|byte| crate::mk_int(byte as i64)).collect(),
    )
}
```

Because `toArray` returns `Value::Array(Vec<Value>)` instead of `crate::mk_int32_array(...)`, **100% of calls** to `skipWsBytes__vborrow`, `scanPlainAsciiEnd__vborrow`, `parseNumberBytes`, `decodeUtf8At`, and `adler32Bytes` miss BOTH `int32_array_slice_now()` and `int_array_slice_now()` and execute inside two nested `#[cold]` fallback closures. On `canada.json` (2.25 MB), this also allocates ~54 MB of boxed `Value`s instead of 9 MB of `i32`s.

### Recommendation

Change `Node_Buffer_Immutable_toArray` to return `purust_core::mk_int32_array(buffer.bytes().into_iter().map(|b| b as i32).collect())` (matching `Data_String_CodePoints__toCodePointArray`, which already returns `mk_int32_array`).

---

## 7. [O(N^2) BOTTLENECK] `gopurs` Loop-Invariant `BorrowIntArray` Hoisting & `--dev` `unsafePartial` Boxing

**Severity:** High (caused a **75x slowdown**, 12.77s vs 0.17s on 631 KB `twitter.json`, and >30s hang in `--dev`).
**Affected backend:** `gopurs 1.8.0`.

### 7a. Loop-Invariant `r.BorrowIntArray` Inside `for` Loops (`--release`)

In `Json.Parser.parseWith`, when `cps` was bound locally via `let cps = CodePoints.toCodePointArray rawStr`, `gopurs --release` typed `cps_2_0` as a boxed `r.Value` and emitted `r.BorrowIntArray(cps_2_0)` **at every call site inside the main token loop** (`0_gopurs_package.go:4546-5274`):

```go
cps_2_0 := r.Apply(g1d9169.Get_Data_String_CodePoints_toCodePointArray(), r.Str(rawStr_1))
...
for {
    ...
    pKey_22_213 := Call_Json_Parser_skipWsCodePoints(r.BorrowIntArray(cps_2_0), len_3_1, r.IntAdd(p_18_181, int64(1)))
}
```

When `cps_2_0` is not tagged `TypeIntArray`, `BorrowIntArray` falls back to `UnboxIntArray(cps_2_0)`, allocating and copying the entire 600K-element slice on every token (~30,000 copies = ~150 GB GC churn, 12.77s wall time). Passing `cps` as a function parameter (`parseCodePointsWith cfg rawStr (CodePoints.toCodePointArray rawStr)`) unboxes it once at the function boundary and dropped `twitter.json` total check time from **12.77s to 0.17s CPU (75x speedup)**.

### 7b. `--dev` `unsafePartial (Array.unsafeIndex arr idx)` Full-Array Boxing

Under `gopurs --dev`, `Call_Json_Utf8_unsafeByteAt(arr_0 []int64, idx_1 int64)` failed to erase `unsafePartial` and emitted:

```go
func Call_Json_Utf8_unsafeByteAt(arr_0 []int64, idx_1 int64) int64 {
    return r_.Apply(Get_Partial_Unsafe_unsafePartial(), r_.Func(func(_dollar_rdict_0_0_2 r_.Value) r_.Value {
        return g04508f.Call_Data_Array_unsafeIndex(_dollar_rdict_0_0_2, r_.ArrayValues(r_.IntArray(arr_0)), idx_1)
    })).IntVal
}
```

`r_.ArrayValues(r_.IntArray(arr_0))` copies and boxes all 631,515 elements into a fresh `[]r_.Value` on **every single byte read** (`O(N^2)`). Similarly, `purust --dev` allocated an `Arc::new(move |_| ...)` closure on every byte read. Under `--release`, both `gopurs` and `purust` eliminate `unsafePartial` cleanly into direct slice indexing.

### Recommendation

1. In `gopurs`, hoist `r.BorrowIntArray(x)` out of loops (LICM) and ensure `CodePoints._ToCodePointArray` preserves `TypeIntArray` through `Get_Data_String_CodePoints_toCodePointArray`.
2. Erase `Partial.Unsafe.unsafePartial` unconditionally even in `--dev` profile in both `gopurs` and `purust`, as it is a zero-cost type-level eraser with zero optimization risk.

---

## 8. [O(N^2) BOTTLENECK] `Data.String.CodeUnits.charAt` / `slice` on Non-ASCII Strings (`pypurs`, `purust`)

**Severity:** High (`O(N^2)` scan on Unicode corpora such as `twitter.json`).
**Affected packages:** `pypurs-strings/src/Data/String/CodeUnits.py`, `purust-strings/src/Data/String/CodeUnits.rs`.

### Empirical Code Inspection

- **`pypurs-strings` (`CodeUnits.py:53-57, 224-228`):**
  ```python
  def _charAt(just):
      ...
      if _is_bmp(s):
          return just(s[i]) if 0 <= i < len(s) else nothing
      units = _to_units(s)  # Re-encodes ENTIRE string to UTF-16-LE on EVERY call!
      return just(units[i]) if 0 <= i < len(units) else nothing
  ```
  If a 631 KB JSON string contains a single emoji (`> U+FFFF`), `_is_bmp(s)` is `False`, making every `CodeUnits.charAt` and `CodeUnits.slice` `O(N)` (total `O(N^2)`).

- **`purust-strings` (`CodeUnits.rs:25-33`) `Data_String_CodeUnits__charAt_fast` is `O(index)` EVEN ON PURE ASCII STRINGS:**
  ```rust
  pub fn Data_String_CodeUnits__charAt_fast(index: i64, s: &str) -> Option<char> {
      let bytes = s.as_bytes();
      if (index as u64) >= (bytes.len() as u64) { return None; }
      let idx = index as usize;
      if bytes[..=idx].is_ascii() {   // Scans 0..=idx on EVERY call!
          return Some(unsafe { *bytes.get_unchecked(idx) } as char);
      }
      s.chars().nth(idx)
  }
  ```
  On 2.25 MB pure-ASCII `canada.json` (223,236 floats, ~2.7M digit reads), calling `CodeUnits.charAt` inside `parseNumberString` caused `bytes[..=idx].is_ascii()` to rescan an average of 1.12 MB per digit (~3 trillion bytes scanned), taking **>63 seconds** in `purust --release`, whereas `BytesParser` (`Array Int`) parsed and serialized the exact same 2.25 MB file in **80 ms user / 117 ms wall (550x faster)**.

- **`purust` (`Purs_Json_Parser/src/lib.rs:2136-2192`):**
  ```rust
  pub fn Json_Parser_scanPlainCuEnd__sborrow<'__ps>(mut purs_local_0: &'__ps str, ...) -> i64 {
      if purs_local_0.is_ascii() {
          Json_Parser_scanPlainCuEnd__sborrow_ascii::<true>(...)
      } else {
          Json_Parser_scanPlainCuEnd__sborrow_ascii::<false>(...)
      }
  }
  ```
  Two issues appear on non-ASCII inputs (`twitter.json`):
  1. `purs_local_0.is_ascii()` scans from byte `0` to the first non-ASCII byte on **every call** to `scanPlainCuEnd__sborrow` unless lifted to the enclosing parser entry point.
  2. When `__PURUST_ASCII_0 == false`, `Data_String_CodeUnits__charAt_fast_ascii` executes `s.chars().nth(index)` (`O(index)` per character = `O(N^2)`).

Because of these bottlenecks, `Json.Parser.parse` decodes `CodePoints.toCodePointArray` once and scans numbers and strings directly from the pre-decoded code point array in guaranteed `O(N)` across all 6 backends (while retaining `Json.Parser.parseStringDirect` for direct `CodeUnits` benchmarking on ASCII / JS).

---

## 9. [CODEGEN / TCO GAPS] Byte & Char Scanning Loops Compared Across Rust, Go, and JS

Side-by-side inspection of `scanPlainAsciiEnd`, `skipWsBytes`, `parseBytesWith`, and `scanPlainCuEnd` in `--release` mode revealed four concrete codegen gaps:

1. **`gopurs --release` misses `STRef` scalar promotion in multi-ref `ST.while` loops (`parseBytesWith`):**
   - `purjs --release` promoted all 5 `STRef`s in `parseBytesWith` to unboxed JS `let` locals (`let posRef = $0; let phaseRef = 0; let depthRef = 0; const stack = [];`).
   - `purust --release` promoted all `STRef`s to stack `let mut __purust_lref_*: i64` and `STArray` to a stack-owned `Vec<PerceusPtr<ContainerFrame>>`.
   - `gopurs --release` left all 5 `STRef`s heap-allocated (`r.NewSTRef(...)`) and calls `r.ReadSTRef` / `r.WriteSTRef` with boxed `r.Int(...)` on every single token iteration.
2. **`purust --release` `while` condition clones boxed `Maybe` `STRef` every iteration (`Purs_Json_BytesParser/src/lib.rs:882-883`):**
   ```rust
   let mut purs_local_12 = __purust_lref_purs_local_8.clone();
   crate::mk_bool((!((purs_local_11 == 2)) && matches!((purs_local_12).unwrap_class::<Purs_Data_Maybe::Maybe>(), Purs_Data_Maybe::Maybe::Nothing)))
   ```
   Checking `e == Nothing` clones the `Arc`/`Rc` inside `errRef` and boxes/unboxes a `Value::Bool` (`crate::mk_bool(...).unwrap_bool()`) on every iteration instead of borrowing `&__purust_lref_purs_local_8` and emitting a raw `bool`.
3. **`purjs --dev` fails to apply self-TCO inside mutually recursive SCCs (`Json.Types.goArr`):**
   When `goArr` and `exactEq` shared a mutually recursive `LetRec`, `purjs --dev` emitted a recursive call `return goArr(i + 1 | 0)(len)(xs)(ys);` instead of a `while (true)` loop, causing V8 `RangeError: Maximum call stack size exceeded` on `canada.json`'s 10,000-element coordinate arrays (whereas official `purs` JS TCO'd `goArr`). Converting `exactEq` to an iterative `ST.while` stack eliminated all call-stack dependence across every backend.
4. **`purjs --release` `charAt(pos).charCodeAt(0)` and dead un-folded `Nothing -> -1` branches (`Json.Parser/index.js:799-821`):**
   ```js
   if (pos >= 0 && pos < str.length) {
     const c = str.charAt(pos).charCodeAt(0); // allocates 1-char string instead of str.charCodeAt(pos)
     ...
   }
   if (-1 === 34) { return pos; }             // dead branch not constant-folded after Maybe inlining
   if (-1 < 32 || (-1 === 92 || -1 >= 128)) { return -(pos + 2 | 0) | 0; }
   ```

---

## 10. [STDLIB / RUNTIME DIVERGENCES] `Node.Process.argv`, `phpurs` Memory Amplification, and Cache Notes

1. **`Node.Process.argv` slot offset mismatch:**
   - `purs` JS, `purjs`, `purust`, and `pypurs` return `argv` with a 2-slot prefix (`[runtime, script, arg1, ...]`, first CLI argument at index 2).
   - `gopurs` (`gopurs-node-process`) and `phpurs` (`phpurs-node-process`) return a 1-slot prefix (`[binary_or_script, arg1, ...]`, first CLI argument at index 1).
2. **`phpurs` boxed `HashTable` memory amplification:**
   - PHP stores `Array Int` as a boxed `HashTable` (~32-40 bytes/element vs 4 bytes/element for Rust `Vec<i32>`). Running 3-way verification (`BytesParser` + `Tape` + `Parser`) simultaneously on 1.7 MB `citm_catalog.json` exceeds PHP's default `memory_limit=128M` (`Allowed memory size of 134217728 bytes exhausted` in `utf8ToString`), succeeding cleanly with `php -d memory_limit=512M`.
3. **`gopurs` profile-switch incremental cache error:**
   - Switching a workspace from `gopurs --dev` to `gopurs --release` without `--force` failed during incremental preparation with `[gopurs] error: mu on-demand materialization failed: 1 error(s)`. Passing `--force` rebuilds cleanly.
4. **`purust` auto-enables `--threaded` whenever `Node.FS.Sync` is imported:**
   - `Node.FS.Sync` transitively pulls in `Node.Stream`, causing `purust` to print `[purust] auto-enabled --threaded (Node.Stream detected)` and switch Perceus reference counts from non-atomic `Rc` to atomic `Arc` across the entire program even when no threads or streams are used.
