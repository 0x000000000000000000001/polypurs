# Compiler & Backend Bottlenecks (`purs-toml`)

This report documents concrete compiler bugs, semantic divergences, codegen bloat, and runtime/optimization bottlenecks discovered empirically while compiling and testing the pure zero-FFI PureScript TOML v1.0.0 implementation (`purs-toml`, 2,483 LOC in `src/`) across six targets:

- Official `purs` 0.15.15 (JS reference oracle via `spago`)
- `purjs` 1.0.2 (embedded `mu` + PBO + JS)
- `gopurs` 1.8.0 (embedded `mu` + PBO + Go)
- `purust` 1.1.0 (embedded `mu` + PBO + Rust)
- `phpurs` 1.4.1 (embedded `mu` + PBO + PHP 8.5)
- `pypurs` 1.0.0 (embedded `mu` + PBO + Python 3.12)

Every issue below is backed by exact reproduction snippets and inspected generated code.

---

## 1. Correctness Bugs & Semantic Divergences

### 1.1 `mu` Frontend: Backtick Infix Operator Precedence Diverges from Official `purs` 0.15.15

**Affected compilers:** All `mu`-based backends (`purjs`, `gopurs`, `purust`, `phpurs`, `pypurs`).

**Observed symptom:** Running `toml-test` encoder tests on `purjs` failed 4 tests (`valid/array/mixed-string-table`, `valid/inline-table/end-in-bool`, `valid/key/special-chars`, `valid/string/escapes`), corrupting JSON `\uXXXX` escapes (e.g., `\u003C` decoded as `U+3000` instead of `<`, `\u003E` decoded as `U+C000` instead of `>`).

**Root cause:** In `purescript-integers` (`Data.Int.Bits`), `(.|.)`, `(.&.)`, and `(.^.)` are declared `infixl 10`, while `shl`, `shr`, and `zshr` have no symbolic operator alias and are commonly written in backtick infix form. Official `purs` 0.15.15 binds backtick infix tighter than `infixl 10`, whereas `mu` assigns backtick infix lower precedence (appears to use Haskell's `infixl 9`), reparsing `a \`shl\` 4 .|. b` as `a \`shl\` (4 .|. b)`.

**Minimal reproduction:**

```purescript
module Main where

foreign import f :: Int -> Int -> Int
foreign import g :: Int -> Int -> Int
infixl 10 g as .|.

test :: Int -> Int -> Int
test a b = a `f` 4 .|. b
```

- **Official `purs` 0.15.15** emits:
  ```js
  return $foreign.g($foreign.f(a)(4))(b); // (a `f` 4) .|. b
  ```
- **`mu` (`purjs` / `gopurs` / `purust` / `phpurs` / `pypurs`)** emits:
  ```js
  return $foreign.f(a)($foreign.g(4)(b)); // a `f` (4 .|. b)
  ```

**Workaround status:** Explicitly parenthesized in `src/Toml/Json.purs` (`parseHex4`) with a comment pointing here so all backends agree, while keeping the bug documented here.

---

### 1.2 `phpurs`: `Ord String` Uses PHP `<` / `>` (Numeric String Coercion Bug)

**Affected compiler:** `phpurs` 1.4.1 (both `phpurs-prelude/src/Data/Ord.php` and `phpurs` native-ord codegen for `Data.Map`).

**Observed symptom:** `phpurs` fails `valid/key/numeric-08.toml` in both decoder and encoder suites:

```toml
1  = 'one'
01 = 'zero one'
```

Decoder reports: `TOML error at line 2, col 1: Duplicate key '01'`.

**Root cause:** In PHP, the relational operators `<` and `>` compare two numeric strings *numerically* rather than lexicographically:

- `"01" < "1"` evaluates to `false` (`1 < 1`)
- `"01" > "1"` evaluates to `false` (`1 > 1`)
- `"01" === "1"` evaluates to `false`

Both generated `phpurs` code and the FFI library violate `Ord String` laws:

1. **In generated `phpurs` code** (`build/phpurs/output/Main/main.bundle.php`, lifted `Map.lookup` for `String` keys):
   ```php
   if (($_fv0_22 < $__local_var_17_1)) {
     $_dollar_case_arg_0_14 = ($_dollar_case_arg_0_14)->{'value4'};
     goto tco_loop_Toml_Parser___phpurs_lift_0_4_go;
   }
   if (($_fv0_22 > $__local_var_17_1)) {
     $_dollar_case_arg_0_14 = ($_dollar_case_arg_0_14)->{'value5'};
     goto tco_loop_Toml_Parser___phpurs_lift_0_4_go;
   }
   return new \Data\Maybe\Data_Maybe_Just(($_dollar_case_arg_0_14)->{'value3'});
   ```
   When looking up `"01"` in a `Data.Map` containing `"1"`, both `<` and `>` are `false`, so `Map.lookup` falls through and falsely returns `Just "one"` as if `"01" == "1"`.

2. **In `phpurs-prelude/src/Data/Ord.php` (lines 45 and 48):**
   ```php
   return $x < $y ? $lt : ($x === $y ? $eq : $gt);
   ```
   Here `compare "01" "1"` returns `GT` AND `compare "1" "01"` also returns `GT`, breaking `Ord` anti-symmetry for any pair of distinct strings representing equal numbers (e.g., `"01"` vs `"1"`, `"00"` vs `"0"`, `"+1"` vs `"1"`, `"1e2"` vs `"100"`).

**Minimal reproduction:**

```purescript
module Repro where
import Prelude
import Data.Map as Map
-- Expected: 2; phpurs returns 1 (or lookup "01" returns Just "one")
bug :: Int
bug = Map.size (Map.insert "01" "zero one" (Map.singleton "1" "one"))
```

**Recommended compiler fix:** Emit `\strcmp($a, $b) < 0` / `\strcmp($a, $b) > 0` (or `\strcmp($a, $b)`) everywhere `phpurs` lowers `Ord String` (including `Data_Map_Internal_*__phpurs_ord_native` and `phpurs-prelude/src/Data/Ord.php`). Note: we intentionally did NOT work around this in `purs-toml` so the compiler defect remains visible in `./test-backends.sh`.

---

### 1.3 `phpurs`: `showNumberImpl` Truncates IEEE-754 Floats to 14 Digits Under Default PHP `precision=14`

**Affected compiler:** `phpurs` 1.4.1 (`phpurs-prelude/src/Data/Show.php`, line 25).

**Observed symptom:** Under default PHP CLI settings (`precision=14`), `phpurs` fails 3 valid decoder tests and 3 encoder tests:

- `valid/float/long.toml`: `3.141592653589793` formats as `"3.1415926535898"`
- `valid/float/max-int.toml`: `9007199254740991.0` formats as `"9.007199254741E+15"`
- `valid/spec-1.0.0/float-1.toml`: `224617.445991228` formats as `"224617.44599123"`

**Root cause:** `phpurs-prelude/src/Data/Show.php:25` uses `(string) $n`, which obeys `php.ini`'s legacy default `precision = 14` (truncating the last 2 to 3 significant decimal digits of float64). Passing `php -d precision=-1` immediately fixes all 6 failures (bringing `phpurs` from 917/925 to 923/925) because `precision = -1` activates PHP's exact round-trip dtoa serializer. Also note uppercase `E` in scientific notation (`5.0E+22` vs JS/Go/Rust/Python `5e+22`).

**Recommended stdlib fix:** Use `\json_encode($n)` (when `serialize_precision = -1`, PHP's default since PHP 7.1) or explicitly format via exact shortest round-trip dtoa in `showNumberImpl`, independent of `ini_get('precision')`.

---

### 1.4 `phpurs`: Float Literal Printer Drops Negative Sign on `-0.0`

**Affected compiler:** `phpurs` 1.4.1 (`phpurs/src/Phpurs/Printer/Expr.purs`, lines 211-216).

**Observed symptom:** In `Test.Main`, `Toml.formatTomlFloat (-0.0) == "-0.0"` passes on `purs` JS, `purjs`, `gopurs`, `purust`, and `pypurs`, but fails on `phpurs` (even with `php -d precision=-1`) with:

```
FAIL float/formatTomlFloat-exact-strings: formatTomlFloat mismatch: -0.0=0.0, -pi=-3.141592653589793
```

Meanwhile, `float/encode-preserves-neg-zero-and-full-precision` (which constructs `-0.0` at runtime via `Number.fromString "-0.0"`) passes on `phpurs` with `-d precision=-1`, proving PHP's runtime `atan2(-0.0, -1.0)` preserves negative zero while the compile-time literal does not.

**Root cause:** Inspecting `build/phpurs/output-test/Test.Main/main.bundle.php` reveals that `phpurs` emitted `0.0` instead of `-0.0`:

```php
\Toml\Value\majToml_majValue_formatmajTomlmajFloat__phpurs_exact(0.0) === "-0.0"
```

In `phpurs/src/Phpurs/Printer/Expr.purs:211-216`:

```purescript
printNumber :: Number -> String
printNumber n = case show n of
  "Infinity" -> "\\INF"
  "-Infinity" -> "-\\INF"
  "NaN" -> "\\NAN"
  s -> s
```

Because PureScript's `show (-0.0)` returns `"0.0"`, `printNumber` loses the IEEE-754 negative zero sign bit for every `-0.0` literal in PureScript source code.

**Recommended compiler fix:** Check for negative zero (`n == 0.0 && atan2 n (-1.0) < 0.0` or `1.0 / n < 0.0`) in `printNumber` and emit `"-0.0"`.

---

### 1.5 `mu` / `purjs`: Incremental `.mu-cache` Does Not Invalidate Between `--spago` and `--spago-test`

**Affected compilers:** `purjs` 1.0.2 (and embedded `mu` cache when alternating `--spago` without `--spago-test` and `--spago --spago-test` in the same workspace).

**Observed symptom:** Running `purjs --spago --main Main --output build/purjs` followed by `purjs --spago --spago-test --main Test.Main --output build/purjs-test` reuses `.mu-cache` (`mu: 0 compiled, 300 cached`) and fails with:

```
[purjs] error: Module not found: Test.Main
```

Passing `--force` (or consistently passing `--spago --spago-test` on every invocation) immediately resolves the failure and discovers `Test.Main`.

**Recommended compiler fix:** Include the `--spago-test` flag (and resolved source-glob set) in the `.mu-cache` manifest invalidation key.

---

### 1.6 `phpurs`: Missing `control` FFI Warning (`Control.Extend`) & Shared `output/` Cleanup

**Observed warning on every `phpurs` build:**

```
[phpurs] warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.
  Hint: add its PHP port (e.g. phpurs-control) under workspace.extraPackages in spago.yaml.
```

Unlike `pypurs` (which provides `pypurs-control`), there is no `phpurs-control` package in the `phpurs` package directory. Our code does not call `Control.Extend`'s FFI at runtime so it does not crash, but any user relying on `Control.Extend.arrayExtend` on `phpurs` will hit a missing FFI error. Also note that `phpurs --bundle-only` cleans its `--output` directory on each run, so building multiple entry points (`Main` and `Test.Main`) requires distinct `--output` paths (e.g. `output` vs `output-test`).

---

## 2. Tail-Call Optimization & Stack-Safety Bottlenecks

### 2.1 Zero-Argument Recursive `ST` Loops Fail TCO Across ALL 5 Custom Backends

**Affected compilers:** `purjs`, `gopurs`, `purust`, `phpurs`, `pypurs` (as well as official `purs` JS).

**Empirical observation:** An initial implementation of `Toml.Utf8.decodeUtf8` wrote a local zero-argument recursive `ST r Unit` loop (`let loop = do ... loop`). On a 19 KB TOML document:

- `purs` JS crashed with `RangeError: Maximum call stack size exceeded`
- `purjs` crashed with `RangeError: Maximum call stack size exceeded` (`const loop = () => { ... return loop(); };`)
- `phpurs` crashed at stack frame `#33686`
- `pypurs` crashed at ~1 KB with `RecursionError: maximum recursion depth exceeded` (`return (loop_lazy())()`)
- `gopurs` emitted `// FALLBACK TCO: isLoop=false len=1` with a boxed indirect closure call `r_.Apply((*loop_5_6_0_cell), r_.Value{})` on every byte (only survived 19 KB because Go grows goroutine stacks dynamically)
- `purust` allocated a self-referential heap `Thunk` and recursed on the native thread stack (would overflow on multi-MB TOML files)

Interestingly, in the exact same module (`Toml.Utf8.stringToCodePoints`), a **1-argument** recursive `ST` function (`go :: Int -> ST r Unit`) *was* lowered to a native `while (true)` loop by `purjs` and a lifted loop by `gopurs`, whereas the 0-argument `ST` recursion (`loop :: ST r Unit`) bypassed TCO in every backend.

**Minimal reproduction:**

```purescript
loopST :: Int -> Int
loopST n = ST.run do
  r <- STRef.new 0
  let
    loop = do
      i <- STRef.read r
      if i >= n then pure unit
      else do
        void $ STRef.write (i + 1) r
        loop
  loop
  STRef.read r
```

**Resolution in `purs-toml`:** Rewriting all linear `ST` loops (`decodeUtf8`, `stringToCodePoints`, `parseBasicString`, `parseMultilineBasicString`, `parseMultilineLiteralString`, `parseJsonStr`) to use `Control.Monad.ST.while` immediately produced native `while` / `for` loops across all 6 backends, allowing all 6 backends to round-trip the 37.7 KB `bench-large.toml` fixture in O(1) stack space.

**Recommended compiler improvement:** Teach the PBO / backend TCO pass to recognize 0-argument `ST` / `Effect` self-recursion (`fn() -> fn()` under `Effect`/`ST` uncurrying) just as it recognizes 1+-argument self-recursion.

---

## 3. Codegen Bloat & Optimization Bottlenecks

### 3.1 PBO Exponential Branch Duplication in Chained `Maybe` Binds (`parseHex4`)

**Affected compilers:** `purjs` (most severe), `gopurs`, `phpurs`, `pypurs`, and `purust --dev`.

**Source function** (`src/Toml/Json.purs`, 6 lines):

```purescript
parseHex4 :: Array Int -> Int -> Maybe Int
parseHex4 cps i = do
  d0 <- hexVal =<< Array.index cps i
  d1 <- hexVal =<< Array.index cps (i + 1)
  d2 <- hexVal =<< Array.index cps (i + 2)
  d3 <- hexVal =<< Array.index cps (i + 3)
  Just ((((((d0 `shl` 4) .|. d1) `shl` 4) .|. d2) `shl` 4) .|. d3)
```

where `hexVal` has 3 `Just` branches (`0..9`, `A..F`, `a..f`) and 1 `Nothing` branch.

**Measured codegen expansion:**

| Target | `Toml.Json` total lines | `parseHex4` lines | Cause |
|---|---:|---:|---|
| PureScript source (`src/Toml/Json.purs`) | 437 | 6 | 4 sequential `Maybe` binds |
| Official `purs` JS | 904 | 18 | No inlining |
| `purjs` | **1,661** | **600** | Case-of-case inlining duplicates the continuation $3^4 = 81$ times |
| `gopurs` | (packed) | **310** | Same PBO continuation duplication |
| `purust --dev` | 1,938 | **291** | Same PBO continuation duplication |
| `purust --release` | 3,764 | **110** | Unboxes intermediate `Option<i64>` locally, avoiding exponential blowup |

**Recommended optimizer improvement:** Cap continuation duplication in PBO's case-of-case / `Maybe`-bind inliner when the scrutinee has multiple `Just` arms (emit a join-point `let` / local `Option` variable instead of replicating the tail $k^n$ times).

---

### 3.2 `gopurs`: `STArray r Int` Boxes Elements Inside `ST.while` Scalar Replacement

**Affected compiler:** `gopurs` 1.8.0.

**Observed generated Go** (`build/gopurs/output/purescript/.../0_gopurs_package.go`, `Call_Toml_Utf8_decodeUtf8`):

```go
func Call_Toml_Utf8_decodeUtf8(bytes_0 []int64) struct{V0 string; V1 r_.Value; V2 bool} {
  __st_value0 := int64(int64(len(bytes_0)))
  __st_array1 := []r_.Value{} // <-- boxed []r_.Value instead of []int64!
  __st_ref3 := int64(int64(0))
  __st_ref4 := (__st_value0) == (int64(0))
  for {
    ...
  }
}
```

Before switching `decodeUtf8` to `ST.while`, `gopurs` used its specialized `r_.STArrayPushInt(out_2_1, b0)` fast path. Once `ST.while` triggered `gopurs`'s local `ST` scalar-replacement pass, `STRef r Int` (`__st_ref3`) and `STRef r Boolean` (`__st_ref4`) were unboxed to native Go `int64` and `bool`, but `STArray r Int` (`__st_array1`) fell back to boxed `[]r_.Value{}` instead of `[]int64{}`, boxing every UTF-8 code point in `decodeUtf8`, `parseBasicString`, `parseMultilineBasicString`, and `parseMultilineLiteralString`.

---

### 3.3 `purust --release`: `STRef r Boolean` Stays Boxed in `ST.while`, and `stringToCodePoints` Boxes `STArray r Int`

**Affected compiler:** `purust` 1.1.0 (`--release` profile).

**Observed generated Rust** (`build/purust/output/purust_output/Purs_Toml_Utf8/src/lib.rs`):

1. **`STRef r Boolean` not scalar-unboxed:** In `Toml_Utf8_decodeUtf8__unboxed` (lines 117-125):
   ```rust
   let mut __purust_lref_purs_local_4: i64 = 0;                         // Int STRef: unboxed!
   let mut __purust_lref_purs_local_5: crate::UnknownType = crate::mk_bool((purs_local_1.clone() == 0)); // Bool STRef: boxed!
   while ({
       let mut purs_local_6 = __purust_lref_purs_local_5.clone();
       crate::mk_bool(!((purs_local_6).into_bool()))
   }).unwrap_bool() {
   ```
   `idxRef :: STRef r Int` is unboxed to `i64`, while `doneRef :: STRef r Boolean` stays `crate::UnknownType` with `.clone()`, `mk_bool`, `into_bool()`, and `unwrap_bool()` on every loop check.

2. **Inconsistent `STArray r Int` unboxing:** In the same file, `decodeUtf8__unboxed` unboxes `out :: STArray r Int` to `purust_core::TlsScratchVec<i32>`, whereas `stringToCodePoints__unboxed` (line 444) emits `std::vec::Vec<crate::UnknownType>` even though every pushed value is an `Int` (`fromEnum cp`).

3. **False-positive `--threaded` auto-detection:** Compiling `Main` prints:
   ```
   [purust] auto-enabled --threaded (Node.Stream detected)
   ```
   `Main` is strictly single-threaded synchronous CLI code (`Node.FS.Sync.readFile` + `Node.Buffer.toArray` + `Node.Process.argv`). Because `Node.FS.Sync` transitively pulls in `Node.FS` / `Node.Stream`, `purust` forces `Arc` atomic refcounting instead of single-threaded `Rc` throughout the entire TOML parser.

4. **Wrapper duplication in `--release`:** `Purs_Toml_Parser/src/lib.rs` grows from 4,303 lines (`--dev`) to 7,034 lines (`--release`) due to emitting `__unboxed`, `__xunboxed`, `__vborrow`, and boxed entry wrappers for internal functions, contributing to an 84s release `cargo build` (with `CARGO_BUILD_JOBS=2`), though the final binary strips down cleanly to **2.6 MB** (smaller than Go's `go-toml-ref` at 3.2 MB).

---

### 3.4 `pypurs`: Boxed `STRef` Objects and Per-Step Int32 Wrapping Masks

**Affected compiler:** `pypurs` 1.0.0.

**Observed generated Python** (`build/pypurs/output/Main/main.bundle.py`, `Toml__Utf8.decodeUtf8`):

1. **Heap `_rt.Ref` wrappers inside `ST.while`:** Unlike `purjs` (which scalar-replaces `STRef` to JS `let` variables) and `gopurs` (which unboxes to Go locals), `pypurs` keeps `errRef`, `idxRef`, `doneRef` as heap `_rt.Ref(...)` objects with `.value` attribute lookups and stores on every loop iteration.
2. **Redundant int32 wrap masks on bounded indices:** For `i + 2`, `i + 3`, `i + 4` inside UTF-8 decoding (when `i < len(bytes)`), `pypurs` emits `((((i + 2) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)` on every multi-byte character.

---

### 3.5 Module-Level (Not Function-Level) Reachability Pruning Causes Large Bundles in `phpurs` and `pypurs`

Because `Node.FS.Sync` and `Node.Process` transitively import `Node.Stream`, `Foreign.Object`, `Data.DateTime`, `Data.JSDate`, and `Control.Monad.Except.Trans`, module-level reachability retains 168 to 169 modules:

| Backend | Artifact | Size | Notes |
|---|---|---:|---|
| `purust` (`--release`) | `build/purust/app-release` | 2.6 MB | Native Mach-O arm64 (LLVM dead-strips unused symbols) |
| `go-toml/v2` (Go ref) | `build/go-toml-ref/go-toml-ref` | 3.2 MB | Upstream Go reference binary |
| `gopurs` | `build/gopurs/app` | 3.8 MB | Native Mach-O arm64 (Go linker dead-strips unused funcs) |
| `purust` (`--dev`) | `build/purust/app` | 5.6 MB | Debug Mach-O arm64 |
| `pypurs` | `build/pypurs/output/Main/main.bundle.py` | 1.2 MB (20,756 LOC) | Includes unused `Node.Stream` (32 KB), `Data.Date` (37 KB), `Data.DateTime` (25 KB), `Foreign.Object` (21 KB) |
| `phpurs` | `build/phpurs/output/Main/main.bundle.php` | 4.0 MB (87,595 LOC) | Includes unused `Data.List.Types` (212 KB), `Node.Stream` (76 KB), `Foreign.Object` (74 KB), `Control.Monad.Except.Trans` (73 KB) |
| `purs` JS (project only) | `output/{Toml*,Main}/index.js` | 244 KB | Modular ESM |
| `purjs` (project only) | `build/purjs/{Toml*,Main}/index.js` | 227 KB | Modular ESM |

Declaration-level tree-shaking across module boundaries in `phpurs` and `pypurs` (and in `purust`'s `--threaded` detector) would dramatically reduce both bundle size and compile/startup time for CLI programs using `Node.FS.Sync`.
