# Compiler Bottlenecks & Backend Gaps (`purs-prettier`)

This report documents every compiler correctness bug, stdlib/runtime gap, and generated-code performance bottleneck observed empirically while compiling and verifying our zero-FFI PureScript 0.15 Prettier Doc IR + JSON + JS/TS formatter (`src/Prettier/**/*.purs`, 8,071 LOC across 18 modules + 980 LOC test suite) across all 6 backends:

- Official `purs` JS (spago reference oracle)
- `purjs`
- `gopurs`
- `purust` (`--dev` and `--release`)
- `phpurs` (PHP 8.5)
- `pypurs` (Python 3.13)

All findings below were verified directly against generated compiler artifacts in `output/` and `build/`.

---

## 1. Correctness Bugs & Runtime Hazards Found

### 1.1 `gopurs`: Case Join-Point Thunk Returning `newtype`-Wrapped Function Drops `unit` Argument and Triggers 84 TB Unsafe-Pointer Crash

**Severity:** Critical miscompilation and memory-safety violation (fatal Go runtime OOM crash).

**Symptom:** Running `Test.Main` compiled by `gopurs` crashed on `js/switch-cases` (`switch (x) { case 1: return "a"; case 2: return "b"; default: return "c"; }`) inside `gopurs_runtime.ConcatString3`:

```text
runtime: out of memory: cannot allocate 84337886232576-byte block (12288000 in use)
fatal error: out of memory
gopurs/output/gopurs_runtime.ConcatString3({0x4cb4716b8640?, 0x102882140?}, {0x102676e06?, 0x4cb471891700?}, {0x102859ad8, 0x4cb4719eb4b0})
```

Notice the 3rd string's length (`0x4cb4719eb4b0` = 84.3 TB) is a Go heap pointer, and its data pointer (`0x102859ad8`) is a static binary address.

**Minimal reproduction:**

```purescript
module ReproGopursJoinThunk where

import Prelude
import Data.Either (Either(..))
import Data.Tuple (Tuple(..))

newtype Parser a = Parser (Int -> Either String (Tuple a Int))

data Tok = TRBrace | TEof | TIdent String | TOther

step :: Tok -> Parser Int
step tok = Parser \st -> case tok of
  TRBrace -> Right (Tuple 0 st)
  TEof -> Right (Tuple 0 st)
  TIdent "case" -> Right (Tuple 0 st)
  TIdent "default" -> Right (Tuple 0 st)
  _ -> Right (Tuple (st + 1) (st + 1))
```

When a PureScript `case` expression matches both constructor tags (`TkRBrace`, `TkEof`) and constructor-plus-literal guards (`TkIdent "case"`, `TkIdent "default"`) with a shared wildcard fallback returning a `newtype`-wrapped function (`newtype Parser a = Parser (PState -> Either String (Tuple a PState))`), PureScript/PBO emits a shared join-point thunk `v :: Unit -> Parser a` (arity 2 after newtype erasure: `\_ -> \st -> ...`).

**Observed generated Go** (`build/gopurs/output/purescript/p_4828017603008becaf0b5cc7af9420a1/0_gopurs_package.go`, `Get_Prettier_Js_Parser_parseCaseBody`, lines 15731-15865):

1. `gopurs` compiles the join point as a 1-arg thunk returning a `TypeFunctionData` (Type 27) closure:
```go
__local_var_5_7 := r.Func(func(_ r.Value) r.Value {
  __native_fn_12 := func(st_5 GRec_Prettier_Js_Parser_3361112427) r.Value { ... }
  return r.WithFunctionData(r.Func(func(st_5 r.Value) r.Value {
    return __native_fn_12(g3b5515.UnboxRec_Prettier_Js_Parser_3361112427(st_5))
  }), __native_fn_12)
})
```
2. At both wildcard call sites (lines 15813 and 15868), `gopurs` invokes `__local_var_5_7` with **`st_2`** directly via a single `r.Apply` (dropping the `unit` argument), so `r.Apply(__local_var_5_7, BoxRec(st_2))` evaluates only the outer thunk and returns the inner `TypeFunctionData` closure instead of an `Either`:
```go
_v := r.Apply(__callback_fn_16, g3b5515.BoxRec_Prettier_Js_Parser_3361112427(__callback_arg_17))
```
3. Immediately after (lines 15853-15864), the `Either` unboxer checks only the `Right` tag (`_v.Type == 9 && _v.IntVal == 2465973597`), and falls through to an **unchecked** `unsafe.Pointer` cast to `*Constructor_Data_Either_Left[r.Value, r.Value]`:
```go
if _v.Type == 9 && _v.IntVal == 2465973597 && _v.UnsafePtr != nil {
  return ... // Right
}
if _v.UnsafePtr == nil {
  return ...
}
return ...{V0: (*(*ge8c0b9.Constructor_Data_Either_Left[r.Value, r.Value])(_v.UnsafePtr)).V0.StrVal(), V2: false}
```
Because `_v` is a `TypeFunctionData` closure (not `Left`), reinterpreting `_v.UnsafePtr` as `*Constructor_Data_Either_Left[r.Value, r.Value]` and calling `StrVal()` (`unsafe.String((*byte)(v.UnsafePtr), int(v.IntVal))`) fabricates a Go string with a heap-pointer length (84 TB), crashing the Go runtime in `ConcatString3`.

**Mitigation in `purs-prettier`:** In `Prettier.Js.Parser.parseCaseBody`, replacing the multi-branch wildcard `case` with a boolean helper `isCaseBoundary :: TokenKind -> Boolean` eliminates the shared `Unit -> Parser a` join-point thunk (the only occurrence across all 126 compiled modules). After this refactor, `gopurs` passes 658/658 `Test.Main` tests and 5/5 workloads with exact parity.

**Recommended fixes in `gopurs`:**
1. Preserve both arguments when lowering a `Unit -> (A -> B)` case join-point call site (`r.Apply2(joinThunk, unit, st)` or flatten the thunk cleanly to `func(st A) B`).
2. Add an explicit tag check (`_v.Type == 9 && _v.IntVal == 3711209382`) before casting `_v.UnsafePtr` to `*Constructor_Data_Either_Left` (and panic cleanly on tag mismatch instead of silently corrupting `unsafe.String`).

---

### 1.2 `gopurs`: Duplicate `__rslab_h_0 :=` Declaration in Auto-Parallelized `map` (`r.ParForRanges`)

**Severity:** Critical compile-time miscompilation (`go build` fails with `no new variables on left side of :=`).

**Symptom:** Adding a recursive helper `normLogicalAssoc` that constructs `ELogical` inside `Prettier.Js.Ast` caused `gopurs` to fail `go build` on `Test.Main` at `purescript/p_a59137a9ef70c0d0f47e4ebef22f4d06/0_gopurs_package.go:14342:13`:

```text
purescript/p_a59137a9ef70c0d0f47e4ebef22f4d06/0_gopurs_package.go:14342:13: no new variables on left side of :=
```

**Observed generated Go** (`Call_Prettier_Js_Ast_normForInit___gopurs_rslab`, lines 14340-14357):

```go
r.ParForRanges(len(arr_go_arrayMap2), 32, "map", func(__par_lo_0 int64, __par_hi_0 int64) int64 {
__rslab_h_0 := struct{ S0 []Constructor_Prettier_Js_Ast_ELogical; I0 int; C0 int }{C0: 16}
__rslab_h_0 := struct{ S0 []Constructor_Prettier_Js_Ast_ELogical; I0 int; C0 int }{C0: 16}
for i_arrayMap2 := __par_lo_0; i_arrayMap2 < __par_hi_0; i_arrayMap2++ {
  ...
  __t2 = (&...{1, Call_Prettier_Js_Ast_normExpr___gopurs_rslab((v_arrayMap2.P_init).V0, &__rslab_h_0)})
  ...
  res_go_arrayMap2[i_arrayMap2] = GRec_...{__t2, Call_Prettier_Js_Ast_normPat___gopurs_rslab(v_arrayMap2.P_pattern, &__rslab_h_0)}
}
```

**Root cause:** `gopurs`'s recursive-slab (`___gopurs_rslab`) pass propagated the `ELogical` slab parameter into both `normExpr` and `normPat`. Inside the `r.ParForRanges` parallel `map` lambda of `normForInit`, both slab-specialized calls triggered emission of a thread-local slab header `__rslab_h_0 := ...` with the same un-deduplicated variable name in the same Go lexical block.

**Mitigation in `purs-prettier`:** Rewrote `normLogicalAssoc` in `src/Prettier/Js/Ast.purs` as an iterative `ST.while` loop (which is also stack-safe on deep logical chains and does not trigger `___gopurs_rslab` propagation). `gopurs` subsequently compiled and passed 814/814 tests with exact parity.

**Recommended fix in `gopurs`:** Deduplicate (or emit once per parallel worker block, or give unique indices to) per-worker `__rslab_h_*` slab header declarations when multiple `___gopurs_rslab`-specialized calls appear inside the same `r.ParForRanges` closure.

---

### 1.3 `phpurs`: 65,536-Byte ASCII Prefix Cache Cliff Turns `CU.charAt`/`CU.slice` O(N^2) on >64 KB Strings

**Severity:** High runtime performance cliff (causes >120s timeout on 500 KB ASCII JSON parsing in `Test.Main`).

**Symptom:** Reparsing formatted 500-deep JSON arrays and objects (~500 KB ASCII strings) in `Test.Main` timed out after 120s on `phpurs` while completing in <1.8s on `pypurs` and <1s on `purs` JS / `purjs` / `gopurs`. A `SIGALRM` PHP backtrace pinned 100% of samples inside `Data\String\CodeUnits\phpurs_cu_is_ascii_prefix -> strspn()`.

**Observed generated PHP** (`build/phpurs/output-test/Test.Main/main.bundle.php`, lines 51044-51055):

```php
$bytes = \strlen($s);
if ($bytes <= 65536) {
    $p = \strspn($s, $ascii);
    $lastS = $s;
    $lastAsciiLen = $p;
    $lastAllAscii = $p === $bytes;
    if ($lastAllAscii) {
        $GLOBALS['__phpurs_ascii_s'] = $s;
    }
    return $p >= $len;
}
return \strspn($s, $ascii, 0, $len) === $len;
```

**Root cause:** Because `phpurs_cu_is_ascii_prefix` refuses to populate `$lastS` / `$GLOBALS['__phpurs_ascii_s']` for any string longer than 65,536 bytes, every single `CU.charAt index s` and `CU.slice start end s` call on a >64 KB string re-scans `\strspn($s, $ascii, 0, $index + 1)` from byte 0. Scanning a 500 KB string char-by-char therefore scans `500,000 * 500,001 / 2 = 125 billion` bytes.

**Mitigation in `purs-prettier`:** Updated `Prettier.Json.Parser.parseJson` to pre-split `src` once via `CU.toCharArray src` (which runs a single O(N) `\str_split($s)` in `phpurs`) and slice tokens via `CU.fromCharArray (Array.slice start end chars)` (`\implode('', ...)`). This guarantees O(N) parsing across all UTF-8 and UTF-16 backends for arbitrarily large inputs, dropping `phpurs` `Test.Main` (814/814 including 500-deep JSON arrays & objects) from >120s timeout to ~2s.

**Recommended fix in `phpurs`:** Remove or raise the 65,536-byte cap on caching `$lastS` / `$GLOBALS['__phpurs_ascii_s']` in `phpurs_cu_is_ascii_prefix` (for example using `strlen($s) === strspn($s, $ascii)` cached by string identity / hash or weak reference), so `CU.charAt` and `CU.slice` remain O(1) on large ASCII strings.

---

### 1.4 `pypurs`: Recursive Derived `Eq` & Recursive `jsonToDoc` Hit Python's 1000-Frame Call Stack Limit

**Severity:** Runtime `RecursionError` on valid deeply nested ASTs (depth 400-500).

**Symptom:** Running `Test.Main` on `pypurs` (`stress/400-deep-json-parse-format-roundtrip` and 400-500 deep JSON objects/arrays) hit `RecursionError` in both derived `Eq JsonValue` (~3 frames/level) and mutually recursive `jsonToDoc -> printJsonObject/printJsonArray -> map`:

```text
File "build/pypurs/output/Test.Main/main.bundle.py", line 12645, in <lambda>
  return {"eq": (lambda _dx: (lambda _dy: _fn(_dx, _dy)))}
File "build/pypurs/output/Test.Main/main.bundle.py", line 12643, in _fn
  return (((_dy)[0] == 4) and (((m_Data__Eq.eqArray(eqJsonValue_lazy()))["eq"])((_dx)[1]))((_dy)[1]))
File "<_ps.f_Data__Eq>", line 22, in _go2
RecursionError: maximum recursion depth exceeded
```

**Mitigation in `purs-prettier`:** Replaced both `derive instance eqJsonValue :: Eq JsonValue` (`src/Prettier/Json/Ast.purs`) and recursive `jsonToDoc` (`src/Prettier/Json/Printer.purs`) with explicit `STArray`-based iterative loops (`eqJsonIter` and `JsonDocFrame` worklist). `pypurs` now passes 814/814 tests including 500-deep JSON array and 500-deep JSON object parse/format/equality round-trips in 1.76s.

**Recommended improvement in `pypurs`:** Eliminate the extra curried `lambda` + `_go2` indirection in `eqArray` / derived recursive `Eq` (reducing 3 frames/level to 1 frame/level), or provide a tail-recursive/trampolined `Eq` lowering for recursive ADTs.

---

### 1.5 `phpurs`: Missing `phpurs-control` FFI Package Warning

**Severity:** Low (compile-time warning only; zero runtime failures in `purs-prettier`).

**Symptom:** Every `phpurs` compilation emits:

```text
[phpurs] warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.
  Hint: add its PHP port (e.g. phpurs-control) under workspace.extraPackages in spago.yaml.
```

**Root cause:** `/Users/0x1/Documents/htdocs/phpurs/` does not provide a `phpurs-control` package (unlike `pypurs-control`), even though `control` is a standard transitive dependency of `prelude`/`arrays`. Because `purs-prettier` never calls `Control.Extend.arrayExtend`, all 658/658 tests and 5/5 workloads pass cleanly on `phpurs` in both `--dev` and `--release` modes.

---

## 2. Generated-Code Size & Compile-Time Bottlenecks

Measured on `purs-prettier` (`src/`: 6,930 LOC across 18 modules; 126 reachable modules with stdlib):

| Backend | Generated Source Size (`Main`) | Release Artifact Size | Clean `Main` Build Time (`JOBS=2`) | Hot-Loop Observations |
|---|---:|---:|---:|---|
| Official `purs` JS | 1,816 KB (50,198 lines; 597 KB `Prettier*`) | ESM output/ | ~12s (cold spago) | Unoptimized curried closures; baseline reference |
| `purjs --release` | 1,110 KB (28,038 lines, 169 modules) | ESM dir | 1.45s | Best `STRef` scalar replacement; keeps `Maybe Char` box in `charAt` |
| `gopurs --release` | 1,931 KB (53,051 lines, 30 files) | 5.6 MB binary | 2.91s (cached) / 7.45s (cold) | `STRef` stays heap-boxed in `fits`; heavy `BoxRec`/`UnboxRec` in parser |
| `purust --dev` | 12.7 MB (`Purs_Prettier_*`: 72,990 lines) | dev binary | 17.1s | Fast dev build; 10 MB single `Purs_Prettier_Js_Parser` crate |
| `purust --release` | 12.7 MB (`Purs_Prettier_*`: 72,990 lines) | 8.9 MB binary | **152.1s** (`cargo build`: 146.0s) | LLVM `-O3` + LTO bottlenecked by 49,275-line `Purs_Prettier_Js_Parser` |
| `phpurs --release` | 3,994 KB (81,181 lines bundle) | 3.9 MB PHP bundle | 1.38s | `stdClass` `(object)["value" => ...]` for local `STRef`s; 6,529 closures |
| `pypurs --release` | 1,343 KB (21,648 lines bundle) | 1.3 MB PY bundle | 1.37s | `_rt.Ref(...)` for `STRef`s; per-iteration 32-bit int wrap & tuple alloc |

---

## 3. Per-Backend Hot-Path Bottlenecks (Empirical Generated-Code Evidence)

### 3.1 `purust`: 32x Code-Size Explosion in `Purs_Prettier_Js_Parser` (49,275 Lines / 10 MB) Stalls `--release` Compilation

**Observed data:** While 15 of the 16 `Purs_Prettier_*` Rust crates total 23,715 lines combined, `Purs_Prettier_Js_Parser/src/lib.rs` alone is **49,275 lines (10 MB)** for a 1,533-line PureScript file (32.1x expansion). Top generated functions:

- `Prettier_Js_Parser_parsePrimaryType__unboxed`: **3,252 lines** (line 3660)
- `Prettier_Js_Parser_parseTypeFields__unboxed`: **3,223 lines** (line 7824)
- `Prettier_Js_Parser_parseImport__unboxed`: **2,649 lines** (line 17992)
- `Prettier_Js_Parser_parseArrowFunc__unboxed`: **2,203 lines** (line 46345)
- `Prettier_Js_Parser_parseParam__unboxed`: **2,123 lines** (line 40926)

**Root cause** (`build/purust/output/purust_output/Purs_Prettier_Js_Parser/src/lib.rs:3690-3740`):
1. `Prettier.Js.Token.TokenKind` has 55 constructors, and `derive instance eqTokenKind :: Eq TokenKind` generates a 55-branch equality check.
2. PBO/`purust` inlines `expectKind` / `matchKind` AND `eqTokenKind` into every parser call site (~150 sites).
3. Inside every single one of those 55 inlined `if / else if` branches, `purust` emits an inline `Cow::Borrowed` + typed record downcast + dynamic fallback (`__purust_dyn_borrow_slow("kind")`):
```rust
} else if {
  let __purust_rf_cow: std::borrow::Cow<'_, crate::UnknownType> = {
    let __rb = &__purust_ch_purs_local_4_purs_local_4;
    if let std::option::Option::Some(__rr) =
      purust_core::Record_blankLineBefore_end_endLine_hadNewlineBefore_kind_start_startLine::borrow_from_value(__rb)
    { std::borrow::Cow::Borrowed(__rr.kind.as_ref().unwrap()) }
    else { __rb.__purust_dyn_borrow_slow("kind") }
  };
  matches!(__purust_rf_cow.unwrap_class::<Purs_Prettier_Js_Token::TokenKind>(), Purs_Prettier_Js_Token::TokenKind::TkLBrace)
}
```
This duplicates ~22 KB of Rust per `expectKind`/`matchKind` call and pushes `cargo build --release` (`-C opt-level=3 -C linker-plugin-lto`) to **146.0 seconds** (nearly 10x slower than `--dev`'s 15.7s).

**Additional `purust` hot-loop finding (`Purs_Prettier_Doc_Width/src/lib.rs:104-141`):**
In `isPrintableAscii`, `purust` successfully unboxes `STRef Int` to `let mut __purust_lref_purs_local_3: i64 = 0`, **but leaves `STRef Boolean` boxed as `crate::UnknownType`**:
```rust
let mut __purust_lref_purs_local_2: crate::UnknownType = crate::mk_bool(true);
while ({
  let mut purs_local_5 = __purust_lref_purs_local_2.clone();
  crate::mk_bool(((purs_local_5).into_bool() && (purs_local_4 < purs_local_1.clone())))
}).unwrap_bool() { ... }
```
Across all 16 `Purs_Prettier_*` crates, `purust` emits **7,088 `.clone()` calls**, **2,303 `Rc::new` allocations**, and **3,651 `Value::` boxing operations**.

**Recommended fixes in `purust`/PBO:**
1. Impose an inline size budget on derived `Eq` over large sum types (>8 constructors) or hoist the `tok.kind` record borrow once before the `match`/`if-else` chain.
2. Extend `STRef` scalar unboxing from `i64` to `bool` (eliminating `UnknownType::clone()` + `mk_bool().unwrap_bool()` in `ST.while` loops).

---

### 3.2 `gopurs`: Heap-Allocated `STRef`s in `fits` & Anonymous-Struct `BoxRec`/`UnboxRec` Churn in `Parser`

**Observed data (`build/gopurs/output/purescript/`):**
Across 30 generated Go files (53,051 lines), `gopurs` emits:
- `636` `r.Apply` dynamic calls, `392` `r.Func` closures, `255` `BoxRec_`, `547` `UnboxRec_`, `55` `r.BoxTypedSlice`, `113` `r.TryUnboxTypedSlice`, `2,273` `unsafe.Pointer` operations.

**Hot-loop finding 1 (`Exec_Prettier_Doc_Printer_fits`, `p_19a013cd.../0_gopurs_package.go:18-65`):**
`fits` is the hottest loop in Prettier's Wadler-Lindig layout engine (called for every `Group`, `ConditionalGroup`, and `Fill` element). `gopurs` does not scalar-replace local non-escaping `STRef`s:
```go
remRef_8_0 := r.NewSTRef(r.Int(initRemaining_3))
restIdxRef_9_2 := r.NewSTRef(r.Int(restLen_2))
hasPendingSpaceRef_10_4 := r.NewSTRef(r.Bool(false))
hasLineSuffixRef_11_6 := r.NewSTRef(r.Bool(initHasLineSuffix_4))
resultRef_15_12 := r.NewSTRef(r.Value{Type: 9, IntVal: 930809136})
for {
  res_16_16 := r.ReadSTRef(resultRef_15_12)
  rem_17_17 := r.ReadSTRef(remRef_8_0)
  if !((r.Bool(((res_16_16.Type == 9 && ...)) && ((rem_17_17.IntVal) >= (int64(0)))).IntVal) != (0)) {
    break
  }
```
That executes 5 heap allocations on every `fits` entry plus `r.ReadSTRef`/`r.WriteSTRef` and redundant `r.Bool(...).IntVal != 0` boxing on every loop iteration. By contrast, `purjs` scalar-replaces all 5 `STRef`s into plain `let` variables.

**Hot-loop finding 2 (Parser `BoxTypedSlice` / `TryUnboxTypedSlice` & anonymous struct repetition):**
In `Prettier.Js.Parser` (`0_gopurs_package.go`, 30,328 lines), `Array.snoc` inside parser loops calls `r.BoxTypedSlice` -> `r.STArrayThaw` -> `r.STArrayPush` -> `r.STArrayUnsafeFreeze` -> `r.TryUnboxTypedSlice` (with a full `make` + elementwise `UnboxRec_` fallback), and repeats multi-level anonymous Go struct type definitions verbatim hundreds of times.

**Recommended fixes in `gopurs`:**
1. Scalar-replace non-escaping `STRef` locals (especially `Int`, `Boolean`, and `Maybe Boolean`) inside `ST.run` / `ST.while` / `ST.for` blocks into stack Go variables.
2. Emit named Go type aliases for nested record structs instead of repeating 40-line anonymous `struct{...}` literals at every slice-unbox site.

---

### 3.3 `purjs`: Clean `STRef` Unboxing, Residual `Maybe Char` Allocation in `CU.charAt` Loops

**Observed data (`build/purjs-rel/Prettier.Doc.Printer/index.js:229-257` and `Prettier.Doc.Width/index.js:4-23`):**
`purjs` generates the cleanest imperative JS loops among the JS/scripting backends: `fits$e` unboxes all 5 `STRef`s (`remRef`, `restIdxRef`, `hasPendingSpaceRef`, `hasLineSuffixRef`, `resultRef`) into raw `let` locals and compiles `STArray` directly to JS `Array` (`cmds.push(...)`, `cmds.length`).

However, in `Prettier.Doc.Width.isPrintableAscii` (`build/purjs-rel/Prettier.Doc.Width/index.js:9-12`), every character scan still allocates a `Just` object and a 1-character string:
```js
const $0 = i >= 0 && i < s.length ? { _1: s.charAt(i) } : $m$Data_Maybe.Nothing;
if ($0 !== $m$Data_Maybe.Nothing) {
  const code = $0._1.charCodeAt(0);
```
Because `isPrintableAscii` runs on every `Text` leaf during `fits` and `printDocToString`, fusing `case CU.charAt i s of Just ch -> toCharCode ch` into a direct `s.charCodeAt(i)` check (no `{ _1: ... }` allocation, no 1-char string) would eliminate thousands of short-lived allocations per document.

---

### 3.4 `phpurs`: `stdClass` Boxing for Local `STRef`s and Global Single-Entry ASCII Cache

**Observed data (`build/phpurs/output-rel/Main/main.bundle.php:56567-56603`):**
1. Local `STRef`s in `ST.run` allocate PHP `stdClass` objects on the heap (`$ok_2_0 = (object)["value" => true]; $iRef_3_1 = (object)["value" => 0];`) and perform property lookups (`->value`) on every loop iteration. Scalar-replacing non-escaping `STRef`s into plain PHP variables (`$ok = true; $i = 0;`) avoids both heap allocation and object property dispatch.
2. `phpurs_cu_char_at` checks a single-entry `$GLOBALS['__phpurs_ascii_s']` cache; alternating between multiple strings (e.g. token raw strings and doc text fragments in `printDocToString`) repeatedly misses this 1-slot cache.
3. The bundled output contains **81,181 lines (3.9 MB)** and **6,529 closures**, mostly from un-inlined parser combinator `bind` frames.

---

### 3.5 `pypurs`: `_rt.Ref` Heap Objects, Extra `def _eff()` Wrapper, and Per-Step Int32 Masking

**Observed data (`build/pypurs/output-rel/Main/main.bundle.py:11287-11309`):**
In `isPrintableAscii_u`:
```python
def isPrintableAscii_u(s, len_ps):
    def _eff():
        ok = _rt.Ref(True)
        iRef = _rt.Ref(0)
        while True:
            i = (iRef).value
            o = (ok).value
            ...
            _v0 = (((1, (s)[i]) if ((0 <= i) and (i < len(s))) else (0,)) if (s).isascii() else ...)
            ...
            (iRef).value = ((((i + 1) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)
        return (ok).value
    return _eff()
```
Four avoidable per-call / per-iteration overheads stack up in Python:
1. Allocating a fresh inner `def _eff()` function object on every `ST.run` call instead of emitting the body inline.
2. Heap-allocating `_rt.Ref(...)` wrapper objects for non-escaping `STRef`s instead of Python local variables.
3. Allocating a 2-tuple `(1, s[i])` for `Maybe Char` and re-checking `s.isascii()` on every loop iteration instead of hoisting `s.isascii()` out of the loop and fusing `ord(s[i])`.
4. Applying 32-bit wrapping arithmetic `((((i + 1) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)` to monotonic `[0, len(s))` loop counters.

---

## 4. Summary of Compiler Improvements Suggested

1. **`gopurs` (Correctness, High Priority):** (a) Fix arity/application dropping of `unit` on `Unit -> NewtypeFn` case join-point thunks and add a tag check (`Type == 9 && IntVal == LeftTag`) before casting `UnsafePtr` in the `Either` unboxer; (b) deduplicate per-worker `__rslab_h_*` slab header declarations inside `r.ParForRanges` closures when multiple `___gopurs_rslab`-specialized calls appear in the same `map` body.
2. **`phpurs` (Performance Cliff, High Priority):** Remove or raise the 65,536-byte cap on caching `$lastS` / `$GLOBALS['__phpurs_ascii_s']` in `phpurs_cu_is_ascii_prefix` so `CU.charAt`/`CU.slice` remain O(1) instead of degrading to O(N^2) `strspn()` on >64 KB strings.
3. **`purust` / PBO (Compile Time, High Priority):** Cap inlining of derived `Eq` for large sum types (55-ctor `TokenKind`) and hoist record field borrows outside `if/else if` chains to prevent the 32x / 10 MB `Purs_Prettier_Js_Parser` crate blowup and 146s `--release` LLVM build.
4. **`gopurs`, `purust`, `phpurs`, `pypurs` (Runtime Performance):** Extend non-escaping `STRef` scalar replacement uniformly across `Int`, `Boolean`, and `Maybe` locals (`purjs` already does this and benefits dramatically in `Prettier.Doc.Printer.fits`).
5. **All 5 optimizing backends (String Scanning):** Fuse `case CU.charAt i s of Just ch -> toCharCode ch` into direct code-unit integer access without allocating intermediate `Maybe Char` boxes.
