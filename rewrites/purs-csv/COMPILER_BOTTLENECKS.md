# Compiler Bottlenecks & Backend Gaps Report (`purs-csv`)

Empirical findings collected while building, testing (477/477 RFC 4180 + BurntSushi `rust-csv` conformance, adversarial regressions, streaming chunk-invariance, and 250-case randomized round-trip fuzzing + 172/172 3-way differential oracle & CLI checks vs Python C `_csv` and Go `encoding/csv` + 2.07 MB multi-chunk streaming), and cross-compiling a zero-FFI streaming CSV DFA parser and writer across all 6 installed PureScript backends.

## Toolchain Versions Tested

- Official `purs`: `0.15.15` (`spago 1.0.3`, Node.js `v24.8.0`)
- `purjs`: `1.0.2`
- `gopurs`: `1.8.0` (Go `1.27.0` darwin/arm64)
- `purust`: `1.1.0` (Cargo / rustc `1.96.0`)
- `phpurs`: `1.4.1` (PHP `8.5.4` CLI)
- `pypurs`: `1.0.0` (Python `3.13`)

---

## 1. [CRITICAL OPTIMIZATION CLIFF] PBO `maxHeuristicInlineWeight = 1200` Catastrophically Disables `ST` Flattening on Multi-State DFAs (`purjs`, `gopurs`, `purust`, `phpurs`, `pypurs`)

**Severity:** Critical (all 5 optimizing backends collapse from zero-allocation stack loops to 14-deep closure pyramids and boxed `STRef`s once a `do`-block crosses ~1,200 AST nodes).
**Root Cause Location:** `purescript-backend-optimizer/src/PureScript/Backend/Optimizer/Semantics.purs:3542`, `3645-3647`.

### Mechanism

In PBO's semantic evaluator (`Semantics.purs:3541-3542`, `3645-3647`):

```purescript
maxHeuristicInlineWeight :: Int
maxHeuristicInlineWeight = 1200

withinBudget =
  e.inlineWeight + s.size <= maxHeuristicInlineWeight
    && argsInlineWeight (maxHeuristicInlineWeight - s.size) args + s.size <= maxHeuristicInlineWeight
```

In PureScript `do` notation, the very first statement of an `ST.run do` block desugars to:

```purescript
Control.Bind.bind Control.Monad.ST.Internal.bindST initAction (\x -> <remainder of do-block>)
```

Because `argsInlineWeight` sums the AST weight of the continuation lambda `(\x -> <remainder of do-block>)`, any `ST.run do` block whose body exceeds `1,200` AST nodes (such as a straightforward 8-state branching CSV DFA inside `ST.while`) trips `argsInlineWeight > 1200` on the very first `bind`. PBO then refuses to reduce `Control.Bind.bind bindST` into `EffectBind` even though `bind` uses its continuation linearly (zero code duplication). Once the outer `bind` fails to reduce, the failure cascades through every subsequent `bind`, defeating `ST` block flattening, `STRef` scalarization, `PrivateSTRegions`, `RefLoopRegions`, and dictionary elimination across the entire DFA. Raising `--rewrite-limit 100000` has zero effect because `maxHeuristicInlineWeight = 1200` is hardcoded.

### Minimal PureScript Reproduction

```purescript
-- Flattens 100% into unboxed `let` + `while` (AST weight < 1200):
smallDfa :: Int -> Int -> Int
smallDfa n k = ST.run do
  pRef <- STRef.new 0
  stRef <- STRef.new 0
  accRef <- STRef.new 0
  let cond = do p <- STRef.read pRef; pure (p < n)
  ST.while cond do
    p <- STRef.read pRef
    st <- STRef.read stRef
    acc <- STRef.read accRef
    if st == 0 then do
      _ <- STRef.write (acc + k) accRef
      _ <- STRef.write 1 stRef
      _ <- STRef.write (p + 1) pRef
      pure unit
    else do
      _ <- STRef.write (acc + 2) accRef
      _ <- STRef.write 0 stRef
      _ <- STRef.write (p + 1) pRef
      pure unit
  STRef.read accRef

-- Identical structure expanded to 8 states x 4 arms (AST weight > 1200):
-- collapses to nested `bind(bindST)` closures and boxed `{ value: ... }` refs!
```

### Empirical Before vs After Measurements on `Csv.Core`

Refactoring the branching 8-state DFA (`runDfaOnSlice`, AST > 1,200) into a BurntSushi `csv-core`-style 63-entry flat transition table (`runDfaTable`, AST < 1,200) crossed below `maxHeuristicInlineWeight` and triggered a dramatic cliff across all 5 backends:

| Backend (`--release`) | Metric in `Csv.Core` | Branching DFA (> 1,200 AST) | Table-Driven DFA (< 1,200 AST) | Delta |
|---|---|---|---|---|
| `purjs` | `Csv.Core/index.js` LOC | `1,476` | `628` | `-57.5%` |
| `purjs` | Unfused `bindST` pyramids | `4` (14-deep closures, boxed `{value}`) | `0` (flat `while`, 13/13 `STRef`s -> `let`) | `-100%` |
| `gopurs` | Unfused `Control_Monad_ST_Internal_bind_` | `22` | `0` | `-100%` |
| `gopurs` | `Rebox_Csv_Core` / `unsafePartial` in loop | `198` | `0` | `-100%` |
| `purust` | `Purs_Csv_Core/src/lib.rs` LOC | `7,007` | `2,810` | `-59.9%` |
| `purust` | Unfused `Control_Bind_bind` (`Arc::new`) | `24+` (3,000-line pyramid) | `0` (flat `while`, stack `__purust_lref_*`) | `-100%` |
| `phpurs` | Unfused `Control\Bind\bind` pyramid | 14-deep nested closures | `0` (flat `while ($__eff_cond_22)`) | `-100%` |
| `pypurs` | Unfused `def _fn` pyramid | 14-deep nested closures | `0` (flat `while True:`) | `-100%` |

### Observed Generated Code Before Refactor (`gopurs --release`)

When `runDfaOnSlice` exceeded `1,200` AST nodes, `gopurs --release` left every `unsafePartial`, `.&.`, `ordInt`, and `eqInt` inside the byte loop as closure allocations and dictionary reboxings (`0_gopurs_package.go:460-525`):

```go
__local_var_30_123 = r_.Func(func(_dollar_rdict_0_0_30_loop_val r_.Value) r_.Value {
    return r_.Int(Call_local_Csv_Core___local_var_30_123(_dollar_rdict_0_0_30_loop_val))
})
__local_var_31_127 := r_.Apply(Get_Partial_Unsafe__unsafePartial(), __local_var_30_123).IntVal
...
__local_var_39_138 := g1d9169.Rebox_Csv_Core_3790796878_1053099733(
    r_.CoerceToStruct[g1d9169.Constructor_Data_Eq_Eq[r_.Value]](g1d9169.Get_Data_Eq_eqInt()))
```

### Recommended Compiler Fix

In `PureScript.Backend.Optimizer.Semantics`, exempt linear monadic `bind` / `discard` / `EffectBind` / `ST` combinators (and single-use continuation lambdas in general) from `argsInlineWeight` gating, since reducing `bind eff (\x -> body)` into `EffectBind x eff body` never duplicates `body`.

---

## 2. [COMPILER CODEGEN BUG] `gopurs --release` Emits Undefined Local Identifier in Outlined Cold Branch (`resolveColdBranchLocals` Omits `context.directEffects`)

**Severity:** High (compile failure on valid PureScript code).
**Affected backend:** `gopurs 1.8.0` (`--release`).
**Root Cause Location:** `gopurs/src/Gopurs/Codegen/ControlExprs.purs:815-865`.

### Actual Compiler Error Observed

```text
[gopurs] error: Go package emission failed: resolve Go source: Csv_Core.go:1288:47: undefined: pushOne__3468630271_26_41
```

### Trigger Pattern & Root Cause

Inside a flattened `ST.run do` block containing a local ST helper (`let pushOne b = do ...`) called from multiple `else if` branches inside `ST.while`:

```purescript
ST.run do
  recBytesRef <- STRef.new initBytes
  recLenRef <- STRef.new 0
  let
    pushOne b = do
      rb <- STRef.read recBytesRef
      _ <- STArray.push b rb
      n <- STRef.read recLenRef
      _ <- STRef.write (n + 1) recLenRef
      pure unit
  ST.while cond do
    ...
    else if act == actEscapedByte then do
      ...
      pushOne b
```

1. `gopurs` lifts `pushOne` to a direct-effect helper (`Exec_Csv_Core___gopurs_local_*`) and omits emitting the boxed local closure variable `pushOne__3468630271_26_41`, while keeping `pushOne` in both `context.bound` and `context.directEffects`.
2. When `ControlExprs.resolveColdBranchLocals` (`ControlExprs.purs:821-830`) decides whether an `else if` branch can be outlined into `Call_Csv_Core___gopurs_cold_branch_*`, it excludes `moduleFunctions`, `liftedLocals`, and `inlineLoops`, **but fails to check `Map.member key context.directEffects`**.
3. `translateColdBranch` then strips `LocalReference` entries from `directEffects` while passing `GoVar "pushOne__3468630271_26_41"` as an argument at the call site, referencing a Go variable that was never declared.

### Recommended Compiler Fix

Add `|| Map.member key context.directEffects` (and `not (Map.member binding.name context.directEffects)`) in `resolveColdBranchLocals` (`ControlExprs.purs:821-830`).

---

## 3. [SEVERE PERFORMANCE BUG] `gopurs --dev` Boxes Entire Packed `[]int64` Slice on Every `Array.unsafeIndex` Inside `ST.for` ($O(N \times L)$ Allocation Blowup)

**Severity:** Critical in `--dev` builds (turns a 10 ms 680 KB parse into >180 seconds and ~66 GB of heap garbage).
**Affected backend:** `gopurs 1.8.0` (`--dev`).

### Observed Generated Go (`gopurs --dev`, `0_gopurs_package.go:327-329`)

For `ST.for lo hi \idx -> void (STArray.push (unsafePartial (Array.unsafeIndex input idx) .&. 0xFF) rb)`:

```go
__local_var_27_6 := r_.Apply(Get_Partial_Unsafe_unsafePartial(), r_.Func(func(_dollar_rdict_0_0_27 r_.Value) r_.Value {
    return g04508f.Call_Data_Array_unsafeIndex(
        _dollar_rdict_0_0_27,
        r_.ArrayValues(r_.IntArray(__cap_0)), // <-- O(len(input)) allocation PER BYTE!
        idx_26.IntVal,
    )
}))
```

### Empirical Impact

Captured via `SIGQUIT` goroutine dump during `./build/purs-csv-go stream-stress 5000 4096` (`gopurs --dev`):

```text
runtime.makeslice(0x1d?, 0x1000?, ...)
gopurs/output/gopurs_runtime.arrayValuesSlow({0x1d, 0x1000, ...})
gopurs/output/gopurs_runtime.ArrayValues({0x1d, 0x1000, ...})
gopurs/output/gopurs_runtime.IntArray({..., 0x1000, 0x1000})
```

`__cap_0` is already a packed `[]int64` slice of length `4096`. On every single byte copied, `gopurs --dev` wraps `__cap_0` as `r_.IntArray(__cap_0)` and calls `r_.ArrayValues(...)`, allocating a fresh 96 KiB `[]r_.Value` copy of the entire chunk to read one element. On `681,796` bytes with `4096`-byte chunks, this allocates `~65 GB` of transient slices. In `--release`, PBO eliminates `unsafePartial` and `gopurs` lowers `Array.unsafeIndex` to direct `input_3[idx]`.

### Recommended Compiler Fix

Provide a `TypeIntArray` / `TypeInt32Array` fast path directly inside `Data.Array.unsafeIndex` (or lower `unsafeIndex` on typed `[]int64` slices directly in `--dev` without calling `r_.ArrayValues`).

---

## 4. [HOT-LOOP BOTTLENECK] `purust --release` Emits Per-Byte `Arc::clone()` of `classes` Table Inside Inner DFA Scanner + Unintended `--threaded` Auto-Activation

**Severity:** High (atomic refcount traffic on every input byte in the hottest inner loop).
**Affected backend:** `purust 1.1.0` (`--release`).

### Finding 4a: Unnecessary `(*purs_local_6).clone()` Inside `scanUnquotedRun` (`Purs_Csv_Core/src/lib.rs:788`)

```rust
fn purs_local_34_rec_0_impl(
    mut purs_local_3: crate::UnknownType,
    mut purs_local_33: bool,
    mut purs_local_5: i64,
    purs_local_6: &crate::UnknownType,
    mut purs_local_35: i64,
) -> i64 {
    ...
    loop {
        break if (purs_local_35 >= purs_local_5) {
            (purs_local_35 as i64)
        } else {
            let mut purs_local_36 = ((*purs_local_6).clone())
                .array_get_int((((((purs_local_3).array_get_int((purs_local_35) as usize)) as i32) & 255_i32)) as usize);
```

Even in the `_view32` slice-specialized clone of the scanner (`__purust_view: &[i32]` for `input`), the second array parameter `classes` (`purs_local_6: &crate::UnknownType`) is cloned via `(*purs_local_6).clone()` on **every single iteration of the byte-scanning `loop`**, purely to call `.array_get_int(...)` which only needs `&self`.

### Finding 4b: Transitive `--threaded` Auto-Activation from `Node.FS.Sync`

```text
[purust] auto-enabled --threaded (Node.Stream detected)
```

`Main.purs` imports only synchronous `Node.FS.Sync` (never `Node.Stream` or threads), yet because `node-fs` depends on `node-streams`, `purust` detects `Node.Stream` in the module set and switches the entire runtime from non-atomic `Rc` to atomic `Arc` (`fetch_add`/`fetch_sub` barriers). Combined with Finding 4a, `(*purs_local_6).clone()` executes an atomic refcount increment and decrement on **every single byte scanned**.

### Finding 4c: Partial `STRef` Scalarization on Record-Projected Initializers (`Purs_Csv_Core/src/lib.rs:730-750`)

Inside `Csv_Core_runDfaTable__unboxed`, `purust` unboxed all 13 `STRef`s to stack `let mut __purust_lref_*` locals, eliminating `CellLock`. However, only refs initialized from primitive `i64` expressions (`recLenRef`, `posRef`) were typed as `i64`:

```rust
let mut __purust_lref_purs_local_14: i64 = ...; // recLenRef -> unboxed i64
let mut __purust_lref_purs_local_16: i64 = purs_local_4.clone(); // posRef -> unboxed i64
let mut __purust_lref_purs_local_17: crate::UnknownType = ... Value::Int((__rr.dfaState) as i64) ...; // stateRef -> boxed UnknownType!
```

Because `st0.dfaState`, `st0.line`, `st0.recordNum`, `st0.recStartByte`, `st0.recStartLine`, and `st0.quotedPrevCR` project fields from `st0: &UnknownType`, their initializers wrap values in `Value::Int`/`Value::Bool`, leaving 7 hot DFA scalar registers boxed as `UnknownType` with `.clone()` + `.into_int()` on every iteration.

---

## 5. [HOT-LOOP BOTTLENECK] `gopurs --release` Outlines 99.99%-Hot `ST.while` Condition as Cold Branch, Causing `STRef` Escape

**Severity:** High (prevents `STRef` unboxing across the entire DFA loop in Go).
**Affected backend:** `gopurs 1.8.0` (`--release`).

### Observed Generated Go (`0_gopurs_package.go:239-255`)

For the `ST.while` condition:

```purescript
cond = do
  stopped <- STRef.read stopRef
  if stopped then pure false
  else do
    p <- STRef.read posRef
    pure (p < endPos)
```

`gopurs --release` emits:

```go
for {
    stopped_26_43 := r_.ReadSTRef(stopRef_23_27)
    var __t44 bool
    if (stopped_26_43.IntVal) != (0) {
        __t44 = false
        goto end_branch_44
    }
    __t44 = gf7c1c4.Call_Csv_Core___gopurs_cold_branch_9(endPos_5, posRef_16_13)
end_branch_44:
    if !((r_.Bool(__t44).IntVal) != (0)) {
        break
    }
    p_26_45 := r_.ReadSTRef(posRef_16_13)
    st_27_46 := r_.ReadSTRef(stateRef_17_15)
```

Two compounding performance costs occur here:
1. The `else` branch (`p < endPos`) runs on **99.99% of loop iterations**, yet the cold-branch heuristic outlines it into a cross-package call `Call_Csv_Core___gopurs_cold_branch_9` executed on every byte transition.
2. Passing `posRef_16_13` as an argument to `Call_Csv_Core___gopurs_cold_branch_9` (and passing `recBytesRef`/`recLenRef` into lifted `Exec_Csv_Core___gopurs_local_8`) marks those `STRef`s as escaping, so all 13 DFA registers stay heap-allocated `r_.NewSTRef` cells with `r_.ReadSTRef`/`r_.WriteSTRef` traffic on every transition.

---

## 6. [HOT-LOOP BOTTLENECK] `purjs --release` Allocates Inner Scanner Arrow Closure Per Field Inside `ST.while`

**Severity:** Medium (per-field JS closure allocation inside the DFA loop).
**Affected backend:** `purjs 1.0.2` (`--release`).

### Observed Generated JS (`build/purjs-mod/Csv.Core/index.js:43-59`)

While `purjs --release` achieves the cleanest outer DFA loop of all 6 backends (all 13 `STRef`s unboxed to stack `let` variables, zero `bindST`), PBO inlines `scanUnquotedRun` directly inside the `if (act === 8)` branch of the `while` loop as a newly allocated arrow function on every field:

```js
while (stopRef ? false : posRef < endPos) {
  ...
  if (act === 8) {
    const $1 = cfg.strictQuotes;
    const go = (go$a0$copy) => {   // <-- allocated on EVERY unquoted field!
      let go$a0 = go$a0$copy;
      while (true) {
        const i = go$a0;
        if (i >= endPos) return i;
        ...
      }
    };
    const runEnd = go(p + 1 | 0);
```

Because `go` is immediately invoked once (`go(p + 1 | 0)`), emitting an inline `let i = p + 1 | 0; while (true) { ... }` (or hoisting `go` outside `while`) would eliminate one closure allocation per CSV field.

---

## 7. [HOT-LOOP BOTTLENECK] Missing `STRef` Unboxing in `phpurs` and `pypurs` + Redundant 32-Bit Wrapping in `pypurs`

**Severity:** Medium.
**Affected backends:** `phpurs 1.4.1`, `pypurs 1.0.0`.

1. **Boxed `STRef` cells in both `phpurs` and `pypurs`:** Once `runDfaTable` crossed under `maxHeuristicInlineWeight = 1200`, both `phpurs` and `pypurs` flattened `ST.run` cleanly (`0` nested `bindST` pyramids). However, neither backend scalarizes non-escaping `STRef`s:
   - `phpurs` (`main.bundle.php:51908-51946`): every register stays `(object)["value" => ...]` with property reads/writes on every iteration.
   - `pypurs` (`main.bundle.py:10520-10545`): every register stays `_rt.Ref(...)` with `.value` attribute lookups on every iteration.
2. **Redundant 32-bit signed integer wraparound in `pypurs` (`main.bundle.py:10546`):**
   ```python
   entry = (trans)[(((((st * 7) + (classes)[b]) + 0x80000000) & 0xFFFFFFFF) - 0x80000000)]
   ```
   Emitted on every single byte lookup even though `st in 0..8` and `classes[b] in 0..6` (`0 <= st * 7 + c <= 62`).
3. **Missing PHP FFI package warning (`phpurs`):**
   ```text
   [phpurs] warning [MissingPhpFfiModule]: package 'control' uses JavaScript FFI (Control.Extend) with no PHP FFI files.
   ```
   `phpurs-control` is not present alongside the other `phpurs-*` ports (unused at runtime here, so tests pass cleanly).

---

## 8. [CROSS-BACKEND STDLIB / ABI DIVERGENCES]

Three concrete runtime/stdlib incompatibilities discovered empirically during cross-backend design and hardening:

1. **`Node.Process.argv` index offset divergence:**
   - `purjs`, `purust` (`purust-node-process/src/Node/Process.rs:369-372`, duplicating `argv[0]` at `argv[1]`), `pypurs` (`pypurs-node-process/src/Node/Process.py:51`), and `node script.js` place user CLI arguments starting at **index 2** (`[runtime, script_or_exe, ...args]`).
   - `gopurs` (`gopurs-node-process/src/Node/Process.go:86`, returns raw `os.Args`), `phpurs` (`phpurs-node-process/src/Node/Process.php:41`, returns `$_SERVER['argv']`), and `node -e "..."` place user CLI arguments starting at **index 1** (`[exe_or_script, ...args]`).
   - Portable CLIs across all 6 backends cannot blindly use `Array.drop 2 argv` (nor fall back to `drop 2` on unknown subcommands, which silently drops `--help` on `gopurs`/`phpurs`). Detecting `argv[0] == argv[1]` or `(isRuntimeBinary argv[0] && isScriptToken argv[1])` resolves all 6 runtimes deterministically.

2. **`Node.FS.Sync.readTextFile UTF8` non-UTF-8 transcoding divergence:**
   - On raw non-UTF-8 files (e.g. 5 bytes `a,\xff\xfe\n`), `Node.FS.Sync.readTextFile UTF8` replaces invalid byte sequences with U+FFFD (`\xef\xbf\xbd`, expanding 5 bytes to 9 bytes) on `purs` JS, `purjs`, `purust` (`String::from_utf8_lossy`), and `pypurs`, while `gopurs` (`string(data)`) and `phpurs` (`file_get_contents`) preserve the original 5 raw bytes verbatim.
   - Reading raw bytes via `Node.FS.Sync.readFile` + `Node.Buffer.toArray` eliminates this cross-backend parity break completely and enables strict RFC 3629 UTF-8 validation in pure PureScript (`Csv.Utf8`).

3. **`Data.String.CodeUnits` UTF-16 vs Unicode scalar divergence & $O(n)$ indexing (`purust` vs JS/Go/PHP/Python):**
   - `purust-strings/src/Data/String/CodeUnits.rs:10,27-35,109` implements `CodeUnits.length` as `s.chars().count()` (Unicode scalar values) and `CodeUnits.charAt` on non-ASCII strings as `s.chars().nth(idx)` ($O(n)$ per character).
   - JS (`purs`/`purjs`), `gopurs`, `phpurs`, and `pypurs` implement `Data.String.CodeUnits` over UTF-16 code units (where 4-byte astral emoji like `😀` have length `2`, vs `1` in `purust`).
   - Operating on raw UTF-8 byte arrays (`Array Int` via `Node.Buffer.Immutable` + pure RFC 3629 UTF-8 validation in `Csv.Utf8`) avoids this divergence completely, guarantees $O(1)$ indexing and $O(N)$ streaming across all 6 backends, and directly mirrors BurntSushi `csv-core`'s byte-oriented architecture.

---

## Summary Matrix of Findings

| # | Category | Affected Backends | Severity | Verified Repro |
|---|---|---|---|---|
| 1 | PBO `maxHeuristicInlineWeight = 1200` collapses `ST` flattening on >1,200-node DFAs | `purjs`, `gopurs`, `purust`, `phpurs`, `pypurs` | Critical | `smallDfa` vs `largeDfa` + `Csv.Core` before/after |
| 2 | `resolveColdBranchLocals` omits `directEffects`, emitting undefined Go identifier | `gopurs --release` | High | `Csv_Core.go:1288:47: undefined: pushOne__3468630271_26_41` |
| 3 | `Array.unsafeIndex` inside `ST.for` allocates `O(L)` boxed slice per byte | `gopurs --dev` | Critical | `SIGQUIT` stack trace + `0_gopurs_package.go:328` |
| 4 | Per-byte `Arc::clone()` of `classes` in inner scanner + auto `--threaded` + partial `STRef` scalarization | `purust --release` | High | `Purs_Csv_Core/src/lib.rs:737-788` |
| 5 | Cold-branch outliner outlines 99.99%-hot `ST.while` guard, causing `STRef` escape | `gopurs --release` | High | `0_gopurs_package.go:249` |
| 6 | Inlined scanner tail-loop allocates arrow closure per CSV field inside `ST.while` | `purjs --release` | Medium | `Csv.Core/index.js:45-56` |
| 7 | Missing `STRef` unboxing + redundant int32 masking in DFA index | `phpurs`, `pypurs` | Medium | `main.bundle.php:51908`, `main.bundle.py:10546` |
| 8 | `Node.Process.argv` index 1 vs 2; `FS.readTextFile UTF8` U+FFFD vs raw passthrough; `CodeUnits` UTF-16 vs scalar | `gopurs`, `phpurs`, `purust`, `pypurs`, `purjs` | Medium | `Node/{Process,FS/Sync}.{go,rs,php,py}`, `CodeUnits.rs` |
