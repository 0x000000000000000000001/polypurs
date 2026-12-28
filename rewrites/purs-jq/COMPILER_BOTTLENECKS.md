# Compiler Bottlenecks & Codegen Findings (`purs-jq`)

This report documents concrete, empirically observed compiler bottlenecks, codegen bloat, miscompilations, and stdlib divergences discovered while compiling, optimizing, and fuzz-verifying `purs-jq` (a pure zero-FFI PureScript 0.15 `jq` JSON query engine and backtracking bytecode VM) across six PureScript backends in `--release` mode:

- Official `purs` 0.15.15 JS (oracle)
- `purjs` 1.0.2 (`--release --bundle-only`)
- `gopurs` 1.8.0 (`--release --no-gpu`)
- `purust` 1.1.0 (`--release --no-gpu --no-auto-par`)
- `phpurs` 1.4.1 (`--release --bundle-only`)
- `pypurs` 1.0.0 (`--release --bundle-only`)

All six backends pass 757/757 conformance, API, and adversarial hardening tests plus 600/600 deterministic differential fuzz queries (1,321/1,321 raw-string live differential parity against `/usr/bin/jq` 1.7.1) and produce identical SHA-256 stdout digests (`795913851132ab76`). Every metric and snippet below comes directly from inspecting the `--release` generated JS, Go, Rust, PHP, and Python artifacts for `Test.Main`.

---

## 1. Wave 1 vs Wave 2 Pure PureScript VM Optimization Impact (`--release`, `Test.Main`)

In Wave 2, we refactored the VM dispatch loop and runtime in **100% pure PureScript (zero FFI)**:

1. **Nominal ADT state + hot/cold split (`Jq.VM`)**: Replaced 16-field structural record `VMState` and `newtype SavedSnapshot` / record frames with nominal `data` ADTs (`VMState` with 7 hot fields + `AuxState` with 10 cold fields, `ScopeFrame`, `CallFrame`, `SavedSnapshot`, `ForkPoint`, `CatchPoint`, `LabelPoint`, `AltPoint`, `ReducePoint`, `LimitPoint`, `Closure`).
2. **Fused direct `tailRec go` hot loop + two-level `Instr` / `OpCtrl CtrlInstr` split (`Jq.Bytecode`, `Jq.VM`)**: Moved 28 hottest instructions directly into `tailRec go` (ordered by execution frequency) and factored 30 cold control/path/range/slice/def instructions into `execCtrl`, hoisting `nextPc = pc + 1` once before dispatch and eta-expanding all 10 stack/scope lookup helpers.
3. **Direct stack pattern matching**: Eliminated `popVal` / `popTracked` `Maybe (Tuple ...)` boxing in the hot loop with a zero-overhead `pathDepth == 0` fast path (single `VMState` update per instruction, zero `AuxState` copies).
4. **Compile-time `Int` symbol interning + intrusive `Assoc` lists (`Jq.Compiler`, `Jq.VM`)**: Replaced runtime `name <> "/" <> show arity` string formatting, `Array.zip`, and `List (Tuple String v)` with compile-time `Int` IDs and intrusive `Assoc a = AssocNil | AssocCons Int a (Assoc a)`.
5. **Arity-split builtins (`Builtin0` / `Builtin1`) + O(N) JSON serialization (`Jq.Builtins`, `Jq.Json`)**: Eliminated temporary `[ arg0 ]` / `[ arg0, arg1 ]` array allocations on every builtin call, replaced O(N^2) string concatenation in `stringifyJson` / `escapeJsonString` / `@html` / `@uri` / `@tsv` with `Data.String.Common.joinWith` and a zero-copy fast path for unescaped JSON strings, and added O(K log K) `Map`-backed deduplication for large objects (`>16` keys).

### Empirical Before vs After Codegen Metrics (`--release`, `Test.Main`)

PureScript source grew from 6,541 `src/` + 986 `test/` LOC (Wave 1, 587 tests) to 6,736 `src/` + 1,819 `test/` LOC (Wave 2 + Stage 3 hardening, 757 conformance + 600 fuzz tests):

| Backend | Metric (`Jq.VM` Hot Dispatch) | Wave 1 (`--release`) | Wave 2 (`--release`) | Change |
|---|---|---:|---:|---|
| **`purjs`** | Hot VM dispatch LOC | 2,017 (`execInstr$u`) | **741** (`runProgramWithLimit$u`) | **-63%** |
| **`purjs`** | `tailRec` loop fusion | Unfused (`Step.Loop` per tick) | **Fused `while (true)`** (`67 continue`, `0` `Step.Loop` allocs) | **Eliminated** |
| **`purjs`** | `{ ...st }` record spreads | 223 | **0** | **-100%** |
| **`gopurs`** | Total generated Go LOC (all pkgs) | 93,611 | **69,011** (incl. +684 tests) | **-26%** |
| **`gopurs`** | `Jq.VM` generated Go LOC | 26,755 (`execInstr` alone) | **10,816** (entire `Jq.VM` module) | **-60%+** |
| **`gopurs`** | Inline recursive anonymous `P_snap` structs | 129 | **0** | **-100%** |
| **`gopurs`** | `Semiring Int` dict reboxes in `Jq.VM` | 74 | **7** (cold `execCtrl` / lifted only) | **-91%** |
| **`gopurs`** | Dynamic `r.Apply` closures in `Jq.VM` | 23 | **6** (4 in `backtrack` list reverse, 2 cold) | **-74%** |
| **`gopurs`** | Single-alloc `__adt_pack_` fusions in `Jq.VM` | 0 (records) | **2,561** | **New win** |
| **`purust`** | `Purs_Jq_VM/src/lib.rs` LOC | 8,625 | **5,374** | **-38%** |
| **`purust`** | `make_mut_in_value` checks in `Purs_Jq_VM` | 221 | **2** (0 on `VMState`; only `replicateList`) | **-99%** |
| **`purust`** | `__purust_dyn_*_slow` fallbacks in `Purs_Jq_VM` | 828 | **12** (0 on `VMState`; only `Program`/`CtrlSlice`) | **-99%** |
| **`phpurs`** | Hot VM dispatch LOC | 3,401 (`execInstr`) | **1,259** (`runProgramWithLimit`) | **-63%** |
| **`phpurs`** | `tailRec` loop fusion | Unfused (`66` `new Loop`) | **Fused `goto tco_pure_loop_`** (`65` jumps, **`0` `new Loop`**) | **Eliminated** |
| **`phpurs`** | `clone $st` 16-field object clones | 266 | **0** | **-100%** |
| **`phpurs`** | `Data_Maybe_Just` / `Data_Tuple_Tuple` in hot VM | 176 / 144 | **15 / 3** | **-91% / -98%** |
| **`pypurs`** | Hot VM dispatch LOC | 929 (`execInstr_u`) | **448** (`runProgramWithLimit_u`) | **-52%** |
| **`pypurs`** | `{**st}` dict copies | 261 | **0** | **-100%** |
| **`pypurs`** | `(1, (..., ...))` `Maybe`/`Tuple` allocs in hot VM | 215 | **45** | **-79%** |

### Wave 2 + Stage 3 Artifact Sizes (`--release`, `Test.Main` with 757 Conformance + 600 Fuzz Tests)

| Backend | Artifact | Artifact Size | Generated LOC (Total / `Jq.VM`) |
|---|---|---:|---|
| `purjs` | `main.bundle.mjs` | 1.5 MB | 34,517 total / 741 hot + 1,389 cold |
| `gopurs` | `go-test-bin` + `purescript/*` | 6.8 MB bin | 70,063 total Go / 11,415 `Jq.VM` package |
| `purust` | `rs-test-bin` + `Purs_Jq_*` | 7.9 MB bin | 38,672 in `Purs_Jq_*` / 5,377 `Purs_Jq_VM` |
| `phpurs` | `main.bundle.php` | 4.1 MB | 84,325 total / 1,259 hot + 1,296 cold |
| `pypurs` | `main.bundle.py` | 1.4 MB | 23,243 total / 448 hot + 973 cold |

---

## 2. CRITICAL Correctness Bug Discovered in Wave 2: `phpurs 1.4.1 --release` LICM Miscompilation of Pass-by-Reference Out-Parameters

While running Wave 2 `--release` verification across all 6 backends, **`phpurs 1.4.1 --release`** miscompiled `Jq.Compiler.bindNulls` (which passed in `--dev` mode and passed on all 5 other backends in `--release`!), producing:

```
Warning: Undefined variable $__phpurs_ru_0_1 in .../main.bundle.php on line 60425
Warning: Attempt to read property "code" on null in .../main.bundle.php on line 60425
FAIL [destr_alt_first] ... got error=VM stack underflow on CtrlCollectStart
```

### Observed Miscompiled PHP (`main.bundle.php` L60419-60434)

PureScript source:
```purescript
bindNulls :: Array String -> CompState -> CompState
bindNulls vars st0 =
  Array.foldl
    (\st v ->
      let Tuple vid st1 = internVar v st
      in emit (OpBindVar vid) (emit (OpPushConst JNull) st1))
    st0
    vars
```

Generated PHP (`phpurs 1.4.1 --release`):
```php
function majJq_majCompiler_bindmajNulls__phpurs_exact($vars_0, $st0_1) {
  $__al_acc_0 = $st0_1;
  $__al_src_0 = $vars_0;
  $__al_len_0 = \count($__al_src_0);
  $__al_i_0 = 0;
  if (($__al_i_0 < $__al_len_0)) {
    // BUG: LICM hoisted property read BEFORE the loop initializes $__phpurs_ru_0_1!
    $__lp___phpurs_ru_0_1_code = ($__phpurs_ru_0_1)->{'code'};
    while (($__al_i_0 < $__al_len_0)) {
      $v_3_1 = ($__al_src_0)[$__al_i_0];
      // $__phpurs_ru_0_1 is written here via pass-by-reference out-parameter!
      $__phpurs_ru_0_0 = \Jq\Compiler\majJq_majCompiler_internmajVar__phpurs_unboxed($v_3_1, $__al_acc_0, $__phpurs_ru_0_1);
      $__obj3 = clone $__phpurs_ru_0_1;
      ($__obj3)->{'code'} = \Data\Array\majData_majArray_snoc__phpurs_exact(
        \Data\Array\majData_majArray_snoc__phpurs_exact($__lp___phpurs_ru_0_1_code, ...), ...);
      $__al_acc_0 = $__obj3;
      $__al_i_0 = ($__al_i_0 + 1);
    };
  };
  return $__al_acc_0;
}
```

### Root Cause & Fix Needed in `phpurs`

1. `phpurs` unboxes `Tuple Int CompState` returned by `internVar` into a return value (`$__phpurs_ru_0_0`) plus a PHP pass-by-reference out-parameter (`$__phpurs_ru_0_1`).
2. `phpurs`'s **LICM (Loop-Invariant Code Motion)** pass scans assignments inside the fused `Array.foldl` `while` loop, fails to recognize that passing `$__phpurs_ru_0_1` as a reference argument to `internVar__phpurs_unboxed` **defines/mutates** `$__phpurs_ru_0_1`, treats `$__phpurs_ru_0_1` as loop-invariant, and hoists `($__phpurs_ru_0_1)->{'code'}` above the loop where `$__phpurs_ru_0_1` is undefined (`null`)!
3. **Fix needed in `phpurs`**: Mark all out-parameter variables passed to `*__phpurs_unboxed` calls as **written/defined inside the loop** in LICM's loop-invariance analysis (and never hoist reads of variables not definitely defined before the loop header).
4. **Workaround in `purs-jq`**: `Jq.Compiler.bindNulls` was rewritten as an explicit indexed `go` loop (`0..len-1`), avoiding `Array.foldl` loop-fusion + LICM interaction and restoring 100% `--release` parity across all 6 backends.

---

## 3. Remaining Compiler Optimization Opportunities (Post-Wave 2 Audit)

Even after our pure PureScript VM refactoring eliminated 60% to 100% of record-spread, anonymous-struct, `UnknownType`, and `Maybe`/`Tuple` overheads, inspecting the Wave 2 `--release` generated code reveals high-impact general compiler passes still missing across the five backends:

### 3.1 `purust` 1.1.0: Four Remaining High-Impact Passes

1. **Single-constructor ADT `__purust_take` returns `Option::None` (`Purs_Jq_VM/src/lib.rs`)**:
   `purust` generated `impl VMState { pub fn __purust_take(&mut self) -> Option<Self> { None } }` (and 17 similar `Option::None` impls across `Purs_Jq_VM`), because `__purust_take` only emits `Some(std::mem::replace(self, Self::NullaryCtor))` when an enum has a nullary variant. On single-constructor ADTs (`VMState`, `AuxState`, `Closure`, `ScopeFrame`, `SavedSnapshot`, `LimitPoint`), `Rc::get_mut` succeeds when unique, yet `purust` clones all unchanged fields before overwriting `*slot = _rebuilt` instead of mutating only the changed fields in-place (`slot.0 = next_pc; slot.1 = steps1;`).
   - **General fix**: For single-constructor ADTs with `Rc::get_mut(&mut x) == Some(slot)`, emit direct in-place field updates for modified fields without cloning unchanged `Rc` fields.
2. **Unfused `tailRec` `Step::Loop` `Rc` allocation (`196` `Step::Loop` sites in `Purs_Jq_VM`)**:
   Whereas `purjs` and `phpurs` both fused local `tailRec go` into a zero-`Step`-allocation `while (true)` / `goto` loop, `purust` still compiles `tailRec go` to a local helper returning `Rc<Step::Loop(Value::box_shared(Rc<VMState>))>` on every single VM instruction!
   - **General fix**: Fuse `tailRec` with a local `go` (or single-hop `Step`-returning body) into a native Rust `loop { ... }` updating local `mut` state variables directly, unboxing `Step::Loop` / `Step::Done` completely.
3. **Sequential `else if matches!` chains (`224` sites in `Purs_Jq_VM`) instead of Rust `match`**:
   Even with our 29-arm hot `Instr` enum, `purust` still emits `if matches!(..., Instr::OpField(..)) { ... } else if matches!(..., Instr::OpLoadConst(..)) { ... }` (224 `else if matches!` across `Purs_Jq_VM`), re-matching inside every branch to extract fields instead of emitting a single native Rust `match instr { Instr::OpField(ref k) => ..., ... }` jump table.
4. **Recursive container payloads erased to `UnknownType` in `JValue`**:
   ```rust
   pub enum JValue {
       JNull, JBool(bool), JNum(f64), JStr(purust_core::PursString),
       JArr(crate::UnknownType),
       JObj(crate::UnknownType)
   }
   ```
   Typed `Vec<Rc<JValue>>` / `Vec<(PursString, Rc<JValue>)>` payloads would eliminate boxing/unboxing on every array/object traversal in `Jq.Json` and `Jq.Builtins`.
5. **Small 2-field records (`Program`, `replicateList` `{ rem, acc }`) still box via `make_mut_in_value` / `__purust_dyn_*_slow`** (2 and 12 remaining sites in `Purs_Jq_VM`, down from 221 and 828).

### 3.2 `purjs` 1.0.2: Two Remaining High-Impact Passes

1. **Sequential `if (instr.tag === N)` dispatch (`87` in hot `runProgramWithLimit$u`, `70` in `execCtrl$u`, `0` `switch`)**:
   While `purjs` achieved full `tailRec` `while (true)` fusion with `0` `Step.Loop` allocations and `0` `{...}` spreads, dense integer-tag constructor matches (>= 4 arms) still emit sequential `if` chains instead of `switch ($9.tag)` jump tables. (Our hot-first ordering in `data Instr` mitigates the common case, but `switch` gives O(1) dispatch for all 29 hot + 30 cold opcodes.)
2. **Scalar replacement of loop state `$trm` inhibited by non-inlined cold calls**:
   In our isolated probe, `purjs` fully scalar-replaced `VMState` into local registers `let $trm$f0, $trm$f1, ...` (zero `$trm` object allocation per tick!) when every `Loop` branch constructed `VMState` directly. Once a cold branch called non-inlined `execCtrl$u` / `backtrack$u` returning `$step`, `purjs` fell back to allocating a 7-field `$trm = { _1, ..., _7 }` object on every hot tick. Unpacking `$step._1._1 .. $step._1._7` back into scalarized `$trm$f0..$trm$f6` on the cold call sites would eliminate 100% of per-instruction `$trm` object allocations in V8!

### 3.3 `gopurs` 1.8.0: Three Remaining High-Impact Passes

1. **Unfused `tailRec` `Step::Loop` heap boxing**:
   `gopurs` did an impressive job packing `Loop + VMState + Cons` into single `__adt_pack_` allocations (`2,561` sites in `Jq.VM`) and completely eliminated anonymous recursive structs (`129 -> 0`) once `VMState` became a nominal ADT. However, `Call_Jq_VM_runProgramWithLimit` still loops over `r.Value` `Step::Loop` pointers instead of fusing `tailRec go` into direct local-variable `for { ... }` updates like `purjs` and `phpurs`.
2. **Remaining `Semiring Int` reboxes (`7` sites) and `r.Apply` (`6` sites) in large `switch` bodies**:
   Hoisting `nextPc = pc + 1` and eta-expanding lookup helpers cut `Semiring` reboxes by 91% (`74 -> 7`) and `r.Apply` by 74% (`23 -> 6`). The remaining 7 `Semiring` reboxes occur on `nfid + 1` inside `Call_Jq_VM_execCtrl` and `steps + 1` inside `Call_Jq_VM___gopurs_lifted_61`, confirming that `gopurs`'s large-case curried-add beta-reduction gap still triggers whenever `Int` `+` appears inside large `case` bodies.
3. **Anonymous recursive struct expansion on record-based recursive types (documented in Wave 1)**:
   Using nominal `data` ADTs bypassed the 26,755-LOC inline recursive struct bloat (`P_snap` count `129 -> 0`), but `gopurs` itself should reuse already-interned `GRec_*` named structs for local temporaries whenever PureScript code uses structural records in recursive state machines.
4. **`JValue` scalar boxing in Go**: `JNum`/`JBool` elements inside `JArr`/`JObj` still heap-allocate `*Constructor_Jq_Json_JNum` behind `r.Value.UnsafePtr` instead of storing scalars inline in `r.Value`.

### 3.4 `phpurs` 1.4.1: Two Correctness Bugs + Deforestation

1. **CRITICAL Correctness Bug #1 (Wave 2): LICM hoists reads of pass-by-ref out-parameters (`$__phpurs_ru_*`) above `while` loops** (detailed in Section 2 above).
2. **CRITICAL Correctness Bug #2 (Wave 1): `EuclideanRing Int` `mod` miscompilation for negative dividends**:
   `phpurs` 1.4.1 lowers `mod a b` directly to PHP's truncating `%` (`mod (-7) 3` returns `-1` instead of `2`). Minimal repro:
   ```purescript
   main = log (show (mod (-7) 3)) -- purs/purjs/gopurs/purust/pypurs: 2; phpurs 1.4.1: -1
   ```
3. **Remaining `Maybe`/`Tuple` allocations in cold paths** (`15`/`3` in hot loop, `25`/`14` in `execCtrl`, down from `176`/`144` in Wave 1) and **`phpurs-numbers` `Data.Number.Format.toString` precision loss** (truncates 15-17 digit IEEE-754 numbers like `123456789012345.0` to `1.2345678901234E+14` due to PHP `precision=14`).
4. **Warning on dead `Control.Extend` JS FFI**: `[phpurs] warning [MissingPhpFfiModule]: Control.Extend declares foreign imports (arrayExtend)`.

### 3.5 `pypurs` 1.0.0: Three Remaining Passes

1. **Sequential `if ((instr)[0] == N):` chains (`124` in hot loop, `179` in `execCtrl`)**:
   Emitting `elif` chains or Python 3.10+ `match instr[0]:` would avoid redundant tag checks after a match and reduce CPython bytecode overhead.
2. **Unfused `tailRec` (`Step.Loop` `(0, vmstate)` tuple + inner `_fn` call on every tick)**:
   Fusing local `tailRec go` directly into `while True:` with unpacked local variables would eliminate both the Python function call overhead (`_v0(...)`) and tuple wrapping on every VM instruction.
3. **Remaining `Maybe`/`Tuple` allocations (`45` in hot loop, `73` in `execCtrl`, down from `215`)** and **warning on dead `Control.Extend` JS FFI**.

---

## 4. Cross-Backend Stdlib Divergences (Mitigated Portably in Pure PureScript)

All four stdlib divergences across the 6 runtimes remain mitigated cleanly in pure zero-FFI PureScript inside `purs-jq`:

1. **`Data.Number.Format.toString`**: `phpurs-numbers` loses 15-17th IEEE-754 digits; `gopurs-numbers` uses Go `'g'` thresholds (`1e6`/`1e-4`) instead of ECMAScript (`1e21`/`1e-6`). Replaced with a pure PureScript Dragon4 shortest-round-trip formatter + `atan2`-based `-0` detection in `src/Jq/Json.purs`.
2. **`Ord String` (UTF-16 vs UTF-8/code-point order)**: `"😀" < "\uE000"` is `true` on JS/`purjs`/`purust` vs `false` on `gopurs`/`phpurs`/`pypurs`/`jq`. Handled via `compareCodePoints` in `src/Jq/Json.purs`.
3. **Lone UTF-16 surrogates in `Data.Enum.toEnum :: Int -> Maybe CodePoint`**: Crashes `pypurs` (`UnicodeEncodeError`) and emits CESU-8 on `gopurs`/`phpurs`. Guarded via U+FFFD replacement in `Jq.Builtins.toCp` and strict RFC 3629 maximal-subpart UTF-8 decoding.
4. **Non-finite / out-of-Int32 `Int.floor` / `Int.ceil`**: Diverges on `gopurs` vs other runtimes. All float-to-index conversions are guarded in IEEE-754 `Number` before calling `Int.floor`/`Int.ceil`.

---

## 5. Priority Summary of Compiler Action Items

1. **`phpurs` (correctness, P0)**: Fix LICM to treat `*__phpurs_unboxed` pass-by-reference out-parameters (`$__phpurs_ru_*`) as loop-modified definitions so property reads are never hoisted above loop initialization.
2. **`phpurs` (correctness, P0)**: Fix `EuclideanRing Int` `mod` lowering for negative dividends (`mod (-7) 3 == 2`).
3. **`purust` (perf, P1)**: Fuse local `tailRec` `Step::Loop` into native `loop`, emit native Rust `match` instead of `else if matches!` chains, and emit in-place field mutation on unique single-constructor ADTs (`__purust_take`).
4. **`gopurs` (perf, P1)**: Fuse local `tailRec` `Step::Loop`, fix remaining `Semiring Int` beta-reduction inside large `switch` bodies, and reuse interned `GRec_*` named structs for local temporaries.
5. **`purjs` & `pypurs` (perf, P1)**: Lower dense integer-tag constructor branches to JS `switch` / Python `match`/`elif`, scalar-replace `tailRec` loop state across cold helper boundaries (`purjs`), and fuse `tailRec` in `pypurs`.
6. **`phpurs-numbers` & `gopurs-numbers` (parity, P2)**: Align `Data.Number.Format.toString` with full 17-digit ECMAScript round-trip formatting.
