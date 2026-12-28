# Benchmark Methodology & Performance Analysis

Accurate cross-language benchmarking requires strict parity verification, controlled system
load, identical algorithmic work, and transparent statistical reporting. Refer to
[Compiler Handbook](02_compiler_handbook.md) for backend architecture details.

## Experimental Protocol

1. **Exact Output Parity Gate**: Before measuring timing, every implementation must produce
   *byte-for-byte identical* HTML5 output (`diff -u` empty) on every fixture, both with
   `--no-filters` and with the full 4-pass AST filter pipeline enabled.
2. **Workload Fidelity**: Every target runs in-process across the exact same pre-loaded
   Markdown corpus for `N` iterations, constructing the full recursive `Pandoc` AST, running
   all 4 generic `walk`/`query` passes, and serializing HTML5 without caching across iterations.
3. **Quiet Sequential Measurement**:
   - No parallel heavy compilers (`rustc`, `ghc`, `go`, `purs`) running during measurement.
   - 1 warmup run followed by 7 sequential timed runs; report median, min, and max in ms.
   - Both internal loop timing (`total_ms`) and end-to-end process wall time are recorded.

### Anti-Patterns Prohibited

- **No benchmark overfitting**: never pattern-match on fixture filenames or specific headings.
- **No AST skipping**: directly emitting HTML from raw Markdown without building `Pandoc`
  and running all 4 `walk`/`query` passes invalidates the benchmark.
- **No dead-code elimination tricks**: the deterministic polynomial checksum over every emitted
  HTML5 code point ensures the entire rendered string is forced in strict and lazy runtimes alike.

## Profiling Playbook

### JavaScript (`purjs` on Node/V8)

```bash
node --cpu-prof --cpu-prof-dir=/tmp/prof output/Main/main.mjs bench --iters 50 fixtures/*.md
```

Inspect hidden-class polymorphism (`IC` megamorphism) in `walkInlineInInline` and `renderBlock`,
as well as closure allocation inside `Array.prototype.map` and `foldMap`.

### Go (`gopurs` arm64)

```bash
go test -cpuprofile=cpu.out -memprofile=mem.out -bench=.
go tool pprof -top -cum cpu.out
```

Key metrics to watch in Go profiles:
- `runtime.mallocgc` fraction and `alloc_objects` per iteration
- Interface boxing (`any`) conversions in generic `walk`/`query` combinators
- Slice growth and `[]rune` <-> `string` conversions in `toCodes` and `sliceCodes`

### Rust (`purust` arm64)

```bash
samply record ./pandoc-rs bench --iters 100 fixtures/*.md
```

Key metrics to watch in Rust profiles:
- `Arc`/`Rc` reference-count atomic traffic vs. non-atomic `Rc` (`--no-threaded`)
- `Value` cloning inside recursive `map` and `STArray` loops
- Monomorphization of `Foldable` / `Monoid` dictionary calls in `queryBlock` and `queryInline`

## Expected Workload Breakdown

| Phase | Share of AST Nodes Touched | Dominant Operations |
| :--- | ---: | :--- |
| CommonMark Block + Inline Reader | 100% (allocation) | Code-point scanning, delimiter stack, `Map` lookup |
| Pass 1 (`shiftHeaders`) | 100% (full tree walk) | `walkBlock`, `slugify`, `Attr` record update |
| Pass 2 (`rewriteLinks`) | 100% (full tree walk) | `walkInline`, prefix/suffix string checks |
| Pass 3 (`annotateCodeBlocks`) | 200% (block + inline) | `walkBlock` + `walkInline`, line & code-point count |
| Pass 4 (`collectMetricsAndTransform`) | 400% (2 queries + 2 walks) | `Monoid` fold, `Span` wrapping, `walkBlocks` |
| HTML5 Writer | 100% (serialization) | `STArray` buffer pushes, HTML escaping, `joinWith` |

![Profiling Flamegraph Example](assets/flamegraph.png "Sample CPU flamegraph across 4 passes")

For incident response during CI regressions, see [Troubleshooting Runbook](08_runbook.md).

## Appendix 1: Memory Layout & Escape Analysis Notes (Section 70)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (70): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 70

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_70`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`71.` and `72)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 70 verification snippet (Runtime)
processNode_70 x =
  if x < 170 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 70

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-7001 | Heading Shift | `## Heading 70` | `<h3>` | [Style](10_style_guide.md) |
| C-7002 | Relative Link | `[Doc](guide_70.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-7003 | External Link | `[Ext](https://example.org/70)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-7004 | Strikeout | `~~old_70~~` | `<del>` | [Changelog](04_changelog.md) |
| C-7005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 70](assets/fig-70.png "Module 70 structure") and contact
<team-70@helios-docs.example> or <https://docs.helios.example/module/70>.

## Appendix 2: Concurrent Build Pipeline Patterns (Section 71)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (71): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 71

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_71`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`72.` and `73)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 71 verification snippet (Systems)
processNode_71 x =
  if x < 171 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 71

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-7101 | Heading Shift | `## Heading 71` | `<h3>` | [Style](10_style_guide.md) |
| C-7102 | Relative Link | `[Doc](guide_71.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-7103 | External Link | `[Ext](https://example.org/71)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-7104 | Strikeout | `~~old_71~~` | `<del>` | [Changelog](04_changelog.md) |
| C-7105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 71](assets/fig-71.png "Module 71 structure") and contact
<team-71@helios-docs.example> or <https://docs.helios.example/module/71>.

## Appendix 3: AST Transformation Invariants (Section 72)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (72): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 72

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_72`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`73.` and `74)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 72 verification snippet (Filters)
processNode_72 x =
  if x < 172 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 72

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-7201 | Heading Shift | `## Heading 72` | `<h3>` | [Style](10_style_guide.md) |
| C-7202 | Relative Link | `[Doc](guide_72.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-7203 | External Link | `[Ext](https://example.org/72)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-7204 | Strikeout | `~~old_72~~` | `<del>` | [Changelog](04_changelog.md) |
| C-7205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 72](assets/fig-72.png "Module 72 structure") and contact
<team-72@helios-docs.example> or <https://docs.helios.example/module/72>.

## Appendix 4: HTML5 Serialization & Escaping Rules (Section 73)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (73): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 73

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_73`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`74.` and `75)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 73 verification snippet (Writer)
processNode_73 x =
  if x < 173 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 73

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-7301 | Heading Shift | `## Heading 73` | `<h3>` | [Style](10_style_guide.md) |
| C-7302 | Relative Link | `[Doc](guide_73.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-7303 | External Link | `[Ext](https://example.org/73)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-7304 | Strikeout | `~~old_73~~` | `<del>` | [Changelog](04_changelog.md) |
| C-7305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 73](assets/fig-73.png "Module 73 structure") and contact
<team-73@helios-docs.example> or <https://docs.helios.example/module/73>.
