# RFC-042: Incremental AST Diffing and Cache Keys

- **Status**: Draft
- **Authors**: Compiler Systems Team (<systems@helios-docs.example>)
- **Target**: Helios 3.5+
- **Related**: [Architecture](01_architecture.md), [Security Policy](09_security.md)

## Motivation

Large technical documentation monorepos contain 5,000 to 25,000 Markdown files totaling over
200 MB of prose, code samples, and reference tables. Rebuilding an entire portal after editing
a single paragraph wastes CPU cycles unless unchanged sections reuse cached HTML fragments.

### Goals

- Deterministic structural hashing of `Pandoc` AST subtrees.
- Zero false cache hits across filter pipeline configuration changes.
- Sub-millisecond cache lookup latency per document on Apple Silicon and x86-64.

### Non-Goals

- ~~Distributed consensus over build caches~~ (deferred to RFC-048).
- Binary wire compatibility across major `pandoc-types` schema upgrades.

## Detailed Design

Each top-level block `b` in `Pandoc meta blocks` receives a content hash computed over:

1. Block constructor tag (`Para`, `Header`, `CodeBlock`, `Table`, `BulletList`, etc.).
2. Normalized `Attr` triple (`id`, sorted/ordered `classes`, `kvs`).
3. Recursive child hashes for nested containers and inline sequences.

```Rust
pub struct AstHash(pub u64);

impl AstHash {
    pub fn mix(self, value: u64) -> Self {
        let h = self.0.wrapping_mul(0x100000001b3) ^ value;
        AstHash(h)
    }
}
```

### Cross-Document Invalidation

When a document uses **reference links** or global **metrics summaries** (`doc-metrics`),
editing a link reference definition `[foo]: new-url.md` at the bottom of the file can affect
paragraphs near the top of the file. Therefore:

> **Rule**: Phase 1 collects the complete `RefMap` before Phase 2 resolves inlines. Any change
> to the `RefMap` invalidates all paragraphs referencing the modified normalized key.

### Performance Projections

| Corpus Size | Cold Full Build | Warm Incremental (1% edit) | Speedup |
| :--- | ---: | ---: | ---: |
| 100 KB (12 docs) | 12 ms | 0.9 ms | 13.3x |
| 1 MB (120 docs) | 118 ms | 4.2 ms | 28.1x |
| 10 MB (1,200 docs) | 1,190 ms | 26.5 ms | 44.9x |
| 100 MB (12,000 docs) | 11,850 ms | 210.0 ms | 56.4x |

## Open Questions

- Should `Meta` blocks participate in per-section cache keys or invalidate the whole document?
- How should table alignment changes interact with cell-level memoization?
- Can `walkBlocks` filters that inspect adjacent siblings (like collapsing consecutive `---`)
  declare a fixed lookahead window of 1 block?

## References

- [CommonMark Spec](https://spec.commonmark.org/)
- [Pandoc Types on Hackage](https://hackage.haskell.org/package/pandoc-types)
- [Benchmark Report](07_benchmarks.md)

## Appendix 1: Parser Edge Cases & Conformance Matrix (Section 60)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (60): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 60

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_60`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`61.` and `62)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 60 verification snippet (CommonMark)
processNode_60 x =
  if x < 160 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 60

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-6001 | Heading Shift | `## Heading 60` | `<h3>` | [Style](10_style_guide.md) |
| C-6002 | Relative Link | `[Doc](guide_60.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-6003 | External Link | `[Ext](https://example.org/60)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-6004 | Strikeout | `~~old_60~~` | `<del>` | [Changelog](04_changelog.md) |
| C-6005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 60](assets/fig-60.png "Module 60 structure") and contact
<team-60@helios-docs.example> or <https://docs.helios.example/module/60>.

## Appendix 2: Memory Layout & Escape Analysis Notes (Section 61)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (61): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 61

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_61`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`62.` and `63)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 61 verification snippet (Runtime)
processNode_61 x =
  if x < 161 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 61

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-6101 | Heading Shift | `## Heading 61` | `<h3>` | [Style](10_style_guide.md) |
| C-6102 | Relative Link | `[Doc](guide_61.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-6103 | External Link | `[Ext](https://example.org/61)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-6104 | Strikeout | `~~old_61~~` | `<del>` | [Changelog](04_changelog.md) |
| C-6105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 61](assets/fig-61.png "Module 61 structure") and contact
<team-61@helios-docs.example> or <https://docs.helios.example/module/61>.

## Appendix 3: Concurrent Build Pipeline Patterns (Section 62)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (62): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 62

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_62`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`63.` and `64)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 62 verification snippet (Systems)
processNode_62 x =
  if x < 162 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 62

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-6201 | Heading Shift | `## Heading 62` | `<h3>` | [Style](10_style_guide.md) |
| C-6202 | Relative Link | `[Doc](guide_62.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-6203 | External Link | `[Ext](https://example.org/62)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-6204 | Strikeout | `~~old_62~~` | `<del>` | [Changelog](04_changelog.md) |
| C-6205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 62](assets/fig-62.png "Module 62 structure") and contact
<team-62@helios-docs.example> or <https://docs.helios.example/module/62>.

## Appendix 4: AST Transformation Invariants (Section 63)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (63): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 63

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_63`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`64.` and `65)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 63 verification snippet (Filters)
processNode_63 x =
  if x < 163 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 63

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-6301 | Heading Shift | `## Heading 63` | `<h3>` | [Style](10_style_guide.md) |
| C-6302 | Relative Link | `[Doc](guide_63.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-6303 | External Link | `[Ext](https://example.org/63)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-6304 | Strikeout | `~~old_63~~` | `<del>` | [Changelog](04_changelog.md) |
| C-6305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 63](assets/fig-63.png "Module 63 structure") and contact
<team-63@helios-docs.example> or <https://docs.helios.example/module/63>.
