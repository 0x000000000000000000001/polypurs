# Helios Public API Reference

This reference covers the public functions, data types, and filter combinators exported by
`Pandoc`, `Pandoc.Types`, `Pandoc.Walk`, `Pandoc.Filters`, and `Pandoc.Writer.Html`.
Also see [Filter Cookbook](05_filter_cookbook.md) and [Migration Notes](04_changelog.md).

## Module `Pandoc`

### `readCommonMark :: String -> Pandoc`

Parses a CommonMark 0.31.2 document with GFM pipe tables and strikethrough extensions into
a full recursive `Pandoc` AST.

- Preserves tight vs. loose list semantics (`Plain` vs. `Para`).
- Resolves forward and backward reference link definitions case-insensitively.
- Decodes HTML5 named entities (`&amp;`, `&mdash;`, `&copy;`) and numeric references (`&#169;`, `&#x2014;`).
- Splits inline text into canonical `Str` and `Space` tokens.

### `writeHtml5String :: Pandoc -> String`

Renders a `Pandoc` AST to canonical HTML5 markup matching upstream Pandoc's `writeHtml5String`:

```bash
# Render single file without filters
purs-pandoc render --no-filters fixtures/01_architecture.md > out.html

# Render with 4-pass generic AST filter pipeline
purs-pandoc render fixtures/01_architecture.md > filtered.html
```

## Module `Pandoc.Walk`

The `Walkable` typeclass provides two fundamental operations over recursive ASTs:

| Combinator | Traversal Order | Type Signature | Use Case |
| :--- | :---: | :--- | :--- |
| `walkBlock` | Bottom-up | `(Block -> Block) -> Pandoc -> Pandoc` | Rewrite headers, code blocks, divs |
| `walkBlocks` | Bottom-up | `(Array Block -> Array Block) -> Pandoc -> Pandoc` | Collapse or insert sibling blocks |
| `walkInline` | Bottom-up | `(Inline -> Inline) -> Pandoc -> Pandoc` | Rewrite links, code spans, images |
| `walkInlines` | Bottom-up | `(Array Inline -> Array Inline) -> Pandoc -> Pandoc` | Merge adjacent inline sequences |
| `queryBlock` | Top-down | `Monoid m => (Block -> m) -> Pandoc -> m` | Count headings and code blocks |
| `queryInline` | Top-down | `Monoid m => (Inline -> m) -> Pandoc -> m` | Extract URLs, count words |

### Subtle Invariants

1. **Bottom-up safety**: transforming `Emph xs` into `Span attr [Emph xs]` terminates in a
   single pass because `walkInline` recurses on `xs` *before* applying the callback to the
   enclosing `Emph` node.
2. **Monoid associativity**: `queryBlock` and `queryInline` combine results in deterministic
   depth-first left-to-right pre-order.
3. **Table cell traversal**: all `TableHead`, `TableBody` (`headRows` and `bodyRows`),
   `TableFoot`, and `Caption` blocks are visited consistently.

## Filter Pipeline Specification

The default pipeline `runFilterPipeline` executes four distinct passes in order:

```json
{
  "passes": [
    { "id": 1, "name": "shiftHeaders", "combinator": "walkBlock" },
    { "id": 2, "name": "rewriteLinks", "combinator": "walkInline" },
    { "id": 3, "name": "annotateCodeBlocks", "combinator": "walkBlock + walkInline" },
    { "id": 4, "name": "collectMetricsAndTransform", "combinator": "query + walkInline + walkBlocks" }
  ]
}
```

### Escaped Pipes in Tables

| Operator | Syntax | Description |
| :--- | :---: | :--- |
| Bitwise OR | `a \| b` | Combines bitmasks in integer expressions |
| Pattern Alt | `Foo \| Bar` | Alternation in algebraic type declarations |
| Shell Pipe | `cmd1 \| cmd2` | Streams stdout into stdin across processes |

> Tip: Use `<kbd>Ctrl</kbd>+<kbd>C</kbd>` to cancel long-running local benchmarks cleanly.

Contact <api-support@helios-docs.example> or check [GitHub Issues](https://github.com/jgm/pandoc/issues).

## Appendix 1: AST Transformation Invariants (Section 30)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (30): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 30

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_30`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`31.` and `32)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 30 verification snippet (Filters)
processNode_30 x =
  if x < 130 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 30

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-3001 | Heading Shift | `## Heading 30` | `<h3>` | [Style](10_style_guide.md) |
| C-3002 | Relative Link | `[Doc](guide_30.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-3003 | External Link | `[Ext](https://example.org/30)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-3004 | Strikeout | `~~old_30~~` | `<del>` | [Changelog](04_changelog.md) |
| C-3005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 30](assets/fig-30.png "Module 30 structure") and contact
<team-30@helios-docs.example> or <https://docs.helios.example/module/30>.

## Appendix 2: HTML5 Serialization & Escaping Rules (Section 31)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (31): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 31

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_31`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`32.` and `33)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 31 verification snippet (Writer)
processNode_31 x =
  if x < 131 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 31

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-3101 | Heading Shift | `## Heading 31` | `<h3>` | [Style](10_style_guide.md) |
| C-3102 | Relative Link | `[Doc](guide_31.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-3103 | External Link | `[Ext](https://example.org/31)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-3104 | Strikeout | `~~old_31~~` | `<del>` | [Changelog](04_changelog.md) |
| C-3105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 31](assets/fig-31.png "Module 31 structure") and contact
<team-31@helios-docs.example> or <https://docs.helios.example/module/31>.

## Appendix 3: Regression Audit & Fuzzing Corpus (Section 32)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (32): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 32

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_32`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`33.` and `34)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 32 verification snippet (Quality)
processNode_32 x =
  if x < 132 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 32

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-3201 | Heading Shift | `## Heading 32` | `<h3>` | [Style](10_style_guide.md) |
| C-3202 | Relative Link | `[Doc](guide_32.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-3203 | External Link | `[Ext](https://example.org/32)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-3204 | Strikeout | `~~old_32~~` | `<del>` | [Changelog](04_changelog.md) |
| C-3205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 32](assets/fig-32.png "Module 32 structure") and contact
<team-32@helios-docs.example> or <https://docs.helios.example/module/32>.

## Appendix 4: Parser Edge Cases & Conformance Matrix (Section 33)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (33): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 33

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_33`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`34.` and `35)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 33 verification snippet (CommonMark)
processNode_33 x =
  if x < 133 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 33

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-3301 | Heading Shift | `## Heading 33` | `<h3>` | [Style](10_style_guide.md) |
| C-3302 | Relative Link | `[Doc](guide_33.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-3303 | External Link | `[Ext](https://example.org/33)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-3304 | Strikeout | `~~old_33~~` | `<del>` | [Changelog](04_changelog.md) |
| C-3305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 33](assets/fig-33.png "Module 33 structure") and contact
<team-33@helios-docs.example> or <https://docs.helios.example/module/33>.
