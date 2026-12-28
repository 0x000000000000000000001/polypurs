# Distributed Document Pipeline Architecture

This document describes the core architecture of the **Helios** publishing engine,
covering ingestion, *intermediate representation*, multi-pass AST filters, and HTML5 output.
See the [Getting Started Guide](guides/getting-started.md) and the upstream specification at
[CommonMark 0.31.2](https://spec.commonmark.org/0.31.2/ "CommonMark Specification").

## Core Design Principles

1. **Deterministic AST construction**: every input document maps to a canonical recursive tree.
2. **Composable transformations**: filters operate over typed `Block` and `Inline` nodes using
   bottom-up `walk` combinators and monoidal `query` folds.
3. **Zero hidden global state**: reference maps, metrics, and link rewriting tables remain
   explicit values passed across stages.

> Note: Prior to version 2.4, the pipeline used ~~regex post-processing~~ to rewrite links.
> That approach failed on inline code spans like `` `docs/intro.md` `` and nested blockquotes.
>
> > Always prefer structural AST traversal over ad-hoc string replacement when transforming
> > structured markup.

### Stage Overview

| Stage | Input Type | Output Type | Complexity |
| :--- | :--- | :---: | ---: |
| Reader | `Text` (UTF-8) | `Pandoc AST` | O(n) |
| Filter Pass 1 | `Pandoc` | `Pandoc` (shifted headers) | O(nodes) |
| Filter Pass 2 | `Pandoc` | `Pandoc` (rewritten links) | O(nodes) |
| Filter Pass 3 | `Pandoc` | `Pandoc` (code annotations) | O(nodes) |
| Filter Pass 4 | `Pandoc` | `Pandoc` + metrics `Div` | O(nodes) |
| Writer | `Pandoc` | HTML5 `Text` | O(nodes) |

---

---

## AST Data Model

The canonical tree separates **block-level** structure from **inline-level** phrasing:

- Block elements:
  - Headings (`Header Int Attr [Inline]`) from level 1 through level 6
  - Paragraphs (`Para`) and tight list paragraphs (`Plain`)
  - Code blocks (`CodeBlock Attr Text`) carrying language classes and key-value attributes
  - Containers:
    1. `BlockQuote [Block]`
    2. `BulletList [[Block]]`
    3. `OrderedList ListAttributes [[Block]]`
    4. `Div Attr [Block]`
  - Tabular structures (`Table`) with per-column alignment metadata
- Inline elements:
  - Text tokens (`Str`), word separators (`Space`), soft breaks (`SoftBreak`), and hard breaks (`LineBreak`)
  - Styling wrappers: `Emph`, `Strong`, `Strikeout`, `Code`, `Span`
  - Hypermedia: `Link Attr [Inline] Target` and `Image Attr [Inline] Target`

### Example Haskell Filter

```Haskell
shiftHeader :: Block -> Block
shiftHeader (Header lvl (ident, classes, kvs) xs) =
  let lvl' = min 6 (lvl + 1)
      classes' = if "shifted" `elem` classes then classes else classes <> ["shifted"]
  in Header lvl' (ident, classes', kvs <> [("data-orig-level", tshow lvl)]) xs
shiftHeader b = b
```

### Example PureScript Traversal

```PureScript
walkBlockInBlock :: (Block -> Block) -> Block -> Block
walkBlockInBlock f blk = f (walkChildren blk)
  where
  walkChildren = case _ of
    BlockQuote bs -> BlockQuote (map (walkBlockInBlock f) bs)
    BulletList items -> BulletList (map (map (walkBlockInBlock f)) items)
    Div attr bs -> Div attr (map (walkBlockInBlock f) bs)
    other -> other
```

## Reference Links and Media

Refer to the [API Reference][api-ref], the [Filter Cookbook][cookbook], and the
[Pandoc Homepage](https://pandoc.org). For operational questions, email <ops@helios-docs.example>
or visit <https://status.helios-docs.example/pipeline>.

![Helios AST Pipeline Diagram](assets/pipeline-overview.svg "End-to-end AST pipeline")

Special entities and escapes test: `1 < 2 && 3 > 2`, Copyright &copy; 2026 Helios &amp; Co.,
price &euro;49, arrow &#x2192; escaped \*asterisks\* and \[brackets\].  
This line follows a hard line break created by two trailing spaces.\
And this line follows a backslash hard line break.

[api-ref]: api/reference.md "Helios API Reference"
[cookbook]: guides/filters.md "AST Filter Cookbook"

## Appendix 1: Memory Layout & Escape Analysis Notes (Section 10)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (10): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 10

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_10`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`11.` and `12)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 10 verification snippet (Runtime)
processNode_10 x =
  if x < 110 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 10

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-1001 | Heading Shift | `## Heading 10` | `<h3>` | [Style](10_style_guide.md) |
| C-1002 | Relative Link | `[Doc](guide_10.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-1003 | External Link | `[Ext](https://example.org/10)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-1004 | Strikeout | `~~old_10~~` | `<del>` | [Changelog](04_changelog.md) |
| C-1005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 10](assets/fig-10.png "Module 10 structure") and contact
<team-10@helios-docs.example> or <https://docs.helios.example/module/10>.

## Appendix 2: Concurrent Build Pipeline Patterns (Section 11)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (11): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 11

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_11`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`12.` and `13)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 11 verification snippet (Systems)
processNode_11 x =
  if x < 111 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 11

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-1101 | Heading Shift | `## Heading 11` | `<h3>` | [Style](10_style_guide.md) |
| C-1102 | Relative Link | `[Doc](guide_11.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-1103 | External Link | `[Ext](https://example.org/11)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-1104 | Strikeout | `~~old_11~~` | `<del>` | [Changelog](04_changelog.md) |
| C-1105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 11](assets/fig-11.png "Module 11 structure") and contact
<team-11@helios-docs.example> or <https://docs.helios.example/module/11>.

## Appendix 3: AST Transformation Invariants (Section 12)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (12): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 12

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_12`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`13.` and `14)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 12 verification snippet (Filters)
processNode_12 x =
  if x < 112 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 12

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-1201 | Heading Shift | `## Heading 12` | `<h3>` | [Style](10_style_guide.md) |
| C-1202 | Relative Link | `[Doc](guide_12.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-1203 | External Link | `[Ext](https://example.org/12)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-1204 | Strikeout | `~~old_12~~` | `<del>` | [Changelog](04_changelog.md) |
| C-1205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 12](assets/fig-12.png "Module 12 structure") and contact
<team-12@helios-docs.example> or <https://docs.helios.example/module/12>.

## Appendix 4: HTML5 Serialization & Escaping Rules (Section 13)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (13): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 13

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_13`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`14.` and `15)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 13 verification snippet (Writer)
processNode_13 x =
  if x < 113 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 13

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-1301 | Heading Shift | `## Heading 13` | `<h3>` | [Style](10_style_guide.md) |
| C-1302 | Relative Link | `[Doc](guide_13.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-1303 | External Link | `[Ext](https://example.org/13)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-1304 | Strikeout | `~~old_13~~` | `<del>` | [Changelog](04_changelog.md) |
| C-1305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 13](assets/fig-13.png "Module 13 structure") and contact
<team-13@helios-docs.example> or <https://docs.helios.example/module/13>.
