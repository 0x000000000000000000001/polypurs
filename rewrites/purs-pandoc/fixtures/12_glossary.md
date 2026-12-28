# Glossary & Comprehensive Reference Index

A curated glossary of terms used across the Helios CommonMark parser, Pandoc AST, generic
`Walkable` filters, and HTML5 writer. Cross-linked with [Architecture](01_architecture.md)
and [Tutorial](11_tutorial_nested.md).

## A - F

### ADT (Algebraic Data Type)
A composite type formed by tagged sum-of-products constructors such as `Block` and `Inline`.
Recursive ADTs form the backbone of `Pandoc.Types`.

### ATX Heading
A Markdown heading prefixed by 1 to 6 `#` characters (`#` through `######`), optionally
followed by a closing sequence of `#` characters preceded by whitespace.

### Autolink
An absolute URI or email address wrapped in angle brackets such as `<https://pandoc.org>`
or `<docs@example.org>`, rendered with `class="uri"` or `class="email"`.

### Bottom-Up Traversal
A tree traversal order in which every child node is recursively transformed *before* the
transformation function runs on the parent node (`Text.Pandoc.Walk.walk`).

### CommonMark
A strongly defined, unambiguous specification of Markdown maintained by John MacFarlane at
[spec.commonmark.org](https://spec.commonmark.org/).

### Delimiter Stack
The CommonMark inline parsing data structure tracking candidate `*`, `_`, and `~` runs with
left-flanking and right-flanking flags to resolve nested emphasis, strong, and strikethrough.

### Fenced Code Block
A code block delimited by three or more backticks (`` ``` ``) or tildes (`~~~`), carrying an
optional info string whose first whitespace-separated token becomes the language class.

## G - P

### GFM (GitHub Flavored Markdown)
An extension suite over CommonMark adding pipe tables (`Ext_pipe_tables`), strikethrough
(`Ext_strikeout`), task lists, and bare autolinks.

### HTML5 Character Reference
Either a named entity (`&amp;`, `&mdash;`, `&lambda;`), a decimal numeric reference (`&#169;`),
or a hexadecimal numeric reference (`&#x2192;`).

### Lazy Continuation Line
A non-blank line inside a blockquote or list item that omits the leading `>` or indentation
yet continues an open paragraph according to CommonMark Section 5.1.

### Loose List vs. Tight List
A list is *loose* if any two items are separated by a blank line or any item directly contains
two block-level elements separated by a blank line; otherwise it is *tight*, and direct
paragraphs inside items become `Plain` rather than `Para`.

### Monoid Query
A generic read-only AST fold `query :: Monoid m => (a -> m) -> b -> m` aggregating values
in depth-first left-to-right pre-order without rebuilding the tree.

### Pandoc AST
The canonical document representation defined in `pandoc-types`: `Pandoc Meta [Block]`.

## Q - Z

### Reference Link Definition
A block-level association `[label]: destination "optional title"` stripped from paragraph
starts during Phase 1 and looked up case-insensitively during Phase 2 inline parsing.

### Setext Heading
A level-1 or level-2 heading underlined on the following line by `===` or `---`.

### Slug
A deterministic URL-safe ASCII identifier derived from heading text by lowercasing
alphanumerics and collapsing separators to hyphens (`-`).

### Thematic Break
A horizontal rule (`<hr />`) formed by three or more matching `*`, `-`, or `_` characters
with optional interspersed spaces or tabs.

### Zero-FFI PureScript
PureScript source code that compiles without any custom JavaScript, Go, or Rust FFI files,
relying strictly on standard registry libraries so all AOT backends compile the exact same
codebase natively.

## Master Cross-Reference Table

| Document | Topic | Primary Constructs Exercised | Target Link |
| :--- | :--- | :--- | :--- |
| 01 | Architecture | Headings, tables, code, blockquotes, escapes | [Architecture](01_architecture.md) |
| 02 | Compiler Handbook | Setext, nested lists, indented code, tables | [Handbook](02_compiler_handbook.md) |
| 03 | API Reference | Escaped table pipes, JSON/bash code, raw HTML | [API Reference](03_api_reference.md) |
| 04 | Changelog | Ordered start numbers, SQL code, strikeout | [Changelog](04_changelog.md) |
| 05 | Filter Cookbook | Tilde fences, Haskell/Go/YAML code, tables | [Cookbook](05_filter_cookbook.md) |
| 06 | RFC-042 | Rust code, numeric right-aligned tables | [RFC-042](06_rfc_streaming.md) |
| 07 | Benchmarks | Profiling commands, images, dense lists | [Benchmarks](07_benchmarks.md) |
| 08 | Runbook | Triage steps, severity table, callouts | [Runbook](08_runbook.md) |
| 09 | Security | HTML escaping, attribute breakout, raw HTML | [Security](09_security.md) |
| 10 | Style Guide | Loose vs. tight lists, entities, typography | [Style Guide](10_style_guide.md) |
| 11 | Nested Tutorial | 3-level blockquotes, deep lists, escapes | [Tutorial](11_tutorial_nested.md) |
| 12 | Glossary | Dense definitions, links, master index table | [Glossary](12_glossary.md) |

## Appendix 1: Parser Edge Cases & Conformance Matrix (Section 120)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (120): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 120

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_120`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`121.` and `122)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 120 verification snippet (CommonMark)
processNode_120 x =
  if x < 220 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 120

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-12001 | Heading Shift | `## Heading 120` | `<h3>` | [Style](10_style_guide.md) |
| C-12002 | Relative Link | `[Doc](guide_120.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-12003 | External Link | `[Ext](https://example.org/120)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-12004 | Strikeout | `~~old_120~~` | `<del>` | [Changelog](04_changelog.md) |
| C-12005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 120](assets/fig-120.png "Module 120 structure") and contact
<team-120@helios-docs.example> or <https://docs.helios.example/module/120>.

## Appendix 2: Memory Layout & Escape Analysis Notes (Section 121)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (121): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 121

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_121`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`122.` and `123)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 121 verification snippet (Runtime)
processNode_121 x =
  if x < 221 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 121

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-12101 | Heading Shift | `## Heading 121` | `<h3>` | [Style](10_style_guide.md) |
| C-12102 | Relative Link | `[Doc](guide_121.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-12103 | External Link | `[Ext](https://example.org/121)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-12104 | Strikeout | `~~old_121~~` | `<del>` | [Changelog](04_changelog.md) |
| C-12105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 121](assets/fig-121.png "Module 121 structure") and contact
<team-121@helios-docs.example> or <https://docs.helios.example/module/121>.

## Appendix 3: Concurrent Build Pipeline Patterns (Section 122)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (122): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 122

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_122`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`123.` and `124)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 122 verification snippet (Systems)
processNode_122 x =
  if x < 222 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 122

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-12201 | Heading Shift | `## Heading 122` | `<h3>` | [Style](10_style_guide.md) |
| C-12202 | Relative Link | `[Doc](guide_122.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-12203 | External Link | `[Ext](https://example.org/122)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-12204 | Strikeout | `~~old_122~~` | `<del>` | [Changelog](04_changelog.md) |
| C-12205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 122](assets/fig-122.png "Module 122 structure") and contact
<team-122@helios-docs.example> or <https://docs.helios.example/module/122>.

## Appendix 4: AST Transformation Invariants (Section 123)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (123): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 123

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_123`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`124.` and `125)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 123 verification snippet (Filters)
processNode_123 x =
  if x < 223 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 123

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-12301 | Heading Shift | `## Heading 123` | `<h3>` | [Style](10_style_guide.md) |
| C-12302 | Relative Link | `[Doc](guide_123.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-12303 | External Link | `[Ext](https://example.org/123)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-12304 | Strikeout | `~~old_123~~` | `<del>` | [Changelog](04_changelog.md) |
| C-12305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 123](assets/fig-123.png "Module 123 structure") and contact
<team-123@helios-docs.example> or <https://docs.helios.example/module/123>.
