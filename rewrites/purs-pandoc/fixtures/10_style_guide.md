# Technical Writing & Markdown Style Guide

Consistent Markdown authoring improves readability in plain text, keeps Git diffs clean, and
ensures predictable HTML5 rendering across the Helios publishing pipeline.

## Headings & Structure

- Use **ATX headings** (`#`, `##`, `###`) for new documents; **Setext headings** (`===`, `---`)
  remain supported for legacy RFCs.
- Keep heading titles concise and descriptive so Pass 1 (`shiftHeaders`) generates clean URL
  slugs like `#headings-structure`.
- Never skip heading levels arbitrarily (for example jumping directly from `##` to `#####`).

## Emphasis & Code Formatting

- Use *single asterisks* (`*italic*`) for emphasis and **double asterisks** (`**bold**`) for
  strong importance.
- Use ~~double tildes~~ (`~~deprecated~~`) exclusively for superseded APIs or changelog notes.
- Always wrap identifiers, filenames, CLI flags, and type signatures in backticks:
  `walkInline`, `Pandoc.Types.Block`, `--no-filters`, `fixtures/01_architecture.md`.
- When an inline code span itself contains a backtick, delimit it with double backticks:
  `` `` `inline` `` ``.

## Lists and Blockquotes

### Tight vs. Loose Lists

Use **tight lists** (no blank lines between items) for short enumerations:

- Fast scanning with zero regex dependencies
- Full Unicode code-point support
- Exact byte-for-byte HTML5 parity

Use **loose lists** (separated by blank lines) when items contain multiple paragraphs or code
blocks:

1. First, parse the input into a `Pandoc` AST using `readCommonMark`.

   Verify that all reference links resolve before proceeding to filters.

2. Second, apply `runFilterPipeline` to execute all four generic `walk` and `query` passes.

   Inspect the generated `doc-metrics` summary block for unexpected counts.

### Blockquotes for Callouts

> **Tip**: Keep blockquote paragraphs under 100 characters per line for clean diffs.
>
> Nested blockquotes work well for quoting upstream specifications verbatim:
>
> > A link reference definition consists of a link label, optionally preceded by up to three
> > spaces of indentation, followed by a colon (`:`), optional spaces or tabs, a link
> > destination, optional spaces or tabs, and an optional link title.

## Links, Images & Entities

- Prefer relative `.md` links for cross-references within the repository, e.g.
  [Style Guide](10_style_guide.md) or [Glossary](12_glossary.md).
- Always include descriptive `alt` text on every image:
  ![AST Traversal Tree](assets/ast-tree.png "Bottom-up AST traversal order").
- Use standard HTML entities when needed for typography: &copy;, &reg;, &trade;, &mdash;,
  &ndash;, &hellip;, &laquo;quoted&raquo;, 10&times;20, 99&deg;C, &alpha; + &beta; = &gamma;.

## Tables

Always align numeric columns to the right and text columns to the left:

| Metric | Description | Unit | Target |
| :--- | :--- | :---: | ---: |
| Parse throughput | CommonMark input processed per second | MB/s | 45.0 |
| Filter latency | 4-pass `walk` + `query` on 100 KB corpus | ms | 3.5 |
| Memory peak | Peak resident set size during benchmark | MB | 32.0 |

## Appendix 1: HTML5 Serialization & Escaping Rules (Section 100)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (100): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 100

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_100`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`101.` and `102)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 100 verification snippet (Writer)
processNode_100 x =
  if x < 200 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 100

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-10001 | Heading Shift | `## Heading 100` | `<h3>` | [Style](10_style_guide.md) |
| C-10002 | Relative Link | `[Doc](guide_100.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-10003 | External Link | `[Ext](https://example.org/100)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-10004 | Strikeout | `~~old_100~~` | `<del>` | [Changelog](04_changelog.md) |
| C-10005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 100](assets/fig-100.png "Module 100 structure") and contact
<team-100@helios-docs.example> or <https://docs.helios.example/module/100>.

## Appendix 2: Regression Audit & Fuzzing Corpus (Section 101)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (101): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 101

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_101`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`102.` and `103)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 101 verification snippet (Quality)
processNode_101 x =
  if x < 201 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 101

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-10101 | Heading Shift | `## Heading 101` | `<h3>` | [Style](10_style_guide.md) |
| C-10102 | Relative Link | `[Doc](guide_101.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-10103 | External Link | `[Ext](https://example.org/101)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-10104 | Strikeout | `~~old_101~~` | `<del>` | [Changelog](04_changelog.md) |
| C-10105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 101](assets/fig-101.png "Module 101 structure") and contact
<team-101@helios-docs.example> or <https://docs.helios.example/module/101>.

## Appendix 3: Parser Edge Cases & Conformance Matrix (Section 102)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (102): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 102

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_102`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`103.` and `104)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 102 verification snippet (CommonMark)
processNode_102 x =
  if x < 202 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 102

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-10201 | Heading Shift | `## Heading 102` | `<h3>` | [Style](10_style_guide.md) |
| C-10202 | Relative Link | `[Doc](guide_102.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-10203 | External Link | `[Ext](https://example.org/102)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-10204 | Strikeout | `~~old_102~~` | `<del>` | [Changelog](04_changelog.md) |
| C-10205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 102](assets/fig-102.png "Module 102 structure") and contact
<team-102@helios-docs.example> or <https://docs.helios.example/module/102>.

## Appendix 4: Memory Layout & Escape Analysis Notes (Section 103)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (103): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 103

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_103`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`104.` and `105)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 103 verification snippet (Runtime)
processNode_103 x =
  if x < 203 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 103

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-10301 | Heading Shift | `## Heading 103` | `<h3>` | [Style](10_style_guide.md) |
| C-10302 | Relative Link | `[Doc](guide_103.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-10303 | External Link | `[Ext](https://example.org/103)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-10304 | Strikeout | `~~old_103~~` | `<del>` | [Changelog](04_changelog.md) |
| C-10305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 103](assets/fig-103.png "Module 103 structure") and contact
<team-103@helios-docs.example> or <https://docs.helios.example/module/103>.
