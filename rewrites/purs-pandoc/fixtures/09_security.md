# Security & Sanitization Policy

Security boundaries for Markdown ingestion and HTML5 emission are critical when rendering
untrusted or semi-trusted documentation contributions. See [Architecture](01_architecture.md)
and [API Reference](03_api_reference.md).

## Threat Model

| Threat Vector | Example Payload | Built-in Mitigation |
| :--- | :--- | :--- |
| HTML Injection in Text | `<script>alert(1)</script>` in code | Escaped as `&lt;script&gt;` in `Str` and `Code` |
| Attribute Breakout | `" onmouseover="alert(1)` in title | Escaped as `&quot;` in `escapeHtmlAttr` |
| Quadratic Backtracking | `****...****` unmatched delimiters | Linear scan with bounded opener search |
| Deep Nesting Stack Overflow | 200 nested `> > >` blockquotes | Bounded recursion / iterative loops |
| Null Byte Smuggling | `foo\0bar` in URLs | Replaced with `U+FFFD` at ingestion |
| Tabnabbing on External Links | `[Click](https://untrusted.example)` | Pass 2 adds `rel="noopener"` automatically |

## Safe HTML Escaping Rules

The HTML5 writer enforces strict context-aware escaping:

1. **Text Context** (`Str`, `Code`, `CodeBlock`):
   - `&` -> `&amp;`
   - `<` -> `&lt;`
   - `>` -> `&gt;`
2. **Double-Quoted Attribute Context** (`href`, `src`, `title`, `alt`, `id`, `class`, `data-*`):
   - `&` -> `&amp;`
   - `<` -> `&lt;`
   - `>` -> `&gt;`
   - `"` -> `&quot;`

### External Link Hardening

Pass 2 (`rewriteLinks`) automatically hardens every `http://` and `https://` hyperlink:

```html
<!-- Before Pass 2 -->
<a href="https://external.example/docs">External Docs</a>

<!-- After Pass 2 -->
<a href="https://external.example/docs" class="ext-link" target="_blank" rel="noopener">External Docs</a>
```

## Responsible Disclosure

If you discover a denial-of-service vector (such as super-linear emphasis parsing or
unbounded reference expansion) or an escaping bug:

- Email <security@helios-docs.example> with a minimal Markdown reproducer under 4 KB.
- Do **not** open a public issue before coordinated disclosure completes.
- Reference the [CommonMark Security Considerations](https://spec.commonmark.org/0.31.2/#security).

> Note: Raw HTML blocks and raw inline HTML tags (`RawBlock`, `RawInline`) are passed through
> faithfully to match Pandoc's CommonMark specification. Untrusted public web apps should run
> an HTML sanitizer (such as DOMPurify or Ammonia) downstream of `writeHtml5String`.

## Appendix 1: AST Transformation Invariants (Section 90)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (90): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 90

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_90`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`91.` and `92)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 90 verification snippet (Filters)
processNode_90 x =
  if x < 190 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 90

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-9001 | Heading Shift | `## Heading 90` | `<h3>` | [Style](10_style_guide.md) |
| C-9002 | Relative Link | `[Doc](guide_90.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-9003 | External Link | `[Ext](https://example.org/90)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-9004 | Strikeout | `~~old_90~~` | `<del>` | [Changelog](04_changelog.md) |
| C-9005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 90](assets/fig-90.png "Module 90 structure") and contact
<team-90@helios-docs.example> or <https://docs.helios.example/module/90>.

## Appendix 2: HTML5 Serialization & Escaping Rules (Section 91)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (91): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 91

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_91`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`92.` and `93)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 91 verification snippet (Writer)
processNode_91 x =
  if x < 191 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 91

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-9101 | Heading Shift | `## Heading 91` | `<h3>` | [Style](10_style_guide.md) |
| C-9102 | Relative Link | `[Doc](guide_91.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-9103 | External Link | `[Ext](https://example.org/91)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-9104 | Strikeout | `~~old_91~~` | `<del>` | [Changelog](04_changelog.md) |
| C-9105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 91](assets/fig-91.png "Module 91 structure") and contact
<team-91@helios-docs.example> or <https://docs.helios.example/module/91>.

## Appendix 3: Regression Audit & Fuzzing Corpus (Section 92)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (92): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 92

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_92`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`93.` and `94)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 92 verification snippet (Quality)
processNode_92 x =
  if x < 192 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 92

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-9201 | Heading Shift | `## Heading 92` | `<h3>` | [Style](10_style_guide.md) |
| C-9202 | Relative Link | `[Doc](guide_92.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-9203 | External Link | `[Ext](https://example.org/92)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-9204 | Strikeout | `~~old_92~~` | `<del>` | [Changelog](04_changelog.md) |
| C-9205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 92](assets/fig-92.png "Module 92 structure") and contact
<team-92@helios-docs.example> or <https://docs.helios.example/module/92>.

## Appendix 4: Parser Edge Cases & Conformance Matrix (Section 93)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (93): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 93

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_93`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`94.` and `95)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 93 verification snippet (CommonMark)
processNode_93 x =
  if x < 193 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 93

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-9301 | Heading Shift | `## Heading 93` | `<h3>` | [Style](10_style_guide.md) |
| C-9302 | Relative Link | `[Doc](guide_93.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-9303 | External Link | `[Ext](https://example.org/93)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-9304 | Strikeout | `~~old_93~~` | `<del>` | [Changelog](04_changelog.md) |
| C-9305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 93](assets/fig-93.png "Module 93 structure") and contact
<team-93@helios-docs.example> or <https://docs.helios.example/module/93>.
