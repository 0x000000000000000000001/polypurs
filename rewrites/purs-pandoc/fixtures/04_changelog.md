# Release Changelog

All notable changes to the Helios Markdown-to-HTML5 engine are documented in this file.
The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/) and
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [3.4.0] - 2026-12-20

### Added

- Full GFM pipe table parsing into structured Pandoc `Table` nodes with `ColSpec`,
  `TableHead`, `TableBody`, and `TableFoot`.
- Support for `~~strikethrough~~` via GFM `Ext_strikeout` rules in the delimiter stack.
- New Pass 4 metrics block (`<div id="doc-metrics" class="metrics">`) recording exact
  counts of headings, links, code blocks, and `Str` word tokens.
- Added [Performance Benchmarks](07_benchmarks.md) and [Troubleshooting Runbook](08_runbook.md).

### Changed

- Lowercased code block language classes during Pass 3 (`Haskell` -> `haskell`, `PureScript` -> `purescript`).
- Upgraded HTML5 writer to emit exact `style="text-align: left;"` attributes on aligned cells.
- Replaced ~~legacy ad-hoc heading parser~~ with full ATX and Setext heading support.

### Fixed

- Fixed off-by-one slicing when `[` or `![` occurred immediately before a word in inline scans.
- Fixed nested emphasis rule-of-3 calculations for `***bold and italic***` runs.
- Fixed trailing blank line stripping in indented code blocks.
- Fixed lazy continuation lines inside nested `>` blockquotes.

## [3.3.0] - 2026-11-05

### Added

- Added reference link definitions with multi-line titles and case-insensitive label normalization.
- Added URI and email autolinks (`<https://example.org>`, `<user@example.org>`).
- Added HTML5 named entity decoding for 250+ standard entities plus decimal and hexadecimal
  numeric character references (`&#8212;`, `&#x2014;`).

### Changed

- Tight bullet and ordered lists now emit `Plain` instead of `Para` inside `<li>`, matching
  upstream `commonmark-pandoc` AST construction.
- Ordered list start numbers other than `1` now emit `start="N"` alongside `type="1"`.

## [3.2.0] - 2026-09-18

### Added

- Implemented `Walkable` typeclass with instances for `Inline`, `Block`, `Array Inline`,
  `Array Block`, and `Pandoc`.
- Added relative `.md` to `.html` link rewriting in Pass 2 (`class="doc-link"`).
- Added external link annotation (`class="ext-link" target="_blank" rel="noopener"`).

### Security

- Escaped `&`, `<`, `>` in HTML text nodes and `&`, `<`, `>`, `"` in attribute values.
- Replaced `U+0000` null code points with `U+FFFD` during initial code-point scanning.

---

## Upgrade Notes

3. Review custom heading anchor references after enabling Pass 1 (`shiftHeaders`).
4. Verify relative documentation links end with `.md` so Pass 2 rewrites them to `.html`.
5. Check code block CSS selectors match `.code-block` and `data-lines`.

```sql
SELECT doc_id, headings_count, links_count, words_count
FROM rendered_metrics
WHERE pipeline_version = '3.4.0'
ORDER BY words_count DESC
LIMIT 20;
```

![Release Timeline](assets/release-timeline.png "Release cadence 2025-2026")

## Appendix 1: HTML5 Serialization & Escaping Rules (Section 40)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (40): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 40

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_40`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`41.` and `42)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 40 verification snippet (Writer)
processNode_40 x =
  if x < 140 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 40

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-4001 | Heading Shift | `## Heading 40` | `<h3>` | [Style](10_style_guide.md) |
| C-4002 | Relative Link | `[Doc](guide_40.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-4003 | External Link | `[Ext](https://example.org/40)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-4004 | Strikeout | `~~old_40~~` | `<del>` | [Changelog](04_changelog.md) |
| C-4005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 40](assets/fig-40.png "Module 40 structure") and contact
<team-40@helios-docs.example> or <https://docs.helios.example/module/40>.

## Appendix 2: Regression Audit & Fuzzing Corpus (Section 41)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (41): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 41

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_41`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`42.` and `43)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 41 verification snippet (Quality)
processNode_41 x =
  if x < 141 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 41

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-4101 | Heading Shift | `## Heading 41` | `<h3>` | [Style](10_style_guide.md) |
| C-4102 | Relative Link | `[Doc](guide_41.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-4103 | External Link | `[Ext](https://example.org/41)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-4104 | Strikeout | `~~old_41~~` | `<del>` | [Changelog](04_changelog.md) |
| C-4105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 41](assets/fig-41.png "Module 41 structure") and contact
<team-41@helios-docs.example> or <https://docs.helios.example/module/41>.

## Appendix 3: Parser Edge Cases & Conformance Matrix (Section 42)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (42): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 42

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_42`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`43.` and `44)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 42 verification snippet (CommonMark)
processNode_42 x =
  if x < 142 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 42

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-4201 | Heading Shift | `## Heading 42` | `<h3>` | [Style](10_style_guide.md) |
| C-4202 | Relative Link | `[Doc](guide_42.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-4203 | External Link | `[Ext](https://example.org/42)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-4204 | Strikeout | `~~old_42~~` | `<del>` | [Changelog](04_changelog.md) |
| C-4205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 42](assets/fig-42.png "Module 42 structure") and contact
<team-42@helios-docs.example> or <https://docs.helios.example/module/42>.

## Appendix 4: Memory Layout & Escape Analysis Notes (Section 43)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (43): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 43

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_43`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`44.` and `45)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 43 verification snippet (Runtime)
processNode_43 x =
  if x < 143 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 43

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-4301 | Heading Shift | `## Heading 43` | `<h3>` | [Style](10_style_guide.md) |
| C-4302 | Relative Link | `[Doc](guide_43.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-4303 | External Link | `[Ext](https://example.org/43)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-4304 | Strikeout | `~~old_43~~` | `<del>` | [Changelog](04_changelog.md) |
| C-4305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 43](assets/fig-43.png "Module 43 structure") and contact
<team-43@helios-docs.example> or <https://docs.helios.example/module/43>.
