# AST Filter Cookbook

This cookbook demonstrates real-world transformations built on top of `Pandoc.Walk`.
Every recipe preserves complete AST validity and composes cleanly with [API Reference](03_api_reference.md).

## Recipe 1: Heading Level Normalization

When embedding standalone Markdown articles inside a book layout, top-level `# Title` headings
conflict with the book chapter title. Shifting every heading down by one level (`min 6 (lvl + 1)`)
and assigning deterministic slugs solves both hierarchy and deep-linking:

```Haskell
normalizeHeading :: Block -> Block
normalizeHeading (Header lvl (ident, classes, kvs) xs) =
  let lvl' = min 6 (lvl + 1)
      ident' = if T.null ident then slugify (stringify xs) else ident
      classes' = appendUnique "shifted" classes
      kvs' = kvs <> [("data-orig-level", tshow lvl)]
  in Header lvl' (ident', classes', kvs') xs
normalizeHeading other = other
```

### Edge Cases Covered

- Level 6 headings (`######`) clamp cleanly to `<h6>` while recording `data-orig-level="6"`.
- Headings with punctuation such as `C++ / Rust (v2.0)!` produce clean ASCII slugs (`c-rust-v20`).
- Headings nested inside `BlockQuote` or `Div` are transformed identically because `walkBlock`
  recurses into every block container.

## Recipe 2: Link Classification & Rewriting

Internal documentation repositories commonly link directly to sibling `.md` source files so
links work on GitHub, while static site builds serve `.html` pages.

> **Important**: External links starting with `http://` or `https://` must NEVER have `.md`
> suffixes rewritten, even when pointing to raw Markdown files on an external host!

```Go
func rewriteLink(url string) (string, string) {
    if strings.HasPrefix(url, "https://") || strings.HasPrefix(url, "http://") {
        return url, "ext-link"
    }
    if strings.HasSuffix(url, ".md") {
        return url[:len(url)-3] + ".html", "doc-link"
    }
    return url, ""
}
```

### Link Rewriting Matrix

| Original URL | Rewritten URL | Added Class | Extra Attributes |
| :--- | :--- | :---: | :--- |
| `guides/intro.md` | `guides/intro.html` | `doc-link` | none |
| `./sub/notes.md` | `./sub/notes.html` | `doc-link` | none |
| `https://pandoc.org` | `https://pandoc.org` | `ext-link` | `target="_blank" rel="noopener"` |
| `https://raw.example/a.md` | `https://raw.example/a.md` | `ext-link` | `target="_blank" rel="noopener"` |
| `#section-two` | `#section-two` | none | none |
| `mailto:team@example.org` | `mailto:team@example.org` | none | none |

## Recipe 3: Code Block & Inline Code Telemetry

Annotating code blocks with line counts (`data-lines`) and inline code spans with character
lengths (`data-len`) lets downstream CSS themes adjust font size or display line-number gutters
only for multi-line snippets.

~~~yaml
code_annotations:
  block_class: code-block
  lowercase_language: true
  inline_class: inline-code
  attributes:
    - data-lines
    - data-len
~~~

## Recipe 4: Monoidal Document Metrics

Using `queryBlock` and `queryInline` with a custom `Monoid` collects document telemetry in one
structural fold without mutating external counters:

1. `headings`: counts every `Header` anywhere in the document tree.
2. `links`: counts every `Link` (including autolinks and links inside tables/lists).
3. `codeBlocks`: counts every fenced and indented `CodeBlock`.
4. `words`: counts every `Str` token across paragraphs, headings, lists, quotes, and tables.

See also [Compiler Handbook](02_compiler_handbook.md) and <https://pandoc.org/filters.html>.

## Appendix 1: Regression Audit & Fuzzing Corpus (Section 50)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (50): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 50

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_50`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`51.` and `52)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 50 verification snippet (Quality)
processNode_50 x =
  if x < 150 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 50

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-5001 | Heading Shift | `## Heading 50` | `<h3>` | [Style](10_style_guide.md) |
| C-5002 | Relative Link | `[Doc](guide_50.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-5003 | External Link | `[Ext](https://example.org/50)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-5004 | Strikeout | `~~old_50~~` | `<del>` | [Changelog](04_changelog.md) |
| C-5005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 50](assets/fig-50.png "Module 50 structure") and contact
<team-50@helios-docs.example> or <https://docs.helios.example/module/50>.

## Appendix 2: Parser Edge Cases & Conformance Matrix (Section 51)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (51): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 51

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_51`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`52.` and `53)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 51 verification snippet (CommonMark)
processNode_51 x =
  if x < 151 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 51

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-5101 | Heading Shift | `## Heading 51` | `<h3>` | [Style](10_style_guide.md) |
| C-5102 | Relative Link | `[Doc](guide_51.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-5103 | External Link | `[Ext](https://example.org/51)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-5104 | Strikeout | `~~old_51~~` | `<del>` | [Changelog](04_changelog.md) |
| C-5105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 51](assets/fig-51.png "Module 51 structure") and contact
<team-51@helios-docs.example> or <https://docs.helios.example/module/51>.

## Appendix 3: Memory Layout & Escape Analysis Notes (Section 52)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (52): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 52

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_52`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`53.` and `54)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 52 verification snippet (Runtime)
processNode_52 x =
  if x < 152 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 52

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-5201 | Heading Shift | `## Heading 52` | `<h3>` | [Style](10_style_guide.md) |
| C-5202 | Relative Link | `[Doc](guide_52.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-5203 | External Link | `[Ext](https://example.org/52)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-5204 | Strikeout | `~~old_52~~` | `<del>` | [Changelog](04_changelog.md) |
| C-5205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 52](assets/fig-52.png "Module 52 structure") and contact
<team-52@helios-docs.example> or <https://docs.helios.example/module/52>.

## Appendix 4: Concurrent Build Pipeline Patterns (Section 53)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (53): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 53

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_53`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`54.` and `55)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 53 verification snippet (Systems)
processNode_53 x =
  if x < 153 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 53

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-5301 | Heading Shift | `## Heading 53` | `<h3>` | [Style](10_style_guide.md) |
| C-5302 | Relative Link | `[Doc](guide_53.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-5303 | External Link | `[Ext](https://example.org/53)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-5304 | Strikeout | `~~old_53~~` | `<del>` | [Changelog](04_changelog.md) |
| C-5305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 53](assets/fig-53.png "Module 53 structure") and contact
<team-53@helios-docs.example> or <https://docs.helios.example/module/53>.
