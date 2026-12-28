# Deep Tutorial: Complex Nested Markdown Structures

This hands-on tutorial tests deeply nested combinations of lists, blockquotes, fenced code,
emphasis, links, images, tables, and HTML entities to stress-test recursive AST traversals.

## Part 1: Nested Lists with Embedded Code and Quotes

1. **Initialize the workspace**

   Create a fresh PureScript package with zero custom FFI dependencies:

   ```bash
   mkdir -p my-pandoc-site/src
   cd my-pandoc-site
   spago init
   ```

   - Verify `spago.yaml` uses only standard registry packages:
     - `arrays` and `st` for mutable builder buffers
     - `ordered-collections` for `RefMap` (`Map String LinkDef`)
     - `strings` for UTF-8 / code-point operations
       - Never shell out to native binaries
       - Never import custom `.js`, `.go`, or `.rs` shims

2. **Author a recursive AST filter**

   > Remember that `walkBlock` descends into *every* container:
   >
   > - `BlockQuote` children
   > - `BulletList` and `OrderedList` item block arrays
   > - `Table` header, body, and footer cells
   > - `Div` wrappers
   >
   > ```PureScript
   > countHeadings :: Pandoc -> Int
   > countHeadings doc =
   >   let DocMetrics m = queryMetrics doc
   >   in m.headings
   > ```

3. **Verify parity against upstream Haskell**

   Compare both filtered and unfiltered outputs across all four runtimes:

   | Runtime | Compiler | Architecture | Parity Status |
   | :--- | :--- | :---: | :---: |
   | Upstream Reference | GHC 9.10.3 `-O2` | arm64 | Baseline |
   | `purjs` | Wave 6 (`3ed208a`) | Node V8 | 100% Exact |
   | `gopurs` | Wave 6 (`cb7e3d71`) | Go arm64 | 100% Exact |
   | `purust` | Wave 6 (`044473d`) | Rust arm64 | 100% Exact |

## Part 2: Subtle Inline Combinations

Let us combine **bold with *italic inside* and `code` too**, plus *italic with **bold** and
[a relative link](01_architecture.md) and [an external link](https://example.org "External")*.

Here is a ~~strikethrough containing *emphasis* and `inline_fn(x)`~~ followed by an image
![Inline Diagram](assets/inline-flow.svg "Inline delimiter stack") and an autolink
<https://commonmark.org/help/>.

Escaped punctuation characters: \! " \# \$ \% \& ' \( \) \* \+ \, \- \. \/ \: \; \< \= \> \? \@ \[ \ \] \^ \_ \` \{ \| \} \~

Entity showcase: &lt;div&gt; &amp; &quot;quoted&quot; &apos;single&apos; &copy; &reg; &euro; &pound; &yen; &alpha; &beta; &lambda; &rarr; &larr; &le; &ge; &ne; &infin; &#65; &#x42; &#x03BB;.

### Deeply Nested Blockquotes

> Level 1 quote with *emphasis* and [Guide](05_filter_cookbook.md).
>
> > Level 2 quote with **strong text** and `nestedCode`.
> >
> > > Level 3 quote with a list:
> > >
> > > - Item A with [External](https://pandoc.org/MANUAL.html)
> > > - Item B with ~~old text~~ and *new text*
> > >
> > > ```Go
> > > package main
> > > func main() { println("deeply nested") }
> > > ```

---

---

---

## Part 3: Multi-Paragraph Loose Reference Links

See [Architecture][arch], [Handbook][hb], [API][api], [Changelog][cl], and [Security][sec].
Notice how all five reference links resolve even though their definitions appear at the end
of the document and use mixed casing!

[ARCH]: 01_architecture.md "System Architecture"
[HB]: 02_compiler_handbook.md "Compiler Handbook"
[API]: 03_api_reference.md "API Reference"
[CL]: 04_changelog.md "Release Changelog"
[SEC]: 09_security.md "Security Policy"

## Appendix 1: Regression Audit & Fuzzing Corpus (Section 110)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (110): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 110

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_110`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`111.` and `112)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 110 verification snippet (Quality)
processNode_110 x =
  if x < 210 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 110

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-11001 | Heading Shift | `## Heading 110` | `<h3>` | [Style](10_style_guide.md) |
| C-11002 | Relative Link | `[Doc](guide_110.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-11003 | External Link | `[Ext](https://example.org/110)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-11004 | Strikeout | `~~old_110~~` | `<del>` | [Changelog](04_changelog.md) |
| C-11005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 110](assets/fig-110.png "Module 110 structure") and contact
<team-110@helios-docs.example> or <https://docs.helios.example/module/110>.

## Appendix 2: Parser Edge Cases & Conformance Matrix (Section 111)

In the **CommonMark** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (111): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 111

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_111`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`112.` and `113)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Haskell` -> `haskell`):

```Haskell
-- Module 111 verification snippet (CommonMark)
processNode_111 x =
  if x < 211 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 111

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-11101 | Heading Shift | `## Heading 111` | `<h3>` | [Style](10_style_guide.md) |
| C-11102 | Relative Link | `[Doc](guide_111.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-11103 | External Link | `[Ext](https://example.org/111)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-11104 | Strikeout | `~~old_111~~` | `<del>` | [Changelog](04_changelog.md) |
| C-11105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 111](assets/fig-111.png "Module 111 structure") and contact
<team-111@helios-docs.example> or <https://docs.helios.example/module/111>.

## Appendix 3: Memory Layout & Escape Analysis Notes (Section 112)

In the **Runtime** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (112): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 112

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_112`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`113.` and `114)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Rust` -> `rust`):

```Rust
-- Module 112 verification snippet (Runtime)
processNode_112 x =
  if x < 212 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 112

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-11201 | Heading Shift | `## Heading 112` | `<h3>` | [Style](10_style_guide.md) |
| C-11202 | Relative Link | `[Doc](guide_112.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-11203 | External Link | `[Ext](https://example.org/112)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-11204 | Strikeout | `~~old_112~~` | `<del>` | [Changelog](04_changelog.md) |
| C-11205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 112](assets/fig-112.png "Module 112 structure") and contact
<team-112@helios-docs.example> or <https://docs.helios.example/module/112>.

## Appendix 4: Concurrent Build Pipeline Patterns (Section 113)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (113): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 113

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_113`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`114.` and `115)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 113 verification snippet (Systems)
processNode_113 x =
  if x < 213 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 113

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-11301 | Heading Shift | `## Heading 113` | `<h3>` | [Style](10_style_guide.md) |
| C-11302 | Relative Link | `[Doc](guide_113.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-11303 | External Link | `[Ext](https://example.org/113)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-11304 | Strikeout | `~~old_113~~` | `<del>` | [Changelog](04_changelog.md) |
| C-11305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 113](assets/fig-113.png "Module 113 structure") and contact
<team-113@helios-docs.example> or <https://docs.helios.example/module/113>.
