# Operations & Troubleshooting Runbook

This runbook helps on-call engineers diagnose parser discrepancies, filter regressions, and
performance anomalies in the Helios Markdown publishing pipeline.

## Quick Triage Checklist

1. Confirm input encoding is valid UTF-8 (any `U+0000` null bytes are replaced with `U+FFFD`).
2. Run single-file render with `--no-filters` and compare against upstream `pandoc-bench`:
   ```bash
   diff -u <(pandoc-bench render --no-filters doc.md) <(purs-pandoc render --no-filters doc.md)
   ```
3. Run single-file render *with* filters enabled and diff again:
   ```bash
   diff -u <(pandoc-bench render doc.md) <(purs-pandoc render doc.md)
   ```
4. If `--no-filters` matches byte-for-byte but filtered output differs, inspect Pass 1-4 metrics
   inside `<div id="doc-metrics" ...>`.

---

## Common Failure Modes

### Symptom A: Heading ID Mismatch

**Cause**: Non-ASCII characters or consecutive punctuation in a heading title handled
differently by `slugify`.

**Resolution**:
- Verify `slugify` strips non-ASCII-alphanumeric symbols after converting whitespace, `-`, `_`,
  and `/` to single hyphens.
- Confirm empty slugs fall back to `"section"`.

### Symptom B: Tight vs. Loose List Divergence

**Cause**: A blank line inside a fenced code block inside a list item accidentally marked the
enclosing list as *loose*.

**Resolution**:
- Track open code fences while scanning list item continuation lines so internal blank lines
  inside ```` ``` ```` or `~~~` do NOT trigger `loose = true`.
- Verify direct paragraphs inside tight list items materialize as `Plain`, not `Para`.

### Symptom C: Word Count Drift in `doc-metrics`

**Cause**: Adjacent `Str` nodes were not coalesced before space splitting (for example,
`foo&amp;bar` emitted `[Str "foo", Str "&", Str "bar"]` = 3 words instead of `[Str "foo&bar"]` = 1 word!).

**Resolution**:
- Always run `tokenizePandocInlines` after materializing emphasis and links so backslash
  escapes and decoded HTML entities coalesce seamlessly with surrounding word characters.

### Symptom D: Table Column Count Mismatch

**Cause**: A GFM pipe table body row had fewer or more cells than the header row.

**Resolution**:
- Pad short rows with empty cells (`blocks: []`) and truncate excess cells to match the header
  column count (`ncols`), per the GFM Tables Extension specification.

### Escalation Matrix

| Severity | Condition | Response SLA | Escalation Target |
| :--- | :--- | :---: | :--- |
| SEV-1 | Byte parity failure in release gate | 15 min | <oncall-compilers@helios-docs.example> |
| SEV-2 | >20% p50 regression on M4 bench | 2 hours | [Benchmark Team](07_benchmarks.md) |
| SEV-3 | Minor entity edge case on rare HTML5 symbol | 1 business day | [Issue Tracker](https://github.com/jgm/pandoc/issues) |

> Remember: Never silence a parity diff with a special-case string patch! Always trace the
> discrepancy back to the exact CommonMark rule or Pandoc AST constructor.

## Appendix 1: Concurrent Build Pipeline Patterns (Section 80)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (80): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 80

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_80`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`81.` and `82)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 80 verification snippet (Systems)
processNode_80 x =
  if x < 180 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 80

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-8001 | Heading Shift | `## Heading 80` | `<h3>` | [Style](10_style_guide.md) |
| C-8002 | Relative Link | `[Doc](guide_80.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-8003 | External Link | `[Ext](https://example.org/80)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-8004 | Strikeout | `~~old_80~~` | `<del>` | [Changelog](04_changelog.md) |
| C-8005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 80](assets/fig-80.png "Module 80 structure") and contact
<team-80@helios-docs.example> or <https://docs.helios.example/module/80>.

## Appendix 2: AST Transformation Invariants (Section 81)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (81): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 81

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_81`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`82.` and `83)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 81 verification snippet (Filters)
processNode_81 x =
  if x < 181 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 81

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-8101 | Heading Shift | `## Heading 81` | `<h3>` | [Style](10_style_guide.md) |
| C-8102 | Relative Link | `[Doc](guide_81.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-8103 | External Link | `[Ext](https://example.org/81)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-8104 | Strikeout | `~~old_81~~` | `<del>` | [Changelog](04_changelog.md) |
| C-8105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 81](assets/fig-81.png "Module 81 structure") and contact
<team-81@helios-docs.example> or <https://docs.helios.example/module/81>.

## Appendix 3: HTML5 Serialization & Escaping Rules (Section 82)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (82): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 82

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_82`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`83.` and `84)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 82 verification snippet (Writer)
processNode_82 x =
  if x < 182 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 82

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-8201 | Heading Shift | `## Heading 82` | `<h3>` | [Style](10_style_guide.md) |
| C-8202 | Relative Link | `[Doc](guide_82.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-8203 | External Link | `[Ext](https://example.org/82)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-8204 | Strikeout | `~~old_82~~` | `<del>` | [Changelog](04_changelog.md) |
| C-8205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 82](assets/fig-82.png "Module 82 structure") and contact
<team-82@helios-docs.example> or <https://docs.helios.example/module/82>.

## Appendix 4: Regression Audit & Fuzzing Corpus (Section 83)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (83): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 83

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_83`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`84.` and `85)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 83 verification snippet (Quality)
processNode_83 x =
  if x < 183 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 83

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-8301 | Heading Shift | `## Heading 83` | `<h3>` | [Style](10_style_guide.md) |
| C-8302 | Relative Link | `[Doc](guide_83.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-8303 | External Link | `[Ext](https://example.org/83)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-8304 | Strikeout | `~~old_83~~` | `<del>` | [Changelog](04_changelog.md) |
| C-8305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 83](assets/fig-83.png "Module 83 structure") and contact
<team-83@helios-docs.example> or <https://docs.helios.example/module/83>.
