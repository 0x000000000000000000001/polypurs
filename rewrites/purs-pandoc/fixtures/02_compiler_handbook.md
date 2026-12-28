Compiler Optimization Handbook
==============================

This handbook documents optimization passes for Ahead-of-Time (AOT) functional compilers
targeting **JavaScript**, **Go**, and **Rust**. See [Architecture](01_architecture.md) and
[Benchmark Methodology](07_benchmarks.md) for measurement guidelines.

Intermediate Representation
---------------------------

A typed core representation preserves algebraic data type tags, unboxed primitive operations,
and known-arity function definitions. Unlike dynamically typed IRs, typed IR enables:

- Direct struct and enum lowering without dictionary allocation on known calls.
- Escape analysis for stack allocation of short-lived tuples and records.
- Tail-call elimination into tight loops with zero stack growth.
- Loop-invariant code motion across immutable array scans.

### Boxing Elimination

Consider a generic fold over a recursive AST:

```Rust
fn query_inline<M: Monoid>(f: &dyn Fn(&Inline) -> M, node: &Inline) -> M {
    let mut acc = f(node);
    match node {
        Inline::Emph(xs) | Inline::Strong(xs) | Inline::Strikeout(xs) => {
            for child in xs {
                acc = acc.append(query_inline(f, child));
            }
        }
        Inline::Link(_, xs, _) | Inline::Image(_, xs, _) => {
            for child in xs {
                acc = acc.append(query_inline(f, child));
            }
        }
        _ => {}
    }
    acc
}
```

When `M` is specialized at compile time to a flat struct such as `DocMetrics`, every
intermediate monoid allocation disappears and `append` lowers to four integer additions.

> **Warning**: Polymorphic `Monoid` dictionaries passed across recursive helper boundaries
> frequently block inlining unless worker/wrapper specialization splits the dictionary from
> the recursive loop.

### Allocation Hotspots in Recursive Trees

| Pattern | JS Cost | Go Cost | Rust Cost | Mitigation |
| :--- | :---: | :---: | :---: | :--- |
| `Array.map` on unchanged leaf | New JS array | Heap slice alloc | `Vec` + `Rc` clones | Structural sharing / fast path |
| `String.joinWith` small chunks | Rope/flat alloc | `strings.Builder` | `String::with_capacity` | Pre-sized buffer |
| `STArray.push` in loop | Dynamic grow | Slice `append` | `Vec::push` | Avoid boxed `Value` elem |
| `Map.lookup` per ref | Tree walk | Tree walk + iface | `Rc` node traversal | Normalized key fast path |
| `toCodes` per line | `Array.from` | `[]rune` slice | `Vec<i32>` | Operate on slice bounds |

### Indented Code Example

    -- Pure functional accumulator loop
    sumLengths :: [String] -> Int
    sumLengths = foldl' (\acc s -> acc + length s) 0

### Multi-Level Nested Lists

- **Frontend Passes**
  - Lexing and UTF-8 validation
    1. Code-point decoding with `U+FFFD` replacement
    2. Line span indexing without intermediate string copies
  - Parsing and desugaring
    1. Block container state machine
    2. Delimiter stack emphasis resolution
    3. Reference link resolution across forward declarations

- **Middle-End Passes**
  - Dead code elimination and constant folding
  - Known-constructor case-of-known-constructor simplification
  - Arity expansion and uncurrying

- **Backend Codegen**
  - Native Go structs with value receivers for small ADTs
  - Rust `enum` with `Box` only on recursive variants
  - Clean ESM JavaScript without polymorphic helper wrappers

For further reading consult [LLVM Docs](https://llvm.org/docs/), [Go Compiler Internals](https://go.dev/src/cmd/compile/README),
and [Rustc Dev Guide](https://rustc-dev-guide.rust-lang.org/).

## Appendix 1: Concurrent Build Pipeline Patterns (Section 20)

In the **Systems** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (20): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 20

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_20`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`21.` and `22)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Go` -> `go`):

```Go
-- Module 20 verification snippet (Systems)
processNode_20 x =
  if x < 120 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 20

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-2001 | Heading Shift | `## Heading 20` | `<h3>` | [Style](10_style_guide.md) |
| C-2002 | Relative Link | `[Doc](guide_20.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-2003 | External Link | `[Ext](https://example.org/20)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-2004 | Strikeout | `~~old_20~~` | `<del>` | [Changelog](04_changelog.md) |
| C-2005 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 20](assets/fig-20.png "Module 20 structure") and contact
<team-20@helios-docs.example> or <https://docs.helios.example/module/20>.

## Appendix 2: AST Transformation Invariants (Section 21)

In the **Filters** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (21): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 21

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_21`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`22.` and `23)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`PureScript` -> `purescript`):

```PureScript
-- Module 21 verification snippet (Filters)
processNode_21 x =
  if x < 121 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 21

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-2101 | Heading Shift | `## Heading 21` | `<h3>` | [Style](10_style_guide.md) |
| C-2102 | Relative Link | `[Doc](guide_21.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-2103 | External Link | `[Ext](https://example.org/21)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-2104 | Strikeout | `~~old_21~~` | `<del>` | [Changelog](04_changelog.md) |
| C-2105 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 21](assets/fig-21.png "Module 21 structure") and contact
<team-21@helios-docs.example> or <https://docs.helios.example/module/21>.

## Appendix 3: HTML5 Serialization & Escaping Rules (Section 22)

In the **Writer** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (22): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 22

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_22`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`23.` and `24)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`HTML` -> `html`):

```HTML
-- Module 22 verification snippet (Writer)
processNode_22 x =
  if x < 122 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 22

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-2201 | Heading Shift | `## Heading 22` | `<h3>` | [Style](10_style_guide.md) |
| C-2202 | Relative Link | `[Doc](guide_22.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-2203 | External Link | `[Ext](https://example.org/22)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-2204 | Strikeout | `~~old_22~~` | `<del>` | [Changelog](04_changelog.md) |
| C-2205 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 22](assets/fig-22.png "Module 22 structure") and contact
<team-22@helios-docs.example> or <https://docs.helios.example/module/22>.

## Appendix 4: Regression Audit & Fuzzing Corpus (Section 23)

In the **Quality** subsystem, structural invariants are validated across *every* release
candidate using automated differential tests against [upstream Pandoc](https://pandoc.org)
and internal specification documents such as [Architecture](01_architecture.md) and
[API Reference](03_api_reference.md).

> Note (23): Legacy ~~single-pass string emitters~~ cannot support arbitrary AST filters
> like `shiftHeaders` or `rewriteLinks` without reparsing HTML. Keeping a typed recursive
> `Pandoc` AST ensures *exact* round-trip fidelity and clean composability.

### Key Requirements for Module 23

1. Parse ATX (`#`..`######`) and Setext headings with nested *emphasis*, **strong**, and `code_23`.
2. Handle tight and loose nested lists:
   - Validate bullet markers (`-`, `+`, `*`) with `data-section` and `class="shifted"`
   - Validate ordered lists starting at arbitrary integers (`24.` and `25)`)
     - Check inline entities: `&amp;` (&amp;), `&lt;` (&lt;), `&gt;` (&gt;), `&copy;` (&copy;), `&#x2192;` (&#x2192;)
     - Check escaped delimiters: \*not italic\* and \[not a link\] and \backslash\
3. Preserve fenced code blocks with normalized lowercase language classes (`Bash` -> `bash`):

```Bash
-- Module 23 verification snippet (Quality)
processNode_23 x =
  if x < 123 && x > 0
    then "ok:" <> show x
    else "bounds-error"
```

### Verification Matrix 23

| Case ID | Construct | Input Form | Expected Tag | Link |
| :--- | :--- | :---: | :---: | :--- |
| C-2301 | Heading Shift | `## Heading 23` | `<h3>` | [Style](10_style_guide.md) |
| C-2302 | Relative Link | `[Doc](guide_23.md)` | `<a class="doc-link">` | [Cookbook](05_filter_cookbook.md) |
| C-2303 | External Link | `[Ext](https://example.org/23)` | `<a class="ext-link">` | [Spec](https://spec.commonmark.org/) |
| C-2304 | Strikeout | `~~old_23~~` | `<del>` | [Changelog](04_changelog.md) |
| C-2305 | Inline Code | `` `a < b & c` `` | `<code class="inline-code">` | [Security](09_security.md) |

See diagram ![Diagram 23](assets/fig-23.png "Module 23 structure") and contact
<team-23@helios-docs.example> or <https://docs.helios.example/module/23>.
