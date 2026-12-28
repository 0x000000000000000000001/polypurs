# purs-pandoc

A 100% pure, zero-FFI PureScript rewrite of [`jgm/pandoc`](https://github.com/jgm/pandoc) scoped to **Markdown/CommonMark -> Pandoc AST -> generic multi-pass AST filters -> HTML5**, verified for 100% byte-for-byte HTML5 output parity against upstream Haskell `pandoc-3.15` compiled with GHC 9.10.3 `-O2`.

## Architecture

- [`src/Pandoc/Types.purs`](src/Pandoc/Types.purs): Faithful recursive Pandoc AST (`Pandoc`, `Meta`, `MetaValue`, `Attr`, `Target`, `Block` including `Plain`, `Para`, `LineBlock`, `CodeBlock`, `RawBlock`, `BlockQuote`, `OrderedList`, `BulletList`, `DefinitionList`, `Header`, `HorizontalRule`, `Table`, `Figure`, `Div`, `Null`; `Inline` including `Str`, `Emph`, `Underline`, `Strong`, `Strikeout`, `Superscript`, `Subscript`, `SmallCaps`, `Quoted`, `Cite`, `Code`, `Space`, `SoftBreak`, `LineBreak`, `Math`, `RawInline`, `Link`, `Image`, `Note`, `Span`) plus `stringifyInlines`/`stringifyBlocks`.
- [`src/Pandoc/Walk.purs`](src/Pandoc/Walk.purs): Generic `Walkable` typeclass (`walk`, `query`) and direct combinators (`walkBlock`, `walkBlocks`, `walkInline`, `walkInlines`, `queryBlock`, `queryInline`) matching upstream `Text.Pandoc.Walk` bottom-up transformation and top-down monoidal query semantics across all blocks, inlines, tables, figures, lists, citations, and metadata.
- [`src/Pandoc/Reader/Unicode.purs`](src/Pandoc/Reader/Unicode.purs), [`src/Pandoc/Reader/Entities.purs`](src/Pandoc/Reader/Entities.purs), [`src/Pandoc/Reader/Scanner.purs`](src/Pandoc/Reader/Scanner.purs), [`src/Pandoc/Reader/Inlines.purs`](src/Pandoc/Reader/Inlines.purs), [`src/Pandoc/Reader/CommonMark.purs`](src/Pandoc/Reader/CommonMark.purs): Pure CommonMark 0.31.2 + GFM (`Ext_raw_html`, `Ext_pipe_tables`, `Ext_strikeout`) parser building the full recursive `Pandoc` AST directly (ATX/Setext headings, fenced/indented code blocks, blockquotes with lazy continuation, tight vs. loose bullet and ordered lists, thematic breaks, HTML blocks/inlines, delimiter-stack emphasis/strong/strikethrough, inline and reference links/images, autolinks, code spans, backslash escapes, HTML5 named and numeric entities, GFM pipe tables with column alignments and escaped pipes, and `Str`/`Space` tokenization).
- [`src/Pandoc/Filters.purs`](src/Pandoc/Filters.purs): Realistic 4-pass generic AST filter pipeline identical to the Haskell `Text.Pandoc.Walk` pipeline:
  1. `shiftHeaders` (`walkBlock`): shifts heading levels by +1 (clamped to 6), assigns deterministic ASCII slug IDs, adds `class="shifted"` and `data-orig-level`.
  2. `rewriteLinks` (`walkInline`): rewrites relative `.md` links to `.html` (`class="doc-link"`) and annotates external `http://`/`https://` links with `class="ext-link" target="_blank" rel="noopener"`.
  3. `annotateCodeBlocks` (`walkBlock` + `walkInline`): lowercases code block language classes, prepends `code-block`, records `data-lines`, and annotates inline `Code` with `inline-code` and `data-len`.
  4. `collectMetricsAndTransform` (`queryBlock` + `queryInline` + `walkInline` + `walkBlocks`): queries document metrics (`headings`, `links`, `codeBlocks`, `words`) via a custom `Monoid`, wraps `Emph` in `<span class="em-wrap">`, annotates `Image` with `figure-img` and `data-alt-words`, collapses consecutive `HorizontalRule`s / drops `Null` blocks, and appends `<div id="doc-metrics" class="metrics" ...>`.
- [`src/Pandoc/Writer/Html.purs`](src/Pandoc/Writer/Html.purs): Canonical HTML5 serializer matching upstream `Text.Pandoc.Writers.HTML.writeHtml5String` (`NoHighlighting`, `WrapNone`) byte-for-byte, including exact attribute ordering and `blaze-html` context-aware escaping.
- [`src/Pandoc.purs`](src/Pandoc.purs), [`src/Main.purs`](src/Main.purs): Public API facade and CLI (`render [--no-filters] <file>` and `bench [--iters N] [--no-filters] <files...>`).
- [`test/Test/Main.purs`](test/Test/Main.purs): 86 unit tests covering entities, Unicode helpers, block/inline parsing, GFM pipe tables, `Walkable` combinators, all 4 filter passes, and HTML5 serialization.
- [`fixtures/`](fixtures/): 12 realistic technical Markdown documents (142.8 KB total).

## Usage

```bash
spago build
spago test
./test.sh
```

## Verified 4-Way Byte-for-Byte Parity and Initial Apple M4 Timings

Verified 100% byte-for-byte HTML5 parity (`diff -u` empty across all 12 fixtures in both `--no-filters` and 4-pass filtered modes, 96/96 renders identical) and exact bench signature parity (`chars=3648230`, `checksum=5619766`) against upstream Haskell `pandoc-3.15` compiled with GHC 9.10.3 `-O2` (`NoHighlighting`, `WrapNone`).

### Workload A: In-process full pipeline (10 iterations x 12 docs = 1.43 MB Markdown -> Pandoc AST -> 4-pass filters -> 3.65 MB HTML5, 7-round median)

| Target | Loop Median (ms) | Min (ms) | Max (ms) | Wall Median (ms) | Speedup vs GHC `-O2` |
| --- | ---: | ---: | ---: | ---: | ---: |
| GHC 9.10.3 `-O2` (`pandoc-3.15`) | 832.94 | 729.58 | 977.44 | 854.60 | 1.00x |
| `purjs` (`3ed208a`, Node V8) | 350.00 | 324.00 | 409.00 | 434.01 | 2.38x |
| `gopurs` (`cb7e3d71`, Go arm64) | 198.00 | 184.00 | 303.00 | 201.64 | 4.21x |
| `purust` (`044473d`, Rust arm64) | 137.00 | 136.00 | 138.00 | 139.89 | 6.08x |

### Workload B: End-to-end single-file CLI render (`fixtures/01_architecture.md`, 12.7 KB, 7-round median wall time)

| Target | Wall Median (ms) | Min (ms) | Max (ms) |
| --- | ---: | ---: | ---: |
| GHC 9.10.3 `-O2` (`pandoc-bench`) | 23.45 | 23.12 | 34.08 |
| `purjs` (`3ed208a`, Node V8) | 63.96 | 62.78 | 67.72 |
| `gopurs` (`cb7e3d71`, Go arm64) | 4.58 | 4.53 | 4.65 |
| `purust` (`044473d`, Rust arm64) | 3.59 | 3.51 | 3.75 |
