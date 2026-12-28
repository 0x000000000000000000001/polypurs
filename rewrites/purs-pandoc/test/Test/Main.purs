module Test.Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console as Console
import Effect.Ref as Ref
import Node.Process as Process
import Pandoc
  ( Block(..)
  , DocMetrics(..)
  , Format(..)
  , Inline(..)
  , ListNumberDelim(..)
  , ListNumberStyle(..)
  , Pandoc(..)
  , emptyMeta
  , markdownToFilteredHtml
  , markdownToHtml
  , nullAttr
  , query
  , queryBlock
  , queryInline
  , queryMetrics
  , readCommonMark
  , runFilterPipeline
  , shiftHeaders
  , rewriteLinks
  , annotateCodeBlocks
  , collectMetricsAndTransform
  , stringifyBlocks
  , stringifyInlines
  , walk
  , walkBlock
  , walkBlocks
  , walkInline
  , walkInlines
  , writeHtml5String
  )
import Pandoc.Reader.Entities (decodeNumericCodePoint, lookupEntity, unescapeString)
import Pandoc.Reader.Unicode (normalizeRefLabel, slugify)

main :: Effect Unit
main = do
  passedRef <- Ref.new 0
  failedRef <- Ref.new 0

  let
    assertEq :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
    assertEq name expected actual =
      if expected == actual then
        Ref.modify_ (_ + 1) passedRef
      else do
        Ref.modify_ (_ + 1) failedRef
        Console.error ("FAIL: " <> name)
        Console.error ("  expected: " <> show expected)
        Console.error ("  actual:   " <> show actual)

    assertContains :: String -> String -> String -> Effect Unit
    assertContains name needle haystack =
      if String.contains (String.Pattern needle) haystack then
        Ref.modify_ (_ + 1) passedRef
      else do
        Ref.modify_ (_ + 1) failedRef
        Console.error ("FAIL: " <> name)
        Console.error ("  expected substring: " <> show needle)
        Console.error ("  actual:             " <> show haystack)

  -- 1. Entities & Unicode helpers
  assertEq "entity amp" (Just 38) (lookupEntity "amp")
  assertEq "entity lt" (Just 60) (lookupEntity "lt")
  assertEq "entity gt" (Just 62) (lookupEntity "gt")
  assertEq "entity quot" (Just 34) (lookupEntity "quot")
  assertEq "entity mdash" (Just 0x2014) (lookupEntity "mdash")
  assertEq "entity ndash" (Just 0x2013) (lookupEntity "ndash")
  assertEq "entity copy" (Just 0x00A9) (lookupEntity "copy")
  assertEq "entity lambda" (Just 0x03BB) (lookupEntity "lambda")
  assertEq "entity rarr" (Just 0x2192) (lookupEntity "rarr")
  assertEq "entity unknown" Nothing (lookupEntity "nonexistentEntity")
  assertEq "numeric entity zero -> FFFD" 0xFFFD (decodeNumericCodePoint 0)
  assertEq "numeric entity surrogate -> FFFD" 0xFFFD (decodeNumericCodePoint 0xD800)
  assertEq "numeric entity overflow -> FFFD" 0xFFFD (decodeNumericCodePoint 0x110000)
  assertEq "numeric entity valid" 0x2192 (decodeNumericCodePoint 0x2192)
  assertEq "unescape" "a & b *c* \x2014 \x00A9 \x2192" (unescapeString "a &amp; b \\*c\\* &mdash; &#169; &#x2192;")
  assertEq "normalizeRefLabel" "foo bar" (normalizeRefLabel "  FOO\n\t  Bar  ")
  assertEq "slugify" "hello-world-2026" (slugify "Hello, World! (2026)")
  assertEq "slugify slash & underscore" "c-rust-v20" (slugify "C++ / Rust_v2.0!")
  assertEq "slugify empty" "section" (slugify "!!!")

  -- 2. Headings (ATX & Setext)
  assertEq "ATX h1" "<h1>Hello World</h1>" (markdownToHtml "# Hello World\n")
  assertEq "ATX h3 closing hashes" "<h3>Title</h3>" (markdownToHtml "### Title ###  \n")
  assertEq "ATX h6" "<h6>Deep</h6>" (markdownToHtml "###### Deep\n")
  assertEq "ATX 7 hashes is para" "<p>####### Not heading</p>" (markdownToHtml "####### Not heading\n")
  assertEq "Setext h1" "<h1>Main Title</h1>" (markdownToHtml "Main Title\n==========\n")
  assertEq "Setext h2" "<h2>Sub Title</h2>" (markdownToHtml "Sub Title\n---------\n")

  -- 3. Paragraphs, emphasis, strong, strikeout, rule-of-3, code spans
  assertEq "Para emph strong strikeout"
    "<p>Hello <em>world</em> and <strong>bold</strong> and <del>old</del>.</p>"
    (markdownToHtml "Hello *world* and **bold** and ~~old~~.\n")
  assertEq "Nested emph and strong"
    "<p><strong>bold with <em>italic</em> inside</strong></p>"
    (markdownToHtml "**bold with *italic* inside**\n")
  assertEq "Triple asterisk"
    "<p><em><strong>both</strong></em></p>"
    (markdownToHtml "***both***\n")
  assertEq "Intraword underscore stays literal"
    "<p>foo_bar_baz</p>"
    (markdownToHtml "foo_bar_baz\n")
  assertEq "Inline code escaping"
    "<p>Use <code>a &lt; b &amp;&amp; c &gt; d</code> here.</p>"
    (markdownToHtml "Use `a < b && c > d` here.\n")
  assertEq "Inline code preserves quotes"
    "<p><code>class=\"x\"</code></p>"
    (markdownToHtml "`class=\"x\"`\n")
  assertEq "Double backtick code span"
    "<p><code>foo ` bar</code></p>"
    (markdownToHtml "`` foo ` bar ``\n")
  assertEq "Hard and soft breaks"
    "<p>line1<br />\nline2<br />\nline3 line4</p>"
    (markdownToHtml "line1  \nline2\\\nline3\nline4\n")
  assertEq "Backslash escapes"
    "<p>*not italic* [not link] \\backslash</p>"
    (markdownToHtml "\\*not italic\\* \\[not link\\] \\\\backslash\n")

  -- 4. Code blocks (fenced backtick, tilde, indented)
  assertEq "Fenced code with lang & blaze quote escaping"
    "<pre class=\"rust\"><code>fn main() {\n    println!(&quot;hi&quot;);\n}</code></pre>"
    (markdownToHtml "```rust\nfn main() {\n    println!(\"hi\");\n}\n```\n")
  assertEq "Fenced tilde code with apostrophe escaping"
    "<pre class=\"haskell\"><code>f = foldl&#39; (+) 0</code></pre>"
    (markdownToHtml "~~~haskell\nf = foldl' (+) 0\n~~~\n")
  assertEq "Indented code block"
    "<pre><code>x = 1\ny = 2</code></pre>"
    (markdownToHtml "    x = 1\n    y = 2\n")

  -- 5. Lists (tight vs loose, bullet, ordered, nested)
  assertEq "Tight bullet list"
    "<ul>\n<li>one</li>\n<li>two</li>\n</ul>"
    (markdownToHtml "- one\n- two\n")
  assertEq "Loose bullet list"
    "<ul>\n<li><p>one</p></li>\n<li><p>two</p></li>\n</ul>"
    (markdownToHtml "- one\n\n- two\n")
  assertEq "Ordered list with start"
    "<ol start=\"3\" type=\"1\">\n<li>third</li>\n<li>fourth</li>\n</ol>"
    (markdownToHtml "3. third\n4. fourth\n")
  assertEq "Nested bullet inside ordered"
    "<ol type=\"1\">\n<li>outer\n<ul>\n<li>inner</li>\n</ul></li>\n</ol>"
    (markdownToHtml "1. outer\n   - inner\n")
  assertEq "Tight list AST uses Plain"
    true
    (Pandoc emptyMeta [ BulletList [ [ Plain [ Str "a" ] ], [ Plain [ Str "b" ] ] ] ] == readCommonMark "- a\n- b\n")
  assertEq "Ordered list AST attributes"
    true
    (Pandoc emptyMeta [ OrderedList { start: 5, numberStyle: Decimal, numberDelim: OneParen } [ [ Plain [ Str "x" ] ] ] ] == readCommonMark "5) x\n")

  -- 6. Blockquote, lazy continuation, thematic break, raw HTML
  assertEq "Nested blockquote"
    "<blockquote>\n<p>Outer</p>\n<blockquote>\n<p>Inner</p>\n</blockquote>\n</blockquote>"
    (markdownToHtml "> Outer\n>\n> > Inner\n")
  assertEq "Blockquote lazy continuation"
    "<blockquote>\n<p>line one line two</p>\n</blockquote>"
    (markdownToHtml "> line one\nline two\n")
  assertEq "Horizontal rule"
    "<hr />"
    (markdownToHtml "---\n")
  assertEq "Raw HTML inline"
    "<p>Press <kbd>Ctrl</kbd>+<kbd>C</kbd>.</p>"
    (markdownToHtml "Press <kbd>Ctrl</kbd>+<kbd>C</kbd>.\n")
  assertEq "Raw HTML block"
    "<!-- comment -->"
    (markdownToHtml "<!-- comment -->\n")

  -- 7. Links, reference links (full/collapsed/shortcut), autolinks, images
  assertEq "Inline link with title"
    "<p><a href=\"https://example.com\" title=\"Ex\">Example</a></p>"
    (markdownToHtml "[Example](https://example.com \"Ex\")\n")
  assertEq "Full reference link (case-insensitive)"
    "<p>See <a href=\"guide.md\" title=\"Guide\">the guide</a>.</p>"
    (markdownToHtml "See [the guide][G].\n\n[g]: guide.md \"Guide\"\n")
  assertEq "Collapsed & shortcut reference links"
    "<p><a href=\"a.md\">RefA</a> and <a href=\"b.md\">RefB</a></p>"
    (markdownToHtml "[RefA][] and [RefB]\n\n[refa]: a.md\n[refb]: b.md\n")
  assertEq "Autolink URI (nullAttr)"
    "<p><a href=\"https://pandoc.org\">https://pandoc.org</a></p>"
    (markdownToHtml "<https://pandoc.org>\n")
  assertEq "Autolink email (nullAttr)"
    "<p><a href=\"mailto:dev@example.org\">dev@example.org</a></p>"
    (markdownToHtml "<dev@example.org>\n")
  assertEq "Image with title and alt"
    "<p><img src=\"img.png\" title=\"Cap\" alt=\"diagram alt\" /></p>"
    (markdownToHtml "![diagram alt](img.png \"Cap\")\n")

  -- 8. GFM Pipe Table (alignments, escaped pipes, short row padding)
  let tableMd = "| Name | Op | Score |\n| :--- | :---: | ---: |\n| Alice | `a \\| b` | 42 |\n| Bob | `x` |\n"
  let tableHtml = markdownToHtml tableMd
  assertContains "Table thead" "<thead>" tableHtml
  assertContains "Table align left" "<th style=\"text-align: left;\">Name</th>" tableHtml
  assertContains "Table align center" "<th style=\"text-align: center;\">Op</th>" tableHtml
  assertContains "Table align right" "<th style=\"text-align: right;\">Score</th>" tableHtml
  assertContains "Table escaped pipe" "<code>a | b</code>" tableHtml
  assertContains "Table short row padded" "<td style=\"text-align: right;\"></td>" tableHtml

  -- 9. Generic Walk & 4-Pass Filter Pipeline
  let sampleMd = "# Intro\n\nSee [Guide](docs/guide.md) and [Site](https://example.com) with *note* and `code` and ![A B](fig.png \"T\").\n\n```Haskell\nmain = pure ()\n```\n\n---\n\n---\n"
  let sampleDoc = readCommonMark sampleMd
  let DocMetrics m = queryMetrics sampleDoc
  assertEq "queryMetrics headings" 1 m.headings
  assertEq "queryMetrics links" 2 m.links
  assertEq "queryMetrics codeBlocks" 1 m.codeBlocks
  assertEq "queryMetrics words" 12 m.words

  let filteredHtml = markdownToFilteredHtml sampleMd
  assertContains "Pass 1 shifted header (class, kvs, id order)" "<h2 class=\"shifted\" data-orig-level=\"1\" id=\"intro\">Intro</h2>" filteredHtml
  assertContains "Pass 2 relative md->html" "href=\"docs/guide.html\" class=\"doc-link\"" filteredHtml
  assertContains "Pass 2 external link" "class=\"ext-link\" target=\"_blank\" rel=\"noopener\"" filteredHtml
  assertContains "Pass 3 code block annotated" "<pre class=\"code-block haskell\" data-lines=\"1\">" filteredHtml
  assertContains "Pass 3 inline code annotated" "<code class=\"inline-code\" data-len=\"4\">code</code>" filteredHtml
  assertContains "Pass 4 em-wrap" "<span class=\"em-wrap\"><em>note</em></span>" filteredHtml
  assertContains "Pass 4 figure-img attr order" "<img src=\"fig.png\" title=\"T\" class=\"figure-img\" data-alt-words=\"2\" alt=\"A B\" />" filteredHtml
  assertContains "Pass 4 doc-metrics div" "<div id=\"doc-metrics\" class=\"metrics\" data-headings=\"1\" data-links=\"2\" data-code-blocks=\"1\" data-words=\"12\">" filteredHtml
  assertEq "Pass 4 collapses consecutive HorizontalRules"
    false
    (String.contains (String.Pattern "<hr />\n<hr />") filteredHtml)

  -- Individual pass checks
  assertContains "shiftHeaders clamps h6" "<h6 class=\"shifted\" data-orig-level=\"6\" id=\"deep\">Deep</h6>" (writeHtml5String (shiftHeaders (readCommonMark "###### Deep\n")))
  assertContains "rewriteLinks keeps external .md" "href=\"https://raw.example/a.md\" class=\"ext-link\"" (writeHtml5String (rewriteLinks (readCommonMark "[x](https://raw.example/a.md)\n")))
  assertContains "annotateCodeBlocks line count 3" "data-lines=\"3\"" (writeHtml5String (annotateCodeBlocks (readCommonMark "```go\na\nb\nc\n```\n")))
  assertContains "collectMetricsAndTransform standalone" "id=\"doc-metrics\"" (writeHtml5String (collectMetricsAndTransform (readCommonMark "hello world\n")))

  -- 10. Walkable class + direct combinators + stringify
  let
    ast = Pandoc emptyMeta
      [ BlockQuote [ Para [ Str "a", Space, Emph [ Str "b" ] ], Null, HorizontalRule, HorizontalRule ]
      , RawBlock (Format "html") "<div>x</div>"
      ]
    ast2 = walkInline (\il -> case il of
      Str "b" -> Str "B"
      x -> x) ast
    ast3 = walkBlocks (Array.filter (_ /= Null)) ast2
    ast4 = walkBlock (\b -> case b of
      Para xs -> Plain xs
      x -> x) ast3
    ast5 = walkInlines (\xs -> Array.snoc xs (Str "!")) (Pandoc emptyMeta [ Para [ Str "hi" ] ])
    -- Exercise polymorphic Walkable class `walk` and `query`
    walkedViaClass :: Pandoc
    walkedViaClass = walk (\il -> case il of
      Str "hi" -> Str "HI"
      x -> x) (Pandoc emptyMeta [ Para [ Str "hi" ] ])
    queriedViaClass :: Array String
    queriedViaClass = query (\il -> case il of
      Str s -> [ s ]
      _ -> []) walkedViaClass
    queriedBlocks :: Array Int
    queriedBlocks = queryBlock (\b -> case b of
      Header lvl _ _ -> [ lvl ]
      _ -> []) (readCommonMark "# A\n\n## B\n")
    queriedInlines :: Array String
    queriedInlines = queryInline (\il -> case il of
      Code _ s -> [ s ]
      _ -> []) (readCommonMark "a `x` and `y`")
  assertEq "walk pipeline AST"
    "<blockquote>\na <em>B</em>\n<hr />\n<hr />\n</blockquote>\n<div>x</div>"
    (writeHtml5String ast4)
  assertEq "walkInlines appends Str" "<p>hi!</p>" (writeHtml5String ast5)
  assertEq "Walkable class walk + query" [ "HI" ] queriedViaClass
  assertEq "queryBlock header levels" [ 1, 2 ] queriedBlocks
  assertEq "queryInline code spans" [ "x", "y" ] queriedInlines
  assertEq "stringifyInlines" "hello world" (stringifyInlines [ Str "hello", Space, Emph [ Str "world" ] ])
  assertEq "stringifyBlocks" "one two" (stringifyBlocks [ Para [ Str "one" ], Para [ Str "two" ] ])
  assertEq "runFilterPipeline idempotent metrics structure"
    true
    (String.contains (String.Pattern "headings=0 links=0 code=0 words=1") (writeHtml5String (runFilterPipeline (Pandoc emptyMeta [ Div nullAttr [ Para [ Str "ok" ] ] ]))))

  -- Unused Tuple suppression via explicit Attr kv check
  assertEq "Attr kv roundtrip"
    "<div data-k=\"v\">\n<p>hi</p>\n</div>"
    (writeHtml5String (Pandoc emptyMeta [ Div { id: "", classes: [], kvs: [ Tuple "data-k" "v" ] } [ Para [ Str "hi" ] ] ]))

  passed <- Ref.read passedRef
  failed <- Ref.read failedRef
  Console.log ("purs-pandoc tests: " <> show passed <> " passed, " <> show failed <> " failed")
  when (failed > 0) (Process.exit' 1)
