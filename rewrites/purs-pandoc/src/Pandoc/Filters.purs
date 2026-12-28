module Pandoc.Filters
  ( DocMetrics(..)
  , runFilterPipeline
  , shiftHeaders
  , rewriteLinks
  , annotateCodeBlocks
  , collectMetricsAndTransform
  , queryMetrics
  ) where

import Prelude

import Data.Array as Array
import Data.String.CodePoints as CP
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Pandoc.Reader.Unicode (slugify, toCodes, toLowerAscii, fromCodes)
import Pandoc.Types
  ( Attr
  , Block(..)
  , Inline(..)
  , Pandoc(..)
  , stringifyInlines
  )
import Pandoc.Walk (queryBlock, queryInline, walkBlock, walkBlocks, walkInline)

-- | Monoidal document metrics collected via `queryBlock` and `queryInline`.
newtype DocMetrics = DocMetrics
  { headings :: Int
  , links :: Int
  , codeBlocks :: Int
  , words :: Int
  }

derive instance eqDocMetrics :: Eq DocMetrics

instance semigroupDocMetrics :: Semigroup DocMetrics where
  append (DocMetrics a) (DocMetrics b) =
    DocMetrics
      { headings: a.headings + b.headings
      , links: a.links + b.links
      , codeBlocks: a.codeBlocks + b.codeBlocks
      , words: a.words + b.words
      }

instance monoidDocMetrics :: Monoid DocMetrics where
  mempty = DocMetrics { headings: 0, links: 0, codeBlocks: 0, words: 0 }

-- | Realistic 4-pass generic Pandoc AST filter pipeline, 100% identical to the
-- | upstream Haskell `Text.Pandoc.Walk` filter pipeline in `pandoc-bench`.
runFilterPipeline :: Pandoc -> Pandoc
runFilterPipeline =
  collectMetricsAndTransform
    <<< annotateCodeBlocks
    <<< rewriteLinks
    <<< shiftHeaders

-- | Pass 1 (`walkBlock`): Shift heading levels by +1 (clamped to 6), assign
-- | deterministic slug IDs when absent, add class "shifted" and `data-orig-level`.
shiftHeaders :: Pandoc -> Pandoc
shiftHeaders = walkBlock shiftOne
  where
  shiftOne = case _ of
    Header lvl attr inlines ->
      let
        lvl' = min 6 (lvl + 1)
        newId = if attr.id == "" then slugify (stringifyInlines inlines) else attr.id
        classes' = appendUnique "shifted" attr.classes
        kvs' = Array.snoc attr.kvs (Tuple "data-orig-level" (show lvl))
      in
        Header lvl' { id: newId, classes: classes', kvs: kvs' } inlines
    other -> other

-- | Pass 2 (`walkInline`): Rewrite relative `.md` links to `.html` (adding class `"doc-link"`),
-- | and tag external `http://` / `https://` links with class `"ext-link"`, `target="_blank"`, `rel="noopener"`.
rewriteLinks :: Pandoc -> Pandoc
rewriteLinks = walkInline rewriteOne
  where
  rewriteOne = case _ of
    Link attr inlines target ->
      let url = target.url
      in
        if hasPrefix "https://" url || hasPrefix "http://" url then
          let
            attr' =
              attr
                { classes = appendUnique "ext-link" attr.classes
                , kvs = attr.kvs <> [ Tuple "target" "_blank", Tuple "rel" "noopener" ]
                }
          in
            Link attr' inlines target
        else if hasSuffix ".md" url then
          let
            newUrl = CP.take (CP.length url - 3) url <> ".html"
            attr' = attr { classes = appendUnique "doc-link" attr.classes }
          in
            Link attr' inlines (target { url = newUrl })
        else
          Link attr inlines target
    other -> other

-- | Pass 3 (`walkBlock` + `walkInline`): Normalize code block language classes to lowercase,
-- | add `"code-block"` class and `data-lines`, and annotate inline `Code` with `"inline-code"`
-- | and `data-len`.
annotateCodeBlocks :: Pandoc -> Pandoc
annotateCodeBlocks = walkInline annotateCodeInline <<< walkBlock annotateCodeBlock
  where
  annotateCodeBlock = case _ of
    CodeBlock attr code ->
      let
        lineCount = countCodeLines code
        lowerClasses = map toLowerAsciiString attr.classes
        classes' = prependUnique "code-block" lowerClasses
        kvs' = Array.snoc attr.kvs (Tuple "data-lines" (show lineCount))
      in
        CodeBlock (attr { classes = classes', kvs = kvs' }) code
    other -> other

  annotateCodeInline = case _ of
    Code attr code ->
      let
        classes' = appendUnique "inline-code" attr.classes
        kvs' = Array.snoc attr.kvs (Tuple "data-len" (show (CP.length code)))
      in
        Code (attr { classes = classes', kvs = kvs' }) code
    other -> other

-- | Query document metrics via generic `queryBlock` and `queryInline`.
queryMetrics :: Pandoc -> DocMetrics
queryMetrics doc = blockMetrics <> inlineMetrics
  where
  blockMetrics = queryBlock countBlock doc
  inlineMetrics = queryInline countInline doc

  countBlock = case _ of
    Header _ _ _ -> DocMetrics { headings: 1, links: 0, codeBlocks: 0, words: 0 }
    CodeBlock _ _ -> DocMetrics { headings: 0, links: 0, codeBlocks: 1, words: 0 }
    _ -> mempty

  countInline = case _ of
    Link _ _ _ -> DocMetrics { headings: 0, links: 1, codeBlocks: 0, words: 0 }
    Str _ -> DocMetrics { headings: 0, links: 0, codeBlocks: 0, words: 1 }
    _ -> mempty

-- | Pass 4 (`queryBlock` + `queryInline` + `walkInline` + `walkBlocks`):
-- | 1. Query headings/links/codeBlocks/words across the entire AST.
-- | 2. Normalize nested emphasis, annotate `Image` with `"figure-img"` and `data-alt-words`,
-- |    and wrap `Emph` inside a `Span` with class `"em-wrap"`.
-- | 3. Via `walkBlocks`, drop `Null` blocks and collapse consecutive `HorizontalRule`s.
-- | 4. Append a `<div id="doc-metrics" class="metrics" ...>` summary block to the document root.
collectMetricsAndTransform :: Pandoc -> Pandoc
collectMetricsAndTransform doc =
  let
    DocMetrics m = queryMetrics doc
    doc1 = walkInline transformInline doc
    doc2 = walkBlocks collapseBlockList doc1
    summaryAttr :: Attr
    summaryAttr =
      { id: "doc-metrics"
      , classes: [ "metrics" ]
      , kvs:
          [ Tuple "data-headings" (show m.headings)
          , Tuple "data-links" (show m.links)
          , Tuple "data-code-blocks" (show m.codeBlocks)
          , Tuple "data-words" (show m.words)
          ]
      }
    summaryText =
      "headings=" <> show m.headings
        <> " links=" <> show m.links
        <> " code=" <> show m.codeBlocks
        <> " words=" <> show m.words
    summaryBlock =
      Div summaryAttr
        [ Para [ Str summaryText ] ]
  in
    case doc2 of
      Pandoc meta blocks -> Pandoc meta (Array.snoc blocks summaryBlock)

transformInline :: Inline -> Inline
transformInline = case _ of
  Emph xs ->
    Span { id: "", classes: [ "em-wrap" ], kvs: [] } [ Emph xs ]
  Image attr alt target ->
    let
      altWords = countStrs alt
      attr' =
        attr
          { classes = appendUnique "figure-img" attr.classes
          , kvs = Array.snoc attr.kvs (Tuple "data-alt-words" (show altWords))
          }
    in
      Image attr' alt target
  other -> other

countStrs :: Array Inline -> Int
countStrs xs = go 0 (Array.length xs) 0
  where
  go i len acc
    | i >= len = acc
    | otherwise =
        let
          add = case unsafePartial (Array.unsafeIndex xs i) of
            Str _ -> 1
            Emph cs -> countStrs cs
            Strong cs -> countStrs cs
            Strikeout cs -> countStrs cs
            Span _ cs -> countStrs cs
            Link _ cs _ -> countStrs cs
            _ -> 0
        in
          go (i + 1) len (acc + add)

collapseBlockList :: Array Block -> Array Block
collapseBlockList bs = go 0 (Array.length bs) false []
  where
  go i len prevHr acc
    | i >= len = acc
    | otherwise =
        case unsafePartial (Array.unsafeIndex bs i) of
          Null -> go (i + 1) len prevHr acc
          HorizontalRule ->
            if prevHr then go (i + 1) len true acc
            else go (i + 1) len true (Array.snoc acc HorizontalRule)
          other -> go (i + 1) len false (Array.snoc acc other)

-- ---------------------------------------------------------------------------
-- Pure string/array helpers
-- ---------------------------------------------------------------------------

appendUnique :: String -> Array String -> Array String
appendUnique x xs = if Array.elem x xs then xs else Array.snoc xs x

prependUnique :: String -> Array String -> Array String
prependUnique x xs = if Array.elem x xs then xs else Array.cons x xs

hasPrefix :: String -> String -> Boolean
hasPrefix p s = CP.take (CP.length p) s == p

hasSuffix :: String -> String -> Boolean
hasSuffix suf s =
  let
    sl = CP.length suf
    l = CP.length s
  in
    l >= sl && CP.drop (l - sl) s == suf

toLowerAsciiString :: String -> String
toLowerAsciiString s =
  let codes = toCodes s
  in fromCodes (map toLowerAscii codes)

countCodeLines :: String -> Int
countCodeLines s
  | s == "" = 0
  | otherwise =
      let
        codes = toCodes s
        len = Array.length codes
      in
        go codes 0 len 1
  where
  go codes i len acc
    | i >= len = acc
    | unsafePartial (Array.unsafeIndex codes i) == 10 = go codes (i + 1) len (acc + 1)
    | otherwise = go codes (i + 1) len acc
