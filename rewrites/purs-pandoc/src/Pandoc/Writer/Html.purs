module Pandoc.Writer.Html
  ( writeHtml5String
  , escapeHtmlText
  , escapeHtmlAttr
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Pandoc.Reader.Unicode (sliceCodes, toCodes)
import Pandoc.Types
  ( Alignment(..)
  , Attr
  , Block(..)
  , Cell
  , ColSpec
  , Format(..)
  , Inline(..)
  , ListNumberStyle(..)
  , Pandoc(..)
  , QuoteType(..)
  , TableRow
  , TableBody
  , stringifyInlines
  )

-- | Render a Pandoc AST to HTML5 matching upstream Haskell `Text.Pandoc.Writers.HTML.writeHtml5String`.
writeHtml5String :: Pandoc -> String
writeHtml5String (Pandoc _ blocks) = ST.run do
  buf <- STArray.new
  renderBlockList buf blocks
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)

emit :: forall r. STArray r String -> String -> ST r Unit
emit buf s = void (STArray.push s buf)

renderBlockList :: forall r. STArray r String -> Array Block -> ST r Unit
renderBlockList buf blocks = do
  let len = Array.length blocks
  firstRef <- Ref.new true
  ST.for 0 len \i -> do
    let blk = unsafePartial (Array.unsafeIndex blocks i)
    case blk of
      Null -> pure unit
      _ -> do
        isFirst <- Ref.read firstRef
        when (not isFirst) (emit buf "\n")
        void (Ref.write false firstRef)
        renderBlock buf blk

renderBlock :: forall r. STArray r String -> Block -> ST r Unit
renderBlock buf = case _ of
  Null -> pure unit
  Plain inlines -> renderInlines buf inlines
  Para inlines -> do
    emit buf "<p>"
    renderInlines buf inlines
    emit buf "</p>"
  LineBlock lines -> do
    emit buf "<div class=\"line-block\">"
    let n = Array.length lines
    ST.for 0 n \i -> do
      renderInlines buf (unsafePartial (Array.unsafeIndex lines i))
      when (i + 1 < n) (emit buf "<br />\n")
    emit buf "</div>"
  CodeBlock attr code -> do
    emit buf "<pre"
    renderAttr buf attr
    emit buf "><code>"
    emitEscapedBlaze buf code
    emit buf "</code></pre>"
  RawBlock (Format fmt) raw ->
    when (fmt == "html" || fmt == "html5" || fmt == "html4") (emit buf raw)
  BlockQuote bs -> do
    emit buf "<blockquote>\n"
    renderBlockList buf bs
    when (not (Array.null bs)) (emit buf "\n")
    emit buf "</blockquote>"
  BulletList items -> do
    emit buf "<ul>\n"
    ST.for 0 (Array.length items) \i -> do
      renderListItem buf (unsafePartial (Array.unsafeIndex items i))
      emit buf "\n"
    emit buf "</ul>"
  OrderedList la items -> do
    emit buf "<ol"
    when (la.start /= 1) do
      emit buf " start=\""
      emit buf (show la.start)
      emit buf "\""
    case olTypeAttr la.numberStyle of
      Just t -> do
        emit buf " type=\""
        emit buf t
        emit buf "\""
      Nothing -> pure unit
    emit buf ">\n"
    ST.for 0 (Array.length items) \i -> do
      renderListItem buf (unsafePartial (Array.unsafeIndex items i))
      emit buf "\n"
    emit buf "</ol>"
  DefinitionList defs -> do
    emit buf "<dl>\n"
    ST.for 0 (Array.length defs) \i -> do
      let Tuple term bodies = unsafePartial (Array.unsafeIndex defs i)
      emit buf "<dt>"
      renderInlines buf term
      emit buf "</dt>\n"
      ST.for 0 (Array.length bodies) \j -> do
        emit buf "<dd>"
        renderBlockList buf (unsafePartial (Array.unsafeIndex bodies j))
        emit buf "</dd>\n"
    emit buf "</dl>"
  Header lvl attr inlines -> do
    let tag = "h" <> show lvl
    emit buf "<"
    emit buf tag
    renderHeaderAttr buf attr
    emit buf ">"
    renderInlines buf inlines
    emit buf "</"
    emit buf tag
    emit buf ">"
  HorizontalRule ->
    emit buf "<hr />"
  Table attr cap colSpecs th tbs tf ->
    renderTable buf attr cap.body colSpecs th.rows tbs tf.rows
  Figure attr cap bs -> do
    emit buf "<figure"
    renderAttr buf attr
    emit buf ">\n"
    renderBlockList buf bs
    when (not (Array.null cap.body)) do
      emit buf "\n<figcaption>"
      renderBlockList buf cap.body
      emit buf "</figcaption>"
    emit buf "\n</figure>"
  Div attr bs -> do
    emit buf "<div"
    renderAttr buf attr
    emit buf ">\n"
    renderBlockList buf bs
    when (not (Array.null bs)) (emit buf "\n")
    emit buf "</div>"

renderListItem :: forall r. STArray r String -> Array Block -> ST r Unit
renderListItem buf blocks = do
  emit buf "<li>"
  let n = Array.length blocks
  if n == 0 then
    pure unit
  else if n == 1 then
    case unsafePartial (Array.unsafeIndex blocks 0) of
      Plain inlines -> renderInlines buf inlines
      other -> do
        renderBlock buf other
  else do
    renderBlockList buf blocks
  emit buf "</li>"

olTypeAttr :: ListNumberStyle -> Maybe String
olTypeAttr = case _ of
  Decimal -> Just "1"
  LowerAlpha -> Just "a"
  UpperAlpha -> Just "A"
  LowerRoman -> Just "i"
  UpperRoman -> Just "I"
  _ -> Nothing

renderTable
  :: forall r
   . STArray r String
  -> Attr
  -> Array Block
  -> Array ColSpec
  -> Array TableRow
  -> Array TableBody
  -> Array TableRow
  -> ST r Unit
renderTable buf attr capBlocks colSpecs headRows bodies footRows = do
  emit buf "<table"
  renderAttr buf attr
  emit buf ">\n"
  when (not (Array.null capBlocks)) do
    emit buf "<caption>"
    renderBlockList buf capBlocks
    emit buf "</caption>\n"
  when (not (Array.null headRows)) do
    emit buf "<thead>\n"
    ST.for 0 (Array.length headRows) \i -> do
      renderTableRow buf true colSpecs (unsafePartial (Array.unsafeIndex headRows i))
      emit buf "\n"
    emit buf "</thead>\n"
  ST.for 0 (Array.length bodies) \bi -> do
    let tb = unsafePartial (Array.unsafeIndex bodies bi)
    when (not (Array.null tb.bodyRows) || not (Array.null tb.headRows)) do
      emit buf "<tbody>\n"
      ST.for 0 (Array.length tb.headRows) \ri -> do
        renderTableRow buf true colSpecs (unsafePartial (Array.unsafeIndex tb.headRows ri))
        emit buf "\n"
      ST.for 0 (Array.length tb.bodyRows) \ri -> do
        renderTableRow buf false colSpecs (unsafePartial (Array.unsafeIndex tb.bodyRows ri))
        emit buf "\n"
      emit buf "</tbody>\n"
  when (not (Array.null footRows)) do
    emit buf "<tfoot>\n"
    ST.for 0 (Array.length footRows) \i -> do
      renderTableRow buf false colSpecs (unsafePartial (Array.unsafeIndex footRows i))
      emit buf "\n"
    emit buf "</tfoot>\n"
  emit buf "</table>"

renderTableRow :: forall r. STArray r String -> Boolean -> Array ColSpec -> TableRow -> ST r Unit
renderTableRow buf isHead colSpecs row = do
  emit buf "<tr"
  renderAttr buf row.attr
  emit buf ">\n"
  let cellTag = if isHead then "th" else "td"
  ST.for 0 (Array.length row.cells) \ci -> do
    let cell = unsafePartial (Array.unsafeIndex row.cells ci)
    let colAlign = case Array.index colSpecs ci of
          Just cs -> cs.alignment
          Nothing -> AlignDefault
    let effAlign = if cell.alignment == AlignDefault then colAlign else cell.alignment
    renderTableCell buf cellTag effAlign cell
    emit buf "\n"
  emit buf "</tr>"

renderTableCell :: forall r. STArray r String -> String -> Alignment -> Cell -> ST r Unit
renderTableCell buf tag align cell = do
  emit buf "<"
  emit buf tag
  case alignStyle align of
    Just st -> do
      emit buf " style=\"text-align: "
      emit buf st
      emit buf ";\""
    Nothing -> pure unit
  renderAttr buf cell.attr
  emit buf ">"
  renderBlockList buf cell.blocks
  emit buf "</"
  emit buf tag
  emit buf ">"

alignStyle :: Alignment -> Maybe String
alignStyle = case _ of
  AlignLeft -> Just "left"
  AlignRight -> Just "right"
  AlignCenter -> Just "center"
  AlignDefault -> Nothing

-- ---------------------------------------------------------------------------
-- Inline rendering
-- ---------------------------------------------------------------------------

renderInlines :: forall r. STArray r String -> Array Inline -> ST r Unit
renderInlines buf xs =
  ST.for 0 (Array.length xs) \i ->
    renderInline buf (unsafePartial (Array.unsafeIndex xs i))

renderInline :: forall r. STArray r String -> Inline -> ST r Unit
renderInline buf = case _ of
  Str s -> emitEscapedText buf s
  Space -> emit buf " "
  SoftBreak -> emit buf " "
  LineBreak -> emit buf "<br />\n"
  Emph xs -> do
    emit buf "<em>"
    renderInlines buf xs
    emit buf "</em>"
  Underline xs -> do
    emit buf "<u>"
    renderInlines buf xs
    emit buf "</u>"
  Strong xs -> do
    emit buf "<strong>"
    renderInlines buf xs
    emit buf "</strong>"
  Strikeout xs -> do
    emit buf "<del>"
    renderInlines buf xs
    emit buf "</del>"
  Superscript xs -> do
    emit buf "<sup>"
    renderInlines buf xs
    emit buf "</sup>"
  Subscript xs -> do
    emit buf "<sub>"
    renderInlines buf xs
    emit buf "</sub>"
  SmallCaps xs -> do
    emit buf "<span class=\"smallcaps\">"
    renderInlines buf xs
    emit buf "</span>"
  Quoted SingleQuote xs -> do
    emit buf "\x2018"
    renderInlines buf xs
    emit buf "\x2019"
  Quoted DoubleQuote xs -> do
    emit buf "\x201C"
    renderInlines buf xs
    emit buf "\x201D"
  Cite _ xs -> do
    emit buf "<span class=\"citation\">"
    renderInlines buf xs
    emit buf "</span>"
  Code attr s -> do
    emit buf "<code"
    renderAttr buf attr
    emit buf ">"
    emitEscapedText buf s
    emit buf "</code>"
  Math _ s -> do
    emit buf "<span class=\"math\">"
    emitEscapedText buf s
    emit buf "</span>"
  RawInline (Format fmt) s ->
    when (fmt == "html" || fmt == "html5" || fmt == "html4") (emit buf s)
  Link attr xs target -> do
    emit buf "<a href=\""
    emitEscapedAttr buf target.url
    emit buf "\""
    renderAttr buf attr
    when (target.title /= "") do
      emit buf " title=\""
      emitEscapedAttr buf target.title
      emit buf "\""
    emit buf ">"
    renderInlines buf xs
    emit buf "</a>"
  Image attr xs target -> do
    emit buf "<img src=\""
    emitEscapedAttr buf target.url
    emit buf "\""
    when (target.title /= "") do
      emit buf " title=\""
      emitEscapedAttr buf target.title
      emit buf "\""
    renderAttr buf attr
    let altText = stringifyInlines xs
    when (altText /= "") do
      emit buf " alt=\""
      emitEscapedAttr buf altText
      emit buf "\""
    emit buf " />"
  Note bs -> do
    emit buf "<span class=\"note\">"
    renderBlockList buf bs
    emit buf "</span>"
  Span attr xs -> do
    emit buf "<span"
    renderAttr buf attr
    emit buf ">"
    renderInlines buf xs
    emit buf "</span>"

-- ---------------------------------------------------------------------------
-- Attribute & HTML escaping (matching blaze-html / Text.Pandoc.Writers.HTML)
-- ---------------------------------------------------------------------------

renderAttr :: forall r. STArray r String -> Attr -> ST r Unit
renderAttr buf attr = do
  when (attr.id /= "") do
    emit buf " id=\""
    emitEscapedAttr buf attr.id
    emit buf "\""
  when (not (Array.null attr.classes)) do
    emit buf " class=\""
    emitEscapedAttr buf (String.joinWith " " attr.classes)
    emit buf "\""
  ST.for 0 (Array.length attr.kvs) \i -> do
    let Tuple k v = unsafePartial (Array.unsafeIndex attr.kvs i)
    emit buf " "
    emit buf k
    emit buf "=\""
    emitEscapedAttr buf v
    emit buf "\""

renderHeaderAttr :: forall r. STArray r String -> Attr -> ST r Unit
renderHeaderAttr buf attr = do
  when (not (Array.null attr.classes)) do
    emit buf " class=\""
    emitEscapedAttr buf (String.joinWith " " attr.classes)
    emit buf "\""
  ST.for 0 (Array.length attr.kvs) \i -> do
    let Tuple k v = unsafePartial (Array.unsafeIndex attr.kvs i)
    emit buf " "
    emit buf k
    emit buf "=\""
    emitEscapedAttr buf v
    emit buf "\""
  when (attr.id /= "") do
    emit buf " id=\""
    emitEscapedAttr buf attr.id
    emit buf "\""

patAmp :: String.Pattern
patAmp = String.Pattern "&"

patLt :: String.Pattern
patLt = String.Pattern "<"

patGt :: String.Pattern
patGt = String.Pattern ">"

patQuot :: String.Pattern
patQuot = String.Pattern "\""

patApos :: String.Pattern
patApos = String.Pattern "'"

-- | HTML text escaping (`&`, `<`, `>`), matching Pandoc's `Str` and inline `Code` rendering.
emitEscapedText :: forall r. STArray r String -> String -> ST r Unit
emitEscapedText buf s =
  if not (String.contains patAmp s || String.contains patLt s || String.contains patGt s) then
    emit buf s
  else
    let
      codes = toCodes s
      len = Array.length codes
    in do
      segStartRef <- Ref.new 0
      ST.for 0 len \i -> do
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 38 || c == 60 || c == 62 then do
          st <- Ref.read segStartRef
          when (i > st) (emit buf (sliceCodes codes st i))
          emit buf (if c == 38 then "&amp;" else if c == 60 then "&lt;" else "&gt;")
          void (Ref.write (i + 1) segStartRef)
        else
          pure unit
      st <- Ref.read segStartRef
      when (len > st) (emit buf (sliceCodes codes st len))

-- | Full blaze-html escaping (`&`, `<`, `>`, `"`, `'`), used in `CodeBlock` and attributes.
emitEscapedBlaze :: forall r. STArray r String -> String -> ST r Unit
emitEscapedBlaze buf s =
  if not (String.contains patAmp s || String.contains patLt s || String.contains patGt s || String.contains patQuot s || String.contains patApos s) then
    emit buf s
  else
    let
      codes = toCodes s
      len = Array.length codes
    in do
      segStartRef <- Ref.new 0
      ST.for 0 len \i -> do
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 38 || c == 60 || c == 62 || c == 34 || c == 39 then do
          st <- Ref.read segStartRef
          when (i > st) (emit buf (sliceCodes codes st i))
          emit buf
            ( if c == 38 then "&amp;"
              else if c == 60 then "&lt;"
              else if c == 62 then "&gt;"
              else if c == 34 then "&quot;"
              else "&#39;"
            )
          void (Ref.write (i + 1) segStartRef)
        else
          pure unit
      st <- Ref.read segStartRef
      when (len > st) (emit buf (sliceCodes codes st len))

-- | HTML double-quoted attribute value escaping matching blaze-html (`&`, `<`, `>`, `"`, `'`).
emitEscapedAttr :: forall r. STArray r String -> String -> ST r Unit
emitEscapedAttr = emitEscapedBlaze

escapeHtmlText :: String -> String
escapeHtmlText s = ST.run do
  buf <- STArray.new
  emitEscapedText buf s
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)

escapeHtmlAttr :: String -> String
escapeHtmlAttr s = ST.run do
  buf <- STArray.new
  emitEscapedAttr buf s
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)
