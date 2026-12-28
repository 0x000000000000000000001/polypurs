module CMark.Html
  ( renderBlock
  , escapeHtml
  , escapeUri
  , escapeUriSlice
  , isSafeUriChar
  , allSafeUriLoop
  , emitEscapedHtml
  , emitEscapedCodes
  , findFirstHtmlSpecial
  , findFirstHtmlSpecial4
  , renderInlinesTo
  , plainTextInlines
  , firstWord
  , headingOpenTag
  , headingCloseTag
  , taskCheckboxHtml
  , alignAttr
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
import Partial.Unsafe (unsafePartial)
import CMark.AST (Alignment(..), Block(..), Inline(..), ListType(..))
import CMark.Scanner (fromCodes, isSpaceOrTab, sliceString, toCodes)
import CMark.Unicode (isAsciiAlphaNum, isAsciiHexDigit)

hexDigit :: Int -> Int
hexDigit n = if n < 10 then 48 + n else 55 + n

pushPctByte :: forall r. STArray r Int -> Int -> ST r Unit
pushPctByte buf b = do
  void (STArray.push 37 buf) -- '%'
  void (STArray.push (hexDigit (b / 16)) buf)
  void (STArray.push (hexDigit (b `mod` 16)) buf)

pushPctCodePoint :: forall r. STArray r Int -> Int -> ST r Unit
pushPctCodePoint buf cp
  | cp < 0x80 = pushPctByte buf cp
  | cp < 0x800 = do
      pushPctByte buf (0xC0 + (cp / 64))
      pushPctByte buf (0x80 + (cp `mod` 64))
  | cp < 0x10000 = do
      pushPctByte buf (0xE0 + (cp / 4096))
      pushPctByte buf (0x80 + ((cp / 64) `mod` 64))
      pushPctByte buf (0x80 + (cp `mod` 64))
  | otherwise = do
      pushPctByte buf (0xF0 + (cp / 262144))
      pushPctByte buf (0x80 + ((cp / 4096) `mod` 64))
      pushPctByte buf (0x80 + ((cp / 64) `mod` 64))
      pushPctByte buf (0x80 + (cp `mod` 64))

isSafeUriChar :: Int -> Boolean
isSafeUriChar c =
  isAsciiAlphaNum c
    || c == 45 -- -
    || c == 95 -- _
    || c == 46 -- .
    || c == 43 -- +
    || c == 33 -- !
    || c == 42 -- *
    || c == 39 -- '
    || c == 40 -- (
    || c == 41 -- )
    || c == 44 -- ,
    || c == 47 -- /
    || c == 63 -- ?
    || c == 58 -- :
    || c == 64 -- @
    || c == 61 -- =
    || c == 36 -- $
    || c == 126 -- ~
    || c == 35 -- #
    || c == 59 -- ;

allSafeUriLoop :: Array Int -> Int -> Int -> Boolean
allSafeUriLoop codes end i
  | i >= end = true
  | isSafeUriChar (unsafePartial (Array.unsafeIndex codes i)) = allSafeUriLoop codes end (i + 1)
  | otherwise = false

-- CommonMark URI percent-encoding + HTML '&' escaping directly on code-point slice [start, end).
escapeUriSlice :: Array Int -> Int -> Int -> String
escapeUriSlice codes start end =
  if allSafeUriLoop codes end start then
    sliceString codes start end
  else ST.run do
    buf <- STArray.new
    iRef <- Ref.new start
    ST.while (map (\i -> i < end) (Ref.read iRef)) do
      i <- Ref.read iRef
      let c = unsafePartial (Array.unsafeIndex codes i)
      if c == 38 then do -- '&' -> &amp;
        void (STArray.push 38 buf)
        void (STArray.push 97 buf)
        void (STArray.push 109 buf)
        void (STArray.push 112 buf)
        void (STArray.push 59 buf)
        void (Ref.write (i + 1) iRef)
      else if c == 37 && i + 2 < end then do
        let h1 = unsafePartial (Array.unsafeIndex codes (i + 1))
        let h2 = unsafePartial (Array.unsafeIndex codes (i + 2))
        if isAsciiHexDigit h1 && isAsciiHexDigit h2 then do
          void (STArray.push 37 buf)
          void (STArray.push h1 buf)
          void (STArray.push h2 buf)
          void (Ref.write (i + 3) iRef)
        else do
          pushPctCodePoint buf c
          void (Ref.write (i + 1) iRef)
      else if isSafeUriChar c then do
        void (STArray.push c buf)
        void (Ref.write (i + 1) iRef)
      else do
        pushPctCodePoint buf c
        void (Ref.write (i + 1) iRef)
    arr <- STArray.unsafeFreeze buf
    pure (fromCodes arr)

-- CommonMark URI percent-encoding + HTML '&' escaping.
escapeUri :: String -> String
escapeUri s =
  let
    codes = toCodes s
    len = Array.length codes
  in
    if allSafeUriLoop codes len 0 then s
    else escapeUriSlice codes 0 len

patAmp :: String.Pattern
patAmp = String.Pattern "&"

patLt :: String.Pattern
patLt = String.Pattern "<"

patGt :: String.Pattern
patGt = String.Pattern ">"

patQuot :: String.Pattern
patQuot = String.Pattern "\""

patSpace :: String.Pattern
patSpace = String.Pattern " "

patTab :: String.Pattern
patTab = String.Pattern "\t"

needsHtmlEscape :: String -> Boolean
needsHtmlEscape s =
  String.contains patAmp s
    || String.contains patLt s
    || String.contains patGt s
    || String.contains patQuot s

findFirstHtmlSpecialTail :: Array Int -> Int -> Int -> Int
findFirstHtmlSpecialTail codes end i
  | i < end =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 38 || c == 60 || c == 62 || c == 34 then i
        else findFirstHtmlSpecialTail codes end (i + 1)
  | otherwise = -1

findFirstHtmlSpecial4 :: Array Int -> Int -> Int -> Int -> Int
findFirstHtmlSpecial4 codes limit end i
  | i < limit =
      let
        c0 = unsafePartial (Array.unsafeIndex codes i)
        c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
        c2 = unsafePartial (Array.unsafeIndex codes (i + 2))
        c3 = unsafePartial (Array.unsafeIndex codes (i + 3))
      in
        if (c0 < 34 || c0 > 62) && (c1 < 34 || c1 > 62) && (c2 < 34 || c2 > 62) && (c3 < 34 || c3 > 62) then
          findFirstHtmlSpecial4 codes limit end (i + 4)
        else if c0 == 38 || c0 == 60 || c0 == 62 || c0 == 34 then i
        else if c1 == 38 || c1 == 60 || c1 == 62 || c1 == 34 then i + 1
        else if c2 == 38 || c2 == 60 || c2 == 62 || c2 == 34 then i + 2
        else if c3 == 38 || c3 == 60 || c3 == 62 || c3 == 34 then i + 3
        else findFirstHtmlSpecial4 codes limit end (i + 4)
  | otherwise = findFirstHtmlSpecialTail codes end i

findFirstHtmlSpecial :: Array Int -> Int -> Int -> Int
findFirstHtmlSpecial codes i end = findFirstHtmlSpecial4 codes (end - 3) end i

-- Emit HTML-escaped code-point slice [start, end) directly into `out`,
-- avoiding intermediate String -> toCodes roundtrips.
emitEscapedCodes :: forall r. STArray r String -> Array Int -> Int -> Int -> ST r Unit
emitEscapedCodes out codes start end =
  if start >= end then
    pure unit
  else
    let firstSp = findFirstHtmlSpecial codes start end
    in
      if firstSp < 0 then
        void (STArray.push (sliceString codes start end) out)
      else do
        segStartRef <- Ref.new start
        ST.for firstSp end \i -> do
          let c = unsafePartial (Array.unsafeIndex codes i)
          if c == 38 || c == 60 || c == 62 || c == 34 then do
            segStart <- Ref.read segStartRef
            if i > segStart then
              void (STArray.push (sliceString codes segStart i) out)
            else
              pure unit
            let
              esc =
                if c == 38 then "&amp;"
                else if c == 60 then "&lt;"
                else if c == 62 then "&gt;"
                else "&quot;"
            void (STArray.push esc out)
            void (Ref.write (i + 1) segStartRef)
          else
            pure unit
        segStart <- Ref.read segStartRef
        if end > segStart then
          void (STArray.push (sliceString codes segStart end) out)
        else
          pure unit

-- Emit HTML-escaped text directly into `out`, avoiding intermediate allocations
-- on clean strings via native substring search.
emitEscapedHtml :: forall r. STArray r String -> String -> ST r Unit
emitEscapedHtml out s = do
  if not (needsHtmlEscape s) then do
    void (STArray.push s out)
  else do
    let codes = toCodes s
    emitEscapedCodes out codes 0 (Array.length codes)

-- HTML-escape &, <, >, " (fast-path returns original string if no special chars).
escapeHtml :: String -> String
escapeHtml s =
  if not (needsHtmlEscape s) then s
  else ST.run do
    chunks <- STArray.new
    emitEscapedHtml chunks s
    arr <- STArray.unsafeFreeze chunks
    pure (String.joinWith "" arr)

firstWord :: String -> String
firstWord s =
  if s == "" then ""
  else if not (String.contains patSpace s || String.contains patTab s) then s
  else
    let
      codes = toCodes s
      len = Array.length codes
      go i
        | i >= len = i
        | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = i
        | otherwise = go (i + 1)
    in
      sliceString codes 0 (go 0)

headingOpenTag :: Int -> String
headingOpenTag = case _ of
  1 -> "<h1>"
  2 -> "<h2>"
  3 -> "<h3>"
  4 -> "<h4>"
  5 -> "<h5>"
  6 -> "<h6>"
  n -> "<h" <> show n <> ">"

headingCloseTag :: Int -> String
headingCloseTag = case _ of
  1 -> "</h1>\n"
  2 -> "</h2>\n"
  3 -> "</h3>\n"
  4 -> "</h4>\n"
  5 -> "</h5>\n"
  6 -> "</h6>\n"
  n -> "</h" <> show n <> ">\n"

plainTextInlines :: Array Inline -> String
plainTextInlines inlines = ST.run do
  buf <- STArray.new
  let
    emitArr arr =
      ST.for 0 (Array.length arr) \i ->
        case unsafePartial (Array.unsafeIndex arr i) of
          Text s -> void (STArray.push s buf)
          CodeSpan s -> void (STArray.push s buf)
          SoftBreak -> void (STArray.push "\n" buf)
          HardBreak -> void (STArray.push "\n" buf)
          Emph cs -> emitArr cs
          Strong cs -> emitArr cs
          Del cs -> emitArr cs
          Link l -> emitArr l.children
          Image img -> emitArr img.children
          HtmlInline _ -> pure unit
  emitArr inlines
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)

emit :: forall r. STArray r String -> String -> ST r Unit
emit buf s = void (STArray.push s buf)

renderInlinesTo :: forall r. STArray r String -> Array Inline -> ST r Unit
renderInlinesTo buf inlines = do
  ST.for 0 (Array.length inlines) \i ->
    case unsafePartial (Array.unsafeIndex inlines i) of
      Text s -> emitEscapedHtml buf s
      SoftBreak -> emit buf "\n"
      HardBreak -> emit buf "<br />\n"
      CodeSpan s -> do
        emit buf "<code>"
        emitEscapedHtml buf s
        emit buf "</code>"
      HtmlInline s -> emit buf s
      Emph cs -> do
        emit buf "<em>"
        renderInlinesTo buf cs
        emit buf "</em>"
      Strong cs -> do
        emit buf "<strong>"
        renderInlinesTo buf cs
        emit buf "</strong>"
      Del cs -> do
        emit buf "<del>"
        renderInlinesTo buf cs
        emit buf "</del>"
      Link l -> do
        emit buf "<a href=\""
        emit buf (escapeUri l.dest)
        emit buf "\""
        if l.title /= "" then do
          emit buf " title=\""
          emitEscapedHtml buf l.title
          emit buf "\""
        else
          pure unit
        emit buf ">"
        renderInlinesTo buf l.children
        emit buf "</a>"
      Image img -> do
        emit buf "<img src=\""
        emit buf (escapeUri img.dest)
        emit buf "\" alt=\""
        emitEscapedHtml buf (plainTextInlines img.children)
        emit buf "\""
        if img.title /= "" then do
          emit buf " title=\""
          emitEscapedHtml buf img.title
          emit buf "\""
        else
          pure unit
        emit buf " />"
  pure unit

taskCheckboxHtml :: Boolean -> String
taskCheckboxHtml checked =
  if checked then "<input checked=\"\" disabled=\"\" type=\"checkbox\"> "
  else "<input disabled=\"\" type=\"checkbox\"> "

alignAttr :: Alignment -> String
alignAttr a = case a of
  AlignNone -> ""
  AlignLeft -> " align=\"left\""
  AlignCenter -> " align=\"center\""
  AlignRight -> " align=\"right\""

renderBlocksTo :: forall r. STArray r String -> Array Block -> ST r Unit
renderBlocksTo buf blocks =
  ST.for 0 (Array.length blocks) \i ->
    renderBlockTo buf (unsafePartial (Array.unsafeIndex blocks i))

renderTightListItem :: forall r. STArray r String -> Maybe Boolean -> Array Block -> ST r Unit
renderTightListItem buf task blocks = do
  let len = Array.length blocks
  if len == 0 then
    emit buf "<li></li>\n"
  else do
    emit buf "<li>"
    let
      firstIsPara = case unsafePartial (Array.unsafeIndex blocks 0) of
        Paragraph _ -> true
        _ -> false
    if not firstIsPara then
      emit buf "\n"
    else
      pure unit
    ST.for 0 len \i -> do
      let b = unsafePartial (Array.unsafeIndex blocks i)
      let isLast = i == len - 1
      case b of
        Paragraph inlines -> do
          if i == 0 then
            case task of
              Just chk -> emit buf (taskCheckboxHtml chk)
              Nothing -> pure unit
          else
            pure unit
          renderInlinesTo buf inlines
          if not isLast then
            emit buf "\n"
          else
            pure unit
        _ -> renderBlockTo buf b
    emit buf "</li>\n"

renderLooseListItem :: forall r. STArray r String -> Maybe Boolean -> Array Block -> ST r Unit
renderLooseListItem buf task blocks = do
  let len = Array.length blocks
  if len == 0 then
    emit buf "<li></li>\n"
  else do
    emit buf "<li>\n"
    ST.for 0 len \i -> do
      let b = unsafePartial (Array.unsafeIndex blocks i)
      case i, task, b of
        0, Just chk, Paragraph inlines -> do
          emit buf "<p>"
          emit buf (taskCheckboxHtml chk)
          renderInlinesTo buf inlines
          emit buf "</p>\n"
        _, _, _ -> renderBlockTo buf b
    emit buf "</li>\n"

renderBlockTo :: forall r. STArray r String -> Block -> ST r Unit
renderBlockTo buf block = case block of
  Document cs -> renderBlocksTo buf cs
  BlockQuote cs -> do
    emit buf "<blockquote>\n"
    renderBlocksTo buf cs
    emit buf "</blockquote>\n"
  List ld items -> do
    case ld.listType of
      Bullet _ -> emit buf "<ul>\n"
      Ordered start _ ->
        if start == 1 then emit buf "<ol>\n"
        else do
          emit buf "<ol start=\""
          emit buf (show start)
          emit buf "\">\n"
    ST.for 0 (Array.length items) \i -> do
      let item = unsafePartial (Array.unsafeIndex items i)
      if ld.tight then renderTightListItem buf item.task item.blocks
      else renderLooseListItem buf item.task item.blocks
    case ld.listType of
      Bullet _ -> emit buf "</ul>\n"
      Ordered _ _ -> emit buf "</ol>\n"
  ThematicBreak -> emit buf "<hr />\n"
  Heading level inlines -> do
    emit buf (headingOpenTag level)
    renderInlinesTo buf inlines
    emit buf (headingCloseTag level)
  CodeBlock cb -> do
    let lang = firstWord cb.info
    if lang == "" then
      emit buf "<pre><code>"
    else do
      emit buf "<pre><code class=\"language-"
      emitEscapedHtml buf lang
      emit buf "\">"
    emitEscapedHtml buf cb.literal
    emit buf "</code></pre>\n"
  HtmlBlock raw -> emit buf raw
  Paragraph inlines -> do
    emit buf "<p>"
    renderInlinesTo buf inlines
    emit buf "</p>\n"
  Table aligns header body -> do
    emit buf "<table>\n<thead>\n<tr>\n"
    let ncols = Array.length header
    ST.for 0 ncols \i -> do
      let al = case Array.index aligns i of
            Just a -> a
            Nothing -> AlignNone
      emit buf "<th"
      emit buf (alignAttr al)
      emit buf ">"
      renderInlinesTo buf (unsafePartial (Array.unsafeIndex header i))
      emit buf "</th>\n"
    emit buf "</tr>\n</thead>\n"
    let nrows = Array.length body
    if nrows > 0 then do
      emit buf "<tbody>\n"
      ST.for 0 nrows \r -> do
        emit buf "<tr>\n"
        let row = unsafePartial (Array.unsafeIndex body r)
        ST.for 0 ncols \c -> do
          let al = case Array.index aligns c of
                Just a -> a
                Nothing -> AlignNone
          let cell = case Array.index row c of
                Just cs -> cs
                Nothing -> []
          emit buf "<td"
          emit buf (alignAttr al)
          emit buf ">"
          renderInlinesTo buf cell
          emit buf "</td>\n"
        emit buf "</tr>\n"
      emit buf "</tbody>\n"
    else
      pure unit
    emit buf "</table>\n"

renderBlock :: Block -> String
renderBlock block = ST.run do
  buf <- STArray.new
  renderBlockTo buf block
  arr <- STArray.unsafeFreeze buf
  pure (String.joinWith "" arr)
