module CMark.Scanner
  ( toCodes
  , fromCodes
  , intToCodePoint
  , sliceString
  , codeAt
  , DocLines
  , splitLineSpans
  , splitLines
  , isBlankCodes
  , isSpaceOrTab
  , isLineEnding
  , matchOpenTag
  , matchOpenTagFast
  , matchOpenTagFastBounded
  , matchCloseTag
  , matchCloseTagBounded
  , matchHtmlComment
  , matchHtmlCommentBounded
  , matchProcessingInstruction
  , matchProcessingInstructionBounded
  , matchDeclaration
  , matchDeclarationBounded
  , matchCdata
  , matchCdataBounded
  , matchRawHtml
  , parseLinkLabel
  , parseLinkLabelSpan
  , parseLinkDest
  , parseLinkDestBounded
  , scanPlainInlineLinkDestEnd
  , parseLinkTitle
  , parseLinkTitleBounded
  , parseAutolinkUri
  , parseAutolinkUriSpan
  , parseAutolinkEmail
  , parseAutolinkEmailSpan
  , isHtmlBlockType6Tag
  , isHtmlBlockType1Tag
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Enum (toEnumWithDefaults)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodePoints as CP
import Partial.Unsafe (unsafePartial)
import Unsafe.Coerce (unsafeCoerce)
import CMark.Entities (unescapeString)
import CMark.Unicode (isAsciiAlpha, isAsciiAlphaNum, isAsciiPunct, toLowerAscii)

patNull :: String.Pattern
patNull = String.Pattern "\x00"

-- Convert a PureScript String to an Array of Unicode code points,
-- replacing U+0000 with U+FFFD per CommonMark 0.31.2 Section 2.3.
toCodes :: String -> Array Int
toCodes s =
  let
    codes :: Array Int
    codes = unsafeCoerce (CP.toCodePointArray s)
  in
    if not (String.contains patNull s) then codes
    else
      let len = Array.length codes
      in ST.run do
        buf <- STArray.new
        ST.for 0 len \i -> do
          let c = unsafePartial (Array.unsafeIndex codes i)
          let c' = if c == 0 then 0xFFFD else c
          void (STArray.push c' buf)
        STArray.unsafeFreeze buf

intToCodePoint :: Int -> CP.CodePoint
intToCodePoint c = toEnumWithDefaults bottom top c

fromCodes :: Array Int -> String
fromCodes codes = CP.fromCodePointArray (unsafeCoerce codes)

-- Note: omits the `end - start == 1` singleton branch so both purust (`__into`)
-- and gopurs (`StringFromCodePointArraySlice*`) fuse every slice without boxed Apply.
sliceString :: Array Int -> Int -> Int -> String
sliceString codes start end
  | start >= end = ""
  | start == 0 && end == Array.length codes = CP.fromCodePointArray (unsafeCoerce codes)
  | otherwise = CP.fromCodePointArray (unsafeCoerce (Array.slice start end codes))

codeAt :: Array Int -> Int -> Int
codeAt codes i
  | i < 0 || i >= Array.length codes = -1
  | otherwise = unsafePartial (Array.unsafeIndex codes i)

isSpaceOrTab :: Int -> Boolean
isSpaceOrTab c = c == 32 || c == 9

isLineEnding :: Int -> Boolean
isLineEnding c = c == 10 || c == 13

isBlankCodesLoop :: Array Int -> Int -> Int -> Boolean
isBlankCodesLoop codes len i
  | i >= len = true
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = isBlankCodesLoop codes len (i + 1)
  | otherwise = false

isBlankCodes :: Array Int -> Boolean
isBlankCodes codes = isBlankCodesLoop codes (Array.length codes) 0

type DocLines =
  { codes :: Array Int
  , starts :: Array Int
  , ends :: Array Int
  }

splitLineSpans :: String -> DocLines
splitLineSpans input =
  let
    codes = toCodes input
    len = Array.length codes
  in
    if len == 0 then { codes, starts: [], ends: [] }
    else ST.run do
      starts <- STArray.new
      ends <- STArray.new
      lineStartRef <- Ref.new 0
      iRef <- Ref.new 0
      ST.while (map (\i -> i < len) (Ref.read iRef)) do
        i <- Ref.read iRef
        lineStart <- Ref.read lineStartRef
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 10 then do
          void (STArray.push lineStart starts)
          void (STArray.push i ends)
          void (Ref.write (i + 1) lineStartRef)
          void (Ref.write (i + 1) iRef)
        else if c == 13 then do
          void (STArray.push lineStart starts)
          void (STArray.push i ends)
          let
            next =
              if i + 1 < len then
                if unsafePartial (Array.unsafeIndex codes (i + 1)) == 10 then i + 2 else i + 1
              else i + 1
          void (Ref.write next lineStartRef)
          void (Ref.write next iRef)
        else
          void (Ref.write (i + 1) iRef)
      lineStart <- Ref.read lineStartRef
      when (lineStart < len) do
        void (STArray.push lineStart starts)
        void (STArray.push len ends)
      sArr <- STArray.unsafeFreeze starts
      eArr <- STArray.unsafeFreeze ends
      pure { codes, starts: sArr, ends: eArr }

splitLines :: String -> Array (Array Int)
splitLines input =
  let
    dl = splitLineSpans input
    n = Array.length dl.starts
  in
    if n == 0 then []
    else ST.run do
      lines <- STArray.new
      ST.for 0 n \i -> do
        let s = unsafePartial (Array.unsafeIndex dl.starts i)
        let e = unsafePartial (Array.unsafeIndex dl.ends i)
        void (STArray.push (Array.slice s e dl.codes) lines)
      STArray.unsafeFreeze lines

-- Skip HTML tag whitespace (space, tab, or up to one line ending), bounded by `len`.
skipHtmlWsBounded :: Array Int -> Int -> Int -> Int
skipHtmlWsBounded codes len i = go i false
  where
  go j seenNl
    | j >= len = j
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 32 || c == 9 then go (j + 1) seenNl
          else if c == 10 && not seenNl then go (j + 1) true
          else j

isAttrNameStart :: Int -> Boolean
isAttrNameStart c = isAsciiAlpha c || c == 95 || c == 58 -- _ :

isAttrNameChar :: Int -> Boolean
isAttrNameChar c = isAsciiAlphaNum c || c == 95 || c == 46 || c == 58 || c == 45 -- _ . : -

isUnquotedAttrChar :: Int -> Boolean
isUnquotedAttrChar c =
  c > 32
    && c /= 34 -- "
    && c /= 39 -- '
    && c /= 61 -- =
    && c /= 60 -- <
    && c /= 62 -- >
    && c /= 96 -- `

-- CommonMark 0.31.2 Section 6.6: Open tag with quote-EOF failure memoization, bounded by `len`.
matchOpenTagFastBounded :: Array Int -> Int -> Int -> Int -> Int -> { nextPos :: Int, failKind :: Int, failPos :: Int }
matchOpenTagFastBounded codes len pos noSQuoteFrom noDQuoteFrom =
  if at pos /= 60 || not (isAsciiAlpha (at (pos + 1))) then noMatch
  else
    let
      scanTagName i =
        let c = at i
        in if isAsciiAlphaNum c || c == 45 then scanTagName (i + 1) else i
      afterName = scanTagName (pos + 2)
    in
      scanAttrs afterName
  where
  noMatch = { nextPos: -1, failKind: 0, failPos: 0 }
  at i = if i < 0 then -1 else if i < len then unsafePartial (Array.unsafeIndex codes i) else -1

  findQuote j quote
    | j >= len = -1
    | unsafePartial (Array.unsafeIndex codes j) == quote = j
    | otherwise = findQuote (j + 1) quote

  scanAttrs i =
    let
      wsEnd = skipHtmlWsBounded codes len i
      c = at wsEnd
    in
      if c == 62 then { nextPos: wsEnd + 1, failKind: 0, failPos: 0 } -- '>'
      else if c == 47 && at (wsEnd + 1) == 62 then { nextPos: wsEnd + 2, failKind: 0, failPos: 0 } -- '/>'
      else if wsEnd > i && isAttrNameStart c then
        let
          scanAttrName j =
            if isAttrNameChar (at j) then scanAttrName (j + 1) else j
          afterAttrName = scanAttrName (wsEnd + 1)
          afterNameWs = skipHtmlWsBounded codes len afterAttrName
        in
          if at afterNameWs == 61 then -- '='
            let
              valStart = skipHtmlWsBounded codes len (afterNameWs + 1)
              vc = at valStart
            in
              if vc == 39 then -- single quoted
                let qStart = valStart + 1
                in
                  if qStart >= noSQuoteFrom then noMatch
                  else
                    let qEnd = findQuote qStart 39
                    in
                      if qEnd == -1 then { nextPos: -1, failKind: 1, failPos: qStart }
                      else scanAttrs (qEnd + 1)
              else if vc == 34 then -- double quoted
                let qStart = valStart + 1
                in
                  if qStart >= noDQuoteFrom then noMatch
                  else
                    let qEnd = findQuote qStart 34
                    in
                      if qEnd == -1 then { nextPos: -1, failKind: 2, failPos: qStart }
                      else scanAttrs (qEnd + 1)
              else if isUnquotedAttrChar vc then
                let
                  scanUnq j =
                    if isUnquotedAttrChar (at j) then scanUnq (j + 1) else j
                in
                  scanAttrs (scanUnq (valStart + 1))
              else
                noMatch
          else
            scanAttrs afterAttrName
      else
        noMatch

matchOpenTagFast :: Array Int -> Int -> Int -> Int -> { nextPos :: Int, failKind :: Int, failPos :: Int }
matchOpenTagFast codes pos noSQuoteFrom noDQuoteFrom =
  matchOpenTagFastBounded codes (Array.length codes) pos noSQuoteFrom noDQuoteFrom

matchOpenTag :: Array Int -> Int -> Maybe Int
matchOpenTag codes pos =
  let
    len = Array.length codes
    lim = len + 1
    r = matchOpenTagFastBounded codes len pos lim lim
  in
    if r.nextPos >= 0 then Just r.nextPos else Nothing

-- CommonMark 0.31.2 Section 6.6: Closing tag, bounded by `len`.
matchCloseTagBounded :: Array Int -> Int -> Int -> Maybe Int
matchCloseTagBounded codes len pos =
  let
    at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
  in
    if at pos /= 60 || at (pos + 1) /= 47 || not (isAsciiAlpha (at (pos + 2))) then Nothing
    else
      let
        scanName i =
          let c = at i
          in if isAsciiAlphaNum c || c == 45 then scanName (i + 1) else i
        afterName = scanName (pos + 3)
        afterWs = skipHtmlWsBounded codes len afterName
      in
        if at afterWs == 62 then Just (afterWs + 1) else Nothing

matchCloseTag :: Array Int -> Int -> Maybe Int
matchCloseTag codes pos = matchCloseTagBounded codes (Array.length codes) pos

-- CommonMark 0.31.2 Section 6.6: HTML comment, bounded by `len`.
matchHtmlCommentBounded :: Array Int -> Int -> Int -> Maybe Int
matchHtmlCommentBounded codes len pos =
  let
    at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
  in
    if at pos /= 60 || at (pos + 1) /= 33 || at (pos + 2) /= 45 || at (pos + 3) /= 45 then Nothing
    else if at (pos + 4) == 62 then Just (pos + 5) -- <!-->
    else if at (pos + 4) == 45 && at (pos + 5) == 62 then Just (pos + 6) -- <!--->
    else
      let
        go i
          | i + 2 >= len = Nothing
          | at i == 45 && at (i + 1) == 45 && at (i + 2) == 62 = Just (i + 3)
          | otherwise = go (i + 1)
      in
        go (pos + 4)

matchHtmlComment :: Array Int -> Int -> Maybe Int
matchHtmlComment codes pos = matchHtmlCommentBounded codes (Array.length codes) pos

-- CommonMark 0.31.2 Section 6.6: Processing instruction <? ... ?>, bounded by `len`.
matchProcessingInstructionBounded :: Array Int -> Int -> Int -> Maybe Int
matchProcessingInstructionBounded codes len pos =
  let
    at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
  in
    if at pos /= 60 || at (pos + 1) /= 63 then Nothing
    else
      let
        go i
          | i + 1 >= len = Nothing
          | at i == 63 && at (i + 1) == 62 = Just (i + 2)
          | otherwise = go (i + 1)
      in
        go (pos + 2)

matchProcessingInstruction :: Array Int -> Int -> Maybe Int
matchProcessingInstruction codes pos = matchProcessingInstructionBounded codes (Array.length codes) pos

-- CommonMark 0.31.2 Section 6.6: Declaration <!LETTER ... >, bounded by `len`.
matchDeclarationBounded :: Array Int -> Int -> Int -> Maybe Int
matchDeclarationBounded codes len pos =
  let
    at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
  in
    if at pos /= 60 || at (pos + 1) /= 33 || not (isAsciiAlpha (at (pos + 2))) then Nothing
    else
      let
        scanName i = if isAsciiAlpha (at i) then scanName (i + 1) else i
        afterName = scanName (pos + 3)
        c = at afterName
      in
        if c == 32 || c == 9 || c == 10 || c == 13 then
          let
            go i
              | i >= len = Nothing
              | at i == 62 = Just (i + 1)
              | otherwise = go (i + 1)
          in
            go (afterName + 1)
        else
          Nothing

matchDeclaration :: Array Int -> Int -> Maybe Int
matchDeclaration codes pos = matchDeclarationBounded codes (Array.length codes) pos

-- CommonMark 0.31.2 Section 6.6: CDATA <![CDATA[ ... ]]>, bounded by `len`.
matchCdataBounded :: Array Int -> Int -> Int -> Maybe Int
matchCdataBounded codes len pos =
  let
    at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
  in
    if
      at pos == 60
        && at (pos + 1) == 33
        && at (pos + 2) == 91
        && at (pos + 3) == 67
        && at (pos + 4) == 68
        && at (pos + 5) == 65
        && at (pos + 6) == 84
        && at (pos + 7) == 65
        && at (pos + 8) == 91
    then
      let
        go i
          | i + 2 >= len = Nothing
          | at i == 93 && at (i + 1) == 93 && at (i + 2) == 62 = Just (i + 3)
          | otherwise = go (i + 1)
      in
        go (pos + 9)
    else
      Nothing

matchCdata :: Array Int -> Int -> Maybe Int
matchCdata codes pos = matchCdataBounded codes (Array.length codes) pos

matchRawHtml :: Array Int -> Int -> Maybe Int
matchRawHtml codes pos =
  case matchOpenTag codes pos of
    Just r -> Just r
    Nothing -> case matchCloseTag codes pos of
      Just r -> Just r
      Nothing -> case matchHtmlComment codes pos of
        Just r -> Just r
        Nothing -> case matchProcessingInstruction codes pos of
          Just r -> Just r
          Nothing -> case matchDeclaration codes pos of
            Just r -> Just r
            Nothing -> matchCdata codes pos

-- CommonMark 0.31.2 Section 4.7 / 6.5: Link label span [lStart, lEnd), bounded by `len`.
-- Zero intermediate String allocation.
parseLinkLabelSpan :: Array Int -> Int -> Int -> Maybe { lStart :: Int, lEnd :: Int, nextPos :: Int }
parseLinkLabelSpan codes len pos =
  if at pos /= 91 then Nothing
  else go (pos + 1) 0 false
  where
  at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1

  go i count hasNonWs
    | i >= len = Nothing
    | count > 999 = Nothing
    | otherwise =
        let c = at i
        in
          if c == 93 then -- ']'
            if hasNonWs then
              Just { lStart: pos + 1, lEnd: i, nextPos: i + 1 }
            else
              Nothing
          else if c == 91 then -- unescaped '['
            Nothing
          else if c == 92 then -- '\'
            if i + 1 < len then
              let nxt = at (i + 1)
              in
                if count + 2 > 999 then Nothing
                else if isAsciiPunct nxt then
                  go (i + 2) (count + 2) true
                else
                  go (i + 1) (count + 1) true
            else
              Nothing
          else
            let nonWs = hasNonWs || not (c == 32 || c == 9 || c == 10 || c == 11 || c == 12 || c == 13)
            in go (i + 1) (count + 1) nonWs

parseLinkLabel :: Array Int -> Int -> Maybe { label :: String, nextPos :: Int }
parseLinkLabel codes pos =
  case parseLinkLabelSpan codes (Array.length codes) pos of
    Nothing -> Nothing
    Just r -> Just { label: sliceString codes r.lStart r.lEnd, nextPos: r.nextPos }

-- CommonMark 0.31.2 Section 6.3: Link destination (angle-bracketed or bare), bounded by `len`.
parseLinkDestBounded :: Array Int -> Int -> Int -> Maybe { dest :: String, nextPos :: Int }
parseLinkDestBounded codes len pos =
  if pos >= len then Nothing
  else if at pos == 60 then -- '<'
    parseAngle (pos + 1) false
  else
    parseBare pos 0 false
  where
  at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1

  finishDest lo hi hasEsc =
    let raw = sliceString codes lo hi
    in if hasEsc then unescapeString raw else raw

  parseAngle i hasEsc
    | i >= len = Nothing
    | otherwise =
        let c = at i
        in
          if c == 62 then -- '>'
            Just { dest: finishDest (pos + 1) i hasEsc, nextPos: i + 1 }
          else if c == 60 || c == 10 || c == 13 then
            Nothing
          else if c == 92 && i + 1 < len && isAsciiPunct (at (i + 1)) then
            parseAngle (i + 2) true
          else
            parseAngle (i + 1) (hasEsc || c == 38)

  parseBare i parens hasEsc
    | i >= len =
        if parens == 0 && i > pos then
          Just { dest: finishDest pos i hasEsc, nextPos: i }
        else
          Nothing
    | otherwise =
        let c = at i
        in
          if c <= 32 || c == 127 then
            if parens == 0 && i > pos then
              Just { dest: finishDest pos i hasEsc, nextPos: i }
            else
              Nothing
          else if c == 92 then
            if i + 1 < len && isAsciiPunct (at (i + 1)) then
              parseBare (i + 2) parens true
            else
              parseBare (i + 1) parens hasEsc
          else if c == 40 then -- '('
            if parens >= 32 then Nothing
            else parseBare (i + 1) (parens + 1) hasEsc
          else if c == 41 then -- ')'
            if parens == 0 then
              if i > pos then
                Just { dest: finishDest pos i hasEsc, nextPos: i }
              else
                Nothing
            else
              parseBare (i + 1) (parens - 1) hasEsc
          else
            parseBare (i + 1) parens (hasEsc || c == 38)

parseLinkDest :: Array Int -> Int -> Maybe { dest :: String, nextPos :: Int }
parseLinkDest codes pos = parseLinkDestBounded codes (Array.length codes) pos

-- CommonMark 0.31.2 Section 6.3: Link title ("...", '...', or (...)), bounded by `len`.
parseLinkTitleBounded :: Array Int -> Int -> Int -> Maybe { title :: String, nextPos :: Int }
parseLinkTitleBounded codes len pos =
  let
    open = at pos
  in
    if open == 34 then scan 34 0 (pos + 1) false -- "
    else if open == 39 then scan 39 0 (pos + 1) false -- '
    else if open == 40 then scan 41 40 (pos + 1) false -- ( ... )
    else Nothing
  where
  at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1

  finishTitle lo hi hasEsc =
    let raw = sliceString codes lo hi
    in if hasEsc then unescapeString raw else raw

  scan closeChar forbidChar i hasEsc
    | i >= len = Nothing
    | otherwise =
        let c = at i
        in
          if c == closeChar then
            Just { title: finishTitle (pos + 1) i hasEsc, nextPos: i + 1 }
          else if forbidChar /= 0 && c == forbidChar then
            Nothing
          else if c == 92 && i + 1 < len && isAsciiPunct (at (i + 1)) then
            scan closeChar forbidChar (i + 2) true
          else if c == 10 then
            let
              skipSp j =
                if j < len && isSpaceOrTab (at j) then skipSp (j + 1) else j
              after = skipSp (i + 1)
            in
              if after < len && at after == 10 then Nothing
              else scan closeChar forbidChar (i + 1) hasEsc
          else
            scan closeChar forbidChar (i + 1) (hasEsc || c == 38)

parseLinkTitle :: Array Int -> Int -> Maybe { title :: String, nextPos :: Int }
parseLinkTitle codes pos = parseLinkTitleBounded codes (Array.length codes) pos

-- CommonMark 0.31.2 Section 6.5: URI autolink <scheme:...>, bounded by `len`.
parseAutolinkUriSpan :: Array Int -> Int -> Int -> Maybe { uStart :: Int, uEnd :: Int, nextPos :: Int }
parseAutolinkUriSpan codes len pos =
  if at pos /= 60 || not (isAsciiAlpha (at (pos + 1))) then Nothing
  else scanScheme (pos + 2) 1
  where
  at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
  isSchemeChar c = isAsciiAlphaNum c || c == 43 || c == 46 || c == 45 -- + . -

  scanScheme i slen
    | i >= len || slen > 32 = Nothing
    | at i == 58 = -- ':'
        if slen >= 2 then scanRest (i + 1) else Nothing
    | isSchemeChar (at i) = scanScheme (i + 1) (slen + 1)
    | otherwise = Nothing

  scanRest i
    | i >= len = Nothing
    | otherwise =
        let c = at i
        in
          if c == 62 then -- '>'
            Just { uStart: pos + 1, uEnd: i, nextPos: i + 1 }
          else if c <= 32 || c == 60 || c == 127 then
            Nothing
          else
            scanRest (i + 1)

parseAutolinkUri :: Array Int -> Int -> Maybe { uri :: String, nextPos :: Int }
parseAutolinkUri codes pos =
  case parseAutolinkUriSpan codes (Array.length codes) pos of
    Nothing -> Nothing
    Just r -> Just { uri: sliceString codes r.uStart r.uEnd, nextPos: r.nextPos }

-- CommonMark 0.31.2 Section 6.5: Email autolink, bounded by `len`.
parseAutolinkEmailSpan :: Array Int -> Int -> Int -> Maybe { eStart :: Int, eEnd :: Int, nextPos :: Int }
parseAutolinkEmailSpan codes len pos =
  if at pos /= 60 then Nothing
  else scanLocal (pos + 1) 0
  where
  at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1

  isLocalChar c =
    isAsciiAlphaNum c
      || c == 46 || c == 33 || c == 35 || c == 36 || c == 37 || c == 38 || c == 39
      || c == 42 || c == 43 || c == 47 || c == 61 || c == 63 || c == 94 || c == 95
      || c == 96 || c == 123 || c == 124 || c == 125 || c == 126 || c == 45

  scanLocal i lcount
    | i >= len = Nothing
    | at i == 64 = -- '@'
        if lcount >= 1 then scanLabel (i + 1) else Nothing
    | isLocalChar (at i) = scanLocal (i + 1) (lcount + 1)
    | otherwise = Nothing

  scanLabel start =
    if not (isAsciiAlphaNum (at start)) then Nothing
    else go (start + 1) 1 (at start)
    where
    go i lcount lastChar
      | i >= len || lcount > 63 = Nothing
      | otherwise =
          let c = at i
          in
            if c == 62 then -- '>'
              if isAsciiAlphaNum lastChar then
                Just { eStart: pos + 1, eEnd: i, nextPos: i + 1 }
              else
                Nothing
            else if c == 46 then -- '.'
              if isAsciiAlphaNum lastChar then scanLabel (i + 1)
              else Nothing
            else if isAsciiAlphaNum c || c == 45 then
              go (i + 1) (lcount + 1) c
            else
              Nothing

parseAutolinkEmail :: Array Int -> Int -> Maybe { email :: String, nextPos :: Int }
parseAutolinkEmail codes pos =
  case parseAutolinkEmailSpan codes (Array.length codes) pos of
    Nothing -> Nothing
    Just r -> Just { email: sliceString codes r.eStart r.eEnd, nextPos: r.nextPos }

-- Zero-allocation fast scanner for plain inline link destination `(...)` with
-- no escapes, no entities, no whitespace/title, no nested parens, and no leading `<`.
-- Called with `start = posAfterOpenParen`; returns index of closing `)` (>= start)
-- on exact match, or -1 to fall back to the full CommonMark inline-link parser.
scanPlainInlineLinkDestLoop :: Array Int -> Int -> Int -> Int
scanPlainInlineLinkDestLoop codes len i
  | i >= len = -1
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 41 then i
        else if c <= 32 || c == 127 || c == 92 || c == 38 || c == 40 then -1
        else scanPlainInlineLinkDestLoop codes len (i + 1)

scanPlainInlineLinkDestEnd :: Array Int -> Int -> Int -> Int
scanPlainInlineLinkDestEnd codes len start
  | start >= len = -1
  | unsafePartial (Array.unsafeIndex codes start) == 60 = -1
  | otherwise = scanPlainInlineLinkDestLoop codes len start

lcAt :: Array Int -> Int -> Int
lcAt codes idx = toLowerAscii (unsafePartial (Array.unsafeIndex codes idx))

-- Lowercase ASCII tag name match for HTML block Type 1 (explicit `if n ==` guards, zero closures).
isHtmlBlockType1Tag :: Array Int -> Int -> Int -> Boolean
isHtmlBlockType1Tag codes start end =
  let n = end - start
  in
    if n == 3 then lcAt codes start == 112 && lcAt codes (start + 1) == 114 && lcAt codes (start + 2) == 101 -- pre
    else if n == 5 then lcAt codes start == 115 && lcAt codes (start + 1) == 116 && lcAt codes (start + 2) == 121 && lcAt codes (start + 3) == 108 && lcAt codes (start + 4) == 101 -- style
    else if n == 6 then lcAt codes start == 115 && lcAt codes (start + 1) == 99 && lcAt codes (start + 2) == 114 && lcAt codes (start + 3) == 105 && lcAt codes (start + 4) == 112 && lcAt codes (start + 5) == 116 -- script
    else if n == 8 then lcAt codes start == 116 && lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 120 && lcAt codes (start + 3) == 116 && lcAt codes (start + 4) == 97 && lcAt codes (start + 5) == 114 && lcAt codes (start + 6) == 101 && lcAt codes (start + 7) == 97 -- textarea
    else false

-- Zero-allocation CommonMark 0.31.2 Section 4.6 HTML block Type 6 tag matcher (all 62 tags).
-- Uses top-level `lcAt` (no closure capturing `codes` -> full EffBorrow) and explicit `if n == K` guards.
isHtmlBlockType6Tag :: Array Int -> Int -> Int -> Boolean
isHtmlBlockType6Tag codes start end =
  let
    n = end - start
  in
    if n < 1 || n > 10 then false
    else
      let c0 = lcAt codes start
      in
        if c0 == 112 then -- 'p': p, param
          if n == 1 then true
          else if n == 5 then lcAt codes (start + 1) == 97 && lcAt codes (start + 2) == 114 && lcAt codes (start + 3) == 97 && lcAt codes (start + 4) == 109
          else false
        else if c0 == 100 then -- 'd': dd, dl, dt, dir, div, dialog, details
          if n == 2 then let c1 = lcAt codes (start + 1) in c1 == 100 || c1 == 108 || c1 == 116
          else if n == 3 then lcAt codes (start + 1) == 105 && (let c2 = lcAt codes (start + 2) in c2 == 114 || c2 == 118)
          else if n == 6 then lcAt codes (start + 1) == 105 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 108 && lcAt codes (start + 4) == 111 && lcAt codes (start + 5) == 103
          else if n == 7 then lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 116 && lcAt codes (start + 3) == 97 && lcAt codes (start + 4) == 105 && lcAt codes (start + 5) == 108 && lcAt codes (start + 6) == 115
          else false
        else if c0 == 104 then -- 'h': h1..h6, hr, head, html, header
          if n == 2 then let c1 = lcAt codes (start + 1) in (c1 >= 49 && c1 <= 54) || c1 == 114
          else if n == 4 then
            (lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 100)
              || (lcAt codes (start + 1) == 116 && lcAt codes (start + 2) == 109 && lcAt codes (start + 3) == 108)
          else if n == 6 then lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 100 && lcAt codes (start + 4) == 101 && lcAt codes (start + 5) == 114
          else false
        else if c0 == 116 then -- 't': td, th, tr, table, tbody, tfoot, thead, title, track
          if n == 2 then let c1 = lcAt codes (start + 1) in c1 == 100 || c1 == 104 || c1 == 114
          else if n == 5 then
            let c1 = lcAt codes (start + 1)
            in
              if c1 == 97 then lcAt codes (start + 2) == 98 && lcAt codes (start + 3) == 108 && lcAt codes (start + 4) == 101
              else if c1 == 98 then lcAt codes (start + 2) == 111 && lcAt codes (start + 3) == 100 && lcAt codes (start + 4) == 121
              else if c1 == 102 then lcAt codes (start + 2) == 111 && lcAt codes (start + 3) == 111 && lcAt codes (start + 4) == 116
              else if c1 == 104 then lcAt codes (start + 2) == 101 && lcAt codes (start + 3) == 97 && lcAt codes (start + 4) == 100
              else if c1 == 105 then lcAt codes (start + 2) == 116 && lcAt codes (start + 3) == 108 && lcAt codes (start + 4) == 101
              else c1 == 114 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 99 && lcAt codes (start + 4) == 107
          else false
        else if c0 == 117 then -- 'u': ul
          if n == 2 then lcAt codes (start + 1) == 108 else false
        else if c0 == 108 then -- 'l': li, link, legend
          if n == 2 then lcAt codes (start + 1) == 105
          else if n == 4 then lcAt codes (start + 1) == 105 && lcAt codes (start + 2) == 110 && lcAt codes (start + 3) == 107
          else if n == 6 then lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 103 && lcAt codes (start + 3) == 101 && lcAt codes (start + 4) == 110 && lcAt codes (start + 5) == 100
          else false
        else if c0 == 98 then -- 'b': base, body, basefont, blockquote
          if n == 4 then
            (lcAt codes (start + 1) == 97 && lcAt codes (start + 2) == 115 && lcAt codes (start + 3) == 101)
              || (lcAt codes (start + 1) == 111 && lcAt codes (start + 2) == 100 && lcAt codes (start + 3) == 121)
          else if n == 8 then
            lcAt codes (start + 1) == 97 && lcAt codes (start + 2) == 115 && lcAt codes (start + 3) == 101 && lcAt codes (start + 4) == 102 && lcAt codes (start + 5) == 111 && lcAt codes (start + 6) == 110 && lcAt codes (start + 7) == 116
          else if n == 10 then
            lcAt codes (start + 1) == 108 && lcAt codes (start + 2) == 111 && lcAt codes (start + 3) == 99 && lcAt codes (start + 4) == 107 && lcAt codes (start + 5) == 113 && lcAt codes (start + 6) == 117 && lcAt codes (start + 7) == 111 && lcAt codes (start + 8) == 116 && lcAt codes (start + 9) == 101
          else false
        else if c0 == 97 then -- 'a': aside, address, article
          if n == 5 then lcAt codes (start + 1) == 115 && lcAt codes (start + 2) == 105 && lcAt codes (start + 3) == 100 && lcAt codes (start + 4) == 101
          else if n == 7 then
            (lcAt codes (start + 1) == 100 && lcAt codes (start + 2) == 100 && lcAt codes (start + 3) == 114 && lcAt codes (start + 4) == 101 && lcAt codes (start + 5) == 115 && lcAt codes (start + 6) == 115)
              || (lcAt codes (start + 1) == 114 && lcAt codes (start + 2) == 116 && lcAt codes (start + 3) == 105 && lcAt codes (start + 4) == 99 && lcAt codes (start + 5) == 108 && lcAt codes (start + 6) == 101)
          else false
        else if c0 == 115 then -- 's': search, section, summary
          if n == 6 then lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 114 && lcAt codes (start + 4) == 99 && lcAt codes (start + 5) == 104
          else if n == 7 then
            (lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 99 && lcAt codes (start + 3) == 116 && lcAt codes (start + 4) == 105 && lcAt codes (start + 5) == 111 && lcAt codes (start + 6) == 110)
              || (lcAt codes (start + 1) == 117 && lcAt codes (start + 2) == 109 && lcAt codes (start + 3) == 109 && lcAt codes (start + 4) == 97 && lcAt codes (start + 5) == 114 && lcAt codes (start + 6) == 121)
          else false
        else if c0 == 102 then -- 'f': form, frame, figure, footer, fieldset, frameset, figcaption
          if n == 4 then lcAt codes (start + 1) == 111 && lcAt codes (start + 2) == 114 && lcAt codes (start + 3) == 109
          else if n == 5 then lcAt codes (start + 1) == 114 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 109 && lcAt codes (start + 4) == 101
          else if n == 6 then
            (lcAt codes (start + 1) == 105 && lcAt codes (start + 2) == 103 && lcAt codes (start + 3) == 117 && lcAt codes (start + 4) == 114 && lcAt codes (start + 5) == 101)
              || (lcAt codes (start + 1) == 111 && lcAt codes (start + 2) == 111 && lcAt codes (start + 3) == 116 && lcAt codes (start + 4) == 101 && lcAt codes (start + 5) == 114)
          else if n == 8 then
            (lcAt codes (start + 1) == 105 && lcAt codes (start + 2) == 101 && lcAt codes (start + 3) == 108 && lcAt codes (start + 4) == 100 && lcAt codes (start + 5) == 115 && lcAt codes (start + 6) == 101 && lcAt codes (start + 7) == 116)
              || (lcAt codes (start + 1) == 114 && lcAt codes (start + 2) == 97 && lcAt codes (start + 3) == 109 && lcAt codes (start + 4) == 101 && lcAt codes (start + 5) == 115 && lcAt codes (start + 6) == 101 && lcAt codes (start + 7) == 116)
          else if n == 10 then
            lcAt codes (start + 1) == 105 && lcAt codes (start + 2) == 103 && lcAt codes (start + 3) == 99 && lcAt codes (start + 4) == 97 && lcAt codes (start + 5) == 112 && lcAt codes (start + 6) == 116 && lcAt codes (start + 7) == 105 && lcAt codes (start + 8) == 111 && lcAt codes (start + 9) == 110
          else false
        else if c0 == 99 then -- 'c': col, center, caption, colgroup
          if n == 3 then lcAt codes (start + 1) == 111 && lcAt codes (start + 2) == 108
          else if n == 6 then lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 110 && lcAt codes (start + 3) == 116 && lcAt codes (start + 4) == 101 && lcAt codes (start + 5) == 114
          else if n == 7 then lcAt codes (start + 1) == 97 && lcAt codes (start + 2) == 112 && lcAt codes (start + 3) == 116 && lcAt codes (start + 4) == 105 && lcAt codes (start + 5) == 111 && lcAt codes (start + 6) == 110
          else if n == 8 then lcAt codes (start + 1) == 111 && lcAt codes (start + 2) == 108 && lcAt codes (start + 3) == 103 && lcAt codes (start + 4) == 114 && lcAt codes (start + 5) == 111 && lcAt codes (start + 6) == 117 && lcAt codes (start + 7) == 112
          else false
        else if c0 == 111 then -- 'o': ol, option, optgroup
          if n == 2 then lcAt codes (start + 1) == 108
          else if n == 6 then lcAt codes (start + 1) == 112 && lcAt codes (start + 2) == 116 && lcAt codes (start + 3) == 105 && lcAt codes (start + 4) == 111 && lcAt codes (start + 5) == 110
          else if n == 8 then lcAt codes (start + 1) == 112 && lcAt codes (start + 2) == 116 && lcAt codes (start + 3) == 103 && lcAt codes (start + 4) == 114 && lcAt codes (start + 5) == 111 && lcAt codes (start + 6) == 117 && lcAt codes (start + 7) == 112
          else false
        else if c0 == 109 then -- 'm': main, menu, menuitem
          if n == 4 then
            (lcAt codes (start + 1) == 97 && lcAt codes (start + 2) == 105 && lcAt codes (start + 3) == 110)
              || (lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 110 && lcAt codes (start + 3) == 117)
          else if n == 8 then
            lcAt codes (start + 1) == 101 && lcAt codes (start + 2) == 110 && lcAt codes (start + 3) == 117 && lcAt codes (start + 4) == 105 && lcAt codes (start + 5) == 116 && lcAt codes (start + 6) == 101 && lcAt codes (start + 7) == 109
          else false
        else if c0 == 110 then -- 'n': nav, noframes
          if n == 3 then lcAt codes (start + 1) == 97 && lcAt codes (start + 2) == 118
          else if n == 8 then lcAt codes (start + 1) == 111 && lcAt codes (start + 2) == 102 && lcAt codes (start + 3) == 114 && lcAt codes (start + 4) == 97 && lcAt codes (start + 5) == 109 && lcAt codes (start + 6) == 101 && lcAt codes (start + 7) == 115
          else false
        else if c0 == 105 then -- 'i': iframe
          if n == 6 then lcAt codes (start + 1) == 102 && lcAt codes (start + 2) == 114 && lcAt codes (start + 3) == 97 && lcAt codes (start + 4) == 109 && lcAt codes (start + 5) == 101
          else false
        else
          false
