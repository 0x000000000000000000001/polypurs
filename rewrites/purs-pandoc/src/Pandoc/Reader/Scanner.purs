module Pandoc.Reader.Scanner
  ( LineInfo
  , splitLines
  , isBlankLine
  , parseLinkLabel
  , parseLinkDest
  , parseLinkTitle
  , parseAutolinkUri
  , parseAutolinkEmail
  , matchOpenTag
  , matchCloseTag
  , matchHtmlComment
  , matchProcessingInstruction
  , matchDeclaration
  , matchCdata
  , matchRawHtml
  , isHtmlBlockType1Tag
  , isHtmlBlockType6Tag
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)
import Pandoc.Reader.Entities (unescapeString)
import Pandoc.Reader.Unicode
  ( codeAt
  , isAsciiAlpha
  , isAsciiAlphaNum
  , isAsciiPunct
  , isAsciiWhitespace
  , isSpaceOrTab
  , sliceCodes
  , toCodes
  , toLowerAscii
  )

type LineInfo =
  { codes :: Array Int
  , start :: Int
  , end :: Int
  }

-- | Split input string into lines (stripping \r\n, \r, \n) as slices over a single code-point array.
splitLines :: String -> Array LineInfo
splitLines input =
  let
    codes = toCodes input
    len = Array.length codes
  in
    if len == 0 then []
    else ST.run do
      out <- STArray.new
      iRef <- Ref.new 0
      ST.while (map (\i -> i < len) (Ref.read iRef)) do
        start <- Ref.read iRef
        jRef <- Ref.new start
        ST.while
          ( do
              j <- Ref.read jRef
              if j >= len then pure false
              else do
                let c = unsafePartial (Array.unsafeIndex codes j)
                pure (c /= 10 && c /= 13)
          )
          (void (Ref.modify (_ + 1) jRef))
        end <- Ref.read jRef
        void (STArray.push { codes, start, end } out)
        if end < len then do
          let c = unsafePartial (Array.unsafeIndex codes end)
          if c == 13 && end + 1 < len && unsafePartial (Array.unsafeIndex codes (end + 1)) == 10 then
            void (Ref.write (end + 2) iRef)
          else
            void (Ref.write (end + 1) iRef)
        else
          void (Ref.write len iRef)
      STArray.unsafeFreeze out

isBlankLine :: Array Int -> Int -> Int -> Boolean
isBlankLine codes start end = go start
  where
  go i
    | i >= end = true
    | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = go (i + 1)
    | otherwise = false

-- | Parse a CommonMark link label `[...]` starting at `i` (where `codes[i] == '['`).
-- | Max 999 inner chars, at least one non-whitespace char, no unescaped `[` or `]`.
parseLinkLabel :: Array Int -> Int -> Int -> Maybe { raw :: String, next :: Int }
parseLinkLabel codes i end
  | i >= end || unsafePartial (Array.unsafeIndex codes i) /= 91 = Nothing
  | otherwise = go (i + 1) 0 false
  where
  go j count hasNonWs
    | j >= end || count > 999 = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 93 then -- ']'
            if hasNonWs then Just { raw: sliceCodes codes (i + 1) j, next: j + 1 }
            else Nothing
          else if c == 91 then -- unescaped '['
            Nothing
          else if c == 92 && j + 1 < end then -- backslash escape
            go (j + 2) (count + 2) true
          else
            go (j + 1) (count + 1) (hasNonWs || not (isAsciiWhitespace c))

-- | Parse a CommonMark link destination (`<...>` or bare destination with balanced parens).
parseLinkDest :: Array Int -> Int -> Int -> Maybe { dest :: String, next :: Int }
parseLinkDest codes i end =
  if i >= end then Nothing
  else if unsafePartial (Array.unsafeIndex codes i) == 60 then parseAngle (i + 1)
  else parseBare i 0
  where
  parseAngle j
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 62 then -- '>'
            Just { dest: unescapeString (sliceCodes codes (i + 1) j), next: j + 1 }
          else if c == 10 || c == 13 || c == 60 then
            Nothing
          else if c == 92 && j + 1 < end then
            let c1 = unsafePartial (Array.unsafeIndex codes (j + 1))
            in if c1 == 10 || c1 == 13 then Nothing else parseAngle (j + 2)
          else
            parseAngle (j + 1)

  parseBare j depth
    | j >= end =
        if depth == 0 && j > i then Just { dest: unescapeString (sliceCodes codes i j), next: j }
        else Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c <= 32 || c == 127 then
            if depth == 0 && j > i then Just { dest: unescapeString (sliceCodes codes i j), next: j }
            else Nothing
          else if c == 92 && j + 1 < end then
            let c1 = unsafePartial (Array.unsafeIndex codes (j + 1))
            in if isAsciiPunct c1 then parseBare (j + 2) depth else parseBare (j + 1) depth
          else if c == 40 then -- '('
            if depth >= 32 then Nothing else parseBare (j + 1) (depth + 1)
          else if c == 41 then -- ')'
            if depth == 0 then
              if j > i then Just { dest: unescapeString (sliceCodes codes i j), next: j }
              else Nothing
            else
              parseBare (j + 1) (depth - 1)
          else
            parseBare (j + 1) depth

-- | Parse a CommonMark link title (`"..."`, `'...'`, or `(...)`).
parseLinkTitle :: Array Int -> Int -> Int -> Maybe { title :: String, next :: Int }
parseLinkTitle codes i end
  | i >= end = Nothing
  | otherwise =
      let open = unsafePartial (Array.unsafeIndex codes i)
      in
        if open == 34 || open == 39 then scanQuoted (i + 1) open false
        else if open == 40 then scanParen (i + 1) false
        else Nothing
  where
  scanQuoted j close prevNl
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == close then
            Just { title: unescapeString (sliceCodes codes (i + 1) j), next: j + 1 }
          else if c == 92 && j + 1 < end then
            scanQuoted (j + 2) close false
          else if c == 10 then
            if prevNl then Nothing else scanQuoted (j + 1) close true
          else if isSpaceOrTab c then
            scanQuoted (j + 1) close prevNl
          else
            scanQuoted (j + 1) close false

  scanParen j prevNl
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 41 then
            Just { title: unescapeString (sliceCodes codes (i + 1) j), next: j + 1 }
          else if c == 40 then
            Nothing
          else if c == 92 && j + 1 < end then
            scanParen (j + 2) false
          else if c == 10 then
            if prevNl then Nothing else scanParen (j + 1) true
          else if isSpaceOrTab c then
            scanParen (j + 1) prevNl
          else
            scanParen (j + 1) false

-- | Parse a CommonMark URI autolink `<scheme:...>`.
parseAutolinkUri :: Array Int -> Int -> Int -> Maybe { uri :: String, next :: Int }
parseAutolinkUri codes i end
  | i + 1 >= end = Nothing
  | unsafePartial (Array.unsafeIndex codes i) /= 60 = Nothing
  | not (isAsciiAlpha (unsafePartial (Array.unsafeIndex codes (i + 1)))) = Nothing
  | otherwise = scanScheme (i + 2) 1
  where
  scanScheme j slen
    | j >= end || slen > 32 = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 58 then -- ':'
            if slen >= 2 then scanRest (j + 1) else Nothing
          else if isAsciiAlphaNum c || c == 43 || c == 45 || c == 46 then
            scanScheme (j + 1) (slen + 1)
          else
            Nothing

  scanRest j
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 62 then -- '>'
            Just { uri: sliceCodes codes (i + 1) j, next: j + 1 }
          else if c <= 32 || c == 60 || c == 127 then
            Nothing
          else
            scanRest (j + 1)

-- | Parse a CommonMark email autolink `<user@host>`.
parseAutolinkEmail :: Array Int -> Int -> Int -> Maybe { email :: String, next :: Int }
parseAutolinkEmail codes i end
  | i >= end || unsafePartial (Array.unsafeIndex codes i) /= 60 = Nothing
  | otherwise = scanLocal (i + 1) 0
  where
  isLocalChar c =
    isAsciiAlphaNum c
      || c == 46 || c == 33 || c == 35 || c == 36 || c == 37 || c == 38 || c == 39
      || c == 42 || c == 43 || c == 47 || c == 61 || c == 63 || c == 94 || c == 95
      || c == 96 || c == 123 || c == 124 || c == 125 || c == 126 || c == 45

  scanLocal j count
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 64 then -- '@'
            if count >= 1 then scanLabelStart (j + 1) else Nothing
          else if isLocalChar c then
            scanLocal (j + 1) (count + 1)
          else
            Nothing

  scanLabelStart j
    | j >= end = Nothing
    | not (isAsciiAlphaNum (unsafePartial (Array.unsafeIndex codes j))) = Nothing
    | otherwise = scanLabel (j + 1) 1 false

  scanLabel j llen lastHyphen
    | j >= end || llen > 63 = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 62 then -- '>'
            if not lastHyphen then Just { email: sliceCodes codes (i + 1) j, next: j + 1 }
            else Nothing
          else if c == 46 then -- '.'
            if not lastHyphen then scanLabelStart (j + 1) else Nothing
          else if isAsciiAlphaNum c then
            scanLabel (j + 1) (llen + 1) false
          else if c == 45 then
            scanLabel (j + 1) (llen + 1) true
          else
            Nothing

-- ---------------------------------------------------------------------------
-- Raw HTML tag scanners (CommonMark Section 6.6)
-- ---------------------------------------------------------------------------

matchOpenTag :: Array Int -> Int -> Int -> Maybe Int
matchOpenTag codes i end
  | i + 1 >= end = Nothing
  | unsafePartial (Array.unsafeIndex codes i) /= 60 = Nothing
  | not (isAsciiAlpha (unsafePartial (Array.unsafeIndex codes (i + 1)))) = Nothing
  | otherwise = scanAttrs (scanTagName (i + 2))
  where
  scanTagName j
    | j >= end = j
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in if isAsciiAlphaNum c || c == 45 then scanTagName (j + 1) else j

  skipWs j
    | j >= end = j
    | isAsciiWhitespace (unsafePartial (Array.unsafeIndex codes j)) = skipWs (j + 1)
    | otherwise = j

  scanAttrs j
    | j >= end = Nothing
    | otherwise =
        let
          wsEnd = skipWs j
          hadWs = wsEnd > j
        in
          if wsEnd >= end then Nothing
          else
            let c = unsafePartial (Array.unsafeIndex codes wsEnd)
            in
              if c == 62 then Just (wsEnd + 1)
              else if c == 47 && wsEnd + 1 < end && unsafePartial (Array.unsafeIndex codes (wsEnd + 1)) == 62 then
                Just (wsEnd + 2)
              else if hadWs && (isAsciiAlpha c || c == 95 || c == 58) then
                scanAttrName (wsEnd + 1)
              else
                Nothing

  scanAttrName j
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if isAsciiAlphaNum c || c == 95 || c == 46 || c == 58 || c == 45 then
            scanAttrName (j + 1)
          else
            let wsEnd = skipWs j
            in
              if wsEnd < end && unsafePartial (Array.unsafeIndex codes wsEnd) == 61 then
                scanAttrVal (skipWs (wsEnd + 1))
              else
                scanAttrs j

  scanAttrVal j
    | j >= end = Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if c == 34 || c == 39 then scanQuotedVal (j + 1) c
          else scanUnquotedVal j j

  scanQuotedVal j q
    | j >= end = Nothing
    | unsafePartial (Array.unsafeIndex codes j) == q = scanAttrs (j + 1)
    | otherwise = scanQuotedVal (j + 1) q

  scanUnquotedVal start j
    | j >= end = if j > start then scanAttrs j else Nothing
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if isAsciiWhitespace c || c == 34 || c == 39 || c == 61 || c == 60 || c == 62 || c == 96 then
            if j > start then scanAttrs j else Nothing
          else
            scanUnquotedVal start (j + 1)

matchCloseTag :: Array Int -> Int -> Int -> Maybe Int
matchCloseTag codes i end
  | i + 2 >= end = Nothing
  | unsafePartial (Array.unsafeIndex codes i) /= 60 || unsafePartial (Array.unsafeIndex codes (i + 1)) /= 47 = Nothing
  | not (isAsciiAlpha (unsafePartial (Array.unsafeIndex codes (i + 2)))) = Nothing
  | otherwise = finish (scanName (i + 3))
  where
  scanName j
    | j >= end = j
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes j)
        in if isAsciiAlphaNum c || c == 45 then scanName (j + 1) else j

  finish j
    | j >= end = Nothing
    | isAsciiWhitespace (unsafePartial (Array.unsafeIndex codes j)) = finish (j + 1)
    | unsafePartial (Array.unsafeIndex codes j) == 62 = Just (j + 1)
    | otherwise = Nothing

matchHtmlComment :: Array Int -> Int -> Int -> Maybe Int
matchHtmlComment codes i end
  | i + 6 >= end = Nothing
  | codeAt codes i /= 60 || codeAt codes (i + 1) /= 33 || codeAt codes (i + 2) /= 45 || codeAt codes (i + 3) /= 45 = Nothing
  | otherwise =
      if codeAt codes (i + 4) == 62 then Just (i + 5)
      else if codeAt codes (i + 4) == 45 && codeAt codes (i + 5) == 62 then Just (i + 6)
      else scan (i + 4)
  where
  scan j
    | j + 2 >= end = Nothing
    | unsafePartial (Array.unsafeIndex codes j) == 45
        && unsafePartial (Array.unsafeIndex codes (j + 1)) == 45
        && unsafePartial (Array.unsafeIndex codes (j + 2)) == 62 = Just (j + 3)
    | otherwise = scan (j + 1)

matchProcessingInstruction :: Array Int -> Int -> Int -> Maybe Int
matchProcessingInstruction codes i end
  | i + 3 >= end = Nothing
  | codeAt codes i /= 60 || codeAt codes (i + 1) /= 63 = Nothing
  | otherwise = scan (i + 2)
  where
  scan j
    | j + 1 >= end = Nothing
    | unsafePartial (Array.unsafeIndex codes j) == 63 && unsafePartial (Array.unsafeIndex codes (j + 1)) == 62 = Just (j + 2)
    | otherwise = scan (j + 1)

matchDeclaration :: Array Int -> Int -> Int -> Maybe Int
matchDeclaration codes i end
  | i + 3 >= end = Nothing
  | codeAt codes i /= 60 || codeAt codes (i + 1) /= 33 || not (isAsciiAlpha (codeAt codes (i + 2))) = Nothing
  | otherwise = scan (i + 3)
  where
  scan j
    | j >= end = Nothing
    | unsafePartial (Array.unsafeIndex codes j) == 62 = Just (j + 1)
    | otherwise = scan (j + 1)

matchCdata :: Array Int -> Int -> Int -> Maybe Int
matchCdata codes i end
  | i + 11 >= end = Nothing
  | codeAt codes i /= 60 || codeAt codes (i + 1) /= 33 || codeAt codes (i + 2) /= 91
      || codeAt codes (i + 3) /= 67 || codeAt codes (i + 4) /= 68 || codeAt codes (i + 5) /= 65
      || codeAt codes (i + 6) /= 84 || codeAt codes (i + 7) /= 65 || codeAt codes (i + 8) /= 91 = Nothing
  | otherwise = scan (i + 9)
  where
  scan j
    | j + 2 >= end = Nothing
    | unsafePartial (Array.unsafeIndex codes j) == 93
        && unsafePartial (Array.unsafeIndex codes (j + 1)) == 93
        && unsafePartial (Array.unsafeIndex codes (j + 2)) == 62 = Just (j + 3)
    | otherwise = scan (j + 1)

matchRawHtml :: Array Int -> Int -> Int -> Maybe Int
matchRawHtml codes i end
  | i >= end || unsafePartial (Array.unsafeIndex codes i) /= 60 = Nothing
  | otherwise =
      case matchOpenTag codes i end of
        Just n -> Just n
        Nothing -> case matchCloseTag codes i end of
          Just n -> Just n
          Nothing -> case matchHtmlComment codes i end of
            Just n -> Just n
            Nothing -> case matchProcessingInstruction codes i end of
              Just n -> Just n
              Nothing -> case matchCdata codes i end of
                Just n -> Just n
                Nothing -> matchDeclaration codes i end

isHtmlBlockType1Tag :: String -> Boolean
isHtmlBlockType1Tag tag =
  let lc = toLowerStr tag
  in lc == "pre" || lc == "script" || lc == "style" || lc == "textarea"

isHtmlBlockType6Tag :: String -> Boolean
isHtmlBlockType6Tag tag =
  let lc = toLowerStr tag
  in bsearchStr htmlBlockType6Tags lc 0 (Array.length htmlBlockType6Tags - 1)

toLowerStr :: String -> String
toLowerStr s =
  let codes = toCodes s
  in sliceCodes (map toLowerAscii codes) 0 (Array.length codes)

bsearchStr :: Array String -> String -> Int -> Int -> Boolean
bsearchStr arr key lo hi
  | lo > hi = false
  | otherwise =
      let
        mid = (lo + hi) / 2
        k = unsafePartial (Array.unsafeIndex arr mid)
      in
        case compare key k of
          EQ -> true
          LT -> bsearchStr arr key lo (mid - 1)
          GT -> bsearchStr arr key (mid + 1) hi

htmlBlockType6Tags :: Array String
htmlBlockType6Tags =
  [ "address"
  , "article"
  , "aside"
  , "base"
  , "basefont"
  , "blockquote"
  , "body"
  , "caption"
  , "center"
  , "col"
  , "colgroup"
  , "dd"
  , "details"
  , "dialog"
  , "dir"
  , "div"
  , "dl"
  , "dt"
  , "fieldset"
  , "figcaption"
  , "figure"
  , "footer"
  , "form"
  , "frame"
  , "frameset"
  , "h1"
  , "h2"
  , "h3"
  , "h4"
  , "h5"
  , "h6"
  , "head"
  , "header"
  , "hr"
  , "html"
  , "iframe"
  , "legend"
  , "li"
  , "link"
  , "main"
  , "menu"
  , "menuitem"
  , "nav"
  , "noframes"
  , "ol"
  , "optgroup"
  , "option"
  , "p"
  , "param"
  , "search"
  , "section"
  , "summary"
  , "table"
  , "tbody"
  , "td"
  , "tfoot"
  , "th"
  , "thead"
  , "title"
  , "tr"
  , "track"
  , "ul"
  ]
