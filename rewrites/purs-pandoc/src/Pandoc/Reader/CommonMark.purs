module Pandoc.Reader.CommonMark
  ( readCommonMark
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.String as String
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Pandoc.Reader.Entities (unescapeString)
import Pandoc.Reader.Inlines (RefMap, parseInlines)
import Pandoc.Reader.Scanner
  ( isBlankLine
  , isHtmlBlockType1Tag
  , isHtmlBlockType6Tag
  , matchCloseTag
  , matchOpenTag
  , parseLinkDest
  , parseLinkLabel
  , parseLinkTitle
  , splitLines
  )
import Pandoc.Reader.Unicode
  ( fromCodes
  , isAsciiAlpha
  , isAsciiAlphaNum
  , isAsciiDigit
  , isAsciiWhitespace
  , isSpaceOrTab
  , normalizeRefLabel
  , sliceCodes
  , toCodes
  , toLowerAscii
  )
import Pandoc.Types
  ( Alignment(..)
  , Block(..)
  , Cell
  , ColSpec
  , ColWidth(..)
  , Format(..)
  , ListAttributes
  , ListNumberDelim(..)
  , ListNumberStyle(..)
  , Pandoc(..)
  , TableRow
  , emptyCaption
  , emptyMeta
  , nullAttr
  )

-- Intermediate block representation before Phase 2 inline parsing.
data RawBlockNode
  = RBHeading Int String
  | RBThematicBreak
  | RBCodeBlock String String -- info, literal
  | RBHtmlBlock String
  | RBParagraph String
  | RBBlockQuote (Array RawBlockNode)
  | RBBulletList Boolean (Array (Array RawBlockNode)) -- tight, items
  | RBOrderedList ListAttributes Boolean (Array (Array RawBlockNode)) -- attrs, tight, items
  | RBTable (Array Alignment) (Array String) (Array (Array String)) -- aligns, headerCells, bodyRows

-- | Parse CommonMark + GFM (pipe tables, strikethrough) into a full recursive Pandoc AST.
readCommonMark :: String -> Pandoc
readCommonMark input =
  let
    lines0 = splitLines input
    lineStrings = map (\li -> sliceCodes li.codes li.start li.end) lines0
    Tuple rawBlocks refs = parseBlockLines lineStrings Map.empty
    pandocBlocks = materializeBlocks refs false rawBlocks
  in
    Pandoc emptyMeta pandocBlocks

-- ---------------------------------------------------------------------------
-- Phase 1: Block structure parser
-- ---------------------------------------------------------------------------

parseBlockLines :: Array String -> RefMap -> Tuple (Array RawBlockNode) RefMap
parseBlockLines lines initRefs = ST.run do
  blocks <- STArray.new
  refsRef <- Ref.new initRefs
  let total = Array.length lines
  iRef <- Ref.new 0

  ST.while (map (\i -> i < total) (Ref.read iRef)) do
    i <- Ref.read iRef
    let line = unsafePartial (Array.unsafeIndex lines i)
    let codes = toCodes line
    let len = Array.length codes
    let ind = measureIndent codes 0 len

    if ind.nns >= len then
      -- Blank line
      void (Ref.write (i + 1) iRef)

    else if ind.indent >= 4 then do
      -- Indented code block
      let res = parseIndentedCode lines i total
      void (STArray.push (RBCodeBlock "" res.literal) blocks)
      void (Ref.write res.next iRef)

    else case matchFencedCodeStart codes ind.nns len ind.indent of
      Just fence -> do
        let res = parseFencedCode lines (i + 1) total fence
        void (STArray.push (RBCodeBlock fence.info res.literal) blocks)
        void (Ref.write res.next iRef)

      Nothing -> case matchAtxHeading codes ind.nns len of
        Just h -> do
          void (STArray.push (RBHeading h.level h.text) blocks)
          void (Ref.write (i + 1) iRef)

        Nothing ->
          if isThematicBreak codes ind.nns len then do
            void (STArray.push RBThematicBreak blocks)
            void (Ref.write (i + 1) iRef)

          else if unsafePartial (Array.unsafeIndex codes ind.nns) == 62 then do
            -- Block quote '>'
            let res = parseBlockQuote lines i total
            curRefs <- Ref.read refsRef
            let Tuple innerBlocks newRefs = parseBlockLines res.innerLines curRefs
            void (Ref.write newRefs refsRef)
            void (STArray.push (RBBlockQuote innerBlocks) blocks)
            void (Ref.write res.next iRef)

          else case matchHtmlBlockStart codes ind.nns len true of
            Just htmlKind -> do
              let res = parseHtmlBlock lines i total htmlKind
              void (STArray.push (RBHtmlBlock res.raw) blocks)
              void (Ref.write res.next iRef)

            Nothing -> case matchListMarker codes ind.nns len ind.indent false of
              Just lm -> do
                curRefs <- Ref.read refsRef
                let res = parseList lines i total lm curRefs
                void (Ref.write res.refs refsRef)
                void (STArray.push res.block blocks)
                void (Ref.write res.next iRef)

              Nothing -> do
                -- Paragraph, link reference definitions, Setext heading, or GFM pipe table
                curRefs <- Ref.read refsRef
                let res = parseParagraphOrTableOrSetext lines i total curRefs
                void (Ref.write res.refs refsRef)
                ST.for 0 (Array.length res.blocks) \k ->
                  void (STArray.push (unsafePartial (Array.unsafeIndex res.blocks k)) blocks)
                void (Ref.write res.next iRef)

  arr <- STArray.unsafeFreeze blocks
  finalRefs <- Ref.read refsRef
  pure (Tuple arr finalRefs)

-- ---------------------------------------------------------------------------
-- Indentation helpers (4-column tab stops)
-- ---------------------------------------------------------------------------

type IndentInfo =
  { nns :: Int    -- index of first non-space/tab char
  , indent :: Int -- visual column of nns
  }

measureIndent :: Array Int -> Int -> Int -> IndentInfo
measureIndent codes start len = go start 0
  where
  go i col
    | i >= len = { nns: i, indent: col }
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes i)
        in
          if c == 32 then go (i + 1) (col + 1)
          else if c == 9 then go (i + 1) (col + (4 - (col `mod` 4)))
          else { nns: i, indent: col }

-- | Strip up to `targetCols` visual columns of leading whitespace (expanding partial tabs).
stripIndentCols :: String -> Int -> String
stripIndentCols line targetCols
  | targetCols <= 0 = line
  | otherwise =
      let
        codes = toCodes line
        len = Array.length codes
      in
        go codes len 0 0
  where
  go codes len i col
    | i >= len = ""
    | col >= targetCols = sliceCodes codes i len
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes i)
        in
          if c == 32 then
            go codes len (i + 1) (col + 1)
          else if c == 9 then
            let nextCol = col + (4 - (col `mod` 4))
            in
              if nextCol <= targetCols then
                go codes len (i + 1) nextCol
              else
                -- Partial tab: emit (nextCol - targetCols) spaces + rest of line
                repeatSpaces (nextCol - targetCols) <> sliceCodes codes (i + 1) len
          else
            sliceCodes codes i len

repeatSpaces :: Int -> String
repeatSpaces n
  | n <= 0 = ""
  | otherwise = fromCodes (Array.replicate n 32)

-- ---------------------------------------------------------------------------
-- Indented code block
-- ---------------------------------------------------------------------------

parseIndentedCode :: Array String -> Int -> Int -> { literal :: String, next :: Int }
parseIndentedCode lines start total = ST.run do
  buf <- STArray.new
  iRef <- Ref.new start
  continueRef <- Ref.new true
  ST.while (Ref.read continueRef) do
    i <- Ref.read iRef
    if i >= total then
      void (Ref.write false continueRef)
    else do
      let line = unsafePartial (Array.unsafeIndex lines i)
      let codes = toCodes line
      let len = Array.length codes
      let ind = measureIndent codes 0 len
      if ind.indent >= 4 then do
        void (STArray.push (stripIndentCols line 4) buf)
        void (Ref.write (i + 1) iRef)
      else if ind.nns >= len then do
        void (STArray.push (stripIndentCols line 4) buf)
        void (Ref.write (i + 1) iRef)
      else
        void (Ref.write false continueRef)
  rawLines <- STArray.unsafeFreeze buf
  -- Trim trailing blank lines
  let trimmed = trimTrailingBlankStrings rawLines
  nextIdx <- Ref.read iRef
  pure { literal: String.joinWith "\n" trimmed, next: nextIdx }

trimTrailingBlankStrings :: Array String -> Array String
trimTrailingBlankStrings arr = go (Array.length arr)
  where
  go n
    | n <= 0 = []
    | otherwise =
        let
          s = unsafePartial (Array.unsafeIndex arr (n - 1))
          cs = toCodes s
        in
          if isBlankLine cs 0 (Array.length cs) then go (n - 1)
          else Array.slice 0 n arr

-- ---------------------------------------------------------------------------
-- Fenced code block
-- ---------------------------------------------------------------------------

type FenceOpen =
  { ch :: Int
  , count :: Int
  , indent :: Int
  , info :: String
  }

matchFencedCodeStart :: Array Int -> Int -> Int -> Int -> Maybe FenceOpen
matchFencedCodeStart codes pos len indent
  | pos >= len = Nothing
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes pos)
      in
        if c /= 96 && c /= 126 then Nothing
        else
          let
            rEnd = scanSame codes pos len c
            cnt = rEnd - pos
          in
            if cnt < 3 then Nothing
            else
              let
                infoRaw = trimAsciiSpacesTabs (sliceCodes codes rEnd len)
              in
                -- Backtick fence info string cannot contain backticks
                if c == 96 && String.contains (String.Pattern "`") infoRaw then Nothing
                else Just { ch: c, count: cnt, indent, info: unescapeString infoRaw }

isFencedCodeClose :: Array Int -> Int -> Int -> Int -> Int -> Boolean
isFencedCodeClose codes pos len fenceCh fenceCount
  | pos >= len = false
  | unsafePartial (Array.unsafeIndex codes pos) /= fenceCh = false
  | otherwise =
      let rEnd = scanSame codes pos len fenceCh
      in (rEnd - pos) >= fenceCount && isBlankLine codes rEnd len

parseFencedCode :: Array String -> Int -> Int -> FenceOpen -> { literal :: String, next :: Int }
parseFencedCode lines start total fence = ST.run do
  buf <- STArray.new
  iRef <- Ref.new start
  doneRef <- Ref.new false
  ST.while (map not (Ref.read doneRef)) do
    i <- Ref.read iRef
    if i >= total then
      void (Ref.write true doneRef)
    else do
      let line = unsafePartial (Array.unsafeIndex lines i)
      let codes = toCodes line
      let len = Array.length codes
      let ind = measureIndent codes 0 len
      if ind.indent <= 3 && isFencedCodeClose codes ind.nns len fence.ch fence.count then do
        void (Ref.write (i + 1) iRef)
        void (Ref.write true doneRef)
      else do
        void (STArray.push (stripIndentCols line fence.indent) buf)
        void (Ref.write (i + 1) iRef)
  bodyLines <- STArray.unsafeFreeze buf
  nextIdx <- Ref.read iRef
  pure { literal: String.joinWith "\n" bodyLines, next: nextIdx }

-- ---------------------------------------------------------------------------
-- ATX Heading
-- ---------------------------------------------------------------------------

matchAtxHeading :: Array Int -> Int -> Int -> Maybe { level :: Int, text :: String }
matchAtxHeading codes pos len
  | pos >= len || unsafePartial (Array.unsafeIndex codes pos) /= 35 = Nothing
  | otherwise =
      let
        hEnd = scanSame codes pos len 35
        lvl = hEnd - pos
      in
        if lvl < 1 || lvl > 6 then Nothing
        else if hEnd < len then
          if not (isSpaceOrTab (unsafePartial (Array.unsafeIndex codes hEnd))) then Nothing
          else
            let
              cStart = skipSpacesTabsIdx codes hEnd len
              cEnd0 = trimBackSpacesTabsIdx codes cStart len
              cEnd1 = stripClosingHashes codes cStart cEnd0
              cEnd2 = trimBackSpacesTabsIdx codes cStart cEnd1
            in
              Just { level: lvl, text: sliceCodes codes cStart cEnd2 }
        else
          Just { level: lvl, text: "" }

stripClosingHashes :: Array Int -> Int -> Int -> Int
stripClosingHashes codes start end
  | end <= start = end
  | unsafePartial (Array.unsafeIndex codes (end - 1)) /= 35 = end
  | otherwise =
      let hashStart = scanBackSame codes start end 35
      in
        if hashStart == start then start
        else if isSpaceOrTab (unsafePartial (Array.unsafeIndex codes (hashStart - 1))) then hashStart
        else end

-- ---------------------------------------------------------------------------
-- Thematic Break
-- ---------------------------------------------------------------------------

isThematicBreak :: Array Int -> Int -> Int -> Boolean
isThematicBreak codes pos len
  | pos >= len = false
  | otherwise =
      let ch = unsafePartial (Array.unsafeIndex codes pos)
      in
        if ch /= 42 && ch /= 45 && ch /= 95 then false
        else go pos 0 ch
  where
  go i count ch
    | i >= len = count >= 3
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes i)
        in
          if c == ch then go (i + 1) (count + 1) ch
          else if isSpaceOrTab c then go (i + 1) count ch
          else false

-- ---------------------------------------------------------------------------
-- Block Quote
-- ---------------------------------------------------------------------------

stripBlockQuoteMarker :: String -> Maybe String
stripBlockQuoteMarker line =
  let
    codes = toCodes line
    len = Array.length codes
    ind = measureIndent codes 0 len
  in
    if ind.indent <= 3 && ind.nns < len && unsafePartial (Array.unsafeIndex codes ind.nns) == 62 then
      let afterGt = ind.nns + 1
      in
        if afterGt >= len then Just ""
        else
          let c = unsafePartial (Array.unsafeIndex codes afterGt)
          in
            if c == 32 then Just (sliceCodes codes (afterGt + 1) len)
            else if c == 9 then
              let
                gtCol = ind.indent + 1
                tabWidth = 4 - (gtCol `mod` 4)
              in
                Just (repeatSpaces (tabWidth - 1) <> sliceCodes codes (afterGt + 1) len)
            else
              Just (sliceCodes codes afterGt len)
    else
      Nothing

parseBlockQuote :: Array String -> Int -> Int -> { innerLines :: Array String, next :: Int }
parseBlockQuote lines start total = ST.run do
  buf <- STArray.new
  iRef <- Ref.new start
  doneRef <- Ref.new false
  lastWasOpenParaRef <- Ref.new false
  ST.while (map not (Ref.read doneRef)) do
    i <- Ref.read iRef
    if i >= total then
      void (Ref.write true doneRef)
    else do
      let line = unsafePartial (Array.unsafeIndex lines i)
      case stripBlockQuoteMarker line of
        Just stripped -> do
          void (STArray.push stripped buf)
          let sc = toCodes stripped
          let sl = Array.length sc
          let sind = measureIndent sc 0 sl
          let opensPara = sind.nns < sl && sind.indent <= 3 && not (isParagraphInterrupt sc sind.nns sl sind.indent) && unsafePartial (Array.unsafeIndex sc sind.nns) /= 62
          void (Ref.write opensPara lastWasOpenParaRef)
          void (Ref.write (i + 1) iRef)
        Nothing -> do
          -- Check lazy continuation line if previous line was an open paragraph
          canLazy <- Ref.read lastWasOpenParaRef
          let codes = toCodes line
          let len = Array.length codes
          let ind = measureIndent codes 0 len
          if canLazy && ind.nns < len && not (isParagraphInterrupt codes ind.nns len ind.indent) then do
            void (STArray.push line buf)
            void (Ref.write (i + 1) iRef)
          else
            void (Ref.write true doneRef)
  inner <- STArray.unsafeFreeze buf
  nextIdx <- Ref.read iRef
  pure { innerLines: inner, next: nextIdx }

-- ---------------------------------------------------------------------------
-- HTML Blocks (Types 1..7)
-- ---------------------------------------------------------------------------

matchHtmlBlockStart :: Array Int -> Int -> Int -> Boolean -> Maybe Int
matchHtmlBlockStart codes pos len allowType7
  | pos >= len || unsafePartial (Array.unsafeIndex codes pos) /= 60 = Nothing
  | otherwise =
      -- Type 2: <!--
      if pos + 3 < len && unsafePartial (Array.unsafeIndex codes (pos + 1)) == 33
        && unsafePartial (Array.unsafeIndex codes (pos + 2)) == 45
        && unsafePartial (Array.unsafeIndex codes (pos + 3)) == 45 then Just 2
      -- Type 3: <?
      else if pos + 1 < len && unsafePartial (Array.unsafeIndex codes (pos + 1)) == 63 then Just 3
      -- Type 5: <![CDATA[
      else if startsWithAscii codes pos len "<![CDATA[" then Just 5
      -- Type 4: <! + ASCII letter
      else if pos + 2 < len && unsafePartial (Array.unsafeIndex codes (pos + 1)) == 33 then
        if isAsciiAlpha (unsafePartial (Array.unsafeIndex codes (pos + 2))) then Just 4
        else Nothing
      else
        -- Check Type 1 (<pre, <script, <style, <textarea) and Type 6 (block tags)
        let
          isClose = pos + 1 < len && unsafePartial (Array.unsafeIndex codes (pos + 1)) == 47
          nameStart = if isClose then pos + 2 else pos + 1
        in
          if nameStart >= len then Nothing
          else if not (isAsciiAlpha (unsafePartial (Array.unsafeIndex codes nameStart))) then Nothing
          else
            let
              nameEnd = scanHtmlTagName codes (nameStart + 1) len
              tagName = sliceCodes codes nameStart nameEnd
              nextOk =
                if nameEnd >= len then true
                else
                  let nc = unsafePartial (Array.unsafeIndex codes nameEnd)
                  in
                    isSpaceOrTab nc
                      || nc == 62
                      || (nc == 47 && nameEnd + 1 < len && unsafePartial (Array.unsafeIndex codes (nameEnd + 1)) == 62)
              type1NextOk =
                if nameEnd >= len then true
                else
                  let nc = unsafePartial (Array.unsafeIndex codes nameEnd)
                  in isSpaceOrTab nc || nc == 62
            in
              if not isClose && isHtmlBlockType1Tag tagName && type1NextOk
              then Just 1
              else if nextOk && isHtmlBlockType6Tag tagName then Just 6
              else if allowType7 && isType7HtmlLine codes pos len then Just 7
              else Nothing

isType7HtmlLine :: Array Int -> Int -> Int -> Boolean
isType7HtmlLine codes pos len =
  case matchOpenTag codes pos len of
    Just e -> isBlankLine codes e len
    Nothing -> case matchCloseTag codes pos len of
      Just e -> isBlankLine codes e len
      Nothing -> false

scanHtmlTagName :: Array Int -> Int -> Int -> Int
scanHtmlTagName codes i len
  | i >= len = len
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in if isAsciiAlphaNum c || c == 45 then scanHtmlTagName codes (i + 1) len else i

parseHtmlBlock :: Array String -> Int -> Int -> Int -> { raw :: String, next :: Int }
parseHtmlBlock lines start total kind = ST.run do
  buf <- STArray.new
  iRef <- Ref.new start
  doneRef <- Ref.new false
  ST.while (map not (Ref.read doneRef)) do
    i <- Ref.read iRef
    if i >= total then
      void (Ref.write true doneRef)
    else do
      let line = unsafePartial (Array.unsafeIndex lines i)
      let codes = toCodes line
      let len = Array.length codes
      if (kind == 6 || kind == 7) && isBlankLine codes 0 len then
        void (Ref.write true doneRef)
      else do
        void (STArray.push line buf)
        void (Ref.write (i + 1) iRef)
        when (htmlBlockEndsOnLine kind line) (void (Ref.write true doneRef))
  arr <- STArray.unsafeFreeze buf
  nextIdx <- Ref.read iRef
  pure { raw: String.joinWith "\n" arr, next: nextIdx }

htmlBlockEndsOnLine :: Int -> String -> Boolean
htmlBlockEndsOnLine kind line = case kind of
  1 ->
    let lc = toLowerAsciiStr line
    in String.contains (String.Pattern "</pre>") lc
      || String.contains (String.Pattern "</script>") lc
      || String.contains (String.Pattern "</style>") lc
      || String.contains (String.Pattern "</textarea>") lc
  2 -> String.contains (String.Pattern "-->") line
  3 -> String.contains (String.Pattern "?>") line
  4 -> String.contains (String.Pattern ">") line
  5 -> String.contains (String.Pattern "]]>") line
  _ -> false

toLowerAsciiStr :: String -> String
toLowerAsciiStr s =
  let codes = toCodes s
  in fromCodes (map toLowerAscii codes)

-- ---------------------------------------------------------------------------
-- Bullet & Ordered Lists
-- ---------------------------------------------------------------------------

data ListMarkerKind
  = LMBullet Int -- char code: '-', '+', '*'
  | LMOrdered Int ListNumberDelim -- start number, Period | OneParen

derive instance eqListMarkerKind :: Eq ListMarkerKind

sameListKind :: ListMarkerKind -> ListMarkerKind -> Boolean
sameListKind (LMBullet a) (LMBullet b) = a == b
sameListKind (LMOrdered _ da) (LMOrdered _ db) = da == db
sameListKind _ _ = false

type ListMarkerMatch =
  { kind :: ListMarkerKind
  , contentIndent :: Int
  , firstLineRest :: String
  , isBlankFirst :: Boolean
  }

matchListMarker :: Array Int -> Int -> Int -> Int -> Boolean -> Maybe ListMarkerMatch
matchListMarker codes pos len indent interruptingPara
  | pos >= len || indent > 3 = Nothing
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes pos)
      in
        if c == 45 || c == 43 || c == 42 then -- '-', '+', '*'
          finishMarker (LMBullet c) (pos + 1) (indent + 1)
        else if isAsciiDigit c then
          let
            dEnd = scanDigits codes pos len
            dCount = dEnd - pos
          in
            if dCount < 1 || dCount > 9 || dEnd >= len then Nothing
            else
              let delimCh = unsafePartial (Array.unsafeIndex codes dEnd)
              in
                if delimCh /= 46 && delimCh /= 41 then Nothing -- '.' or ')'
                else
                  let
                    startNum = parseDigits codes pos dEnd
                    delim = if delimCh == 46 then Period else OneParen
                  in
                    -- CommonMark: ordered list interrupting paragraph must start with 1
                    if interruptingPara && startNum /= 1 then Nothing
                    else finishMarker (LMOrdered startNum delim) (dEnd + 1) (indent + dCount + 1)
        else
          Nothing
  where
  finishMarker kind afterPos afterCol =
    if afterPos >= len then
      -- Blank first line cannot interrupt a paragraph
      if interruptingPara then Nothing
      else Just { kind, contentIndent: afterCol + 1, firstLineRest: "", isBlankFirst: true }
    else
      let nextCh = unsafePartial (Array.unsafeIndex codes afterPos)
      in
        if not (isSpaceOrTab nextCh) then Nothing
        else
          let
            -- Measure visual spaces after marker
            sp = measureSpacesFrom codes afterPos len afterCol
          in
            if sp.nns >= len then
              if interruptingPara then Nothing
              else Just { kind, contentIndent: afterCol + 1, firstLineRest: "", isBlankFirst: true }
            else
              let spacesAfter = sp.col - afterCol
              in
                if spacesAfter > 4 then
                  -- Indented code block inside list item: padding is 1
                  let
                    contentIndent = afterCol + 1
                    rest = repeatSpaces (spacesAfter - 1) <> sliceCodes codes sp.nns len
                  in
                    Just { kind, contentIndent, firstLineRest: rest, isBlankFirst: false }
                else
                  let
                    contentIndent = afterCol + spacesAfter
                    rest = sliceCodes codes sp.nns len
                  in
                    Just { kind, contentIndent, firstLineRest: rest, isBlankFirst: false }

measureSpacesFrom :: Array Int -> Int -> Int -> Int -> { nns :: Int, col :: Int }
measureSpacesFrom codes start len initCol = go start initCol
  where
  go i col
    | i >= len = { nns: i, col }
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes i)
        in
          if c == 32 then go (i + 1) (col + 1)
          else if c == 9 then go (i + 1) (col + (4 - (col `mod` 4)))
          else { nns: i, col }

scanDigits :: Array Int -> Int -> Int -> Int
scanDigits codes i len
  | i >= len = len
  | isAsciiDigit (unsafePartial (Array.unsafeIndex codes i)) = scanDigits codes (i + 1) len
  | otherwise = i

parseDigits :: Array Int -> Int -> Int -> Int
parseDigits codes start end = go start 0
  where
  go i acc
    | i >= end = acc
    | otherwise = go (i + 1) (acc * 10 + (unsafePartial (Array.unsafeIndex codes i) - 48))

parseList
  :: Array String
  -> Int
  -> Int
  -> ListMarkerMatch
  -> RefMap
  -> { block :: RawBlockNode, next :: Int, refs :: RefMap }
parseList lines start total firstLm initRefs = ST.run do
  items <- STArray.new
  refsRef <- Ref.new initRefs
  looseRef <- Ref.new false
  iRef <- Ref.new start
  curLmRef <- Ref.new (Just firstLm)

  ST.while (map isJust (Ref.read curLmRef)) do
    mLm <- Ref.read curLmRef
    case mLm of
      Nothing -> pure unit
      Just lm -> do
        i0 <- Ref.read iRef
        let itemRes = collectListItemLines lines i0 total lm
        curRefs <- Ref.read refsRef
        let Tuple itemBlocks newRefs = parseBlockLines itemRes.itemLines curRefs
        void (Ref.write newRefs refsRef)
        when itemRes.hadInternalBlankBetweenBlocks (void (Ref.write true looseRef))
        void (STArray.push itemBlocks items)
        let nextIdx = itemRes.next
        void (Ref.write nextIdx iRef)
        -- Check if next non-blank line continues the same list
        let afterBlanks = skipBlankLines lines nextIdx total
        let hadBlankBetweenItems = afterBlanks > nextIdx
        if afterBlanks >= total then
          void (Ref.write Nothing curLmRef)
        else do
          let nextLine = unsafePartial (Array.unsafeIndex lines afterBlanks)
          let nc = toCodes nextLine
          let nl = Array.length nc
          let nind = measureIndent nc 0 nl
          if nind.indent <= 3 && isThematicBreak nc nind.nns nl then
            void (Ref.write Nothing curLmRef)
          else case matchListMarker nc nind.nns nl nind.indent false of
            Just nextLm | sameListKind firstLm.kind nextLm.kind -> do
              when hadBlankBetweenItems (void (Ref.write true looseRef))
              void (Ref.write afterBlanks iRef)
              void (Ref.write (Just nextLm) curLmRef)
            _ ->
              void (Ref.write Nothing curLmRef)

  itemsArr <- STArray.unsafeFreeze items
  isLoose <- Ref.read looseRef
  finalRefs <- Ref.read refsRef
  finalNext <- Ref.read iRef
  let
    tight = not isLoose
    block = case firstLm.kind of
      LMBullet _ -> RBBulletList tight itemsArr
      LMOrdered startNum delim ->
        RBOrderedList { start: startNum, numberStyle: Decimal, numberDelim: delim } tight itemsArr
  pure { block, next: finalNext, refs: finalRefs }

collectListItemLines
  :: Array String
  -> Int
  -> Int
  -> ListMarkerMatch
  -> { itemLines :: Array String, next :: Int, hadInternalBlankBetweenBlocks :: Boolean }
collectListItemLines lines start total lm = ST.run do
  buf <- STArray.new
  unless lm.isBlankFirst (void (STArray.push lm.firstLineRest buf))
  iRef <- Ref.new (start + 1)
  doneRef <- Ref.new false
  seenBlankRef <- Ref.new false
  internalBlankRef <- Ref.new false
  hasContentRef <- Ref.new (not lm.isBlankFirst)
  inFenceRef <- Ref.new (detectFenceStart lm.firstLineRest)

  -- If the item started on a blank line and the next line is also blank, the item is empty!
  if lm.isBlankFirst && start + 1 < total then do
    let nextL = unsafePartial (Array.unsafeIndex lines (start + 1))
    let nc = toCodes nextL
    when (isBlankLine nc 0 (Array.length nc)) (void (Ref.write true doneRef))
  else
    pure unit

  ST.while (map not (Ref.read doneRef)) do
    i <- Ref.read iRef
    if i >= total then
      void (Ref.write true doneRef)
    else do
      let line = unsafePartial (Array.unsafeIndex lines i)
      let codes = toCodes line
      let len = Array.length codes
      let ind = measureIndent codes 0 len
      mFence <- Ref.read inFenceRef
      if ind.nns >= len then do
        -- Blank line: peek ahead to see if another indented line belongs to this item
        let afterBlanks = skipBlankLines lines i total
        if afterBlanks >= total then
          void (Ref.write true doneRef)
        else do
          let peekLine = unsafePartial (Array.unsafeIndex lines afterBlanks)
          let pc = toCodes peekLine
          let pl = Array.length pc
          let pind = measureIndent pc 0 pl
          if pind.indent >= lm.contentIndent then do
            -- Blank lines are internal to this list item!
            ST.for i afterBlanks \_ -> void (STArray.push "" buf)
            hasC <- Ref.read hasContentRef
            when (hasC && not (isJust mFence)) (void (Ref.write true seenBlankRef))
            void (Ref.write afterBlanks iRef)
          else
            void (Ref.write true doneRef)
      else if ind.indent >= lm.contentIndent then do
        let stripped = stripIndentCols line lm.contentIndent
        seenB <- Ref.read seenBlankRef
        when seenB do
          void (Ref.write true internalBlankRef)
          void (Ref.write false seenBlankRef)
        void (Ref.write true hasContentRef)
        void (STArray.push stripped buf)
        -- Track fenced code state inside list item so blank lines inside code fences don't mark list loose
        case mFence of
          Just f -> do
            let sc = toCodes stripped
            let sl = Array.length sc
            let sind = measureIndent sc 0 sl
            when (sind.indent <= 3 && isFencedCodeClose sc sind.nns sl f.ch f.count)
              (void (Ref.write Nothing inFenceRef))
          Nothing ->
            void (Ref.write (detectFenceStart stripped) inFenceRef)
        void (Ref.write (i + 1) iRef)
      else do
        -- Lazy paragraph continuation inside list item?
        seenB <- Ref.read seenBlankRef
        hasC <- Ref.read hasContentRef
        if not seenB && hasC && not (isJust mFence)
          && not (isParagraphInterrupt codes ind.nns len ind.indent)
          && not (isJust (matchListMarker codes ind.nns len ind.indent false))
        then do
          void (STArray.push line buf)
          void (Ref.write (i + 1) iRef)
        else
          void (Ref.write true doneRef)

  arr <- STArray.unsafeFreeze buf
  nextIdx <- Ref.read iRef
  hadInternalBlank <- Ref.read internalBlankRef
  pure { itemLines: arr, next: nextIdx, hadInternalBlankBetweenBlocks: hadInternalBlank }

detectFenceStart :: String -> Maybe FenceOpen
detectFenceStart line =
  let
    codes = toCodes line
    len = Array.length codes
    ind = measureIndent codes 0 len
  in
    if ind.indent <= 3 then matchFencedCodeStart codes ind.nns len ind.indent else Nothing

skipBlankLines :: Array String -> Int -> Int -> Int
skipBlankLines lines i total
  | i >= total = total
  | otherwise =
      let
        line = unsafePartial (Array.unsafeIndex lines i)
        codes = toCodes line
      in
        if isBlankLine codes 0 (Array.length codes) then skipBlankLines lines (i + 1) total
        else i

-- ---------------------------------------------------------------------------
-- Paragraphs, Link Reference Definitions, Setext Headings, and GFM Pipe Tables
-- ---------------------------------------------------------------------------

isParagraphInterrupt :: Array Int -> Int -> Int -> Int -> Boolean
isParagraphInterrupt codes pos len indent
  | pos >= len = true
  | indent > 3 = false
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes pos)
      in
        c == 62 -- blockquote
          || isJust (matchAtxHeading codes pos len)
          || isJust (matchFencedCodeStart codes pos len indent)
          || isThematicBreak codes pos len
          || isJust (matchHtmlBlockStart codes pos len false)
          || isJust (matchListMarker codes pos len indent true)

matchSetextUnderline :: Array Int -> Int -> Int -> Maybe Int
matchSetextUnderline codes pos len
  | pos >= len = Nothing
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes pos)
      in
        if c /= 61 && c /= 45 then Nothing -- '=' or '-'
        else
          let rEnd = scanSame codes pos len c
          in
            if isBlankLine codes rEnd len then Just (if c == 61 then 1 else 2)
            else Nothing

parseParagraphOrTableOrSetext
  :: Array String
  -> Int
  -> Int
  -> RefMap
  -> { blocks :: Array RawBlockNode, next :: Int, refs :: RefMap }
parseParagraphOrTableOrSetext lines start total initRefs =
  -- First check if start + (start + 1) form a GFM pipe table!
  case tryParsePipeTable lines start total of
    Just tbl -> { blocks: [ tbl.block ], next: tbl.next, refs: initRefs }
    Nothing -> ST.run do
      paraLines <- STArray.new
      iRef <- Ref.new start
      doneRef <- Ref.new false
      setextLvlRef <- Ref.new 0

      ST.while (map not (Ref.read doneRef)) do
        i <- Ref.read iRef
        if i >= total then
          void (Ref.write true doneRef)
        else do
          let line = unsafePartial (Array.unsafeIndex lines i)
          let codes = toCodes line
          let len = Array.length codes
          let ind = measureIndent codes 0 len
          pLen <- STArray.length paraLines
          if ind.nns >= len then
            void (Ref.write true doneRef)
          else if pLen > 0 && ind.indent <= 3 && isJust (matchSetextUnderline codes ind.nns len) then do
            -- Setext heading underline (only if paragraph isn't purely link ref defs)
            curLines <- STArray.freeze paraLines
            let ext = extractLinkRefDefs (String.joinWith "\n" curLines) initRefs
            if trimAsciiSpacesTabs ext.rest /= "" then do
              case matchSetextUnderline codes ind.nns len of
                Just lvl -> void (Ref.write lvl setextLvlRef)
                Nothing -> pure unit
              void (Ref.write (i + 1) iRef)
              void (Ref.write true doneRef)
            else
              -- Previous lines were all link ref defs, so '---' is a thematic break!
              void (Ref.write true doneRef)
          else if pLen > 0 && isParagraphInterrupt codes ind.nns len ind.indent then
            void (Ref.write true doneRef)
          else if pLen > 0 && startsPipeTableAt lines i total then
            -- A pipe table starts on line `i`
            void (Ref.write true doneRef)
          else do
            void (STArray.push (trimLeadingSpacesTabs line) paraLines)
            void (Ref.write (i + 1) iRef)

      pLines <- STArray.unsafeFreeze paraLines
      nextIdx <- Ref.read iRef
      setextLvl <- Ref.read setextLvlRef
      let joined = String.joinWith "\n" pLines
      let ext = extractLinkRefDefs joined initRefs
      let trimmedRest = trimAsciiSpacesTabs ext.rest
      let
        outBlocks =
          if trimmedRest == "" then []
          else if setextLvl > 0 then [ RBHeading setextLvl trimmedRest ]
          else [ RBParagraph trimmedRest ]
      pure { blocks: outBlocks, next: nextIdx, refs: ext.refs }

-- | Extract zero or more CommonMark link reference definitions from the beginning of a paragraph string.
extractLinkRefDefs :: String -> RefMap -> { rest :: String, refs :: RefMap }
extractLinkRefDefs input initRefs =
  let
    codes = toCodes input
    len = Array.length codes
    go pos refs =
      let p0 = skipSpacesTabsIdx codes pos len
      in
        if p0 >= len || unsafePartial (Array.unsafeIndex codes p0) /= 91 then
          { rest: sliceCodes codes pos len, refs }
        else
          case parseLinkRefDefAt codes p0 len of
            Nothing -> { rest: sliceCodes codes pos len, refs }
            Just def ->
              let
                norm = normalizeRefLabel def.label
                refs' =
                  if norm == "" || Map.member norm refs then refs
                  else Map.insert norm { url: def.url, title: def.title } refs
              in
                go def.next refs'
  in
    go 0 initRefs

parseLinkRefDefAt
  :: Array Int
  -> Int
  -> Int
  -> Maybe { label :: String, url :: String, title :: String, next :: Int }
parseLinkRefDefAt codes start end = do
  lbl <- parseLinkLabel codes start end
  if lbl.next >= end || unsafePartial (Array.unsafeIndex codes lbl.next) /= 58 then Nothing
  else do
    let p1 = skipSpacesTabsAndOneNl codes (lbl.next + 1) end
    dest <- parseLinkDest codes p1 end
    -- Optional title after spaces/tabs or single newline
    let
      afterDestSpaces = skipSpacesTabsIdx codes dest.next end
      atEolAfterDest = afterDestSpaces >= end || unsafePartial (Array.unsafeIndex codes afterDestSpaces) == 10
      nextAfterDestLine =
        if afterDestSpaces < end && unsafePartial (Array.unsafeIndex codes afterDestSpaces) == 10 then
          afterDestSpaces + 1
        else
          afterDestSpaces
      pTitle = skipSpacesTabsAndOneNl codes dest.next end
    if pTitle > dest.next && pTitle < end then
      case parseLinkTitle codes pTitle end of
        Just t ->
          let afterTitle = skipSpacesTabsIdx codes t.next end
          in
            if afterTitle >= end || unsafePartial (Array.unsafeIndex codes afterTitle) == 10 then
              let nextPos = if afterTitle < end then afterTitle + 1 else afterTitle
              in Just { label: lbl.raw, url: dest.dest, title: t.title, next: nextPos }
            else if atEolAfterDest then
              Just { label: lbl.raw, url: dest.dest, title: "", next: nextAfterDestLine }
            else
              Nothing
        Nothing ->
          if atEolAfterDest then
            Just { label: lbl.raw, url: dest.dest, title: "", next: nextAfterDestLine }
          else
            Nothing
    else if atEolAfterDest then
      Just { label: lbl.raw, url: dest.dest, title: "", next: nextAfterDestLine }
    else
      Nothing

skipSpacesTabsAndOneNl :: Array Int -> Int -> Int -> Int
skipSpacesTabsAndOneNl codes pos end =
  let p1 = skipSpacesTabsIdx codes pos end
  in
    if p1 < end && unsafePartial (Array.unsafeIndex codes p1) == 10 then
      skipSpacesTabsIdx codes (p1 + 1) end
    else
      p1

-- ---------------------------------------------------------------------------
-- GFM Pipe Tables
-- ---------------------------------------------------------------------------

tryParsePipeTable
  :: Array String
  -> Int
  -> Int
  -> Maybe { block :: RawBlockNode, next :: Int }
tryParsePipeTable lines start total
  | start + 1 >= total = Nothing
  | otherwise =
      let
        hdrLine = unsafePartial (Array.unsafeIndex lines start)
        delimLine = unsafePartial (Array.unsafeIndex lines (start + 1))
      in
        case parseTableAlignments delimLine of
          Nothing -> Nothing
          Just aligns ->
            let hdrCells = splitPipeRow hdrLine
            in
              if Array.length hdrCells /= Array.length aligns || Array.length aligns == 0 then Nothing
              else
                -- Require at least one pipe in either header or delimiter line
                if not (String.contains (String.Pattern "|") hdrLine || String.contains (String.Pattern "|") delimLine) then Nothing
                else
                  let
                    ncols = Array.length aligns
                    res = collectTableBody lines (start + 2) total ncols
                  in
                    Just { block: RBTable aligns hdrCells res.rows, next: res.next }

startsPipeTableAt :: Array String -> Int -> Int -> Boolean
startsPipeTableAt lines i total =
  if i + 1 >= total then false
  else
    let
      hdr = unsafePartial (Array.unsafeIndex lines i)
      delim = unsafePartial (Array.unsafeIndex lines (i + 1))
    in
      hasPipeOrMatches hdr delim

hasPipeOrMatches :: String -> String -> Boolean
hasPipeOrMatches hdr delim =
  case parseTableAlignments delim of
    Nothing -> false
    Just aligns ->
      let hdrCells = splitPipeRow hdr
      in Array.length hdrCells == Array.length aligns
        && (String.contains (String.Pattern "|") hdr || String.contains (String.Pattern "|") delim)

collectTableBody :: Array String -> Int -> Int -> Int -> { rows :: Array (Array String), next :: Int }
collectTableBody lines start total ncols = ST.run do
  rows <- STArray.new
  iRef <- Ref.new start
  doneRef <- Ref.new false
  ST.while (map not (Ref.read doneRef)) do
    i <- Ref.read iRef
    if i >= total then
      void (Ref.write true doneRef)
    else do
      let line = unsafePartial (Array.unsafeIndex lines i)
      let codes = toCodes line
      let len = Array.length codes
      let ind = measureIndent codes 0 len
      if ind.nns >= len || isParagraphInterrupt codes ind.nns len ind.indent then
        void (Ref.write true doneRef)
      else do
        let cells0 = splitPipeRow line
        let cells = normalizeRowWidth cells0 ncols
        void (STArray.push cells rows)
        void (Ref.write (i + 1) iRef)
  arr <- STArray.unsafeFreeze rows
  nextIdx <- Ref.read iRef
  pure { rows: arr, next: nextIdx }

normalizeRowWidth :: Array String -> Int -> Array String
normalizeRowWidth cells ncols =
  let n = Array.length cells
  in
    if n == ncols then cells
    else if n > ncols then Array.slice 0 ncols cells
    else cells <> Array.replicate (ncols - n) ""

parseTableAlignments :: String -> Maybe (Array Alignment)
parseTableAlignments line =
  let
    trimmed = trimAsciiSpacesTabs line
    codes = toCodes trimmed
    len = Array.length codes
  in
    if len == 0 then Nothing
    else
      let cells = splitPipeRow trimmed
      in
        if Array.null cells then Nothing
        else parseCells cells 0 []
  where
  parseCells cells i acc
    | i >= Array.length cells = Just acc
    | otherwise =
        case parseAlignCell (unsafePartial (Array.unsafeIndex cells i)) of
          Nothing -> Nothing
          Just al -> parseCells cells (i + 1) (Array.snoc acc al)

parseAlignCell :: String -> Maybe Alignment
parseAlignCell raw =
  let
    s = trimAsciiSpacesTabs raw
    codes = toCodes s
    len = Array.length codes
  in
    if len == 0 then Nothing
    else
      let
        leftColon = unsafePartial (Array.unsafeIndex codes 0) == 58
        rightColon = unsafePartial (Array.unsafeIndex codes (len - 1)) == 58
        dStart = if leftColon then 1 else 0
        dEnd = if rightColon then len - 1 else len
      in
        if dEnd <= dStart then Nothing
        else if allDashes codes dStart dEnd then
          Just
            ( if leftColon && rightColon then AlignCenter
              else if leftColon then AlignLeft
              else if rightColon then AlignRight
              else AlignDefault
            )
        else
          Nothing

allDashes :: Array Int -> Int -> Int -> Boolean
allDashes codes i end
  | i >= end = true
  | unsafePartial (Array.unsafeIndex codes i) == 45 = allDashes codes (i + 1) end
  | otherwise = false

splitPipeRow :: String -> Array String
splitPipeRow line =
  let
    trimmed = trimAsciiSpacesTabs line
    codes = toCodes trimmed
    len = Array.length codes
    start = if len > 0 && unsafePartial (Array.unsafeIndex codes 0) == 124 then 1 else 0
    -- Strip trailing unescaped '|'
    end =
      if len > start && unsafePartial (Array.unsafeIndex codes (len - 1)) == 124 && not (isEscapedPipe codes (len - 1)) then
        len - 1
      else
        len
  in
    if start >= end then []
    else ST.run do
      cells <- STArray.new
      cur <- STArray.new
      iRef <- Ref.new start
      ST.while (map (\i -> i < end) (Ref.read iRef)) do
        i <- Ref.read iRef
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 92 && i + 1 < end && unsafePartial (Array.unsafeIndex codes (i + 1)) == 124 then do
          -- Escaped pipe '\|' -> literal '|'
          void (STArray.push 124 cur)
          void (Ref.write (i + 2) iRef)
        else if c == 124 then do
          cArr <- STArray.freeze cur
          void (STArray.push (trimAsciiSpacesTabs (fromCodes cArr)) cells)
          cLen <- STArray.length cur
          void (STArray.splice 0 cLen [] cur)
          void (Ref.write (i + 1) iRef)
        else do
          void (STArray.push c cur)
          void (Ref.write (i + 1) iRef)
      cArr <- STArray.unsafeFreeze cur
      void (STArray.push (trimAsciiSpacesTabs (fromCodes cArr)) cells)
      STArray.unsafeFreeze cells

isEscapedPipe :: Array Int -> Int -> Boolean
isEscapedPipe codes idx = countBackslashes (idx - 1) 0 `mod` 2 == 1
  where
  countBackslashes j acc
    | j >= 0 && unsafePartial (Array.unsafeIndex codes j) == 92 = countBackslashes (j - 1) (acc + 1)
    | otherwise = acc

-- ---------------------------------------------------------------------------
-- Phase 2: Materialize RawBlockNode -> Pandoc AST (Block)
-- ---------------------------------------------------------------------------

materializeBlocks :: RefMap -> Boolean -> Array RawBlockNode -> Array Block
materializeBlocks refs inTightItem = map (materializeBlock refs inTightItem)

materializeBlock :: RefMap -> Boolean -> RawBlockNode -> Block
materializeBlock refs inTightItem = case _ of
  RBHeading lvl raw ->
    Header lvl nullAttr (parseInlines refs raw)
  RBThematicBreak ->
    HorizontalRule
  RBCodeBlock info literal ->
    let
      lang = firstWord info
      attr = if lang == "" then nullAttr else { id: "", classes: [ lang ], kvs: [] }
    in
      CodeBlock attr literal
  RBHtmlBlock raw ->
    RawBlock (Format "html") raw
  RBParagraph raw ->
    let inlines = parseInlines refs raw
    in if inTightItem then Plain inlines else Para inlines
  RBBlockQuote inner ->
    BlockQuote (materializeBlocks refs false inner)
  RBBulletList tight items ->
    BulletList (map (materializeBlocks refs tight) items)
  RBOrderedList la tight items ->
    OrderedList la (map (materializeBlocks refs tight) items)
  RBTable aligns hdrCells bodyRows ->
    let
      colSpecs :: Array ColSpec
      colSpecs = map (\al -> { alignment: al, colWidth: ColWidthDefault }) aligns

      makeCell :: String -> Cell
      makeCell txt =
        let inlines = parseInlines refs txt
        in
          { attr: nullAttr
          , alignment: AlignDefault
          , rowSpan: 1
          , colSpan: 1
          , blocks: if Array.null inlines then [] else [ Plain inlines ]
          }

      makeRow :: Array String -> TableRow
      makeRow cells = { attr: nullAttr, cells: map makeCell cells }

      tableHead = { attr: nullAttr, rows: [ makeRow hdrCells ] }
      tableBody =
        { attr: nullAttr
        , rowHeadColumns: 0
        , headRows: []
        , bodyRows: map makeRow bodyRows
        }
      tableFoot = { attr: nullAttr, rows: [] }
    in
      Table nullAttr emptyCaption colSpecs tableHead [ tableBody ] tableFoot

-- ---------------------------------------------------------------------------
-- Low-level string/code scanning helpers
-- ---------------------------------------------------------------------------

firstWord :: String -> String
firstWord s =
  let
    codes = toCodes s
    len = Array.length codes
    i0 = skipSpacesTabsIdx codes 0 len
    i1 = scanWordEnd codes i0 len
  in
    sliceCodes codes i0 i1
  where
  scanWordEnd cs i l
    | i >= l = l
    | isAsciiWhitespace (unsafePartial (Array.unsafeIndex cs i)) = i
    | otherwise = scanWordEnd cs (i + 1) l

scanSame :: Array Int -> Int -> Int -> Int -> Int
scanSame codes i len ch
  | i >= len = len
  | unsafePartial (Array.unsafeIndex codes i) == ch = scanSame codes (i + 1) len ch
  | otherwise = i

scanBackSame :: Array Int -> Int -> Int -> Int -> Int
scanBackSame codes lo hi ch
  | hi > lo && unsafePartial (Array.unsafeIndex codes (hi - 1)) == ch = scanBackSame codes lo (hi - 1) ch
  | otherwise = hi

skipSpacesTabsIdx :: Array Int -> Int -> Int -> Int
skipSpacesTabsIdx codes i len
  | i >= len = len
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = skipSpacesTabsIdx codes (i + 1) len
  | otherwise = i

trimBackSpacesTabsIdx :: Array Int -> Int -> Int -> Int
trimBackSpacesTabsIdx codes lo hi
  | hi <= lo = hi
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes (hi - 1))) = trimBackSpacesTabsIdx codes lo (hi - 1)
  | otherwise = hi

trimAsciiSpacesTabs :: String -> String
trimAsciiSpacesTabs s =
  let
    codes = toCodes s
    len = Array.length codes
    a = skipSpacesTabsIdx codes 0 len
    b = trimBackSpacesTabsIdx codes a len
  in
    sliceCodes codes a b

trimLeadingSpacesTabs :: String -> String
trimLeadingSpacesTabs s =
  let
    codes = toCodes s
    len = Array.length codes
    a = skipSpacesTabsIdx codes 0 len
  in
    sliceCodes codes a len

startsWithAscii :: Array Int -> Int -> Int -> String -> Boolean
startsWithAscii codes pos len needle =
  let
    nc = toCodes needle
    nlen = Array.length nc
  in
    if pos + nlen > len then false
    else go 0 nc nlen
  where
  go k nc nlen
    | k >= nlen = true
    | unsafePartial (Array.unsafeIndex codes (pos + k)) == unsafePartial (Array.unsafeIndex nc k) = go (k + 1) nc nlen
    | otherwise = false
