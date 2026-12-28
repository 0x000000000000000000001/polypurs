module Pandoc.Reader.Inlines
  ( LinkDef
  , RefMap
  , parseInlines
  , tokenizePandocInlines
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Partial.Unsafe (unsafePartial)
import Pandoc.Reader.Entities (parseEntityAt)
import Pandoc.Reader.Scanner
  ( matchRawHtml
  , parseAutolinkEmail
  , parseAutolinkUri
  , parseLinkDest
  , parseLinkLabel
  , parseLinkTitle
  )
import Pandoc.Reader.Unicode
  ( fromCodes
  , isAsciiPunct
  , isAsciiWhitespace
  , isSpaceOrTab
  , isUnicodePunct
  , isUnicodeWhitespace
  , normalizeRefLabel
  , sliceCodes
  , toCodes
  )
import Pandoc.Types (Format(..), Inline(..), nullAttr)

type LinkDef =
  { url :: String
  , title :: String
  }

type RefMap = Map String LinkDef

-- Intermediate token stream used during CommonMark delimiter/bracket resolution.
data RawNode
  = RNText String
  | RNDelim Int Int Int Boolean Boolean -- charCode, origLen, curLen, canOpen, canClose
  | RNBracket Boolean Int -- isImage, sourceStartIdx
  | RNInline Inline
  | RNEmphed Int (Array RawNode) -- 1 = Emph, 2 = Strong, 3 = Strikeout
  | RNLinked Boolean (Array RawNode) String String -- isImage, children, url, title

-- | Parse a CommonMark + GFM strikethrough inline string into Pandoc AST inlines.
parseInlines :: RefMap -> String -> Array Inline
parseInlines refs input =
  let
    codes = toCodes input
    len = Array.length codes
  in
    if len == 0 then []
    else
      let
        rawTokens = scanAndResolveBrackets refs codes len
        resolved = processEmphasis rawTokens 0
      in
        tokenizePandocInlines (materializeRawNodes resolved)

-- | Phase 2A: Scan inline characters, code spans, autolinks, raw HTML, escapes, entities,
-- | delimiter runs, and resolve `[` / `![` / `]` brackets into links and images.
scanAndResolveBrackets :: RefMap -> Array Int -> Int -> Array RawNode
scanAndResolveBrackets refs codes len = ST.run do
  nodes <- STArray.new
  -- Bracket stack: { nodeIdx, isImage, srcStart, active }
  brackets <- STArray.new
  iRef <- Ref.new 0
  textStartRef <- Ref.new 0

  let
    flushText upTo = do
      ts <- Ref.read textStartRef
      when (upTo > ts) do
        void (STArray.push (RNText (sliceCodes codes ts upTo)) nodes)
      void (Ref.write upTo textStartRef)

    advanceTo nextPos = do
      void (Ref.write nextPos textStartRef)
      void (Ref.write nextPos iRef)

  ST.while (map (\i -> i < len) (Ref.read iRef)) do
    i <- Ref.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 10 then do -- '\n'
      -- Trim trailing spaces before newline; >= 2 spaces -> LineBreak
      ts <- Ref.read textStartRef
      let
        trimEnd = scanBackSpaces codes ts i
        trailingInBuf = i - trimEnd
      if trailingInBuf >= 2 then do
        flushText trimEnd
        void (STArray.push (RNInline LineBreak) nodes)
      else do
        -- Check if previous node was trailing spaces too
        flushText trimEnd
        if trailingInBuf == 0 then do
          -- Check if last pushed text ended with >=2 spaces
          nLen <- STArray.length nodes
          if nLen > 0 then do
            mLast <- STArray.peek (nLen - 1) nodes
            case mLast of
              Just (RNText prevStr) -> do
                let pCodes = toCodes prevStr
                let pLen = Array.length pCodes
                let pTrim = scanBackSpaces pCodes 0 pLen
                let pSpaces = pLen - pTrim
                if pSpaces >= 2 then do
                  void (STArray.poke (nLen - 1) (RNText (sliceCodes pCodes 0 pTrim)) nodes)
                  void (STArray.push (RNInline LineBreak) nodes)
                else if pSpaces == 1 then do
                  void (STArray.poke (nLen - 1) (RNText (sliceCodes pCodes 0 pTrim)) nodes)
                  void (STArray.push (RNInline SoftBreak) nodes)
                else
                  void (STArray.push (RNInline SoftBreak) nodes)
              _ -> void (STArray.push (RNInline SoftBreak) nodes)
          else
            void (STArray.push (RNInline SoftBreak) nodes)
        else
          void (STArray.push (RNInline SoftBreak) nodes)
      -- Skip leading spaces on the next line
      advanceTo (skipLeadingSpaces codes (i + 1) len)

    else if c == 92 then do -- '\\'
      flushText i
      if i + 1 < len then do
        let c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
        if c1 == 10 then do
          void (STArray.push (RNInline LineBreak) nodes)
          advanceTo (skipLeadingSpaces codes (i + 2) len)
        else if isAsciiPunct c1 then do
          void (STArray.push (RNText (fromCodes [ c1 ])) nodes)
          advanceTo (i + 2)
        else do
          void (STArray.push (RNText "\\") nodes)
          advanceTo (i + 1)
      else do
        void (STArray.push (RNText "\\") nodes)
        advanceTo (i + 1)

    else if c == 96 then do -- '`' code span
      flushText i
      let runEnd = countRun codes i len 96
      let tickLen = runEnd - i
      case findClosingBackticks codes runEnd len tickLen of
        Nothing -> do
          void (STArray.push (RNText (sliceCodes codes i runEnd)) nodes)
          advanceTo runEnd
        Just closeStart -> do
          let codeStr = decodeCodeSpan codes runEnd closeStart
          void (STArray.push (RNInline (Code nullAttr codeStr)) nodes)
          advanceTo (closeStart + tickLen)

    else if c == 38 then do -- '&' HTML entity
      case parseEntityAt codes i len of
        Nothing -> void (Ref.write (i + 1) iRef)
        Just ent -> do
          flushText i
          let decoded = if ent.cp2 == 0 then fromCodes [ ent.cp1 ] else fromCodes [ ent.cp1, ent.cp2 ]
          void (STArray.push (RNText decoded) nodes)
          advanceTo ent.next

    else if c == 60 then do -- '<' autolink or raw HTML
      case parseAutolinkUri codes i len of
        Just al -> do
          flushText i
          void (STArray.push (RNInline (Link nullAttr [ Str al.uri ] { url: al.uri, title: "" })) nodes)
          advanceTo al.next
        Nothing -> case parseAutolinkEmail codes i len of
          Just em -> do
            flushText i
            void (STArray.push (RNInline (Link nullAttr [ Str em.email ] { url: "mailto:" <> em.email, title: "" })) nodes)
            advanceTo em.next
          Nothing -> case matchRawHtml codes i len of
            Just htmlEnd -> do
              flushText i
              void (STArray.push (RNInline (RawInline (Format "html") (sliceCodes codes i htmlEnd))) nodes)
              advanceTo htmlEnd
            Nothing ->
              void (Ref.write (i + 1) iRef)

    else if c == 42 || c == 95 || c == 126 then do -- '*', '_', '~'
      flushText i
      let runEnd = countRun codes i len c
      let runLen = runEnd - i
      let before = if i > 0 then unsafePartial (Array.unsafeIndex codes (i - 1)) else 10
      let after = if runEnd < len then unsafePartial (Array.unsafeIndex codes runEnd) else 10
      let beforeWs = isUnicodeWhitespace before
      let afterWs = isUnicodeWhitespace after
      let beforePunct = isUnicodePunct before
      let afterPunct = isUnicodePunct after
      let leftFlanking = not afterWs && (not afterPunct || beforeWs || beforePunct)
      let rightFlanking = not beforeWs && (not beforePunct || afterWs || afterPunct)
      let
        canOpen =
          if c == 95 then leftFlanking && (not rightFlanking || beforePunct)
          else if c == 126 then runLen <= 2 && leftFlanking
          else leftFlanking
        canClose =
          if c == 95 then rightFlanking && (not leftFlanking || afterPunct)
          else if c == 126 then runLen <= 2 && rightFlanking
          else rightFlanking
      if canOpen || canClose then
        void (STArray.push (RNDelim c runLen runLen canOpen canClose) nodes)
      else
        void (STArray.push (RNText (sliceCodes codes i runEnd)) nodes)
      advanceTo runEnd

    else if c == 91 then do -- '['
      flushText i
      idx <- STArray.length nodes
      void (STArray.push (RNBracket false (i + 1)) nodes)
      void (STArray.push { nodeIdx: idx, isImage: false, srcStart: i + 1, active: true } brackets)
      advanceTo (i + 1)

    else if c == 33 && i + 1 < len && unsafePartial (Array.unsafeIndex codes (i + 1)) == 91 then do -- '!['
      flushText i
      idx <- STArray.length nodes
      void (STArray.push (RNBracket true (i + 2)) nodes)
      void (STArray.push { nodeIdx: idx, isImage: true, srcStart: i + 2, active: true } brackets)
      advanceTo (i + 2)

    else if c == 93 then do -- ']'
      flushText i
      bLen <- STArray.length brackets
      if bLen == 0 then do
        void (STArray.push (RNText "]") nodes)
        advanceTo (i + 1)
      else do
        mOpener <- STArray.pop brackets
        case mOpener of
          Nothing -> do
            void (STArray.push (RNText "]") nodes)
            advanceTo (i + 1)
          Just opener ->
            if not opener.active then do
              -- Replace opener marker with literal text
              void (STArray.poke opener.nodeIdx (RNText (if opener.isImage then "![" else "[")) nodes)
              void (STArray.push (RNText "]") nodes)
              advanceTo (i + 1)
            else do
              let mMatch = matchLinkOrRef refs codes i len opener.srcStart
              case mMatch of
                Nothing -> do
                  void (STArray.poke opener.nodeIdx (RNText (if opener.isImage then "![" else "[")) nodes)
                  void (STArray.push (RNText "]") nodes)
                  advanceTo (i + 1)
                Just matched -> do
                  -- Extract inner nodes [opener.nodeIdx + 1 .. end)
                  nLen <- STArray.length nodes
                  innerBuf <- STArray.new
                  ST.for (opener.nodeIdx + 1) nLen \k -> do
                    mItem <- STArray.peek k nodes
                    case mItem of
                      Just item -> void (STArray.push item innerBuf)
                      Nothing -> pure unit
                  innerArr <- STArray.unsafeFreeze innerBuf
                  let resolvedInner = processEmphasis innerArr 0
                  -- Shrink nodes back to opener.nodeIdx
                  void (STArray.splice opener.nodeIdx (nLen - opener.nodeIdx) [ RNLinked opener.isImage resolvedInner matched.url matched.title ] nodes)
                  -- If this was a link (not image), deactivate all earlier non-image brackets
                  when (not opener.isImage) do
                    remB <- STArray.length brackets
                    ST.for 0 remB \bk -> do
                      mBk <- STArray.peek bk brackets
                      case mBk of
                        Just b | not b.isImage -> void (STArray.poke bk (b { active = false }) brackets)
                        _ -> pure unit
                  advanceTo matched.next

    else
      void (Ref.write (i + 1) iRef)

  flushText len
  -- Convert any remaining unclosed bracket markers to literal text
  remB <- STArray.length brackets
  ST.for 0 remB \bk -> do
    mBk <- STArray.peek bk brackets
    case mBk of
      Just b -> void (STArray.poke b.nodeIdx (RNText (if b.isImage then "![" else "[")) nodes)
      Nothing -> pure unit
  STArray.unsafeFreeze nodes

matchLinkOrRef
  :: RefMap
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Maybe { url :: String, title :: String, next :: Int }
matchLinkOrRef refs codes closeIdx end labelStart =
  -- 1. Inline link: `](dest "title")`
  if closeIdx + 1 < end && unsafePartial (Array.unsafeIndex codes (closeIdx + 1)) == 40 then
    case parseInlineLinkTail codes (closeIdx + 2) end of
      Just res -> Just res
      Nothing -> tryReferenceLink refs codes closeIdx end labelStart
  else
    tryReferenceLink refs codes closeIdx end labelStart

parseInlineLinkTail :: Array Int -> Int -> Int -> Maybe { url :: String, title :: String, next :: Int }
parseInlineLinkTail codes start end =
  let p0 = skipInlineWs codes start end
  in
    if p0 >= end then Nothing
    else if unsafePartial (Array.unsafeIndex codes p0) == 41 then
      Just { url: "", title: "", next: p0 + 1 }
    else
      case parseLinkDest codes p0 end of
        Nothing -> Nothing
        Just d ->
          let p1 = skipInlineWs codes d.next end
          in
            if p1 >= end then Nothing
            else if unsafePartial (Array.unsafeIndex codes p1) == 41 then
              Just { url: d.dest, title: "", next: p1 + 1 }
            else if p1 > d.next then
              case parseLinkTitle codes p1 end of
                Nothing -> Nothing
                Just t ->
                  let p2 = skipInlineWs codes t.next end
                  in
                    if p2 < end && unsafePartial (Array.unsafeIndex codes p2) == 41 then
                      Just { url: d.dest, title: t.title, next: p2 + 1 }
                    else
                      Nothing
            else
              Nothing

tryReferenceLink
  :: RefMap
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Maybe { url :: String, title :: String, next :: Int }
tryReferenceLink refs codes closeIdx end labelStart =
  -- Full reference link: `[text][label]`
  if closeIdx + 1 < end && unsafePartial (Array.unsafeIndex codes (closeIdx + 1)) == 91 then
    if closeIdx + 2 < end && unsafePartial (Array.unsafeIndex codes (closeIdx + 2)) == 93 then
      -- Collapsed reference link: `[text][]`
      let norm = normalizeRefLabel (sliceCodes codes labelStart closeIdx)
      in case Map.lookup norm refs of
        Just def -> Just { url: def.url, title: def.title, next: closeIdx + 3 }
        Nothing -> Nothing
    else
      case parseLinkLabel codes (closeIdx + 1) end of
        Just lbl ->
          let norm = normalizeRefLabel lbl.raw
          in case Map.lookup norm refs of
            Just def -> Just { url: def.url, title: def.title, next: lbl.next }
            Nothing -> Nothing
        Nothing -> shortcutRef
  else
    shortcutRef
  where
  shortcutRef =
    let
      rawLbl = sliceCodes codes labelStart closeIdx
      norm = normalizeRefLabel rawLbl
    in
      if norm == "" then Nothing
      else case Map.lookup norm refs of
        Just def -> Just { url: def.url, title: def.title, next: closeIdx + 1 }
        Nothing -> Nothing

-- | Phase 2B: CommonMark emphasis & GFM strikethrough delimiter resolution on a flat token array.
processEmphasis :: Array RawNode -> Int -> Array RawNode
processEmphasis input _ = ST.run do
  -- Represent active nodes in a mutable array; resolve inner-most matching closer/opener pairs
  arr <- STArray.thaw input
  -- Collect delimiter entries: { idx, ch, origLen, curLen, canOpen, canClose }
  -- Simpler & 100% exact: repeatedly scan left-to-right for the first closing delimiter
  -- that matches a preceding opening delimiter, wrap their slice, and continue.
  ciRef <- Ref.new 0
  ST.while
    ( do
        ci <- Ref.read ciRef
        n <- STArray.length arr
        pure (ci < n)
    )
    do
      ci <- Ref.read ciRef
      mNode <- STArray.peek ci arr
      case mNode of
        Just (RNDelim cCh cOrig cLen cOpen cClose) | cClose && cLen > 0 -> do
          mOpenIdx <- findMatchingOpener arr ci cCh cOrig cLen cOpen
          case mOpenIdx of
            Nothing -> void (Ref.write (ci + 1) ciRef)
            Just oi -> do
              mOpen <- STArray.peek oi arr
              case mOpen of
                Just (RNDelim oCh oOrig oLen oOpen oClose) -> do
                  let
                    useCount =
                      if cCh == 126 then
                        if oLen == cLen then oLen else 0
                      else if oLen >= 2 && cLen >= 2 then 2
                      else 1
                  if useCount == 0 then
                    void (Ref.write (ci + 1) ciRef)
                  else do
                    innerBuf <- STArray.new
                    ST.for (oi + 1) ci \k -> do
                      mK <- STArray.peek k arr
                      case mK of
                        Just (RNDelim dCh _ dLen _ _) ->
                          void (STArray.push (RNText (repeatCode dCh dLen)) innerBuf)
                        Just other -> void (STArray.push other innerBuf)
                        Nothing -> pure unit
                    innerArr <- STArray.unsafeFreeze innerBuf
                    let
                      kind =
                        if cCh == 126 then 3
                        else if useCount == 2 then 2
                        else 1
                      wrapped = RNEmphed kind innerArr
                      newOpenLen = oLen - useCount
                      newCloseLen = cLen - useCount
                      replacement =
                        (if newOpenLen > 0 then [ RNDelim oCh oOrig newOpenLen oOpen oClose ] else [])
                          <> [ wrapped ]
                          <> (if newCloseLen > 0 then [ RNDelim cCh cOrig newCloseLen cOpen true ] else [])
                    void (STArray.splice oi (ci - oi + 1) replacement arr)
                    let nextCi = oi + (if newOpenLen > 0 then 1 else 0) + 1
                    void (Ref.write nextCi ciRef)
                _ -> void (Ref.write (ci + 1) ciRef)
        _ -> void (Ref.write (ci + 1) ciRef)
  finalLen <- STArray.length arr
  ST.for 0 finalLen \k -> do
    mK <- STArray.peek k arr
    case mK of
      Just (RNDelim dCh _ dLen _ _) ->
        void (STArray.poke k (RNText (repeatCode dCh dLen)) arr)
      _ -> pure unit
  STArray.unsafeFreeze arr

findMatchingOpener :: forall r. STArray r RawNode -> Int -> Int -> Int -> Int -> Boolean -> ST r (Maybe Int)
findMatchingOpener arr closeIdx ch closeOrig closeLen closeCanOpen = do
  iRef <- Ref.new (closeIdx - 1)
  foundRef <- Ref.new (-1)
  ST.while
    ( do
        i <- Ref.read iRef
        f <- Ref.read foundRef
        pure (i >= 0 && f < 0)
    )
    do
      i <- Ref.read iRef
      mNode <- STArray.peek i arr
      case mNode of
        Just (RNDelim oCh oOrig oLen oOpen oClose) | oCh == ch && oOpen && oLen > 0 ->
          if ch == 126 then
            if oLen == closeLen then void (Ref.write i foundRef)
            else void (Ref.write (i - 1) iRef)
          else
            let
              ruleOf3Ok =
                if (oClose || closeCanOpen) && ((oOrig + closeOrig) `mod` 3 == 0) then
                  (oOrig `mod` 3 == 0) && (closeOrig `mod` 3 == 0)
                else
                  true
            in
              if ruleOf3Ok then void (Ref.write i foundRef)
              else void (Ref.write (i - 1) iRef)
        _ -> void (Ref.write (i - 1) iRef)
  res <- Ref.read foundRef
  pure (if res < 0 then Nothing else Just res)

materializeRawNodes :: Array RawNode -> Array Inline
materializeRawNodes nodes = ST.run do
  buf <- STArray.new
  ST.for 0 (Array.length nodes) \i ->
    case unsafePartial (Array.unsafeIndex nodes i) of
      RNText s -> when (s /= "") (void (STArray.push (Str s) buf))
      RNDelim ch _ cnt _ _ -> void (STArray.push (Str (repeatCode ch cnt)) buf)
      RNBracket isImg _ -> void (STArray.push (Str (if isImg then "![" else "[")) buf)
      RNInline il -> void (STArray.push il buf)
      RNEmphed kind cs -> do
        let inlines = tokenizePandocInlines (materializeRawNodes cs)
        let
          node =
            if kind == 1 then Emph inlines
            else if kind == 2 then Strong inlines
            else Strikeout inlines
        void (STArray.push node buf)
      RNLinked isImg cs url title -> do
        let inlines = tokenizePandocInlines (materializeRawNodes cs)
        let
          node =
            if isImg then Image nullAttr inlines { url, title }
            else Link nullAttr inlines { url, title }
        void (STArray.push node buf)
  STArray.unsafeFreeze buf

-- | Coalesce adjacent `Str` nodes and split ASCII spaces into Pandoc `Space` tokens,
-- | matching Haskell `commonmark-pandoc`'s exact `Str`/`Space` representation!
tokenizePandocInlines :: Array Inline -> Array Inline
tokenizePandocInlines xs = ST.run do
  out <- STArray.new
  strBuf <- STArray.new
  let
    flushStrBuf = do
      n <- STArray.length strBuf
      when (n > 0) do
        parts <- STArray.freeze strBuf
        let combined = String.joinWith "" parts
        emitSplitSpaces out combined
        void (STArray.splice 0 n [] strBuf)
  ST.for 0 (Array.length xs) \i ->
    case unsafePartial (Array.unsafeIndex xs i) of
      Str s -> void (STArray.push s strBuf)
      other -> do
        flushStrBuf
        void (STArray.push other out)
  flushStrBuf
  STArray.unsafeFreeze out

-- | Split a combined raw text string on ASCII spaces/tabs into alternating `Str` and `Space`.
-- | Matches Pandoc's `commonmark-pandoc` tokenization (runs of spaces/tabs emit a single `Space`).
emitSplitSpaces :: forall r. STArray r Inline -> String -> ST r Unit
emitSplitSpaces out s =
  let
    codes = toCodes s
    len = Array.length codes
  in
    if len == 0 then pure unit
    else do
      iRef <- Ref.new 0
      ST.while (map (\i -> i < len) (Ref.read iRef)) do
        i <- Ref.read iRef
        let c = unsafePartial (Array.unsafeIndex codes i)
        if isSpaceOrTab c then do
          let j = skipSpacesTabs codes (i + 1) len
          void (STArray.push Space out)
          void (Ref.write j iRef)
        else do
          let j = scanNonSpaceTab codes (i + 1) len
          void (STArray.push (Str (sliceCodes codes i j)) out)
          void (Ref.write j iRef)

skipSpacesTabs :: Array Int -> Int -> Int -> Int
skipSpacesTabs codes i len
  | i >= len = len
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = skipSpacesTabs codes (i + 1) len
  | otherwise = i

scanNonSpaceTab :: Array Int -> Int -> Int -> Int
scanNonSpaceTab codes i len
  | i >= len = len
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = i
  | otherwise = scanNonSpaceTab codes (i + 1) len

scanBackSpaces :: Array Int -> Int -> Int -> Int
scanBackSpaces codes lo hi
  | hi > lo && unsafePartial (Array.unsafeIndex codes (hi - 1)) == 32 = scanBackSpaces codes lo (hi - 1)
  | otherwise = hi

skipLeadingSpaces :: Array Int -> Int -> Int -> Int
skipLeadingSpaces codes i len
  | i >= len = len
  | unsafePartial (Array.unsafeIndex codes i) == 32 = skipLeadingSpaces codes (i + 1) len
  | otherwise = i

skipInlineWs :: Array Int -> Int -> Int -> Int
skipInlineWs codes i len
  | i >= len = len
  | isAsciiWhitespace (unsafePartial (Array.unsafeIndex codes i)) = skipInlineWs codes (i + 1) len
  | otherwise = i

countRun :: Array Int -> Int -> Int -> Int -> Int
countRun codes i len target
  | i >= len = len
  | unsafePartial (Array.unsafeIndex codes i) == target = countRun codes (i + 1) len target
  | otherwise = i

findClosingBackticks :: Array Int -> Int -> Int -> Int -> Maybe Int
findClosingBackticks codes i len targetLen
  | i >= len = Nothing
  | unsafePartial (Array.unsafeIndex codes i) == 96 =
      let rEnd = countRun codes i len 96
      in if rEnd - i == targetLen then Just i else findClosingBackticks codes rEnd len targetLen
  | otherwise = findClosingBackticks codes (i + 1) len targetLen

decodeCodeSpan :: Array Int -> Int -> Int -> String
decodeCodeSpan codes start end =
  let
    -- Replace line endings with spaces
    mapped = ST.run do
      buf <- STArray.new
      ST.for start end \k -> do
        let c = unsafePartial (Array.unsafeIndex codes k)
        void (STArray.push (if c == 10 || c == 13 then 32 else c) buf)
      STArray.unsafeFreeze buf
    n = Array.length mapped
    allSpaces = isAllSpaces mapped 0 n
  in
    if n >= 2 && not allSpaces
      && unsafePartial (Array.unsafeIndex mapped 0) == 32
      && unsafePartial (Array.unsafeIndex mapped (n - 1)) == 32
    then sliceCodes mapped 1 (n - 1)
    else fromCodes mapped

isAllSpaces :: Array Int -> Int -> Int -> Boolean
isAllSpaces codes i n
  | i >= n = true
  | unsafePartial (Array.unsafeIndex codes i) == 32 = isAllSpaces codes (i + 1) n
  | otherwise = false

repeatCode :: Int -> Int -> String
repeatCode ch n = fromCodes (Array.replicate n ch)
