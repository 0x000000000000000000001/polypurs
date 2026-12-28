module CMark.Blocks
  ( BlockArena
  , parseBlocks
  , parseBlocksArena
  , trimCodesSlice
  , decodeListType
  , splitTableRow
  , parseTableDelimiterRow
  , normalizeTableRow
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Int.Bits (complement, shl, (.&.), (.|.))
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.String as String
import Data.String.CodeUnits as CU
import Partial.Unsafe (unsafePartial)
import CMark.AST (Alignment(..), Block(..), Inline, ListType(..), Options, RefMap)
import CMark.Blocks.Arena
  ( advanceNextNonSpace
  , checkListTight
  , clearBlankChain
  , extractTaskPrefixST
  , markNodeBlank
  , pushCursorLine
  , removeEmptyRefDefPara
  , sAux0
  , sAux1
  , sAux2
  , sAux3
  , sFirstChild
  , sLastChild
  , sLineHead
  , sLineTail
  , sMeta
  , sNext
  , sParent
  , sPrev
  , sTag
  , stAllClosed
  , stAllMatched
  , stCurBlank
  , stCurCol
  , stCurIndent
  , stCurLen
  , stCurLine
  , stCurNns
  , stCurNnsCol
  , stCurOff
  , stCurPartTab
  , stLastMatched
  , stLineCap
  , stLmDelim
  , stLmMarkerOff
  , stLmPadding
  , stLmStart
  , stNextLineIdx
  , stNextNodeId
  , stOldTip
  , stTip
  , tBlockQuote
  , tCodeFinal
  , tDocument
  , tFencedCode
  , tHeading
  , tHtmlBlock
  , tHtmlFinal
  , tIndentedCode
  , tList
  , tListItem
  , tParagraph
  , tParagraphFinal
  , tTable
  , tThematicBreak
  , trimSpacesTabsEndST
  , unlinkChild
  )
import CMark.Entities (unescapeString)
import CMark.Inlines (parseInlines, parseInlinesSlice)
import CMark.Scanner
  ( fromCodes
  , isHtmlBlockType1Tag
  , isHtmlBlockType6Tag
  , isSpaceOrTab
  , matchCloseTagBounded
  , matchOpenTagFastBounded
  , parseLinkDestBounded
  , parseLinkLabelSpan
  , parseLinkTitleBounded
  , sliceString
  , toCodes
  )
import CMark.Unicode (isAsciiAlpha, isAsciiDigit, normalizeLabelSlice, toLowerAscii)

-- Top-level self-recursive pure helpers (preventing LetRec inlining into ST workers)

codeAtLen :: Array Int -> Int -> Int -> Int
codeAtLen codes len i =
  if i >= 0 then
    if i < len then unsafePartial (Array.unsafeIndex codes i)
    else -1
  else -1

isBlankSpan :: Array Int -> Int -> Int -> Boolean
isBlankSpan codes i end
  | i >= end = true
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = isBlankSpan codes (i + 1) end
  | otherwise = false

startsWithOpenBracketCodes :: Array Int -> Int -> Int -> Boolean
startsWithOpenBracketCodes codes i end
  | i >= end = false
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 91 then true
        else if isSpaceOrTab c then startsWithOpenBracketCodes codes (i + 1) end
        else false

hasNewlineSpan :: Array Int -> Int -> Int -> Boolean
hasNewlineSpan codes i end
  | i >= end = false
  | unsafePartial (Array.unsafeIndex codes i) == 10 = true
  | otherwise = hasNewlineSpan codes (i + 1) end

trimSpacesTabsEndIdx :: Array Int -> Int -> Int -> Int
trimSpacesTabsEndIdx codes start i
  | i <= start = start
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes (i - 1))) = trimSpacesTabsEndIdx codes start (i - 1)
  | otherwise = i

-- Module-local block arena primitives (stride 11: base = id * 11, zero cross-crate call overhead,
-- zero STArray.length boxing).
allocNodeLocal :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST r Int
allocNodeLocal nodeInts stateInts tag startLine = do
  id <- unsafePartial (STArrayP.peek stNextNodeId stateInts)
  unsafePartial (STArrayP.poke stNextNodeId (id + 1) stateInts)
  void (STArray.push (-1) nodeInts) -- 0 parent
  void (STArray.push (-1) nodeInts) -- 1 firstChild / lineHead
  void (STArray.push (-1) nodeInts) -- 2 lastChild / lineTail
  void (STArray.push (-1) nodeInts) -- 3 prev
  void (STArray.push (-1) nodeInts) -- 4 next
  void (STArray.push ((startLine `shl` 3) .|. 1) nodeInts) -- 5 meta: open=1
  void (STArray.push tag nodeInts) -- 6 tag
  void (STArray.push 0 nodeInts) -- 7 aux0
  void (STArray.push 0 nodeInts) -- 8 aux1
  void (STArray.push 0 nodeInts) -- 9 aux2
  void (STArray.push 0 nodeInts) -- 10 aux3
  pure id

allocClosedHeadingLocal :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST r Int
allocClosedHeadingLocal nodeInts stateInts startLine level hStart hEnd = do
  id <- unsafePartial (STArrayP.peek stNextNodeId stateInts)
  unsafePartial (STArrayP.poke stNextNodeId (id + 1) stateInts)
  void (STArray.push (-1) nodeInts) -- 0 parent
  void (STArray.push (-1) nodeInts) -- 1 lineHead
  void (STArray.push (-1) nodeInts) -- 2 lineTail
  void (STArray.push (-1) nodeInts) -- 3 prev
  void (STArray.push (-1) nodeInts) -- 4 next
  void (STArray.push (startLine `shl` 3) nodeInts) -- 5 meta: open=0 (pre-closed)
  void (STArray.push tHeading nodeInts) -- 6 tag
  void (STArray.push level nodeInts) -- 7 aux0
  void (STArray.push hStart nodeInts) -- 8 aux1
  void (STArray.push hEnd nodeInts) -- 9 aux2
  void (STArray.push 0 nodeInts) -- 10 aux3
  pure id

pushNodeSpanLocal :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST r Unit
pushNodeSpanLocal nodeInts lineInts stateInts id ls le pad = do
  idx <- unsafePartial (STArrayP.peek stNextLineIdx stateInts)
  unsafePartial (STArrayP.poke stNextLineIdx (idx + 4) stateInts)
  cap <- unsafePartial (STArrayP.peek stLineCap stateInts)
  if idx < cap then do
    unsafePartial (STArrayP.poke idx ls lineInts)
    unsafePartial (STArrayP.poke (idx + 1) le lineInts)
    unsafePartial (STArrayP.poke (idx + 2) pad lineInts)
    unsafePartial (STArrayP.poke (idx + 3) (-1) lineInts)
  else do
    void (STArray.push ls lineInts)
    void (STArray.push le lineInts)
    void (STArray.push pad lineInts)
    void (STArray.push (-1) lineInts)
    unsafePartial (STArrayP.poke stLineCap (idx + 4) stateInts)
  let base = id * 11
  tailIdx <- unsafePartial (STArrayP.peek (base + sLineTail) nodeInts)
  if tailIdx == -1 then do
    unsafePartial (STArrayP.poke (base + sLineHead) idx nodeInts)
    unsafePartial (STArrayP.poke (base + sLineTail) idx nodeInts)
  else do
    unsafePartial (STArrayP.poke (tailIdx + 3) idx lineInts)
    unsafePartial (STArrayP.poke (base + sLineTail) idx nodeInts)

appendChildLocal :: forall r. STArray r Int -> Int -> Int -> ST r Unit
appendChildLocal nodeInts parentId childId = do
  let pBase = parentId * 11
  let cBase = childId * 11
  prev <- unsafePartial (STArrayP.peek (pBase + sLastChild) nodeInts)
  unsafePartial (STArrayP.poke (cBase + sParent) parentId nodeInts)
  unsafePartial (STArrayP.poke (cBase + sPrev) prev nodeInts)
  unsafePartial (STArrayP.poke (cBase + sNext) (-1) nodeInts)
  if prev == -1 then do
    unsafePartial (STArrayP.poke (pBase + sFirstChild) childId nodeInts)
    unsafePartial (STArrayP.poke (pBase + sLastChild) childId nodeInts)
  else do
    unsafePartial (STArrayP.poke ((prev * 11) + sNext) childId nodeInts)
    unsafePartial (STArrayP.poke (pBase + sLastChild) childId nodeInts)

skipSpacesTabsLoop :: Array Int -> Int -> Int -> Int
skipSpacesTabsLoop codes end i
  | i >= end = end
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = skipSpacesTabsLoop codes end (i + 1)
  | otherwise = i

countCharRunLoop :: Array Int -> Int -> Int -> Int -> Int -> Int
countCharRunLoop codes end p0 ch i
  | i >= end = i - p0
  | unsafePartial (Array.unsafeIndex codes i) == ch = countCharRunLoop codes end p0 ch (i + 1)
  | otherwise = i - p0

hasCharInSpan :: Array Int -> Int -> Int -> Int -> Boolean
hasCharInSpan codes end ch i
  | i >= end = false
  | unsafePartial (Array.unsafeIndex codes i) == ch = true
  | otherwise = hasCharInSpan codes end ch (i + 1)

trimTrailingHashesLoop :: Array Int -> Int -> Int -> Int
trimTrailingHashesLoop codes contentStart i
  | i <= contentStart = contentStart
  | unsafePartial (Array.unsafeIndex codes (i - 1)) == 35 = trimTrailingHashesLoop codes contentStart (i - 1)
  | otherwise = i

atxHeadingContentEnd :: Array Int -> Int -> Int -> Int
atxHeadingContentEnd codes contentStart len =
  let
    end0 = trimSpacesTabsEndIdx codes contentStart len
    beforeHashes = trimTrailingHashesLoop codes contentStart end0
  in
    if beforeHashes < end0 then
      if beforeHashes == contentStart then contentStart
      else if isSpaceOrTab (unsafePartial (Array.unsafeIndex codes (beforeHashes - 1))) then
        trimSpacesTabsEndIdx codes contentStart beforeHashes
      else
        end0
    else
      end0

scanDigitsEnd :: Array Int -> Int -> Int -> Int -> Int
scanDigitsEnd codes len i digits
  | i >= len || digits >= 9 = i
  | isAsciiDigit (unsafePartial (Array.unsafeIndex codes i)) = scanDigitsEnd codes len (i + 1) (digits + 1)
  | otherwise = i

parseDigitsAcc :: Array Int -> Int -> Int -> Int -> Int
parseDigitsAcc codes end i acc
  | i >= end = acc
  | otherwise = parseDigitsAcc codes end (i + 1) (acc * 10 + (unsafePartial (Array.unsafeIndex codes i) - 48))

findNlCodes :: Array Int -> Int -> Int -> Int
findNlCodes codes i end
  | i >= end = end
  | unsafePartial (Array.unsafeIndex codes i) == 10 = i
  | otherwise = findNlCodes codes (i + 1) end

isThematicBreakLoop :: Array Int -> Int -> Int -> Int -> Int -> Boolean
isThematicBreakLoop codes c0 len i count
  | i >= len = count >= 3
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == c0 then isThematicBreakLoop codes c0 len (i + 1) (count + 1)
        else if isSpaceOrTab c then isThematicBreakLoop codes c0 len (i + 1) count
        else false

isTableDelimCandidateLoop :: Array Int -> Int -> Int -> Boolean -> Boolean
isTableDelimCandidateLoop codes len i hasDash
  | i >= len = hasDash
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 45 then isTableDelimCandidateLoop codes len (i + 1) true
        else if c == 124 || c == 58 || c == 32 || c == 9 then isTableDelimCandidateLoop codes len (i + 1) hasDash
        else false

trimCodesSlice :: Array Int -> Int -> Int -> String
trimCodesSlice codes start end =
  let
    lo = goLo start
      where
      goLo i
        | i >= end = end
        | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = goLo (i + 1)
        | otherwise = i
    hi = trimSpacesTabsEndIdx codes lo end
  in
    sliceString codes lo hi

patSpace :: String.Pattern
patSpace = String.Pattern " "

patTab :: String.Pattern
patTab = String.Pattern "\t"

endsWithSpaceOrTab :: String -> Boolean
endsWithSpaceOrTab s =
  isJust (CU.stripSuffix patSpace s) || isJust (CU.stripSuffix patTab s)

trimSpacesTabsBoth :: String -> String
trimSpacesTabsBoth s =
  if not (isJust (CU.stripPrefix patSpace s) || isJust (CU.stripPrefix patTab s) || endsWithSpaceOrTab s) then s
  else
    let
      codes = toCodes s
      len = Array.length codes
    in
      trimCodesSlice codes 0 len

restOfLineRaw :: Array Int -> Int -> Int -> Int -> Int -> String
restOfLineRaw codes off len partTab col =
  if partTab /= 0 then
    let
      charsToTab = 4 - (col `mod` 4)
      pad = fromCodes (Array.replicate charsToTab 32)
      tailStr = sliceString codes (off + 1) len
    in
      pad <> tailStr
  else
    sliceString codes off len

-- Mutable cursor operations in stateInts (in-place ST.while loops, zero record allocation)

findNextNonSpace :: forall r. Array Int -> STArray r Int -> ST r Unit
findNextNonSpace codes stateInts = do
  nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
  if nns < 0 then do
    len <- unsafePartial (STArrayP.peek stCurLen stateInts)
    off0 <- unsafePartial (STArrayP.peek stCurOff stateInts)
    col0 <- unsafePartial (STArrayP.peek stCurCol stateInts)
    offRef <- Ref.new off0
    colRef <- Ref.new col0
    blankRef <- Ref.new 0
    doneRef <- Ref.new false
    ST.while (map not (Ref.read doneRef)) do
      off <- Ref.read offRef
      if off >= len then do
        void (Ref.write 1 blankRef)
        void (Ref.write true doneRef)
      else do
        let c = unsafePartial (Array.unsafeIndex codes off)
        if c == 32 then do
          col <- Ref.read colRef
          void (Ref.write (off + 1) offRef)
          void (Ref.write (col + 1) colRef)
        else if c == 9 then do
          col <- Ref.read colRef
          void (Ref.write (off + 1) offRef)
          void (Ref.write (col + (4 - (col `mod` 4))) colRef)
        else
          void (Ref.write true doneRef)
    off1 <- Ref.read offRef
    col1 <- Ref.read colRef
    blank1 <- Ref.read blankRef
    unsafePartial (STArrayP.poke stCurNns off1 stateInts)
    unsafePartial (STArrayP.poke stCurNnsCol col1 stateInts)
    unsafePartial (STArrayP.poke stCurIndent (col1 - col0) stateInts)
    unsafePartial (STArrayP.poke stCurBlank blank1 stateInts)
  else
    pure unit

advanceOffset :: forall r. Array Int -> STArray r Int -> Int -> Boolean -> ST r Unit
advanceOffset codes stateInts count0 columns = do
  len <- unsafePartial (STArrayP.peek stCurLen stateInts)
  off0 <- unsafePartial (STArrayP.peek stCurOff stateInts)
  if count0 > 0 && off0 < len then do
    col0 <- unsafePartial (STArrayP.peek stCurCol stateInts)
    pt0 <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
    cntRef <- Ref.new count0
    offRef <- Ref.new off0
    colRef <- Ref.new col0
    ptRef <- Ref.new pt0
    ST.while
      ( do
          cnt <- Ref.read cntRef
          off <- Ref.read offRef
          pure (cnt > 0 && off < len)
      )
      do
        cnt <- Ref.read cntRef
        off <- Ref.read offRef
        col <- Ref.read colRef
        let c = unsafePartial (Array.unsafeIndex codes off)
        if c == 9 then do
          let charsToTab = 4 - (col `mod` 4)
          if columns then do
            let isPart = charsToTab > cnt
            let adv = if isPart then cnt else charsToTab
            let newOff = if isPart then off else off + 1
            void (Ref.write (cnt - adv) cntRef)
            void (Ref.write newOff offRef)
            void (Ref.write (col + adv) colRef)
            void (Ref.write (if isPart then 1 else 0) ptRef)
          else do
            void (Ref.write (cnt - 1) cntRef)
            void (Ref.write (off + 1) offRef)
            void (Ref.write (col + charsToTab) colRef)
            void (Ref.write 0 ptRef)
        else do
          void (Ref.write (cnt - 1) cntRef)
          void (Ref.write (off + 1) offRef)
          void (Ref.write (col + 1) colRef)
          void (Ref.write 0 ptRef)
    off1 <- Ref.read offRef
    col1 <- Ref.read colRef
    pt1 <- Ref.read ptRef
    unsafePartial (STArrayP.poke stCurOff off1 stateInts)
    unsafePartial (STArrayP.poke stCurCol col1 stateInts)
    unsafePartial (STArrayP.poke stCurPartTab pt1 stateInts)
    unsafePartial (STArrayP.poke stCurNns (-1) stateInts)
  else
    pure unit

pushSpanToBuf :: forall r. Array Int -> Int -> Int -> Int -> STArray r Int -> ST r Unit
pushSpanToBuf docCodes ls le pad buf = do
  if pad > 0 then
    ST.for 0 pad \_ ->
      void (STArray.push 32 buf)
  else
    pure unit
  let spanLen = le - ls
  let q = spanLen / 4
  ST.for 0 q \qi -> do
    let k = ls + (qi `shl` 2)
    void (STArray.push (unsafePartial (Array.unsafeIndex docCodes k)) buf)
    void (STArray.push (unsafePartial (Array.unsafeIndex docCodes (k + 1))) buf)
    void (STArray.push (unsafePartial (Array.unsafeIndex docCodes (k + 2))) buf)
    void (STArray.push (unsafePartial (Array.unsafeIndex docCodes (k + 3))) buf)
  ST.for (ls + (q `shl` 2)) le \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex docCodes i)) buf)

-- Zero-copy contiguity check: returns the final line end offset if every line from `firstIdx`
-- through `stopAfterIdx` (or end of chain if `stopAfterIdx == -1`) has `pad == 0` and
-- consecutive lines are separated by a single LF (`docCodes[prevEnd] == 10 && nextStart == prevEnd + 1`).
-- Returns -1 if copying into `textBuf` is required (CRLF, indentation stripping, or partial tabs).
checkContiguousDocSpanLoop :: forall r. Array Int -> STArray r Int -> Int -> Int -> Int -> ST r Int
checkContiguousDocSpanLoop docCodes lineInts idx stopAfterIdx prevEnd =
  if idx == -1 then
    pure prevEnd
  else do
    ls <- unsafePartial (STArrayP.peek idx lineInts)
    pad <- unsafePartial (STArrayP.peek (idx + 2) lineInts)
    if pad /= 0 || ls /= prevEnd + 1 then
      pure (-1)
    else if unsafePartial (Array.unsafeIndex docCodes prevEnd) /= 10 then
      pure (-1)
    else do
      le <- unsafePartial (STArrayP.peek (idx + 1) lineInts)
      if idx == stopAfterIdx then
        pure le
      else do
        nxt <- unsafePartial (STArrayP.peek (idx + 3) lineInts)
        checkContiguousDocSpanLoop docCodes lineInts nxt stopAfterIdx le

checkContiguousDocSpan :: forall r. Array Int -> STArray r Int -> Int -> Int -> ST r Int
checkContiguousDocSpan docCodes lineInts firstIdx stopAfterIdx =
  if firstIdx == -1 then
    pure (-1)
  else do
    pad0 <- unsafePartial (STArrayP.peek (firstIdx + 2) lineInts)
    if pad0 /= 0 then
      pure (-1)
    else do
      le0 <- unsafePartial (STArrayP.peek (firstIdx + 1) lineInts)
      if firstIdx == stopAfterIdx then
        pure le0
      else do
        nxt <- unsafePartial (STArrayP.peek (firstIdx + 3) lineInts)
        checkContiguousDocSpanLoop docCodes lineInts nxt stopAfterIdx le0

appendParaLinesToBuf :: forall r. Array Int -> STArray r Int -> Int -> STArray r Int -> ST r Unit
appendParaLinesToBuf docCodes lineInts h textBuf = do
  curRef <- Ref.new h
  firstRef <- Ref.new true
  ST.while (map (\c -> c /= -1) (Ref.read curRef)) do
    idx <- Ref.read curRef
    isFirst <- Ref.read firstRef
    if isFirst then
      void (Ref.write false firstRef)
    else
      void (STArray.push 10 textBuf)
    ls <- unsafePartial (STArrayP.peek idx lineInts)
    le <- unsafePartial (STArrayP.peek (idx + 1) lineInts)
    pad <- unsafePartial (STArrayP.peek (idx + 2) lineInts)
    pushSpanToBuf docCodes ls le pad textBuf
    nxt <- unsafePartial (STArrayP.peek (idx + 3) lineInts)
    void (Ref.write nxt curRef)

appendLinesWithNlToBuf :: forall r. Array Int -> STArray r Int -> Int -> Int -> STArray r Int -> ST r Unit
appendLinesWithNlToBuf docCodes lineInts firstIdx stopAfterIdx textBuf = do
  curRef <- Ref.new firstIdx
  doneRef <- Ref.new false
  ST.while (map not (Ref.read doneRef)) do
    idx <- Ref.read curRef
    if idx == -1 then
      void (Ref.write true doneRef)
    else do
      ls <- unsafePartial (STArrayP.peek idx lineInts)
      le <- unsafePartial (STArrayP.peek (idx + 1) lineInts)
      pad <- unsafePartial (STArrayP.peek (idx + 2) lineInts)
      pushSpanToBuf docCodes ls le pad textBuf
      void (STArray.push 10 textBuf)
      if idx == stopAfterIdx then
        void (Ref.write true doneRef)
      else do
        nxt <- unsafePartial (STArrayP.peek (idx + 3) lineInts)
        void (Ref.write nxt curRef)

-- Rare-path monomorphic span list for multi-line paragraphs starting with '[' or table headers
data SpanList = SNil | SCons Int Int Int SpanList

reverseSpansLoop :: SpanList -> SpanList -> SpanList
reverseSpansLoop acc SNil = acc
reverseSpansLoop acc (SCons ls le pad rest) = reverseSpansLoop (SCons ls le pad acc) rest

collectSpans :: forall r. STArray r Int -> Int -> ST r SpanList
collectSpans lineInts h = do
  accRef <- Ref.new SNil
  curRef <- Ref.new h
  ST.while (map (\c -> c /= -1) (Ref.read curRef)) do
    idx <- Ref.read curRef
    ls <- unsafePartial (STArrayP.peek idx lineInts)
    le <- unsafePartial (STArrayP.peek (idx + 1) lineInts)
    pad <- unsafePartial (STArrayP.peek (idx + 2) lineInts)
    nxt <- unsafePartial (STArrayP.peek (idx + 3) lineInts)
    acc <- Ref.read accRef
    void (Ref.write (SCons ls le pad acc) accRef)
    void (Ref.write nxt curRef)
  acc <- Ref.read accRef
  pure (reverseSpansLoop SNil acc)

materializeSpansLoop :: forall r. Array Int -> STArray r Int -> SpanList -> Boolean -> ST r Unit
materializeSpansLoop docCodes buf spans isFirst = case spans of
  SNil -> pure unit
  SCons ls le pad rest -> do
    if not isFirst then void (STArray.push 10 buf) else pure unit
    pushSpanToBuf docCodes ls le pad buf
    materializeSpansLoop docCodes buf rest false

materializeSpans :: Array Int -> SpanList -> Array Int
materializeSpans docCodes spans = ST.run do
  buf <- STArray.new
  materializeSpansLoop docCodes buf spans true
  STArray.unsafeFreeze buf

findLastNonBlankLine :: forall r. Array Int -> STArray r Int -> Int -> Int -> ST r Int
findLastNonBlankLine docCodes lineInts idx acc =
  if idx == -1 then
    pure acc
  else do
    ls <- unsafePartial (STArrayP.peek idx lineInts)
    le <- unsafePartial (STArrayP.peek (idx + 1) lineInts)
    let acc' = if not (isBlankSpan docCodes ls le) then idx else acc
    nxt <- unsafePartial (STArrayP.peek (idx + 3) lineInts)
    findLastNonBlankLine docCodes lineInts nxt acc'

canContainTag :: Int -> Int -> Boolean
canContainTag parentTag childTag =
  if parentTag == tDocument || parentTag == tBlockQuote || parentTag == tListItem then
    childTag /= tListItem
  else if parentTag == tList then
    childTag == tListItem
  else
    false

isCodeOrHtmlOrTableTag :: Int -> Boolean
isCodeOrHtmlOrTableTag tag =
  tag == tIndentedCode || tag == tFencedCode || tag == tHtmlBlock || tag == tTable

-- Zero-allocation check that the first `[` at/after `start` has a matching
-- unescaped `]` (within 999 chars, no nested `[`) immediately followed by `:`.
scanLinkRefColonLoop :: Array Int -> Int -> Int -> Int -> Boolean
scanLinkRefColonLoop codes end limit i
  | i >= end || i > limit = false
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 93 then
          if i + 1 < end then unsafePartial (Array.unsafeIndex codes (i + 1)) == 58 else false
        else if c == 91 then
          false
        else if c == 92 && i + 1 < end then
          scanLinkRefColonLoop codes end limit (i + 2)
        else
          scanLinkRefColonLoop codes end limit (i + 1)

hasLinkRefColonCodes :: Array Int -> Int -> Int -> Boolean
hasLinkRefColonCodes codes i end
  | i >= end = false
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 91 then
          let lim = i + 1000
          in scanLinkRefColonLoop codes end (if lim < end then lim else end) (i + 1)
        else if isSpaceOrTab c then
          hasLinkRefColonCodes codes (i + 1) end
        else
          false

-- Pure extraction of leading link reference definitions directly on UTF-8 byte slice [start, end)
-- with zero Array.slice and zero intermediate label String allocation.
extractLinkRefDefsPure :: RefMap -> Array Int -> Int -> Int -> { nextStart :: Int, refMap :: RefMap }
extractLinkRefDefsPure initRm codes start end =
  if not (hasLinkRefColonCodes codes start end) then
    { nextStart: start, refMap: initRm }
  else
    let
      at i = if i < end then unsafePartial (Array.unsafeIndex codes i) else -1

      skipSpaces i =
        if i < end then
          if isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) then skipSpaces (i + 1)
          else i
        else i

      skipOptWsNl i =
        let p1 = skipSpaces i
        in
          if at p1 == 10 then
            { pos: skipSpaces (p1 + 1), crossedNl: true }
          else
            { pos: p1, crossedNl: false }

      checkEol i =
        let p = skipSpaces i
        in
          if p >= end then Just end
          else if at p == 10 then Just (p + 1)
          else Nothing
    in
      ST.run do
        posRef <- Ref.new start
        rmRef <- Ref.new initRm
        doneRef <- Ref.new false
        ST.while (map not (Ref.read doneRef)) do
          pos <- Ref.read posRef
          let p0 = skipSpaces pos
          if at p0 /= 91 then
            void (Ref.write true doneRef)
          else case parseLinkLabelSpan codes end p0 of
            Nothing ->
              void (Ref.write true doneRef)
            Just { lStart, lEnd, nextPos: afterLabel } ->
              if at afterLabel /= 58 then
                void (Ref.write true doneRef)
              else do
                let ws1 = skipOptWsNl (afterLabel + 1)
                case parseLinkDestBounded codes end ws1.pos of
                  Nothing ->
                    void (Ref.write true doneRef)
                  Just { dest, nextPos: afterDest } -> do
                    let ws2 = skipOptWsNl afterDest
                    let eolNoTitle = checkEol afterDest
                    let
                      titleMatch =
                        if ws2.pos > afterDest then
                          case parseLinkTitleBounded codes end ws2.pos of
                            Just { title, nextPos: afterTitle } ->
                              case checkEol afterTitle of
                                Just nextLine -> Just { title, nextPos: nextLine }
                                Nothing -> Nothing
                            Nothing -> Nothing
                        else Nothing
                    let
                      finalMatch = case titleMatch of
                        Just tm -> Just tm
                        Nothing -> case eolNoTitle of
                          Just nextLine -> Just { title: "", nextPos: nextLine }
                          Nothing -> Nothing
                    case finalMatch of
                      Nothing ->
                        void (Ref.write true doneRef)
                      Just { title, nextPos } -> do
                        let key = normalizeLabelSlice codes lStart lEnd
                        rm <- Ref.read rmRef
                        if not (Map.member key rm) then
                          void (Ref.write (Map.insert key { dest, title } rm) rmRef)
                        else
                          pure unit
                        void (Ref.write nextPos posRef)
        endPos <- Ref.read posRef
        finalRm <- Ref.read rmRef
        pure { nextStart: endPos, refMap: finalRm }

-- GFM Task List Item detection on immutable Array Int [start, end)
extractTaskPrefixCodes :: Array Int -> Int -> Int -> Int
extractTaskPrefixCodes codes start end =
  if end - start >= 4 then
    if unsafePartial (Array.unsafeIndex codes start) == 91
      && unsafePartial (Array.unsafeIndex codes (start + 2)) == 93
    then
      let c3 = unsafePartial (Array.unsafeIndex codes (start + 3))
      in
        if isSpaceOrTab c3 || c3 == 10 then
          let c1 = unsafePartial (Array.unsafeIndex codes (start + 1))
          in
            if c1 == 32 then 0
            else if c1 == 120 || c1 == 88 then 1
            else -1
        else -1
    else -1
  else -1

finalizeParaFromDoc
  :: forall r
   . Int
  -> STArray r Int
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Unit
finalizeParaFromDoc optFlags nodeInts docCodes id parentId s1 end = do
  isTaskFirstPara <-
    if (optFlags .&. 2) /= 0 && parentId > 0 then do
      pFirst <- unsafePartial (STArrayP.peek ((parentId * 11) + sFirstChild) nodeInts)
      if pFirst == id then do
        pTag <- unsafePartial (STArrayP.peek ((parentId * 11) + sTag) nodeInts)
        if pTag == tListItem then do
          let chk = extractTaskPrefixCodes docCodes s1 end
          if chk >= 0 then do
            unsafePartial (STArrayP.poke ((parentId * 11) + sAux2) chk nodeInts)
            let nextStart = s1 + 4
            let e1 = trimSpacesTabsEndIdx docCodes nextStart end
            let base = id * 11
            unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
            unsafePartial (STArrayP.poke (base + sAux0) nextStart nodeInts)
            unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
            unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
            pure true
          else pure false
        else pure false
      else pure false
    else pure false
  if isTaskFirstPara then
    pure unit
  else do
    let e1 = trimSpacesTabsEndIdx docCodes s1 end
    if s1 >= e1 then
      unlinkChild nodeInts id
    else do
      let base = id * 11
      unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
      unsafePartial (STArrayP.poke (base + sAux0) s1 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)

finalizeParaFromTextBuf
  :: forall r
   . Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Unit
finalizeParaFromTextBuf optFlags nodeInts textBuf id parentId s1 end = do
  isTaskFirstPara <-
    if (optFlags .&. 2) /= 0 && parentId > 0 then do
      pFirst <- unsafePartial (STArrayP.peek ((parentId * 11) + sFirstChild) nodeInts)
      if pFirst == id then do
        pTag <- unsafePartial (STArrayP.peek ((parentId * 11) + sTag) nodeInts)
        if pTag == tListItem then do
          chk <- extractTaskPrefixST textBuf s1 end
          if chk >= 0 then do
            unsafePartial (STArrayP.poke ((parentId * 11) + sAux2) chk nodeInts)
            let nextStart = s1 + 4
            e1 <- trimSpacesTabsEndST textBuf nextStart end
            let base = id * 11
            unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
            unsafePartial (STArrayP.poke (base + sAux0) nextStart nodeInts)
            unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
            unsafePartial (STArrayP.poke (base + sAux2) 1 nodeInts)
            pure true
          else pure false
        else pure false
      else pure false
    else pure false
  if isTaskFirstPara then
    pure unit
  else do
    e1 <- trimSpacesTabsEndST textBuf s1 end
    if s1 >= e1 then
      unlinkChild nodeInts id
    else do
      let base = id * 11
      unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
      unsafePartial (STArrayP.poke (base + sAux0) s1 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux2) 1 nodeInts)

finalizeParagraph
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> ST r Unit
finalizeParagraph optFlags docCodes nodeInts lineInts textBuf refMapRef id parentId = do
  let base = id * 11
  h <- unsafePartial (STArrayP.peek (base + sLineHead) nodeInts)
  if h == -1 then
    unlinkChild nodeInts id
  else do
    t <- unsafePartial (STArrayP.peek (base + sLineTail) nodeInts)
    if h == t then do
      ls <- unsafePartial (STArrayP.peek h lineInts)
      le <- unsafePartial (STArrayP.peek (h + 1) lineInts)
      pad <- unsafePartial (STArrayP.peek (h + 2) lineInts)
      if pad == 0 then do
        s1 <-
          if hasLinkRefColonCodes docCodes ls le then do
            rm <- Ref.read refMapRef
            let res = extractLinkRefDefsPure rm docCodes ls le
            void (Ref.write res.refMap refMapRef)
            pure res.nextStart
          else pure ls
        if parentId == 0 then do
          let e1 = trimSpacesTabsEndIdx docCodes s1 le
          if s1 >= e1 then
            unlinkChild nodeInts id
          else do
            unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
            unsafePartial (STArrayP.poke (base + sAux0) s1 nodeInts)
            unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
            unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
        else
          finalizeParaFromDoc optFlags nodeInts docCodes id parentId s1 le
      else if startsWithOpenBracketCodes docCodes ls le then do
        spans <- collectSpans lineInts h
        let arr = materializeSpans docCodes spans
        rm <- Ref.read refMapRef
        let res = extractLinkRefDefsPure rm arr 0 (Array.length arr)
        void (Ref.write res.refMap refMapRef)
        let remStart = res.nextStart
        let arrLen = Array.length arr
        if remStart >= arrLen then
          unlinkChild nodeInts id
        else do
          tStart <- STArray.length textBuf
          pushSpanToBuf arr remStart arrLen 0 textBuf
          tEnd <- STArray.length textBuf
          finalizeParaFromTextBuf optFlags nodeInts textBuf id parentId tStart tEnd
      else do
        tStart <- STArray.length textBuf
        pushSpanToBuf docCodes ls le pad textBuf
        tEnd <- STArray.length textBuf
        finalizeParaFromTextBuf optFlags nodeInts textBuf id parentId tStart tEnd
    else do
      ls0 <- unsafePartial (STArrayP.peek h lineInts)
      le0 <- unsafePartial (STArrayP.peek (h + 1) lineInts)
      endDoc <- checkContiguousDocSpan docCodes lineInts h (-1)
      if endDoc >= 0 then do
        s1 <-
          if hasLinkRefColonCodes docCodes ls0 endDoc then do
            rm <- Ref.read refMapRef
            let res = extractLinkRefDefsPure rm docCodes ls0 endDoc
            void (Ref.write res.refMap refMapRef)
            pure res.nextStart
          else pure ls0
        if parentId == 0 then do
          let e1 = trimSpacesTabsEndIdx docCodes s1 endDoc
          if s1 >= e1 then
            unlinkChild nodeInts id
          else do
            unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
            unsafePartial (STArrayP.poke (base + sAux0) s1 nodeInts)
            unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
            unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
        else
          finalizeParaFromDoc optFlags nodeInts docCodes id parentId s1 endDoc
      else if startsWithOpenBracketCodes docCodes ls0 le0 then do
        spans <- collectSpans lineInts h
        let arr = materializeSpans docCodes spans
        rm <- Ref.read refMapRef
        let res = extractLinkRefDefsPure rm arr 0 (Array.length arr)
        void (Ref.write res.refMap refMapRef)
        let remStart = res.nextStart
        let arrLen = Array.length arr
        if remStart >= arrLen then
          unlinkChild nodeInts id
        else do
          tStart <- STArray.length textBuf
          pushSpanToBuf arr remStart arrLen 0 textBuf
          tEnd <- STArray.length textBuf
          finalizeParaFromTextBuf optFlags nodeInts textBuf id parentId tStart tEnd
      else do
        tStart <- STArray.length textBuf
        appendParaLinesToBuf docCodes lineInts h textBuf
        tEnd <- STArray.length textBuf
        finalizeParaFromTextBuf optFlags nodeInts textBuf id parentId tStart tEnd

finalizeNonPara
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> ST r Unit
finalizeNonPara docCodes nodeInts lineInts textBuf base tag =
  if tag == tFencedCode then do
    h <- unsafePartial (STArrayP.peek (base + sLineHead) nodeInts)
    if h == -1 then do
      unsafePartial (STArrayP.poke (base + sTag) tCodeFinal nodeInts)
      unsafePartial (STArrayP.poke (base + sAux0) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux1) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux3) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sLineHead) 0 nodeInts)
    else do
      infoStart <- unsafePartial (STArrayP.peek h lineInts)
      infoEnd <- unsafePartial (STArrayP.peek (h + 1) lineInts)
      second <- unsafePartial (STArrayP.peek (h + 3) lineInts)
      if second == -1 then do
        unsafePartial (STArrayP.poke (base + sTag) tCodeFinal nodeInts)
        unsafePartial (STArrayP.poke (base + sAux0) infoStart nodeInts)
        unsafePartial (STArrayP.poke (base + sAux1) infoEnd nodeInts)
        unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
        unsafePartial (STArrayP.poke (base + sAux3) 0 nodeInts)
        unsafePartial (STArrayP.poke (base + sLineHead) 0 nodeInts)
      else do
        endDoc <- checkContiguousDocSpan docCodes lineInts second (-1)
        let
          isDocNl =
            if endDoc >= 0 then
              if endDoc < Array.length docCodes then unsafePartial (Array.unsafeIndex docCodes endDoc) == 10
              else false
            else false
        if isDocNl then do
          bodyStartDoc <- unsafePartial (STArrayP.peek second lineInts)
          unsafePartial (STArrayP.poke (base + sTag) tCodeFinal nodeInts)
          unsafePartial (STArrayP.poke (base + sAux0) infoStart nodeInts)
          unsafePartial (STArrayP.poke (base + sAux1) infoEnd nodeInts)
          unsafePartial (STArrayP.poke (base + sAux2) bodyStartDoc nodeInts)
          unsafePartial (STArrayP.poke (base + sAux3) (endDoc + 1) nodeInts)
          unsafePartial (STArrayP.poke (base + sLineHead) 1 nodeInts)
        else do
          bodyStart <- STArray.length textBuf
          appendLinesWithNlToBuf docCodes lineInts second (-1) textBuf
          bodyEnd <- STArray.length textBuf
          unsafePartial (STArrayP.poke (base + sTag) tCodeFinal nodeInts)
          unsafePartial (STArrayP.poke (base + sAux0) infoStart nodeInts)
          unsafePartial (STArrayP.poke (base + sAux1) infoEnd nodeInts)
          unsafePartial (STArrayP.poke (base + sAux2) bodyStart nodeInts)
          unsafePartial (STArrayP.poke (base + sAux3) bodyEnd nodeInts)
          unsafePartial (STArrayP.poke (base + sLineHead) 0 nodeInts)
  else if tag == tIndentedCode then do
    h <- unsafePartial (STArrayP.peek (base + sLineHead) nodeInts)
    if h == -1 then do
      unsafePartial (STArrayP.poke (base + sTag) tCodeFinal nodeInts)
      unsafePartial (STArrayP.poke (base + sAux0) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux1) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux3) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sLineHead) 0 nodeInts)
    else do
      lastNb <- findLastNonBlankLine docCodes lineInts h (-1)
      bodyStart <- STArray.length textBuf
      if lastNb /= -1 then
        appendLinesWithNlToBuf docCodes lineInts h lastNb textBuf
      else
        pure unit
      bodyEnd <- STArray.length textBuf
      unsafePartial (STArrayP.poke (base + sTag) tCodeFinal nodeInts)
      unsafePartial (STArrayP.poke (base + sAux0) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux1) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux2) bodyStart nodeInts)
      unsafePartial (STArrayP.poke (base + sAux3) bodyEnd nodeInts)
      unsafePartial (STArrayP.poke (base + sLineHead) 0 nodeInts)
  else if tag == tHtmlBlock then do
    h <- unsafePartial (STArrayP.peek (base + sLineHead) nodeInts)
    if h == -1 then do
      unsafePartial (STArrayP.poke (base + sTag) tHtmlFinal nodeInts)
      unsafePartial (STArrayP.poke (base + sAux0) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux1) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
    else do
      endDoc <- checkContiguousDocSpan docCodes lineInts h (-1)
      let
        isDocNl =
          if endDoc >= 0 then
            if endDoc < Array.length docCodes then unsafePartial (Array.unsafeIndex docCodes endDoc) == 10
            else false
          else false
      if isDocNl then do
        bodyStartDoc <- unsafePartial (STArrayP.peek h lineInts)
        unsafePartial (STArrayP.poke (base + sTag) tHtmlFinal nodeInts)
        unsafePartial (STArrayP.poke (base + sAux0) bodyStartDoc nodeInts)
        unsafePartial (STArrayP.poke (base + sAux1) (endDoc + 1) nodeInts)
        unsafePartial (STArrayP.poke (base + sAux2) 1 nodeInts)
      else do
        bodyStart <- STArray.length textBuf
        appendLinesWithNlToBuf docCodes lineInts h (-1) textBuf
        bodyEnd <- STArray.length textBuf
        unsafePartial (STArrayP.poke (base + sTag) tHtmlFinal nodeInts)
        unsafePartial (STArrayP.poke (base + sAux0) bodyStart nodeInts)
        unsafePartial (STArrayP.poke (base + sAux1) bodyEnd nodeInts)
        unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
  else if tag == tList then do
    firstItem <- unsafePartial (STArrayP.peek (base + sFirstChild) nodeInts)
    isTight <- checkListTight nodeInts firstItem
    unsafePartial (STArrayP.poke (base + sAux2) (if isTight then 1 else 0) nodeInts)
  else if tag == tTable then do
    h <- unsafePartial (STArrayP.peek (base + sLineHead) nodeInts)
    if h == -1 then do
      unsafePartial (STArrayP.poke (base + sLineHead) 0 nodeInts)
      unsafePartial (STArrayP.poke (base + sLineTail) 0 nodeInts)
    else do
      bodyStart <- STArray.length textBuf
      appendLinesWithNlToBuf docCodes lineInts h (-1) textBuf
      bodyEnd <- STArray.length textBuf
      unsafePartial (STArrayP.poke (base + sLineHead) bodyStart nodeInts)
      unsafePartial (STArrayP.poke (base + sLineTail) bodyEnd nodeInts)
  else
    pure unit

finalizeBlock
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Unit
finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef id = do
  let base = id * 11
  meta <- unsafePartial (STArrayP.peek (base + sMeta) nodeInts)
  if (meta .&. 1) == 0 then
    pure unit
  else do
    parentId <- unsafePartial (STArrayP.peek (base + sParent) nodeInts)
    unsafePartial (STArrayP.poke (base + sMeta) (meta .&. complement 1) nodeInts)
    tag <- unsafePartial (STArrayP.peek (base + sTag) nodeInts)
    if tag == tParagraph then
      finalizeParagraph optFlags docCodes nodeInts lineInts textBuf refMapRef id parentId
    else
      finalizeNonPara docCodes nodeInts lineInts textBuf base tag
    unsafePartial (STArrayP.poke stTip parentId stateInts)

closeUnmatchedBlocks
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> ST r Unit
closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef = do
  closed <- unsafePartial (STArrayP.peek stAllClosed stateInts)
  if closed == 0 then do
    lastMatched <- unsafePartial (STArrayP.peek stLastMatched stateInts)
    ot <- unsafePartial (STArrayP.peek stOldTip stateInts)
    if ot == lastMatched || ot == -1 then
      unsafePartial (STArrayP.poke stAllClosed 1 stateInts)
    else do
      parentId <- unsafePartial (STArrayP.peek ((ot * 11) + sParent) nodeInts)
      finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef ot
      unsafePartial (STArrayP.poke stOldTip parentId stateInts)
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
  else
    pure unit

addChild
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Int
addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tag = do
  t <- unsafePartial (STArrayP.peek stTip stateInts)
  tTag <- unsafePartial (STArrayP.peek ((t * 11) + sTag) nodeInts)
  if canContainTag tTag tag then do
    lineNum <- unsafePartial (STArrayP.peek stCurLine stateInts)
    childId <- allocNodeLocal nodeInts stateInts tag lineNum
    appendChildLocal nodeInts t childId
    unsafePartial (STArrayP.poke stTip childId stateInts)
    pure childId
  else do
    finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef t
    addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tag

-- Block openers helpers (pure scanners taking (codes, nns, len), zero closures capturing `codes`)

isPotentialBlockStarter :: Int -> Boolean
isPotentialBlockStarter c =
  if c < 35 || c > 126 || (c >= 65 && c <= 90) || (c >= 97 && c <= 122) then false
  else
    c == 35
      || c == 45
      || c == 42
      || c == 60
      || c == 96
      || c == 62
      || (c >= 48 && c <= 57)
      || c == 43
      || c == 95
      || c == 61
      || c == 126
      || c == 124
      || c == 58

isThematicBreakAt :: Array Int -> Int -> Int -> Boolean
isThematicBreakAt codes p0 len =
  let c0 = codeAtLen codes len p0
  in
    if c0 /= 42 && c0 /= 45 && c0 /= 95 then false
    else isThematicBreakLoop codes c0 len p0 0

isAtxHeadingAt :: Array Int -> Int -> Int -> Boolean
isAtxHeadingAt codes p0 len =
  if codeAtLen codes len p0 /= 35 then false
  else
    let
      level = countCharRunLoop codes len p0 35 p0
      afterHash = p0 + level
    in
      if level >= 1 && level <= 6 then
        if afterHash >= len then true
        else isSpaceOrTab (unsafePartial (Array.unsafeIndex codes afterHash))
      else false

isFencedCodeOpenAt :: Array Int -> Int -> Int -> Boolean
isFencedCodeOpenAt codes p0 len =
  let ch = codeAtLen codes len p0
  in
    if ch /= 96 && ch /= 126 then false
    else
      let flen = countCharRunLoop codes len p0 ch p0
      in flen >= 3 && (ch == 126 || not (hasCharInSpan codes len 96 (p0 + flen)))

isClosingFenceAt :: Array Int -> Int -> Int -> Int -> Int -> Int -> Boolean
isClosingFenceAt codes indent p0 len fenceChar fenceLen =
  if indent >= 4 then false
  else
    let flen = countCharRunLoop codes len p0 fenceChar p0
    in flen >= fenceLen && isBlankSpan codes (p0 + flen) len

matchSetextUnderlineAt :: Array Int -> Int -> Int -> Int
matchSetextUnderlineAt codes p0 len =
  let ch = codeAtLen codes len p0
  in
    if ch /= 61 && ch /= 45 then 0
    else
      let
        runLen = countCharRunLoop codes len p0 ch p0
        after = p0 + runLen
      in
        if runLen > 0 && isBlankSpan codes after len then
          if ch == 61 then 1 else 2
        else
          0

scanHtmlTagNameEnd :: Array Int -> Int -> Int -> Int
scanHtmlTagNameEnd codes len i
  | i >= len = i
  | otherwise =
      let x = unsafePartial (Array.unsafeIndex codes i)
      in if isAsciiAlpha x || isAsciiDigit x || x == 45 then scanHtmlTagNameEnd codes len (i + 1) else i

matchHtmlBlockStartAt :: Array Int -> Int -> Int -> Boolean -> Int
matchHtmlBlockStartAt codes p0 len allowType7 =
  if codeAtLen codes len p0 /= 60 then 0
  else
    let c1 = codeAtLen codes len (p0 + 1)
    in
      if c1 == 33 && codeAtLen codes len (p0 + 2) == 45 && codeAtLen codes len (p0 + 3) == 45 then 2
      else if c1 == 63 then 3
      else if c1 == 33 && codeAtLen codes len (p0 + 2) == 91 && codeAtLen codes len (p0 + 3) == 67 && codeAtLen codes len (p0 + 4) == 68
        && codeAtLen codes len (p0 + 5) == 65 && codeAtLen codes len (p0 + 6) == 84 && codeAtLen codes len (p0 + 7) == 65 && codeAtLen codes len (p0 + 8) == 91
      then 5
      else if c1 == 33 && isAsciiAlpha (codeAtLen codes len (p0 + 2)) then 4
      else
        let
          isClose = c1 == 47
          nameStart = if isClose then p0 + 2 else p0 + 1
          nameEnd = if isAsciiAlpha (codeAtLen codes len nameStart) then scanHtmlTagNameEnd codes len (nameStart + 1) else nameStart
          after = codeAtLen codes len nameEnd
        in
          if not isClose && nameEnd > nameStart && isHtmlBlockType1Tag codes nameStart nameEnd
            && (nameEnd >= len || isSpaceOrTab after || after == 62)
          then 1
          else if nameEnd > nameStart && isHtmlBlockType6Tag codes nameStart nameEnd
            && (nameEnd >= len || isSpaceOrTab after || after == 62 || (after == 47 && codeAtLen codes len (nameEnd + 1) == 62))
          then 6
          else if allowType7 then
            let
              lim = len + 1
              matchedEnd =
                if isClose then matchCloseTagBounded codes len p0
                else if nameEnd > nameStart && isHtmlBlockType1Tag codes nameStart nameEnd then Nothing
                else
                  let r = matchOpenTagFastBounded codes len p0 lim lim
                  in if r.nextPos >= 0 then Just r.nextPos else Nothing
            in
              case matchedEnd of
                Just endIdx | isBlankSpan codes endIdx len -> 7
                _ -> 0
          else 0

-- Top-level HTML block end matchers (zero closures capturing `codes` -> full EffBorrow on finishLineContent!)
htmlHasSeq2 :: Array Int -> Int -> Int -> Int -> Int -> Boolean
htmlHasSeq2 codes end a b i
  | i + 1 >= end = false
  | unsafePartial (Array.unsafeIndex codes i) == a && unsafePartial (Array.unsafeIndex codes (i + 1)) == b = true
  | otherwise = htmlHasSeq2 codes end a b (i + 1)

htmlHasSeq3 :: Array Int -> Int -> Int -> Int -> Int -> Int -> Boolean
htmlHasSeq3 codes end a b c i
  | i + 2 >= end = false
  | unsafePartial (Array.unsafeIndex codes i) == a
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == b
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == c = true
  | otherwise = htmlHasSeq3 codes end a b c (i + 1)

htmlHasChar :: Array Int -> Int -> Int -> Int -> Boolean
htmlHasChar codes end ch i
  | i >= end = false
  | unsafePartial (Array.unsafeIndex codes i) == ch = true
  | otherwise = htmlHasChar codes end ch (i + 1)

htmlHasType1Close :: Array Int -> Int -> Int -> Boolean
htmlHasType1Close codes end i
  | i + 5 >= end = false
  | unsafePartial (Array.unsafeIndex codes i) == 60 && unsafePartial (Array.unsafeIndex codes (i + 1)) == 47 =
      if toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 2))) == 112
        && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 3))) == 114
        && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 4))) == 101
        && unsafePartial (Array.unsafeIndex codes (i + 5)) == 62
      then true
      else if i + 7 < end then
        if toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 2))) == 115
          && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 3))) == 116
          && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 4))) == 121
          && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 5))) == 108
          && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 6))) == 101
          && unsafePartial (Array.unsafeIndex codes (i + 7)) == 62
        then true
        else if i + 8 < end then
          if toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 2))) == 115
            && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 3))) == 99
            && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 4))) == 114
            && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 5))) == 105
            && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 6))) == 112
            && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 7))) == 116
            && unsafePartial (Array.unsafeIndex codes (i + 8)) == 62
          then true
          else if i + 10 < end then
            if toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 2))) == 116
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 3))) == 101
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 4))) == 120
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 5))) == 116
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 6))) == 97
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 7))) == 114
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 8))) == 101
              && toLowerAscii (unsafePartial (Array.unsafeIndex codes (i + 9))) == 97
              && unsafePartial (Array.unsafeIndex codes (i + 10)) == 62
            then true
            else htmlHasType1Close codes end (i + 1)
          else htmlHasType1Close codes end (i + 1)
        else htmlHasType1Close codes end (i + 1)
      else htmlHasType1Close codes end (i + 1)
  | otherwise = htmlHasType1Close codes end (i + 1)

matchesHtmlBlockEnd :: Int -> Array Int -> Int -> Int -> Boolean
matchesHtmlBlockEnd htmlType codes start end =
  if htmlType == 1 then htmlHasType1Close codes end start
  else if htmlType == 2 then htmlHasSeq3 codes end 45 45 62 start
  else if htmlType == 3 then htmlHasSeq2 codes end 63 62 start
  else if htmlType == 4 then htmlHasChar codes end 62 start
  else if htmlType == 5 then htmlHasSeq3 codes end 93 93 62 start
  else false

hasListMarkerAt :: Array Int -> Int -> Int -> Boolean -> Boolean
hasListMarkerAt codes p0 len inParagraph =
  let c0 = codeAtLen codes len p0
  in
    if c0 == 45 || c0 == 43 || c0 == 42 then
      let after = p0 + 1
      in (after >= len || isSpaceOrTab (codeAtLen codes len after)) && (not inParagraph || not (isBlankSpan codes after len))
    else if isAsciiDigit c0 then
      let
        dEnd = scanDigitsEnd codes len p0 0
        delim = codeAtLen codes len dEnd
      in
        if (delim == 46 || delim == 41) && (dEnd + 1 >= len || isSpaceOrTab (codeAtLen codes len (dEnd + 1))) then
          let acc = parseDigitsAcc codes dEnd p0 0
          in
            if inParagraph && acc /= 1 then false
            else not inParagraph || not (isBlankSpan codes (dEnd + 1) len)
        else false
    else
      false

tryParseListMarker :: forall r. Array Int -> STArray r Int -> Boolean -> ST r Boolean
tryParseListMarker codes stateInts inParagraph = do
  p0 <- unsafePartial (STArrayP.peek stCurNns stateInts)
  len <- unsafePartial (STArrayP.peek stCurLen stateInts)
  let c0 = codeAtLen codes len p0
  delimRef <- Ref.new (-1)
  startRef <- Ref.new 0
  mwRef <- Ref.new 0
  if c0 == 45 || c0 == 43 || c0 == 42 then do
    let after = p0 + 1
    if after < len && not (isSpaceOrTab (codeAtLen codes len after)) then pure unit
    else if inParagraph && isBlankSpan codes after len then pure unit
    else do
      void (Ref.write (if c0 == 45 then 0 else if c0 == 43 then 1 else 2) delimRef)
      void (Ref.write 0 startRef)
      void (Ref.write 1 mwRef)
  else if isAsciiDigit c0 then do
    let dEnd = scanDigitsEnd codes len p0 0
    let delim = codeAtLen codes len dEnd
    let mw = (dEnd - p0) + 1
    if (delim == 46 || delim == 41) && (dEnd + 1 >= len || isSpaceOrTab (codeAtLen codes len (dEnd + 1))) then do
      let acc = parseDigitsAcc codes dEnd p0 0
      if inParagraph && acc /= 1 then pure unit
      else if inParagraph && isBlankSpan codes (p0 + mw) len then pure unit
      else do
        void (Ref.write (if delim == 46 then 3 else 4) delimRef)
        void (Ref.write acc startRef)
        void (Ref.write mw mwRef)
    else pure unit
  else
    pure unit
  delimCode <- Ref.read delimRef
  if delimCode < 0 then
    pure false
  else do
    startVal <- Ref.read startRef
    markerWidth <- Ref.read mwRef
    markerOffset <- unsafePartial (STArrayP.peek stCurIndent stateInts)
    advanceNextNonSpace stateInts
    advanceOffset codes stateInts markerWidth false
    off1 <- unsafePartial (STArrayP.peek stCurOff stateInts)
    col1 <- unsafePartial (STArrayP.peek stCurCol stateInts)
    pt1 <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
    findNextNonSpace codes stateInts
    spacesAfter <- unsafePartial (STArrayP.peek stCurIndent stateInts)
    blankAfter <- unsafePartial (STArrayP.peek stCurBlank stateInts)
    let emptyAfter = blankAfter /= 0
    let
      spacesToConsume =
        if emptyAfter || spacesAfter >= 5 then 1
        else if spacesAfter == 0 then 0
        else spacesAfter
    let padding = markerWidth + (if spacesAfter == 0 || emptyAfter || spacesAfter >= 5 then 1 else spacesAfter)
    unsafePartial (STArrayP.poke stCurOff off1 stateInts)
    unsafePartial (STArrayP.poke stCurCol col1 stateInts)
    unsafePartial (STArrayP.poke stCurPartTab pt1 stateInts)
    unsafePartial (STArrayP.poke stCurNns (-1) stateInts)
    if spacesToConsume > 0 then
      advanceOffset codes stateInts spacesToConsume true
    else
      pure unit
    unsafePartial (STArrayP.poke stLmDelim delimCode stateInts)
    unsafePartial (STArrayP.poke stLmStart startVal stateInts)
    unsafePartial (STArrayP.poke stLmMarkerOff markerOffset stateInts)
    unsafePartial (STArrayP.poke stLmPadding padding stateInts)
    pure true

-- GFM Table Helpers (GFM 0.29 Section 4.10)

isTableDelimCandidateAt :: Array Int -> Int -> Int -> Boolean
isTableDelimCandidateAt codes p0 len = isTableDelimCandidateLoop codes len p0 false

splitTableRow :: String -> Array String
splitTableRow line =
  let
    trimmed = trimSpacesTabsBoth line
    codes = toCodes trimmed
    len = Array.length codes
    at i = if i < 0 then -1 else if i < len then unsafePartial (Array.unsafeIndex codes i) else -1
    start = if len > 0 && at 0 == 124 then 1 else 0
    countBackslashes j acc
      | j < 0 = acc
      | unsafePartial (Array.unsafeIndex codes j) == 92 = countBackslashes (j - 1) (acc + 1)
      | otherwise = acc
    end =
      if len > start && at (len - 1) == 124 && (countBackslashes (len - 2) 0 `mod` 2 == 0) then len - 1
      else len
  in
    if len == 0 then []
    else ST.run do
      cells <- STArray.new
      initCur <- STArray.new
      curRef <- Ref.new initCur
      iRef <- Ref.new start
      ST.while (map (\i -> i < end) (Ref.read iRef)) do
        i <- Ref.read iRef
        let c = unsafePartial (Array.unsafeIndex codes i)
        if c == 92 then do
          let nxt = if i + 1 < end then unsafePartial (Array.unsafeIndex codes (i + 1)) else -1
          cur <- Ref.read curRef
          if nxt == 92 then do
            void (STArray.push 92 cur)
            void (STArray.push 92 cur)
            void (Ref.write (i + 2) iRef)
          else if nxt == 124 then do
            void (STArray.push 124 cur)
            void (Ref.write (i + 2) iRef)
          else do
            void (STArray.push 92 cur)
            void (Ref.write (i + 1) iRef)
        else if c == 124 then do
          cur <- Ref.read curRef
          arr <- STArray.unsafeFreeze cur
          void (STArray.push (trimSpacesTabsBoth (fromCodes arr)) cells)
          fresh <- STArray.new
          void (Ref.write fresh curRef)
          void (Ref.write (i + 1) iRef)
        else do
          cur <- Ref.read curRef
          void (STArray.push c cur)
          void (Ref.write (i + 1) iRef)
      cur <- Ref.read curRef
      arr <- STArray.unsafeFreeze cur
      void (STArray.push (trimSpacesTabsBoth (fromCodes arr)) cells)
      STArray.unsafeFreeze cells

parseTableDelimiterRow :: String -> Maybe (Array Alignment)
parseTableDelimiterRow line =
  let
    trimmed = trimSpacesTabsBoth line
    codes = toCodes trimmed
    validChars = Array.all (\c -> c == 124 || c == 45 || c == 58 || c == 32 || c == 9) codes
    hasDash = Array.any (\c -> c == 45) codes
  in
    if not validChars || not hasDash then Nothing
    else
      let
        cells = splitTableRow trimmed
        parseCell cell =
          let
            cs = toCodes cell
            clen = Array.length cs
          in
            if clen == 0 then Nothing
            else
              let
                leftColon = unsafePartial (Array.unsafeIndex cs 0) == 58
                rightColon = unsafePartial (Array.unsafeIndex cs (clen - 1)) == 58
                dashStart = if leftColon then 1 else 0
                dashEnd = if rightColon then clen - 1 else clen
                allDashes i
                  | i >= dashEnd = true
                  | unsafePartial (Array.unsafeIndex cs i) == 45 = allDashes (i + 1)
                  | otherwise = false
              in
                if dashEnd > dashStart && allDashes dashStart then
                  Just
                    ( if leftColon && rightColon then AlignCenter
                      else if leftColon then AlignLeft
                      else if rightColon then AlignRight
                      else AlignNone
                    )
                else Nothing
      in
        if Array.length cells == 0 then Nothing
        else sequenceMaybe (map parseCell cells)

sequenceMaybe :: forall a. Array (Maybe a) -> Maybe (Array a)
sequenceMaybe arr = ST.run do
  out <- STArray.new
  let len = Array.length arr
  iRef <- Ref.new 0
  okRef <- Ref.new true
  ST.while
    ( do
        ok <- Ref.read okRef
        i <- Ref.read iRef
        pure (ok && i < len)
    )
    do
      i <- Ref.read iRef
      case unsafePartial (Array.unsafeIndex arr i) of
        Nothing -> void (Ref.write false okRef)
        Just x -> do
          void (STArray.push x out)
          void (Ref.write (i + 1) iRef)
  ok <- Ref.read okRef
  if ok then map Just (STArray.unsafeFreeze out)
  else pure Nothing

normalizeTableRow :: Int -> Array String -> Array String
normalizeTableRow colCount cells =
  let n = Array.length cells
  in
    if n == colCount then cells
    else if n > colCount then Array.slice 0 colCount cells
    else cells <> Array.replicate (colCount - n) ""

interruptsTableAt :: Array Int -> Int -> Int -> Int -> Int -> Boolean
interruptsTableAt codes blank indent p0 len =
  if blank /= 0 then true
  else if indent >= 4 then false
  else
    let c0 = codeAtLen codes len p0
    in
      if not (isPotentialBlockStarter c0) then false
      else
        c0 == 62
          || isAtxHeadingAt codes p0 len
          || isFencedCodeOpenAt codes p0 len
          || isThematicBreakAt codes p0 len
          || matchHtmlBlockStartAt codes p0 len false > 0
          || hasListMarkerAt codes p0 len true

-- Decomposed top-level phases of incorporateLine (all unboxed Int STArrays, <= 10 params, zero `when`)

stripFenceIndent :: forall r. Array Int -> STArray r Int -> Int -> ST r Unit
stripFenceIndent codes stateInts k =
  if k > 0 then do
    off <- unsafePartial (STArrayP.peek stCurOff stateInts)
    len <- unsafePartial (STArrayP.peek stCurLen stateInts)
    if isSpaceOrTab (codeAtLen codes len off) then do
      advanceOffset codes stateInts 1 true
      stripFenceIndent codes stateInts (k - 1)
    else
      pure unit
  else
    pure unit

matchOpenContainers
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Int
matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId = do
  let cBase = containerId * 11
  cTag <- unsafePartial (STArrayP.peek (cBase + sTag) nodeInts)
  if cTag > tListItem then do
    unsafePartial (STArrayP.poke stAllMatched 1 stateInts)
    pure containerId
  else do
    lc <- unsafePartial (STArrayP.peek (cBase + sLastChild) nodeInts)
    if lc == -1 then do
      unsafePartial (STArrayP.poke stAllMatched 1 stateInts)
      pure containerId
    else do
      let lcBase = lc * 11
      lcMeta <- unsafePartial (STArrayP.peek (lcBase + sMeta) nodeInts)
      if (lcMeta .&. 1) == 0 then do
        unsafePartial (STArrayP.poke stAllMatched 1 stateInts)
        pure containerId
      else do
        findNextNonSpace docCodes stateInts
        childTag <- unsafePartial (STArrayP.peek (lcBase + sTag) nodeInts)
        if childTag == tParagraph then do
          blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
          if blank /= 0 then do
            unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
            pure containerId
          else
            matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
        else if childTag == tBlockQuote then do
          indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
          nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
          len <- unsafePartial (STArrayP.peek stCurLen stateInts)
          if indent <= 3 && codeAtLen docCodes len nns == 62 then do
            advanceNextNonSpace stateInts
            advanceOffset docCodes stateInts 1 false
            off1 <- unsafePartial (STArrayP.peek stCurOff stateInts)
            if isSpaceOrTab (codeAtLen docCodes len off1) then
              advanceOffset docCodes stateInts 1 true
            else
              pure unit
            matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
          else do
            unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
            pure containerId
        else if childTag == tListItem then do
          blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
          if blank /= 0 then do
            fc <- unsafePartial (STArrayP.peek (lcBase + sFirstChild) nodeInts)
            if fc == -1 then do
              unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
              pure containerId
            else do
              advanceNextNonSpace stateInts
              matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
          else do
            indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
            mOff <- unsafePartial (STArrayP.peek (lcBase + sAux0) nodeInts)
            pad <- unsafePartial (STArrayP.peek (lcBase + sAux1) nodeInts)
            if indent >= mOff + pad then do
              advanceOffset docCodes stateInts (mOff + pad) true
              matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
            else do
              unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
              pure containerId
        else if childTag == tFencedCode then do
          indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
          nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
          len <- unsafePartial (STArrayP.peek stCurLen stateInts)
          fChar <- unsafePartial (STArrayP.peek (lcBase + sAux0) nodeInts)
          fLen <- unsafePartial (STArrayP.peek (lcBase + sAux1) nodeInts)
          if isClosingFenceAt docCodes indent nns len fChar fLen then do
            finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
            unsafePartial (STArrayP.poke stAllMatched 1 stateInts)
            pure (-2)
          else do
            fOff <- unsafePartial (STArrayP.peek (lcBase + sAux2) nodeInts)
            stripFenceIndent docCodes stateInts fOff
            matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
        else if childTag == tIndentedCode then do
          indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
          if indent >= 4 then do
            advanceOffset docCodes stateInts 4 true
            matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
          else do
            blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
            if blank /= 0 then do
              advanceNextNonSpace stateInts
              matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
            else do
              unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
              pure containerId
        else if childTag == tHtmlBlock then do
          ht <- unsafePartial (STArrayP.peek (lcBase + sAux0) nodeInts)
          blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
          if (ht == 6 || ht == 7) && blank /= 0 then do
            unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
            pure containerId
          else
            matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
        else if childTag == tHeading || childTag == tThematicBreak then do
          unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
          pure containerId
        else if childTag == tTable then do
          blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
          indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
          nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
          len <- unsafePartial (STArrayP.peek stCurLen stateInts)
          if interruptsTableAt docCodes blank indent nns len then do
            unsafePartial (STArrayP.poke stAllMatched 0 stateInts)
            pure containerId
          else
            matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc
        else
          matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef lc

finishSetextMaterialized
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Array Int
  -> ST r Int
finishSetextMaterialized optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId level arr = do
  rm <- Ref.read refMapRef
  let res = extractLinkRefDefsPure rm arr 0 (Array.length arr)
  void (Ref.write res.refMap refMapRef)
  let s1 = res.nextStart
  let e1 = trimSpacesTabsEndIdx arr s1 (Array.length arr)
  if s1 >= e1 then do
    removeEmptyRefDefPara nodeInts stateInts containerId
    pure 1
  else do
    closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
    tStart <- STArray.length textBuf
    ST.for s1 e1 \i ->
      void (STArray.push (unsafePartial (Array.unsafeIndex arr i)) textBuf)
    tEnd <- STArray.length textBuf
    let cBase = containerId * 11
    unsafePartial (STArrayP.poke (cBase + sTag) tHeading nodeInts)
    unsafePartial (STArrayP.poke (cBase + sAux0) level nodeInts)
    unsafePartial (STArrayP.poke (cBase + sAux1) tStart nodeInts)
    unsafePartial (STArrayP.poke (cBase + sAux2) tEnd nodeInts)
    unsafePartial (STArrayP.poke (cBase + sAux3) 1 nodeInts)
    finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId
    pure 2

trySetextHeading
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> ST r Int
trySetextHeading optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId level = do
  let cBase = containerId * 11
  h <- unsafePartial (STArrayP.peek (cBase + sLineHead) nodeInts)
  if h == -1 then
    pure 0
  else do
    t <- unsafePartial (STArrayP.peek (cBase + sLineTail) nodeInts)
    if h == t then do
      ls <- unsafePartial (STArrayP.peek h lineInts)
      le <- unsafePartial (STArrayP.peek (h + 1) lineInts)
      pad <- unsafePartial (STArrayP.peek (h + 2) lineInts)
      if pad == 0 then do
        s1 <-
          if hasLinkRefColonCodes docCodes ls le then do
            rm <- Ref.read refMapRef
            let res = extractLinkRefDefsPure rm docCodes ls le
            void (Ref.write res.refMap refMapRef)
            pure res.nextStart
          else pure ls
        let e1 = trimSpacesTabsEndIdx docCodes s1 le
        if s1 >= e1 then do
          removeEmptyRefDefPara nodeInts stateInts containerId
          pure 1
        else do
          closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
          unsafePartial (STArrayP.poke (cBase + sTag) tHeading nodeInts)
          unsafePartial (STArrayP.poke (cBase + sAux0) level nodeInts)
          unsafePartial (STArrayP.poke (cBase + sAux1) s1 nodeInts)
          unsafePartial (STArrayP.poke (cBase + sAux2) e1 nodeInts)
          unsafePartial (STArrayP.poke (cBase + sAux3) 0 nodeInts)
          finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId
          pure 2
      else do
        spans <- collectSpans lineInts h
        finishSetextMaterialized optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId level (materializeSpans docCodes spans)
    else do
      ls0 <- unsafePartial (STArrayP.peek h lineInts)
      le0 <- unsafePartial (STArrayP.peek (h + 1) lineInts)
      if startsWithOpenBracketCodes docCodes ls0 le0 then do
        spans <- collectSpans lineInts h
        finishSetextMaterialized optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId level (materializeSpans docCodes spans)
      else do
        closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
        tStart <- STArray.length textBuf
        appendParaLinesToBuf docCodes lineInts h textBuf
        tEnd0 <- STArray.length textBuf
        tEnd <- trimSpacesTabsEndST textBuf tStart tEnd0
        unsafePartial (STArrayP.poke (cBase + sTag) tHeading nodeInts)
        unsafePartial (STArrayP.poke (cBase + sAux0) level nodeInts)
        unsafePartial (STArrayP.poke (cBase + sAux1) tStart nodeInts)
        unsafePartial (STArrayP.poke (cBase + sAux2) tEnd nodeInts)
        unsafePartial (STArrayP.poke (cBase + sAux3) 1 nodeInts)
        finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId
        pure 2

tryOpenGfmTableArr
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Array Int
  -> ST r Boolean
tryOpenGfmTableArr optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeId alignCount arr = do
  rm <- Ref.read refMapRef
  let arrLen = Array.length arr
  let res = extractLinkRefDefsPure rm arr 0 arrLen
  let s1 = res.nextStart
  if s1 < arrLen && not (hasNewlineSpan arr s1 arrLen) then do
    let headerCells = splitTableRow (sliceString arr s1 arrLen)
    if Array.length headerCells == alignCount then do
      off <- unsafePartial (STArrayP.peek stCurOff stateInts)
      len <- unsafePartial (STArrayP.peek stCurLen stateInts)
      pt <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
      col <- unsafePartial (STArrayP.peek stCurCol stateInts)
      void (Ref.write res.refMap refMapRef)
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      hdrStart <- STArray.length textBuf
      ST.for s1 arrLen \i ->
        void (STArray.push (unsafePartial (Array.unsafeIndex arr i)) textBuf)
      hdrEnd <- STArray.length textBuf
      delimStart <- STArray.length textBuf
      let dOff = if pt /= 0 then off + 1 else off
      let dPad = if pt /= 0 then 4 - (col `mod` 4) else 0
      pushSpanToBuf docCodes dOff len dPad textBuf
      delimEnd <- STArray.length textBuf
      let aBase = activeId * 11
      unsafePartial (STArrayP.poke (aBase + sTag) tTable nodeInts)
      unsafePartial (STArrayP.poke (aBase + sAux0) hdrStart nodeInts)
      unsafePartial (STArrayP.poke (aBase + sAux1) hdrEnd nodeInts)
      unsafePartial (STArrayP.poke (aBase + sAux2) delimStart nodeInts)
      unsafePartial (STArrayP.poke (aBase + sAux3) delimEnd nodeInts)
      unsafePartial (STArrayP.poke (aBase + sLineHead) (-1) nodeInts)
      unsafePartial (STArrayP.poke (aBase + sLineTail) (-1) nodeInts)
      pure true
    else pure false
  else pure false

tryOpenGfmTable
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Boolean
tryOpenGfmTable optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeId = do
  off <- unsafePartial (STArrayP.peek stCurOff stateInts)
  len <- unsafePartial (STArrayP.peek stCurLen stateInts)
  pt <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
  col <- unsafePartial (STArrayP.peek stCurCol stateInts)
  let delimStr = restOfLineRaw docCodes off len pt col
  case parseTableDelimiterRow delimStr of
    Nothing -> pure false
    Just alignments -> do
      let alignCount = Array.length alignments
      let aBase = activeId * 11
      h <- unsafePartial (STArrayP.peek (aBase + sLineHead) nodeInts)
      if h == -1 then pure false
      else do
        t <- unsafePartial (STArrayP.peek (aBase + sLineTail) nodeInts)
        if h == t then do
          ls <- unsafePartial (STArrayP.peek h lineInts)
          le <- unsafePartial (STArrayP.peek (h + 1) lineInts)
          pad <- unsafePartial (STArrayP.peek (h + 2) lineInts)
          if pad == 0 then do
            rm <- Ref.read refMapRef
            let res = extractLinkRefDefsPure rm docCodes ls le
            let s1 = res.nextStart
            if s1 < le && not (hasNewlineSpan docCodes s1 le) then do
              let headerCells = splitTableRow (sliceString docCodes s1 le)
              if Array.length headerCells == alignCount then do
                void (Ref.write res.refMap refMapRef)
                closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
                hdrStart <- STArray.length textBuf
                ST.for s1 le \i ->
                  void (STArray.push (unsafePartial (Array.unsafeIndex docCodes i)) textBuf)
                hdrEnd <- STArray.length textBuf
                delimStart <- STArray.length textBuf
                let dOff = if pt /= 0 then off + 1 else off
                let dPad = if pt /= 0 then 4 - (col `mod` 4) else 0
                pushSpanToBuf docCodes dOff len dPad textBuf
                delimEnd <- STArray.length textBuf
                unsafePartial (STArrayP.poke (aBase + sTag) tTable nodeInts)
                unsafePartial (STArrayP.poke (aBase + sAux0) hdrStart nodeInts)
                unsafePartial (STArrayP.poke (aBase + sAux1) hdrEnd nodeInts)
                unsafePartial (STArrayP.poke (aBase + sAux2) delimStart nodeInts)
                unsafePartial (STArrayP.poke (aBase + sAux3) delimEnd nodeInts)
                unsafePartial (STArrayP.poke (aBase + sLineHead) (-1) nodeInts)
                unsafePartial (STArrayP.poke (aBase + sLineTail) (-1) nodeInts)
                pure true
              else pure false
            else pure false
          else do
            spans <- collectSpans lineInts h
            tryOpenGfmTableArr optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeId alignCount (materializeSpans docCodes spans)
        else do
          spans <- collectSpans lineInts h
          tryOpenGfmTableArr optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeId alignCount (materializeSpans docCodes spans)

tryOpenListItem
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Boolean
  -> ST r Int
tryOpenListItem optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeIsPara = do
  matchedLm <- tryParseListMarker docCodes stateInts activeIsPara
  if not matchedLm then
    pure (-1)
  else do
    lmDelim <- unsafePartial (STArrayP.peek stLmDelim stateInts)
    lmStart <- unsafePartial (STArrayP.peek stLmStart stateInts)
    lmMarkerOff <- unsafePartial (STArrayP.peek stLmMarkerOff stateInts)
    lmPadding <- unsafePartial (STArrayP.peek stLmPadding stateInts)
    closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
    curTip <- unsafePartial (STArrayP.peek stTip stateInts)
    curTipTag <- unsafePartial (STArrayP.peek ((curTip * 11) + sTag) nodeInts)
    needsNewList <-
      if curTipTag == tList then do
        curDelim <- unsafePartial (STArrayP.peek ((curTip * 11) + sAux0) nodeInts)
        pure (curDelim /= lmDelim)
      else pure true
    if needsNewList then do
      listId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tList
      let lBase = listId * 11
      unsafePartial (STArrayP.poke (lBase + sAux0) lmDelim nodeInts)
      unsafePartial (STArrayP.poke (lBase + sAux1) lmStart nodeInts)
      unsafePartial (STArrayP.poke (lBase + sAux2) 1 nodeInts)
    else
      pure unit
    itemId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tListItem
    let iBase = itemId * 11
    unsafePartial (STArrayP.poke (iBase + sAux0) lmMarkerOff nodeInts)
    unsafePartial (STArrayP.poke (iBase + sAux1) lmPadding nodeInts)
    unsafePartial (STArrayP.poke (iBase + sAux2) (-1) nodeInts)
    pure itemId

-- Returns:
--   >= 0: newly opened container (list item) to continue openNewBlocks loop on
--   -2: line fully consumed
--   <= -10: done opening blocks, final containerId is -(res + 10)
openNewBlocksRest
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Int
  -> ST r Int
openNewBlocksRest optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId cTag c0 = do
  nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
  len <- unsafePartial (STArrayP.peek stCurLen stateInts)
  let cIsPara = cTag == tParagraph
  let setextLevel = if cIsPara && (c0 == 61 || c0 == 45) then matchSetextUnderlineAt docCodes nns len else 0
  setextStatus <-
    if setextLevel > 0 then
      trySetextHeading optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId setextLevel
    else pure 0
  if setextStatus == 2 then
    pure (-2)
  else do
    activeId <-
      if setextStatus == 1 then unsafePartial (STArrayP.peek stTip stateInts)
      else pure containerId
    let activeIsPara = if setextStatus == 1 then false else cIsPara
    tableDone <-
      if (optFlags .&. 1) /= 0 && activeIsPara && (c0 == 124 || c0 == 45 || c0 == 58) && isTableDelimCandidateAt docCodes nns len then
        tryOpenGfmTable optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeId
      else pure false
    if tableDone then
      pure (-2)
    else if (c0 == 42 || c0 == 45 || c0 == 95) && isThematicBreakAt docCodes nns len then do
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      newId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tThematicBreak
      finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef newId
      pure (-2)
    else if c0 == 45 || c0 == 43 || c0 == 42 || (c0 >= 48 && c0 <= 57) then do
      itemId <- tryOpenListItem optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef activeIsPara
      if itemId >= 0 then pure itemId
      else pure (-(activeId + 10))
    else
      pure (-(activeId + 10))

openHtmlOrAtxOrFence
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Int
  -> ST r Int
openHtmlOrAtxOrFence optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId cTag c0 = do
  nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
  len <- unsafePartial (STArrayP.peek stCurLen stateInts)
  indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
  if c0 == 35 then do
    let level = countCharRunLoop docCodes len nns 35 nns
    let afterHash = nns + level
    let
      isAtx =
        if level >= 1 && level <= 6 then
          if afterHash >= len then true
          else isSpaceOrTab (unsafePartial (Array.unsafeIndex docCodes afterHash))
        else false
    if isAtx then do
      let contentStart = skipSpacesTabsLoop docCodes len afterHash
      let finalEnd = atxHeadingContentEnd docCodes contentStart len
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      newId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tHeading
      let nBase = newId * 11
      unsafePartial (STArrayP.poke (nBase + sAux0) level nodeInts)
      unsafePartial (STArrayP.poke (nBase + sAux1) contentStart nodeInts)
      unsafePartial (STArrayP.poke (nBase + sAux2) finalEnd nodeInts)
      finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef newId
      pure (-2)
    else
      pure (-(containerId + 10))
  else if c0 == 96 || c0 == 126 then do
    let flen = countCharRunLoop docCodes len nns c0 nns
    let infoStart = nns + flen
    if flen >= 3 && (c0 == 126 || not (hasCharInSpan docCodes len 96 infoStart)) then do
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      newId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tFencedCode
      let nBase = newId * 11
      unsafePartial (STArrayP.poke (nBase + sAux0) c0 nodeInts)
      unsafePartial (STArrayP.poke (nBase + sAux1) flen nodeInts)
      unsafePartial (STArrayP.poke (nBase + sAux2) indent nodeInts)
      pushNodeSpanLocal nodeInts lineInts stateInts newId infoStart len 0
      pure (-2)
    else
      pure (-(containerId + 10))
  else do
    let cIsPara = cTag == tParagraph
    allMatchedI <- unsafePartial (STArrayP.peek stAllMatched stateInts)
    oldTipId <- unsafePartial (STArrayP.peek stOldTip stateInts)
    oldTipTag <- unsafePartial (STArrayP.peek ((oldTipId * 11) + sTag) nodeInts)
    let allowType7 = not cIsPara && not (allMatchedI == 0 && oldTipTag == tParagraph)
    let ht = matchHtmlBlockStartAt docCodes nns len allowType7
    if ht > 0 then do
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      newId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tHtmlBlock
      unsafePartial (STArrayP.poke ((newId * 11) + sAux0) ht nodeInts)
      pure (-(newId + 10))
    else
      pure (-(containerId + 10))

openNewBlocks
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Int
openNewBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId = do
  cTag <- unsafePartial (STArrayP.peek ((containerId * 11) + sTag) nodeInts)
  if isCodeOrHtmlOrTableTag cTag then
    pure containerId
  else do
    findNextNonSpace docCodes stateInts
    indent <- unsafePartial (STArrayP.peek stCurIndent stateInts)
    blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
    if indent < 4 && blank == 0 then do
      nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
      len <- unsafePartial (STArrayP.peek stCurLen stateInts)
      let c0 = codeAtLen docCodes len nns
      if not (isPotentialBlockStarter c0) then
        pure containerId
      else if c0 == 62 then do
        advanceNextNonSpace stateInts
        advanceOffset docCodes stateInts 1 false
        off1 <- unsafePartial (STArrayP.peek stCurOff stateInts)
        if isSpaceOrTab (codeAtLen docCodes len off1) then
          advanceOffset docCodes stateInts 1 true
        else
          pure unit
        closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
        newId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tBlockQuote
        openNewBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef newId
      else if c0 == 35 || c0 == 96 || c0 == 126 || c0 == 60 then do
        res <- openHtmlOrAtxOrFence optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId cTag c0
        if res == -2 then pure (-2)
        else pure (-(res + 10))
      else do
        res <- openNewBlocksRest optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId cTag c0
        if res >= 0 then
          openNewBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef res
        else if res == -2 then pure (-2)
        else pure (-(res + 10))
    else if indent >= 4 && blank == 0 then do
      oldTipId <- unsafePartial (STArrayP.peek stOldTip stateInts)
      oldTipTag <- unsafePartial (STArrayP.peek ((oldTipId * 11) + sTag) nodeInts)
      if oldTipTag /= tParagraph then do
        advanceOffset docCodes stateInts 4 true
        closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
        addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tIndentedCode
      else
        pure containerId
    else
      pure containerId

finishLineContent
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Unit
finishLineContent optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId = do
  findNextNonSpace docCodes stateInts
  blank <- unsafePartial (STArrayP.peek stCurBlank stateInts)
  let cBase = containerId * 11
  if blank /= 0 then do
    curLineNum <- unsafePartial (STArrayP.peek stCurLine stateInts)
    cTag <- unsafePartial (STArrayP.peek (cBase + sTag) nodeInts)
    if cTag <= tListItem then do
      lc <- unsafePartial (STArrayP.peek (cBase + sLastChild) nodeInts)
      if lc /= -1 then do
        let lcBase = lc * 11
        lcMeta <- unsafePartial (STArrayP.peek (lcBase + sMeta) nodeInts)
        if (lcMeta .&. 1) == 0 then
          unsafePartial (STArrayP.poke (lcBase + sMeta) (lcMeta .|. 2) nodeInts)
        else
          markNodeBlank nodeInts curLineNum lc
      else
        pure unit
    else
      pure unit
    if cTag /= tIndentedCode && cTag /= tFencedCode && cTag /= tHtmlBlock then
      markNodeBlank nodeInts curLineNum containerId
    else
      pure unit

    closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
    if cTag == tIndentedCode || cTag == tFencedCode then
      pushCursorLine nodeInts lineInts stateInts containerId
    else if cTag == tHtmlBlock then do
      pushCursorLine nodeInts lineInts stateInts containerId
      ht <- unsafePartial (STArrayP.peek (cBase + sAux0) nodeInts)
      if ht <= 5 then do
        off <- unsafePartial (STArrayP.peek stCurOff stateInts)
        pt <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
        len <- unsafePartial (STArrayP.peek stCurLen stateInts)
        let htmlStart = if pt /= 0 then off + 1 else off
        if matchesHtmlBlockEnd ht docCodes htmlStart len then
          finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId
        else
          pure unit
      else
        pure unit
    else
      pure unit
  else do
    allClosedNow <- unsafePartial (STArrayP.peek stAllClosed stateInts)
    tipNow <- unsafePartial (STArrayP.peek stTip stateInts)
    tipTagNow <- unsafePartial (STArrayP.peek ((tipNow * 11) + sTag) nodeInts)
    if allClosedNow == 0 && tipTagNow == tParagraph then do
      clearBlankChain nodeInts tipNow
      nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
      len <- unsafePartial (STArrayP.peek stCurLen stateInts)
      pushNodeSpanLocal nodeInts lineInts stateInts tipNow nns len 0
    else do
      closeUnmatchedBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      cTag <- unsafePartial (STArrayP.peek (cBase + sTag) nodeInts)
      clearBlankChain nodeInts containerId
      if cTag == tParagraph then do
        nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
        len <- unsafePartial (STArrayP.peek stCurLen stateInts)
        pushNodeSpanLocal nodeInts lineInts stateInts containerId nns len 0
      else if cTag == tIndentedCode || cTag == tFencedCode || cTag == tTable then
        pushCursorLine nodeInts lineInts stateInts containerId
      else if cTag == tHtmlBlock then do
        pushCursorLine nodeInts lineInts stateInts containerId
        ht <- unsafePartial (STArrayP.peek (cBase + sAux0) nodeInts)
        if ht <= 5 then do
          off <- unsafePartial (STArrayP.peek stCurOff stateInts)
          pt <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
          len <- unsafePartial (STArrayP.peek stCurLen stateInts)
          let htmlStart = if pt /= 0 then off + 1 else off
          if matchesHtmlBlockEnd ht docCodes htmlStart len then
            finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef containerId
          else
            pure unit
        else
          pure unit
      else do
        pId <- addChild optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tParagraph
        nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
        len <- unsafePartial (STArrayP.peek stCurLen stateInts)
        pushNodeSpanLocal nodeInts lineInts stateInts pId nns len 0

incorporateLineSlow
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Int
  -> ST r Unit
incorporateLineSlow optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 lineStart lineEnd = do
  unsafePartial (STArrayP.poke stOldTip tip0 stateInts)
  unsafePartial (STArrayP.poke stAllClosed 0 stateInts)
  unsafePartial (STArrayP.poke stCurLen lineEnd stateInts)
  unsafePartial (STArrayP.poke stCurOff lineStart stateInts)
  unsafePartial (STArrayP.poke stCurCol 0 stateInts)
  unsafePartial (STArrayP.poke stCurPartTab 0 stateInts)
  if lineStart >= lineEnd then do
    unsafePartial (STArrayP.poke stCurNns lineEnd stateInts)
    unsafePartial (STArrayP.poke stCurNnsCol 0 stateInts)
    unsafePartial (STArrayP.poke stCurIndent 0 stateInts)
    unsafePartial (STArrayP.poke stCurBlank 1 stateInts)
  else do
    let c0 = unsafePartial (Array.unsafeIndex docCodes lineStart)
    if c0 /= 32 && c0 /= 9 then do
      unsafePartial (STArrayP.poke stCurNns lineStart stateInts)
      unsafePartial (STArrayP.poke stCurNnsCol 0 stateInts)
      unsafePartial (STArrayP.poke stCurIndent 0 stateInts)
      unsafePartial (STArrayP.poke stCurBlank 0 stateInts)
    else do
      unsafePartial (STArrayP.poke stCurNns (-1) stateInts)
      findNextNonSpace docCodes stateInts

  c1 <- matchOpenContainers optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef 0
  if c1 == -2 then
    pure unit
  else do
    unsafePartial (STArrayP.poke stLastMatched c1 stateInts)
    c2 <- openNewBlocks optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef c1
    if c2 == -2 then
      pure unit
    else
      finishLineContent optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef c2

finalizeRemaining
  :: forall r
   . Int
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> ST r Unit
finalizeRemaining optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef = do
  t <- unsafePartial (STArrayP.peek stTip stateInts)
  if t /= -1 then do
    finalizeBlock optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef t
    finalizeRemaining optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
  else
    pure unit

-- Phase 2: pure AST construction over frozen immutable Array Int buffers

decodeListType :: Int -> Int -> ListType
decodeListType delim start = case delim of
  0 -> Bullet '-'
  1 -> Bullet '+'
  2 -> Bullet '*'
  3 -> Ordered start '.'
  _ -> Ordered start ')'

buildChildren :: Options -> Array Int -> Array Int -> Array Int -> RefMap -> Int -> Array Block
buildChildren opts docCodes ni tb refMap firstId = ST.run do
  out <- STArray.new
  cidRef <- Ref.new firstId
  ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
    cid <- Ref.read cidRef
    let nxt = unsafePartial (Array.unsafeIndex ni ((cid * 11) + sNext))
    void (STArray.push (buildAst opts docCodes ni tb refMap cid) out)
    void (Ref.write nxt cidRef)
  STArray.unsafeFreeze out

buildListItems :: Options -> Array Int -> Array Int -> Array Int -> RefMap -> Int -> Array { task :: Maybe Boolean, blocks :: Array Block }
buildListItems opts docCodes ni tb refMap firstId = ST.run do
  out <- STArray.new
  cidRef <- Ref.new firstId
  ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
    cid <- Ref.read cidRef
    let base = cid * 11
    let fc = unsafePartial (Array.unsafeIndex ni (base + sFirstChild))
    let nxt = unsafePartial (Array.unsafeIndex ni (base + sNext))
    let taskI = unsafePartial (Array.unsafeIndex ni (base + sAux2))
    let taskVal = if taskI == 1 then Just true else if taskI == 0 then Just false else Nothing
    let bs = buildChildren opts docCodes ni tb refMap fc
    void (STArray.push { task: taskVal, blocks: bs } out)
    void (Ref.write nxt cidRef)
  STArray.unsafeFreeze out

buildTableRows :: Options -> Array Int -> RefMap -> Int -> Int -> Int -> Array (Array (Array Inline))
buildTableRows opts tb refMap colCount bodyStart bodyEnd = ST.run do
  out <- STArray.new
  posRef <- Ref.new bodyStart
  ST.while (map (\p -> p < bodyEnd) (Ref.read posRef)) do
    p <- Ref.read posRef
    let nl = findNlCodes tb p bodyEnd
    let lineStr = sliceString tb p nl
    let cells = normalizeTableRow colCount (splitTableRow lineStr)
    void (STArray.push (map (parseInlines opts refMap) cells) out)
    void (Ref.write (nl + 1) posRef)
  STArray.unsafeFreeze out

buildAst :: Options -> Array Int -> Array Int -> Array Int -> RefMap -> Int -> Block
buildAst opts docCodes ni tb refMap id =
  let
    base = id * 11
    tag = unsafePartial (Array.unsafeIndex ni (base + sTag))
  in
    if tag == tDocument then
      Document (buildChildren opts docCodes ni tb refMap (unsafePartial (Array.unsafeIndex ni (base + sFirstChild))))
    else if tag == tParagraphFinal then
      let
        s = unsafePartial (Array.unsafeIndex ni (base + sAux0))
        e = unsafePartial (Array.unsafeIndex ni (base + sAux1))
        srcFlag = unsafePartial (Array.unsafeIndex ni (base + sAux2))
        src = if srcFlag == 0 then docCodes else tb
      in
        Paragraph (parseInlinesSlice opts refMap src s e)
    else if tag == tHeading then
      let
        level = unsafePartial (Array.unsafeIndex ni (base + sAux0))
        s = unsafePartial (Array.unsafeIndex ni (base + sAux1))
        e = unsafePartial (Array.unsafeIndex ni (base + sAux2))
        srcFlag = unsafePartial (Array.unsafeIndex ni (base + sAux3))
        src = if srcFlag == 0 then docCodes else tb
      in
        Heading level (parseInlinesSlice opts refMap src s e)
    else if tag == tCodeFinal then
      let
        iStart = unsafePartial (Array.unsafeIndex ni (base + sAux0))
        iEnd = unsafePartial (Array.unsafeIndex ni (base + sAux1))
        bStart = unsafePartial (Array.unsafeIndex ni (base + sAux2))
        bEnd = unsafePartial (Array.unsafeIndex ni (base + sAux3))
        bSrcFlag = unsafePartial (Array.unsafeIndex ni (base + sLineHead))
        bSrc = if bSrcFlag == 0 then tb else docCodes
        info = if iStart >= iEnd then "" else unescapeString (trimCodesSlice docCodes iStart iEnd)
        literal = sliceString bSrc bStart bEnd
      in
        CodeBlock { info, literal }
    else if tag == tList then
      let
        delim = unsafePartial (Array.unsafeIndex ni (base + sAux0))
        start = unsafePartial (Array.unsafeIndex ni (base + sAux1))
        tight = unsafePartial (Array.unsafeIndex ni (base + sAux2)) /= 0
        fc = unsafePartial (Array.unsafeIndex ni (base + sFirstChild))
      in
        List { listType: decodeListType delim start, tight } (buildListItems opts docCodes ni tb refMap fc)
    else if tag == tBlockQuote then
      BlockQuote (buildChildren opts docCodes ni tb refMap (unsafePartial (Array.unsafeIndex ni (base + sFirstChild))))
    else if tag == tHtmlFinal then
      let
        bStart = unsafePartial (Array.unsafeIndex ni (base + sAux0))
        bEnd = unsafePartial (Array.unsafeIndex ni (base + sAux1))
        bSrcFlag = unsafePartial (Array.unsafeIndex ni (base + sAux2))
        bSrc = if bSrcFlag == 0 then tb else docCodes
      in
        HtmlBlock (sliceString bSrc bStart bEnd)
    else if tag == tThematicBreak then
      ThematicBreak
    else if tag == tTable then
      let
        hStart = unsafePartial (Array.unsafeIndex ni (base + sAux0))
        hEnd = unsafePartial (Array.unsafeIndex ni (base + sAux1))
        dStart = unsafePartial (Array.unsafeIndex ni (base + sAux2))
        dEnd = unsafePartial (Array.unsafeIndex ni (base + sAux3))
        aligns = case parseTableDelimiterRow (sliceString tb dStart dEnd) of
          Just a -> a
          Nothing -> []
        headerCells = splitTableRow (sliceString tb hStart hEnd)
        headers = map (parseInlines opts refMap) headerCells
        bodyStart = unsafePartial (Array.unsafeIndex ni (base + sLineHead))
        bodyEnd = unsafePartial (Array.unsafeIndex ni (base + sLineTail))
        body = if bodyStart < bodyEnd then buildTableRows opts tb refMap (Array.length aligns) bodyStart bodyEnd else []
      in
        Table aligns headers body
    else if tag == tListItem then
      Document (buildChildren opts docCodes ni tb refMap (unsafePartial (Array.unsafeIndex ni (base + sFirstChild))))
    else if tag == tIndentedCode || tag == tFencedCode then
      CodeBlock { info: "", literal: "" }
    else if tag == tHtmlBlock then
      HtmlBlock ""
    else
      Paragraph []

findLineEndTail :: Array Int -> Int -> Int -> Int
findLineEndTail codes len i
  | i < len =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in if c == 10 || c == 13 then i else findLineEndTail codes len (i + 1)
  | otherwise = len

-- 8x SWAR line-end scanner with separated 4x/1x tail (pre-loop get_unchecked BCE on purust,
-- reverse high-index load order for Go BCE elimination).
findLineEnd8 :: Array Int -> Int -> Int -> Int -> Int
findLineEnd8 codes limit8 len i
  | i < limit8 =
      let
        c7 = unsafePartial (Array.unsafeIndex codes (i + 7))
        c6 = unsafePartial (Array.unsafeIndex codes (i + 6))
        c5 = unsafePartial (Array.unsafeIndex codes (i + 5))
        c4 = unsafePartial (Array.unsafeIndex codes (i + 4))
        c3 = unsafePartial (Array.unsafeIndex codes (i + 3))
        c2 = unsafePartial (Array.unsafeIndex codes (i + 2))
        c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
        c0 = unsafePartial (Array.unsafeIndex codes i)
      in
        if ((c0 - 14) .|. (c1 - 14) .|. (c2 - 14) .|. (c3 - 14) .|. (c4 - 14) .|. (c5 - 14) .|. (c6 - 14) .|. (c7 - 14)) >= 0 then
          findLineEnd8 codes limit8 len (i + 8)
        else if c0 == 10 || c0 == 13 then i
        else if c1 == 10 || c1 == 13 then i + 1
        else if c2 == 10 || c2 == 13 then i + 2
        else if c3 == 10 || c3 == 13 then i + 3
        else if c4 == 10 || c4 == 13 then i + 4
        else if c5 == 10 || c5 == 13 then i + 5
        else if c6 == 10 || c6 == 13 then i + 6
        else if c7 == 10 || c7 == 13 then i + 7
        else findLineEnd8 codes limit8 len (i + 8)
  | otherwise = if i < len then findLineEndTail codes len i else len

findLineEnd :: Array Int -> Int -> Int -> Int
findLineEnd codes len i =
  if i >= len then len
  else
    let c0 = unsafePartial (Array.unsafeIndex codes i)
    in if c0 == 10 || c0 == 13 then i
       else findLineEnd8 codes (len - 7) len (i + 1)

nextLineStart :: Array Int -> Int -> Int -> Int
nextLineStart codes len le
  | le >= len = len
  | unsafePartial (Array.unsafeIndex codes le) == 13 =
      if le + 1 < len then
        if unsafePartial (Array.unsafeIndex codes (le + 1)) == 10 then le + 2 else le + 1
      else le + 1
  | otherwise = le + 1

type BlockArena =
  { docCodes :: Array Int
  , ni :: Array Int
  , tb :: Array Int
  , refMap :: RefMap
  }

-- Fast finalizer for a top-level paragraph (`parent == 0`, so never a list item):
-- handles the ultra-common single-line non-refdef case inline and delegates multi-line
-- or `[`-leading paragraphs to `finalizeBlock`.
finalizeTopParaLocal
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> ST r Unit
finalizeTopParaLocal docCodes nodeInts lineInts stateInts textBuf refMapRef id = do
  let base = id * 11
  h <- unsafePartial (STArrayP.peek (base + sLineHead) nodeInts)
  if h /= -1 then do
    ls0 <- unsafePartial (STArrayP.peek h lineInts)
    le0 <- unsafePartial (STArrayP.peek (h + 1) lineInts)
    t <- unsafePartial (STArrayP.peek (base + sLineTail) nodeInts)
    endDoc <-
      if h == t then do
        pad0 <- unsafePartial (STArrayP.peek (h + 2) lineInts)
        pure (if pad0 == 0 then le0 else -1)
      else
        checkContiguousDocSpan docCodes lineInts h (-1)
    if endDoc >= 0 && not (hasLinkRefColonCodes docCodes ls0 endDoc) then do
      meta <- unsafePartial (STArrayP.peek (base + sMeta) nodeInts)
      unsafePartial (STArrayP.poke (base + sMeta) (meta .&. complement 1) nodeInts)
      let e1 = trimSpacesTabsEndIdx docCodes ls0 endDoc
      if ls0 >= e1 then
        unlinkChild nodeInts id
      else do
        unsafePartial (STArrayP.poke (base + sTag) tParagraphFinal nodeInts)
        unsafePartial (STArrayP.poke (base + sAux0) ls0 nodeInts)
        unsafePartial (STArrayP.poke (base + sAux1) e1 nodeInts)
        unsafePartial (STArrayP.poke (base + sAux2) 0 nodeInts)
      unsafePartial (STArrayP.poke stTip 0 stateInts)
    else
      finalizeBlock 0 docCodes nodeInts lineInts stateInts textBuf refMapRef id
  else
    finalizeBlock 0 docCodes nodeInts lineInts stateInts textBuf refMapRef id

-- Decomposed top-level fast-path helpers (kept small so ST monad unboxing succeeds cleanly
-- on all backends including gopurs, purust, purjs, and phpurs).

tryFastPlainLine
  :: forall r
   . STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Boolean
tryFastPlainLine nodeInts lineInts stateInts tip0 curLineNum ls le =
  if tip0 == 0 then do
    pId <- allocNodeLocal nodeInts stateInts tParagraph curLineNum
    appendChildLocal nodeInts 0 pId
    unsafePartial (STArrayP.poke stTip pId stateInts)
    pushNodeSpanLocal nodeInts lineInts stateInts pId ls le 0
    pure true
  else do
    let tBase = tip0 * 11
    tParent <- unsafePartial (STArrayP.peek (tBase + sParent) nodeInts)
    if tParent == 0 then do
      tTag <- unsafePartial (STArrayP.peek (tBase + sTag) nodeInts)
      if tTag == tParagraph then do
        pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
        pure true
      else if tTag == tFencedCode then do
        fOff <- unsafePartial (STArrayP.peek (tBase + sAux2) nodeInts)
        if fOff == 0 then do
          pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
          pure true
        else
          pure false
      else
        pure false
    else
      pure false

tryFastAtxLine
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Boolean
tryFastAtxLine docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 curLineNum ls le =
  if tip0 == 0 then do
    let level = countCharRunLoop docCodes le ls 35 ls
    let afterHash = ls + level
    let
      isAtx =
        if level >= 1 && level <= 6 then
          if afterHash >= le then true
          else isSpaceOrTab (unsafePartial (Array.unsafeIndex docCodes afterHash))
        else false
    if isAtx then do
      let contentStart = skipSpacesTabsLoop docCodes le afterHash
      let finalEnd = atxHeadingContentEnd docCodes contentStart le
      newId <- allocClosedHeadingLocal nodeInts stateInts curLineNum level contentStart finalEnd
      appendChildLocal nodeInts 0 newId
      pure true
    else do
      pId <- allocNodeLocal nodeInts stateInts tParagraph curLineNum
      appendChildLocal nodeInts 0 pId
      unsafePartial (STArrayP.poke stTip pId stateInts)
      pushNodeSpanLocal nodeInts lineInts stateInts pId ls le 0
      pure true
  else do
    let tBase = tip0 * 11
    tParent <- unsafePartial (STArrayP.peek (tBase + sParent) nodeInts)
    if tParent == 0 then do
      tTag <- unsafePartial (STArrayP.peek (tBase + sTag) nodeInts)
      if tTag == tParagraph then do
        let level = countCharRunLoop docCodes le ls 35 ls
        let afterHash = ls + level
        let
          isAtx =
            if level >= 1 && level <= 6 then
              if afterHash >= le then true
              else isSpaceOrTab (unsafePartial (Array.unsafeIndex docCodes afterHash))
            else false
        if isAtx then do
          finalizeTopParaLocal docCodes nodeInts lineInts stateInts textBuf refMapRef tip0
          let contentStart = skipSpacesTabsLoop docCodes le afterHash
          let finalEnd = atxHeadingContentEnd docCodes contentStart le
          newId <- allocClosedHeadingLocal nodeInts stateInts curLineNum level contentStart finalEnd
          appendChildLocal nodeInts 0 newId
          pure true
        else do
          pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
          pure true
      else if tTag == tFencedCode then do
        fOff <- unsafePartial (STArrayP.peek (tBase + sAux2) nodeInts)
        if fOff == 0 then do
          pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
          pure true
        else
          pure false
      else
        pure false
    else
      pure false

tryFastFenceLine
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Boolean
tryFastFenceLine docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 curLineNum ls le = do
  let c0 = unsafePartial (Array.unsafeIndex docCodes ls)
  if tip0 == 0 then do
    let flen = countCharRunLoop docCodes le ls c0 ls
    let infoStart = ls + flen
    if flen >= 3 && (c0 == 126 || not (hasCharInSpan docCodes le 96 infoStart)) then do
      newId <- allocNodeLocal nodeInts stateInts tFencedCode curLineNum
      appendChildLocal nodeInts 0 newId
      let nBase = newId * 11
      unsafePartial (STArrayP.poke (nBase + sAux0) c0 nodeInts)
      unsafePartial (STArrayP.poke (nBase + sAux1) flen nodeInts)
      unsafePartial (STArrayP.poke (nBase + sAux2) 0 nodeInts)
      unsafePartial (STArrayP.poke stTip newId stateInts)
      pushNodeSpanLocal nodeInts lineInts stateInts newId infoStart le 0
      pure true
    else do
      pId <- allocNodeLocal nodeInts stateInts tParagraph curLineNum
      appendChildLocal nodeInts 0 pId
      unsafePartial (STArrayP.poke stTip pId stateInts)
      pushNodeSpanLocal nodeInts lineInts stateInts pId ls le 0
      pure true
  else do
    let tBase = tip0 * 11
    tParent <- unsafePartial (STArrayP.peek (tBase + sParent) nodeInts)
    if tParent == 0 then do
      tTag <- unsafePartial (STArrayP.peek (tBase + sTag) nodeInts)
      if tTag == tFencedCode then do
        fChar <- unsafePartial (STArrayP.peek (tBase + sAux0) nodeInts)
        fLen <- unsafePartial (STArrayP.peek (tBase + sAux1) nodeInts)
        if c0 == fChar && isClosingFenceAt docCodes 0 ls le fChar fLen then do
          finalizeBlock 0 docCodes nodeInts lineInts stateInts textBuf refMapRef tip0
          pure true
        else do
          fOff <- unsafePartial (STArrayP.peek (tBase + sAux2) nodeInts)
          if fOff == 0 then do
            pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
            pure true
          else
            pure false
      else if tTag == tParagraph then do
        let flen = countCharRunLoop docCodes le ls c0 ls
        let infoStart = ls + flen
        if flen >= 3 && (c0 == 126 || not (hasCharInSpan docCodes le 96 infoStart)) then do
          finalizeTopParaLocal docCodes nodeInts lineInts stateInts textBuf refMapRef tip0
          newId <- allocNodeLocal nodeInts stateInts tFencedCode curLineNum
          appendChildLocal nodeInts 0 newId
          let nBase = newId * 11
          unsafePartial (STArrayP.poke (nBase + sAux0) c0 nodeInts)
          unsafePartial (STArrayP.poke (nBase + sAux1) flen nodeInts)
          unsafePartial (STArrayP.poke (nBase + sAux2) 0 nodeInts)
          unsafePartial (STArrayP.poke stTip newId stateInts)
          pushNodeSpanLocal nodeInts lineInts stateInts newId infoStart le 0
          pure true
        else do
          pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
          pure true
      else
        pure false
    else
      pure false

tryFastBlankLine
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STRef r RefMap
  -> Int
  -> Int
  -> Int
  -> ST r Boolean
tryFastBlankLine docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 ls le =
  if tip0 == 0 then do
    lc <- unsafePartial (STArrayP.peek sLastChild nodeInts)
    if lc /= -1 then do
      let lcBase = lc * 11
      lcMeta <- unsafePartial (STArrayP.peek (lcBase + sMeta) nodeInts)
      unsafePartial (STArrayP.poke (lcBase + sMeta) (lcMeta .|. 2) nodeInts)
    else
      pure unit
    m0 <- unsafePartial (STArrayP.peek sMeta nodeInts)
    unsafePartial (STArrayP.poke sMeta (m0 .|. 2) nodeInts)
    pure true
  else do
    let tBase = tip0 * 11
    tParent <- unsafePartial (STArrayP.peek (tBase + sParent) nodeInts)
    if tParent == 0 then do
      tTag <- unsafePartial (STArrayP.peek (tBase + sTag) nodeInts)
      if tTag == tParagraph then do
        tm <- unsafePartial (STArrayP.peek (tBase + sMeta) nodeInts)
        unsafePartial (STArrayP.poke (tBase + sMeta) (tm .|. 2) nodeInts)
        m0 <- unsafePartial (STArrayP.peek sMeta nodeInts)
        unsafePartial (STArrayP.poke sMeta (m0 .|. 2) nodeInts)
        finalizeTopParaLocal docCodes nodeInts lineInts stateInts textBuf refMapRef tip0
        pure true
      else if tTag == tFencedCode then do
        pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
        pure true
      else if tTag == tHtmlBlock then do
        ht <- unsafePartial (STArrayP.peek (tBase + sAux0) nodeInts)
        if ht == 6 || ht == 7 then do
          tm <- unsafePartial (STArrayP.peek (tBase + sMeta) nodeInts)
          unsafePartial (STArrayP.poke (tBase + sMeta) (tm .|. 2) nodeInts)
          m0 <- unsafePartial (STArrayP.peek sMeta nodeInts)
          unsafePartial (STArrayP.poke sMeta (m0 .|. 2) nodeInts)
          finalizeBlock 0 docCodes nodeInts lineInts stateInts textBuf refMapRef tip0
          pure true
        else do
          pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
          pure true
      else
        pure false
    else
      pure false

tryFastFenceBodyLine
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Boolean
tryFastFenceBodyLine docCodes nodeInts lineInts stateInts tip0 ls le c0 = do
  let tBase = tip0 * 11
  tParent <- unsafePartial (STArrayP.peek (tBase + sParent) nodeInts)
  if tParent == 0 then do
    tTag <- unsafePartial (STArrayP.peek (tBase + sTag) nodeInts)
    if tTag == tFencedCode then do
      fOff <- unsafePartial (STArrayP.peek (tBase + sAux2) nodeInts)
      let
        plainFenceBody =
          if fOff == 0 then
            if c0 /= 32 then true
            else if ls + 3 < le then
              unsafePartial (Array.unsafeIndex docCodes (ls + 1)) == 32
                && unsafePartial (Array.unsafeIndex docCodes (ls + 2)) == 32
                && unsafePartial (Array.unsafeIndex docCodes (ls + 3)) == 32
            else false
          else false
      if plainFenceBody then do
        pushNodeSpanLocal nodeInts lineInts stateInts tip0 ls le 0
        pure true
      else
        pure false
    else
      pure false
  else
    pure false

parseBlocksArena :: Options -> String -> BlockArena
parseBlocksArena opts input =
  let
    docCodes = toCodes input
    docLen = Array.length docCodes
    optFlags = (if opts.gfmTables then 1 else 0) .|. (if opts.gfmTaskLists then 2 else 0)
  in
    ST.run do
      nodeInts <- STArray.new
      lineInts <- STArray.new
      stateInts <- STArray.new
      textBuf <- STArray.new
      ST.for 0 21 \_ ->
        void (STArray.push 0 stateInts)
      unsafePartial (STArrayP.poke stAllClosed 1 stateInts)
      refMapRef <- Ref.new Map.empty
      void (allocNodeLocal nodeInts stateInts tDocument 0)
      posRef <- Ref.new 0
      lineRef <- Ref.new 0
      ST.while (map (\p -> p < docLen) (Ref.read posRef)) do
        ls <- Ref.read posRef
        let le = findLineEnd docCodes docLen ls
        lineNum0 <- Ref.read lineRef
        let curLineNum = lineNum0 + 1
        void (Ref.write curLineNum lineRef)
        tip0 <- unsafePartial (STArrayP.peek stTip stateInts)
        if tip0 == 0 then
          unsafePartial (STArrayP.poke stNextLineIdx 0 stateInts)
        else
          pure unit
        handled <-
          if ls >= le then
            tryFastBlankLine docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 ls le
          else do
            let c0 = unsafePartial (Array.unsafeIndex docCodes ls)
            let isAlpha = (c0 >= 97 && c0 <= 122) || (c0 >= 65 && c0 <= 90)
            if isAlpha || (c0 /= 32 && c0 /= 9 && not (isPotentialBlockStarter c0)) then
              tryFastPlainLine nodeInts lineInts stateInts tip0 curLineNum ls le
            else if c0 == 35 then
              tryFastAtxLine docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 curLineNum ls le
            else if c0 == 96 || c0 == 126 then
              tryFastFenceLine docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 curLineNum ls le
            else if tip0 /= 0 then
              tryFastFenceBodyLine docCodes nodeInts lineInts stateInts tip0 ls le c0
            else
              pure false
        if handled then
          pure unit
        else do
          unsafePartial (STArrayP.poke stCurLine curLineNum stateInts)
          incorporateLineSlow optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef tip0 ls le
        void (Ref.write (nextLineStart docCodes docLen le) posRef)
      finalizeRemaining optFlags docCodes nodeInts lineInts stateInts textBuf refMapRef
      ni <- STArray.unsafeFreeze nodeInts
      tb <- STArray.unsafeFreeze textBuf
      finalRefMap <- Ref.read refMapRef
      pure { docCodes, ni, tb, refMap: finalRefMap }

parseBlocks :: Options -> String -> Block
parseBlocks opts input =
  let a = parseBlocksArena opts input
  in buildAst opts a.docCodes a.ni a.tb a.refMap 0
