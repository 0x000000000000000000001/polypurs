module CMark.Inlines
  ( parseInlines
  , parseInlinesSlice
  , inlineClassTable
  , classifyInlineRaw4
  , classifyInlineSlice
  , classifyInlineSliceTbl
  , renderSimpleLinearTo
  , renderSimpleLinearToTbl
  , renderInlinesToHtml
  , renderInlinesToHtmlTbl
  , renderLinearLtAmpToHtml
  , renderComplexInlineToHtml
  , hasInlineSpecial
  , codeAtBounded
  , scanSimpleLinearEnd
  , scanStopMask4
  , trimTrailingAsciiSpaces
  , skipSpacesAfterNl
  , countRunCodes
  , countRunLoop
  , findClosingBackticksCodes
  , indexBackticksFromCodes
  , codeSpanTrimBounds
  , hasNlLoop
  , decodeCodeSpan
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
import Data.Int.Bits (shl, (.&.), (.|.))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodePoints as CP
import Partial.Unsafe (unsafePartial)
import Unsafe.Coerce (unsafeCoerce)
import CMark.AST (Inline(..), Options, RefMap)
import CMark.Entities (parseEntityAtBounded)
import CMark.Html (allSafeUriLoop, escapeHtml, escapeUri, escapeUriSlice, findFirstHtmlSpecial4, renderInlinesTo)
import CMark.Inlines.Arena
  ( IInline(..)
  , allocAuxPair
  , bDelim
  , bFlags
  , bNode
  , bStart
  , dCh
  , dFlags
  , dNext
  , dNode
  , dNum
  , dOrig
  , dPrev
  , deactivateEarlierLinks
  , detachChildrenAfter
  , findMatchingOpener
  , inA
  , inB
  , inNext
  , inTag
  , ntAutoEmail
  , ntAutoUri
  , ntCodeSpanSlice
  , ntCodeSpanStr
  , ntDel
  , ntDelimRun
  , ntEmph
  , ntFixedCp
  , ntFixedStr
  , ntHardBreak
  , ntHtmlSlice
  , ntImage
  , ntImagePlain
  , ntLink
  , ntLinkPlain
  , ntRawSlice
  , ntSoftBreak
  , ntStrong
  , pushBracket
  , pushDelim
  , removeDelim
  , removeDelimsAbove
  , removeDelimsBetween
  , spliceWrapBetween
  , stBracketCount
  , stBtScanned
  , stDelimHead
  , stDelimTail
  , stHead
  , stLastGt
  , stNoCdata
  , stNoComment
  , stNoDQuote
  , stNoPi
  , stNoSQuote
  , stNodeCount
  , stObBase
  , stObInited
  , stSliceEnd
  , stSliceStart
  , stTail
  , unlinkNode
  )
import CMark.Inlines.Autolink (autolinkIInlines, flattenIInlines)
import CMark.Scanner
  ( fromCodes
  , intToCodePoint
  , isSpaceOrTab
  , matchCdataBounded
  , matchCloseTagBounded
  , matchDeclarationBounded
  , matchHtmlCommentBounded
  , matchOpenTagFastBounded
  , matchProcessingInstructionBounded
  , parseAutolinkEmailSpan
  , parseAutolinkUriSpan
  , parseLinkDestBounded
  , parseLinkLabelSpan
  , parseLinkTitleBounded
  , scanPlainInlineLinkDestEnd
  , sliceString
  , toCodes
  )
import CMark.Unicode
  ( isAsciiPunct
  , isUnicodePunct
  , isUnicodeWhitespace
  , normalizeLabelSlice
  )

-- Pure top-level recursive helpers (preventing LetRec inlining into ST workers)

codeAtBounded :: Array Int -> Int -> Int -> Int
codeAtBounded codes len i =
  if i >= 0 then
    if i < len then unsafePartial (Array.unsafeIndex codes i)
    else -1
  else -1

-- Static 128-entry ASCII classification table:
--   bit 0 (1):  \n, \, ` (slice-bounded linear)
--   bit 1 (2):  <, & (HTML/entity/autolink triggers)
--   bit 2 (4):  *, _ (slice-bounded emphasis)
--   bit 3 (8):  [, ], ! (links / images)
--   bit 4 (16): >, ", <, & (HTML-escape chars)
--   bit 5 (32): ~ (GFM strikethrough)
--   bit 6 (64): ., :, @ (GFM autolink triggers)
inlineClassTable :: Array Int
inlineClassTable =
  [  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  1,  0,  0,  0,  0,  0
  ,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0
  ,  0,  8, 16,  0,  0,  0, 18,  0,  0,  0,  4,  0,  0,  0, 64,  0
  ,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0, 64,  0, 18,  0, 16,  0
  , 64,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0
  ,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  8,  1,  8,  0,  4
  ,  1,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0
  ,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0,  0, 32,  0
  ]

classifyInlineRawTail :: Array Int -> Array Int -> Int -> Int -> Int -> Int
classifyInlineRawTail tbl codes end i mask
  | i < end =
      let
        c = unsafePartial (Array.unsafeIndex codes i)
        m = if (c .&. (-128)) == 0 then mask .|. unsafePartial (Array.unsafeIndex tbl c) else mask
      in
        classifyInlineRawTail tbl codes end (i + 1) m
  | otherwise = mask

-- 4x unrolled branchless ASCII bitmask classifier over [i, end).
classifyInlineRaw4 :: Array Int -> Array Int -> Int -> Int -> Int -> Int -> Int
classifyInlineRaw4 tbl codes limit end i mask
  | i < limit =
      let
        c3 = unsafePartial (Array.unsafeIndex codes (i + 3))
        c2 = unsafePartial (Array.unsafeIndex codes (i + 2))
        c1 = unsafePartial (Array.unsafeIndex codes (i + 1))
        c0 = unsafePartial (Array.unsafeIndex codes i)
      in
        if ((c0 .|. c1 .|. c2 .|. c3) .&. (-128)) == 0 then
          let
            m =
              mask
                .|. unsafePartial (Array.unsafeIndex tbl c0)
                .|. unsafePartial (Array.unsafeIndex tbl c1)
                .|. unsafePartial (Array.unsafeIndex tbl c2)
                .|. unsafePartial (Array.unsafeIndex tbl c3)
          in
            classifyInlineRaw4 tbl codes limit end (i + 4) m
        else
          let
            m0 = if (c0 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c0) else 0
            m1 = if (c1 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c1) else 0
            m2 = if (c2 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c2) else 0
            m3 = if (c3 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c3) else 0
          in
            classifyInlineRaw4 tbl codes limit end (i + 4) (mask .|. m0 .|. m1 .|. m2 .|. m3)
  | otherwise = if i < end then classifyInlineRawTail tbl codes end i mask else mask

classifyInlineLoopTbl :: Array Int -> Boolean -> Boolean -> Array Int -> Int -> Int -> Int -> Int
classifyInlineLoopTbl tbl gfmStrike gfmAuto codes end i mask =
  let
    raw = classifyInlineRaw4 tbl codes (end - 3) end i 0
    m0 = mask .|. (raw .&. 31)
    m1 = if gfmStrike && (raw .&. 32) /= 0 then m0 .|. 4 else m0
  in
    if gfmAuto && (raw .&. 64) /= 0 then m1 .|. 8 else m1

classifyInlineSliceTbl :: Array Int -> Boolean -> Boolean -> Array Int -> Int -> Int -> Int
classifyInlineSliceTbl tbl gfmStrike gfmAuto codes start end =
  classifyInlineLoopTbl tbl gfmStrike gfmAuto codes end start 0

classifyInlineLoop :: Boolean -> Boolean -> Array Int -> Int -> Int -> Int -> Int
classifyInlineLoop = classifyInlineLoopTbl inlineClassTable

classifyInlineSlice :: Boolean -> Boolean -> Array Int -> Int -> Int -> Int
classifyInlineSlice gfmStrike gfmAuto codes start end =
  classifyInlineLoopTbl inlineClassTable gfmStrike gfmAuto codes end start 0

hasInlineSpecial :: Boolean -> Boolean -> Array Int -> Int -> Int -> Boolean
hasInlineSpecial gfmStrike gfmAuto codes len i =
  (classifyInlineLoopTbl inlineClassTable gfmStrike gfmAuto codes len i 0 .&. 15) /= 0

scanStopMaskTail :: Array Int -> Int -> Array Int -> Int -> Int -> Int
scanStopMaskTail tbl stopMask codes end j
  | j < end =
      if unsafePartial (Array.unsafeIndex tbl 127) < 0 then j
      else
        let c = unsafePartial (Array.unsafeIndex codes j)
        in
          if (c .&. (-128)) == 0 then
            if (unsafePartial (Array.unsafeIndex tbl c) .&. stopMask) /= 0 then j
            else scanStopMaskTail tbl stopMask codes end (j + 1)
          else scanStopMaskTail tbl stopMask codes end (j + 1)
  | otherwise = j

scanStopMask4 :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Int
scanStopMask4 tbl stopMask codes limit end j
  | j < limit =
      if unsafePartial (Array.unsafeIndex tbl 127) < 0 then j
      else
        let
          c3 = unsafePartial (Array.unsafeIndex codes (j + 3))
          c2 = unsafePartial (Array.unsafeIndex codes (j + 2))
          c1 = unsafePartial (Array.unsafeIndex codes (j + 1))
          c0 = unsafePartial (Array.unsafeIndex codes j)
        in
          if ((c0 .|. c1 .|. c2 .|. c3) .&. (-128)) == 0 then
            let
              t0 = unsafePartial (Array.unsafeIndex tbl c0)
              t1 = unsafePartial (Array.unsafeIndex tbl c1)
              t2 = unsafePartial (Array.unsafeIndex tbl c2)
              t3 = unsafePartial (Array.unsafeIndex tbl c3)
            in
              if ((t0 .|. t1 .|. t2 .|. t3) .&. stopMask) == 0 then
                scanStopMask4 tbl stopMask codes limit end (j + 4)
              else if (t0 .&. stopMask) /= 0 then j
              else if (t1 .&. stopMask) /= 0 then j + 1
              else if (t2 .&. stopMask) /= 0 then j + 2
              else j + 3
          else if (if (c0 .&. (-128)) == 0 then (unsafePartial (Array.unsafeIndex tbl c0) .&. stopMask) /= 0 else false) then j
          else if (if (c1 .&. (-128)) == 0 then (unsafePartial (Array.unsafeIndex tbl c1) .&. stopMask) /= 0 else false) then j + 1
          else if (if (c2 .&. (-128)) == 0 then (unsafePartial (Array.unsafeIndex tbl c2) .&. stopMask) /= 0 else false) then j + 2
          else if (if (c3 .&. (-128)) == 0 then (unsafePartial (Array.unsafeIndex tbl c3) .&. stopMask) /= 0 else false) then j + 3
          else scanStopMask4 tbl stopMask codes limit end (j + 4)
  | otherwise = if j < end then scanStopMaskTail tbl stopMask codes end j else j

scanSimpleLinearEnd :: Array Int -> Array Int -> Int -> Int -> Int
scanSimpleLinearEnd tbl codes end j =
  scanStopMask4 tbl 1 codes (end - 3) end j

scanLinearPlainEnd :: Array Int -> Array Int -> Int -> Int -> Int
scanLinearPlainEnd tbl codes end j =
  scanStopMask4 tbl 3 codes (end - 3) end j

trimTrailingAsciiSpaces :: Array Int -> Int -> Int -> Int
trimTrailingAsciiSpaces codes lo hi
  | hi <= lo = lo
  | unsafePartial (Array.unsafeIndex codes (hi - 1)) == 32 = trimTrailingAsciiSpaces codes lo (hi - 1)
  | otherwise = hi

skipSpacesAfterNl :: Array Int -> Int -> Int -> Int
skipSpacesAfterNl codes len i
  | i >= len = len
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = skipSpacesAfterNl codes len (i + 1)
  | otherwise = i

countRunLoop :: Array Int -> Int -> Int -> Int -> Int -> Int
countRunLoop codes len start j ch
  | j >= len = j - start
  | unsafePartial (Array.unsafeIndex codes j) == ch = countRunLoop codes len start (j + 1) ch
  | otherwise = j - start

countRunCodes :: Array Int -> Int -> Int -> Int -> Int
countRunCodes codes len i ch = countRunLoop codes len i i ch

findClosingBackticksCodes :: Array Int -> Int -> Int -> Int -> Int
findClosingBackticksCodes codes len j n
  | j >= len = -1
  | unsafePartial (Array.unsafeIndex codes j) == 96 =
      let run = countRunLoop codes len j j 96
      in if run == n then j else findClosingBackticksCodes codes len (j + run) n
  | otherwise = findClosingBackticksCodes codes len (j + 1) n

indexBackticksFromCodes :: Array Int -> Int -> Int -> Map Int Int
indexBackticksFromCodes codes len from = ST.run do
  accRef <- Ref.new (Map.empty :: Map Int Int)
  jRef <- Ref.new from
  ST.while (map (\j -> j < len) (Ref.read jRef)) do
    j <- Ref.read jRef
    if unsafePartial (Array.unsafeIndex codes j) == 96 then do
      let run = countRunLoop codes len j j 96
      acc <- Ref.read accRef
      void (Ref.write (Map.insert run j acc) accRef)
      void (Ref.write (j + run) jRef)
    else
      void (Ref.write (j + 1) jRef)
  Ref.read accRef

findLastGtLoop :: Array Int -> Int -> Int -> Int
findLastGtLoop codes start j
  | j < start = -1
  | unsafePartial (Array.unsafeIndex codes j) == 62 = j
  | otherwise = findLastGtLoop codes start (j - 1)

findLastGtCodes :: Array Int -> Int -> Int -> Int
findLastGtCodes codes start len = findLastGtLoop codes start (len - 1)

isCdataPrefixCodes :: Array Int -> Int -> Int -> Boolean
isCdataPrefixCodes codes len p =
  if p + 8 >= len then false
  else
    unsafePartial (Array.unsafeIndex codes p) == 60
      && unsafePartial (Array.unsafeIndex codes (p + 1)) == 33
      && unsafePartial (Array.unsafeIndex codes (p + 2)) == 91
      && unsafePartial (Array.unsafeIndex codes (p + 3)) == 67
      && unsafePartial (Array.unsafeIndex codes (p + 4)) == 68
      && unsafePartial (Array.unsafeIndex codes (p + 5)) == 65
      && unsafePartial (Array.unsafeIndex codes (p + 6)) == 84
      && unsafePartial (Array.unsafeIndex codes (p + 7)) == 65
      && unsafePartial (Array.unsafeIndex codes (p + 8)) == 91

allSpacesOrNlLoop :: Array Int -> Int -> Int -> Boolean
allSpacesOrNlLoop codes i end
  | i >= end = true
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in if c == 32 || c == 10 then allSpacesOrNlLoop codes (i + 1) end else false

hasNlLoop :: Array Int -> Int -> Int -> Boolean
hasNlLoop codes i hi
  | i >= hi = false
  | unsafePartial (Array.unsafeIndex codes i) == 10 = true
  | otherwise = hasNlLoop codes (i + 1) hi

codeSpanTrimBounds :: Array Int -> Int -> Int -> { lo :: Int, hi :: Int }
codeSpanTrimBounds codes start end =
  let
    slen = end - start
    stripOuter =
      if slen >= 2 then
        let c0 = unsafePartial (Array.unsafeIndex codes start)
        in
          if c0 == 32 || c0 == 10 then
            let c1 = unsafePartial (Array.unsafeIndex codes (end - 1))
            in
              if c1 == 32 || c1 == 10 then not (allSpacesOrNlLoop codes start end)
              else false
          else false
      else false
  in
    if stripOuter then { lo: start + 1, hi: end - 1 }
    else { lo: start, hi: end }

decodeCodeSpan :: Array Int -> Int -> Int -> String
decodeCodeSpan codes start end =
  let
    b = codeSpanTrimBounds codes start end
    lo = b.lo
    hi = b.hi
  in
    if lo >= hi then ""
    else if not (hasNlLoop codes lo hi) then sliceString codes lo hi
    else ST.run do
      buf <- STArray.new
      ST.for lo hi \i -> do
        let c = unsafePartial (Array.unsafeIndex codes i)
        let c' = if c == 10 then 32 else c
        void (STArray.push (intToCodePoint c') buf)
      arr <- STArray.unsafeFreeze buf
      pure (CP.fromCodePointArray arr)

repeatCode :: Int -> Int -> String
repeatCode ch n
  | n <= 0 = ""
  | n == 1 =
      if ch == 42 then "*"
      else if ch == 95 then "_"
      else if ch == 126 then "~"
      else CP.singleton (unsafeCoerce ch)
  | n == 2 =
      if ch == 42 then "**"
      else if ch == 95 then "__"
      else if ch == 126 then "~~"
      else fromCodes [ ch, ch ]
  | otherwise = fromCodes (Array.replicate n ch)

isValidLinkLabelLoop :: Array Int -> Int -> Int -> Boolean -> Boolean
isValidLinkLabelLoop codes i end hasNonWs
  | i >= end = hasNonWs
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if c == 91 || c == 93 then false
        else if c == 92 && i + 1 < end then
          if isAsciiPunct (unsafePartial (Array.unsafeIndex codes (i + 1))) then
            isValidLinkLabelLoop codes (i + 2) end true
          else
            isValidLinkLabelLoop codes (i + 1) end true
        else
          let nonWs = hasNonWs || not (c == 32 || c == 9 || c == 10 || c == 11 || c == 12 || c == 13)
          in isValidLinkLabelLoop codes (i + 1) end nonWs

isValidLinkLabelSlice :: Array Int -> Int -> Int -> Boolean
isValidLinkLabelSlice codes start end =
  if end - start > 999 then false
  else isValidLinkLabelLoop codes start end false

skipLinkWsLoop :: Array Int -> Int -> Int -> Int
skipLinkWsLoop codes len j
  | j >= len = j
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes j)
      in
        if c == 32 || c == 9 || c == 10 || c == 13 then skipLinkWsLoop codes len (j + 1)
        else j

parseInlineLinkParens :: Array Int -> Int -> Int -> Maybe { dest :: String, title :: String, nextPos :: Int }
parseInlineLinkParens codes len pos =
  if codeAtBounded codes len pos /= 40 then Nothing
  else
    let p1 = skipLinkWsLoop codes len (pos + 1)
    in
      if codeAtBounded codes len p1 == 41 then
        Just { dest: "", title: "", nextPos: p1 + 1 }
      else
        case parseLinkDestBounded codes len p1 of
          Nothing -> Nothing
          Just { dest, nextPos: afterDest } ->
            let p2 = skipLinkWsLoop codes len afterDest
            in
              if codeAtBounded codes len p2 == 41 then
                Just { dest, title: "", nextPos: p2 + 1 }
              else if p2 > afterDest then
                case parseLinkTitleBounded codes len p2 of
                  Nothing -> Nothing
                  Just { title, nextPos: afterTitle } ->
                    let p3 = skipLinkWsLoop codes len afterTitle
                    in
                      if codeAtBounded codes len p3 == 41 then
                        Just { dest, title, nextPos: p3 + 1 }
                      else
                        Nothing
              else
                Nothing

resolveBracketLink
  :: RefMap
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Maybe { dest :: String, title :: String, nextPos :: Int }
resolveBracketLink refMap codes len contentStart pos =
  let
    afterClose = pos + 1
    cAfter = codeAtBounded codes len afterClose
    inlineMatch =
      if cAfter == 40 then parseInlineLinkParens codes len afterClose
      else Nothing
  in
    case inlineMatch of
      Just m -> Just m
      Nothing ->
        if Map.isEmpty refMap then Nothing
        else if cAfter == 91 then
          if codeAtBounded codes len (afterClose + 1) == 93 then
            if isValidLinkLabelSlice codes contentStart pos then
              let key = normalizeLabelSlice codes contentStart pos
              in case Map.lookup key refMap of
                Just def -> Just { dest: def.dest, title: def.title, nextPos: afterClose + 2 }
                Nothing -> Nothing
            else Nothing
          else
            case parseLinkLabelSpan codes len afterClose of
              Just { lStart, lEnd, nextPos: afterLabel } ->
                case Map.lookup (normalizeLabelSlice codes lStart lEnd) refMap of
                  Just def -> Just { dest: def.dest, title: def.title, nextPos: afterLabel }
                  Nothing -> Nothing
              Nothing ->
                if isValidLinkLabelSlice codes contentStart pos then
                  let key = normalizeLabelSlice codes contentStart pos
                  in case Map.lookup key refMap of
                    Just def -> Just { dest: def.dest, title: def.title, nextPos: afterClose }
                    Nothing -> Nothing
                else Nothing
        else
          if isValidLinkLabelSlice codes contentStart pos then
            let key = normalizeLabelSlice codes contentStart pos
            in case Map.lookup key refMap of
              Just def -> Just { dest: def.dest, title: def.title, nextPos: afterClose }
              Nothing -> Nothing
          else Nothing

-- Module-local inline state initializers (eliminates cross-crate initLinearState call overhead).
initLinearStateInl :: forall r. STArray r Int -> Int -> ST r Unit
initLinearStateInl stInts sliceEnd = do
  let sentinel = sliceEnd + 1
  void (STArray.push (-1) stInts)
  void (STArray.push (-1) stInts)
  void (STArray.push (-1) stInts)
  void (STArray.push (-1) stInts)
  void (STArray.push 0 stInts)
  void (STArray.push 0 stInts)
  void (STArray.push (-2) stInts)
  void (STArray.push sentinel stInts)
  void (STArray.push sentinel stInts)
  void (STArray.push sentinel stInts)
  void (STArray.push sentinel stInts)
  void (STArray.push sentinel stInts)

initInlineStateInl :: forall r. STArray r Int -> Int -> Int -> ST r Unit
initInlineStateInl stInts sliceStart sliceEnd = do
  initLinearStateInl stInts sliceEnd
  void (STArray.push sliceStart stInts)
  void (STArray.push sliceEnd stInts)
  void (STArray.push 0 stInts)
  void (STArray.push 0 stInts)
  void (STArray.push 0 stInts)
  void (STArray.push 0 stInts)
  void (STArray.push 0 stInts)

-- Module-local inline arena append helpers (intra-module inlining + void variant avoids boxing id).
appendNodeInl :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST r Int
appendNodeInl nodeInts stInts tag a b = do
  id <- unsafePartial (STArrayP.peek stNodeCount stInts)
  unsafePartial (STArrayP.poke stNodeCount (id + 1) stInts)
  t <- unsafePartial (STArrayP.peek stTail stInts)
  void (STArray.push tag nodeInts)
  void (STArray.push a nodeInts)
  void (STArray.push b nodeInts)
  void (STArray.push t nodeInts)
  void (STArray.push (-1) nodeInts)
  if t == -1 then
    unsafePartial (STArrayP.poke stHead id stInts)
  else
    unsafePartial (STArrayP.poke (((t `shl` 2) + t) + inNext) id nodeInts)
  unsafePartial (STArrayP.poke stTail id stInts)
  pure id

appendNodeVoidInl :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST r Unit
appendNodeVoidInl nodeInts stInts tag a b = do
  id <- unsafePartial (STArrayP.peek stNodeCount stInts)
  unsafePartial (STArrayP.poke stNodeCount (id + 1) stInts)
  t <- unsafePartial (STArrayP.peek stTail stInts)
  void (STArray.push tag nodeInts)
  void (STArray.push a nodeInts)
  void (STArray.push b nodeInts)
  void (STArray.push t nodeInts)
  void (STArray.push (-1) nodeInts)
  if t == -1 then
    unsafePartial (STArrayP.poke stHead id stInts)
  else
    unsafePartial (STArrayP.poke (((t `shl` 2) + t) + inNext) id nodeInts)
  unsafePartial (STArrayP.poke stTail id stInts)

-- Module-local HTML-escaped code-point slice emitter so STStringBuilder fusion
-- triggers across renderArenaListTo, emitPlainTextArenaTo, renderSimpleLinearToTbl,
-- and renderLinearWithLtAmp on both purust (__sb) and gopurs (ExecSb_).
emitEscapedCodesInl :: forall r. STArray r String -> Array Int -> Int -> Int -> ST r Unit
emitEscapedCodesInl out codes start end =
  if start >= end then
    pure unit
  else
    let firstSp = findFirstHtmlSpecial4 codes (end - 3) end start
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

-- Zero-roundtrip URI escape emitter directly from code-point slice [start, end) into `out`.
emitEscapedUriCodesInl :: forall r. STArray r String -> Array Int -> Int -> Int -> ST r Unit
emitEscapedUriCodesInl out codes start end =
  if start >= end then
    pure unit
  else if allSafeUriLoop codes end start then
    void (STArray.push (sliceString codes start end) out)
  else
    void (STArray.push (escapeUriSlice codes start end) out)

emitEscapedCpInl :: forall r. STArray r String -> Int -> ST r Unit
emitEscapedCpInl out cp =
  if cp == 38 then void (STArray.push "&amp;" out)
  else if cp == 60 then void (STArray.push "&lt;" out)
  else if cp == 62 then void (STArray.push "&gt;" out)
  else if cp == 34 then void (STArray.push "&quot;" out)
  else void (STArray.push (CP.singleton (unsafeCoerce cp)) out)

-- Direct HTML-escaped plain-text emission for <img alt="..."> straight from the flat integer arena.
emitPlainTextArenaTo
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r String
  -> STArray r String
  -> Int
  -> ST r Unit
emitPlainTextArenaTo codes nodeInts nodeStrs out firstId = do
  curRef <- Ref.new firstId
  ST.while (map (\c -> c /= -1) (Ref.read curRef)) do
    cur <- Ref.read curRef
    let base = (cur `shl` 2) + cur
    tag <- unsafePartial (STArrayP.peek (base + inTag) nodeInts)
    a <- unsafePartial (STArrayP.peek (base + inA) nodeInts)
    b <- unsafePartial (STArrayP.peek (base + inB) nodeInts)
    nxt <- unsafePartial (STArrayP.peek (base + inNext) nodeInts)
    if tag == ntRawSlice || tag == ntCodeSpanSlice || tag == ntAutoUri || tag == ntAutoEmail then
      emitEscapedCodesInl out codes a b
    else if tag == ntFixedCp then
      emitEscapedCpInl out a
    else if tag == ntFixedStr || tag == ntCodeSpanStr then do
      s <- unsafePartial (STArrayP.peek a nodeStrs)
      void (STArray.push (escapeHtml s) out)
    else if tag == ntSoftBreak || tag == ntHardBreak then
      void (STArray.push "\n" out)
    else if tag == ntDelimRun then
      void (STArray.push (repeatCode a b) out)
    else if tag == ntEmph || tag == ntStrong || tag == ntDel || tag == ntLink || tag == ntImage || tag == ntLinkPlain || tag == ntImagePlain then
      emitPlainTextArenaTo codes nodeInts nodeStrs out a
    else
      pure unit
    void (Ref.write nxt curRef)

-- Direct HTML renderer walking the flat integer inline arena into `out` (zero IInline / Rc / IList!).
renderArenaListTo
  :: forall r
   . Boolean
  -> Array Int
  -> STArray r Int
  -> STArray r String
  -> STArray r String
  -> Int
  -> ST r Unit
renderArenaListTo needsEsc codes nodeInts nodeStrs out firstId = do
  curRef <- Ref.new firstId
  ST.while (map (\c -> c /= -1) (Ref.read curRef)) do
    cur <- Ref.read curRef
    let base = (cur `shl` 2) + cur
    tag <- unsafePartial (STArrayP.peek (base + inTag) nodeInts)
    a <- unsafePartial (STArrayP.peek (base + inA) nodeInts)
    b <- unsafePartial (STArrayP.peek (base + inB) nodeInts)
    nxt <- unsafePartial (STArrayP.peek (base + inNext) nodeInts)
    if tag == ntRawSlice then
      if a >= b then pure unit
      else if needsEsc then emitEscapedCodesInl out codes a b
      else void (STArray.push (sliceString codes a b) out)
    else if tag == ntEmph then do
      void (STArray.push "<em>" out)
      renderArenaListTo needsEsc codes nodeInts nodeStrs out a
      void (STArray.push "</em>" out)
    else if tag == ntStrong then do
      void (STArray.push "<strong>" out)
      renderArenaListTo needsEsc codes nodeInts nodeStrs out a
      void (STArray.push "</strong>" out)
    else if tag == ntLinkPlain then do
      let auxBase = (b `shl` 2) + b
      dStart <- unsafePartial (STArrayP.peek (auxBase + inA) nodeInts)
      dEnd <- unsafePartial (STArrayP.peek (auxBase + inB) nodeInts)
      void (STArray.push "<a href=\"" out)
      emitEscapedUriCodesInl out codes dStart dEnd
      void (STArray.push "\">" out)
      renderArenaListTo needsEsc codes nodeInts nodeStrs out a
      void (STArray.push "</a>" out)
    else if tag == ntLink then do
      dest <- unsafePartial (STArrayP.peek b nodeStrs)
      title <- unsafePartial (STArrayP.peek (b + 1) nodeStrs)
      void (STArray.push "<a href=\"" out)
      void (STArray.push (escapeUri dest) out)
      void (STArray.push "\"" out)
      if title /= "" then do
        void (STArray.push " title=\"" out)
        void (STArray.push (escapeHtml title) out)
        void (STArray.push "\"" out)
      else
        pure unit
      void (STArray.push ">" out)
      renderArenaListTo needsEsc codes nodeInts nodeStrs out a
      void (STArray.push "</a>" out)
    else if tag == ntCodeSpanSlice then do
      void (STArray.push "<code>" out)
      if a < b then
        if needsEsc then emitEscapedCodesInl out codes a b
        else void (STArray.push (sliceString codes a b) out)
      else
        pure unit
      void (STArray.push "</code>" out)
    else if tag == ntSoftBreak then
      void (STArray.push "\n" out)
    else if tag == ntFixedCp then
      emitEscapedCpInl out a
    else if tag == ntDelimRun then
      void (STArray.push (repeatCode a b) out)
    else if tag == ntHtmlSlice then
      void (STArray.push (sliceString codes a b) out)
    else if tag == ntHardBreak then
      void (STArray.push "<br />\n" out)
    else if tag == ntDel then do
      void (STArray.push "<del>" out)
      renderArenaListTo needsEsc codes nodeInts nodeStrs out a
      void (STArray.push "</del>" out)
    else if tag == ntImagePlain then do
      let auxBase = (b `shl` 2) + b
      dStart <- unsafePartial (STArrayP.peek (auxBase + inA) nodeInts)
      dEnd <- unsafePartial (STArrayP.peek (auxBase + inB) nodeInts)
      void (STArray.push "<img src=\"" out)
      emitEscapedUriCodesInl out codes dStart dEnd
      void (STArray.push "\" alt=\"" out)
      emitPlainTextArenaTo codes nodeInts nodeStrs out a
      void (STArray.push "\" />" out)
    else if tag == ntImage then do
      dest <- unsafePartial (STArrayP.peek b nodeStrs)
      title <- unsafePartial (STArrayP.peek (b + 1) nodeStrs)
      void (STArray.push "<img src=\"" out)
      void (STArray.push (escapeUri dest) out)
      void (STArray.push "\" alt=\"" out)
      emitPlainTextArenaTo codes nodeInts nodeStrs out a
      void (STArray.push "\"" out)
      if title /= "" then do
        void (STArray.push " title=\"" out)
        void (STArray.push (escapeHtml title) out)
        void (STArray.push "\"" out)
      else
        pure unit
      void (STArray.push " />" out)
    else if tag == ntCodeSpanStr then do
      s <- unsafePartial (STArrayP.peek a nodeStrs)
      void (STArray.push "<code>" out)
      void (STArray.push (if needsEsc then escapeHtml s else s) out)
      void (STArray.push "</code>" out)
    else if tag == ntFixedStr then do
      s <- unsafePartial (STArrayP.peek a nodeStrs)
      void (STArray.push (escapeHtml s) out)
    else if tag == ntAutoUri then do
      void (STArray.push "<a href=\"" out)
      emitEscapedUriCodesInl out codes a b
      void (STArray.push "\">" out)
      emitEscapedCodesInl out codes a b
      void (STArray.push "</a>" out)
    else if tag == ntAutoEmail then do
      void (STArray.push "<a href=\"mailto:" out)
      emitEscapedUriCodesInl out codes a b
      void (STArray.push "\">" out)
      emitEscapedCodesInl out codes a b
      void (STArray.push "</a>" out)
    else
      pure unit
    void (Ref.write nxt curRef)

-- CommonMark Appendix A: process_emphasis over flat integer arena (100% unboxed Int STArrays, O(1) splice!)
processEmphasis
  :: forall r
   . STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> ST r Unit
processEmphasis nodeInts delimInts stInts stackBottom = do
  obInited <- unsafePartial (STArrayP.peek stObInited stInts)
  if obInited == 0 then do
    unsafePartial (STArrayP.poke stObInited 1 stInts)
    ST.for 0 18 \_ ->
      void (STArray.push stackBottom stInts)
  else
    ST.for 0 18 \k ->
      unsafePartial (STArrayP.poke (stObBase + k) stackBottom stInts)
  startCloser <-
    if stackBottom == -1 then unsafePartial (STArrayP.peek stDelimHead stInts)
    else unsafePartial (STArrayP.peek ((stackBottom `shl` 3) + dNext) delimInts)
  closerRef <- Ref.new startCloser
  ST.while (map (\c -> c /= -1) (Ref.read closerRef)) do
    closer <- Ref.read closerRef
    let cBase = closer `shl` 3
    cFlags <- unsafePartial (STArrayP.peek (cBase + dFlags) delimInts)
    if (cFlags .&. 2) == 0 then do
      nxt <- unsafePartial (STArrayP.peek (cBase + dNext) delimInts)
      void (Ref.write nxt closerRef)
    else do
      closerCh <- unsafePartial (STArrayP.peek (cBase + dCh) delimInts)
      closerOrig <- unsafePartial (STArrayP.peek (cBase + dOrig) delimInts)
      closerNum <- unsafePartial (STArrayP.peek (cBase + dNum) delimInts)
      let closerCanOpen = (cFlags .&. 1) /= 0
      let ci = if closerCh == 42 then 0 else if closerCh == 95 then 1 else 2
      let slot = stObBase + ci * 6 + (closerOrig `mod` 3) * 2 + (if closerCanOpen then 1 else 0)
      lowerLimit <- unsafePartial (STArrayP.peek slot stInts)
      prevOfCloser <- unsafePartial (STArrayP.peek (cBase + dPrev) delimInts)
      matchedOpener <- findMatchingOpener delimInts prevOfCloser stackBottom lowerLimit closerCh closerOrig closerCanOpen closerNum
      if matchedOpener == -1 then do
        if closer - 1 > lowerLimit then
          unsafePartial (STArrayP.poke slot (closer - 1) stInts)
        else
          pure unit
        nxt <- unsafePartial (STArrayP.peek (cBase + dNext) delimInts)
        if not closerCanOpen then
          removeDelim delimInts stInts closer
        else
          pure unit
        void (Ref.write nxt closerRef)
      else do
        let oBase = matchedOpener `shl` 3
        opNum <- unsafePartial (STArrayP.peek (oBase + dNum) delimInts)
        let
          useDelims =
            if closerCh == 126 then closerNum
            else if opNum >= 2 && closerNum >= 2 then 2
            else 1
        let newOpNum = opNum - useDelims
        let newClNum = closerNum - useDelims
        unsafePartial (STArrayP.poke (oBase + dNum) newOpNum delimInts)
        unsafePartial (STArrayP.poke (cBase + dNum) newClNum delimInts)
        opNode <- unsafePartial (STArrayP.peek (oBase + dNode) delimInts)
        clNode <- unsafePartial (STArrayP.peek (cBase + dNode) delimInts)
        let
          wrapTag =
            if closerCh == 126 then ntDel
            else if useDelims == 2 then ntStrong
            else ntEmph
        spliceWrapBetween nodeInts stInts opNode clNode wrapTag
        removeDelimsBetween delimInts stInts matchedOpener closer
        if newOpNum > 0 then
          unsafePartial (STArrayP.poke (((opNode `shl` 2) + opNode) + inB) newOpNum nodeInts)
        else do
          unlinkNode nodeInts stInts opNode
          removeDelim delimInts stInts matchedOpener
        if newClNum > 0 then
          unsafePartial (STArrayP.poke (((clNode `shl` 2) + clNode) + inB) newClNum nodeInts)
        else do
          nxt <- unsafePartial (STArrayP.peek (cBase + dNext) delimInts)
          unlinkNode nodeInts stInts clNode
          removeDelim delimInts stInts closer
          void (Ref.write nxt closerRef)
  removeDelimsAbove delimInts stInts stackBottom

matchRawHtmlMemo :: forall r. Array Int -> Int -> STArray r Int -> Int -> ST r Int
matchRawHtmlMemo codes len stInts pos = do
  let c1 = codeAtBounded codes len (pos + 1)
  if c1 == 47 then
    case matchCloseTagBounded codes len pos of
      Just np -> pure np
      Nothing -> pure (-1)
  else if (c1 >= 65 && c1 <= 90) || (c1 >= 97 && c1 <= 122) then do
    noSQ <- unsafePartial (STArrayP.peek stNoSQuote stInts)
    noDQ <- unsafePartial (STArrayP.peek stNoDQuote stInts)
    let r = matchOpenTagFastBounded codes len pos noSQ noDQ
    if r.nextPos >= 0 then pure r.nextPos
    else do
      if r.failKind == 1 && r.failPos < noSQ then
        unsafePartial (STArrayP.poke stNoSQuote r.failPos stInts)
      else
        pure unit
      if r.failKind == 2 && r.failPos < noDQ then
        unsafePartial (STArrayP.poke stNoDQuote r.failPos stInts)
      else
        pure unit
      pure (-1)
  else if c1 == 63 then do
    noPi <- unsafePartial (STArrayP.peek stNoPi stInts)
    if pos + 2 >= noPi then pure (-1)
    else case matchProcessingInstructionBounded codes len pos of
      Just np -> pure np
      Nothing -> do
        unsafePartial (STArrayP.poke stNoPi (pos + 2) stInts)
        pure (-1)
  else if c1 == 33 then do
    let c2 = codeAtBounded codes len (pos + 2)
    if c2 == 45 && codeAtBounded codes len (pos + 3) == 45 then do
      noCmt <- unsafePartial (STArrayP.peek stNoComment stInts)
      if pos + 4 >= noCmt then pure (-1)
      else case matchHtmlCommentBounded codes len pos of
        Just np -> pure np
        Nothing -> do
          unsafePartial (STArrayP.poke stNoComment (pos + 4) stInts)
          pure (-1)
    else if isCdataPrefixCodes codes len pos then do
      noCd <- unsafePartial (STArrayP.peek stNoCdata stInts)
      if pos + 9 >= noCd then pure (-1)
      else case matchCdataBounded codes len pos of
        Just np -> pure np
        Nothing -> do
          unsafePartial (STArrayP.poke stNoCdata (pos + 9) stInts)
          pure (-1)
    else if (c2 >= 65 && c2 <= 90) || (c2 >= 97 && c2 <= 122) then
      case matchDeclarationBounded codes len pos of
        Just np -> pure np
        Nothing -> pure (-1)
    else
      pure (-1)
  else
    pure (-1)

handleCloseBracket
  :: forall r
   . RefMap
  -> Array Int
  -> STArray r Int
  -> STArray r String
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> ST r Int
handleCloseBracket refMap codes nodeInts nodeStrs delimInts bracketInts stInts pos = do
  cnt <- unsafePartial (STArrayP.peek stBracketCount stInts)
  if cnt == 0 then do
    appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
    pure (pos + 1)
  else do
    let top = cnt - 1
    unsafePartial (STArrayP.poke stBracketCount top stInts)
    let bBase = top `shl` 2
    flags <- unsafePartial (STArrayP.peek (bBase + bFlags) bracketInts)
    if (flags .&. 2) == 0 then do
      appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
      pure (pos + 1)
    else do
      sliceEnd <- unsafePartial (STArrayP.peek stSliceEnd stInts)
      let afterClose = pos + 1
      let plainEnd = if codeAtBounded codes sliceEnd afterClose == 40 then scanPlainInlineLinkDestEnd codes sliceEnd (afterClose + 1) else -1
      if plainEnd >= 0 then do
        nodeId <- unsafePartial (STArrayP.peek (bBase + bNode) bracketInts)
        delimId <- unsafePartial (STArrayP.peek (bBase + bDelim) bracketInts)
        let isImage = (flags .&. 1) /= 0
        dt <- unsafePartial (STArrayP.peek stDelimTail stInts)
        if dt /= delimId then
          processEmphasis nodeInts delimInts stInts delimId
        else
          pure unit
        firstChild <- detachChildrenAfter nodeInts stInts nodeId
        auxId <- allocAuxPair nodeInts stInts (afterClose + 1) plainEnd
        let nBase = (nodeId `shl` 2) + nodeId
        unsafePartial (STArrayP.poke (nBase + inTag) (if isImage then ntImagePlain else ntLinkPlain) nodeInts)
        unsafePartial (STArrayP.poke (nBase + inA) firstChild nodeInts)
        unsafePartial (STArrayP.poke (nBase + inB) auxId nodeInts)
        if not isImage then
          deactivateEarlierLinks bracketInts stInts
        else
          pure unit
        pure (plainEnd + 1)
      else do
        contentStart <- unsafePartial (STArrayP.peek (bBase + bStart) bracketInts)
        case resolveBracketLink refMap codes sliceEnd contentStart pos of
          Nothing -> do
            appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
            pure (pos + 1)
          Just { dest, title, nextPos } -> do
            nodeId <- unsafePartial (STArrayP.peek (bBase + bNode) bracketInts)
            delimId <- unsafePartial (STArrayP.peek (bBase + bDelim) bracketInts)
            let isImage = (flags .&. 1) /= 0
            dt <- unsafePartial (STArrayP.peek stDelimTail stInts)
            if dt /= delimId then
              processEmphasis nodeInts delimInts stInts delimId
            else
              pure unit
            firstChild <- detachChildrenAfter nodeInts stInts nodeId
            strIdx <- STArray.length nodeStrs
            void (STArray.push dest nodeStrs)
            void (STArray.push title nodeStrs)
            let nBase = (nodeId `shl` 2) + nodeId
            unsafePartial (STArrayP.poke (nBase + inTag) (if isImage then ntImage else ntLink) nodeInts)
            unsafePartial (STArrayP.poke (nBase + inA) firstChild nodeInts)
            unsafePartial (STArrayP.poke (nBase + inB) strIdx nodeInts)
            if not isImage then
              deactivateEarlierLinks bracketInts stInts
            else
              pure unit
            pure nextPos

handleBacktick
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r String
  -> STArray r Int
  -> STRef r (Map Int Int)
  -> Int
  -> ST r Int
handleBacktick codes nodeInts nodeStrs stInts btLastPosRef pos = do
  len <- unsafePartial (STArrayP.peek stSliceEnd stInts)
  let n = countRunCodes codes len pos 96
  let contentStart = pos + n
  scanned <- unsafePartial (STArrayP.peek stBtScanned stInts)
  closeIdx <-
    if scanned /= 0 then do
      lastMap <- Ref.read btLastPosRef
      case Map.lookup n lastMap of
        Just lastIdx | lastIdx >= contentStart ->
          pure (findClosingBackticksCodes codes len contentStart n)
        _ -> pure (-1)
    else do
      let idx = findClosingBackticksCodes codes len contentStart n
      if idx == -1 then do
        void (Ref.write (indexBackticksFromCodes codes len contentStart) btLastPosRef)
        unsafePartial (STArrayP.poke stBtScanned 1 stInts)
      else
        pure unit
      pure idx
  if closeIdx == -1 then do
    appendNodeVoidInl nodeInts stInts ntRawSlice pos contentStart
    pure contentStart
  else do
    let b = codeSpanTrimBounds codes contentStart closeIdx
    if b.lo >= b.hi then
      appendNodeVoidInl nodeInts stInts ntCodeSpanSlice 0 0
    else if not (hasNlLoop codes b.lo b.hi) then
      appendNodeVoidInl nodeInts stInts ntCodeSpanSlice b.lo b.hi
    else do
      strIdx <- STArray.length nodeStrs
      void (STArray.push (decodeCodeSpan codes contentStart closeIdx) nodeStrs)
      appendNodeVoidInl nodeInts stInts ntCodeSpanStr strIdx 0
    pure (closeIdx + n)

handleDelimRun
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> ST r Int
handleDelimRun codes nodeInts delimInts stInts pos c = do
  sliceStart <- unsafePartial (STArrayP.peek stSliceStart stInts)
  len <- unsafePartial (STArrayP.peek stSliceEnd stInts)
  let runLen = countRunCodes codes len pos c
  let endPos = pos + runLen
  let beforeC = if pos == sliceStart then 10 else unsafePartial (Array.unsafeIndex codes (pos - 1))
  let afterC = if endPos >= len then 10 else unsafePartial (Array.unsafeIndex codes endPos)
  let
    beforeWs =
      if (beforeC .&. (-128)) == 0 then
        beforeC == 32 || beforeC == 9 || beforeC == 10 || beforeC == 13 || beforeC == 12
      else
        isUnicodeWhitespace beforeC
  let
    afterWs =
      if (afterC .&. (-128)) == 0 then
        afterC == 32 || afterC == 9 || afterC == 10 || afterC == 13 || afterC == 12
      else
        isUnicodeWhitespace afterC
  let
    beforePunct =
      if (beforeC .&. (-128)) == 0 then
        isAsciiPunct beforeC
      else
        isUnicodePunct beforeC
  let
    afterPunct =
      if (afterC .&. (-128)) == 0 then
        isAsciiPunct afterC
      else
        isUnicodePunct afterC
  let leftFlanking = not afterWs && (not afterPunct || beforeWs || beforePunct)
  let rightFlanking = not beforeWs && (not beforePunct || afterWs || afterPunct)
  let
    canOpen =
      if c == 95 then leftFlanking && (not rightFlanking || beforePunct)
      else if c == 126 then leftFlanking && runLen <= 2
      else leftFlanking
    canClose =
      if c == 95 then rightFlanking && (not leftFlanking || afterPunct)
      else if c == 126 then rightFlanking && runLen <= 2
      else rightFlanking
  let flags = (if canOpen then 1 else 0) .|. (if canClose then 2 else 0)
  if flags /= 0 then do
    nodeId <- appendNodeInl nodeInts stInts ntDelimRun c runLen
    pushDelim delimInts stInts c runLen flags nodeId
  else
    appendNodeVoidInl nodeInts stInts ntRawSlice pos endPos
  pure endPos

handleLt
  :: forall r
   . Array Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> ST r Int
handleLt codes nodeInts stInts pos = do
  sliceStart <- unsafePartial (STArrayP.peek stSliceStart stInts)
  len <- unsafePartial (STArrayP.peek stSliceEnd stInts)
  lastGt0 <- unsafePartial (STArrayP.peek stLastGt stInts)
  lastGt <-
    if lastGt0 == -2 then do
      let lg = findLastGtCodes codes sliceStart len
      unsafePartial (STArrayP.poke stLastGt lg stInts)
      pure lg
    else pure lastGt0
  if pos >= lastGt then do
    appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
    pure (pos + 1)
  else case parseAutolinkUriSpan codes len pos of
    Just { uStart, uEnd, nextPos } -> do
      appendNodeVoidInl nodeInts stInts ntAutoUri uStart uEnd
      pure nextPos
    Nothing -> case parseAutolinkEmailSpan codes len pos of
      Just { eStart, eEnd, nextPos } -> do
        appendNodeVoidInl nodeInts stInts ntAutoEmail eStart eEnd
        pure nextPos
      Nothing -> do
        htmlEnd <- matchRawHtmlMemo codes len stInts pos
        if htmlEnd >= 0 then do
          appendNodeVoidInl nodeInts stInts ntHtmlSlice pos htmlEnd
          pure htmlEnd
        else do
          appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
          pure (pos + 1)

handleNewline
  :: forall r
   . Array Int
  -> Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> ST r Int
handleNewline codes len nodeInts stInts pos = do
  t <- unsafePartial (STArrayP.peek stTail stInts)
  trimmed <-
    if t == -1 then pure 0
    else do
      let tBase = (t `shl` 2) + t
      tag <- unsafePartial (STArrayP.peek (tBase + inTag) nodeInts)
      if tag == ntRawSlice then do
        lo <- unsafePartial (STArrayP.peek (tBase + inA) nodeInts)
        hi <- unsafePartial (STArrayP.peek (tBase + inB) nodeInts)
        let keep = trimTrailingAsciiSpaces codes lo hi
        if keep == hi then pure 0
        else do
          if keep <= lo then
            unlinkNode nodeInts stInts t
          else
            unsafePartial (STArrayP.poke (tBase + inB) keep nodeInts)
          pure (hi - keep)
      else pure 0
  appendNodeVoidInl nodeInts stInts (if trimmed >= 2 then ntHardBreak else ntSoftBreak) 0 0
  pure (skipSpacesAfterNl codes len (pos + 1))

-- Whole-span inline token scanner loop over flat integer arena (zero Rc<IInline>!).
scanInlinesLoop
  :: forall r
   . Array Int
  -> Boolean
  -> RefMap
  -> Array Int
  -> STArray r Int
  -> STArray r String
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> ST r Unit
scanInlinesLoop tbl gfmStrike refMap codes nodeInts nodeStrs delimInts bracketInts stInts s0 len = do
  btLastPosRef <- Ref.new (Map.empty :: Map Int Int)
  let stopMask = if gfmStrike then 47 else 15
  let limit4 = len - 3
  posRef <- Ref.new s0
  ST.while (map (\p -> p < len) (Ref.read posRef)) do
    pos <- Ref.read posRef
    let c = unsafePartial (Array.unsafeIndex codes pos)
    let
      isPlainChar =
        if (c .&. (-128)) /= 0 then true
        else (unsafePartial (Array.unsafeIndex tbl c) .&. stopMask) == 0
    if isPlainChar then do
      let endPos = scanStopMask4 tbl stopMask codes limit4 len (pos + 1)
      appendNodeVoidInl nodeInts stInts ntRawSlice pos endPos
      void (Ref.write endPos posRef)
    else if c == 42 || c == 95 || (gfmStrike && c == 126) then do
      nextPos <- handleDelimRun codes nodeInts delimInts stInts pos c
      void (Ref.write nextPos posRef)
    else if c == 10 then do
      nextPos <- handleNewline codes len nodeInts stInts pos
      void (Ref.write nextPos posRef)
    else if c == 96 then do
      nextPos <- handleBacktick codes nodeInts nodeStrs stInts btLastPosRef pos
      void (Ref.write nextPos posRef)
    else if c == 91 then do
      nodeId <- appendNodeInl nodeInts stInts ntRawSlice pos (pos + 1)
      dt <- unsafePartial (STArrayP.peek stDelimTail stInts)
      pushBracket bracketInts stInts 2 nodeId dt (pos + 1)
      void (Ref.write (pos + 1) posRef)
    else if c == 93 then do
      nextPos <- handleCloseBracket refMap codes nodeInts nodeStrs delimInts bracketInts stInts pos
      void (Ref.write nextPos posRef)
    else if c == 92 then do
      let nxt = codeAtBounded codes len (pos + 1)
      if nxt == 10 then do
        appendNodeVoidInl nodeInts stInts ntHardBreak 0 0
        void (Ref.write (skipSpacesAfterNl codes len (pos + 2)) posRef)
      else if isAsciiPunct nxt then do
        appendNodeVoidInl nodeInts stInts ntFixedCp nxt 0
        void (Ref.write (pos + 2) posRef)
      else do
        appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
        void (Ref.write (pos + 1) posRef)
    else if c == 33 then do
      if codeAtBounded codes len (pos + 1) == 91 then do
        nodeId <- appendNodeInl nodeInts stInts ntRawSlice pos (pos + 2)
        dt <- unsafePartial (STArrayP.peek stDelimTail stInts)
        pushBracket bracketInts stInts 3 nodeId dt (pos + 2)
        void (Ref.write (pos + 2) posRef)
      else do
        appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
        void (Ref.write (pos + 1) posRef)
    else if c == 60 then do
      nextPos <- handleLt codes nodeInts stInts pos
      void (Ref.write nextPos posRef)
    else if c == 38 then
      case parseEntityAtBounded codes len pos of
        Just ent -> do
          if ent.c2 == 0 then
            appendNodeVoidInl nodeInts stInts ntFixedCp ent.c1 0
          else do
            strIdx <- STArray.length nodeStrs
            void (STArray.push (fromCodes [ ent.c1, ent.c2 ]) nodeStrs)
            appendNodeVoidInl nodeInts stInts ntFixedStr strIdx 0
          void (Ref.write ent.nextIdx posRef)
        Nothing -> do
          appendNodeVoidInl nodeInts stInts ntRawSlice pos (pos + 1)
          void (Ref.write (pos + 1) posRef)
    else do
      let endPos = scanStopMask4 tbl stopMask codes limit4 len (pos + 1)
      appendNodeVoidInl nodeInts stInts ntRawSlice pos endPos
      void (Ref.write endPos posRef)

-- Cross-module unboxed ST worker for mask & 15 == 1 (only \n, \, `, zero STArray.new, zero Array.slice)
renderSimpleLinearToTbl :: forall r. Array Int -> Boolean -> Array Int -> Int -> Int -> STArray r String -> ST r Unit
renderSimpleLinearToTbl tbl needsEsc codes start end out = do
  btScannedRef <- Ref.new false
  btLastPosRef <- Ref.new (Map.empty :: Map Int Int)
  posRef <- Ref.new start
  ST.while (map (\p -> p < end) (Ref.read posRef)) do
    pos <- Ref.read posRef
    let c = unsafePartial (Array.unsafeIndex codes pos)
    if c == 10 then do
      void (STArray.push "\n" out)
      void (Ref.write (skipSpacesAfterNl codes end (pos + 1)) posRef)
    else if c == 92 then do
      let nxt = codeAtBounded codes end (pos + 1)
      if nxt == 10 then do
        void (STArray.push "<br />\n" out)
        void (Ref.write (skipSpacesAfterNl codes end (pos + 2)) posRef)
      else if isAsciiPunct nxt then do
        emitEscapedCpInl out nxt
        void (Ref.write (pos + 2) posRef)
      else do
        void (STArray.push "\\" out)
        void (Ref.write (pos + 1) posRef)
    else if c == 96 then do
      let n = countRunCodes codes end pos 96
      let contentStart = pos + n
      scanned <- Ref.read btScannedRef
      closeIdx <-
        if scanned then do
          lastMap <- Ref.read btLastPosRef
          case Map.lookup n lastMap of
            Just lastIdx | lastIdx >= contentStart ->
              pure (findClosingBackticksCodes codes end contentStart n)
            _ -> pure (-1)
        else do
          let idx = findClosingBackticksCodes codes end contentStart n
          if idx == -1 then do
            void (Ref.write (indexBackticksFromCodes codes end contentStart) btLastPosRef)
            void (Ref.write true btScannedRef)
          else
            pure unit
          pure idx
      if closeIdx == -1 then do
        void (STArray.push (sliceString codes pos contentStart) out)
        void (Ref.write contentStart posRef)
      else do
        let b = codeSpanTrimBounds codes contentStart closeIdx
        let lo = b.lo
        let hi = b.hi
        void (STArray.push "<code>" out)
        if lo < hi then
          if not (hasNlLoop codes lo hi) then
            if needsEsc then emitEscapedCodesInl out codes lo hi
            else void (STArray.push (sliceString codes lo hi) out)
          else
            let rawCs = decodeCodeSpan codes contentStart closeIdx
            in void (STArray.push (if needsEsc then escapeHtml rawCs else rawCs) out)
        else
          pure unit
        void (STArray.push "</code>" out)
        void (Ref.write (closeIdx + n) posRef)
    else do
      let runEnd = scanSimpleLinearEnd tbl codes end (pos + 1)
      let
        stopsAtNl =
          if runEnd < end then unsafePartial (Array.unsafeIndex codes runEnd) == 10
          else false
      if stopsAtNl then do
        let keep = trimTrailingAsciiSpaces codes pos runEnd
        let trimmed = runEnd - keep
        if keep > pos then
          if needsEsc then emitEscapedCodesInl out codes pos keep
          else void (STArray.push (sliceString codes pos keep) out)
        else
          pure unit
        void (STArray.push (if trimmed >= 2 then "<br />\n" else "\n") out)
        void (Ref.write (skipSpacesAfterNl codes end (runEnd + 1)) posRef)
      else do
        if needsEsc then emitEscapedCodesInl out codes pos runEnd
        else void (STArray.push (sliceString codes pos runEnd) out)
        void (Ref.write runEnd posRef)

renderSimpleLinearTo :: forall r. Boolean -> Array Int -> Int -> Int -> STArray r String -> ST r Unit
renderSimpleLinearTo = renderSimpleLinearToTbl inlineClassTable

-- Module-local bounded linear renderer for spans with `<`/`&` (zero Array.slice!).
renderLinearWithLtAmp :: forall r. Array Int -> Array Int -> Int -> Int -> STArray r String -> ST r Unit
renderLinearWithLtAmp tbl codes start end out = do
  stInts <- STArray.new
  initLinearStateInl stInts end
  btLastPosRef <- Ref.new (Map.empty :: Map Int Int)
  posRef <- Ref.new start
  ST.while (map (\p -> p < end) (Ref.read posRef)) do
    pos <- Ref.read posRef
    let c = unsafePartial (Array.unsafeIndex codes pos)
    if c == 10 then do
      void (STArray.push "\n" out)
      void (Ref.write (skipSpacesAfterNl codes end (pos + 1)) posRef)
    else if c == 92 then do
      let nxt = codeAtBounded codes end (pos + 1)
      if nxt == 10 then do
        void (STArray.push "<br />\n" out)
        void (Ref.write (skipSpacesAfterNl codes end (pos + 2)) posRef)
      else if isAsciiPunct nxt then do
        emitEscapedCpInl out nxt
        void (Ref.write (pos + 2) posRef)
      else do
        void (STArray.push "\\" out)
        void (Ref.write (pos + 1) posRef)
    else if c == 96 then do
      let n = countRunCodes codes end pos 96
      let contentStart = pos + n
      scanned <- unsafePartial (STArrayP.peek stBtScanned stInts)
      closeIdx <-
        if scanned /= 0 then do
          lastMap <- Ref.read btLastPosRef
          case Map.lookup n lastMap of
            Just lastIdx | lastIdx >= contentStart ->
              pure (findClosingBackticksCodes codes end contentStart n)
            _ -> pure (-1)
        else do
          let idx = findClosingBackticksCodes codes end contentStart n
          if idx == -1 then do
            void (Ref.write (indexBackticksFromCodes codes end contentStart) btLastPosRef)
            unsafePartial (STArrayP.poke stBtScanned 1 stInts)
          else
            pure unit
          pure idx
      if closeIdx == -1 then do
        void (STArray.push (sliceString codes pos contentStart) out)
        void (Ref.write contentStart posRef)
      else do
        let b = codeSpanTrimBounds codes contentStart closeIdx
        let lo = b.lo
        let hi = b.hi
        void (STArray.push "<code>" out)
        if lo < hi then
          if not (hasNlLoop codes lo hi) then
            emitEscapedCodesInl out codes lo hi
          else
            void (STArray.push (escapeHtml (decodeCodeSpan codes contentStart closeIdx)) out)
        else
          pure unit
        void (STArray.push "</code>" out)
        void (Ref.write (closeIdx + n) posRef)
    else if c == 38 then
      case parseEntityAtBounded codes end pos of
        Just ent -> do
          if ent.c2 == 0 then
            emitEscapedCpInl out ent.c1
          else
            void (STArray.push (escapeHtml (fromCodes [ ent.c1, ent.c2 ])) out)
          void (Ref.write ent.nextIdx posRef)
        Nothing -> do
          void (STArray.push "&amp;" out)
          void (Ref.write (pos + 1) posRef)
    else if c == 60 then do
      lastGt0 <- unsafePartial (STArrayP.peek stLastGt stInts)
      lastGt <-
        if lastGt0 == -2 then do
          let lg = findLastGtCodes codes start end
          unsafePartial (STArrayP.poke stLastGt lg stInts)
          pure lg
        else pure lastGt0
      if pos >= lastGt then do
        void (STArray.push "&lt;" out)
        void (Ref.write (pos + 1) posRef)
      else case parseAutolinkUriSpan codes end pos of
        Just { uStart, uEnd, nextPos } -> do
          void (STArray.push "<a href=\"" out)
          emitEscapedUriCodesInl out codes uStart uEnd
          void (STArray.push "\">" out)
          emitEscapedCodesInl out codes uStart uEnd
          void (STArray.push "</a>" out)
          void (Ref.write nextPos posRef)
        Nothing -> case parseAutolinkEmailSpan codes end pos of
          Just { eStart, eEnd, nextPos } -> do
            void (STArray.push "<a href=\"mailto:" out)
            emitEscapedUriCodesInl out codes eStart eEnd
            void (STArray.push "\">" out)
            emitEscapedCodesInl out codes eStart eEnd
            void (STArray.push "</a>" out)
            void (Ref.write nextPos posRef)
          Nothing -> do
            htmlEnd <- matchRawHtmlMemo codes end stInts pos
            if htmlEnd >= 0 then do
              void (STArray.push (sliceString codes pos htmlEnd) out)
              void (Ref.write htmlEnd posRef)
            else do
              void (STArray.push "&lt;" out)
              void (Ref.write (pos + 1) posRef)
    else do
      let runEnd = scanLinearPlainEnd tbl codes end (pos + 1)
      let
        stopsAtNl =
          if runEnd < end then unsafePartial (Array.unsafeIndex codes runEnd) == 10
          else false
      if stopsAtNl then do
        let keep = trimTrailingAsciiSpaces codes pos runEnd
        let trimmed = runEnd - keep
        if keep > pos then
          emitEscapedCodesInl out codes pos keep
        else
          pure unit
        void (STArray.push (if trimmed >= 2 then "<br />\n" else "\n") out)
        void (Ref.write (skipSpacesAfterNl codes end (runEnd + 1)) posRef)
      else do
        emitEscapedCodesInl out codes pos runEnd
        void (Ref.write runEnd posRef)

renderInlinesToString :: Array Inline -> String
renderInlinesToString inlines = ST.run do
  out <- STArray.new
  renderInlinesTo out inlines
  arr <- STArray.unsafeFreeze out
  pure (String.joinWith "" arr)

-- Top-level 4-line ST.run wrapper for `<`/`&` linear spans:
-- - On purust: `__into` fuses `out` directly into caller's `&mut String` (zero String::with_capacity(256)).
-- - On gopurs: keeps `out` strictly intra-module so `ExecSb` (`*strings.Builder`) fires in both modules.
renderLinearLtAmpToHtml :: Array Int -> Array Int -> Int -> Int -> String
renderLinearLtAmpToHtml tbl codes start end = ST.run do
  out <- STArray.new
  renderLinearWithLtAmp tbl codes start end out
  arr <- STArray.unsafeFreeze out
  pure (String.joinWith "" arr)

-- Direct ST.run for complex inline spans (`*`, `_`, `[`, `]`, `!`, `~`):
-- Keeps nodeInts/delimInts/bracketInts/stInts local to ST.run so purust uses TlsScratchVec<i32>
-- AND `out` uses `&mut String` (`renderArenaListTo__sb`), while gopurs keeps full `ExecSb`.
renderComplexInlineToHtml
  :: Array Int
  -> Boolean
  -> RefMap
  -> Array Int
  -> Int
  -> Int
  -> Boolean
  -> String
renderComplexInlineToHtml tbl gfmStrike refMap codes start end needsEsc = ST.run do
  out <- STArray.new
  nodeInts <- STArray.new
  nodeStrs <- STArray.new
  delimInts <- STArray.new
  bracketInts <- STArray.new
  stInts <- STArray.new
  initInlineStateInl stInts start end
  scanInlinesLoop tbl gfmStrike refMap codes nodeInts nodeStrs delimInts bracketInts stInts start end
  dh <- unsafePartial (STArrayP.peek stDelimHead stInts)
  if dh /= -1 then
    processEmphasis nodeInts delimInts stInts (-1)
  else
    pure unit
  first <- unsafePartial (STArrayP.peek stHead stInts)
  renderArenaListTo needsEsc codes nodeInts nodeStrs out first
  arr <- STArray.unsafeFreeze out
  pure (String.joinWith "" arr)

renderInlinesToHtmlTbl
  :: Array Int
  -> Boolean
  -> Boolean
  -> RefMap
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> String
renderInlinesToHtmlTbl tbl gfmStrike gfmAuto refMap codes start end mask =
  if gfmAuto && (mask .&. 12) /= 0 then
    renderInlinesToString (parseInlinesSliceFlags tbl gfmStrike true refMap codes start end)
  else if (mask .&. 12) == 0 then
    renderLinearLtAmpToHtml tbl codes start end
  else
    renderComplexInlineToHtml tbl gfmStrike refMap codes start end ((mask .&. 16) /= 0)

renderInlinesToHtml :: Options -> RefMap -> Array Int -> Int -> Int -> Int -> String
renderInlinesToHtml opts = renderInlinesToHtmlTbl inlineClassTable opts.gfmStrikethrough opts.gfmAutolinks

-- AST materialization from flat integer inline arena (used by `parseInlines` and GFM autolinks).
pushMergedI :: forall r. STArray r IInline -> IInline -> ST r Unit
pushMergedI out val = case val of
  IRawSlice lo hi ->
    if lo >= hi then pure unit
    else do
      len <- STArray.length out
      if len > 0 then do
        last <- unsafePartial (STArrayP.peek (len - 1) out)
        case last of
          IRawSlice lo0 hi0 | hi0 == lo ->
            unsafePartial (STArrayP.poke (len - 1) (IRawSlice lo0 hi) out)
          _ -> void (STArray.push val out)
      else
        void (STArray.push val out)
  IRawText "" -> pure unit
  IRawText s -> do
    len <- STArray.length out
    if len > 0 then do
      last <- unsafePartial (STArrayP.peek (len - 1) out)
      case last of
        IRawText prev -> unsafePartial (STArrayP.poke (len - 1) (IRawText (prev <> s)) out)
        _ -> void (STArray.push val out)
    else
      void (STArray.push val out)
  IFixedText "" -> pure unit
  IFixedText s -> do
    len <- STArray.length out
    if len > 0 then do
      last <- unsafePartial (STArrayP.peek (len - 1) out)
      case last of
        IFixedText prev -> unsafePartial (STArrayP.poke (len - 1) (IFixedText (prev <> s)) out)
        _ -> void (STArray.push val out)
    else
      void (STArray.push val out)
  _ -> void (STArray.push val out)

materializeArenaToIInlines :: Array Int -> Array Int -> Array String -> Boolean -> Int -> Array IInline
materializeArenaToIInlines codes ni ns resolveRaw firstId =
  if firstId == -1 then []
  else ST.run do
    out <- STArray.new
    curRef <- Ref.new firstId
    ST.while (map (\c -> c /= -1) (Ref.read curRef)) do
      cur <- Ref.read curRef
      let base = (cur `shl` 2) + cur
      let tag = unsafePartial (Array.unsafeIndex ni (base + inTag))
      let a = unsafePartial (Array.unsafeIndex ni (base + inA))
      let b = unsafePartial (Array.unsafeIndex ni (base + inB))
      let nxt = unsafePartial (Array.unsafeIndex ni (base + inNext))
      if tag == ntRawSlice then
        if a < b then
          if resolveRaw then pushMergedI out (IRawText (sliceString codes a b))
          else pushMergedI out (IRawSlice a b)
        else pure unit
      else if tag == ntFixedCp then
        pushMergedI out (IFixedText (CP.singleton (unsafeCoerce a)))
      else if tag == ntFixedStr then
        pushMergedI out (IFixedText (unsafePartial (Array.unsafeIndex ns a)))
      else if tag == ntSoftBreak then
        void (STArray.push ISoftBreak out)
      else if tag == ntHardBreak then
        void (STArray.push IHardBreak out)
      else if tag == ntCodeSpanSlice then
        if resolveRaw then void (STArray.push (ICodeSpan (sliceString codes a b)) out)
        else void (STArray.push (ICodeSpanSlice a b) out)
      else if tag == ntCodeSpanStr then
        void (STArray.push (ICodeSpan (unsafePartial (Array.unsafeIndex ns a))) out)
      else if tag == ntHtmlSlice then
        void (STArray.push (IHtmlInline (sliceString codes a b)) out)
      else if tag == ntDelimRun then
        pushMergedI out (IRawText (repeatCode a b))
      else if tag == ntEmph then
        void (STArray.push (IEmph (materializeArenaToIInlines codes ni ns resolveRaw a)) out)
      else if tag == ntStrong then
        void (STArray.push (IStrong (materializeArenaToIInlines codes ni ns resolveRaw a)) out)
      else if tag == ntDel then
        void (STArray.push (IDel (materializeArenaToIInlines codes ni ns resolveRaw a)) out)
      else if tag == ntLinkPlain then do
        let auxBase = (b `shl` 2) + b
        let dStart = unsafePartial (Array.unsafeIndex ni (auxBase + inA))
        let dEnd = unsafePartial (Array.unsafeIndex ni (auxBase + inB))
        let dest = sliceString codes dStart dEnd
        let children = materializeArenaToIInlines codes ni ns false a
        void (STArray.push (ILink { dest, title: "", children }) out)
      else if tag == ntImagePlain then do
        let auxBase = (b `shl` 2) + b
        let dStart = unsafePartial (Array.unsafeIndex ni (auxBase + inA))
        let dEnd = unsafePartial (Array.unsafeIndex ni (auxBase + inB))
        let dest = sliceString codes dStart dEnd
        let children = materializeArenaToIInlines codes ni ns resolveRaw a
        void (STArray.push (IImage { dest, title: "", children }) out)
      else if tag == ntLink then do
        let dest = unsafePartial (Array.unsafeIndex ns b)
        let title = unsafePartial (Array.unsafeIndex ns (b + 1))
        let children = materializeArenaToIInlines codes ni ns false a
        void (STArray.push (ILink { dest, title, children }) out)
      else if tag == ntImage then do
        let dest = unsafePartial (Array.unsafeIndex ns b)
        let title = unsafePartial (Array.unsafeIndex ns (b + 1))
        let children = materializeArenaToIInlines codes ni ns resolveRaw a
        void (STArray.push (IImage { dest, title, children }) out)
      else if tag == ntAutoUri then do
        let uri = sliceString codes a b
        void (STArray.push (ILink { dest: uri, title: "", children: [ IRawText uri ] }) out)
      else if tag == ntAutoEmail then do
        let email = sliceString codes a b
        void (STArray.push (ILink { dest: "mailto:" <> email, title: "", children: [ IRawText email ] }) out)
      else
        pure unit
      void (Ref.write nxt curRef)
    STArray.unsafeFreeze out

-- AST API: shared code-point slice inline parser (zero Array.slice!)
parseInlinesSliceFlags :: Array Int -> Boolean -> Boolean -> RefMap -> Array Int -> Int -> Int -> Array Inline
parseInlinesSliceFlags tbl gfmStrike gfmAuto refMap codes start end =
  let
    arena = ST.run do
      nodeInts <- STArray.new
      nodeStrs <- STArray.new
      delimInts <- STArray.new
      bracketInts <- STArray.new
      stInts <- STArray.new
      initInlineStateInl stInts start end
      scanInlinesLoop tbl gfmStrike refMap codes nodeInts nodeStrs delimInts bracketInts stInts start end
      dh <- unsafePartial (STArrayP.peek stDelimHead stInts)
      if dh /= -1 then
        processEmphasis nodeInts delimInts stInts (-1)
      else
        pure unit
      hd <- unsafePartial (STArrayP.peek stHead stInts)
      ni <- STArray.unsafeFreeze nodeInts
      ns <- STArray.unsafeFreeze nodeStrs
      pure { hd, ni, ns }
    rawIInlines = materializeArenaToIInlines codes arena.ni arena.ns gfmAuto arena.hd
  in
    if gfmAuto then autolinkIInlines codes true rawIInlines
    else flattenIInlines codes rawIInlines

parseInlinesSlice :: Options -> RefMap -> Array Int -> Int -> Int -> Array Inline
parseInlinesSlice opts refMap codes start end
  | start >= end = []
  | (classifyInlineLoop opts.gfmStrikethrough opts.gfmAutolinks codes end start 0 .&. 15) == 0 =
      [ Text (sliceString codes start end) ]
  | otherwise =
      parseInlinesSliceFlags inlineClassTable opts.gfmStrikethrough opts.gfmAutolinks refMap codes start end

parseInlines :: Options -> RefMap -> String -> Array Inline
parseInlines opts refMap input
  | input == "" = []
  | otherwise =
      let
        codes = toCodes input
        len = Array.length codes
      in
        if (classifyInlineLoop opts.gfmStrikethrough opts.gfmAutolinks codes len 0 0 .&. 15) == 0 then
          [ Text input ]
        else
          parseInlinesSliceFlags inlineClassTable opts.gfmStrikethrough opts.gfmAutolinks refMap codes 0 len
