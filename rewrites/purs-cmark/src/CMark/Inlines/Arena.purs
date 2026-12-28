module CMark.Inlines.Arena
  ( IInline(..)
  , inTag
  , inA
  , inB
  , inPrev
  , inNext
  , ntRawSlice
  , ntFixedCp
  , ntFixedStr
  , ntSoftBreak
  , ntHardBreak
  , ntCodeSpanSlice
  , ntCodeSpanStr
  , ntHtmlSlice
  , ntDelimRun
  , ntEmph
  , ntStrong
  , ntDel
  , ntLink
  , ntImage
  , ntAutoUri
  , ntAutoEmail
  , ntLinkPlain
  , ntImagePlain
  , stHead
  , stTail
  , stDelimHead
  , stDelimTail
  , stBracketCount
  , stBtScanned
  , stLastGt
  , stNoComment
  , stNoPi
  , stNoCdata
  , stNoSQuote
  , stNoDQuote
  , stSliceStart
  , stSliceEnd
  , stNodeCount
  , stDelimCount
  , stBracketCap
  , stStrCount
  , stObInited
  , stObBase
  , dCh
  , dNum
  , dOrig
  , dFlags
  , dNode
  , dPrev
  , dNext
  , bFlags
  , bNode
  , bDelim
  , bStart
  , initLinearState
  , initInlineState
  , appendNode
  , appendNodeVoid
  , allocAuxPair
  , unlinkNode
  , spliceWrapBetween
  , detachChildrenAfter
  , pushDelim
  , removeDelim
  , removeDelimsBetweenLoop
  , removeDelimsBetween
  , findMatchingOpener
  , removeDelimsAbove
  , pushBracket
  , deactivateEarlierLinksLoop
  , deactivateEarlierLinks
  ) where

import Prelude

import Control.Monad.ST (ST)
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Int.Bits (complement, shl, (.&.))
import Partial.Unsafe (unsafePartial)

-- Internal inline AST retained for GFM extended autolinks and AST API materialization.
data IInline
  = IRawSlice Int Int
  | IRawText String
  | IFixedText String
  | ISoftBreak
  | IHardBreak
  | ICodeSpanSlice Int Int
  | ICodeSpan String
  | IHtmlInline String
  | IEmph (Array IInline)
  | IStrong (Array IInline)
  | IDel (Array IInline)
  | ILink { dest :: String, title :: String, children :: Array IInline }
  | IImage { dest :: String, title :: String, children :: Array IInline }

-- Flat integer inline node layout in `nodeInts` (stride 5: base = (id << 2) + id):
--   +0 inTag, +1 inA, +2 inB, +3 inPrev, +4 inNext
inTag :: Int
inTag = 0

inA :: Int
inA = 1

inB :: Int
inB = 2

inPrev :: Int
inPrev = 3

inNext :: Int
inNext = 4

-- Node tags
ntRawSlice :: Int
ntRawSlice = 0

ntFixedCp :: Int
ntFixedCp = 1

ntFixedStr :: Int
ntFixedStr = 2

ntSoftBreak :: Int
ntSoftBreak = 3

ntHardBreak :: Int
ntHardBreak = 4

ntCodeSpanSlice :: Int
ntCodeSpanSlice = 5

ntCodeSpanStr :: Int
ntCodeSpanStr = 6

ntHtmlSlice :: Int
ntHtmlSlice = 7

ntDelimRun :: Int
ntDelimRun = 8

ntEmph :: Int
ntEmph = 9

ntStrong :: Int
ntStrong = 10

ntDel :: Int
ntDel = 11

ntLink :: Int
ntLink = 12

ntImage :: Int
ntImage = 13

ntAutoUri :: Int
ntAutoUri = 14

ntAutoEmail :: Int
ntAutoEmail = 15

ntLinkPlain :: Int
ntLinkPlain = 16

ntImagePlain :: Int
ntImagePlain = 17

-- Scalar slots in stInts
stHead :: Int
stHead = 0

stTail :: Int
stTail = 1

stDelimHead :: Int
stDelimHead = 2

stDelimTail :: Int
stDelimTail = 3

stBracketCount :: Int
stBracketCount = 4

stBtScanned :: Int
stBtScanned = 5

stLastGt :: Int
stLastGt = 6

stNoComment :: Int
stNoComment = 7

stNoPi :: Int
stNoPi = 8

stNoCdata :: Int
stNoCdata = 9

stNoSQuote :: Int
stNoSQuote = 10

stNoDQuote :: Int
stNoDQuote = 11

stSliceStart :: Int
stSliceStart = 12

stSliceEnd :: Int
stSliceEnd = 13

stNodeCount :: Int
stNodeCount = 14

stDelimCount :: Int
stDelimCount = 15

stBracketCap :: Int
stBracketCap = 16

stStrCount :: Int
stStrCount = 17

stObInited :: Int
stObInited = 18

stObBase :: Int
stObBase = 19

-- Delimiter slots in delimInts (stride 8 = shl 3)
dCh :: Int
dCh = 0

dNum :: Int
dNum = 1

dOrig :: Int
dOrig = 2

dFlags :: Int
dFlags = 3

dNode :: Int
dNode = 4

dPrev :: Int
dPrev = 5

dNext :: Int
dNext = 6

-- Bracket slots in bracketInts (stride 4 = shl 2)
bFlags :: Int
bFlags = 0

bNode :: Int
bNode = 1

bDelim :: Int
bDelim = 2

bStart :: Int
bStart = 3

-- Minimal 12-slot state for linear lt/amp spans.
initLinearState :: forall r. STArray r Int -> Int -> ST r Unit
initLinearState stInts sliceEnd = do
  let sentinel = sliceEnd + 1
  void (STArray.push (-1) stInts) -- 0 head
  void (STArray.push (-1) stInts) -- 1 tail
  void (STArray.push (-1) stInts) -- 2 delimHead
  void (STArray.push (-1) stInts) -- 3 delimTail
  void (STArray.push 0 stInts) -- 4 bracketCount
  void (STArray.push 0 stInts) -- 5 btScanned
  void (STArray.push (-2) stInts) -- 6 lastGt
  void (STArray.push sentinel stInts) -- 7 noComment
  void (STArray.push sentinel stInts) -- 8 noPi
  void (STArray.push sentinel stInts) -- 9 noCdata
  void (STArray.push sentinel stInts) -- 10 noSQuote
  void (STArray.push sentinel stInts) -- 11 noDQuote

-- 19-slot state for complex inline spans; the 18 openersBottom slots (19..36) are
-- allocated lazily inside `processEmphasis` only when emphasis delimiters exist.
initInlineState :: forall r. STArray r Int -> Int -> Int -> ST r Unit
initInlineState stInts sliceStart sliceEnd = do
  initLinearState stInts sliceEnd
  void (STArray.push sliceStart stInts) -- 12 sliceStart
  void (STArray.push sliceEnd stInts) -- 13 sliceEnd
  void (STArray.push 0 stInts) -- 14 nodeCount
  void (STArray.push 0 stInts) -- 15 delimCount
  void (STArray.push 0 stInts) -- 16 bracketCap
  void (STArray.push 0 stInts) -- 17 strCount
  void (STArray.push 0 stInts) -- 18 obInited

appendNode :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST r Int
appendNode nodeInts stInts tag a b = do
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

appendNodeVoid :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST r Unit
appendNodeVoid nodeInts stInts tag a b = do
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

allocAuxPair :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST r Int
allocAuxPair nodeInts stInts a b = do
  id <- unsafePartial (STArrayP.peek stNodeCount stInts)
  unsafePartial (STArrayP.poke stNodeCount (id + 1) stInts)
  void (STArray.push (-1) nodeInts)
  void (STArray.push a nodeInts)
  void (STArray.push b nodeInts)
  void (STArray.push (-1) nodeInts)
  void (STArray.push (-1) nodeInts)
  pure id

unlinkNode :: forall r. STArray r Int -> STArray r Int -> Int -> ST r Unit
unlinkNode nodeInts stInts id = do
  let base = (id `shl` 2) + id
  p <- unsafePartial (STArrayP.peek (base + inPrev) nodeInts)
  n <- unsafePartial (STArrayP.peek (base + inNext) nodeInts)
  if p == -1 then
    unsafePartial (STArrayP.poke stHead n stInts)
  else
    unsafePartial (STArrayP.poke (((p `shl` 2) + p) + inNext) n nodeInts)
  if n == -1 then
    unsafePartial (STArrayP.poke stTail p stInts)
  else
    unsafePartial (STArrayP.poke (((n `shl` 2) + n) + inPrev) p nodeInts)
  unsafePartial (STArrayP.poke (base + inPrev) (-1) nodeInts)
  unsafePartial (STArrayP.poke (base + inNext) (-1) nodeInts)

-- O(1) child splice between opNode and clNode: detaches [next(opNode)..prev(clNode)]
-- as a child chain under a newly allocated wrapper node (Emph/Strong/Del) linked
-- directly between opNode and clNode. Zero allocation beyond 5 ints in nodeInts!
spliceWrapBetween :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST r Unit
spliceWrapBetween nodeInts stInts opNode clNode wrapTag = do
  let opBase = (opNode `shl` 2) + opNode
  let clBase = (clNode `shl` 2) + clNode
  firstChild <- unsafePartial (STArrayP.peek (opBase + inNext) nodeInts)
  actualFirst <-
    if firstChild == clNode then
      pure (-1)
    else do
      lastChild <- unsafePartial (STArrayP.peek (clBase + inPrev) nodeInts)
      unsafePartial (STArrayP.poke (((firstChild `shl` 2) + firstChild) + inPrev) (-1) nodeInts)
      unsafePartial (STArrayP.poke (((lastChild `shl` 2) + lastChild) + inNext) (-1) nodeInts)
      pure firstChild
  wId <- unsafePartial (STArrayP.peek stNodeCount stInts)
  unsafePartial (STArrayP.poke stNodeCount (wId + 1) stInts)
  void (STArray.push wrapTag nodeInts)
  void (STArray.push actualFirst nodeInts)
  void (STArray.push 0 nodeInts)
  void (STArray.push opNode nodeInts)
  void (STArray.push clNode nodeInts)
  unsafePartial (STArrayP.poke (opBase + inNext) wId nodeInts)
  unsafePartial (STArrayP.poke (clBase + inPrev) wId nodeInts)

-- O(1) detach of all sibling nodes strictly after `nodeId` up to `stTail`
-- (used when closing a `[...]` link or `![...]` image). Returns `firstChild` (or -1).
detachChildrenAfter :: forall r. STArray r Int -> STArray r Int -> Int -> ST r Int
detachChildrenAfter nodeInts stInts nodeId = do
  let nBase = (nodeId `shl` 2) + nodeId
  firstChild <- unsafePartial (STArrayP.peek (nBase + inNext) nodeInts)
  if firstChild /= -1 then do
    unsafePartial (STArrayP.poke (((firstChild `shl` 2) + firstChild) + inPrev) (-1) nodeInts)
    unsafePartial (STArrayP.poke (nBase + inNext) (-1) nodeInts)
    unsafePartial (STArrayP.poke stTail nodeId stInts)
    pure firstChild
  else
    pure (-1)

pushDelim :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST r Unit
pushDelim delimInts stInts ch count flags nodeId = do
  t <- unsafePartial (STArrayP.peek stDelimTail stInts)
  id <- unsafePartial (STArrayP.peek stDelimCount stInts)
  unsafePartial (STArrayP.poke stDelimCount (id + 1) stInts)
  void (STArray.push ch delimInts)
  void (STArray.push count delimInts)
  void (STArray.push count delimInts)
  void (STArray.push flags delimInts)
  void (STArray.push nodeId delimInts)
  void (STArray.push t delimInts)
  void (STArray.push (-1) delimInts)
  void (STArray.push 0 delimInts)
  if t == -1 then
    unsafePartial (STArrayP.poke stDelimHead id stInts)
  else
    unsafePartial (STArrayP.poke ((t `shl` 3) + dNext) id delimInts)
  unsafePartial (STArrayP.poke stDelimTail id stInts)

removeDelim :: forall r. STArray r Int -> STArray r Int -> Int -> ST r Unit
removeDelim delimInts stInts id = do
  let base = id `shl` 3
  p <- unsafePartial (STArrayP.peek (base + dPrev) delimInts)
  n <- unsafePartial (STArrayP.peek (base + dNext) delimInts)
  if p == -1 then
    unsafePartial (STArrayP.poke stDelimHead n stInts)
  else
    unsafePartial (STArrayP.poke ((p `shl` 3) + dNext) n delimInts)
  if n == -1 then
    unsafePartial (STArrayP.poke stDelimTail p stInts)
  else
    unsafePartial (STArrayP.poke ((n `shl` 3) + dPrev) p delimInts)
  unsafePartial (STArrayP.poke (base + dPrev) (-1) delimInts)
  unsafePartial (STArrayP.poke (base + dNext) (-1) delimInts)

removeDelimsBetweenLoop :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST r Unit
removeDelimsBetweenLoop delimInts stInts cur closerId =
  if cur == -1 || cur == closerId then
    pure unit
  else do
    nxt <- unsafePartial (STArrayP.peek ((cur `shl` 3) + dNext) delimInts)
    removeDelim delimInts stInts cur
    removeDelimsBetweenLoop delimInts stInts nxt closerId

removeDelimsBetween :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST r Unit
removeDelimsBetween delimInts stInts openerId closerId = do
  first <- unsafePartial (STArrayP.peek ((openerId `shl` 3) + dNext) delimInts)
  removeDelimsBetweenLoop delimInts stInts first closerId

removeDelimsAbove :: forall r. STArray r Int -> STArray r Int -> Int -> ST r Unit
removeDelimsAbove delimInts stInts stackBottom = do
  t <- unsafePartial (STArrayP.peek stDelimTail stInts)
  if t /= -1 && t /= stackBottom then do
    removeDelim delimInts stInts t
    removeDelimsAbove delimInts stInts stackBottom
  else
    pure unit

findMatchingOpener
  :: forall r
   . STArray r Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Boolean
  -> Int
  -> ST r Int
findMatchingOpener delimInts op stackBottom lowerLimit closerCh closerOrig closerCanOpen closerNum =
  if op <= stackBottom || op <= lowerLimit then
    pure (-1)
  else do
    let base = op `shl` 3
    opCh <- unsafePartial (STArrayP.peek (base + dCh) delimInts)
    opFlags <- unsafePartial (STArrayP.peek (base + dFlags) delimInts)
    let opCanOpen = (opFlags .&. 1) /= 0
    if opCh == closerCh && opCanOpen then do
      let opCanClose = (opFlags .&. 2) /= 0
      opOrig <- unsafePartial (STArrayP.peek (base + dOrig) delimInts)
      opNum <- unsafePartial (STArrayP.peek (base + dNum) delimInts)
      let
        matches =
          if closerCh == 126 then
            opNum == closerNum
          else
            let
              oddMatch =
                (closerCanOpen || opCanClose)
                  && (closerOrig `mod` 3 /= 0)
                  && ((opOrig + closerOrig) `mod` 3 == 0)
            in
              not oddMatch
      if matches then
        pure op
      else do
        prev <- unsafePartial (STArrayP.peek (base + dPrev) delimInts)
        findMatchingOpener delimInts prev stackBottom lowerLimit closerCh closerOrig closerCanOpen closerNum
    else do
      prev <- unsafePartial (STArrayP.peek (base + dPrev) delimInts)
      findMatchingOpener delimInts prev stackBottom lowerLimit closerCh closerOrig closerCanOpen closerNum

pushBracket :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST r Unit
pushBracket bracketInts stInts flags nodeId delimId contentStart = do
  cnt <- unsafePartial (STArrayP.peek stBracketCount stInts)
  cap <- unsafePartial (STArrayP.peek stBracketCap stInts)
  if cnt < cap then do
    let base = cnt `shl` 2
    unsafePartial (STArrayP.poke base flags bracketInts)
    unsafePartial (STArrayP.poke (base + 1) nodeId bracketInts)
    unsafePartial (STArrayP.poke (base + 2) delimId bracketInts)
    unsafePartial (STArrayP.poke (base + 3) contentStart bracketInts)
  else do
    void (STArray.push flags bracketInts)
    void (STArray.push nodeId bracketInts)
    void (STArray.push delimId bracketInts)
    void (STArray.push contentStart bracketInts)
    unsafePartial (STArrayP.poke stBracketCap (cap + 1) stInts)
  unsafePartial (STArrayP.poke stBracketCount (cnt + 1) stInts)

deactivateEarlierLinksLoop :: forall r. STArray r Int -> Int -> ST r Unit
deactivateEarlierLinksLoop bracketInts k =
  if k < 0 then
    pure unit
  else do
    let base = k `shl` 2
    flags <- unsafePartial (STArrayP.peek base bracketInts)
    if (flags .&. 1) == 0 then
      if (flags .&. 2) == 0 then
        pure unit
      else do
        unsafePartial (STArrayP.poke base (flags .&. complement 2) bracketInts)
        deactivateEarlierLinksLoop bracketInts (k - 1)
    else
      deactivateEarlierLinksLoop bracketInts (k - 1)

deactivateEarlierLinks :: forall r. STArray r Int -> STArray r Int -> ST r Unit
deactivateEarlierLinks bracketInts stInts = do
  cnt <- unsafePartial (STArrayP.peek stBracketCount stInts)
  deactivateEarlierLinksLoop bracketInts (cnt - 1)
