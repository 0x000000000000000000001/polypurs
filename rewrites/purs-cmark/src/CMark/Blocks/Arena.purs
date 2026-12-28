module CMark.Blocks.Arena
  ( sParent
  , sFirstChild
  , sLastChild
  , sPrev
  , sNext
  , sMeta
  , sLineHead
  , sLineTail
  , sTag
  , sAux0
  , sAux1
  , sAux2
  , sAux3
  , tDocument
  , tBlockQuote
  , tList
  , tListItem
  , tThematicBreak
  , tHeading
  , tIndentedCode
  , tFencedCode
  , tCodeFinal
  , tHtmlBlock
  , tHtmlFinal
  , tParagraph
  , tParagraphFinal
  , tTable
  , stTip
  , stOldTip
  , stLastMatched
  , stCurLine
  , stAllClosed
  , stAllMatched
  , stCurLen
  , stCurOff
  , stCurCol
  , stCurNns
  , stCurNnsCol
  , stCurIndent
  , stCurBlank
  , stCurPartTab
  , stNextNodeId
  , stNextLineIdx
  , stLineCap
  , stLmDelim
  , stLmStart
  , stLmMarkerOff
  , stLmPadding
  , advanceNextNonSpace
  , allocNode
  , pushNodeSpan
  , pushCursorLine
  , appendChild
  , unlinkChild
  , endsWithBlankLine
  , extractTaskPrefixST
  , removeEmptyRefDefPara
  , markNodeBlank
  , clearBlankChain
  , trimSpacesTabsEndST
  , checkListItemSubs
  , checkListTight
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Int.Bits (complement, shl, zshr, (.&.), (.|.))
import Partial.Unsafe (unsafePartial)
import CMark.Scanner (isSpaceOrTab)

-- Packed flat integer arena layout (stride 11: base = id * 11):
--
-- `nodeInts`: 11 ints per node at `id * 11`:
--   +0 parent,
--   +1 firstChild (containers 0..3) / lineHead (leaves 4..13),
--   +2 lastChild  (containers 0..3) / lineTail (leaves 4..13),
--   +3 prev, +4 next,
--   +5 meta ((startLine << 3) | (checked << 2) | (blank << 1) | open),
--   +6 tag (0..13),
--   +7 aux0, +8 aux1, +9 aux2, +10 aux3
--
-- `lineInts`: 4 ints per line at `idx`:
--   +0 start, +1 end, +2 pad, +3 next (-1)
--
-- `stateInts`: 20 scalar ints (parser state + mutable active line cursor):
--   0 tip, 1 oldTip, 2 lastMatched, 3 curLine, 4 allClosed, 5 allMatched,
--   6 curLen, 7 curOff, 8 curCol, 9 curNns, 10 curNnsCol, 11 curIndent,
--   12 curBlank, 13 curPartTab, 14 nextNodeId,
--   15 lmDelim, 16 lmStart, 17 lmMarkerOff, 18 lmPadding, 19 nextLineIdx

-- Node slot offsets (stride 11)
sParent :: Int
sParent = 0

sFirstChild :: Int
sFirstChild = 1

sLastChild :: Int
sLastChild = 2

sPrev :: Int
sPrev = 3

sNext :: Int
sNext = 4

sMeta :: Int
sMeta = 5

sLineHead :: Int
sLineHead = 1

sLineTail :: Int
sLineTail = 2

sTag :: Int
sTag = 6

sAux0 :: Int
sAux0 = 7

sAux1 :: Int
sAux1 = 8

sAux2 :: Int
sAux2 = 9

sAux3 :: Int
sAux3 = 10

-- Node tags
tDocument :: Int
tDocument = 0

tBlockQuote :: Int
tBlockQuote = 1

tList :: Int
tList = 2

tListItem :: Int
tListItem = 3

tThematicBreak :: Int
tThematicBreak = 4

tHeading :: Int
tHeading = 5

tIndentedCode :: Int
tIndentedCode = 6

tFencedCode :: Int
tFencedCode = 7

tCodeFinal :: Int
tCodeFinal = 8

tHtmlBlock :: Int
tHtmlBlock = 9

tHtmlFinal :: Int
tHtmlFinal = 10

tParagraph :: Int
tParagraph = 11

tParagraphFinal :: Int
tParagraphFinal = 12

tTable :: Int
tTable = 13

-- State + cursor slots in stateInts (length 19)
stTip :: Int
stTip = 0

stOldTip :: Int
stOldTip = 1

stLastMatched :: Int
stLastMatched = 2

stCurLine :: Int
stCurLine = 3

stAllClosed :: Int
stAllClosed = 4

stAllMatched :: Int
stAllMatched = 5

stCurLen :: Int
stCurLen = 6

stCurOff :: Int
stCurOff = 7

stCurCol :: Int
stCurCol = 8

stCurNns :: Int
stCurNns = 9

stCurNnsCol :: Int
stCurNnsCol = 10

stCurIndent :: Int
stCurIndent = 11

stCurBlank :: Int
stCurBlank = 12

stCurPartTab :: Int
stCurPartTab = 13

stNextNodeId :: Int
stNextNodeId = 14

stLmDelim :: Int
stLmDelim = 15

stLmStart :: Int
stLmStart = 16

stLmMarkerOff :: Int
stLmMarkerOff = 17

stLmPadding :: Int
stLmPadding = 18

stNextLineIdx :: Int
stNextLineIdx = 19

stLineCap :: Int
stLineCap = 20

advanceNextNonSpace :: forall r. STArray r Int -> ST r Unit
advanceNextNonSpace stateInts = do
  nns <- unsafePartial (STArrayP.peek stCurNns stateInts)
  nnsCol <- unsafePartial (STArrayP.peek stCurNnsCol stateInts)
  unsafePartial (STArrayP.poke stCurOff nns stateInts)
  unsafePartial (STArrayP.poke stCurCol nnsCol stateInts)
  unsafePartial (STArrayP.poke stCurIndent 0 stateInts)
  unsafePartial (STArrayP.poke stCurPartTab 0 stateInts)

allocNode :: forall r. STArray r Int -> STArray r Int -> Int -> Int -> ST r Int
allocNode nodeInts stateInts tag startLine = do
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

pushNodeSpan :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST r Unit
pushNodeSpan nodeInts lineInts stateInts id ls le pad = do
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

pushCursorLine :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST r Unit
pushCursorLine nodeInts lineInts stateInts id = do
  off <- unsafePartial (STArrayP.peek stCurOff stateInts)
  len <- unsafePartial (STArrayP.peek stCurLen stateInts)
  pt <- unsafePartial (STArrayP.peek stCurPartTab stateInts)
  if pt /= 0 then do
    col <- unsafePartial (STArrayP.peek stCurCol stateInts)
    let pad = 4 - (col `mod` 4)
    pushNodeSpan nodeInts lineInts stateInts id (off + 1) len pad
  else
    pushNodeSpan nodeInts lineInts stateInts id off len 0

appendChild :: forall r. STArray r Int -> Int -> Int -> ST r Unit
appendChild nodeInts parentId childId = do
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

unlinkChild :: forall r. STArray r Int -> Int -> ST r Unit
unlinkChild nodeInts id = do
  let base = id * 11
  parentId <- unsafePartial (STArrayP.peek (base + sParent) nodeInts)
  if parentId /= -1 then do
    let pBase = parentId * 11
    prev <- unsafePartial (STArrayP.peek (base + sPrev) nodeInts)
    nxt <- unsafePartial (STArrayP.peek (base + sNext) nodeInts)
    pFirst <- unsafePartial (STArrayP.peek (pBase + sFirstChild) nodeInts)
    pLast <- unsafePartial (STArrayP.peek (pBase + sLastChild) nodeInts)
    if pFirst == id then unsafePartial (STArrayP.poke (pBase + sFirstChild) nxt nodeInts) else pure unit
    if pLast == id then unsafePartial (STArrayP.poke (pBase + sLastChild) prev nodeInts) else pure unit
    if prev /= -1 then unsafePartial (STArrayP.poke ((prev * 11) + sNext) nxt nodeInts) else pure unit
    if nxt /= -1 then unsafePartial (STArrayP.poke ((nxt * 11) + sPrev) prev nodeInts) else pure unit
    unsafePartial (STArrayP.poke (base + sParent) (-1) nodeInts)
    unsafePartial (STArrayP.poke (base + sPrev) (-1) nodeInts)
    unsafePartial (STArrayP.poke (base + sNext) (-1) nodeInts)
  else
    pure unit

endsWithBlankLine :: forall r. STArray r Int -> Int -> ST r Boolean
endsWithBlankLine nodeInts id =
  if id == -1 then
    pure false
  else do
    let base = id * 11
    meta <- unsafePartial (STArrayP.peek (base + sMeta) nodeInts)
    if (meta .&. 2) /= 0 then
      pure true
    else if (meta .&. 4) == 0 then do
      tag <- unsafePartial (STArrayP.peek (base + sTag) nodeInts)
      unsafePartial (STArrayP.poke (base + sMeta) (meta .|. 4) nodeInts)
      if tag == tList || tag == tListItem then do
        lc <- unsafePartial (STArrayP.peek (base + sLastChild) nodeInts)
        endsWithBlankLine nodeInts lc
      else
        pure false
    else
      pure false

extractTaskPrefixST :: forall r. STArray r Int -> Int -> Int -> ST r Int
extractTaskPrefixST buf start end =
  if end - start >= 4 then do
    c0 <- unsafePartial (STArrayP.peek start buf)
    if c0 /= 91 then pure (-1)
    else do
      c2 <- unsafePartial (STArrayP.peek (start + 2) buf)
      if c2 /= 93 then pure (-1)
      else do
        c3 <- unsafePartial (STArrayP.peek (start + 3) buf)
        if isSpaceOrTab c3 || c3 == 10 then do
          c1 <- unsafePartial (STArrayP.peek (start + 1) buf)
          if c1 == 32 then pure 0
          else if c1 == 120 || c1 == 88 then pure 1
          else pure (-1)
        else pure (-1)
  else pure (-1)

removeEmptyRefDefPara :: forall r. STArray r Int -> STArray r Int -> Int -> ST r Unit
removeEmptyRefDefPara nodeInts stateInts containerId = do
  let cBase = containerId * 11
  parentId <- unsafePartial (STArrayP.peek (cBase + sParent) nodeInts)
  m0 <- unsafePartial (STArrayP.peek (cBase + sMeta) nodeInts)
  unsafePartial (STArrayP.poke (cBase + sMeta) (m0 .&. complement 1) nodeInts)
  unlinkChild nodeInts containerId
  unsafePartial (STArrayP.poke stTip parentId stateInts)
  unsafePartial (STArrayP.poke stOldTip parentId stateInts)
  unsafePartial (STArrayP.poke stLastMatched parentId stateInts)

markNodeBlank :: forall r. STArray r Int -> Int -> Int -> ST r Unit
markNodeBlank nodeInts curLineNum targetId = do
  let base = targetId * 11
  tag <- unsafePartial (STArrayP.peek (base + sTag) nodeInts)
  if tag == tBlockQuote || tag == tHeading || tag == tThematicBreak || tag == tFencedCode then
    pure unit
  else do
    meta <- unsafePartial (STArrayP.peek (base + sMeta) nodeInts)
    if tag == tListItem then do
      fc <- unsafePartial (STArrayP.peek (base + sFirstChild) nodeInts)
      if not (fc == -1 && (meta `zshr` 3) == curLineNum) then
        unsafePartial (STArrayP.poke (base + sMeta) (meta .|. 2) nodeInts)
      else
        pure unit
    else
      unsafePartial (STArrayP.poke (base + sMeta) (meta .|. 2) nodeInts)

clearBlankChain :: forall r. STArray r Int -> Int -> ST r Unit
clearBlankChain nodeInts cid =
  if cid /= -1 then do
    let base = cid * 11
    meta <- unsafePartial (STArrayP.peek (base + sMeta) nodeInts)
    if (meta .&. 2) /= 0 then
      unsafePartial (STArrayP.poke (base + sMeta) (meta .&. complement 2) nodeInts)
    else
      pure unit
    parentId <- unsafePartial (STArrayP.peek (base + sParent) nodeInts)
    clearBlankChain nodeInts parentId
  else
    pure unit

trimSpacesTabsEndST :: forall r. STArray r Int -> Int -> Int -> ST r Int
trimSpacesTabsEndST buf start end = do
  iRef <- Ref.new end
  doneRef <- Ref.new false
  ST.while (map not (Ref.read doneRef)) do
    i <- Ref.read iRef
    if i <= start then
      void (Ref.write true doneRef)
    else do
      c <- unsafePartial (STArrayP.peek (i - 1) buf)
      if isSpaceOrTab c then
        void (Ref.write (i - 1) iRef)
      else
        void (Ref.write true doneRef)
  Ref.read iRef

checkListItemSubs :: forall r. STArray r Int -> Int -> ST r Boolean
checkListItemSubs nodeInts subId =
  if subId == -1 then
    pure true
  else do
    subNext <- unsafePartial (STArrayP.peek ((subId * 11) + sNext) nodeInts)
    if subNext /= -1 then do
      loose <- endsWithBlankLine nodeInts subId
      if loose then pure false
      else checkListItemSubs nodeInts subNext
    else
      pure true

checkListTight :: forall r. STArray r Int -> Int -> ST r Boolean
checkListTight nodeInts itemId =
  if itemId == -1 then
    pure true
  else do
    let base = itemId * 11
    itemNext <- unsafePartial (STArrayP.peek (base + sNext) nodeInts)
    looseAfterItem <-
      if itemNext /= -1 then endsWithBlankLine nodeInts itemId
      else pure false
    if looseAfterItem then
      pure false
    else do
      firstSub <- unsafePartial (STArrayP.peek (base + sFirstChild) nodeInts)
      subsTight <- checkListItemSubs nodeInts firstSub
      if not subsTight then pure false
      else checkListTight nodeInts itemNext
