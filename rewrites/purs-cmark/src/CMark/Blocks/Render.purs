module CMark.Blocks.Render
  ( renderArenaHtml
  , renderHtml
  , renderHtmlWith
  , renderGfmHtml
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Int.Bits ((.&.), (.|.))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as String
import Partial.Unsafe (unsafePartial)
import CMark.AST (Alignment(..), Options, RefMap, commonmarkOptions, gfmOptions)
import CMark.Blocks
  ( BlockArena
  , normalizeTableRow
  , parseBlocksArena
  , parseTableDelimiterRow
  , splitTableRow
  , trimCodesSlice
  )
import CMark.Blocks.Arena
  ( sAux0
  , sAux1
  , sAux2
  , sAux3
  , sFirstChild
  , sLineHead
  , sLineTail
  , sNext
  , sTag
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
  , tParagraphFinal
  , tTable
  , tThematicBreak
  )
import CMark.Entities (unescapeString)
import CMark.Html
  ( alignAttr
  , escapeHtml
  , findFirstHtmlSpecial4
  , firstWord
  , headingCloseTag
  , headingOpenTag
  , taskCheckboxHtml
  )
import CMark.Inlines
  ( codeAtBounded
  , codeSpanTrimBounds
  , countRunLoop
  , decodeCodeSpan
  , findClosingBackticksCodes
  , hasNlLoop
  , indexBackticksFromCodes
  , inlineClassTable
  , renderComplexInlineToHtml
  , renderInlinesToHtmlTbl
  , renderLinearLtAmpToHtml
  , scanStopMask4
  , skipSpacesAfterNl
  , trimTrailingAsciiSpaces
  )
import CMark.Scanner (isSpaceOrTab, sliceString, toCodes)
import CMark.Unicode (isAsciiPunct)

-- Fast first-word extraction directly on code-point slice [iStart, iEnd) for fenced code info strings.
skipLeadingSpTab :: Array Int -> Int -> Int -> Int
skipLeadingSpTab codes i end
  | i >= end = end
  | isSpaceOrTab (unsafePartial (Array.unsafeIndex codes i)) = skipLeadingSpTab codes (i + 1) end
  | otherwise = i

scanPlainInfoWord :: Array Int -> Int -> Int -> Int
scanPlainInfoWord codes i end
  | i >= end = i
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes i)
      in
        if isSpaceOrTab c then i
        else if c == 92 || c == 38 then -1
        else scanPlainInfoWord codes (i + 1) end

extractCodeBlockLang :: Array Int -> Int -> Int -> String
extractCodeBlockLang codes iStart iEnd =
  if iStart >= iEnd then ""
  else
    let
      lo = skipLeadingSpTab codes iStart iEnd
    in
      if lo >= iEnd then ""
      else
        let wEnd = scanPlainInfoWord codes lo iEnd
        in
          if wEnd >= 0 then sliceString codes lo wEnd
          else firstWord (unescapeString (trimCodesSlice codes iStart iEnd))

-- Module-local HTML-escaped code-point slice emitter so STStringBuilder fusion
-- triggers end-to-end across renderArenaHtml -> renderBlockNode -> renderTableNode
-- -> emitInlineSliceFast -> renderSimpleLinearLocal on both purust and gopurs.
emitEscapedCodesLocal :: forall r. STArray r String -> Array Int -> Int -> Int -> ST r Unit
emitEscapedCodesLocal out codes start end =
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

-- Module-local simple-linear inline renderer (only \n, \, `, zero STArray.new, zero Array.slice)
-- enabling full intra-module STStringBuilder fusion into `&mut String` / `*StringBuilder`.
renderSimpleLinearLocal :: forall r. Array Int -> Boolean -> Array Int -> Int -> Int -> STArray r String -> ST r Unit
renderSimpleLinearLocal tbl needsEsc codes start end out = do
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
        if nxt == 38 then void (STArray.push "&amp;" out)
        else if nxt == 60 then void (STArray.push "&lt;" out)
        else if nxt == 62 then void (STArray.push "&gt;" out)
        else if nxt == 34 then void (STArray.push "&quot;" out)
        else void (STArray.push (sliceString codes (pos + 1) (pos + 2)) out)
        void (Ref.write (pos + 2) posRef)
      else do
        void (STArray.push "\\" out)
        void (Ref.write (pos + 1) posRef)
    else if c == 96 then do
      let n = countRunLoop codes end pos pos 96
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
            if needsEsc then emitEscapedCodesLocal out codes lo hi
            else void (STArray.push (sliceString codes lo hi) out)
          else
            let rawCs = decodeCodeSpan codes contentStart closeIdx
            in void (STArray.push (if needsEsc then escapeHtml rawCs else rawCs) out)
        else
          pure unit
        void (STArray.push "</code>" out)
        void (Ref.write (closeIdx + n) posRef)
    else do
      let runEnd = scanStopMask4 tbl 1 codes (end - 3) end (pos + 1)
      let
        stopsAtNl =
          if runEnd < end then unsafePartial (Array.unsafeIndex codes runEnd) == 10
          else false
      if stopsAtNl then do
        let keep = trimTrailingAsciiSpaces codes pos runEnd
        let trimmed = runEnd - keep
        if keep > pos then
          if needsEsc then emitEscapedCodesLocal out codes pos keep
          else void (STArray.push (sliceString codes pos keep) out)
        else
          pure unit
        void (STArray.push (if trimmed >= 2 then "<br />\n" else "\n") out)
        void (Ref.write (skipSpacesAfterNl codes end (runEnd + 1)) posRef)
      else do
        if needsEsc then emitEscapedCodesLocal out codes pos runEnd
        else void (STArray.push (sliceString codes pos runEnd) out)
        void (Ref.write runEnd posRef)

-- Module-local 4x unrolled inline classifier (avoids cross-crate call/dispatch in emitInlineSliceFast;
-- keeps `i < limit` as the outer guard for `codes` BCE and hoists `tbl[127]` for `tbl` BCE).
classifyInlineRawTailLocal :: Array Int -> Array Int -> Int -> Int -> Int -> Int
classifyInlineRawTailLocal tbl codes end i mask
  | i < end =
      if unsafePartial (Array.unsafeIndex tbl 127) < 0 then mask
      else
        let
          c = unsafePartial (Array.unsafeIndex codes i)
          m = if (c .&. (-128)) == 0 then mask .|. unsafePartial (Array.unsafeIndex tbl c) else mask
        in
          classifyInlineRawTailLocal tbl codes end (i + 1) m
  | otherwise = mask

classifyInlineRaw4Local :: Array Int -> Array Int -> Int -> Int -> Int -> Int -> Int
classifyInlineRaw4Local tbl codes limit end i mask
  | i < limit =
      if unsafePartial (Array.unsafeIndex tbl 127) < 0 then mask
      else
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
              classifyInlineRaw4Local tbl codes limit end (i + 4) m
          else
            let
              m0 = if (c0 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c0) else 0
              m1 = if (c1 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c1) else 0
              m2 = if (c2 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c2) else 0
              m3 = if (c3 .&. (-128)) == 0 then unsafePartial (Array.unsafeIndex tbl c3) else 0
            in
              classifyInlineRaw4Local tbl codes limit end (i + 4) (mask .|. m0 .|. m1 .|. m2 .|. m3)
  | otherwise = classifyInlineRawTailLocal tbl codes end i mask

emitInlineSliceFast
  :: forall r
   . Array Int
  -> Int
  -> RefMap
  -> Array Int
  -> Int
  -> Int
  -> STArray r String
  -> ST r Unit
emitInlineSliceFast inlineTbl optFlags refMap src s e out = do
  if s >= e then
    pure unit
  else do
    let gfmStrike = (optFlags .&. 1) /= 0
    let gfmAuto = (optFlags .&. 2) /= 0
    let raw = classifyInlineRaw4Local inlineTbl src (e - 3) e s 0
    let m0 = raw .&. 31
    let m1 = if gfmStrike && (raw .&. 32) /= 0 then m0 .|. 4 else m0
    let mask = if gfmAuto && (raw .&. 64) /= 0 then m1 .|. 8 else m1
    if mask == 0 then
      void (STArray.push (sliceString src s e) out)
    else if mask == 16 then
      emitEscapedCodesLocal out src s e
    else if (mask .&. 15) == 1 then
      renderSimpleLinearLocal inlineTbl ((mask .&. 16) /= 0) src s e out
    else if (mask .&. 12) == 0 then
      void (STArray.push (renderLinearLtAmpToHtml inlineTbl src s e) out)
    else if not gfmAuto then
      void (STArray.push (renderComplexInlineToHtml inlineTbl gfmStrike refMap src s e ((mask .&. 16) /= 0)) out)
    else
      void (STArray.push (renderInlinesToHtmlTbl inlineTbl gfmStrike true refMap src s e mask) out)

emitInlineStringFast :: forall r. Array Int -> Int -> RefMap -> String -> STArray r String -> ST r Unit
emitInlineStringFast inlineTbl optFlags refMap s out = do
  if s == "" then
    pure unit
  else do
    let codes = toCodes s
    emitInlineSliceFast inlineTbl optFlags refMap codes 0 (Array.length codes) out

findNlInBuf :: Array Int -> Int -> Int -> Int
findNlInBuf codes i end
  | i >= end = end
  | unsafePartial (Array.unsafeIndex codes i) == 10 = i
  | otherwise = findNlInBuf codes (i + 1) end

renderTableNode
  :: forall r
   . Array Int
  -> Int
  -> Array Int
  -> Array Int
  -> RefMap
  -> STArray r String
  -> Int
  -> ST r Unit
renderTableNode inlineTbl optFlags ni tb refMap out base = do
  let hStart = unsafePartial (Array.unsafeIndex ni (base + sAux0))
  let hEnd = unsafePartial (Array.unsafeIndex ni (base + sAux1))
  let dStart = unsafePartial (Array.unsafeIndex ni (base + sAux2))
  let dEnd = unsafePartial (Array.unsafeIndex ni (base + sAux3))
  let
    aligns = case parseTableDelimiterRow (sliceString tb dStart dEnd) of
      Just a -> a
      Nothing -> []
  let headerCells = splitTableRow (sliceString tb hStart hEnd)
  let ncols = Array.length headerCells
  let alignCount = Array.length aligns
  void (STArray.push "<table>\n<thead>\n<tr>\n" out)
  ST.for 0 ncols \i -> do
    let
      al = case Array.index aligns i of
        Just a -> a
        Nothing -> AlignNone
    void (STArray.push "<th" out)
    void (STArray.push (alignAttr al) out)
    void (STArray.push ">" out)
    emitInlineStringFast inlineTbl optFlags refMap (unsafePartial (Array.unsafeIndex headerCells i)) out
    void (STArray.push "</th>\n" out)
  void (STArray.push "</tr>\n</thead>\n" out)
  let bodyStart = unsafePartial (Array.unsafeIndex ni (base + sLineHead))
  let bodyEnd = unsafePartial (Array.unsafeIndex ni (base + sLineTail))
  if bodyStart < bodyEnd then do
    void (STArray.push "<tbody>\n" out)
    posRef <- Ref.new bodyStart
    ST.while (map (\p -> p < bodyEnd) (Ref.read posRef)) do
      p <- Ref.read posRef
      let nl = findNlInBuf tb p bodyEnd
      let lineStr = sliceString tb p nl
      let cells = normalizeTableRow alignCount (splitTableRow lineStr)
      void (STArray.push "<tr>\n" out)
      ST.for 0 ncols \c -> do
        let
          al = case Array.index aligns c of
            Just a -> a
            Nothing -> AlignNone
        void (STArray.push "<td" out)
        void (STArray.push (alignAttr al) out)
        void (STArray.push ">" out)
        case Array.index cells c of
          Just cellStr -> emitInlineStringFast inlineTbl optFlags refMap cellStr out
          Nothing -> pure unit
        void (STArray.push "</td>\n" out)
      void (STArray.push "</tr>\n" out)
      void (Ref.write (nl + 1) posRef)
    void (STArray.push "</tbody>\n" out)
  else
    pure unit
  void (STArray.push "</table>\n" out)

-- Single self-recursive block renderer (no mutual recursion -> unboxed ST worker on `out`).
-- `docCodes` and `tb` are passed directly (never merged via `if ... then docCodes else tb`)
-- so EffBorrow borrows both by reference with zero Value::clone / drop_in_place churn.
renderBlockNode
  :: forall r
   . Array Int
  -> Int
  -> Array Int
  -> Array Int
  -> Array Int
  -> RefMap
  -> STArray r String
  -> Int
  -> Int
  -> ST r Unit
renderBlockNode inlineTbl optFlags docCodes ni tb refMap out id listMode = do
  let base = id * 11
  if listMode == 1 then do
    let firstChild = unsafePartial (Array.unsafeIndex ni (base + sFirstChild))
    let taskI = unsafePartial (Array.unsafeIndex ni (base + sAux2))
    if firstChild == -1 then
      void (STArray.push "<li></li>\n" out)
    else do
      void (STArray.push "<li>" out)
      let firstTag = unsafePartial (Array.unsafeIndex ni ((firstChild * 11) + sTag))
      if firstTag /= tParagraphFinal then
        void (STArray.push "\n" out)
      else
        pure unit
      cidRef <- Ref.new firstChild
      ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
        cid <- Ref.read cidRef
        let cBase = cid * 11
        let nxt = unsafePartial (Array.unsafeIndex ni (cBase + sNext))
        let tag = unsafePartial (Array.unsafeIndex ni (cBase + sTag))
        if tag == tParagraphFinal then do
          if cid == firstChild && taskI >= 0 then
            void (STArray.push (taskCheckboxHtml (taskI == 1)) out)
          else
            pure unit
          let s = unsafePartial (Array.unsafeIndex ni (cBase + sAux0))
          let e = unsafePartial (Array.unsafeIndex ni (cBase + sAux1))
          let srcFlag = unsafePartial (Array.unsafeIndex ni (cBase + sAux2))
          if srcFlag == 0 then
            emitInlineSliceFast inlineTbl optFlags refMap docCodes s e out
          else
            emitInlineSliceFast inlineTbl optFlags refMap tb s e out
          if nxt /= -1 then
            void (STArray.push "\n" out)
          else
            pure unit
        else
          renderBlockNode inlineTbl optFlags docCodes ni tb refMap out cid 0
        void (Ref.write nxt cidRef)
      void (STArray.push "</li>\n" out)
  else if listMode == 2 then do
    let firstChild = unsafePartial (Array.unsafeIndex ni (base + sFirstChild))
    let taskI = unsafePartial (Array.unsafeIndex ni (base + sAux2))
    if firstChild == -1 then
      void (STArray.push "<li></li>\n" out)
    else do
      void (STArray.push "<li>\n" out)
      cidRef <- Ref.new firstChild
      ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
        cid <- Ref.read cidRef
        let cBase = cid * 11
        let nxt = unsafePartial (Array.unsafeIndex ni (cBase + sNext))
        let tag = unsafePartial (Array.unsafeIndex ni (cBase + sTag))
        if cid == firstChild && taskI >= 0 && tag == tParagraphFinal then do
          void (STArray.push "<p>" out)
          void (STArray.push (taskCheckboxHtml (taskI == 1)) out)
          let s = unsafePartial (Array.unsafeIndex ni (cBase + sAux0))
          let e = unsafePartial (Array.unsafeIndex ni (cBase + sAux1))
          let srcFlag = unsafePartial (Array.unsafeIndex ni (cBase + sAux2))
          if srcFlag == 0 then
            emitInlineSliceFast inlineTbl optFlags refMap docCodes s e out
          else
            emitInlineSliceFast inlineTbl optFlags refMap tb s e out
          void (STArray.push "</p>\n" out)
        else
          renderBlockNode inlineTbl optFlags docCodes ni tb refMap out cid 0
        void (Ref.write nxt cidRef)
      void (STArray.push "</li>\n" out)
  else do
    let tag = unsafePartial (Array.unsafeIndex ni (base + sTag))
    if tag == tParagraphFinal then do
      let s = unsafePartial (Array.unsafeIndex ni (base + sAux0))
      let e = unsafePartial (Array.unsafeIndex ni (base + sAux1))
      let srcFlag = unsafePartial (Array.unsafeIndex ni (base + sAux2))
      void (STArray.push "<p>" out)
      if srcFlag == 0 then
        emitInlineSliceFast inlineTbl optFlags refMap docCodes s e out
      else
        emitInlineSliceFast inlineTbl optFlags refMap tb s e out
      void (STArray.push "</p>\n" out)
    else if tag == tHeading then do
      let level = unsafePartial (Array.unsafeIndex ni (base + sAux0))
      let s = unsafePartial (Array.unsafeIndex ni (base + sAux1))
      let e = unsafePartial (Array.unsafeIndex ni (base + sAux2))
      let srcFlag = unsafePartial (Array.unsafeIndex ni (base + sAux3))
      void (STArray.push (headingOpenTag level) out)
      if srcFlag == 0 then
        emitInlineSliceFast inlineTbl optFlags refMap docCodes s e out
      else
        emitInlineSliceFast inlineTbl optFlags refMap tb s e out
      void (STArray.push (headingCloseTag level) out)
    else if tag == tCodeFinal then do
      let iStart = unsafePartial (Array.unsafeIndex ni (base + sAux0))
      let iEnd = unsafePartial (Array.unsafeIndex ni (base + sAux1))
      let bStart = unsafePartial (Array.unsafeIndex ni (base + sAux2))
      let bEnd = unsafePartial (Array.unsafeIndex ni (base + sAux3))
      let bSrcFlag = unsafePartial (Array.unsafeIndex ni (base + sLineHead))
      let lang = extractCodeBlockLang docCodes iStart iEnd
      if lang == "" then
        void (STArray.push "<pre><code>" out)
      else do
        void (STArray.push "<pre><code class=\"language-" out)
        void (STArray.push (escapeHtml lang) out)
        void (STArray.push "\">" out)
      if bSrcFlag == 0 then
        emitEscapedCodesLocal out tb bStart bEnd
      else
        emitEscapedCodesLocal out docCodes bStart bEnd
      void (STArray.push "</code></pre>\n" out)
    else if tag == tList then do
      let delim = unsafePartial (Array.unsafeIndex ni (base + sAux0))
      let start = unsafePartial (Array.unsafeIndex ni (base + sAux1))
      let tight = unsafePartial (Array.unsafeIndex ni (base + sAux2)) /= 0
      let fc = unsafePartial (Array.unsafeIndex ni (base + sFirstChild))
      let isBullet = delim <= 2
      if isBullet then
        void (STArray.push "<ul>\n" out)
      else if start == 1 then
        void (STArray.push "<ol>\n" out)
      else do
        void (STArray.push "<ol start=\"" out)
        void (STArray.push (show start) out)
        void (STArray.push "\">\n" out)
      let itemMode = if tight then 1 else 2
      cidRef <- Ref.new fc
      ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
        cid <- Ref.read cidRef
        let nxt = unsafePartial (Array.unsafeIndex ni ((cid * 11) + sNext))
        renderBlockNode inlineTbl optFlags docCodes ni tb refMap out cid itemMode
        void (Ref.write nxt cidRef)
      if isBullet then
        void (STArray.push "</ul>\n" out)
      else
        void (STArray.push "</ol>\n" out)
    else if tag == tBlockQuote then do
      void (STArray.push "<blockquote>\n" out)
      cidRef <- Ref.new (unsafePartial (Array.unsafeIndex ni (base + sFirstChild)))
      ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
        cid <- Ref.read cidRef
        let nxt = unsafePartial (Array.unsafeIndex ni ((cid * 11) + sNext))
        renderBlockNode inlineTbl optFlags docCodes ni tb refMap out cid 0
        void (Ref.write nxt cidRef)
      void (STArray.push "</blockquote>\n" out)
    else if tag == tHtmlFinal then do
      let bStart = unsafePartial (Array.unsafeIndex ni (base + sAux0))
      let bEnd = unsafePartial (Array.unsafeIndex ni (base + sAux1))
      let bSrcFlag = unsafePartial (Array.unsafeIndex ni (base + sAux2))
      if bSrcFlag == 0 then
        void (STArray.push (sliceString tb bStart bEnd) out)
      else
        void (STArray.push (sliceString docCodes bStart bEnd) out)
    else if tag == tThematicBreak then
      void (STArray.push "<hr />\n" out)
    else if tag == tTable then
      renderTableNode inlineTbl optFlags ni tb refMap out base
    else if tag == tDocument || tag == tListItem then do
      cidRef <- Ref.new (unsafePartial (Array.unsafeIndex ni (base + sFirstChild)))
      ST.while (map (\cid -> cid /= -1) (Ref.read cidRef)) do
        cid <- Ref.read cidRef
        let nxt = unsafePartial (Array.unsafeIndex ni ((cid * 11) + sNext))
        renderBlockNode inlineTbl optFlags docCodes ni tb refMap out cid 0
        void (Ref.write nxt cidRef)
    else if tag == tIndentedCode || tag == tFencedCode then
      void (STArray.push "<pre><code></code></pre>\n" out)
    else if tag == tHtmlBlock then
      pure unit
    else
      void (STArray.push "<p></p>\n" out)

renderArenaHtml :: Options -> BlockArena -> String
renderArenaHtml opts arena = ST.run do
  let optFlags = (if opts.gfmStrikethrough then 1 else 0) .|. (if opts.gfmAutolinks then 2 else 0)
  out <- STArray.new
  renderBlockNode inlineClassTable optFlags arena.docCodes arena.ni arena.tb arena.refMap out 0 0
  arr <- STArray.unsafeFreeze out
  pure (String.joinWith "" arr)

renderHtml :: String -> String
renderHtml input = renderArenaHtml commonmarkOptions (parseBlocksArena commonmarkOptions input)

renderHtmlWith :: Options -> String -> String
renderHtmlWith opts input = renderArenaHtml opts (parseBlocksArena opts input)

renderGfmHtml :: String -> String
renderGfmHtml input = renderArenaHtml gfmOptions (parseBlocksArena gfmOptions input)
