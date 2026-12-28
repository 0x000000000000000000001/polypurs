module Csv.Core
  ( CoreConfig
  , CoreState
  , ChunkResult
  , mkCoreConfig
  , initialCoreState
  , feedChunkCore
  , feedChunkSliceCore
  , finishCore
  , readRecordStep
  , parseAllCore
  , SpanBatch
  , foldCoreSpanBatches
  , foldCoreStats
  , foldCoreRecordsWhileST
  , foldCoreRecordsST
  , stStartRecord
  , stStartField
  , stInField
  , stInQuotedField
  , stInEscapedQuote
  , stInEndQuote
  , stInComment
  , stCRLF
  , stEnd
  , clsOther
  , clsDelim
  , clsQuote
  , clsEscape
  , clsComment
  , clsCR
  , clsLF
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Csv.Types
  ( ByteRecord
  , CsvError(..)
  , CsvStreamStats
  , Position
  , ReadRecordResult(..)
  , ReaderConfig
  , RecordView
  , Terminator(..)
  )
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

-- DFA states (integer encoded for 63-entry flat transition table).
stStartRecord :: Int
stStartRecord = 0

stStartField :: Int
stStartField = 1

stInField :: Int
stInField = 2

stInQuotedField :: Int
stInQuotedField = 3

stInEscapedQuote :: Int
stInEscapedQuote = 4

stInEndQuote :: Int
stInEndQuote = 5

stInComment :: Int
stInComment = 6

stCRLF :: Int
stCRLF = 7

stEnd :: Int
stEnd = 8

-- Byte equivalence classes (256-entry lookup table, matching csv-core DfaClasses).
clsOther :: Int
clsOther = 0

clsDelim :: Int
clsDelim = 1

clsQuote :: Int
clsQuote = 2

clsEscape :: Int
clsEscape = 3

clsComment :: Int
clsComment = 4

clsCR :: Int
clsCR = 5

clsLF :: Int
clsLF = 6

numClasses :: Int
numClasses = 7

-- Packed DFA action codes (low 4 bits of transition table entry; high bits = nextState).
actSkip :: Int
actSkip = 0

actSkipIncLine :: Int
actSkipIncLine = 1

actSkipComment :: Int
actSkipComment = 2

actStartDelim :: Int
actStartDelim = 3

actStartQuote :: Int
actStartQuote = 4

actStartUnquoted :: Int
actStartUnquoted = 5

actFinishField :: Int
actFinishField = 6

actFinishRec :: Int
actFinishRec = 7

actUnquotedRun :: Int
actUnquotedRun = 8

actPushQuote :: Int
actPushQuote = 9

actQuotedByte :: Int
actQuotedByte = 10

actEscapedByte :: Int
actEscapedByte = 11

actRedispatchCR :: Int
actRedispatchCR = 12

actErrBareQuote :: Int
actErrBareQuote = 13

actErrTrailingQuote :: Int
actErrTrailingQuote = 14

actStop :: Int
actStop = 15

packTrans :: Int -> Int -> Int
packTrans nextSt act = (nextSt `shl` 4) + act

-- | Compiled DFA configuration built once per streaming reader:
-- | - `classes`: 256-entry byte -> equivalence class lookup table
-- | - `trans`: 63-entry `(state * 7 + class) -> (nextState << 4 | action)` table
type CoreConfig =
  { classes :: Array Int
  , scanFlags :: Array Int
  , trans :: Array Int
  , delimiter :: Int
  , quote :: Int
  , escape :: Int
  , doubleQuote :: Boolean
  , quoting :: Boolean
  , comment :: Int
  , isCRLF :: Boolean
  , customTerm :: Int
  , strictQuotes :: Boolean
  , normalizeQuotedNewlines :: Boolean
  , stripBom :: Boolean
  }

-- | Immutable snapshot of streaming DFA state between chunks.
type CoreState =
  { dfaState :: Int
  , byteOffset :: Int
  , line :: Int
  , recordNum :: Int
  , recStartByte :: Int
  , recStartLine :: Int
  , pendingBytes :: Array Int
  , pendingEnds :: Array Int
  , quotedPrevCR :: Boolean
  , bomChecked :: Boolean
  , bomBuf :: Array Int
  }

type ChunkResult =
  { state :: CoreState
  , records :: Array ByteRecord
  }

-- | Compute the packed `(nextState << 4 | action)` transition for `(state, cls)`.
computeTransition :: Boolean -> Boolean -> Int -> Int -> Int
computeTransition strictQuotes doubleQuote st c =
  if st == stStartRecord then
    if c == clsLF then packTrans stStartRecord actSkipIncLine
    else if c == clsCR then packTrans stCRLF actSkipIncLine
    else if c == clsComment then packTrans stInComment actSkipComment
    else if c == clsDelim then packTrans stStartField actStartDelim
    else if c == clsQuote then packTrans stInQuotedField actStartQuote
    else packTrans stInField actStartUnquoted
  else if st == stStartField then
    if c == clsDelim then packTrans stStartField actFinishField
    else if c == clsLF then packTrans stStartRecord actFinishRec
    else if c == clsCR then packTrans stCRLF actFinishRec
    else if c == clsQuote then packTrans stInQuotedField actSkip
    else packTrans stInField actUnquotedRun
  else if st == stInField then
    if c == clsDelim then packTrans stStartField actFinishField
    else if c == clsLF then packTrans stStartRecord actFinishRec
    else if c == clsCR then packTrans stCRLF actFinishRec
    else if c == clsQuote && strictQuotes then packTrans stEnd actErrBareQuote
    else packTrans stInField actUnquotedRun
  else if st == stInQuotedField then
    packTrans stInQuotedField actQuotedByte
  else if st == stInEscapedQuote then
    packTrans stInQuotedField actEscapedByte
  else if st == stInEndQuote then
    if c == clsQuote && doubleQuote then packTrans stInQuotedField actPushQuote
    else if c == clsDelim then packTrans stStartField actFinishField
    else if c == clsLF then packTrans stStartRecord actFinishRec
    else if c == clsCR then packTrans stCRLF actFinishRec
    else if strictQuotes then packTrans stEnd actErrTrailingQuote
    else packTrans stInField actUnquotedRun
  else if st == stInComment then
    if c == clsLF then packTrans stStartRecord actSkipIncLine
    else if c == clsCR then packTrans stCRLF actSkipIncLine
    else packTrans stInComment actSkipComment
  else if st == stCRLF then
    if c == clsLF then packTrans stStartRecord actSkip
    else packTrans stStartRecord actRedispatchCR
  else
    packTrans stEnd actStop

-- | Compile a `ReaderConfig` into a 256-byte equivalence class table and 63-entry
-- | flat DFA transition table.
mkCoreConfig :: ReaderConfig -> CoreConfig
mkCoreConfig cfg =
  let
    delim = cfg.delimiter .&. 0xFF
    qt = cfg.quote .&. 0xFF
    esc = case cfg.escape of
      Just b -> b .&. 0xFF
      Nothing -> -1
    cmt = case cfg.comment of
      Just b -> b .&. 0xFF
      Nothing -> -1
    isCRLF = case cfg.terminator of
      CRLF -> true
      Any _ -> false
    customTerm = case cfg.terminator of
      CRLF -> -1
      Any b -> b .&. 0xFF

    classify b =
      if b == delim then clsDelim
      else if isCRLF && b == 13 then clsCR
      else if isCRLF && b == 10 then clsLF
      else if (not isCRLF) && b == customTerm then clsLF
      else if cfg.quoting && b == qt then clsQuote
      else if cfg.quoting && esc >= 0 && b == esc then clsEscape
      else if cmt >= 0 && b == cmt then clsComment
      else clsOther

    classes = ST.run do
      tbl <- STArray.new
      ST.for 0 256 \b -> do
        _ <- STArray.push (classify b) tbl
        pure unit
      STArray.unsafeFreeze tbl

    -- Bitmask for fast standard CSV scanning:
    --   bit 0 (1): stops an unquoted field (delim, LF, CR, or quote when strictQuotes)
    --   bit 1 (2): stops a quoted field span (quote, LF, CR)
    --   bit 2 (4): always set (triggers mode == 4 rowStart branch immediately)
    scanFlags = ST.run do
      tbl <- STArray.new
      ST.for 0 256 \b -> do
        let uqBit = if b == delim || b == 10 || b == 13 || (cfg.strictQuotes && b == qt) then 1 else 0
        let qBit = if b == qt || b == 10 || b == 13 then 2 else 0
        _ <- STArray.push (uqBit .|. qBit .|. 4) tbl
        pure unit
      STArray.unsafeFreeze tbl

    trans = ST.run do
      tbl <- STArray.new
      ST.for 0 9 \st -> do
        ST.for 0 numClasses \c -> do
          _ <- STArray.push (computeTransition cfg.strictQuotes cfg.doubleQuote st c) tbl
          pure unit
      STArray.unsafeFreeze tbl
  in
    { classes
    , scanFlags
    , trans
    , delimiter: delim
    , quote: qt
    , escape: esc
    , doubleQuote: cfg.doubleQuote
    , quoting: cfg.quoting
    , comment: cmt
    , isCRLF
    , customTerm
    , strictQuotes: cfg.strictQuotes
    , normalizeQuotedNewlines: cfg.normalizeQuotedNewlines
    , stripBom: cfg.stripBom
    }

initialCoreState :: CoreConfig -> CoreState
initialCoreState cfg =
  { dfaState: stStartRecord
  , byteOffset: 0
  , line: 1
  , recordNum: 0
  , recStartByte: 0
  , recStartLine: 1
  , pendingBytes: []
  , pendingEnds: []
  , quotedPrevCR: false
  , bomChecked: not cfg.stripBom
  , bomBuf: []
  }

-- | Pure tail-recursive fast scanner for unquoted fields (`scan_and_copy` front-end).
scanUnquotedRun :: Array Int -> Array Int -> Boolean -> Int -> Int -> Int
scanUnquotedRun input classes strictQuotes startPos len = go startPos
  where
  go i =
    if i >= len then
      i
    else
      let
        b = unsafePartial (Array.unsafeIndex input i) .&. 0xFF
        c = unsafePartial (Array.unsafeIndex classes b)
      in
        if c == clsDelim || c == clsCR || c == clsLF then
          i
        else if strictQuotes && c == clsQuote then
          i
        else
          go (i + 1)

-- | Pure tail-recursive fast scanner for quoted field spans free of quote/escape/CR/LF/customTerm.
scanQuotedPlainRun :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int
scanQuotedPlainRun input qt esc customTerm startPos len = go startPos
  where
  go i =
    if i >= len then
      i
    else
      let
        b = unsafePartial (Array.unsafeIndex input i) .&. 0xFF
      in
        if b == qt || b == 10 || b == 13 || (esc >= 0 && b == esc) || (customTerm >= 0 && b == customTerm) then
          i
        else
          go (i + 1)

-- | Pure tail-recursive fast scanner for comment lines (skips directly to CR/LF/customTerm).
scanCommentRun :: Array Int -> Array Int -> Int -> Int -> Int
scanCommentRun input classes startPos len = go startPos
  where
  go i =
    if i >= len then
      i
    else
      let
        b = unsafePartial (Array.unsafeIndex input i) .&. 0xFF
        c = unsafePartial (Array.unsafeIndex classes b)
      in
        if c == clsCR || c == clsLF then
          i
        else
          go (i + 1)

-- | Handle optional UTF-8 BOM stripping across arbitrary chunk boundaries.
stripBomStep :: CoreState -> Array Int -> { state :: CoreState, bytes :: Array Int }
stripBomStep st chunk =
  if st.bomChecked then
    { state: st, bytes: chunk }
  else
    let
      combined =
        if Array.length st.bomBuf == 0 then chunk
        else st.bomBuf <> chunk
      n = Array.length combined
    in
      if n == 0 then
        { state: st, bytes: [] }
      else
        let
          b0 = unsafePartial (Array.unsafeIndex combined 0) .&. 0xFF
        in
          if b0 /= 0xEF then
            { state: st { bomChecked = true, bomBuf = [] }, bytes: combined }
          else if n == 1 then
            { state: st { bomBuf = combined }, bytes: [] }
          else
            let
              b1 = unsafePartial (Array.unsafeIndex combined 1) .&. 0xFF
            in
              if b1 /= 0xBB then
                { state: st { bomChecked = true, bomBuf = [] }, bytes: combined }
              else if n == 2 then
                { state: st { bomBuf = combined }, bytes: [] }
              else
                let
                  b2 = unsafePartial (Array.unsafeIndex combined 2) .&. 0xFF
                in
                  if b2 == 0xBF then
                    { state: st { bomChecked = true, bomBuf = [], byteOffset = st.byteOffset + 3 }
                    , bytes: Array.slice 3 n combined
                    }
                  else
                    { state: st { bomChecked = true, bomBuf = [] }, bytes: combined }

-- | Standard RFC-4180 / rust-csv configuration eligible for the direct fast row scanner.
isFastStandardConfig :: CoreConfig -> Boolean
isFastStandardConfig cfg =
  cfg.isCRLF
    && cfg.quoting
    && cfg.doubleQuote
    && cfg.escape < 0
    && cfg.comment < 0
    && not cfg.normalizeQuotedNewlines
    && cfg.delimiter /= cfg.quote
    && cfg.delimiter /= 10
    && cfg.delimiter /= 13
    && cfg.quote /= 10
    && cfg.quote /= 13

type FlatScanOut =
  { pos :: Int
  , line :: Int
  , flatBytes :: Array Int
  , flatEnds :: Array Int
  , meta :: Array Int
  }

-- | Single-pass flat-arena scanner with pre-allocated L2-resident byte buffer,
-- | loop-invariant `scanLimit` (`wi <= p - startPos` guarantees `allBytes` never
-- | overflows while `k < scanLimit`), unified inline 4x bitmask-table scan+poke
-- | loop with zero re-loads on short fields, and direct `mode` transitions.
scanChunkFlat :: Array Int -> Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> FlatScanOut
scanChunkFlat input flags startPos endPos batchLimit delim qt baseOffset initLine = ST.run do
  let remBytes = endPos - startPos
  let wantCap = (batchLimit - startPos) + 2048
  let bytesCap = if remBytes < wantCap then remBytes else wantCap
  let scanLimit = startPos + bytesCap
  let limit4 = scanLimit - 3
  allBytes <- STArray.unsafeThaw (Array.replicate (if bytesCap > 0 then bytesCap else 1) 0)
  allEnds <- STArray.new
  rowMeta <- STArray.new
  pRef <- STRef.new (startPos + 0)
  kRef <- STRef.new 0
  rowStartPosRef <- STRef.new (startPos + 0)
  rowStartLineRef <- STRef.new (initLine + 0)
  lineRef <- STRef.new (initLine + 0)
  rowByteStartRef <- STRef.new 0
  wiRef <- STRef.new 0
  eiRef <- STRef.new 0
  -- mode: 0 = rowStart, 1 = unquotedField (flag bit 1), 2 = quotedField (flag bit 2), 3 = fallback, 4 = batchDone
  modeRef <- STRef.new 0
  ST.while
    ( do
        m <- STRef.read modeRef
        if m >= 3 then pure false
        else do
          p <- STRef.read pRef
          pure (p < scanLimit)
    ) do
    p <- STRef.read pRef
    mode <- STRef.read modeRef
    if mode == 0 then do
      let b0 = unsafePartial (Array.unsafeIndex input p) .&. 0xFF
      if b0 == 10 || (b0 == 13 && p + 1 < scanLimit) then do
        let adv =
              if b0 == 13 then
                if (unsafePartial (Array.unsafeIndex input (p + 1)) .&. 0xFF) == 10 then 2 else 1
              else 1
        let nextP = p + adv
        ln <- STRef.read lineRef
        _ <- STRef.write nextP pRef
        _ <- STRef.write (ln + 1) lineRef
        STRef.write (if nextP >= batchLimit then 4 else 0) modeRef
      else if b0 == 13 then do
        ln <- STRef.read lineRef
        _ <- STRef.write (p + 0) rowStartPosRef
        _ <- STRef.write (ln + 0) rowStartLineRef
        STRef.write 3 modeRef
      else do
        ln <- STRef.read lineRef
        wi <- STRef.read wiRef
        _ <- STRef.write (p + 0) rowStartPosRef
        _ <- STRef.write (ln + 0) rowStartLineRef
        _ <- STRef.write (wi + 0) rowByteStartRef
        if b0 == qt then do
          _ <- STRef.write (p + 1) pRef
          STRef.write 2 modeRef
        else
          STRef.write 1 modeRef
    else do
      wi <- STRef.read wiRef
      let wiOff = wi - p
      _ <- STRef.write (p + 0) kRef
      ST.while
        ( do
            k <- STRef.read kRef
            if k >= limit4 then pure false
            else do
              let c0 = unsafePartial (Array.unsafeIndex input k) .&. 0xFF
              let c1 = unsafePartial (Array.unsafeIndex input (k + 1)) .&. 0xFF
              let c2 = unsafePartial (Array.unsafeIndex input (k + 2)) .&. 0xFF
              let c3 = unsafePartial (Array.unsafeIndex input (k + 3)) .&. 0xFF
              let f0 = unsafePartial (Array.unsafeIndex flags c0)
              let f1 = unsafePartial (Array.unsafeIndex flags c1)
              let f2 = unsafePartial (Array.unsafeIndex flags c2)
              let f3 = unsafePartial (Array.unsafeIndex flags c3)
              let w = wiOff + k
              if (((f0 .|. f1 .|. f2 .|. f3) .&. mode) == 0) then do
                unsafePartial do
                  STArrayP.poke w c0 allBytes
                  STArrayP.poke (w + 1) c1 allBytes
                  STArrayP.poke (w + 2) c2 allBytes
                  STArrayP.poke (w + 3) c3 allBytes
                _ <- STRef.write (k + 4) kRef
                pure true
              else if (f0 .&. mode) /= 0 then pure false
              else do
                unsafePartial (STArrayP.poke w c0 allBytes)
                if (f1 .&. mode) /= 0 then do
                  _ <- STRef.write (k + 1) kRef
                  pure false
                else do
                  unsafePartial (STArrayP.poke (w + 1) c1 allBytes)
                  if (f2 .&. mode) /= 0 then do
                    _ <- STRef.write (k + 2) kRef
                    pure false
                  else do
                    unsafePartial (STArrayP.poke (w + 2) c2 allBytes)
                    _ <- STRef.write (k + 3) kRef
                    pure false
        )
        (STRef.read kRef)
      ST.while
        ( do
            k <- STRef.read kRef
            if k < limit4 || k >= scanLimit then pure false
            else do
              let c = unsafePartial (Array.unsafeIndex input k) .&. 0xFF
              if (unsafePartial (Array.unsafeIndex flags c) .&. mode) == 0 then do
                unsafePartial (STArrayP.poke (wiOff + k) c allBytes)
                _ <- STRef.write (k + 1) kRef
                pure true
              else pure false
        )
        (STRef.read kRef)
      fEnd <- STRef.read kRef
      if fEnd >= scanLimit then
        STRef.write 3 modeRef
      else do
        let wi1 = wi + (fEnd - p)
        termPos <-
          if mode == 1 then
            pure fEnd
          else do
            let b = unsafePartial (Array.unsafeIndex input fEnd) .&. 0xFF
            if b == qt then
              if fEnd + 1 >= scanLimit then do
                _ <- STRef.write 3 modeRef
                pure (-1)
              else if (unsafePartial (Array.unsafeIndex input (fEnd + 1)) .&. 0xFF) == qt then do
                unsafePartial (STArrayP.poke wi1 qt allBytes)
                _ <- STRef.write (wi1 + 1) wiRef
                _ <- STRef.write (fEnd + 2) pRef
                pure (-1)
              else
                pure (fEnd + 1)
            else if b == 10 then do
              unsafePartial (STArrayP.poke wi1 10 allBytes)
              _ <- STRef.write (wi1 + 1) wiRef
              ln <- STRef.read lineRef
              _ <- STRef.write (ln + 1) lineRef
              _ <- STRef.write (fEnd + 1) pRef
              pure (-1)
            else if fEnd + 1 < scanLimit then do
              let isCrLf = (unsafePartial (Array.unsafeIndex input (fEnd + 1)) .&. 0xFF) == 10
              let step = if isCrLf then 2 else 1
              unsafePartial (STArrayP.poke wi1 13 allBytes)
              _ <- if isCrLf then do
                unsafePartial (STArrayP.poke (wi1 + 1) 10 allBytes)
                pure 1
              else pure 0
              _ <- STRef.write (wi1 + step) wiRef
              ln <- STRef.read lineRef
              _ <- STRef.write (ln + 1) lineRef
              _ <- STRef.write (fEnd + step) pRef
              pure (-1)
            else do
              _ <- STRef.write 3 modeRef
              pure (-1)
        if termPos < 0 then
          pure 0
        else do
          let term = unsafePartial (Array.unsafeIndex input termPos) .&. 0xFF
          let isDelim = term == delim
          let isCR = term == 13 && termPos + 1 < scanLimit
          if isDelim || term == 10 || isCR then do
            _ <- STRef.write wi1 wiRef
            rbs <- STRef.read rowByteStartRef
            _ <- STArray.push (wi1 - rbs) allEnds
            ei <- STRef.read eiRef
            let nextEi = ei + 1
            _ <- STRef.write nextEi eiRef
            if isDelim then do
              let nextP = termPos + 1
              if nextP < scanLimit then
                if (unsafePartial (Array.unsafeIndex input nextP) .&. 0xFF) == qt then do
                  _ <- STRef.write (nextP + 1) pRef
                  STRef.write 2 modeRef
                else do
                  _ <- STRef.write nextP pRef
                  STRef.write 1 modeRef
              else do
                _ <- STRef.write nextP pRef
                STRef.write 1 modeRef
            else do
              let adv =
                    if isCR then
                      if (unsafePartial (Array.unsafeIndex input (termPos + 1)) .&. 0xFF) == 10 then 2 else 1
                    else 1
              let nextP = termPos + adv
              rsp <- STRef.read rowStartPosRef
              rsl <- STRef.read rowStartLineRef
              ln <- STRef.read lineRef
              _ <- STArray.push wi1 rowMeta
              _ <- STArray.push nextEi rowMeta
              _ <- STArray.push (baseOffset + rsp) rowMeta
              _ <- STArray.push rsl rowMeta
              _ <- STRef.write nextP pRef
              _ <- STRef.write (ln + 1) lineRef
              STRef.write (if nextP >= batchLimit then 4 else 0) modeRef
          else
            STRef.write 3 modeRef
  finalMode <- STRef.read modeRef
  fp <- STRef.read pRef
  frsp <- STRef.read rowStartPosRef
  fln <- STRef.read lineRef
  frsl <- STRef.read rowStartLineRef
  let finalPos = if finalMode == 0 || finalMode == 4 then fp else frsp
  let finalLine = if finalMode == 0 || finalMode == 4 then fln else frsl
  fb <- STArray.unsafeFreeze allBytes
  fe <- STArray.unsafeFreeze allEnds
  fm <- STArray.unsafeFreeze rowMeta
  pure { pos: finalPos, line: finalLine, flatBytes: fb, flatEnds: fe, meta: fm }

-- | Direct small-slice specialization for field-end arrays (1..8 columns), avoiding
-- | dynamic `Array.slice` closure dispatch (`FnOnce::call_once`) on typical CSV tables.
sliceEndsFast :: Array Int -> Int -> Int -> Array Int
sliceEndsFast arr s e =
  case e - s of
    1 ->
      [ unsafePartial (Array.unsafeIndex arr s) ]
    2 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      ]
    3 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      , unsafePartial (Array.unsafeIndex arr (s + 2))
      ]
    4 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      , unsafePartial (Array.unsafeIndex arr (s + 2))
      , unsafePartial (Array.unsafeIndex arr (s + 3))
      ]
    5 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      , unsafePartial (Array.unsafeIndex arr (s + 2))
      , unsafePartial (Array.unsafeIndex arr (s + 3))
      , unsafePartial (Array.unsafeIndex arr (s + 4))
      ]
    6 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      , unsafePartial (Array.unsafeIndex arr (s + 2))
      , unsafePartial (Array.unsafeIndex arr (s + 3))
      , unsafePartial (Array.unsafeIndex arr (s + 4))
      , unsafePartial (Array.unsafeIndex arr (s + 5))
      ]
    7 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      , unsafePartial (Array.unsafeIndex arr (s + 2))
      , unsafePartial (Array.unsafeIndex arr (s + 3))
      , unsafePartial (Array.unsafeIndex arr (s + 4))
      , unsafePartial (Array.unsafeIndex arr (s + 5))
      , unsafePartial (Array.unsafeIndex arr (s + 6))
      ]
    8 ->
      [ unsafePartial (Array.unsafeIndex arr s)
      , unsafePartial (Array.unsafeIndex arr (s + 1))
      , unsafePartial (Array.unsafeIndex arr (s + 2))
      , unsafePartial (Array.unsafeIndex arr (s + 3))
      , unsafePartial (Array.unsafeIndex arr (s + 4))
      , unsafePartial (Array.unsafeIndex arr (s + 5))
      , unsafePartial (Array.unsafeIndex arr (s + 6))
      , unsafePartial (Array.unsafeIndex arr (s + 7))
      ]
    _ ->
      Array.slice s e arr

-- | Append materialized `ByteRecord` slices from a flat batch arena into `out`.
appendBatchRecords
  :: forall r
   . STArray.STArray r ByteRecord
  -> Array Int
  -> Array Int
  -> Array Int
  -> Int
  -> ST.ST r Int
appendBatchRecords out flatBytes flatEnds meta initRecNum = do
  let nRows = Array.length meta / 4
  bStartRef <- STRef.new 0
  eStartRef <- STRef.new 0
  ST.for 0 nRows \r -> do
    let base = r * 4
    let bEnd = unsafePartial (Array.unsafeIndex meta base)
    let eEnd = unsafePartial (Array.unsafeIndex meta (base + 1))
    let pByte = unsafePartial (Array.unsafeIndex meta (base + 2))
    let pLine = unsafePartial (Array.unsafeIndex meta (base + 3))
    bStart <- STRef.read bStartRef
    eStart <- STRef.read eStartRef
    _ <- STArray.push
      { bytes: Array.slice bStart bEnd flatBytes
      , ends: sliceEndsFast flatEnds eStart eEnd
      , pos: { byte: pByte, line: pLine, record: initRecNum + r }
      }
      out
    _ <- STRef.write bEnd bStartRef
    STRef.write eEnd eStartRef
  pure nRows

-- | High-speed bulk standard CSV loop using L2-batched flat-arena scanning.
-- | Keeps the flat scratch buffer small (~64 KB) so it stays in CPU L2 cache and
-- | reuses TLS scratch storage without 16 MB reallocs or V8 Old-Space churn.
runFastStandard
  :: CoreConfig
  -> CoreState
  -> Array Int
  -> Int
  -> Int
  -> Either CsvError ChunkResult
runFastStandard cfg st0 input startPos endPos =
  let
    baseOffset = st0.byteOffset - startPos
    batchSize = 65536
    batchOut = ST.run do
      out <- STArray.new
      posRef <- STRef.new (startPos + 0)
      lineRef <- STRef.new (st0.line + 0)
      recRef <- STRef.new (st0.recordNum + 0)
      doneRef <- STRef.new 0
      ST.while
        ( do
            d <- STRef.read doneRef
            if d /= 0 then pure false
            else do
              p <- STRef.read posRef
              pure (p < endPos)
        ) do
        p <- STRef.read posRef
        ln <- STRef.read lineRef
        rn <- STRef.read recRef
        let bLim = if p + batchSize < endPos then p + batchSize else endPos
        let scan = scanChunkFlat input cfg.scanFlags p endPos bLim cfg.delimiter cfg.quote baseOffset ln
        nAdded <- appendBatchRecords out scan.flatBytes scan.flatEnds scan.meta rn
        _ <- STRef.write (rn + nAdded) recRef
        _ <- STRef.write (scan.line + 0) lineRef
        if scan.pos <= p || scan.pos < bLim then do
          _ <- STRef.write (scan.pos + 0) posRef
          STRef.write 1 doneRef
        else
          STRef.write (scan.pos + 0) posRef
      fp <- STRef.read posRef
      fln <- STRef.read lineRef
      frn <- STRef.read recRef
      recs <- STArray.unsafeFreeze out
      pure { pos: fp, line: fln, recordNum: frn, records: recs }
    midState =
      st0
        { dfaState = stStartRecord
        , byteOffset = baseOffset + batchOut.pos
        , line = batchOut.line
        , recordNum = batchOut.recordNum
        , recStartByte = baseOffset + batchOut.pos
        , recStartLine = batchOut.line
        , pendingBytes = []
        , pendingEnds = []
        , quotedPrevCR = false
        }
  in
    if batchOut.pos >= endPos then
      Right { state: midState, records: batchOut.records }
    else
      case runDfaTable false cfg midState input batchOut.pos endPos of
        Left err -> Left err
        Right tailRes ->
          Right
            { state: tailRes.state
            , records:
                if Array.length batchOut.records == 0 then tailRes.records
                else if Array.length tailRes.records == 0 then batchOut.records
                else batchOut.records <> tailRes.records
            }

-- | Feed a slice `[rawStart, rawEnd)` of a byte array through the streaming DFA
-- | without copying the input slice when BOM checking is already complete.
feedChunkSliceCore :: CoreConfig -> CoreState -> Array Int -> Int -> Int -> Either CsvError ChunkResult
feedChunkSliceCore cfg stInit rawChunk rawStart rawEnd =
  if stInit.dfaState == stEnd || rawStart >= rawEnd then
    Right { state: stInit, records: [] }
  else if not stInit.bomChecked then
    let
      rawSlice =
        if rawStart == 0 && rawEnd == Array.length rawChunk then rawChunk
        else Array.slice rawStart rawEnd rawChunk
      bomStep = stripBomStep stInit rawSlice
      st0 = bomStep.state
      input = bomStep.bytes
      len = Array.length input
    in
      if len == 0 then
        Right { state: st0, records: [] }
      else
        runSliceDispatch cfg st0 input 0 len
  else
    runSliceDispatch cfg stInit rawChunk rawStart rawEnd

runSliceDispatch :: CoreConfig -> CoreState -> Array Int -> Int -> Int -> Either CsvError ChunkResult
runSliceDispatch cfg st0 input startPos endPos =
  if not (isFastStandardConfig cfg) then
    case runDfaTable false cfg st0 input startPos endPos of
      Left err -> Left err
      Right r -> Right { state: r.state, records: r.records }
  else if st0.dfaState == stStartRecord && Array.length st0.pendingBytes == 0 then
    runFastStandard cfg st0 input startPos endPos
  else if st0.dfaState == stCRLF && Array.length st0.pendingBytes == 0 then
    -- Handle pending LF after a chunk-ending CR, then enter fast standard path
    let
      b0 = unsafePartial (Array.unsafeIndex input startPos) .&. 0xFF
      nextStart = if b0 == 10 then startPos + 1 else startPos
      nextSt =
        st0
          { dfaState = stStartRecord
          , byteOffset = if b0 == 10 then st0.byteOffset + 1 else st0.byteOffset
          }
    in
      if nextStart >= endPos then
        Right { state: nextSt, records: [] }
      else
        runFastStandard cfg nextSt input nextStart endPos
  else
    -- Finish only the single split record from the previous chunk in the DFA,
    -- then switch directly into the fast standard path for the rest of the chunk.
    case runDfaTable true cfg st0 input startPos endPos of
      Left err -> Left err
      Right r1 ->
        let
          nextPos = startPos + r1.consumed
        in
          if nextPos >= endPos || r1.state.dfaState == stEnd then
            Right { state: r1.state, records: r1.records }
          else
            case runSliceDispatch cfg r1.state input nextPos endPos of
              Left err -> Left err
              Right r2 ->
                Right
                  { state: r2.state
                  , records:
                      if Array.length r1.records == 0 then r2.records
                      else if Array.length r2.records == 0 then r1.records
                      else r1.records <> r2.records
                  }

-- | Feed an arbitrary byte chunk through the streaming DFA.
feedChunkCore :: CoreConfig -> CoreState -> Array Int -> Either CsvError ChunkResult
feedChunkCore cfg stInit rawChunk =
  feedChunkSliceCore cfg stInit rawChunk 0 (Array.length rawChunk)

type TableRunResult =
  { state :: CoreState
  , records :: Array ByteRecord
  , consumed :: Int
  }

-- | Compact table-driven ST DFA loop shared by both bulk chunk streaming
-- | (`stopAfterOne = false`) and single-record stepping (`stopAfterOne = true`).
-- | Keeps AST weight well under PBO's `maxHeuristicInlineWeight = 1200` so all
-- | backends flatten `ST.run`, unbox `STRef` registers, and emit native loops.
runDfaTable
  :: Boolean
  -> CoreConfig
  -> CoreState
  -> Array Int
  -> Int
  -> Int
  -> Either CsvError TableRunResult
runDfaTable stopAfterOne cfg st0 input startPos endPos =
  let
    classes = cfg.classes
    trans = cfg.trans
    baseOffset = st0.byteOffset - startPos
  in ST.run do
    initBytes <- STArray.thaw st0.pendingBytes
    recBytesRef <- STRef.new initBytes
    initEnds <- STArray.thaw st0.pendingEnds
    recEndsRef <- STRef.new initEnds
    recLenRef <- STRef.new (Array.length st0.pendingBytes)
    outRecords <- STArray.new

    posRef <- STRef.new startPos
    stateRef <- STRef.new (st0.dfaState + 0)
    lineRef <- STRef.new (st0.line + 0)
    recNumRef <- STRef.new (st0.recordNum + 0)
    recStartByteRef <- STRef.new (st0.recStartByte + 0)
    recStartLineRef <- STRef.new (st0.recStartLine + 0)
    qPrevCRRef <- STRef.new (st0.quotedPrevCR == true)
    stopRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe CsvError)

    let
      copyRun lo hi = do
        rb <- STRef.read recBytesRef
        ST.for lo hi \idx -> do
          _ <- STArray.push (unsafePartial (Array.unsafeIndex input idx) .&. 0xFF) rb
          pure unit
        n <- STRef.read recLenRef
        _ <- STRef.write (n + (hi - lo)) recLenRef
        pure unit

      emitRec = do
        re <- STRef.read recEndsRef
        n <- STRef.read recLenRef
        _ <- STArray.push n re
        rb <- STRef.read recBytesRef
        fb <- STArray.unsafeFreeze rb
        fe <- STArray.unsafeFreeze re
        sb <- STRef.read recStartByteRef
        sl <- STRef.read recStartLineRef
        rn <- STRef.read recNumRef
        _ <- STArray.push { bytes: fb, ends: fe, pos: { byte: sb, line: sl, record: rn } } outRecords
        _ <- STRef.write (rn + 1) recNumRef
        nb <- STArray.new
        ne <- STArray.new
        _ <- STRef.write nb recBytesRef
        _ <- STRef.write ne recEndsRef
        _ <- STRef.write 0 recLenRef
        if stopAfterOne then void (STRef.write true stopRef) else pure unit

      cond = do
        stopped <- STRef.read stopRef
        if stopped then pure false
        else do
          p <- STRef.read posRef
          pure (p < endPos)

    ST.while cond do
      p <- STRef.read posRef
      st <- STRef.read stateRef
      let b = unsafePartial (Array.unsafeIndex input p) .&. 0xFF
      let c = unsafePartial (Array.unsafeIndex classes b)
      let entry = unsafePartial (Array.unsafeIndex trans (st * numClasses + c))
      let act = entry .&. 15
      let nextSt = entry `zshr` 4

      if act == actUnquotedRun then do
        let runEnd = scanUnquotedRun input classes cfg.strictQuotes (p + 1) endPos
        copyRun p runEnd
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write runEnd posRef
        pure unit
      else if act == actQuotedByte then do
        if b == cfg.quote then do
          _ <- STRef.write false qPrevCRRef
          _ <- STRef.write stInEndQuote stateRef
          _ <- STRef.write (p + 1) posRef
          pure unit
        else if cfg.escape >= 0 && b == cfg.escape then do
          _ <- STRef.write false qPrevCRRef
          _ <- STRef.write stInEscapedQuote stateRef
          _ <- STRef.write (p + 1) posRef
          pure unit
        else if b == 13 || b == 10 || ((not cfg.isCRLF) && b == cfg.customTerm) then do
          prevCR <- STRef.read qPrevCRRef
          let incLine =
                if cfg.isCRLF then (b == 13 || (b == 10 && not prevCR))
                else b == cfg.customTerm
          if incLine then do
            ln <- STRef.read lineRef
            _ <- STRef.write (ln + 1) lineRef
            pure unit
          else pure unit
          _ <- STRef.write (b == 13) qPrevCRRef
          if not (b == 10 && prevCR && cfg.normalizeQuotedNewlines) then do
            rb <- STRef.read recBytesRef
            _ <- STArray.push (if b == 13 && cfg.normalizeQuotedNewlines then 10 else b) rb
            n <- STRef.read recLenRef
            _ <- STRef.write (n + 1) recLenRef
            pure unit
          else pure unit
          _ <- STRef.write (p + 1) posRef
          pure unit
        else do
          _ <- STRef.write false qPrevCRRef
          let runEnd = scanQuotedPlainRun input cfg.quote cfg.escape cfg.customTerm (p + 1) endPos
          copyRun p runEnd
          _ <- STRef.write runEnd posRef
          pure unit
      else if act == actFinishField then do
        re <- STRef.read recEndsRef
        n <- STRef.read recLenRef
        _ <- STArray.push n re
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actFinishRec then do
        emitRec
        ln <- STRef.read lineRef
        _ <- STRef.write (ln + 1) lineRef
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actStartUnquoted then do
        ln <- STRef.read lineRef
        _ <- STRef.write (baseOffset + p) recStartByteRef
        _ <- STRef.write ln recStartLineRef
        let runEnd = scanUnquotedRun input classes cfg.strictQuotes (p + 1) endPos
        copyRun p runEnd
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write runEnd posRef
        pure unit
      else if act == actStartQuote then do
        ln <- STRef.read lineRef
        _ <- STRef.write (baseOffset + p) recStartByteRef
        _ <- STRef.write ln recStartLineRef
        _ <- STRef.write false qPrevCRRef
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actStartDelim then do
        ln <- STRef.read lineRef
        _ <- STRef.write (baseOffset + p) recStartByteRef
        _ <- STRef.write ln recStartLineRef
        re <- STRef.read recEndsRef
        n <- STRef.read recLenRef
        _ <- STArray.push n re
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actSkip then do
        _ <- STRef.write false qPrevCRRef
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actSkipIncLine then do
        ln <- STRef.read lineRef
        _ <- STRef.write (ln + 1) lineRef
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actPushQuote then do
        rb <- STRef.read recBytesRef
        _ <- STArray.push cfg.quote rb
        n <- STRef.read recLenRef
        _ <- STRef.write (n + 1) recLenRef
        _ <- STRef.write false qPrevCRRef
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actRedispatchCR then do
        _ <- STRef.write nextSt stateRef
        pure unit
      else if act == actSkipComment then do
        let nextP = scanCommentRun input classes (p + 1) endPos
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write nextP posRef
        pure unit
      else if act == actEscapedByte then do
        let incLine = if cfg.isCRLF then (b == 13 || b == 10) else b == cfg.customTerm
        if incLine then do
          ln <- STRef.read lineRef
          _ <- STRef.write (ln + 1) lineRef
          pure unit
        else pure unit
        _ <- STRef.write (b == 13) qPrevCRRef
        let outB = if b == 13 && cfg.normalizeQuotedNewlines then 10 else b
        rb <- STRef.read recBytesRef
        _ <- STArray.push outB rb
        n <- STRef.read recLenRef
        _ <- STRef.write (n + 1) recLenRef
        _ <- STRef.write nextSt stateRef
        _ <- STRef.write (p + 1) posRef
        pure unit
      else if act == actErrBareQuote then do
        ln <- STRef.read lineRef
        rn <- STRef.read recNumRef
        _ <- STRef.write (Just (BareQuote { pos: { byte: baseOffset + p, line: ln, record: rn } })) errRef
        _ <- STRef.write true stopRef
        pure unit
      else if act == actErrTrailingQuote then do
        ln <- STRef.read lineRef
        rn <- STRef.read recNumRef
        _ <- STRef.write (Just (TrailingAfterQuote { pos: { byte: baseOffset + p, line: ln, record: rn } })) errRef
        _ <- STRef.write true stopRef
        pure unit
      else do
        _ <- STRef.write true stopRef
        pure unit

    finalErr <- STRef.read errRef
    case finalErr of
      Just err -> pure (Left err)
      Nothing -> do
        finalPos <- STRef.read posRef
        finalState <- STRef.read stateRef
        finalLine <- STRef.read lineRef
        finalRecNum <- STRef.read recNumRef
        finalStartByte <- STRef.read recStartByteRef
        finalStartLine <- STRef.read recStartLineRef
        finalQPrevCR <- STRef.read qPrevCRRef
        rb <- STRef.read recBytesRef
        re <- STRef.read recEndsRef
        pendingBytes <- STArray.unsafeFreeze rb
        pendingEnds <- STArray.unsafeFreeze re
        records <- STArray.unsafeFreeze outRecords
        pure $ Right
          { state:
              { dfaState: finalState
              , byteOffset: baseOffset + finalPos
              , line: finalLine
              , recordNum: finalRecNum
              , recStartByte: finalStartByte
              , recStartLine: finalStartLine
              , pendingBytes
              , pendingEnds
              , quotedPrevCR: finalQPrevCR
              , bomChecked: st0.bomChecked
              , bomBuf: st0.bomBuf
              }
          , records
          , consumed: finalPos - startPos
          }

-- | Signal EOF to the streaming DFA and flush any trailing partial record.
finishCore :: CoreConfig -> CoreState -> Either CsvError ChunkResult
finishCore cfg st0 =
  if st0.dfaState == stEnd then
    Right { state: st0, records: [] }
  else if (not st0.bomChecked) && Array.length st0.bomBuf > 0 then
    let
      flushedState = st0 { bomChecked = true, bomBuf = [] }
    in
      case runDfaTable false cfg flushedState st0.bomBuf 0 (Array.length st0.bomBuf) of
        Left err -> Left err
        Right r1 ->
          case finalizeEof cfg r1.state of
            Left err -> Left err
            Right r2 ->
              Right
                { state: r2.state
                , records:
                    if Array.length r1.records == 0 then r2.records
                    else if Array.length r2.records == 0 then r1.records
                    else r1.records <> r2.records
                }
  else
    finalizeEof cfg (st0 { bomChecked = true, bomBuf = [] })

finalizeEof :: CoreConfig -> CoreState -> Either CsvError ChunkResult
finalizeEof cfg st =
  let
    eofPos :: Position
    eofPos = { byte: st.byteOffset, line: st.line, record: st.recordNum }

    endState :: Int -> CoreState
    endState nextRecNum =
      st
        { dfaState = stEnd
        , recordNum = nextRecNum
        , pendingBytes = []
        , pendingEnds = []
        , quotedPrevCR = false
        }

    emitFinalRecord :: CoreState -> ChunkResult
    emitFinalRecord s =
      let
        finalEnds = Array.snoc s.pendingEnds (Array.length s.pendingBytes)
        rec =
          { bytes: s.pendingBytes
          , ends: finalEnds
          , pos: { byte: s.recStartByte, line: s.recStartLine, record: s.recordNum }
          }
      in
        { state: endState (s.recordNum + 1)
        , records: [ rec ]
        }
  in
    if st.dfaState == stStartRecord || st.dfaState == stInComment || st.dfaState == stCRLF || st.dfaState == stEnd then
      Right { state: endState st.recordNum, records: [] }
    else if st.dfaState == stStartField || st.dfaState == stInField || st.dfaState == stInEndQuote then
      Right (emitFinalRecord st)
    else if st.dfaState == stInQuotedField || st.dfaState == stInEscapedQuote then
      if cfg.strictQuotes then
        Left (UnclosedQuote { pos: eofPos })
      else
        Right (emitFinalRecord st)
    else
      Right { state: endState st.recordNum, records: [] }

-- | Low-level single-record stepping API mirroring `csv_core::Reader::read_record`.
-- | Pass an empty chunk `[]` to signal EOF.
readRecordStep
  :: CoreConfig
  -> CoreState
  -> Array Int
  -> Int
  -> { result :: ReadRecordResult, consumed :: Int, state :: CoreState }
readRecordStep cfg st0 input offset =
  let
    len = Array.length input
  in
    if len == 0 then
      case finishCore cfg st0 of
        Left err -> { result: ReadError err, consumed: 0, state: st0 { dfaState = stEnd } }
        Right res ->
          case Array.head res.records of
            Just rec -> { result: ReadRecord rec, consumed: 0, state: res.state }
            Nothing -> { result: ReadEnd, consumed: 0, state: res.state }
    else if offset >= len then
      { result: ReadInputEmpty, consumed: 0, state: st0 }
    else if st0.dfaState == stEnd then
      { result: ReadEnd, consumed: 0, state: st0 }
    else if not st0.bomChecked then
      let
        slice = Array.slice offset len input
        bom = stripBomStep st0 slice
        consumedBom = len - offset - Array.length bom.bytes
      in
        if Array.length bom.bytes == 0 then
          { result: ReadInputEmpty, consumed: len - offset, state: bom.state }
        else
          let
            sub = stepOneTable cfg bom.state bom.bytes 0 (Array.length bom.bytes)
          in
            case sub.result of
              ReadError _ -> sub { consumed = 0 }
              _ ->
                let
                  totalConsumed = consumedBom + sub.consumed
                in
                  sub { consumed = if totalConsumed < 0 then 0 else totalConsumed }
    else
      stepOneTable cfg st0 input offset len

stepOneTable
  :: CoreConfig
  -> CoreState
  -> Array Int
  -> Int
  -> Int
  -> { result :: ReadRecordResult, consumed :: Int, state :: CoreState }
stepOneTable cfg st0 input startPos endPos =
  case runDfaTable true cfg st0 input startPos endPos of
    Left err -> { result: ReadError err, consumed: 0, state: st0 { dfaState = stEnd } }
    Right r ->
      case Array.head r.records of
        Just rec -> { result: ReadRecord rec, consumed: r.consumed, state: r.state }
        Nothing ->
          if r.state.dfaState == stEnd then
            { result: ReadEnd, consumed: r.consumed, state: r.state }
          else
            { result: ReadInputEmpty, consumed: r.consumed, state: r.state }

-- | Parse an entire byte array in one shot through the core DFA.
parseAllCore :: ReaderConfig -> Array Int -> Either CsvError (Array ByteRecord)
parseAllCore cfg bytes =
  let
    coreCfg = mkCoreConfig cfg
    st0 = initialCoreState coreCfg
  in
    case feedChunkCore coreCfg st0 bytes of
      Left err -> Left err
      Right r1 ->
        case finishCore coreCfg r1.state of
          Left err -> Left err
          Right r2 ->
            Right
              ( if Array.length r2.records == 0 then r1.records
                else if Array.length r1.records == 0 then r2.records
                else r1.records <> r2.records
              )

-- | Flat zero-copy L2-cache-resident batch of parsed CSV records.
-- | All arrays are immutable after scanning (zero locks, full slice BCE):
-- | - `fieldStarts[fi] >= 0`: zero-copy slice in `rawBytes`
-- | - `fieldStarts[fi] < 0`: unescaped slice in `scratchBytes` at `-(s + 1)`
-- | - `fieldLens[fi]`: exact decoded byte length of field `fi`
-- | - `rowMeta`: 3 ints per row `[fieldEnd, posByte, posLine]`
type SpanBatch =
  { pos :: Int
  , line :: Int
  , rawBytes :: Array Int
  , scratchBytes :: Array Int
  , fieldStarts :: Array Int
  , fieldLens :: Array Int
  , rowMeta :: Array Int
  , initRecNum :: Int
  }

-- | Single-loop zero-copy L2-batched standard CSV scanner (supports both
-- | forgiving and strict RFC 4180 quoting, arbitrary `delim` and `qt`,
-- | CRLF/LF/CR, quoted newlines, and `""` unescaping).
-- | Uses ONE flat `ST.while (p < limit4)` loop with constant-step `p + 1..4`
-- | updates so `purust` hoists ONE pre-loop Slice BCE guard across the entire
-- | batch (zero inner `ST.while`, zero stack spills, 100% `get_unchecked`).
scanSpanBatch
  :: Array Int
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> SpanBatch
scanSpanBatch input flags startPos endPos batchLimit delim qt baseOffset initLine initRecNum = ST.run do
  let limit8 = endPos - 7
  scratchBytes <- STArray.new
  fieldStarts <- STArray.new
  fieldLens <- STArray.new
  rowMeta <- STArray.new
  pRef <- STRef.new (startPos + 0)
  fStartRef <- STRef.new (startPos + 0)
  segStartRef <- STRef.new (startPos + 0)
  rowStartPosRef <- STRef.new (startPos + 0)
  rowStartLineRef <- STRef.new (initLine + 0)
  lineRef <- STRef.new (initLine + 0)
  fiRef <- STRef.new 0
  swRef <- STRef.new 0
  -- mode: 1 = unquotedField, 2 = quotedField, 3 = fallback, 4 = rowStart (bit 2 always set in flags)
  modeRef <- STRef.new 4
  ST.while
    ( do
        p <- STRef.read pRef
        if p >= limit8 then pure false
        else do
          mode <- STRef.read modeRef
          let c0 = unsafePartial (Array.unsafeIndex input p) .&. 0xFF
          let c1 = unsafePartial (Array.unsafeIndex input (p + 1)) .&. 0xFF
          let c2 = unsafePartial (Array.unsafeIndex input (p + 2)) .&. 0xFF
          let c3 = unsafePartial (Array.unsafeIndex input (p + 3)) .&. 0xFF
          let f0 = unsafePartial (Array.unsafeIndex flags c0)
          let f1 = unsafePartial (Array.unsafeIndex flags c1)
          let f2 = unsafePartial (Array.unsafeIndex flags c2)
          let f3 = unsafePartial (Array.unsafeIndex flags c3)
          if (((f0 .|. f1 .|. f2 .|. f3) .&. mode) == 0) then do
            let c4 = unsafePartial (Array.unsafeIndex input (p + 4)) .&. 0xFF
            let c5 = unsafePartial (Array.unsafeIndex input (p + 5)) .&. 0xFF
            let c6 = unsafePartial (Array.unsafeIndex input (p + 6)) .&. 0xFF
            let c7 = unsafePartial (Array.unsafeIndex input (p + 7)) .&. 0xFF
            let f4 = unsafePartial (Array.unsafeIndex flags c4)
            let f5 = unsafePartial (Array.unsafeIndex flags c5)
            let f6 = unsafePartial (Array.unsafeIndex flags c6)
            let f7 = unsafePartial (Array.unsafeIndex flags c7)
            _ <-
              if (((f4 .|. f5 .|. f6 .|. f7) .&. mode) == 0) then STRef.write (p + 8) pRef
              else if ((f4 .&. mode) /= 0) then STRef.write (p + 4) pRef
              else if ((f5 .&. mode) /= 0) then STRef.write (p + 5) pRef
              else if ((f6 .&. mode) /= 0) then STRef.write (p + 6) pRef
              else STRef.write (p + 7) pRef
            pure true
          else if ((f0 .&. mode) == 0) then do
            _ <-
              if ((f1 .&. mode) /= 0) then STRef.write (p + 1) pRef
              else if ((f2 .&. mode) /= 0) then STRef.write (p + 2) pRef
              else STRef.write (p + 3) pRef
            pure true
          else if mode == 4 then
            if p >= batchLimit then pure false
            else if c0 == 10 || c0 == 13 then do
              ln <- STRef.read lineRef
              _ <- STRef.write (ln + 1) lineRef
              _ <- if c0 == 13 && c1 == 10 then STRef.write (p + 2) pRef else STRef.write (p + 1) pRef
              pure true
            else do
              ln <- STRef.read lineRef
              _ <- STRef.write (p + 0) rowStartPosRef
              _ <- STRef.write (ln + 0) rowStartLineRef
              if c0 == qt then do
                _ <- STRef.write (p + 1) fStartRef
                _ <- STRef.write (p + 1) segStartRef
                _ <- STRef.write 2 modeRef
                _ <- STRef.write (p + 1) pRef
                pure true
              else do
                _ <- STRef.write (p + 0) fStartRef
                _ <- STRef.write 1 modeRef
                pure true
          else if mode == 1 then
            if c0 == delim then do
              fs <- STRef.read fStartRef
              _ <- STArray.push (fs + 0) fieldStarts
              _ <- STArray.push (p - fs) fieldLens
              fi <- STRef.read fiRef
              _ <- STRef.write (fi + 1) fiRef
              if c1 == qt then do
                _ <- STRef.write (p + 2) fStartRef
                _ <- STRef.write (p + 2) segStartRef
                _ <- STRef.write 2 modeRef
                _ <- STRef.write (p + 2) pRef
                pure true
              else do
                _ <- STRef.write (p + 1) fStartRef
                _ <- STRef.write (p + 1) pRef
                pure true
            else if c0 == 10 || c0 == 13 then do
              fs <- STRef.read fStartRef
              _ <- STArray.push (fs + 0) fieldStarts
              _ <- STArray.push (p - fs) fieldLens
              fi <- STRef.read fiRef
              let nextFi = fi + 1
              _ <- STRef.write nextFi fiRef
              rsp <- STRef.read rowStartPosRef
              rsl <- STRef.read rowStartLineRef
              ln <- STRef.read lineRef
              _ <- STArray.push nextFi rowMeta
              _ <- STArray.push (baseOffset + rsp) rowMeta
              _ <- STArray.push rsl rowMeta
              _ <- STRef.write (ln + 1) lineRef
              _ <- STRef.write 4 modeRef
              _ <- if c0 == 13 && c1 == 10 then STRef.write (p + 2) pRef else STRef.write (p + 1) pRef
              pure true
            else do
              _ <- STRef.write 3 modeRef
              pure false
          else if c0 == qt then
            if c1 == qt then do
              fs <- STRef.read fStartRef
              seg <- STRef.read segStartRef
              sw <- STRef.read swRef
              let cpTo = p + 1
              ST.for seg cpTo \j -> do
                _ <- STArray.push (unsafePartial (Array.unsafeIndex input j) .&. 0xFF) scratchBytes
                pure unit
              _ <- STRef.write (sw + (cpTo - seg)) swRef
              _ <- if fs >= 0 then STRef.write (-(sw + 1)) fStartRef else pure fs
              _ <- STRef.write (p + 2) segStartRef
              _ <- STRef.write (p + 2) pRef
              pure true
            else if c1 == delim || c1 == 10 || c1 == 13 then do
              fs <- STRef.read fStartRef
              _ <- if fs >= 0 then do
                _ <- STArray.push (fs + 0) fieldStarts
                STArray.push (p - fs) fieldLens
              else do
                seg <- STRef.read segStartRef
                sw <- STRef.read swRef
                ST.for seg p \j -> do
                  _ <- STArray.push (unsafePartial (Array.unsafeIndex input j) .&. 0xFF) scratchBytes
                  pure unit
                let sw1 = sw + (p - seg)
                _ <- STRef.write sw1 swRef
                _ <- STArray.push (fs + 0) fieldStarts
                STArray.push (sw1 - (-(fs + 1))) fieldLens
              fi <- STRef.read fiRef
              let nextFi = fi + 1
              _ <- STRef.write nextFi fiRef
              if c1 == delim then
                if c2 == qt then do
                  _ <- STRef.write (p + 3) fStartRef
                  _ <- STRef.write (p + 3) segStartRef
                  _ <- STRef.write (p + 3) pRef
                  pure true
                else do
                  _ <- STRef.write (p + 2) fStartRef
                  _ <- STRef.write 1 modeRef
                  _ <- STRef.write (p + 2) pRef
                  pure true
              else do
                rsp <- STRef.read rowStartPosRef
                rsl <- STRef.read rowStartLineRef
                ln <- STRef.read lineRef
                _ <- STArray.push nextFi rowMeta
                _ <- STArray.push (baseOffset + rsp) rowMeta
                _ <- STArray.push rsl rowMeta
                _ <- STRef.write (ln + 1) lineRef
                _ <- STRef.write 4 modeRef
                _ <- if c1 == 13 && c2 == 10 then STRef.write (p + 3) pRef else STRef.write (p + 2) pRef
                pure true
            else do
              _ <- STRef.write 3 modeRef
              pure false
          else do
            ln <- STRef.read lineRef
            _ <- STRef.write (ln + 1) lineRef
            _ <- if c0 == 13 && c1 == 10 then STRef.write (p + 2) pRef else STRef.write (p + 1) pRef
            pure true
    )
    (pure unit)
  finalMode <- STRef.read modeRef
  fp <- STRef.read pRef
  frsp <- STRef.read rowStartPosRef
  fln <- STRef.read lineRef
  frsl <- STRef.read rowStartLineRef
  sb <- STArray.unsafeFreeze scratchBytes
  fsArr <- STArray.unsafeFreeze fieldStarts
  flArr <- STArray.unsafeFreeze fieldLens
  rm <- STArray.unsafeFreeze rowMeta
  pure
    { pos: if finalMode == 4 then fp else frsp
    , line: if finalMode == 4 then fln else frsl
    , rawBytes: input
    , scratchBytes: sb
    , fieldStarts: fsArr
    , fieldLens: flArr
    , rowMeta: rm
    , initRecNum
    }

-- | Pack an array of DFA-emitted `ByteRecord`s into a `SpanBatch` (all bytes in
-- | `scratchBytes` with negative start offsets) so fallback/general configs feed
-- | through the exact same batch pipeline.
byteRecordsToSpanBatch :: Array Int -> Int -> Int -> Int -> Array ByteRecord -> SpanBatch
byteRecordsToSpanBatch rawBytes pos line initRecNum recs = ST.run do
  let nRecs = Array.length recs
  scratch <- STArray.new
  fStarts <- STArray.new
  fLens <- STArray.new
  rMeta <- STArray.new
  swRef <- STRef.new 0
  fiRef <- STRef.new 0
  ST.for 0 nRecs \r -> do
    let rec = unsafePartial (Array.unsafeIndex recs r)
    let rBytes = rec.bytes
    let rEnds = rec.ends
    let nb = Array.length rBytes
    let nf = Array.length rEnds
    sw0 <- STRef.read swRef
    ST.for 0 nb \j -> do
      _ <- STArray.push (unsafePartial (Array.unsafeIndex rBytes j)) scratch
      pure unit
    _ <- STRef.write (sw0 + nb) swRef
    prevRef <- STRef.new 0
    ST.for 0 nf \i -> do
      prev <- STRef.read prevRef
      let e = unsafePartial (Array.unsafeIndex rEnds i)
      _ <- STArray.push (-(sw0 + prev + 1)) fStarts
      _ <- STArray.push (e - prev) fLens
      void (STRef.write e prevRef)
    fi <- STRef.read fiRef
    let nextFi = fi + nf
    _ <- STRef.write nextFi fiRef
    _ <- STArray.push nextFi rMeta
    _ <- STArray.push rec.pos.byte rMeta
    _ <- STArray.push rec.pos.line rMeta
    pure unit
  sb <- STArray.unsafeFreeze scratch
  fs <- STArray.unsafeFreeze fStarts
  fl <- STArray.unsafeFreeze fLens
  rm <- STArray.unsafeFreeze rMeta
  pure { pos, line, rawBytes, scratchBytes: sb, fieldStarts: fs, fieldLens: fl, rowMeta: rm, initRecNum }

-- | Stream-fold over L2-resident `SpanBatch`es for any `ReaderConfig`.
-- | Callback returns `false` to stop early.
foldCoreSpanBatches
  :: forall r
   . ReaderConfig
  -> Array Int
  -> (SpanBatch -> ST.ST r Boolean)
  -> ST.ST r (Either CsvError Unit)
foldCoreSpanBatches cfg rawBytes onBatch = do
  let coreCfg = mkCoreConfig cfg
  let totalLen = Array.length rawBytes
  let hasBom =
        coreCfg.stripBom
          && totalLen >= 3
          && (unsafePartial (Array.unsafeIndex rawBytes 0) .&. 0xFF) == 0xEF
          && (unsafePartial (Array.unsafeIndex rawBytes 1) .&. 0xFF) == 0xBB
          && (unsafePartial (Array.unsafeIndex rawBytes 2) .&. 0xFF) == 0xBF
  let startPos = if hasBom then 3 else 0
  let batchSize = 262144
  let
    stInit =
      (initialCoreState coreCfg)
        { byteOffset = startPos
        , recStartByte = startPos
        , bomChecked = true
        , bomBuf = []
        }

    runGeneral st0 pos =
      if pos >= totalLen then
        case finishCore coreCfg st0 of
          Left err -> pure (Left err)
          Right fin ->
            if Array.length fin.records == 0 then pure (Right unit)
            else do
              let b = byteRecordsToSpanBatch rawBytes totalLen fin.state.line st0.recordNum fin.records
              _ <- onBatch b
              pure (Right unit)
      else
        let
          end = if pos + 65536 < totalLen then pos + 65536 else totalLen
        in
          case runDfaTable false coreCfg st0 rawBytes pos end of
            Left err -> pure (Left err)
            Right r ->
              if Array.length r.records == 0 then
                runGeneral r.state end
              else do
                let b = byteRecordsToSpanBatch rawBytes end r.state.line st0.recordNum r.records
                keep <- onBatch b
                if keep then runGeneral r.state end else pure (Right unit)

    runFast st0 pos =
      if pos >= totalLen then
        case finishCore coreCfg st0 of
          Left err -> pure (Left err)
          Right fin ->
            if Array.length fin.records == 0 then pure (Right unit)
            else do
              let b = byteRecordsToSpanBatch rawBytes totalLen fin.state.line st0.recordNum fin.records
              _ <- onBatch b
              pure (Right unit)
      else if st0.dfaState == stStartRecord && Array.length st0.pendingBytes == 0 then do
        let bLim = if pos + batchSize < totalLen then pos + batchSize else totalLen
        let batch = scanSpanBatch rawBytes coreCfg.scanFlags pos totalLen bLim coreCfg.delimiter coreCfg.quote 0 st0.line st0.recordNum
        let nAdded = Array.length batch.rowMeta / 3
        keep <-
          if nAdded > 0 then onBatch batch
          else pure true
        if not keep then
          pure (Right unit)
        else
          let
            midSt =
              st0
                { dfaState = stStartRecord
                , byteOffset = batch.pos
                , line = batch.line
                , recordNum = st0.recordNum + nAdded
                , recStartByte = batch.pos
                , recStartLine = batch.line
                , pendingBytes = []
                , pendingEnds = []
                , quotedPrevCR = false
                }
          in
            if batch.pos >= totalLen then
              pure (Right unit)
            else if batch.pos >= bLim && batch.pos > pos then
              runFast midSt batch.pos
            else
              -- Handle the single exotic/EOF row in the general DFA, then resume fast batching
              case runDfaTable true coreCfg midSt rawBytes batch.pos totalLen of
                Left err -> pure (Left err)
                Right r1 ->
                  let
                    nextPos = batch.pos + r1.consumed
                  in
                    if Array.length r1.records == 0 then
                      runFast r1.state nextPos
                    else do
                      let fb = byteRecordsToSpanBatch rawBytes nextPos r1.state.line midSt.recordNum r1.records
                      keep1 <- onBatch fb
                      if keep1 then runFast r1.state nextPos else pure (Right unit)
      else if st0.dfaState == stCRLF && Array.length st0.pendingBytes == 0 then
        let
          b0 = unsafePartial (Array.unsafeIndex rawBytes pos) .&. 0xFF
          nextPos = if b0 == 10 then pos + 1 else pos
          nextSt =
            st0
              { dfaState = stStartRecord
              , byteOffset = if b0 == 10 then st0.byteOffset + 1 else st0.byteOffset
              }
        in
          runFast nextSt nextPos
      else
        case runDfaTable true coreCfg st0 rawBytes pos totalLen of
          Left err -> pure (Left err)
          Right r1 ->
            let
              nextPos = pos + r1.consumed
            in
              if Array.length r1.records == 0 then
                runFast r1.state nextPos
              else do
                let fb = byteRecordsToSpanBatch rawBytes nextPos r1.state.line st0.recordNum r1.records
                keep1 <- onBatch fb
                if keep1 then runFast r1.state nextPos else pure (Right unit)
  if startPos >= totalLen then
    pure (Right unit)
  else if isFastStandardConfig coreCfg then
    runFast stInit startPos
  else
    runGeneral stInit startPos

-- | Stream-fold over all records in `bytes` using zero-copy `RecordView`s,
-- | stopping early if `onRecord` returns `false`.
foldCoreRecordsWhileST
  :: forall r
   . ReaderConfig
  -> Array Int
  -> (RecordView -> ST.ST r Boolean)
  -> ST.ST r (Either CsvError Unit)
foldCoreRecordsWhileST cfg rawBytes onRecord =
  foldCoreSpanBatches cfg rawBytes \batch -> do
    let rm = batch.rowMeta
    let nRows = Array.length rm / 3
    rRef <- STRef.new 0
    fStartRef <- STRef.new 0
    keepRef <- STRef.new true
    ST.while
      ( do
          k <- STRef.read keepRef
          if not k then pure false
          else do
            r <- STRef.read rRef
            pure (r < nRows)
      ) do
      r <- STRef.read rRef
      fStart <- STRef.read fStartRef
      let base = r * 3
      let fEnd = unsafePartial (Array.unsafeIndex rm base)
      let pByte = unsafePartial (Array.unsafeIndex rm (base + 1))
      let pLine = unsafePartial (Array.unsafeIndex rm (base + 2))
      let view =
            { rawBytes: batch.rawBytes
            , scratchBytes: batch.scratchBytes
            , fieldStarts: batch.fieldStarts
            , fieldLens: batch.fieldLens
            , fieldOffset: fStart
            , numFields: fEnd - fStart
            , pos: { byte: pByte, line: pLine, record: batch.initRecNum + r }
            }
      keep <- onRecord view
      _ <- STRef.write fEnd fStartRef
      _ <- STRef.write (r + 1) rRef
      void (STRef.write keep keepRef)
    STRef.read keepRef

-- | Stream-fold over all records in `bytes` using zero-copy `RecordView`s.
foldCoreRecordsST
  :: forall r
   . ReaderConfig
  -> Array Int
  -> (RecordView -> ST.ST r Unit)
  -> ST.ST r (Either CsvError Unit)
foldCoreRecordsST cfg rawBytes onRecord =
  foldCoreRecordsWhileST cfg rawBytes \view -> do
    onRecord view
    pure true

type FastStatsOut =
  { pos :: Int
  , line :: Int
  , rows :: Int
  , fields :: Int
  , bytes :: Int
  }

-- | Zero-allocation register-resident single-loop standard CSV stats scanner.
-- | Supports arbitrary `delimiter`, `quote`, `strictQuotes` (both forgiving and
-- | strict RFC 4180), CRLF/LF/CR, quoted newlines, and `""` unescaping.
-- | Zero STArrays, zero heap allocations, zero function calls inside the loop,
-- | single pre-loop Slice BCE guard with adaptive 4+4 unrolling.
scanStandardStats
  :: Array Int
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> FastStatsOut
scanStandardStats input flags startPos endPos delim qt initLine = ST.run do
  let limit8 = endPos - 7
  pRef <- STRef.new startPos
  rowStartPosRef <- STRef.new startPos
  rowStartLineRef <- STRef.new initLine
  rowStartOvhRef <- STRef.new 0
  rowStartFieldsRef <- STRef.new 0
  lineRef <- STRef.new initLine
  rowsRef <- STRef.new 0
  fieldsRef <- STRef.new 0
  ovhRef <- STRef.new 0
  -- mode: 1 = unquotedField, 2 = quotedField, 3 = fallback, 4 = rowStart
  modeRef <- STRef.new 4
  ST.while
    ( do
        p <- STRef.read pRef
        if p >= limit8 then pure false
        else do
          mode <- STRef.read modeRef
          let c0 = unsafePartial (Array.unsafeIndex input p) .&. 0xFF
          let c1 = unsafePartial (Array.unsafeIndex input (p + 1)) .&. 0xFF
          let c2 = unsafePartial (Array.unsafeIndex input (p + 2)) .&. 0xFF
          let c3 = unsafePartial (Array.unsafeIndex input (p + 3)) .&. 0xFF
          let f0 = unsafePartial (Array.unsafeIndex flags c0)
          let f1 = unsafePartial (Array.unsafeIndex flags c1)
          let f2 = unsafePartial (Array.unsafeIndex flags c2)
          let f3 = unsafePartial (Array.unsafeIndex flags c3)
          if (((f0 .|. f1 .|. f2 .|. f3) .&. mode) == 0) then do
            let c4 = unsafePartial (Array.unsafeIndex input (p + 4)) .&. 0xFF
            let c5 = unsafePartial (Array.unsafeIndex input (p + 5)) .&. 0xFF
            let c6 = unsafePartial (Array.unsafeIndex input (p + 6)) .&. 0xFF
            let c7 = unsafePartial (Array.unsafeIndex input (p + 7)) .&. 0xFF
            let f4 = unsafePartial (Array.unsafeIndex flags c4)
            let f5 = unsafePartial (Array.unsafeIndex flags c5)
            let f6 = unsafePartial (Array.unsafeIndex flags c6)
            let f7 = unsafePartial (Array.unsafeIndex flags c7)
            _ <-
              if (((f4 .|. f5 .|. f6 .|. f7) .&. mode) == 0) then STRef.write (p + 8) pRef
              else if ((f4 .&. mode) /= 0) then STRef.write (p + 4) pRef
              else if ((f5 .&. mode) /= 0) then STRef.write (p + 5) pRef
              else if ((f6 .&. mode) /= 0) then STRef.write (p + 6) pRef
              else STRef.write (p + 7) pRef
            pure true
          else if ((f0 .&. mode) == 0) then do
            _ <-
              if ((f1 .&. mode) /= 0) then STRef.write (p + 1) pRef
              else if ((f2 .&. mode) /= 0) then STRef.write (p + 2) pRef
              else STRef.write (p + 3) pRef
            pure true
          else if mode == 4 then
            if c0 == 10 || c0 == 13 then do
              ln <- STRef.read lineRef
              ovh <- STRef.read ovhRef
              _ <- STRef.write (ln + 1) lineRef
              if c0 == 13 && c1 == 10 then do
                _ <- STRef.write (ovh + 2) ovhRef
                _ <- STRef.write (p + 2) pRef
                pure true
              else do
                _ <- STRef.write (ovh + 1) ovhRef
                _ <- STRef.write (p + 1) pRef
                pure true
            else do
              ln <- STRef.read lineRef
              ovh <- STRef.read ovhRef
              flds <- STRef.read fieldsRef
              _ <- STRef.write p rowStartPosRef
              _ <- STRef.write ln rowStartLineRef
              _ <- STRef.write ovh rowStartOvhRef
              _ <- STRef.write flds rowStartFieldsRef
              if c0 == qt then do
                _ <- STRef.write (ovh + 1) ovhRef
                _ <- STRef.write 2 modeRef
                _ <- STRef.write (p + 1) pRef
                pure true
              else do
                _ <- STRef.write 1 modeRef
                pure true
          else if mode == 1 then
            if c0 == delim then do
              flds <- STRef.read fieldsRef
              ovh <- STRef.read ovhRef
              _ <- STRef.write (flds + 1) fieldsRef
              if c1 == qt then do
                _ <- STRef.write (ovh + 2) ovhRef
                _ <- STRef.write 2 modeRef
                _ <- STRef.write (p + 2) pRef
                pure true
              else do
                _ <- STRef.write (ovh + 1) ovhRef
                _ <- STRef.write (p + 1) pRef
                pure true
            else if c0 == 10 || c0 == 13 then do
              flds <- STRef.read fieldsRef
              rws <- STRef.read rowsRef
              ln <- STRef.read lineRef
              ovh <- STRef.read ovhRef
              let nextFlds = flds + 1
              let nextLn = ln + 1
              _ <- STRef.write nextFlds fieldsRef
              _ <- STRef.write (rws + 1) rowsRef
              _ <- STRef.write nextLn lineRef
              if c0 == 13 && c1 == 10 then do
                let ovh1 = ovh + 2
                if c2 == 10 || c2 == 13 then do
                  _ <- STRef.write ovh1 ovhRef
                  _ <- STRef.write 4 modeRef
                  _ <- STRef.write (p + 2) pRef
                  pure true
                else do
                  _ <- STRef.write (p + 2) rowStartPosRef
                  _ <- STRef.write nextLn rowStartLineRef
                  _ <- STRef.write ovh1 rowStartOvhRef
                  _ <- STRef.write nextFlds rowStartFieldsRef
                  if c2 == qt then do
                    _ <- STRef.write (ovh1 + 1) ovhRef
                    _ <- STRef.write 2 modeRef
                    _ <- STRef.write (p + 3) pRef
                    pure true
                  else do
                    _ <- STRef.write ovh1 ovhRef
                    _ <- STRef.write (p + 2) pRef
                    pure true
              else do
                let ovh1 = ovh + 1
                if c1 == 10 || c1 == 13 then do
                  _ <- STRef.write ovh1 ovhRef
                  _ <- STRef.write 4 modeRef
                  _ <- STRef.write (p + 1) pRef
                  pure true
                else do
                  _ <- STRef.write (p + 1) rowStartPosRef
                  _ <- STRef.write nextLn rowStartLineRef
                  _ <- STRef.write ovh1 rowStartOvhRef
                  _ <- STRef.write nextFlds rowStartFieldsRef
                  if c1 == qt then do
                    _ <- STRef.write (ovh1 + 1) ovhRef
                    _ <- STRef.write 2 modeRef
                    _ <- STRef.write (p + 2) pRef
                    pure true
                  else do
                    _ <- STRef.write ovh1 ovhRef
                    _ <- STRef.write (p + 1) pRef
                    pure true
            else do
              _ <- STRef.write 3 modeRef
              pure false
          else if c0 == qt then
            if c1 == qt then do
              ovh <- STRef.read ovhRef
              _ <- STRef.write (ovh + 1) ovhRef
              _ <- STRef.write (p + 2) pRef
              pure true
            else if c1 == delim then do
              flds <- STRef.read fieldsRef
              ovh <- STRef.read ovhRef
              _ <- STRef.write (flds + 1) fieldsRef
              if c2 == qt then do
                _ <- STRef.write (ovh + 3) ovhRef
                _ <- STRef.write (p + 3) pRef
                pure true
              else do
                _ <- STRef.write (ovh + 2) ovhRef
                _ <- STRef.write 1 modeRef
                _ <- STRef.write (p + 2) pRef
                pure true
            else if c1 == 10 || c1 == 13 then do
              flds <- STRef.read fieldsRef
              rws <- STRef.read rowsRef
              ln <- STRef.read lineRef
              ovh <- STRef.read ovhRef
              _ <- STRef.write (flds + 1) fieldsRef
              _ <- STRef.write (rws + 1) rowsRef
              _ <- STRef.write (ln + 1) lineRef
              _ <- STRef.write 4 modeRef
              if c1 == 13 && c2 == 10 then do
                _ <- STRef.write (ovh + 3) ovhRef
                _ <- STRef.write (p + 3) pRef
                pure true
              else do
                _ <- STRef.write (ovh + 2) ovhRef
                _ <- STRef.write (p + 2) pRef
                pure true
            else do
              _ <- STRef.write 3 modeRef
              pure false
          else do
            ln <- STRef.read lineRef
            _ <- STRef.write (ln + 1) lineRef
            _ <- if c0 == 13 && c1 == 10 then STRef.write (p + 2) pRef else STRef.write (p + 1) pRef
            pure true
    )
    (pure unit)
  finalMode <- STRef.read modeRef
  fp <- STRef.read pRef
  frsp <- STRef.read rowStartPosRef
  fln <- STRef.read lineRef
  frsl <- STRef.read rowStartLineRef
  frows <- STRef.read rowsRef
  ffields <- STRef.read fieldsRef
  frsfields <- STRef.read rowStartFieldsRef
  fovh <- STRef.read ovhRef
  frsovh <- STRef.read rowStartOvhRef
  let clean = finalMode == 4
  let finalPos = if clean then fp else frsp
  let finalOvh = if clean then fovh else frsovh
  pure
    { pos: finalPos
    , line: if clean then fln else frsl
    , rows: frows
    , fields: if clean then ffields else frsfields
    , bytes: (finalPos - startPos) - finalOvh
    }

-- | Zero-allocation streaming core stats scan (`rows`, `fields`, exact decoded
-- | `bytes`) for any `ReaderConfig` (handles BOM, standard fast path, and exact
-- | general DFA fallback for comments, escapes, custom terminators, EOF, and errors).
foldCoreStats :: ReaderConfig -> Array Int -> Either CsvError CsvStreamStats
foldCoreStats cfg rawBytes =
  let
    coreCfg = mkCoreConfig cfg
    totalLen = Array.length rawBytes
    hasBom =
      coreCfg.stripBom
        && totalLen >= 3
        && (unsafePartial (Array.unsafeIndex rawBytes 0) .&. 0xFF) == 0xEF
        && (unsafePartial (Array.unsafeIndex rawBytes 1) .&. 0xFF) == 0xBB
        && (unsafePartial (Array.unsafeIndex rawBytes 2) .&. 0xFF) == 0xBF
    startPos = if hasBom then 3 else 0
    stInit =
      (initialCoreState coreCfg)
        { byteOffset = startPos
        , recStartByte = startPos
        , bomChecked = true
        , bomBuf = []
        }

    addRecs recs r0 f0 b0 =
      let
        n = Array.length recs
        loop i r f b =
          if i >= n then { rows: r, fields: f, bytes: b }
          else
            let rec = unsafePartial (Array.unsafeIndex recs i)
            in loop (i + 1) (r + 1) (f + Array.length rec.ends) (b + Array.length rec.bytes)
      in
        loop 0 r0 f0 b0

    runGeneral st0 pos r f b =
      if pos >= totalLen then
        case finishCore coreCfg st0 of
          Left err -> Left err
          Right fin -> Right (addRecs fin.records r f b)
      else
        let
          end = if pos + 65536 < totalLen then pos + 65536 else totalLen
        in
          case runDfaTable false coreCfg st0 rawBytes pos end of
            Left err -> Left err
            Right res ->
              let acc = addRecs res.records r f b
              in runGeneral res.state end acc.rows acc.fields acc.bytes

    runFast st0 pos r f b =
      if pos >= totalLen then
        case finishCore coreCfg st0 of
          Left err -> Left err
          Right fin -> Right (addRecs fin.records r f b)
      else if st0.dfaState == stStartRecord && Array.length st0.pendingBytes == 0 then
        let
          fs = scanStandardStats rawBytes coreCfg.scanFlags pos totalLen coreCfg.delimiter coreCfg.quote st0.line
          r1 = r + fs.rows
          f1 = f + fs.fields
          b1 = b + fs.bytes
          midSt =
            st0
              { dfaState = stStartRecord
              , byteOffset = fs.pos
              , line = fs.line
              , recordNum = st0.recordNum + fs.rows
              , recStartByte = fs.pos
              , recStartLine = fs.line
              , pendingBytes = []
              , pendingEnds = []
              , quotedPrevCR = false
              }
        in
          if fs.pos >= totalLen then
            Right { rows: r1, fields: f1, bytes: b1 }
          else
            case runDfaTable true coreCfg midSt rawBytes fs.pos totalLen of
              Left err -> Left err
              Right res ->
                let
                  acc = addRecs res.records r1 f1 b1
                  nextPos = fs.pos + res.consumed
                in
                  runFast res.state nextPos acc.rows acc.fields acc.bytes
      else if st0.dfaState == stCRLF && Array.length st0.pendingBytes == 0 then
        let
          b0 = unsafePartial (Array.unsafeIndex rawBytes pos) .&. 0xFF
          nextPos = if b0 == 10 then pos + 1 else pos
          nextSt =
            st0
              { dfaState = stStartRecord
              , byteOffset = if b0 == 10 then st0.byteOffset + 1 else st0.byteOffset
              }
        in
          runFast nextSt nextPos r f b
      else
        case runDfaTable true coreCfg st0 rawBytes pos totalLen of
          Left err -> Left err
          Right res ->
            let
              acc = addRecs res.records r f b
            in
              runFast res.state (pos + res.consumed) acc.rows acc.fields acc.bytes
  in
    if startPos >= totalLen then
      Right { rows: 0, fields: 0, bytes: 0 }
    else if isFastStandardConfig coreCfg then
      runFast stInit startPos 0 0 0
    else
      runGeneral stInit startPos 0 0 0
