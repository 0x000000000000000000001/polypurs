module Csv.Reader
  ( StreamReader
  , StreamResult
  , StringStreamResult
  , newStreamReader
  , readerHeaders
  , readerByteHeaders
  , feedChunk
  , feedChunkSlice
  , finishStream
  , feedStringChunk
  , finishStringStream
  , trimByteRecord
  , byteRecordToStrings
  , byteRecordsToStrings
  , parseBytes
  , parseBytesWithHeaders
  , parseString
  , parseWithHeaders
  , buildHeaderIndex
  , getFieldByName
  , recordToAssoc
  , recordToMap
  , parseHeaderMaps
  , parseBytesChunked
  , foldByteChunks
  , foldByteRecordsWhileST
  , foldByteRecordsST
  , foldByteSpanBatchesST
  , foldByteRecordStats
  , parseBytesViaFold
  , digestBytesStream
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Csv.Core (CoreConfig, CoreState, SpanBatch, feedChunkCore, feedChunkSliceCore, finishCore, foldCoreRecordsWhileST, foldCoreSpanBatches, foldCoreStats, initialCoreState, mkCoreConfig)
import Csv.Digest (fnv1a32Init, fnv1a32Step, hex32, recordViewDigestStep)
import Csv.Types
  ( ByteRecord
  , CsvError(..)
  , CsvStreamStats
  , HeaderIndex
  , ParsedWithHeaders
  , ReaderConfig
  , RecordView
  , StringRecord
  , Trim(..)
  , byteRecordFieldCount
  , recordViewToByteRecord
  , recordViewTotalBytes
  )
import Csv.Utf8 (decodeUtf8SliceStrict, encodeUtf8, trimAsciiSliceBounds)
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

-- | Stateful high-level streaming CSV reader supporting headers, flexible/strict
-- | column validation, whitespace trimming, and multi-chunk streaming.
type StreamReader =
  { config :: ReaderConfig
  , coreConfig :: CoreConfig
  , coreState :: CoreState
  , expectedFields :: Maybe Int
  , headers :: Maybe ByteRecord
  , seenFirstRecord :: Boolean
  }

type StreamResult =
  { reader :: StreamReader
  , records :: Array ByteRecord
  }

type StringStreamResult =
  { reader :: StreamReader
  , records :: Array StringRecord
  }

newStreamReader :: ReaderConfig -> StreamReader
newStreamReader config =
  let
    coreConfig = mkCoreConfig config
  in
    { config
    , coreConfig
    , coreState: initialCoreState coreConfig
    , expectedFields: Nothing
    , headers: Nothing
    , seenFirstRecord: false
    }

readerByteHeaders :: StreamReader -> Maybe ByteRecord
readerByteHeaders r = r.headers

readerHeaders :: StreamReader -> Either CsvError (Maybe StringRecord)
readerHeaders r =
  case r.headers of
    Nothing -> Right Nothing
    Just hdr ->
      case byteRecordToStrings hdr of
        Left err -> Left err
        Right strs -> Right (Just strs)

-- | Trim ASCII whitespace from every field in a `ByteRecord`.
trimByteRecord :: ByteRecord -> ByteRecord
trimByteRecord rec =
  let
    nFields = Array.length rec.ends
  in
    if nFields == 0 then
      rec
    else
      ST.run do
        outBytes <- STArray.new
        outEnds <- STArray.new
        srcStartRef <- STRef.new 0
        accLenRef <- STRef.new 0
        ST.for 0 nFields \fi -> do
          srcStart <- STRef.read srcStartRef
          accLen <- STRef.read accLenRef
          let srcEnd = unsafePartial (Array.unsafeIndex rec.ends fi)
          let bounds = trimAsciiSliceBounds rec.bytes srcStart srcEnd
          ST.for bounds.start bounds.end \idx -> do
            _ <- STArray.push (unsafePartial (Array.unsafeIndex rec.bytes idx)) outBytes
            pure unit
          let nextLen = accLen + (bounds.end - bounds.start)
          _ <- STArray.push nextLen outEnds
          _ <- STRef.write srcEnd srcStartRef
          _ <- STRef.write nextLen accLenRef
          pure unit
        bytes <- STArray.unsafeFreeze outBytes
        ends <- STArray.unsafeFreeze outEnds
        pure { bytes, ends, pos: rec.pos }

shouldTrimHeader :: Trim -> Boolean
shouldTrimHeader = case _ of
  TrimHeaders -> true
  TrimAll -> true
  _ -> false

shouldTrimField :: Trim -> Boolean
shouldTrimField = case _ of
  TrimFields -> true
  TrimAll -> true
  _ -> false

-- | Fast ST-backed header extraction, column-count validation, and trimming.
processRecordsFast :: StreamReader -> Array ByteRecord -> Either CsvError StreamResult
processRecordsFast rdr0 rawRecs =
  let
    n = Array.length rawRecs
  in
    if n == 0 then
      Right { reader: rdr0, records: [] }
    else
      let
        trimHdr = shouldTrimHeader rdr0.config.trim
        trimFld = shouldTrimField rdr0.config.trim

        -- Step 1: check first record (header / expected field count)
        step1 =
          if rdr0.seenFirstRecord then
            { startIdx: 0, reader: rdr0, firstOut: Nothing }
          else
            let
              raw0 = unsafePartial (Array.unsafeIndex rawRecs 0)
              fc0 = byteRecordFieldCount raw0
            in
              if rdr0.config.hasHeaders then
                let
                  hdr = if trimHdr then trimByteRecord raw0 else raw0
                in
                  { startIdx: 1
                  , reader:
                      rdr0
                        { headers = Just hdr
                        , seenFirstRecord = true
                        , expectedFields = Just fc0
                        }
                  , firstOut: Nothing
                  }
              else
                let
                  rec0 = if trimFld then trimByteRecord raw0 else raw0
                in
                  { startIdx: 1
                  , reader:
                      rdr0
                        { seenFirstRecord = true
                        , expectedFields = Just fc0
                        }
                  , firstOut: Just rec0
                  }

        expLen = case step1.reader.expectedFields of
          Just e -> e
          Nothing -> -1
        checkLen = (not rdr0.config.flexible) && expLen >= 0

        -- Step 2: validate all remaining records first (pure tail-recursive loop)
        findMismatch i =
          if i >= n then
            Nothing
          else
            let
              rec = unsafePartial (Array.unsafeIndex rawRecs i)
              fc = byteRecordFieldCount rec
            in
              if fc /= expLen then
                Just (UnequalLengths { expected: expLen, found: fc, pos: rec.pos })
              else
                findMismatch (i + 1)
      in
        case if checkLen then findMismatch step1.startIdx else Nothing of
          Just err -> Left err
          Nothing ->
            let
              -- Fast path: if no trimming, no header skipped, and already seenFirstRecord
              -- (or startIdx == 0), return rawRecs directly with zero copying!
              outRecs =
                if (not trimFld) && step1.startIdx == 0 then
                  rawRecs
                else if (not trimFld) && step1.startIdx == 1 && rdr0.config.hasHeaders then
                  Array.slice 1 n rawRecs
                else if (not trimFld) && step1.startIdx == 1 && (not rdr0.config.hasHeaders) then
                  rawRecs
                else
                  ST.run do
                    out <- STArray.new
                    case step1.firstOut of
                      Just r0 -> do
                        _ <- STArray.push r0 out
                        pure unit
                      Nothing -> pure unit
                    ST.for step1.startIdx n \i -> do
                      let r = unsafePartial (Array.unsafeIndex rawRecs i)
                      let r' = if trimFld then trimByteRecord r else r
                      _ <- STArray.push r' out
                      pure unit
                    STArray.unsafeFreeze out
            in
              Right { reader: step1.reader, records: outRecs }

-- | Feed a chunk of UTF-8 / raw bytes into the streaming reader.
feedChunk :: StreamReader -> Array Int -> Either CsvError StreamResult
feedChunk rdr chunk =
  case feedChunkCore rdr.coreConfig rdr.coreState chunk of
    Left err -> Left err
    Right coreRes ->
      processRecordsFast (rdr { coreState = coreRes.state }) coreRes.records

-- | Feed a slice `[start, end)` of a byte array into the streaming reader without copying.
feedChunkSlice :: StreamReader -> Array Int -> Int -> Int -> Either CsvError StreamResult
feedChunkSlice rdr bytes start end =
  case feedChunkSliceCore rdr.coreConfig rdr.coreState bytes start end of
    Left err -> Left err
    Right coreRes ->
      processRecordsFast (rdr { coreState = coreRes.state }) coreRes.records

-- | Signal EOF and flush any final record from the streaming reader.
finishStream :: StreamReader -> Either CsvError StreamResult
finishStream rdr =
  case finishCore rdr.coreConfig rdr.coreState of
    Left err -> Left err
    Right coreRes ->
      processRecordsFast (rdr { coreState = coreRes.state }) coreRes.records

-- | Decode a `ByteRecord` strictly into a `StringRecord` (validating RFC 3629 UTF-8
-- | in a single early-exiting pass).
byteRecordToStrings :: ByteRecord -> Either CsvError StringRecord
byteRecordToStrings rec =
  let
    nFields = Array.length rec.ends
  in
    if nFields == 0 then
      Right []
    else
      ST.run do
        out <- STArray.new
        idxRef <- STRef.new 0
        startRef <- STRef.new 0
        errRef <- STRef.new (Nothing :: Maybe CsvError)
        let
          cond = do
            err <- STRef.read errRef
            case err of
              Just _ -> pure false
              Nothing -> do
                i <- STRef.read idxRef
                pure (i < nFields)
        ST.while cond do
          i <- STRef.read idxRef
          s <- STRef.read startRef
          let e = unsafePartial (Array.unsafeIndex rec.ends i)
          case decodeUtf8SliceStrict rec.bytes s e of
            Left badAt -> do
              _ <- STRef.write (Just (Utf8Error { field: i, validUpTo: badAt, pos: rec.pos })) errRef
              pure unit
            Right str -> do
              _ <- STArray.push str out
              _ <- STRef.write e startRef
              _ <- STRef.write (i + 1) idxRef
              pure unit
        finalErr <- STRef.read errRef
        case finalErr of
          Just err -> pure (Left err)
          Nothing -> do
            arr <- STArray.unsafeFreeze out
            pure (Right arr)

-- | Decode an array of `ByteRecord`s strictly into `StringRecord`s, stopping at
-- | the first invalid UTF-8 field.
byteRecordsToStrings :: Array ByteRecord -> Either CsvError (Array StringRecord)
byteRecordsToStrings = decodeRecordsFast

decodeRecordsFast :: Array ByteRecord -> Either CsvError (Array StringRecord)
decodeRecordsFast recs =
  let
    n = Array.length recs
  in
    if n == 0 then
      Right []
    else
      ST.run do
        out <- STArray.new
        decodeLoop n recs out

decodeLoop
  :: forall r
   . Int
  -> Array ByteRecord
  -> STArray.STArray r StringRecord
  -> ST.ST r (Either CsvError (Array StringRecord))
decodeLoop n recs out = do
  idxRef <- STRef.new 0
  errRef <- STRef.new (Nothing :: Maybe CsvError)
  let
    cond = do
      e <- STRef.read errRef
      case e of
        Just _ -> pure false
        Nothing -> do
          i <- STRef.read idxRef
          pure (i < n)
  ST.while cond do
    i <- STRef.read idxRef
    case byteRecordToStrings (unsafePartial (Array.unsafeIndex recs i)) of
      Left err -> do
        _ <- STRef.write (Just err) errRef
        pure unit
      Right sr -> do
        _ <- STArray.push sr out
        _ <- STRef.write (i + 1) idxRef
        pure unit
  finalErr <- STRef.read errRef
  case finalErr of
    Just err -> pure (Left err)
    Nothing -> do
      arr <- STArray.unsafeFreeze out
      pure (Right arr)

-- | Feed a UTF-8 string chunk into the streaming reader and decode emitted records.
feedStringChunk :: StreamReader -> String -> Either CsvError StringStreamResult
feedStringChunk rdr s =
  case feedChunk rdr (encodeUtf8 s) of
    Left err -> Left err
    Right res ->
      case decodeRecordsFast res.records of
        Left err -> Left err
        Right strs -> Right { reader: res.reader, records: strs }

-- | Signal EOF and decode any final record into `StringRecord`s.
finishStringStream :: StreamReader -> Either CsvError StringStreamResult
finishStringStream rdr =
  case finishStream rdr of
    Left err -> Left err
    Right res ->
      case decodeRecordsFast res.records of
        Left err -> Left err
        Right strs -> Right { reader: res.reader, records: strs }

-- | Parse a complete byte array into `ByteRecord`s (respecting `hasHeaders`,
-- | `flexible`, `trim`, `comment`, `strictQuotes`, etc.).
parseBytes :: ReaderConfig -> Array Int -> Either CsvError (Array ByteRecord)
parseBytes cfg bytes =
  let
    r0 = newStreamReader cfg
  in
    case feedChunk r0 bytes of
      Left err -> Left err
      Right r1 ->
        case finishStream r1.reader of
          Left err -> Left err
          Right r2 ->
            Right
              ( if Array.length r2.records == 0 then r1.records
                else if Array.length r1.records == 0 then r2.records
                else r1.records <> r2.records
              )

-- | Parse bytes with `hasHeaders = true`, returning both header `ByteRecord` and rows.
parseBytesWithHeaders
  :: ReaderConfig
  -> Array Int
  -> Either CsvError { headers :: Maybe ByteRecord, records :: Array ByteRecord }
parseBytesWithHeaders cfg bytes =
  let
    r0 = newStreamReader (cfg { hasHeaders = true })
  in
    case feedChunk r0 bytes of
      Left err -> Left err
      Right r1 ->
        case finishStream r1.reader of
          Left err -> Left err
          Right r2 ->
            Right
              { headers: r2.reader.headers
              , records:
                  if Array.length r2.records == 0 then r1.records
                  else if Array.length r1.records == 0 then r2.records
                  else r1.records <> r2.records
              }

-- | Parse a complete UTF-8 string into `StringRecord`s.
parseString :: ReaderConfig -> String -> Either CsvError (Array StringRecord)
parseString cfg input =
  case parseBytes cfg (encodeUtf8 input) of
    Left err -> Left err
    Right recs -> decodeRecordsFast recs

-- | Parse a complete UTF-8 string with headers separated from data records.
parseWithHeaders :: ReaderConfig -> String -> Either CsvError ParsedWithHeaders
parseWithHeaders cfg input =
  case parseBytesWithHeaders cfg (encodeUtf8 input) of
    Left err -> Left err
    Right res ->
      let
        hdrResult = case res.headers of
          Nothing -> Right []
          Just h -> byteRecordToStrings h
      in
        case hdrResult of
          Left err -> Left err
          Right headers ->
            case decodeRecordsFast res.records of
              Left err -> Left err
              Right records -> Right { headers, records }

-- | Build an O(log H) lookup index from header names to column indices.
-- | When duplicate headers exist, the first column index is kept in `byName`.
buildHeaderIndex :: StringRecord -> HeaderIndex
buildHeaderIndex headers =
  let
    n = Array.length headers
    go i acc =
      if i >= n then acc
      else
        let
          name = unsafePartial (Array.unsafeIndex headers i)
          nextAcc =
            if Map.member name acc then acc
            else Map.insert name i acc
        in
          go (i + 1) nextAcc
  in
    { headers, byName: go 0 Map.empty }

-- | Look up a field value in a `StringRecord` by header column name.
getFieldByName :: HeaderIndex -> StringRecord -> String -> Maybe String
getFieldByName idx row colName =
  case Map.lookup colName idx.byName of
    Nothing -> Nothing
    Just i -> Array.index row i

-- | Zip headers with a row into ordered `(headerName, value)` pairs.
recordToAssoc :: StringRecord -> StringRecord -> Array (Tuple String String)
recordToAssoc headers row =
  let
    nh = Array.length headers
    nr = Array.length row
    n = if nh < nr then nh else nr
  in
    ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        let k = unsafePartial (Array.unsafeIndex headers i)
        let v = unsafePartial (Array.unsafeIndex row i)
        _ <- STArray.push (Tuple k v) out
        pure unit
      STArray.unsafeFreeze out

-- | Convert a row into a `Map String String` keyed by header name.
-- | When duplicate headers exist, the first column value is kept (matching `buildHeaderIndex`).
recordToMap :: StringRecord -> StringRecord -> Map String String
recordToMap headers row =
  let
    nh = Array.length headers
    nr = Array.length row
    n = if nh < nr then nh else nr
    go i acc =
      if i >= n then acc
      else
        let
          k = unsafePartial (Array.unsafeIndex headers i)
          v = unsafePartial (Array.unsafeIndex row i)
          nextAcc =
            if Map.member k acc then acc
            else Map.insert k v acc
        in
          go (i + 1) nextAcc
  in
    go 0 Map.empty

-- | Parse a CSV string with headers and return rows as `Map String String`.
parseHeaderMaps
  :: ReaderConfig
  -> String
  -> Either CsvError { headers :: StringRecord, rows :: Array (Map String String) }
parseHeaderMaps cfg input =
  case parseWithHeaders cfg input of
    Left err -> Left err
    Right parsed ->
      let
        rows = map (recordToMap parsed.headers) parsed.records
      in
        Right { headers: parsed.headers, rows }

-- | Parse a byte array by feeding fixed-size chunks of `chunkSize` bytes
-- | through `StreamReader` (useful for streaming tests and bounded-memory runs).
parseBytesChunked :: ReaderConfig -> Int -> Array Int -> Either CsvError (Array ByteRecord)
parseBytesChunked cfg rawChunkSize bytes =
  let
    chunkSize = if rawChunkSize <= 0 then 1 else rawChunkSize
    totalLen = Array.length bytes

    go offset rdr accChunks =
      if offset >= totalLen then
        case finishStream rdr of
          Left err -> Left err
          Right fin ->
            let
              allChunks =
                if Array.length fin.records == 0 then accChunks
                else Array.snoc accChunks fin.records
            in
              Right (Array.concat allChunks)
      else
        let
          end = if offset + chunkSize < totalLen then offset + chunkSize else totalLen
        in
          case feedChunkSlice rdr bytes offset end of
            Left err -> Left err
            Right res ->
              let
                nextAcc =
                  if Array.length res.records == 0 then accChunks
                  else Array.snoc accChunks res.records
              in
                go end res.reader nextAcc
  in
    go 0 (newStreamReader cfg) []

-- | Stream-fold over an input byte array in chunks of `chunkSize` bytes,
-- | invoking `step acc record` on each parsed `ByteRecord` without holding
-- | all records in memory simultaneously (O(chunkSize + recordSize) memory).
foldByteChunks
  :: forall a
   . ReaderConfig
  -> Int
  -> (a -> ByteRecord -> a)
  -> a
  -> Array Int
  -> Either CsvError a
foldByteChunks cfg rawChunkSize step initAcc bytes =
  let
    chunkSize = if rawChunkSize <= 0 then 1 else rawChunkSize
    totalLen = Array.length bytes

    foldArr acc recs =
      let
        n = Array.length recs
        loop i a =
          if i >= n then a
          else loop (i + 1) (step a (unsafePartial (Array.unsafeIndex recs i)))
      in
        loop 0 acc

    go offset rdr acc =
      if offset >= totalLen then
        case finishStream rdr of
          Left err -> Left err
          Right fin -> Right (foldArr acc fin.records)
      else
        let
          end = if offset + chunkSize < totalLen then offset + chunkSize else totalLen
        in
          case feedChunkSlice rdr bytes offset end of
            Left err -> Left err
            Right res ->
              go end res.reader (foldArr acc res.records)
  in
    go 0 (newStreamReader cfg) initAcc

-- | Trim ASCII whitespace from every field in a `RecordView` by tightening
-- | `(fieldStarts, fieldLens)` into compact trimmed slice bounds without copying bytes.
trimRecordView :: RecordView -> RecordView
trimRecordView view =
  let
    nf = view.numFields
    off = view.fieldOffset
    raw = view.rawBytes
    scratch = view.scratchBytes
    starts = view.fieldStarts
    lens = view.fieldLens
    trimmed = ST.run do
      outS <- STArray.new
      outL <- STArray.new
      ST.for 0 nf \i -> do
        let fi = off + i
        let s = unsafePartial (Array.unsafeIndex starts fi)
        let len = unsafePartial (Array.unsafeIndex lens fi)
        if len <= 0 then do
          _ <- STArray.push s outS
          _ <- STArray.push 0 outL
          pure unit
        else if s >= 0 then do
          let b = trimAsciiSliceBounds raw s (s + len)
          _ <- STArray.push b.start outS
          _ <- STArray.push (b.end - b.start) outL
          pure unit
        else do
          let base = -(s + 1)
          let b = trimAsciiSliceBounds scratch base (base + len)
          _ <- STArray.push (-(b.start + 1)) outS
          _ <- STArray.push (b.end - b.start) outL
          pure unit
      fs <- STArray.unsafeFreeze outS
      fl <- STArray.unsafeFreeze outL
      pure { fs, fl }
  in
    view
      { fieldStarts = trimmed.fs
      , fieldLens = trimmed.fl
      , fieldOffset = 0
      }

-- | High-level zero-allocation streaming record fold with full `ReaderConfig`
-- | semantics: header skipping (`hasHeaders`), strict/flexible column-count
-- | validation (`UnequalLengths`), and ASCII whitespace trimming (`trim`).
-- | Stops early as soon as `onRecord` returns `false` or a validation error occurs.
foldByteRecordsWhileST
  :: forall r
   . ReaderConfig
  -> Array Int
  -> (RecordView -> ST.ST r Boolean)
  -> ST.ST r (Either CsvError Unit)
foldByteRecordsWhileST cfg bytes onRecord = do
  let hasHdr = cfg.hasHeaders
  let flex = cfg.flexible
  let trimFld = shouldTrimField cfg.trim
  if (not hasHdr) && flex && (not trimFld) then
    foldCoreRecordsWhileST cfg bytes onRecord
  else do
    seenRef <- STRef.new false
    expRef <- STRef.new (-1)
    errRef <- STRef.new (Nothing :: Maybe CsvError)
    coreRes <- foldCoreRecordsWhileST cfg bytes \view -> do
      let nf = view.numFields
      seen <- STRef.read seenRef
      if not seen then do
        _ <- STRef.write true seenRef
        _ <- STRef.write nf expRef
        if hasHdr then
          pure true
        else
          onRecord (if trimFld then trimRecordView view else view)
      else do
        exp <- STRef.read expRef
        if (not flex) && nf /= exp then do
          _ <- STRef.write (Just (UnequalLengths { expected: exp, found: nf, pos: view.pos })) errRef
          pure false
        else
          onRecord (if trimFld then trimRecordView view else view)
    valErr <- STRef.read errRef
    case valErr of
      Just e -> pure (Left e)
      Nothing -> pure coreRes

-- | High-level zero-allocation streaming record fold over all records.
foldByteRecordsST
  :: forall r
   . ReaderConfig
  -> Array Int
  -> (RecordView -> ST.ST r Unit)
  -> ST.ST r (Either CsvError Unit)
foldByteRecordsST cfg bytes onRecord =
  foldByteRecordsWhileST cfg bytes \view -> do
    onRecord view
    pure true

-- | High-level L2-batched streaming record fold with full `ReaderConfig`
-- | semantics (`hasHeaders`, strict/flexible `UnequalLengths`, and `trim`).
-- | Yields flat zero-copy `SpanBatch`es containing every row's `rowMeta`,
-- | every field's `fieldStarts`/`fieldLens`, and unescaped `scratchBytes`.
foldByteSpanBatchesST
  :: forall r
   . ReaderConfig
  -> Array Int
  -> (SpanBatch -> ST.ST r Unit)
  -> ST.ST r (Either CsvError Unit)
foldByteSpanBatchesST cfg bytes onBatch = do
  let hasHdr = cfg.hasHeaders
  let flex = cfg.flexible
  let trimFld = shouldTrimField cfg.trim
  if (not hasHdr) && flex && (not trimFld) then
    foldCoreSpanBatches cfg bytes \batch -> do
      onBatch batch
      pure true
  else do
    seenRef <- STRef.new false
    expRef <- STRef.new (-1)
    errRef <- STRef.new (Nothing :: Maybe CsvError)
    coreRes <- foldCoreSpanBatches cfg bytes \batch -> do
      let rm = batch.rowMeta
      let nRows = Array.length rm / 3
      if nRows == 0 then pure true
      else do
        outFS <- STArray.new
        outFL <- STArray.new
        outRM <- STArray.new
        rRef <- STRef.new 0
        fStartRef <- STRef.new 0
        outFiRef <- STRef.new 0
        okRef <- STRef.new true
        ST.while
          ( do
              ok <- STRef.read okRef
              if not ok then pure false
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
          let nf = fEnd - fStart
          seen <- STRef.read seenRef
          keepRow <-
            if not seen then do
              _ <- STRef.write true seenRef
              _ <- STRef.write nf expRef
              pure (not hasHdr)
            else do
              exp <- STRef.read expRef
              if (not flex) && nf /= exp then do
                let pos = { byte: pByte, line: pLine, record: batch.initRecNum + r }
                _ <- STRef.write (Just (UnequalLengths { expected: exp, found: nf, pos })) errRef
                _ <- STRef.write false okRef
                pure false
              else pure true
          if keepRow then do
            ST.for fStart fEnd \fi -> do
              let s = unsafePartial (Array.unsafeIndex batch.fieldStarts fi)
              let l = unsafePartial (Array.unsafeIndex batch.fieldLens fi)
              if trimFld && l > 0 then
                if s >= 0 then do
                  let b = trimAsciiSliceBounds batch.rawBytes s (s + l)
                  _ <- STArray.push b.start outFS
                  _ <- STArray.push (b.end - b.start) outFL
                  pure unit
                else do
                  let off = -(s + 1)
                  let b = trimAsciiSliceBounds batch.scratchBytes off (off + l)
                  _ <- STArray.push (-(b.start + 1)) outFS
                  _ <- STArray.push (b.end - b.start) outFL
                  pure unit
              else do
                _ <- STArray.push s outFS
                _ <- STArray.push l outFL
                pure unit
            ofi <- STRef.read outFiRef
            let nextOfi = ofi + nf
            _ <- STRef.write nextOfi outFiRef
            _ <- STArray.push nextOfi outRM
            _ <- STArray.push pByte outRM
            _ <- STArray.push pLine outRM
            pure unit
          else pure unit
          _ <- STRef.write fEnd fStartRef
          void (STRef.write (r + 1) rRef)
        ok <- STRef.read okRef
        if not ok then pure false
        else do
          fs <- STArray.unsafeFreeze outFS
          fl <- STArray.unsafeFreeze outFL
          rmOut <- STArray.unsafeFreeze outRM
          if Array.length rmOut > 0 then
            onBatch (batch { fieldStarts = fs, fieldLens = fl, rowMeta = rmOut })
          else pure unit
          pure true
    valErr <- STRef.read errRef
    case valErr of
      Just e -> pure (Left e)
      Nothing -> pure coreRes

-- | Stream over all records in O(1) memory, accumulating exact `(rows, fields, bytes)`
-- | matching BurntSushi `rust-csv`'s `while rdr.read_byte_record(&mut rec)` loop.
foldByteRecordStats :: ReaderConfig -> Array Int -> Either CsvError CsvStreamStats
foldByteRecordStats cfg bytes =
  let
    hasHdr = cfg.hasHeaders
    flex = cfg.flexible
    trimFld = shouldTrimField cfg.trim
  in
    if (not hasHdr) && flex && (not trimFld) then
      foldCoreStats cfg bytes
    else
      ST.run do
        rowsRef <- STRef.new 0
        fieldsRef <- STRef.new 0
        bytesRef <- STRef.new 0
        res <- foldByteRecordsST cfg bytes \view -> do
          let nf = view.numFields
          let nb = recordViewTotalBytes view
          r <- STRef.read rowsRef
          f <- STRef.read fieldsRef
          b <- STRef.read bytesRef
          _ <- STRef.write (r + 1) rowsRef
          _ <- STRef.write (f + nf) fieldsRef
          _ <- STRef.write (b + nb) bytesRef
          pure unit
        case res of
          Left err -> pure (Left err)
          Right _ -> do
            rows <- STRef.read rowsRef
            fields <- STRef.read fieldsRef
            totalBytes <- STRef.read bytesRef
            pure (Right { rows, fields, bytes: totalBytes })

-- | Materialize all records via `foldByteRecordsST` (for equivalence verification
-- | against `parseBytes`).
parseBytesViaFold :: ReaderConfig -> Array Int -> Either CsvError (Array ByteRecord)
parseBytesViaFold cfg bytes = ST.run do
  out <- STArray.new
  res <- foldByteRecordsST cfg bytes \view -> do
    _ <- STArray.push (recordViewToByteRecord view) out
    pure unit
  case res of
    Left err -> pure (Left err)
    Right _ -> do
      recs <- STArray.unsafeFreeze out
      pure (Right recs)

-- | Compute exact streaming row/field/byte counts and full byte-for-byte structured
-- | FNV-1a digest in O(1) memory (matches `digestByteRecordsContent` bit-for-bit).
digestBytesStream
  :: ReaderConfig
  -> Array Int
  -> Either CsvError { rows :: Int, fields :: Int, bytes :: Int, digest :: String }
digestBytesStream cfg bytes = ST.run do
  rowsRef <- STRef.new 0
  fieldsRef <- STRef.new 0
  bytesRef <- STRef.new 0
  hashRef <- STRef.new fnv1a32Init
  res <- foldByteRecordsST cfg bytes \view -> do
    let nf = view.numFields
    let nb = recordViewTotalBytes view
    h0 <- STRef.read hashRef
    let h1 = recordViewDigestStep h0 view
    r <- STRef.read rowsRef
    f <- STRef.read fieldsRef
    b <- STRef.read bytesRef
    _ <- STRef.write (r + 1) rowsRef
    _ <- STRef.write (f + nf) fieldsRef
    _ <- STRef.write (b + nb) bytesRef
    _ <- STRef.write h1 hashRef
    pure unit
  case res of
    Left err -> pure (Left err)
    Right _ -> do
      rows <- STRef.read rowsRef
      fields <- STRef.read fieldsRef
      totalBytes <- STRef.read bytesRef
      h <- STRef.read hashRef
      pure (Right { rows, fields, bytes: totalBytes, digest: hex32 (fnv1a32Step h (rows .&. 0xFF)) })
