module Csv.Writer
  ( StreamWriter
  , WriteResult
  , newStreamWriter
  , writeByteRecord
  , writeStringRecord
  , writeHeaderMap
  , writeBytes
  , writeString
  , writeWithHeaders
  , writeByteRecords
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Csv.Types
  ( ByteRecord
  , CsvError(..)
  , Position
  , QuoteStyle(..)
  , StringRecord
  , WriteTerminator(..)
  , WriterConfig
  , byteRecordFields
  )
import Csv.Utf8 (decodeUtf8Lossy, encodeUtf8, isCsvNumberSlice)
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

-- | Stateful streaming CSV writer supporting RFC 4180 and BurntSushi `rust-csv`
-- | quoting policies, custom delimiters/terminators, and strict column validation.
type StreamWriter =
  { config :: WriterConfig
  , expectedFields :: Maybe Int
  , byteOffset :: Int
  , line :: Int
  , recordNum :: Int
  }

type WriteResult =
  { writer :: StreamWriter
  , chunk :: Array Int
  }

newStreamWriter :: WriterConfig -> StreamWriter
newStreamWriter config =
  { config
  , expectedFields: Nothing
  , byteOffset: 0
  , line: 1
  , recordNum: 0
  }

-- | Scan a field's bytes to determine whether `QuoteNecessary` requires quoting.
needsQuoteScan :: WriterConfig -> Int -> Int -> Array Int -> Boolean
needsQuoteScan cfg fieldIdx totalFields field =
  let
    len = Array.length field
    delim = cfg.delimiter .&. 0xFF
    qt = cfg.quote .&. 0xFF
    esc = cfg.escape .&. 0xFF
    cmt = case cfg.comment of
      Just b -> b .&. 0xFF
      Nothing -> -1
    customTerm = case cfg.terminator of
      WriteAny b -> b .&. 0xFF
      _ -> -1

    -- Rule 1 (rust-csv): a single-field record whose sole field is empty MUST be
    -- written as `""` so parsers do not skip it as an empty line!
    singleEmpty = totalFields == 1 && len == 0

    -- Rule 2: if comment char is configured and first field starts with it, quote!
    -- Nested `if` guards `unsafeIndex` against short-circuit Let-hoisting.
    startsWithComment =
      if fieldIdx == 0 && cmt >= 0 && len > 0 then
        (unsafePartial (Array.unsafeIndex field 0) .&. 0xFF) == cmt
      else
        false

    scan i =
      if i >= len then
        false
      else
        let
          b = unsafePartial (Array.unsafeIndex field i) .&. 0xFF
        in
          if b == delim || b == qt || b == 10 || b == 13 then
            true
          else if customTerm >= 0 && b == customTerm then
            true
          else if (not cfg.doubleQuote) && b == esc then
            true
          else
            scan (i + 1)
  in
    singleEmpty || startsWithComment || scan 0

shouldQuoteField :: WriterConfig -> Int -> Int -> Array Int -> Boolean
shouldQuoteField cfg fieldIdx totalFields field =
  case cfg.quoteStyle of
    QuoteAlways -> true
    QuoteNever -> false
    QuoteNecessary -> needsQuoteScan cfg fieldIdx totalFields field
    QuoteNonNumeric ->
      if needsQuoteScan cfg fieldIdx totalFields field then
        true
      else
        not (isCsvNumberSlice field 0 (Array.length field))

-- | Serialize one record (as byte fields) into an output byte array.
encodeByteRecord :: WriterConfig -> Array (Array Int) -> Array Int
encodeByteRecord cfg fields =
  let
    nFields = Array.length fields
    delim = cfg.delimiter .&. 0xFF
    qt = cfg.quote .&. 0xFF
    esc = cfg.escape .&. 0xFF
  in
    ST.run do
      out <- STArray.new
      ST.for 0 nFields \fi -> do
        if fi > 0 then do
          _ <- STArray.push delim out
          pure unit
        else
          pure unit
        let field = unsafePartial (Array.unsafeIndex fields fi)
        let flen = Array.length field
        let quoted = shouldQuoteField cfg fi nFields field
        if quoted then do
          _ <- STArray.push qt out
          ST.for 0 flen \bi -> do
            let b = unsafePartial (Array.unsafeIndex field bi) .&. 0xFF
            if b == qt then do
              if cfg.doubleQuote then do
                _ <- STArray.push qt out
                _ <- STArray.push qt out
                pure unit
              else do
                _ <- STArray.push esc out
                _ <- STArray.push qt out
                pure unit
            else if (not cfg.doubleQuote) && b == esc then do
              _ <- STArray.push esc out
              _ <- STArray.push esc out
              pure unit
            else do
              _ <- STArray.push b out
              pure unit
          _ <- STArray.push qt out
          pure unit
        else do
          ST.for 0 flen \bi -> do
            let b = unsafePartial (Array.unsafeIndex field bi) .&. 0xFF
            _ <- STArray.push b out
            pure unit
      -- Record terminator
      case cfg.terminator of
        WriteLF -> do
          _ <- STArray.push 10 out
          pure unit
        WriteCRLF -> do
          _ <- STArray.push 13 out
          _ <- STArray.push 10 out
          pure unit
        WriteCR -> do
          _ <- STArray.push 13 out
          pure unit
        WriteAny t -> do
          _ <- STArray.push (t .&. 0xFF) out
          pure unit
      STArray.unsafeFreeze out

-- | Count logical lines emitted in a serialized record chunk, matching the
-- | reader's line-counting rules (`CRLF`/`LF`/`CR` for standard terminators,
-- | exact byte matches for `WriteAny`).
countWrittenLines :: WriteTerminator -> Array Int -> Int
countWrittenLines term chunk =
  let
    len = Array.length chunk
  in
    case term of
      WriteAny t ->
        let
          tb = t .&. 0xFF
          go i acc =
            if i >= len then acc
            else
              let b = unsafePartial (Array.unsafeIndex chunk i)
              in go (i + 1) (if b == tb then acc + 1 else acc)
        in
          go 0 0
      _ ->
        let
          go i prevCR acc =
            if i >= len then acc
            else
              let b = unsafePartial (Array.unsafeIndex chunk i)
              in
                if b == 13 then go (i + 1) true (acc + 1)
                else if b == 10 then go (i + 1) false (if prevCR then acc else acc + 1)
                else go (i + 1) false acc
        in
          go 0 false 0

-- | Write a single byte-field record through a `StreamWriter`, enforcing strict
-- | field counts unless `flexible == true`.
writeByteRecord :: StreamWriter -> Array (Array Int) -> Either CsvError WriteResult
writeByteRecord wtr fields =
  let
    nFields = Array.length fields
    pos :: Position
    pos = { byte: wtr.byteOffset, line: wtr.line, record: wtr.recordNum }
  in
    case wtr.expectedFields of
      Just expLen | (not wtr.config.flexible) && nFields /= expLen ->
        Left (UnequalLengths { expected: expLen, found: nFields, pos })
      _ ->
        let
          chunk = encodeByteRecord wtr.config fields
          nextExp = case wtr.expectedFields of
            Just e -> Just e
            Nothing -> Just nFields
          deltaLines = countWrittenLines wtr.config.terminator chunk
        in
          Right
            { writer:
                wtr
                  { expectedFields = nextExp
                  , byteOffset = wtr.byteOffset + Array.length chunk
                  , line = wtr.line + deltaLines
                  , recordNum = wtr.recordNum + 1
                  }
            , chunk
            }

-- | Write a single string record through a `StreamWriter`.
writeStringRecord :: StreamWriter -> StringRecord -> Either CsvError WriteResult
writeStringRecord wtr fields =
  writeByteRecord wtr (map encodeUtf8 fields)

-- | Write a `Map String String` row ordered according to `headers` (missing keys
-- | emit empty strings).
writeHeaderMap
  :: StreamWriter
  -> StringRecord
  -> Map String String
  -> Either CsvError WriteResult
writeHeaderMap wtr headers row =
  let
    fields = map (\h -> case Map.lookup h row of
      Just v -> v
      Nothing -> ""
    ) headers
  in
    writeStringRecord wtr fields

-- | Serialize all byte-field records into one byte array.
-- | Tracks byte offset and line count identically to `StreamWriter.writeByteRecord`.
writeBytes :: WriterConfig -> Array (Array (Array Int)) -> Either CsvError (Array Int)
writeBytes cfg records =
  let
    n = Array.length records
  in
    if n == 0 then
      Right []
    else
      let
        expLen = Array.length (unsafePartial (Array.unsafeIndex records 0))
      in
        ST.run do
          out <- STArray.new
          idxRef <- STRef.new 0
          byteRef <- STRef.new 0
          lineRef <- STRef.new 1
          errRef <- STRef.new (Nothing :: Maybe CsvError)
          let
            cond = do
              err <- STRef.read errRef
              case err of
                Just _ -> pure false
                Nothing -> do
                  i <- STRef.read idxRef
                  pure (i < n)
          ST.while cond do
            ri <- STRef.read idxRef
            let rec = unsafePartial (Array.unsafeIndex records ri)
            let fc = Array.length rec
            if (not cfg.flexible) && fc /= expLen then do
              byteOff <- STRef.read byteRef
              ln <- STRef.read lineRef
              _ <- STRef.write
                (Just (UnequalLengths { expected: expLen, found: fc, pos: { byte: byteOff, line: ln, record: ri } }))
                errRef
              pure unit
            else do
              let chunk = encodeByteRecord cfg rec
              let clen = Array.length chunk
              ST.for 0 clen \ci -> do
                _ <- STArray.push (unsafePartial (Array.unsafeIndex chunk ci)) out
                pure unit
              if not cfg.flexible then do
                byteOff <- STRef.read byteRef
                ln <- STRef.read lineRef
                _ <- STRef.write (byteOff + clen) byteRef
                _ <- STRef.write (ln + countWrittenLines cfg.terminator chunk) lineRef
                pure unit
              else pure unit
              _ <- STRef.write (ri + 1) idxRef
              pure unit
          finalErr <- STRef.read errRef
          case finalErr of
            Just err -> pure (Left err)
            Nothing -> do
              arr <- STArray.unsafeFreeze out
              pure (Right arr)

-- | Serialize an array of `ByteRecord`s directly.
writeByteRecords :: WriterConfig -> Array ByteRecord -> Either CsvError (Array Int)
writeByteRecords cfg recs = writeBytes cfg (map byteRecordFields recs)

-- | Serialize string records into a UTF-8 CSV string.
writeString :: WriterConfig -> Array StringRecord -> Either CsvError String
writeString cfg records =
  case writeBytes cfg (map (map encodeUtf8) records) of
    Left err -> Left err
    Right bytes -> Right (decodeUtf8Lossy bytes)

-- | Serialize headers followed by string records into a UTF-8 CSV string.
writeWithHeaders :: WriterConfig -> StringRecord -> Array StringRecord -> Either CsvError String
writeWithHeaders cfg headers records =
  writeString cfg (Array.cons headers records)
