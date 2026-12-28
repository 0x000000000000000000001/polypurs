module Csv.Types
  ( Terminator(..)
  , WriteTerminator(..)
  , Trim(..)
  , QuoteStyle(..)
  , ReaderConfig
  , WriterConfig
  , Position
  , CsvError(..)
  , ByteRecord
  , RecordView
  , CsvStreamStats
  , StringRecord
  , HeaderIndex
  , ParsedWithHeaders
  , ReadRecordResult(..)
  , defaultReaderConfig
  , rfc4180ReaderConfig
  , defaultWriterConfig
  , rfc4180WriterConfig
  , initialPosition
  , byteRecordFieldCount
  , byteRecordField
  , byteRecordFields
  , byteRecordFromFields
  , emptyByteRecord
  , recordViewFieldCount
  , recordViewPos
  , recordViewFieldLen
  , recordViewTotalBytes
  , recordViewFieldBytes
  , recordViewToByteRecord
  , showCsvError
  ) where

import Prelude

import Data.Array as Array
import Data.Array.ST as STArray
import Data.Map (Map)
import Data.Maybe (Maybe(..))
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Partial.Unsafe (unsafePartial)

-- | Record terminator mode for reading CSV streams.
-- | CRLF recognizes `\r\n`, `\n`, and bare `\r` as record terminators
-- | (matching BurntSushi rust-csv `Terminator::CRLF`).
-- | `Any b` recognizes only the exact byte `b` as record terminator.
data Terminator
  = CRLF
  | Any Int

derive instance eqTerminator :: Eq Terminator

instance showTerminator :: Show Terminator where
  show CRLF = "CRLF"
  show (Any b) = "Any " <> show b

-- | Record terminator sequence emitted by the writer.
data WriteTerminator
  = WriteLF
  | WriteCRLF
  | WriteCR
  | WriteAny Int

derive instance eqWriteTerminator :: Eq WriteTerminator

instance showWriteTerminator :: Show WriteTerminator where
  show WriteLF = "WriteLF"
  show WriteCRLF = "WriteCRLF"
  show WriteCR = "WriteCR"
  show (WriteAny b) = "WriteAny " <> show b

-- | Whitespace trimming policy, matching BurntSushi rust-csv `Trim`.
data Trim
  = TrimNone
  | TrimHeaders
  | TrimFields
  | TrimAll

derive instance eqTrim :: Eq Trim

instance showTrim :: Show Trim where
  show TrimNone = "TrimNone"
  show TrimHeaders = "TrimHeaders"
  show TrimFields = "TrimFields"
  show TrimAll = "TrimAll"

-- | Quoting policy for CSV serialization, matching BurntSushi rust-csv `QuoteStyle`.
data QuoteStyle
  = QuoteNecessary
  | QuoteAlways
  | QuoteNonNumeric
  | QuoteNever

derive instance eqQuoteStyle :: Eq QuoteStyle

instance showQuoteStyle :: Show QuoteStyle where
  show QuoteNecessary = "QuoteNecessary"
  show QuoteAlways = "QuoteAlways"
  show QuoteNonNumeric = "QuoteNonNumeric"
  show QuoteNever = "QuoteNever"

-- | Reader configuration covering both BurntSushi `rust-csv` and strict RFC 4180.
type ReaderConfig =
  { delimiter :: Int
  , terminator :: Terminator
  , quote :: Int
  , escape :: Maybe Int
  , doubleQuote :: Boolean
  , quoting :: Boolean
  , comment :: Maybe Int
  , hasHeaders :: Boolean
  , flexible :: Boolean
  , trim :: Trim
  , strictQuotes :: Boolean
  , normalizeQuotedNewlines :: Boolean
  , stripBom :: Boolean
  }

-- | Writer configuration matching BurntSushi `rust-csv::WriterBuilder`.
type WriterConfig =
  { delimiter :: Int
  , terminator :: WriteTerminator
  , quote :: Int
  , escape :: Int
  , doubleQuote :: Boolean
  , quoteStyle :: QuoteStyle
  , flexible :: Boolean
  , comment :: Maybe Int
  }

-- | Stream position matching BurntSushi `csv::Position`.
-- | `byte` is 0-indexed byte offset, `line` is 1-indexed line number,
-- | `record` is 0-indexed record number.
type Position =
  { byte :: Int
  , line :: Int
  , record :: Int
  }

-- | Structured CSV errors with stream positions.
data CsvError
  = UnequalLengths { expected :: Int, found :: Int, pos :: Position }
  | Utf8Error { field :: Int, validUpTo :: Int, pos :: Position }
  | UnclosedQuote { pos :: Position }
  | BareQuote { pos :: Position }
  | TrailingAfterQuote { pos :: Position }
  | MissingHeader { name :: String }

derive instance eqCsvError :: Eq CsvError

instance showCsvErrorInst :: Show CsvError where
  show = showCsvError

showPos :: Position -> String
showPos p = "byte " <> show p.byte <> ", line " <> show p.line <> ", record " <> show p.record

showCsvError :: CsvError -> String
showCsvError = case _ of
  UnequalLengths r ->
    "CSV error (" <> showPos r.pos <> "): unequal lengths, expected "
      <> show r.expected
      <> " fields but found "
      <> show r.found
  Utf8Error r ->
    "CSV error (" <> showPos r.pos <> "): invalid UTF-8 in field "
      <> show r.field
      <> " at byte offset "
      <> show r.validUpTo
  UnclosedQuote r ->
    "CSV error (" <> showPos r.pos <> "): unclosed quoted field at EOF"
  BareQuote r ->
    "CSV error (" <> showPos r.pos <> "): bare quote in unquoted field"
  TrailingAfterQuote r ->
    "CSV error (" <> showPos r.pos <> "): unexpected character after closing quote"
  MissingHeader r ->
    "CSV error: missing header column " <> show r.name

-- | Contiguous flat byte representation of a parsed CSV record, mirroring
-- | BurntSushi `csv::ByteRecord`.
-- | Field `i` occupies `data[start .. end - 1]` where `start = if i == 0 then 0 else ends[i - 1]`
-- | and `end = ends[i]`.
type ByteRecord =
  { bytes :: Array Int
  , ends :: Array Int
  , pos :: Position
  }

-- | Zero-allocation immutable slice view of a single parsed CSV record backed
-- | by flat batch arrays, mirroring BurntSushi `csv::ByteRecord` buffer reuse
-- | with zero per-row heap allocation.
-- |
-- | Field `i` (`0 <= i < numFields`) is located at index `fi = fieldOffset + i`:
-- | - `fieldLens[fi]` is the exact decoded byte length of field `i`.
-- | - `s = fieldStarts[fi]` selects the backing buffer:
-- |   - `s >= 0`: zero-copy slice `rawBytes[s .. s + len - 1]`.
-- |   - `s < 0`: decoded slice `scratchBytes[-(s + 1) .. -(s + 1) + len - 1]`.
type RecordView =
  { rawBytes :: Array Int
  , scratchBytes :: Array Int
  , fieldStarts :: Array Int
  , fieldLens :: Array Int
  , fieldOffset :: Int
  , numFields :: Int
  , pos :: Position
  }

-- | Aggregate statistics produced by streaming CSV scans.
type CsvStreamStats =
  { rows :: Int
  , fields :: Int
  , bytes :: Int
  }

type StringRecord = Array String

type HeaderIndex =
  { headers :: StringRecord
  , byName :: Map String Int
  }

type ParsedWithHeaders =
  { headers :: StringRecord
  , records :: Array StringRecord
  }

-- | Low-level DFA result mirroring `csv_core::ReadRecordResult`.
data ReadRecordResult
  = ReadInputEmpty
  | ReadRecord ByteRecord
  | ReadEnd
  | ReadError CsvError

derive instance eqReadRecordResult :: Eq ReadRecordResult

-- | Default configuration matching BurntSushi `rust-csv::ReaderBuilder::new()`.
-- | Note: `hasHeaders` defaults to `false` here for direct record parsing;
-- | use `parseWithHeaders` or set `hasHeaders = true` for header-aware parsing.
defaultReaderConfig :: ReaderConfig
defaultReaderConfig =
  { delimiter: 44 -- ','
  , terminator: CRLF
  , quote: 34 -- '"'
  , escape: Nothing
  , doubleQuote: true
  , quoting: true
  , comment: Nothing
  , hasHeaders: false
  , flexible: false
  , trim: TrimNone
  , strictQuotes: false
  , normalizeQuotedNewlines: false
  , stripBom: false
  }

-- | Strict RFC 4180 reader configuration.
rfc4180ReaderConfig :: ReaderConfig
rfc4180ReaderConfig =
  defaultReaderConfig
    { strictQuotes = true
    , flexible = false
    }

-- | Default writer configuration matching BurntSushi `rust-csv::WriterBuilder::new()`.
defaultWriterConfig :: WriterConfig
defaultWriterConfig =
  { delimiter: 44 -- ','
  , terminator: WriteLF
  , quote: 34 -- '"'
  , escape: 92 -- '\\'
  , doubleQuote: true
  , quoteStyle: QuoteNecessary
  , flexible: false
  , comment: Nothing
  }

-- | RFC 4180 writer configuration (CRLF line endings).
rfc4180WriterConfig :: WriterConfig
rfc4180WriterConfig =
  defaultWriterConfig
    { terminator = WriteCRLF
    }

initialPosition :: Position
initialPosition = { byte: 0, line: 1, record: 0 }

emptyByteRecord :: Position -> ByteRecord
emptyByteRecord pos = { bytes: [], ends: [], pos }

byteRecordFieldCount :: ByteRecord -> Int
byteRecordFieldCount rec = Array.length rec.ends

-- | Extract field `idx` as a byte slice `Array Int`.
byteRecordField :: Int -> ByteRecord -> Maybe (Array Int)
byteRecordField idx rec =
  let
    n = Array.length rec.ends
  in
    if idx < 0 || idx >= n then
      Nothing
    else
      let
        start = if idx == 0 then 0 else unsafePartial (Array.unsafeIndex rec.ends (idx - 1))
        end = unsafePartial (Array.unsafeIndex rec.ends idx)
      in
        Just (Array.slice start end rec.bytes)

-- | Materialize all fields of a `ByteRecord` into `Array (Array Int)`.
byteRecordFields :: ByteRecord -> Array (Array Int)
byteRecordFields rec =
  let
    n = Array.length rec.ends
  in
    if n == 0 then
      []
    else
      ST.run do
        out <- STArray.new
        startRef <- STRef.new 0
        ST.for 0 n \i -> do
          start <- STRef.read startRef
          let end = unsafePartial (Array.unsafeIndex rec.ends i)
          _ <- STArray.push (Array.slice start end rec.bytes) out
          _ <- STRef.write end startRef
          pure unit
        STArray.unsafeFreeze out

-- | Build a contiguous `ByteRecord` from individual field byte arrays.
byteRecordFromFields :: Position -> Array (Array Int) -> ByteRecord
byteRecordFromFields pos fields =
  let
    n = Array.length fields
  in
    ST.run do
      bytesOut <- STArray.new
      endsOut <- STArray.new
      accRef <- STRef.new 0
      ST.for 0 n \i -> do
        let f = unsafePartial (Array.unsafeIndex fields i)
        let flen = Array.length f
        ST.for 0 flen \j -> do
          _ <- STArray.push (unsafePartial (Array.unsafeIndex f j)) bytesOut
          pure unit
        accLen <- STRef.read accRef
        let nextLen = accLen + flen
        _ <- STArray.push nextLen endsOut
        _ <- STRef.write nextLen accRef
        pure unit
      bytes <- STArray.unsafeFreeze bytesOut
      ends <- STArray.unsafeFreeze endsOut
      pure { bytes, ends, pos }

-- | Number of fields in a streamed `RecordView`.
recordViewFieldCount :: RecordView -> Int
recordViewFieldCount view = view.numFields

-- | Stream `Position` of a streamed `RecordView`.
recordViewPos :: RecordView -> Position
recordViewPos view = view.pos

-- | Decoded byte length of field `idx` in a streamed `RecordView`.
recordViewFieldLen :: Int -> RecordView -> Int
recordViewFieldLen idx view =
  unsafePartial (Array.unsafeIndex view.fieldLens (view.fieldOffset + idx))

-- | Total decoded byte count across all fields in a streamed `RecordView`.
recordViewTotalBytes :: RecordView -> Int
recordViewTotalBytes view = go view.fieldOffset (view.fieldOffset + view.numFields) 0
  where
  lens = view.fieldLens
  go i end acc =
    if i >= end then acc
    else go (i + 1) end (acc + unsafePartial (Array.unsafeIndex lens i))

-- | Extract the exact decoded bytes of field `idx` from a `RecordView`.
recordViewFieldBytes :: Int -> RecordView -> Array Int
recordViewFieldBytes idx view =
  let
    fi = view.fieldOffset + idx
    s = unsafePartial (Array.unsafeIndex view.fieldStarts fi)
    len = unsafePartial (Array.unsafeIndex view.fieldLens fi)
  in
    if len <= 0 then
      []
    else if s >= 0 then
      Array.slice s (s + len) view.rawBytes
    else
      let base = -(s + 1)
      in Array.slice base (base + len) view.scratchBytes

-- | Materialize an owned `ByteRecord` from a streamed `RecordView`.
recordViewToByteRecord :: RecordView -> ByteRecord
recordViewToByteRecord view =
  let
    nf = view.numFields
    off = view.fieldOffset
    raw = view.rawBytes
    scratch = view.scratchBytes
    starts = view.fieldStarts
    lens = view.fieldLens
  in
    ST.run do
      bytesOut <- STArray.new
      endsOut <- STArray.new
      accRef <- STRef.new 0
      ST.for 0 nf \i -> do
        let fi = off + i
        let s = unsafePartial (Array.unsafeIndex starts fi)
        let len = unsafePartial (Array.unsafeIndex lens fi)
        if len > 0 then
          if s >= 0 then
            ST.for s (s + len) \j -> do
              _ <- STArray.push (unsafePartial (Array.unsafeIndex raw j)) bytesOut
              pure unit
          else do
            let base = -(s + 1)
            ST.for base (base + len) \j -> do
              _ <- STArray.push (unsafePartial (Array.unsafeIndex scratch j)) bytesOut
              pure unit
        else
          pure unit
        acc <- STRef.read accRef
        let nextAcc = acc + len
        _ <- STArray.push nextAcc endsOut
        _ <- STRef.write nextAcc accRef
        pure unit
      bytes <- STArray.unsafeFreeze bytesOut
      ends <- STArray.unsafeFreeze endsOut
      pure { bytes, ends, pos: view.pos }
