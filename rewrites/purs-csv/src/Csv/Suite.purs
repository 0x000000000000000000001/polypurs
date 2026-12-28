module Csv.Suite
  ( SuiteSummary
  , runFullSuite
  , generateSyntheticCsvBytes
  ) where

import Prelude

import Control.Monad.ST as ST
import Csv.Core (initialCoreState, mkCoreConfig, parseAllCore, readRecordStep)
import Csv.Digest (adler32Bytes, adler32Update, digestByteRecords, digestStringRecords, fnv1a32Bytes, fnv1a32Init, fnv1a32Step, hex32)
import Csv.Reader
  ( buildHeaderIndex
  , byteRecordToStrings
  , byteRecordsToStrings
  , feedChunk
  , feedStringChunk
  , finishStream
  , finishStringStream
  , foldByteChunks
  , getFieldByName
  , newStreamReader
  , parseBytes
  , parseBytesChunked
  , parseHeaderMaps
  , parseString
  , parseWithHeaders
  , readerByteHeaders
  , readerHeaders
  , recordToAssoc
  , recordToMap
  )
import Csv.Types
  ( ByteRecord
  , CsvError(..)
  , QuoteStyle(..)
  , ReadRecordResult(..)
  , ReaderConfig
  , StringRecord
  , Terminator(..)
  , Trim(..)
  , WriteTerminator(..)
  , WriterConfig
  , byteRecordField
  , byteRecordFieldCount
  , byteRecordFields
  , byteRecordFromFields
  , defaultReaderConfig
  , defaultWriterConfig
  , emptyByteRecord
  , initialPosition
  , rfc4180ReaderConfig
  , rfc4180WriterConfig
  , showCsvError
  )
import Csv.Utf8 (decodeUtf8Strict, encodeUtf8, validateUtf8)
import Csv.Writer
  ( newStreamWriter
  , writeByteRecord
  , writeByteRecords
  , writeBytes
  , writeHeaderMap
  , writeString
  , writeStringRecord
  , writeWithHeaders
  )
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.^.), shl, zshr)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

type SuiteSummary =
  { total :: Int
  , passed :: Int
  , failed :: Int
  , failures :: Array String
  , digest :: String
  }

type CaseResult =
  { name :: String
  , ok :: Boolean
  , detail :: String
  , hash :: Int
  }

mkPass :: String -> Int -> CaseResult
mkPass name hash = { name, ok: true, detail: "", hash }

mkFail :: String -> String -> CaseResult
mkFail name detail = { name, ok: false, detail, hash: 0 }

expectParse :: String -> ReaderConfig -> String -> Array StringRecord -> CaseResult
expectParse name cfg input expected =
  case parseString cfg input of
    Left err -> mkFail name ("unexpected error: " <> showCsvError err)
    Right actual ->
      if actual == expected then
        mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 (digestStringRecords actual)))
      else
        mkFail name ("expected " <> show expected <> " but got " <> show actual)

expectParseBytes :: String -> ReaderConfig -> Array Int -> Array (Array (Array Int)) -> CaseResult
expectParseBytes name cfg input expected =
  case parseBytes cfg input of
    Left err -> mkFail name ("unexpected error: " <> showCsvError err)
    Right recs ->
      let
        actual = map byteRecordFields recs
      in
        if actual == expected then
          mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 (digestByteRecords recs)))
        else
          mkFail name ("expected " <> show expected <> " but got " <> show actual)

expectParseError :: String -> ReaderConfig -> String -> (CsvError -> Boolean) -> CaseResult
expectParseError name cfg input pred =
  case parseString cfg input of
    Right rows -> mkFail name ("expected error, got " <> show rows)
    Left err ->
      if pred err then
        mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 (showCsvError err)))
      else
        mkFail name ("wrong error: " <> showCsvError err)

expectParseBytesError :: String -> ReaderConfig -> Array Int -> (CsvError -> Boolean) -> CaseResult
expectParseBytesError name cfg input pred =
  case parseBytes cfg input of
    Right recs ->
      case decodeAll recs of
        Right n -> mkFail name ("expected error, got " <> show n <> " valid rows")
        Left err ->
          if pred err then mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 (showCsvError err)))
          else mkFail name ("wrong decode error: " <> showCsvError err)
    Left err ->
      if pred err then mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 (showCsvError err)))
      else mkFail name ("wrong parse error: " <> showCsvError err)
  where
  decodeAll rs =
    let
      n = Array.length rs
      go i =
        if i >= n then Right n
        else case byteRecordToStrings (unsafePartial (Array.unsafeIndex rs i)) of
          Left e -> Left e
          Right _ -> go (i + 1)
    in
      go 0

expectWrite :: String -> WriterConfig -> Array StringRecord -> String -> CaseResult
expectWrite name cfg rows expected =
  case writeString cfg rows of
    Left err -> mkFail name ("unexpected write error: " <> showCsvError err)
    Right actual ->
      if actual == expected then
        mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 actual))
      else
        mkFail name ("expected " <> show expected <> " but got " <> show actual)

expectBool :: String -> Boolean -> String -> CaseResult
expectBool name cond msg =
  if cond then mkPass name (fnv1a32Bytes fnv1a32Init (encodeUtf8 name))
  else mkFail name msg

-- Helper to drive low-level `readRecordStep` API to EOF
readAllViaStep :: ReaderConfig -> Int -> Array Int -> Either CsvError (Array ByteRecord)
readAllViaStep cfg chunkSize bytes =
  let
    coreCfg = mkCoreConfig cfg
    totalLen = Array.length bytes
    cs = if chunkSize <= 0 then 1 else chunkSize

    drainChunk st chunk off acc =
      let
        step = readRecordStep coreCfg st chunk off
      in
        case step.result of
          ReadError err -> Left err
          ReadEnd -> Right { state: step.state, records: acc }
          ReadInputEmpty -> Right { state: step.state, records: acc }
          ReadRecord rec -> drainChunk step.state chunk (off + step.consumed) (Array.snoc acc rec)

    drainEof st acc =
      let
        step = readRecordStep coreCfg st [] 0
      in
        case step.result of
          ReadError err -> Left err
          ReadEnd -> Right acc
          ReadInputEmpty -> Right acc
          ReadRecord rec -> drainEof step.state (Array.snoc acc rec)

    go off st acc =
      if off >= totalLen then
        drainEof st acc
      else
        let
          end = if off + cs < totalLen then off + cs else totalLen
          chunk = Array.slice off end bytes
        in
          case drainChunk st chunk 0 acc of
            Left err -> Left err
            Right r -> go end r.state r.records
  in
    go 0 (initialCoreState coreCfg) []

-- | Section 1: RFC 4180 Core Conformance (20 cases)
rfc4180Cases :: Array CaseResult
rfc4180Cases =
  let
    flex = defaultReaderConfig { flexible = true }
    strict = rfc4180ReaderConfig
  in
    [ expectParse "rfc4180/01_single_field" defaultReaderConfig "hello" [ [ "hello" ] ]
    , expectParse "rfc4180/02_single_record_no_eol" defaultReaderConfig "a,b,c" [ [ "a", "b", "c" ] ]
    , expectParse "rfc4180/03_single_record_lf" defaultReaderConfig "a,b,c\n" [ [ "a", "b", "c" ] ]
    , expectParse "rfc4180/04_single_record_crlf" defaultReaderConfig "a,b,c\r\n" [ [ "a", "b", "c" ] ]
    , expectParse "rfc4180/05_single_record_cr" defaultReaderConfig "a,b,c\r" [ [ "a", "b", "c" ] ]
    , expectParse "rfc4180/06_multi_record_crlf" strict "aaa,bbb,ccc\r\nzzz,yyy,xxx\r\n"
        [ [ "aaa", "bbb", "ccc" ], [ "zzz", "yyy", "xxx" ] ]
    , expectParse "rfc4180/07_multi_record_no_final_crlf" strict "aaa,bbb,ccc\r\nzzz,yyy,xxx"
        [ [ "aaa", "bbb", "ccc" ], [ "zzz", "yyy", "xxx" ] ]
    , expectParse "rfc4180/08_mixed_eol" defaultReaderConfig "a,1\r\nb,2\nc,3\rd,4"
        [ [ "a", "1" ], [ "b", "2" ], [ "c", "3" ], [ "d", "4" ] ]
    , expectParse "rfc4180/09_quoted_simple" strict "\"aaa\",\"bbb\",\"ccc\"\r\nzzz,yyy,xxx"
        [ [ "aaa", "bbb", "ccc" ], [ "zzz", "yyy", "xxx" ] ]
    , expectParse "rfc4180/10_quoted_commas" strict "\"a,b\",\"c,d,e\",\"f\""
        [ [ "a,b", "c,d,e", "f" ] ]
    , expectParse "rfc4180/11_escaped_double_quote" strict "\"aaa\",\"b\"\"bb\",\"ccc\""
        [ [ "aaa", "b\"bb", "ccc" ] ]
    , expectParse "rfc4180/12_only_escaped_quote" strict "\"\"\"\"" [ [ "\"" ] ]
    , expectParse "rfc4180/13_two_escaped_quotes" strict "\"\"\"\"\"\"" [ [ "\"\"" ] ]
    , expectParse "rfc4180/14_consecutive_escaped_quotes" strict "\"a\"\"\"\"b\"" [ [ "a\"\"b" ] ]
    , expectParse "rfc4180/15_multiline_lf" strict "\"a\nb\",c\nd,\"e\nf\ng\""
        [ [ "a\nb", "c" ], [ "d", "e\nf\ng" ] ]
    , expectParse "rfc4180/16_multiline_crlf_preserved" strict "\"aaa\",\"b\r\nbb\",\"ccc\"\r\nzzz,yyy,xxx"
        [ [ "aaa", "b\r\nbb", "ccc" ], [ "zzz", "yyy", "xxx" ] ]
    , expectParse "rfc4180/17_multiline_cr_preserved" strict "\"a\rb\",c\r\nd,e"
        [ [ "a\rb", "c" ], [ "d", "e" ] ]
    , expectParse "rfc4180/18_spaces_preserved_unquoted" strict " a , b , c "
        [ [ " a ", " b ", " c " ] ]
    , expectParse "rfc4180/19_spaces_preserved_quoted" strict "\" a \",\" b \",\" c \""
        [ [ " a ", " b ", " c " ] ]
    , expectParse "rfc4180/20_rfc_example_headers" flex "field_name,field_name,field_name\r\naaa,bbb,ccc\r\nzzz,yyy,xxx\r\n"
        [ [ "field_name", "field_name", "field_name" ], [ "aaa", "bbb", "ccc" ], [ "zzz", "yyy", "xxx" ] ]
    ]

-- | Section 2: Empty Inputs, Empty Lines, Empty Fields & Trailing Delimiters (24 cases)
emptyCases :: Array CaseResult
emptyCases =
  let
    flex = defaultReaderConfig { flexible = true }
  in
    [ expectParse "empty/01_empty_string" defaultReaderConfig "" []
    , expectParse "empty/02_single_lf" defaultReaderConfig "\n" []
    , expectParse "empty/03_single_crlf" defaultReaderConfig "\r\n" []
    , expectParse "empty/04_single_cr" defaultReaderConfig "\r" []
    , expectParse "empty/05_many_blank_lines" defaultReaderConfig "\n\n\r\n\r\r\n\n" []
    , expectParse "empty/06_single_comma" defaultReaderConfig "," [ [ "", "" ] ]
    , expectParse "empty/07_comma_lf" defaultReaderConfig ",\n" [ [ "", "" ] ]
    , expectParse "empty/08_comma_crlf" defaultReaderConfig ",\r\n" [ [ "", "" ] ]
    , expectParse "empty/09_double_comma" defaultReaderConfig ",," [ [ "", "", "" ] ]
    , expectParse "empty/10_trailing_delim" defaultReaderConfig "a," [ [ "a", "" ] ]
    , expectParse "empty/11_leading_delim" defaultReaderConfig ",a" [ [ "", "a" ] ]
    , expectParse "empty/12_middle_empty" defaultReaderConfig "a,,b" [ [ "a", "", "b" ] ]
    , expectParse "empty/13_trailing_delim_multiline" defaultReaderConfig "a,b,\nc,d,\n"
        [ [ "a", "b", "" ], [ "c", "d", "" ] ]
    , expectParse "empty/14_empty_quoted_field" defaultReaderConfig "\"\"" [ [ "" ] ]
    , expectParse "empty/15_empty_quoted_field_lf" defaultReaderConfig "\"\"\n" [ [ "" ] ]
    , expectParse "empty/16_empty_quoted_then_val" defaultReaderConfig "\"\",a" [ [ "", "a" ] ]
    , expectParse "empty/17_val_then_empty_quoted" defaultReaderConfig "a,\"\"" [ [ "a", "" ] ]
    , expectParse "empty/18_two_empty_quoted" defaultReaderConfig "\"\",\"\"" [ [ "", "" ] ]
    , expectParse "empty/19_mixed_empty_quoted" defaultReaderConfig ",\"\",," [ [ "", "", "", "" ] ]
    , expectParse "empty/20_blank_line_between_rows_lf" defaultReaderConfig "a,b\n\nc,d\n"
        [ [ "a", "b" ], [ "c", "d" ] ]
    , expectParse "empty/21_blank_line_between_rows_crlf" defaultReaderConfig "a,b\r\n\r\nc,d\r\n"
        [ [ "a", "b" ], [ "c", "d" ] ]
    , expectParse "empty/22_blank_line_between_rows_cr" defaultReaderConfig "a,b\r\rc,d\r"
        [ [ "a", "b" ], [ "c", "d" ] ]
    , expectParse "empty/23_whitespace_only_line_is_record" flex "   \na,b\n"
        [ [ "   " ], [ "a", "b" ] ]
    , expectParse "empty/24_trailing_blank_lines" defaultReaderConfig "a,b\n\n\r\n\r"
        [ [ "a", "b" ] ]
    ]

-- | Section 3: Quoting, Escaping & Malformed Quotes (BurntSushi vs Strict) (28 cases)
quoteCases :: Array CaseResult
quoteCases =
  let
    forgiving = defaultReaderConfig { flexible = true }
    strict = rfc4180ReaderConfig
    noQuote = defaultReaderConfig { quoting = false, flexible = true }
    escOnly = defaultReaderConfig { doubleQuote = false, escape = Just 92, flexible = true }
    escStrict = rfc4180ReaderConfig { doubleQuote = false, escape = Just 92 }
    bothEsc = defaultReaderConfig { doubleQuote = true, escape = Just 92, flexible = true }
    singleQt = defaultReaderConfig { quote = 39, flexible = true }
  in
    [ expectParse "quotes/01_forgiving_bare_quote" forgiving "a\"b,c\"d" [ [ "a\"b", "c\"d" ] ]
    , expectParse "quotes/02_forgiving_multi_bare_quotes" forgiving "foo\"bar\"baz" [ [ "foo\"bar\"baz" ] ]
    , expectParse "quotes/03_forgiving_trailing_after_quote" forgiving "\"a\"b,c" [ [ "ab", "c" ] ]
    , expectParse "quotes/04_forgiving_trailing_quote_chain" forgiving "\"a\"b\"c" [ [ "ab\"c" ] ]
    , expectParse "quotes/05_forgiving_space_after_quote" forgiving "\"a\" ,b" [ [ "a ", "b" ] ]
    , expectParse "quotes/06_forgiving_space_before_quote" forgiving " \"a\",b" [ [ " \"a\"", "b" ] ]
    , expectParse "quotes/07_forgiving_empty_quote_trailing" forgiving "\"\"x" [ [ "x" ] ]
    , expectParse "quotes/08_forgiving_unclosed_eof" forgiving "\"abc" [ [ "abc" ] ]
    , expectParse "quotes/09_forgiving_unclosed_with_doubled" forgiving "\"abc\"\"" [ [ "abc\"" ] ]
    , expectParse "quotes/10_forgiving_unclosed_multiline" forgiving "a,\"b,c\nd,e" [ [ "a", "b,c\nd,e" ] ]
    , expectParse "quotes/11_forgiving_only_open_quote" forgiving "\"" [ [ "" ] ]
    , expectParse "quotes/12_forgiving_triple_quote" forgiving "\"\"\"" [ [ "\"" ] ]
    , expectParse "quotes/13_quoting_disabled_commas" noQuote "\"a,b\",c" [ [ "\"a", "b\"", "c" ] ]
    , expectParse "quotes/14_quoting_disabled_doubled" noQuote "\"a\"\"b\"" [ [ "\"a\"\"b\"" ] ]
    , expectParse "quotes/15_escape_backslash_quote" escOnly "\"he said \\\"hi\\\"\",ok"
        [ [ "he said \"hi\"", "ok" ] ]
    , expectParse "quotes/16_escape_backslash_backslash" escOnly "\"c:\\\\dir\\\\file\""
        [ [ "c:\\dir\\file" ] ]
    , expectParse "quotes/17_escape_backslash_delim" escOnly "\"a\\,b\",c" [ [ "a,b", "c" ] ]
    , expectParse "quotes/18_escape_ignored_in_unquoted" escOnly "a\\b,c\\d" [ [ "a\\b", "c\\d" ] ]
    , expectParse "quotes/19_escape_doubled_quote_disabled" escOnly "\"a\"\"b\"" [ [ "a\"b\"" ] ]
    , expectParse "quotes/19b_escape_doubled_quote_disabled_tail" escOnly "\"a\"\"b" [ [ "a\"b" ] ]
    , expectParse "quotes/20_escape_trailing_eof" escOnly "\"abc\\" [ [ "abc" ] ]
    , expectParse "quotes/21_both_double_and_escape" bothEsc "\"a\"\"b\\\"c\\\\d\"" [ [ "a\"b\"c\\d" ] ]
    , expectParse "quotes/22_single_quote_char" singleQt "'a,b','it''s','x\ny'" [ [ "a,b", "it's", "x\ny" ] ]
    , expectParseError "quotes/23_strict_bare_quote" strict "a\"b,c"
        (\e -> case e of
          BareQuote { pos } -> pos.byte == 1 && pos.line == 1 && pos.record == 0
          _ -> false)
    , expectParseError "quotes/24_strict_trailing_after_quote" strict "\"a\"b,c"
        (\e -> case e of
          TrailingAfterQuote { pos } -> pos.byte == 3 && pos.line == 1
          _ -> false)
    , expectParseError "quotes/25_strict_space_after_quote" strict "\"a\" ,b"
        (\e -> case e of
          TrailingAfterQuote _ -> true
          _ -> false)
    , expectParseError "quotes/26_strict_space_before_quote" strict " \"a\",b"
        (\e -> case e of
          BareQuote _ -> true
          _ -> false)
    , expectParseError "quotes/27_strict_unclosed_quote" strict "a,b\n\"unclosed,field"
        (\e -> case e of
          UnclosedQuote { pos } -> pos.line == 2 && pos.record == 1
          _ -> false)
    , expectParseError "quotes/28_strict_double_quote_disabled" escStrict "\"a\"\"b\""
        (\e -> case e of
          TrailingAfterQuote _ -> true
          _ -> false)
    ]

-- | Section 4: Custom Delimiters, Terminators & Quoted Newline Normalization (16 cases)
delimTermCases :: Array CaseResult
delimTermCases =
  let
    tsv = defaultReaderConfig { delimiter = 9 }
    semi = defaultReaderConfig { delimiter = 59 }
    pipe = defaultReaderConfig { delimiter = 124 }
    colon = defaultReaderConfig { delimiter = 58 }
    spaceD = defaultReaderConfig { delimiter = 32 }
    usRs = defaultReaderConfig { delimiter = 0x1F, terminator = Any 0x1E }
    lfOnly = defaultReaderConfig { terminator = Any 10 }
    crOnly = defaultReaderConfig { terminator = Any 13 }
    nulDelim = defaultReaderConfig { delimiter = 0 }
    nulTerm = defaultReaderConfig { terminator = Any 0 }
    pipeTerm = defaultReaderConfig { terminator = Any 124 }
    normOn = defaultReaderConfig { normalizeQuotedNewlines = true }
    normOff = defaultReaderConfig { normalizeQuotedNewlines = false }
  in
    [ expectParse "delim/01_tsv" tsv "a\tb\tc\n1\t\"2\t3\"\t4\n"
        [ [ "a", "b", "c" ], [ "1", "2\t3", "4" ] ]
    , expectParse "delim/02_semicolon" semi "a;b;c\n1;\"2;3\";4"
        [ [ "a", "b", "c" ], [ "1", "2;3", "4" ] ]
    , expectParse "delim/03_pipe" pipe "a|b|c\n1|\"2|3\"|4"
        [ [ "a", "b", "c" ], [ "1", "2|3", "4" ] ]
    , expectParse "delim/04_colon" colon "root:x:0:0\nbin:x:1:1"
        [ [ "root", "x", "0", "0" ], [ "bin", "x", "1", "1" ] ]
    , expectParse "delim/05_space" spaceD "a b \"c d\"\n1 2 3"
        [ [ "a", "b", "c d" ], [ "1", "2", "3" ] ]
    , expectParseBytes "delim/06_ascii_us_rs" usRs
        [ 97, 0x1F, 98, 0x1E, 99, 0x1F, 100, 0x1E ]
        [ [ [ 97 ], [ 98 ] ], [ [ 99 ], [ 100 ] ] ]
    , expectParse "delim/07_lf_only_preserves_cr" lfOnly "a\r,b\r\nc,d\n"
        [ [ "a\r", "b\r" ], [ "c", "d" ] ]
    , expectParse "delim/08_cr_only_preserves_lf" crOnly "a\n,b\rc,d\r"
        [ [ "a\n", "b" ], [ "c", "d" ] ]
    , expectParseBytes "delim/09_nul_delimiter" nulDelim
        [ 97, 0, 98, 10, 99, 0, 100 ]
        [ [ [ 97 ], [ 98 ] ], [ [ 99 ], [ 100 ] ] ]
    , expectParseBytes "delim/10_nul_terminator" nulTerm
        [ 97, 44, 98, 0, 99, 44, 100, 0 ]
        [ [ [ 97 ], [ 98 ] ], [ [ 99 ], [ 100 ] ] ]
    , expectParse "delim/11_pipe_terminator" pipeTerm "a,b|c,d|e,f"
        [ [ "a", "b" ], [ "c", "d" ], [ "e", "f" ] ]
    , expectParse "delim/12_pipe_terminator_embedded_lf" pipeTerm "a,b\nstill|c,d"
        [ [ "a", "b\nstill" ], [ "c", "d" ] ]
    , expectParse "delim/13_norm_quoted_crlf_on" normOn "\"a\r\nb\rc\nd\",x"
        [ [ "a\nb\nc\nd", "x" ] ]
    , expectParse "delim/14_norm_quoted_crlf_off" normOff "\"a\r\nb\rc\nd\",x"
        [ [ "a\r\nb\rc\nd", "x" ] ]
    , expectParse "delim/15_norm_quoted_consecutive_crlf" normOn "\"a\r\n\r\nb\""
        [ [ "a\n\nb" ] ]
    , expectParse "delim/16_norm_quoted_cr_cr" normOn "\"a\r\rb\""
        [ [ "a\n\nb" ] ]
    ]

-- | Section 5: Flexible vs Strict Field Counts & Error Positions (14 cases)
flexStrictCases :: Array CaseResult
flexStrictCases =
  let
    strict = defaultReaderConfig { flexible = false }
    flex = defaultReaderConfig { flexible = true }
    strictHdr = defaultReaderConfig { flexible = false, hasHeaders = true }
    flexHdr = defaultReaderConfig { flexible = true, hasHeaders = true }
  in
    [ expectParse "flex/01_strict_equal_ok" strict "a,b,c\n1,2,3\n4,5,6"
        [ [ "a", "b", "c" ], [ "1", "2", "3" ], [ "4", "5", "6" ] ]
    , expectParseError "flex/02_strict_short_row" strict "a,b,c\n1,2\n"
        (\e -> case e of
          UnequalLengths { expected, found, pos } ->
            expected == 3 && found == 2 && pos.line == 2 && pos.record == 1 && pos.byte == 6
          _ -> false)
    , expectParseError "flex/03_strict_long_row" strict "a,b\n1,2,3,4\n"
        (\e -> case e of
          UnequalLengths { expected, found, pos } ->
            expected == 2 && found == 4 && pos.line == 2 && pos.record == 1
          _ -> false)
    , expectParseError "flex/04_strict_row3_line_after_multiline" strict "a,\"b\nc\"\n1,2\n3,4,5"
        (\e -> case e of
          UnequalLengths { expected, found, pos } ->
            expected == 2 && found == 3 && pos.line == 4 && pos.record == 2
          _ -> false)
    , expectParseError "flex/05_strict_crlf_line_count" strict "a,b\r\n1,2\r\n3\r\n"
        (\e -> case e of
          UnequalLengths { expected, found, pos } ->
            expected == 2 && found == 1 && pos.line == 3 && pos.record == 2 && pos.byte == 10
          _ -> false)
    , expectParse "flex/06_flexible_ragged" flex "a\n1,2,3\nx,y\n1,2,3,4,5"
        [ [ "a" ], [ "1", "2", "3" ], [ "x", "y" ], [ "1", "2", "3", "4", "5" ] ]
    , expectParse "flex/07_flexible_trailing_comma" flex "a,b\n1,2,\n3"
        [ [ "a", "b" ], [ "1", "2", "" ], [ "3" ] ]
    , expectParse "flex/08_strict_hdr_only" strictHdr "h1,h2,h3\n" []
    , expectParse "flex/09_strict_hdr_empty" strictHdr "" []
    , expectParse "flex/10_strict_hdr_ok" strictHdr "h1,h2\n1,2\n3,4"
        [ [ "1", "2" ], [ "3", "4" ] ]
    , expectParseError "flex/11_strict_hdr_mismatch" strictHdr "h1,h2,h3\n1,2"
        (\e -> case e of
          UnequalLengths { expected, found, pos } ->
            expected == 3 && found == 2 && pos.line == 2 && pos.record == 1
          _ -> false)
    , expectParse "flex/12_flex_hdr_ragged" flexHdr "h1,h2\n1\n2,3,4"
        [ [ "1" ], [ "2", "3", "4" ] ]
    , expectBool "flex/13_parse_with_headers_struct"
        ( case parseWithHeaders strict "name,age\nAlice,30\nBob,25" of
            Right r -> r.headers == [ "name", "age" ] && r.records == [ [ "Alice", "30" ], [ "Bob", "25" ] ]
            Left _ -> false
        )
        "parseWithHeaders mismatch"
    , expectBool "flex/14_parse_with_headers_empty"
        ( case parseWithHeaders strict "" of
            Right r -> r.headers == [] && r.records == []
            Left _ -> false
        )
        "parseWithHeaders empty mismatch"
    ]

-- | Section 6: Comments (12 cases)
commentCases :: Array CaseResult
commentCases =
  let
    cmt = defaultReaderConfig { comment = Just 35 } -- '#'
    cmtPct = defaultReaderConfig { comment = Just 37 } -- '%'
  in
    [ expectParse "comment/01_leading" cmt "# header comment\na,b\n1,2\n"
        [ [ "a", "b" ], [ "1", "2" ] ]
    , expectParse "comment/02_multiple_leading" cmt "# c1\n# c2\r\n# c3\ra,b"
        [ [ "a", "b" ] ]
    , expectParse "comment/03_middle" cmt "a,b\n# skip me\nc,d"
        [ [ "a", "b" ], [ "c", "d" ] ]
    , expectParse "comment/04_trailing_no_eol" cmt "a,b\n# trailing"
        [ [ "a", "b" ] ]
    , expectParse "comment/05_only_comments" cmt "# one\n# two\r\n# three" []
    , expectParse "comment/06_unclosed_quote_in_comment" cmt "# \"unclosed,quote\na,b"
        [ [ "a", "b" ] ]
    , expectParse "comment/07_hash_in_second_field" cmt "a,#notcomment\nc,d"
        [ [ "a", "#notcomment" ], [ "c", "d" ] ]
    , expectParse "comment/08_hash_in_quoted_field" cmt "\"#quoted\n#still quoted\",b"
        [ [ "#quoted\n#still quoted", "b" ] ]
    , expectParse "comment/09_space_before_hash" cmt " #notcomment,b"
        [ [ " #notcomment", "b" ] ]
    , expectParse "comment/10_comment_before_header" (cmt { hasHeaders = true }) "# meta\nh1,h2\n1,2"
        [ [ "1", "2" ] ]
    , expectParse "comment/11_custom_percent" cmtPct "% comment\na,b\n% another\nc,d"
        [ [ "a", "b" ], [ "c", "d" ] ]
    , expectBool "comment/12_line_numbers_preserved"
        ( case parseBytes cmt (encodeUtf8 "# c1\n# c2\r\na,b\n# c3\nc,d") of
            Right recs ->
              case Array.index recs 0, Array.index recs 1 of
                Just r0, Just r1 -> r0.pos.line == 3 && r0.pos.record == 0 && r1.pos.line == 5 && r1.pos.record == 1
                _, _ -> false
            Left _ -> false
        )
        "comment line numbering mismatch"
    ]

-- | Section 7: Whitespace Trimming (14 cases)
trimCases :: Array CaseResult
trimCases =
  let
    tNone = defaultReaderConfig { hasHeaders = true, trim = TrimNone }
    tHdr = defaultReaderConfig { hasHeaders = true, trim = TrimHeaders }
    tFld = defaultReaderConfig { hasHeaders = true, trim = TrimFields }
    tAll = defaultReaderConfig { hasHeaders = true, trim = TrimAll }
    tFldNoHdr = defaultReaderConfig { hasHeaders = false, trim = TrimFields }
    tHdrNoHdr = defaultReaderConfig { hasHeaders = false, trim = TrimHeaders }
  in
    [ expectBool "trim/01_none"
        ( case parseWithHeaders tNone " a , b \n 1 , 2 " of
            Right r -> r.headers == [ " a ", " b " ] && r.records == [ [ " 1 ", " 2 " ] ]
            Left _ -> false
        )
        "TrimNone failed"
    , expectBool "trim/02_headers_only"
        ( case parseWithHeaders tHdr " a , b \n 1 , 2 " of
            Right r -> r.headers == [ "a", "b" ] && r.records == [ [ " 1 ", " 2 " ] ]
            Left _ -> false
        )
        "TrimHeaders failed"
    , expectBool "trim/03_fields_only"
        ( case parseWithHeaders tFld " a , b \n 1 , 2 " of
            Right r -> r.headers == [ " a ", " b " ] && r.records == [ [ "1", "2" ] ]
            Left _ -> false
        )
        "TrimFields failed"
    , expectBool "trim/04_all"
        ( case parseWithHeaders tAll " \ta\t ,  b \n\t 1 , 2  " of
            Right r -> r.headers == [ "a", "b" ] && r.records == [ [ "1", "2" ] ]
            Left _ -> false
        )
        "TrimAll failed"
    , expectParse "trim/05_quoted_whitespace_trimmed" tFldNoHdr "\"  hello  \",\"\tworld\n\""
        [ [ "hello", "world" ] ]
    , expectParse "trim/06_all_whitespace_to_empty" tFldNoHdr "   ,\t\t, \t "
        [ [ "", "", "" ] ]
    , expectParse "trim/07_inner_whitespace_preserved" tFldNoHdr "  a  b  ,  c\td  "
        [ [ "a  b", "c\td" ] ]
    , expectParse "trim/08_form_feed_trimmed" tFldNoHdr ("\x00000C" <> "abc" <> "\x00000C,def")
        [ [ "abc", "def" ] ]
    , expectParse "trim/09_quoted_cr_lf_trimmed" tFldNoHdr "\"\r\n hi \r\n\",ok"
        [ [ "hi", "ok" ] ]
    , expectParse "trim/10_nbsp_not_ascii_trimmed" tFldNoHdr "\x00A0abc\x00A0,ok"
        [ [ "\x00A0abc\x00A0", "ok" ] ]
    , expectParse "trim/11_no_headers_trim_fields_trims_row0" tFldNoHdr " a , b \n c , d "
        [ [ "a", "b" ], [ "c", "d" ] ]
    , expectParse "trim/12_no_headers_trim_headers_keeps_row0" tHdrNoHdr " a , b \n c , d "
        [ [ " a ", " b " ], [ " c ", " d " ] ]
    , expectParse "trim/13_space_before_quote_then_trim" tFldNoHdr " \"a\" ,b"
        [ [ "\"a\"", "b" ] ]
    , expectParse "trim/14_whitespace_only_line_trimmed" tFldNoHdr "   \n"
        [ [ "" ] ]
    ]

-- | Section 8: Header Mapping & Lookup (10 cases)
headerMapCases :: Array CaseResult
headerMapCases =
  let
    cfg = defaultReaderConfig
  in
    [ expectBool "headers/01_basic_map"
        ( case parseHeaderMaps cfg "city,country,pop\nBoston,US,4628910\nParis,FR,2161000" of
            Right r ->
              r.headers == [ "city", "country", "pop" ]
                && Array.length r.rows == 2
                && (Array.index r.rows 0 >>= Map.lookup "city") == Just "Boston"
                && (Array.index r.rows 1 >>= Map.lookup "pop") == Just "2161000"
            Left _ -> false
        )
        "basic header map failed"
    , expectBool "headers/02_index_lookup_hit"
        ( let
            idx = buildHeaderIndex [ "id", "name", "email" ]
          in
            getFieldByName idx [ "42", "Ada", "ada@example.com" ] "name" == Just "Ada"
        )
        "header index lookup hit failed"
    , expectBool "headers/03_index_lookup_miss"
        ( let
            idx = buildHeaderIndex [ "id", "name" ]
          in
            getFieldByName idx [ "42", "Ada" ] "missing" == Nothing
        )
        "header index lookup miss failed"
    , expectBool "headers/04_duplicate_header_keeps_first_index"
        ( let
            idx = buildHeaderIndex [ "k", "v", "k" ]
          in
            getFieldByName idx [ "first", "mid", "second" ] "k" == Just "first"
        )
        "duplicate header index failed"
    , expectBool "headers/05_assoc_preserves_duplicates_and_order"
        ( recordToAssoc [ "k", "v", "k" ] [ "1", "2", "3" ]
            == [ Tuple "k" "1", Tuple "v" "2", Tuple "k" "3" ]
        )
        "recordToAssoc failed"
    , expectBool "headers/06_quoted_multiline_header"
        ( case parseHeaderMaps cfg "\"col,1\",\"col\n2\"\nv1,v2" of
            Right r ->
              (Array.index r.rows 0 >>= Map.lookup "col,1") == Just "v1"
                && (Array.index r.rows 0 >>= Map.lookup "col\n2") == Just "v2"
            Left _ -> false
        )
        "quoted header map failed"
    , expectBool "headers/07_utf8_headers"
        ( case parseHeaderMaps cfg "名前,年齢\n太郎,28" of
            Right r ->
              (Array.index r.rows 0 >>= Map.lookup "名前") == Just "太郎"
                && (Array.index r.rows 0 >>= Map.lookup "年齢") == Just "28"
            Left _ -> false
        )
        "utf8 header map failed"
    , expectBool "headers/08_trimmed_headers_map"
        ( case parseHeaderMaps (cfg { trim = TrimAll }) "  a  ,  b  \n  1  ,  2  " of
            Right r -> (Array.index r.rows 0 >>= Map.lookup "a") == Just "1"
            Left _ -> false
        )
        "trimmed header map failed"
    , expectBool "headers/09_flexible_short_row_lookup"
        ( let
            idx = buildHeaderIndex [ "a", "b", "c" ]
          in
            getFieldByName idx [ "1" ] "a" == Just "1" && getFieldByName idx [ "1" ] "c" == Nothing
        )
        "flexible short row lookup failed"
    , expectBool "headers/10_empty_headers_file"
        ( case parseHeaderMaps cfg "" of
            Right r -> r.headers == [] && r.rows == []
            Left _ -> false
        )
        "empty header map failed"
    ]

-- | Section 9: UTF-8 Multibyte, BOM, Invalid UTF-8 & NUL Bytes (18 cases)
utf8NulCases :: Array CaseResult
utf8NulCases =
  let
    cfg = defaultReaderConfig
    bomCfg = defaultReaderConfig { stripBom = true }
  in
    [ expectParse "utf8/01_2byte_latin_cyrillic_greek" cfg "café,naïve,über,Ωmega,Привет"
        [ [ "café", "naïve", "über", "Ωmega", "Привет" ] ]
    , expectParse "utf8/02_3byte_cjk_euro" cfg "€100,日本語,中文,한국어"
        [ [ "€100", "日本語", "中文", "한국어" ] ]
    , expectParse "utf8/03_4byte_emoji_astral" cfg "😀,🚀,𝄞,𠜎\n\"😀,🚀\n🎉\",ok,a,b"
        [ [ "😀", "🚀", "𝄞", "𠜎" ], [ "😀,🚀\n🎉", "ok", "a", "b" ] ]
    , expectParse "utf8/04_quoted_multibyte_escaped" cfg "\"日本語\"\"テスト\"\"\",\"😀\"\"🚀\""
        [ [ "日本語\"テスト\"", "😀\"🚀" ] ]
    , expectParseBytes "utf8/05_nul_in_unquoted" cfg
        [ 97, 0, 98, 44, 99, 0, 100 ]
        [ [ [ 97, 0, 98 ], [ 99, 0, 100 ] ] ]
    , expectParseBytes "utf8/06_nul_in_quoted" cfg
        [ 34, 97, 0, 44, 98, 34, 44, 0 ]
        [ [ [ 97, 0, 44, 98 ], [ 0 ] ] ]
    , expectParseBytes "utf8/07_only_nuls" cfg
        [ 0, 0, 44, 0, 10, 0, 44, 0, 0 ]
        [ [ [ 0, 0 ], [ 0 ] ], [ [ 0 ], [ 0, 0 ] ] ]
    , expectParse "utf8/08_nul_in_string_roundtrip" cfg "a\x0000b,\"c\x0000,d\""
        [ [ "a\x0000b", "c\x0000,d" ] ]
    , expectParseBytes "utf8/09_bom_preserved_by_default" cfg
        [ 0xEF, 0xBB, 0xBF, 97, 44, 98 ]
        [ [ [ 0xEF, 0xBB, 0xBF, 97 ], [ 98 ] ] ]
    , expectParseBytes "utf8/10_bom_stripped_when_enabled" bomCfg
        [ 0xEF, 0xBB, 0xBF, 97, 44, 98 ]
        [ [ [ 97 ], [ 98 ] ] ]
    , expectParseBytes "utf8/11_bom_non_bom_ef_bb_00" bomCfg
        [ 0xEF, 0xBB, 0x00, 44, 98 ]
        [ [ [ 0xEF, 0xBB, 0x00 ], [ 98 ] ] ]
    , expectParseBytes "utf8/12_bom_short_2bytes" bomCfg
        [ 0xEF, 0xBB ]
        [ [ [ 0xEF, 0xBB ] ] ]
    , expectParseBytes "utf8/13_bom_empty_after_bom" bomCfg
        [ 0xEF, 0xBB, 0xBF ]
        []
    , expectParseBytes "utf8/14_invalid_utf8_ok_in_byterecord" cfg
        [ 0xFF, 0xFE, 44, 97, 10, 0x80, 44, 98 ]
        [ [ [ 0xFF, 0xFE ], [ 97 ] ], [ [ 0x80 ], [ 98 ] ] ]
    , expectParseBytesError "utf8/15_invalid_utf8_rejected_in_string" cfg
        [ 97, 44, 98, 0xFF, 99 ]
        (\e -> case e of
          Utf8Error { field, validUpTo } -> field == 1 && validUpTo == 1
          _ -> false)
    , expectParseBytesError "utf8/16_overlong_utf8_rejected" cfg
        [ 0xC0, 0xAF ]
        (\e -> case e of
          Utf8Error { field, validUpTo } -> field == 0 && validUpTo == 0
          _ -> false)
    , expectParseBytesError "utf8/17_surrogate_utf8_rejected" cfg
        [ 97, 0xED, 0xA0, 0x80 ]
        (\e -> case e of
          Utf8Error { field, validUpTo } -> field == 0 && validUpTo == 1
          _ -> false)
    , expectParseBytesError "utf8/18_truncated_4byte_rejected" cfg
        [ 0xF0, 0x9F, 0x98 ]
        (\e -> case e of
          Utf8Error { field, validUpTo } -> field == 0 && validUpTo == 0
          _ -> false)
    ]

-- | Section 10: Writer & QuoteStyle Conformance (20 cases)
writerCases :: Array CaseResult
writerCases =
  let
    wDef = defaultWriterConfig
    wRfc = rfc4180WriterConfig
    wAlways = defaultWriterConfig { quoteStyle = QuoteAlways }
    wNonNum = defaultWriterConfig { quoteStyle = QuoteNonNumeric }
    wNever = defaultWriterConfig { quoteStyle = QuoteNever }
    wEsc = defaultWriterConfig { doubleQuote = false, escape = 92 }
    wCmt = defaultWriterConfig { comment = Just 35 }
    wSemi = defaultWriterConfig { delimiter = 59 }
    wCR = defaultWriterConfig { terminator = WriteCR }
    wRS = defaultWriterConfig { delimiter = 0x1F, terminator = WriteAny 0x1E }
  in
    [ expectWrite "writer/01_plain_lf" wDef [ [ "a", "b", "c" ], [ "1", "2", "3" ] ] "a,b,c\n1,2,3\n"
    , expectWrite "writer/02_plain_crlf" wRfc [ [ "a", "b" ], [ "1", "2" ] ] "a,b\r\n1,2\r\n"
    , expectWrite "writer/03_necessary_comma_quote_nl" wDef [ [ "a,b", "c\"d", "e\nf", "g\rh" ] ]
        "\"a,b\",\"c\"\"d\",\"e\nf\",\"g\rh\"\n"
    , expectWrite "writer/04_single_empty_field_quoted" wDef [ [ "" ] ] "\"\"\n"
    , expectWrite "writer/05_multi_empty_fields_unquoted" wDef [ [ "", "" ], [ "a", "" ] ] ",\na,\n"
    , expectWrite "writer/06_comment_first_field_quoted" wCmt [ [ "#tag", "#notfirst" ] ] "\"#tag\",#notfirst\n"
    , expectWrite "writer/07_quote_always" wAlways [ [ "1", "abc", "" ] ] "\"1\",\"abc\",\"\"\n"
    , expectWrite "writer/08_non_numeric_ints_floats" wNonNum
        [ [ "0", "42", "-17", "+3.14", ".5", "10.", "1.5e-3", "2E+8" ] ]
        "0,42,-17,+3.14,.5,10.,1.5e-3,2E+8\n"
    , expectWrite "writer/09_non_numeric_strings" wNonNum
        [ [ "", "abc", "12a", " 42", "42 ", ".", "+", "-", "1e", "1,000", "NaN" ] ]
        "\"\",\"abc\",\"12a\",\" 42\",\"42 \",\".\",\"+\",\"-\",\"1e\",\"1,000\",\"NaN\"\n"
    , expectWrite "writer/10_quote_never" wNever [ [ "a,b", "c\"d", "" ] ] "a,b,c\"d,\n"
    , expectWrite "writer/11_escape_mode" wEsc [ [ "a\"b", "c\\d", "plain" ] ] "\"a\\\"b\",\"c\\\\d\",plain\n"
    , expectWrite "writer/12_semicolon_delim" wSemi [ [ "a,b", "c;d" ] ] "a,b;\"c;d\"\n"
    , expectWrite "writer/13_cr_terminator" wCR [ [ "a", "b" ], [ "c", "d" ] ] "a,b\rc,d\r"
    , expectBool "writer/14_custom_any_terminator"
        ( case writeBytes wRS [ [ [ 97 ], [ 98 ] ], [ [ 99 ], [ 100 ] ] ] of
            Right bs -> bs == [ 97, 0x1F, 98, 0x1E, 99, 0x1F, 100, 0x1E ]
            Left _ -> false
        )
        "WriteAny custom terminator failed"
    , expectBool "writer/15_strict_unequal_lengths_error"
        ( case writeString wDef [ [ "a", "b" ], [ "1" ] ] of
            Left (UnequalLengths { expected, found }) -> expected == 2 && found == 1
            _ -> false
        )
        "writer strict unequal lengths failed"
    , expectWrite "writer/16_flexible_ragged" (wDef { flexible = true })
        [ [ "a", "b" ], [ "1" ], [ "x", "y", "z" ] ]
        "a,b\n1\nx,y,z\n"
    , expectBool "writer/17_with_headers"
        ( writeWithHeaders wDef [ "k", "v" ] [ [ "a", "1" ], [ "b", "2" ] ]
            == Right "k,v\na,1\nb,2\n"
        )
        "writeWithHeaders failed"
    , expectBool "writer/18_stream_writer_incremental"
        ( let
            w0 = newStreamWriter wDef
          in
            case writeByteRecord w0 [ encodeUtf8 "a", encodeUtf8 "b,c" ] of
              Left _ -> false
              Right r1 ->
                case writeByteRecord r1.writer [ encodeUtf8 "1", encodeUtf8 "2" ] of
                  Left _ -> false
                  Right r2 ->
                    r1.chunk == encodeUtf8 "a,\"b,c\"\n"
                      && r2.chunk == encodeUtf8 "1,2\n"
                      && r2.writer.recordNum == 2
        )
        "StreamWriter incremental failed"
    , expectBool "writer/19_stream_writer_header_map"
        ( let
            w0 = newStreamWriter wDef
            m = Map.fromFoldable [ Tuple "b" "2,x", Tuple "a" "1" ]
          in
            case writeHeaderMap w0 [ "a", "b", "c" ] m of
              Right r -> r.chunk == encodeUtf8 "1,\"2,x\",\n"
              Left _ -> false
        )
        "writeHeaderMap failed"
    , expectWrite "writer/20_utf8_and_nul" wDef [ [ "café", "😀", "a\x0000b" ] ] "café,😀,a\x0000b\n"
    ]

-- | Section 11: Streaming Chunk-Boundary & `readRecordStep` Invariance (16 cases)
streamingCases :: Array CaseResult
streamingCases =
  let
    complexBytes :: Array Int
    complexBytes =
      [ 0xEF, 0xBB, 0xBF ]
        <> encodeUtf8 "# leading comment\r\n"
        <> encodeUtf8 "h1,h2,h3\r\n"
        <> encodeUtf8 "plain,\"with,comma\",\"multi\r\nline\"\"quote\"\"\"\r\n"
        <> encodeUtf8 "# middle comment\r"
        <> encodeUtf8 "café,日本語,😀🚀𝄞\r"
        <> [ 97, 0, 98, 44, 34, 99, 0, 44, 100, 34, 44, 101, 10 ]
        <> encodeUtf8 "\r\n\n"
        <> encodeUtf8 ",\"\",tail"

    complexCfg :: ReaderConfig
    complexCfg = defaultReaderConfig { comment = Just 35, stripBom = true }

    baseline :: Either CsvError (Array ByteRecord)
    baseline = parseBytes complexCfg complexBytes

    checkChunkSize :: String -> Int -> CaseResult
    checkChunkSize label cs =
      case baseline, parseBytesChunked complexCfg cs complexBytes of
        Right expRecs, Right actRecs ->
          if expRecs == actRecs then
            mkPass label (fnv1a32Bytes fnv1a32Init (encodeUtf8 (digestByteRecords actRecs)))
          else
            mkFail label ("chunk=" <> show cs <> " diverged from single-shot")
        Left e1, _ -> mkFail label ("baseline failed: " <> showCsvError e1)
        _, Left e2 -> mkFail label ("chunk=" <> show cs <> " failed: " <> showCsvError e2)

    checkStepSize :: String -> Int -> CaseResult
    checkStepSize label cs =
      case baseline, readAllViaStep complexCfg cs complexBytes of
        Right expRecs, Right actRecs ->
          if expRecs == actRecs then
            mkPass label (fnv1a32Bytes fnv1a32Init (encodeUtf8 (digestByteRecords actRecs)))
          else
            mkFail label ("readRecordStep chunk=" <> show cs <> " diverged")
        Left e1, _ -> mkFail label ("baseline failed: " <> showCsvError e1)
        _, Left e2 -> mkFail label ("readRecordStep failed: " <> showCsvError e2)

    checkSplitPair :: String -> ReaderConfig -> Array Int -> Array Int -> Array (Array (Array Int)) -> CaseResult
    checkSplitPair label cfg c1 c2 expected =
      let
        r0 = newStreamReader cfg
      in
        case feedChunk r0 c1 of
          Left e -> mkFail label (showCsvError e)
          Right r1 ->
            case feedChunk r1.reader c2 of
              Left e -> mkFail label (showCsvError e)
              Right r2 ->
                case finishStream r2.reader of
                  Left e -> mkFail label (showCsvError e)
                  Right r3 ->
                    let
                      recs = r1.records <> r2.records <> r3.records
                      actual = map byteRecordFields recs
                    in
                      if actual == expected then
                        mkPass label (fnv1a32Bytes fnv1a32Init (encodeUtf8 (digestByteRecords recs)))
                      else
                        mkFail label ("expected " <> show expected <> " got " <> show actual)
  in
    [ checkChunkSize "stream/01_chunk_1_byte" 1
    , checkChunkSize "stream/02_chunk_2_bytes" 2
    , checkChunkSize "stream/03_chunk_3_bytes" 3
    , checkChunkSize "stream/04_chunk_5_bytes" 5
    , checkChunkSize "stream/05_chunk_7_bytes" 7
    , checkChunkSize "stream/06_chunk_13_bytes" 13
    , checkChunkSize "stream/07_chunk_31_bytes" 31
    , checkChunkSize "stream/08_chunk_64_bytes" 64
    , checkStepSize "stream/09_read_record_step_1_byte" 1
    , checkStepSize "stream/10_read_record_step_5_bytes" 5
    , checkStepSize "stream/11_read_record_step_full" 4096
    , checkSplitPair "stream/12_split_crlf_boundary" defaultReaderConfig
        (encodeUtf8 "a,b\r") (encodeUtf8 "\nc,d")
        [ [ encodeUtf8 "a", encodeUtf8 "b" ], [ encodeUtf8 "c", encodeUtf8 "d" ] ]
    , checkSplitPair "stream/13_split_double_quote_boundary" defaultReaderConfig
        (encodeUtf8 "\"hello\"") (encodeUtf8 "\"world\",2")
        [ [ encodeUtf8 "hello\"world", encodeUtf8 "2" ] ]
    , checkSplitPair "stream/14_split_escape_boundary" (defaultReaderConfig { doubleQuote = false, escape = Just 92 })
        (encodeUtf8 "\"a\\") (encodeUtf8 "\"b\",c")
        [ [ encodeUtf8 "a\"b", encodeUtf8 "c" ] ]
    , checkSplitPair "stream/15_split_4byte_utf8_emoji" defaultReaderConfig
        [ 0xF0, 0x9F ] [ 0x98, 0x80, 44, 97 ]
        [ [ [ 0xF0, 0x9F, 0x98, 0x80 ], [ 97 ] ] ]
    , expectBool "stream/16_fold_byte_chunks_parity"
        ( case baseline, foldByteChunks complexCfg 7 (\acc rec -> acc + byteRecordFieldCount rec) 0 complexBytes of
            Right recs, Right totalFields ->
              let
                expectedFields = Array.foldl (\acc rec -> acc + byteRecordFieldCount rec) 0 recs
              in
                totalFields == expectedFields && totalFields == 15
            _, _ -> false
        )
        "foldByteChunks parity failed"
    ]

-- | Deterministic 32-bit xorshift PRNG (bit-exact across JS, Go, Rust, PHP, Python).
nextRand :: Int -> Int
nextRand s0 =
  let
    s1 = s0 .^. (s0 `shl` 13)
    s2 = s1 .^. (s1 `zshr` 17)
    s3 = s2 .^. (s2 `shl` 5)
  in
    if s3 == 0 then 246353424 else s3

randMod :: Int -> Int -> { seed :: Int, val :: Int }
randMod seed n =
  let
    s = nextRand seed
    pos = s .&. 0x7FFFFFFF
  in
    { seed: s, val: pos `mod` n }

-- Adversarial UTF-8 byte fragments for randomized round-trip fuzzing
fuzzFragments :: Array (Array Int)
fuzzFragments =
  [ encodeUtf8 "a"
  , encodeUtf8 "z"
  , encodeUtf8 "0"
  , encodeUtf8 "9"
  , encodeUtf8 ","
  , encodeUtf8 "\""
  , encodeUtf8 "'"
  , encodeUtf8 ";"
  , encodeUtf8 "|"
  , encodeUtf8 "\t"
  , encodeUtf8 " "
  , encodeUtf8 "\\"
  , encodeUtf8 "#"
  , encodeUtf8 "\n"
  , encodeUtf8 "\r"
  , encodeUtf8 "\r\n"
  , [ 0 ]
  , [ 0x1E ]
  , encodeUtf8 "é"
  , encodeUtf8 "日"
  , encodeUtf8 "😀"
  ]

genRandomField :: Int -> { seed :: Int, field :: Array Int }
genRandomField seed0 =
  let
    rLen = randMod seed0 9
    nFrags = Array.length fuzzFragments
    go i s acc =
      if i >= rLen.val then
        { seed: s, field: Array.concat acc }
      else
        let
          rf = randMod s nFrags
          frag = unsafePartial (Array.unsafeIndex fuzzFragments rf.val)
        in
          go (i + 1) rf.seed (Array.snoc acc frag)
  in
    go 0 rLen.seed []

genRandomMatrix :: Int -> Boolean -> { seed :: Int, rows :: Array (Array (Array Int)) }
genRandomMatrix seed0 isFlex =
  let
    rRows = randMod seed0 8
    nRows = rRows.val + 1
    rBaseCols = randMod rRows.seed 6
    baseCols = rBaseCols.val + 1

    genRow s cols =
      let
        go c sd acc =
          if c >= cols then { seed: sd, row: acc }
          else
            let rf = genRandomField sd
            in go (c + 1) rf.seed (Array.snoc acc rf.field)
      in
        go 0 s []

    goRow r s acc =
      if r >= nRows then { seed: s, rows: acc }
      else
        let
          rc =
            if isFlex then
              let x = randMod s 6 in { seed: x.seed, cols: x.val + 1 }
            else
              { seed: s, cols: baseCols }
          rr = genRow rc.seed rc.cols
        in
          goRow (r + 1) rr.seed (Array.snoc acc rr.row)
  in
    goRow 0 rBaseCols.seed []

-- | Section 12: 250 Deterministic Randomized Round-Trip Fuzz Cases
-- | Verifies `parseBytesChunked(writeBytes(rows)) == Right rows` across
-- | varying delimiters, terminators, quote styles, escape modes, comments, and chunk sizes.
fuzzRoundTripCases :: Int -> Array CaseResult
fuzzRoundTripCases count = go 0 13371337 []
  where
  delims = [ 44, 59, 9, 124 ]
  writeTerms = [ WriteLF, WriteCRLF, WriteCR, WriteAny 0x1E, WriteAny 124 ]
  quoteStyles = [ QuoteNecessary, QuoteAlways, QuoteNonNumeric ]
  chunkSizes = [ 1, 3, 7, 19, 64, 4096 ]

  go i seed acc =
    if i >= count then acc
    else
      let
        rDelim = randMod seed (Array.length delims)
        delim = unsafePartial (Array.unsafeIndex delims rDelim.val)
        rTerm = randMod rDelim.seed (Array.length writeTerms)
        rawWTerm = unsafePartial (Array.unsafeIndex writeTerms rTerm.val)
        wTerm = case rawWTerm of
          WriteAny t | t == delim -> WriteAny 0x1E
          other -> other
        rTermRead = case wTerm of
          WriteAny t -> Any t
          _ -> CRLF
        rQs = randMod rTerm.seed (Array.length quoteStyles)
        qs = unsafePartial (Array.unsafeIndex quoteStyles rQs.val)
        rFlex = randMod rQs.seed 2
        isFlex = rFlex.val == 1
        rEsc = randMod rFlex.seed 3
        useBackslashEsc = rEsc.val == 0
        rCmt = randMod rEsc.seed 2
        cmt = if rCmt.val == 1 then Just 35 else Nothing
        rChunk = randMod rCmt.seed (Array.length chunkSizes)
        cs = unsafePartial (Array.unsafeIndex chunkSizes rChunk.val)

        mat = genRandomMatrix rChunk.seed isFlex

        wCfg :: WriterConfig
        wCfg = defaultWriterConfig
          { delimiter = delim
          , terminator = wTerm
          , quoteStyle = qs
          , flexible = isFlex
          , doubleQuote = not useBackslashEsc
          , escape = 92
          , comment = cmt
          }

        rCfg :: ReaderConfig
        rCfg = defaultReaderConfig
          { delimiter = delim
          , terminator = rTermRead
          , flexible = isFlex
          , doubleQuote = not useBackslashEsc
          , escape = if useBackslashEsc then Just 92 else Nothing
          , comment = cmt
          , strictQuotes = true
          }

        name = "fuzz/rt_" <> show i
        res =
          case writeBytes wCfg mat.rows of
            Left err -> mkFail name ("write failed: " <> showCsvError err)
            Right encoded ->
              case parseBytesChunked rCfg cs encoded of
                Left err -> mkFail name ("parse failed: " <> showCsvError err)
                Right parsed ->
                  let
                    decoded = map byteRecordFields parsed
                  in
                    if decoded == mat.rows then
                      mkPass name (fnv1a32Bytes fnv1a32Init encoded)
                    else
                      mkFail name ("round-trip mismatch at case " <> show i <> " chunk=" <> show cs)
      in
        go (i + 1) mat.seed (Array.snoc acc res)

-- | Generate a deterministic multi-megabyte CSV payload in pure PureScript
-- | (mixed ASCII, quoted commas, doubled quotes, multiline fields, UTF-8).
generateSyntheticCsvBytes :: Int -> Array Int
generateSyntheticCsvBytes numRows =
  let
    header = encodeUtf8 "id,region,name,notes,amount,currency\r\n"
    regions =
      [ encodeUtf8 "us-east"
      , encodeUtf8 "eu-west"
      , encodeUtf8 "ap-northeast"
      , encodeUtf8 "latam-south"
      ]
    names =
      [ encodeUtf8 "Alice, M."
      , encodeUtf8 "José \"El\" Niño"
      , encodeUtf8 "太郎 日本語"
      , encodeUtf8 "Rocket 🚀 Ops"
      ]
    notes =
      [ encodeUtf8 "plain note ok"
      , encodeUtf8 "line1\nline2 with,comma"
      , encodeUtf8 "quoted \"\"inner\"\" value"
      , encodeUtf8 "café €99.50"
      ]
    currencies =
      [ encodeUtf8 "USD"
      , encodeUtf8 "EUR"
      , encodeUtf8 "JPY"
      , encodeUtf8 "GBP"
      ]
  in
    ST.run do
      out <- STArray.new
      let
        pushAll arr = do
          let n = Array.length arr
          ST.for 0 n \k -> do
            _ <- STArray.push (unsafePartial (Array.unsafeIndex arr k)) out
            pure unit

        pushQuoted arr = do
          _ <- STArray.push 34 out
          let n = Array.length arr
          ST.for 0 n \k -> do
            let b = unsafePartial (Array.unsafeIndex arr k)
            if b == 34 then do
              _ <- STArray.push 34 out
              _ <- STArray.push 34 out
              pure unit
            else do
              _ <- STArray.push b out
              pure unit
          _ <- STArray.push 34 out
          pure unit

      pushAll header
      ST.for 0 numRows \i -> do
        let idBytes = encodeUtf8 (show (i + 1))
        let reg = unsafePartial (Array.unsafeIndex regions (i `mod` 4))
        let nm = unsafePartial (Array.unsafeIndex names ((i * 3) `mod` 4))
        let nt = unsafePartial (Array.unsafeIndex notes ((i * 5) `mod` 4))
        let amtBytes = encodeUtf8 (show ((i * 137) `mod` 100000) <> "." <> show (i `mod` 100))
        let cur = unsafePartial (Array.unsafeIndex currencies ((i * 7) `mod` 4))
        pushAll idBytes
        _ <- STArray.push 44 out
        pushAll reg
        _ <- STArray.push 44 out
        pushQuoted nm
        _ <- STArray.push 44 out
        pushQuoted nt
        _ <- STArray.push 44 out
        pushAll amtBytes
        _ <- STArray.push 44 out
        pushAll cur
        _ <- STArray.push 13 out
        _ <- STArray.push 10 out
        pure unit
      STArray.unsafeFreeze out

-- | Section 13: Large Streaming Verification (2 cases: 5000 rows ~420 KB across 4 KiB & 64 KiB chunks)
largeStreamCases :: Array CaseResult
largeStreamCases =
  let
    payload = generateSyntheticCsvBytes 5000
    cfg = rfc4180ReaderConfig { hasHeaders = true }

    foldCountAndHash :: Int -> Either CsvError { rows :: Int, fields :: Int, hash :: Int }
    foldCountAndHash cs =
      foldByteChunks cfg cs
        (\acc rec ->
          { rows: acc.rows + 1
          , fields: acc.fields + byteRecordFieldCount rec
          , hash: fnv1a32Step (fnv1a32Bytes acc.hash rec.bytes) (Array.length rec.ends)
          })
        { rows: 0, fields: 0, hash: fnv1a32Init }
        payload
  in
    [ case foldCountAndHash 4096, foldCountAndHash 65536 of
        Right r4k, Right r64k ->
          if r4k.rows == 5000 && r4k.fields == 30000 && r4k == r64k then
            mkPass "large/01_5000rows_4k_vs_64k_streaming" r4k.hash
          else
            mkFail "large/01_5000rows_4k_vs_64k_streaming"
              ("mismatch: 4k=" <> show r4k.rows <> "/" <> show r4k.fields <> " 64k=" <> show r64k.rows)
        Left e, _ -> mkFail "large/01_5000rows_4k_vs_64k_streaming" (showCsvError e)
        _, Left e -> mkFail "large/01_5000rows_4k_vs_64k_streaming" (showCsvError e)
    , case parseBytes cfg payload of
        Left e -> mkFail "large/02_5000rows_single_shot_vs_stream" (showCsvError e)
        Right recs ->
          case foldCountAndHash 1024 of
            Left e -> mkFail "large/02_5000rows_single_shot_vs_stream" (showCsvError e)
            Right r1k ->
              let
                singleHash = Array.foldl
                  (\h rec -> fnv1a32Step (fnv1a32Bytes h rec.bytes) (Array.length rec.ends))
                  fnv1a32Init
                  recs
              in
                if Array.length recs == 5000 && singleHash == r1k.hash then
                  mkPass "large/02_5000rows_single_shot_vs_stream" singleHash
                else
                  mkFail "large/02_5000rows_single_shot_vs_stream" "single-shot vs 1k stream mismatch"
    ]

-- | Section 14: Adversarial Regression, Mutation-Killing & Public API Coverage (32 cases)
regressionAndCoverageCases :: Array CaseResult
regressionAndCoverageCases =
  let
    escNorm = defaultReaderConfig { escape = Just 92, normalizeQuotedNewlines = true }
    escRaw = defaultReaderConfig { escape = Just 92, normalizeQuotedNewlines = false }
    anyLf = defaultReaderConfig { terminator = Any 10 }
    anyLfNorm = defaultReaderConfig { terminator = Any 10, normalizeQuotedNewlines = true }
    anyPipe = defaultReaderConfig { terminator = Any 124, escape = Just 92 }
    bomStrict = rfc4180ReaderConfig { stripBom = true }
    bomDef = defaultReaderConfig { stripBom = true }

    checkValidScalar :: Array Int -> Boolean
    checkValidScalar bs =
      validateUtf8 bs == Nothing
        && case decodeUtf8Strict bs of
          Right s -> encodeUtf8 s == bs
          Left _ -> false

    checkBytePos :: ReaderConfig -> String -> Int -> Int -> Boolean
    checkBytePos cfg input recIdx expLine =
      case parseBytes cfg (encodeUtf8 input) of
        Right recs ->
          case Array.index recs recIdx of
            Just r -> r.pos.line == expLine
            Nothing -> false
        Left _ -> false

    checkChunkParityRecs :: ReaderConfig -> String -> Array StringRecord -> Int -> Boolean
    checkChunkParityRecs cfg input expectedRows rec1Line =
      let
        bs = encodeUtf8 input
      in
        case parseBytes cfg bs, parseBytesChunked cfg 1 bs of
          Right rFull, Right r1 ->
            rFull == r1
              && byteRecordsToStrings rFull == Right expectedRows
              && case Array.index rFull 1 of
                Just rec -> rec.pos.line == rec1Line
                Nothing -> false
          _, _ -> false

    streamWriterError :: WriterConfig -> Array (Array (Array Int)) -> Either CsvError (Array Int)
    streamWriterError cfg rows =
      let
        n = Array.length rows
        go i wtr acc =
          if i >= n then Right (Array.concat acc)
          else
            case writeByteRecord wtr (unsafePartial (Array.unsafeIndex rows i)) of
              Left err -> Left err
              Right res -> go (i + 1) res.writer (Array.snoc acc res.chunk)
      in
        go 0 (newStreamWriter cfg) []

    checkStrictErrChunks :: String -> (CsvError -> Boolean) -> Boolean
    checkStrictErrChunks input pred =
      let
        bs = encodeUtf8 input
        r0 = parseBytes rfc4180ReaderConfig bs
        r1 = parseBytesChunked rfc4180ReaderConfig 1 bs
        r2 = parseBytesChunked rfc4180ReaderConfig 2 bs
        r3 = parseBytesChunked rfc4180ReaderConfig 3 bs
      in
        case r0 of
          Left e -> pred e && r1 == r0 && r2 == r0 && r3 == r0
          Right _ -> false
  in
    [ -- Group A: RFC 3629 UTF-8 edge vectors & negative-int rejection
      expectBool "reg/01_utf8_negative_ints_rejected"
        ( validateUtf8 [ -1 ] == Just 0
            && validateUtf8 [ -128 ] == Just 0
            && validateUtf8 [ 97, -1, 98 ] == Just 1
            && validateUtf8 [ -61, -87 ] == Just 0
            && decodeUtf8Strict [ -1 ] == Left 0
            && decodeUtf8Strict [ 97, -1, 98 ] == Left 1
        )
        "negative integer UTF-8 bypass"
    , expectBool "reg/02_utf8_gt255_rejected"
        ( validateUtf8 [ 256 ] == Just 0
            && validateUtf8 [ 97, 256 ] == Just 1
            && validateUtf8 [ 0xC2, 256 ] == Just 0
            && decodeUtf8Strict [ 256 ] == Left 0
        )
        ">255 integer UTF-8 bypass"
    , expectBool "reg/03_utf8_overlong_2byte_c0_c1"
        ( validateUtf8 [ 0xC0, 0xAF ] == Just 0
            && validateUtf8 [ 0xC1, 0x80 ] == Just 0
            && validateUtf8 [ 0xC1, 0xBF ] == Just 0
            && decodeUtf8Strict [ 0xC1, 0xBF ] == Left 0
        )
        "2-byte overlong C0/C1 not rejected"
    , expectBool "reg/04_utf8_overlong_3byte_e0"
        ( validateUtf8 [ 0xE0, 0x80, 0xAF ] == Just 0
            && validateUtf8 [ 0xE0, 0x9F, 0xBF ] == Just 0
            && decodeUtf8Strict [ 0xE0, 0x80, 0xAF ] == Left 0
        )
        "3-byte overlong E0 not rejected"
    , expectBool "reg/05_utf8_overlong_4byte_f0"
        ( validateUtf8 [ 0xF0, 0x80, 0x80, 0xAF ] == Just 0
            && validateUtf8 [ 0xF0, 0x8F, 0xBF, 0xBF ] == Just 0
            && decodeUtf8Strict [ 0xF0, 0x80, 0x80, 0xAF ] == Left 0
        )
        "4-byte overlong F0 not rejected"
    , expectBool "reg/06_utf8_above_u10ffff_f4_f5"
        ( validateUtf8 [ 0xF4, 0x90, 0x80, 0x80 ] == Just 0
            && validateUtf8 [ 0xF4, 0xBF, 0xBF, 0xBF ] == Just 0
            && validateUtf8 [ 0xF5, 0x80, 0x80, 0x80 ] == Just 0
            && decodeUtf8Strict [ 0xF4, 0x90, 0x80, 0x80 ] == Left 0
        )
        ">U+10FFFF F4/F5 not rejected"
    , expectBool "reg/07_utf8_lone_cont_and_surrogates"
        ( validateUtf8 [ 0x80 ] == Just 0
            && validateUtf8 [ 0xBF ] == Just 0
            && validateUtf8 [ 97, 0x80, 98 ] == Just 1
            && validateUtf8 [ 0xED, 0xA0, 0x80 ] == Just 0
            && validateUtf8 [ 0xED, 0xBF, 0xBF ] == Just 0
            && validateUtf8 [ 0xC2, 0x7F ] == Just 0
            && validateUtf8 [ 0xE1, 0x80, 0xC0 ] == Just 0
        )
        "lone continuation or surrogate not rejected"
    , expectBool "reg/08_utf8_valid_boundary_scalars"
        ( checkValidScalar [ 0x00 ]
            && checkValidScalar [ 0x7F ]
            && checkValidScalar [ 0xC2, 0x80 ]
            && checkValidScalar [ 0xDF, 0xBF ]
            && checkValidScalar [ 0xE0, 0xA0, 0x80 ]
            && checkValidScalar [ 0xED, 0x9F, 0xBF ]
            && checkValidScalar [ 0xEE, 0x80, 0x80 ]
            && checkValidScalar [ 0xEF, 0xBF, 0xBF ]
            && checkValidScalar [ 0xF0, 0x90, 0x80, 0x80 ]
            && checkValidScalar [ 0xF4, 0x8F, 0xBF, 0xBF ]
        )
        "valid UTF-8 boundary scalar rejected or corrupted"

    -- Group B: Escaped newlines, normalizeQuotedNewlines & Terminator.Any line tracking
    , expectBool "reg/09_escaped_crlf_norm_single_and_1byte"
        (checkChunkParityRecs escNorm "\"a\\\r\nb\",c\nd,e" [ [ "a\nb", "c" ], [ "d", "e" ] ] 3)
        "escaped CRLF with normalizeQuotedNewlines failed"
    , expectBool "reg/10_escaped_crlf_unnorm_single_and_1byte"
        (checkChunkParityRecs escRaw "\"a\\\r\nb\",c\nd,e" [ [ "a\r\nb", "c" ], [ "d", "e" ] ] 3)
        "escaped CRLF without normalizeQuotedNewlines failed"
    , expectBool "reg/11_escaped_bare_cr_norm"
        (checkChunkParityRecs escNorm "\"a\\\rb\",c\nd,e" [ [ "a\nb", "c" ], [ "d", "e" ] ] 3)
        "escaped bare CR with normalizeQuotedNewlines failed"
    , expectBool "reg/12_escaped_lf_line_count"
        (checkChunkParityRecs escRaw "\"a\\\nb\",c\nd,e" [ [ "a\nb", "c" ], [ "d", "e" ] ] 3)
        "escaped LF line count failed"
    , expectBool "reg/13_any_lf_line_numbers_quoted_vs_unquoted"
        ( checkBytePos anyLf "a\r,b\nc,d" 1 2
            && checkBytePos anyLf "\"a\rb\",b\nc,d" 1 2
            && checkBytePos anyLf "\"a\nb\",b\nc,d" 1 3
            && checkChunkParityRecs anyLfNorm "\"a\r\nb\",b\nc,d" [ [ "a\nb", "b" ], [ "c", "d" ] ] 3
        )
        "Terminator.Any 10 line tracking mismatch"
    , expectBool "reg/14_any_pipe_line_numbers_quoted_and_escaped"
        ( checkBytePos anyPipe "a\n,b|c,d" 1 2
            && checkBytePos anyPipe "\"a\nb\",b|c,d" 1 2
            && checkBytePos anyPipe "\"a|b\",b|c,d" 1 3
            && checkBytePos anyPipe "\"a\\|b\",b|c,d" 1 3
            && checkBytePos anyPipe "\"a\\\nb\",b|c,d" 1 2
        )
        "Terminator.Any 124 line tracking mismatch"

    -- Group C: stripBom & readRecordStep edge cases
    , expectBool "reg/15_strip_bom_pos_byte_3"
        ( let
            bs = [ 0xEF, 0xBB, 0xBF ] <> encodeUtf8 "a,b\nc,d"
          in
            case parseBytes bomDef bs, parseBytesChunked bomDef 1 bs of
              Right rFull, Right r1 ->
                rFull == r1
                  && case Array.index rFull 0, Array.index rFull 1 of
                    Just rec0, Just rec1 ->
                      rec0.pos == { byte: 3, line: 1, record: 0 }
                        && rec1.pos == { byte: 7, line: 2, record: 1 }
                    _, _ -> false
              _, _ -> false
        )
        "BOM byteOffset != 3"
    , expectBool "reg/16_readRecordStep_split_non_bom_error_consumed_0"
        ( let
            cc = mkCoreConfig bomStrict
            s0 = initialCoreState cc
            r1 = readRecordStep cc s0 [ 0xEF, 0xBB ] 0
            r2 = readRecordStep cc r1.state [ 34, 97 ] 0
          in
            r1.result == ReadInputEmpty
              && r1.consumed == 2
              && r2.consumed == 0
              && case r2.result of
                ReadError (BareQuote _) -> true
                _ -> false
        )
        "split non-BOM ReadError consumed != 0"
    , expectBool "reg/17_readRecordStep_valid_bom_error_consumed_0"
        ( let
            cc = mkCoreConfig bomStrict
            s0 = initialCoreState cc
            r1 = readRecordStep cc s0 [ 0xEF, 0xBB, 0xBF, 97, 34, 98 ] 0
          in
            r1.consumed == 0
              && case r1.result of
                ReadError (BareQuote _) -> true
                _ -> false
        )
        "valid BOM ReadError consumed != 0"
    , expectBool "reg/18_readRecordStep_offset_gt_0_and_double_bom"
        ( let
            cc = mkCoreConfig bomDef
            s0 = initialCoreState cc
            r1 = readRecordStep cc s0 [ 0, 0, 0xEF, 0xBB, 0xBF, 97, 44, 98, 10 ] 2
            okOffset =
              r1.consumed == 7
                && case r1.result of
                  ReadRecord rec -> byteRecordFields rec == [ [ 97 ], [ 98 ] ] && rec.pos.byte == 3
                  _ -> false
            okDoubleBom =
              case parseBytes bomDef [ 0xEF, 0xBB, 0xBF, 0xEF, 0xBB, 0xBF, 97 ] of
                Right recs ->
                  case Array.index recs 0 of
                    Just rec -> byteRecordFields rec == [ [ 0xEF, 0xBB, 0xBF, 97 ] ] && rec.pos.byte == 3
                    Nothing -> false
                Left _ -> false
          in
            okOffset && okDoubleBom
        )
        "readRecordStep offset>0 or double BOM failed"
    , expectBool "reg/19_readRecordStep_split_non_bom_any_0xbb"
        ( let
            cc = mkCoreConfig (defaultReaderConfig { terminator = Any 0xBB, stripBom = true })
            s0 = initialCoreState cc
            r1 = readRecordStep cc s0 [ 0xEF, 0xBB ] 0
            r2 = readRecordStep cc r1.state [ 97, 0xBB ] 0
            r3 = readRecordStep cc r2.state [ 97, 0xBB ] r2.consumed
          in
            r1.result == ReadInputEmpty
              && r1.consumed == 2
              && r2.consumed == 0
              && (case r2.result of
                    ReadRecord rec -> byteRecordFields rec == [ [ 0xEF ] ]
                    _ -> false)
              && r3.consumed == 2
              && (case r3.result of
                    ReadRecord rec -> byteRecordFields rec == [ [ 97 ] ]
                    _ -> false)
        )
        "split non-BOM Any 0xBB terminator failed"

    -- Group D: Duplicate header consistency & Reader public APIs
    , expectBool "reg/20_duplicate_headers_first_wins_consistent"
        ( let
            hdrs = [ "k", "v", "k" ]
            row = [ "first", "mid", "second" ]
            m = recordToMap hdrs row
            idx = buildHeaderIndex hdrs
          in
            Map.lookup "k" m == Just "first"
              && Map.lookup "v" m == Just "mid"
              && Map.lookup "k" m == getFieldByName idx row "k"
              && case parseHeaderMaps defaultReaderConfig "k,v,k\nfirst,mid,second" of
                Right r -> (Array.index r.rows 0 >>= Map.lookup "k") == Just "first"
                Left _ -> false
        )
        "duplicate header first-wins consistency failed"
    , expectBool "reg/21_feedStringChunk_finishStringStream_and_readerHeaders"
        ( let
            r0 = newStreamReader (defaultReaderConfig { hasHeaders = true })
            beforeOk = readerHeaders r0 == Right Nothing && readerByteHeaders r0 == Nothing
          in
            beforeOk
              && case feedStringChunk r0 "h1,h2\n\"caf" of
                Left _ -> false
                Right s1 ->
                  readerHeaders s1.reader == Right (Just [ "h1", "h2" ])
                    && (map byteRecordFields (readerByteHeaders s1.reader) == Just [ encodeUtf8 "h1", encodeUtf8 "h2" ])
                    && s1.records == []
                    && case feedStringChunk s1.reader "é,1\",x\n2,😀" of
                      Left _ -> false
                      Right s2 ->
                        case finishStringStream s2.reader of
                          Left _ -> false
                          Right s3 ->
                            (s2.records <> s3.records) == [ [ "café,1", "x" ], [ "2", "😀" ] ]
        )
        "feedStringChunk / finishStringStream / readerHeaders failed"
    , expectBool "reg/22_readerHeaders_invalid_utf8_header"
        ( let
            r0 = newStreamReader (defaultReaderConfig { hasHeaders = true })
          in
            case feedChunk r0 [ 0xFF, 44, 98, 10, 49, 44, 50 ] of
              Left _ -> false
              Right s1 ->
                (case readerByteHeaders s1.reader of
                  Just h -> byteRecordFields h == [ [ 0xFF ], [ 98 ] ]
                  Nothing -> false)
                  && case readerHeaders s1.reader of
                    Left (Utf8Error { field, validUpTo }) -> field == 0 && validUpTo == 0
                    _ -> false
        )
        "readerHeaders invalid UTF-8 check failed"
    , expectBool "reg/23_byteRecordsToStrings_and_parseAllCore"
        ( case parseAllCore defaultReaderConfig (encodeUtf8 "a,b\nc,d") of
            Left _ -> false
            Right recs ->
              byteRecordsToStrings recs == Right [ [ "a", "b" ], [ "c", "d" ] ]
                && case parseAllCore defaultReaderConfig [ 97, 44, 98, 44, 99, 0xFF ] of
                  Right [ badRec ] ->
                    case byteRecordToStrings badRec of
                      Left (Utf8Error { field, validUpTo }) -> field == 2 && validUpTo == 1
                      _ -> false
                  _ -> false
        )
        "parseAllCore / byteRecordsToStrings failed"

    -- Group E: Writer WriteAny quoting, error positions, QuoteNonNumeric & APIs
    , expectBool "reg/24_writer_writeAny_quotes_custom_terminator"
        ( let
            wPipe = defaultWriterConfig { terminator = WriteAny 124 }
            rPipe = defaultReaderConfig { terminator = Any 124 }
            wRs = defaultWriterConfig { terminator = WriteAny 0x1E }
            rRs = defaultReaderConfig { terminator = Any 0x1E }
            okPipe =
              case writeString wPipe [ [ "a|b", "c" ], [ "d", "e|f" ] ] of
                Right txt ->
                  txt == "\"a|b\",c|d,\"e|f\"|"
                    && parseString rPipe txt == Right [ [ "a|b", "c" ], [ "d", "e|f" ] ]
                Left _ -> false
            okRs =
              case writeBytes wRs [ [ [ 97, 0x1E, 98 ], [ 99 ] ] ] of
                Right bs ->
                  bs == [ 34, 97, 0x1E, 98, 34, 44, 99, 0x1E ]
                    && case parseBytes rRs bs of
                      Right [ rec ] -> byteRecordFields rec == [ [ 97, 0x1E, 98 ], [ 99 ] ]
                      _ -> false
                Left _ -> false
          in
            okPipe && okRs
        )
        "WriteAny custom terminator quoting failed"
    , expectBool "reg/25_writer_unequal_lengths_pos_parity_multiline"
        ( let
            rows1 = [ [ encodeUtf8 "a", encodeUtf8 "b" ], [ encodeUtf8 "1" ] ]
            rows2 = [ [ encodeUtf8 "a", encodeUtf8 "b\nc" ], [ encodeUtf8 "1" ] ]
            rows3 = [ [], [ encodeUtf8 "x" ] ]
            e1 = Left (UnequalLengths { expected: 2, found: 1, pos: { byte: 4, line: 2, record: 1 } })
            e2 = Left (UnequalLengths { expected: 2, found: 1, pos: { byte: 8, line: 3, record: 1 } })
            e3 = Left (UnequalLengths { expected: 0, found: 1, pos: { byte: 1, line: 2, record: 1 } })
          in
            writeBytes defaultWriterConfig rows1 == e1
              && streamWriterError defaultWriterConfig rows1 == e1
              && writeBytes defaultWriterConfig rows2 == e2
              && streamWriterError defaultWriterConfig rows2 == e2
              && writeBytes defaultWriterConfig rows3 == e3
              && streamWriterError defaultWriterConfig rows3 == e3
              && writeBytes defaultWriterConfig [ [] ] == Right [ 10 ]
        )
        "writer UnequalLengths pos parity failed"
    , expectWrite "reg/26_writer_quote_non_numeric_edge_cases"
        (defaultWriterConfig { quoteStyle = QuoteNonNumeric })
        [ [ "-0.0", "+0.0", "1.e5", "NaN", "Inf", "-Inf", ".e5", "1e1.5", "0x10" ] ]
        "-0.0,+0.0,1.e5,\"NaN\",\"Inf\",\"-Inf\",\".e5\",\"1e1.5\",\"0x10\"\n"
    , expectBool "reg/27_writeByteRecords_and_writeStringRecord"
        ( let
            r1 = byteRecordFromFields initialPosition [ encodeUtf8 "a", encodeUtf8 "b,c" ]
            r2 = byteRecordFromFields initialPosition [ encodeUtf8 "1", encodeUtf8 "2" ]
            okBatch = writeByteRecords defaultWriterConfig [ r1, r2 ] == Right (encodeUtf8 "a,\"b,c\"\n1,2\n")
            okStream =
              case writeStringRecord (newStreamWriter defaultWriterConfig) [ "a", "b\nc" ] of
                Right res ->
                  res.chunk == encodeUtf8 "a,\"b\nc\"\n"
                    && res.writer.byteOffset == 8
                    && res.writer.line == 3
                    && res.writer.recordNum == 1
                Left _ -> false
          in
            okBatch && okStream
        )
        "writeByteRecords / writeStringRecord failed"

    -- Group F: ByteRecord & Digest untested public APIs
    , expectBool "reg/28_byteRecordField_and_constructors"
        ( let
            rec = byteRecordFromFields initialPosition [ encodeUtf8 "aa", [], encodeUtf8 "bbb" ]
            empty = emptyByteRecord initialPosition
          in
            byteRecordField (-1) rec == Nothing
              && byteRecordField 0 rec == Just (encodeUtf8 "aa")
              && byteRecordField 1 rec == Just []
              && byteRecordField 2 rec == Just (encodeUtf8 "bbb")
              && byteRecordField 3 rec == Nothing
              && byteRecordField 0 empty == Nothing
              && byteRecordFieldCount empty == 0
        )
        "byteRecordField / constructors failed"
    , expectBool "reg/29_digest_adler32_and_fnv1a_vectors"
        ( let
            big300 = Array.replicate 300 0xFF
            inc = adler32Update (adler32Update { a: 1, b: 0 } (encodeUtf8 "Wiki")) (encodeUtf8 "pedia")
            incVal = if inc.b >= 0x8000 then ((inc.b - 0x10000) * 65536) + inc.a else (inc.b * 65536) + inc.a
          in
            hex32 (adler32Bytes []) == "00000001"
              && hex32 (adler32Bytes (encodeUtf8 "Wikipedia")) == "11e60398"
              && hex32 (adler32Bytes big300) == "b90f2ae4"
              && hex32 incVal == "11e60398"
              && hex32 (fnv1a32Bytes fnv1a32Init []) == "811c9dc5"
              && hex32 (fnv1a32Bytes fnv1a32Init (encodeUtf8 "foobar")) == "bf9cf968"
        )
        "Adler-32 / FNV-1a vector mismatch"

    -- Group G: Streaming lifecycle & option chunk-invariance
    , expectBool "reg/30_stream_empty_chunks_double_finish_post_finish"
        ( let
            r0 = newStreamReader defaultReaderConfig
          in
            case feedChunk r0 [] of
              Left _ -> false
              Right s1 ->
                case feedChunk s1.reader (encodeUtf8 "a,b\n") of
                  Left _ -> false
                  Right s2 ->
                    case feedChunk s2.reader [] of
                      Left _ -> false
                      Right s3 ->
                        case feedChunk s3.reader (encodeUtf8 "c,d") of
                          Left _ -> false
                          Right s4 ->
                            case finishStream s4.reader of
                              Left _ -> false
                              Right s5 ->
                                case finishStream s5.reader of
                                  Left _ -> false
                                  Right s6 ->
                                    case feedChunk s6.reader (encodeUtf8 "e,f\n") of
                                      Left _ -> false
                                      Right s7 ->
                                        let
                                          allRecs = s1.records <> s2.records <> s3.records <> s4.records <> s5.records
                                        in
                                          s6.records == []
                                            && s7.records == []
                                            && byteRecordsToStrings allRecs == Right [ [ "a", "b" ], [ "c", "d" ] ]
        )
        "empty chunks / double finish / post-finish failed"
    , expectBool "reg/31_strict_quotes_errors_1_2_3_byte_invariance"
        ( checkStrictErrChunks "a,b\nc\"d,e\n"
            (\e -> case e of
              BareQuote { pos } -> pos.line == 2
              _ -> false)
            && checkStrictErrChunks "\"ok\",\"bad\"x\n"
              (\e -> case e of
                TrailingAfterQuote { pos } -> pos.byte == 10
                _ -> false)
            && checkStrictErrChunks "a,b\n\"unclosed,val"
              (\e -> case e of
                UnclosedQuote { pos } -> pos.line == 2
                _ -> false)
        )
        "strictQuotes error chunk-invariance failed"
    , expectBool "reg/32_options_1byte_chunk_invariance"
        ( let
            cNorm = defaultReaderConfig { normalizeQuotedNewlines = true }
            inNorm = encodeUtf8 "\"a\r\nb\rc\r\n\r\nd\",x\r\ny,z"
            cTrimAll = defaultReaderConfig { hasHeaders = true, trim = TrimAll }
            cTrimHdr = defaultReaderConfig { hasHeaders = true, trim = TrimHeaders }
            cTrimFld = defaultReaderConfig { hasHeaders = true, trim = TrimFields }
            inTrim = encodeUtf8 " h1 , h2 \r\n \" v1 \" , \t v2 \r\n"
            checkOpt cfg bs = parseBytes cfg bs == parseBytesChunked cfg 1 bs
          in
            checkOpt cNorm inNorm
              && checkOpt cTrimAll inTrim
              && checkOpt cTrimHdr inTrim
              && checkOpt cTrimFld inTrim
        )
        "options 1-byte chunk invariance failed"
    ]

-- | Execute the entire deterministic conformance + edge-case + fuzzing suite.
runFullSuite :: SuiteSummary
runFullSuite =
  let
    allCases =
      rfc4180Cases
        <> emptyCases
        <> quoteCases
        <> delimTermCases
        <> flexStrictCases
        <> commentCases
        <> trimCases
        <> headerMapCases
        <> utf8NulCases
        <> writerCases
        <> streamingCases
        <> largeStreamCases
        <> fuzzRoundTripCases 250
        <> regressionAndCoverageCases

    n = Array.length allCases

    go i passed failed fails accHash =
      if i >= n then
        { total: n
        , passed
        , failed
        , failures: fails
        , digest: hex32 accHash
        }
      else
        let
          c = unsafePartial (Array.unsafeIndex allCases i)
        in
          if c.ok then
            go (i + 1) (passed + 1) failed fails (fnv1a32Step accHash (c.hash .&. 0xFF))
          else
            go (i + 1) passed (failed + 1) (Array.snoc fails (c.name <> ": " <> c.detail)) accHash
  in
    go 0 0 0 [] fnv1a32Init
