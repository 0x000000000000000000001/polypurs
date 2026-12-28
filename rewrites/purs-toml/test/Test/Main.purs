module Test.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), isLeft)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process
import Toml as Toml
import Toml.Int64 as Int64
import Toml.Value (isNegativeZero)

type TestResult = { name :: String, ok :: Boolean, detail :: String }

check :: String -> Boolean -> String -> TestResult
check name ok detail = { name, ok, detail }

expectParseOk :: String -> String -> (Toml.TomlTable -> Boolean) -> TestResult
expectParseOk name input pred =
  case Toml.parse input of
    Left err -> check name false ("unexpected error: " <> Toml.formatError err)
    Right tbl ->
      if pred tbl then check name true ""
      else check name false ("predicate failed on: " <> Toml.encodeTaggedJson tbl)

expectParseErr :: String -> String -> TestResult
expectParseErr name input =
  case Toml.parse input of
    Left _ -> check name true ""
    Right tbl -> check name false ("expected error, got: " <> Toml.encodeTaggedJson tbl)

expectBytesErr :: String -> Array Int -> TestResult
expectBytesErr name bytes =
  case Toml.parseBytes bytes of
    Left _ -> check name true ""
    Right tbl -> check name false ("expected UTF-8 error, got: " <> Toml.encodeTaggedJson tbl)

expectRoundTrip :: String -> String -> TestResult
expectRoundTrip name input =
  case Toml.parse input of
    Left err -> check name false ("initial parse failed: " <> Toml.formatError err)
    Right tbl1 ->
      let enc1 = Toml.encode tbl1
      in case Toml.parse enc1 of
           Left err2 -> check name false ("re-parse failed: " <> Toml.formatError err2 <> "\nencoded:\n" <> enc1)
           Right tbl2 ->
             let j1 = Toml.encodeTaggedJson tbl1
                 j2 = Toml.encodeTaggedJson tbl2
                 enc2 = Toml.encode tbl2
             in if j1 /= j2 then
                  check name false ("JSON mismatch:\n  before: " <> j1 <> "\n  after:  " <> j2)
                else if enc1 /= enc2 then
                  check name false ("Encoder not idempotent:\n  enc1: " <> enc1 <> "\n  enc2: " <> enc2)
                else
                  check name true ""

expectJsonErr :: String -> String -> TestResult
expectJsonErr name input =
  case Toml.decodeTaggedJson input of
    Left _ -> check name true ""
    Right tbl -> check name false ("expected tagged-JSON error, got: " <> Toml.encodeTaggedJson tbl)

repeatStr :: Int -> String -> String
repeatStr n s = String.joinWith "" (Array.replicate n s)

dottedPath :: Int -> String -> String
dottedPath n seg = String.joinWith "." (Array.replicate n seg)

allTests :: Array TestResult
allTests =
  -- 1. Int64 extremes, ordering, radix, and overflow
  [ check "int64/min-max-tostring"
      (Int64.toString Int64.minValue == "-9223372036854775808"
        && Int64.toString Int64.maxValue == "9223372036854775807"
        && Int64.toString Int64.zero == "0")
      "Int64 min/max/zero formatting mismatch"
  , check "int64/fromInt-toInt-bounds"
      (Int64.toInt (Int64.fromInt (-2147483648)) == Just (-2147483648)
        && Int64.toInt (Int64.fromInt 2147483647) == Just 2147483647
        && Int64.toInt (Int64.fromInt 0) == Just 0
        && Int64.toInt Int64.maxValue == Nothing
        && Int64.toInt Int64.minValue == Nothing)
      "Int64 <-> Int32 conversion failed"
  , check "int64/ord"
      (Int64.minValue < Int64.fromInt (-1)
        && Int64.fromInt (-1) < Int64.zero
        && Int64.zero < Int64.fromInt 1
        && Int64.fromInt 1 < Int64.maxValue)
      "Int64 ordering failed"
  , expectParseOk "int64/parse-extremes-and-radices"
      (String.joinWith "\n"
        [ "max = 9223372036854775807"
        , "min = -9223372036854775808"
        , "hex_max = 0x7FFF_FFFF_FFFF_FFFF"
        , "oct_max = 0o777_777_777_777_777_777_777"
        , "bin_max = 0b111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111"
        , "neg_zero = -0"
        ])
      (\tbl ->
        Map.lookup "max" tbl == Just (Toml.TomlInt Int64.maxValue)
          && Map.lookup "min" tbl == Just (Toml.TomlInt Int64.minValue)
          && Map.lookup "hex_max" tbl == Just (Toml.TomlInt Int64.maxValue)
          && Map.lookup "oct_max" tbl == Just (Toml.TomlInt Int64.maxValue)
          && Map.lookup "bin_max" tbl == Just (Toml.TomlInt Int64.maxValue)
          && Map.lookup "neg_zero" tbl == Just (Toml.TomlInt Int64.zero))
  , expectParseErr "int64/overflow-pos" "x = 9223372036854775808\n"
  , expectParseErr "int64/overflow-neg" "x = -9223372036854775809\n"
  , expectParseErr "int64/overflow-hex" "x = 0x8000000000000000\n"
  , expectParseErr "int64/overflow-oct" "x = 0o1000000000000000000000\n"
  , expectParseErr "int64/overflow-bin" "x = 0b1000000000000000000000000000000000000000000000000000000000000000\n"

  -- 2. IEEE-754 floats
  , expectParseOk "float/ieee754-specials"
      (String.joinWith "\n"
        [ "pzero = 0.0"
        , "nzero = -0.0"
        , "pinf = inf"
        , "ninf = -inf"
        , "qnan = nan"
        , "nnan = -nan"
        , "huge = 1e1000"
        , "nhuge = -1e1000"
        , "exact = 123.125"
        ])
      (\tbl ->
        let isNegZ = case Map.lookup "nzero" tbl of
              Just (Toml.TomlFloat x) -> isNegativeZero x
              _ -> false
            isPosZ = case Map.lookup "pzero" tbl of
              Just (Toml.TomlFloat x) -> x == 0.0 && not (isNegativeZero x)
              _ -> false
            isPInf = case Map.lookup "pinf" tbl of
              Just (Toml.TomlFloat x) -> not (Number.isFinite x) && x > 0.0
              _ -> false
            isNInf = case Map.lookup "ninf" tbl of
              Just (Toml.TomlFloat x) -> not (Number.isFinite x) && x < 0.0
              _ -> false
            isNaNV k = case Map.lookup k tbl of
              Just (Toml.TomlFloat x) -> Number.isNaN x
              _ -> false
            isHugeInf = case Map.lookup "huge" tbl of
              Just (Toml.TomlFloat x) -> not (Number.isFinite x) && x > 0.0
              _ -> false
            isNHugeInf = case Map.lookup "nhuge" tbl of
              Just (Toml.TomlFloat x) -> not (Number.isFinite x) && x < 0.0
              _ -> false
            isExact = Map.lookup "exact" tbl == Just (Toml.TomlFloat 123.125)
        in isNegZ && isPosZ && isPInf && isNInf && isNaNV "qnan" && isNaNV "nnan" && isHugeInf && isNHugeInf && isExact)
  , expectRoundTrip "float/integer-valued-stays-float" "a = 1.0\nb = -0.0\nc = 0.0\nd = inf\ne = -inf\nf = nan\n"
  , check "float/formatTomlFloat-exact-strings"
      (Toml.formatTomlFloat (-0.0) == "-0.0"
        && Toml.formatTomlFloat 0.0 == "0.0"
        && Toml.formatTomlFloat 1.0 == "1.0"
        && Toml.formatTomlFloat (-3.141592653589793) == "-3.141592653589793"
        && Toml.formatTomlFloat Number.infinity == "inf"
        && Toml.formatTomlFloat (negate Number.infinity) == "-inf"
        && Toml.formatTomlFloat Number.nan == "nan")
      ("formatTomlFloat mismatch: -0.0=" <> Toml.formatTomlFloat (-0.0) <> ", -pi=" <> Toml.formatTomlFloat (-3.141592653589793))
  , check "float/encode-preserves-neg-zero-and-full-precision"
      (case Toml.parse "a = -0.0\nb = -3.141592653589793\nc = 0.0\n" of
         Right tbl ->
           let enc = Toml.encode tbl
               j = Toml.encodeTaggedJson tbl
           in enc == "a = -0.0\nb = -3.141592653589793\nc = 0.0\n"
                && String.contains (Pattern "\"-0.0\"") j
                && String.contains (Pattern "\"-3.141592653589793\"") j
         Left _ -> false)
      "Toml.encode / encodeTaggedJson did not preserve exact -0.0 and full float64 precision"

  -- 3. Strict UTF-8 byte validation
  , check "utf8/valid-multibyte"
      (case Toml.parseBytes [ 0x6B, 0x20, 0x3D, 0x20, 0x22, 0xC3, 0xA9, 0xE2, 0x82, 0xAC, 0xF0, 0x9F, 0xA6, 0x80, 0x22 ] of
         Right tbl -> Map.lookup "k" tbl == Just (Toml.TomlString "é€🦀")
         Left _ -> false)
      "Valid 2/3/4-byte UTF-8 decoding failed"
  , expectBytesErr "utf8/overlong-2byte" [ 0x23, 0x20, 0xC0, 0xAF, 0x0A ]
  , expectBytesErr "utf8/overlong-3byte" [ 0x23, 0x20, 0xE0, 0x80, 0xAF, 0x0A ]
  , expectBytesErr "utf8/overlong-4byte" [ 0x23, 0x20, 0xF0, 0x80, 0x80, 0xAF, 0x0A ]
  , expectBytesErr "utf8/surrogate-high" [ 0x23, 0x20, 0xED, 0xA0, 0x80, 0x0A ]
  , expectBytesErr "utf8/surrogate-low" [ 0x23, 0x20, 0xED, 0xBF, 0xBF, 0x0A ]
  , expectBytesErr "utf8/above-10ffff" [ 0x23, 0x20, 0xF4, 0x90, 0x80, 0x80, 0x0A ]
  , expectBytesErr "utf8/truncated-2byte" [ 0x61, 0x3D, 0x22, 0xC3 ]
  , expectBytesErr "utf8/truncated-3byte" [ 0x61, 0x3D, 0x22, 0xE2, 0x82 ]
  , expectBytesErr "utf8/truncated-4byte" [ 0x61, 0x3D, 0x22, 0xF0, 0x9F, 0x98 ]
  , expectBytesErr "utf8/stray-continuation" [ 0x23, 0x20, 0x80, 0x0A ]
  , expectBytesErr "utf8/utf16-bom-be" [ 0xFE, 0xFF, 0x00, 0x61 ]
  , expectBytesErr "utf8/utf16-bom-le" [ 0xFF, 0xFE, 0x61, 0x00 ]

  -- 4. Strings and Unicode escapes
  , expectParseOk "string/unicode-escapes-and-quotes"
      (String.joinWith "\n"
        [ "nul = \"\\u0000\""
        , "del = \"\\u007F\""
        , "crab = \"\\U0001F980\""
        , "maxcp = \"\\U0010FFFF\""
        , "five_q = \"\"\"\"\"\"\"\""
        , "five_a = ''''''''"
        , "trim = \"\"\"a \\   \n   \t  b\"\"\""
        ])
      (\tbl ->
        Map.lookup "crab" tbl == Just (Toml.TomlString "🦀")
          && Map.lookup "five_q" tbl == Just (Toml.TomlString "\"\"")
          && Map.lookup "five_a" tbl == Just (Toml.TomlString "''")
          && Map.lookup "trim" tbl == Just (Toml.TomlString "a b"))
  , expectParseErr "string/reject-surrogate-u" "s = \"\\uD800\"\n"
  , expectParseErr "string/reject-surrogate-U" "s = \"\\U0000DFFF\"\n"
  , expectParseErr "string/reject-out-of-range-U1" "s = \"\\U00110000\"\n"
  , expectParseErr "string/reject-out-of-range-Umax" "s = \"\\UFFFFFFFF\"\n"
  , expectParseErr "string/reject-toml11-esc-e" "s = \"\\e\"\n"
  , expectParseErr "string/reject-toml11-esc-x" "s = \"\\x41\"\n"
  , expectParseErr "string/reject-six-quotes-ml" "s = \"\"\"\"\"\"\"\"\"\n"
  , expectParseOk "string/multiline-basic-preserves-crlf"
      "s = \"\"\"\r\nline1\r\nline2\r\n\"\"\"\n"
      (\tbl -> Map.lookup "s" tbl == Just (Toml.TomlString "line1\r\nline2\r\n"))
  , expectParseOk "string/multiline-literal-preserves-crlf"
      "s = '''\r\nline1\r\nline2\r\n'''\n"
      (\tbl -> Map.lookup "s" tbl == Just (Toml.TomlString "line1\r\nline2\r\n"))
  , expectParseErr "string/multiline-basic-reject-bare-cr"
      "s = \"\"\"a\rb\"\"\"\n"
  , expectParseErr "string/multiline-basic-reject-bare-cr-after-backslash"
      "s = \"\"\"a \\\r   b\"\"\"\n"

  -- 5. Calendar and time validation
  , expectParseOk "datetime/leap-years-and-truncation"
      (String.joinWith "\n"
        [ "ly2000 = 2000-02-29"
        , "ly2024 = 2024-02-29T23:59:59.123456789999+23:59"
        , "zlow = 1999-12-31t00:00:00z"
        , "neg00 = 1999-12-31 00:00:00-00:00"
        ])
      (\tbl ->
        case Map.lookup "ly2024" tbl of
          Just (Toml.TomlOffsetDateTime _ (Toml.TomlTime t) _) -> t.frac == "123456789"
          _ -> false)
  , expectParseErr "datetime/non-leap-1900" "d = 1900-02-29\n"
  , expectParseErr "datetime/non-leap-2100" "d = 2100-02-29\n"
  , expectParseErr "datetime/april-31" "d = 2024-04-31\n"
  , expectParseErr "datetime/offset-24h" "d = 2024-01-01T00:00:00+24:00\n"
  , expectParseErr "datetime/toml11-no-seconds" "t = 12:30\n"

  -- 6. Table, dotted-key, inline-table semantics
  , expectParseOk "table/subtable-under-dotted"
      "[fruit]\napple.color = \"red\"\napple.taste.sweet = true\n[fruit.apple.texture]\nsmooth = true\n"
      (\tbl -> Map.member "fruit" tbl)
  , expectParseErr "table/redef-dotted-as-header"
      "[fruit]\napple.color = \"red\"\n[fruit.apple]\nsweet = true\n"
  , expectParseErr "table/implicit-promoted-to-dotted-cannot-reopen-header"
      "[a.b.c]\nx = 1\n[a]\nb.d = 2\n[a.b]\ne = 3\n"
  , expectParseOk "table/implicit-supertable-can-reopen-without-dotted"
      "[a.b.c]\nx = 1\n[a.b]\ne = 3\n"
      (\tbl -> Map.member "a" tbl)
  , expectParseErr "table/append-dotted-to-explicit"
      "[a.b.c]\nz = 9\n[a]\nb.c.t = 1\n"
  , expectParseErr "table/extend-inline"
      "a = { b = 1 }\n[a.c]\nd = 2\n"
  , expectParseErr "table/toml10-inline-trailing-comma"
      "a = { b = 1, }\n"
  , expectParseErr "table/toml10-inline-newline"
      "a = {\n b = 1 }\n"
  , expectParseErr "table/append-array-to-static"
      "a = []\n[[a]]\n"

  -- 7. Full multi-type round-trip & idempotence
  , expectRoundTrip "roundtrip/all-types-complex"
      (String.joinWith "\n"
        [ "\"\" = \"empty-key\""
        , "\"dot.key\" = \"val\\nwith\\t\\u0000\\u007F\\\"escapes\\\"\""
        , "flag = true"
        , "neg_flag = false"
        , "big_pos = 9223372036854775807"
        , "big_neg = -9223372036854775808"
        , "flt = -3.141592653589793"
        , "flt_int = 42.0"
        , "flt_nz = -0.0"
        , "flt_inf = inf"
        , "flt_ninf = -inf"
        , "flt_nan = nan"
        , "odt = 2026-12-25T12:34:56.789+02:30"
        , "ldt = 2026-12-25T12:34:56.5"
        , "ld = 2026-12-25"
        , "lt = 07:08:09.001"
        , "mixed = [1, \"two\", 3.5, true, [ { k = \"v\" } ], []]"
        , "empty_tbl = {}"
        , "[nested.\"a.b\".'c']"
        , "x = 1"
        , "[[items]]"
        , "name = \"first\""
        , "tags = [\"a\", \"b\"]"
        , "[items.meta]"
        , "ok = true"
        , "[[items]]"
        , "name = \"second\""
        , "[[items.children]]"
        , "id = 100"
        ])

  -- 8. Encoder structural formatting assertions
  , check "encoder/emits-array-of-tables-headers"
      (case Toml.parse "[[items]]\nname = \"a\"\n[[items]]\nname = \"b\"\n[[items.children]]\nid = 1\n" of
         Right tbl ->
           let enc = Toml.encode tbl
           in enc == "[[items]]\nname = \"a\"\n[[items]]\nname = \"b\"\n[[items.children]]\nid = 1\n"
         Left _ -> false)
      "Toml.encode did not emit [[table]] array-of-tables headers"
  , check "encoder/emits-empty-subtable-header"
      (case Toml.parse "[empty]\n" of
         Right tbl -> Toml.encode tbl == "[empty]\n"
         Left _ -> false)
      "Toml.encode dropped empty subtable header"

  -- 9. Tagged JSON codec: escapes, surrogates, and RFC 3339 date/time/offset validation
  , check "json/surrogate-pair-decode"
      (case Toml.decodeTaggedJson "{\"emoji\":{\"type\":\"string\",\"value\":\"\\uD83E\\uDD80\"}}" of
         Right tbl -> Map.lookup "emoji" tbl == Just (Toml.TomlString "🦀")
         Left _ -> false)
      "Failed to decode UTF-16 surrogate pair in tagged JSON"
  , check "json/escaped-solidus-and-standard-escapes"
      (case Toml.decodeTaggedJson "{\"url\":{\"type\":\"string\",\"value\":\"https:\\/\\/example.com\\/a\\/b\\t\\n\\r\\\"\\\\\"}}" of
         Right tbl -> Map.lookup "url" tbl == Just (Toml.TomlString "https://example.com/a/b\t\n\r\"\\")
         Left _ -> false)
      "Failed to decode JSON \\/ or standard escape sequences"
  , expectJsonErr "json/reject-unpaired-high-surrogate"
      "{\"s\":{\"type\":\"string\",\"value\":\"\\uD800\"}}"
  , expectJsonErr "json/reject-unpaired-low-surrogate"
      "{\"s\":{\"type\":\"string\",\"value\":\"\\uDC00\"}}"
  , expectJsonErr "json/reject-invalid-date-feb-31"
      "{\"d\":{\"type\":\"date-local\",\"value\":\"2023-02-31\"}}"
  , expectJsonErr "json/reject-invalid-date-month-99"
      "{\"d\":{\"type\":\"date-local\",\"value\":\"2023-99-99\"}}"
  , expectJsonErr "json/reject-invalid-date-non-leap-1900"
      "{\"d\":{\"type\":\"date-local\",\"value\":\"1900-02-29\"}}"
  , expectJsonErr "json/reject-invalid-date-apr-31"
      "{\"d\":{\"type\":\"date-local\",\"value\":\"2024-04-31\"}}"
  , expectJsonErr "json/reject-invalid-date-month-00"
      "{\"d\":{\"type\":\"date-local\",\"value\":\"2024-00-10\"}}"
  , expectJsonErr "json/reject-invalid-time-99"
      "{\"t\":{\"type\":\"time-local\",\"value\":\"99:99:99\"}}"
  , expectJsonErr "json/reject-invalid-time-24h"
      "{\"t\":{\"type\":\"time-local\",\"value\":\"24:00:00\"}}"
  , expectJsonErr "json/reject-invalid-time-sec-60"
      "{\"t\":{\"type\":\"time-local\",\"value\":\"23:59:60\"}}"
  , expectJsonErr "json/reject-invalid-datetime-local-date"
      "{\"d\":{\"type\":\"datetime-local\",\"value\":\"2023-02-31T00:00:00\"}}"
  , expectJsonErr "json/reject-invalid-datetime-local-time"
      "{\"d\":{\"type\":\"datetime-local\",\"value\":\"2023-01-01T24:00:00\"}}"
  , expectJsonErr "json/reject-invalid-datetime-offset-99"
      "{\"d\":{\"type\":\"datetime\",\"value\":\"2023-01-01T00:00:00+99:99\"}}"
  , expectJsonErr "json/reject-invalid-datetime-offset-24h"
      "{\"d\":{\"type\":\"datetime\",\"value\":\"2023-01-01T00:00:00+24:00\"}}"
  , expectJsonErr "json/reject-invalid-datetime-offset-60m"
      "{\"d\":{\"type\":\"datetime\",\"value\":\"2023-01-01T00:00:00-00:60\"}}"
  , expectJsonErr "json/reject-invalid-datetime-non-leap"
      "{\"d\":{\"type\":\"datetime\",\"value\":\"2023-02-29T00:00:00Z\"}}"
  , check "json/valid-boundary-datetimes-encode-parse"
      (let j = "{\"d1\":{\"type\":\"date-local\",\"value\":\"2024-02-29\"},"
            <> "\"d2\":{\"type\":\"date-local\",\"value\":\"2000-02-29\"},"
            <> "\"t1\":{\"type\":\"time-local\",\"value\":\"23:59:59.999999999\"},"
            <> "\"dt1\":{\"type\":\"datetime\",\"value\":\"2024-02-29T23:59:59+23:59\"},"
            <> "\"dt2\":{\"type\":\"datetime\",\"value\":\"2024-02-29T00:00:00-00:00\"}}"
       in case Toml.decodeTaggedJson j of
            Left _ -> false
            Right tbl ->
              case Toml.parse (Toml.encode tbl) of
                Right tbl2 -> Toml.encodeTaggedJson tbl == Toml.encodeTaggedJson tbl2
                Left _ -> false)
      "Valid boundary tagged datetimes failed encode/re-parse round-trip"

  -- 10. Deep nesting guards (TOML arrays, inline tables, dotted keys, headers & JSON) + stress tests
  , check "safety/deep-array-nesting-rejected"
      (isLeft (Toml.parse ("a = " <> repeatStr 300 "[" <> "1" <> repeatStr 300 "]")))
      "Deeply nested array (>256) should return Left, not succeed"
  , check "safety/deep-inline-table-nesting-rejected"
      (isLeft (Toml.parse ("a = " <> repeatStr 300 "{k=" <> "1" <> repeatStr 300 "}")))
      "Deeply nested inline table (>256) should return Left, not succeed"
  , check "safety/deep-dotted-key-300-rejected"
      (isLeft (Toml.parse (dottedPath 300 "a" <> " = 1\n")))
      "300-segment dotted key (>256) should return Left, not crash"
  , check "safety/deep-dotted-key-2000-rejected"
      (isLeft (Toml.parse (dottedPath 2000 "a" <> " = 1\n")))
      "2000-segment dotted key (>256) should return Left, not stack overflow"
  , check "safety/deep-std-header-300-rejected"
      (isLeft (Toml.parse ("[" <> dottedPath 300 "a" <> "]\nx = 1\n")))
      "300-segment table header (>256) should return Left, not crash"
  , check "safety/deep-std-header-2000-rejected"
      (isLeft (Toml.parse ("[" <> dottedPath 2000 "a" <> "]\nx = 1\n")))
      "2000-segment table header (>256) should return Left, not stack overflow"
  , check "safety/deep-array-header-2000-rejected"
      (isLeft (Toml.parse ("[[" <> dottedPath 2000 "a" <> "]]\nx = 1\n")))
      "2000-segment array-of-tables header (>256) should return Left, not stack overflow"
  , check "safety/combined-header-and-dotted-key-rejected"
      (isLeft (Toml.parse ("[" <> dottedPath 150 "a" <> "]\n" <> dottedPath 150 "b" <> " = 1\n")))
      "Combined header (150) + dotted key (150) > 256 should return Left"
  , check "safety/header-256-plus-key-rejected"
      (isLeft (Toml.parse ("[" <> dottedPath 256 "a" <> "]\nx = 1\n")))
      "Header (256) + key (1) = 257 > 256 should return Left"
  , check "safety/deep-inline-table-dotted-key-2000-rejected"
      (isLeft (Toml.parse ("x = { " <> dottedPath 2000 "a" <> " = 1 }\n")))
      "2000-segment dotted key inside inline table should return Left, not stack overflow"
  , check "safety/combined-header-and-array-depth-rejected"
      (isLeft (Toml.parse ("[" <> dottedPath 200 "a" <> "]\nx = " <> repeatStr 60 "[" <> "1" <> repeatStr 60 "]")))
      "Combined header (200) + array (60) > 256 should return Left"
  , expectRoundTrip "safety/moderate-depth-64-dotted-and-header"
      ("[" <> dottedPath 64 "t" <> "]\n" <> dottedPath 64 "k" <> " = 42\n")
  , expectJsonErr "safety/deep-json-objects-300-rejected"
      (repeatStr 300 "{\"a\":" <> "{}" <> repeatStr 300 "}")
  , expectJsonErr "safety/deep-json-objects-2000-rejected"
      (repeatStr 2000 "{\"a\":" <> "{}" <> repeatStr 2000 "}")
  , expectJsonErr "safety/deep-json-arrays-300-rejected"
      ("{\"a\":" <> repeatStr 300 "[" <> repeatStr 300 "]" <> "}")
  , expectJsonErr "safety/deep-json-arrays-2000-rejected"
      ("{\"a\":" <> repeatStr 2000 "[" <> repeatStr 2000 "]" <> "}")
  , check "safety/moderate-json-nesting-50-accepted"
      (case Toml.decodeTaggedJson (repeatStr 50 "{\"a\":" <> "{\"type\":\"integer\",\"value\":\"7\"}" <> repeatStr 50 "}") of
         Right _ -> true
         Left _ -> false)
      "Moderate 50-level tagged JSON object should decode cleanly"
  , expectRoundTrip "stress/large-1500-key-document"
      (String.joinWith "\n" (map (\i -> "k_" <> show i <> " = " <> show i) (Array.range 1 1500)))
  , expectRoundTrip "stress/large-12000-char-basic-string"
      ("big = \"" <> repeatStr 1200 "abcdefghij" <> "\"\n")
  ]

main :: Effect Unit
main = do
  let total = Array.length allTests
  let failures = Array.filter (\r -> not r.ok) allTests
  let passed = total - Array.length failures
  Console.log ("purs-toml unit suite: " <> show passed <> " / " <> show total <> " passed")
  printFailures failures 0
  when (not (Array.null failures)) do
    Process.exit' 1
  where
  printFailures fs i =
    case Array.index fs i of
      Nothing -> pure unit
      Just r -> do
        Console.error ("  FAIL " <> r.name <> ": " <> r.detail)
        printFailures fs (i + 1)
