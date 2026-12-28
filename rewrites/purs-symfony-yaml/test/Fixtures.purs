module Test.Fixtures
  ( TestCase(..)
  , ParseCase
  , MultiCase
  , ErrorCase
  , DumpCase
  , allParseCases
  , allMultiCases
  , allErrorCases
  , allDumpCases
  ) where

import Prelude

import Data.Enum (toEnum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints as CP
import Data.Tuple (Tuple(..))
import Data.Yaml
  ( DumpOptions
  , ParseOptions
  , YamlDate(..)
  , YamlValue(..)
  , defaultDumpOptions
  , defaultParseOptions
  )

type ParseCase =
  { name :: String
  , input :: String
  , opts :: ParseOptions
  , expected :: YamlValue
  }

type MultiCase =
  { name :: String
  , input :: String
  , expected :: Array YamlValue
  }

type ErrorCase =
  { name :: String
  , input :: String
  , opts :: ParseOptions
  , expectedLine :: Maybe Int
  , expectedCol :: Maybe Int
  }

type DumpCase =
  { name :: String
  , value :: YamlValue
  , opts :: DumpOptions
  , expected :: String
  }

data TestCase
  = TParse ParseCase
  | TMulti MultiCase
  | TError ErrorCase
  | TDump DumpCase

p :: String -> String -> YamlValue -> ParseCase
p name input expected = { name, input, opts: defaultParseOptions, expected }

po :: String -> ParseOptions -> String -> YamlValue -> ParseCase
po name opts input expected = { name, input, opts, expected }

m :: String -> String -> Array YamlValue -> MultiCase
m name input expected = { name, input, expected }

e :: String -> String -> Maybe Int -> Maybe Int -> ErrorCase
e name input expectedLine expectedCol =
  { name, input, opts: defaultParseOptions, expectedLine, expectedCol }

eo :: String -> ParseOptions -> String -> Maybe Int -> Maybe Int -> ErrorCase
eo name opts input expectedLine expectedCol =
  { name, input, opts, expectedLine, expectedCol }

d :: String -> DumpOptions -> YamlValue -> String -> DumpCase
d name opts value expected = { name, opts, value, expected }

mkDate :: Int -> Int -> Int -> YamlValue
mkDate year month day =
  YDate (YamlDate { year, month, day, hasTime: false, hour: 0, minute: 0, second: 0, fraction: "", tzOffset: Nothing })

mkDateTime :: Int -> Int -> Int -> Int -> Int -> Int -> String -> Maybe Int -> YamlValue
mkDateTime year month day hour minute second fraction tzOffset =
  YDate (YamlDate { year, month, day, hasTime: true, hour, minute, second, fraction, tzOffset })

kv :: String -> YamlValue -> Tuple YamlValue YamlValue
kv k v = Tuple (YString k) v

bomPrefix :: String
bomPrefix = CP.singleton (fromMaybe (CP.codePointFromChar ' ') (toEnum 0xFEFF))

-- ---------------------------------------------------------------------------
-- 1. Single-Document Parse Conformance Cases (120+ cases)
-- ---------------------------------------------------------------------------

allParseCases :: Array ParseCase
allParseCases =
  scalarCases
    <> quotedCases
    <> blockCollectionCases
    <> flowCollectionCases
    <> blockScalarCases
    <> anchorMergeCases
    <> tagDirectiveCases

scalarCases :: Array ParseCase
scalarCases =
  [ p "scalar/empty-input" "" YNull
  , p "scalar/whitespace-only" "   \n  \n" YNull
  , p "scalar/comments-only" "# just a comment\n  # indented comment\n" YNull
  , p "scalar/null-lower" "null" YNull
  , p "scalar/null-title" "Null" YNull
  , p "scalar/null-upper" "NULL" YNull
  , p "scalar/null-tilde" "~" YNull
  , p "scalar/bool-true-lower" "true" (YBool true)
  , p "scalar/bool-true-title" "True" (YBool true)
  , p "scalar/bool-true-upper" "TRUE" (YBool true)
  , p "scalar/bool-false-lower" "false" (YBool false)
  , p "scalar/bool-false-title" "False" (YBool false)
  , p "scalar/bool-false-upper" "FALSE" (YBool false)
  , p "scalar/norway-yes-string" "yes" (YString "yes")
  , p "scalar/norway-no-string" "no" (YString "no")
  , p "scalar/norway-NO-string" "NO" (YString "NO")
  , p "scalar/norway-on-string" "on" (YString "on")
  , p "scalar/norway-off-string" "off" (YString "off")
  , p "scalar/int-zero" "0" (YInt 0)
  , p "scalar/int-neg-zero" "-0" (YInt 0)
  , p "scalar/int-positive" "42" (YInt 42)
  , p "scalar/int-plus-sign" "+42" (YInt 42)
  , p "scalar/int-negative" "-12345" (YInt (-12345))
  , p "scalar/int-leading-zero-decimal-yaml12" "0777" (YInt 777)
  , p "scalar/int-hex-lower" "0x1a" (YInt 26)
  , p "scalar/int-hex-upper" "0xFF" (YInt 255)
  , p "scalar/int-hex-negative" "-0x10" (YInt (-16))
  , p "scalar/int-octal" "0o777" (YInt 511)
  , p "scalar/int-octal-zero" "0o0" (YInt 0)
  , p "scalar/int-octal-negative" "-0o10" (YInt (-8))
  , p "scalar/int-i32-max" "2147483647" (YInt 2147483647)
  , p "scalar/int-i32-min" "-2147483648" (YInt (-2147483648))
  , p "scalar/int-overflow-to-float" "9999999999" (YFloat 9999999999.0)
  , p "scalar/float-basic" "3.14159" (YFloat 3.14159)
  , p "scalar/float-leading-dot" ".5" (YFloat 0.5)
  , p "scalar/float-neg-leading-dot" "-.25" (YFloat (-0.25))
  , p "scalar/float-plus-leading-dot" "+.75" (YFloat 0.75)
  , p "scalar/float-trailing-dot" "5." (YFloat 5.0)
  , p "scalar/float-scientific" "1e5" (YFloat 100000.0)
  , p "scalar/float-scientific-neg-exp" "1.25e-2" (YFloat 0.0125)
  , p "scalar/float-neg-zero" "-0.0" (YFloat (negate 0.0))
  , p "scalar/float-inf-lower" ".inf" (YFloat Number.infinity)
  , p "scalar/float-inf-title" ".Inf" (YFloat Number.infinity)
  , p "scalar/float-inf-upper" ".INF" (YFloat Number.infinity)
  , p "scalar/float-plus-inf" "+.inf" (YFloat Number.infinity)
  , p "scalar/float-neg-inf" "-.inf" (YFloat (negate Number.infinity))
  , p "scalar/float-neg-inf-upper" "-.INF" (YFloat (negate Number.infinity))
  , p "scalar/float-nan-lower" ".nan" (YFloat Number.nan)
  , p "scalar/float-nan-title" ".NaN" (YFloat Number.nan)
  , p "scalar/float-nan-upper" ".NAN" (YFloat Number.nan)
  , p "scalar/date-only" "2026-12-25" (mkDate 2026 12 25)
  , p "scalar/date-leap-year" "2024-02-29" (mkDate 2024 2 29)
  , p "scalar/date-century-leap-2000" "2000-02-29" (mkDate 2000 2 29)
  , p "scalar/date-century-nonleap-1900" "1900-02-29" (YString "1900-02-29")
  , p "scalar/date-century-nonleap-2100" "2100-02-29" (YString "2100-02-29")
  , p "scalar/date-invalid-nonleap-stays-string" "2023-02-29" (YString "2023-02-29")
  , p "scalar/date-invalid-month-stays-string" "2024-13-01" (YString "2024-13-01")
  , p "scalar/datetime-utc-z" "2001-12-15T02:59:43.1Z" (mkDateTime 2001 12 15 2 59 43 "1" (Just 0))
  , p "scalar/datetime-tz-offset" "2001-12-14t21:59:43.10-05:00" (mkDateTime 2001 12 14 21 59 43 "10" (Just (-300)))
  , p "scalar/datetime-space-tz" "2001-12-14 21:59:43.10 -5" (mkDateTime 2001 12 14 21 59 43 "10" (Just (-300)))
  , p "scalar/datetime-single-digit-hour" "2001-12-15 2:59:43.10" (mkDateTime 2001 12 15 2 59 43 "10" Nothing)
  , p "scalar/datetime-plus-tz" "2026-07-04T12:30:00+02:30" (mkDateTime 2026 7 4 12 30 0 "" (Just 150))
  , p "scalar/datetime-leap-second-60" "2026-01-01T23:59:60Z" (mkDateTime 2026 1 1 23 59 60 "" (Just 0))
  , p "scalar/datetime-invalid-hour-24" "2026-01-01T24:00:00Z" (YString "2026-01-01T24:00:00Z")
  , p "scalar/datetime-invalid-hour-25" "2026-01-01T25:00:00Z" (YString "2026-01-01T25:00:00Z")
  , p "scalar/datetime-invalid-minute-60" "2026-01-01T12:60:00Z" (YString "2026-01-01T12:60:00Z")
  , p "scalar/datetime-invalid-second-61" "2026-01-01T12:00:61Z" (YString "2026-01-01T12:00:61Z")
  , p "scalar/datetime-invalid-tz-hour" "2026-01-01T12:00:00+24:00" (YString "2026-01-01T12:00:00+24:00")
  , p "scalar/datetime-invalid-tz-min" "2026-01-01T12:00:00+05:60" (YString "2026-01-01T12:00:00+05:60")
  , po "scalar/date-disabled-option" (defaultParseOptions { parseDates = false }) "2026-12-25" (YString "2026-12-25")
  ]

quotedCases :: Array ParseCase
quotedCases =
  [ p "quoted/double-empty" "\"\"" (YString "")
  , p "quoted/single-empty" "''" (YString "")
  , p "quoted/double-keywords-stay-string" "[\"null\", \"true\", \"123\", \"2026-12-25\"]"
      (YSeq [ YString "null", YString "true", YString "123", YString "2026-12-25" ])
  , p "quoted/single-keywords-stay-string" "['~', 'false', '0x10', '.inf']"
      (YSeq [ YString "~", YString "false", YString "0x10", YString ".inf" ])
  , p "quoted/single-escaped-apostrophe" "'it''s a ''test'''" (YString "it's a 'test'")
  , p "quoted/single-literal-backslash" "'a\\nb\\tc\\\\d'" (YString "a\\nb\\tc\\\\d")
  , p "quoted/double-basic-escapes" "\"a\\nb\\tc\\rd\\\\e\\\"f\\/g\"" (YString "a\nb\tc\rd\\e\"f/g")
  , p "quoted/double-control-escapes" "\"\\0\\a\\b\\v\\f\\e\\ \"" (YString "\x0000\x0007\x0008\x000B\x000C\x001B ")
  , p "quoted/double-yaml12-unicode-shorthands" "\"\\N\\_\\L\\P\"" (YString "\x0085\x00A0\x2028\x2029")
  , p "quoted/double-hex-x" "\"\\x48\\x69\\x21\"" (YString "Hi!")
  , p "quoted/double-unicode-u4" "\"caf\\u00e9 \\u2603\"" (YString "caf\x00E9 \x2603")
  , p "quoted/double-unicode-U8-emoji" "\"rocket: \\U0001F680\"" (YString "rocket: \x1F680")
  , p "quoted/double-surrogate-pair" "\"smile: \\uD83D\\uDE00\"" (YString "smile: \x1F600")
  , p "quoted/double-line-continuation" "\"hello \\\n    world\"" (YString "hello world")
  , p "quoted/double-escaped-nl-blank-line" "\"hello \\\n\n  world\"" (YString "hello \nworld")
  , p "quoted/double-escaped-nl-two-blank-lines" "\"hello \\\n\n\n  world\"" (YString "hello \n\nworld")
  , p "quoted/double-escaped-nl-spaces-preserved" "\"hello   \\\n  \n  world\"" (YString "hello   \nworld")
  , p "quoted/double-indented-dashes-ok" "a: \"hello\n ---\nworld\"\n" (YMap [ kv "a" (YString "hello --- world") ])
  , p "quoted/double-dashes-word-ok" "a: \"hello\n---foo\nworld\"\n" (YMap [ kv "a" (YString "hello ---foo world") ])
  , p "quoted/double-multiline-fold" "\"line one\n  line two\n\n  line three\"" (YString "line one line two\nline three")
  , p "quoted/double-escaped-space-before-nl" "\"hello\\ \n  world\"" (YString "hello  world")
  , p "quoted/single-multiline-fold" "'first\n  second\n\n  third\n\n\n  fourth'" (YString "first second\nthird\n\nfourth")
  , p "quoted/double-escaped-tab" "\"a\\\tb\"" (YString "a\tb")
  ]

blockCollectionCases :: Array ParseCase
blockCollectionCases =
  [ p "block/simple-seq" "- apple\n- banana\n- carrot\n"
      (YSeq [ YString "apple", YString "banana", YString "carrot" ])
  , p "block/nested-seq" "-\n  - foo\n  - bar\n"
      (YSeq [ YSeq [ YString "foo", YString "bar" ] ])
  , p "block/compact-nested-seq" "- - a\n  - b\n- - c\n"
      (YSeq [ YSeq [ YString "a", YString "b" ], YSeq [ YString "c" ] ])
  , p "block/empty-seq-items" "-\n-\n- x\n"
      (YSeq [ YNull, YNull, YString "x" ])
  , p "block/simple-map" "foo: whatever\nbar: stuff\n"
      (YMap [ kv "foo" (YString "whatever"), kv "bar" (YString "stuff") ])
  , p "block/nested-map" "a:\n  b:\n    c: 42\n  d: true\n"
      (YMap [ kv "a" (YMap [ kv "b" (YMap [ kv "c" (YInt 42) ]), kv "d" (YBool true) ]) ])
  , p "block/seq-in-map" "items:\n  - 1\n  - 2\n  - 3\n"
      (YMap [ kv "items" (YSeq [ YInt 1, YInt 2, YInt 3 ]) ])
  , p "block/indentless-seq-in-map" "items:\n- one\n- two\nnext: ok\n"
      (YMap [ kv "items" (YSeq [ YString "one", YString "two" ]), kv "next" (YString "ok") ])
  , p "block/compact-map-in-seq" "- name: Alice\n  age: 30\n- name: Bob\n  age: 25\n"
      (YSeq
        [ YMap [ kv "name" (YString "Alice"), kv "age" (YInt 30) ]
        , YMap [ kv "name" (YString "Bob"), kv "age" (YInt 25) ]
        ])
  , p "block/map-in-seq-shortcut-nested-seq" "- work on YAML:\n    - parse\n    - dump\n"
      (YSeq [ YMap [ kv "work on YAML" (YSeq [ YString "parse", YString "dump" ]) ] ])
  , p "block/quoted-and-empty-keys" "\"a:b\": 1\n'c d': 2\n\"\": empty\n"
      (YMap [ kv "a:b" (YInt 1), kv "c d" (YInt 2), kv "" (YString "empty") ])
  , p "block/tilde-null-key" "~: tilde_val\n"
      (YMap [ Tuple YNull (YString "tilde_val") ])
  , p "block/non-string-keys-distinct" "1: one\ntrue: yes_val\nnull: nil_val\n"
      (YMap
        [ Tuple (YInt 1) (YString "one")
        , Tuple (YBool true) (YString "yes_val")
        , Tuple YNull (YString "nil_val")
        ])
  , p "block/explicit-complex-key-seq" "? [a, b]\n: pair_val\n"
      (YMap [ Tuple (YSeq [ YString "a", YString "b" ]) (YString "pair_val") ])
  , p "block/explicit-complex-key-block-seq" "?\n  - alpha\n  - beta\n:\n  - 1\n  - 2\n"
      (YMap [ Tuple (YSeq [ YString "alpha", YString "beta" ]) (YSeq [ YInt 1, YInt 2 ]) ])
  , p "block/explicit-key-null-value" "? only_key\nother: 1\n"
      (YMap [ kv "only_key" YNull, kv "other" (YInt 1) ])
  , p "block/empty-implicit-key" ": val\n"
      (YMap [ Tuple YNull (YString "val") ])
  , p "block/colon-inside-plain-scalar" "url: https://example.com:8443/path:sub\ntime: 12:30:00\n"
      (YMap
        [ kv "url" (YString "https://example.com:8443/path:sub")
        , kv "time" (YString "12:30:00")
        ])
  , p "block/hash-inside-plain-scalar-vs-comment" "tag: foo#bar # trailing comment\nempty_color: #fff\n"
      (YMap [ kv "tag" (YString "foo#bar"), kv "empty_color" YNull ])
  , p "block/multiline-plain-scalar-in-map" "desc: hello\n  world\n\n  second para\nnext: 1\n"
      (YMap [ kv "desc" (YString "hello world\nsecond para"), kv "next" (YInt 1) ])
  -- Construct U+FEFF via toEnum 0xFEFF rather than literal "\xFEFF" so Test.Main can
  -- run all 377 tests on gopurs; the gopurs raw BOM string-literal emitter bug
  -- ("illegal byte order mark") is explicitly reproduced and documented in COMPILER_BOTTLENECKS.md.
  , p "block/bom-and-crlf" (bomPrefix <> "a: 1\r\nb: 2\r\nc: 3\r")
      (YMap [ kv "a" (YInt 1), kv "b" (YInt 2), kv "c" (YInt 3) ])
  , p "block/unicode-keys-and-values" "français: café\n日本語: 東京\nemoji: \x1F680\n"
      (YMap [ kv "français" (YString "café"), kv "日本語" (YString "東京"), kv "emoji" (YString "\x1F680") ])
  , po "block/duplicate-key-allowed-option" (defaultParseOptions { allowDuplicateKeys = true })
      "a: 1\nb: 2\na: 99\n"
      (YMap [ kv "a" (YInt 99), kv "b" (YInt 2) ])
  , p "block/flow-key-in-block-map" "[1, 2]: vec\n{x: 1}: obj\n"
      (YMap
        [ Tuple (YSeq [ YInt 1, YInt 2 ]) (YString "vec")
        , Tuple (YMap [ kv "x" (YInt 1) ]) (YString "obj")
        ])
  , p "block/trailing-brackets-in-plain-value" "expr: arr[0], obj{k}\n"
      (YMap [ kv "expr" (YString "arr[0], obj{k}") ])
  ]

flowCollectionCases :: Array ParseCase
flowCollectionCases =
  [ p "flow/empty-seq" "[]" (YSeq [])
  , p "flow/empty-map" "{}" (YMap [])
  , p "flow/simple-seq" "[1, 2, 3]" (YSeq [ YInt 1, YInt 2, YInt 3 ])
  , p "flow/trailing-comma-seq" "[1, 2, ]" (YSeq [ YInt 1, YInt 2 ])
  , p "flow/simple-map" "{a: 1, b: two, c: true}"
      (YMap [ kv "a" (YInt 1), kv "b" (YString "two"), kv "c" (YBool true) ])
  , p "flow/trailing-comma-map" "{a: 1, b: 2,}"
      (YMap [ kv "a" (YInt 1), kv "b" (YInt 2) ])
  , p "flow/json-no-space-after-colon" "{\"a\":1,\"b\":[2,3],\"c\":{\"d\":true}}"
      (YMap
        [ kv "a" (YInt 1)
        , kv "b" (YSeq [ YInt 2, YInt 3 ])
        , kv "c" (YMap [ kv "d" (YBool true) ])
        ])
  , p "flow/implicit-null-values" "{a:, b}"
      (YMap [ kv "a" YNull, kv "b" YNull ])
  , p "flow/compact-pair-in-seq" "[a: 1, b: 2, plain]"
      (YSeq [ YMap [ kv "a" (YInt 1) ], YMap [ kv "b" (YInt 2) ], YString "plain" ])
  , p "flow/explicit-key-in-map" "{? [1, 2] : three, ? solo}"
      (YMap [ Tuple (YSeq [ YInt 1, YInt 2 ]) (YString "three"), kv "solo" YNull ])
  , p "flow/multiline-with-comments" "[\n  1, # first\n  2, # second\n  { x: 10,\n    y: 20 }\n]"
      (YSeq [ YInt 1, YInt 2, YMap [ kv "x" (YInt 10), kv "y" (YInt 20) ] ])
  , p "flow/multiline-plain-scalar" "[\n  hello\n  world\n\n  again\n]"
      (YSeq [ YString "hello world\nagain" ])
  , p "flow/tabs-allowed-in-flow" "[\t1,\t2,\n\t3\t]" (YSeq [ YInt 1, YInt 2, YInt 3 ])
  , p "flow/nested-in-block" "matrix:\n  - [1, 0]\n  - [0, 1]\n"
      (YMap [ kv "matrix" (YSeq [ YSeq [ YInt 1, YInt 0 ], YSeq [ YInt 0, YInt 1 ] ]) ])
  , p "flow/empty-key-in-map" "{ : value }"
      (YMap [ Tuple YNull (YString "value") ])
  , p "flow/explicit-empty-key" "{ ? }"
      (YMap [ Tuple YNull YNull ])
  , p "flow/explicit-empty-key-comma" "{ ? , a: 1 }"
      (YMap [ Tuple YNull YNull, kv "a" (YInt 1) ])
  , p "flow/explicit-empty-key-colon" "{ ? : 1 }"
      (YMap [ Tuple YNull (YInt 1) ])
  , p "flow/explicit-multiline-key-map" "{? a\nb : 1}"
      (YMap [ kv "a b" (YInt 1) ])
  , p "flow/explicit-multiline-key-seq" "[? a\nb : 1]"
      (YSeq [ YMap [ kv "a b" (YInt 1) ] ])
  , p "flow/implicit-null-multiline-key" "{a\nb}"
      (YMap [ kv "a b" YNull ])
  , po "flow/duplicate-key-allowed-option" (defaultParseOptions { allowDuplicateKeys = true })
      "{a: 1, b: 2, a: 99}"
      (YMap [ kv "a" (YInt 99), kv "b" (YInt 2) ])
  ]

blockScalarCases :: Array ParseCase
blockScalarCases =
  [ p "block-scalar/literal-clip" "|\n  line 1\n  line 2\n" (YString "line 1\nline 2\n")
  , p "block-scalar/literal-strip" "|-\n  line 1\n  line 2\n\n" (YString "line 1\nline 2")
  , p "block-scalar/literal-keep" "|+\n  line 1\n  line 2\n\n\n" (YString "line 1\nline 2\n\n\n")
  , p "block-scalar/folded-clip" ">\n  hello\n  world\n\n  next\n" (YString "hello world\nnext\n")
  , p "block-scalar/folded-strip" ">-\n  hello\n  world\n\n" (YString "hello world")
  , p "block-scalar/folded-keep" ">+\n  hello\n  world\n\n\n" (YString "hello world\n\n\n")
  , p "block-scalar/folded-two-empty-lines" ">\n  a\n\n\n  b\n" (YString "a\n\nb\n")
  , p "block-scalar/folded-more-indented" ">\n  a\n\n    b\n    c\n\n  d\n" (YString "a\n\n  b\n  c\n\nd\n")
  , p "block-scalar/folded-more-indented-adjacent" ">\n  a\n    b\n  c\n" (YString "a\n  b\nc\n")
  , p "block-scalar/folded-all-space-more-indented" ">\n  a\n   \n  b\n" (YString "a\n \nb\n")
  , p "block-scalar/explicit-indent-root" "|2\n   leading space\n  normal\n" (YString " leading space\nnormal\n")
  , p "block-scalar/explicit-indent-order-both" "a: |-2\n   x\n  y\nb: |2-\n   x\n  y\n"
      (YMap [ kv "a" (YString " x\ny"), kv "b" (YString " x\ny") ])
  , p "block-scalar/explicit-indent-nested-map" "a:\n  b: |2\n    x\n     y\n"
      (YMap [ kv "a" (YMap [ kv "b" (YString "x\n y\n") ]) ])
  , p "block-scalar/leading-empty-lines-literal" "|\n\n  a\n  b\n" (YString "\na\nb\n")
  , p "block-scalar/leading-empty-lines-folded" ">\n\n  a\n  b\n" (YString "\na b\n")
  , p "block-scalar/all-empty-clip" "|\n\n\n" (YString "")
  , p "block-scalar/all-empty-strip" "|-\n\n\n" (YString "")
  , p "block-scalar/all-empty-keep" "|+\n\n\n" (YString "\n\n")
  , p "block-scalar/header-comment" "a: | # block comment\n  hello\nb: 1\n"
      (YMap [ kv "a" (YString "hello\n"), kv "b" (YInt 1) ])
  , p "block-scalar/in-sequence" "- |\n  hello\n  world\n- >-\n  foo\n  bar\n"
      (YSeq [ YString "hello\nworld\n", YString "foo bar" ])
  , p "block-scalar/trailing-dedented-comment" "a: |\n  text\n# comment after\nb: 2\n"
      (YMap [ kv "a" (YString "text\n"), kv "b" (YInt 2) ])
  , p "block-scalar/eof-no-nl-literal-clip" "|\n  hello" (YString "hello")
  , p "block-scalar/eof-no-nl-literal-keep" "|+\n  hello" (YString "hello")
  , p "block-scalar/eof-no-nl-folded-clip" ">\n  hello" (YString "hello")
  , p "block-scalar/eof-no-nl-folded-keep" ">+\n  hello" (YString "hello")
  , p "block-scalar/eof-no-nl-keep-empty-spaces" "|+\n  " (YString "")
  , p "block-scalar/eof-nl-keep-empty-spaces" "|+\n  \n" (YString "\n")
  , p "block-scalar/eof-no-nl-keep-trailing-empty" "|+\n  hello\n  " (YString "hello\n")
  , p "block-scalar/eof-no-nl-keep-leading-empty" "|+\n\n  hello" (YString "\nhello")
  , p "block-scalar/eof-no-nl-explicit-indent-spaces" "|2\n   " (YString " ")
  ]

anchorMergeCases :: Array ParseCase
anchorMergeCases =
  [ p "anchor/scalar-alias" "a: &val hello\nb: *val\n"
      (YMap [ kv "a" (YString "hello"), kv "b" (YString "hello") ])
  , p "anchor/seq-alias" "a: &list\n  - 1\n  - 2\nb: *list\n"
      (YMap [ kv "a" (YSeq [ YInt 1, YInt 2 ]), kv "b" (YSeq [ YInt 1, YInt 2 ]) ])
  , p "anchor/indentless-seq-alias" "a: &list\n- 1\n- 2\nb: *list\n"
      (YMap [ kv "a" (YSeq [ YInt 1, YInt 2 ]), kv "b" (YSeq [ YInt 1, YInt 2 ]) ])
  , p "anchor/map-alias" "defaults: &def\n  host: localhost\n  port: 5432\nprod: *def\n"
      (YMap
        [ kv "defaults" (YMap [ kv "host" (YString "localhost"), kv "port" (YInt 5432) ])
        , kv "prod" (YMap [ kv "host" (YString "localhost"), kv "port" (YInt 5432) ])
        ])
  , p "anchor/empty-null" "a: &e\nb: *e\n"
      (YMap [ kv "a" YNull, kv "b" YNull ])
  , p "anchor/shadowing" "- &a first\n- *a\n- &a second\n- *a\n"
      (YSeq [ YString "first", YString "first", YString "second", YString "second" ])
  , p "anchor/in-flow" "[&x {k: 1}, *x]"
      (YSeq [ YMap [ kv "k" (YInt 1) ], YMap [ kv "k" (YInt 1) ] ])
  , p "merge/single-override-after" "base: &b\n  x: 1\n  y: 2\nderived:\n  <<: *b\n  y: 99\n"
      (YMap
        [ kv "base" (YMap [ kv "x" (YInt 1), kv "y" (YInt 2) ])
        , kv "derived" (YMap [ kv "x" (YInt 1), kv "y" (YInt 99) ])
        ])
  , p "merge/single-override-before" "base: &b\n  x: 1\n  y: 2\nderived:\n  x: 100\n  <<: *b\n"
      (YMap
        [ kv "base" (YMap [ kv "x" (YInt 1), kv "y" (YInt 2) ])
        , kv "derived" (YMap [ kv "x" (YInt 100), kv "y" (YInt 2) ])
        ])
  , p "merge/multi-precedence" "a: &a\n  x: 1\n  y: 2\nb: &b\n  y: 20\n  z: 30\nc:\n  <<: [*a, *b]\n  x: 100\n"
      (YMap
        [ kv "a" (YMap [ kv "x" (YInt 1), kv "y" (YInt 2) ])
        , kv "b" (YMap [ kv "y" (YInt 20), kv "z" (YInt 30) ])
        , kv "c" (YMap [ kv "y" (YInt 2), kv "z" (YInt 30), kv "x" (YInt 100) ])
        ])
  , p "merge/quoted-double-is-literal-key" "a: &a\n  x: 1\nb:\n  \"<<\": *a\n"
      (YMap
        [ kv "a" (YMap [ kv "x" (YInt 1) ])
        , kv "b" (YMap [ kv "<<" (YMap [ kv "x" (YInt 1) ]) ])
        ])
  , p "merge/quoted-single-is-literal-key" "a: &a\n  x: 1\nb:\n  '<<': *a\n"
      (YMap
        [ kv "a" (YMap [ kv "x" (YInt 1) ])
        , kv "b" (YMap [ kv "<<" (YMap [ kv "x" (YInt 1) ]) ])
        ])
  , p "merge/in-flow-map" "a: &a {x: 1, y: 2}\nb: {<<: *a, y: 9}\n"
      (YMap
        [ kv "a" (YMap [ kv "x" (YInt 1), kv "y" (YInt 2) ])
        , kv "b" (YMap [ kv "x" (YInt 1), kv "y" (YInt 9) ])
        ])
  , p "anchor/with-tag-both-orders" "a: &t1 !!str 123\nb: !!str &t2 456\nc: [*t1, *t2]\n"
      (YMap
        [ kv "a" (YString "123")
        , kv "b" (YString "456")
        , kv "c" (YSeq [ YString "123", YString "456" ])
        ])
  ]

tagDirectiveCases :: Array ParseCase
tagDirectiveCases =
  [ p "tag/str-forces-string" "[!!str 123, !!str true, !!str null, !!str 2026-12-25]"
      (YSeq [ YString "123", YString "true", YString "null", YString "2026-12-25" ])
  , p "tag/non-specific-bang" "[! 123, ! true, ! null]"
      (YSeq [ YString "123", YString "true", YString "null" ])
  , p "tag/explicit-core-types" "[!!int 42, !!float 7, !!bool true, !!null ~]"
      (YSeq [ YInt 42, YFloat 7.0, YBool true, YNull ])
  , p "tag/timestamp" "!!timestamp 2026-12-25" (mkDate 2026 12 25)
  , p "tag/local-custom" "svc: !service\n  class: App\\Kernel\nconst: !php/const PHP_INT_MAX\n"
      (YMap
        [ kv "svc" (YTagged "!service" (YMap [ kv "class" (YString "App\\Kernel") ]))
        , kv "const" (YTagged "!php/const" (YString "PHP_INT_MAX"))
        ])
  , p "tag/verbatim" "!<tag:example.com,2000:app/foo> bar"
      (YTagged "tag:example.com,2000:app/foo" (YString "bar"))
  , p "directive/yaml-and-tag" "%YAML 1.2\n%TAG !e! tag:example.com,2000:app/\n---\n!e!item 42\n"
      (YTagged "tag:example.com,2000:app/item" (YInt 42))
  , p "directive/unknown-ignored" "%FOO bar baz\n---\nhello\n" (YString "hello")
  , p "tag/seq-and-map-empty" "a: !!seq\nb: !!map\n"
      (YMap [ kv "a" (YSeq []), kv "b" (YMap []) ])
  , p "tag/next-line-str-int" "a: !!str\n  123\n"
      (YMap [ kv "a" (YString "123") ])
  , p "tag/next-line-str-bool" "a: !!str\n  true\n"
      (YMap [ kv "a" (YString "true") ])
  , p "tag/next-line-str-null" "a: !!str\n  null\n"
      (YMap [ kv "a" (YString "null") ])
  , p "tag/next-line-str-root" "--- !!str\n123\n"
      (YString "123")
  , p "tag/next-line-float-int" "a: !!float\n  42\n"
      (YMap [ kv "a" (YFloat 42.0) ])
  , p "tag/next-line-bang-int" "a: !\n  123\n"
      (YMap [ kv "a" (YString "123") ])
  , p "tag/next-line-int-quoted" "a: !!int\n  \"42\"\n"
      (YMap [ kv "a" (YInt 42) ])
  , p "tag/next-line-str-block-scalar" "a: !!str\n  |\n    123\n"
      (YMap [ kv "a" (YString "123\n") ])
  , p "tag/next-line-in-seq" "- !!str\n  123\n"
      (YSeq [ YString "123" ])
  , p "tag/next-line-str-empty" "a: !!str\nb: 1\n"
      (YMap [ kv "a" (YString ""), kv "b" (YInt 1) ])
  , p "tag/next-line-anchor-then-tag" "a: &x\n  !!str 123\nb: *x\n"
      (YMap [ kv "a" (YString "123"), kv "b" (YString "123") ])
  ]

-- ---------------------------------------------------------------------------
-- 2. Multi-Document Stream Cases (12 cases)
-- ---------------------------------------------------------------------------

allMultiCases :: Array MultiCase
allMultiCases =
  [ m "multi/empty" "" []
  , m "multi/comments-only" "# comment\n" []
  , m "multi/two-explicit" "---\na: 1\n---\nb: 2\n"
      [ YMap [ kv "a" (YInt 1) ], YMap [ kv "b" (YInt 2) ] ]
  , m "multi/implicit-then-explicit" "first\n---\nsecond\n...\n"
      [ YString "first", YString "second" ]
  , m "multi/inline-root-values" "--- 1\n--- \"two\"\n--- [3, 4]\n--- {k: v}\n"
      [ YInt 1, YString "two", YSeq [ YInt 3, YInt 4 ], YMap [ kv "k" (YString "v") ] ]
  , m "multi/inline-block-scalar" "--- |\n  hello\n---\nworld\n"
      [ YString "hello\n", YString "world" ]
  , m "multi/empty-docs" "---\n...\n---\n---\n42\n"
      [ YNull, YNull, YInt 42 ]
  , m "multi/directives-between-docs" "%YAML 1.2\n---\na: 1\n...\n%TAG !x! tag:test/\n---\n!x!v 2\n"
      [ YMap [ kv "a" (YInt 1) ], YTagged "tag:test/v" (YInt 2) ]
  , m "multi/dashes-not-marker" "---not-a-marker\n"
      [ YString "---not-a-marker" ]
  , m "multi/dots-not-marker" "...not-a-marker\n"
      [ YString "...not-a-marker" ]
  , m "multi/anchor-scoped-per-doc" "---\n&a 1\n---\n&a 2\n"
      [ YInt 1, YInt 2 ]
  , m "multi/single-doc-with-end-marker" "a: 1\n...\n"
      [ YMap [ kv "a" (YInt 1) ] ]
  ]

-- ---------------------------------------------------------------------------
-- 3. Negative / Parse Error Cases with Line & Column Checks (38 cases)
-- ---------------------------------------------------------------------------

allErrorCases :: Array ErrorCase
allErrorCases =
  [ e "err/tab-indent-root" "\ta: 1\n" (Just 1) (Just 1)
  , e "err/tab-indent-nested-map" "a:\n\tb: 1\n" (Just 2) (Just 1)
  , e "err/tab-indent-after-spaces" "a:\n  \tb: 1\n" (Just 2) (Just 3)
  , e "err/tab-indent-seq" "- 1\n\t- 2\n" (Just 2) (Just 1)
  , e "err/over-indent-map" "a: \"1\"\n  b: 2\n" (Just 2) (Just 3)
  , e "err/over-indent-plain-colon" "a: 1\n  b: 2\n" (Just 2) (Just 4)
  , e "err/over-indent-seq" "- 1\n  - 2\n" (Just 2) (Just 3)
  , e "err/bad-dedent-map" "a:\n    b: 1\n  c: 2\n" (Just 3) (Just 3)
  , e "err/unterminated-double-quote" "a: \"hello\n" (Just 1) (Just 4)
  , e "err/unterminated-single-quote" "a: 'hello\n" (Just 1) (Just 4)
  , e "err/invalid-escape" "a: \"bad\\q\"\n" (Just 1) (Just 8)
  , e "err/short-hex-escape" "a: \"\\x4\"\n" (Just 1) (Just 5)
  , e "err/invalid-unicode-escape" "a: \"\\uZZZZ\"\n" (Just 1) (Just 5)
  , e "err/unpaired-surrogate" "a: \"\\uD800\"\n" (Just 1) (Just 5)
  , e "err/invalid-low-surrogate" "a: \"\\uD83D\\u0041\"\n" (Just 1) (Just 5)
  , e "err/lone-low-surrogate" "a: \"\\uDC00\"\n" (Just 1) (Just 5)
  , e "err/unicode-out-of-range" "a: \"\\U00110000\"\n" (Just 1) (Just 5)
  , e "err/unicode-U-high-bit-80000000" "a: \"\\U80000000\"\n" (Just 1) (Just 5)
  , e "err/unicode-U-max-FFFFFFFF" "a: \"\\UFFFFFFFF\"\n" (Just 1) (Just 5)
  , e "err/unicode-U-surrogate" "a: \"\\U0000D800\"\n" (Just 1) (Just 5)
  , e "err/undefined-alias" "a: *missing\n" (Just 1) (Just 4)
  , e "err/alias-across-docs" "---\n&a 1\n---\n*a\n" (Just 4) (Just 1)
  , e "err/alias-with-anchor-block" "a: &x 1\nb: &y *x\n" (Just 2) (Just 7)
  , e "err/alias-with-tag-block" "a: &x 1\nb: !!str *x\n" (Just 2) (Just 10)
  , e "err/alias-with-anchor-flow" "[&x 1, &y *x]\n" (Just 1) (Just 11)
  , e "err/alias-with-tag-flow" "[&x 1, !!str *x]\n" (Just 1) (Just 14)
  , e "err/alias-with-anchor-implicit-key" "a: &x foo\n&y *x : bar\n" (Just 2) (Just 4)
  , e "err/alias-with-tag-implicit-key" "a: &x 123\n!!str *x : bar\n" (Just 2) (Just 7)
  , e "err/empty-anchor" "a: & foo\n" (Just 1) (Just 4)
  , e "err/empty-alias" "a: *\n" (Just 1) (Just 4)
  , e "err/duplicate-anchor" "a: &x &y 1\n" (Just 1) (Just 7)
  , e "err/duplicate-tag" "a: !!str !!int 1\n" (Just 1) (Just 10)
  , e "err/duplicate-tag-next-line" "a: !!str\n  !!int 1\n" (Just 2) (Just 3)
  , e "err/undefined-tag-handle" "a: !undef!x 1\n" (Just 1) (Just 4)
  , e "err/verbatim-tag-empty" "a: !<> 1\n" (Just 1) (Just 4)
  , e "err/verbatim-tag-unterminated" "a: !<foo 1\n" (Just 1) (Just 4)
  , e "err/block-scalar-indent-zero" "a: |0\n  x\n" (Just 1) (Just 5)
  , e "err/block-scalar-dup-chomp" "a: |+-\n  x\n" (Just 1) (Just 6)
  , e "err/block-scalar-dup-indent" "a: |12\n  x\n" (Just 1) (Just 6)
  , e "err/block-scalar-bad-header" "a: |foo\n  x\n" (Just 1) (Just 5)
  , e "err/block-scalar-comment-no-space" "a: |#nospace\n  x\n" (Just 1) (Just 5)
  , e "err/block-scalar-leading-empty-too-indented" "|\n    \n  x\n" (Just 3) (Just 1)
  , e "err/unclosed-flow-seq" "[1, 2\n" (Just 1) (Just 1)
  , e "err/unclosed-flow-map" "{a: 1\n" (Just 1) (Just 1)
  , e "err/flow-seq-missing-comma" "[\"a\" \"b\"]\n" (Just 1) (Just 6)
  , e "err/unexpected-closing-bracket" "]\n" (Just 1) (Just 1)
  , e "err/inline-map-in-map-value" "a: b: c\n" (Just 1) (Just 5)
  , e "err/block-seq-same-line-map-val" "a: - 1\n" (Just 1) (Just 4)
  , e "err/merge-non-mapping" "<<: 123\n" (Just 1) (Just 1)
  , e "err/merge-seq-non-mapping" "<<: [123]\n" (Just 1) (Just 1)
  , e "err/duplicate-key-strict" "a: 1\na: 2\n" (Just 2) (Just 1)
  , e "err/duplicate-key-flow-strict" "{a: 1, a: 2}\n" (Just 1) (Just 8)
  , e "err/duplicate-null-tilde-key" "null: 1\n~: 2\n" (Just 2) (Just 1)
  , e "err/duplicate-yaml-directive" "%YAML 1.2\n%YAML 1.2\n---\n1\n" (Just 2) (Just 1)
  , e "err/duplicate-tag-directive" "%TAG !e! tag:a/\n%TAG !e! tag:b/\n---\n!e!x 1\n" (Just 2) (Just 1)
  , e "err/duplicate-secondary-tag-directive" "%TAG !! tag:a/\n%TAG !! tag:b/\n---\n!!str 1\n" (Just 2) (Just 1)
  , e "err/invalid-yaml-version" "%YAML 2.0\n---\n1\n" (Just 1) (Just 7)
  , e "err/directive-without-doc-start" "%YAML 1.2\na: 1\n" (Just 2) (Just 1)
  , e "err/directive-without-doc-end" "a: 1\n%YAML 1.2\n---\nb: 2\n" (Just 2) (Just 1)
  , e "err/invalid-tag-int" "!!int notanint\n" (Just 1) (Just 1)
  , e "err/invalid-tag-bool" "!!bool maybe\n" (Just 1) (Just 1)
  , e "err/invalid-tag-timestamp" "!!timestamp 2024-02-30\n" (Just 1) (Just 1)
  , e "err/tag-seq-on-scalar" "!!seq 123\n" (Just 1) (Just 1)
  , e "err/tag-seq-on-map" "!!seq {a: 1}\n" (Just 1) (Just 1)
  , e "err/tag-map-on-seq" "!!map [1]\n" (Just 1) (Just 1)
  , e "err/tag-map-on-scalar" "!!map 123\n" (Just 1) (Just 1)
  , e "err/tag-str-on-seq" "!!str [1]\n" (Just 1) (Just 1)
  , e "err/tag-str-on-map" "!!str {a: 1}\n" (Just 1) (Just 1)
  , e "err/tag-str-next-line-seq" "a: !!str\n  - 1\n" (Just 1) (Just 4)
  , e "err/tag-str-next-line-map" "a: !!str\n  k: v\n" (Just 1) (Just 4)
  , e "err/tag-float-on-seq" "!!float [1]\n" (Just 1) (Just 1)
  , e "err/tag-null-on-seq" "!!null [1]\n" (Just 1) (Just 1)
  , e "err/tag-null-invalid-scalar" "!!null hello\n" (Just 1) (Just 1)
  , e "err/trailing-after-doc-end" "a: 1\n... garbage\n" (Just 2) (Just 5)
  , e "err/block-trailing-after-dq" "a: \"hello\" garbage\n" (Just 1) (Just 12)
  , e "err/block-trailing-after-sq" "a: 'hello' garbage\n" (Just 1) (Just 12)
  , e "err/block-trailing-after-flow" "a: [1, 2] garbage\n" (Just 1) (Just 11)
  , e "err/block-trailing-after-alias" "a: &x 1\nb: *x garbage\n" (Just 2) (Just 7)
  , e "err/explicit-key-misaligned-colon-plain" "? a\n  : b\n" (Just 2) (Just 3)
  , e "err/explicit-key-misaligned-colon-quoted" "? \"a\"\n  : b\n" (Just 2) (Just 3)
  , e "err/flow-doc-start-marker" "[1,\n---\n2]\n" (Just 2) (Just 1)
  , e "err/flow-doc-end-marker" "{a: 1,\n...\nb: 2}\n" (Just 2) (Just 1)
  , e "err/dq-doc-start-marker" "a: \"hello\n---\nworld\"\n" (Just 2) (Just 1)
  , e "err/dq-doc-end-marker" "a: \"hello\n...\nworld\"\n" (Just 2) (Just 1)
  , e "err/sq-doc-start-marker" "a: 'hello\n---\nworld'\n" (Just 2) (Just 1)
  , e "err/sq-doc-end-marker" "a: 'hello\n...\nworld'\n" (Just 2) (Just 1)
  , e "err/dq-esc-nl-doc-start-marker" "a: \"hello \\\n---\nworld\"\n" (Just 2) (Just 1)
  , e "err/multiline-implicit-key-dq-esc" "\"hello \\\n  world\": 1\n" (Just 2) (Just 9)
  , e "err/multiline-implicit-key-dq" "\"hello\n  world\": 1\n" (Just 2) (Just 9)
  , e "err/flow-multiline-implicit-key-plain" "{a\nb: 1}\n" (Just 2) (Just 2)
  , e "err/flow-multiline-implicit-key-dq" "{\"a\n  b\": 1}\n" (Just 2) (Just 5)
  , e "err/flow-multiline-implicit-key-colon-nl" "{a\n  : 1}\n" (Just 2) (Just 3)
  , e "err/flow-seq-multiline-implicit-key" "[a\nb: 1]\n" (Just 2) (Just 2)
  , e "err/reserved-at-indicator" "@invalid\n" (Just 1) (Just 1)
  , e "err/reserved-backtick-indicator" "`invalid\n" (Just 1) (Just 1)
  , e "err/reserved-pct-block" "a: %foo\n" (Just 1) (Just 4)
  , e "err/reserved-pct-flow" "[%foo]\n" (Just 1) (Just 2)
  , e "err/reserved-pipe-flow" "[|foo]\n" (Just 1) (Just 2)
  , e "err/reserved-gt-flow" "[>foo]\n" (Just 1) (Just 2)
  , e "err/reserved-pct-indented-key" "a:\n  %foo: 1\n" (Just 2) (Just 3)
  , e "err/raw-nul-control-char" ("a: foo" <> "\x0000" <> "bar\n") (Just 1) (Just 7)
  , e "err/raw-bell-control-char" ("a: foo" <> "\x0007" <> "bar\n") (Just 1) (Just 7)
  , e "err/raw-del-control-char" ("a: foo" <> "\x007F" <> "bar\n") (Just 1) (Just 7)
  , e "err/raw-c0-in-quoted" ("a: \"foo" <> "\x0000" <> "bar\"\n") (Just 1) (Just 8)
  , e "err/tab-after-dash-map" "-\ta: 1\n  b: 2\n" (Just 1) (Just 2)
  , e "err/tab-after-dash-seq" "-\t- 1\n" (Just 1) (Just 2)
  , e "err/tab-after-qmark-map" "?\ta: 1\n: 2\n" (Just 1) (Just 2)
  , eo "err/max-depth-exceeded" (defaultParseOptions { maxDepth = 4 }) "[[[[[1]]]]]" (Just 1) (Just 4)
  ]

-- ---------------------------------------------------------------------------
-- 4. Dumper Conformance Cases (14 cases)
-- ---------------------------------------------------------------------------

allDumpCases :: Array DumpCase
allDumpCases =
  [ d "dump/block-map-seq" defaultDumpOptions
      (YMap [ kv "name" (YString "symfony"), kv "items" (YSeq [ YInt 1, YInt 2 ]) ])
      "name: symfony\nitems:\n  - 1\n  - 2"
  , d "dump/inline-level-0" (defaultDumpOptions { inlineLevel = 0 })
      (YMap [ kv "a" (YSeq [ YInt 1, YInt 2 ]), kv "b" (YBool true) ])
      "{a: [1, 2], b: true}"
  , d "dump/inline-level-1" (defaultDumpOptions { inlineLevel = 1 })
      (YMap [ kv "a" (YSeq [ YInt 1, YInt 2 ]), kv "b" (YMap [ kv "x" (YInt 3) ]) ])
      "a: [1, 2]\nb: {x: 3}"
  , d "dump/indent-4" (defaultDumpOptions { indent = 4 })
      (YMap [ kv "a" (YMap [ kv "b" (YInt 1) ]) ])
      "a:\n    b: 1"
  , d "dump/safe-quoting-keywords" defaultDumpOptions
      (YSeq [ YString "true", YString "null", YString "~", YString "123", YString "0x10", YString "0o7", YString ".inf", YString ".nan", YString "2026-12-25", YString "" ])
      "- \"true\"\n- \"null\"\n- \"~\"\n- \"123\"\n- \"0x10\"\n- \"0o7\"\n- \".inf\"\n- \".nan\"\n- \"2026-12-25\"\n- \"\""
  , d "dump/safe-quoting-merge-key" defaultDumpOptions
      (YMap [ kv "<<" (YInt 1) ])
      "\"<<\": 1"
  , d "dump/special-floats" defaultDumpOptions
      (YSeq [ YFloat 1.0, YFloat (negate 0.0), YFloat Number.infinity, YFloat (negate Number.infinity), YFloat Number.nan ])
      "- 1.0\n- -0.0\n- .inf\n- -.inf\n- .nan"
  , d "dump/literal-block-clip" defaultDumpOptions
      (YMap [ kv "msg" (YString "line 1\nline 2\n") ])
      "msg: |\n  line 1\n  line 2\n"
  , d "dump/literal-block-clip-non-eof" defaultDumpOptions
      (YMap [ kv "msg" (YString "line 1\nline 2\n"), kv "next" (YInt 1) ])
      "msg: |\n  line 1\n  line 2\nnext: 1"
  , d "dump/literal-block-strip" defaultDumpOptions
      (YMap [ kv "msg" (YString "line 1\nline 2") ])
      "msg: |-\n  line 1\n  line 2"
  , d "dump/literal-block-disabled" (defaultDumpOptions { useLiteralBlocks = false })
      (YMap [ kv "msg" (YString "line 1\nline 2\n") ])
      "msg: \"line 1\\nline 2\\n\""
  , d "dump/doc-end-marker-prefix-root" defaultDumpOptions
      (YString "... world")
      "\"... world\""
  , d "dump/doc-end-marker-prefix-key" defaultDumpOptions
      (YMap [ kv "... foo" (YInt 1) ])
      "\"... foo\": 1"
  , d "dump/leading-bom-quoted" defaultDumpOptions
      (YString (bomPrefix <> "hello"))
      "\"\\uFEFFhello\""
  , d "dump/tagged-leading-space-literal-in-map" defaultDumpOptions
      (YMap [ kv "k" (YTagged "!t" (YString "  lead\nline2\n")) ])
      "k: !t |2\n    lead\n  line2\n"
  , d "dump/tagged-leading-space-literal-in-seq" defaultDumpOptions
      (YSeq [ YTagged "!t" (YString "  lead\nline2\n") ])
      "- !t |2\n    lead\n  line2\n"
  , d "dump/indent-10-leading-space-fallback" (defaultDumpOptions { indent = 10 })
      (YMap [ kv "k" (YString "  lead\nline2\n") ])
      "k: \"  lead\\nline2\\n\""
  , d "dump/crlf-multiline-quoted" defaultDumpOptions
      (YString "a\r\nb")
      "\"a\\r\\nb\""
  , d "dump/cr-and-lf-multiline-quoted" defaultDumpOptions
      (YString "a\rb\nc")
      "\"a\\rb\\nc\""
  , d "dump/empty-collections" defaultDumpOptions
      (YMap [ kv "s" (YSeq []), kv "m" (YMap []) ])
      "s: []\nm: {}"
  , d "dump/date-and-datetime" defaultDumpOptions
      (YSeq [ mkDate 2026 12 25, mkDateTime 2026 12 25 14 30 0 "5" (Just 0) ])
      "- 2026-12-25\n- 2026-12-25T14:30:00.5Z"
  , d "dump/complex-key" defaultDumpOptions
      (YMap [ Tuple (YSeq [ YInt 1, YInt 2 ]) (YString "pair") ])
      "? [1, 2]\n: pair"
  , d "dump/tagged-custom" defaultDumpOptions
      (YTagged "!custom" (YInt 7))
      "!custom 7"
  ]
