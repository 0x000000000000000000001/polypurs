module Test.Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String as String
import Data.String.CodePoints as CP
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Data.Yaml
  ( DumpOptions
  , YamlError(..)
  , YamlValue(..)
  , deepEq
  , defaultDumpOptions
  , dumpWith
  , formatError
  , parse
  , parseDocuments
  , parseWith
  , toCanonicalJson
  )
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process
import Test.Fixtures
  ( DumpCase
  , ErrorCase
  , MultiCase
  , ParseCase
  , allDumpCases
  , allErrorCases
  , allMultiCases
  , allParseCases
  )
import Test.Fuzz (runRoundtripFuzz)

type Stats =
  { passed :: Int
  , failed :: Int
  , failures :: Array String
  }

emptyStats :: Stats
emptyStats = { passed: 0, failed: 0, failures: [] }

recordPass :: Stats -> Stats
recordPass s = s { passed = s.passed + 1 }

recordFail :: String -> Stats -> Stats
recordFail msg s = s { failed = s.failed + 1, failures = Array.snoc s.failures msg }

checkAssert :: String -> Boolean -> Stats -> Stats
checkAssert name ok st =
  if ok then recordPass st
  else recordFail ("[ASSERT] " <> name <> " failed") st

repeatLinear :: Int -> String -> String
repeatLinear n s
  | n <= 0 = ""
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push s arr)
        parts <- STArray.unsafeFreeze arr
        pure (String.joinWith "" parts)

bomPrefix :: String
bomPrefix = CP.singleton (fromMaybe (CP.codePointFromChar ' ') (toEnum 0xFEFF))

runParseCase :: Stats -> ParseCase -> Stats
runParseCase st tc =
  case parseWith tc.opts tc.input of
    Left err ->
      recordFail ("[PARSE] " <> tc.name <> ": unexpected error: " <> formatError err) st
    Right actual ->
      if deepEq actual tc.expected then
        recordPass st
      else
        recordFail
          ( "[PARSE] " <> tc.name <> " mismatch:\n"
              <> "  expected: " <> toCanonicalJson tc.expected <> "\n"
              <> "  actual  : " <> toCanonicalJson actual
          )
          st

runMultiCase :: Stats -> MultiCase -> Stats
runMultiCase st tc =
  case parseDocuments tc.input of
    Left err ->
      recordFail ("[MULTI] " <> tc.name <> ": unexpected error: " <> formatError err) st
    Right actual ->
      if actual == tc.expected then
        recordPass st
      else
        recordFail
          ( "[MULTI] " <> tc.name <> " mismatch:\n"
              <> "  expected: " <> show tc.expected <> "\n"
              <> "  actual  : " <> show actual
          )
          st

runErrorCase :: Stats -> ErrorCase -> Stats
runErrorCase st tc =
  case parseWith tc.opts tc.input of
    Right val ->
      recordFail ("[ERROR] " <> tc.name <> ": expected parse error, got: " <> toCanonicalJson val) st
    Left (YamlError err) ->
      let
        lineOk = case tc.expectedLine of
          Nothing -> true
          Just ln -> err.pos.line == ln
        colOk = case tc.expectedCol of
          Nothing -> true
          Just cl -> err.pos.column == cl
      in
        if lineOk && colOk then
          recordPass st
        else
          recordFail
            ( "[ERROR] " <> tc.name <> " wrong position:\n"
                <> "  expected: line=" <> show tc.expectedLine <> " col=" <> show tc.expectedCol <> "\n"
                <> "  actual  : line=" <> show err.pos.line <> " col=" <> show err.pos.column <> " (" <> err.message <> ")"
            )
            st

runDumpCase :: Stats -> DumpCase -> Stats
runDumpCase st tc =
  let
    actual = dumpWith tc.opts tc.value
  in
    if actual == tc.expected then
      recordPass st
    else
      recordFail
        ( "[DUMP] " <> tc.name <> " mismatch:\n"
            <> "  expected: " <> show tc.expected <> "\n"
            <> "  actual  : " <> show actual
        )
        st

runRoundtripCheck :: String -> DumpOptions -> YamlValue -> Stats -> Stats
runRoundtripCheck name opts val st =
  let
    dumped = dumpWith opts val
  in
    case parse dumped of
      Left err ->
        recordFail ("[RT] " <> name <> " re-parse error: " <> formatError err <> "\n  dumped:\n" <> dumped) st
      Right parsed ->
        if deepEq val parsed then
          recordPass st
        else
          recordFail
            ( "[RT] " <> name <> " mismatch:\n"
                <> "  orig  : " <> toCanonicalJson val <> "\n"
                <> "  parsed: " <> toCanonicalJson parsed <> "\n"
                <> "  dumped:\n" <> dumped
            )
            st

-- | Targeted semantic invariants (negative deepEq checks & dumper round-trip edge cases).
runInvariantChecks :: Stats
runInvariantChecks =
  let
    negZeroParsed = parse "-0.0"
    posZeroParsed = parse "0.0"
    parsedNegZeroDistinct = case negZeroParsed, posZeroParsed of
      Right a, Right b -> not (deepEq a b) && toCanonicalJson a == "{\"$float\":\"-0.0\"}"
      _, _ -> false
    trailingMsgOk = case parse "a: \"hello\" garbage\n" of
      Left (YamlError err) -> String.contains (String.Pattern "Unexpected trailing content") err.message
      Right _ -> false
    kv k v = Tuple (YString k) v
    indent10 = defaultDumpOptions { indent = 10 }
    indent1 = defaultDumpOptions { indent = 1 }
  in
    emptyStats
      # checkAssert "deepEq/neg-zero-not-eq-pos-zero" (not (deepEq (YFloat (negate 0.0)) (YFloat 0.0)))
      # checkAssert "deepEq/pos-zero-not-eq-neg-zero" (not (deepEq (YFloat 0.0) (YFloat (negate 0.0))))
      # checkAssert "deepEq/nan-eq-nan" (deepEq (YFloat Number.nan) (YFloat Number.nan))
      # checkAssert "deepEq/nan-not-eq-zero" (not (deepEq (YFloat Number.nan) (YFloat 0.0)))
      # checkAssert "parse/neg-zero-runtime-distinct" parsedNegZeroDistinct
      # checkAssert "err/trailing-content-message" trailingMsgOk
      # runRoundtripCheck "rt/doc-end-marker-root" defaultDumpOptions (YString "... world")
      # runRoundtripCheck "rt/doc-end-marker-tab" defaultDumpOptions (YString "...\tbar")
      # runRoundtripCheck "rt/doc-end-marker-map-key" defaultDumpOptions (YMap [ kv "... foo" (YInt 1) ])
      # runRoundtripCheck "rt/leading-bom-root" defaultDumpOptions (YString (bomPrefix <> "hello"))
      # runRoundtripCheck "rt/tagged-lead-space-in-map" defaultDumpOptions
          (YMap [ kv "k" (YTagged "!t" (YString "  lead\nline2\n")) ])
      # runRoundtripCheck "rt/tagged-lead-space-in-seq" defaultDumpOptions
          (YSeq [ YTagged "!t" (YString "  lead\nline2\n") ])
      # runRoundtripCheck "rt/tagged-lead-space-nested-map" defaultDumpOptions
          (YMap [ kv "outer" (YMap [ kv "k" (YTagged "!t" (YString "  lead\nline2\n")) ]) ])
      # runRoundtripCheck "rt/indent-10-lead-space-map" indent10
          (YMap [ kv "k" (YString "  lead\nline2\n"), kv "plain" (YString "a\nb\n") ])
      # runRoundtripCheck "rt/indent-1-lead-space-seq" indent1
          (YSeq [ YTagged "!t" (YString "  lead\nline2\n"), YMap [ kv "a" (YString "x\ny\n") ] ])
      # runRoundtripCheck "rt/crlf-multiline" defaultDumpOptions (YMap [ kv "s" (YString "a\r\nb") ])
      # runRoundtripCheck "rt/cr-and-lf-multiline" defaultDumpOptions (YMap [ kv "s" (YString "a\rb\nc") ])

-- | Stack-safety stress tests exercising all unbounded loops with O(1) stack depth.
runStackStressTests :: Stats
runStackStressTests =
  let
    -- 1. 2,000 double-quoted escapes (parseDoubleQuoted)
    dq2000Input = "\"" <> repeatLinear 2000 "\\n" <> "\""
    dq2000Ok = case parse dq2000Input of
      Right (YString s) -> String.length s == 2000
      _ -> false

    -- 2. 2,000 single-quoted escaped apostrophes (parseSingleQuoted)
    sq2000Input = "'" <> repeatLinear 2000 "''" <> "'"
    sq2000Ok = case parse sq2000Input of
      Right (YString s) -> String.length s == 2000
      _ -> false

    -- 3. 5,000-line block plain scalar (parseBlockPlainScalar)
    plain5000Input = "a" <> repeatLinear 4999 "\na"
    plain5000Ok = case parse plain5000Input of
      Right (YString s) -> String.length s == 9999
      _ -> false

    -- 4. 2,000-line flow plain scalar (parseFlowPlainScalar)
    flowPlain2000Input = "[\n" <> repeatLinear 2000 "  a\n" <> "]"
    flowPlain2000Ok = case parse flowPlain2000Input of
      Right (YSeq [ YString s ]) -> String.length s == 3999
      _ -> false

    -- 5. 1,500-document stream (parseStream)
    stream1500Input = repeatLinear 1500 "---\n1\n"
    stream1500Ok = case parseDocuments stream1500Input of
      Right docs -> Array.length docs == 1500
      _ -> false

    -- 6. 5,000 leading + 5,000 trailing blank lines in block scalar (detectThenCollect + findLastContentLine)
    blanks5000Input = "|\n" <> repeatLinear 5000 "\n" <> "  x\n" <> repeatLinear 5000 "\n"
    blanks5000Ok = case parse blanks5000Input of
      Right (YString s) -> String.length s == 5002
      _ -> false

    -- 7. 5,000-char double-quoted mapping key (skipDoubleQuotedSameLine)
    keyDq5000Input = "\"" <> repeatLinear 5000 "a" <> "\": 1\n"
    keyDq5000Ok = case parse keyDq5000Input of
      Right (YMap [ Tuple (YString k) (YInt 1) ]) -> String.length k == 5000
      _ -> false

    -- 8. 5,000-char single-quoted mapping key (skipSingleQuotedSameLine)
    keySq5000Input = "'" <> repeatLinear 5000 "b" <> "': 2\n"
    keySq5000Ok = case parse keySq5000Input of
      Right (YMap [ Tuple (YString k) (YInt 2) ]) -> String.length k == 5000
      _ -> false

    -- 9. 1,000-element single-line flow key (skipFlowSameLine)
    keyFlow1000Input = "[" <> repeatLinear 999 "1," <> "1]: ok\n"
    keyFlow1000Ok = case parse keyFlow1000Input of
      Right (YMap [ Tuple (YSeq xs) (YString "ok") ]) -> Array.length xs == 1000
      _ -> false

    -- 10. 5,000-digit integer (parseRadixInt + scanDigits)
    digits5000Input = repeatLinear 5000 "9"
    digits5000Ok = case parse digits5000Input of
      Right (YFloat f) -> not (Number.isFinite f) && f > 0.0
      _ -> false
  in
    emptyStats
      # checkAssert "stress/dq-2000-escapes" dq2000Ok
      # checkAssert "stress/sq-2000-escapes" sq2000Ok
      # checkAssert "stress/plain-5000-lines" plain5000Ok
      # checkAssert "stress/flow-plain-2000-lines" flowPlain2000Ok
      # checkAssert "stress/stream-1500-docs" stream1500Ok
      # checkAssert "stress/block-scalar-5000-blanks" blanks5000Ok
      # checkAssert "stress/dq-5000-char-key" keyDq5000Ok
      # checkAssert "stress/sq-5000-char-key" keySq5000Ok
      # checkAssert "stress/flow-1000-elem-key" keyFlow1000Ok
      # checkAssert "stress/5000-digit-int" digits5000Ok

main :: Effect Unit
main = do
  let sParse = Array.foldl runParseCase emptyStats allParseCases
  let sMulti = Array.foldl runMultiCase emptyStats allMultiCases
  let sError = Array.foldl runErrorCase emptyStats allErrorCases
  let sDump = Array.foldl runDumpCase emptyStats allDumpCases
  let sInv = runInvariantChecks
  let sStress = runStackStressTests
  let sFuzz = runRoundtripFuzz 140

  let totalPassed = sParse.passed + sMulti.passed + sError.passed + sDump.passed + sInv.passed + sStress.passed + sFuzz.passed
  let totalFailed = sParse.failed + sMulti.failed + sError.failed + sDump.failed + sInv.failed + sStress.failed + sFuzz.failed
  let totalAll = totalPassed + totalFailed

  Console.log ("  parse conformance : " <> show sParse.passed <> " / " <> show (sParse.passed + sParse.failed))
  Console.log ("  multi-document    : " <> show sMulti.passed <> " / " <> show (sMulti.passed + sMulti.failed))
  Console.log ("  error diagnostics : " <> show sError.passed <> " / " <> show (sError.passed + sError.failed))
  Console.log ("  dumper formatting : " <> show sDump.passed <> " / " <> show (sDump.passed + sDump.failed))
  Console.log ("  invariants & rt   : " <> show sInv.passed <> " / " <> show (sInv.passed + sInv.failed))
  Console.log ("  stack stress      : " <> show sStress.passed <> " / " <> show (sStress.passed + sStress.failed))
  Console.log ("  round-trip fuzz   : " <> show sFuzz.passed <> " / " <> show (sFuzz.passed + sFuzz.failed))
  Console.log ("purs-symfony-yaml unit suite: " <> show totalPassed <> " / " <> show totalAll <> " passed")

  let allFailures = sParse.failures <> sMulti.failures <> sError.failures <> sDump.failures <> sInv.failures <> sStress.failures <> sFuzz.failures
  for_ allFailures Console.error

  when (totalFailed > 0) (Process.exit' 1)
