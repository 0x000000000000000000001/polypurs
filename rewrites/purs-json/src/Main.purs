module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console as Console
import Effect.Ref as Ref
import Json (ErrorKind(..), Json(..), JsonError(..), Tape(..), TapeEntry(..), defaultFormatOptions, defaultParseConfig, exactEq, foldSax, indexBytes, indexBytesWith, indexString, indexStringWith, isNegZero, jsCompatFormatOptions, lookupField, parse, parseBytes, parseBytesWith, parseStringDirect, parseStringDirectWith, parseWith, scanStructuralIndex, showError, skipTapeValue, stringToUtf8, stringify, stringifyPretty, stringifyWith, tapeStats, tapeToJson, toNumber, utf8ToString)
import Json.Digest (adler32String)
import Json.Number (formatJsonNumber, normalizeShowFloat)
import Json.Utf8 (Utf8Decode(..), decodeUtf8At)
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

-- | Normalize CLI arguments across runtimes where `Node.Process.argv` either
-- | includes a 2-slot prefix (`[runtime, script, ...]`: node, purust, pypurs)
-- | or a 1-slot prefix (`[binary, ...]`: gopurs, phpurs).
extractCmdArgs :: Array String -> Array String
extractCmdArgs argv = go 1
  where
  len = Array.length argv
  isCmd s =
    s == "selftest"
      || s == "suite"
      || s == "parse"
      || s == "parse-js"
      || s == "parse-str"
      || s == "parse-direct"
      || s == "tape"
      || s == "check"
      || s == "bench"
      || s == "bench-dom"
      || s == "bench-tape"
      || s == "parity"
  go i
    | i >= len = []
    | otherwise = case Array.index argv i of
        Just s ->
          if isCmd s then Array.slice i len argv
          else go (i + 1)
        Nothing -> []

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = extractCmdArgs argv
  case Array.index args 0 of
    Nothing -> runSelfTest
    Just "selftest" -> runSelfTest
    Just "suite" ->
      let dir = fromMaybe "fixtures/JSONTestSuite/test_parsing" (Array.index args 1)
      in runJsonTestSuite dir
    Just "parse" ->
      case Array.index args 1 of
        Just path -> cmdParseFile path false
        Nothing -> failWith "usage: parse <file>"
    Just "parse-js" ->
      case Array.index args 1 of
        Just path -> cmdParseFile path true
        Nothing -> failWith "usage: parse-js <file>"
    Just "parse-str" ->
      case Array.index args 1 of
        Just path -> cmdParseStrFile path false
        Nothing -> failWith "usage: parse-str <file>"
    Just "parse-direct" ->
      case Array.index args 1 of
        Just path -> cmdParseStrFile path true
        Nothing -> failWith "usage: parse-direct <file>"
    Just "tape" ->
      case Array.index args 1 of
        Just path -> cmdTapeFile path
        Nothing -> failWith "usage: tape <file>"
    Just "check" ->
      case Array.index args 1 of
        Just path -> cmdCheckFile path
        Nothing -> failWith "usage: check <file>"
    Just "bench" ->
      case Array.index args 1 of
        Just path ->
          let iters = fromMaybe 5 (Array.index args 2 >>= Int.fromString)
          in cmdBenchDomFile path iters
        Nothing -> failWith "usage: bench <file> [iters]"
    Just "bench-dom" ->
      case Array.index args 1 of
        Just path ->
          let iters = fromMaybe 5 (Array.index args 2 >>= Int.fromString)
          in cmdBenchDomFile path iters
        Nothing -> failWith "usage: bench-dom <file> [iters]"
    Just "bench-tape" ->
      case Array.index args 1 of
        Just path ->
          let iters = fromMaybe 5 (Array.index args 2 >>= Int.fromString)
          in cmdBenchTapeFile path iters
        Nothing -> failWith "usage: bench-tape <file> [iters]"
    Just "parity" ->
      let dir = fromMaybe "fixtures/JSONTestSuite/test_parsing" (Array.index args 1)
      in cmdParityReport dir
    Just other ->
      failWith ("unknown command: " <> other)

failWith :: String -> Effect Unit
failWith msg = do
  Console.error ("ERROR: " <> msg)
  Process.exit' 1

-- | Pack a raw byte array into a dense contiguous `Array Int` via `STArray`
-- | so backends with specialized unboxed int-array representations store bytes
-- | compactly without per-element boxing.
packByteArray :: Array Int -> Array Int
packByteArray raw = ST.run do
  let n = Array.length raw
  out <- STArray.new
  ST.for 0 n \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex raw i)) out)
  STArray.unsafeFreeze out

readFileBytes :: String -> Effect (Array Int)
readFileBytes path = do
  buf <- FS.readFile path
  raw <- Buffer.toArray buf
  pure (packByteArray raw)

-- | Parse file from raw UTF-8 bytes and print canonical serialized JSON.
cmdParseFile :: String -> Boolean -> Effect Unit
cmdParseFile path jsCompat = do
  bytes <- readFileBytes path
  case parseBytes bytes of
    Left err -> failWith (showError err)
    Right val ->
      let opts = if jsCompat then jsCompatFormatOptions else defaultFormatOptions
      in Console.log (stringifyWith opts val)

-- | Parse file via String parser (`parse` or `parseStringDirect`).
cmdParseStrFile :: String -> Boolean -> Effect Unit
cmdParseStrFile path direct = do
  bytes <- readFileBytes path
  case utf8ToString bytes of
    Left off -> failWith ("InvalidUtf8 at offset " <> show off)
    Right s ->
      let res = if direct then parseStringDirect s else parse s
      in case res of
           Left err -> failWith (showError err)
           Right val -> Console.log (stringify val)

-- | Run Stage-1 structural index + Stage-2 flat tape + DOM reconstruction parity.
cmdTapeFile :: String -> Effect Unit
cmdTapeFile path = do
  bytes <- readFileBytes path
  case scanStructuralIndex bytes of
    Left err -> failWith ("stage1 failed: " <> showError err)
    Right idx ->
      case indexBytes bytes of
        Left err -> failWith ("stage2 failed: " <> showError err)
        Right tape ->
          case tapeToJson tape of
            Left err -> failWith ("tapeToJson failed: " <> showError err)
            Right dom -> do
              let st = tapeStats tape
              let saxCount = foldSax (\n _ -> n + 1) 0 tape
              let out = stringify dom
              Console.log
                ( "tape entries=" <> show st.entryCount
                    <> " stage1=" <> show (Array.length idx.offsets)
                    <> " sax=" <> show saxCount
                    <> " objects=" <> show st.objects
                    <> " arrays=" <> show st.arrays
                    <> " keys=" <> show st.keys
                    <> " strings=" <> show st.strings
                    <> " escaped=" <> show st.escapedStrings
                    <> " ints=" <> show st.ints
                    <> " bigints=" <> show st.bigInts
                    <> " numbers=" <> show st.numbers
                    <> " maxDepth=" <> show st.maxDepth
                    <> " digest=" <> adler32String out
                )

-- | Full 3-engine verification on a corpus file:
-- | BytesParser == Parser (String) == (Tape -> tapeToJson) + roundtrip identity.
cmdCheckFile :: String -> Effect Unit
cmdCheckFile path = do
  bytes <- readFileBytes path
  case parseBytes bytes of
    Left err -> failWith ("parseBytes failed: " <> showError err)
    Right vBytes ->
      case indexBytes bytes of
        Left err -> failWith ("indexBytes failed: " <> showError err)
        Right tape ->
          case tapeToJson tape of
            Left err -> failWith ("tapeToJson failed: " <> showError err)
            Right vTape ->
              if not (exactEq vBytes vTape) then
                failWith "MISMATCH: parseBytes /= tapeToJson"
              else
                case utf8ToString bytes of
                  Left off -> failWith ("utf8ToString failed at " <> show off)
                  Right str ->
                    case parse str of
                      Left err -> failWith ("parse(String) failed: " <> showError err)
                      Right vStr ->
                        if not (exactEq vBytes vStr) then
                          failWith "MISMATCH: parseBytes /= parse(String)"
                        else do
                          let canon = stringify vBytes
                          case parse canon of
                            Left err -> failWith ("roundtrip parse(stringify) failed: " <> showError err)
                            Right vRt ->
                              if not (exactEq vBytes vRt) then
                                failWith "MISMATCH: roundtrip parse(stringify(v)) /= v"
                              else do
                                let st = tapeStats tape
                                Console.log
                                  ( "OK file=" <> path
                                      <> " bytes=" <> show (Array.length bytes)
                                      <> " tape=" <> show st.entryCount
                                      <> " digest=" <> adler32String canon
                                  )

-- | Fair DOM benchmark workload (for bench.sh): runs `iters` iterations of
-- | parseBytes + stringify (1 parse + 1 compact UTF-8 serialization per iteration,
-- | matching serde_json, Node.js V8 JSON, and Python json apples-to-apples).
cmdBenchDomFile :: String -> Int -> Effect Unit
cmdBenchDomFile path iters = do
  bytes <- readFileBytes path
  accRef <- Ref.new 0
  runLoop iters bytes accRef
  total <- Ref.read accRef
  Console.log ("BENCH_DOM_OK iters=" <> show iters <> " checksum=" <> show total)
  where
  runLoop n bs accRef
    | n <= 0 = pure unit
    | otherwise = do
        case parseBytes bs of
          Left err -> failWith ("bench-dom parseBytes failed: " <> showError err)
          Right v -> do
            let out = stringify v
            let step = CodeUnits.length out `mod` 65521
            void (Ref.modify (\a -> (a + step) `mod` 65521) accRef)
            runLoop (n - 1) bs accRef

-- | Zero-copy structural tape benchmark workload (for bench.sh): runs `iters`
-- | iterations of Stage-2 `indexBytes` only (simdjson-style indexing).
cmdBenchTapeFile :: String -> Int -> Effect Unit
cmdBenchTapeFile path iters = do
  bytes <- readFileBytes path
  accRef <- Ref.new 0
  runLoop iters bytes accRef
  total <- Ref.read accRef
  Console.log ("BENCH_TAPE_OK iters=" <> show iters <> " checksum=" <> show total)
  where
  runLoop n bs accRef
    | n <= 0 = pure unit
    | otherwise = do
        case indexBytes bs of
          Left err -> failWith ("bench-tape indexBytes failed: " <> showError err)
          Right (Tape t) -> do
            let step = Array.length t.entries `mod` 65521
            void (Ref.modify (\a -> (a + step) `mod` 65521) accRef)
            runLoop (n - 1) bs accRef

-- | Run all JSONTestSuite files in `dir` and verify strict RFC 8259 conformance.
runJsonTestSuite :: String -> Effect Unit
runJsonTestSuite dir = do
  filesRaw <- FS.readdir dir
  let files = Array.sort (Array.filter (\f -> CodeUnits.takeRight 5 f == ".json") filesRaw)
  yPass <- Ref.new 0
  yFail <- Ref.new 0
  nPass <- Ref.new 0
  nFail <- Ref.new 0
  iAccept <- Ref.new 0
  iReject <- Ref.new 0
  tapeMismatch <- Ref.new 0
  rtMismatch <- Ref.new 0

  runSuiteFiles dir files yPass yFail nPass nFail iAccept iReject tapeMismatch rtMismatch

  yp <- Ref.read yPass
  yf <- Ref.read yFail
  np <- Ref.read nPass
  nf <- Ref.read nFail
  ia <- Ref.read iAccept
  ir <- Ref.read iReject
  tm <- Ref.read tapeMismatch
  rm <- Ref.read rtMismatch

  Console.log
    ( "JSONTestSuite total=" <> show (Array.length files)
        <> " y_pass=" <> show yp <> "/" <> show (yp + yf)
        <> " n_pass=" <> show np <> "/" <> show (np + nf)
        <> " i_accept=" <> show ia
        <> " i_reject=" <> show ir
        <> " tape_mismatch=" <> show tm
        <> " roundtrip_mismatch=" <> show rm
    )
  when (yf > 0 || nf > 0 || tm > 0 || rm > 0) do
    Process.exit' 1

runSuiteFiles
  :: String
  -> Array String
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Ref.Ref Int
  -> Effect Unit
runSuiteFiles dir files yPass yFail nPass nFail iAccept iReject tapeMismatch rtMismatch = go 0
  where
  len = Array.length files
  go idx
    | idx >= len = pure unit
    | otherwise = do
        case Array.index files idx of
          Nothing -> pure unit
          Just name -> do
            let fullPath = dir <> "/" <> name
            bytes <- readFileBytes fullPath
            let pRes = parseBytes bytes
            let tRes = indexBytes bytes >>= tapeToJson
            -- Verify BytesParser and Tape->DOM agree on accept/reject and exact value!
            case pRes, tRes of
              Right vp, Right vt ->
                when (not (exactEq vp vt)) do
                  Console.error ("TAPE VALUE MISMATCH: " <> name)
                  void (Ref.modify (_ + 1) tapeMismatch)
              Left _, Left _ -> pure unit
              _, _ -> do
                Console.error ("TAPE ACCEPT/REJECT MISMATCH: " <> name)
                void (Ref.modify (_ + 1) tapeMismatch)

            let prefix = CodeUnits.take 2 name
            if prefix == "y_" then
              case pRes of
                Right v -> do
                  void (Ref.modify (_ + 1) yPass)
                  -- Verify canonical roundtrip: parse(stringify(v)) == v
                  let s = stringify v
                  case parse s of
                    Right v2 ->
                      when (not (exactEq v v2)) do
                        Console.error ("ROUNDTRIP MISMATCH on " <> name <> " serialized=" <> s)
                        void (Ref.modify (_ + 1) rtMismatch)
                    Left err -> do
                      Console.error ("ROUNDTRIP PARSE FAIL on " <> name <> ": " <> showError err <> " s=" <> s)
                      void (Ref.modify (_ + 1) rtMismatch)
                Left err -> do
                  Console.error ("FAIL y_ rejected: " <> name <> " -> " <> showError err)
                  void (Ref.modify (_ + 1) yFail)
            else if prefix == "n_" then
              case pRes of
                Left _ -> void (Ref.modify (_ + 1) nPass)
                Right v -> do
                  Console.error ("FAIL n_ accepted: " <> name <> " -> " <> stringify v)
                  void (Ref.modify (_ + 1) nFail)
            else
              case pRes of
                Right v -> do
                  void (Ref.modify (_ + 1) iAccept)
                  let s = stringify v
                  case parse s of
                    Right v2 ->
                      when (not (exactEq v v2)) do
                        Console.error ("ROUNDTRIP MISMATCH on i_ " <> name)
                        void (Ref.modify (_ + 1) rtMismatch)
                    Left err -> do
                      Console.error ("ROUNDTRIP PARSE FAIL on i_ " <> name <> ": " <> showError err)
                      void (Ref.modify (_ + 1) rtMismatch)
                Left _ -> void (Ref.modify (_ + 1) iReject)
            go (idx + 1)

-- | Deterministic cross-backend parity report covering:
-- | 1. All 318 JSONTestSuite cases (per-file status + canonical digest)
-- | 2. Edge cases (-0.0, large integers, subnormals, surrogate pairs, deep nesting)
cmdParityReport :: String -> Effect Unit
cmdParityReport dir = do
  filesRaw <- FS.readdir dir
  let files = Array.sort (Array.filter (\f -> CodeUnits.takeRight 5 f == ".json") filesRaw)
  linesRef <- Ref.new ([] :: Array String)
  goFiles 0 (Array.length files) files linesRef
  ls <- Ref.read linesRef
  let suiteSig = adler32String (Array.foldl (\acc l -> acc <> l <> "\n") "" ls)
  let edgeSig = computeEdgeParityDigest unit
  Console.log ("PARITY files=" <> show (Array.length files) <> " suite=" <> suiteSig <> " edges=" <> edgeSig)
  where
  goFiles idx len files linesRef
    | idx >= len = pure unit
    | otherwise =
        case Array.index files idx of
          Nothing -> pure unit
          Just name -> do
            bytes <- readFileBytes (dir <> "/" <> name)
            let
              entry = case parseBytes bytes of
                Left (JsonError e) -> name <> ":ERR:" <> show e.kind <> "@" <> show e.offset
                Right v -> name <> ":OK:" <> adler32String (stringify v)
            void (Ref.modify (\arr -> Array.snoc arr entry) linesRef)
            goFiles (idx + 1) len files linesRef

-- | Deterministic edge-case fingerprint exercised across all 6 backends.
computeEdgeParityDigest :: Unit -> String
computeEdgeParityDigest _ =
  let
    cases =
      [ "-0"
      , "-0.0"
      , "0"
      , "0.0"
      , "2147483647"
      , "-2147483647"
      , "-2147483648"
      , "2147483648"
      , "9007199254740991"
      , "9007199254740992"
      , "9007199254740993"
      , "505874924095815681"
      , "9223372036854775807"
      , "-9223372036854775808"
      , "100000000000000000000"
      , "0.1"
      , "0.2"
      , "0.30000000000000004"
      , "-114.071883"
      , "49.000000000000114"
      , "1e-5"
      , "1e-6"
      , "1e-7"
      , "1e17"
      , "1e20"
      , "1e21"
      , "5e-324"
      , "3e-324"
      , "2e-324"
      , "1e-324"
      , "1e-325"
      , "123e-10000000"
      , "1.7976931348623157e308"
      , "1e309"
      , "\"\\uD834\\uDD1E\""
      , "\"\\uD83D\\uDE00\\u0000\\b\\f\\n\\r\\t\\\"\\\\\\/\""
      , "[\"😀🚀𝄞\",9223372036854775807,1.7976931348623157e308,true,false,null]"
      , "\"\\uD800\""
      , "\"\\uDC00\""
      , "\"\\uD800\\u0041\""
      , buildNested 500
      , buildNested 513
      ]
    evalRes = case _ of
      Left (JsonError e) -> "E:" <> show e.kind
      Right v ->
        let
          nz = case v of
            JNumber n -> if isNegZero n then "NZ:" else ""
            _ -> ""
        in "O:" <> nz <> stringify v
    evalOne s =
      let
        rStr = evalRes (parse s)
        rDirect = evalRes (parseStringDirect s)
        rBytes = case stringToUtf8 s of
          Left _ -> "UERR"
          Right bs -> evalRes (parseBytes bs)
        rTape = case stringToUtf8 s of
          Left _ -> "UERR"
          Right bs -> evalRes (indexBytes bs >>= tapeToJson)
      in if rStr == rDirect && rStr == rBytes && rStr == rTape then rStr
         else "DIFF(" <> rStr <> "|" <> rDirect <> "|" <> rBytes <> "|" <> rTape <> ")"
    extraChecks =
      "FMT_FF_NZ=" <> formatJsonNumber false false (-0.0) <> "\n"
        <> "FMT_FF_PZ=" <> formatJsonNumber false false 0.0 <> "\n"
        <> "TONUM_OVF=" <> show (toNumber (JBigInt "1e400")) <> "\n"
    summary = Array.foldl (\acc c -> acc <> evalOne c <> "\n") "" cases <> extraChecks
  in adler32String summary

buildNested :: Int -> String
buildNested depth = repeatStr depth "[" <> "0" <> repeatStr depth "]"

buildNestedObj :: Int -> String
buildNestedObj depth = repeatStr depth "{\"a\":" <> "0" <> repeatStr depth "}"

repeatStr :: Int -> String -> String
repeatStr n s = go n ""
  where
  go k acc
    | k <= 0 = acc
    | otherwise = go (k - 1) (acc <> s)

-- | Self-contained deterministic unit & edge-case test suite (zero external files needed).
runSelfTest :: Effect Unit
runSelfTest = do
  passRef <- Ref.new 0
  failRef <- Ref.new 0

  let
    check :: String -> Boolean -> Effect Unit
    check name cond =
      if cond then
        void (Ref.modify (_ + 1) passRef)
      else do
        Console.error ("FAIL: " <> name)
        void (Ref.modify (_ + 1) failRef)

    checkParseOk :: String -> String -> Json -> Effect Unit
    checkParseOk name input expected = do
      let r1 = parse input
      let r2 = parseStringDirect input
      let r3 = case stringToUtf8 input of
            Left idx -> Left (JsonError { offset: idx, kind: LoneSurrogate })
            Right bs -> parseBytes bs
      let r4 = indexString input >>= tapeToJson
      let ok1 = case r1 of
            Right v -> exactEq v expected
            Left _ -> false
      let ok2 = case r2 of
            Right v -> exactEq v expected
            Left _ -> false
      let ok3 = case r3 of
            Right v -> exactEq v expected
            Left _ -> false
      let ok4 = case r4 of
            Right v -> exactEq v expected
            Left _ -> false
      check (name <> " [parse]") ok1
      check (name <> " [parseStringDirect]") ok2
      check (name <> " [parseBytes]") ok3
      check (name <> " [tapeToJson]") ok4

    checkParseErr :: String -> String -> ErrorKind -> Effect Unit
    checkParseErr name input expectedKind = do
      let
        kindMatches actual expected =
          if actual == expected then true
          else case actual, expected of
            UnexpectedByte b, UnexpectedChar c -> b == c
            UnexpectedChar c, UnexpectedByte b -> c == b
            _, _ -> false
        isMatch :: forall a. Either JsonError a -> Boolean
        isMatch = case _ of
          Left (JsonError e) -> kindMatches e.kind expectedKind
          Right _ -> false
      check (name <> " [parse err]") (isMatch (parse input))
      check (name <> " [direct err]") (isMatch (parseStringDirect input))
      case stringToUtf8 input of
        Right bs -> do
          check (name <> " [bytes err]") (isMatch (parseBytes bs))
          check (name <> " [tape err]") (isMatch (indexBytes bs))
        Left _ -> pure unit

  -- 1. Core primitives
  checkParseOk "null" "null" JNull
  checkParseOk "true" "true" (JBool true)
  checkParseOk "false" "false" (JBool false)
  checkParseOk "ws around true" " \t\r\n true \n\t " (JBool true)

  -- 2. Numbers: zero, negative zero, 32-bit int boundaries, 64-bit bigints, floats, subnormals
  checkParseOk "int zero" "0" (JInt 0)
  checkParseOk "neg zero int" "-0" (JNumber (-0.0))
  checkParseOk "neg zero float" "-0.0" (JNumber (-0.0))
  checkParseOk "pos zero float" "0.0" (JNumber 0.0)
  check "isNegZero(-0.0) is true" (isNegZero (-0.0))
  check "isNegZero(0.0) is false" (not (isNegZero 0.0))
  check "exactEq distinguishes -0.0 and 0.0" (not (exactEq (JNumber (-0.0)) (JNumber 0.0)))
  check "exactEq NaN != NaN" (not (exactEq (JNumber Number.nan) (JNumber Number.nan)))
  check "stringify -0.0 preserves sign" (stringify (JNumber (-0.0)) == "-0.0")
  check "jsCompat stringify -0.0 is 0" (stringifyWith jsCompatFormatOptions (JNumber (-0.0)) == "0")
  check "formatJsonNumber false false (-0.0) is 0.0" (formatJsonNumber false false (-0.0) == "0.0")
  check "formatJsonNumber false false 0.0 is 0.0" (formatJsonNumber false false 0.0 == "0.0")
  check "formatJsonNumber false true (-0.0) is 0" (formatJsonNumber false true (-0.0) == "0")
  check "formatJsonNumber false true 0.0 is 0" (formatJsonNumber false true 0.0 == "0")
  check "stringify NaN emits null" (stringify (JNumber Number.nan) == "null")
  check "stringify Infinity emits null" (stringify (JNumber Number.infinity) == "null")
  check "stringify -Infinity emits null" (stringify (JNumber (negate Number.infinity)) == "null")
  check "stringify 1e-5 fixed" (stringify (JNumber 1.0e-5) == "0.00001")
  check "stringify 1e-6 fixed" (stringify (JNumber 1.0e-6) == "0.000001")
  check "stringify 1e-7 sci" (stringify (JNumber 1.0e-7) == "1e-7")
  check "stringify 1e17 fixed" (stringify (JNumber 1.0e17) == "100000000000000000.0")
  check "stringify 1e20 fixed" (stringify (JNumber 1.0e20) == "100000000000000000000.0")
  check "jsCompat stringify 1e20 strips .0" (stringifyWith jsCompatFormatOptions (JNumber 1.0e20) == "100000000000000000000")
  check "stringify 1e21 sci" (stringify (JNumber 1.0e21) == "1e+21")
  check "normalizeShowFloat PHP 1.0E-5" (normalizeShowFloat "1.0E-5" == "0.00001")
  check "normalizeShowFloat PHP 1.0E-6" (normalizeShowFloat "1.0E-6" == "0.000001")
  check "normalizeShowFloat PHP -1.5E-5" (normalizeShowFloat "-1.5E-5" == "-0.000015")
  check "normalizeShowFloat PHP 1.23456E-6" (normalizeShowFloat "1.23456E-6" == "0.00000123456")
  check "normalizeShowFloat PHP 1.0E+17" (normalizeShowFloat "1.0E+17" == "100000000000000000.0")
  check "normalizeShowFloat PHP 1.0E+20" (normalizeShowFloat "1.0E+20" == "100000000000000000000.0")
  check "normalizeShowFloat PHP 1.2345678901234567E+20" (normalizeShowFloat "1.2345678901234567E+20" == "123456789012345670000.0")
  check "normalizeShowFloat PHP 1.0E+21" (normalizeShowFloat "1.0E+21" == "1e+21")
  check "normalizeShowFloat PHP 5.0E-324" (normalizeShowFloat "5.0E-324" == "5e-324")
  check "normalizeShowFloat Go 1.23e-07" (normalizeShowFloat "1.23e-07" == "1.23e-7")

  checkParseOk "int max32" "2147483647" (JInt 2147483647)
  checkParseOk "int -max32" "-2147483647" (JInt (-2147483647))
  checkParseOk "int min32 uses JBigInt" "-2147483648" (JBigInt "-2147483648")
  checkParseOk "int64 max" "9223372036854775807" (JBigInt "9223372036854775807")
  checkParseOk "int64 min" "-9223372036854775808" (JBigInt "-9223372036854775808")
  checkParseOk "twitter snowflake id" "505874924095815681" (JBigInt "505874924095815681")
  checkParseOk "clinger float" "-114.071883" (JNumber (-114.071883))
  checkParseOk "exact 0.30000000000000004" "0.30000000000000004" (JNumber 0.30000000000000004)
  checkParseOk "float exp 1e22" "1e22" (JNumber 1.0e22)
  checkParseOk "underflow 123e-10000000" "123e-10000000" (JNumber 0.0)
  checkParseOk "neg underflow -123e-10000000" "-123e-10000000" (JNumber (-0.0))
  checkParseOk "zero huge exp 0e999999999" "0e999999999" (JNumber 0.0)
  checkParseOk "neg zero huge exp -0e999999999" "-0e999999999" (JNumber (-0.0))
  checkParseOk "subnormal 5e-324" "5e-324" (JNumber 5.0e-324)
  checkParseOk "underflow 1e-324" "1e-324" (JNumber 0.0)
  checkParseErr "overflow 1e309" "1e309" NumberOverflow
  checkParseErr "overflow 1.8e308" "1.8e308" NumberOverflow
  checkParseErr "leading zero 01" "01" InvalidNumber
  checkParseErr "leading zero -01" "-01" InvalidNumber
  checkParseErr "leading plus +1" "+1" (UnexpectedChar 0x2B)
  checkParseErr "trailing dot 1." "1." InvalidNumber
  checkParseErr "leading dot .5" ".5" (UnexpectedChar 0x2E)
  checkParseErr "incomplete exp 1e" "1e" InvalidNumber
  checkParseErr "incomplete exp 1e+" "1e+" InvalidNumber

  -- 3. Strings, escapes, UTF-8, surrogate pairs, control chars
  checkParseOk "empty string" "\"\"" (JString "")
  checkParseOk "plain ascii" "\"hello world 123\"" (JString "hello world 123")
  checkParseOk "escapes" "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\"" (JString "\"\\/\x08\x0C\n\r\t")
  checkParseOk "escaped null" "\"a\\u0000b\"" (JString ("a" <> "\x00" <> "b"))
  checkParseOk "surrogate pair G clef" "\"\\uD834\\uDD1E\"" (JString "\x1D11E")
  checkParseOk "surrogate pair emoji" "\"\\uD83D\\uDE00\"" (JString "\x1F600")
  checkParseOk "literal non-BMP emoji + bigint + float + literals"
    "[\"😀🚀𝄞\",9223372036854775807,1.7976931348623157e308,true,false,null]"
    ( JArray
        [ JString "😀🚀𝄞"
        , JBigInt "9223372036854775807"
        , JNumber 1.7976931348623157e308
        , JBool true
        , JBool false
        , JNull
        ]
    )
  checkParseOk "DEL 0x7F allowed" "\"\x7F\"" (JString "\x7F")
  check "stringify escapes control char" (stringify (JString "\x00\x01\x1F") == "\"\\u0000\\u0001\\u001f\"")
  checkParseErr "lone high surrogate" "\"\\uD800\"" LoneSurrogate
  checkParseErr "lone low surrogate" "\"\\uDC00\"" LoneSurrogate
  checkParseErr "high surrogate + non-surrogate" "\"\\uD800\\u0041\"" LoneSurrogate
  checkParseErr "high surrogate + plain char" "\"\\uD800a\"" LoneSurrogate
  checkParseErr "unescaped newline" "\"a\nb\"" (UnescapedControlChar 0x0A)
  checkParseErr "unescaped tab" "\"a\tb\"" (UnescapedControlChar 0x09)
  checkParseErr "unescaped nul" ("\"a" <> "\x00" <> "b\"") (UnescapedControlChar 0x00)
  checkParseErr "invalid escape \\a" "\"\\a\"" InvalidEscape
  checkParseErr "invalid hex \\u123G" "\"\\u123G\"" InvalidUnicodeEscape

  -- 4. Raw UTF-8 RFC 3629 byte boundaries & negative/out-of-range byte guards
  let
    checkBytesErr name bs kind =
      let
        okB = case parseBytes bs of
          Left (JsonError e) -> e.kind == kind
          Right _ -> false
        okT = case indexBytes bs of
          Left (JsonError e) -> e.kind == kind
          Right _ -> false
      in do
        check (name <> " [bytes]") okB
        check (name <> " [tape]") okT
    checkBytesOk name bs expected =
      let
        okB = case parseBytes bs of
          Right v -> exactEq v expected
          Left _ -> false
        okT = case indexBytes bs >>= tapeToJson of
          Right v -> exactEq v expected
          Left _ -> false
      in do
        check (name <> " [bytes ok]") okB
        check (name <> " [tape ok]") okT
  -- Valid RFC 3629 UTF-8 boundaries
  checkBytesOk "UTF-8 2-byte min U+0080" [0x22, 0xC2, 0x80, 0x22] (JString "\x0080")
  checkBytesOk "UTF-8 2-byte max U+07FF" [0x22, 0xDF, 0xBF, 0x22] (JString "\x07FF")
  checkBytesOk "UTF-8 3-byte min U+0800" [0x22, 0xE0, 0xA0, 0x80, 0x22] (JString "\x0800")
  checkBytesOk "UTF-8 3-byte pre-surrogate U+D7FF" [0x22, 0xED, 0x9F, 0xBF, 0x22] (JString "\xD7FF")
  checkBytesOk "UTF-8 3-byte post-surrogate U+E000" [0x22, 0xEE, 0x80, 0x80, 0x22] (JString "\xE000")
  checkBytesOk "UTF-8 3-byte max U+FFFF" [0x22, 0xEF, 0xBF, 0xBF, 0x22] (JString "\xFFFF")
  checkBytesOk "UTF-8 4-byte min U+10000" [0x22, 0xF0, 0x90, 0x80, 0x80, 0x22] (JString "\x10000")
  checkBytesOk "UTF-8 4-byte max U+10FFFF" [0x22, 0xF4, 0x8F, 0xBF, 0xBF, 0x22] (JString "\x10FFFF")
  -- Invalid RFC 3629 UTF-8 boundaries & out-of-range byte integers
  checkBytesErr "UTF-8 BOM rejected" [0xEF, 0xBB, 0xBF, 0x7B, 0x7D] (UnexpectedByte 0xEF)
  checkBytesErr "overlong 2-byte NUL C0 80" [0x22, 0xC0, 0x80, 0x22] InvalidUtf8
  checkBytesErr "overlong 2-byte max C1 BF" [0x22, 0xC1, 0xBF, 0x22] InvalidUtf8
  checkBytesErr "overlong 3-byte E0 80 AF" [0x22, 0xE0, 0x80, 0xAF, 0x22] InvalidUtf8
  checkBytesErr "overlong 3-byte max E0 9F BF" [0x22, 0xE0, 0x9F, 0xBF, 0x22] InvalidUtf8
  checkBytesErr "UTF-8 surrogate min U+D800" [0x22, 0xED, 0xA0, 0x80, 0x22] InvalidUtf8
  checkBytesErr "UTF-8 surrogate max U+DFFF" [0x22, 0xED, 0xBF, 0xBF, 0x22] InvalidUtf8
  checkBytesErr "overlong 4-byte min F0 80 80 80" [0x22, 0xF0, 0x80, 0x80, 0x80, 0x22] InvalidUtf8
  checkBytesErr "overlong 4-byte max F0 8F BF BF" [0x22, 0xF0, 0x8F, 0xBF, 0xBF, 0x22] InvalidUtf8
  checkBytesErr "UTF-8 > U+10FFFF F4 90 80 80" [0x22, 0xF4, 0x90, 0x80, 0x80, 0x22] InvalidUtf8
  checkBytesErr "UTF-8 invalid lead F5 80 80 80" [0x22, 0xF5, 0x80, 0x80, 0x80, 0x22] InvalidUtf8
  checkBytesErr "UTF-8 invalid lead FE" [0x22, 0xFE, 0x22] InvalidUtf8
  checkBytesErr "UTF-8 invalid lead FF" [0x22, 0xFF, 0x22] InvalidUtf8
  checkBytesErr "lone continuation byte 80" [0x22, 0x80, 0x22] InvalidUtf8
  checkBytesErr "lone continuation byte BF" [0x22, 0xBF, 0x22] InvalidUtf8
  checkBytesErr "truncated 2-byte" [0x22, 0xC2, 0x22] InvalidUtf8
  checkBytesErr "truncated 3-byte" [0x22, 0xE2, 0x82, 0x22] InvalidUtf8
  checkBytesErr "truncated 4-byte" [0x22, 0xF0, 0x90, 0x80, 0x22] InvalidUtf8
  checkBytesErr "invalid 0xE5 after escape" [0x22, 0x5C, 0x22, 0xE5, 0x22] InvalidUtf8
  checkBytesErr "negative byte -1 in string" [0x22, -1, 0x22] InvalidUtf8
  checkBytesErr "negative byte -1 after backslash" [0x22, 0x5C, -1, 0x22] InvalidUtf8
  checkBytesErr "byte > 255 (256) in string" [0x22, 256, 0x22] InvalidUtf8
  checkBytesErr "byte > 255 (0x122) in string" [0x22, 0x122, 0x22] InvalidUtf8
  check "decodeUtf8At rejects negative pos"
    ( case decodeUtf8At [0x41] 1 (-1) of
        Utf8Err (-1) -> true
        _ -> false
    )
  check "decodeUtf8At rejects pos == len"
    ( case decodeUtf8At [0x41] 1 1 of
        Utf8Err 1 -> true
        _ -> false
    )
  check "decodeUtf8At rejects len > Array.length"
    ( case decodeUtf8At [0x41] 5 0 of
        Utf8Err 0 -> true
        _ -> false
    )

  -- 5. Structures, trailing commas, depth limit, pretty-print, key sorting
  checkParseOk "empty array" "[]" (JArray [])
  checkParseOk "empty object" "{}" (JObject [])
  checkParseOk "nested mix" "{\"a\":[1,true,null,\"x\"],\"b\":{\"k\":-3.5}}"
    ( JObject
        [ Tuple "a" (JArray [JInt 1, JBool true, JNull, JString "x"])
        , Tuple "b" (JObject [Tuple "k" (JNumber (-3.5))])
        ]
    )
  checkParseErr "empty input" "" UnexpectedEof
  checkParseErr "trailing comma array" "[1,]" (UnexpectedChar 0x5D)
  checkParseErr "trailing comma object" "{\"a\":1,}" ExpectedKey
  checkParseErr "trailing garbage" "true false" TrailingGarbage
  checkParseErr "non-string key" "{1:2}" ExpectedKey
  checkParseErr "missing colon" "{\"a\" 1}" ExpectedColon

  -- 6. Deep nesting & exact maxDepth boundaries across ALL 4 engines (arrays + objects)
  let
    checkMaxDepthOk name cfg input = do
      let bs = fromMaybe [] (eitherToMaybe (stringToUtf8 input))
      check (name <> " [parseWith ok]") (isRightEither (parseWith cfg input))
      check (name <> " [parseStringDirectWith ok]") (isRightEither (parseStringDirectWith cfg input))
      check (name <> " [parseBytesWith ok]") (isRightEither (parseBytesWith cfg bs))
      check (name <> " [indexBytesWith ok]") (isRightEither (indexBytesWith cfg bs >>= tapeToJson))
    checkMaxDepthErr name cfg input = do
      let bs = fromMaybe [] (eitherToMaybe (stringToUtf8 input))
      let
        isMaxDepth :: forall a. Either JsonError a -> Boolean
        isMaxDepth = case _ of
          Left (JsonError e) -> e.kind == MaxDepthExceeded
          Right _ -> false
      check (name <> " [parseWith MaxDepth]") (isMaxDepth (parseWith cfg input))
      check (name <> " [parseStringDirectWith MaxDepth]") (isMaxDepth (parseStringDirectWith cfg input))
      check (name <> " [parseBytesWith MaxDepth]") (isMaxDepth (parseBytesWith cfg bs))
      check (name <> " [indexBytesWith MaxDepth]") (isMaxDepth (indexBytesWith cfg bs))
      check (name <> " [indexStringWith MaxDepth]") (isMaxDepth (indexStringWith cfg input))
  checkMaxDepthOk "maxDepth=0 accepts primitive" { maxDepth: 0 } "42"
  checkMaxDepthErr "maxDepth=0 rejects empty array" { maxDepth: 0 } "[]"
  checkMaxDepthErr "maxDepth=0 rejects empty object" { maxDepth: 0 } "{}"
  checkMaxDepthOk "maxDepth=4 accepts depth 4 array" { maxDepth: 4 } "[[[[1]]]]"
  checkMaxDepthErr "maxDepth=4 rejects depth 5 array" { maxDepth: 4 } "[[[[[1]]]]]"
  checkMaxDepthOk "maxDepth=4 accepts depth 4 object" { maxDepth: 4 } (buildNestedObj 4)
  checkMaxDepthErr "maxDepth=4 rejects depth 5 object" { maxDepth: 4 } (buildNestedObj 5)
  let nested512 = buildNested 512
  let nested513 = buildNested 513
  let nestedObj512 = buildNestedObj 512
  let nestedObj513 = buildNestedObj 513
  checkMaxDepthOk "default maxDepth=512 accepts depth 512 array" defaultParseConfig nested512
  checkMaxDepthErr "default maxDepth=512 rejects depth 513 array" defaultParseConfig nested513
  checkMaxDepthOk "default maxDepth=512 accepts depth 512 object" defaultParseConfig nestedObj512
  checkMaxDepthErr "default maxDepth=512 rejects depth 513 object" defaultParseConfig nestedObj513
  case parse nested512 of
    Right v -> check "depth 512 stringify roundtrips" (stringify v == nested512)
    Left err -> check ("depth 512 parse failed: " <> showError err) false

  -- 7. Stage-1 scanStructuralIndex, Stage-2 Tape skipTapeValue, malformed tapeToJson, & SAX
  case stringToUtf8 "{\"a\":[1,\"b,}:\",true],\"c\":{}}" of
    Left _ -> check "scanStructuralIndex utf8 prep" false
    Right bs ->
      case scanStructuralIndex bs of
        Left err -> check ("scanStructuralIndex valid failed: " <> showError err) false
        Right idx -> do
          check "scanStructuralIndex exact offsets" (idx.offsets == [0, 4, 5, 7, 14, 19, 20, 24, 25, 26, 27])
          check "scanStructuralIndex stringQuotes" (idx.stringQuotes == 3)
          check "scanStructuralIndex maxOpenDepth" (idx.maxOpenDepth == 2)
  case stringToUtf8 "\"a\\\\\\\"b\"" of
    Left _ -> check "scanStructuralIndex esc utf8 prep" false
    Right bs ->
      case scanStructuralIndex bs of
        Right idx -> check "scanStructuralIndex escaped quotes ok" (idx.offsets == [] && idx.stringQuotes == 1 && idx.maxOpenDepth == 0)
        Left err -> check ("scanStructuralIndex escaped quotes failed: " <> showError err) false
  let
    checkStage1Err name bs expectedKind =
      case scanStructuralIndex bs of
        Left (JsonError e) -> check (name <> " [scanStructuralIndex]") (e.kind == expectedKind)
        Right _ -> check (name <> " [scanStructuralIndex should reject]") false
  checkStage1Err "backslash + unescaped LF" [0x22, 0x61, 0x5C, 0x0A, 0x22] (UnescapedControlChar 0x0A)
  checkStage1Err "invalid escape \\a" [0x22, 0x5C, 0x61, 0x22] InvalidEscape
  checkStage1Err "unmatched closing ]}}}" [0x5D, 0x7D, 0x7D, 0x7D] (UnexpectedByte 0x5D)
  checkStage1Err "unclosed [[[" [0x5B, 0x5B, 0x5B] UnexpectedEof
  checkStage1Err "mismatched {]" [0x7B, 0x5D] (UnexpectedByte 0x5D)
  checkStage1Err "mismatched [}" [0x5B, 0x7D] (UnexpectedByte 0x7D)
  checkStage1Err "colon in array [1:2]" [0x5B, 0x31, 0x3A, 0x32, 0x5D] (UnexpectedByte 0x3A)
  checkStage1Err "comma at root 1,2" [0x31, 0x2C, 0x32] (UnexpectedByte 0x2C)
  checkStage1Err "unterminated string" [0x22, 0x61] UnexpectedEof
  checkStage1Err "negative byte -1" [0x22, -1, 0x22] InvalidUtf8
  checkStage1Err "overlong 4-byte UTF-8" [0x22, 0xF0, 0x8F, 0xBF, 0xBF, 0x22] InvalidUtf8
  checkStage1Err "BOM outside string" [0xEF, 0xBB, 0xBF, 0x7B, 0x7D] (UnexpectedByte 0xEF)

  -- Malformed Tape rejection in tapeToJson
  let
    keySrc = [0x22, 0x61, 0x22]
    checkBadTape name src entries =
      case tapeToJson (Tape { source: src, entries }) of
        Left (JsonError e) -> check (name <> " [tapeToJson InvalidTape]") (e.kind == InvalidTape)
        Right _ -> check (name <> " [tapeToJson should reject]") false
  checkBadTape "empty tape" [] []
  checkBadTape "multiple roots" [] [TInt 1, TInt 2]
  checkBadTape "root + unclosed container" [] [TInt 1, TStartArray 0]
  checkBadTape "unclosed array" [] [TStartArray 0]
  checkBadTape "unclosed object" [] [TStartObject 0]
  checkBadTape "missing TKey before primitive" [] [TStartObject 2, TInt 1, TEndObject 0]
  checkBadTape "missing TKey before container" [] [TStartObject 3, TStartArray 2, TEndArray 1, TEndObject 0]
  checkBadTape "dangling TKey" keySrc [TStartObject 2, TKey 0 2 false, TEndObject 0]
  checkBadTape "duplicate consecutive TKey" keySrc [TStartObject 4, TKey 0 2 false, TKey 0 2 false, TInt 1, TEndObject 0]
  checkBadTape "mismatched object/array close" [] [TStartObject 1, TEndArray 0]
  checkBadTape "mismatched array/object close" [] [TStartArray 1, TEndObject 0]
  checkBadTape "unmatched TEndArray" [] [TEndArray 0]
  checkBadTape "unmatched TEndObject" [] [TEndObject 0]
  checkBadTape "top-level TKey" keySrc [TKey 0 2 false]
  checkBadTape "TKey inside array" keySrc [TStartArray 2, TKey 0 2 false, TEndArray 0]
  checkBadTape "OOB TString negative span" keySrc [TString (-1) 2 false]
  checkBadTape "OOB TString past end" keySrc [TString 0 99 false]
  checkBadTape "OOB TBigInt span" keySrc [TBigInt 0 99]

  -- O(1) skipTapeValue on TStartObject, TStartArray, empty containers, primitives, OOB indices
  case indexString "{\"skip\":{\"a\":[1,2,3],\"b\":true},\"keep\":42}" of
    Left err -> check ("tape index failed: " <> showError err) false
    Right tape@(Tape t) -> do
      -- Entry 0: TStartObject, Entry 1: TKey "skip", Entry 2: TStartObject (for {"a":...})
      let afterSkip = skipTapeValue t.entries 2
      let nextEntry = Array.index t.entries afterSkip
      let skippedOk = case nextEntry of
            Just (TKey _ _ _) -> true
            _ -> false
      check "tape O(1) skipTapeValue jumps over nested object" skippedOk
      let saxEvents = foldSax (\acc e -> Array.snoc acc e) [] tape
      check "SAX emits expected event count" (Array.length saxEvents == 15)
  case indexString "[[1,2,[3]],4,{},[],true,null]" of
    Left err -> check ("tape array index failed: " <> showError err) false
    Right (Tape t) -> do
      -- 0:TStartArray(outer), 1:TStartArray([1,2,[3]]), ..., 7:TEndArray, 8:TInt 4, 9:TStartObject, 10:TEndObject, 11:TStartArray, 12:TEndArray, 13:TBool true, 14:TNull, 15:TEndArray
      let afterNestedArr = skipTapeValue t.entries 1
      check "skipTapeValue jumps over nested TStartArray" (Array.index t.entries afterNestedArr == Just (TInt 4))
      let afterPrim = skipTapeValue t.entries afterNestedArr
      let primOk = case Array.index t.entries afterPrim of
            Just (TStartObject _) -> true
            _ -> false
      check "skipTapeValue advances past primitive TInt" primOk
      let afterEmptyObj = skipTapeValue t.entries afterPrim
      let emptyObjOk = case Array.index t.entries afterEmptyObj of
            Just (TStartArray _) -> true
            _ -> false
      check "skipTapeValue jumps over empty TStartObject" emptyObjOk
      let afterEmptyArr = skipTapeValue t.entries afterEmptyObj
      check "skipTapeValue jumps over empty TStartArray" (Array.index t.entries afterEmptyArr == Just (TBool true))
      let afterBool = skipTapeValue t.entries afterEmptyArr
      check "skipTapeValue advances past primitive TBool" (Array.index t.entries afterBool == Just TNull)
      check "skipTapeValue OOB negative returns idx" (skipTapeValue t.entries (-1) == (-1))
      check "skipTapeValue OOB past end returns idx" (skipTapeValue t.entries 999 == 999)

  -- 8. Exported lookupField & toNumber
  check "lookupField empty" (lookupField "a" [] == Nothing)
  check "lookupField missing" (lookupField "z" [Tuple "a" (JInt 1), Tuple "b" (JInt 2)] == Nothing)
  check "lookupField distinct" (lookupField "a" [Tuple "a" (JInt 1), Tuple "b" (JInt 2)] == Just (JInt 1))
  check "lookupField duplicate last-wins"
    (lookupField "a" [Tuple "a" (JInt 1), Tuple "b" (JInt 2), Tuple "a" (JInt 3)] == Just (JInt 3))
  check "toNumber JInt" (toNumber (JInt 42) == Just 42.0)
  check "toNumber JNumber" (toNumber (JNumber 3.5) == Just 3.5)
  check "toNumber JBigInt i64" (toNumber (JBigInt "9223372036854775807") == Just 9223372036854775808.0)
  check "toNumber JBigInt -2147483648" (toNumber (JBigInt "-2147483648") == Just (-2147483648.0))
  check "toNumber overflowing JBigInt 1e400 is Nothing" (toNumber (JBigInt "1e400") == Nothing)
  check "toNumber overflowing JBigInt 400-digit int is Nothing" (toNumber (JBigInt ("1" <> repeatStr 400 "0")) == Nothing)
  check "toNumber invalid JBigInt is Nothing" (toNumber (JBigInt "abc") == Nothing)
  check "toNumber JNull is Nothing" (toNumber JNull == Nothing)
  check "toNumber JString is Nothing" (toNumber (JString "1") == Nothing)
  check "toNumber JBool is Nothing" (toNumber (JBool true) == Nothing)

  -- 9. Pretty-printing exact layout & key sorting roundtrip
  let sample = JObject [Tuple "z" (JInt 1), Tuple "a" (JArray [JBool true, JNull, JObject [], JArray []])]
  let prettyOut = stringifyPretty 2 sample
  let expectedPretty = "{\n  \"z\": 1,\n  \"a\": [\n    true,\n    null,\n    {},\n    []\n  ]\n}"
  let sortedOut = stringifyWith (defaultFormatOptions { sortKeys = true }) sample
  check "sortKeys orders keys alphabetically" (sortedOut == "{\"a\":[true,null,{},[]],\"z\":1}")
  check "stringifyPretty 2 produces exact indented layout" (prettyOut == expectedPretty)
  check "stringifyPretty 0 matches compact stringify" (stringifyPretty 0 sample == stringify sample)
  check "stringifyPretty negative clamps to compact" (stringifyPretty (-2) sample == stringify sample)
  case parse prettyOut of
    Right v -> check "stringifyPretty roundtrips identically" (exactEq v sample)
    Left _ -> check "stringifyPretty roundtrip failed" false

  passed <- Ref.read passRef
  failed <- Ref.read failRef
  Console.log ("SELFTEST passed=" <> show passed <> " failed=" <> show failed)
  when (failed > 0) (Process.exit' 1)

isRightEither :: forall a b. Either a b -> Boolean
isRightEither (Right _) = true
isRightEither (Left _) = false

eitherToMaybe :: forall a b. Either a b -> Maybe b
eitherToMaybe (Right b) = Just b
eitherToMaybe (Left _) = Nothing
