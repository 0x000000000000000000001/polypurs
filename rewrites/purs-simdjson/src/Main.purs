module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Global (toEffect)
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Int.Bits (xor)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console as Console
import Effect.Ref as Ref
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)
import SimdJson
  ( ErrorKind(..)
  , ParseError(..)
  , Tape(..)
  , TapeView(..)
  , WalkStats
  , arrayIndex
  , arrayLength
  , formatFixed6
  , freezeTapeView
  , getBool
  , getFloat
  , getInt32
  , getInt64Pair
  , getString
  , hex32
  , isNegZero
  , isNull
  , mul32
  , newTapeParser
  , objectLength
  , objectLookup
  , parseInto
  , parseString
  , parseTape
  , scanStructural
  , showError
  , skipValue
  , stringToUtf8
  , swarHasSpecialStringByte
  , swarHasZeroByte
  , tagInt64
  , tagUint64
  , valueTag
  , walkTapeFullStrFnv
  , walkTapeStats
  , walkTapeViewStats
  )

extractCmdArgs :: Array String -> Array String
extractCmdArgs argv = go 1
  where
  len = Array.length argv
  isCmd s =
    s == "selftest"
      || s == "suite"
      || s == "check"
      || s == "stage1"
      || s == "bench"
      || s == "bench-parse"
      || s == "bench-fresh"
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
      let dir = fromMaybe "../purs-json/fixtures/JSONTestSuite/test_parsing" (Array.index args 1)
      in runJsonTestSuite dir
    Just "check" ->
      case Array.index args 1 of
        Just path -> cmdCheck path
        Nothing -> failWith "usage: check <file>"
    Just "stage1" ->
      case Array.index args 1 of
        Just path -> cmdStage1 path
        Nothing -> failWith "usage: stage1 <file>"
    Just "bench" ->
      case Array.index args 1 of
        Just path ->
          let iters = fromMaybe 50 (Array.index args 2 >>= Int.fromString)
          in cmdBench path iters true false
        Nothing -> failWith "usage: bench <file> [iters]"
    Just "bench-parse" ->
      case Array.index args 1 of
        Just path ->
          let iters = fromMaybe 50 (Array.index args 2 >>= Int.fromString)
          in cmdBench path iters false false
        Nothing -> failWith "usage: bench-parse <file> [iters]"
    Just "bench-fresh" ->
      case Array.index args 1 of
        Just path ->
          let iters = fromMaybe 50 (Array.index args 2 >>= Int.fromString)
          in cmdBench path iters true true
        Nothing -> failWith "usage: bench-fresh <file> [iters]"
    Just other ->
      failWith ("unknown command: " <> other)

failWith :: String -> Effect Unit
failWith msg = do
  Console.error ("ERROR: " <> msg)
  Process.exit' 1

-- | Pack buffer bytes into a dense unboxed `Array Int` once after reading from disk.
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

formatStatsLine :: String -> WalkStats -> String
formatStatsLine prefix st =
  prefix
    <> " obj=" <> show st.objects
    <> " arr=" <> show st.arrays
    <> " keys=" <> show st.keys
    <> " str=" <> show st.strings
    <> " kbytes=" <> show st.keyBytes
    <> " sbytes=" <> show st.strBytes
    <> " int=" <> show st.ints
    <> " uint=" <> show st.uints
    <> " flt=" <> show st.floats
    <> " true=" <> show st.boolsTrue
    <> " false=" <> show st.boolsFalse
    <> " null=" <> show st.nulls
    <> " ihash=" <> hex32 st.intXorHash
    <> " shash=" <> hex32 st.strHash
    <> " fsum=" <> formatFixed6 st.floatSum
    <> " falt=" <> formatFixed6 st.floatAlt

cmdCheck :: String -> Effect Unit
cmdCheck path = do
  bytes <- readFileBytes path
  case parseTape bytes of
    Left err -> failWith ("parseTape failed: " <> showError err)
    Right tape -> do
      let st = walkTapeStats tape
      let fnv = walkTapeFullStrFnv tape
      Console.log
        ( formatStatsLine "CHECK_OK" st
            <> " full_str_fnv=" <> hex32 fnv
            <> " fsum_exact=" <> show st.floatSum
            <> " falt_exact=" <> show st.floatAlt
            <> " bytes=" <> show (Array.length bytes)
        )

cmdStage1 :: String -> Effect Unit
cmdStage1 path = do
  bytes <- readFileBytes path
  case scanStructural bytes of
    Left err -> failWith ("stage1 failed: " <> showError err)
    Right idx ->
      Console.log
        ( "STAGE1_OK bytes=" <> show idx.byteLen
            <> " struct=" <> show (Array.length idx.offsets)
            <> " strings=" <> show idx.stringCount
            <> " maxDepth=" <> show idx.maxDepth
        )

-- | In-process timed benchmark matching C++ bench_simdjson.cpp apples-to-apples:
-- | - `fresh == false`: reuses a single `TapeParser` across iterations (just like `simdjson::dom::parser`)
-- | - `fresh == true`: allocates a fresh immutable `Tape` on every iteration
-- | - `walk == true`: parses + walks the flat tape to compute exact WalkStats (matching `bench`)
-- | - `walk == false`: parses only (matching `bench-parse`)
cmdBench :: String -> Int -> Boolean -> Boolean -> Effect Unit
cmdBench path iters walk fresh = do
  bytes <- readFileBytes path
  if fresh then do
    -- Warmup 1 iter
    case parseTape bytes of
      Left err -> failWith ("warmup parseTape failed: " <> showError err)
      Right warmTape -> do
        let warmSt = walkTapeStats warmTape
        t0 <- Process.uptime
        accRef <- Ref.new 0
        lastRef <- Ref.new warmSt
        let
          loop n
            | n <= 0 = pure unit
            | otherwise =
                case parseTape bytes of
                  Left err -> failWith ("bench-fresh failed: " <> showError err)
                  Right tape@(Tape td) -> do
                    if walk then do
                      let st = walkTapeStats tape
                      let step = st.objects + st.arrays + st.keys + st.strings + st.ints + st.uints + st.floats + st.boolsTrue + st.boolsFalse + st.nulls
                      void (Ref.modify (\a -> a + step) accRef)
                      void (Ref.write st lastRef)
                    else
                      void (Ref.modify (\a -> a + td.tapeLen) accRef)
                    loop (n - 1)
        loop iters
        t1 <- Process.uptime
        let ms = if t1 > t0 then (t1 - t0) * 1000.0 else 0.0
        let perIter = if iters > 0 then ms / Int.toNumber iters else 0.0
        acc <- Ref.read accRef
        lastSt <- Ref.read lastRef
        Console.log
          ( formatStatsLine "BENCH_FRESH_OK" lastSt
              <> " iters=" <> show iters
              <> " acc=" <> show acc
              <> " total_ms=" <> show ms
              <> " per_iter_ms=" <> show perIter
          )
  else do
    parser <- toEffect newTapeParser
    -- Warmup 1 iter (warms reusable tape buffers, matching C++ dom::parser)
    wRes <- toEffect (parseInto parser bytes)
    case wRes of
      Left err -> failWith ("warmup parseInto failed: " <> showError err)
      Right warmView -> do
        warmSt <- toEffect (walkTapeViewStats warmView)
        t0 <- Process.uptime
        accRef <- Ref.new 0
        lastRef <- Ref.new warmSt
        let
          loop n
            | n <= 0 = pure unit
            | otherwise = do
                res <- toEffect (parseInto parser bytes)
                case res of
                  Left err -> failWith ("bench parseInto failed: " <> showError err)
                  Right view@(TapeView tv) -> do
                    if walk then do
                      st <- toEffect (walkTapeViewStats view)
                      let step = st.objects + st.arrays + st.keys + st.strings + st.ints + st.uints + st.floats + st.boolsTrue + st.boolsFalse + st.nulls
                      void (Ref.modify (\a -> a + step) accRef)
                      void (Ref.write st lastRef)
                    else
                      void (Ref.modify (\a -> a + tv.tapeLen) accRef)
                    loop (n - 1)
        loop iters
        t1 <- Process.uptime
        let ms = if t1 > t0 then (t1 - t0) * 1000.0 else 0.0
        let perIter = if iters > 0 then ms / Int.toNumber iters else 0.0
        acc <- Ref.read accRef
        lastSt <- Ref.read lastRef
        if walk then
          Console.log
            ( formatStatsLine "BENCH_OK" lastSt
                <> " iters=" <> show iters
                <> " acc=" <> show acc
                <> " total_ms=" <> show ms
                <> " per_iter_ms=" <> show perIter
            )
        else
          Console.log
            ( "BENCH_PARSE_OK bytes=" <> show (Array.length bytes)
                <> " iters=" <> show iters
                <> " acc=" <> show acc
                <> " total_ms=" <> show ms
                <> " per_iter_ms=" <> show perIter
            )

fnvStep :: Int -> Int -> Int
fnvStep h v = mul32 (h `xor` v) 16777619

-- | Run all 318 JSONTestSuite parsing tests and compute the exact FNV-1a signature
-- | of accept/reject decisions (must match C++ simdjson 3.13.0 `sig=dfd0c3b2`).
runJsonTestSuite :: String -> Effect Unit
runJsonTestSuite dir = do
  filesRaw <- FS.readdir dir
  let files = Array.sort (Array.filter (\f -> CodeUnits.takeRight 5 f == ".json") filesRaw)
  parser <- toEffect newTapeParser
  yPass <- Ref.new 0
  yFail <- Ref.new 0
  nPass <- Ref.new 0
  nFail <- Ref.new 0
  iAcc <- Ref.new 0
  iRej <- Ref.new 0
  reuseMismatch <- Ref.new 0
  sigRef <- Ref.new (-2128831035)

  let
    len = Array.length files
    go idx
      | idx >= len = pure unit
      | otherwise =
          case Array.index files idx of
            Nothing -> pure unit
            Just name -> do
              bytes <- readFileBytes (dir <> "/" <> name)
              let rFresh = parseTape bytes
              rReuse <- toEffect (parseInto parser bytes)
              -- Verify reusable parser and fresh parser agree 100% on accept/reject & stats!
              case rFresh, rReuse of
                Right tf, Right vr -> do
                  sf <- pure (walkTapeStats tf)
                  sr <- toEffect (walkTapeViewStats vr)
                  when (sf.objects /= sr.objects || sf.arrays /= sr.arrays || sf.strings /= sr.strings || sf.ints /= sr.ints || sf.uints /= sr.uints || sf.floats /= sr.floats || sf.intXorHash /= sr.intXorHash || sf.strHash /= sr.strHash) do
                    Console.error ("REUSE STATS MISMATCH: " <> name)
                    void (Ref.modify (_ + 1) reuseMismatch)
                Left _, Left _ -> pure unit
                _, _ -> do
                  Console.error ("REUSE ACCEPT/REJECT MISMATCH: " <> name)
                  void (Ref.modify (_ + 1) reuseMismatch)

              let ok = case rFresh of
                    Right _ -> true
                    Left _ -> false
              void (Ref.modify (\h -> fnvStep h (if ok then 1 else 0)) sigRef)
              let prefix = CodeUnits.take 2 name
              if prefix == "y_" then
                if ok then void (Ref.modify (_ + 1) yPass)
                else do
                  Console.error ("FAIL y_ rejected: " <> name <> " -> " <> case rFresh of
                    Left e -> showError e
                    Right _ -> "")
                  void (Ref.modify (_ + 1) yFail)
              else if prefix == "n_" then
                if not ok then void (Ref.modify (_ + 1) nPass)
                else do
                  Console.error ("FAIL n_ accepted: " <> name)
                  void (Ref.modify (_ + 1) nFail)
              else
                if ok then void (Ref.modify (_ + 1) iAcc)
                else void (Ref.modify (_ + 1) iRej)
              go (idx + 1)

  go 0
  yp <- Ref.read yPass
  yf <- Ref.read yFail
  np <- Ref.read nPass
  nf <- Ref.read nFail
  ia <- Ref.read iAcc
  ir <- Ref.read iRej
  rm <- Ref.read reuseMismatch
  sig <- Ref.read sigRef
  Console.log
    ( "SIMDJSON_SUITE total=" <> show (Array.length files)
        <> " y_pass=" <> show yp <> "/" <> show (yp + yf)
        <> " n_pass=" <> show np <> "/" <> show (np + nf)
        <> " i_acc=" <> show ia
        <> " i_rej=" <> show ir
        <> " sig=" <> hex32 sig
        <> " reuse_mismatch=" <> show rm
    )
  when (yf > 0 || nf > 0 || rm > 0) do
    Process.exit' 1

-- | Comprehensive self-contained unit test suite covering:
-- | - Flat tape structure, O(1) subtree skip, objectLookup, arrayIndex, freezeTapeView
-- | - SWAR bitmask helpers & Stage-1 structural indexer
-- | - RFC 8259 strict validation (BOM, escapes, surrogate pairs, UTF-8, numbers, depth)
-- | - Exact 64-bit signed/unsigned ints & IEEE-754 float edge cases (-0.0, subnormals, ties)
-- | - Reusable TapeParser buffer growth & multi-document isolation
runSelfTest :: Effect Unit
runSelfTest = do
  passRef <- Ref.new 0
  failRef <- Ref.new 0
  let
    check :: String -> Boolean -> Effect Unit
    check name cond =
      if cond then void (Ref.modify (_ + 1) passRef)
      else do
        Console.error ("FAIL: " <> name)
        void (Ref.modify (_ + 1) failRef)

    checkOk :: String -> String -> Effect Unit
    checkOk name s = case parseString s of
      Right _ -> void (Ref.modify (_ + 1) passRef)
      Left e -> do
        Console.error ("FAIL expected Ok [" <> name <> "]: " <> showError e)
        void (Ref.modify (_ + 1) failRef)

    checkErr :: String -> String -> Effect Unit
    checkErr name s = case parseString s of
      Left _ -> void (Ref.modify (_ + 1) passRef)
      Right _ -> do
        Console.error ("FAIL expected Err [" <> name <> "], got Ok")
        void (Ref.modify (_ + 1) failRef)

    checkBytesErr :: String -> Array Int -> Effect Unit
    checkBytesErr name bs = case parseTape bs of
      Left _ -> void (Ref.modify (_ + 1) passRef)
      Right _ -> do
        Console.error ("FAIL expected Err [" <> name <> "], got Ok")
        void (Ref.modify (_ + 1) failRef)

  -- 1. SWAR primitives
  check "swarHasZeroByte(0x01020304)==0" (swarHasZeroByte 0x01020304 == 0)
  check "swarHasZeroByte(0x01020004)/=0" (swarHasZeroByte 0x01020004 /= 0)
  check "swarHasSpecial('abcd')==0" (swarHasSpecialStringByte 0x64636261 == 0)
  check "swarHasSpecial('ab\"d')/=0" (swarHasSpecialStringByte 0x64226261 /= 0)
  check "swarHasSpecial('ab\\\\d')/=0" (swarHasSpecialStringByte 0x645C6261 /= 0)
  check "swarHasSpecial('ab\\nd')/=0" (swarHasSpecialStringByte 0x640A6261 /= 0)
  check "swarHasSpecial(nonAscii)/=0" (swarHasSpecialStringByte (-2000000000) /= 0)

  -- 2. Primitives & literals
  checkOk "null" "null"
  checkOk "true" "true"
  checkOk "false" "false"
  checkOk "empty obj" "{}"
  checkOk "empty arr" "[]"
  checkOk "empty str" "\"\""
  checkOk "zero" "0"
  checkOk "neg zero int" "-0"
  checkOk "neg zero float" "-0.0"
  checkErr "empty input" ""
  checkErr "ws only" "   \n\t\r  "
  checkErr "trailing garbage" "123 456"
  checkErr "leading zero" "01"
  checkErr "neg leading zero" "-01"
  checkErr "plus sign" "+1"
  checkErr "trailing dot" "1."
  checkErr "leading dot" ".5"
  checkErr "empty exp" "1e"
  checkErr "empty exp sign" "1e+"
  checkErr "trailing comma arr" "[1,2,]"
  checkErr "trailing comma obj" "{\"a\":1,}"
  checkErr "single quotes" "'hello'"
  checkErr "unclosed arr" "[1,2"
  checkErr "unclosed obj" "{\"a\":1"
  checkErr "mismatched bracket" "[1}"
  checkErr "bad escape" "\"\\x\""
  checkErr "lone high surrogate" "\"\\uD800\""
  checkErr "lone low surrogate" "\"\\uDC00\""
  checkErr "inverted surrogate" "\"\\uDC00\\uD800\""
  checkErr "high surrogate + ascii" "\"\\uD800a\""
  checkErr "float overflow" "1e309"
  checkErr "int64 underflow" "-9223372036854775809"
  checkErr "uint64 overflow" "18446744073709551616"
  checkBytesErr "unescaped ctrl 0x01" [ 0x22, 0x01, 0x22 ]
  checkBytesErr "invalid utf8 0xFF" [ 0x22, 0xFF, 0x22 ]
  checkBytesErr "overlong 2-byte utf8" [ 0x22, 0xC0, 0xAF, 0x22 ]
  checkBytesErr "utf8 surrogate ED A0 80" [ 0x22, 0xED, 0xA0, 0x80, 0x22 ]
  checkBytesErr "utf8 above 10FFFF" [ 0x22, 0xF4, 0x90, 0x80, 0x80, 0x22 ]
  checkBytesErr "truncated 3-byte utf8" [ 0x22, 0xE2, 0x82, 0x22 ]

  -- 3. UTF-8 BOM acceptance (matches simdjson)
  case parseTape [ 0xEF, 0xBB, 0xBF, 0x7B, 0x7D ] of
    Right t -> check "BOM empty object stats" ((walkTapeStats t).objects == 1)
    Left e -> check ("BOM empty object: " <> showError e) false

  -- 4. Exact 64-bit integer boundaries & -0 vs -0.0
  case parseString "[-0, -0.0, 2147483647, -2147483648, 9223372036854775807, -9223372036854775808, 9223372036854775808, 18446744073709551615]" of
    Left e -> check ("int64 boundaries parse: " <> showError e) false
    Right tape -> do
      let st = walkTapeStats tape
      check "int64 boundaries arrayLength==8" (arrayLength tape 0 == 8)
      check "int64 boundaries ints==5" (st.ints == 5)
      check "int64 boundaries uints==2" (st.uints == 2)
      check "int64 boundaries floats==1" (st.floats == 1)
      check "idx0 (-0) is tagInt32 0" ((arrayIndex tape 0 0 >>= getInt32 tape) == Just 0)
      check "idx1 (-0.0) is negZero" (case arrayIndex tape 0 1 >>= getFloat tape of
        Just f -> isNegZero f
        Nothing -> false)
      check "idx2 i32_max" ((arrayIndex tape 0 2 >>= getInt32 tape) == Just 2147483647)
      check "idx3 i32_min pair" ((arrayIndex tape 0 3 >>= getInt64Pair tape) == Just (Tuple (-2147483648) (-1)))
      check "idx4 i64_max pair" ((arrayIndex tape 0 4 >>= getInt64Pair tape) == Just (Tuple (-1) 2147483647))
      check "idx5 i64_min pair" ((arrayIndex tape 0 5 >>= getInt64Pair tape) == Just (Tuple 0 (-2147483648)))
      check "idx6 2^63 tagUint64" (case arrayIndex tape 0 6 of
        Just idx -> valueTag tape idx == tagUint64 && getInt64Pair tape idx == Just (Tuple 0 (-2147483648))
        Nothing -> false)
      check "idx7 u64_max pair" ((arrayIndex tape 0 7 >>= getInt64Pair tape) == Just (Tuple (-1) (-1)))

  -- 5. Exact IEEE-754 floats (Clinger, double-double 16-18 digits, subnormals, underflow)
  case parseString "[0.1, 0.2, 0.30000000000000004, -114.07188300000003, 49.000000000000114, 1.7976931348623157e308, 5e-324, 1e-400, -1e-400]" of
    Left e -> check ("float edges parse: " <> showError e) false
    Right tape -> do
      check "float 0.1+0.2==0.30000000000000004"
        ( case arrayIndex tape 0 0 >>= getFloat tape, arrayIndex tape 0 1 >>= getFloat tape, arrayIndex tape 0 2 >>= getFloat tape of
            Just a, Just b, Just c -> a + b == c
            _, _, _ -> false
        )
      check "canada float -114.07188300000003"
        ((arrayIndex tape 0 3 >>= getFloat tape) == Just (-114.07188300000003))
      check "canada float 49.000000000000114"
        ((arrayIndex tape 0 4 >>= getFloat tape) == Just 49.000000000000114)
      check "DBL_MAX"
        ((arrayIndex tape 0 5 >>= getFloat tape) == Just 1.7976931348623157e308)
      check "min subnormal 5e-324"
        ((arrayIndex tape 0 6 >>= getFloat tape) == Just 5.0e-324)
      check "underflow +0.0"
        ( case arrayIndex tape 0 7 >>= getFloat tape of
            Just v -> v == 0.0 && not (isNegZero v)
            Nothing -> false
        )
      check "underflow -0.0"
        ( case arrayIndex tape 0 8 >>= getFloat tape of
            Just v -> isNegZero v
            Nothing -> false
        )

  -- 6. Escapes, surrogate pairs, raw UTF-8 zero-copy, and DOM Query API
  let sampleDoc = "{\"user\":{\"id\":505874924095815681,\"name\":\"日本語\",\"emoji\":\"\\uD83D\\uDE00\\uD834\\uDD1E\",\"esc\":\"a\\nb\\tc\\\"\\\\\\/\"},\"nums\":[10,20.5,true,false,null],\"skip\":{\"deep\":[1,[2,[3]]]},\"tail\":\"ok\"}"
  case parseString sampleDoc of
    Left e -> check ("query sample parse: " <> showError e) false
    Right tape -> do
      check "root objectLength==4" (objectLength tape 0 == 4)
      case objectLookup tape 0 "user" of
        Nothing -> check "lookup user" false
        Just uIdx -> do
          check "user objectLength==4" (objectLength tape uIdx == 4)
          check "user.name raw UTF-8 zero-copy"
            ((objectLookup tape uIdx "name" >>= \i -> case getString tape i of
              Right s -> Just s
              Left _ -> Nothing) == Just "日本語")
          check "user.emoji surrogate pairs"
            ((objectLookup tape uIdx "emoji" >>= \i -> case getString tape i of
              Right s -> Just s
              Left _ -> Nothing) == Just "😀𝄞")
          check "user.esc decoded"
            ((objectLookup tape uIdx "esc" >>= \i -> case getString tape i of
              Right s -> Just s
              Left _ -> Nothing) == Just "a\nb\tc\"\\/")
          check "user.id 64-bit tagInt64"
            (case objectLookup tape uIdx "id" of
              Just idIdx -> valueTag tape idIdx == tagInt64
              Nothing -> false)
      case objectLookup tape 0 "nums" of
        Nothing -> check "lookup nums" false
        Just nIdx -> do
          check "nums arrayLength==5" (arrayLength tape nIdx == 5)
          check "nums[0]==10" ((arrayIndex tape nIdx 0 >>= getInt32 tape) == Just 10)
          check "nums[1]==20.5" ((arrayIndex tape nIdx 1 >>= getFloat tape) == Just 20.5)
          check "nums[2]==true" ((arrayIndex tape nIdx 2 >>= getBool tape) == Just true)
          check "nums[3]==false" ((arrayIndex tape nIdx 3 >>= getBool tape) == Just false)
          check "nums[4]==null" (case arrayIndex tape nIdx 4 of
            Just ni -> isNull tape ni
            Nothing -> false)
      check "lookup tail after nested skip"
        ((objectLookup tape 0 "tail" >>= \i -> case getString tape i of
          Right s -> Just s
          Left _ -> Nothing) == Just "ok")
      check "skipValue(root)==tapeLen"
        (let Tape td = tape in skipValue tape 0 == td.tapeLen)

  -- 7. Stage-1 structural indexer test
  case stringToUtf8 sampleDoc of
    Left _ -> check "sampleDoc utf8" false
    Right bs -> case scanStructural bs of
      Left e -> check ("stage1 sampleDoc: " <> showError e) false
      Right idx -> do
        check "stage1 maxDepth==5" (idx.maxDepth == 5)
        check "stage1 offsets non-empty" (Array.length idx.offsets > 20)
        check "stage1 stringCount==13" (idx.stringCount == 13)

  -- 8. Reusable TapeParser across different sized documents + freezeTapeView
  parser <- toEffect newTapeParser
  let d1 = "{\"a\":[1,2,3],\"b\":\"hello\\nworld\"}"
  let d2 = "[1.5, 2.5, 3.5, 4.5, 5.5]"
  let d3 = sampleDoc
  case stringToUtf8 d1, stringToUtf8 d2, stringToUtf8 d3 of
    Right b1, Right b2, Right b3 -> do
      r1 <- toEffect (parseInto parser b1)
      r2 <- toEffect (parseInto parser b2)
      r3 <- toEffect (parseInto parser b3)
      case r1, r2, r3 of
        Right _, Right _, Right v3 -> do
          t3 <- toEffect (freezeTapeView v3)
          let stFreeze = walkTapeStats t3
          case parseTape b3 of
            Right tDirect ->
              let stDirect = walkTapeStats tDirect
              in check "reusable parser + freezeTapeView == parseTape"
                   ( stFreeze.objects == stDirect.objects
                       && stFreeze.arrays == stDirect.arrays
                       && stFreeze.keys == stDirect.keys
                       && stFreeze.strings == stDirect.strings
                       && stFreeze.keyBytes == stDirect.keyBytes
                       && stFreeze.strBytes == stDirect.strBytes
                       && stFreeze.intXorHash == stDirect.intXorHash
                       && stFreeze.strHash == stDirect.strHash
                       && stFreeze.floatSum == stDirect.floatSum
                   )
            Left _ -> check "direct b3" false
        _, _, _ -> check "reusable 3 docs" false
    _, _, _ -> check "utf8 encode 3 docs" false

  -- 9. Depth limit (1024 accepted, 1025 rejected)
  let
    makeNested n = ST.run do
      arr <- STArray.new
      ST.for 0 n \_ -> void (STArray.push 0x5B arr)
      _ <- STArray.push 0x30 arr
      ST.for 0 n \_ -> void (STArray.push 0x5D arr)
      STArray.unsafeFreeze arr
  case parseTape (makeNested 1024) of
    Right t -> check "depth 1024 accepted" ((walkTapeStats t).arrays == 1024)
    Left e -> check ("depth 1024 failed: " <> showError e) false
  case parseTape (makeNested 1025) of
    Left (ParseError e) -> check "depth 1025 MaxDepthExceeded" (e.kind == MaxDepthExceeded)
    Right _ -> check "depth 1025 should fail" false

  ps <- Ref.read passRef
  fl <- Ref.read failRef
  Console.log ("SELFTEST passed=" <> show ps <> "/" <> show (ps + fl))
  when (fl > 0) do
    Process.exit' 1
