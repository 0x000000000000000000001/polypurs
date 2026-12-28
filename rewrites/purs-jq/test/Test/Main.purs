module Test.Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String.CodePoints as CP
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Jq as Jq
import Jq.Json (JValue(..), stringifyJson)
import Jq.VM (runProgramWithLimit)
import Test.Cases (Expect(..), TestCase, casesPart1)
import Test.Cases2 (casesPart2)
import Test.Cases3 (casesPart3)
import Test.Fuzzer (FuzzCase, fuzzCases)

allCases :: Array TestCase
allCases = casesPart1 <> casesPart2 <> casesPart3

allFuzzCases :: Array FuzzCase
allFuzzCases = fuzzCases

type RunAcc =
  { i :: Int
  , passed :: Int
  , failed :: Int
  , h1 :: Int
  , h2 :: Int
  , failures :: List String
  }

-- | Overflow-safe 32-bit modular string hashes (16777213 * 31 < 2^30, 33554393 * 37 < 2^31).
mixHashes :: Int -> Int -> String -> { h1 :: Int, h2 :: Int }
mixHashes init1 init2 s =
  let
    cps = CP.toCodePointArray s
    len = Array.length cps
  in
    tailRec (go cps len) { i: 0, h1: init1, h2: init2 }
  where
  go cps len st
    | st.i >= len = Done { h1: st.h1, h2: st.h2 }
    | otherwise = case Array.index cps st.i of
        Nothing -> Done { h1: st.h1, h2: st.h2 }
        Just cp ->
          let
            c = fromEnum cp
            n1 = mod (st.h1 * 31 + c + 1) 16777213
            n2 = mod (st.h2 * 37 + c + 7) 33554393
          in
            Loop { i: st.i + 1, h1: n1, h2: n2 }

runAll :: Array TestCase -> RunAcc
runAll cases = tailRec go { i: 0, passed: 0, failed: 0, h1: 5381, h2: 21661361, failures: Nil }
  where
  len = Array.length cases
  go st
    | st.i >= len = Done st
    | otherwise = case Array.index cases st.i of
        Nothing -> Done st
        Just tc ->
          let
            res = Jq.run tc.query tc.input
            digestTag = case res of
              Right outs -> tc.name <> ":OK:" <> Array.intercalate "\n" outs
              Left _ -> tc.name <> ":ERR"
            hs = mixHashes st.h1 st.h2 digestTag
          in
            case tc.expect, res of
              ExpectOutputs exp, Right actual ->
                if exp == actual then
                  Loop (st { i = st.i + 1, passed = st.passed + 1, h1 = hs.h1, h2 = hs.h2 })
                else
                  let
                    msg = "FAIL [" <> tc.name <> "] query=" <> tc.query
                      <> " expected=" <> show exp <> " actual=" <> show actual
                  in
                    Loop (st { i = st.i + 1, failed = st.failed + 1, h1 = hs.h1, h2 = hs.h2, failures = Cons msg st.failures })
              ExpectOutputs exp, Left err ->
                let
                  msg = "FAIL [" <> tc.name <> "] query=" <> tc.query
                    <> " expected=" <> show exp <> " got error=" <> err
                in
                  Loop (st { i = st.i + 1, failed = st.failed + 1, h1 = hs.h1, h2 = hs.h2, failures = Cons msg st.failures })
              ExpectError, Left _ ->
                Loop (st { i = st.i + 1, passed = st.passed + 1, h1 = hs.h1, h2 = hs.h2 })
              ExpectError, Right actual ->
                let
                  msg = "FAIL [" <> tc.name <> "] query=" <> tc.query
                    <> " expected error, got=" <> show actual
                in
                  Loop (st { i = st.i + 1, failed = st.failed + 1, h1 = hs.h1, h2 = hs.h2, failures = Cons msg st.failures })

type ExtraCheck =
  { name :: String
  , ok :: Boolean
  , tag :: String
  , detail :: String
  }

repeatStr :: String -> Int -> String
repeatStr s n = tailRec go { rem: n, acc: "" }
  where
  go st
    | st.rem <= 0 = Done st.acc
    | otherwise = Loop { rem: st.rem - 1, acc: st.acc <> s }

runExtraChecks :: Array ExtraCheck
runExtraChecks =
  let
    -- 1. Jq.runStream multi-doc stream tests (kills M2)
    stream1 = Jq.runStream ". + 1" "1 2 3"
    cStream1 =
      { name: "api_runStream_nums"
      , ok: stream1 == Right [ "2", "3", "4" ]
      , tag: "api_runStream_nums:" <> show stream1
      , detail: "expected Right [\"2\",\"3\",\"4\"], got " <> show stream1
      }
    stream2 = Jq.runStream ".a" "{\"a\":1}\n{\"a\":2}\n{\"a\":3}\n"
    cStream2 =
      { name: "api_runStream_objs"
      , ok: stream2 == Right [ "1", "2", "3" ]
      , tag: "api_runStream_objs:" <> show stream2
      , detail: "expected Right [\"1\",\"2\",\"3\"], got " <> show stream2
      }
    stream3 = Jq.runStream ".[]" "[1,2] [3]"
    cStream3 =
      { name: "api_runStream_multi_out"
      , ok: stream3 == Right [ "1", "2", "3" ]
      , tag: "api_runStream_multi_out:" <> show stream3
      , detail: "expected Right [\"1\",\"2\",\"3\"], got " <> show stream3
      }
    streamErrParse = Jq.runStream "." "1 {bad}"
    cStreamErrParse =
      { name: "api_runStream_parse_err"
      , ok: case streamErrParse of
          Left _ -> true
          Right _ -> false
      , tag: "api_runStream_parse_err:" <> case streamErrParse of
          Left _ -> "ERR"
          Right _ -> "OK"
      , detail: "expected Left parse error, got " <> show streamErrParse
      }
    streamErrRt = Jq.runStream "1 / ." "1 0 2"
    cStreamErrRt =
      { name: "api_runStream_runtime_err"
      , ok: case streamErrRt of
          Left _ -> true
          Right _ -> false
      , tag: "api_runStream_runtime_err:" <> case streamErrRt of
          Left _ -> "ERR"
          Right _ -> "OK"
      , detail: "expected Left runtime error, got " <> show streamErrRt
      }

    -- 2. Jq.evalValue direct ADT API tests
    ev1 = Jq.evalValue ".a + 1" (JObj [ Tuple "a" (JNum 41.0) ])
    cEv1 =
      { name: "api_evalValue_obj"
      , ok: ev1 == Right [ JNum 42.0 ]
      , tag: "api_evalValue_obj:" <> case ev1 of
          Right vs -> Array.intercalate "," (map stringifyJson vs)
          Left _ -> "ERR"
      , detail: "expected Right [42]"
      }
    ev2 = Jq.evalValue "1, 2" JNull
    cEv2 =
      { name: "api_evalValue_multi"
      , ok: ev2 == Right [ JNum 1.0, JNum 2.0 ]
      , tag: "api_evalValue_multi:" <> case ev2 of
          Right vs -> Array.intercalate "," (map stringifyJson vs)
          Left _ -> "ERR"
      , detail: "expected Right [1,2]"
      }
    evErr = Jq.evalValue "error(\"boom\")" JNull
    cEvErr =
      { name: "api_evalValue_err"
      , ok: case evErr of
          Left _ -> true
          Right _ -> false
      , tag: "api_evalValue_err:" <> case evErr of
          Left _ -> "ERR"
          Right _ -> "OK"
      , detail: "expected Left error"
      }

    -- 3. VM step-limit termination tests (kills M8)
    limLoopRes = case Jq.compile "def loop: loop; loop" of
      Left e -> Left e
      Right prog -> runProgramWithLimit 200 prog JNull
    cStepLimLoop =
      { name: "vm_step_limit_inf_rec"
      , ok: limLoopRes == Left "VM execution step limit exceeded"
      , tag: "vm_step_limit_inf_rec:" <> case limLoopRes of
          Left e -> e
          Right _ -> "OK"
      , detail: "expected step limit error"
      }
    limRepeatRes = case Jq.compile "repeat(1)" of
      Left e -> Left e
      Right prog -> runProgramWithLimit 200 prog JNull
    cStepLimRepeat =
      { name: "vm_step_limit_repeat"
      , ok: limRepeatRes == Left "VM execution step limit exceeded"
      , tag: "vm_step_limit_repeat:" <> case limRepeatRes of
          Left e -> e
          Right _ -> "OK"
      , detail: "expected step limit error on repeat(1)"
      }
    limOkRes = case Jq.compile "1 + 2" of
      Left e -> Left e
      Right prog -> runProgramWithLimit 200 prog JNull
    cStepLimOk =
      { name: "vm_step_limit_ok"
      , ok: limOkRes == Right [ JNum 3.0 ]
      , tag: "vm_step_limit_ok:" <> case limOkRes of
          Right vs -> Array.intercalate "," (map stringifyJson vs)
          Left _ -> "ERR"
      , detail: "expected Right [3]"
      }

    -- 4. Deep JSON (200 levels) stack safety test across all 6 backends
    deepArr200 = repeatStr "[" 200 <> "42" <> repeatStr "]" 200
    deepRes = Jq.run "[.. | numbers]" deepArr200
    cDeep200 =
      { name: "deep_json_200_levels"
      , ok: deepRes == Right [ "[42]" ]
      , tag: "deep_json_200_levels:" <> show deepRes
      , detail: "expected Right [\"[42]\"], got " <> show deepRes
      }

    -- 5. Exact base64 length validation check (kills M6 fast-fail mutant)
    b64LenRes = Jq.run "@base64d" "\"a\""
    cB64Len =
      { name: "api_base64d_len_msg"
      , ok: b64LenRes == Left "Invalid base64 length"
      , tag: "api_base64d_len_msg:" <> show b64LenRes
      , detail: "expected Left \"Invalid base64 length\", got " <> show b64LenRes
      }
  in
    [ cStream1, cStream2, cStream3, cStreamErrParse, cStreamErrRt
    , cEv1, cEv2, cEvErr
    , cStepLimLoop, cStepLimRepeat, cStepLimOk
    , cDeep200, cB64Len
    ]

foldExtra :: RunAcc -> Array ExtraCheck -> RunAcc
foldExtra acc0 checks = tailRec go { i: 0, acc: acc0 }
  where
  len = Array.length checks
  go st
    | st.i >= len = Done st.acc
    | otherwise = case Array.index checks st.i of
        Nothing -> Done st.acc
        Just chk ->
          let
            hs = mixHashes st.acc.h1 st.acc.h2 chk.tag
            acc' =
              if chk.ok then
                st.acc { passed = st.acc.passed + 1, h1 = hs.h1, h2 = hs.h2 }
              else
                let
                  msg = "FAIL [" <> chk.name <> "] " <> chk.detail
                in
                  st.acc { failed = st.acc.failed + 1, h1 = hs.h1, h2 = hs.h2, failures = Cons msg st.acc.failures }
          in
            Loop { i: st.i + 1, acc: acc' }

type FuzzAcc =
  { i :: Int
  , okCount :: Int
  , errCount :: Int
  , h1 :: Int
  , h2 :: Int
  }

runFuzzAll :: Array FuzzCase -> FuzzAcc
runFuzzAll cases = tailRec go { i: 0, okCount: 0, errCount: 0, h1: 7919, h2: 104729 }
  where
  len = Array.length cases
  go st
    | st.i >= len = Done st
    | otherwise = case Array.index cases st.i of
        Nothing -> Done st
        Just fc ->
          let
            res = Jq.run fc.query fc.input
            digestTag = case res of
              Right outs -> fc.name <> ":OK:" <> Array.intercalate "\n" outs
              Left _ -> fc.name <> ":ERR"
            hs = mixHashes st.h1 st.h2 digestTag
          in
            case res of
              Right _ -> Loop { i: st.i + 1, okCount: st.okCount + 1, errCount: st.errCount, h1: hs.h1, h2: hs.h2 }
              Left _ -> Loop { i: st.i + 1, okCount: st.okCount, errCount: st.errCount + 1, h1: hs.h1, h2: hs.h2 }

main :: Effect Unit
main = do
  let res1 = runAll allCases
  let extras = runExtraChecks
  let res = foldExtra res1 extras
  let total = Array.length allCases + Array.length extras
  let failArr = Array.fromFoldable (List.reverse res.failures)
  _ <- logAll failArr
  let fuzzRes = runFuzzAll allFuzzCases
  log ("PURS_JQ_TEST_SUMMARY passed=" <> show res.passed <> " failed=" <> show res.failed <> " total=" <> show total <> " digest=" <> show res.h1 <> ":" <> show res.h2)
  log ("PURS_JQ_FUZZ_SUMMARY count=" <> show (Array.length allFuzzCases) <> " ok=" <> show fuzzRes.okCount <> " err=" <> show fuzzRes.errCount <> " digest=" <> show fuzzRes.h1 <> ":" <> show fuzzRes.h2)
  when (res.failed > 0) do
    log "PURS_JQ_TEST_STATUS=FAIL"
  when (res.failed == 0) do
    log "PURS_JQ_TEST_STATUS=PASS"

logAll :: Array String -> Effect Unit
logAll arr = go 0
  where
  len = Array.length arr
  go i
    | i >= len = pure unit
    | otherwise = case Array.index arr i of
        Nothing -> pure unit
        Just s -> do
          log s
          go (i + 1)
