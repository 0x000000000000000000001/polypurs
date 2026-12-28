module Main where

import Prelude

import Ajv (CompiledBatch, DocBatch, JValue(..), compile, compileBatch, compileJson, parseJson, parseJsonBytes, toDocBatch, toJDoc, validate, validateBatchBits, validateDoc, validateErrors)
import Ajv.Json (lookupKey)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Int.Bits ((.&.), (.^.), zshr)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = extractCliArgs argv
  case Array.index args 0 of
    Just "selftest" -> runSelfTest
    Just "batch" ->
      case Array.index args 1 of
        Just path -> runBatch path
        Nothing -> fail "Usage: purs-ajv batch <cases.json>"
    Just "bench" ->
      case Array.index args 1, Array.index args 2 of
        Just path, Just itersStr ->
          case Int.fromString itersStr of
            Just iters | iters > 0 -> runBench path iters
            _ -> fail ("Invalid iters: " <> itersStr)
        _, _ -> fail "Usage: purs-ajv bench <workload.json> <iters>"
    Just "validate" ->
      case Array.index args 1, Array.index args 2 of
        Just schemaPath, Just dataPath -> runValidateFiles schemaPath dataPath
        _, _ -> fail "Usage: purs-ajv validate <schema.json> <data.json>"
    Just other -> fail ("Unknown command: " <> other)
    Nothing -> runSelfTest

extractCliArgs :: Array String -> Array String
extractCliArgs argv =
  case Array.index argv 1 of
    Just a1 | isSubcommand a1 -> Array.drop 1 argv
    _ -> Array.drop 2 argv

isSubcommand :: String -> Boolean
isSubcommand = case _ of
  "selftest" -> true
  "batch" -> true
  "bench" -> true
  "validate" -> true
  _ -> false

fail :: String -> Effect Unit
fail msg = do
  log ("ERROR: " <> msg)
  Process.exit' 1

readJsonFile :: String -> Effect (Either String JValue)
readJsonFile path = do
  buf <- FS.readFile path
  bytes <- Buffer.toArray buf
  pure (parseJsonBytes bytes)

-- ============================================================================
-- Single-file validate with structured error output
-- ============================================================================

runValidateFiles :: String -> String -> Effect Unit
runValidateFiles schemaPath dataPath = do
  eSch <- readJsonFile schemaPath
  case eSch of
    Left err -> fail ("Schema read/parse failed: " <> err)
    Right schJson ->
      case compileJson schJson of
        Left err -> fail ("Schema compile failed: " <> err)
        Right compiled -> do
          eData <- readJsonFile dataPath
          case eData of
            Left err -> fail ("Data read/parse failed: " <> err)
            Right dataJson ->
              case validateErrors compiled dataJson of
                Right unit -> log "VALID"
                Left errs -> do
                  log ("INVALID errors=" <> show (Array.length errs))
                  printErrors errs 0

printErrors :: Array { instancePath :: String, keyword :: String, message :: String } -> Int -> Effect Unit
printErrors errs i =
  if i >= Array.length errs then pure unit
  else do
    let e = unsafePartial (Array.unsafeIndex errs i)
    log ("  [" <> e.keyword <> "] " <> (if e.instancePath == "" then "/" else e.instancePath) <> ": " <> e.message)
    printErrors errs (i + 1)

-- ============================================================================
-- Differential batch runner: [{ "id": "...", "schema": ..., "data": ... }]
-- Outputs compact JSON array of booleans matching exact case order.
-- ============================================================================

runBatch :: String -> Effect Unit
runBatch path = do
  eJson <- readJsonFile path
  case eJson of
    Left err -> fail ("Batch parse failed: " <> err)
    Right (JArray cases) -> do
      let n = Array.length cases
      let
        res = ST.run do
          out <- STArray.new
          errRef <- STRef.new (Nothing :: Maybe String)
          ST.for 0 n \i -> do
            curErr <- STRef.read errRef
            case curErr of
              Just _ -> pure unit
              Nothing ->
                case unsafePartial (Array.unsafeIndex cases i) of
                  JObject ks vs _ ->
                    case lookupKey "schema" ks vs, lookupKey "data" ks vs of
                      Just schJ, Just datJ ->
                        case compileJson schJ of
                          Left ce -> void (STRef.write (Just ("Case " <> show i <> " compile error: " <> ce)) errRef)
                          Right compiled -> do
                            let ok = validate compiled datJ
                            -- Also verify flat-tape validateDoc and validateErrors agree on every case!
                            let docOk = validateDoc compiled (toJDoc datJ)
                            let errOk = case validateErrors compiled datJ of
                                  Right _ -> true
                                  Left errs -> Array.length errs == 0
                            if ok /= docOk then
                              void (STRef.write (Just ("Case " <> show i <> " validate/validateDoc mismatch: " <> show ok <> " vs " <> show docOk)) errRef)
                            else if ok /= errOk then
                              void (STRef.write (Just ("Case " <> show i <> " validate/validateErrors mismatch")) errRef)
                            else
                              void (STArray.push (if ok then "true" else "false") out)
                      _, _ -> void (STRef.write (Just ("Case " <> show i <> " missing schema/data")) errRef)
                  _ -> void (STRef.write (Just ("Case " <> show i <> " not an object")) errRef)
          mErr <- STRef.read errRef
          case mErr of
            Just e -> pure (Left e)
            Nothing -> map Right (STArray.unsafeFreeze out)
      case res of
        Left e -> fail e
        Right boolStrs -> log ("[" <> joinComma boolStrs <> "]")
    Right _ -> fail "Batch root must be a JSON array"

joinComma :: Array String -> String
joinComma xs =
  let len = Array.length xs
  in if len == 0 then ""
     else go 1 (unsafePartial (Array.unsafeIndex xs 0))
  where
  n = Array.length xs
  go i acc
    | i >= n = acc
    | otherwise = go (i + 1) (acc <> "," <> unsafePartial (Array.unsafeIndex xs i))

-- ============================================================================
-- Apples-to-apples multi-schema benchmark runner
-- Workload JSON format:
--   { "schemas": [ schema0, schema1, ... ],
--     "docs": [ { "s": schemaIdx, "d": docValue }, ... ] }
-- Compiles all schemas ONCE, parses all docs ONCE, runs 1 warmup pass,
-- then times `iters` passes of validating all docs in-process.
-- ============================================================================

type BenchBatch =
  { schemaIdxs :: Array Int
  , docBatch :: DocBatch
  , count :: Int
  }

runBench :: String -> Int -> Effect Unit
runBench path iters = do
  eJson <- readJsonFile path
  case eJson of
    Left err -> fail ("Workload parse failed: " <> err)
    Right (JObject ks vs _) ->
      case lookupKey "schemas" ks vs, lookupKey "docs" ks vs of
        Just (JArray rawSchemas), Just (JArray rawDocs) ->
          case compileBatch rawSchemas of
            Left err -> fail ("Schema compile failed: " <> err)
            Right schemaBatch ->
              case extractBenchDocs rawDocs (Array.length rawSchemas) of
                Left err -> fail ("Doc extraction failed: " <> err)
                Right batch -> do
                  -- 1 warmup pass
                  let _ = runBenchPass schemaBatch batch.schemaIdxs batch.docBatch batch.count
                  t0 <- Process.uptime
                  let res = runBenchIters schemaBatch batch.schemaIdxs batch.docBatch batch.count iters 0 0 0 0
                  t1 <- Process.uptime
                  let totalMs = if t1 > t0 then (t1 - t0) * 1000.0 else 0.0
                  let perIterMs = totalMs / Int.toNumber iters
                  log
                    ( "BENCH_OK schemas=" <> show (Array.length rawSchemas)
                        <> " docs=" <> show batch.count
                        <> " iters=" <> show iters
                        <> " valid=" <> show res.valid
                        <> " invalid=" <> show res.invalid
                        <> " checksum=" <> show res.checksum
                        <> " loop_ms=" <> show totalMs
                        <> " per_iter_ms=" <> show perIterMs
                    )
        _, _ -> fail "Workload must contain 'schemas' and 'docs' arrays"
    Right _ -> fail "Workload root must be a JSON object"

extractBenchDocs :: Array JValue -> Int -> Either String BenchBatch
extractBenchDocs rawDocs numSchemas = ST.run do
  let n = Array.length rawDocs
  idxsMut <- STArray.new
  docsMut <- STArray.new
  errRef <- STRef.new (Nothing :: Maybe String)
  ST.for 0 n \i -> do
    curE <- STRef.read errRef
    case curE of
      Just _ -> pure unit
      Nothing ->
        case unsafePartial (Array.unsafeIndex rawDocs i) of
          JObject ks vs _ ->
            case lookupKey "s" ks vs, lookupKey "d" ks vs of
              Just (JInt sIdx), Just doc | sIdx >= 0 && sIdx < numSchemas -> do
                void (STArray.push sIdx idxsMut)
                void (STArray.push doc docsMut)
              _, _ -> void (STRef.write (Just ("Bad bench doc at " <> show i)) errRef)
          _ -> void (STRef.write (Just ("Bench doc not an object at " <> show i)) errRef)
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> do
      schemaIdxs <- STArray.unsafeFreeze idxsMut
      docs <- STArray.unsafeFreeze docsMut
      pure (Right { schemaIdxs, docBatch: toDocBatch docs, count: n })

type BenchAcc =
  { valid :: Int
  , invalid :: Int
  , checksum :: Int
  }

runBenchPass :: CompiledBatch -> Array Int -> DocBatch -> Int -> BenchAcc
runBenchPass schemaBatch schemaIdxs docBatch n =
  let bits = validateBatchBits schemaBatch schemaIdxs docBatch
  in go bits 0 0 0 0
  where
  go bits i v inv chk
    | i >= n = { valid: v, invalid: inv, checksum: chk }
    | otherwise =
        let
          bit = ((unsafePartial (Array.unsafeIndex bits (i `zshr` 5))) `zshr` (i .&. 31)) .&. 1
          nextChk = (((chk * 31) + ((i + 1) * (bit + 1))) .^. (bit * 1000003)) .&. 0x01FFFFFF
        in if bit /= 0 then go bits (i + 1) (v + 1) inv nextChk
           else go bits (i + 1) v (inv + 1) nextChk

runBenchIters :: CompiledBatch -> Array Int -> DocBatch -> Int -> Int -> Int -> Int -> Int -> Int -> BenchAcc
runBenchIters schemaBatch schemaIdxs docBatch n iters iter v inv chk
  | iter >= iters = { valid: v, invalid: inv, checksum: chk }
  | otherwise =
      let
        r = runBenchPass schemaBatch schemaIdxs docBatch n
        nextChk = (((chk * 7) + r.checksum) .^. (iter + 1)) .&. 0x01FFFFFF
      in runBenchIters schemaBatch schemaIdxs docBatch n iters (iter + 1) (v + r.valid) (inv + r.invalid) nextChk

-- ============================================================================
-- Built-in quick selftest
-- ============================================================================

runSelfTest :: Effect Unit
runSelfTest = do
  let
    tests =
      [ Tuple "bool true" (checkStr "true" "42" true)
      , Tuple "bool false" (checkStr "false" "42" false)
      , Tuple "int valid" (checkStr "{\"type\":\"integer\",\"minimum\":1,\"maximum\":10}" "5" true)
      , Tuple "int float-exact" (checkStr "{\"type\":\"integer\"}" "5.0" true)
      , Tuple "int float-frac" (checkStr "{\"type\":\"integer\"}" "5.5" false)
      , Tuple "multipleOf 0.01" (checkStr "{\"type\":\"number\",\"multipleOf\":0.01}" "1.05" true)
      , Tuple "multipleOf 0.1 on 0.3" (checkStr "{\"type\":\"number\",\"multipleOf\":0.1}" "0.3" false)
      , Tuple "unicode length" (checkStr "{\"type\":\"string\",\"minLength\":2,\"maxLength\":2}" "\"\\uD83D\\uDE00a\"" true)
      , Tuple "pattern email ok" (checkStr "{\"type\":\"string\",\"pattern\":\"^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\\\.[a-zA-Z]{2,}$\"}" "\"alice@example.com\"" true)
      , Tuple "pattern email bad" (checkStr "{\"type\":\"string\",\"pattern\":\"^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\\\.[a-zA-Z]{2,}$\"}" "\"not-an-email\"" false)
      , Tuple "recursive tree ok" (checkStr "{\"definitions\":{\"node\":{\"type\":\"object\",\"required\":[\"v\"],\"properties\":{\"v\":{\"type\":\"integer\"},\"next\":{\"$ref\":\"#/definitions/node\"}},\"additionalProperties\":false}},\"$ref\":\"#/definitions/node\"}" "{\"v\":1,\"next\":{\"v\":2,\"next\":{\"v\":3}}}" true)
      , Tuple "recursive tree bad" (checkStr "{\"definitions\":{\"node\":{\"type\":\"object\",\"required\":[\"v\"],\"properties\":{\"v\":{\"type\":\"integer\"},\"next\":{\"$ref\":\"#/definitions/node\"}},\"additionalProperties\":false}},\"$ref\":\"#/definitions/node\"}" "{\"v\":1,\"next\":{\"v\":\"bad\"}}" false)
      , Tuple "required without prop + addProps false" (checkStr "{\"type\":\"object\",\"required\":[\"a\"],\"additionalProperties\":false}" "{\"a\":1}" false)
      , Tuple "uniqueItems obj key order" (checkStr "{\"type\":\"array\",\"uniqueItems\":true}" "[{\"a\":1,\"b\":2},{\"b\":2,\"a\":1}]" false)
      , Tuple "if/then/else" (checkStr "{\"if\":{\"minimum\":0},\"then\":{\"multipleOf\":2},\"else\":{\"minimum\":-10}}" "-5" true)
      ]
  let total = Array.length tests
  passed <- countPassed tests 0 0
  if passed == total then
    log ("SELFTEST_OK passed=" <> show passed <> "/" <> show total)
  else
    fail ("SELFTEST_FAIL passed=" <> show passed <> "/" <> show total)

checkStr :: String -> String -> Boolean -> Either String Boolean
checkStr schSrc dataSrc expected =
  case compile schSrc of
    Left e -> Left ("compile: " <> e)
    Right cs ->
      case parseJson dataSrc of
        Left e -> Left ("parse: " <> e)
        Right jv -> Right (validate cs jv == expected && validateDoc cs (toJDoc jv) == expected)

countPassed :: Array (Tuple String (Either String Boolean)) -> Int -> Int -> Effect Int
countPassed tests i acc =
  if i >= Array.length tests then pure acc
  else
    let Tuple name res = unsafePartial (Array.unsafeIndex tests i)
    in case res of
         Right true -> countPassed tests (i + 1) (acc + 1)
         Right false -> do
           log ("  FAIL: " <> name)
           countPassed tests (i + 1) acc
         Left err -> do
           log ("  ERR (" <> name <> "): " <> err)
           countPassed tests (i + 1) acc
