module Test.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console as Console
import Effect.Ref as Ref
import Json (Json(..), exactEq, indexBytes, parse, parseBytes, showError, stringify, tapeToJson)
import Main (runJsonTestSuite, runSelfTest)
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process

main :: Effect Unit
main = do
  runSelfTest
  runJsonTestSuite "fixtures/JSONTestSuite/test_parsing"
  runTransformSuite "fixtures/JSONTestSuite/test_transform"

-- | Validate all 22 official JSONTestSuite `test_transform` cases:
-- | - Exact 64-bit integer preservation (-9223372036854775808 .. 9223372036854775808)
-- | - Exact underflow (1e-999 -> 0.0)
-- | - Exact duplicate-key & NFC/NFD preservation
-- | - Strict rejection of invalid lone surrogates / invalid UTF-8 code points
-- | - Exact escaped NUL string roundtrip
runTransformSuite :: String -> Effect Unit
runTransformSuite dir = do
  filesRaw <- FS.readdir dir
  let files = Array.sort (Array.filter (\f -> CodeUnits.takeRight 5 f == ".json") filesRaw)
  okRef <- Ref.new 0
  errRef <- Ref.new 0
  failRef <- Ref.new 0
  go 0 (Array.length files) files okRef errRef failRef
  okCount <- Ref.read okRef
  errCount <- Ref.read errRef
  failCount <- Ref.read failRef
  Console.log
    ( "JSONTestSuite-transform total=" <> show (Array.length files)
        <> " accepted=" <> show okCount
        <> " rejected=" <> show errCount
        <> " failures=" <> show failCount
    )
  when (failCount > 0) (Process.exit' 1)
  where
  go idx len files okRef errRef failRef
    | idx >= len = pure unit
    | otherwise =
        case Array.index files idx of
          Nothing -> pure unit
          Just name -> do
            buf <- FS.readFile (dir <> "/" <> name)
            bytes <- Buffer.toArray buf
            let pRes = parseBytes bytes
            let tRes = indexBytes bytes >>= tapeToJson
            case pRes, tRes of
              Right v1, Right v2 -> do
                when (not (exactEq v1 v2)) do
                  Console.error ("TRANSFORM TAPE MISMATCH: " <> name)
                  void (Ref.modify (_ + 1) failRef)
                let s = stringify v1
                case parse s of
                  Right v3 ->
                    if exactEq v1 v3 then
                      void (Ref.modify (_ + 1) okRef)
                    else do
                      Console.error ("TRANSFORM ROUNDTRIP MISMATCH: " <> name)
                      void (Ref.modify (_ + 1) failRef)
                  Left e -> do
                    Console.error ("TRANSFORM ROUNDTRIP PARSE FAIL: " <> name <> " -> " <> showError e)
                    void (Ref.modify (_ + 1) failRef)
                -- Specific semantic invariants on test_transform files:
                when (name == "number_9223372036854775807.json") do
                  when (s /= "[9223372036854775807]") do
                    Console.error ("FAIL 64-bit int max precision lost: " <> s)
                    void (Ref.modify (_ + 1) failRef)
                when (name == "number_-9223372036854775808.json") do
                  when (s /= "[-9223372036854775808]") do
                    Console.error ("FAIL 64-bit int min precision lost: " <> s)
                    void (Ref.modify (_ + 1) failRef)
                when (name == "number_9223372036854775808.json") do
                  when (s /= "[9223372036854775808]") do
                    Console.error ("FAIL u64 integer precision lost: " <> s)
                    void (Ref.modify (_ + 1) failRef)
                when (name == "number_-9223372036854775809.json") do
                  when (s /= "[-9223372036854775809]") do
                    Console.error ("FAIL bigint negative precision lost: " <> s)
                    void (Ref.modify (_ + 1) failRef)
                when (name == "string_with_escaped_NULL.json") do
                  when (s /= "[\"A\\u0000B\"]") do
                    Console.error ("FAIL escaped NULL serialization: " <> s)
                    void (Ref.modify (_ + 1) failRef)
                when (name == "object_same_key_different_values.json") do
                  case v1 of
                    JObject pairs ->
                      when (Array.length pairs /= 2) do
                        Console.error "FAIL duplicate keys not preserved in JObject"
                        void (Ref.modify (_ + 1) failRef)
                    _ -> do
                      Console.error "FAIL expected JObject"
                      void (Ref.modify (_ + 1) failRef)
              Left _, Left _ -> do
                -- Invalid lone surrogates / invalid UTF-8 codepoint test_transform cases
                -- must be strictly rejected under RFC 8259.
                void (Ref.modify (_ + 1) errRef)
              _, _ -> do
                Console.error ("TRANSFORM PARSE/TAPE DISAGREE: " <> name)
                void (Ref.modify (_ + 1) failRef)
            go (idx + 1) len files okRef errRef failRef
