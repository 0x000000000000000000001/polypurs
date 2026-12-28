module Main where

import Prelude

import Acorn (astToJson, computeAstDigest, formatParseError, parseModule, tokenize)
import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect, forE)
import Effect.Console as Console
import Effect.Now as Now
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process

findCommandArgs :: Array String -> Array String
findCommandArgs args = go 0
  where
  len = Array.length args
  isCmd s =
    s == "selftest"
      || s == "parse"
      || s == "batch"
      || s == "tokens"
      || s == "bench"
  go i
    | i >= len = []
    | otherwise =
        case Array.index args i of
          Just s | isCmd s -> Array.drop i args
          _ -> go (i + 1)

main :: Effect Unit
main = do
  rawArgs <- Process.argv
  case findCommandArgs rawArgs of
    [ "selftest" ] -> runSelfTest
    [ "parse", path ] -> runParse path
    [ "tokens", path ] -> runTokens path
    [ "batch", manifestPath ] -> runBatch manifestPath
    [ "bench", path, itersStr ] -> runBench path itersStr
    [ "bench", path ] -> runBench path "50"
    _ -> do
      Console.error "Usage: purs-acorn <selftest|parse|tokens|batch|bench> [path] [iters]"
      Process.exit' 2

runSelfTest :: Effect Unit
runSelfTest = do
  let sample = "export const add = (a, b = 1) => a + b;\nclass C { #x = 0; inc() { return ++this.#x; } }\n"
  case parseModule sample of
    Left err -> do
      Console.error ("SELFTEST FAIL: " <> formatParseError err)
      Process.exit' 1
    Right arena -> do
      let d = computeAstDigest arena
      Console.log ("SELFTEST OK nodes=" <> show d.nodes <> " digest=" <> show d.digest)

runParse :: String -> Effect Unit
runParse path = do
  src <- FS.readTextFile UTF8 path
  case parseModule src of
    Left err -> do
      Console.error ("ERR\t" <> formatParseError err)
      Process.exit' 1
    Right arena ->
      Console.log (astToJson arena)

runTokens :: String -> Effect Unit
runTokens path = do
  src <- FS.readTextFile UTF8 path
  case tokenize src of
    Left err -> do
      Console.error ("ERR\t" <> formatParseError err)
      Process.exit' 1
    Right toks ->
      Console.log ("OK tokens=" <> show (Array.length toks))

runBatch :: String -> Effect Unit
runBatch manifestPath = do
  txt <- FS.readTextFile UTF8 manifestPath
  let lines = Array.filter (\l -> l /= "") (String.split (Pattern "\n") txt)
  forE 0 (Array.length lines) \i ->
    case Array.index lines i of
      Nothing -> pure unit
      Just line ->
        case String.split (Pattern "\t") line of
          [ inPath, outPath ] -> do
            src <- FS.readTextFile UTF8 inPath
            case parseModule src of
              Left err -> do
                FS.writeTextFile UTF8 outPath ("ERR\t" <> formatParseError err)
                Console.log ("ERR\t" <> inPath <> "\t" <> formatParseError err)
              Right arena -> do
                let json = astToJson arena
                FS.writeTextFile UTF8 outPath json
                Console.log ("OK\t" <> inPath <> "\t" <> show arena.nodeCount)
          _ -> pure unit

runBench :: String -> String -> Effect Unit
runBench path itersStr = do
  src <- FS.readTextFile UTF8 path
  let iters = max 1 (fromMaybe 50 (Int.fromString itersStr))
  let srcLen = SCU.length src
  case parseModule src of
    Left err -> do
      Console.error ("ERR: " <> formatParseError err)
      Process.exit' 1
    Right warmArena -> do
      let d = computeAstDigest warmArena
      Milliseconds t0 <- unInstant <$> Now.now
      case benchLoop iters src 0 of
        Left err -> do
          Console.error ("ERR: " <> formatParseError err)
          Process.exit' 1
        Right totalNodes -> do
          Milliseconds t1 <- unInstant <$> Now.now
          let
            totalMs = t1 - t0
            perIter = totalMs / Int.toNumber iters
          Console.log
            ( "OK iters=" <> show iters
                <> " src_len=" <> show srcLen
                <> " nodes=" <> show d.nodes
                <> " digest=" <> show d.digest
                <> " total_nodes=" <> show totalNodes
                <> " total_ms=" <> show totalMs
                <> " per_iter_ms=" <> show perIter
            )
  where
  benchLoop n src acc
    | n <= 0 = Right acc
    | otherwise =
        case parseModule src of
          Left err -> Left err
          Right arena ->
            let d = computeAstDigest arena
            in benchLoop (n - 1) src (acc + d.nodes)
