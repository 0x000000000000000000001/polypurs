module Main where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Effect (Effect, forE)
import Effect.Console as Console
import Node.Buffer as Buffer
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)
import Toml as Toml
import Toml.Json (encodeJsonString)

packBytes :: Array Int -> Array Int
packBytes raw = ST.run do
  let n = Array.length raw
  out <- STArray.new
  ST.for 0 n \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex raw i)) out)
  STArray.unsafeFreeze out

readFileBytes :: String -> Effect (Array Int)
readFileBytes path = do
  buf <- FS.readFile path
  raw <- Buffer.toArray buf
  pure (packBytes raw)

-- | Drop leading runtime/script argv entries until a recognized subcommand is found.
-- | This works uniformly across Node, Go, Rust, PHP, and Python argv conventions.
findCommandArgs :: Array String -> Array String
findCommandArgs args = go 0
  where
  len = Array.length args
  isCmd s =
    s == "decode"
      || s == "encode"
      || s == "roundtrip"
      || s == "batch-decode"
      || s == "batch-encode"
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
    [ "decode", path ] -> runDecode path
    [ "encode", path ] -> runEncode path
    [ "roundtrip", path ] -> runRoundtrip path
    [ "batch-decode", manifestPath ] -> runBatchDecode manifestPath
    [ "batch-encode", manifestPath ] -> runBatchEncode manifestPath
    [ "bench", path, itersStr ] -> runBench path itersStr
    _ -> do
      Console.error "Usage: purs-toml <decode|encode|roundtrip|batch-decode|batch-encode|bench> <path> [iters]"
      Process.exit' 2

runDecode :: String -> Effect Unit
runDecode path = do
  bytes <- readFileBytes path
  case Toml.parseBytes bytes of
    Left err -> do
      Console.error (Toml.formatError err)
      Process.exit' 1
    Right tbl ->
      Console.log (Toml.encodeTaggedJson tbl)

runEncode :: String -> Effect Unit
runEncode path = do
  txt <- FS.readTextFile UTF8 path
  case Toml.decodeTaggedJson txt of
    Left err -> do
      Console.error err
      Process.exit' 1
    Right tbl ->
      Console.log (Toml.encode tbl)

runRoundtrip :: String -> Effect Unit
runRoundtrip path = do
  bytes <- readFileBytes path
  case Toml.parseBytes bytes of
    Left err -> do
      Console.error (Toml.formatError err)
      Process.exit' 1
    Right tbl ->
      case Toml.parse (Toml.encode tbl) of
        Left err2 -> do
          Console.error ("Round-trip re-parse failed: " <> Toml.formatError err2)
          Process.exit' 1
        Right tbl2 ->
          Console.log (Toml.encodeTaggedJson tbl2)

-- | Process a newline-delimited manifest of TOML file paths in a single process.
-- | Output format per line:
-- |   OK <path>\t<tagged-json>
-- |   ERR <path>
runBatchDecode :: String -> Effect Unit
runBatchDecode manifestPath = do
  txt <- FS.readTextFile UTF8 manifestPath
  let paths = Array.filter (\l -> l /= "") (String.split (Pattern "\n") txt)
  forE 0 (Array.length paths) \i ->
    case Array.index paths i of
      Nothing -> pure unit
      Just p -> do
        bytes <- readFileBytes p
        case Toml.parseBytes bytes of
          Left _ -> Console.log ("ERR\t" <> p)
          Right tbl -> Console.log ("OK\t" <> p <> "\t" <> Toml.encodeTaggedJson tbl)

-- | Process a newline-delimited manifest of tagged JSON file paths in a single process.
-- | Encodes each to TOML, re-parses the emitted TOML, and prints canonical tagged JSON
-- | plus the JSON-escaped raw TOML string for independent parser verification.
runBatchEncode :: String -> Effect Unit
runBatchEncode manifestPath = do
  txt <- FS.readTextFile UTF8 manifestPath
  let paths = Array.filter (\l -> l /= "") (String.split (Pattern "\n") txt)
  forE 0 (Array.length paths) \i ->
    case Array.index paths i of
      Nothing -> pure unit
      Just p -> do
        raw <- FS.readTextFile UTF8 p
        case Toml.decodeTaggedJson raw of
          Left err -> Console.log ("ERR_JSON\t" <> p <> "\t" <> err)
          Right tbl ->
            let tomlOut = Toml.encode tbl
            in case Toml.parse tomlOut of
                 Left err -> Console.log ("ERR_REPARSE\t" <> p <> "\t" <> Toml.formatError err)
                 Right tbl2 ->
                   Console.log
                     ( "OK\t" <> p <> "\t" <> Toml.encodeTaggedJson tbl2 <> "\t" <> encodeJsonString tomlOut )

-- | Parse + encode loop for quiet benchmarking (avoids dead-code elimination by summing output lengths).
runBench :: String -> String -> Effect Unit
runBench path itersStr = do
  bytes <- readFileBytes path
  let iters = max 1 (fromMaybe 1 (Int.fromString itersStr))
  case loop iters bytes 0 of
    Left err -> do
      Console.error (Toml.formatError err)
      Process.exit' 1
    Right checksum ->
      Console.log ("checksum=" <> show checksum)
  where
  loop n bytes acc
    | n <= 0 = Right acc
    | otherwise =
        case Toml.parseBytes bytes of
          Left err -> Left err
          Right tbl ->
            let out = Toml.encode tbl
            in loop (n - 1) bytes (acc + String.length out)
