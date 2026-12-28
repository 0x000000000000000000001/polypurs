module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Data.Yaml (DumpOptions, YamlValue(..), defaultDumpOptions, dumpDocuments, dumpInline, dumpWith, formatError, parse, parseDocuments, toCanonicalJson)
import Effect (Effect)
import Effect.Console as Console
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process

main :: Effect Unit
main = do
  rawArgs <- Process.argv
  let args = dropRuntimeArgs rawArgs
  case Array.uncons args of
    Nothing -> usageError
    Just { head: cmd, tail: rest } -> case cmd of
      "parse" -> runParse rest
      "multi" -> runMulti rest
      "batch" -> runBatch rest
      "dump" -> runDump rest
      "inline" -> runInline rest
      "roundtrip" -> runRoundtrip rest
      "check" -> runCheck rest
      "bench" -> runBench rest
      _ -> do
        Console.error ("Unknown command: " <> cmd)
        usageError

-- | Strip interpreter + script prefix from argv (handles node -e, node script.mjs,
-- | php script.php, python script.py, and native Go/Rust binaries uniformly).
dropRuntimeArgs :: Array String -> Array String
dropRuntimeArgs argv =
  case Array.index argv 1 of
    Nothing -> []
    Just arg1 ->
      if isSubcommand arg1 then Array.drop 1 argv
      else case Array.index argv 2 of
        Just "--" -> Array.drop 3 argv
        _ -> Array.drop 2 argv
  where
  isSubcommand s =
    s == "parse"
      || s == "multi"
      || s == "batch"
      || s == "dump"
      || s == "inline"
      || s == "roundtrip"
      || s == "check"
      || s == "bench"

usageError :: Effect Unit
usageError = do
  Console.error "Usage: purs-symfony-yaml <parse|multi|batch|dump|inline|roundtrip|check|bench> <file> [args...]"
  Process.exit' 2

runParse :: Array String -> Effect Unit
runParse rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    src <- FS.readTextFile UTF8 path
    case parse src of
      Left err -> do
        Console.error (formatError err)
        Process.exit' 1
      Right val ->
        Console.log (toCanonicalJson val)

runMulti :: Array String -> Effect Unit
runMulti rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    src <- FS.readTextFile UTF8 path
    case parseDocuments src of
      Left err -> do
        Console.error (formatError err)
        Process.exit' 1
      Right docs ->
        Console.log ("[" <> String.joinWith "," (map toCanonicalJson docs) <> "]")

-- | Run a manifest file containing lines of "<mode>\t<name>\t<filepath>" in a single process.
runBatch :: Array String -> Effect Unit
runBatch rest = case Array.index rest 0 of
  Nothing -> usageError
  Just manifestPath -> do
    manifest <- FS.readTextFile UTF8 manifestPath
    let lines = Array.filter (_ /= "") (String.split (String.Pattern "\n") manifest)
    for_ lines \line -> do
      let cols = String.split (String.Pattern "\t") line
      case Array.index cols 0, Array.index cols 1, Array.index cols 2 of
        Just mode, Just name, Just fpath -> do
          src <- FS.readTextFile UTF8 fpath
          if mode == "multi" then
            case parseDocuments src of
              Left err -> Console.log (name <> "\tERR\t" <> formatError err)
              Right docs ->
                Console.log (name <> "\tOK\t[" <> String.joinWith "," (map toCanonicalJson docs) <> "]")
          else
            case parse src of
              Left err -> Console.log (name <> "\tERR\t" <> formatError err)
              Right val -> Console.log (name <> "\tOK\t" <> toCanonicalJson val)
        _, _, _ -> pure unit

runDump :: Array String -> Effect Unit
runDump rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    let inlineLvl = fromMaybe 100 (Array.index rest 1 >>= Int.fromString)
    let indentSz = fromMaybe 2 (Array.index rest 2 >>= Int.fromString)
    let opts :: DumpOptions
        opts = defaultDumpOptions { inlineLevel = inlineLvl, indent = indentSz }
    src <- FS.readTextFile UTF8 path
    case parse src of
      Left err -> do
        Console.error (formatError err)
        Process.exit' 1
      Right val ->
        Console.log (dumpWith opts val)

runInline :: Array String -> Effect Unit
runInline rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    src <- FS.readTextFile UTF8 path
    case parse src of
      Left err -> do
        Console.error (formatError err)
        Process.exit' 1
      Right val ->
        Console.log (dumpInline val)

runRoundtrip :: Array String -> Effect Unit
runRoundtrip rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    src <- FS.readTextFile UTF8 path
    case parseDocuments src of
      Left err -> do
        Console.error (formatError err)
        Process.exit' 1
      Right docs -> do
        let dumped = dumpDocuments docs
        case parseDocuments dumped of
          Left err2 -> do
            Console.error ("Round-trip re-parse failed: " <> formatError err2)
            Process.exit' 1
          Right docs2 ->
            if docs == docs2 then
              Console.log dumped
            else do
              Console.error "Round-trip equality mismatch!"
              Process.exit' 1

runCheck :: Array String -> Effect Unit
runCheck rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    src <- FS.readTextFile UTF8 path
    case parseDocuments src of
      Left err -> do
        Console.error (formatError err)
        Process.exit' 1
      Right docs -> do
        let json = "[" <> String.joinWith "," (map toCanonicalJson docs) <> "]"
        Console.log ("ok docs=" <> show (Array.length docs) <> " nodes=" <> show (countAllNodes docs) <> " json_len=" <> show (String.length json))

runBench :: Array String -> Effect Unit
runBench rest = case Array.index rest 0 of
  Nothing -> usageError
  Just path -> do
    let iters = max 1 (fromMaybe 20 (Array.index rest 1 >>= Int.fromString))
    src <- FS.readTextFile UTF8 path
    let checksum = benchLoop src iters
    Console.log ("checksum=" <> show checksum)

benchLoop :: String -> Int -> Int
benchLoop src totalIters = tailRec go { rem: totalIters, acc: 0 }
  where
  go { rem, acc }
    | rem <= 0 = Done acc
    | otherwise =
        case parseDocuments src of
          Left _ -> Done (-1)
          Right docs ->
            let
              dumped = dumpDocuments docs
              delta = String.length dumped + countAllNodes docs
              -- Keep intermediate arithmetic strictly below 2^31 - 1 across all
              -- 32-bit Int backends (max 10000006 * 31 + 10000006 = 320,000,192).
              nextAcc = (acc * 31 + (delta `mod` 10000007)) `mod` 10000007
            in
              Loop { rem: rem - 1, acc: nextAcc }

countAllNodes :: Array YamlValue -> Int
countAllNodes docs = Array.foldl (\acc v -> acc + countVal v) 0 docs

countVal :: YamlValue -> Int
countVal = case _ of
  YSeq xs -> 1 + Array.foldl (\acc v -> acc + countVal v) 0 xs
  YMap ps -> 1 + Array.foldl (\acc p -> acc + countPair p) 0 ps
  YTagged _ v -> 1 + countVal v
  _ -> 1
  where
  countPair (Tuple k v) = countVal k + countVal v
