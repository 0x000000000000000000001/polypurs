module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console as Console
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)
import Pygments (Lexer, getLexerByName, highlightAnsi, highlightHtml)
import Pygments.Internal.Json (JsonVal(..), encodeJsonString, lookupField, parseJson)

main :: Effect Unit
main = do
  rawArgs <- Process.argv
  let args = dropRuntimeArgs rawArgs
  case Array.uncons args of
    Nothing -> usageError
    Just { head: cmd, tail: rest } -> case cmd of
      "highlight" -> runHighlight false rest
      "highlight-ansi" -> runHighlight true rest
      "batch" -> runBatch rest
      "bench" -> runBench rest
      "bench-verify" -> runBenchVerify rest
      _ -> do
        Console.error ("Unknown command: " <> cmd)
        usageError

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
    s == "highlight"
      || s == "highlight-ansi"
      || s == "batch"
      || s == "bench"
      || s == "bench-verify"

usageError :: Effect Unit
usageError = do
  Console.error "Usage: purs-pygments <highlight|highlight-ansi|batch|bench|bench-verify> ..."
  Process.exit' 2

runHighlight :: Boolean -> Array String -> Effect Unit
runHighlight isAnsi rest = case Array.index rest 0, Array.index rest 1 of
  Just lang, Just inPath ->
    case getLexerByName lang of
      Nothing -> do
        Console.error ("Unknown language: " <> lang)
        Process.exit' 1
      Just lexer -> do
        src <- FS.readTextFile UTF8 inPath
        let out = if isAnsi then highlightAnsi lexer src else highlightHtml lexer src
        case Array.index rest 2 of
          Just outPath -> FS.writeTextFile UTF8 outPath out
          Nothing -> Console.log out
  _, _ -> usageError

runBatch :: Array String -> Effect Unit
runBatch rest = case Array.index rest 0, Array.index rest 1 of
  Just casesPath, Just outPath -> do
    src <- FS.readTextFile UTF8 casesPath
    case parseJson src of
      Left err -> do
        Console.error ("Failed to parse batch JSON: " <> err)
        Process.exit' 1
      Right (JArr cases) -> do
        let results = map runOneCase cases
        let outJson = "[" <> String.joinWith "," results <> "]"
        FS.writeTextFile UTF8 outPath outJson
      Right _ -> do
        Console.error "Expected top-level JSON array in batch file"
        Process.exit' 1
  _, _ -> usageError

runOneCase :: JsonVal -> String
runOneCase = case _ of
  JObj ps ->
    let
      cid = case lookupField "id" ps of
        Just (JStr s) -> s
        _ -> ""
      lang = case lookupField "lang" ps of
        Just (JStr s) -> s
        _ -> ""
      code = case lookupField "code" ps of
        Just (JStr s) -> s
        _ -> ""
      fmt = case lookupField "format" ps of
        Just (JStr s) -> s
        _ -> "html"
    in
      case getLexerByName lang of
        Nothing ->
          "{\"id\":" <> encodeJsonString cid <> ",\"ok\":false,\"error\":" <> encodeJsonString ("Unknown lang: " <> lang) <> "}"
        Just lexer ->
          let out = if fmt == "ansi" then highlightAnsi lexer code else highlightHtml lexer code
          in "{\"id\":" <> encodeJsonString cid <> ",\"ok\":true,\"out\":" <> encodeJsonString out <> "}"
  _ -> "{\"id\":\"\",\"ok\":false,\"error\":\"Invalid case object\"}"

type CorpusItem =
  { lexer :: Lexer
  , src :: String
  }

loadCorpus :: String -> Effect (Array CorpusItem)
loadCorpus manifestPath = do
  let baseDir = dirOf manifestPath
  raw <- FS.readTextFile UTF8 manifestPath
  case parseJson raw of
    Left err -> do
      Console.error ("Failed to parse manifest JSON: " <> err)
      Process.exit' 1
    Right (JArr items) ->
      traverse (loadOne baseDir) items
    Right _ -> do
      Console.error "Expected top-level JSON array in manifest"
      Process.exit' 1
  where
  loadOne baseDir = case _ of
    JObj ps ->
      case lookupField "lang" ps, lookupField "path" ps of
        Just (JStr lang), Just (JStr path) ->
          case getLexerByName lang of
            Nothing -> do
              Console.error ("Unknown lexer in manifest: " <> lang)
              Process.exit' 1
            Just lexer -> do
              let fullPath = if CU.take 1 path == "/" || baseDir == "" then path else baseDir <> "/" <> path
              src <- FS.readTextFile UTF8 fullPath
              pure { lexer, src }
        _, _ -> do
          Console.error "Manifest item missing lang/path"
          Process.exit' 1
    _ -> do
      Console.error "Manifest item must be object"
      Process.exit' 1

dirOf :: String -> String
dirOf p =
  case String.lastIndexOf (String.Pattern "/") p of
    Nothing -> ""
    Just idx -> CU.take idx p

highlightCorpus :: Array CorpusItem -> String
highlightCorpus items =
  String.joinWith "" (map (\it -> highlightHtml it.lexer it.src) items)

runBenchVerify :: Array String -> Effect Unit
runBenchVerify rest = case Array.index rest 0, Array.index rest 1 of
  Just manifestPath, Just outPath -> do
    corpus <- loadCorpus manifestPath
    let html = highlightCorpus corpus
    FS.writeTextFile UTF8 outPath html
  _, _ -> usageError

runBench :: Array String -> Effect Unit
runBench rest = case Array.index rest 0 of
  Just manifestPath -> do
    let iters = max 1 (fromMaybe 20 (Array.index rest 1 >>= Int.fromString))
    corpus <- loadCorpus manifestPath
    let r = benchLoop corpus iters
    Console.log ("BENCH_OK iters=" <> show iters <> " html_len=" <> show r.lastLen <> " checksum=" <> show r.checksum)
  Nothing -> usageError

benchLoop :: Array CorpusItem -> Int -> { lastLen :: Int, checksum :: Int }
benchLoop corpus totalIters = tailRec go { rem: totalIters, totalLen: 0, lastHtml: "" }
  where
  go { rem, totalLen, lastHtml }
    | rem <= 0 =
        let
          hlen = CU.length lastHtml
          h = quickHash lastHtml
          cs = ((totalLen `mod` 10000007) * 31 + h) `mod` 10000007
        in Done { lastLen: hlen, checksum: cs }
    | otherwise =
        let
          html = highlightCorpus corpus
          hlen = CU.length html
        in Loop { rem: rem - 1, totalLen: totalLen + hlen, lastHtml: html }

quickHash :: String -> Int
quickHash s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
    go { i, acc }
      | i >= len = Done acc
      | otherwise =
          let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
          in Loop { i: i + 1, acc: (acc * 33 + c) `mod` 10000007 }
  in
    tailRec go { i: 0, acc: 5381 }
