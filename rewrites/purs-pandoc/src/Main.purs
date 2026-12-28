module Main where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CU
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Console as Console
import Effect.Now as Now
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Pandoc (markdownToFilteredHtml, markdownToHtml)
import Pandoc.Reader.Unicode (toCodes)
import Partial.Unsafe (unsafePartial)

type CliOpts =
  { mode :: String
  , noFilters :: Boolean
  , iters :: Int
  , files :: Array String
  }

main :: Effect Unit
main = do
  rawArgs <- Process.argv
  let args = dropRuntimeArgs rawArgs
  let opts = parseCli args
  case opts.mode of
    "render" -> runRender opts
    "bench" -> runBench opts
    "version" -> Console.log "purs-pandoc 0.1.0"
    _ -> do
      Console.error "Usage: purs-pandoc render [--no-filters] <file> | bench [--iters N] [--no-filters] <file1> [file2 ...]"
      Process.exit' 2

dropRuntimeArgs :: Array String -> Array String
dropRuntimeArgs argv =
  case Array.index argv 0 of
    Nothing -> []
    Just arg0 -> case Array.index argv 1 of
      Nothing -> []
      Just arg1 ->
        if arg0 == arg1 || isScriptArg arg1 then
          case Array.index argv 2 of
            Just "--" -> Array.drop 3 argv
            _ -> Array.drop 2 argv
        else
          Array.drop 1 argv

isScriptArg :: String -> Boolean
isScriptArg s =
  endsWith ".js" s || endsWith ".mjs" s || endsWith ".cjs" s

endsWith :: String -> String -> Boolean
endsWith suf s =
  let
    sl = CU.length suf
    l = CU.length s
  in
    l >= sl && CU.drop (l - sl) s == suf

parseCli :: Array String -> CliOpts
parseCli args = go 0 (Array.length args) initOpts
  where
  initOpts =
    { mode: ""
    , noFilters: false
    , iters: 10
    , files: []
    }
  go i n acc
    | i >= n = acc
    | otherwise =
        let a = unsafePartial (Array.unsafeIndex args i)
        in
          if i == 0 && (a == "render" || a == "bench" || a == "version") then
            go (i + 1) n (acc { mode = a })
          else if a == "--version" || a == "-v" then
            go (i + 1) n (acc { mode = "version" })
          else if a == "--no-filters" then
            go (i + 1) n (acc { noFilters = true })
          else if a == "--iters" then
            let it = max 1 (fromMaybe 10 (Array.index args (i + 1) >>= Int.fromString))
            in go (i + 2) n (acc { iters = it })
          else
            go (i + 1) n (acc { files = Array.snoc acc.files a })

runRender :: CliOpts -> Effect Unit
runRender opts =
  case Array.index opts.files 0 of
    Nothing -> do
      Console.error "Usage: purs-pandoc render [--no-filters] <file>"
      Process.exit' 2
    Just path -> do
      src <- FS.readTextFile UTF8 path
      let html = if opts.noFilters then markdownToHtml src else markdownToFilteredHtml src
      Console.log html

type LoadedDoc =
  { path :: String
  , content :: String
  }

loadAll :: Array String -> Array LoadedDoc -> Effect (Array LoadedDoc)
loadAll paths acc = case Array.uncons paths of
  Nothing -> pure acc
  Just { head: p, tail: ps } -> do
    c <- FS.readTextFile UTF8 p
    loadAll ps (Array.snoc acc { path: p, content: c })

nowMs :: Effect Number
nowMs = do
  inst <- Now.now
  let Milliseconds ms = unInstant inst
  pure ms

runBench :: CliOpts -> Effect Unit
runBench opts = do
  if Array.null opts.files then do
    Console.error "Usage: purs-pandoc bench [--iters N] [--no-filters] <file1> [file2 ...]"
    Process.exit' 2
  else do
    loaded <- loadAll opts.files []
    let fn = if opts.noFilters then markdownToHtml else markdownToFilteredHtml
    t0 <- nowMs
    let res = benchLoop fn loaded opts.iters 0 0
    t1 <- nowMs
    let elapsed = t1 - t0
    Console.log
      ( "BENCH_OK files=" <> show (Array.length loaded)
          <> " iters=" <> show opts.iters
          <> " chars=" <> show res.chars
          <> " checksum=" <> show res.checksum
          <> " total_ms=" <> show elapsed
      )

benchLoop
  :: (String -> String)
  -> Array LoadedDoc
  -> Int
  -> Int
  -> Int
  -> { chars :: Int, checksum :: Int }
benchLoop renderFn docs rem totalChars lastCs
  | rem <= 0 = { chars: totalChars, checksum: lastCs }
  | otherwise =
      let
        roundRes = runRound renderFn docs 0 (Array.length docs) 0 5381
      in
        benchLoop renderFn docs (rem - 1) (totalChars + roundRes.chars) roundRes.cs

runRound
  :: (String -> String)
  -> Array LoadedDoc
  -> Int
  -> Int
  -> Int
  -> Int
  -> { chars :: Int, cs :: Int }
runRound renderFn docs i n charsAcc csAcc
  | i >= n = { chars: charsAcc, cs: csAcc }
  | otherwise =
      let
        doc = unsafePartial (Array.unsafeIndex docs i)
        html = renderFn doc.content
        codes = toCodes html
        len = Array.length codes
        cs' = hashCodes csAcc codes 0 len
      in
        runRound renderFn docs (i + 1) n (charsAcc + len) cs'

-- Deterministic polynomial hash over Unicode code points (mod 1000000007, fits signed 32-bit int safely
-- when using multiplier 31 and mod 10000007, matching Haskell `pandoc-bench` identically).
hashCodes :: Int -> Array Int -> Int -> Int -> Int
hashCodes acc codes i len
  | i >= len = acc
  | otherwise =
      let
        c = unsafePartial (Array.unsafeIndex codes i)
        acc' = ((acc * 31) + c) `mod` 10000007
      in
        hashCodes acc' codes (i + 1) len
