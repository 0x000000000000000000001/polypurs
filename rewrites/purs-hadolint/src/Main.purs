module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Console as Console
import Hadolint (Config, defaultConfig, lintString)
import Hadolint.Formatter (formatChecksJson, formatChecksTTY)
import Hadolint.Rule (CheckFailure, endsWith, severityText)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

type CliOpts =
  { mode :: String
  , format :: String
  , noFail :: Boolean
  , iters :: Int
  , config :: Config
  , files :: Array String
  }

main :: Effect Unit
main = do
  rawArgs <- Process.argv
  let args = dropRuntimeArgs rawArgs
  let opts = parseCli args
  case opts.mode of
    "bench" -> runBench opts
    "version" -> Console.log "purs-hadolint 2.17.0"
    _ -> runLint opts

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

parseCli :: Array String -> CliOpts
parseCli args = go 0 (Array.length args) initOpts
  where
  initOpts =
    { mode: "lint"
    , format: "tty"
    , noFail: false
    , iters: 1
    , config: defaultConfig
    , files: []
    }
  go i n acc
    | i >= n = acc
    | otherwise =
        let a = unsafePartial (Array.unsafeIndex args i)
        in
          if a == "bench" && i == 0 then
            go (i + 1) n (acc { mode = "bench" })
          else if a == "--version" || a == "-v" then
            go (i + 1) n (acc { mode = "version" })
          else if a == "--no-color" then
            go (i + 1) n acc
          else if a == "--no-fail" then
            go (i + 1) n (acc { noFail = true })
          else if a == "--iters" then
            let it = max 1 (fromMaybe 1 (Array.index args (i + 1) >>= Int.fromString))
            in go (i + 2) n (acc { iters = it })
          else if a == "--format" || a == "-f" then
            let fmt = fromMaybe "tty" (Array.index args (i + 1))
            in go (i + 2) n (acc { format = fmt })
          else if a == "--ignore" then
            case Array.index args (i + 1) of
              Just ruleCode ->
                let cfg = acc.config { ignoreRules = Set.insert ruleCode acc.config.ignoreRules }
                in go (i + 2) n (acc { config = cfg })
              Nothing -> go (i + 1) n acc
          else if a == "--trusted-registry" then
            case Array.index args (i + 1) of
              Just reg ->
                let cfg = acc.config { allowedRegistries = Set.insert reg acc.config.allowedRegistries }
                in go (i + 2) n (acc { config = cfg })
              Nothing -> go (i + 1) n acc
          else if a == "--disable-ignore-pragma" then
            let cfg = acc.config { disableIgnorePragma = true }
            in go (i + 1) n (acc { config = cfg })
          else
            go (i + 1) n (acc { files = Array.snoc acc.files a })

runLint :: CliOpts -> Effect Unit
runLint opts = do
  if Array.null opts.files then do
    Console.error "Please provide a Dockerfile"
    Process.exit' 1
  else do
    hadFailure <- foldl
      ( \accEff path -> do
          prevFail <- accEff
          src <- FS.readTextFile UTF8 path
          case lintString opts.config src of
            Left err -> do
              Console.log (path <> ":" <> show err.line <> ":1 " <> err.message)
              pure true
            Right checks -> do
              if opts.format == "json" then
                Console.log (formatChecksJson path checks)
              else
                for_ (formatChecksTTY path checks) Console.log
              pure (prevFail || not (Array.null checks))
      )
      (pure false)
      opts.files
    when (hadFailure && not opts.noFail) (Process.exit' 1)

type LoadedFile =
  { path :: String
  , content :: String
  }

runBench :: CliOpts -> Effect Unit
runBench opts = do
  if Array.null opts.files then do
    Console.error "Usage: purs-hadolint bench [--iters N] <file1> [file2 ...]"
    Process.exit' 2
  else do
    loaded <- loadAll opts.files []
    let res = benchLoop opts.config loaded opts.iters 0 0 0
    Console.log
      ( "BENCH_OK files=" <> show (Array.length loaded)
          <> " iters=" <> show opts.iters
          <> " checks=" <> show res.checks
          <> " errors=" <> show res.parseErrors
          <> " checksum=" <> show res.checksum
      )

loadAll :: Array String -> Array LoadedFile -> Effect (Array LoadedFile)
loadAll paths acc = case Array.uncons paths of
  Nothing -> pure acc
  Just { head: p, tail: ps } -> do
    c <- FS.readTextFile UTF8 p
    loadAll ps (Array.snoc acc { path: p, content: c })

benchLoop
  :: Config
  -> Array LoadedFile
  -> Int
  -> Int
  -> Int
  -> Int
  -> { checks :: Int, parseErrors :: Int, checksum :: Int }
benchLoop cfg files rem totalChecks totalErrs lastCs
  | rem <= 0 = { checks: totalChecks, parseErrors: totalErrs, checksum: lastCs }
  | otherwise =
      let
        roundRes = foldl
          ( \acc f -> case lintString cfg f.content of
              Left _ -> acc { parseErrors = acc.parseErrors + 1 }
              Right checks ->
                acc
                  { checks = acc.checks + Array.length checks
                  , cs = foldl hashCheck acc.cs checks
                  }
          )
          { checks: 0, parseErrors: 0, cs: 5381 }
          files
      in
        benchLoop cfg files (rem - 1) (totalChecks + roundRes.checks) (totalErrs + roundRes.parseErrors) roundRes.cs

hashCheck :: Int -> CheckFailure -> Int
hashCheck h f =
  let
    h1 = ((h * 33) + f.line) `mod` 10000007
    h2 = hashStr h1 f.code
    h3 = hashStr h2 (severityText f.severity)
  in
    h3

hashStr :: Int -> String -> Int
hashStr initH s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    go cs 0 len initH
  where
  go cs i len acc
    | i >= len = acc
    | otherwise =
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        in go cs (i + 1) len ((acc * 33 + c) `mod` 10000007)
