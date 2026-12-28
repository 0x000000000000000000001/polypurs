-- | CLI and benchmark driver for `purs-dhall`, using 100% standard zero-FFI
-- | PureScript (`Node.Process` + `Node.FS.Sync`) so it compiles identically on
-- | `purjs`, `gopurs`, and `purust`.
module Main (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Dhall (alphaNormalize, evalFull, hashExpression, pretty)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process

main :: Effect Unit
main = do
  argv <- getArgs
  case argv of
    [ "check", path ] -> runCheck path
    [ "hash", path ] -> runHash path
    [ "normalize", path ] -> runNormalize path
    [ "type", path ] -> runType path
    [ "bench", dir ] -> runBench dir 50
    [ "bench", dir, itersStr ] ->
      case Int.fromString itersStr of
        Just n | n > 0 -> runBench dir n
        _ -> log "error: invalid iteration count"
    [ "parity", dir ] -> runParity dir
    _ -> do
      log "usage: purs-dhall check <file> | hash <file> | normalize <file> | type <file> | parity <fixtures-dir> | bench <fixtures-dir> [iters]"

runCheck :: String -> Effect Unit
runCheck path = do
  src <- FS.readTextFile UTF8 path
  case evalFull src of
    Left err -> log ("ERROR: " <> show err)
    Right r -> do
      log ("type: " <> pretty r.inferredType)
      log ("norm: " <> pretty r.normalized)
      log ("hash: " <> r.hash)

runHash :: String -> Effect Unit
runHash path = do
  src <- FS.readTextFile UTF8 path
  case evalFull src of
    Left err -> log ("ERROR: " <> show err)
    Right r -> log r.hash

runNormalize :: String -> Effect Unit
runNormalize path = do
  src <- FS.readTextFile UTF8 path
  case evalFull src of
    Left err -> log ("ERROR: " <> show err)
    Right r -> log (pretty r.normalized)

runType :: String -> Effect Unit
runType path = do
  src <- FS.readTextFile UTF8 path
  case evalFull src of
    Left err -> log ("ERROR: " <> show err)
    Right r -> log (pretty r.inferredType)

loadManifest :: String -> Effect (Array { name :: String, src :: String })
loadManifest dir = do
  manifestText <- FS.readTextFile UTF8 (dir <> "/manifest.txt")
  let
    lines = Array.filter (\l -> SCU.length l > 0 && SCU.take 1 l /= "#")
      (map String.trim (String.split (String.Pattern "\n") manifestText))
  loadAll dir lines 0 []

loadAll
  :: String
  -> Array String
  -> Int
  -> Array { name :: String, src :: String }
  -> Effect (Array { name :: String, src :: String })
loadAll dir names i acc
  | i >= Array.length names = pure acc
  | otherwise = case Array.index names i of
      Nothing -> pure acc
      Just name -> do
        src <- FS.readTextFile UTF8 (dir <> "/" <> name)
        loadAll dir names (i + 1) (Array.snoc acc { name, src })

runParity :: String -> Effect Unit
runParity dir = do
  fixtures <- loadManifest dir
  go fixtures 0
  where
  go xs i
    | i >= Array.length xs = pure unit
    | otherwise = case Array.index xs i of
        Nothing -> pure unit
        Just f -> do
          case evalFull f.src of
            Left err -> log (f.name <> "\tERROR\t" <> show err)
            Right r ->
              log
                ( f.name
                    <> "\t"
                    <> r.hash
                    <> "\t"
                    <> hashExpression (alphaNormalize r.inferredType)
                    <> "\t"
                    <> show (Array.length r.cborBytes)
                )
          go xs (i + 1)

runBench :: String -> Int -> Effect Unit
runBench dir iters = do
  fixtures <- loadManifest dir
  let nFix = Array.length fixtures
  -- Warmup pass + capture deterministic per-fixture hashes
  hashesRef <- Ref.new ([] :: Array String)
  cborBytesRef <- Ref.new 0
  let
    runOnce recordHashes = go 0 0
      where
      go i bytesAcc
        | i >= nFix = pure bytesAcc
        | otherwise = case Array.index fixtures i of
            Nothing -> pure bytesAcc
            Just f -> case evalFull f.src of
              Left err -> do
                log ("ERROR in " <> f.name <> ": " <> show err)
                pure bytesAcc
              Right r -> do
                when recordHashes do
                  _ <- Ref.modify (\hs -> Array.snoc hs (f.name <> "=" <> r.hash)) hashesRef
                  pure unit
                go (i + 1) (bytesAcc + Array.length r.cborBytes)

  t0 <- nowMs
  let
    loop iter accBytes
      | iter >= iters = pure accBytes
      | otherwise = do
          b <- runOnce (iter == 0)
          loop (iter + 1) (accBytes + b)
  totalBytes <- loop 0 0
  t1 <- nowMs
  _ <- Ref.write totalBytes cborBytesRef
  hashes <- Ref.read hashesRef
  let elapsedMs = t1 - t0
  printLines hashes 0
  log
    ( "bench fixtures="
        <> show nFix
        <> " iters="
        <> show iters
        <> " total_cbor_bytes="
        <> show totalBytes
        <> " loop_total_ms="
        <> show elapsedMs
    )
  where
  printLines xs i
    | i >= Array.length xs = pure unit
    | otherwise = case Array.index xs i of
        Nothing -> pure unit
        Just l -> do
          log l
          printLines xs (i + 1)

nowMs :: Effect Number
nowMs = map (_ * 1000.0) Process.uptime

getArgs :: Effect (Array String)
getArgs = map stripRuntimePrefix Process.argv

stripRuntimePrefix :: Array String -> Array String
stripRuntimePrefix argv = case Array.index argv 0 of
  Nothing -> []
  Just a0 ->
    let rest = Array.drop 1 argv
    in case Array.index rest 0 of
      Just a1 | isEntrypointArg a0 a1 -> Array.drop 1 rest
      _ -> rest
  where
  isEntrypointArg a0 a1 =
    let
      a1Lower = String.toLower a1
    in
      a1 == a0
        || hasSuffix ".mjs" a1Lower
        || hasSuffix ".js" a1Lower
        || hasSuffix ".cjs" a1Lower

hasSuffix :: String -> String -> Boolean
hasSuffix suf s =
  let
    n = SCU.length s
    m = SCU.length suf
  in
    n >= m && SCU.drop (n - m) s == suf
