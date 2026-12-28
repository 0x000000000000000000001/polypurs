module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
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
import Node.Buffer.Immutable as Buf
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)
import PostCSS
  ( benchTransform
  , formatSyntaxError
  , parse
  , roundtrip
  , stringify
  )
import PostCSS.SelfTest (runSelftest)

findCommandArgs :: Array String -> Array String
findCommandArgs args = go 0
  where
  len = Array.length args
  isCmd s =
    s == "selftest"
      || s == "roundtrip"
      || s == "transform"
      || s == "batch-roundtrip"
      || s == "batch-transform"
      || s == "check-error"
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
    [ "selftest" ] -> runSelftest
    [ "roundtrip", path ] -> runRoundtrip path
    [ "transform", path ] -> runTransform path
    [ "batch-roundtrip", manifestPath ] -> runBatch false manifestPath
    [ "batch-transform", manifestPath ] -> runBatch true manifestPath
    [ "check-error", path ] -> runCheckError path
    [ "bench", path, itersStr ] -> runBench path itersStr
    [ "bench", path ] -> runBench path "20"
    _ -> do
      Console.error "Usage: purs-postcss <selftest|roundtrip|transform|batch-roundtrip|batch-transform|check-error|bench> [path] [iters]"
      Process.exit' 2

runRoundtrip :: String -> Effect Unit
runRoundtrip path = do
  css <- FS.readTextFile UTF8 path
  case roundtrip css of
    Left err -> do
      Console.error (formatSyntaxError err)
      Process.exit' 1
    Right out ->
      Console.log out

runTransform :: String -> Effect Unit
runTransform path = do
  css <- FS.readTextFile UTF8 path
  case parse css of
    Left err -> do
      Console.error (formatSyntaxError err)
      Process.exit' 1
    Right root ->
      let res = benchTransform root
      in Console.log (stringify res.root)

runCheckError :: String -> Effect Unit
runCheckError path = do
  css <- FS.readTextFile UTF8 path
  case parse css of
    Left err -> Console.log ("ERR\t" <> formatSyntaxError err)
    Right _ -> Console.log "OK"

-- | Process a manifest of CSS file paths and write outputs to companion `.out` paths
-- | (tab-separated `<inPath>\t<outPath>` per line) so exact byte-for-byte comparison
-- | works without stdout newline/encoding ambiguity.
runBatch :: Boolean -> String -> Effect Unit
runBatch doTransform manifestPath = do
  txt <- FS.readTextFile UTF8 manifestPath
  let lines = Array.filter (\l -> l /= "") (String.split (Pattern "\n") txt)
  forE 0 (Array.length lines) \i ->
    case Array.index lines i of
      Nothing -> pure unit
      Just line ->
        case String.split (Pattern "\t") line of
          [ inPath, outPath ] -> do
            css <- FS.readTextFile UTF8 inPath
            let
              res =
                if doTransform then
                  case parse css of
                    Left err -> Left err
                    Right root -> Right (stringify (benchTransform root).root)
                else
                  roundtrip css
            case res of
              Left err -> Console.log ("ERR\t" <> inPath <> "\t" <> formatSyntaxError err)
              Right out -> do
                FS.writeTextFile UTF8 outPath out
                Console.log ("OK\t" <> inPath <> "\t" <> show (SCU.length out))
          _ -> pure unit

-- | Compute a deterministic Adler-style rolling checksum over UTF-8 bytes
-- | staying strictly within signed 31-bit Int range across JS, Go, and Rust.
checksumUtf8 :: String -> Int
checksumUtf8 s =
  let
    bytes = Buf.toArray (Buf.fromString s UTF8)
    n = Array.length bytes
  in
    ST.run do
      s1Ref <- STRef.new 1
      s2Ref <- STRef.new 0
      ST.for 0 n \i -> do
        s1 <- STRef.read s1Ref
        s2 <- STRef.read s2Ref
        let
          b = unsafePartial (Array.unsafeIndex bytes i)
          s1' = (s1 + b) `mod` 32749
          s2' = (s2 + s1') `mod` 32749
        void (STRef.write s1' s1Ref)
        void (STRef.write s2' s2Ref)
      s1 <- STRef.read s1Ref
      s2 <- STRef.read s2Ref
      pure (s2 * 32768 + s1)

runBench :: String -> String -> Effect Unit
runBench path itersStr = do
  css <- FS.readTextFile UTF8 path
  let iters = max 1 (fromMaybe 20 (Int.fromString itersStr))
  -- Warmup iteration + capture exact stats & checksum
  case parse css of
    Left err -> do
      Console.error (formatSyntaxError err)
      Process.exit' 1
    Right warmRoot -> do
      let
        warmRes = benchTransform warmRoot
        warmOut = stringify warmRes.root
        outLen = SCU.length warmOut
        csum = checksumUtf8 warmOut
      Milliseconds t0 <- unInstant <$> Now.now
      case benchLoop iters css 0 of
        Left err -> do
          Console.error (formatSyntaxError err)
          Process.exit' 1
        Right totalLen -> do
          Milliseconds t1 <- unInstant <$> Now.now
          let
            totalMs = t1 - t0
            perIter = totalMs / Int.toNumber iters
          Console.log
            ( "OK iters=" <> show iters
                <> " out_len=" <> show outLen
                <> " total_chars=" <> show totalLen
                <> " checksum=" <> show csum
                <> " rules=" <> show warmRes.rules
                <> " atrules=" <> show warmRes.atRules
                <> " decls=" <> show warmRes.decls
                <> " important=" <> show warmRes.importantDecls
                <> " comments_removed=" <> show warmRes.commentsRemoved
                <> " prefixed=" <> show warmRes.prefixedAdded
                <> " total_ms=" <> show totalMs
                <> " per_iter_ms=" <> show perIter
            )
  where
  benchLoop n css acc
    | n <= 0 = Right acc
    | otherwise =
        case parse css of
          Left err -> Left err
          Right root ->
            let
              res = benchTransform root
              out = stringify res.root
            in
              benchLoop (n - 1) css (acc + SCU.length out)
