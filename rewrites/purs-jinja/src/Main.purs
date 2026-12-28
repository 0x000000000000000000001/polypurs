module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console as Console
import Jinja (CompiledEnv, JVal(..), compileEnv, mkDict, renderCompiled)
import Jinja.Json (parseJson, parseJsonStringMap)
import Jinja.Value (padHex4)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

main :: Effect Unit
main = do
  rawArgs <- Process.argv
  let args = dropRuntimeArgs rawArgs
  case Array.uncons args of
    Nothing -> usageError
    Just { head: cmd, tail: rest } -> case cmd of
      "render" -> runRender rest
      "render-file" -> runRenderFile rest
      "batch" -> runBatch rest
      "bench" -> runBench rest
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
    s == "render"
      || s == "render-file"
      || s == "batch"
      || s == "bench"

usageError :: Effect Unit
usageError = do
  Console.error "Usage: purs-jinja <render|render-file|batch|bench> ..."
  Process.exit' 2

runRender :: Array String -> Effect Unit
runRender rest = case Array.index rest 0, Array.index rest 1, Array.index rest 2 of
  Just tplPath, Just entry, Just ctxPath -> do
    let autoescape = Array.index rest 3 /= Just "--no-autoescape"
    tplSrc <- FS.readTextFile UTF8 tplPath
    ctxSrc <- FS.readTextFile UTF8 ctxPath
    case compileAndRender autoescape tplSrc entry ctxSrc of
      Left err -> do
        Console.error err
        Process.exit' 1
      Right html -> Console.log html
  _, _, _ -> usageError

runRenderFile :: Array String -> Effect Unit
runRenderFile rest = case Array.index rest 0, Array.index rest 1, Array.index rest 2, Array.index rest 3 of
  Just tplPath, Just entry, Just ctxPath, Just outPath -> do
    let autoescape = Array.index rest 4 /= Just "--no-autoescape"
    tplSrc <- FS.readTextFile UTF8 tplPath
    ctxSrc <- FS.readTextFile UTF8 ctxPath
    case compileAndRender autoescape tplSrc entry ctxSrc of
      Left err -> do
        Console.error err
        Process.exit' 1
      Right html -> FS.writeTextFile UTF8 outPath html
  _, _, _, _ -> usageError

compileAndRender :: Boolean -> String -> String -> String -> Either String String
compileAndRender autoescape tplSrc entry ctxSrc = do
  tplMap <- parseJsonStringMap tplSrc
  ctx <- parseJson ctxSrc
  env <- compileEnv autoescape tplMap
  renderCompiled env entry ctx

runBatch :: Array String -> Effect Unit
runBatch rest = case Array.index rest 0, Array.index rest 1 of
  Just casesPath, Just outPath -> do
    src <- FS.readTextFile UTF8 casesPath
    case parseJson src of
      Left err -> do
        Console.error ("Failed to parse batch JSON: " <> err)
        Process.exit' 1
      Right (JList cases) -> do
        let results = map runOneCase cases
        let outJson = "[" <> String.joinWith "," results <> "]"
        FS.writeTextFile UTF8 outPath outJson
      Right _ -> do
        Console.error "Expected top-level JSON array in batch file"
        Process.exit' 1
  _, _ -> usageError

runOneCase :: JVal -> String
runOneCase = case _ of
  JDict ps _ ->
    let
      cid = case lookupKey "id" ps of
        Just (JString s) -> s
        _ -> ""
      entry = case lookupKey "entry" ps of
        Just (JString s) -> s
        _ -> "main.html"
      autoescape = case lookupKey "autoescape" ps of
        Just (JBool b) -> b
        _ -> true
      ctx = fromMaybe (mkDict []) (lookupKey "context" ps)
      tplRes = case lookupKey "templates" ps of
        Just (JDict tps _) ->
          Array.foldM
            (\m (Tuple k v) -> case v of
              JString s -> Right (Map.insert k s m)
              _ -> Left ("Template '" <> k <> "' must be a string"))
            Map.empty
            tps
        _ -> Left "Missing templates object"
      rendered = do
        tmap <- tplRes
        env <- compileEnv autoescape tmap
        renderCompiled env entry ctx
    in
      case rendered of
        Right html ->
          "{\"id\":" <> jsonStr cid <> ",\"ok\":true,\"html\":" <> jsonStr html <> "}"
        Left err ->
          "{\"id\":" <> jsonStr cid <> ",\"ok\":false,\"error\":" <> jsonStr err <> "}"
  _ -> "{\"id\":\"\",\"ok\":false,\"error\":\"Invalid case object\"}"

lookupKey :: String -> Array (Tuple String JVal) -> Maybe JVal
lookupKey key ps = tailRec go 0
  where
  len = Array.length ps
  go i
    | i >= len = Done Nothing
    | otherwise =
        let Tuple k v = unsafePartial (Array.unsafeIndex ps i)
        in if k == key then Done (Just v) else Loop (i + 1)

jsonStr :: String -> String
jsonStr s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      _ <- STArray.push "\"" out
      rsRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        let
          esc =
            if c == 0x22 then Just "\\\""
            else if c == 0x5C then Just "\\\\"
            else if c == 0x08 then Just "\\b"
            else if c == 0x0C then Just "\\f"
            else if c == 0x0A then Just "\\n"
            else if c == 0x0D then Just "\\r"
            else if c == 0x09 then Just "\\t"
            else if c < 0x20 then Just ("\\u" <> padHex4 c)
            else Nothing
        case esc of
          Nothing -> pure unit
          Just rep -> do
            rs <- STRef.read rsRef
            when (i > rs) (void (STArray.push (CU.slice rs i s) out))
            _ <- STArray.push rep out
            void (STRef.write (i + 1) rsRef)
      rs <- STRef.read rsRef
      when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) out))
      _ <- STArray.push "\"" out
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

runBench :: Array String -> Effect Unit
runBench rest = case Array.index rest 0, Array.index rest 1, Array.index rest 2 of
  Just tplPath, Just entry, Just ctxPath -> do
    let iters = max 1 (fromMaybe 100 (Array.index rest 3 >>= Int.fromString))
    tplSrc <- FS.readTextFile UTF8 tplPath
    ctxSrc <- FS.readTextFile UTF8 ctxPath
    let
      setup = do
        tplMap <- parseJsonStringMap tplSrc
        ctx <- parseJson ctxSrc
        env <- compileEnv true tplMap
        Right { env, ctx }
    case setup of
      Left err -> do
        Console.error ("Benchmark setup failed: " <> err)
        Process.exit' 1
      Right { env, ctx } ->
        case benchLoop env entry ctx iters of
          Left err -> do
            Console.error ("Benchmark render failed: " <> err)
            Process.exit' 1
          Right r ->
            Console.log ("BENCH_OK iters=" <> show iters <> " html_len=" <> show r.lastLen <> " checksum=" <> show r.checksum)
  _, _, _ -> usageError

benchLoop :: CompiledEnv -> String -> JVal -> Int -> Either String { lastLen :: Int, checksum :: Int }
benchLoop env entry ctx totalIters = tailRec go { rem: totalIters, totalLen: 0, lastHtml: "" }
  where
  go { rem, totalLen, lastHtml }
    | rem <= 0 =
        let
          hlen = CU.length lastHtml
          h = quickHash lastHtml
          cs = ((totalLen `mod` 10000007) * 31 + h) `mod` 10000007
        in Done (Right { lastLen: hlen, checksum: cs })
    | otherwise =
        case renderCompiled env entry ctx of
          Left err -> Done (Left err)
          Right html ->
            let hlen = CU.length html
            in Loop { rem: rem - 1, totalLen: totalLen + hlen, lastHtml: html }

-- | Deterministic 31-bit safe string hash across all PureScript backends.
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
