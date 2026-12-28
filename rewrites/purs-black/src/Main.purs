module Main where

import Prelude

import Black (defaultOptions, formatWith)
import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (fromCharCode, toCharCode)
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Console as Console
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
      "format" -> runFormat rest
      "format-file" -> runFormatFile rest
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
    s == "format"
      || s == "format-file"
      || s == "batch"
      || s == "bench"

usageError :: Effect Unit
usageError = do
  Console.error "Usage: purs-black <format|format-file|batch|bench> ..."
  Process.exit' 2

parseLineLength :: Array String -> Int
parseLineLength args = tailRec go 0
  where
  n = Array.length args
  go i
    | i >= n = Done defaultOptions.lineLength
    | otherwise =
        let a = unsafePartial (Array.unsafeIndex args i)
        in
          if a == "--line-length" || a == "-l" then
            Done (fromMaybe defaultOptions.lineLength (Array.index args (i + 1) >>= Int.fromString))
          else Loop (i + 1)

runFormat :: Array String -> Effect Unit
runFormat rest = case Array.index rest 0 of
  Just inPath -> do
    let ll = parseLineLength rest
    src <- FS.readTextFile UTF8 inPath
    case formatWith { lineLength: ll } src of
      Left err -> do
        Console.error err
        Process.exit' 1
      Right formatted -> Console.log formatted
  Nothing -> usageError

runFormatFile :: Array String -> Effect Unit
runFormatFile rest = case Array.index rest 0, Array.index rest 1 of
  Just inPath, Just outPath -> do
    let ll = parseLineLength rest
    src <- FS.readTextFile UTF8 inPath
    case formatWith { lineLength: ll } src of
      Left err -> do
        Console.error err
        Process.exit' 1
      Right formatted -> FS.writeTextFile UTF8 outPath formatted
  _, _ -> usageError

-- | Batch mode for differential oracle:
-- | Reads a simple record-oriented file produced by test/diff_black.py:
-- | Each record is 3 lines:
-- |   <id>\t<lineLength>\t<codeByteLen>
-- |   <escaped JSON string of code>
-- | Outputs a JSON array of {"id":..., "ok":..., "out":... | "error":...}.
runBatch :: Array String -> Effect Unit
runBatch rest = case Array.index rest 0, Array.index rest 1 of
  Just casesPath, Just outPath -> do
    raw <- FS.readTextFile UTF8 casesPath
    let lines = String.split (String.Pattern "\n") raw
    let n = Array.length lines
    let
      results = ST.run do
        arr <- STArray.new
        iRef <- STRef.new 0
        ST.while (map (\i -> i + 1 < n) (STRef.read iRef)) do
          i <- STRef.read iRef
          let hdr = unsafePartial (Array.unsafeIndex lines i)
          let body = unsafePartial (Array.unsafeIndex lines (i + 1))
          when (CU.length hdr > 0) do
            let parts = String.split (String.Pattern "\t") hdr
            let cid = fromMaybe "" (Array.index parts 0)
            let ll = fromMaybe 88 (Array.index parts 1 >>= Int.fromString)
            case decodeJsonString body of
              Left err ->
                void (STArray.push ("{\"id\":" <> jsonStr cid <> ",\"ok\":false,\"error\":" <> jsonStr err <> "}") arr)
              Right code ->
                case formatWith { lineLength: ll } code of
                  Right out ->
                    void (STArray.push ("{\"id\":" <> jsonStr cid <> ",\"ok\":true,\"out\":" <> jsonStr out <> "}") arr)
                  Left err ->
                    void (STArray.push ("{\"id\":" <> jsonStr cid <> ",\"ok\":false,\"error\":" <> jsonStr err <> "}") arr)
          _ <- STRef.write (i + 2) iRef
          pure unit
        STArray.unsafeFreeze arr
    let outJson = "[" <> String.joinWith "," results <> "]"
    FS.writeTextFile UTF8 outPath outJson
  _, _ -> usageError

runBench :: Array String -> Effect Unit
runBench rest = case Array.index rest 0 of
  Just inPath -> do
    let iters = max 1 (fromMaybe 20 (Array.index rest 1 >>= Int.fromString))
    let ll = parseLineLength rest
    src <- FS.readTextFile UTF8 inPath
    case benchLoop { lineLength: ll } src iters of
      Left err -> do
        Console.error ("Benchmark format failed: " <> err)
        Process.exit' 1
      Right r ->
        Console.log ("BENCH_OK iters=" <> show iters <> " out_len=" <> show r.lastLen <> " checksum=" <> show r.checksum)
  Nothing -> usageError

benchLoop :: { lineLength :: Int } -> String -> Int -> Either String { lastLen :: Int, checksum :: Int }
benchLoop opts src totalIters = go totalIters 0 ""
  where
  go rem totalLen lastOut
    | rem <= 0 =
        let
          olen = CU.length lastOut
          h = quickHash lastOut
          cs = ((totalLen `mod` 10000007) * 31 + h) `mod` 10000007
        in Right { lastLen: olen, checksum: cs }
    | otherwise =
        case formatWith opts src of
          Left err -> Left err
          Right out ->
            let olen = CU.length out
            in go (rem - 1) (totalLen + olen) out

-- | Deterministic 31-bit safe string hash across all PureScript backends.
quickHash :: String -> Int
quickHash s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    go cs len 0 5381
  where
  go cs len i acc
    | i >= len = acc
    | otherwise =
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        in go cs len (i + 1) ((acc * 33 + c) `mod` 10000007)

-- | Decode a JSON string literal (starting and ending with '"').
decodeJsonString :: String -> Either String String
decodeJsonString raw =
  let
    cs = CU.toCharArray raw
    len = Array.length cs
  in
    if len < 2
      || toCharCode (unsafePartial (Array.unsafeIndex cs 0)) /= 0x22
      || toCharCode (unsafePartial (Array.unsafeIndex cs (len - 1))) /= 0x22
    then Left "Invalid JSON string"
    else
      ST.run do
        out <- STArray.new
        let end = len - 1
        rsRef <- STRef.new 1
        iRef <- STRef.new 1
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.while
          ( do
              i <- STRef.read iRef
              e <- STRef.read errRef
              pure (i < end && e == Nothing)
          )
          do
            i <- STRef.read iRef
            let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
            if c == 0x5C && i + 1 < end then do
              rs <- STRef.read rsRef
              when (i > rs) (void (STArray.push (CU.slice rs i raw) out))
              let nc = toCharCode (unsafePartial (Array.unsafeIndex cs (i + 1)))
              case nc of
                0x22 -> do
                  _ <- STArray.push "\"" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x5C -> do
                  _ <- STArray.push "\\" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x2F -> do
                  _ <- STArray.push "/" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x6E -> do
                  _ <- STArray.push "\n" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x72 -> do
                  _ <- STArray.push "\r" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x74 -> do
                  _ <- STArray.push "\t" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x62 -> do
                  _ <- STArray.push "\x08" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x66 -> do
                  _ <- STArray.push "\x0C" out
                  _ <- STRef.write (i + 2) rsRef
                  _ <- STRef.write (i + 2) iRef
                  pure unit
                0x75 ->
                  if i + 5 < end then do
                    let cp = parseHex4 cs (i + 2)
                    case fromCharCode cp of
                      Just ch -> do
                        _ <- STArray.push (CU.singleton ch) out
                        _ <- STRef.write (i + 6) rsRef
                        _ <- STRef.write (i + 6) iRef
                        pure unit
                      Nothing ->
                        do
                          _ <- STRef.write (Just "Bad unicode escape") errRef
                          pure unit
                  else
                    do
                      _ <- STRef.write (Just "Truncated unicode escape") errRef
                      pure unit
                _ -> do
                  _ <- STRef.write (Just "Unknown JSON escape") errRef
                  pure unit
            else
              do
                _ <- STRef.write (i + 1) iRef
                pure unit
        mErr <- STRef.read errRef
        case mErr of
          Just e -> pure (Left e)
          Nothing -> do
            rs <- STRef.read rsRef
            when (end > rs) (void (STArray.push (CU.slice rs end raw) out))
            parts <- STArray.unsafeFreeze out
            pure (Right (String.joinWith "" parts))

parseHex4 :: Array Char -> Int -> Int
parseHex4 cs idx =
  hexVal (toCharCode (unsafePartial (Array.unsafeIndex cs idx))) * 4096
    + hexVal (toCharCode (unsafePartial (Array.unsafeIndex cs (idx + 1)))) * 256
    + hexVal (toCharCode (unsafePartial (Array.unsafeIndex cs (idx + 2)))) * 16
    + hexVal (toCharCode (unsafePartial (Array.unsafeIndex cs (idx + 3))))

hexVal :: Int -> Int
hexVal c
  | c >= 0x30 && c <= 0x39 = c - 0x30
  | c >= 0x41 && c <= 0x46 = c - 0x41 + 10
  | c >= 0x61 && c <= 0x66 = c - 0x61 + 10
  | otherwise = 0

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
            _ <- STRef.write (i + 1) rsRef
            pure unit
      rs <- STRef.read rsRef
      when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) out))
      _ <- STArray.push "\"" out
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

padHex4 :: Int -> String
padHex4 n =
  hexDigit ((n / 4096) `mod` 16)
    <> hexDigit ((n / 256) `mod` 16)
    <> hexDigit ((n / 16) `mod` 16)
    <> hexDigit (n `mod` 16)

hexDigit :: Int -> String
hexDigit d = case d of
  0 -> "0"
  1 -> "1"
  2 -> "2"
  3 -> "3"
  4 -> "4"
  5 -> "5"
  6 -> "6"
  7 -> "7"
  8 -> "8"
  9 -> "9"
  10 -> "a"
  11 -> "b"
  12 -> "c"
  13 -> "d"
  14 -> "e"
  _ -> "f"
