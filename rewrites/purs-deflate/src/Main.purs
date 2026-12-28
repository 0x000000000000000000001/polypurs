module Main where

import Prelude

import Codec.Deflate
  ( BlockMode(..)
  , DeflateError
  , Format(..)
  , adler32
  , compressGzipWith
  , compressZlibWith
  , crc32
  , decompressGzip
  , decompressZlib
  , deflateRawWith
  , inflateRaw
  )
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Int.Bits ((.&.), zshr)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Console (log)
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

-- | Pack a Buffer.toArray result into a dense 0..255 Array Int (unboxed Int32Array on AOT backends).
packBytes :: Array Int -> Array Int
packBytes raw = STArray.run do
  let n = Array.length raw
  out <- STArray.new
  ST.for 0 n \i ->
    void (STArray.push ((unsafePartial (Array.unsafeIndex raw i)) .&. 255) out)
  pure out

hex32 :: Int -> String
hex32 v =
  let
    digit d =
      if d == 0 then "0"
      else if d == 1 then "1"
      else if d == 2 then "2"
      else if d == 3 then "3"
      else if d == 4 then "4"
      else if d == 5 then "5"
      else if d == 6 then "6"
      else if d == 7 then "7"
      else if d == 8 then "8"
      else if d == 9 then "9"
      else if d == 10 then "a"
      else if d == 11 then "b"
      else if d == 12 then "c"
      else if d == 13 then "d"
      else if d == 14 then "e"
      else "f"
  in
    digit ((v `zshr` 28) .&. 15)
      <> digit ((v `zshr` 24) .&. 15)
      <> digit ((v `zshr` 20) .&. 15)
      <> digit ((v `zshr` 16) .&. 15)
      <> digit ((v `zshr` 12) .&. 15)
      <> digit ((v `zshr` 8) .&. 15)
      <> digit ((v `zshr` 4) .&. 15)
      <> digit (v .&. 15)

parseFormat :: String -> Maybe Format
parseFormat = case _ of
  "raw" -> Just RawDeflate
  "zlib" -> Just Zlib
  "gzip" -> Just Gzip
  _ -> Nothing

parseLevel :: String -> Maybe Int
parseLevel s =
  case Int.fromString s of
    Just lvl | lvl >= 0 && lvl <= 6 -> Just lvl
    _ -> Nothing

parseIters :: String -> Maybe Int
parseIters s =
  case Int.fromString s of
    Just n | n >= 1 -> Just n
    _ -> Nothing

parseMode :: String -> Maybe BlockMode
parseMode = case _ of
  "auto" -> Just AutoBlock
  "stored" -> Just ForceStored
  "fixed" -> Just ForceFixed
  "dynamic" -> Just ForceDynamic
  _ -> Nothing

hasSuffix :: String -> String -> Boolean
hasSuffix suffix s =
  let
    sLen = SCU.length s
    sufLen = SCU.length suffix
  in
    sLen >= sufLen && SCU.drop (sLen - sufLen) s == suffix

hasPrefix :: String -> String -> Boolean
hasPrefix prefix s =
  SCU.take (SCU.length prefix) s == prefix

pathBasenameLower :: String -> String
pathBasenameLower p =
  let
    parts = String.split (Pattern "/") p
    base = case Array.last parts of
      Just b -> b
      Nothing -> p
  in
    String.toLower base

-- | Drop executable and optional script entrypoint prefix from Process.argv
-- | without skipping unknown user arguments.
-- | Runtime layouts:
-- | - purs-js (`node -e ... -- <args>`): [nodePath, ...args]
-- | - purjs (`node main.mjs <args>`):    [nodePath, script.mjs, ...args]
-- | - gopurs (`./cli-bin <args>`):       [binPath, ...args]
-- | - purust (`./cli-bin <args>`):       [binPath, binPath, ...args]
-- | - phpurs (`php main.mod.php <args>`):[script.php, ...args]
-- | - pypurs (`python3 main.py <args>`): [pythonPath, script.py, ...args]
stripRuntimePrefix :: Array String -> Array String
stripRuntimePrefix argv =
  case Array.index argv 0 of
    Nothing -> []
    Just a0 ->
      let
        rest = Array.drop 1 argv
      in
        case Array.index rest 0 of
          Just a1 | isEntrypointArg a0 a1 -> Array.drop 1 rest
          _ -> rest
  where
  isEntrypointArg a0 a1 =
    let
      execName = pathBasenameLower a0
      a1Lower = String.toLower a1
    in
      a1 == a0
        || (hasPrefix "node" execName && (hasSuffix ".mjs" a1Lower || hasSuffix ".js" a1Lower || hasSuffix ".cjs" a1Lower))
        || (hasPrefix "python" execName && hasSuffix ".py" a1Lower)
        || (hasPrefix "php" execName && hasSuffix ".php" a1Lower)

printUsage :: Effect Unit
printUsage = do
  log "purs-deflate: pure PureScript RFC 1951 (DEFLATE), RFC 1950 (zlib), RFC 1952 (gzip)"
  log "Usage:"
  log "  compress <raw|zlib|gzip> <level 0..6> <inFile> <outFile> [auto|stored|fixed|dynamic]"
  log "  decompress <raw|zlib|gzip> <inFile> <outFile>"
  log "  checksum <inFile>"
  log "  bench <raw|zlib|gzip> <level 0..6> <iters> <inFile>"

-- | Exit immediately with an explicit status code across all 6 backends
-- | (gopurs, phpurs, and pypurs ignore Node.Process.setExitCode on normal return).
exitCode :: Int -> Effect Unit
exitCode code = void (Process.exit' code)

failUsage :: String -> Effect Unit
failUsage msg = do
  log ("ERROR: " <> msg)
  printUsage
  exitCode 2

compressByFormat :: Format -> { level :: Int, blockMode :: BlockMode } -> Array Int -> Array Int
compressByFormat fmt opts bytes = case fmt of
  RawDeflate -> deflateRawWith opts bytes
  Zlib -> compressZlibWith opts bytes
  Gzip -> compressGzipWith opts bytes

decompressByFormat :: Format -> Array Int -> Either DeflateError (Array Int)
decompressByFormat fmt bytes = case fmt of
  RawDeflate -> inflateRaw bytes
  Zlib -> decompressZlib bytes
  Gzip -> decompressGzip bytes

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = stripRuntimePrefix argv
  let argc = Array.length args
  case Array.index args 0 of
    Just "compress" ->
      if argc /= 5 && argc /= 6 then
        failUsage "compress requires 4 or 5 arguments"
      else
        case Array.index args 1, Array.index args 2, Array.index args 3, Array.index args 4 of
          Just fmtStr, Just lvlStr, Just inPath, Just outPath ->
            case parseFormat fmtStr of
              Nothing -> failUsage ("invalid format '" <> fmtStr <> "' (expected raw, zlib, or gzip)")
              Just fmt ->
                case parseLevel lvlStr of
                  Nothing -> failUsage ("invalid level '" <> lvlStr <> "' (expected integer 0..6)")
                  Just level -> do
                    let
                      modeRes =
                        case Array.index args 5 of
                          Nothing -> Right AutoBlock
                          Just modeStr ->
                            case parseMode modeStr of
                              Just m -> Right m
                              Nothing -> Left ("invalid block mode '" <> modeStr <> "' (expected auto, stored, fixed, or dynamic)")
                    case modeRes of
                      Left errMsg -> failUsage errMsg
                      Right mode -> do
                        let opts = { level, blockMode: mode }
                        buf <- FS.readFile inPath
                        bytes <- Buffer.toArray buf
                        let outBytes = compressByFormat fmt opts bytes
                        outBuf <- Buffer.fromArray outBytes
                        FS.writeFile outPath outBuf
                        log ("OK compress fmt=" <> show fmt <> " level=" <> show level <> " in=" <> show (Array.length bytes) <> " out=" <> show (Array.length outBytes) <> " crc32=" <> hex32 (crc32 outBytes))
          _, _, _, _ ->
            failUsage "compress requires 4 or 5 arguments"

    Just "decompress" ->
      if argc /= 4 then
        failUsage "decompress requires 3 arguments"
      else
        case Array.index args 1, Array.index args 2, Array.index args 3 of
          Just fmtStr, Just inPath, Just outPath ->
            case parseFormat fmtStr of
              Nothing -> failUsage ("invalid format '" <> fmtStr <> "' (expected raw, zlib, or gzip)")
              Just fmt -> do
                buf <- FS.readFile inPath
                bytes <- Buffer.toArray buf
                case decompressByFormat fmt bytes of
                  Left err -> do
                    log ("ERROR decompress: " <> show err)
                    exitCode 1
                  Right outBytes -> do
                    outBuf <- Buffer.fromArray outBytes
                    FS.writeFile outPath outBuf
                    log ("OK decompress fmt=" <> show fmt <> " in=" <> show (Array.length bytes) <> " out=" <> show (Array.length outBytes) <> " crc32=" <> hex32 (crc32 outBytes))
          _, _, _ ->
            failUsage "decompress requires 3 arguments"

    Just "checksum" ->
      if argc /= 2 then
        failUsage "checksum requires 1 argument"
      else
        case Array.index args 1 of
          Just inPath -> do
            buf <- FS.readFile inPath
            bytes <- Buffer.toArray buf
            log ("LEN=" <> show (Array.length bytes) <> " CRC32=" <> hex32 (crc32 bytes) <> " ADLER32=" <> hex32 (adler32 bytes))
          Nothing ->
            failUsage "checksum requires 1 argument"

    Just "bench" ->
      if argc /= 5 then
        failUsage "bench requires 4 arguments"
      else
        case Array.index args 1, Array.index args 2, Array.index args 3, Array.index args 4 of
          Just fmtStr, Just lvlStr, Just itersStr, Just inPath ->
            case parseFormat fmtStr of
              Nothing -> failUsage ("invalid format '" <> fmtStr <> "' (expected raw, zlib, or gzip)")
              Just fmt ->
                case parseLevel lvlStr of
                  Nothing -> failUsage ("invalid level '" <> lvlStr <> "' (expected integer 0..6)")
                  Just level ->
                    case parseIters itersStr of
                      Nothing -> failUsage ("invalid iters '" <> itersStr <> "' (expected integer >= 1)")
                      Just iters -> do
                        let opts = { level, blockMode: AutoBlock }
                        buf <- FS.readFile inPath
                        rawBytes <- Buffer.toArray buf
                        let bytes = packBytes rawBytes
                        let expectedCrc = crc32 bytes
                        let expectedLen = Array.length bytes
                        runBenchLoop fmt opts bytes expectedCrc expectedLen iters 0 0
          _, _, _, _ ->
            failUsage "bench requires 4 arguments"

    Just cmd | (cmd == "--help" || cmd == "-h" || cmd == "help") && argc == 1 -> do
      printUsage
      exitCode 0

    Just cmd ->
      failUsage ("unknown subcommand '" <> cmd <> "'")

    Nothing ->
      failUsage "missing subcommand"

runBenchLoop :: Format -> { level :: Int, blockMode :: BlockMode } -> Array Int -> Int -> Int -> Int -> Int -> Int -> Effect Unit
runBenchLoop fmt opts bytes expectedCrc expectedLen iters idx lastOutLen =
  if idx >= iters then
    log ("BENCH_OK fmt=" <> show fmt <> " level=" <> show opts.level <> " iters=" <> show iters <> " in=" <> show expectedLen <> " out=" <> show lastOutLen <> " crc32=" <> hex32 expectedCrc)
  else do
    let
      compressed = compressByFormat fmt opts bytes
      decompressed = decompressByFormat fmt compressed
    case decompressed of
      Left err -> do
        log ("BENCH_ERROR: " <> show err)
        exitCode 1
      Right out ->
        if Array.length out /= expectedLen || crc32 out /= expectedCrc then do
          log "BENCH_ERROR: roundtrip mismatch"
          exitCode 1
        else
          runBenchLoop fmt opts bytes expectedCrc expectedLen iters (idx + 1) (Array.length compressed)
