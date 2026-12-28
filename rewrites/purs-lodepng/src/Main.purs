module Main where

import Prelude

import Codec.Deflate.Checksum (crc32, crc32Clean)
import Codec.PNG
  ( EncodeOptions
  , FilterStrategy(..)
  , FilterType(..)
  , InterlaceMethod(..)
  , PngImage
  , defaultEncodeOptions
  , decodePng
  , encodePngWith
  , encodeRGBA8With
  , inspectChunks
  , toRGBA16
  , toRGBA8
  )
import Data.Array as Array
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

parseLevel :: String -> Maybe Int
parseLevel s = case Int.fromString s of
  Just lvl | lvl >= 0 && lvl <= 6 -> Just lvl
  _ -> Nothing

parsePositiveInt :: String -> Maybe Int
parsePositiveInt s = case Int.fromString s of
  Just n | n >= 1 -> Just n
  _ -> Nothing

parseFilterStrategy :: String -> Maybe FilterStrategy
parseFilterStrategy = case _ of
  "auto" -> Just FilterAuto
  "adaptive" -> Just FilterAdaptiveMinSum
  "none" -> Just (FilterFixed FilterNone)
  "sub" -> Just (FilterFixed FilterSub)
  "up" -> Just (FilterFixed FilterUp)
  "avg" -> Just (FilterFixed FilterAverage)
  "average" -> Just (FilterFixed FilterAverage)
  "paeth" -> Just (FilterFixed FilterPaeth)
  _ -> Nothing

parseInterlace :: String -> Maybe InterlaceMethod
parseInterlace = case _ of
  "none" -> Just NoInterlace
  "adam7" -> Just Adam7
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
-- | across purs-js, purjs, gopurs, purust, phpurs, and pypurs.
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

-- | Exit immediately with an explicit status code across all 6 backends.
exitCode :: Int -> Effect Unit
exitCode code = void (Process.exit' code)

printUsage :: Effect Unit
printUsage = do
  log "purs-lodepng: pure zero-FFI PureScript PNG encoder and decoder"
  log "Usage:"
  log "  info <in.png>"
  log "  decode <in.png> <out.rgba8>"
  log "  decode16 <in.png> <out.rgba16>"
  log "  encode <width> <height> <in.rgba8> <out.png> [level 0..6] [auto|adaptive|none|sub|up|avg|paeth] [none|adam7]"
  log "  reencode <in.png> <out.png> [level 0..6] [auto|adaptive|none|sub|up|avg|paeth] [none|adam7]"
  log "  bench <iters> <in.png> [level 0..6] [auto|adaptive|none|sub|up|avg|paeth] [none|adam7]"

failUsage :: String -> Effect Unit
failUsage msg = do
  log ("ERROR: " <> msg)
  printUsage
  exitCode 2

parseOptionalEncodeArgs :: Array String -> Int -> Either String { level :: Int, strat :: FilterStrategy, interlace :: Maybe InterlaceMethod }
parseOptionalEncodeArgs args startIdx = do
  lvl <- case Array.index args startIdx of
    Nothing -> Right 6
    Just s -> case parseLevel s of
      Just v -> Right v
      Nothing -> Left ("invalid level '" <> s <> "' (expected integer 0..6)")
  strat <- case Array.index args (startIdx + 1) of
    Nothing -> Right FilterAuto
    Just s -> case parseFilterStrategy s of
      Just v -> Right v
      Nothing -> Left ("invalid filter strategy '" <> s <> "'")
  inter <- case Array.index args (startIdx + 2) of
    Nothing -> Right Nothing
    Just s -> case parseInterlace s of
      Just v -> Right (Just v)
      Nothing -> Left ("invalid interlace mode '" <> s <> "' (expected none or adam7)")
  Right { level: lvl, strat, interlace: inter }

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = stripRuntimePrefix argv
  let argc = Array.length args
  case Array.index args 0 of
    Just "info" ->
      if argc /= 2 then
        failUsage "info requires 1 argument"
      else
        case Array.index args 1 of
          Just inPath -> do
            buf <- FS.readFile inPath
            bytes <- Buffer.toArray buf
            case inspectChunks bytes, decodePng bytes of
              Right chunks, Right img ->
                case toRGBA8 img of
                  Left err -> do
                    log ("ERROR info: " <> show err)
                    exitCode 1
                  Right rgba -> do
                    let chunkSummary = String.joinWith "," (map (\c -> c.chunkType <> ":" <> show c.length) chunks)
                    log
                      ( "OK info "
                          <> show img.width <> "x" <> show img.height
                          <> " ct=" <> show img.colorType
                          <> " bd=" <> show img.bitDepth
                          <> " interlace=" <> show img.interlace
                          <> " chunks=" <> show (Array.length chunks)
                          <> " [" <> chunkSummary <> "]"
                          <> " rgba_crc32=" <> hex32 (crc32 rgba.pixels)
                      )
              Left err, _ -> do
                log ("ERROR info: " <> show err)
                exitCode 1
              _, Left err -> do
                log ("ERROR info: " <> show err)
                exitCode 1
          Nothing -> failUsage "info requires 1 argument"

    Just "decode" ->
      if argc /= 3 then
        failUsage "decode requires 2 arguments"
      else
        case Array.index args 1, Array.index args 2 of
          Just inPath, Just outPath -> do
            buf <- FS.readFile inPath
            bytes <- Buffer.toArray buf
            case decodePng bytes of
              Left err -> do
                log ("ERROR decode: " <> show err)
                exitCode 1
              Right img ->
                case toRGBA8 img of
                  Left err -> do
                    log ("ERROR decode: " <> show err)
                    exitCode 1
                  Right rgba -> do
                    outBuf <- Buffer.fromArray rgba.pixels
                    FS.writeFile outPath outBuf
                    log
                      ( "OK decode "
                          <> show img.width <> "x" <> show img.height
                          <> " ct=" <> show img.colorType
                          <> " bd=" <> show img.bitDepth
                          <> " interlace=" <> show img.interlace
                          <> " out=" <> show (Array.length rgba.pixels)
                          <> " crc32=" <> hex32 (crc32 rgba.pixels)
                      )
          _, _ -> failUsage "decode requires 2 arguments"

    Just "decode16" ->
      if argc /= 3 then
        failUsage "decode16 requires 2 arguments"
      else
        case Array.index args 1, Array.index args 2 of
          Just inPath, Just outPath -> do
            buf <- FS.readFile inPath
            bytes <- Buffer.toArray buf
            case decodePng bytes of
              Left err -> do
                log ("ERROR decode16: " <> show err)
                exitCode 1
              Right img ->
                case toRGBA16 img of
                  Left err -> do
                    log ("ERROR decode16: " <> show err)
                    exitCode 1
                  Right rgba -> do
                    outBuf <- Buffer.fromArray rgba.pixels
                    FS.writeFile outPath outBuf
                    log
                      ( "OK decode16 "
                          <> show img.width <> "x" <> show img.height
                          <> " ct=" <> show img.colorType
                          <> " bd=" <> show img.bitDepth
                          <> " interlace=" <> show img.interlace
                          <> " out=" <> show (Array.length rgba.pixels)
                          <> " crc32=" <> hex32 (crc32 rgba.pixels)
                      )
          _, _ -> failUsage "decode16 requires 2 arguments"

    Just "encode" ->
      if argc < 5 || argc > 8 then
        failUsage "encode requires 4 to 7 arguments"
      else
        case Array.index args 1, Array.index args 2, Array.index args 3, Array.index args 4 of
          Just wStr, Just hStr, Just inPath, Just outPath ->
            case parsePositiveInt wStr, parsePositiveInt hStr of
              Just w, Just h ->
                case parseOptionalEncodeArgs args 5 of
                  Left errMsg -> failUsage errMsg
                  Right parsed -> do
                    let
                      opts = defaultEncodeOptions
                        { compressionLevel = parsed.level
                        , filterStrategy = parsed.strat
                        , interlace = case parsed.interlace of
                            Just im -> im
                            Nothing -> NoInterlace
                        }
                    buf <- FS.readFile inPath
                    raw <- Buffer.toArray buf
                    case encodeRGBA8With opts w h raw of
                      Left err -> do
                        log ("ERROR encode: " <> show err)
                        exitCode 1
                      Right pngBytes -> do
                        outBuf <- Buffer.fromArray pngBytes
                        FS.writeFile outPath outBuf
                        log
                          ( "OK encode "
                              <> show w <> "x" <> show h
                              <> " level=" <> show opts.compressionLevel
                              <> " filter=" <> show opts.filterStrategy
                              <> " interlace=" <> show opts.interlace
                              <> " out=" <> show (Array.length pngBytes)
                              <> " crc32=" <> hex32 (crc32 pngBytes)
                          )
              _, _ -> failUsage "invalid width or height (expected positive integers)"
          _, _, _, _ -> failUsage "encode requires 4 to 7 arguments"

    Just "reencode" ->
      if argc < 3 || argc > 6 then
        failUsage "reencode requires 2 to 5 arguments"
      else
        case Array.index args 1, Array.index args 2 of
          Just inPath, Just outPath ->
            case parseOptionalEncodeArgs args 3 of
              Left errMsg -> failUsage errMsg
              Right parsed -> do
                buf <- FS.readFile inPath
                inBytes <- Buffer.toArray buf
                case decodePng inBytes of
                  Left err -> do
                    log ("ERROR reencode decode: " <> show err)
                    exitCode 1
                  Right img -> do
                    let
                      opts = defaultEncodeOptions
                        { compressionLevel = parsed.level
                        , filterStrategy = parsed.strat
                        , interlace = case parsed.interlace of
                            Just im -> im
                            Nothing -> img.interlace
                        }
                    case encodePngWith opts img of
                      Left err -> do
                        log ("ERROR reencode encode: " <> show err)
                        exitCode 1
                      Right pngBytes -> do
                        outBuf <- Buffer.fromArray pngBytes
                        FS.writeFile outPath outBuf
                        log
                          ( "OK reencode "
                              <> show img.width <> "x" <> show img.height
                              <> " ct=" <> show img.colorType
                              <> " bd=" <> show img.bitDepth
                              <> " level=" <> show opts.compressionLevel
                              <> " filter=" <> show opts.filterStrategy
                              <> " interlace=" <> show opts.interlace
                              <> " in=" <> show (Array.length inBytes)
                              <> " out=" <> show (Array.length pngBytes)
                              <> " crc32=" <> hex32 (crc32 pngBytes)
                          )
          _, _ -> failUsage "reencode requires 2 to 5 arguments"

    Just "bench" ->
      if argc < 3 || argc > 6 then
        failUsage "bench requires 2 to 5 arguments"
      else
        case Array.index args 1, Array.index args 2 of
          Just itersStr, Just inPath ->
            case parsePositiveInt itersStr of
              Nothing -> failUsage ("invalid iters '" <> itersStr <> "' (expected integer >= 1)")
              Just iters ->
                case parseOptionalEncodeArgs args 3 of
                  Left errMsg -> failUsage errMsg
                  Right parsed -> do
                    buf <- FS.readFile inPath
                    inBytes <- Buffer.toArray buf
                    case decodePng inBytes of
                      Left err -> do
                        log ("ERROR bench decode: " <> show err)
                        exitCode 1
                      Right initImg -> do
                        let expectedDataCrc = crc32 initImg.data
                        let expectedDataLen = Array.length initImg.data
                        let
                          opts = defaultEncodeOptions
                            { compressionLevel = parsed.level
                            , filterStrategy = parsed.strat
                            , interlace = case parsed.interlace of
                                Just im -> im
                                Nothing -> initImg.interlace
                            }
                        t0 <- Process.uptime
                        runBenchLoop opts initImg expectedDataCrc expectedDataLen iters 0 0 t0
          _, _ -> failUsage "bench requires 2 to 5 arguments"

    Just cmd | (cmd == "--help" || cmd == "-h" || cmd == "help") && argc == 1 -> do
      printUsage
      exitCode 0

    Just cmd ->
      failUsage ("unknown subcommand '" <> cmd <> "'")

    Nothing ->
      failUsage "missing subcommand"

runBenchLoop
  :: EncodeOptions
  -> PngImage
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Number
  -> Effect Unit
runBenchLoop opts img expectedCrc expectedLen iters idx lastOutLen startSec =
  if idx >= iters then do
    endSec <- Process.uptime
    let elapsedMs = if endSec > startSec then (endSec - startSec) * 1000.0 else 0.0
    log
      ( "BENCH_OK "
          <> show img.width <> "x" <> show img.height
          <> " level=" <> show opts.compressionLevel
          <> " iters=" <> show iters
          <> " raw=" <> show expectedLen
          <> " png=" <> show lastOutLen
          <> " loop_ms=" <> show elapsedMs
          <> " crc32=" <> hex32 expectedCrc
      )
  else
    case encodePngWith opts img of
      Left err -> do
        log ("BENCH_ERROR encode: " <> show err)
        exitCode 1
      Right encoded ->
        case decodePng encoded of
          Left err -> do
            log ("BENCH_ERROR decode: " <> show err)
            exitCode 1
          Right decoded ->
            if Array.length decoded.data /= expectedLen || crc32Clean decoded.data /= expectedCrc then do
              log "BENCH_ERROR: roundtrip mismatch"
              exitCode 1
            else
              runBenchLoop opts img expectedCrc expectedLen iters (idx + 1) (Array.length encoded) startSec
