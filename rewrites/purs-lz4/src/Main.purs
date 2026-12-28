module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Int.Bits (shl, xor, zshr, (.&.), (.|.))
import Data.LZ4 (BlockMaxSize(..), FrameOptions, compressBlock, compressBlockHC, decompressBlock, decompressFrame, defaultFrameOptions)
import Data.LZ4.Bits (add32, mul32, u32ToHex, unsafeByteAt)
import Data.LZ4.Frame (compressFrameWithClean)
import Data.LZ4.XXHash32 (xxh32Clean)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (log)
import Node.Buffer as Buffer
import Node.FS.Sync as FS
import Node.Process as Process

hasSuffix :: String -> String -> Boolean
hasSuffix suf s =
  let
    n = SCU.length s
    m = SCU.length suf
  in
    n >= m && SCU.drop (n - m) s == suf

-- | Extract user arguments cleanly across backends whose Node.Process.argv
-- | conventions differ (Node/purjs/purust/pypurs include 2 leading entries,
-- | while gopurs/phpurs include 1).
extractCommandArgs :: Array String -> Array String
extractCommandArgs argv =
  let
    isCmd s = case s of
      "compress" -> true
      "decompress" -> true
      "compress-block" -> true
      "decompress-block" -> true
      "xxh32" -> true
      "bench" -> true
      "help" -> true
      "--help" -> true
      "-h" -> true
      _ -> false
    a1 = Array.drop 1 argv
    a2 = Array.drop 2 argv
  in
    case Array.head a1 of
      Just s | isCmd s -> a1
      _ -> case Array.head a2 of
        Just s | isCmd s -> a2
        _ ->
          case Array.index argv 0, Array.index argv 1 of
            Just p0, Just p1 ->
              if p0 == p1
                || hasSuffix ".js" p1
                || hasSuffix ".mjs" p1
                || hasSuffix ".cjs" p1
                || hasSuffix ".py" p1 then a2
              else a1
            _, _ -> a1

parseDecDigit :: Char -> Maybe Int
parseDecDigit = case _ of
  '0' -> Just 0
  '1' -> Just 1
  '2' -> Just 2
  '3' -> Just 3
  '4' -> Just 4
  '5' -> Just 5
  '6' -> Just 6
  '7' -> Just 7
  '8' -> Just 8
  '9' -> Just 9
  _ -> Nothing

parseHexDigit :: Char -> Maybe Int
parseHexDigit = case _ of
  '0' -> Just 0
  '1' -> Just 1
  '2' -> Just 2
  '3' -> Just 3
  '4' -> Just 4
  '5' -> Just 5
  '6' -> Just 6
  '7' -> Just 7
  '8' -> Just 8
  '9' -> Just 9
  'a' -> Just 10
  'b' -> Just 11
  'c' -> Just 12
  'd' -> Just 13
  'e' -> Just 14
  'f' -> Just 15
  'A' -> Just 10
  'B' -> Just 11
  'C' -> Just 12
  'D' -> Just 13
  'E' -> Just 14
  'F' -> Just 15
  _ -> Nothing

-- | Parse a 32-bit seed from signed decimal (-2147483648..2147483647),
-- | unsigned decimal (0..4294967295), or 0x-prefixed unsigned hex (0x0..0xFFFFFFFF).
parseSeedU32 :: String -> Maybe Int
parseSeedU32 s =
  case Int.fromString s of
    Just v -> Just v
    Nothing ->
      let
        prefix = SCU.take 2 s
      in
        if prefix == "0x" || prefix == "0X" then
          let
            digits = SCU.toCharArray (SCU.drop 2 s)
            n = Array.length digits
          in
            if n == 0 || n > 8 then Nothing
            else
              let
                go idx acc
                  | idx >= n = Just acc
                  | otherwise = case Array.index digits idx >>= parseHexDigit of
                      Nothing -> Nothing
                      Just d -> go (idx + 1) ((acc `shl` 4) .|. d)
              in
                go 0 0
        else
          let
            digits = SCU.toCharArray s
            n = Array.length digits
          in
            if n == 0 then Nothing
            else
              let
                go idx acc
                  | idx >= n = Just acc
                  | otherwise = case Array.index digits idx >>= parseDecDigit of
                      Nothing -> Nothing
                      Just d ->
                        if acc < 0 || acc > 429496729 || (acc == 429496729 && d > 5) then
                          Nothing
                        else
                          go (idx + 1) (add32 (mul32 acc 10) d)
              in
                go 0 0

parseBlockFlags :: Array String -> Either String Int
parseBlockFlags flags = case Array.uncons flags of
  Nothing -> Right 1
  Just { head: "--hc", tail: rest } -> case Array.uncons rest of
    Nothing -> Right 9
    Just { head: val, tail: extra } ->
      if not (Array.null extra) then
        Left ("unexpected argument: " <> fromMaybe "" (Array.head extra))
      else case Int.fromString val of
        Just lvl -> Right lvl
        Nothing -> Left ("invalid --hc level: " <> val)
  Just { head: other, tail: _ } -> Left ("unknown flag: " <> other)

parseBenchArgs :: Array String -> Either String { sizeKB :: Int, iters :: Int, level :: Int }
parseBenchArgs args =
  if Array.length args > 3 then Left "too many arguments for bench"
  else
    let
      parseOpt idx def label = case Array.index args idx of
        Nothing -> Right def
        Just s -> case Int.fromString s of
          Just v -> Right v
          Nothing -> Left ("invalid " <> label <> ": " <> s)
    in
      do
        sizeKB <- parseOpt 0 256 "size-kb"
        iters <- parseOpt 1 5 "iters"
        level <- parseOpt 2 1 "level"
        if sizeKB < 0 || sizeKB > 1048576 then
          Left ("size-kb must be between 0 and 1048576, got: " <> show sizeKB)
        else if iters < 0 then
          Left ("iters must be non-negative, got: " <> show iters)
        else
          Right { sizeKB, iters, level }

packBytes :: Array Int -> Array Int
packBytes raw = ST.run do
  let n = Array.length raw
  out <- STArray.new
  ST.for 0 n \i ->
    void (STArray.push (unsafeByteAt raw i .&. 0xFF) out)
  STArray.unsafeFreeze out

readBytes :: String -> Effect (Array Int)
readBytes path = do
  buf <- FS.readFile path
  raw <- Buffer.toArray buf
  pure (packBytes raw)

writeBytes :: String -> Array Int -> Effect Unit
writeBytes path bytes = do
  buf <- Buffer.fromArray bytes
  FS.writeFile path buf

parseBlockSize :: String -> Maybe BlockMaxSize
parseBlockSize = case _ of
  "64k" -> Just Block64KB
  "4" -> Just Block64KB
  "256k" -> Just Block256KB
  "5" -> Just Block256KB
  "1m" -> Just Block1MB
  "6" -> Just Block1MB
  "4m" -> Just Block4MB
  "7" -> Just Block4MB
  _ -> Nothing

parseFrameFlags :: Array String -> FrameOptions -> Either String FrameOptions
parseFrameFlags args opts =
  case Array.uncons args of
    Nothing -> Right opts
    Just { head: flag, tail: rest } -> case flag of
      "--dependent" -> parseFrameFlags rest (opts { blockIndependence = false })
      "-BD" -> parseFrameFlags rest (opts { blockIndependence = false })
      "--independent" -> parseFrameFlags rest (opts { blockIndependence = true })
      "-BI" -> parseFrameFlags rest (opts { blockIndependence = true })
      "--block-checksum" -> parseFrameFlags rest (opts { blockChecksum = true })
      "-BX" -> parseFrameFlags rest (opts { blockChecksum = true })
      "--no-content-checksum" -> parseFrameFlags rest (opts { contentChecksum = false })
      "--no-frame-crc" -> parseFrameFlags rest (opts { contentChecksum = false })
      "--content-size" -> parseFrameFlags rest (opts { contentSize = true })
      "--block-size" -> case Array.uncons rest of
        Nothing -> Left "missing argument for --block-size"
        Just { head: val, tail: rest2 } -> case parseBlockSize val of
          Nothing -> Left ("invalid --block-size: " <> val)
          Just bs -> parseFrameFlags rest2 (opts { blockMaxSize = bs })
      "--hc" -> case Array.uncons rest of
        Just { head: val, tail: rest2 } -> case Int.fromString val of
          Just lvl -> parseFrameFlags rest2 (opts { compressionLevel = lvl })
          Nothing -> parseFrameFlags rest (opts { compressionLevel = 9 })
        Nothing -> Right (opts { compressionLevel = 9 })
      other -> Left ("unknown flag: " <> other)

-- | Deterministic mixed benchmark payload generator (semi-compressible text + binary).
genBenchPayload :: Int -> Array Int
genBenchPayload n = ST.run do
  out <- STArray.new
  sRef <- STRef.new 0x12345678
  ST.for 0 n \i -> do
    let m = i .&. 63
    if m < 44 then do
      -- Structured repeating record-like pattern with variation.
      let v = ((i `zshr` 6) * 7 + m * 13) .&. 0x3F
      _ <- STArray.push (32 + v) out
      pure unit
    else do
      -- High-entropy pseudo-random bytes via LCG.
      s <- STRef.read sRef
      let s' = add32 (mul32 s 1664525) 1013904223
      _ <- STRef.write s' sRef
      _ <- STArray.push ((s' `zshr` 24) .&. 0xFF) out
      pure unit
  STArray.unsafeFreeze out

runBench :: Int -> Int -> Int -> Effect Unit
runBench sizeKB iters level = do
  let n = sizeKB * 1024
  let payload = genBenchPayload n
  let opts = defaultFrameOptions { compressionLevel = level }
  let origHash = xxh32Clean 0 payload
  let
    loop :: Int -> Int -> Int -> Effect { compBytes :: Int, accHash :: Int }
    loop k compSum acc
      | k >= iters = pure { compBytes: compSum, accHash: acc }
      | otherwise = do
          let compressed = compressFrameWithClean opts payload
          case decompressFrame compressed of
            Left err -> do
              log ("BENCH ERROR: " <> show err)
              Process.exit' 1
            Right decompressed -> do
              let h = xxh32Clean 0 decompressed
              if h /= origHash || Array.length decompressed /= n then do
                log "BENCH ERROR: roundtrip checksum mismatch"
                Process.exit' 1
              else pure unit
              loop (k + 1) (compSum + Array.length compressed) (acc `xor` h `xor` Array.length compressed)
  res <- loop 0 0 0
  log
    ( "BENCH OK size=" <> show n
        <> " iters=" <> show iters
        <> " level=" <> show level
        <> " compBytes=" <> show res.compBytes
        <> " origXXH32=" <> u32ToHex origHash
        <> " acc=" <> u32ToHex res.accHash
    )

printUsage :: Effect Unit
printUsage = do
  log "purs-lz4: Pure PureScript LZ4 Block + Frame + xxHash32 codec"
  log "Commands:"
  log "  compress <in> <out> [--block-size 64k|256k|1m|4m] [--dependent] [--block-checksum] [--no-content-checksum] [--content-size] [--hc [level]]"
  log "  decompress <in> <out>"
  log "  compress-block <in> <out> [--hc [level]]"
  log "  decompress-block <in> <out> <max-size>"
  log "  xxh32 <seed> <in>"
  log "  bench <size-kb> <iters> [level]"

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = extractCommandArgs argv
  case Array.uncons args of
    Nothing -> printUsage
    Just { head: cmd, tail: rest } -> case cmd of
      "help" -> printUsage
      "--help" -> printUsage
      "-h" -> printUsage

      "compress" -> case Array.index rest 0, Array.index rest 1 of
        Just inPath, Just outPath ->
          case parseFrameFlags (Array.drop 2 rest) defaultFrameOptions of
            Left err -> do
              log ("Error: " <> err)
              Process.exit' 2
            Right opts -> do
              input <- readBytes inPath
              let compressed = compressFrameWithClean opts input
              writeBytes outPath compressed
        _, _ -> do
          log "Usage: compress <in> <out> [flags...]"
          Process.exit' 2

      "decompress" ->
        if Array.length rest /= 2 then do
          log "Usage: decompress <in> <out>"
          Process.exit' 2
        else case Array.index rest 0, Array.index rest 1 of
          Just inPath, Just outPath -> do
            input <- readBytes inPath
            case decompressFrame input of
              Left err -> do
                log ("Decompression failed: " <> show err)
                Process.exit' 1
              Right out -> writeBytes outPath out
          _, _ -> do
            log "Usage: decompress <in> <out>"
            Process.exit' 2

      "compress-block" -> case Array.index rest 0, Array.index rest 1 of
        Just inPath, Just outPath ->
          case parseBlockFlags (Array.drop 2 rest) of
            Left err -> do
              log ("Error: " <> err)
              Process.exit' 2
            Right level -> do
              input <- readBytes inPath
              let compressed = if level <= 2 then compressBlock input else compressBlockHC level input
              writeBytes outPath compressed
        _, _ -> do
          log "Usage: compress-block <in> <out> [--hc [level]]"
          Process.exit' 2

      "decompress-block" ->
        if Array.length rest /= 3 then do
          log "Usage: decompress-block <in> <out> <max-size>"
          Process.exit' 2
        else case Array.index rest 0, Array.index rest 1, Array.index rest 2 >>= Int.fromString of
          Just inPath, Just outPath, Just maxSize -> do
            input <- readBytes inPath
            case decompressBlock maxSize input of
              Left err -> do
                log ("Block decompression failed: " <> show err)
                Process.exit' 1
              Right out -> writeBytes outPath out
          _, _, _ -> do
            log "Usage: decompress-block <in> <out> <max-size>"
            Process.exit' 2

      "xxh32" ->
        if Array.length rest /= 2 then do
          log "Usage: xxh32 <seed> <in>"
          Process.exit' 2
        else case Array.index rest 0 >>= parseSeedU32, Array.index rest 1 of
          Just seed, Just inPath -> do
            input <- readBytes inPath
            log (u32ToHex (xxh32Clean seed input))
          _, _ -> do
            log "Usage: xxh32 <seed> <in>"
            Process.exit' 2

      "bench" -> case parseBenchArgs rest of
        Left err -> do
          log ("Error: " <> err)
          Process.exit' 2
        Right cfg ->
          runBench cfg.sizeKB cfg.iters cfg.level

      other -> do
        log ("Error: unknown command: " <> other)
        printUsage
        Process.exit' 2
