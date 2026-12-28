module Codec.Deflate.Gzip
  ( compressGzip
  , compressGzipWith
  , decompressGzip
  ) where

import Prelude

import Codec.Deflate.BitStream (alignByteWrite, newBitWriter, writeU32LE)
import Codec.Deflate.Checksum (crc32Clean, crc32Slice)
import Codec.Deflate.Deflate (deflateIntoBitWriter)
import Codec.Deflate.Inflate (inflateRawFromHint)
import Codec.Deflate.Tables (normalizeBytes, unsafeIdx)
import Codec.Deflate.Types (BlockMode(..), DeflateError(..), DeflateOptions)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl)

-- | Compress bytes to RFC 1952 (gzip) format at compression level 0..6.
-- | Emits deterministic header (MTIME=0, OS=255) for reproducible outputs.
compressGzip :: Int -> Array Int -> Array Int
compressGzip level input =
  compressGzipWith { level, blockMode: AutoBlock } input

-- | Compress bytes to RFC 1952 (gzip) format with explicit options.
compressGzipWith :: DeflateOptions -> Array Int -> Array Int
compressGzipWith opts input =
  let
    cleanInput = normalizeBytes input
    lvl = if opts.level < 0 then 0 else if opts.level > 6 then 6 else opts.level
    xfl = if lvl >= 6 then 2 else if lvl <= 1 then 4 else 0
    crc = crc32Clean cleanInput
    isize = Array.length cleanInput
  in
    ST.run do
      w <- newBitWriter
      -- RFC 1952 10-byte header: ID1, ID2, CM, FLG, MTIME(4), XFL, OS
      void (STArray.push 31 w.out) -- 0x1F
      void (STArray.push 139 w.out) -- 0x8B
      void (STArray.push 8 w.out) -- CM = DEFLATE
      void (STArray.push 0 w.out) -- FLG = 0
      void (STArray.push 0 w.out) -- MTIME[0..3] = 0
      void (STArray.push 0 w.out)
      void (STArray.push 0 w.out)
      void (STArray.push 0 w.out)
      void (STArray.push xfl w.out)
      void (STArray.push 255 w.out) -- OS = unknown
      deflateIntoBitWriter w opts cleanInput
      alignByteWrite w
      writeU32LE w crc
      writeU32LE w isize
      STArray.unsafeFreeze w.out

-- | Decompress an RFC 1952 (gzip) stream, supporting all optional header fields
-- | (FTEXT, FHCRC, FEXTRA, FNAME, FCOMMENT), verifying CRC32 and ISIZE, and
-- | supporting concatenated multi-member gzip streams.
decompressGzip :: Array Int -> Either DeflateError (Array Int)
decompressGzip bytes =
  let
    n = Array.length bytes
  in
    if n < 18 then
      Left (UnexpectedEOF "gzip stream shorter than 18 bytes")
    else
      case parseGzipMember bytes 0 n of
        Left err -> Left err
        Right first ->
          if first.nextOffset == n then
            Right first.bytes
          else
            ST.run do
              out <- STArray.thaw first.bytes
              offRef <- STRef.new first.nextOffset
              errRef <- STRef.new (Right unit :: Either DeflateError Unit)
              ST.while (do
                off <- STRef.read offRef
                if off >= n then
                  pure false
                else do
                  err <- STRef.read errRef
                  case err of
                    Left _ -> pure false
                    Right _ -> pure true
              ) do
                off <- STRef.read offRef
                case parseGzipMember bytes off n of
                  Left err -> void (STRef.write (Left err) errRef)
                  Right member -> do
                    let mLen = Array.length member.bytes
                    ST.for 0 mLen \i ->
                      void (STArray.push (unsafeIdx member.bytes i) out)
                    void (STRef.write member.nextOffset offRef)
              finalErr <- STRef.read errRef
              case finalErr of
                Left e -> pure (Left e)
                Right _ -> do
                  frozen <- STArray.unsafeFreeze out
                  pure (Right frozen)

-- | Parse and verify one RFC 1952 gzip member starting at `start`.
parseGzipMember
  :: Array Int
  -> Int
  -> Int
  -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
parseGzipMember bytes start n =
  if start + 18 > n then
    Left (UnexpectedEOF "gzip member header truncated")
  else
    let
      id1 = (unsafeIdx bytes start) .&. 255
      id2 = (unsafeIdx bytes (start + 1)) .&. 255
      cm = (unsafeIdx bytes (start + 2)) .&. 255
      flg = (unsafeIdx bytes (start + 3)) .&. 255
    in
      if id1 /= 31 || id2 /= 139 then
        Left (InvalidHeader "gzip magic mismatch (expected 0x1F 0x8B)")
      else if cm /= 8 then
        Left (InvalidHeader ("gzip unsupported compression method: " <> show cm))
      else if (flg .&. 224) /= 0 then
        Left (InvalidHeader ("gzip reserved FLG bits set: " <> show flg))
      else
        case skipGzipOptionalHeaders bytes start (start + 10) n flg of
          Left err -> Left err
          Right payloadStart ->
            let
              rawIsize = if n >= payloadStart + 8 then readU32LEAt bytes (n - 4) else 0
              remIn = n - payloadStart
              maxReasonable =
                let cap32 = if remIn > 524288 then 16777216 else remIn * 32
                in if cap32 < 65536 then 65536 else if cap32 > 16777216 then 16777216 else cap32
              sizeHint = if rawIsize > 0 && rawIsize <= maxReasonable then rawIsize else 0
            in
              case inflateRawFromHint sizeHint bytes payloadStart of
              Left err -> Left err
              Right res ->
                let
                  tOff = res.nextOffset
                in
                  if tOff + 8 > n then
                    Left (UnexpectedEOF "gzip missing 8-byte CRC32+ISIZE trailer")
                  else
                    let
                      expectedCrc = readU32LEAt bytes tOff
                      expectedSize = readU32LEAt bytes (tOff + 4)
                      actualCrc = crc32Clean res.bytes
                      actualSize = (Array.length res.bytes) .|. 0
                    in
                      if expectedCrc /= actualCrc then
                        Left (ChecksumMismatch { expected: expectedCrc, actual: actualCrc })
                      else if expectedSize /= actualSize then
                        Left (LengthMismatch { expected: expectedSize, actual: actualSize })
                      else
                        Right { bytes: res.bytes, nextOffset: tOff + 8 }

readU32LEAt :: Array Int -> Int -> Int
readU32LEAt bytes off =
  let
    b0 = (unsafeIdx bytes off) .&. 255
    b1 = (unsafeIdx bytes (off + 1)) .&. 255
    b2 = (unsafeIdx bytes (off + 2)) .&. 255
    b3 = (unsafeIdx bytes (off + 3)) .&. 255
  in
    b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24)

-- | Advance past optional RFC 1952 fields: FEXTRA (bit 2), FNAME (bit 3),
-- | FCOMMENT (bit 4), and FHCRC (bit 1, verified against CRC32 of header).
skipGzipOptionalHeaders :: Array Int -> Int -> Int -> Int -> Int -> Either DeflateError Int
skipGzipOptionalHeaders bytes memberStart initPos n flg = ST.run do
  posRef <- STRef.new initPos
  errRef <- STRef.new (Right unit :: Either DeflateError Unit)

  -- FEXTRA (bit 2 = 4)
  if (flg .&. 4) /= 0 then do
    pos <- STRef.read posRef
    if pos + 2 > n then
      void (STRef.write (Left (UnexpectedEOF "gzip FEXTRA XLEN")) errRef)
    else do
      let xlen = ((unsafeIdx bytes pos) .&. 255) .|. (((unsafeIdx bytes (pos + 1)) .&. 255) `shl` 8)
      if pos + 2 + xlen > n then
        void (STRef.write (Left (UnexpectedEOF "gzip FEXTRA payload")) errRef)
      else
        void (STRef.write (pos + 2 + xlen) posRef)
  else
    pure unit

  -- FNAME (bit 3 = 8): zero-terminated Latin-1 string
  err1 <- STRef.read errRef
  case err1 of
    Left _ -> pure unit
    Right _ ->
      if (flg .&. 8) /= 0 then
        skipZeroTerminated bytes posRef n "gzip FNAME" errRef
      else
        pure unit

  -- FCOMMENT (bit 4 = 16): zero-terminated Latin-1 string
  err2 <- STRef.read errRef
  case err2 of
    Left _ -> pure unit
    Right _ ->
      if (flg .&. 16) /= 0 then
        skipZeroTerminated bytes posRef n "gzip FCOMMENT" errRef
      else
        pure unit

  -- FHCRC (bit 1 = 2): 2-byte LE CRC16 = low 16 bits of CRC32 over header bytes
  err3 <- STRef.read errRef
  case err3 of
    Left _ -> pure unit
    Right _ ->
      if (flg .&. 2) /= 0 then do
        pos <- STRef.read posRef
        if pos + 2 > n then
          void (STRef.write (Left (UnexpectedEOF "gzip FHCRC")) errRef)
        else do
          let expectedHcrc = ((unsafeIdx bytes pos) .&. 255) .|. (((unsafeIdx bytes (pos + 1)) .&. 255) `shl` 8)
          let actualHcrc = (crc32Slice 0 bytes memberStart pos) .&. 65535
          if expectedHcrc /= actualHcrc then
            void (STRef.write (Left (ChecksumMismatch { expected: expectedHcrc, actual: actualHcrc })) errRef)
          else
            void (STRef.write (pos + 2) posRef)
      else
        pure unit

  finalErr <- STRef.read errRef
  case finalErr of
    Left e -> pure (Left e)
    Right _ -> do
      pos <- STRef.read posRef
      pure (Right pos)

skipZeroTerminated
  :: forall h
   . Array Int
  -> STRef.STRef h Int
  -> Int
  -> String
  -> STRef.STRef h (Either DeflateError Unit)
  -> ST.ST h Unit
skipZeroTerminated bytes posRef n ctx errRef = do
  foundRef <- STRef.new false
  ST.while (do
    found <- STRef.read foundRef
    if found then
      pure false
    else do
      pos <- STRef.read posRef
      pure (pos < n)
  ) do
    pos <- STRef.read posRef
    let b = (unsafeIdx bytes pos) .&. 255
    void (STRef.write (pos + 1) posRef)
    if b == 0 then void (STRef.write true foundRef) else pure unit
  found <- STRef.read foundRef
  if not found then
    void (STRef.write (Left (UnexpectedEOF ctx)) errRef)
  else
    pure unit
