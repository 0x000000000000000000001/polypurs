module Codec.Deflate.Zlib
  ( compressZlib
  , compressZlibClean
  , compressZlibWith
  , decompressZlib
  , decompressZlibBounded
  ) where

import Prelude

import Codec.Deflate.BitStream (alignByteWrite, newBitWriter, writeU32BE)
import Codec.Deflate.Checksum (adler32)
import Codec.Deflate.Deflate (deflateIntoBitWriter)
import Codec.Deflate.Inflate (inflateRawFrom, inflateRawFromBounded)
import Codec.Deflate.Tables (normalizeBytes, unsafeIdx)
import Codec.Deflate.Types (BlockMode(..), DeflateError(..), DeflateOptions)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)

-- | Compress bytes into an RFC 1950 (zlib) stream at compression level 0..6.
compressZlib :: Int -> Array Int -> Array Int
compressZlib level input =
  compressZlibWith { level, blockMode: AutoBlock } input

-- | Compress already-normalized (0..255) bytes into a zlib stream without re-scanning.
compressZlibClean :: Int -> Array Int -> Array Int
compressZlibClean level cleanInput =
  compressZlibCleanWith { level, blockMode: AutoBlock } cleanInput

-- | Compress bytes into an RFC 1950 (zlib) stream with explicit options.
compressZlibWith :: DeflateOptions -> Array Int -> Array Int
compressZlibWith opts input =
  compressZlibCleanWith opts (normalizeBytes input)

compressZlibCleanWith :: DeflateOptions -> Array Int -> Array Int
compressZlibCleanWith opts cleanInput =
  let
    lvl = if opts.level < 0 then 0 else if opts.level > 6 then 6 else opts.level
    cmf = 120 -- 0x78: CM=8 (DEFLATE), CINFO=7 (32 KiB window)
    flevel =
      if lvl == 0 then 0
      else if lvl <= 2 then 1
      else if lvl <= 5 then 2
      else 3
    flgBase = flevel `shl` 6
    fcheck = (31 - ((cmf * 256 + flgBase) `mod` 31)) `mod` 31
    flg = flgBase .|. fcheck
    chk = adler32 cleanInput
  in
    ST.run do
      w <- newBitWriter
      void (STArray.push cmf w.out)
      void (STArray.push flg w.out)
      deflateIntoBitWriter w opts cleanInput
      alignByteWrite w
      writeU32BE w chk
      STArray.unsafeFreeze w.out

-- | Decompress an RFC 1950 (zlib) stream, validating header, FCHECK,
-- | Adler-32 checksum, and absence of unexpected trailing data.
decompressZlib :: Array Int -> Either DeflateError (Array Int)
decompressZlib = decompressZlibWithLimit (-1)

-- | Bounded variant of `decompressZlib` that aborts with `OutputLimitExceeded`
-- | as soon as inflated output would exceed `maxBytes` (`maxBytes >= 0`).
decompressZlibBounded :: Int -> Array Int -> Either DeflateError (Array Int)
decompressZlibBounded maxBytes bytes =
  if maxBytes < 0 then
    Left (OutputLimitExceeded { maxBytes, attempted: 0 })
  else
    decompressZlibWithLimit maxBytes bytes

decompressZlibWithLimit :: Int -> Array Int -> Either DeflateError (Array Int)
decompressZlibWithLimit maxBytes bytes =
  let
    n = Array.length bytes
  in
    if n < 6 then
      Left (UnexpectedEOF "zlib stream shorter than 6 bytes")
    else
      let
        cmf = (unsafeIdx bytes 0) .&. 255
        flg = (unsafeIdx bytes 1) .&. 255
        cm = cmf .&. 15
        cinfo = (cmf `zshr` 4) .&. 15
        fdict = (flg `zshr` 5) .&. 1
      in
        if cm /= 8 then
          Left (InvalidHeader ("unsupported zlib compression method: " <> show cm))
        else if cinfo > 7 then
          Left (InvalidHeader ("unsupported zlib window size CINFO=" <> show cinfo))
        else if ((cmf * 256 + flg) `mod` 31) /= 0 then
          Left (InvalidHeader "zlib header FCHECK mismatch")
        else if fdict /= 0 then
          Left (InvalidHeader "zlib preset dictionary (FDICT) not supported")
        else
          let
            inflateRes =
              if maxBytes < 0 then inflateRawFrom bytes 2
              else inflateRawFromBounded maxBytes bytes 2
          in
            case inflateRes of
              Left err -> Left err
              Right res ->
                let
                  rem = n - res.nextOffset
                in
                  if rem < 4 then
                    Left (UnexpectedEOF "zlib missing 4-byte Adler-32 trailer")
                  else if rem > 4 then
                    Left (TrailingData (rem - 4))
                  else
                    let
                      off = res.nextOffset
                      b0 = (unsafeIdx bytes off) .&. 255
                      b1 = (unsafeIdx bytes (off + 1)) .&. 255
                      b2 = (unsafeIdx bytes (off + 2)) .&. 255
                      b3 = (unsafeIdx bytes (off + 3)) .&. 255
                      expected = (b0 `shl` 24) .|. (b1 `shl` 16) .|. (b2 `shl` 8) .|. b3
                      actual = adler32 res.bytes
                    in
                      if expected /= actual then
                        Left (ChecksumMismatch { expected, actual })
                      else
                        Right res.bytes
