module Codec.Deflate.Checksum
  ( crc32Table
  , crc32
  , crc32Clean
  , crc32Update
  , crc32Slice
  , adler32
  , adler32Update
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Int.Bits ((.&.), (.|.), (.^.), shl, zshr)
import Partial.Unsafe (unsafePartial)

-- | Reflected IEEE 802.3 / ISO 3309 CRC-32 polynomial 0xEDB88320 as signed 32-bit Int.
crcPoly :: Int
crcPoly = -306674912

-- | Precomputed 256-entry CRC-32 lookup table (slice 0).
crc32Table :: Array Int
crc32Table = STArray.run do
  arr <- STArray.unsafeThaw (Array.replicate 256 0)
  ST.for 0 256 \n -> do
    cRef <- STRef.new n
    ST.for 0 8 \_ -> do
      c <- STRef.read cRef
      let next = if (c .&. 1) /= 0 then (c `zshr` 1) .^. crcPoly else c `zshr` 1
      void (STRef.write next cRef)
    cFinal <- STRef.read cRef
    unsafePartial (STArrayPartial.poke n cFinal arr)
  pure arr

-- | Packed 2048-entry slice-by-8 table (T0 at 0..255 through T7 at 1792..2047).
-- | Packing all 8 slices into a single Array Int ensures AOT backends hoist both `bytes`
-- | and `tbl8` as raw unboxed slices inside `crc32Loop8`.
crc32Tables8 :: Array Int
crc32Tables8 = STArray.run do
  let t0 = crc32Table
  arr <- STArray.unsafeThaw (Array.replicate 2048 0)
  ST.for 0 256 \n ->
    unsafePartial (STArrayPartial.poke n (unsafePartial (Array.unsafeIndex t0 n)) arr)
  ST.for 1 8 \k -> do
    let prevOff = (k - 1) `shl` 8
    let curOff = k `shl` 8
    ST.for 0 256 \n -> do
      p <- unsafePartial (STArrayPartial.peek (prevOff + n) arr)
      let next = (unsafePartial (Array.unsafeIndex t0 (p .&. 255))) .^. (p `zshr` 8)
      unsafePartial (STArrayPartial.poke (curOff + n) next arr)
  pure arr

crc32Loop8 :: Array Int -> Array Int -> Int -> Int -> Int -> Int
crc32Loop8 bytes tbl8 i hi crc
  | i + 8 <= hi =
      let
        b0 = (unsafePartial (Array.unsafeIndex bytes i)) .&. 255
        b1 = (unsafePartial (Array.unsafeIndex bytes (i + 1))) .&. 255
        b2 = (unsafePartial (Array.unsafeIndex bytes (i + 2))) .&. 255
        b3 = (unsafePartial (Array.unsafeIndex bytes (i + 3))) .&. 255
        b4 = (unsafePartial (Array.unsafeIndex bytes (i + 4))) .&. 255
        b5 = (unsafePartial (Array.unsafeIndex bytes (i + 5))) .&. 255
        b6 = (unsafePartial (Array.unsafeIndex bytes (i + 6))) .&. 255
        b7 = (unsafePartial (Array.unsafeIndex bytes (i + 7))) .&. 255
        lo = crc .^. (b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24))
        hiW = b4 .|. (b5 `shl` 8) .|. (b6 `shl` 16) .|. (b7 `shl` 24)
        nextCrc =
          (unsafePartial (Array.unsafeIndex tbl8 (1792 + (lo .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (1536 + ((lo `zshr` 8) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (1280 + ((lo `zshr` 16) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (1024 + (lo `zshr` 24))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (768 + (hiW .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (512 + ((hiW `zshr` 8) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (256 + ((hiW `zshr` 16) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (hiW `zshr` 24)))
      in
        crc32Loop8 bytes tbl8 (i + 8) hi nextCrc
  | i < hi =
      let
        b = (unsafePartial (Array.unsafeIndex bytes i)) .&. 255
        t = unsafePartial (Array.unsafeIndex tbl8 ((crc .^. b) .&. 255))
      in
        crc32Loop8 bytes tbl8 (i + 1) hi (t .^. (crc `zshr` 8))
  | otherwise = crc

crc32Loop8Clean :: Array Int -> Array Int -> Int -> Int -> Int -> Int
crc32Loop8Clean bytes tbl8 i hi crc
  | i + 8 <= hi =
      let
        b0 = unsafePartial (Array.unsafeIndex bytes i)
        b1 = unsafePartial (Array.unsafeIndex bytes (i + 1))
        b2 = unsafePartial (Array.unsafeIndex bytes (i + 2))
        b3 = unsafePartial (Array.unsafeIndex bytes (i + 3))
        b4 = unsafePartial (Array.unsafeIndex bytes (i + 4))
        b5 = unsafePartial (Array.unsafeIndex bytes (i + 5))
        b6 = unsafePartial (Array.unsafeIndex bytes (i + 6))
        b7 = unsafePartial (Array.unsafeIndex bytes (i + 7))
        lo = crc .^. (b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24))
        hiW = b4 .|. (b5 `shl` 8) .|. (b6 `shl` 16) .|. (b7 `shl` 24)
        nextCrc =
          (unsafePartial (Array.unsafeIndex tbl8 (1792 + (lo .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (1536 + ((lo `zshr` 8) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (1280 + ((lo `zshr` 16) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (1024 + (lo `zshr` 24))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (768 + (hiW .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (512 + ((hiW `zshr` 8) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (256 + ((hiW `zshr` 16) .&. 255))))
            .^. (unsafePartial (Array.unsafeIndex tbl8 (hiW `zshr` 24)))
      in
        crc32Loop8Clean bytes tbl8 (i + 8) hi nextCrc
  | i < hi =
      let
        b = unsafePartial (Array.unsafeIndex bytes i)
        t = unsafePartial (Array.unsafeIndex tbl8 ((crc .^. b) .&. 255))
      in
        crc32Loop8Clean bytes tbl8 (i + 1) hi (t .^. (crc `zshr` 8))
  | otherwise = crc

-- | Update a running CRC-32 (pass 0 initially) over a slice [start, end) of bytes.
crc32Slice :: Int -> Array Int -> Int -> Int -> Int
crc32Slice initCrc bytes start end =
  let
    n = Array.length bytes
    lo = if start < 0 then 0 else if start > n then n else start
    hi = if end < lo then lo else if end > n then n else end
    finalCrc = crc32Loop8 bytes crc32Tables8 lo hi (initCrc .^. (-1))
  in
    finalCrc .^. (-1)

-- | Fast CRC-32 for byte arrays already guaranteed to contain values in 0..255.
crc32Clean :: Array Int -> Int
crc32Clean bytes =
  (crc32Loop8Clean bytes crc32Tables8 0 (Array.length bytes) (-1)) .^. (-1)

-- | Update a running CRC-32 (pass 0 initially) over all bytes in the array.
crc32Update :: Int -> Array Int -> Int
crc32Update initCrc bytes = crc32Slice initCrc bytes 0 (Array.length bytes)

-- | Compute the ISO 3309 / gzip CRC-32 of a byte array (as canonical signed 32-bit Int).
crc32 :: Array Int -> Int
crc32 bytes = crc32Slice 0 bytes 0 (Array.length bytes)

-- | RFC 1950 Adler-32 modulus (largest prime smaller than 65536).
adlerBase :: Int
adlerBase = 65521

-- | Chunk size chosen so signed 32-bit Int never overflows before modulo reduction:
-- | max s2 <= 65520 + 2048*65520 + (2048*2049/2)*255 = 669,289,920 < 2,147,483,647.
adlerChunk :: Int
adlerChunk = 2048

-- | Process one chunk [i, endPos) with 4x unrolling and return packed ((s2 % 65521) << 16) | (s1 % 65521).
-- | Strictly self-tail-recursive (O(1) stack depth on all backends).
adlerChunkLoop :: Array Int -> Int -> Int -> Int -> Int -> Int
adlerChunkLoop bytes i endPos s1 s2
  | i + 4 <= endPos =
      let
        b0 = (unsafePartial (Array.unsafeIndex bytes i)) .&. 255
        s1_1 = s1 + b0
        s2_1 = s2 + s1_1
        b1 = (unsafePartial (Array.unsafeIndex bytes (i + 1))) .&. 255
        s1_2 = s1_1 + b1
        s2_2 = s2_1 + s1_2
        b2 = (unsafePartial (Array.unsafeIndex bytes (i + 2))) .&. 255
        s1_3 = s1_2 + b2
        s2_3 = s2_2 + s1_3
        b3 = (unsafePartial (Array.unsafeIndex bytes (i + 3))) .&. 255
        s1_4 = s1_3 + b3
        s2_4 = s2_3 + s1_4
      in
        adlerChunkLoop bytes (i + 4) endPos s1_4 s2_4
  | i < endPos =
      let
        b = (unsafePartial (Array.unsafeIndex bytes i)) .&. 255
        s1' = s1 + b
      in
        adlerChunkLoop bytes (i + 1) endPos s1' (s2 + s1')
  | otherwise =
      (((s2 `mod` adlerBase) `shl` 16) .|. (s1 `mod` adlerBase))

adlerOuter :: Array Int -> Int -> Int -> Int -> Int -> Int
adlerOuter bytes n pos s1 s2
  | pos >= n = (s2 `shl` 16) .|. s1
  | otherwise =
      let
        endPos = min n (pos + adlerChunk)
        packed = adlerChunkLoop bytes pos endPos s1 s2
      in
        adlerOuter bytes n endPos (packed .&. 65535) ((packed `zshr` 16) .&. 65535)

-- | Update a running Adler-32 checksum (pass 1 initially) over all bytes in the array.
adler32Update :: Int -> Array Int -> Int
adler32Update initAdler bytes =
  adlerOuter bytes (Array.length bytes) 0 (initAdler .&. 65535) ((initAdler `zshr` 16) .&. 65535)

-- | Compute the RFC 1950 / zlib Adler-32 checksum of a byte array.
adler32 :: Array Int -> Int
adler32 bytes = adler32Update 1 bytes
