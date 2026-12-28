module Codec.Deflate.Tables
  ( lengthBase
  , lengthExtra
  , distBase
  , distExtra
  , codeLengthOrder
  , fixedLitLenLengths
  , fixedDistLengths
  , lengthCodeTable
  , distCodeLowTable
  , distCodeHighTable
  , distCodeTable
  , matchEncTable
  , lengthToCode
  , distToCode
  , unsafeIdx
  , normalizeBytes
  , stPeek
  , stPoke
  , newFilledArray
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (fromMaybe)
import Partial.Unsafe (unsafePartial)

-- | Fast unchecked read from an immutable Array Int.
unsafeIdx :: Array Int -> Int -> Int
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Check whether all integers in `arr` already lie in 0..255 (4x unrolled OR-scan).
orScanBytes :: Array Int -> Int -> Int -> Int -> Int
orScanBytes arr i n acc
  | i + 4 <= n =
      let
        a = acc
          .|. unsafeIdx arr i
          .|. unsafeIdx arr (i + 1)
          .|. unsafeIdx arr (i + 2)
          .|. unsafeIdx arr (i + 3)
      in
        orScanBytes arr (i + 4) n a
  | i < n = orScanBytes arr (i + 1) n (acc .|. unsafeIdx arr i)
  | otherwise = acc

-- | Return `arr` zero-copy when every element is already in 0..255; otherwise return a masked copy.
normalizeBytes :: Array Int -> Array Int
normalizeBytes arr =
  let
    n = Array.length arr
  in
    if (orScanBytes arr 0 n 0 .&. (-256)) == 0 then
      arr
    else
      STArray.run do
        out <- STArray.unsafeThaw (Array.replicate n 0)
        ST.for 0 n \i ->
          unsafePartial (STArrayPartial.poke i ((unsafeIdx arr i) .&. 255) out)
        pure out

-- | Fast read from a mutable STArray h Int (uses Data.Array.ST.peek for AOT hoisting).
stPeek :: forall h. Int -> STArray h Int -> ST h Int
stPeek i arr = fromMaybe 0 <$> STArray.peek i arr

-- | Fast write to a mutable STArray h Int (uses Data.Array.ST.poke for AOT hoisting).
stPoke :: forall h. Int -> Int -> STArray h Int -> ST h Unit
stPoke i v arr = void (STArray.poke i v arr)

-- | Allocate an STArray of length n initialized to val.
newFilledArray :: forall h. Int -> Int -> ST h (STArray h Int)
newFilledArray n val = STArray.unsafeThaw (Array.replicate n val)

-- | RFC 1951 Section 3.2.5: Base lengths for symbols 257..285 (index = sym - 257).
lengthBase :: Array Int
lengthBase =
  [ 3, 4, 5, 6, 7, 8, 9, 10
  , 11, 13, 15, 17
  , 19, 23, 27, 31
  , 35, 43, 51, 59
  , 67, 83, 99, 115
  , 131, 163, 195, 227
  , 258
  ]

-- | RFC 1951 Section 3.2.5: Extra bits for length symbols 257..285 (index = sym - 257).
lengthExtra :: Array Int
lengthExtra =
  [ 0, 0, 0, 0, 0, 0, 0, 0
  , 1, 1, 1, 1
  , 2, 2, 2, 2
  , 3, 3, 3, 3
  , 4, 4, 4, 4
  , 5, 5, 5, 5
  , 0
  ]

-- | RFC 1951 Section 3.2.5: Base distances for distance symbols 0..29.
distBase :: Array Int
distBase =
  [ 1, 2, 3, 4
  , 5, 7
  , 9, 13
  , 17, 25
  , 33, 49
  , 65, 97
  , 129, 193
  , 257, 385
  , 513, 769
  , 1025, 1537
  , 2049, 3073
  , 4097, 6145
  , 8193, 12289
  , 16385, 24577
  ]

-- | RFC 1951 Section 3.2.5: Extra bits for distance symbols 0..29.
distExtra :: Array Int
distExtra =
  [ 0, 0, 0, 0
  , 1, 1
  , 2, 2
  , 3, 3
  , 4, 4
  , 5, 5
  , 6, 6
  , 7, 7
  , 8, 8
  , 9, 9
  , 10, 10
  , 11, 11
  , 12, 12
  , 13, 13
  ]

-- | RFC 1951 Section 3.2.7: Permutation order for the code-length alphabet (19 entries).
codeLengthOrder :: Array Int
codeLengthOrder =
  [ 16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15 ]

-- | RFC 1951 Section 3.2.6: Fixed Huffman literal/length code lengths (288 entries).
fixedLitLenLengths :: Array Int
fixedLitLenLengths = STArray.run do
  arr <- STArray.new
  ST.for 0 144 \_ -> void (STArray.push 8 arr)
  ST.for 144 256 \_ -> void (STArray.push 9 arr)
  ST.for 256 280 \_ -> void (STArray.push 7 arr)
  ST.for 280 288 \_ -> void (STArray.push 8 arr)
  pure arr

-- | RFC 1951 Section 3.2.6: Fixed Huffman distance code lengths (32 entries, all 5 bits).
fixedDistLengths :: Array Int
fixedDistLengths = STArray.run do
  arr <- STArray.new
  ST.for 0 32 \_ -> void (STArray.push 5 arr)
  pure arr

-- | Precomputed table mapping match length 0..258 to RFC 1951 length code index 0..28
-- | (symbol = code + 257).
lengthCodeTable :: Array Int
lengthCodeTable = STArray.run do
  arr <- STArray.unsafeThaw (Array.replicate 259 0)
  ST.for 0 28 \code -> do
    let base = unsafeIdx lengthBase code
    let nextBase = unsafeIdx lengthBase (code + 1)
    ST.for base nextBase \len ->
      void (STArray.poke len code arr)
  void (STArray.poke 258 28 arr)
  pure arr

-- | Map a valid match length (3..258) to its length code index (0..28, symbol = idx + 257).
lengthToCode :: Int -> Int
lengthToCode len = unsafeIdx lengthCodeTable len

-- | Precomputed table mapping (dist - 1) for dist in 1..256 to distance symbol 0..15.
distCodeLowTable :: Array Int
distCodeLowTable = STArray.run do
  arr <- STArray.unsafeThaw (Array.replicate 256 0)
  ST.for 0 16 \code -> do
    let base = unsafeIdx distBase code
    let nextBase = unsafeIdx distBase (code + 1)
    ST.for base nextBase \d ->
      void (STArray.poke (d - 1) code arr)
  pure arr

-- | Precomputed table mapping ((dist - 1) `zshr` 7) for dist in 257..32768 to distance symbol 16..29.
distCodeHighTable :: Array Int
distCodeHighTable = STArray.run do
  arr <- STArray.unsafeThaw (Array.replicate 256 0)
  ST.for 16 30 \code -> do
    let base = unsafeIdx distBase code
    let nextBase = if code < 29 then unsafeIdx distBase (code + 1) else 32769
    let lo = (base - 1) `zshr` 7
    let hi = (nextBase - 1) `zshr` 7
    ST.for lo hi \slot ->
      void (STArray.poke slot code arr)
  pure arr

-- | Combined 512-entry distance code table:
-- | slots 0..255 map (dist - 1) for dist 1..256;
-- | slots 256..511 map 256 + ((dist - 1) `zshr` 7) for dist 257..32768.
distCodeTable :: Array Int
distCodeTable = STArray.run do
  let loTbl = distCodeLowTable
  let hiTbl = distCodeHighTable
  arr <- STArray.unsafeThaw (Array.replicate 512 0)
  ST.for 0 256 \i -> do
    unsafePartial (STArrayPartial.poke i (unsafeIdx loTbl i) arr)
    unsafePartial (STArrayPartial.poke (256 + i) (unsafeIdx hiTbl i) arr)
  pure arr

-- | Unified 801-entry match encoding table so writeEncodedTokens fits all lookup tables
-- | within 3 hoisted immutable arrays:
-- | - [0..258]:   (lCode << 8) | (lExBits << 5) | (mLen - lBase)
-- | - [259..514]: distCodeLow (dCode for dist 1..256 at 259 + (dist - 1))
-- | - [515..770]: distCodeHigh (dCode for dist 257..32768 at 515 + ((dist - 1) >>> 7))
-- | - [771..800]: (dExBits << 16) | dBase (at 771 + dCode)
matchEncTable :: Array Int
matchEncTable = STArray.run do
  let lCodeTbl = lengthCodeTable
  let lExTbl = lengthExtra
  let lBaseTbl = lengthBase
  let dLowTbl = distCodeLowTable
  let dHighTbl = distCodeHighTable
  let dExTbl = distExtra
  let dBaseTbl = distBase
  arr <- STArray.unsafeThaw (Array.replicate 801 0)
  ST.for 3 259 \mLen -> do
    let lCode = unsafeIdx lCodeTbl mLen
    let lExBits = unsafeIdx lExTbl lCode
    let lExVal = mLen - unsafeIdx lBaseTbl lCode
    unsafePartial (STArrayPartial.poke mLen ((lCode `shl` 8) .|. (lExBits `shl` 5) .|. lExVal) arr)
  ST.for 0 256 \i -> do
    unsafePartial (STArrayPartial.poke (259 + i) (unsafeIdx dLowTbl i) arr)
    unsafePartial (STArrayPartial.poke (515 + i) (unsafeIdx dHighTbl i) arr)
  ST.for 0 30 \dCode -> do
    let dExBits = unsafeIdx dExTbl dCode
    let dBase = unsafeIdx dBaseTbl dCode
    unsafePartial (STArrayPartial.poke (771 + dCode) ((dExBits `shl` 16) .|. dBase) arr)
  pure arr

-- | Map a valid match distance (1..32768) to its RFC 1951 distance symbol (0..29) in O(1).
distToCode :: Int -> Int
distToCode dist =
  if dist <= 256 then
    unsafeIdx distCodeLowTable (dist - 1)
  else
    unsafeIdx distCodeHighTable ((dist - 1) `zshr` 7)
