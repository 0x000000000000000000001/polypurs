module Data.LZ4.Bits
  ( toI32
  , add32
  , sub32
  , mul32
  , rotl32
  , unsafeByteAt
  , normalizeBytes
  , unsafeSTPeek
  , unsafeSTPoke
  , readU16LE
  , readU32LE
  , readU16LEClean
  , readU32LEClean
  , pushU16LE
  , pushU32LE
  , pokeU32LE
  , u32ToHex
  , bytesToHex
  , hexToBytes
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Partial.Unsafe (unsafePartial)

-- | Coerce an Int to signed 32-bit wrapping representation across all backends.
toI32 :: Int -> Int
toI32 x = x .|. 0

-- | 32-bit wrapping addition (identical across JS, Go, Rust, PHP, Python).
add32 :: Int -> Int -> Int
add32 a b = (a + b) .|. 0

-- | 32-bit wrapping subtraction (identical across JS, Go, Rust, PHP, Python).
sub32 :: Int -> Int -> Int
sub32 a b = (a - b) .|. 0

-- | Exact 32-bit wrapping multiplication (equivalent to C uint32_t * uint32_t).
-- | Splitting `a` into 16-bit halves keeps `|al * b| <= 65535 * 2^31 < 2^47 < 2^53`
-- | and `ah * bl < 2^32 < 2^53`, guaranteeing exact low 32 bits across all backends
-- | with only 2 multiplications instead of 3.
mul32 :: Int -> Int -> Int
mul32 a b =
  let
    al = a .&. 0xFFFF
    ah = a `zshr` 16
    bl = b .&. 0xFFFF
  in
    ((al * b) + ((ah * bl) `shl` 16)) .|. 0

-- | 32-bit left rotation for r in 1..31.
rotl32 :: Int -> Int -> Int
rotl32 x r = (x `shl` r) .|. (x `zshr` (32 - r))

-- | Unchecked read from an immutable byte array. Caller must guarantee bounds.
unsafeByteAt :: Array Int -> Int -> Int
unsafeByteAt arr i = unsafePartial (Array.unsafeIndex arr i)

-- | 4x unrolled OR-scan checking whether all elements lie in 0..255.
orScanBytes :: Array Int -> Int -> Int -> Int -> Int
orScanBytes arr i n acc
  | i + 4 <= n =
      orScanBytes arr (i + 4) n
        (acc .|. unsafeByteAt arr i .|. unsafeByteAt arr (i + 1) .|. unsafeByteAt arr (i + 2) .|. unsafeByteAt arr (i + 3))
  | i < n = orScanBytes arr (i + 1) n (acc .|. unsafeByteAt arr i)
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
          unsafePartial (STArrayPartial.poke i (unsafeByteAt arr i .&. 0xFF) out)
        pure out

-- | Read from a mutable STArray using Data.Array.ST.Partial.peek.
unsafeSTPeek :: forall h. Int -> STArray h Int -> ST h Int
unsafeSTPeek i arr = unsafePartial (STArrayPartial.peek i arr)

-- | Write to a mutable STArray using Data.Array.ST.Partial.poke.
unsafeSTPoke :: forall h. Int -> Int -> STArray h Int -> ST h Unit
unsafeSTPoke i v arr = unsafePartial (STArrayPartial.poke i v arr)

-- | Read an unsigned 16-bit little-endian integer at offset i.
-- | Caller must guarantee i + 1 < length arr.
readU16LE :: Array Int -> Int -> Int
readU16LE arr i =
  (unsafeByteAt arr i .&. 0xFF)
    .|. ((unsafeByteAt arr (i + 1) .&. 0xFF) `shl` 8)

-- | Read a 32-bit little-endian integer at offset i.
-- | Caller must guarantee i + 3 < length arr.
readU32LE :: Array Int -> Int -> Int
readU32LE arr i =
  (unsafeByteAt arr i .&. 0xFF)
    .|. ((unsafeByteAt arr (i + 1) .&. 0xFF) `shl` 8)
    .|. ((unsafeByteAt arr (i + 2) .&. 0xFF) `shl` 16)
    .|. ((unsafeByteAt arr (i + 3) .&. 0xFF) `shl` 24)

-- | Read an unsigned 16-bit LE integer from an already-normalized (0..255) byte array.
readU16LEClean :: Array Int -> Int -> Int
readU16LEClean arr i =
  unsafeByteAt arr i .|. (unsafeByteAt arr (i + 1) `shl` 8)

-- | Read a 32-bit LE integer from an already-normalized (0..255) byte array.
readU32LEClean :: Array Int -> Int -> Int
readU32LEClean arr i =
  unsafeByteAt arr i
    .|. (unsafeByteAt arr (i + 1) `shl` 8)
    .|. (unsafeByteAt arr (i + 2) `shl` 16)
    .|. (unsafeByteAt arr (i + 3) `shl` 24)

-- | Append a 16-bit little-endian value to an STArray byte buffer.
pushU16LE :: forall h. Int -> STArray h Int -> ST h Unit
pushU16LE v out = do
  _ <- STArray.push (v .&. 0xFF) out
  _ <- STArray.push ((v `zshr` 8) .&. 0xFF) out
  pure unit

-- | Append a 32-bit little-endian value to an STArray byte buffer.
pushU32LE :: forall h. Int -> STArray h Int -> ST h Unit
pushU32LE v out = do
  _ <- STArray.push (v .&. 0xFF) out
  _ <- STArray.push ((v `zshr` 8) .&. 0xFF) out
  _ <- STArray.push ((v `zshr` 16) .&. 0xFF) out
  _ <- STArray.push ((v `zshr` 24) .&. 0xFF) out
  pure unit

-- | Write a 32-bit little-endian value into a pre-allocated STArray at index `pos`.
pokeU32LE :: forall h. Int -> Int -> STArray h Int -> ST h Unit
pokeU32LE pos v out = do
  unsafePartial (STArrayPartial.poke pos (v .&. 0xFF) out)
  unsafePartial (STArrayPartial.poke (pos + 1) ((v `zshr` 8) .&. 0xFF) out)
  unsafePartial (STArrayPartial.poke (pos + 2) ((v `zshr` 16) .&. 0xFF) out)
  unsafePartial (STArrayPartial.poke (pos + 3) ((v `zshr` 24) .&. 0xFF) out)

hexDigit :: Int -> Char
hexDigit n = case n .&. 0xF of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  _ -> 'f'

-- | Format a 32-bit Int as 8 lowercase hexadecimal characters (unsigned).
u32ToHex :: Int -> String
u32ToHex v = SCU.fromCharArray
  [ hexDigit (v `zshr` 28)
  , hexDigit (v `zshr` 24)
  , hexDigit (v `zshr` 20)
  , hexDigit (v `zshr` 16)
  , hexDigit (v `zshr` 12)
  , hexDigit (v `zshr` 8)
  , hexDigit (v `zshr` 4)
  , hexDigit v
  ]

-- | Encode a byte array as a lowercase hexadecimal string.
bytesToHex :: Array Int -> String
bytesToHex bytes = SCU.fromCharArray $ ST.run do
  let n = Array.length bytes
  out <- STArray.new
  ST.for 0 n \i -> do
    let b = unsafeByteAt bytes i .&. 0xFF
    _ <- STArray.push (hexDigit (b `zshr` 4)) out
    _ <- STArray.push (hexDigit b) out
    pure unit
  STArray.unsafeFreeze out

parseHexChar :: Char -> Maybe Int
parseHexChar = case _ of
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

-- | Decode a hexadecimal string (even length) into a byte array.
hexToBytes :: String -> Maybe (Array Int)
hexToBytes s =
  let
    chars = SCU.toCharArray s
    n = Array.length chars
  in
    if (n .&. 1) /= 0 then Nothing
    else ST.run do
      out <- STArray.new
      okRef <- STRef.new true
      idxRef <- STRef.new 0
      ST.while (do
        ok <- STRef.read okRef
        i <- STRef.read idxRef
        pure (ok && i < n)
      ) do
        i <- STRef.read idxRef
        let c1 = unsafePartial (Array.unsafeIndex chars i)
        let c2 = unsafePartial (Array.unsafeIndex chars (i + 1))
        case parseHexChar c1, parseHexChar c2 of
          Just hi, Just lo -> do
            _ <- STArray.push ((hi `shl` 4) .|. lo) out
            _ <- STRef.write (i + 2) idxRef
            pure unit
          _, _ -> do
            _ <- STRef.write false okRef
            pure unit
      ok <- STRef.read okRef
      if ok then Just <$> STArray.unsafeFreeze out else pure Nothing
