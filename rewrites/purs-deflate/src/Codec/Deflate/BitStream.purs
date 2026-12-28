module Codec.Deflate.BitStream
  ( BitReader
  , newBitReader
  , refillBits
  , readBits
  , alignByte
  , readByte
  , readU16LE
  , readU32LE
  , readU32BE
  , readerBytePos
  , readerRemainingBytes
  , BitWriter
  , newBitWriter
  , writeBits
  , alignByteWrite
  , writeByte
  , writeU16LE
  , writeU32LE
  , writeU32BE
  , writeBytesSlice
  , finishBitWriter
  ) where

import Prelude

import Codec.Deflate.Tables (unsafeIdx)
import Codec.Deflate.Types (DeflateError(..))
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)

-- | Mutable LSB-first bitstream reader over an immutable byte array.
-- | Invariant: totalBitsRead = pos * 8 - bitCount, and 0 <= bitCount <= 23
-- | (so bitBuf stays strictly non-negative across 32-bit and 64-bit backends).
type BitReader h =
  { bytes :: Array Int
  , len :: Int
  , posRef :: STRef h Int
  , bufRef :: STRef h Int
  , cntRef :: STRef h Int
  }

newBitReader :: forall h. Array Int -> Int -> ST h (BitReader h)
newBitReader bytes startOffset = do
  let len = Array.length bytes
  let safeStart = if startOffset < 0 || startOffset > len then len else startOffset
  posRef <- STRef.new safeStart
  bufRef <- STRef.new 0
  cntRef <- STRef.new 0
  pure
    { bytes
    , len
    , posRef
    , bufRef
    , cntRef
    }

-- | Refill the bit buffer until at least `need` bits (need <= 16) are available
-- | or input is exhausted. Never allows bitCount to exceed 23.
refillBits :: forall h. BitReader h -> Int -> ST h Unit
refillBits r need = do
  ST.while (do
    cnt <- STRef.read r.cntRef
    if cnt < need then do
      pos <- STRef.read r.posRef
      pure (pos < r.len)
    else
      pure false
  ) do
    pos <- STRef.read r.posRef
    cnt <- STRef.read r.cntRef
    buf <- STRef.read r.bufRef
    let b = (unsafeIdx r.bytes pos) .&. 255
    void (STRef.write (buf .|. (b `shl` cnt)) r.bufRef)
    void (STRef.write (cnt + 8) r.cntRef)
    void (STRef.write (pos + 1) r.posRef)

-- | Read `n` bits (0 <= n <= 16) in LSB-first order.
readBits :: forall h. BitReader h -> Int -> ST h (Either DeflateError Int)
readBits r n =
  if n == 0 then
    pure (Right 0)
  else do
    refillBits r n
    cnt <- STRef.read r.cntRef
    if cnt < n then
      pure (Left (UnexpectedEOF "readBits"))
    else do
      buf <- STRef.read r.bufRef
      let mask = (1 `shl` n) - 1
      let val = buf .&. mask
      void (STRef.write (buf `zshr` n) r.bufRef)
      void (STRef.write (cnt - n) r.cntRef)
      pure (Right val)

-- | Discard remaining bits up to the next byte boundary and rewind any
-- | prefetched whole bytes so subsequent byte reads start at the exact boundary.
-- | Note: floor(cnt / 8) == cnt `zshr` 3 (since 0 <= cnt <= 23), which also
-- | avoids referencing `cnt` twice in one expression (see COMPILER_BOTTLENECKS.md
-- | for purust E0382 move-after-use bug on multi-use STRef.read values).
alignByte :: forall h. BitReader h -> ST h Unit
alignByte r = do
  cnt <- STRef.read r.cntRef
  let unreadBytes = cnt `zshr` 3
  pos <- STRef.read r.posRef
  void (STRef.write (pos - unreadBytes) r.posRef)
  void (STRef.write 0 r.bufRef)
  void (STRef.write 0 r.cntRef)

-- | Read a single aligned byte. Caller must ensure reader is byte-aligned.
readByte :: forall h. BitReader h -> ST h (Either DeflateError Int)
readByte r = do
  pos <- STRef.read r.posRef
  if pos >= r.len then
    pure (Left (UnexpectedEOF "readByte"))
  else do
    let b = (unsafeIdx r.bytes pos) .&. 255
    void (STRef.write (pos + 1) r.posRef)
    pure (Right b)

-- | Read an aligned 16-bit little-endian unsigned integer.
readU16LE :: forall h. BitReader h -> ST h (Either DeflateError Int)
readU16LE r = do
  pos <- STRef.read r.posRef
  if pos + 2 > r.len then
    pure (Left (UnexpectedEOF "readU16LE"))
  else do
    let b0 = (unsafeIdx r.bytes pos) .&. 255
    let b1 = (unsafeIdx r.bytes (pos + 1)) .&. 255
    void (STRef.write (pos + 2) r.posRef)
    pure (Right (b0 .|. (b1 `shl` 8)))

-- | Read an aligned 32-bit little-endian integer (canonical signed 32-bit Int).
readU32LE :: forall h. BitReader h -> ST h (Either DeflateError Int)
readU32LE r = do
  pos <- STRef.read r.posRef
  if pos + 4 > r.len then
    pure (Left (UnexpectedEOF "readU32LE"))
  else do
    let b0 = (unsafeIdx r.bytes pos) .&. 255
    let b1 = (unsafeIdx r.bytes (pos + 1)) .&. 255
    let b2 = (unsafeIdx r.bytes (pos + 2)) .&. 255
    let b3 = (unsafeIdx r.bytes (pos + 3)) .&. 255
    void (STRef.write (pos + 4) r.posRef)
    pure (Right (b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24)))

-- | Read an aligned 32-bit big-endian integer (canonical signed 32-bit Int).
readU32BE :: forall h. BitReader h -> ST h (Either DeflateError Int)
readU32BE r = do
  pos <- STRef.read r.posRef
  if pos + 4 > r.len then
    pure (Left (UnexpectedEOF "readU32BE"))
  else do
    let b0 = (unsafeIdx r.bytes pos) .&. 255
    let b1 = (unsafeIdx r.bytes (pos + 1)) .&. 255
    let b2 = (unsafeIdx r.bytes (pos + 2)) .&. 255
    let b3 = (unsafeIdx r.bytes (pos + 3)) .&. 255
    void (STRef.write (pos + 4) r.posRef)
    pure (Right ((b0 `shl` 24) .|. (b1 `shl` 16) .|. (b2 `shl` 8) .|. b3))

-- | Current aligned byte position (valid after alignByte).
readerBytePos :: forall h. BitReader h -> ST h Int
readerBytePos r = STRef.read r.posRef

-- | Remaining aligned bytes in input (valid after alignByte).
readerRemainingBytes :: forall h. BitReader h -> ST h Int
readerRemainingBytes r = do
  pos <- STRef.read r.posRef
  pure (r.len - pos)

-- | Mutable LSB-first bitstream writer backed by an STArray of octets.
-- | Invariant: after every operation, 0 <= bitCount <= 7, so adding up to 16 bits
-- | never exceeds 23 bits (strictly non-negative across all backends).
type BitWriter h =
  { out :: STArray h Int
  , bufRef :: STRef h Int
  , cntRef :: STRef h Int
  }

newBitWriter :: forall h. ST h (BitWriter h)
newBitWriter = do
  out <- STArray.new
  bufRef <- STRef.new 0
  cntRef <- STRef.new 0
  pure { out, bufRef, cntRef }

-- | Write the lowest `count` bits (0 <= count <= 16) of `val` in LSB-first order.
writeBits :: forall h. BitWriter h -> Int -> Int -> ST h Unit
writeBits w val count =
  if count == 0 then
    pure unit
  else do
    buf <- STRef.read w.bufRef
    cnt <- STRef.read w.cntRef
    let mask = (1 `shl` count) - 1
    let buf' = buf .|. ((val .&. mask) `shl` cnt)
    let cnt' = cnt + count
    void (STRef.write buf' w.bufRef)
    void (STRef.write cnt' w.cntRef)
    ST.while ((_ >= 8) <$> STRef.read w.cntRef) do
      b <- STRef.read w.bufRef
      c <- STRef.read w.cntRef
      void (STArray.push (b .&. 255) w.out)
      void (STRef.write (b `zshr` 8) w.bufRef)
      void (STRef.write (c - 8) w.cntRef)

-- | Pad with 0 bits to the next byte boundary.
alignByteWrite :: forall h. BitWriter h -> ST h Unit
alignByteWrite w = do
  cnt <- STRef.read w.cntRef
  if cnt > 0 then do
    buf <- STRef.read w.bufRef
    void (STArray.push (buf .&. 255) w.out)
    void (STRef.write 0 w.bufRef)
    void (STRef.write 0 w.cntRef)
  else
    pure unit

-- | Write a byte (assuming byte alignment).
writeByte :: forall h. BitWriter h -> Int -> ST h Unit
writeByte w b = void (STArray.push (b .&. 255) w.out)

-- | Write a 16-bit little-endian unsigned integer (assuming byte alignment).
writeU16LE :: forall h. BitWriter h -> Int -> ST h Unit
writeU16LE w v = do
  void (STArray.push (v .&. 255) w.out)
  void (STArray.push ((v `zshr` 8) .&. 255) w.out)

-- | Write a 32-bit little-endian integer (assuming byte alignment).
writeU32LE :: forall h. BitWriter h -> Int -> ST h Unit
writeU32LE w v = do
  void (STArray.push (v .&. 255) w.out)
  void (STArray.push ((v `zshr` 8) .&. 255) w.out)
  void (STArray.push ((v `zshr` 16) .&. 255) w.out)
  void (STArray.push ((v `zshr` 24) .&. 255) w.out)

-- | Write a 32-bit big-endian integer (assuming byte alignment).
writeU32BE :: forall h. BitWriter h -> Int -> ST h Unit
writeU32BE w v = do
  void (STArray.push ((v `zshr` 24) .&. 255) w.out)
  void (STArray.push ((v `zshr` 16) .&. 255) w.out)
  void (STArray.push ((v `zshr` 8) .&. 255) w.out)
  void (STArray.push (v .&. 255) w.out)

-- | Copy bytes[start .. end) verbatim to the output (assuming byte alignment).
writeBytesSlice :: forall h. BitWriter h -> Array Int -> Int -> Int -> ST h Unit
writeBytesSlice w bytes start end = do
  let n = Array.length bytes
  let lo = if start < 0 then 0 else if start > n then n else start
  let hi = if end < lo then lo else if end > n then n else end
  ST.for lo hi \i ->
    void (STArray.push ((unsafeIdx bytes i) .&. 255) w.out)

-- | Flush any trailing partial byte and return the immutable byte array.
finishBitWriter :: forall h. BitWriter h -> ST h (Array Int)
finishBitWriter w = do
  alignByteWrite w
  STArray.unsafeFreeze w.out
