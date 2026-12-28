module Data.LZ4.XXHash32
  ( prime32_1
  , prime32_2
  , prime32_3
  , prime32_4
  , prime32_5
  , xxh32
  , xxh32Clean
  , xxh32Slice
  , xxh32SliceClean
  , xxh32STSlice
  , XXH32State
  , newState
  , update
  , updateSlice
  , updateSTSlice
  , digest
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Int.Bits (shl, xor, zshr, (.&.), (.|.))
import Data.LZ4.Bits (readU32LE, readU32LEClean, rotl32, toI32, unsafeByteAt)
import Partial.Unsafe (unsafePartial)

-- | Official xxHash32 prime constants (signed 32-bit representation of unsigned constants).
prime32_1 :: Int
prime32_1 = -1640531535 -- 0x9E3779B1

prime32_2 :: Int
prime32_2 = -2048144777 -- 0x85EBCA77

prime32_3 :: Int
prime32_3 = -1028477379 -- 0xC2B2AE3D

prime32_4 :: Int
prime32_4 = 668265263 -- 0x27D4EB2F

prime32_5 :: Int
prime32_5 = 374761393 -- 0x165667B1

-- | Exact 32-bit multiplication by a constant `p` (with `lo = p & 0xFFFF`).
-- | Keeps `|(a & 0xFFFF) * p| <= 65535 * 2^31 < 2^47 < 2^53` and `(a >>> 16) * lo < 2^32`,
-- | so all 32 low bits are bit-identical across JS float64 and native 32-bit Int backends
-- | with only 2 multiplies instead of 3.
mulConst32 :: Int -> Int -> Int -> Int
mulConst32 p lo a =
  ((a .&. 0xFFFF) * p) + (((a `zshr` 16) * lo) `shl` 16)

mulPrime1 :: Int -> Int
mulPrime1 = mulConst32 prime32_1 31153 -- 0x79B1

mulPrime2 :: Int -> Int
mulPrime2 = mulConst32 prime32_2 51831 -- 0xCA77

mulPrime3 :: Int -> Int
mulPrime3 = mulConst32 prime32_3 44605 -- 0xAE3D

mulPrime4 :: Int -> Int
mulPrime4 = mulConst32 prime32_4 60207 -- 0xEB2F

mulPrime5 :: Int -> Int
mulPrime5 = mulConst32 prime32_5 26545 -- 0x67B1

round32 :: Int -> Int -> Int
round32 acc input =
  mulPrime1 (rotl32 (acc + mulPrime2 input) 13)

avalanche32 :: Int -> Int
avalanche32 h0 =
  let
    h1 = h0 `xor` (h0 `zshr` 15)
    h2 = mulPrime2 h1
    h3 = h2 `xor` (h2 `zshr` 13)
    h4 = mulPrime3 h3
  in
    h4 `xor` (h4 `zshr` 16)

-- | Pure self-tail-recursive 16-byte stripe loop for arbitrary Int byte arrays (masked).
-- | Reads the highest offset (`p + 15`) first per stripe for Go BCE while staying single-function inline.
xxhStripeLoop :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
xxhStripeLoop bytes p limit v1 v2 v3 v4
  | p <= limit =
      let
        k4 =
          ((unsafeByteAt bytes (p + 15) .&. 0xFF) `shl` 24)
            .|. ((unsafeByteAt bytes (p + 14) .&. 0xFF) `shl` 16)
            .|. ((unsafeByteAt bytes (p + 13) .&. 0xFF) `shl` 8)
            .|. (unsafeByteAt bytes (p + 12) .&. 0xFF)
        k3 = readU32LE bytes (p + 8)
        k2 = readU32LE bytes (p + 4)
        k1 = readU32LE bytes p
      in
        xxhStripeLoop bytes (p + 16) limit
          (round32 v1 k1)
          (round32 v2 k2)
          (round32 v3 k3)
          (round32 v4 k4)
  | otherwise =
      (rotl32 v1 1 + rotl32 v2 7) + (rotl32 v3 12 + rotl32 v4 18)

-- | Pure self-tail-recursive 16-byte stripe loop (2x unrolled = 32 bytes/iter) for normalized (0..255) byte arrays.
xxhStripeLoopClean :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
xxhStripeLoopClean bytes p limit v1 v2 v3 v4
  | p + 16 <= limit =
      let
        k4a =
          (unsafeByteAt bytes (p + 15) `shl` 24)
            .|. (unsafeByteAt bytes (p + 14) `shl` 16)
            .|. (unsafeByteAt bytes (p + 13) `shl` 8)
            .|. unsafeByteAt bytes (p + 12)
        k3a = readU32LEClean bytes (p + 8)
        k2a = readU32LEClean bytes (p + 4)
        k1a = readU32LEClean bytes p
        v1a = round32 v1 k1a
        v2a = round32 v2 k2a
        v3a = round32 v3 k3a
        v4a = round32 v4 k4a
        k4b =
          (unsafeByteAt bytes (p + 31) `shl` 24)
            .|. (unsafeByteAt bytes (p + 30) `shl` 16)
            .|. (unsafeByteAt bytes (p + 29) `shl` 8)
            .|. unsafeByteAt bytes (p + 28)
        k3b = readU32LEClean bytes (p + 24)
        k2b = readU32LEClean bytes (p + 20)
        k1b = readU32LEClean bytes (p + 16)
      in
        xxhStripeLoopClean bytes (p + 32) limit
          (round32 v1a k1b)
          (round32 v2a k2b)
          (round32 v3a k3b)
          (round32 v4a k4b)
  | p <= limit =
      let
        k4 =
          (unsafeByteAt bytes (p + 15) `shl` 24)
            .|. (unsafeByteAt bytes (p + 14) `shl` 16)
            .|. (unsafeByteAt bytes (p + 13) `shl` 8)
            .|. unsafeByteAt bytes (p + 12)
        k3 = readU32LEClean bytes (p + 8)
        k2 = readU32LEClean bytes (p + 4)
        k1 = readU32LEClean bytes p
      in
        xxhStripeLoopClean bytes (p + 16) limit
          (round32 v1 k1)
          (round32 v2 k2)
          (round32 v3 k3)
          (round32 v4 k4)
  | otherwise =
      (rotl32 v1 1 + rotl32 v2 7) + (rotl32 v3 12 + rotl32 v4 18)

-- | Pure self-tail-recursive 4-byte tail loop.
xxhTail4 :: Array Int -> Int -> Int -> Int -> Int
xxhTail4 bytes p end h
  | p + 4 <= end =
      let
        k1 = readU32LE bytes p
        h' = mulPrime4 (rotl32 (h + mulPrime3 k1) 17)
      in
        xxhTail4 bytes (p + 4) end h'
  | otherwise = xxhTail1 bytes p end h

-- | Pure self-tail-recursive 1-byte tail loop.
xxhTail1 :: Array Int -> Int -> Int -> Int -> Int
xxhTail1 bytes p end h
  | p < end =
      let
        b = unsafeByteAt bytes p .&. 0xFF
        h' = mulPrime1 (rotl32 (h + mulPrime5 b) 11)
      in
        xxhTail1 bytes (p + 1) end h'
  | otherwise = avalanche32 h

-- | Compute xxHash32 of an entire byte array with the given 32-bit seed.
xxh32 :: Int -> Array Int -> Int
xxh32 seed bytes = xxh32Slice seed bytes 0 (Array.length bytes)

-- | Compute xxHash32 of a normalized (0..255) byte array with the given 32-bit seed.
xxh32Clean :: Int -> Array Int -> Int
xxh32Clean seed bytes = xxh32SliceClean seed bytes 0 (Array.length bytes)

-- | Compute xxHash32 of bytes[offset .. offset + len - 1] with the given 32-bit seed.
xxh32Slice :: Int -> Array Int -> Int -> Int -> Int
xxh32Slice seed bytes offset len =
  if len <= 0 then
    avalanche32 (toI32 seed + prime32_5)
  else
    let
      s = toI32 seed
      end = offset + len
    in
      if len >= 16 then
        let
          h0 = xxhStripeLoop bytes offset (end - 16)
            (s + prime32_1 + prime32_2)
            (s + prime32_2)
            s
            (s - prime32_1)
          pAfter = offset + ((len `zshr` 4) `shl` 4)
        in
          xxhTail4 bytes pAfter end (h0 + len)
      else
        xxhTail4 bytes offset end (s + prime32_5 + len)

-- | Compute xxHash32 of normalized (0..255) bytes[offset .. offset + len - 1].
xxh32SliceClean :: Int -> Array Int -> Int -> Int -> Int
xxh32SliceClean seed bytes offset len =
  if len <= 0 then
    avalanche32 (toI32 seed + prime32_5)
  else
    let
      s = toI32 seed
      end = offset + len
    in
      if len >= 16 then
        let
          h0 = xxhStripeLoopClean bytes offset (end - 16)
            (s + prime32_1 + prime32_2)
            (s + prime32_2)
            s
            (s - prime32_1)
          pAfter = offset + ((len `zshr` 4) `shl` 4)
        in
          xxhTail4 bytes pAfter end (h0 + len)
      else
        xxhTail4 bytes offset end (s + prime32_5 + len)

readSTU32LE :: forall h. STArray h Int -> Int -> ST h Int
readSTU32LE arr i = do
  b0 <- unsafePartial (STArrayPartial.peek i arr)
  b1 <- unsafePartial (STArrayPartial.peek (i + 1) arr)
  b2 <- unsafePartial (STArrayPartial.peek (i + 2) arr)
  b3 <- unsafePartial (STArrayPartial.peek (i + 3) arr)
  pure ((b0 .&. 0xFF) .|. ((b1 .&. 0xFF) `shl` 8) .|. ((b2 .&. 0xFF) `shl` 16) .|. ((b3 .&. 0xFF) `shl` 24))

-- | One-shot xxHash32 directly over a mutable STArray slice (avoids streaming state overhead).
xxh32STSlice :: forall h. Int -> STArray h Int -> Int -> Int -> ST h Int
xxh32STSlice seed bytes offset len =
  if len <= 0 then
    pure (avalanche32 (toI32 seed + prime32_5))
  else do
    let s = toI32 seed
    let end = offset + len
    let nStripes = len `zshr` 4
    hRef <- STRef.new 0
    if nStripes > 0 then do
      v1Ref <- STRef.new (s + prime32_1 + prime32_2)
      v2Ref <- STRef.new (s + prime32_2)
      v3Ref <- STRef.new s
      v4Ref <- STRef.new (s - prime32_1)
      ST.for 0 nStripes \idx -> do
        let p = offset + (idx `shl` 4)
        k1 <- readSTU32LE bytes p
        k2 <- readSTU32LE bytes (p + 4)
        k3 <- readSTU32LE bytes (p + 8)
        k4 <- readSTU32LE bytes (p + 12)
        v1 <- STRef.read v1Ref
        v2 <- STRef.read v2Ref
        v3 <- STRef.read v3Ref
        v4 <- STRef.read v4Ref
        void (STRef.write (round32 v1 k1) v1Ref)
        void (STRef.write (round32 v2 k2) v2Ref)
        void (STRef.write (round32 v3 k3) v3Ref)
        void (STRef.write (round32 v4 k4) v4Ref)
      v1 <- STRef.read v1Ref
      v2 <- STRef.read v2Ref
      v3 <- STRef.read v3Ref
      v4 <- STRef.read v4Ref
      let h = (rotl32 v1 1 + rotl32 v2 7) + (rotl32 v3 12 + rotl32 v4 18)
      void (STRef.write (h + len) hRef)
    else
      void (STRef.write (s + prime32_5 + len) hRef)

    let pTail = offset + (nStripes `shl` 4)
    let remBytes = end - pTail
    let nWords = remBytes `zshr` 2
    ST.for 0 nWords \wi -> do
      let p = pTail + (wi `shl` 2)
      k1 <- readSTU32LE bytes p
      h <- STRef.read hRef
      void (STRef.write (mulPrime4 (rotl32 (h + mulPrime3 k1) 17)) hRef)

    let pByte = pTail + (nWords `shl` 2)
    ST.for pByte end \p -> do
      bRaw <- unsafePartial (STArrayPartial.peek p bytes)
      let b = bRaw .&. 0xFF
      h <- STRef.read hRef
      void (STRef.write (mulPrime1 (rotl32 (h + mulPrime5 b) 11)) hRef)

    hFinal <- STRef.read hRef
    pure (avalanche32 hFinal)

-- | Streaming / incremental xxHash32 state inside ST.
type XXH32State h =
  { seed :: Int
  , totalLen :: STRef h Int
  , largeLen :: STRef h Boolean
  , v1 :: STRef h Int
  , v2 :: STRef h Int
  , v3 :: STRef h Int
  , v4 :: STRef h Int
  , mem :: STArray h Int
  , memSize :: STRef h Int
  }

-- | Initialize a new streaming xxHash32 state with the given 32-bit seed.
newState :: forall h. Int -> ST h (XXH32State h)
newState seed = do
  let s = toI32 seed
  totalLen <- STRef.new 0
  largeLen <- STRef.new false
  v1 <- STRef.new (s + prime32_1 + prime32_2)
  v2 <- STRef.new (s + prime32_2)
  v3 <- STRef.new s
  v4 <- STRef.new (s - prime32_1)
  mem <- STArray.unsafeThaw (Array.replicate 16 0)
  memSize <- STRef.new 0
  pure { seed: s, totalLen, largeLen, v1, v2, v3, v4, mem, memSize }

-- | Feed an entire byte array into the streaming xxHash32 state.
update :: forall h. XXH32State h -> Array Int -> ST h Unit
update st bytes = updateSlice st bytes 0 (Array.length bytes)

-- | Feed bytes[offset .. offset + len - 1] into the streaming xxHash32 state.
updateSlice :: forall h. XXH32State h -> Array Int -> Int -> Int -> ST h Unit
updateSlice st bytes offset len =
  if len <= 0 then pure unit
  else do
    prevTotal <- STRef.read st.totalLen
    let newTotal = prevTotal + len
    void (STRef.write newTotal st.totalLen)
    if len >= 16 || newTotal >= 16 || newTotal < 0 then
      void (STRef.write true st.largeLen)
    else pure unit

    ms <- STRef.read st.memSize
    let end = offset + len
    if ms + len < 16 then do
      ST.for 0 len \i ->
        unsafePartial (STArrayPartial.poke (ms + i) (unsafeByteAt bytes (offset + i) .&. 0xFF) st.mem)
      void (STRef.write (ms + len) st.memSize)
    else do
      pStart <-
        if ms > 0 then do
          let fill = 16 - ms
          ST.for 0 fill \i ->
            unsafePartial (STArrayPartial.poke (ms + i) (unsafeByteAt bytes (offset + i) .&. 0xFF) st.mem)
          k1 <- readSTU32LE st.mem 0
          k2 <- readSTU32LE st.mem 4
          k3 <- readSTU32LE st.mem 8
          k4 <- readSTU32LE st.mem 12
          v1 <- STRef.read st.v1
          v2 <- STRef.read st.v2
          v3 <- STRef.read st.v3
          v4 <- STRef.read st.v4
          void (STRef.write (round32 v1 k1) st.v1)
          void (STRef.write (round32 v2 k2) st.v2)
          void (STRef.write (round32 v3 k3) st.v3)
          void (STRef.write (round32 v4 k4) st.v4)
          void (STRef.write 0 st.memSize)
          pure (offset + fill)
        else pure offset

      let nStripes = (end - pStart) `zshr` 4
      if nStripes > 0 then do
        v1Init <- STRef.read st.v1
        v2Init <- STRef.read st.v2
        v3Init <- STRef.read st.v3
        v4Init <- STRef.read st.v4
        v1Ref <- STRef.new v1Init
        v2Ref <- STRef.new v2Init
        v3Ref <- STRef.new v3Init
        v4Ref <- STRef.new v4Init
        ST.for 0 nStripes \idx -> do
          let p = pStart + (idx `shl` 4)
          v1 <- STRef.read v1Ref
          v2 <- STRef.read v2Ref
          v3 <- STRef.read v3Ref
          v4 <- STRef.read v4Ref
          void (STRef.write (round32 v1 (readU32LE bytes p)) v1Ref)
          void (STRef.write (round32 v2 (readU32LE bytes (p + 4))) v2Ref)
          void (STRef.write (round32 v3 (readU32LE bytes (p + 8))) v3Ref)
          void (STRef.write (round32 v4 (readU32LE bytes (p + 12))) v4Ref)
        v1End <- STRef.read v1Ref
        v2End <- STRef.read v2Ref
        v3End <- STRef.read v3Ref
        v4End <- STRef.read v4Ref
        void (STRef.write v1End st.v1)
        void (STRef.write v2End st.v2)
        void (STRef.write v3End st.v3)
        void (STRef.write v4End st.v4)
      else pure unit

      let pRem = pStart + (nStripes `shl` 4)
      let rem = end - pRem
      if rem > 0 then do
        ST.for 0 rem \i ->
          unsafePartial (STArrayPartial.poke i (unsafeByteAt bytes (pRem + i) .&. 0xFF) st.mem)
        void (STRef.write rem st.memSize)
      else pure unit

-- | Feed bytes[offset .. offset + len - 1] from an STArray into the streaming xxHash32 state.
updateSTSlice :: forall h. XXH32State h -> STArray h Int -> Int -> Int -> ST h Unit
updateSTSlice st bytes offset len =
  if len <= 0 then pure unit
  else do
    prevTotal <- STRef.read st.totalLen
    let newTotal = prevTotal + len
    void (STRef.write newTotal st.totalLen)
    if len >= 16 || newTotal >= 16 || newTotal < 0 then
      void (STRef.write true st.largeLen)
    else pure unit

    ms <- STRef.read st.memSize
    let end = offset + len
    if ms + len < 16 then do
      ST.for 0 len \i -> do
        bRaw <- unsafePartial (STArrayPartial.peek (offset + i) bytes)
        unsafePartial (STArrayPartial.poke (ms + i) (bRaw .&. 0xFF) st.mem)
      void (STRef.write (ms + len) st.memSize)
    else do
      pStart <-
        if ms > 0 then do
          let fill = 16 - ms
          ST.for 0 fill \i -> do
            bRaw <- unsafePartial (STArrayPartial.peek (offset + i) bytes)
            unsafePartial (STArrayPartial.poke (ms + i) (bRaw .&. 0xFF) st.mem)
          k1 <- readSTU32LE st.mem 0
          k2 <- readSTU32LE st.mem 4
          k3 <- readSTU32LE st.mem 8
          k4 <- readSTU32LE st.mem 12
          v1 <- STRef.read st.v1
          v2 <- STRef.read st.v2
          v3 <- STRef.read st.v3
          v4 <- STRef.read st.v4
          void (STRef.write (round32 v1 k1) st.v1)
          void (STRef.write (round32 v2 k2) st.v2)
          void (STRef.write (round32 v3 k3) st.v3)
          void (STRef.write (round32 v4 k4) st.v4)
          void (STRef.write 0 st.memSize)
          pure (offset + fill)
        else pure offset

      let nStripes = (end - pStart) `zshr` 4
      if nStripes > 0 then do
        v1Init <- STRef.read st.v1
        v2Init <- STRef.read st.v2
        v3Init <- STRef.read st.v3
        v4Init <- STRef.read st.v4
        v1Ref <- STRef.new v1Init
        v2Ref <- STRef.new v2Init
        v3Ref <- STRef.new v3Init
        v4Ref <- STRef.new v4Init
        ST.for 0 nStripes \idx -> do
          let p = pStart + (idx `shl` 4)
          k1 <- readSTU32LE bytes p
          k2 <- readSTU32LE bytes (p + 4)
          k3 <- readSTU32LE bytes (p + 8)
          k4 <- readSTU32LE bytes (p + 12)
          v1 <- STRef.read v1Ref
          v2 <- STRef.read v2Ref
          v3 <- STRef.read v3Ref
          v4 <- STRef.read v4Ref
          void (STRef.write (round32 v1 k1) v1Ref)
          void (STRef.write (round32 v2 k2) v2Ref)
          void (STRef.write (round32 v3 k3) v3Ref)
          void (STRef.write (round32 v4 k4) v4Ref)
        v1End <- STRef.read v1Ref
        v2End <- STRef.read v2Ref
        v3End <- STRef.read v3Ref
        v4End <- STRef.read v4Ref
        void (STRef.write v1End st.v1)
        void (STRef.write v2End st.v2)
        void (STRef.write v3End st.v3)
        void (STRef.write v4End st.v4)
      else pure unit

      let pRem = pStart + (nStripes `shl` 4)
      let rem = end - pRem
      if rem > 0 then do
        ST.for 0 rem \i -> do
          bRaw <- unsafePartial (STArrayPartial.peek (pRem + i) bytes)
          unsafePartial (STArrayPartial.poke i (bRaw .&. 0xFF) st.mem)
        void (STRef.write rem st.memSize)
      else pure unit

-- | Finalize and return the 32-bit xxHash32 digest without mutating accumulated lanes.
digest :: forall h. XXH32State h -> ST h Int
digest st = do
  isLarge <- STRef.read st.largeLen
  total <- STRef.read st.totalLen
  ms <- STRef.read st.memSize
  h0 <-
    if isLarge then do
      v1 <- STRef.read st.v1
      v2 <- STRef.read st.v2
      v3 <- STRef.read st.v3
      v4 <- STRef.read st.v4
      pure ((rotl32 v1 1 + rotl32 v2 7) + (rotl32 v3 12 + rotl32 v4 18))
    else
      pure (st.seed + prime32_5)

  hRef <- STRef.new (h0 + total)
  let nWords = ms `zshr` 2
  ST.for 0 nWords \wi -> do
    let p = wi `shl` 2
    k1 <- readSTU32LE st.mem p
    h <- STRef.read hRef
    void (STRef.write (mulPrime4 (rotl32 (h + mulPrime3 k1) 17)) hRef)

  let pByte = nWords `shl` 2
  ST.for pByte ms \p -> do
    bRaw <- unsafePartial (STArrayPartial.peek p st.mem)
    let b = bRaw .&. 0xFF
    h <- STRef.read hRef
    void (STRef.write (mulPrime1 (rotl32 (h + mulPrime5 b) 11)) hRef)

  hFinal <- STRef.read hRef
  pure (avalanche32 hFinal)
