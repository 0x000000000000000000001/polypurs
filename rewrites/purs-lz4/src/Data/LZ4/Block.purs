module Data.LZ4.Block
  ( minMatch
  , lastLiterals
  , mfLimit
  , maxDistance
  , compressBound
  , compressBlock
  , compressBlockWithDict
  , compressBlockSlice
  , compressBlockSliceInto
  , compressBlockSliceTo
  , compressBlockSliceToClean
  , compressBlockHC
  , compressBlockHCWithDict
  , compressBlockHCSlice
  , compressBlockHCSliceInto
  , decompressBlock
  , decompressBlockWithDict
  , decompressBlockSliceInto
  , decompressBlockSliceDirect
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Either (Either(..))
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Data.LZ4.Bits (readU16LE, readU32LE, readU32LEClean, unsafeByteAt)
import Data.LZ4.Error (LZ4Error(..))
import Partial.Unsafe (unsafePartial)

-- | LZ4 Block format architectural constants (per official lz4_Block_format.md).
minMatch :: Int
minMatch = 4

lastLiterals :: Int
lastLiterals = 5

mfLimit :: Int
mfLimit = 12

maxDistance :: Int
maxDistance = 65535

-- | Safe upper bound on compressed LZ4 block output size for an input block of `n` bytes.
compressBound :: Int -> Int
compressBound n =
  if n <= 0 then 16
  else n + (n `zshr` 7) + 32

-- | Fast compressor hash table parameters: 4096 buckets (12-bit hash, 16 KiB L1d-resident, standard LZ4).
hashTableSize :: Int
hashTableSize = 4096

-- | HC compressor hash table parameters: 16384 buckets + 65536 chain window.
hcHashTableSize :: Int
hcHashTableSize = 16384

hcChainSize :: Int
hcChainSize = 65536

hcChainMask :: Int
hcChainMask = 65535

-- | Acceleration skip trigger (standard LZ4 = 6, step starts at 1).
skipTrigger :: Int
skipTrigger = 6

-- | Standard LZ4 32-bit Knuth multiplicative hash (prime 0x9E3779B1 = 2654435761 = -1640531535)
-- | mapping 4-byte LE words to 12-bit buckets (0..4095).
-- | Exact 32-bit split-16 multiply: bit-identical across JS float64 and native 32-bit Int,
-- | and folds to a single native 32-bit wrapping multiply in AOT backends.
hash4Val :: Int -> Int
hash4Val v =
  (((v .&. 0xFFFF) * (-1640531535)) + (((v `zshr` 16) * 31153) `shl` 16)) `zshr` 20

-- | Cross-backend bit-exact single-multiply 14-bit hash for LZ4-HC.
hcHash4Bytes :: Int -> Int -> Int -> Int -> Int
hcHash4Bytes b0 b1 b2 b3 =
  (((((b0 .|. (b1 `shl` 8) .|. (b2 `shl` 13)) + (b3 `shl` 5)) .&. 2097151) * (-1640531535)) `zshr` 18)

-- | Pure self-tail-recursive backward match extension (returns new `matchIp`;
-- | caller recovers `matchRef = ref - (ip - matchIp)`). Compiles with `__vborrow`
-- | (zero `buf` clone, zero `STRef`, zero `OnceCell` checks).
extendBackward :: Array Int -> Int -> Int -> Int -> Int -> Int
extendBackward buf anchor histStart bi br
  | bi > anchor
      && br > histStart
      && (unsafeByteAt buf (bi - 1) .&. 0xFF) == (unsafeByteAt buf (br - 1) .&. 0xFF) =
      extendBackward buf anchor histStart (bi - 1) (br - 1)
  | otherwise = bi

-- | Pure self-tail-recursive forward match extension with 8-byte fast path.
-- | Returns immediately at the exact first differing byte so no byte is ever compared twice.
extendForward :: Array Int -> Int -> Int -> Int -> Int
extendForward buf fi fr matchlimitPos
  | fi + 8 <= matchlimitPos =
      if (unsafeByteAt buf fi .&. 0xFF) /= (unsafeByteAt buf fr .&. 0xFF) then fi
      else if (unsafeByteAt buf (fi + 1) .&. 0xFF) /= (unsafeByteAt buf (fr + 1) .&. 0xFF) then fi + 1
      else if (unsafeByteAt buf (fi + 2) .&. 0xFF) /= (unsafeByteAt buf (fr + 2) .&. 0xFF) then fi + 2
      else if (unsafeByteAt buf (fi + 3) .&. 0xFF) /= (unsafeByteAt buf (fr + 3) .&. 0xFF) then fi + 3
      else if (unsafeByteAt buf (fi + 4) .&. 0xFF) /= (unsafeByteAt buf (fr + 4) .&. 0xFF) then fi + 4
      else if (unsafeByteAt buf (fi + 5) .&. 0xFF) /= (unsafeByteAt buf (fr + 5) .&. 0xFF) then fi + 5
      else if (unsafeByteAt buf (fi + 6) .&. 0xFF) /= (unsafeByteAt buf (fr + 6) .&. 0xFF) then fi + 6
      else if (unsafeByteAt buf (fi + 7) .&. 0xFF) /= (unsafeByteAt buf (fr + 7) .&. 0xFF) then fi + 7
      else extendForward buf (fi + 8) (fr + 8) matchlimitPos
  | fi < matchlimitPos && (unsafeByteAt buf fi .&. 0xFF) == (unsafeByteAt buf fr .&. 0xFF) =
      extendForward buf (fi + 1) (fr + 1) matchlimitPos
  | otherwise = fi

-- | Clean-byte backward match extension (caller guarantees input bytes in 0..255).
extendBackwardClean :: Array Int -> Int -> Int -> Int -> Int -> Int
extendBackwardClean buf anchor histStart bi br
  | bi > anchor
      && br > histStart
      && unsafeByteAt buf (bi - 1) == unsafeByteAt buf (br - 1) =
      extendBackwardClean buf anchor histStart (bi - 1) (br - 1)
  | otherwise = bi

-- | Clean-byte forward match extension with 8-byte fast path (triggers 64-bit SWAR mismatch8
-- | on AOT backends and eliminates 16 byte masks per 8 bytes in JS/Go).
extendForwardClean :: Array Int -> Int -> Int -> Int -> Int
extendForwardClean buf fi fr matchlimitPos
  | fi + 8 <= matchlimitPos =
      if unsafeByteAt buf fi /= unsafeByteAt buf fr then fi
      else if unsafeByteAt buf (fi + 1) /= unsafeByteAt buf (fr + 1) then fi + 1
      else if unsafeByteAt buf (fi + 2) /= unsafeByteAt buf (fr + 2) then fi + 2
      else if unsafeByteAt buf (fi + 3) /= unsafeByteAt buf (fr + 3) then fi + 3
      else if unsafeByteAt buf (fi + 4) /= unsafeByteAt buf (fr + 4) then fi + 4
      else if unsafeByteAt buf (fi + 5) /= unsafeByteAt buf (fr + 5) then fi + 5
      else if unsafeByteAt buf (fi + 6) /= unsafeByteAt buf (fr + 6) then fi + 6
      else if unsafeByteAt buf (fi + 7) /= unsafeByteAt buf (fr + 7) then fi + 7
      else extendForwardClean buf (fi + 8) (fr + 8) matchlimitPos
  | fi < matchlimitPos && unsafeByteAt buf fi == unsafeByteAt buf fr =
      extendForwardClean buf (fi + 1) (fr + 1) matchlimitPos
  | otherwise = fi

-- | Copy `len` literal bytes from `buf[start .. start + len - 1]` into `out` (masked).
copyBytes :: forall h. Array Int -> Int -> Int -> STArray h Int -> ST h Unit
copyBytes buf start len out = do
  ST.for 0 len \i ->
    void (STArray.push (unsafeByteAt buf (start + i) .&. 0xFF) out)
  pure unit

-- | Emit a complete sequence (used by HC).
emitSequence :: forall h. Array Int -> Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
emitSequence buf anchor litLen offset matchCode out = do
  let litNib = if litLen >= 15 then 15 else litLen
  let matchNib = if matchCode >= 15 then 15 else matchCode
  void (STArray.push ((litNib `shl` 4) .|. matchNib) out)
  if litLen >= 15 then do
    let rem0 = litLen - 15
    if rem0 < 255 then
      void (STArray.push rem0 out)
    else do
      rRef <- STRef.new rem0
      ST.while ((_ >= 255) <$> STRef.read rRef) do
        void (STArray.push 255 out)
        r <- STRef.read rRef
        void (STRef.write (r - 255) rRef)
      rFinal <- STRef.read rRef
      void (STArray.push rFinal out)
  else pure unit
  if litLen > 0 then
    ST.for 0 litLen \i ->
      void (STArray.push (unsafeByteAt buf (anchor + i) .&. 0xFF) out)
  else pure unit
  void (STArray.push (offset .&. 0xFF) out)
  void (STArray.push ((offset `zshr` 8) .&. 0xFF) out)
  if matchCode >= 15 then do
    let rem0 = matchCode - 15
    if rem0 < 255 then
      void (STArray.push rem0 out)
    else do
      rRef <- STRef.new rem0
      ST.while ((_ >= 255) <$> STRef.read rRef) do
        void (STArray.push 255 out)
        r <- STRef.read rRef
        void (STRef.write (r - 255) rRef)
      rFinal <- STRef.read rRef
      void (STArray.push rFinal out)
  else pure unit

-- | Emit the mandatory trailing literal-only sequence at end of block.
emitLastLiterals :: forall h. Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitLastLiterals buf anchor litLen out = do
  let litNib = if litLen >= 15 then 15 else litLen
  void (STArray.push (litNib `shl` 4) out)
  if litLen >= 15 then do
    let rem0 = litLen - 15
    if rem0 < 255 then
      void (STArray.push rem0 out)
    else do
      rRef <- STRef.new rem0
      ST.while ((_ >= 255) <$> STRef.read rRef) do
        void (STArray.push 255 out)
        r <- STRef.read rRef
        void (STRef.write (r - 255) rRef)
      rFinal <- STRef.read rRef
      void (STArray.push rFinal out)
  else pure unit
  if litLen > 0 then
    ST.for 0 litLen \i ->
      void (STArray.push (unsafeByteAt buf (anchor + i) .&. 0xFF) out)
  else pure unit

-- | Clean-byte dictionary history seeding (caller guarantees bytes in 0..255).
seedHashHistoryClean :: forall h. Array Int -> Int -> Int -> STArray h Int -> ST h Unit
seedHashHistoryClean buf histStart histEnd hashTable = do
  ST.for histStart histEnd \p -> do
    let h = hash4Val (readU32LEClean buf p)
    unsafePartial (STArrayPartial.poke h p hashTable)
  pure unit

-- | Cold helper to emit LZ4 extended length >= 255 into pre-allocated `out`, returning new cursor.
writeExtLenLong :: forall h. Int -> STArray h Int -> Int -> ST h Int
writeExtLenLong rem0 out op0 = do
  rRef <- STRef.new rem0
  opRef <- STRef.new op0
  ST.while ((_ >= 255) <$> STRef.read rRef) do
    op <- STRef.read opRef
    unsafePartial (STArrayPartial.poke op 255 out)
    _ <- STRef.write (op + 1) opRef
    r <- STRef.read rRef
    _ <- STRef.write (r - 255) rRef
    pure unit
  rFinal <- STRef.read rRef
  op <- STRef.read opRef
  unsafePartial (STArrayPartial.poke op (rFinal .&. 0xFF) out)
  pure (op + 1)

-- | Emit the mandatory trailing literal-only sequence into a pre-allocated STArray
-- | starting at `outPos`, returning the new output cursor.
emitLastLiteralsTo :: forall h. Array Int -> Int -> Int -> STArray h Int -> Int -> ST h Int
emitLastLiteralsTo buf anchor litLen out outPos = do
  let litNib = if litLen >= 15 then 15 else litLen
  unsafePartial (STArrayPartial.poke outPos ((litNib `shl` 4) .&. 0xFF) out)
  opLit <-
    if litLen >= 15 then do
      let rem0 = litLen - 15
      if rem0 < 255 then do
        unsafePartial (STArrayPartial.poke (outPos + 1) (rem0 .&. 0xFF) out)
        pure (outPos + 2)
      else
        writeExtLenLong rem0 out (outPos + 1)
    else
      pure (outPos + 1)
  if litLen > 0 then do
    ST.for 0 litLen \i ->
      unsafePartial (STArrayPartial.poke (opLit + i) (unsafeByteAt buf (anchor + i) .&. 0xFF) out)
  else pure unit
  pure (opLit + litLen)

-- | Compress an input block with fast LZ4 (no external dictionary).
compressBlock :: Array Int -> Array Int
compressBlock src = compressBlockSlice src 0 (Array.length src) 0

-- | Compress an input block using up to 64 KiB of prefix dictionary history.
compressBlockWithDict :: Array Int -> Array Int -> Array Int
compressBlockWithDict dict src =
  let
    dictLen = Array.length dict
    srcLen = Array.length src
  in
    if srcLen == 0 then []
    else if dictLen == 0 then compressBlockSlice src 0 srcLen 0
    else
      let
        kept = min maxDistance dictLen
        dictSlice = Array.slice (dictLen - kept) dictLen dict
        combined = dictSlice <> src
      in
        compressBlockSlice combined kept srcLen 0

-- | Compress buf[srcStart .. srcStart + srcLen - 1], allowing back-references into
-- | buf[dictStart .. srcStart - 1] (up to 65535 bytes back).
compressBlockSlice :: Array Int -> Int -> Int -> Int -> Array Int
compressBlockSlice buf srcStart srcLen dictStart =
  if srcLen <= 0 then []
  else ST.run do
    let cap = compressBound srcLen
    out <- STArray.unsafeThaw (Array.replicate cap 0)
    written <- compressBlockSliceTo buf srcStart srcLen dictStart out 0
    arr <- STArray.unsafeFreeze out
    pure (Array.slice 0 written arr)

-- | 4x unrolled OR-scan checking whether buf[start .. end - 1] all lie in 0..255.
orScanSlice :: Array Int -> Int -> Int -> Int -> Int
orScanSlice arr i end acc
  | i + 4 <= end =
      orScanSlice arr (i + 4) end
        (acc .|. unsafeByteAt arr i .|. unsafeByteAt arr (i + 1) .|. unsafeByteAt arr (i + 2) .|. unsafeByteAt arr (i + 3))
  | i < end = orScanSlice arr (i + 1) end (acc .|. unsafeByteAt arr i)
  | otherwise = acc

-- | Compress `buf[srcStart .. srcStart + srcLen - 1]` into a pre-allocated `STArray`
-- | starting at `outStart` (caller must provide `>= compressBound srcLen` free slots)
-- | and return the number of compressed bytes written.
-- | Validates `[histStart .. srcEnd)` is already 0..255 (zero-copy fast path) and
-- | delegates to the single unified `compressBlockSliceToClean` kernel.
compressBlockSliceTo :: forall h. Array Int -> Int -> Int -> Int -> STArray h Int -> Int -> ST h Int
compressBlockSliceTo buf srcStart srcLen dictStart out outStart =
  if srcLen <= 0 then pure 0
  else do
    let srcEnd = srcStart + srcLen
    let histStart = max dictStart (srcStart - maxDistance)
    if (orScanSlice buf histStart srcEnd 0 .&. (-256)) == 0 then
      compressBlockSliceToClean buf srcStart srcLen dictStart out outStart
    else do
      let spanLen = srcEnd - histStart
      cleanTmp <- STArray.unsafeThaw (Array.replicate spanLen 0)
      ST.for 0 spanLen \i ->
        unsafePartial (STArrayPartial.poke i (unsafeByteAt buf (histStart + i) .&. 0xFF) cleanTmp)
      cleanBuf <- STArray.unsafeFreeze cleanTmp
      compressBlockSliceToClean cleanBuf (srcStart - histStart) srcLen 0 out outStart

-- | Clean-byte fast LZ4 block compressor for pre-validated (0..255) byte arrays.
-- | Avoids per-byte `& 0xFF` masks on input reads (`readU32LEClean`, `extendBackwardClean`,
-- | `extendForwardClean`) while keeping byte-safe masks on output pokes.
compressBlockSliceToClean :: forall h. Array Int -> Int -> Int -> Int -> STArray h Int -> Int -> ST h Int
compressBlockSliceToClean buf srcStart srcLen dictStart out outStart =
  if srcLen <= 0 then pure 0
  else do
    let srcEnd = srcStart + srcLen
    if srcLen < mfLimit + 1 then do
      endPos <- emitLastLiteralsTo buf srcStart srcLen out outStart
      pure (endPos - outStart)
    else do
      outCapRaw <- STArray.length out
      let outCap = outCapRaw .|. 0
      hashTable <- STArray.unsafeThaw (Array.replicate (hashTableSize + 1) (-1))
      let histStart = max dictStart (srcStart - maxDistance)

      if histStart < srcStart then
        seedHashHistoryClean buf histStart (min srcStart (srcEnd - 3)) hashTable
      else pure unit

      let mflimitPos = srcEnd - mfLimit
      let matchlimitPos = srcEnd - lastLiterals

      anchorRef <- STRef.new srcStart
      ipRef <- STRef.new srcStart
      attemptsRef <- STRef.new (1 `shl` skipTrigger)
      outPosRef <- STRef.new outStart

      if histStart == srcStart then do
        let h0 = hash4Val (readU32LEClean buf srcStart)
        unsafePartial (STArrayPartial.poke h0 srcStart hashTable)
        _ <- STRef.write (srcStart + 1) ipRef
        pure unit
      else pure unit

      ST.while ((_ <= mflimitPos) <$> STRef.read ipRef) do
        curIp <- STRef.read ipRef
        attempts <- STRef.read attemptsRef
        let curVal = readU32LEClean buf curIp
        let h = hash4Val curVal
        ref <- unsafePartial (STArrayPartial.peek h hashTable)
        unsafePartial (STArrayPartial.poke h curIp hashTable)
        let dist = curIp - ref
        if ref < histStart
          || dist <= 0
          || dist > maxDistance
          || readU32LEClean buf ref /= curVal
        then do
          _ <- STRef.write (attempts + 1) attemptsRef
          _ <- STRef.write (curIp + (attempts `zshr` skipTrigger)) ipRef
          pure unit
        else do
          anchor <- STRef.read anchorRef
          let offset = dist
          let
            matchIp =
              if curIp > anchor && ref > histStart && unsafeByteAt buf (curIp - 1) == unsafeByteAt buf (ref - 1) then
                extendBackwardClean buf anchor histStart (curIp - 1) (ref - 1)
              else
                curIp
          let matchRef = matchIp - offset
          let fwdIp0 = matchIp + minMatch
          let fwdRef0 = matchRef + minMatch
          let matchEnd = extendForwardClean buf fwdIp0 fwdRef0 matchlimitPos

          let litLen = matchIp - anchor
          let matchCode = matchEnd - fwdIp0
          let litNib = if litLen >= 15 then 15 else litLen
          let matchNib = if matchCode >= 15 then 15 else matchCode
          op0 <- STRef.read outPosRef
          unsafePartial (STArrayPartial.poke op0 (((litNib `shl` 4) .|. matchNib) .&. 0xFF) out)
          opLit <-
            if litLen >= 15 then do
              let rem0 = litLen - 15
              if rem0 < 255 then do
                unsafePartial (STArrayPartial.poke (op0 + 1) (rem0 .&. 0xFF) out)
                pure (op0 + 2)
              else
                writeExtLenLong rem0 out (op0 + 1)
            else
              pure (op0 + 1)
          if litLen > 0 then do
            let q8 = (litLen + 7) `zshr` 3
            let wildLen = q8 `shl` 3
            if anchor + wildLen <= srcEnd && opLit + wildLen <= outCap then
              ST.for 0 q8 \qi -> do
                let off = qi `shl` 3
                let si = anchor + off
                let di = opLit + off
                unsafePartial (STArrayPartial.poke di (unsafeByteAt buf si .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 1) (unsafeByteAt buf (si + 1) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 2) (unsafeByteAt buf (si + 2) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 3) (unsafeByteAt buf (si + 3) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 4) (unsafeByteAt buf (si + 4) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 5) (unsafeByteAt buf (si + 5) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 6) (unsafeByteAt buf (si + 6) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 7) (unsafeByteAt buf (si + 7) .&. 0xFF) out)
            else
              ST.for 0 litLen \i ->
                unsafePartial (STArrayPartial.poke (opLit + i) (unsafeByteAt buf (anchor + i) .&. 0xFF) out)
          else pure unit
          let opOff = opLit + litLen
          unsafePartial (STArrayPartial.poke opOff (offset .&. 0xFF) out)
          unsafePartial (STArrayPartial.poke (opOff + 1) ((offset `zshr` 8) .&. 0xFF) out)
          opAfter <-
            if matchCode >= 15 then do
              let rem0 = matchCode - 15
              if rem0 < 255 then do
                unsafePartial (STArrayPartial.poke (opOff + 2) (rem0 .&. 0xFF) out)
                pure (opOff + 3)
              else
                writeExtLenLong rem0 out (opOff + 2)
            else
              pure (opOff + 2)

          _ <- STRef.write (1 `shl` skipTrigger) attemptsRef
          _ <- STRef.write opAfter outPosRef
          _ <- STRef.write matchEnd anchorRef
          _ <- STRef.write matchEnd ipRef

          if matchEnd <= mflimitPos then do
            let p2 = matchEnd - 2
            let h2 = hash4Val (readU32LEClean buf p2)
            unsafePartial (STArrayPartial.poke h2 p2 hashTable)
          else pure unit

      finalAnchor <- STRef.read anchorRef
      finalOp <- STRef.read outPosRef
      endPos <- emitLastLiteralsTo buf finalAnchor (srcEnd - finalAnchor) out finalOp
      pure (endPos - outStart)

-- | Compress `buf[srcStart .. srcStart + srcLen - 1]` by appending directly into `out`.
compressBlockSliceInto :: forall h. Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Int
compressBlockSliceInto buf srcStart srcLen dictStart out =
  if srcLen <= 0 then pure 0
  else do
    let cap = compressBound srcLen
    tmp <- STArray.unsafeThaw (Array.replicate cap 0)
    written <- compressBlockSliceTo buf srcStart srcLen dictStart tmp 0
    ST.for 0 written \i -> do
      b <- unsafePartial (STArrayPartial.peek i tmp)
      void (STArray.push b out)
    pure written

-- | Helper for HC: compute max search attempts from compression level (3..12).
hcMaxAttempts :: Int -> Int
hcMaxAttempts level
  | level <= 3 = 8
  | level == 4 = 16
  | level == 5 = 32
  | level == 6 = 64
  | level == 7 = 128
  | level == 8 = 256
  | level == 9 = 512
  | level == 10 = 1024
  | level == 11 = 2048
  | otherwise = 4096

-- | Compress an input block with LZ4-HC (levels 3..12; levels <= 2 use fast mode).
compressBlockHC :: Int -> Array Int -> Array Int
compressBlockHC level src =
  if level <= 2 then compressBlock src
  else compressBlockHCSlice level src 0 (Array.length src) 0

-- | Compress an input block with LZ4-HC and optional prefix dictionary history.
compressBlockHCWithDict :: Int -> Array Int -> Array Int -> Array Int
compressBlockHCWithDict level dict src =
  if level <= 2 then compressBlockWithDict dict src
  else
    let
      dictLen = Array.length dict
      srcLen = Array.length src
    in
      if srcLen == 0 then []
      else if dictLen == 0 then compressBlockHCSlice level src 0 srcLen 0
      else
        let
          kept = min maxDistance dictLen
          dictSlice = Array.slice (dictLen - kept) dictLen dict
          combined = dictSlice <> src
        in
          compressBlockHCSlice level combined kept srcLen 0

-- | Top-level HC hash-chain insertion helper.
hcInsertRange :: forall h. Array Int -> Int -> Int -> STArray h Int -> STArray h Int -> ST h Unit
hcInsertRange buf start end hashTable chainTable = do
  ST.for start end \p -> do
    let b0 = unsafeByteAt buf p .&. 0xFF
    let b1 = unsafeByteAt buf (p + 1) .&. 0xFF
    let b2 = unsafeByteAt buf (p + 2) .&. 0xFF
    let b3 = unsafeByteAt buf (p + 3) .&. 0xFF
    let h = hcHash4Bytes b0 b1 b2 b3
    prev <- unsafePartial (STArrayPartial.peek h hashTable)
    let delta = if prev < 0 || (p - prev) > maxDistance then maxDistance else (p - prev)
    unsafePartial (STArrayPartial.poke (p .&. hcChainMask) delta chainTable)
    unsafePartial (STArrayPartial.poke h p hashTable)
  pure unit

-- | Top-level HC best-match finder.
-- | Stores matched reference position in `hashTable[hcHashTableSize]`.
hcFindBest
  :: forall h
   . Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> STArray h Int
  -> STArray h Int
  -> ST h Int
hcFindBest buf histStart matchlimitPos maxAttempts pos hashTable chainTable = do
  let b0 = unsafeByteAt buf pos .&. 0xFF
  let b1 = unsafeByteAt buf (pos + 1) .&. 0xFF
  let b2 = unsafeByteAt buf (pos + 2) .&. 0xFF
  let b3 = unsafeByteAt buf (pos + 3) .&. 0xFF
  let curVal = b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24)
  let h = hcHash4Bytes b0 b1 b2 b3
  headRef <- unsafePartial (STArrayPartial.peek h hashTable)
  let lowLimit = max histStart (pos - maxDistance)
  if headRef < lowLimit || headRef >= pos then do
    unsafePartial (STArrayPartial.poke hcHashTableSize (-1) hashTable)
    pure (minMatch - 1)
  else do
    bestLenRef <- STRef.new (minMatch - 1)
    bestRefRef <- STRef.new (-1)
    candRef <- STRef.new headRef
    remRef <- STRef.new maxAttempts
    ST.while (do
      c <- STRef.read candRef
      if c < lowLimit || c >= pos then pure false
      else do
        r <- STRef.read remRef
        pure (r > 0)
    ) do
      c <- STRef.read candRef
      r <- STRef.read remRef
      void (STRef.write (r - 1) remRef)
      bestLen <- STRef.read bestLenRef
      let checkIdx = pos + bestLen
      if checkIdx < matchlimitPos
        && (unsafeByteAt buf checkIdx .&. 0xFF) == (unsafeByteAt buf (c + bestLen) .&. 0xFF)
        && readU32LE buf c == curVal
      then do
        let ml = extendForward buf (pos + minMatch) (c + minMatch) matchlimitPos - pos
        if ml > bestLen then do
          void (STRef.write ml bestLenRef)
          void (STRef.write c bestRefRef)
        else pure unit
      else pure unit
      delta <- unsafePartial (STArrayPartial.peek (c .&. hcChainMask) chainTable)
      if delta <= 0 || delta >= maxDistance then
        void (STRef.write (-1) candRef)
      else
        void (STRef.write (c - delta) candRef)
    br <- STRef.read bestRefRef
    unsafePartial (STArrayPartial.poke hcHashTableSize br hashTable)
    bl <- STRef.read bestLenRef
    pure (bl .|. 0)

-- | LZ4-HC hash-chain compressor with 1-step lazy match evaluation on buf[srcStart .. srcStart + srcLen - 1].
compressBlockHCSlice :: Int -> Array Int -> Int -> Int -> Int -> Array Int
compressBlockHCSlice level buf srcStart srcLen dictStart =
  if level <= 2 then compressBlockSlice buf srcStart srcLen dictStart
  else if srcLen <= 0 then []
  else ST.run do
    out <- STArray.new
    _ <- compressBlockHCSliceInto level buf srcStart srcLen dictStart out
    STArray.unsafeFreeze out

-- | LZ4-HC compressor writing directly into an existing `STArray`.
compressBlockHCSliceInto :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Int
compressBlockHCSliceInto level buf srcStart srcLen dictStart out =
  if level <= 2 then compressBlockSliceInto buf srcStart srcLen dictStart out
  else if srcLen <= 0 then pure 0
  else do
    outBeforeRaw <- STArray.length out
    let outBefore = outBeforeRaw .|. 0
    let srcEnd = srcStart + srcLen
    if srcLen < mfLimit + 1 then do
      emitLastLiterals buf srcStart srcLen out
      outAfterRaw <- STArray.length out
      pure ((outAfterRaw .|. 0) - outBefore)
    else do
      hashTable <- STArray.unsafeThaw (Array.replicate (hcHashTableSize + 1) (-1))
      chainTable <- STArray.unsafeThaw (Array.replicate hcChainSize maxDistance)
      let histStart = max dictStart (srcStart - maxDistance)
      let mflimitPos = srcEnd - mfLimit
      let matchlimitPos = srcEnd - lastLiterals
      let maxAttempts = hcMaxAttempts level
      let maxInsert = srcEnd - 3

      nextToUpdateRef <- STRef.new histStart
      anchorRef <- STRef.new srcStart
      ipRef <- STRef.new srcStart

      ST.while ((_ <= mflimitPos) <$> STRef.read ipRef) do
        ip <- STRef.read ipRef
        ntu1 <- STRef.read nextToUpdateRef
        let lim1 = min ip maxInsert
        if ntu1 < lim1 then do
          hcInsertRange buf ntu1 lim1 hashTable chainTable
          void (STRef.write lim1 nextToUpdateRef)
        else pure unit
        len1 <- hcFindBest buf histStart matchlimitPos maxAttempts ip hashTable chainTable
        if len1 < minMatch then
          void (STRef.write (ip + 1) ipRef)
        else do
          ref1 <- unsafePartial (STArrayPartial.peek hcHashTableSize hashTable)
          bestIpRef <- STRef.new ip
          bestLenRef <- STRef.new len1
          bestRefRef <- STRef.new ref1
          lazyDoneRef <- STRef.new false
          ST.while (not <$> STRef.read lazyDoneRef) do
            curIp <- STRef.read bestIpRef
            curLen <- STRef.read bestLenRef
            if curIp + 1 <= mflimitPos then do
              let nextProbe = curIp + 1
              ntu2 <- STRef.read nextToUpdateRef
              let lim2 = min nextProbe maxInsert
              if ntu2 < lim2 then do
                hcInsertRange buf ntu2 lim2 hashTable chainTable
                void (STRef.write lim2 nextToUpdateRef)
              else pure unit
              len2 <- hcFindBest buf histStart matchlimitPos maxAttempts nextProbe hashTable chainTable
              if len2 > curLen then do
                ref2 <- unsafePartial (STArrayPartial.peek hcHashTableSize hashTable)
                void (STRef.write nextProbe bestIpRef)
                void (STRef.write len2 bestLenRef)
                void (STRef.write ref2 bestRefRef)
              else
                void (STRef.write true lazyDoneRef)
            else
              void (STRef.write true lazyDoneRef)

          emitIp <- STRef.read bestIpRef
          emitLen <- STRef.read bestLenRef
          emitRef <- STRef.read bestRefRef
          anchor <- STRef.read anchorRef
          emitSequence buf anchor (emitIp - anchor) (emitIp - emitRef) (emitLen - minMatch) out
          let nextPos = emitIp + emitLen
          void (STRef.write nextPos anchorRef)
          void (STRef.write nextPos ipRef)

      finalAnchor <- STRef.read anchorRef
      emitLastLiterals buf finalAnchor (srcEnd - finalAnchor) out
      outAfterRaw <- STArray.length out
      pure ((outAfterRaw .|. 0) - outBefore)

-- | Decompress an LZ4 block (no dictionary) with an explicit maximum output size guard.
decompressBlock :: Int -> Array Int -> Either LZ4Error (Array Int)
decompressBlock maxOutputSize src = decompressBlockWithDict [] maxOutputSize src

-- | Decompress an LZ4 block with an optional prefix dictionary (up to 64 KiB) and output size guard.
decompressBlockWithDict :: Array Int -> Int -> Array Int -> Either LZ4Error (Array Int)
decompressBlockWithDict dict maxOutputSize src =
  let
    srcLen = Array.length src
  in
    if maxOutputSize < 0 then Left (OutputLimitExceeded 0 maxOutputSize)
    else if srcLen == 0 then Right []
    else ST.run do
      let dictLen = Array.length dict
      let kept = min maxDistance dictLen
      if kept == 0 then do
        let est = if srcLen > 268435456 then maxOutputSize else min maxOutputSize (max 4096 (srcLen * 3))
        out <- STArray.unsafeThaw (Array.replicate est 0)
        res <- decompressBlockSliceDirect src 0 srcLen 0 maxOutputSize out 0 est
        case res of
          Left err -> pure (Left err)
          Right decodedLen ->
            if decodedLen >= 0 then do
              frozen <- STArray.unsafeFreeze out
              if decodedLen == est then pure (Right frozen)
              else pure (Right (Array.slice 0 decodedLen frozen))
            else do
              outDyn <- STArray.new
              resDyn <- decompressBlockSliceInto src 0 srcLen 0 maxOutputSize outDyn
              case resDyn of
                Left err -> pure (Left err)
                Right _ -> do
                  frozen <- STArray.unsafeFreeze outDyn
                  pure (Right frozen)
      else do
        out <- STArray.new
        copyBytes dict (dictLen - kept) kept out
        res <- decompressBlockSliceInto src 0 srcLen 0 maxOutputSize out
        case res of
          Left err -> pure (Left err)
          Right decodedLen -> do
            frozen <- STArray.unsafeFreeze out
            pure (Right (Array.slice kept (kept + decodedLen) frozen))

-- | Pure cold helper for LZ4 extended length (only called when nibble == 15).
-- | Returns `pAfter` (> 0) on success, `-1` on EOF, `-2` on output-limit overflow.
scanExtLenEnd :: Array Int -> Int -> Int -> Int -> Int
scanExtLenEnd src p srcEnd remBudget
  | p >= srcEnd = -1
  | otherwise =
      let
        b = unsafeByteAt src p .&. 0xFF
      in
        if b > remBudget then -2
        else if b /= 255 then p + 1
        else scanExtLenEnd src (p + 1) srcEnd (remBudget - 255)

-- | Cold exact overflow total output length for `OutputLimitExceeded` error reporting.
scanExtLenOverflow :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scanExtLenOverflow src p srcEnd acc remOut baseOut maxOut
  | p >= srcEnd = maxOut + 1
  | otherwise =
      let
        b = unsafeByteAt src p .&. 0xFF
        nextAcc = acc + b
      in
        if nextAcc < 0 then maxOut + 1
        else if nextAcc > remOut then baseOut + nextAcc
        else scanExtLenOverflow src (p + 1) srcEnd nextAcc remOut baseOut maxOut

-- | Fast match copy inside a pre-allocated output STArray (compiles to `__st(&mut Vec<i32>)`
-- | in purust and hoisted `[]int32` in gopurs, keeping `decompressBlockSliceDirect` compact).
copyMatchDirect :: forall h. Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
copyMatchDirect matchSrc totalOutPos matchLen offset out =
  if offset == 1 then do
    b <- unsafePartial (STArrayPartial.peek matchSrc out)
    let qM = matchLen `zshr` 2
    if qM > 0 then
      ST.for 0 qM \qi -> do
        let di = totalOutPos + (qi `shl` 2)
        unsafePartial (STArrayPartial.poke di b out)
        unsafePartial (STArrayPartial.poke (di + 1) b out)
        unsafePartial (STArrayPartial.poke (di + 2) b out)
        unsafePartial (STArrayPartial.poke (di + 3) b out)
    else pure unit
    let tailOff = qM `shl` 2
    let remM = matchLen .&. 3
    if remM > 0 then
      ST.for 0 remM \r ->
        unsafePartial (STArrayPartial.poke (totalOutPos + tailOff + r) b out)
    else pure unit
  else if offset >= 8 && matchLen >= 8 then do
    let q8 = matchLen `zshr` 3
    ST.for 0 q8 \qi -> do
      let off = qi `shl` 3
      let si = matchSrc + off
      let di = totalOutPos + off
      b0 <- unsafePartial (STArrayPartial.peek si out)
      b1 <- unsafePartial (STArrayPartial.peek (si + 1) out)
      b2 <- unsafePartial (STArrayPartial.peek (si + 2) out)
      b3 <- unsafePartial (STArrayPartial.peek (si + 3) out)
      b4 <- unsafePartial (STArrayPartial.peek (si + 4) out)
      b5 <- unsafePartial (STArrayPartial.peek (si + 5) out)
      b6 <- unsafePartial (STArrayPartial.peek (si + 6) out)
      b7 <- unsafePartial (STArrayPartial.peek (si + 7) out)
      unsafePartial (STArrayPartial.poke di b0 out)
      unsafePartial (STArrayPartial.poke (di + 1) b1 out)
      unsafePartial (STArrayPartial.poke (di + 2) b2 out)
      unsafePartial (STArrayPartial.poke (di + 3) b3 out)
      unsafePartial (STArrayPartial.poke (di + 4) b4 out)
      unsafePartial (STArrayPartial.poke (di + 5) b5 out)
      unsafePartial (STArrayPartial.poke (di + 6) b6 out)
      unsafePartial (STArrayPartial.poke (di + 7) b7 out)
    let tailOff = q8 `shl` 3
    let remM = matchLen .&. 7
    if remM > 0 then
      ST.for 0 remM \r -> do
        b <- unsafePartial (STArrayPartial.peek (matchSrc + tailOff + r) out)
        unsafePartial (STArrayPartial.poke (totalOutPos + tailOff + r) b out)
    else pure unit
  else if offset >= 4 then do
    let qM = matchLen `zshr` 2
    ST.for 0 qM \qi -> do
      let off = qi `shl` 2
      let si = matchSrc + off
      let di = totalOutPos + off
      b0 <- unsafePartial (STArrayPartial.peek si out)
      b1 <- unsafePartial (STArrayPartial.peek (si + 1) out)
      b2 <- unsafePartial (STArrayPartial.peek (si + 2) out)
      b3 <- unsafePartial (STArrayPartial.peek (si + 3) out)
      unsafePartial (STArrayPartial.poke di b0 out)
      unsafePartial (STArrayPartial.poke (di + 1) b1 out)
      unsafePartial (STArrayPartial.poke (di + 2) b2 out)
      unsafePartial (STArrayPartial.poke (di + 3) b3 out)
    let tailOff = qM `shl` 2
    let remM = matchLen .&. 3
    if remM > 0 then
      ST.for 0 remM \r -> do
        b <- unsafePartial (STArrayPartial.peek (matchSrc + tailOff + r) out)
        unsafePartial (STArrayPartial.poke (totalOutPos + tailOff + r) b out)
    else pure unit
  else
    ST.for 0 matchLen \k -> do
      b <- unsafePartial (STArrayPartial.peek (matchSrc + k) out)
      unsafePartial (STArrayPartial.poke (totalOutPos + k) b out)

-- | Zero-push LZ4 block decompressor writing directly via `STArray.Partial.poke` into
-- | a pre-allocated buffer `out[outStart .. outStart + outCap - 1]`.
-- | Returns `Right (-1)` if decoded output exceeds `outCap` (while still <= `maxOutputSize`),
-- | signaling the caller to fall back to dynamic growth.
decompressBlockSliceDirect
  :: forall h
   . Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> STArray h Int
  -> Int
  -> Int
  -> ST h (Either LZ4Error Int)
decompressBlockSliceDirect src srcOffset srcLen historyStart maxOutputSize out outStart outCap =
  if maxOutputSize < 0 then pure (Left (OutputLimitExceeded 0 maxOutputSize))
  else if srcLen <= 0 then pure (Right 0)
  else do
    let srcEnd = srcOffset + srcLen
    let effMax = if maxOutputSize < outCap then maxOutputSize else outCap
    inPosRef <- STRef.new srcOffset
    outLenRef <- STRef.new 0
    errCodeRef <- STRef.new 0
    errA1Ref <- STRef.new 0
    errA2Ref <- STRef.new 0
    hasMatchRef <- STRef.new false

    ST.while ((_ < srcEnd) <$> STRef.read inPosRef) do
      p0 <- STRef.read inPosRef
      let token = unsafeByteAt src p0 .&. 0xFF
      let p1 = p0 + 1
      let litNib = token `zshr` 4
      curOut <- STRef.read outLenRef
      let remOut = maxOutputSize - curOut
      let pLit =
            if litNib < 15 then p1
            else if p1 < srcEnd && (unsafeByteAt src p1 .&. 0xFF) < 255 then
              if (unsafeByteAt src p1 .&. 0xFF) <= remOut - 15 then p1 + 1 else -2
            else scanExtLenEnd src p1 srcEnd (remOut - 15)
      if pLit < 0 then do
        if pLit == (-1) then do
          _ <- STRef.write 1 errCodeRef
          _ <- STRef.write srcEnd inPosRef
          pure unit
        else do
          _ <- STRef.write (scanExtLenOverflow src p1 srcEnd 15 remOut curOut maxOutputSize) errA1Ref
          _ <- STRef.write 2 errCodeRef
          _ <- STRef.write srcEnd inPosRef
          pure unit
      else do
        let
          litLen =
            if litNib < 15 then litNib
            else if pLit == p1 + 1 then 15 + (unsafeByteAt src p1 .&. 0xFF)
            else 15 + (pLit - p1 - 1) * 255 + (unsafeByteAt src (pLit - 1) .&. 0xFF)
        if litLen > srcEnd - pLit then do
          _ <- STRef.write 3 errCodeRef
          _ <- STRef.write srcEnd inPosRef
          pure unit
        else if curOut + litLen > effMax then do
          if litLen > remOut then do
            _ <- STRef.write (curOut + litLen) errA1Ref
            _ <- STRef.write 2 errCodeRef
            _ <- STRef.write srcEnd inPosRef
            pure unit
          else do
            _ <- STRef.write 9 errCodeRef
            _ <- STRef.write srcEnd inPosRef
            pure unit
        else do
          let dstLit = outStart + curOut
          if litLen > 0 then do
            let q8 = (litLen + 7) `zshr` 3
            let wildLen = q8 `shl` 3
            if pLit + wildLen <= srcEnd && dstLit + wildLen <= outCap then
              ST.for 0 q8 \qi -> do
                let off = qi `shl` 3
                let si = pLit + off
                let di = dstLit + off
                unsafePartial (STArrayPartial.poke di (unsafeByteAt src si .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 1) (unsafeByteAt src (si + 1) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 2) (unsafeByteAt src (si + 2) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 3) (unsafeByteAt src (si + 3) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 4) (unsafeByteAt src (si + 4) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 5) (unsafeByteAt src (si + 5) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 6) (unsafeByteAt src (si + 6) .&. 0xFF) out)
                unsafePartial (STArrayPartial.poke (di + 7) (unsafeByteAt src (si + 7) .&. 0xFF) out)
            else
              ST.for 0 litLen \i ->
                unsafePartial (STArrayPartial.poke (dstLit + i) (unsafeByteAt src (pLit + i) .&. 0xFF) out)
          else pure unit
          let pAfterLit = pLit + litLen
          let outAfterLit = curOut + litLen
          _ <- STRef.write pAfterLit inPosRef
          _ <- STRef.write outAfterLit outLenRef

          if pAfterLit == srcEnd then do
            hasMatch <- STRef.read hasMatchRef
            if hasMatch && litLen < lastLiterals then do
              _ <- STRef.write 4 errCodeRef
              pure unit
            else pure unit
          else if pAfterLit + 2 > srcEnd then do
            _ <- STRef.write 5 errCodeRef
            _ <- STRef.write srcEnd inPosRef
            pure unit
          else do
            let offset = readU16LE src pAfterLit
            let pAfterOff = pAfterLit + 2
            let totalOutPos = outStart + outAfterLit
            let histSpan = totalOutPos - historyStart
            -- `offset` is 16-bit (<= 65535 == maxDistance), so `offset > histSpan` is exact.
            if offset == 0 || offset > histSpan then do
              let availHistory = if histSpan > maxDistance then maxDistance else histSpan
              _ <- STRef.write offset errA1Ref
              _ <- STRef.write availHistory errA2Ref
              _ <- STRef.write 6 errCodeRef
              _ <- STRef.write srcEnd inPosRef
              pure unit
            else do
              let matchNib = token .&. 0x0F
              let initML = matchNib + minMatch
              let remAfterLit = maxOutputSize - outAfterLit
              let pAfterML =
                    if matchNib < 15 then pAfterOff
                    else if pAfterOff < srcEnd && (unsafeByteAt src pAfterOff .&. 0xFF) < 255 then
                      if (unsafeByteAt src pAfterOff .&. 0xFF) <= remAfterLit - initML then pAfterOff + 1 else -2
                    else scanExtLenEnd src pAfterOff srcEnd (remAfterLit - initML)
              if pAfterML < 0 then do
                if pAfterML == (-1) then do
                  _ <- STRef.write 7 errCodeRef
                  _ <- STRef.write srcEnd inPosRef
                  pure unit
                else do
                  _ <- STRef.write (scanExtLenOverflow src pAfterOff srcEnd initML remAfterLit outAfterLit maxOutputSize) errA1Ref
                  _ <- STRef.write 2 errCodeRef
                  _ <- STRef.write srcEnd inPosRef
                  pure unit
              else do
                let
                  matchLen =
                    if matchNib < 15 then initML
                    else if pAfterML == pAfterOff + 1 then initML + (unsafeByteAt src pAfterOff .&. 0xFF)
                    else initML + (pAfterML - pAfterOff - 1) * 255 + (unsafeByteAt src (pAfterML - 1) .&. 0xFF)
                _ <- STRef.write pAfterML inPosRef
                if outAfterLit + matchLen > effMax then do
                  if matchLen > remAfterLit then do
                    _ <- STRef.write (outAfterLit + matchLen) errA1Ref
                    _ <- STRef.write 2 errCodeRef
                    _ <- STRef.write srcEnd inPosRef
                    pure unit
                  else do
                    _ <- STRef.write 9 errCodeRef
                    _ <- STRef.write srcEnd inPosRef
                    pure unit
                else if pAfterML == srcEnd then do
                  _ <- STRef.write 8 errCodeRef
                  pure unit
                else do
                  _ <- STRef.write true hasMatchRef
                  let matchSrc = totalOutPos - offset
                  let q8M = (matchLen + 7) `zshr` 3
                  let wildMLen = q8M `shl` 3
                  if offset >= 8 && totalOutPos + wildMLen <= outCap then
                    ST.for 0 q8M \qi -> do
                      let off = qi `shl` 3
                      let si = matchSrc + off
                      let di = totalOutPos + off
                      b0 <- unsafePartial (STArrayPartial.peek si out)
                      b1 <- unsafePartial (STArrayPartial.peek (si + 1) out)
                      b2 <- unsafePartial (STArrayPartial.peek (si + 2) out)
                      b3 <- unsafePartial (STArrayPartial.peek (si + 3) out)
                      b4 <- unsafePartial (STArrayPartial.peek (si + 4) out)
                      b5 <- unsafePartial (STArrayPartial.peek (si + 5) out)
                      b6 <- unsafePartial (STArrayPartial.peek (si + 6) out)
                      b7 <- unsafePartial (STArrayPartial.peek (si + 7) out)
                      unsafePartial (STArrayPartial.poke di b0 out)
                      unsafePartial (STArrayPartial.poke (di + 1) b1 out)
                      unsafePartial (STArrayPartial.poke (di + 2) b2 out)
                      unsafePartial (STArrayPartial.poke (di + 3) b3 out)
                      unsafePartial (STArrayPartial.poke (di + 4) b4 out)
                      unsafePartial (STArrayPartial.poke (di + 5) b5 out)
                      unsafePartial (STArrayPartial.poke (di + 6) b6 out)
                      unsafePartial (STArrayPartial.poke (di + 7) b7 out)
                  else
                    copyMatchDirect matchSrc totalOutPos matchLen offset out
                  _ <- STRef.write (outAfterLit + matchLen) outLenRef
                  pure unit

    finalErr <- STRef.read errCodeRef
    if finalErr == 9 then
      pure (Right (-1))
    else if finalErr /= 0 then do
      a1 <- STRef.read errA1Ref
      a2 <- STRef.read errA2Ref
      pure (Left (decodeBlockErr finalErr a1 a2 maxOutputSize))
    else do
      finalLen <- STRef.read outLenRef
      pure (Right (finalLen .|. 0))

-- | Cold error constructor for integer error codes in `decompressBlockSliceInto`.
decodeBlockErr :: Int -> Int -> Int -> Int -> LZ4Error
decodeBlockErr code a1 a2 maxOutputSize
  | code == 1 = UnexpectedEOF "literal length extension"
  | code == 2 = OutputLimitExceeded a1 maxOutputSize
  | code == 3 = UnexpectedEOF "literal payload"
  | code == 4 = CorruptBlock "fewer than 5 trailing literals after match"
  | code == 5 = UnexpectedEOF "match offset"
  | code == 6 = InvalidOffset a1 a2
  | code == 7 = UnexpectedEOF "match length extension"
  | otherwise = CorruptBlock "block ended after match without trailing literals"

-- | Core zero-copy LZ4 block decompressor into an existing STArray output buffer.
-- | Reads src[srcOffset .. srcOffset + srcLen - 1] and appends decoded bytes to `out`.
-- | Uses inline extended-length decoding over hoisted `src`, fast literal copy,
-- | and 4x unrolled match copy via `STArray.Partial.peek`.
decompressBlockSliceInto
  :: forall h
   . Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> STArray h Int
  -> ST h (Either LZ4Error Int)
decompressBlockSliceInto src srcOffset srcLen historyStart maxOutputSize out =
  if maxOutputSize < 0 then pure (Left (OutputLimitExceeded 0 maxOutputSize))
  else if srcLen <= 0 then pure (Right 0)
  else do
    let srcEnd = srcOffset + srcLen
    outStartRaw <- STArray.length out
    let outStart = outStartRaw .|. 0
    inPosRef <- STRef.new srcOffset
    outLenRef <- STRef.new 0
    errCodeRef <- STRef.new 0
    errA1Ref <- STRef.new 0
    errA2Ref <- STRef.new 0
    doneRef <- STRef.new false
    hasMatchRef <- STRef.new false
    extLenRef <- STRef.new 0
    extPosRef <- STRef.new 0
    extContRef <- STRef.new false

    ST.while (do
      d <- STRef.read doneRef
      if d then pure false
      else do
        ec <- STRef.read errCodeRef
        if ec /= 0 then pure false
        else do
          p <- STRef.read inPosRef
          pure (p < srcEnd)
    ) do
      p0 <- STRef.read inPosRef
      let token = unsafeByteAt src p0 .&. 0xFF
      let p1 = p0 + 1
      let litNib = token `zshr` 4
      curOut <- STRef.read outLenRef
      let remOut = maxOutputSize - curOut

      -- Decode literal length (inline over hoisted `src`, zero Rc::clone or / 255).
      void (STRef.write litNib extLenRef)
      void (STRef.write p1 extPosRef)
      if litNib == 15 then do
        void (STRef.write true extContRef)
        ST.while (STRef.read extContRef) do
          ep <- STRef.read extPosRef
          if ep >= srcEnd then do
            void (STRef.write 1 errCodeRef)
            void (STRef.write false extContRef)
          else do
            let b = unsafeByteAt src ep .&. 0xFF
            el <- STRef.read extLenRef
            let nextEl = el + b
            void (STRef.write (ep + 1) extPosRef)
            if nextEl < 0 then do
              void (STRef.write (maxOutputSize + 1) errA1Ref)
              void (STRef.write 2 errCodeRef)
              void (STRef.write false extContRef)
            else if nextEl > remOut then do
              void (STRef.write (curOut + nextEl) errA1Ref)
              void (STRef.write 2 errCodeRef)
              void (STRef.write false extContRef)
            else do
              void (STRef.write nextEl extLenRef)
              if b /= 255 then
                void (STRef.write false extContRef)
              else pure unit
      else pure unit

      ec1 <- STRef.read errCodeRef
      if ec1 /= 0 then pure unit
      else do
        litLen <- STRef.read extLenRef
        pLit <- STRef.read extPosRef
        if litLen > srcEnd - pLit then
          void (STRef.write 3 errCodeRef)
        else if litLen > remOut then do
          void (STRef.write (curOut + litLen) errA1Ref)
          void (STRef.write 2 errCodeRef)
        else do
          if litLen > 0 then do
            let qLit = litLen `zshr` 2
            ST.for 0 qLit \qi -> do
              let idx = pLit + (qi `shl` 2)
              void (STArray.push (unsafeByteAt src idx .&. 0xFF) out)
              void (STArray.push (unsafeByteAt src (idx + 1) .&. 0xFF) out)
              void (STArray.push (unsafeByteAt src (idx + 2) .&. 0xFF) out)
              void (STArray.push (unsafeByteAt src (idx + 3) .&. 0xFF) out)
            let litTail = pLit + (qLit `shl` 2)
            let remLit = litLen .&. 3
            ST.for 0 remLit \i ->
              void (STArray.push (unsafeByteAt src (litTail + i) .&. 0xFF) out)
          else pure unit
          let pAfterLit = pLit + litLen
          let outAfterLit = curOut + litLen
          void (STRef.write pAfterLit inPosRef)
          void (STRef.write outAfterLit outLenRef)

          if pAfterLit == srcEnd then do
            hasMatch <- STRef.read hasMatchRef
            if hasMatch && litLen < lastLiterals then
              void (STRef.write 4 errCodeRef)
            else
              void (STRef.write true doneRef)
          else if pAfterLit + 2 > srcEnd then
            void (STRef.write 5 errCodeRef)
          else do
            let offset = readU16LE src pAfterLit
            let pAfterOff = pAfterLit + 2
            let totalOutPos = outStart + outAfterLit
            let availHistory = min maxDistance (totalOutPos - historyStart)
            if offset == 0 || offset > availHistory then do
              void (STRef.write offset errA1Ref)
              void (STRef.write availHistory errA2Ref)
              void (STRef.write 6 errCodeRef)
            else do
              let matchNib = token .&. 0x0F
              let initML = matchNib + minMatch
              let remAfterLit = maxOutputSize - outAfterLit

              -- Decode match length (inline over hoisted `src`).
              void (STRef.write initML extLenRef)
              void (STRef.write pAfterOff extPosRef)
              if matchNib == 15 then do
                void (STRef.write true extContRef)
                ST.while (STRef.read extContRef) do
                  ep <- STRef.read extPosRef
                  if ep >= srcEnd then do
                    void (STRef.write 7 errCodeRef)
                    void (STRef.write false extContRef)
                  else do
                    let b = unsafeByteAt src ep .&. 0xFF
                    el <- STRef.read extLenRef
                    let nextEl = el + b
                    void (STRef.write (ep + 1) extPosRef)
                    if nextEl < 0 then do
                      void (STRef.write (maxOutputSize + 1) errA1Ref)
                      void (STRef.write 2 errCodeRef)
                      void (STRef.write false extContRef)
                    else if nextEl > remAfterLit then do
                      void (STRef.write (outAfterLit + nextEl) errA1Ref)
                      void (STRef.write 2 errCodeRef)
                      void (STRef.write false extContRef)
                    else do
                      void (STRef.write nextEl extLenRef)
                      if b /= 255 then
                        void (STRef.write false extContRef)
                      else pure unit
              else pure unit

              ec2 <- STRef.read errCodeRef
              if ec2 /= 0 then pure unit
              else do
                matchLen <- STRef.read extLenRef
                pAfterML <- STRef.read extPosRef
                void (STRef.write pAfterML inPosRef)
                if matchLen > remAfterLit then do
                  void (STRef.write (outAfterLit + matchLen) errA1Ref)
                  void (STRef.write 2 errCodeRef)
                else if pAfterML == srcEnd then
                  void (STRef.write 8 errCodeRef)
                else do
                  void (STRef.write true hasMatchRef)
                  let matchSrc = totalOutPos - offset
                  if offset == 1 then do
                    b <- unsafePartial (STArrayPartial.peek matchSrc out)
                    let qM = matchLen `zshr` 2
                    ST.for 0 qM \_ -> do
                      void (STArray.push b out)
                      void (STArray.push b out)
                      void (STArray.push b out)
                      void (STArray.push b out)
                    let remM = matchLen .&. 3
                    ST.for 0 remM \_ -> void (STArray.push b out)
                  else if offset >= 4 then do
                    let qM = matchLen `zshr` 2
                    ST.for 0 qM \qi -> do
                      let k = matchSrc + (qi `shl` 2)
                      b0 <- unsafePartial (STArrayPartial.peek k out)
                      b1 <- unsafePartial (STArrayPartial.peek (k + 1) out)
                      b2 <- unsafePartial (STArrayPartial.peek (k + 2) out)
                      b3 <- unsafePartial (STArrayPartial.peek (k + 3) out)
                      void (STArray.push b0 out)
                      void (STArray.push b1 out)
                      void (STArray.push b2 out)
                      void (STArray.push b3 out)
                    let tailSrc = matchSrc + (qM `shl` 2)
                    let remM = matchLen .&. 3
                    ST.for 0 remM \r -> do
                      b <- unsafePartial (STArrayPartial.peek (tailSrc + r) out)
                      void (STArray.push b out)
                  else
                    ST.for 0 matchLen \k -> do
                      b <- unsafePartial (STArrayPartial.peek (matchSrc + k) out)
                      void (STArray.push b out)
                  void (STRef.write (outAfterLit + matchLen) outLenRef)

    finalErr <- STRef.read errCodeRef
    if finalErr /= 0 then do
      a1 <- STRef.read errA1Ref
      a2 <- STRef.read errA2Ref
      pure (Left (decodeBlockErr finalErr a1 a2 maxOutputSize))
    else do
      finalLen <- STRef.read outLenRef
      pure (Right (finalLen .|. 0))
