module Codec.PNG.Filter
  ( paethPredictor
  , unfilterPass
  , unfilterPassClean
  , filterPass
  , filterPassPrealloc
  , resolveStrategy
  , scoreRowFilter
  , chooseAdaptiveFilter
  ) where

import Prelude

import Codec.Deflate.Tables (normalizeBytes, unsafeIdx)
import Codec.PNG.Types
  ( ColorType(..)
  , FilterStrategy(..)
  , FilterType(..)
  , PngError(..)
  , filterTypeCode
  )
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.^.), shl, shr, zshr)
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

-- | RFC 2083 Section 6.6 Paeth predictor (exact for any signed Int inputs).
paethPredictor :: Int -> Int -> Int -> Int
paethPredictor a b c =
  let
    pa0 = b - c
    pa = if pa0 < 0 then -pa0 else pa0
    pb0 = a - c
    pb = if pb0 < 0 then -pb0 else pb0
    pc0 = pa0 + pb0
    pc = if pc0 < 0 then -pc0 else pc0
  in
    if pa <= pb && pa <= pc then a
    else if pb <= pc then b
    else c

-- | Branchless-abs RFC 2083 Paeth predictor (pure tail ifs, zero goto -> inlines in Go & Rust).
paethFast :: Int -> Int -> Int -> Int
paethFast a b c =
  let
    pa0 = b - c
    ma = pa0 `shr` 31
    pa = (pa0 .^. ma) - ma
    pb0 = a - c
    mb = pb0 `shr` 31
    pb = (pb0 .^. mb) - mb
    pc0 = pa0 + pb0
    mc = pc0 `shr` 31
    pc = (pc0 .^. mc) - mc
  in
    if pa <= pb then
      if pa <= pc then a else c
    else if pb <= pc then b
    else c

-- | Branchless signed-byte absolute value of `(v .&. 255)` in `[0..128]`.
absSignedByte :: Int -> Int
absSignedByte v =
  let
    s = (v `shl` 24) `shr` 24
    m = s `shr` 31
  in
    (s .^. m) - m

-- | Resolve `FilterAuto` following PNG specification recommendations:
-- | indexed and sub-byte (< 8-bit) images default to FilterNone;
-- | 8-bit and 16-bit non-indexed images use adaptive minimum-sum filtering.
resolveStrategy :: FilterStrategy -> ColorType -> Int -> FilterStrategy
resolveStrategy strat ct bd = case strat of
  FilterAuto ->
    if ct == Indexed || bd < 8 then FilterFixed FilterNone
    else FilterAdaptiveMinSum
  other -> other

-- | Small per-filter bpp == 4 unfilter helpers so AOT compilers slice-hoist `filtered` and avoid spills.
unfilterNone4 :: forall h. Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterNone4 nPix filtered srcOff dstOff out =
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = srcOff + o
    let d = dstOff + o
    unsafePartial do
      STArrayP.poke d (unsafeIdx filtered s) out
      STArrayP.poke (d + 1) (unsafeIdx filtered (s + 1)) out
      STArrayP.poke (d + 2) (unsafeIdx filtered (s + 2)) out
      STArrayP.poke (d + 3) (unsafeIdx filtered (s + 3)) out

unfilterSub4 :: forall h. Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterSub4 nPix filtered srcOff dstOff out = do
  a0Ref <- STRef.new 0
  a1Ref <- STRef.new 0
  a2Ref <- STRef.new 0
  a3Ref <- STRef.new 0
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = srcOff + o
    let d = dstOff + o
    a0 <- STRef.read a0Ref
    a1 <- STRef.read a1Ref
    a2 <- STRef.read a2Ref
    a3 <- STRef.read a3Ref
    let r0 = (unsafeIdx filtered s + a0) .&. 255
    let r1 = (unsafeIdx filtered (s + 1) + a1) .&. 255
    let r2 = (unsafeIdx filtered (s + 2) + a2) .&. 255
    let r3 = (unsafeIdx filtered (s + 3) + a3) .&. 255
    unsafePartial do
      STArrayP.poke d r0 out
      STArrayP.poke (d + 1) r1 out
      STArrayP.poke (d + 2) r2 out
      STArrayP.poke (d + 3) r3 out
    _ <- STRef.write r0 a0Ref
    _ <- STRef.write r1 a1Ref
    _ <- STRef.write r2 a2Ref
    _ <- STRef.write r3 a3Ref
    pure unit

unfilterUp4 :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterUp4 nPix filtered srcOff prevOff dstOff out =
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = srcOff + o
    let p = prevOff + o
    let d = dstOff + o
    b0 <- unsafePartial (STArrayP.peek p out)
    b1 <- unsafePartial (STArrayP.peek (p + 1) out)
    b2 <- unsafePartial (STArrayP.peek (p + 2) out)
    b3 <- unsafePartial (STArrayP.peek (p + 3) out)
    unsafePartial do
      STArrayP.poke d ((unsafeIdx filtered s + b0) .&. 255) out
      STArrayP.poke (d + 1) ((unsafeIdx filtered (s + 1) + b1) .&. 255) out
      STArrayP.poke (d + 2) ((unsafeIdx filtered (s + 2) + b2) .&. 255) out
      STArrayP.poke (d + 3) ((unsafeIdx filtered (s + 3) + b3) .&. 255) out

unfilterAvgY04 :: forall h. Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterAvgY04 nPix filtered srcOff dstOff out = do
  a0Ref <- STRef.new 0
  a1Ref <- STRef.new 0
  a2Ref <- STRef.new 0
  a3Ref <- STRef.new 0
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = srcOff + o
    let d = dstOff + o
    a0 <- STRef.read a0Ref
    a1 <- STRef.read a1Ref
    a2 <- STRef.read a2Ref
    a3 <- STRef.read a3Ref
    let r0 = (unsafeIdx filtered s + (a0 `zshr` 1)) .&. 255
    let r1 = (unsafeIdx filtered (s + 1) + (a1 `zshr` 1)) .&. 255
    let r2 = (unsafeIdx filtered (s + 2) + (a2 `zshr` 1)) .&. 255
    let r3 = (unsafeIdx filtered (s + 3) + (a3 `zshr` 1)) .&. 255
    unsafePartial do
      STArrayP.poke d r0 out
      STArrayP.poke (d + 1) r1 out
      STArrayP.poke (d + 2) r2 out
      STArrayP.poke (d + 3) r3 out
    _ <- STRef.write r0 a0Ref
    _ <- STRef.write r1 a1Ref
    _ <- STRef.write r2 a2Ref
    _ <- STRef.write r3 a3Ref
    pure unit

unfilterAvg4 :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterAvg4 nPix filtered srcOff prevOff dstOff out = do
  a0Ref <- STRef.new 0
  a1Ref <- STRef.new 0
  a2Ref <- STRef.new 0
  a3Ref <- STRef.new 0
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = srcOff + o
    let p = prevOff + o
    let d = dstOff + o
    b0 <- unsafePartial (STArrayP.peek p out)
    b1 <- unsafePartial (STArrayP.peek (p + 1) out)
    b2 <- unsafePartial (STArrayP.peek (p + 2) out)
    b3 <- unsafePartial (STArrayP.peek (p + 3) out)
    a0 <- STRef.read a0Ref
    a1 <- STRef.read a1Ref
    a2 <- STRef.read a2Ref
    a3 <- STRef.read a3Ref
    let r0 = (unsafeIdx filtered s + ((a0 + b0) `zshr` 1)) .&. 255
    let r1 = (unsafeIdx filtered (s + 1) + ((a1 + b1) `zshr` 1)) .&. 255
    let r2 = (unsafeIdx filtered (s + 2) + ((a2 + b2) `zshr` 1)) .&. 255
    let r3 = (unsafeIdx filtered (s + 3) + ((a3 + b3) `zshr` 1)) .&. 255
    unsafePartial do
      STArrayP.poke d r0 out
      STArrayP.poke (d + 1) r1 out
      STArrayP.poke (d + 2) r2 out
      STArrayP.poke (d + 3) r3 out
    _ <- STRef.write r0 a0Ref
    _ <- STRef.write r1 a1Ref
    _ <- STRef.write r2 a2Ref
    _ <- STRef.write r3 a3Ref
    pure unit

unfilterPaeth4 :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterPaeth4 nPix filtered srcOff prevOff dstOff out = do
  a0Ref <- STRef.new 0
  a1Ref <- STRef.new 0
  a2Ref <- STRef.new 0
  a3Ref <- STRef.new 0
  c0Ref <- STRef.new 0
  c1Ref <- STRef.new 0
  c2Ref <- STRef.new 0
  c3Ref <- STRef.new 0
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = srcOff + o
    let p = prevOff + o
    let d = dstOff + o
    b0 <- unsafePartial (STArrayP.peek p out)
    b1 <- unsafePartial (STArrayP.peek (p + 1) out)
    b2 <- unsafePartial (STArrayP.peek (p + 2) out)
    b3 <- unsafePartial (STArrayP.peek (p + 3) out)
    a0 <- STRef.read a0Ref
    a1 <- STRef.read a1Ref
    a2 <- STRef.read a2Ref
    a3 <- STRef.read a3Ref
    c0 <- STRef.read c0Ref
    c1 <- STRef.read c1Ref
    c2 <- STRef.read c2Ref
    c3 <- STRef.read c3Ref
    let r0 = (unsafeIdx filtered s + paethFast a0 b0 c0) .&. 255
    let r1 = (unsafeIdx filtered (s + 1) + paethFast a1 b1 c1) .&. 255
    let r2 = (unsafeIdx filtered (s + 2) + paethFast a2 b2 c2) .&. 255
    let r3 = (unsafeIdx filtered (s + 3) + paethFast a3 b3 c3) .&. 255
    unsafePartial do
      STArrayP.poke d r0 out
      STArrayP.poke (d + 1) r1 out
      STArrayP.poke (d + 2) r2 out
      STArrayP.poke (d + 3) r3 out
    _ <- STRef.write r0 a0Ref
    _ <- STRef.write r1 a1Ref
    _ <- STRef.write r2 a2Ref
    _ <- STRef.write r3 a3Ref
    _ <- STRef.write b0 c0Ref
    _ <- STRef.write b1 c1Ref
    _ <- STRef.write b2 c2Ref
    _ <- STRef.write b3 c3Ref
    pure unit

-- | Unfilter one validated scanline for bpp == 4 (RGBA8) into pre-allocated `out`.
unfilterRow4 :: forall h. Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterRow4 fType y rowBytes filtered srcOff dstOff out = do
  let nPix = rowBytes `zshr` 2
  let prevOff = dstOff - rowBytes
  if fType == 0 || (fType == 2 && y == 0) then
    unfilterNone4 nPix filtered srcOff dstOff out
  else if fType == 1 || (fType == 4 && y == 0) then
    unfilterSub4 nPix filtered srcOff dstOff out
  else if fType == 2 then
    unfilterUp4 nPix filtered srcOff prevOff dstOff out
  else if fType == 3 then
    if y == 0 then unfilterAvgY04 nPix filtered srcOff dstOff out
    else unfilterAvg4 nPix filtered srcOff prevOff dstOff out
  else
    unfilterPaeth4 nPix filtered srcOff prevOff dstOff out

-- | Unfilter one validated scanline for bpp == 3 (RGB8) into pre-allocated `out`.
unfilterRow3 :: forall h. Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterRow3 fType y rowBytes filtered srcOff dstOff out = do
  let nPix = rowBytes / 3
  let prevOff = dstOff - rowBytes
  if fType == 0 || (fType == 2 && y == 0) then
    ST.for 0 nPix \px -> do
      let o = px * 3
      let s = srcOff + o
      let d = dstOff + o
      unsafePartial do
        STArrayP.poke d (unsafeIdx filtered s) out
        STArrayP.poke (d + 1) (unsafeIdx filtered (s + 1)) out
        STArrayP.poke (d + 2) (unsafeIdx filtered (s + 2)) out
  else if fType == 1 || (fType == 4 && y == 0) then do
    a0Ref <- STRef.new 0
    a1Ref <- STRef.new 0
    a2Ref <- STRef.new 0
    ST.for 0 nPix \px -> do
      let o = px * 3
      let s = srcOff + o
      let d = dstOff + o
      a0 <- STRef.read a0Ref
      a1 <- STRef.read a1Ref
      a2 <- STRef.read a2Ref
      let r0 = (unsafeIdx filtered s + a0) .&. 255
      let r1 = (unsafeIdx filtered (s + 1) + a1) .&. 255
      let r2 = (unsafeIdx filtered (s + 2) + a2) .&. 255
      unsafePartial do
        STArrayP.poke d r0 out
        STArrayP.poke (d + 1) r1 out
        STArrayP.poke (d + 2) r2 out
      _ <- STRef.write r0 a0Ref
      _ <- STRef.write r1 a1Ref
      _ <- STRef.write r2 a2Ref
      pure unit
  else if fType == 2 then
    ST.for 0 nPix \px -> do
      let o = px * 3
      let s = srcOff + o
      let p = prevOff + o
      let d = dstOff + o
      b0 <- unsafePartial (STArrayP.peek p out)
      b1 <- unsafePartial (STArrayP.peek (p + 1) out)
      b2 <- unsafePartial (STArrayP.peek (p + 2) out)
      unsafePartial do
        STArrayP.poke d ((unsafeIdx filtered s + b0) .&. 255) out
        STArrayP.poke (d + 1) ((unsafeIdx filtered (s + 1) + b1) .&. 255) out
        STArrayP.poke (d + 2) ((unsafeIdx filtered (s + 2) + b2) .&. 255) out
  else if fType == 3 then
    if y == 0 then do
      a0Ref <- STRef.new 0
      a1Ref <- STRef.new 0
      a2Ref <- STRef.new 0
      ST.for 0 nPix \px -> do
        let o = px * 3
        let s = srcOff + o
        let d = dstOff + o
        a0 <- STRef.read a0Ref
        a1 <- STRef.read a1Ref
        a2 <- STRef.read a2Ref
        let r0 = (unsafeIdx filtered s + (a0 `zshr` 1)) .&. 255
        let r1 = (unsafeIdx filtered (s + 1) + (a1 `zshr` 1)) .&. 255
        let r2 = (unsafeIdx filtered (s + 2) + (a2 `zshr` 1)) .&. 255
        unsafePartial do
          STArrayP.poke d r0 out
          STArrayP.poke (d + 1) r1 out
          STArrayP.poke (d + 2) r2 out
        _ <- STRef.write r0 a0Ref
        _ <- STRef.write r1 a1Ref
        _ <- STRef.write r2 a2Ref
        pure unit
    else do
      a0Ref <- STRef.new 0
      a1Ref <- STRef.new 0
      a2Ref <- STRef.new 0
      ST.for 0 nPix \px -> do
        let o = px * 3
        let s = srcOff + o
        let p = prevOff + o
        let d = dstOff + o
        b0 <- unsafePartial (STArrayP.peek p out)
        b1 <- unsafePartial (STArrayP.peek (p + 1) out)
        b2 <- unsafePartial (STArrayP.peek (p + 2) out)
        a0 <- STRef.read a0Ref
        a1 <- STRef.read a1Ref
        a2 <- STRef.read a2Ref
        let r0 = (unsafeIdx filtered s + ((a0 + b0) `zshr` 1)) .&. 255
        let r1 = (unsafeIdx filtered (s + 1) + ((a1 + b1) `zshr` 1)) .&. 255
        let r2 = (unsafeIdx filtered (s + 2) + ((a2 + b2) `zshr` 1)) .&. 255
        unsafePartial do
          STArrayP.poke d r0 out
          STArrayP.poke (d + 1) r1 out
          STArrayP.poke (d + 2) r2 out
        _ <- STRef.write r0 a0Ref
        _ <- STRef.write r1 a1Ref
        _ <- STRef.write r2 a2Ref
        pure unit
  else do
    -- Paeth (y > 0)
    a0Ref <- STRef.new 0
    a1Ref <- STRef.new 0
    a2Ref <- STRef.new 0
    c0Ref <- STRef.new 0
    c1Ref <- STRef.new 0
    c2Ref <- STRef.new 0
    ST.for 0 nPix \px -> do
      let o = px * 3
      let s = srcOff + o
      let p = prevOff + o
      let d = dstOff + o
      b0 <- unsafePartial (STArrayP.peek p out)
      b1 <- unsafePartial (STArrayP.peek (p + 1) out)
      b2 <- unsafePartial (STArrayP.peek (p + 2) out)
      a0 <- STRef.read a0Ref
      a1 <- STRef.read a1Ref
      a2 <- STRef.read a2Ref
      c0 <- STRef.read c0Ref
      c1 <- STRef.read c1Ref
      c2 <- STRef.read c2Ref
      let r0 = (unsafeIdx filtered s + paethFast a0 b0 c0) .&. 255
      let r1 = (unsafeIdx filtered (s + 1) + paethFast a1 b1 c1) .&. 255
      let r2 = (unsafeIdx filtered (s + 2) + paethFast a2 b2 c2) .&. 255
      unsafePartial do
        STArrayP.poke d r0 out
        STArrayP.poke (d + 1) r1 out
        STArrayP.poke (d + 2) r2 out
      _ <- STRef.write r0 a0Ref
      _ <- STRef.write r1 a1Ref
      _ <- STRef.write r2 a2Ref
      _ <- STRef.write b0 c0Ref
      _ <- STRef.write b1 c1Ref
      _ <- STRef.write b2 c2Ref
      pure unit

-- | Unfilter one validated scanline (fType 0..4) into pre-allocated `out :: STArray h Int`.
unfilterRowGen :: forall h. Int -> Int -> Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
unfilterRowGen fType y rowBytes bpp pre filtered srcOff dstOff out = do
  let prevOff = dstOff - rowBytes
  if fType == 0 || (fType == 2 && y == 0) then
    ST.for 0 rowBytes \x ->
      unsafePartial (STArrayP.poke (dstOff + x) (unsafeIdx filtered (srcOff + x)) out)
  else if fType == 1 || (fType == 4 && y == 0) then do
    ST.for 0 pre \x ->
      unsafePartial (STArrayP.poke (dstOff + x) (unsafeIdx filtered (srcOff + x)) out)
    ST.for pre rowBytes \x -> do
      let raw = unsafeIdx filtered (srcOff + x)
      a <- unsafePartial (STArrayP.peek (dstOff + x - bpp) out)
      unsafePartial (STArrayP.poke (dstOff + x) ((raw + a) .&. 255) out)
  else if fType == 2 then
    ST.for 0 rowBytes \x -> do
      let raw = unsafeIdx filtered (srcOff + x)
      b <- unsafePartial (STArrayP.peek (prevOff + x) out)
      unsafePartial (STArrayP.poke (dstOff + x) ((raw + b) .&. 255) out)
  else if fType == 3 then
    if y == 0 then do
      ST.for 0 pre \x ->
        unsafePartial (STArrayP.poke (dstOff + x) (unsafeIdx filtered (srcOff + x)) out)
      ST.for pre rowBytes \x -> do
        let raw = unsafeIdx filtered (srcOff + x)
        a <- unsafePartial (STArrayP.peek (dstOff + x - bpp) out)
        unsafePartial (STArrayP.poke (dstOff + x) ((raw + (a `zshr` 1)) .&. 255) out)
    else do
      ST.for 0 pre \x -> do
        let raw = unsafeIdx filtered (srcOff + x)
        b <- unsafePartial (STArrayP.peek (prevOff + x) out)
        unsafePartial (STArrayP.poke (dstOff + x) ((raw + (b `zshr` 1)) .&. 255) out)
      ST.for pre rowBytes \x -> do
        let raw = unsafeIdx filtered (srcOff + x)
        b <- unsafePartial (STArrayP.peek (prevOff + x) out)
        a <- unsafePartial (STArrayP.peek (dstOff + x - bpp) out)
        unsafePartial (STArrayP.poke (dstOff + x) ((raw + ((a + b) `zshr` 1)) .&. 255) out)
  else do
    -- Paeth (y > 0)
    ST.for 0 pre \x -> do
      let raw = unsafeIdx filtered (srcOff + x)
      b <- unsafePartial (STArrayP.peek (prevOff + x) out)
      unsafePartial (STArrayP.poke (dstOff + x) ((raw + b) .&. 255) out)
    ST.for pre rowBytes \x -> do
      let raw = unsafeIdx filtered (srcOff + x)
      b <- unsafePartial (STArrayP.peek (prevOff + x) out)
      a <- unsafePartial (STArrayP.peek (dstOff + x - bpp) out)
      c <- unsafePartial (STArrayP.peek (prevOff + x - bpp) out)
      unsafePartial (STArrayP.poke (dstOff + x) ((raw + paethFast a b c) .&. 255) out)

-- | Fast unfilter pass for byte arrays already guaranteed to contain values in 0..255.
unfilterPassClean :: Int -> Int -> Int -> Array Int -> Int -> Either PngError (Array Int)
unfilterPassClean height rowBytes bpp filtered startOff =
  if height <= 0 then
    Right []
  else
    ST.run do
      let total = if rowBytes > 0 then height * rowBytes else 0
      out <- STArray.unsafeThaw (Array.replicate total 0)
      errRef <- STRef.new (Nothing :: Maybe PngError)
      yRef <- STRef.new 0
      let pre = min bpp rowBytes
      let isFast4 = bpp == 4 && (rowBytes .&. 3) == 0
      let isFast3 = bpp == 3 && rowBytes > 0 && (rowBytes `mod` 3) == 0
      ST.while ((\y -> y < height) <$> STRef.read yRef) do
        y <- STRef.read yRef
        let fRowStart = startOff + y * (rowBytes + 1)
        let fType = unsafeIdx filtered fRowStart
        if fType <= 4 then do
          if isFast4 then
            unfilterRow4 fType y rowBytes filtered (fRowStart + 1) (y * rowBytes) out
          else if isFast3 then
            unfilterRow3 fType y rowBytes filtered (fRowStart + 1) (y * rowBytes) out
          else
            unfilterRowGen fType y rowBytes bpp pre filtered (fRowStart + 1) (y * rowBytes) out
          _ <- STRef.write (y + 1) yRef
          pure unit
        else do
          _ <- STRef.write (Just (InvalidFilterType fType)) errRef
          _ <- STRef.write height yRef
          pure unit

      mErr <- STRef.read errRef
      case mErr of
        Just e -> pure (Left e)
        Nothing -> do
          frozen <- STArray.unsafeFreeze out
          pure (Right frozen)

-- | Unfilter a single pass (`height` rows of `rowBytes` bytes each, with filter
-- | stride `bpp`) reading from `filtered` starting at `startOff`.
-- | Returns the reconstructed unfiltered byte array (`height * rowBytes` bytes).
unfilterPass :: Int -> Int -> Int -> Array Int -> Int -> Either PngError (Array Int)
unfilterPass height rowBytes bpp filtered startOff =
  unfilterPassClean height rowBytes bpp (normalizeBytes filtered) startOff

-- | Compute the minimum-sum heuristic score for filtering row `y` with filter code `fCode` (0..4),
-- | aborting early once the running sum reaches `bestScore` (overflow-safe for signed 32-bit Int).
scoreRowFilter :: Int -> Int -> Int -> Int -> Int -> Array Int -> Int -> Int
scoreRowFilter fCode y rowBytes bpp bestScore raw rowOff =
  if bestScore <= 0 || rowBytes <= 0 then
    0
  else if fCode == 0 then
    scoreNone raw rowOff rowBytes bestScore 0 0
  else if fCode == 1 then
    scoreSub raw rowOff rowBytes bpp bestScore 0 0
  else if fCode == 2 then
    if y == 0 then scoreNone raw rowOff rowBytes bestScore 0 0
    else scoreUp raw rowOff (rowOff - rowBytes) rowBytes bestScore 0 0
  else if fCode == 3 then
    if y == 0 then scoreAvgY0 raw rowOff rowBytes bpp bestScore 0 0
    else scoreAvg raw rowOff (rowOff - rowBytes) rowBytes bpp bestScore 0 0
  else
    if y == 0 then scoreSub raw rowOff rowBytes bpp bestScore 0 0
    else scorePaeth raw rowOff (rowOff - rowBytes) rowBytes bpp bestScore 0 0

scoreNone :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int
scoreNone raw rowOff rowBytes bestScore x s
  | x >= rowBytes = s
  | otherwise =
      let
        d = absSignedByte (unsafeIdx raw (rowOff + x))
      in
        if bestScore - s <= d then bestScore
        else scoreNone raw rowOff rowBytes bestScore (x + 1) (s + d)

scoreSub :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scoreSub raw rowOff rowBytes bpp bestScore x s
  | x >= rowBytes = s
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        a = if x < bpp then 0 else (unsafeIdx raw (rowOff + x - bpp)) .&. 255
        d = absSignedByte (cur - a)
      in
        if bestScore - s <= d then bestScore
        else scoreSub raw rowOff rowBytes bpp bestScore (x + 1) (s + d)

scoreUp :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scoreUp raw rowOff prevOff rowBytes bestScore x s
  | x >= rowBytes = s
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        b = (unsafeIdx raw (prevOff + x)) .&. 255
        d = absSignedByte (cur - b)
      in
        if bestScore - s <= d then bestScore
        else scoreUp raw rowOff prevOff rowBytes bestScore (x + 1) (s + d)

scoreAvgY0 :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scoreAvgY0 raw rowOff rowBytes bpp bestScore x s
  | x >= rowBytes = s
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        a = if x < bpp then 0 else (unsafeIdx raw (rowOff + x - bpp)) .&. 255
        d = absSignedByte (cur - (a `zshr` 1))
      in
        if bestScore - s <= d then bestScore
        else scoreAvgY0 raw rowOff rowBytes bpp bestScore (x + 1) (s + d)

scoreAvg :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scoreAvg raw rowOff prevOff rowBytes bpp bestScore x s
  | x >= rowBytes = s
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        a = if x < bpp then 0 else (unsafeIdx raw (rowOff + x - bpp)) .&. 255
        b = (unsafeIdx raw (prevOff + x)) .&. 255
        d = absSignedByte (cur - ((a + b) `zshr` 1))
      in
        if bestScore - s <= d then bestScore
        else scoreAvg raw rowOff prevOff rowBytes bpp bestScore (x + 1) (s + d)

scorePaeth :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scorePaeth raw rowOff prevOff rowBytes bpp bestScore x s
  | x >= rowBytes = s
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        a = if x < bpp then 0 else (unsafeIdx raw (rowOff + x - bpp)) .&. 255
        b = (unsafeIdx raw (prevOff + x)) .&. 255
        c = if x < bpp then 0 else (unsafeIdx raw (prevOff + x - bpp)) .&. 255
        d = absSignedByte (cur - paethFast a b c)
      in
        if bestScore - s <= d then bestScore
        else scorePaeth raw rowOff prevOff rowBytes bpp bestScore (x + 1) (s + d)

pickBest5 :: Int -> Int -> Int -> Int -> Int -> Int
pickBest5 s0 s1 s2 s3 s4 =
  let
    best1 = if s1 < s0 then 1 else 0
    sc1 = if s1 < s0 then s1 else s0
    best2 = if s2 < sc1 then 2 else best1
    sc2 = if s2 < sc1 then s2 else sc1
    best3 = if s3 < sc2 then 3 else best2
    sc3 = if s3 < sc2 then s3 else sc2
  in
    if s4 < sc3 then 4 else best3

-- | Fused single-pass adaptive filter scoring for row y == 0 (clean 0..255 bytes).
chooseY0Clean :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
chooseY0Clean raw rowOff rowBytes bpp x s0 s1 s3
  | x >= rowBytes =
      if s1 < s0 then
        if s3 < s1 then 3 else 1
      else
        if s3 < s0 then 3 else 0
  | otherwise =
      let
        cur = unsafeIdx raw (rowOff + x)
        a = unsafeIdx raw (rowOff + x - bpp)
        d0 = absSignedByte cur
        d1 = absSignedByte (cur - a)
        d3 = absSignedByte (cur - (a `zshr` 1))
      in
        chooseY0Clean raw rowOff rowBytes bpp (x + 1) (s0 + d0) (s1 + d1) (s3 + d3)

-- | Prefix loop for y > 0, x in [0, min bpp rowBytes) (clean 0..255 bytes).
choosePreClean :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
choosePreClean raw rowOff prevOff pre rowBytes bpp x s0 s2 s3
  | x >= pre =
      let endIdx = rowOff + rowBytes
      in
        if bpp == 4 then
          chooseMain4 raw (rowOff + pre) (endIdx - 3) endIdx (prevOff + pre) s0 s0 s2 s3 s2
        else if bpp == 3 then
          chooseMain3 raw (rowOff + pre) (endIdx - 2) endIdx (prevOff + pre) s0 s0 s2 s3 s2
        else
          chooseMainClean raw (rowOff + pre) endIdx (prevOff + pre) bpp s0 s0 s2 s3 s2
  | otherwise =
      let
        cur = unsafeIdx raw (rowOff + x)
        b = unsafeIdx raw (prevOff + x)
        d0 = absSignedByte cur
        d2 = absSignedByte (cur - b)
        d3 = absSignedByte (cur - (b `zshr` 1))
      in
        choosePreClean raw rowOff prevOff pre rowBytes bpp (x + 1) (s0 + d0) (s2 + d2) (s3 + d3)

-- | 4x unrolled branchless fused single-pass scoring loop for bpp == 4 (RGBA8, clean 0..255 bytes).
chooseMain4 :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
chooseMain4 raw idx limit endIdx pIdx s0 s1 s2 s3 s4
  | idx < limit =
      let
        cur0 = unsafeIdx raw idx
        a0 = unsafeIdx raw (idx - 4)
        b0 = unsafeIdx raw pIdx
        c0 = unsafeIdx raw (pIdx - 4)
        cur1 = unsafeIdx raw (idx + 1)
        a1 = unsafeIdx raw (idx - 3)
        b1 = unsafeIdx raw (pIdx + 1)
        c1 = unsafeIdx raw (pIdx - 3)
        cur2 = unsafeIdx raw (idx + 2)
        a2 = unsafeIdx raw (idx - 2)
        b2 = unsafeIdx raw (pIdx + 2)
        c2 = unsafeIdx raw (pIdx - 2)
        cur3 = unsafeIdx raw (idx + 3)
        a3 = unsafeIdx raw (idx - 1)
        b3 = unsafeIdx raw (pIdx + 3)
        c3 = unsafeIdx raw (pIdx - 1)
        ns0 = s0 + absSignedByte cur0 + absSignedByte cur1 + absSignedByte cur2 + absSignedByte cur3
        ns1 = s1 + absSignedByte (cur0 - a0) + absSignedByte (cur1 - a1) + absSignedByte (cur2 - a2) + absSignedByte (cur3 - a3)
        ns2 = s2 + absSignedByte (cur0 - b0) + absSignedByte (cur1 - b1) + absSignedByte (cur2 - b2) + absSignedByte (cur3 - b3)
        ns3 = s3
          + absSignedByte (cur0 - ((a0 + b0) `zshr` 1))
          + absSignedByte (cur1 - ((a1 + b1) `zshr` 1))
          + absSignedByte (cur2 - ((a2 + b2) `zshr` 1))
          + absSignedByte (cur3 - ((a3 + b3) `zshr` 1))
        ns4 = s4
          + absSignedByte (cur0 - paethFast a0 b0 c0)
          + absSignedByte (cur1 - paethFast a1 b1 c1)
          + absSignedByte (cur2 - paethFast a2 b2 c2)
          + absSignedByte (cur3 - paethFast a3 b3 c3)
      in
        chooseMain4 raw (idx + 4) limit endIdx (pIdx + 4) ns0 ns1 ns2 ns3 ns4
  | idx < endIdx =
      chooseMainClean raw idx endIdx pIdx 4 s0 s1 s2 s3 s4
  | otherwise =
      pickBest5 s0 s1 s2 s3 s4

-- | 3x unrolled branchless fused single-pass scoring loop for bpp == 3 (RGB8, clean 0..255 bytes).
chooseMain3 :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
chooseMain3 raw idx limit endIdx pIdx s0 s1 s2 s3 s4
  | idx < limit =
      let
        cur0 = unsafeIdx raw idx
        a0 = unsafeIdx raw (idx - 3)
        b0 = unsafeIdx raw pIdx
        c0 = unsafeIdx raw (pIdx - 3)
        cur1 = unsafeIdx raw (idx + 1)
        a1 = unsafeIdx raw (idx - 2)
        b1 = unsafeIdx raw (pIdx + 1)
        c1 = unsafeIdx raw (pIdx - 2)
        cur2 = unsafeIdx raw (idx + 2)
        a2 = unsafeIdx raw (idx - 1)
        b2 = unsafeIdx raw (pIdx + 2)
        c2 = unsafeIdx raw (pIdx - 1)
        ns0 = s0 + absSignedByte cur0 + absSignedByte cur1 + absSignedByte cur2
        ns1 = s1 + absSignedByte (cur0 - a0) + absSignedByte (cur1 - a1) + absSignedByte (cur2 - a2)
        ns2 = s2 + absSignedByte (cur0 - b0) + absSignedByte (cur1 - b1) + absSignedByte (cur2 - b2)
        ns3 = s3
          + absSignedByte (cur0 - ((a0 + b0) `zshr` 1))
          + absSignedByte (cur1 - ((a1 + b1) `zshr` 1))
          + absSignedByte (cur2 - ((a2 + b2) `zshr` 1))
        ns4 = s4
          + absSignedByte (cur0 - paethFast a0 b0 c0)
          + absSignedByte (cur1 - paethFast a1 b1 c1)
          + absSignedByte (cur2 - paethFast a2 b2 c2)
      in
        chooseMain3 raw (idx + 3) limit endIdx (pIdx + 3) ns0 ns1 ns2 ns3 ns4
  | idx < endIdx =
      chooseMainClean raw idx endIdx pIdx 3 s0 s1 s2 s3 s4
  | otherwise =
      pickBest5 s0 s1 s2 s3 s4

-- | General branchless fused single-pass scoring loop (clean 0..255 bytes).
chooseMainClean :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
chooseMainClean raw idx endIdx pIdx bpp s0 s1 s2 s3 s4
  | idx >= endIdx =
      pickBest5 s0 s1 s2 s3 s4
  | otherwise =
      let
        cur = unsafeIdx raw idx
        a = unsafeIdx raw (idx - bpp)
        b = unsafeIdx raw pIdx
        c = unsafeIdx raw (pIdx - bpp)
        d0 = absSignedByte cur
        d1 = absSignedByte (cur - a)
        d2 = absSignedByte (cur - b)
        d3 = absSignedByte (cur - ((a + b) `zshr` 1))
        d4 = absSignedByte (cur - paethFast a b c)
      in
        chooseMainClean raw (idx + 1) endIdx (pIdx + 1) bpp (s0 + d0) (s1 + d1) (s2 + d2) (s3 + d3) (s4 + d4)

chooseAdaptiveFilterClean :: Int -> Int -> Int -> Array Int -> Int -> Int
chooseAdaptiveFilterClean y rowBytes bpp raw rowOff =
  if rowBytes <= 0 then
    0
  else if rowBytes <= 16000000 then
    if y == 0 then
      if bpp >= rowBytes then 0
      else chooseY0Clean raw rowOff rowBytes bpp bpp 0 0 0
    else
      choosePreClean raw rowOff (rowOff - rowBytes) (min bpp rowBytes) rowBytes bpp 0 0 0 0
  else
    let
      s0 = scoreRowFilter 0 y rowBytes bpp 2147483647 raw rowOff
      s1 = scoreRowFilter 1 y rowBytes bpp s0 raw rowOff
      best1 = if s1 < s0 then 1 else 0
      bestScore1 = if s1 < s0 then s1 else s0
      s2 = scoreRowFilter 2 y rowBytes bpp bestScore1 raw rowOff
      best2 = if s2 < bestScore1 then 2 else best1
      bestScore2 = if s2 < bestScore1 then s2 else bestScore1
      s3 = scoreRowFilter 3 y rowBytes bpp bestScore2 raw rowOff
      best3 = if s3 < bestScore2 then 3 else best2
      bestScore3 = if s3 < bestScore2 then s3 else bestScore2
      s4 = scoreRowFilter 4 y rowBytes bpp bestScore3 raw rowOff
    in
      if s4 < bestScore3 then 4 else best3

-- | Safe masked single-row loops for public `chooseAdaptiveFilter` on arbitrary `Array Int`.
chooseY0Masked :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
chooseY0Masked raw rowOff rowBytes bpp x s0 s1 s3
  | x >= rowBytes =
      if s1 < s0 then
        if s3 < s1 then 3 else 1
      else
        if s3 < s0 then 3 else 0
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        a = (unsafeIdx raw (rowOff + x - bpp)) .&. 255
        d0 = absSignedByte cur
        d1 = absSignedByte (cur - a)
        d3 = absSignedByte (cur - (a `zshr` 1))
      in
        chooseY0Masked raw rowOff rowBytes bpp (x + 1) (s0 + d0) (s1 + d1) (s3 + d3)

choosePreMasked :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
choosePreMasked raw rowOff prevOff pre rowBytes bpp x s0 s2 s3
  | x >= pre =
      chooseMainMasked raw (rowOff + pre) (rowOff + rowBytes) (prevOff + pre) bpp s0 s0 s2 s3 s2
  | otherwise =
      let
        cur = (unsafeIdx raw (rowOff + x)) .&. 255
        b = (unsafeIdx raw (prevOff + x)) .&. 255
        d0 = absSignedByte cur
        d2 = absSignedByte (cur - b)
        d3 = absSignedByte (cur - (b `zshr` 1))
      in
        choosePreMasked raw rowOff prevOff pre rowBytes bpp (x + 1) (s0 + d0) (s2 + d2) (s3 + d3)

chooseMainMasked :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
chooseMainMasked raw idx endIdx pIdx bpp s0 s1 s2 s3 s4
  | idx >= endIdx =
      pickBest5 s0 s1 s2 s3 s4
  | otherwise =
      let
        cur = (unsafeIdx raw idx) .&. 255
        a = (unsafeIdx raw (idx - bpp)) .&. 255
        b = (unsafeIdx raw pIdx) .&. 255
        c = (unsafeIdx raw (pIdx - bpp)) .&. 255
        d0 = absSignedByte cur
        d1 = absSignedByte (cur - a)
        d2 = absSignedByte (cur - b)
        d3 = absSignedByte (cur - ((a + b) `zshr` 1))
        d4 = absSignedByte (cur - paethFast a b c)
      in
        chooseMainMasked raw (idx + 1) endIdx (pIdx + 1) bpp (s0 + d0) (s1 + d1) (s2 + d2) (s3 + d3) (s4 + d4)

-- | Pick the best filter code (0..4) for row `y` minimizing the signed-byte absolute sum.
-- | Uses fused single-pass scoring when rowBytes <= 16000000 (16M * 128 < 2^31 - 1, overflow-free),
-- | and falls back to guarded per-filter scoring on extraordinarily wide rows.
chooseAdaptiveFilter :: Int -> Int -> Int -> Array Int -> Int -> Int
chooseAdaptiveFilter y rowBytes bpp raw rowOff =
  if rowBytes <= 0 then
    0
  else if rowBytes <= 16000000 then
    if y == 0 then
      if bpp >= rowBytes then 0
      else chooseY0Masked raw rowOff rowBytes bpp bpp 0 0 0
    else
      choosePreMasked raw rowOff (rowOff - rowBytes) (min bpp rowBytes) rowBytes bpp 0 0 0 0
  else
    let
      s0 = scoreRowFilter 0 y rowBytes bpp 2147483647 raw rowOff
      s1 = scoreRowFilter 1 y rowBytes bpp s0 raw rowOff
      best1 = if s1 < s0 then 1 else 0
      bestScore1 = if s1 < s0 then s1 else s0
      s2 = scoreRowFilter 2 y rowBytes bpp bestScore1 raw rowOff
      best2 = if s2 < bestScore1 then 2 else best1
      bestScore2 = if s2 < bestScore1 then s2 else bestScore1
      s3 = scoreRowFilter 3 y rowBytes bpp bestScore2 raw rowOff
      best3 = if s3 < bestScore2 then 3 else best2
      bestScore3 = if s3 < bestScore2 then s3 else bestScore2
      s4 = scoreRowFilter 4 y rowBytes bpp bestScore3 raw rowOff
    in
      if s4 < bestScore3 then 4 else best3

-- | Small per-filter bpp == 4 emitters so AOT compilers slice-hoist `raw` in every loop.
emitNone4At :: forall h. Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitNone4At nPix raw rowOff d0Base out =
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = rowOff + o
    let d = d0Base + o
    unsafePartial do
      STArrayP.poke d (unsafeIdx raw s) out
      STArrayP.poke (d + 1) (unsafeIdx raw (s + 1)) out
      STArrayP.poke (d + 2) (unsafeIdx raw (s + 2)) out
      STArrayP.poke (d + 3) (unsafeIdx raw (s + 3)) out

emitSub4At :: forall h. Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitSub4At nPix raw rowOff d0Base out =
  if nPix > 0 then do
    let r0 = unsafeIdx raw rowOff
    let r1 = unsafeIdx raw (rowOff + 1)
    let r2 = unsafeIdx raw (rowOff + 2)
    let r3 = unsafeIdx raw (rowOff + 3)
    unsafePartial do
      STArrayP.poke d0Base r0 out
      STArrayP.poke (d0Base + 1) r1 out
      STArrayP.poke (d0Base + 2) r2 out
      STArrayP.poke (d0Base + 3) r3 out
    a0Ref <- STRef.new r0
    a1Ref <- STRef.new r1
    a2Ref <- STRef.new r2
    a3Ref <- STRef.new r3
    ST.for 1 nPix \px -> do
      let o = px `shl` 2
      let s = rowOff + o
      let d = d0Base + o
      a0 <- STRef.read a0Ref
      a1 <- STRef.read a1Ref
      a2 <- STRef.read a2Ref
      a3 <- STRef.read a3Ref
      let cur0 = unsafeIdx raw s
      let cur1 = unsafeIdx raw (s + 1)
      let cur2 = unsafeIdx raw (s + 2)
      let cur3 = unsafeIdx raw (s + 3)
      unsafePartial do
        STArrayP.poke d ((cur0 - a0) .&. 255) out
        STArrayP.poke (d + 1) ((cur1 - a1) .&. 255) out
        STArrayP.poke (d + 2) ((cur2 - a2) .&. 255) out
        STArrayP.poke (d + 3) ((cur3 - a3) .&. 255) out
      _ <- STRef.write cur0 a0Ref
      _ <- STRef.write cur1 a1Ref
      _ <- STRef.write cur2 a2Ref
      _ <- STRef.write cur3 a3Ref
      pure unit
  else
    pure unit

emitUp4At :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
emitUp4At nPix raw rowOff prevOff d0Base out =
  ST.for 0 nPix \px -> do
    let o = px `shl` 2
    let s = rowOff + o
    let p = prevOff + o
    let d = d0Base + o
    unsafePartial do
      STArrayP.poke d ((unsafeIdx raw s - unsafeIdx raw p) .&. 255) out
      STArrayP.poke (d + 1) ((unsafeIdx raw (s + 1) - unsafeIdx raw (p + 1)) .&. 255) out
      STArrayP.poke (d + 2) ((unsafeIdx raw (s + 2) - unsafeIdx raw (p + 2)) .&. 255) out
      STArrayP.poke (d + 3) ((unsafeIdx raw (s + 3) - unsafeIdx raw (p + 3)) .&. 255) out

emitAvgY04At :: forall h. Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitAvgY04At nPix raw rowOff d0Base out =
  if nPix > 0 then do
    let r0 = unsafeIdx raw rowOff
    let r1 = unsafeIdx raw (rowOff + 1)
    let r2 = unsafeIdx raw (rowOff + 2)
    let r3 = unsafeIdx raw (rowOff + 3)
    unsafePartial do
      STArrayP.poke d0Base r0 out
      STArrayP.poke (d0Base + 1) r1 out
      STArrayP.poke (d0Base + 2) r2 out
      STArrayP.poke (d0Base + 3) r3 out
    a0Ref <- STRef.new r0
    a1Ref <- STRef.new r1
    a2Ref <- STRef.new r2
    a3Ref <- STRef.new r3
    ST.for 1 nPix \px -> do
      let o = px `shl` 2
      let s = rowOff + o
      let d = d0Base + o
      a0 <- STRef.read a0Ref
      a1 <- STRef.read a1Ref
      a2 <- STRef.read a2Ref
      a3 <- STRef.read a3Ref
      let cur0 = unsafeIdx raw s
      let cur1 = unsafeIdx raw (s + 1)
      let cur2 = unsafeIdx raw (s + 2)
      let cur3 = unsafeIdx raw (s + 3)
      unsafePartial do
        STArrayP.poke d ((cur0 - (a0 `zshr` 1)) .&. 255) out
        STArrayP.poke (d + 1) ((cur1 - (a1 `zshr` 1)) .&. 255) out
        STArrayP.poke (d + 2) ((cur2 - (a2 `zshr` 1)) .&. 255) out
        STArrayP.poke (d + 3) ((cur3 - (a3 `zshr` 1)) .&. 255) out
      _ <- STRef.write cur0 a0Ref
      _ <- STRef.write cur1 a1Ref
      _ <- STRef.write cur2 a2Ref
      _ <- STRef.write cur3 a3Ref
      pure unit
  else
    pure unit

emitAvg4At :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
emitAvg4At nPix raw rowOff prevOff d0Base out =
  if nPix > 0 then do
    let r0 = unsafeIdx raw rowOff
    let r1 = unsafeIdx raw (rowOff + 1)
    let r2 = unsafeIdx raw (rowOff + 2)
    let r3 = unsafeIdx raw (rowOff + 3)
    unsafePartial do
      STArrayP.poke d0Base ((r0 - (unsafeIdx raw prevOff `zshr` 1)) .&. 255) out
      STArrayP.poke (d0Base + 1) ((r1 - (unsafeIdx raw (prevOff + 1) `zshr` 1)) .&. 255) out
      STArrayP.poke (d0Base + 2) ((r2 - (unsafeIdx raw (prevOff + 2) `zshr` 1)) .&. 255) out
      STArrayP.poke (d0Base + 3) ((r3 - (unsafeIdx raw (prevOff + 3) `zshr` 1)) .&. 255) out
    a0Ref <- STRef.new r0
    a1Ref <- STRef.new r1
    a2Ref <- STRef.new r2
    a3Ref <- STRef.new r3
    ST.for 1 nPix \px -> do
      let o = px `shl` 2
      let s = rowOff + o
      let p = prevOff + o
      let d = d0Base + o
      a0 <- STRef.read a0Ref
      a1 <- STRef.read a1Ref
      a2 <- STRef.read a2Ref
      a3 <- STRef.read a3Ref
      let cur0 = unsafeIdx raw s
      let cur1 = unsafeIdx raw (s + 1)
      let cur2 = unsafeIdx raw (s + 2)
      let cur3 = unsafeIdx raw (s + 3)
      unsafePartial do
        STArrayP.poke d ((cur0 - ((a0 + unsafeIdx raw p) `zshr` 1)) .&. 255) out
        STArrayP.poke (d + 1) ((cur1 - ((a1 + unsafeIdx raw (p + 1)) `zshr` 1)) .&. 255) out
        STArrayP.poke (d + 2) ((cur2 - ((a2 + unsafeIdx raw (p + 2)) `zshr` 1)) .&. 255) out
        STArrayP.poke (d + 3) ((cur3 - ((a3 + unsafeIdx raw (p + 3)) `zshr` 1)) .&. 255) out
      _ <- STRef.write cur0 a0Ref
      _ <- STRef.write cur1 a1Ref
      _ <- STRef.write cur2 a2Ref
      _ <- STRef.write cur3 a3Ref
      pure unit
  else
    pure unit

emitPaeth4At :: forall h. Int -> Array Int -> Int -> Int -> Int -> STArray h Int -> ST h Unit
emitPaeth4At nPix raw rowOff prevOff d0Base out =
  if nPix > 0 then do
    let r0 = unsafeIdx raw rowOff
    let r1 = unsafeIdx raw (rowOff + 1)
    let r2 = unsafeIdx raw (rowOff + 2)
    let r3 = unsafeIdx raw (rowOff + 3)
    let p0 = unsafeIdx raw prevOff
    let p1 = unsafeIdx raw (prevOff + 1)
    let p2 = unsafeIdx raw (prevOff + 2)
    let p3 = unsafeIdx raw (prevOff + 3)
    unsafePartial do
      STArrayP.poke d0Base ((r0 - p0) .&. 255) out
      STArrayP.poke (d0Base + 1) ((r1 - p1) .&. 255) out
      STArrayP.poke (d0Base + 2) ((r2 - p2) .&. 255) out
      STArrayP.poke (d0Base + 3) ((r3 - p3) .&. 255) out
    a0Ref <- STRef.new r0
    a1Ref <- STRef.new r1
    a2Ref <- STRef.new r2
    a3Ref <- STRef.new r3
    c0Ref <- STRef.new p0
    c1Ref <- STRef.new p1
    c2Ref <- STRef.new p2
    c3Ref <- STRef.new p3
    ST.for 1 nPix \px -> do
      let o = px `shl` 2
      let s = rowOff + o
      let p = prevOff + o
      let d = d0Base + o
      a0 <- STRef.read a0Ref
      a1 <- STRef.read a1Ref
      a2 <- STRef.read a2Ref
      a3 <- STRef.read a3Ref
      c0 <- STRef.read c0Ref
      c1 <- STRef.read c1Ref
      c2 <- STRef.read c2Ref
      c3 <- STRef.read c3Ref
      let cur0 = unsafeIdx raw s
      let cur1 = unsafeIdx raw (s + 1)
      let cur2 = unsafeIdx raw (s + 2)
      let cur3 = unsafeIdx raw (s + 3)
      let b0 = unsafeIdx raw p
      let b1 = unsafeIdx raw (p + 1)
      let b2 = unsafeIdx raw (p + 2)
      let b3 = unsafeIdx raw (p + 3)
      unsafePartial do
        STArrayP.poke d ((cur0 - paethFast a0 b0 c0) .&. 255) out
        STArrayP.poke (d + 1) ((cur1 - paethFast a1 b1 c1) .&. 255) out
        STArrayP.poke (d + 2) ((cur2 - paethFast a2 b2 c2) .&. 255) out
        STArrayP.poke (d + 3) ((cur3 - paethFast a3 b3 c3) .&. 255) out
      _ <- STRef.write cur0 a0Ref
      _ <- STRef.write cur1 a1Ref
      _ <- STRef.write cur2 a2Ref
      _ <- STRef.write cur3 a3Ref
      _ <- STRef.write b0 c0Ref
      _ <- STRef.write b1 c1Ref
      _ <- STRef.write b2 c2Ref
      _ <- STRef.write b3 c3Ref
      pure unit
  else
    pure unit

-- | Emit one filtered scanline for bpp == 4 (RGBA8, clean 0..255 bytes) into pre-allocated `out` at `dstOff`.
emitFilteredRow4At :: forall h. Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitFilteredRow4At fCode y rowBytes raw rowOff dstOff out = do
  let prevOff = rowOff - rowBytes
  let nPix = rowBytes `zshr` 2
  let d0Base = dstOff + 1
  unsafePartial (STArrayP.poke dstOff fCode out)
  if fCode == 0 || (fCode == 2 && y == 0) then
    emitNone4At nPix raw rowOff d0Base out
  else if fCode == 1 || (fCode == 4 && y == 0) then
    emitSub4At nPix raw rowOff d0Base out
  else if fCode == 2 then
    emitUp4At nPix raw rowOff prevOff d0Base out
  else if fCode == 3 then
    if y == 0 then emitAvgY04At nPix raw rowOff d0Base out
    else emitAvg4At nPix raw rowOff prevOff d0Base out
  else
    emitPaeth4At nPix raw rowOff prevOff d0Base out

-- | Emit one filtered scanline for bpp == 3 (RGB8, clean 0..255 bytes) into pre-allocated `out` at `dstOff`.
emitFilteredRow3At :: forall h. Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitFilteredRow3At fCode y rowBytes raw rowOff dstOff out = do
  let prevOff = rowOff - rowBytes
  let nPix = rowBytes / 3
  let d0Base = dstOff + 1
  unsafePartial (STArrayP.poke dstOff fCode out)
  if fCode == 0 || (fCode == 2 && y == 0) then
    ST.for 0 nPix \px -> do
      let o = px * 3
      let s = rowOff + o
      let d = d0Base + o
      unsafePartial do
        STArrayP.poke d (unsafeIdx raw s) out
        STArrayP.poke (d + 1) (unsafeIdx raw (s + 1)) out
        STArrayP.poke (d + 2) (unsafeIdx raw (s + 2)) out
  else if fCode == 1 || (fCode == 4 && y == 0) then do
    if nPix > 0 then do
      unsafePartial do
        STArrayP.poke d0Base (unsafeIdx raw rowOff) out
        STArrayP.poke (d0Base + 1) (unsafeIdx raw (rowOff + 1)) out
        STArrayP.poke (d0Base + 2) (unsafeIdx raw (rowOff + 2)) out
      ST.for 1 nPix \px -> do
        let o = px * 3
        let s = rowOff + o
        let d = d0Base + o
        unsafePartial do
          STArrayP.poke d ((unsafeIdx raw s - unsafeIdx raw (s - 3)) .&. 255) out
          STArrayP.poke (d + 1) ((unsafeIdx raw (s + 1) - unsafeIdx raw (s - 2)) .&. 255) out
          STArrayP.poke (d + 2) ((unsafeIdx raw (s + 2) - unsafeIdx raw (s - 1)) .&. 255) out
    else
      pure unit
  else if fCode == 2 then
    ST.for 0 nPix \px -> do
      let o = px * 3
      let s = rowOff + o
      let p = prevOff + o
      let d = d0Base + o
      unsafePartial do
        STArrayP.poke d ((unsafeIdx raw s - unsafeIdx raw p) .&. 255) out
        STArrayP.poke (d + 1) ((unsafeIdx raw (s + 1) - unsafeIdx raw (p + 1)) .&. 255) out
        STArrayP.poke (d + 2) ((unsafeIdx raw (s + 2) - unsafeIdx raw (p + 2)) .&. 255) out
  else if fCode == 3 then
    if y == 0 then
      if nPix > 0 then do
        unsafePartial do
          STArrayP.poke d0Base (unsafeIdx raw rowOff) out
          STArrayP.poke (d0Base + 1) (unsafeIdx raw (rowOff + 1)) out
          STArrayP.poke (d0Base + 2) (unsafeIdx raw (rowOff + 2)) out
        ST.for 1 nPix \px -> do
          let o = px * 3
          let s = rowOff + o
          let d = d0Base + o
          unsafePartial do
            STArrayP.poke d ((unsafeIdx raw s - (unsafeIdx raw (s - 3) `zshr` 1)) .&. 255) out
            STArrayP.poke (d + 1) ((unsafeIdx raw (s + 1) - (unsafeIdx raw (s - 2) `zshr` 1)) .&. 255) out
            STArrayP.poke (d + 2) ((unsafeIdx raw (s + 2) - (unsafeIdx raw (s - 1) `zshr` 1)) .&. 255) out
      else
        pure unit
    else if nPix > 0 then do
      unsafePartial do
        STArrayP.poke d0Base ((unsafeIdx raw rowOff - (unsafeIdx raw prevOff `zshr` 1)) .&. 255) out
        STArrayP.poke (d0Base + 1) ((unsafeIdx raw (rowOff + 1) - (unsafeIdx raw (prevOff + 1) `zshr` 1)) .&. 255) out
        STArrayP.poke (d0Base + 2) ((unsafeIdx raw (rowOff + 2) - (unsafeIdx raw (prevOff + 2) `zshr` 1)) .&. 255) out
      ST.for 1 nPix \px -> do
        let o = px * 3
        let s = rowOff + o
        let p = prevOff + o
        let d = d0Base + o
        unsafePartial do
          STArrayP.poke d ((unsafeIdx raw s - ((unsafeIdx raw (s - 3) + unsafeIdx raw p) `zshr` 1)) .&. 255) out
          STArrayP.poke (d + 1) ((unsafeIdx raw (s + 1) - ((unsafeIdx raw (s - 2) + unsafeIdx raw (p + 1)) `zshr` 1)) .&. 255) out
          STArrayP.poke (d + 2) ((unsafeIdx raw (s + 2) - ((unsafeIdx raw (s - 1) + unsafeIdx raw (p + 2)) `zshr` 1)) .&. 255) out
    else
      pure unit
  else if nPix > 0 then do
    -- Paeth (y > 0)
    unsafePartial do
      STArrayP.poke d0Base ((unsafeIdx raw rowOff - unsafeIdx raw prevOff) .&. 255) out
      STArrayP.poke (d0Base + 1) ((unsafeIdx raw (rowOff + 1) - unsafeIdx raw (prevOff + 1)) .&. 255) out
      STArrayP.poke (d0Base + 2) ((unsafeIdx raw (rowOff + 2) - unsafeIdx raw (prevOff + 2)) .&. 255) out
    ST.for 1 nPix \px -> do
      let o = px * 3
      let s = rowOff + o
      let p = prevOff + o
      let d = d0Base + o
      let p0 = paethFast (unsafeIdx raw (s - 3)) (unsafeIdx raw p) (unsafeIdx raw (p - 3))
      let p1 = paethFast (unsafeIdx raw (s - 2)) (unsafeIdx raw (p + 1)) (unsafeIdx raw (p - 2))
      let p2 = paethFast (unsafeIdx raw (s - 1)) (unsafeIdx raw (p + 2)) (unsafeIdx raw (p - 1))
      unsafePartial do
        STArrayP.poke d ((unsafeIdx raw s - p0) .&. 255) out
        STArrayP.poke (d + 1) ((unsafeIdx raw (s + 1) - p1) .&. 255) out
        STArrayP.poke (d + 2) ((unsafeIdx raw (s + 2) - p2) .&. 255) out
  else
    pure unit

-- | General filtered row emitter (clean 0..255 bytes) into pre-allocated `out` at `dstOff`.
emitFilteredRowGenAt :: forall h. Int -> Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
emitFilteredRowGenAt fCode y rowBytes bpp raw rowOff dstOff out = do
  let prevOff = rowOff - rowBytes
  let pre = min bpp rowBytes
  let d0 = dstOff + 1
  unsafePartial (STArrayP.poke dstOff fCode out)
  if fCode == 0 || (fCode == 2 && y == 0) then
    ST.for 0 rowBytes \x ->
      unsafePartial (STArrayP.poke (d0 + x) (unsafeIdx raw (rowOff + x)) out)
  else if fCode == 1 || (fCode == 4 && y == 0) then do
    ST.for 0 pre \x ->
      unsafePartial (STArrayP.poke (d0 + x) (unsafeIdx raw (rowOff + x)) out)
    ST.for pre rowBytes \x -> do
      let cur = unsafeIdx raw (rowOff + x)
      let a = unsafeIdx raw (rowOff + x - bpp)
      unsafePartial (STArrayP.poke (d0 + x) ((cur - a) .&. 255) out)
  else if fCode == 2 then
    ST.for 0 rowBytes \x -> do
      let cur = unsafeIdx raw (rowOff + x)
      let b = unsafeIdx raw (prevOff + x)
      unsafePartial (STArrayP.poke (d0 + x) ((cur - b) .&. 255) out)
  else if fCode == 3 then
    if y == 0 then do
      ST.for 0 pre \x ->
        unsafePartial (STArrayP.poke (d0 + x) (unsafeIdx raw (rowOff + x)) out)
      ST.for pre rowBytes \x -> do
        let cur = unsafeIdx raw (rowOff + x)
        let a = unsafeIdx raw (rowOff + x - bpp)
        unsafePartial (STArrayP.poke (d0 + x) ((cur - (a `zshr` 1)) .&. 255) out)
    else do
      ST.for 0 pre \x -> do
        let cur = unsafeIdx raw (rowOff + x)
        let b = unsafeIdx raw (prevOff + x)
        unsafePartial (STArrayP.poke (d0 + x) ((cur - (b `zshr` 1)) .&. 255) out)
      ST.for pre rowBytes \x -> do
        let cur = unsafeIdx raw (rowOff + x)
        let a = unsafeIdx raw (rowOff + x - bpp)
        let b = unsafeIdx raw (prevOff + x)
        unsafePartial (STArrayP.poke (d0 + x) ((cur - ((a + b) `zshr` 1)) .&. 255) out)
  else do
    -- Paeth (y > 0)
    ST.for 0 pre \x -> do
      let cur = unsafeIdx raw (rowOff + x)
      let b = unsafeIdx raw (prevOff + x)
      unsafePartial (STArrayP.poke (d0 + x) ((cur - b) .&. 255) out)
    ST.for pre rowBytes \x -> do
      let cur = unsafeIdx raw (rowOff + x)
      let a = unsafeIdx raw (rowOff + x - bpp)
      let b = unsafeIdx raw (prevOff + x)
      let c = unsafeIdx raw (prevOff + x - bpp)
      unsafePartial (STArrayP.poke (d0 + x) ((cur - paethFast a b c) .&. 255) out)

-- | Filter a full clean (0..255) pass directly into a freshly pre-allocated Array Int.
filterPassPrealloc :: FilterStrategy -> Int -> Int -> Int -> Array Int -> Array Int
filterPassPrealloc strat height rowBytes bpp raw =
  if height <= 0 then
    []
  else
    STArray.run do
      let stride = rowBytes + 1
      let isFast4 = bpp == 4 && (rowBytes .&. 3) == 0
      let isFast3 = bpp == 3 && rowBytes > 0 && (rowBytes `mod` 3) == 0
      out <- STArray.unsafeThaw (Array.replicate (height * stride) 0)
      ST.for 0 height \y -> do
        let rowOff = y * rowBytes
        let dstOff = y * stride
        let
          fCode = case strat of
            FilterFixed ft -> filterTypeCode ft
            FilterAdaptiveMinSum -> chooseAdaptiveFilterClean y rowBytes bpp raw rowOff
            FilterAuto -> chooseAdaptiveFilterClean y rowBytes bpp raw rowOff
        if isFast4 then
          emitFilteredRow4At fCode y rowBytes raw rowOff dstOff out
        else if isFast3 then
          emitFilteredRow3At fCode y rowBytes raw rowOff dstOff out
        else
          emitFilteredRowGenAt fCode y rowBytes bpp raw rowOff dstOff out
      pure out

-- | Filter an entire pass (`height` rows of `rowBytes` bytes each, stride `bpp`)
-- | and append all filtered rows to `out` (used by Adam7 multi-pass encoding).
filterPass :: forall h. FilterStrategy -> Int -> Int -> Int -> Array Int -> STArray h Int -> ST h Unit
filterPass strat height rowBytes bpp raw out = do
  let clean = normalizeBytes raw
  let filtered = filterPassPrealloc strat height rowBytes bpp clean
  let n = Array.length filtered
  let q = n `zshr` 2
  ST.for 0 q \qi -> do
    let k = qi `shl` 2
    void (STArray.push (unsafeIdx filtered k) out)
    void (STArray.push (unsafeIdx filtered (k + 1)) out)
    void (STArray.push (unsafeIdx filtered (k + 2)) out)
    void (STArray.push (unsafeIdx filtered (k + 3)) out)
  ST.for (q `shl` 2) n \i ->
    void (STArray.push (unsafeIdx filtered i) out)
