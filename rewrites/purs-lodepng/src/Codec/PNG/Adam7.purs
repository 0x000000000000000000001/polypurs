module Codec.PNG.Adam7
  ( passXStart
  , passYStart
  , passXStep
  , passYStep
  , unfilterAndDeinterlace
  , interlaceAndFilter
  ) where

import Prelude

import Codec.Deflate.Tables (unsafeIdx)
import Codec.PNG.Filter (filterPass, filterPassPrealloc, resolveStrategy, unfilterPassClean)
import Codec.PNG.Types
  ( FilterStrategy
  , InterlaceMethod(..)
  , PngError
  , PngHeader
  , adam7PassHeight
  , adam7PassWidth
  , bitsPerPixel
  , filterBpp
  , scanlineBytes
  )
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

passXStart :: Int -> Int
passXStart = case _ of
  1 -> 4
  3 -> 2
  5 -> 1
  _ -> 0

passYStart :: Int -> Int
passYStart = case _ of
  2 -> 4
  4 -> 2
  6 -> 1
  _ -> 0

passXStep :: Int -> Int
passXStep = case _ of
  0 -> 8
  1 -> 8
  2 -> 4
  3 -> 4
  4 -> 2
  5 -> 2
  _ -> 1

passYStep :: Int -> Int
passYStep = case _ of
  0 -> 8
  1 -> 8
  2 -> 8
  3 -> 4
  4 -> 4
  5 -> 2
  _ -> 2

-- | Unfilter and (when Adam7) deinterlace a decompressed IDAT byte array
-- | into row-major unpacked scanlines (`height * fullScanlineBytes`).
unfilterAndDeinterlace :: PngHeader -> Array Int -> Either PngError (Array Int)
unfilterAndDeinterlace hdr filtered =
  let
    bpp = filterBpp hdr.colorType hdr.bitDepth
    fullRowBytes = scanlineBytes hdr.width hdr.colorType hdr.bitDepth
  in
    case hdr.interlace of
      NoInterlace ->
        unfilterPassClean hdr.height fullRowBytes bpp filtered 0
      Adam7 ->
        deinterlaceAdam7 hdr bpp fullRowBytes filtered

deinterlaceAdam7 :: PngHeader -> Int -> Int -> Array Int -> Either PngError (Array Int)
deinterlaceAdam7 hdr bpp fullRowBytes filtered = ST.run do
  let totalRawBytes = hdr.height * fullRowBytes
  out <- STArray.new
  ST.for 0 totalRawBytes \_ ->
    void (STArray.push 0 out)
  offRef <- STRef.new 0
  errRef <- STRef.new (Nothing :: Maybe PngError)
  let bppBits = bitsPerPixel hdr.colorType hdr.bitDepth
  let byteAligned = hdr.bitDepth >= 8
  let pixelBytes = bppBits / 8
  let mask = (1 `shl` hdr.bitDepth) - 1

  ST.for 0 7 \pass -> do
    mErr <- STRef.read errRef
    case mErr of
      Just _ -> pure unit
      Nothing -> do
        let pw = adam7PassWidth hdr.width pass
        let ph = adam7PassHeight hdr.height pass
        if pw == 0 || ph == 0 then
          pure unit
        else do
          let pRowBytes = scanlineBytes pw hdr.colorType hdr.bitDepth
          curOff <- STRef.read offRef
          case unfilterPassClean ph pRowBytes bpp filtered curOff of
            Left err ->
              void (STRef.write (Just err) errRef)
            Right passRaw -> do
              void (STRef.write (curOff + ph * (pRowBytes + 1)) offRef)
              let xStart = passXStart pass
              let yStart = passYStart pass
              let xStep = passXStep pass
              let yStep = passYStep pass
              if byteAligned then
                ST.for 0 ph \py -> do
                  let dstY = yStart + py * yStep
                  let dstRowBase = dstY * fullRowBytes
                  let srcRowBase = py * pRowBytes
                  ST.for 0 pw \px -> do
                    let dstX = xStart + px * xStep
                    let dstPix = dstRowBase + dstX * pixelBytes
                    let srcPix = srcRowBase + px * pixelBytes
                    ST.for 0 pixelBytes \k ->
                      unsafePartial (STArrayP.poke (dstPix + k) (unsafeIdx passRaw (srcPix + k)) out)
              else
                ST.for 0 ph \py -> do
                  let dstY = yStart + py * yStep
                  let dstRowBase = dstY * fullRowBytes
                  let srcRowBase = py * pRowBytes
                  ST.for 0 pw \px -> do
                    let srcBitPos = px * hdr.bitDepth
                    let srcByte = unsafeIdx passRaw (srcRowBase + (srcBitPos `zshr` 3))
                    let srcShift = 8 - hdr.bitDepth - (srcBitPos .&. 7)
                    let sample = (srcByte `zshr` srcShift) .&. mask
                    let dstX = xStart + px * xStep
                    let dstBitPos = dstX * hdr.bitDepth
                    let dstByteIdx = dstRowBase + (dstBitPos `zshr` 3)
                    let dstShift = 8 - hdr.bitDepth - (dstBitPos .&. 7)
                    oldByte <- unsafePartial (STArrayP.peek dstByteIdx out)
                    unsafePartial (STArrayP.poke dstByteIdx (oldByte .|. (sample `shl` dstShift)) out)

  finalErr <- STRef.read errRef
  case finalErr of
    Just e -> pure (Left e)
    Nothing -> do
      frozen <- STArray.unsafeFreeze out
      pure (Right frozen)

-- | Filter (and when Adam7, interlace) raw row-major image bytes into the
-- | filtered scanline stream ready for zlib compression.
interlaceAndFilter :: FilterStrategy -> PngHeader -> Array Int -> Array Int
interlaceAndFilter rawStrat hdr raw =
  let
    strat = resolveStrategy rawStrat hdr.colorType hdr.bitDepth
    bpp = filterBpp hdr.colorType hdr.bitDepth
    fullRowBytes = scanlineBytes hdr.width hdr.colorType hdr.bitDepth
  in
    case hdr.interlace of
      NoInterlace ->
        filterPassPrealloc strat hdr.height fullRowBytes bpp raw
      Adam7 ->
        interlaceAdam7 strat hdr bpp fullRowBytes raw

interlaceAdam7 :: FilterStrategy -> PngHeader -> Int -> Int -> Array Int -> Array Int
interlaceAdam7 strat hdr bpp fullRowBytes raw = STArray.run do
  out <- STArray.new
  let bppBits = bitsPerPixel hdr.colorType hdr.bitDepth
  let byteAligned = hdr.bitDepth >= 8
  let pixelBytes = bppBits / 8
  let mask = (1 `shl` hdr.bitDepth) - 1

  ST.for 0 7 \pass -> do
    let pw = adam7PassWidth hdr.width pass
    let ph = adam7PassHeight hdr.height pass
    if pw == 0 || ph == 0 then
      pure unit
    else do
      let pRowBytes = scanlineBytes pw hdr.colorType hdr.bitDepth
      let xStart = passXStart pass
      let yStart = passYStart pass
      let xStep = passXStep pass
      let yStep = passYStep pass
      let
        passRaw =
          if byteAligned then
            STArray.run do
              buf <- STArray.new
              ST.for 0 ph \py -> do
                let srcY = yStart + py * yStep
                let srcRowBase = srcY * fullRowBytes
                ST.for 0 pw \px -> do
                  let srcX = xStart + px * xStep
                  let srcPix = srcRowBase + srcX * pixelBytes
                  ST.for 0 pixelBytes \k ->
                    void (STArray.push ((unsafeIdx raw (srcPix + k)) .&. 255) buf)
              pure buf
          else
            STArray.run do
              buf <- STArray.new
              ST.for 0 (ph * pRowBytes) \_ ->
                void (STArray.push 0 buf)
              ST.for 0 ph \py -> do
                let srcY = yStart + py * yStep
                let srcRowBase = srcY * fullRowBytes
                let dstRowBase = py * pRowBytes
                ST.for 0 pw \px -> do
                  let srcX = xStart + px * xStep
                  let srcBitPos = srcX * hdr.bitDepth
                  let srcByte = (unsafeIdx raw (srcRowBase + (srcBitPos `zshr` 3))) .&. 255
                  let srcShift = 8 - hdr.bitDepth - (srcBitPos .&. 7)
                  let sample = (srcByte `zshr` srcShift) .&. mask
                  let dstBitPos = px * hdr.bitDepth
                  let dstByteIdx = dstRowBase + (dstBitPos `zshr` 3)
                  let dstShift = 8 - hdr.bitDepth - (dstBitPos .&. 7)
                  oldByte <- unsafePartial (STArrayP.peek dstByteIdx buf)
                  unsafePartial (STArrayP.poke dstByteIdx (oldByte .|. (sample `shl` dstShift)) buf)
              pure buf
      filterPass strat ph pRowBytes bpp passRaw out
  pure out
