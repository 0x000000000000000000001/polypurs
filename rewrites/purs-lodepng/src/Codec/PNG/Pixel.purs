module Codec.PNG.Pixel
  ( scaleSubByteTo8
  , findOutOfRangeByte
  , validateDataBytes
  , validatePalette
  , validateTransparency
  , validatePaletteIndices
  , toRGBA8
  , toRGBA16
  , packSubByteRows
  ) where

import Prelude

import Codec.Deflate.Tables (unsafeIdx)
import Codec.PNG.Types
  ( ColorType(..)
  , PngError(..)
  , PngHeader
  , PngImage
  , Transparency(..)
  , computeRawImageBytes
  , computeScanlineBytes
  , isValidBitDepth
  , maxPngBytes
  , maxSampleValue
  , safeMulInt
  , scanlineBytes
  )
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..))

-- | Exact PNG bit-replication scaling from 1/2/4/8-bit sample to 8-bit [0..255].
scaleSubByteTo8 :: Int -> Int -> Int
scaleSubByteTo8 bd sample =
  if bd == 1 then sample * 255
  else if bd == 2 then sample * 85
  else if bd == 4 then sample * 17
  else sample .&. 255

-- | Return the index of the first element outside `0..255`, or `-1` if all valid.
findOutOfRangeByte :: Array Int -> Int
findOutOfRangeByte arr =
  let n = Array.length arr
  in findOutOfRangeLoop arr (n - 3) n 0

findOutOfRangeLoop :: Array Int -> Int -> Int -> Int -> Int
findOutOfRangeLoop arr limit n i
  | i < limit =
      let
        b0 = unsafeIdx arr i
        b1 = unsafeIdx arr (i + 1)
        b2 = unsafeIdx arr (i + 2)
        b3 = unsafeIdx arr (i + 3)
      in
        if ((b0 .|. b1 .|. b2 .|. b3) .&. (-256)) == 0 then
          findOutOfRangeLoop arr limit n (i + 4)
        else if (b0 .&. (-256)) /= 0 then i
        else if (b1 .&. (-256)) /= 0 then i + 1
        else if (b2 .&. (-256)) /= 0 then i + 2
        else i + 3
  | i < n =
      if ((unsafeIdx arr i) .&. (-256)) /= 0 then i
      else findOutOfRangeLoop arr limit n (i + 1)
  | otherwise = -1

-- | Verify all raw pixel bytes are strictly within `0..255`.
validateDataBytes :: Array Int -> Either PngError Unit
validateDataBytes arr =
  let
    badIdx = findOutOfRangeByte arr
  in
    if badIdx >= 0 then
      Left (InvalidEncodeInput ("pixel byte out of range 0..255 at index " <> show badIdx <> ": " <> show (unsafeIdx arr badIdx)))
    else
      Right unit

-- | Validate `img.palette` length, color-type rules, and byte range `0..255`.
validatePalette :: PngImage -> Either PngError Unit
validatePalette img =
  let
    pLen = Array.length img.palette
    checkBytes =
      let
        badIdx = findOutOfRangeByte img.palette
      in
        if badIdx >= 0 then
          Left (InvalidPLTE ("PLTE byte out of range 0..255 at index " <> show badIdx <> ": " <> show (unsafeIdx img.palette badIdx)))
        else
          Right unit
  in
    case img.colorType of
      Indexed ->
        if pLen == 0 || (pLen `mod` 3) /= 0 || pLen > 768 then
          Left (InvalidPLTE ("indexed image requires valid PLTE (3..768 bytes, multiple of 3), got " <> show pLen))
        else if (pLen / 3) > (1 `shl` img.bitDepth) then
          Left (InvalidPLTE ("PLTE entries " <> show (pLen / 3) <> " exceed 2^" <> show img.bitDepth))
        else
          checkBytes
      Grayscale ->
        if pLen /= 0 then Left (InvalidPLTE "PLTE not allowed for Grayscale") else Right unit
      GrayscaleAlpha ->
        if pLen /= 0 then Left (InvalidPLTE "PLTE not allowed for GrayscaleAlpha") else Right unit
      _ ->
        if pLen /= 0 && ((pLen `mod` 3) /= 0 || pLen > 768) then
          Left (InvalidPLTE ("invalid optional PLTE length " <> show pLen))
        else
          checkBytes

-- | Validate `img.transparency` color-type compatibility, range, and alpha bytes `0..255`.
validateTransparency :: PngImage -> Either PngError Unit
validateTransparency img =
  let
    maxVal = maxSampleValue img.bitDepth
  in
    case img.colorType, img.transparency of
      _, NoTransparency -> Right unit
      Grayscale, TrnsGray g ->
        if g < 0 || g > maxVal then
          Left (InvalidTRNS ("Grayscale tRNS value out of range: " <> show g))
        else
          Right unit
      RGB, TrnsRGB rgb ->
        if rgb.r < 0 || rgb.r > maxVal || rgb.g < 0 || rgb.g > maxVal || rgb.b < 0 || rgb.b > maxVal then
          Left (InvalidTRNS "RGB tRNS value out of range")
        else
          Right unit
      Indexed, TrnsIndexed alphas ->
        if Array.length alphas > (Array.length img.palette / 3) then
          Left (InvalidTRNS "Indexed tRNS exceeds palette size")
        else
          let
            badIdx = findOutOfRangeByte alphas
          in
            if badIdx >= 0 then
              Left (InvalidTRNS ("Indexed tRNS alpha out of range 0..255 at index " <> show badIdx <> ": " <> show (unsafeIdx alphas badIdx)))
            else
              Right unit
      _, _ ->
        Left (InvalidTRNS ("incompatible tRNS for color type " <> show img.colorType))

-- | Internal palette index scan assuming dimensions, bitDepth, raw length, and palette are validated.
validatePaletteIndicesChecked :: PngImage -> Either PngError Unit
validatePaletteIndicesChecked img =
  if img.colorType /= Indexed then
    Right unit
  else
    let
      numEntries = Array.length img.palette / 3
      rowBytes = scanlineBytes img.width Indexed img.bitDepth
      mask = (1 `shl` img.bitDepth) - 1
    in
      ST.run do
        errRef <- STRef.new (Nothing :: Maybe PngError)
        yRef <- STRef.new 0
        ST.while ((\y -> y < img.height) <$> STRef.read yRef) do
          y <- STRef.read yRef
          let rowOff = y * rowBytes
          xRef <- STRef.new 0
          ST.while ((\x -> x < img.width) <$> STRef.read xRef) do
            x <- STRef.read xRef
            if img.bitDepth == 8 then do
              let idx = unsafeIdx img.data (rowOff + x)
              if idx < 0 || idx >= numEntries then do
                void (STRef.write (Just (InvalidPaletteIndex idx numEntries)) errRef)
                void (STRef.write img.width xRef)
                void (STRef.write img.height yRef)
              else
                void (STRef.write (x + 1) xRef)
            else do
              let bitPos = x * img.bitDepth
              let rawByte = unsafeIdx img.data (rowOff + (bitPos `zshr` 3))
              if rawByte < 0 || rawByte > 255 then do
                void (STRef.write (Just (InvalidEncodeInput ("pixel byte out of range 0..255: " <> show rawByte))) errRef)
                void (STRef.write img.width xRef)
                void (STRef.write img.height yRef)
              else do
                let shift = 8 - img.bitDepth - (bitPos .&. 7)
                let idx = (rawByte `zshr` shift) .&. mask
                if idx >= numEntries then do
                  void (STRef.write (Just (InvalidPaletteIndex idx numEntries)) errRef)
                  void (STRef.write img.width xRef)
                  void (STRef.write img.height yRef)
                else
                  void (STRef.write (x + 1) xRef)
          mErr <- STRef.read errRef
          case mErr of
            Just _ -> void (STRef.write img.height yRef)
            Nothing -> void (STRef.write (y + 1) yRef)
        finalErr <- STRef.read errRef
        case finalErr of
          Just e -> pure (Left e)
          Nothing -> pure (Right unit)

-- | Verify all unpacked pixel indices in an Indexed image are within palette bounds,
-- | after checking structural safety (dimensions, bitDepth, raw length, palette).
validatePaletteIndices :: PngImage -> Either PngError Unit
validatePaletteIndices img =
  if img.colorType /= Indexed then
    Right unit
  else if img.width <= 0 || img.height <= 0 then
    Left (InvalidEncodeInput ("invalid dimensions " <> show img.width <> "x" <> show img.height))
  else if not (isValidBitDepth Indexed img.bitDepth) then
    Left (InvalidEncodeInput ("invalid bitDepth " <> show img.bitDepth <> " for colorType Indexed"))
  else
    let
      hdr =
        { width: img.width
        , height: img.height
        , bitDepth: img.bitDepth
        , colorType: Indexed
        , interlace: img.interlace
        }
    in do
      expectedRaw <- computeRawImageBytes hdr
      let actualRaw = Array.length img.data
      if actualRaw /= expectedRaw then
        Left (InvalidEncodeInput ("raw pixel byte length mismatch: expected " <> show expectedRaw <> ", got " <> show actualRaw))
      else do
        validatePalette img
        validatePaletteIndicesChecked img

-- | Validate all structural, length, palette, transparency, and byte-range invariants
-- | before pixel conversion (`outBytesPerPixel` is 4 for RGBA8 or 8 for RGBA16).
validatePixelImage :: Int -> PngImage -> Either PngError PngHeader
validatePixelImage outBytesPerPixel img =
  if img.width <= 0 || img.height <= 0 then
    Left (InvalidEncodeInput ("invalid dimensions " <> show img.width <> "x" <> show img.height))
  else if not (isValidBitDepth img.colorType img.bitDepth) then
    Left (InvalidEncodeInput ("invalid bitDepth " <> show img.bitDepth <> " for colorType " <> show img.colorType))
  else
    let
      hdr =
        { width: img.width
        , height: img.height
        , bitDepth: img.bitDepth
        , colorType: img.colorType
        , interlace: img.interlace
        }
    in do
      expectedRaw <- computeRawImageBytes hdr
      case safeMulInt img.width img.height (2147483647 / outBytesPerPixel) of
        Nothing -> Left (ImageTooLarge img.width img.height)
        Just _ -> do
          let actualRaw = Array.length img.data
          if actualRaw /= expectedRaw then
            Left (InvalidEncodeInput ("raw pixel byte length mismatch: expected " <> show expectedRaw <> ", got " <> show actualRaw))
          else do
            validatePalette img
            validateTransparency img
            validatePaletteIndicesChecked img
            validateDataBytes img.data
            Right hdr

-- | Convert any decoded PngImage (all 5 color types, bit depths 1/2/4/8/16,
-- | PLTE, and tRNS) to flat 8-bit RGBA pixels (`4 * width * height` bytes).
toRGBA8 :: PngImage -> Either PngError { width :: Int, height :: Int, pixels :: Array Int }
toRGBA8 img = do
  _ <- validatePixelImage 4 img
  let w = img.width
  let h = img.height
  let bd = img.bitDepth
  let raw = img.data
  if img.colorType == RGBA && bd == 8 then
    -- Already validated as exact 4*w*h bytes in 0..255.
    Right { width: w, height: h, pixels: raw }
  else
    Right { width: w, height: h, pixels: convertToRGBA8 img w h bd raw }

convertToRGBA8 :: PngImage -> Int -> Int -> Int -> Array Int -> Array Int
convertToRGBA8 img w h bd raw =
  let
    rowBytes = scanlineBytes w img.colorType bd
    mask = (1 `shl` bd) - 1
  in
    STArray.run do
      out <- STArray.new
      case img.colorType of
        Grayscale ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 2
                let hi = (unsafeIdx raw off) .&. 255
                let lo = (unsafeIdx raw (off + 1)) .&. 255
                let val16 = (hi `shl` 8) .|. lo
                let
                  a = case img.transparency of
                    TrnsGray t | val16 == t -> 0
                    _ -> 255
                void (STArray.push hi out)
                void (STArray.push hi out)
                void (STArray.push hi out)
                void (STArray.push a out)
          else if bd == 8 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let g = (unsafeIdx raw (rowOff + x)) .&. 255
                let
                  a = case img.transparency of
                    TrnsGray t | g == t -> 0
                    _ -> 255
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push a out)
          else
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let bitPos = x * bd
                let b = (unsafeIdx raw (rowOff + (bitPos `zshr` 3))) .&. 255
                let shift = 8 - bd - (bitPos .&. 7)
                let sample = (b `zshr` shift) .&. mask
                let g = scaleSubByteTo8 bd sample
                let
                  a = case img.transparency of
                    TrnsGray t | sample == t -> 0
                    _ -> 255
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push a out)

        RGB ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 6
                let rHi = (unsafeIdx raw off) .&. 255
                let rLo = (unsafeIdx raw (off + 1)) .&. 255
                let gHi = (unsafeIdx raw (off + 2)) .&. 255
                let gLo = (unsafeIdx raw (off + 3)) .&. 255
                let bHi = (unsafeIdx raw (off + 4)) .&. 255
                let bLo = (unsafeIdx raw (off + 5)) .&. 255
                let r16 = (rHi `shl` 8) .|. rLo
                let g16 = (gHi `shl` 8) .|. gLo
                let b16 = (bHi `shl` 8) .|. bLo
                let
                  a = case img.transparency of
                    TrnsRGB t | r16 == t.r && g16 == t.g && b16 == t.b -> 0
                    _ -> 255
                void (STArray.push rHi out)
                void (STArray.push gHi out)
                void (STArray.push bHi out)
                void (STArray.push a out)
          else
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 3
                let r = (unsafeIdx raw off) .&. 255
                let g = (unsafeIdx raw (off + 1)) .&. 255
                let b = (unsafeIdx raw (off + 2)) .&. 255
                let
                  a = case img.transparency of
                    TrnsRGB t | r == t.r && g == t.g && b == t.b -> 0
                    _ -> 255
                void (STArray.push r out)
                void (STArray.push g out)
                void (STArray.push b out)
                void (STArray.push a out)

        Indexed -> do
          let plte = img.palette
          let
            trnsAlphas = case img.transparency of
              TrnsIndexed arr -> arr
              _ -> []
          let trnsLen = Array.length trnsAlphas
          ST.for 0 h \y -> do
            let rowOff = y * rowBytes
            ST.for 0 w \x -> do
              let
                idx =
                  if bd == 8 then
                    (unsafeIdx raw (rowOff + x)) .&. 255
                  else
                    let
                      bitPos = x * bd
                      b = (unsafeIdx raw (rowOff + (bitPos `zshr` 3))) .&. 255
                      shift = 8 - bd - (bitPos .&. 7)
                    in
                      (b `zshr` shift) .&. mask
              let pOff = idx * 3
              let r = (unsafeIdx plte pOff) .&. 255
              let g = (unsafeIdx plte (pOff + 1)) .&. 255
              let b = (unsafeIdx plte (pOff + 2)) .&. 255
              let a = if idx < trnsLen then (unsafeIdx trnsAlphas idx) .&. 255 else 255
              void (STArray.push r out)
              void (STArray.push g out)
              void (STArray.push b out)
              void (STArray.push a out)

        GrayscaleAlpha ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 4
                let gHi = (unsafeIdx raw off) .&. 255
                let aHi = (unsafeIdx raw (off + 2)) .&. 255
                void (STArray.push gHi out)
                void (STArray.push gHi out)
                void (STArray.push gHi out)
                void (STArray.push aHi out)
          else
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 2
                let g = (unsafeIdx raw off) .&. 255
                let a = (unsafeIdx raw (off + 1)) .&. 255
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push a out)

        RGBA ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 8
                void (STArray.push ((unsafeIdx raw off) .&. 255) out)
                void (STArray.push ((unsafeIdx raw (off + 2)) .&. 255) out)
                void (STArray.push ((unsafeIdx raw (off + 4)) .&. 255) out)
                void (STArray.push ((unsafeIdx raw (off + 6)) .&. 255) out)
          else
            ST.for 0 (w * h * 4) \i ->
              void (STArray.push ((unsafeIdx raw i) .&. 255) out)
      pure out

-- | Convert any decoded PngImage to flat 16-bit big-endian RGBA pixels
-- | (`8 * width * height` bytes: [rHi, rLo, gHi, gLo, bHi, bLo, aHi, aLo, ...]).
toRGBA16 :: PngImage -> Either PngError { width :: Int, height :: Int, pixels :: Array Int }
toRGBA16 img = do
  _ <- validatePixelImage 8 img
  let w = img.width
  let h = img.height
  let bd = img.bitDepth
  let raw = img.data
  if img.colorType == RGBA && bd == 16 then
    -- Already validated as exact 8*w*h bytes in 0..255.
    Right { width: w, height: h, pixels: raw }
  else
    Right { width: w, height: h, pixels: convertToRGBA16 img w h bd raw }

convertToRGBA16 :: PngImage -> Int -> Int -> Int -> Array Int -> Array Int
convertToRGBA16 img w h bd raw =
  let
    rowBytes = scanlineBytes w img.colorType bd
    mask = (1 `shl` bd) - 1
  in
    STArray.run do
      out <- STArray.new
      case img.colorType of
        Grayscale ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 2
                let hi = (unsafeIdx raw off) .&. 255
                let lo = (unsafeIdx raw (off + 1)) .&. 255
                let val16 = (hi `shl` 8) .|. lo
                let
                  aByte = case img.transparency of
                    TrnsGray t | val16 == t -> 0
                    _ -> 255
                void (STArray.push hi out)
                void (STArray.push lo out)
                void (STArray.push hi out)
                void (STArray.push lo out)
                void (STArray.push hi out)
                void (STArray.push lo out)
                void (STArray.push aByte out)
                void (STArray.push aByte out)
          else
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let
                  sample =
                    if bd == 8 then
                      (unsafeIdx raw (rowOff + x)) .&. 255
                    else
                      let
                        bitPos = x * bd
                        b = (unsafeIdx raw (rowOff + (bitPos `zshr` 3))) .&. 255
                        shift = 8 - bd - (bitPos .&. 7)
                      in
                        (b `zshr` shift) .&. mask
                let g = scaleSubByteTo8 bd sample
                let
                  aByte = case img.transparency of
                    TrnsGray t | sample == t -> 0
                    _ -> 255
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push aByte out)
                void (STArray.push aByte out)

        RGB ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 6
                let rHi = (unsafeIdx raw off) .&. 255
                let rLo = (unsafeIdx raw (off + 1)) .&. 255
                let gHi = (unsafeIdx raw (off + 2)) .&. 255
                let gLo = (unsafeIdx raw (off + 3)) .&. 255
                let bHi = (unsafeIdx raw (off + 4)) .&. 255
                let bLo = (unsafeIdx raw (off + 5)) .&. 255
                let r16 = (rHi `shl` 8) .|. rLo
                let g16 = (gHi `shl` 8) .|. gLo
                let b16 = (bHi `shl` 8) .|. bLo
                let
                  aByte = case img.transparency of
                    TrnsRGB t | r16 == t.r && g16 == t.g && b16 == t.b -> 0
                    _ -> 255
                void (STArray.push rHi out)
                void (STArray.push rLo out)
                void (STArray.push gHi out)
                void (STArray.push gLo out)
                void (STArray.push bHi out)
                void (STArray.push bLo out)
                void (STArray.push aByte out)
                void (STArray.push aByte out)
          else
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 3
                let r = (unsafeIdx raw off) .&. 255
                let g = (unsafeIdx raw (off + 1)) .&. 255
                let b = (unsafeIdx raw (off + 2)) .&. 255
                let
                  aByte = case img.transparency of
                    TrnsRGB t | r == t.r && g == t.g && b == t.b -> 0
                    _ -> 255
                void (STArray.push r out)
                void (STArray.push r out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push b out)
                void (STArray.push b out)
                void (STArray.push aByte out)
                void (STArray.push aByte out)

        Indexed -> do
          let plte = img.palette
          let
            trnsAlphas = case img.transparency of
              TrnsIndexed arr -> arr
              _ -> []
          let trnsLen = Array.length trnsAlphas
          ST.for 0 h \y -> do
            let rowOff = y * rowBytes
            ST.for 0 w \x -> do
              let
                idx =
                  if bd == 8 then
                    (unsafeIdx raw (rowOff + x)) .&. 255
                  else
                    let
                      bitPos = x * bd
                      b = (unsafeIdx raw (rowOff + (bitPos `zshr` 3))) .&. 255
                      shift = 8 - bd - (bitPos .&. 7)
                    in
                      (b `zshr` shift) .&. mask
              let pOff = idx * 3
              let r = (unsafeIdx plte pOff) .&. 255
              let g = (unsafeIdx plte (pOff + 1)) .&. 255
              let b = (unsafeIdx plte (pOff + 2)) .&. 255
              let a = if idx < trnsLen then (unsafeIdx trnsAlphas idx) .&. 255 else 255
              void (STArray.push r out)
              void (STArray.push r out)
              void (STArray.push g out)
              void (STArray.push g out)
              void (STArray.push b out)
              void (STArray.push b out)
              void (STArray.push a out)
              void (STArray.push a out)

        GrayscaleAlpha ->
          if bd == 16 then
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 4
                let gHi = (unsafeIdx raw off) .&. 255
                let gLo = (unsafeIdx raw (off + 1)) .&. 255
                let aHi = (unsafeIdx raw (off + 2)) .&. 255
                let aLo = (unsafeIdx raw (off + 3)) .&. 255
                void (STArray.push gHi out)
                void (STArray.push gLo out)
                void (STArray.push gHi out)
                void (STArray.push gLo out)
                void (STArray.push gHi out)
                void (STArray.push gLo out)
                void (STArray.push aHi out)
                void (STArray.push aLo out)
          else
            ST.for 0 h \y -> do
              let rowOff = y * rowBytes
              ST.for 0 w \x -> do
                let off = rowOff + x * 2
                let g = (unsafeIdx raw off) .&. 255
                let a = (unsafeIdx raw (off + 1)) .&. 255
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push g out)
                void (STArray.push a out)
                void (STArray.push a out)

        RGBA ->
          if bd == 16 then
            ST.for 0 (w * h * 8) \i ->
              void (STArray.push ((unsafeIdx raw i) .&. 255) out)
          else
            ST.for 0 (w * h * 4) \i -> do
              let v = (unsafeIdx raw i) .&. 255
              void (STArray.push v out)
              void (STArray.push v out)
      pure out

-- | Pack unpacked 1-sample-per-element values (`width * height` entries in `0 .. 2^bd - 1`)
-- | into MSB-first byte-padded PNG scanlines for bitDepth 1, 2, or 4.
packSubByteRows :: Int -> Int -> Int -> Array Int -> Either PngError (Array Int)
packSubByteRows width height bd samples =
  if width <= 0 || height <= 0 then
    Left (InvalidEncodeInput ("invalid dimensions " <> show width <> "x" <> show height))
  else if bd /= 1 && bd /= 2 && bd /= 4 then
    Left (InvalidEncodeInput ("packSubByteRows requires bitDepth 1, 2, or 4, got " <> show bd))
  else do
    rowBytes <- computeScanlineBytes width Grayscale bd
    case safeMulInt width height maxPngBytes of
      Nothing -> Left (ImageTooLarge width height)
      Just expectedSamples ->
        case safeMulInt height rowBytes maxPngBytes of
          Nothing -> Left (ImageTooLarge width height)
          Just _ ->
            let
              actualSamples = Array.length samples
              maxVal = (1 `shl` bd) - 1
            in
              if actualSamples /= expectedSamples then
                Left (InvalidEncodeInput ("sub-byte sample count mismatch: expected " <> show expectedSamples <> ", got " <> show actualSamples))
              else
                ST.run do
                  out <- STArray.new
                  errRef <- STRef.new (Nothing :: Maybe PngError)
                  let ppb = 8 / bd
                  yRef <- STRef.new 0
                  ST.while ((\y -> y < height) <$> STRef.read yRef) do
                    y <- STRef.read yRef
                    let srcRow = y * width
                    bxRef <- STRef.new 0
                    ST.while ((\bx -> bx < rowBytes) <$> STRef.read bxRef) do
                      bx <- STRef.read bxRef
                      accRef <- STRef.new 0
                      kRef <- STRef.new 0
                      ST.while ((\k -> k < ppb) <$> STRef.read kRef) do
                        k <- STRef.read kRef
                        let x = bx * ppb + k
                        if x < width then do
                          let s = unsafeIdx samples (srcRow + x)
                          if s < 0 || s > maxVal then do
                            void (STRef.write (Just (InvalidEncodeInput ("sub-byte sample out of range 0.." <> show maxVal <> ": " <> show s))) errRef)
                            void (STRef.write ppb kRef)
                            void (STRef.write rowBytes bxRef)
                            void (STRef.write height yRef)
                          else do
                            let shift = 8 - bd - k * bd
                            acc <- STRef.read accRef
                            void (STRef.write (acc .|. (s `shl` shift)) accRef)
                            void (STRef.write (k + 1) kRef)
                        else
                          void (STRef.write ppb kRef)
                      mErr <- STRef.read errRef
                      case mErr of
                        Just _ -> void (STRef.write rowBytes bxRef)
                        Nothing -> do
                          finalByte <- STRef.read accRef
                          void (STArray.push finalByte out)
                          void (STRef.write (bx + 1) bxRef)
                    mErr <- STRef.read errRef
                    case mErr of
                      Just _ -> void (STRef.write height yRef)
                      Nothing -> void (STRef.write (y + 1) yRef)
                  finalErr <- STRef.read errRef
                  case finalErr of
                    Just e -> pure (Left e)
                    Nothing -> do
                      frozen <- STArray.unsafeFreeze out
                      pure (Right frozen)
