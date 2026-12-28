module Codec.PNG
  ( module Types
  , module Chunks
  , module Filter
  , module Pixel
  , decodePng
  , encodePng
  , encodePngWith
  , decodeRGBA8
  , decodeRGBA16
  , encodeRGBA8
  , encodeRGBA8With
  , encodeRGB8
  , encodeGray8
  ) where

import Prelude

import Codec.Deflate.Types (DeflateError(..))
import Codec.Deflate.Zlib (compressZlibClean, decompressZlibBounded)
import Codec.PNG.Adam7 (interlaceAndFilter, unfilterAndDeinterlace)
import Codec.PNG.Chunks (inspectChunks) as Chunks
import Codec.PNG.Chunks (parsePngChunks, writePngContainer)
import Codec.PNG.Filter (paethPredictor) as Filter
import Codec.PNG.Pixel (packSubByteRows, toRGBA16, toRGBA8) as Pixel
import Codec.PNG.Pixel (toRGBA16, toRGBA8, validateDataBytes, validatePalette, validatePaletteIndices, validateTransparency)
import Codec.PNG.Types
  ( ChunkInfo
  , ColorType(..)
  , EncodeOptions
  , FilterStrategy(..)
  , FilterType(..)
  , InterlaceMethod(..)
  , PngError(..)
  , PngHeader
  , PngImage
  , Transparency(..)
  , adam7PassHeight
  , adam7PassWidth
  , bitsPerPixel
  , channelCount
  , colorTypeCode
  , colorTypeFromCode
  , computeFilteredBytes
  , computeRawImageBytes
  , defaultEncodeOptions
  , filterBpp
  , filterTypeCode
  , filterTypeFromCode
  , interlaceCode
  , interlaceFromCode
  , isValidBitDepth
  , maxSampleValue
  , scanlineBytes
  ) as Types
import Codec.PNG.Types
  ( ColorType(..)
  , EncodeOptions
  , InterlaceMethod(..)
  , PngError(..)
  , PngHeader
  , PngImage
  , Transparency(..)
  , computeFilteredBytes
  , computeRawImageBytes
  , defaultEncodeOptions
  , isValidBitDepth
  )
import Data.Array as Array
import Data.Either (Either(..))

-- | Decode a complete PNG byte array into a `PngImage`, preserving native
-- | color type, bit depth, palette, `tRNS`, and raw unpacked scanline bytes.
decodePng :: Array Int -> Either PngError PngImage
decodePng bytes = do
  parsed <- parsePngChunks bytes
  let hdr = parsed.header
  expectedLen <- computeFilteredBytes hdr
  filtered <- case decompressZlibBounded expectedLen parsed.idatData of
    Left (OutputLimitExceeded r) -> Left (InvalidDecompressedLength { expected: expectedLen, actual: r.attempted })
    Left zErr -> Left (ZlibError zErr)
    Right arr -> Right arr
  let actualLen = Array.length filtered
  if actualLen /= expectedLen then
    Left (InvalidDecompressedLength { expected: expectedLen, actual: actualLen })
  else do
    rawPixels <- unfilterAndDeinterlace hdr filtered
    let
      img =
        { width: hdr.width
        , height: hdr.height
        , bitDepth: hdr.bitDepth
        , colorType: hdr.colorType
        , interlace: hdr.interlace
        , palette: parsed.palette
        , transparency: parsed.transparency
        , data: rawPixels
        }
    validatePaletteIndices img
    Right img

-- | Validate an encodable `PngImage` for the target interlace mode before encoding.
validateEncodeImage :: InterlaceMethod -> PngImage -> Either PngError PngHeader
validateEncodeImage targetInterlace img =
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
        , interlace: targetInterlace
        }
    in do
      expectedRaw <- computeRawImageBytes hdr
      _ <- computeFilteredBytes hdr
      let actualRaw = Array.length img.data
      if actualRaw /= expectedRaw then
        Left (InvalidEncodeInput ("raw pixel byte length mismatch: expected " <> show expectedRaw <> ", got " <> show actualRaw))
      else do
        validatePalette img
        validateTransparency img
        validatePaletteIndices img
        validateDataBytes img.data
        Right hdr

-- | Encode a `PngImage` using explicit `EncodeOptions`.
-- | Note: `opts.interlace` overrides `img.interlace` in the emitted PNG.
encodePngWith :: EncodeOptions -> PngImage -> Either PngError (Array Int)
encodePngWith opts img = do
  hdr <- validateEncodeImage opts.interlace img
  let filtered = interlaceAndFilter opts.filterStrategy hdr img.data
  let lvl = if opts.compressionLevel < 0 then 0 else if opts.compressionLevel > 6 then 6 else opts.compressionLevel
  let zlibBytes = compressZlibClean lvl filtered
  Right (writePngContainer hdr img.palette img.transparency zlibBytes opts.idatChunkSize)

-- | Encode a `PngImage` using default compression/filtering and `img.interlace`.
encodePng :: PngImage -> Either PngError (Array Int)
encodePng img =
  encodePngWith (defaultEncodeOptions { interlace = img.interlace }) img

-- | Decode PNG directly to flat 8-bit RGBA (`4 * width * height` bytes).
decodeRGBA8 :: Array Int -> Either PngError { width :: Int, height :: Int, pixels :: Array Int }
decodeRGBA8 bytes = decodePng bytes >>= toRGBA8

-- | Decode PNG directly to flat 16-bit big-endian RGBA (`8 * width * height` bytes).
decodeRGBA16 :: Array Int -> Either PngError { width :: Int, height :: Int, pixels :: Array Int }
decodeRGBA16 bytes = decodePng bytes >>= toRGBA16

-- | Encode flat 8-bit RGBA pixels (`4 * width * height` bytes) with custom options.
encodeRGBA8With :: EncodeOptions -> Int -> Int -> Array Int -> Either PngError (Array Int)
encodeRGBA8With opts width height pixels =
  encodePngWith opts
    { width
    , height
    , bitDepth: 8
    , colorType: RGBA
    , interlace: opts.interlace
    , palette: []
    , transparency: NoTransparency
    , data: pixels
    }

-- | Encode flat 8-bit RGBA pixels (`4 * width * height` bytes) with defaults.
encodeRGBA8 :: Int -> Int -> Array Int -> Either PngError (Array Int)
encodeRGBA8 = encodeRGBA8With defaultEncodeOptions

-- | Encode flat 8-bit RGB pixels (`3 * width * height` bytes) with defaults.
encodeRGB8 :: Int -> Int -> Array Int -> Either PngError (Array Int)
encodeRGB8 width height pixels =
  encodePngWith defaultEncodeOptions
    { width
    , height
    , bitDepth: 8
    , colorType: RGB
    , interlace: NoInterlace
    , palette: []
    , transparency: NoTransparency
    , data: pixels
    }

-- | Encode flat 8-bit Grayscale pixels (`width * height` bytes) with defaults.
encodeGray8 :: Int -> Int -> Array Int -> Either PngError (Array Int)
encodeGray8 width height pixels =
  encodePngWith defaultEncodeOptions
    { width
    , height
    , bitDepth: 8
    , colorType: Grayscale
    , interlace: NoInterlace
    , palette: []
    , transparency: NoTransparency
    , data: pixels
    }
