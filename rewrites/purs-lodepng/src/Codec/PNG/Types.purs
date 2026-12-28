module Codec.PNG.Types
  ( ColorType(..)
  , colorTypeCode
  , colorTypeFromCode
  , channelCount
  , isValidBitDepth
  , bitsPerPixel
  , filterBpp
  , scanlineBytes
  , maxSampleValue
  , InterlaceMethod(..)
  , interlaceCode
  , interlaceFromCode
  , FilterType(..)
  , filterTypeCode
  , filterTypeFromCode
  , FilterStrategy(..)
  , Transparency(..)
  , PngHeader
  , PngImage
  , ChunkInfo
  , EncodeOptions
  , defaultEncodeOptions
  , PngError(..)
  , maxPngDimension
  , maxPngBytes
  , safeMulInt
  , computeScanlineBytes
  , computeRawImageBytes
  , computeFilteredBytes
  , adam7PassWidth
  , adam7PassHeight
  ) where

import Prelude

import Codec.Deflate.Types (DeflateError)
import Data.Either (Either(..))
import Data.Int.Bits (shl)
import Data.Maybe (Maybe(..))

-- | PNG color types defined by RFC 2083 / ISO/IEC 15948.
data ColorType
  = Grayscale
  | RGB
  | Indexed
  | GrayscaleAlpha
  | RGBA

derive instance eqColorType :: Eq ColorType

instance showColorType :: Show ColorType where
  show = case _ of
    Grayscale -> "Grayscale"
    RGB -> "RGB"
    Indexed -> "Indexed"
    GrayscaleAlpha -> "GrayscaleAlpha"
    RGBA -> "RGBA"

colorTypeCode :: ColorType -> Int
colorTypeCode = case _ of
  Grayscale -> 0
  RGB -> 2
  Indexed -> 3
  GrayscaleAlpha -> 4
  RGBA -> 6

colorTypeFromCode :: Int -> Maybe ColorType
colorTypeFromCode = case _ of
  0 -> Just Grayscale
  2 -> Just RGB
  3 -> Just Indexed
  4 -> Just GrayscaleAlpha
  6 -> Just RGBA
  _ -> Nothing

channelCount :: ColorType -> Int
channelCount = case _ of
  Grayscale -> 1
  RGB -> 3
  Indexed -> 1
  GrayscaleAlpha -> 2
  RGBA -> 4

isValidBitDepth :: ColorType -> Int -> Boolean
isValidBitDepth ct bd = case ct of
  Grayscale -> bd == 1 || bd == 2 || bd == 4 || bd == 8 || bd == 16
  RGB -> bd == 8 || bd == 16
  Indexed -> bd == 1 || bd == 2 || bd == 4 || bd == 8
  GrayscaleAlpha -> bd == 8 || bd == 16
  RGBA -> bd == 8 || bd == 16

bitsPerPixel :: ColorType -> Int -> Int
bitsPerPixel ct bd = channelCount ct * bd

-- | Filter byte stride (bytes per complete pixel, rounded up to at least 1).
filterBpp :: ColorType -> Int -> Int
filterBpp ct bd =
  let
    bpp = (bitsPerPixel ct bd + 7) / 8
  in
    if bpp < 1 then 1 else bpp

-- | Number of bytes in a single unpacked scanline of `width` pixels.
-- | Caller must ensure `width * bitsPerPixel` does not overflow 32-bit Int.
scanlineBytes :: Int -> ColorType -> Int -> Int
scanlineBytes width ct bd =
  let
    bits = width * bitsPerPixel ct bd
  in
    (bits + 7) / 8

-- | Maximum sample value representable at the given bit depth.
maxSampleValue :: Int -> Int
maxSampleValue bd = (1 `shl` bd) - 1

-- | PNG interlacing method.
data InterlaceMethod
  = NoInterlace
  | Adam7

derive instance eqInterlaceMethod :: Eq InterlaceMethod

instance showInterlaceMethod :: Show InterlaceMethod where
  show = case _ of
    NoInterlace -> "NoInterlace"
    Adam7 -> "Adam7"

interlaceCode :: InterlaceMethod -> Int
interlaceCode = case _ of
  NoInterlace -> 0
  Adam7 -> 1

interlaceFromCode :: Int -> Maybe InterlaceMethod
interlaceFromCode = case _ of
  0 -> Just NoInterlace
  1 -> Just Adam7
  _ -> Nothing

-- | The 5 standard PNG filter types (filter method 0).
data FilterType
  = FilterNone
  | FilterSub
  | FilterUp
  | FilterAverage
  | FilterPaeth

derive instance eqFilterType :: Eq FilterType

instance showFilterType :: Show FilterType where
  show = case _ of
    FilterNone -> "None"
    FilterSub -> "Sub"
    FilterUp -> "Up"
    FilterAverage -> "Average"
    FilterPaeth -> "Paeth"

filterTypeCode :: FilterType -> Int
filterTypeCode = case _ of
  FilterNone -> 0
  FilterSub -> 1
  FilterUp -> 2
  FilterAverage -> 3
  FilterPaeth -> 4

filterTypeFromCode :: Int -> Maybe FilterType
filterTypeFromCode = case _ of
  0 -> Just FilterNone
  1 -> Just FilterSub
  2 -> Just FilterUp
  3 -> Just FilterAverage
  4 -> Just FilterPaeth
  _ -> Nothing

-- | Encoder scanline filter selection policy.
data FilterStrategy
  = FilterAuto
  | FilterFixed FilterType
  | FilterAdaptiveMinSum

derive instance eqFilterStrategy :: Eq FilterStrategy

instance showFilterStrategy :: Show FilterStrategy where
  show = case _ of
    FilterAuto -> "auto"
    FilterFixed ft -> show ft
    FilterAdaptiveMinSum -> "adaptive"

-- | Optional PNG transparency (`tRNS`) information.
data Transparency
  = NoTransparency
  | TrnsGray Int
  | TrnsRGB { r :: Int, g :: Int, b :: Int }
  | TrnsIndexed (Array Int)

derive instance eqTransparency :: Eq Transparency

instance showTransparency :: Show Transparency where
  show = case _ of
    NoTransparency -> "NoTransparency"
    TrnsGray g -> "TrnsGray(" <> show g <> ")"
    TrnsRGB rgb -> "TrnsRGB(" <> show rgb.r <> "," <> show rgb.g <> "," <> show rgb.b <> ")"
    TrnsIndexed arr -> "TrnsIndexed(" <> show arr <> ")"

-- | Decoded `IHDR` header fields.
type PngHeader =
  { width :: Int
  , height :: Int
  , bitDepth :: Int
  , colorType :: ColorType
  , interlace :: InterlaceMethod
  }

-- | Full decoded or encodable PNG image preserving native color type,
-- | bit depth, optional palette, optional `tRNS`, and raw packed pixel rows.
type PngImage =
  { width :: Int
  , height :: Int
  , bitDepth :: Int
  , colorType :: ColorType
  , interlace :: InterlaceMethod
  , palette :: Array Int
  , transparency :: Transparency
  , data :: Array Int
  }

-- | Summary record for chunk inspection.
type ChunkInfo =
  { chunkType :: String
  , length :: Int
  , crc :: Int
  }

-- | Encoder options controlling zlib compression, filtering, interlacing,
-- | and optional IDAT chunk splitting.
type EncodeOptions =
  { compressionLevel :: Int
  , filterStrategy :: FilterStrategy
  , interlace :: InterlaceMethod
  , idatChunkSize :: Int
  }

defaultEncodeOptions :: EncodeOptions
defaultEncodeOptions =
  { compressionLevel: 6
  , filterStrategy: FilterAuto
  , interlace: NoInterlace
  , idatChunkSize: 0
  }

-- | Structured PNG encoder/decoder errors.
data PngError
  = InvalidSignature
  | UnexpectedEOF String
  | InvalidChunkLength Int
  | InvalidChunkType String
  | ChunkCrcMismatch { chunkType :: String, expected :: Int, actual :: Int }
  | MissingIHDR
  | DuplicateChunk String
  | InvalidChunkOrder String
  | InvalidIHDR String
  | InvalidPLTE String
  | InvalidTRNS String
  | UnknownCriticalChunk String
  | MissingIDAT
  | MissingIEND
  | TrailingData Int
  | ZlibError DeflateError
  | InvalidFilterType Int
  | InvalidDecompressedLength { expected :: Int, actual :: Int }
  | InvalidPaletteIndex Int Int
  | InvalidEncodeInput String
  | ImageTooLarge Int Int

derive instance eqPngError :: Eq PngError

instance showPngError :: Show PngError where
  show = case _ of
    InvalidSignature ->
      "InvalidSignature"
    UnexpectedEOF ctx ->
      "UnexpectedEOF(" <> ctx <> ")"
    InvalidChunkLength n ->
      "InvalidChunkLength(" <> show n <> ")"
    InvalidChunkType s ->
      "InvalidChunkType(" <> s <> ")"
    ChunkCrcMismatch r ->
      "ChunkCrcMismatch(chunk=" <> r.chunkType <> ", expected=" <> show r.expected <> ", actual=" <> show r.actual <> ")"
    MissingIHDR ->
      "MissingIHDR"
    DuplicateChunk s ->
      "DuplicateChunk(" <> s <> ")"
    InvalidChunkOrder msg ->
      "InvalidChunkOrder(" <> msg <> ")"
    InvalidIHDR msg ->
      "InvalidIHDR(" <> msg <> ")"
    InvalidPLTE msg ->
      "InvalidPLTE(" <> msg <> ")"
    InvalidTRNS msg ->
      "InvalidTRNS(" <> msg <> ")"
    UnknownCriticalChunk s ->
      "UnknownCriticalChunk(" <> s <> ")"
    MissingIDAT ->
      "MissingIDAT"
    MissingIEND ->
      "MissingIEND"
    TrailingData n ->
      "TrailingData(" <> show n <> " bytes)"
    ZlibError err ->
      "ZlibError(" <> show err <> ")"
    InvalidFilterType ft ->
      "InvalidFilterType(" <> show ft <> ")"
    InvalidDecompressedLength r ->
      "InvalidDecompressedLength(expected=" <> show r.expected <> ", actual=" <> show r.actual <> ")"
    InvalidPaletteIndex idx limit ->
      "InvalidPaletteIndex(index=" <> show idx <> ", paletteSize=" <> show limit <> ")"
    InvalidEncodeInput msg ->
      "InvalidEncodeInput(" <> msg <> ")"
    ImageTooLarge w h ->
      "ImageTooLarge(" <> show w <> "x" <> show h <> ")"

-- | Conservative upper limits preventing signed 32-bit Int overflow and DoS allocations.
maxPngDimension :: Int
maxPngDimension = 16777216 -- 16M pixels per axis

maxPngBytes :: Int
maxPngBytes = 134217728 -- 128 MiB decompressed buffer limit (maxPngBytes * 8 + 7 < 2^31)

-- | Overflow-safe non-negative multiplication capped by `limit`.
safeMulInt :: Int -> Int -> Int -> Maybe Int
safeMulInt a b limit =
  if a < 0 || b < 0 then Nothing
  else if a == 0 || b == 0 then Just 0
  else if a > limit / b then Nothing
  else Just (a * b)

-- | Overflow-safe computation of bytes per scanline for `width` pixels.
computeScanlineBytes :: Int -> ColorType -> Int -> Either PngError Int
computeScanlineBytes width ct bd =
  if width <= 0 || width > maxPngDimension then
    Left (ImageTooLarge width 0)
  else
    let
      bpp = bitsPerPixel ct bd
    in
      case safeMulInt width bpp (maxPngBytes * 8) of
        Nothing -> Left (ImageTooLarge width 1)
        Just totalBits -> Right ((totalBits + 7) / 8)

-- | Overflow-safe computation of raw (unfiltered) image byte length.
computeRawImageBytes :: PngHeader -> Either PngError Int
computeRawImageBytes hdr =
  if hdr.width <= 0 || hdr.height <= 0 || hdr.width > maxPngDimension || hdr.height > maxPngDimension then
    Left (ImageTooLarge hdr.width hdr.height)
  else
    case computeScanlineBytes hdr.width hdr.colorType hdr.bitDepth of
      Left _ -> Left (ImageTooLarge hdr.width hdr.height)
      Right rowBytes ->
        case safeMulInt hdr.height rowBytes maxPngBytes of
          Nothing -> Left (ImageTooLarge hdr.width hdr.height)
          Just total -> Right total

-- | Adam7 pass width helper for pass index 0..6.
adam7PassWidth :: Int -> Int -> Int
adam7PassWidth width pass =
  let
    xStart = case pass of
      1 -> 4
      3 -> 2
      5 -> 1
      _ -> 0
    xStep = case pass of
      0 -> 8
      1 -> 8
      2 -> 4
      3 -> 4
      4 -> 2
      5 -> 2
      _ -> 1
  in
    if width <= xStart then 0
    else (width - xStart + xStep - 1) / xStep

-- | Adam7 pass height helper for pass index 0..6.
adam7PassHeight :: Int -> Int -> Int
adam7PassHeight height pass =
  let
    yStart = case pass of
      2 -> 4
      4 -> 2
      6 -> 1
      _ -> 0
    yStep = case pass of
      0 -> 8
      1 -> 8
      2 -> 8
      3 -> 4
      4 -> 4
      5 -> 2
      _ -> 2
  in
    if height <= yStart then 0
    else (height - yStart + yStep - 1) / yStep

-- | Overflow-safe computation of expected decompressed (filtered) IDAT byte length.
computeFilteredBytes :: PngHeader -> Either PngError Int
computeFilteredBytes hdr =
  if hdr.width <= 0 || hdr.height <= 0 || hdr.width > maxPngDimension || hdr.height > maxPngDimension then
    Left (ImageTooLarge hdr.width hdr.height)
  else case hdr.interlace of
    NoInterlace ->
      case computeScanlineBytes hdr.width hdr.colorType hdr.bitDepth of
        Left _ -> Left (ImageTooLarge hdr.width hdr.height)
        Right rowBytes ->
          case safeMulInt hdr.height (rowBytes + 1) maxPngBytes of
            Nothing -> Left (ImageTooLarge hdr.width hdr.height)
            Just total -> Right total
    Adam7 ->
      goPass 0 0
  where
  goPass pass acc =
    if pass >= 7 then
      Right acc
    else
      let
        pw = adam7PassWidth hdr.width pass
        ph = adam7PassHeight hdr.height pass
      in
        if pw == 0 || ph == 0 then
          goPass (pass + 1) acc
        else
          case computeScanlineBytes pw hdr.colorType hdr.bitDepth of
            Left _ -> Left (ImageTooLarge hdr.width hdr.height)
            Right rowBytes ->
              case safeMulInt ph (rowBytes + 1) (maxPngBytes - acc) of
                Nothing -> Left (ImageTooLarge hdr.width hdr.height)
                Just passBytes -> goPass (pass + 1) (acc + passBytes)
