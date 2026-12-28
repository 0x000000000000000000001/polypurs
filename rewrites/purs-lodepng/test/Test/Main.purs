module Test.Main where

import Prelude

import Codec.Deflate.Checksum (crc32, crc32Update)
import Codec.Deflate.Inflate (inflateRawBounded)
import Codec.Deflate.Deflate (deflateRawWith)
import Codec.Deflate.Tables (unsafeIdx)
import Codec.Deflate.Types (BlockMode(..), DeflateError(OutputLimitExceeded))
import Codec.Deflate.Zlib (compressZlib, decompressZlib, decompressZlibBounded)
import Codec.PNG
  ( ColorType(..)
  , EncodeOptions
  , FilterStrategy(..)
  , FilterType(..)
  , InterlaceMethod(..)
  , PngError(..)
  , PngImage
  , Transparency(..)
  , adam7PassHeight
  , adam7PassWidth
  , decodePng
  , decodeRGBA16
  , decodeRGBA8
  , defaultEncodeOptions
  , encodeGray8
  , encodePng
  , encodePngWith
  , encodeRGB8
  , encodeRGBA8
  , filterBpp
  , inspectChunks
  , packSubByteRows
  , paethPredictor
  , scanlineBytes
  , toRGBA16
  , toRGBA8
  )
import Codec.PNG.Chunks (pngSignature, pushU32BE, writeChunk)
import Codec.PNG.Filter (chooseAdaptiveFilter, scoreRowFilter)
import Codec.PNG.Pixel (validatePaletteIndices)
import Codec.PNG.Types (maxPngDimension)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.^.), shl, zshr)
import Partial.Unsafe (unsafePartial)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Node.Process as Process

type TestState =
  { passRef :: Ref Int
  , failRef :: Ref Int
  , digestRef :: Ref Int
  }

hex32 :: Int -> String
hex32 v =
  let
    digit d =
      if d == 0 then "0"
      else if d == 1 then "1"
      else if d == 2 then "2"
      else if d == 3 then "3"
      else if d == 4 then "4"
      else if d == 5 then "5"
      else if d == 6 then "6"
      else if d == 7 then "7"
      else if d == 8 then "8"
      else if d == 9 then "9"
      else if d == 10 then "a"
      else if d == 11 then "b"
      else if d == 12 then "c"
      else if d == 13 then "d"
      else if d == 14 then "e"
      else "f"
  in
    digit ((v `zshr` 28) .&. 15)
      <> digit ((v `zshr` 24) .&. 15)
      <> digit ((v `zshr` 20) .&. 15)
      <> digit ((v `zshr` 16) .&. 15)
      <> digit ((v `zshr` 12) .&. 15)
      <> digit ((v `zshr` 8) .&. 15)
      <> digit ((v `zshr` 4) .&. 15)
      <> digit (v .&. 15)

mixDigest :: TestState -> Array Int -> Effect Unit
mixDigest st bytes = do
  d <- Ref.read st.digestRef
  Ref.write (crc32Update d bytes) st.digestRef

mixInt :: TestState -> Int -> Effect Unit
mixInt st v =
  mixDigest st
    [ (v `zshr` 24) .&. 255
    , (v `zshr` 16) .&. 255
    , (v `zshr` 8) .&. 255
    , v .&. 255
    ]

assertTrue :: TestState -> String -> Boolean -> Effect Unit
assertTrue st name ok =
  if ok then do
    Ref.modify_ (_ + 1) st.passRef
    mixInt st 1
  else do
    Ref.modify_ (_ + 1) st.failRef
    log ("FAIL: " <> name)

assertEq :: forall a. Eq a => Show a => TestState -> String -> a -> a -> Effect Unit
assertEq st name expected actual =
  if expected == actual then do
    Ref.modify_ (_ + 1) st.passRef
    mixInt st 2
  else do
    Ref.modify_ (_ + 1) st.failRef
    log ("FAIL: " <> name <> " (expected=" <> show expected <> ", actual=" <> show actual <> ")")

assertBytesEq :: TestState -> String -> Array Int -> Array Int -> Effect Unit
assertBytesEq st name expected actual =
  if expected == actual then do
    Ref.modify_ (_ + 1) st.passRef
    mixInt st (Array.length actual)
    mixInt st (crc32 actual)
  else do
    Ref.modify_ (_ + 1) st.failRef
    log
      ( "FAIL: " <> name
          <> " (expected len=" <> show (Array.length expected)
          <> " crc=" <> hex32 (crc32 expected)
          <> ", actual len=" <> show (Array.length actual)
          <> " crc=" <> hex32 (crc32 actual) <> ")"
      )

assertReject :: forall a. TestState -> String -> (PngError -> Boolean) -> Either PngError a -> Effect Unit
assertReject st name pred res = case res of
  Left err ->
    if pred err then do
      Ref.modify_ (_ + 1) st.passRef
      mixInt st 3
    else do
      Ref.modify_ (_ + 1) st.failRef
      log ("FAIL: " <> name <> " (unexpected error variant: " <> show err <> ")")
  Right _ -> do
    Ref.modify_ (_ + 1) st.failRef
    log ("FAIL: " <> name <> " (expected Left error, got Right)")

-- | Deterministic synthetic RGBA8 gradient image.
makeGradientRGBA8 :: Int -> Int -> Array Int
makeGradientRGBA8 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      let r = (x * 7 + y * 3) .&. 255
      let g = (x * 2 + y * 11 + 17) .&. 255
      let b = ((x * x + y * 5) `zshr` 1) .&. 255
      let a = if ((x + y) `mod` 7) == 0 then 128 else 255
      void (STArray.push r out)
      void (STArray.push g out)
      void (STArray.push b out)
      void (STArray.push a out)
  pure out

-- | Deterministic synthetic RGB16 gradient image (big-endian 16-bit channels).
makeGradientRGB16 :: Int -> Int -> Array Int
makeGradientRGB16 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      let r16 = ((x * 2573 + y * 1021) .&. 65535)
      let g16 = ((x * 509 + y * 4093 + 1234) .&. 65535)
      let b16 = ((x * 331 + y * 773 + 50000) .&. 65535)
      void (STArray.push ((r16 `zshr` 8) .&. 255) out)
      void (STArray.push (r16 .&. 255) out)
      void (STArray.push ((g16 `zshr` 8) .&. 255) out)
      void (STArray.push (g16 .&. 255) out)
      void (STArray.push ((b16 `zshr` 8) .&. 255) out)
      void (STArray.push (b16 .&. 255) out)
  pure out

-- | Deterministic synthetic RGBA16 gradient image.
makeGradientRGBA16 :: Int -> Int -> Array Int
makeGradientRGBA16 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      let r16 = (x * 2011 + y * 997) .&. 65535
      let g16 = (x * 701 + y * 3109) .&. 65535
      let b16 = (x * 1301 + y * 521 + 9999) .&. 65535
      let a16 = (x * 419 + y * 1613 + 32768) .&. 65535
      void (STArray.push ((r16 `zshr` 8) .&. 255) out)
      void (STArray.push (r16 .&. 255) out)
      void (STArray.push ((g16 `zshr` 8) .&. 255) out)
      void (STArray.push (g16 .&. 255) out)
      void (STArray.push ((b16 `zshr` 8) .&. 255) out)
      void (STArray.push (b16 .&. 255) out)
      void (STArray.push ((a16 `zshr` 8) .&. 255) out)
      void (STArray.push (a16 .&. 255) out)
  pure out

-- | Deterministic synthetic Grayscale8 image.
makeGray8 :: Int -> Int -> Array Int
makeGray8 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x ->
      void (STArray.push ((x * 9 + y * 13 + 5) .&. 255) out)
  pure out

-- | Deterministic synthetic Grayscale16 image.
makeGray16 :: Int -> Int -> Array Int
makeGray16 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      let v = (x * 3137 + y * 1777 + 19) .&. 65535
      void (STArray.push ((v `zshr` 8) .&. 255) out)
      void (STArray.push (v .&. 255) out)
  pure out

-- | Deterministic synthetic GrayscaleAlpha8 image.
makeGrayAlpha8 :: Int -> Int -> Array Int
makeGrayAlpha8 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      void (STArray.push ((x * 11 + y * 7) .&. 255) out)
      void (STArray.push ((x * 5 + y * 19 + 40) .&. 255) out)
  pure out

-- | Deterministic synthetic GrayscaleAlpha16 image.
makeGrayAlpha16 :: Int -> Int -> Array Int
makeGrayAlpha16 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      let g = (x * 1999 + y * 823) .&. 65535
      let a = (x * 613 + y * 2411 + 1000) .&. 65535
      void (STArray.push ((g `zshr` 8) .&. 255) out)
      void (STArray.push (g .&. 255) out)
      void (STArray.push ((a `zshr` 8) .&. 255) out)
      void (STArray.push (a .&. 255) out)
  pure out

-- | Deterministic synthetic RGB8 image.
makeRGB8 :: Int -> Int -> Array Int
makeRGB8 w h = STArray.run do
  out <- STArray.new
  ST.for 0 h \y ->
    ST.for 0 w \x -> do
      void (STArray.push ((x * 13 + y * 5) .&. 255) out)
      void (STArray.push ((x * 3 + y * 17 + 31) .&. 255) out)
      void (STArray.push ((x * 7 + y * 11 + 97) .&. 255) out)
  pure out

-- | Deterministic sub-byte samples (`0 .. maxVal`) of length `w * h`.
makeSubByteSamples :: Int -> Int -> Int -> Array Int
makeSubByteSamples w h maxVal = STArray.run do
  out <- STArray.new
  let modulo = maxVal + 1
  ST.for 0 h \y ->
    ST.for 0 w \x ->
      void (STArray.push ((x * 3 + y * 5 + (x * y)) `mod` modulo) out)
  pure out

-- | Deterministic RGB palette of `numEntries` colors (`3 * numEntries` bytes).
makePalette :: Int -> Array Int
makePalette numEntries = STArray.run do
  out <- STArray.new
  ST.for 0 numEntries \i -> do
    void (STArray.push ((i * 53 + 17) .&. 255) out)
    void (STArray.push ((i * 97 + 41) .&. 255) out)
    void (STArray.push ((i * 193 + 83) .&. 255) out)
  pure out

at :: forall a. Array a -> Int -> a
at arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Unwrap valid test-fixture sub-byte packing (negative tests exercise `packSubByteRows` directly).
mustPack :: Int -> Int -> Int -> Array Int -> Array Int
mustPack w h bd samples = case packSubByteRows w h bd samples of
  Right arr -> arr
  Left _ -> []

-- | Deterministic mixed-entropy RGBA8 image (> 65,535 bytes at 160x130) combining
-- | pseudo-random noise and > 32 KiB distant repeats to exercise multi-block DEFLATE
-- | and 32 KiB LZ77 window wraparound.
makeMultiBlockRGBA8 :: Int -> Int -> Array Int
makeMultiBlockRGBA8 w h = STArray.run do
  out <- STArray.new
  let totalPixels = w * h
  ST.for 0 totalPixels \p -> do
    -- Second half repeats chunks from > 40 KiB earlier interleaved with fresh noise
    let
      seed =
        if p >= 11000 && p < 12000 then
          p - 11000
        else
          p
    let x0 = (seed * 1103515245 + 12345)
    let r = (x0 `zshr` 16) .&. 255
    let x1 = (x0 * 1103515245 + 12345)
    let g = (x1 `zshr` 16) .&. 255
    let x2 = (x1 * 1103515245 + 12345)
    let b = (x2 `zshr` 16) .&. 255
    let a = if (p .&. 15) == 0 then 200 else 255
    void (STArray.push r out)
    void (STArray.push g out)
    void (STArray.push b out)
    void (STArray.push a out)
  pure out

-- | Assemble raw PNG from a list of `(b0, b1, b2, b3, payload)` chunks with valid CRCs.
buildRawPng :: Array { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int } -> Array Int
buildRawPng chunks = STArray.run do
  out <- STArray.new
  ST.for 0 8 \i -> void (STArray.push (unsafeIdx pngSignature i) out)
  ST.for 0 (Array.length chunks) \ci -> do
    let ch = at chunks ci
    writeChunk ch.b0 ch.b1 ch.b2 ch.b3 ch.payload 0 (Array.length ch.payload) out
  pure out

makeIhdrPayload :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Array Int
makeIhdrPayload w h bd ct comp filt inter = STArray.run do
  p <- STArray.new
  pushU32BE w p
  pushU32BE h p
  void (STArray.push bd p)
  void (STArray.push ct p)
  void (STArray.push comp p)
  void (STArray.push filt p)
  void (STArray.push inter p)
  pure p

ihdrChunk :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int }
ihdrChunk w h bd ct comp filt inter =
  { b0: 73, b1: 72, b2: 68, b3: 82, payload: makeIhdrPayload w h bd ct comp filt inter }

plteChunk :: Array Int -> { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int }
plteChunk p = { b0: 80, b1: 76, b2: 84, b3: 69, payload: p }

trnsChunk :: Array Int -> { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int }
trnsChunk p = { b0: 116, b1: 82, b2: 78, b3: 83, payload: p }

idatChunk :: Array Int -> { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int }
idatChunk p = { b0: 73, b1: 68, b2: 65, b3: 84, payload: p }

iendChunk :: Array Int -> { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int }
iendChunk p = { b0: 73, b1: 69, b2: 78, b3: 68, payload: p }

textChunk :: Array Int -> { b0 :: Int, b1 :: Int, b2 :: Int, b3 :: Int, payload :: Array Int }
textChunk p = { b0: 116, b1: 69, b2: 88, b3: 116, payload: p }

-- | Flip a single bit at `byteIndex` in an array (returns new array).
flipByteAt :: Int -> Array Int -> Array Int
flipByteAt idx arr = STArray.run do
  out <- STArray.new
  ST.for 0 (Array.length arr) \i -> do
    let b = unsafeIdx arr i
    void (STArray.push (if i == idx then b .^. 1 else b) out)
  pure out

-- | Round-trip a `PngImage` with explicit options and verify exact native + RGBA8 + RGBA16 parity.
testFullRoundTrip :: TestState -> String -> EncodeOptions -> PngImage -> Effect Unit
testFullRoundTrip st label opts img =
  case encodePngWith opts img of
    Left err -> do
      Ref.modify_ (_ + 1) st.failRef
      log ("FAIL: " <> label <> " encode failed: " <> show err)
    Right pngBytes -> do
      mixInt st (Array.length pngBytes)
      mixInt st (crc32 pngBytes)
      case decodePng pngBytes of
        Left err -> do
          Ref.modify_ (_ + 1) st.failRef
          log ("FAIL: " <> label <> " decode failed: " <> show err)
        Right dec -> do
          let expectedHeaderOk = dec.width == img.width && dec.height == img.height && dec.bitDepth == img.bitDepth && dec.colorType == img.colorType && dec.interlace == opts.interlace && dec.palette == img.palette && dec.transparency == img.transparency
          if not expectedHeaderOk then do
            Ref.modify_ (_ + 1) st.failRef
            log ("FAIL: " <> label <> " header/palette/tRNS mismatch")
          else if dec.data /= img.data then do
            Ref.modify_ (_ + 1) st.failRef
            log ("FAIL: " <> label <> " raw pixel data mismatch")
          else
            case toRGBA8 img, toRGBA8 dec, toRGBA16 img, toRGBA16 dec of
              Right r8a, Right r8b, Right r16a, Right r16b ->
                if r8a.pixels == r8b.pixels && r16a.pixels == r16b.pixels then do
                  Ref.modify_ (_ + 1) st.passRef
                  mixInt st (crc32 r8b.pixels)
                  mixInt st (crc32 r16b.pixels)
                else do
                  Ref.modify_ (_ + 1) st.failRef
                  log ("FAIL: " <> label <> " RGBA8/RGBA16 conversion mismatch")
              _, _, _, _ -> do
                Ref.modify_ (_ + 1) st.failRef
                log ("FAIL: " <> label <> " RGBA conversion failed")

-- | Extract concatenated IDAT payload from a valid PNG for filter-byte assertions.
extractFilteredRows :: Array Int -> Either PngError (Array Int)
extractFilteredRows pngBytes = do
  _ <- inspectChunks pngBytes
  let
    n = Array.length pngBytes
    collect off acc =
      if off + 12 > n then acc
      else
        let
          b0 = unsafeIdx pngBytes off
          b1 = unsafeIdx pngBytes (off + 1)
          b2 = unsafeIdx pngBytes (off + 2)
          b3 = unsafeIdx pngBytes (off + 3)
          len = (b0 `shl` 24) + (b1 `shl` 16) + (b2 `shl` 8) + b3
          t0 = unsafeIdx pngBytes (off + 4)
          t1 = unsafeIdx pngBytes (off + 5)
          t2 = unsafeIdx pngBytes (off + 6)
          t3 = unsafeIdx pngBytes (off + 7)
          nextOff = off + 12 + len
        in
          if t0 == 73 && t1 == 68 && t2 == 65 && t3 == 84 then
            collect nextOff (acc <> Array.slice (off + 8) (off + 8 + len) pngBytes)
          else
            collect nextOff acc
  case decompressZlib (collect 8 []) of
    Left zErr -> Left (ZlibError zErr)
    Right arr -> Right arr

isUnexpectedEOF :: PngError -> Boolean
isUnexpectedEOF = case _ of
  UnexpectedEOF _ -> true
  _ -> false

isInvalidChunkLength :: PngError -> Boolean
isInvalidChunkLength = case _ of
  InvalidChunkLength _ -> true
  _ -> false

isInvalidChunkType :: PngError -> Boolean
isInvalidChunkType = case _ of
  InvalidChunkType _ -> true
  _ -> false

isCrcMismatchFor :: String -> PngError -> Boolean
isCrcMismatchFor ct = case _ of
  ChunkCrcMismatch r -> r.chunkType == ct
  _ -> false

isInvalidIHDR :: PngError -> Boolean
isInvalidIHDR = case _ of
  InvalidIHDR _ -> true
  _ -> false

isImageTooLarge :: PngError -> Boolean
isImageTooLarge = case _ of
  ImageTooLarge _ _ -> true
  _ -> false

isInvalidPLTE :: PngError -> Boolean
isInvalidPLTE = case _ of
  InvalidPLTE _ -> true
  _ -> false

isInvalidChunkOrder :: PngError -> Boolean
isInvalidChunkOrder = case _ of
  InvalidChunkOrder _ -> true
  _ -> false

isInvalidTRNS :: PngError -> Boolean
isInvalidTRNS = case _ of
  InvalidTRNS _ -> true
  _ -> false

isZlibError :: PngError -> Boolean
isZlibError = case _ of
  ZlibError _ -> true
  _ -> false

isInvalidDecompressedLen :: Int -> Int -> PngError -> Boolean
isInvalidDecompressedLen expLen actLen = case _ of
  InvalidDecompressedLength r -> r.expected == expLen && r.actual == actLen
  _ -> false

isInvalidEncodeInput :: PngError -> Boolean
isInvalidEncodeInput = case _ of
  InvalidEncodeInput _ -> true
  _ -> false

main :: Effect Unit
main = do
  passRef <- Ref.new 0
  failRef <- Ref.new 0
  digestRef <- Ref.new 0
  let st = { passRef, failRef, digestRef }

  -- =========================================================================
  -- 1. Paeth predictor & geometry helpers
  -- =========================================================================
  assertEq st "paeth (0,0,0)" 0 (paethPredictor 0 0 0)
  assertEq st "paeth (10,0,0)" 10 (paethPredictor 10 0 0)
  assertEq st "paeth (0,20,0)" 20 (paethPredictor 0 20 0)
  assertEq st "paeth (10,20,10)" 20 (paethPredictor 10 20 10)
  assertEq st "paeth (10,20,20)" 10 (paethPredictor 10 20 20)
  assertEq st "paeth tie pa==pc prefers a" 40 (paethPredictor 40 10 20)
  assertEq st "paeth tie pb==pc prefers b" 40 (paethPredictor 10 40 20)
  assertEq st "paeth midpoint selects c" 75 (paethPredictor 50 100 75)
  assertEq st "paeth extreme (255,255,0)" 255 (paethPredictor 255 255 0)
  assertEq st "paeth extreme (0,0,255)" 0 (paethPredictor 0 0 255)
  assertEq st "paeth negative p (10,10,250)" 10 (paethPredictor 10 10 250)
  assertEq st "filterBpp Gray1" 1 (filterBpp Grayscale 1)
  assertEq st "filterBpp RGB16" 6 (filterBpp RGB 16)
  assertEq st "filterBpp RGBA16" 8 (filterBpp RGBA 16)
  assertEq st "scanlineBytes 13px Gray1" 2 (scanlineBytes 13 Grayscale 1)
  assertEq st "scanlineBytes 13px Gray2" 4 (scanlineBytes 13 Grayscale 2)
  assertEq st "scanlineBytes 13px Gray4" 7 (scanlineBytes 13 Grayscale 4)
  assertEq st "adam7 1x1 pass0..6" [ 1, 0, 0, 0, 0, 0, 0 ]
    (map (\p -> adam7PassWidth 1 p * adam7PassHeight 1 p) [ 0, 1, 2, 3, 4, 5, 6 ])
  assertEq st "adam7 8x8 pixel counts" [ 1, 1, 2, 4, 8, 16, 32 ]
    (map (\p -> adam7PassWidth 8 p * adam7PassHeight 8 p) [ 0, 1, 2, 3, 4, 5, 6 ])

  -- =========================================================================
  -- 2. All 5 scanline filters (None, Sub, Up, Average, Paeth) + Adaptive
  -- =========================================================================
  let gradW = 37
  let gradH = 29
  let gradRGBA = makeGradientRGBA8 gradW gradH
  let
    gradImg :: PngImage
    gradImg =
      { width: gradW
      , height: gradH
      , bitDepth: 8
      , colorType: RGBA
      , interlace: NoInterlace
      , palette: []
      , transparency: NoTransparency
      , data: gradRGBA
      }
  let
    allStrategies =
      [ { name: "None", strat: FilterFixed FilterNone, expectedByte: 0 }
      , { name: "Sub", strat: FilterFixed FilterSub, expectedByte: 1 }
      , { name: "Up", strat: FilterFixed FilterUp, expectedByte: 2 }
      , { name: "Average", strat: FilterFixed FilterAverage, expectedByte: 3 }
      , { name: "Paeth", strat: FilterFixed FilterPaeth, expectedByte: 4 }
      ]
  let
    checkFixedFilter idx =
      if idx >= Array.length allStrategies then pure unit
      else do
        let item = at allStrategies idx
        let opts = defaultEncodeOptions { filterStrategy = item.strat }
        testFullRoundTrip st ("RGBA8 filter " <> item.name) opts gradImg
        -- Verify every scanline uses the exact requested filter byte
        case encodePngWith opts gradImg >>= extractFilteredRows of
          Left err -> do
            Ref.modify_ (_ + 1) st.failRef
            log ("FAIL: filter byte inspect " <> item.name <> ": " <> show err)
          Right filtRows -> do
            let rowStride = gradW * 4 + 1
            let allMatch = Array.all (\y -> unsafeIdx filtRows (y * rowStride) == item.expectedByte) (Array.range 0 (gradH - 1))
            assertTrue st ("filter byte verified=" <> item.name) allMatch
        -- Also test Adam7 with each fixed filter
        testFullRoundTrip st ("RGBA8 Adam7 filter " <> item.name) (opts { interlace = Adam7 }) gradImg
        checkFixedFilter (idx + 1)
  checkFixedFilter 0

  -- Adaptive min-sum & FilterAuto on smooth gradient, verify smaller than FilterNone
  let optsNone = defaultEncodeOptions { filterStrategy = FilterFixed FilterNone }
  let optsAdapt = defaultEncodeOptions { filterStrategy = FilterAdaptiveMinSum }
  let optsAuto = defaultEncodeOptions { filterStrategy = FilterAuto }
  testFullRoundTrip st "RGBA8 FilterAdaptiveMinSum" optsAdapt gradImg
  testFullRoundTrip st "RGBA8 FilterAuto" optsAuto gradImg
  testFullRoundTrip st "RGBA8 Adam7 FilterAdaptiveMinSum" (optsAdapt { interlace = Adam7 }) gradImg
  case encodePngWith optsNone gradImg, encodePngWith optsAdapt gradImg of
    Right pngNone, Right pngAdapt ->
      assertTrue st ("adaptive beats None on smooth RGBA gradient (" <> show (Array.length pngAdapt) <> " < " <> show (Array.length pngNone) <> ")")
        (Array.length pngAdapt < Array.length pngNone)
    _, _ ->
      assertTrue st "adaptive vs None encode failed" false

  -- All 5 filters on bpp=1 (Gray8), bpp=2 (GrayAlpha8), bpp=3 (RGB8), bpp=6 (RGB16), bpp=8 (RGBA16)
  let
    bppImages =
      [ { name: "Gray8(bpp=1)", img: { width: 19, height: 13, bitDepth: 8, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGray8 19 13 } }
      , { name: "GA8(bpp=2)", img: { width: 19, height: 13, bitDepth: 8, colorType: GrayscaleAlpha, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGrayAlpha8 19 13 } }
      , { name: "RGB8(bpp=3)", img: { width: 19, height: 13, bitDepth: 8, colorType: RGB, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeRGB8 19 13 } }
      , { name: "RGB16(bpp=6)", img: { width: 19, height: 13, bitDepth: 16, colorType: RGB, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGB16 19 13 } }
      , { name: "RGBA16(bpp=8)", img: { width: 19, height: 13, bitDepth: 16, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGBA16 19 13 } }
      ]
    runBppTests i =
      if i >= Array.length bppImages then pure unit
      else do
        let bItem = at bppImages i
        testFullRoundTrip st (bItem.name <> " Paeth") (defaultEncodeOptions { filterStrategy = FilterFixed FilterPaeth }) bItem.img
        testFullRoundTrip st (bItem.name <> " Average") (defaultEncodeOptions { filterStrategy = FilterFixed FilterAverage }) bItem.img
        testFullRoundTrip st (bItem.name <> " Adaptive") optsAdapt bItem.img
        runBppTests (i + 1)
  runBppTests 0

  -- =========================================================================
  -- 3. All 15 valid (colorType, bitDepth) combinations x {NoInterlace, Adam7}
  -- =========================================================================
  let mW = 19
  let mH = 13
  let
    matrixCases :: Array { name :: String, img :: PngImage }
    matrixCases =
      [ { name: "Gray-1", img: { width: mW, height: mH, bitDepth: 1, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: mustPack mW mH 1 (makeSubByteSamples mW mH 1) } }
      , { name: "Gray-2", img: { width: mW, height: mH, bitDepth: 2, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: mustPack mW mH 2 (makeSubByteSamples mW mH 3) } }
      , { name: "Gray-4", img: { width: mW, height: mH, bitDepth: 4, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: mustPack mW mH 4 (makeSubByteSamples mW mH 15) } }
      , { name: "Gray-8", img: { width: mW, height: mH, bitDepth: 8, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGray8 mW mH } }
      , { name: "Gray-16", img: { width: mW, height: mH, bitDepth: 16, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGray16 mW mH } }
      , { name: "RGB-8", img: { width: mW, height: mH, bitDepth: 8, colorType: RGB, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeRGB8 mW mH } }
      , { name: "RGB-16", img: { width: mW, height: mH, bitDepth: 16, colorType: RGB, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGB16 mW mH } }
      , { name: "Indexed-1", img: { width: mW, height: mH, bitDepth: 1, colorType: Indexed, interlace: NoInterlace, palette: makePalette 2, transparency: NoTransparency, data: mustPack mW mH 1 (makeSubByteSamples mW mH 1) } }
      , { name: "Indexed-2", img: { width: mW, height: mH, bitDepth: 2, colorType: Indexed, interlace: NoInterlace, palette: makePalette 4, transparency: NoTransparency, data: mustPack mW mH 2 (makeSubByteSamples mW mH 3) } }
      , { name: "Indexed-4", img: { width: mW, height: mH, bitDepth: 4, colorType: Indexed, interlace: NoInterlace, palette: makePalette 13, transparency: NoTransparency, data: mustPack mW mH 4 (makeSubByteSamples mW mH 12) } }
      , { name: "Indexed-8", img: { width: mW, height: mH, bitDepth: 8, colorType: Indexed, interlace: NoInterlace, palette: makePalette 200, transparency: NoTransparency, data: makeSubByteSamples mW mH 199 } }
      , { name: "GrayAlpha-8", img: { width: mW, height: mH, bitDepth: 8, colorType: GrayscaleAlpha, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGrayAlpha8 mW mH } }
      , { name: "GrayAlpha-16", img: { width: mW, height: mH, bitDepth: 16, colorType: GrayscaleAlpha, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGrayAlpha16 mW mH } }
      , { name: "RGBA-8", img: { width: mW, height: mH, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGBA8 mW mH } }
      , { name: "RGBA-16", img: { width: mW, height: mH, bitDepth: 16, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGBA16 mW mH } }
      ]
    runMatrix i =
      if i >= Array.length matrixCases then pure unit
      else do
        let c = at matrixCases i
        testFullRoundTrip st (c.name <> " NoInterlace") defaultEncodeOptions c.img
        testFullRoundTrip st (c.name <> " Adam7") (defaultEncodeOptions { interlace = Adam7 }) c.img
        runMatrix (i + 1)
  runMatrix 0

  -- Verify exact pixel values for Grayscale 1/2/4-bit scaling & 16-bit RGBA expansion
  let
    gray2Img :: PngImage
    gray2Img =
      { width: 4
      , height: 1
      , bitDepth: 2
      , colorType: Grayscale
      , interlace: NoInterlace
      , palette: []
      , transparency: NoTransparency
      , data: mustPack 4 1 2 [ 0, 1, 2, 3 ]
      }
  case encodePng gray2Img >>= decodeRGBA8 of
    Right r ->
      assertBytesEq st "Gray-2 exact RGBA8 bit-replication [0,85,170,255]"
        [ 0, 0, 0, 255, 85, 85, 85, 255, 170, 170, 170, 255, 255, 255, 255, 255 ]
        r.pixels
    Left err -> assertTrue st ("Gray-2 decodeRGBA8 failed: " <> show err) false

  case encodePng gray2Img >>= decodeRGBA16 of
    Right r ->
      assertBytesEq st "Gray-2 exact RGBA16 bit-replication"
        [ 0, 0, 0, 0, 0, 0, 255, 255
        , 85, 85, 85, 85, 85, 85, 255, 255
        , 170, 170, 170, 170, 170, 170, 255, 255
        , 255, 255, 255, 255, 255, 255, 255, 255
        ]
        r.pixels
    Left err -> assertTrue st ("Gray-2 decodeRGBA16 failed: " <> show err) false

  -- =========================================================================
  -- 4. tRNS transparency tests (Gray 1/2/4/8/16, RGB 8/16, Indexed 1/2/4/8)
  -- =========================================================================
  -- Gray-4 tRNS matching unscaled raw sample 9 (NOT scaled 9*17=153!)
  let
    gray4Trns :: PngImage
    gray4Trns =
      { width: 3
      , height: 1
      , bitDepth: 4
      , colorType: Grayscale
      , interlace: NoInterlace
      , palette: []
      , transparency: TrnsGray 9
      , data: mustPack 3 1 4 [ 0, 9, 15 ]
      }
  case encodePng gray4Trns >>= decodeRGBA8 of
    Right r ->
      assertBytesEq st "Gray-4 tRNS unscaled sample 9 transparent"
        [ 0, 0, 0, 255, 153, 153, 153, 0, 255, 255, 255, 255 ]
        r.pixels
    Left err -> assertTrue st ("Gray-4 tRNS failed: " <> show err) false
  testFullRoundTrip st "Gray-4 tRNS Adam7" (defaultEncodeOptions { interlace = Adam7 }) gray4Trns

  -- Gray-16 tRNS matching exact 16-bit value (same high byte 0x45, different low byte stays opaque!)
  let
    gray16Trns :: PngImage
    gray16Trns =
      { width: 3
      , height: 1
      , bitDepth: 16
      , colorType: Grayscale
      , interlace: NoInterlace
      , palette: []
      , transparency: TrnsGray 17767 -- 0x4567
      , data: [ 69, 103, 69, 104, 0, 0 ]
      }
  case encodePng gray16Trns >>= decodeRGBA8 of
    Right r ->
      assertBytesEq st "Gray-16 tRNS exact 16-bit key vs near-miss low byte"
        [ 69, 69, 69, 0, 69, 69, 69, 255, 0, 0, 0, 255 ]
        r.pixels
    Left err -> assertTrue st ("Gray-16 tRNS failed: " <> show err) false
  testFullRoundTrip st "Gray-16 tRNS Adam7" (defaultEncodeOptions { interlace = Adam7 }) gray16Trns

  -- RGB-8 tRNS
  let
    rgb8Trns :: PngImage
    rgb8Trns =
      { width: 3
      , height: 1
      , bitDepth: 8
      , colorType: RGB
      , interlace: NoInterlace
      , palette: []
      , transparency: TrnsRGB { r: 10, g: 20, b: 30 }
      , data: [ 10, 20, 30, 10, 20, 31, 200, 150, 100 ]
      }
  case encodePng rgb8Trns >>= decodeRGBA8 of
    Right r ->
      assertBytesEq st "RGB-8 tRNS exact match"
        [ 10, 20, 30, 0, 10, 20, 31, 255, 200, 150, 100, 255 ]
        r.pixels
    Left err -> assertTrue st ("RGB-8 tRNS failed: " <> show err) false
  testFullRoundTrip st "RGB-8 tRNS Adam7" (defaultEncodeOptions { interlace = Adam7 }) rgb8Trns

  -- RGB-16 tRNS (near-miss low byte must stay opaque!)
  let
    rgb16Trns :: PngImage
    rgb16Trns =
      { width: 2
      , height: 1
      , bitDepth: 16
      , colorType: RGB
      , interlace: NoInterlace
      , palette: []
      , transparency: TrnsRGB { r: 4660, g: 22136, b: 39612 } -- 0x1234, 0x5678, 0x9ABC
      , data: [ 18, 52, 86, 120, 154, 188, 18, 52, 86, 120, 154, 189 ]
      }
  case encodePng rgb16Trns >>= decodeRGBA8 of
    Right r ->
      assertBytesEq st "RGB-16 tRNS exact 16-bit key vs near-miss"
        [ 18, 86, 154, 0, 18, 86, 154, 255 ]
        r.pixels
    Left err -> assertTrue st ("RGB-16 tRNS failed: " <> show err) false
  testFullRoundTrip st "RGB-16 tRNS Adam7" (defaultEncodeOptions { interlace = Adam7 }) rgb16Trns

  -- Indexed-4 partial tRNS (only 2 alpha entries for 4-color palette; indices 2 & 3 default to 255)
  let
    idx4Trns :: PngImage
    idx4Trns =
      { width: 4
      , height: 1
      , bitDepth: 4
      , colorType: Indexed
      , interlace: NoInterlace
      , palette: [ 255, 0, 0, 0, 255, 0, 0, 0, 255, 10, 20, 30 ]
      , transparency: TrnsIndexed [ 0, 128 ]
      , data: mustPack 4 1 4 [ 0, 1, 2, 3 ]
      }
  case encodePng idx4Trns >>= decodeRGBA8 of
    Right r ->
      assertBytesEq st "Indexed-4 partial tRNS defaults trailing entries to 255"
        [ 255, 0, 0, 0, 0, 255, 0, 128, 0, 0, 255, 255, 10, 20, 30, 255 ]
        r.pixels
    Left err -> assertTrue st ("Indexed-4 tRNS failed: " <> show err) false
  testFullRoundTrip st "Indexed-4 tRNS Adam7" (defaultEncodeOptions { interlace = Adam7 }) idx4Trns

  -- Indexed-8 full tRNS
  let
    idx8Trns :: PngImage
    idx8Trns =
      { width: 11
      , height: 9
      , bitDepth: 8
      , colorType: Indexed
      , interlace: NoInterlace
      , palette: makePalette 16
      , transparency: [ 0, 17, 34, 51, 68, 85, 102, 119, 136, 153 ] # TrnsIndexed
      , data: makeSubByteSamples 11 9 15
      }
  testFullRoundTrip st "Indexed-8 tRNS NoInterlace" defaultEncodeOptions idx8Trns
  testFullRoundTrip st "Indexed-8 tRNS Adam7" (defaultEncodeOptions { interlace = Adam7 }) idx8Trns

  -- =========================================================================
  -- 5. Tiny & odd dimensions torture matrix (NoInterlace & Adam7)
  -- =========================================================================
  let
    oddDims =
      [ { w: 1, h: 1 }
      , { w: 1, h: 2 }
      , { w: 2, h: 1 }
      , { w: 1, h: 5 }
      , { w: 5, h: 1 }
      , { w: 1, h: 9 }
      , { w: 9, h: 1 }
      , { w: 2, h: 3 }
      , { w: 3, h: 2 }
      , { w: 3, h: 3 }
      , { w: 5, h: 7 }
      , { w: 7, h: 5 }
      , { w: 7, h: 7 }
      , { w: 8, h: 8 }
      , { w: 9, h: 9 }
      , { w: 15, h: 1 }
      , { w: 1, h: 15 }
      , { w: 17, h: 13 }
      ]
    runOddDims i =
      if i >= Array.length oddDims then pure unit
      else do
        let d = at oddDims i
        let tag = show d.w <> "x" <> show d.h
        let rgbaImg = { width: d.w, height: d.h, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGBA8 d.w d.h }
        let g1Img = { width: d.w, height: d.h, bitDepth: 1, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: mustPack d.w d.h 1 (makeSubByteSamples d.w d.h 1) }
        let i2Img = { width: d.w, height: d.h, bitDepth: 2, colorType: Indexed, interlace: NoInterlace, palette: makePalette 4, transparency: NoTransparency, data: mustPack d.w d.h 2 (makeSubByteSamples d.w d.h 3) }
        testFullRoundTrip st ("odd RGBA8 " <> tag <> " Adam7") (defaultEncodeOptions { interlace = Adam7 }) rgbaImg
        testFullRoundTrip st ("odd Gray1 " <> tag <> " Adam7") (defaultEncodeOptions { interlace = Adam7 }) g1Img
        testFullRoundTrip st ("odd Idx2 " <> tag <> " Adam7") (defaultEncodeOptions { interlace = Adam7 }) i2Img
        runOddDims (i + 1)
  runOddDims 0

  -- Convenience encoder helpers
  case encodeRGBA8 5 4 (makeGradientRGBA8 5 4) >>= decodeRGBA8 of
    Right r -> assertBytesEq st "encodeRGBA8 convenience" (makeGradientRGBA8 5 4) r.pixels
    Left err -> assertTrue st ("encodeRGBA8 failed: " <> show err) false
  case encodeRGB8 5 4 (makeRGB8 5 4) >>= decodePng of
    Right r -> assertBytesEq st "encodeRGB8 convenience" (makeRGB8 5 4) r.data
    Left err -> assertTrue st ("encodeRGB8 failed: " <> show err) false
  case encodeGray8 5 4 (makeGray8 5 4) >>= decodePng of
    Right r -> assertBytesEq st "encodeGray8 convenience" (makeGray8 5 4) r.data
    Left err -> assertTrue st ("encodeGray8 failed: " <> show err) false

  -- =========================================================================
  -- 6. Multi-IDAT splitting, zero-length IDAT, ancillary chunks, optional PLTE, levels 0..6
  -- =========================================================================
  let optsSplit7 = defaultEncodeOptions { idatChunkSize = 7 }
  testFullRoundTrip st "multi-IDAT chunkSize=7" optsSplit7 gradImg
  case encodePngWith optsSplit7 gradImg >>= inspectChunks of
    Right chunks -> do
      let idatCount = Array.length (Array.filter (\c -> c.chunkType == "IDAT") chunks)
      assertTrue st ("multi-IDAT produced > 10 IDAT chunks (" <> show idatCount <> ")") (idatCount > 10)
    Left err -> assertTrue st ("inspectChunks failed: " <> show err) false

  -- 1-byte IDAT chunks on small image
  let smallRGBA = { width: 5, height: 4, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: makeGradientRGBA8 5 4 }
  testFullRoundTrip st "multi-IDAT chunkSize=1" (defaultEncodeOptions { idatChunkSize = 1 }) smallRGBA

  -- Compression levels 0..6
  let
    runLevels lvl =
      if lvl > 6 then pure unit
      else do
        testFullRoundTrip st ("compression level " <> show lvl) (defaultEncodeOptions { compressionLevel = lvl }) gradImg
        runLevels (lvl + 1)
  runLevels 0

  -- Zero-length IDAT chunks + valid ancillary chunks before/between/after
  let onePxZlib = compressZlib 6 [ 0, 10, 20, 30, 255 ]
  let
    ancillaryPng = buildRawPng
      [ ihdrChunk 1 1 8 6 0 0 0
      , textChunk [ 65, 0, 66 ] -- tEXt before IDAT
      , plteChunk [ 1, 2, 3, 4, 5, 6 ] -- optional suggested PLTE on RGBA
      , idatChunk [] -- legal empty IDAT
      , idatChunk onePxZlib
      , idatChunk [] -- legal trailing empty IDAT
      , textChunk [ 67, 0, 68 ] -- tEXt after IDAT
      , iendChunk []
      ]
  case decodePng ancillaryPng >>= toRGBA8 of
    Right r -> assertBytesEq st "empty IDAT + ancillary tEXt + optional PLTE on RGBA" [ 10, 20, 30, 255 ] r.pixels
    Left err -> assertTrue st ("ancillaryPng decode failed: " <> show err) false

  -- =========================================================================
  -- 7. Adversarial / malformed / corrupt PNG rejection tests
  -- =========================================================================
  let validPng = case encodeRGBA8 4 4 (makeGradientRGBA8 4 4) of
        Right b -> b
        Left _ -> []

  -- Signature & truncation
  assertReject st "reject empty input" (_ == InvalidSignature) (decodePng [])
  assertReject st "reject 7-byte signature" (_ == InvalidSignature) (decodePng (Array.take 7 pngSignature))
  let
    testSigFlips i =
      if i >= 8 then pure unit
      else do
        assertReject st ("reject flipped signature byte " <> show i) (_ == InvalidSignature) (decodePng (flipByteAt i validPng))
        testSigFlips (i + 1)
  testSigFlips 0

  assertReject st "reject truncated chunk header (11 bytes after sig)" isUnexpectedEOF
    (decodePng (Array.take 19 validPng))
  assertReject st "reject truncated payload" isUnexpectedEOF
    (decodePng (Array.take (Array.length validPng - 5) validPng))
  assertReject st "reject truncated CRC" isUnexpectedEOF
    (decodePng (Array.take (Array.length validPng - 1) validPng))

  -- Negative chunk length (high bit set: 0x80000000)
  assertReject st "reject chunk length >= 2^31" isInvalidChunkLength
    (decodePng (pngSignature <> [ 128, 0, 0, 0, 73, 72, 68, 82, 0, 0, 0, 0 ]))

  -- Invalid non-ASCII chunk type
  assertReject st "reject non-ASCII chunk type '1234'" isInvalidChunkType
    (decodePng (buildRawPng [ { b0: 49, b1: 50, b2: 51, b3: 52, payload: [] } ]))

  -- Corrupt CRC32 on IHDR, PLTE, tRNS, IDAT, IEND, and ancillary tEXt
  assertReject st "reject corrupt IHDR CRC" (isCrcMismatchFor "IHDR")
    (decodePng (flipByteAt (8 + 8 + 13) validPng))
  assertReject st "reject corrupt IEND CRC" (isCrcMismatchFor "IEND")
    (decodePng (flipByteAt (Array.length validPng - 1) validPng))
  -- Corrupt IDAT payload byte (breaks IDAT CRC!)
  assertReject st "reject corrupt IDAT CRC" (isCrcMismatchFor "IDAT")
    (decodePng (flipByteAt (8 + 25 + 10) validPng))
  -- Corrupt ancillary tEXt CRC (must still reject!)
  let
    pngWithText = buildRawPng
      [ ihdrChunk 1 1 8 6 0 0 0
      , textChunk [ 65, 66, 67 ]
      , idatChunk onePxZlib
      , iendChunk []
      ]
  -- tEXt starts at 8 + 25 = 33, data at 41..43, crc at 44..47
  assertReject st "reject corrupt ancillary tEXt CRC" (isCrcMismatchFor "tEXt")
    (decodePng (flipByteAt 44 pngWithText))

  -- Missing / duplicate / bad-length IHDR
  assertReject st "reject missing IHDR (IDAT first)" (_ == MissingIHDR)
    (decodePng (buildRawPng [ idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject duplicate IHDR" (_ == DuplicateChunk "IHDR")
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, ihdrChunk 1 1 8 6 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject short IHDR (12 bytes)" isInvalidIHDR
    (decodePng (buildRawPng [ { b0: 73, b1: 72, b2: 68, b3: 82, payload: Array.replicate 12 0 }, iendChunk [] ]))
  assertReject st "reject zero width IHDR" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 0 1 8 6 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject zero height IHDR" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 0 8 6 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject overflow dimensions IHDR" isImageTooLarge
    (decodePng (buildRawPng [ ihdrChunk 536870912 536870912 8 6 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid colorType 1" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 1 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid colorType 5" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 5 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid bitDepth RGB-4" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 4 2 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid bitDepth Indexed-16" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 16 3 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid bitDepth RGBA-4" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 4 6 0 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid compression method 1" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 1 0 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid filter method 1" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 1 0, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject invalid interlace method 2" isInvalidIHDR
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 2, idatChunk onePxZlib, iendChunk [] ]))

  -- PLTE errors
  let oneByteZlib = compressZlib 6 [ 0, 0 ]
  assertReject st "reject Indexed missing PLTE" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject duplicate PLTE" (_ == DuplicateChunk "PLTE")
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk [ 1, 2, 3 ], plteChunk [ 4, 5, 6 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject PLTE after IDAT" isInvalidChunkOrder
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk onePxZlib, plteChunk [ 1, 2, 3 ], iendChunk [] ]))
  assertReject st "reject PLTE in Grayscale" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 0 0 0 0, plteChunk [ 1, 2, 3 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject PLTE in GrayscaleAlpha" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 4 0 0 0, plteChunk [ 1, 2, 3 ], idatChunk (compressZlib 6 [ 0, 0, 255 ]), iendChunk [] ]))
  assertReject st "reject empty PLTE (len 0)" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk [], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject PLTE len not divisible by 3" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk [ 1, 2, 3, 4 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject PLTE len > 768" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk (Array.replicate 771 0), idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject PLTE entries > 2^1 for 1-bit Indexed" isInvalidPLTE
    (decodePng (buildRawPng [ ihdrChunk 1 1 1 3 0 0 0, plteChunk [ 1, 2, 3, 4, 5, 6, 7, 8, 9 ], idatChunk oneByteZlib, iendChunk [] ]))

  -- tRNS errors
  assertReject st "reject duplicate tRNS" (_ == DuplicateChunk "tRNS")
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 0 0 0 0, trnsChunk [ 0, 0 ], trnsChunk [ 0, 1 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject tRNS after IDAT" isInvalidChunkOrder
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 0 0 0 0, idatChunk oneByteZlib, trnsChunk [ 0, 0 ], iendChunk [] ]))
  assertReject st "reject Indexed tRNS before PLTE" isInvalidChunkOrder
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, trnsChunk [ 128 ], plteChunk [ 1, 2, 3 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject tRNS in RGBA" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, trnsChunk [ 0, 0 ], idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject tRNS in GrayscaleAlpha" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 4 0 0 0, trnsChunk [ 0, 0 ], idatChunk (compressZlib 6 [ 0, 0, 255 ]), iendChunk [] ]))
  assertReject st "reject Grayscale tRNS len 3" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 0 0 0 0, trnsChunk [ 0, 0, 0 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject RGB tRNS len 4" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 2 0 0 0, trnsChunk [ 0, 0, 0, 0 ], idatChunk (compressZlib 6 [ 0, 1, 2, 3 ]), iendChunk [] ]))
  assertReject st "reject Indexed tRNS > palette entries" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk [ 1, 2, 3 ], trnsChunk [ 0, 128 ], idatChunk oneByteZlib, iendChunk [] ]))

  -- Unknown critical chunk, IDAT ordering, IEND, trailing data
  assertReject st "reject unknown critical chunk 'FOOB'" (_ == UnknownCriticalChunk "FOOB")
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, { b0: 70, b1: 79, b2: 79, b3: 66, payload: [ 1 ] }, idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "reject missing IDAT" (_ == MissingIDAT)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, iendChunk [] ]))
  assertReject st "reject non-consecutive IDAT" isInvalidChunkOrder
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (Array.take 4 onePxZlib), textChunk [ 65 ], idatChunk (Array.drop 4 onePxZlib), iendChunk [] ]))
  assertReject st "reject missing IEND" (_ == MissingIEND)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk onePxZlib ]))
  assertReject st "reject non-empty IEND" (_ == InvalidChunkLength 1)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk onePxZlib, iendChunk [ 0 ] ]))
  assertReject st "reject trailing byte after IEND" (_ == TrailingData 1)
    (decodePng (validPng <> [ 0 ]))

  -- Corrupt zlib, bad scanline filter, wrong decompressed size, out-of-range palette index
  assertReject st "reject corrupt zlib header in IDAT" isZlibError
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk [ 0, 0, 0, 0, 0, 0 ], iendChunk [] ]))
  assertReject st "reject corrupt zlib Adler-32 in IDAT" isZlibError
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (flipByteAt (Array.length onePxZlib - 1) onePxZlib), iendChunk [] ]))
  assertReject st "reject invalid scanline filter byte 5" (_ == InvalidFilterType 5)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (compressZlib 6 [ 5, 10, 20, 30, 255 ]), iendChunk [] ]))
  assertReject st "reject invalid scanline filter byte 255" (_ == InvalidFilterType 255)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (compressZlib 6 [ 255, 10, 20, 30, 255 ]), iendChunk [] ]))
  assertReject st "reject truncated decompressed IDAT" (isInvalidDecompressedLen 5 4)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (compressZlib 6 [ 0, 10, 20, 30 ]), iendChunk [] ]))
  assertReject st "reject oversized decompressed IDAT" (isInvalidDecompressedLen 5 6)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (compressZlib 6 [ 0, 10, 20, 30, 255, 0 ]), iendChunk [] ]))
  assertReject st "reject out-of-range Indexed-8 palette index" (_ == InvalidPaletteIndex 2 2)
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk [ 1, 2, 3, 4, 5, 6 ], idatChunk (compressZlib 6 [ 0, 2 ]), iendChunk [] ]))
  assertReject st "reject out-of-range Indexed-4 palette index" (_ == InvalidPaletteIndex 5 3)
    (decodePng (buildRawPng [ ihdrChunk 2 1 4 3 0 0 0, plteChunk [ 1, 2, 3, 4, 5, 6, 7, 8, 9 ], idatChunk (compressZlib 6 [ 0, 5 ]), iendChunk [] ]))

  -- Encode input validation rejections
  assertReject st "reject encode zero width" isInvalidEncodeInput
    (encodeRGBA8 0 1 [])
  assertReject st "reject encode wrong pixel buffer length" isInvalidEncodeInput
    (encodeRGBA8 2 2 [ 0, 0, 0 ])
  assertReject st "reject encode Indexed missing palette" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Indexed, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [ 0 ] })
  assertReject st "reject encode Gray tRNS out of range" isInvalidTRNS
    (encodePng { width: 1, height: 1, bitDepth: 4, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: TrnsGray 16, data: [ 0 ] })
  assertReject st "reject encode RGBA with tRNS" isInvalidTRNS
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: TrnsGray 0, data: [ 0, 0, 0, 255 ] })

  -- =========================================================================
  -- 8. Ground-truth toRGBA8 / toRGBA16 pixel verification (mutation hardening)
  -- =========================================================================
  -- Gray-1 scaling (0 -> 0, 1 -> 255) for both toRGBA8 and toRGBA16, plus Gray-1 tRNS
  let
    gray1Basic :: PngImage
    gray1Basic =
      { width: 2, height: 1, bitDepth: 1, colorType: Grayscale, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: mustPack 2 1 1 [ 0, 1 ]
      }
  case encodePng gray1Basic >>= decodeRGBA8 of
    Right r -> assertBytesEq st "Gray-1 exact RGBA8 scaling [0,255]"
      [ 0, 0, 0, 255, 255, 255, 255, 255 ] r.pixels
    Left err -> assertTrue st ("Gray-1 decodeRGBA8 failed: " <> show err) false
  case encodePng gray1Basic >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Gray-1 exact RGBA16 scaling [0,65535]"
      [ 0, 0, 0, 0, 0, 0, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255 ] r.pixels
    Left err -> assertTrue st ("Gray-1 decodeRGBA16 failed: " <> show err) false
  let
    gray1Trns :: PngImage
    gray1Trns = gray1Basic { transparency = TrnsGray 1 }
  case encodePng gray1Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Gray-1 tRNS exact RGBA16"
      [ 0, 0, 0, 0, 0, 0, 255, 255, 255, 255, 255, 255, 255, 255, 0, 0 ] r.pixels
    Left err -> assertTrue st ("Gray-1 tRNS decodeRGBA16 failed: " <> show err) false

  -- Gray-2, Gray-4, Gray-8, Gray-16 tRNS exact RGBA16 ground truth
  case encodePng (gray2Img { transparency = TrnsGray 2 }) >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Gray-2 tRNS exact RGBA16"
      [ 0, 0, 0, 0, 0, 0, 255, 255
      , 85, 85, 85, 85, 85, 85, 255, 255
      , 170, 170, 170, 170, 170, 170, 0, 0
      , 255, 255, 255, 255, 255, 255, 255, 255
      ] r.pixels
    Left err -> assertTrue st ("Gray-2 tRNS decodeRGBA16 failed: " <> show err) false

  case encodePng gray4Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Gray-4 tRNS exact RGBA16"
      [ 0, 0, 0, 0, 0, 0, 255, 255
      , 153, 153, 153, 153, 153, 153, 0, 0
      , 255, 255, 255, 255, 255, 255, 255, 255
      ] r.pixels
    Left err -> assertTrue st ("Gray-4 tRNS decodeRGBA16 failed: " <> show err) false

  let
    gray8Trns :: PngImage
    gray8Trns =
      { width: 2, height: 1, bitDepth: 8, colorType: Grayscale, interlace: NoInterlace
      , palette: [], transparency: TrnsGray 42, data: [ 42, 43 ]
      }
  case encodePng gray8Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Gray-8 tRNS exact RGBA16"
      [ 42, 42, 42, 42, 42, 42, 0, 0, 43, 43, 43, 43, 43, 43, 255, 255 ] r.pixels
    Left err -> assertTrue st ("Gray-8 tRNS decodeRGBA16 failed: " <> show err) false

  case encodePng gray16Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Gray-16 tRNS exact RGBA16"
      [ 69, 103, 69, 103, 69, 103, 0, 0
      , 69, 104, 69, 104, 69, 104, 255, 255
      , 0, 0, 0, 0, 0, 0, 255, 255
      ] r.pixels
    Left err -> assertTrue st ("Gray-16 tRNS decodeRGBA16 failed: " <> show err) false

  -- RGB-8, RGB-16, Indexed-4 tRNS exact RGBA16 ground truth
  case encodePng rgb8Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "RGB-8 tRNS exact RGBA16"
      [ 10, 10, 20, 20, 30, 30, 0, 0
      , 10, 10, 20, 20, 31, 31, 255, 255
      , 200, 200, 150, 150, 100, 100, 255, 255
      ] r.pixels
    Left err -> assertTrue st ("RGB-8 tRNS decodeRGBA16 failed: " <> show err) false

  case encodePng rgb16Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "RGB-16 tRNS exact RGBA16"
      [ 18, 52, 86, 120, 154, 188, 0, 0
      , 18, 52, 86, 120, 154, 189, 255, 255
      ] r.pixels
    Left err -> assertTrue st ("RGB-16 tRNS decodeRGBA16 failed: " <> show err) false

  case encodePng idx4Trns >>= decodeRGBA16 of
    Right r -> assertBytesEq st "Indexed-4 tRNS exact RGBA16"
      [ 255, 255, 0, 0, 0, 0, 0, 0
      , 0, 0, 255, 255, 0, 0, 128, 128
      , 0, 0, 0, 0, 255, 255, 255, 255
      , 10, 10, 20, 20, 30, 30, 255, 255
      ] r.pixels
    Left err -> assertTrue st ("Indexed-4 tRNS decodeRGBA16 failed: " <> show err) false

  -- RGBA-8 & GrayAlpha-8 -> RGBA16 byte duplication; RGBA-16 & GrayAlpha-16 -> RGBA8 high-byte selection
  let
    rgba8Exact :: PngImage
    rgba8Exact =
      { width: 1, height: 1, bitDepth: 8, colorType: RGBA, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: [ 18, 52, 86, 120 ]
      }
  case encodePng rgba8Exact >>= decodeRGBA16 of
    Right r -> assertBytesEq st "RGBA-8 to RGBA16 exact byte replication"
      [ 18, 18, 52, 52, 86, 86, 120, 120 ] r.pixels
    Left err -> assertTrue st ("RGBA-8 decodeRGBA16 failed: " <> show err) false

  let
    ga8Exact :: PngImage
    ga8Exact =
      { width: 1, height: 1, bitDepth: 8, colorType: GrayscaleAlpha, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: [ 33, 77 ]
      }
  case encodePng ga8Exact >>= decodeRGBA16 of
    Right r -> assertBytesEq st "GrayAlpha-8 to RGBA16 exact byte replication"
      [ 33, 33, 33, 33, 33, 33, 77, 77 ] r.pixels
    Left err -> assertTrue st ("GrayAlpha-8 decodeRGBA16 failed: " <> show err) false

  let
    rgba16Exact :: PngImage
    rgba16Exact =
      { width: 1, height: 1, bitDepth: 16, colorType: RGBA, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: [ 18, 52, 86, 120, 154, 188, 222, 240 ]
      }
  case encodePng rgba16Exact >>= decodeRGBA8 of
    Right r -> assertBytesEq st "RGBA-16 to RGBA8 selects high bytes"
      [ 18, 86, 154, 222 ] r.pixels
    Left err -> assertTrue st ("RGBA-16 decodeRGBA8 failed: " <> show err) false
  case encodePng rgba16Exact >>= decodeRGBA16 of
    Right r -> assertBytesEq st "RGBA-16 to RGBA16 preserves 16-bit channels"
      [ 18, 52, 86, 120, 154, 188, 222, 240 ] r.pixels
    Left err -> assertTrue st ("RGBA-16 decodeRGBA16 failed: " <> show err) false

  let
    ga16Exact :: PngImage
    ga16Exact =
      { width: 1, height: 1, bitDepth: 16, colorType: GrayscaleAlpha, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: [ 33, 254, 67, 220 ]
      }
  case encodePng ga16Exact >>= decodeRGBA8 of
    Right r -> assertBytesEq st "GrayAlpha-16 to RGBA8 selects high bytes"
      [ 33, 33, 33, 67 ] r.pixels
    Left err -> assertTrue st ("GrayAlpha-16 decodeRGBA8 failed: " <> show err) false
  case encodePng ga16Exact >>= decodeRGBA16 of
    Right r -> assertBytesEq st "GrayAlpha-16 to RGBA16 preserves 16-bit channels"
      [ 33, 254, 33, 254, 33, 254, 67, 220 ] r.pixels
    Left err -> assertTrue st ("GrayAlpha-16 decodeRGBA16 failed: " <> show err) false

  -- Sub-byte non-zero trailing padding bits (3x1 Gray-1 byte 0xBF = 101_11111 -> pixels 1,0,1)
  let
    paddedGray1Png = buildRawPng
      [ ihdrChunk 3 1 1 0 0 0 0
      , idatChunk (compressZlib 6 [ 0, 191 ])
      , iendChunk []
      ]
  case decodeRGBA8 paddedGray1Png of
    Right r -> assertBytesEq st "Gray-1 non-zero trailing padding bits ignored"
      [ 255, 255, 255, 255, 0, 0, 0, 255, 255, 255, 255, 255 ] r.pixels
    Left err -> assertTrue st ("paddedGray1Png decode failed: " <> show err) false

  -- =========================================================================
  -- 9. Filter heuristic, overflow guard, and FilterAuto policy tests
  -- =========================================================================
  -- Decreasing row [100,99..93]: FilterSub yields [100, 255, 255, ...];
  -- signedByteAbs sum = 107 < FilterNone sum = 772, whereas unsigned sum = 1885 > 772.
  let
    signedRowImg :: PngImage
    signedRowImg =
      { width: 8, height: 1, bitDepth: 8, colorType: Grayscale, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: [ 100, 99, 98, 97, 96, 95, 94, 93 ]
      }
  assertEq st "chooseAdaptiveFilter uses signedByteAbs (Sub beats None on -1 ramp)" 1
    (chooseAdaptiveFilter 0 8 1 signedRowImg.data 0)
  case encodePngWith optsAdapt signedRowImg >>= extractFilteredRows of
    Right filtRows -> assertEq st "adaptive encode picks FilterSub on -1 ramp" 1 (unsafeIdx filtRows 0)
    Left err -> assertTrue st ("signedRowImg adaptive encode failed: " <> show err) false

  -- scoreRowFilter early-exit and bestScore <= 0 guards
  assertEq st "scoreRowFilter bestScore=0 returns 0" 0
    (scoreRowFilter 0 0 8 1 0 [ 128, 128, 128, 128, 128, 128, 128, 128 ] 0)
  assertEq st "scoreRowFilter caps at bestScore=10" 10
    (scoreRowFilter 0 0 8 1 10 [ 128, 128, 128, 128, 128, 128, 128, 128 ] 0)
  assertEq st "scoreRowFilter exact signed sum for 0x80 row" 1024
    (scoreRowFilter 0 0 8 1 2147483647 [ 128, 128, 128, 128, 128, 128, 128, 128 ] 0)

  -- FilterAuto MUST pick FilterNone (0) for Indexed and sub-byte images even when Sub scores lower
  let
    smoothIdx8 :: PngImage
    smoothIdx8 =
      { width: 32, height: 2, bitDepth: 8, colorType: Indexed, interlace: NoInterlace
      , palette: makePalette 32, transparency: NoTransparency
      , data: Array.range 0 31 <> Array.range 0 31
      }
  case encodePngWith optsAuto smoothIdx8 >>= extractFilteredRows of
    Right filtRows ->
      assertTrue st "FilterAuto forces FilterNone on Indexed-8"
        (unsafeIdx filtRows 0 == 0 && unsafeIdx filtRows 33 == 0)
    Left err -> assertTrue st ("smoothIdx8 FilterAuto failed: " <> show err) false

  let
    constGray4 :: PngImage
    constGray4 =
      { width: 16, height: 2, bitDepth: 4, colorType: Grayscale, interlace: NoInterlace
      , palette: [], transparency: NoTransparency
      , data: mustPack 16 2 4 (Array.replicate 32 7)
      }
  case encodePngWith optsAuto constGray4 >>= extractFilteredRows of
    Right filtRows ->
      assertTrue st "FilterAuto forces FilterNone on sub-byte Gray-4"
        (unsafeIdx filtRows 0 == 0 && unsafeIdx filtRows 9 == 0)
    Left err -> assertTrue st ("constGray4 FilterAuto failed: " <> show err) false

  -- =========================================================================
  -- 10. Security (decompression bomb) & bounded inflate/zlib regression tests
  -- =========================================================================
  let zeros200k = Array.replicate 200000 0
  let bombZlib = compressZlib 6 zeros200k
  let bombPng = buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk bombZlib, iendChunk [] ]
  -- Bounded inflate/zlib direct tests (stored, Huffman, exact boundary, negative limit)
  let stored5 = deflateRawWith { level: 0, blockMode: ForceStored } [ 1, 2, 3, 4, 5 ]
  assertEq st "inflateRawBounded exact limit succeeds (stored)" (Right [ 1, 2, 3, 4, 5 ])
    (inflateRawBounded 5 stored5)
  assertTrue st "inflateRawBounded rejects 1 byte over (stored)"
    (case inflateRawBounded 4 stored5 of
      Left (OutputLimitExceeded r) -> r.maxBytes == 4 && r.attempted == 5
      _ -> false)
  assertTrue st "inflateRawBounded rejects negative maxBytes"
    (case inflateRawBounded (-1) stored5 of
      Left (OutputLimitExceeded _) -> true
      _ -> false)
  let fixed6 = deflateRawWith { level: 1, blockMode: ForceFixed } [ 10, 20, 30, 40, 50, 60 ]
  assertTrue st "inflateRawBounded rejects 1 byte over (fixed literals)"
    (case inflateRawBounded 5 fixed6 of
      Left (OutputLimitExceeded r) -> r.maxBytes == 5 && r.attempted == 6
      _ -> false)
  assertTrue st "decompressZlibBounded aborts 200KB bomb immediately (attempted <= 5+258)"
    (case decompressZlibBounded 5 bombZlib of
      Left (OutputLimitExceeded r) -> r.maxBytes == 5 && r.attempted > 5 && r.attempted <= 263
      _ -> false)
  assertReject st "decodePng aborts 200KB 1x1 decompression bomb immediately"
    (\err -> case err of
      InvalidDecompressedLength r -> r.expected == 5 && r.actual > 5 && r.actual <= 263
      _ -> false)
    (decodePng bombPng)

  -- =========================================================================
  -- 11. Spec, chunk-order, tRNS invariant, inspectChunks, & Pixel safety regressions
  -- =========================================================================
  -- RGB optional PLTE + tRNS ordering: PLTE->tRNS valid, tRNS->PLTE rejected
  let
    rgbPlteBeforeTrns = buildRawPng
      [ ihdrChunk 1 1 8 2 0 0 0
      , plteChunk [ 10, 20, 30 ]
      , trnsChunk [ 0, 10, 0, 20, 0, 30 ]
      , idatChunk (compressZlib 6 [ 0, 10, 20, 30 ])
      , iendChunk []
      ]
  case decodePng rgbPlteBeforeTrns >>= toRGBA8 of
    Right r -> assertBytesEq st "RGB optional PLTE before tRNS accepted" [ 10, 20, 30, 0 ] r.pixels
    Left err -> assertTrue st ("RGB PLTE->tRNS failed: " <> show err) false

  let
    rgbTrnsBeforePlte = buildRawPng
      [ ihdrChunk 1 1 8 2 0 0 0
      , trnsChunk [ 0, 10, 0, 20, 0, 30 ]
      , plteChunk [ 10, 20, 30 ]
      , idatChunk (compressZlib 6 [ 0, 10, 20, 30 ])
      , iendChunk []
      ]
  assertReject st "reject RGB PLTE after tRNS" isInvalidChunkOrder
    (decodePng rgbTrnsBeforePlte)

  -- Single-axis maxPngDimension and negative signed 32-bit IHDR width/height (>= 2^31)
  -- Omit IDAT so parseIHDR itself (not downstream computeFilteredBytes) must reject with ImageTooLarge
  assertReject st "reject IHDR width > maxPngDimension in parseIHDR (single-axis)" isImageTooLarge
    (decodePng (buildRawPng [ ihdrChunk (maxPngDimension + 1) 1 8 0 0 0 0, iendChunk [] ]))
  assertReject st "reject IHDR height > maxPngDimension in parseIHDR (single-axis)" isImageTooLarge
    (decodePng (buildRawPng [ ihdrChunk 1 (maxPngDimension + 1) 8 0 0 0 0, iendChunk [] ]))
  let
    negWidthIhdr = { b0: 73, b1: 72, b2: 68, b3: 82, payload: [ 128, 0, 0, 0, 0, 0, 0, 1, 8, 0, 0, 0, 0 ] }
    negHeightIhdr = { b0: 73, b1: 72, b2: 68, b3: 82, payload: [ 0, 0, 0, 1, 128, 0, 0, 0, 8, 0, 0, 0, 0 ] }
  assertReject st "reject IHDR width >= 2^31 (signed negative)" isInvalidIHDR
    (decodePng (buildRawPng [ negWidthIhdr, idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject IHDR height >= 2^31 (signed negative)" isInvalidIHDR
    (decodePng (buildRawPng [ negHeightIhdr, idatChunk oneByteZlib, iendChunk [] ]))

  -- Trailing bytes after valid zlib trailer inside IDAT
  assertReject st "reject IDAT trailing bytes after zlib trailer" isZlibError
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, idatChunk (onePxZlib <> [ 0, 1 ]), iendChunk [] ]))

  -- Out-of-range tRNS rejected strictly on decode (aligned with encode & ISO/IEC 15948 11.3.2.1)
  assertReject st "reject decode Gray-1 tRNS=2" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 1 0 0 0 0, trnsChunk [ 0, 2 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject decode Gray-2 tRNS=4" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 2 0 0 0 0, trnsChunk [ 0, 4 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject decode Gray-4 tRNS=32" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 4 0 0 0 0, trnsChunk [ 0, 32 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject decode Gray-8 tRNS=256" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 0 0 0 0, trnsChunk [ 1, 0 ], idatChunk oneByteZlib, iendChunk [] ]))
  assertReject st "reject decode RGB-8 tRNS r=256" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 2 0 0 0, trnsChunk [ 1, 0, 0, 0, 0, 0 ], idatChunk (compressZlib 6 [ 0, 1, 2, 3 ]), iendChunk [] ]))
  assertReject st "reject decode RGB-8 tRNS b=256" isInvalidTRNS
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 2 0 0 0, trnsChunk [ 0, 0, 0, 0, 1, 0 ], idatChunk (compressZlib 6 [ 0, 1, 2, 3 ]), iendChunk [] ]))

  -- Empty 0-byte Indexed tRNS normalizes to NoTransparency and round-trips cleanly
  let
    emptyIdxTrnsPng = buildRawPng
      [ ihdrChunk 1 1 8 3 0 0 0
      , plteChunk [ 10, 20, 30 ]
      , trnsChunk []
      , idatChunk oneByteZlib
      , iendChunk []
      ]
  case decodePng emptyIdxTrnsPng of
    Right img -> do
      assertEq st "empty 0-byte Indexed tRNS normalizes to NoTransparency" NoTransparency img.transparency
      case encodePng img >>= decodePng of
        Right img2 -> assertEq st "empty Indexed tRNS round-trip preserves transparency" img.transparency img2.transparency
        Left err -> assertTrue st ("empty Indexed tRNS reencode failed: " <> show err) false
    Left err -> assertTrue st ("empty Indexed tRNS decode failed: " <> show err) false
  assertReject st "reject duplicate tRNS after 0-byte Indexed tRNS" (_ == DuplicateChunk "tRNS")
    (decodePng (buildRawPng [ ihdrChunk 1 1 8 3 0 0 0, plteChunk [ 10, 20, 30 ], trnsChunk [], trnsChunk [ 128 ], idatChunk oneByteZlib, iendChunk [] ]))

  -- inspectChunks structural end-of-stream checks
  assertReject st "inspectChunks rejects signature-only 8 bytes" (_ == MissingIHDR)
    (inspectChunks pngSignature)
  assertReject st "inspectChunks rejects missing IEND" (_ == MissingIEND)
    (inspectChunks (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0 ]))
  assertReject st "inspectChunks rejects non-empty IEND (len=4)" (_ == InvalidChunkLength 4)
    (inspectChunks (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, iendChunk [ 1, 2, 3, 4 ] ]))
  assertReject st "inspectChunks rejects non-IHDR first chunk" (_ == MissingIHDR)
    (inspectChunks (buildRawPng [ idatChunk onePxZlib, iendChunk [] ]))
  assertReject st "inspectChunks rejects duplicate IHDR" (_ == DuplicateChunk "IHDR")
    (inspectChunks (buildRawPng [ ihdrChunk 1 1 8 6 0 0 0, ihdrChunk 1 1 8 6 0 0 0, iendChunk [] ]))
  assertReject st "inspectChunks rejects trailing byte after IEND" (_ == TrailingData 1)
    (inspectChunks (validPng <> [ 99 ]))

  -- Public API safety: toRGBA8, toRGBA16, validatePaletteIndices, packSubByteRows, encodePngWith
  let
    truncRgbaImg :: PngImage
    truncRgbaImg =
      { width: 4, height: 4, bitDepth: 8, colorType: RGBA, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: []
      }
  assertReject st "toRGBA8 rejects truncated data=[] on 4x4 RGBA8" isInvalidEncodeInput
    (toRGBA8 truncRgbaImg)
  assertReject st "toRGBA16 rejects truncated data=[] on 4x4 RGBA8" isInvalidEncodeInput
    (toRGBA16 truncRgbaImg)
  assertReject st "toRGBA8 rejects zero dimensions" isInvalidEncodeInput
    (toRGBA8 (truncRgbaImg { width = 0, height = 1 }))
  assertReject st "toRGBA8 rejects invalid bitDepth=3 on Grayscale" isInvalidEncodeInput
    (toRGBA8 { width: 1, height: 1, bitDepth: 3, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [ 0 ] })
  assertReject st "toRGBA16 rejects invalid bitDepth=3 on Grayscale" isInvalidEncodeInput
    (toRGBA16 { width: 1, height: 1, bitDepth: 3, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [ 0 ] })
  assertReject st "toRGBA8 rejects RGBA8 pixel byte 256" isInvalidEncodeInput
    (toRGBA8 { width: 1, height: 1, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [ 256, 0, 0, 255 ] })
  assertReject st "toRGBA16 rejects RGBA8 pixel byte -1" isInvalidEncodeInput
    (toRGBA16 { width: 1, height: 1, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [ -1, 0, 0, 255 ] })
  assertReject st "toRGBA8 rejects Int32 output overflow (16777216x33 Gray-1)" isImageTooLarge
    (toRGBA8 { width: maxPngDimension, height: 33, bitDepth: 1, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [] })
  assertReject st "toRGBA16 rejects Int32 output overflow (16777216x17 Gray-1)" isImageTooLarge
    (toRGBA16 { width: maxPngDimension, height: 17, bitDepth: 1, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: NoTransparency, data: [] })

  let
    idx8Oob256 :: PngImage
    idx8Oob256 =
      { width: 2, height: 1, bitDepth: 8, colorType: Indexed, interlace: NoInterlace
      , palette: [ 1, 2, 3, 4, 5, 6 ], transparency: NoTransparency, data: [ 256, 0 ]
      }
  assertReject st "validatePaletteIndices rejects Indexed-8 data=[256,0]" (_ == InvalidPaletteIndex 256 2)
    (validatePaletteIndices idx8Oob256)
  assertReject st "validatePaletteIndices rejects Indexed-8 data=[-1,0]" (_ == InvalidPaletteIndex (-1) 2)
    (validatePaletteIndices (idx8Oob256 { data = [ -1, 0 ] }))
  assertReject st "validatePaletteIndices rejects truncated data=[]" isInvalidEncodeInput
    (validatePaletteIndices (idx8Oob256 { data = [] }))
  assertReject st "validatePaletteIndices rejects invalid bitDepth=3" isInvalidEncodeInput
    (validatePaletteIndices (idx8Oob256 { bitDepth = 3 }))
  assertReject st "toRGBA8 rejects Indexed-8 data=[256,0]" (_ == InvalidPaletteIndex 256 2)
    (toRGBA8 idx8Oob256)
  assertReject st "encodePng rejects Indexed-8 data=[256,0]" (_ == InvalidPaletteIndex 256 2)
    (encodePng idx8Oob256)

  -- packSubByteRows input validation
  assertReject st "packSubByteRows rejects bd=0" isInvalidEncodeInput
    (packSubByteRows 4 1 0 [ 0, 0, 0, 0 ])
  assertReject st "packSubByteRows rejects bd=3" isInvalidEncodeInput
    (packSubByteRows 4 1 3 [ 0, 0, 0, 0 ])
  assertReject st "packSubByteRows rejects bd=8" isInvalidEncodeInput
    (packSubByteRows 4 1 8 [ 0, 0, 0, 0 ])
  assertReject st "packSubByteRows rejects width=0" isInvalidEncodeInput
    (packSubByteRows 0 1 1 [])
  assertReject st "packSubByteRows rejects truncated samples" isInvalidEncodeInput
    (packSubByteRows 4 1 2 [ 0, 1 ])
  assertReject st "packSubByteRows rejects out-of-range sample 4 for bd=2" isInvalidEncodeInput
    (packSubByteRows 4 1 2 [ 0, 1, 2, 4 ])
  assertReject st "packSubByteRows rejects negative sample -1" isInvalidEncodeInput
    (packSubByteRows 2 1 1 [ 0, -1 ])

  -- encodePng / encodePngWith boundary, optional PLTE, negative tRNS, and byte-range checks
  let
    boundaryRgba16 :: PngImage
    boundaryRgba16 =
      { width: maxPngDimension, height: 1, bitDepth: 16, colorType: RGBA, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: []
      }
  assertReject st "encodePng rejects 16777216x1 RGBA16 (filtered bytes > maxPngBytes)" isImageTooLarge
    (encodePng boundaryRgba16)
  assertReject st "encodePngWith Adam7 rejects 16777216x1 RGBA16" isImageTooLarge
    (encodePngWith (defaultEncodeOptions { interlace = Adam7 }) boundaryRgba16)
  assertReject st "encodePng rejects RGB optional PLTE len not mult of 3" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: RGB, interlace: NoInterlace, palette: [ 1, 2, 3, 4 ], transparency: NoTransparency, data: [ 1, 2, 3 ] })
  assertReject st "encodePng rejects RGBA optional PLTE len > 768" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: RGBA, interlace: NoInterlace, palette: Array.replicate 771 0, transparency: NoTransparency, data: [ 1, 2, 3, 255 ] })
  assertReject st "encodePng rejects Grayscale non-empty PLTE" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Grayscale, interlace: NoInterlace, palette: [ 1, 2, 3 ], transparency: NoTransparency, data: [ 0 ] })
  assertReject st "encodePng rejects GrayscaleAlpha non-empty PLTE" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: GrayscaleAlpha, interlace: NoInterlace, palette: [ 1, 2, 3 ], transparency: NoTransparency, data: [ 0, 255 ] })
  assertReject st "encodePng rejects PLTE byte 256" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Indexed, interlace: NoInterlace, palette: [ 256, 0, 0 ], transparency: NoTransparency, data: [ 0 ] })
  assertReject st "encodePng rejects PLTE byte -1" isInvalidPLTE
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Indexed, interlace: NoInterlace, palette: [ -1, 0, 0 ], transparency: NoTransparency, data: [ 0 ] })
  assertReject st "encodePng rejects TrnsIndexed alpha 256" isInvalidTRNS
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Indexed, interlace: NoInterlace, palette: [ 1, 2, 3 ], transparency: TrnsIndexed [ 256 ], data: [ 0 ] })
  assertReject st "encodePng rejects TrnsIndexed alpha -1" isInvalidTRNS
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Indexed, interlace: NoInterlace, palette: [ 1, 2, 3 ], transparency: TrnsIndexed [ -1 ], data: [ 0 ] })
  assertReject st "encodePng rejects negative TrnsGray (-1)" isInvalidTRNS
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: Grayscale, interlace: NoInterlace, palette: [], transparency: TrnsGray (-1), data: [ 0 ] })
  assertReject st "encodePng rejects negative TrnsRGB" isInvalidTRNS
    (encodePng { width: 1, height: 1, bitDepth: 8, colorType: RGB, interlace: NoInterlace, palette: [], transparency: TrnsRGB { r: -1, g: 0, b: 0 }, data: [ 0, 0, 0 ] })
  assertReject st "encodePng rejects RGBA8 pixel byte 256" isInvalidEncodeInput
    (encodeRGBA8 1 1 [ 256, 0, 0, 255 ])
  assertReject st "encodePng rejects RGBA8 pixel byte -1" isInvalidEncodeInput
    (encodeRGBA8 1 1 [ -1, 0, 0, 255 ])

  -- =========================================================================
  -- 12. Multi-block DEFLATE (> 65,535 filtered bytes) & 32 KiB LZ77 wraparound
  -- =========================================================================
  let
    mbImg :: PngImage
    mbImg =
      { width: 160, height: 130, bitDepth: 8, colorType: RGBA, interlace: NoInterlace
      , palette: [], transparency: NoTransparency, data: makeMultiBlockRGBA8 160 130
      }
  testFullRoundTrip st "multi-block 160x130 RGBA8 level 0 (Stored)" (defaultEncodeOptions { compressionLevel = 0, filterStrategy = FilterFixed FilterNone }) mbImg
  testFullRoundTrip st "multi-block 160x130 RGBA8 level 1 (LZ77+32KiB)" (defaultEncodeOptions { compressionLevel = 1 }) mbImg
  testFullRoundTrip st "multi-block 160x130 RGBA8 level 6 Adam7" (defaultEncodeOptions { compressionLevel = 6, interlace = Adam7 }) mbImg

  passed <- Ref.read st.passRef
  failed <- Ref.read st.failRef
  digest <- Ref.read st.digestRef
  log ("PASS=" <> show passed <> " FAIL=" <> show failed <> " DIGEST=" <> hex32 digest)
  if failed > 0 then
    void (Process.exit' 1)
  else
    pure unit
