module Codec.PNG.Chunks
  ( pngSignature
  , ParsedPngChunks
  , readU16BE
  , readU32BE
  , pushU16BE
  , pushU32BE
  , isChunkTypeByte
  , parsePngChunks
  , inspectChunks
  , writeChunk
  , writePngContainer
  ) where

import Prelude

import Codec.Deflate.Checksum (crc32, crc32Slice)
import Codec.Deflate.Tables (unsafeIdx)
import Codec.PNG.Types
  ( ChunkInfo
  , ColorType(..)
  , PngError(..)
  , PngHeader
  , Transparency(..)
  , colorTypeCode
  , colorTypeFromCode
  , interlaceCode
  , interlaceFromCode
  , isValidBitDepth
  , maxPngDimension
  , maxSampleValue
  )
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Char (fromCharCode)
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU

-- | Standard 8-byte PNG file signature: 89 50 4E 47 0D 0A 1A 0A.
pngSignature :: Array Int
pngSignature = [ 137, 80, 78, 71, 13, 10, 26, 10 ]

-- | Parsed structural chunks from a PNG datastream prior to zlib decompression.
type ParsedPngChunks =
  { header :: PngHeader
  , palette :: Array Int
  , transparency :: Transparency
  , idatData :: Array Int
  }

readU16BE :: Array Int -> Int -> Int
readU16BE bytes off =
  let
    b0 = (unsafeIdx bytes off) .&. 255
    b1 = (unsafeIdx bytes (off + 1)) .&. 255
  in
    (b0 `shl` 8) .|. b1

readU32BE :: Array Int -> Int -> Int
readU32BE bytes off =
  let
    b0 = (unsafeIdx bytes off) .&. 255
    b1 = (unsafeIdx bytes (off + 1)) .&. 255
    b2 = (unsafeIdx bytes (off + 2)) .&. 255
    b3 = (unsafeIdx bytes (off + 3)) .&. 255
  in
    (b0 `shl` 24) .|. (b1 `shl` 16) .|. (b2 `shl` 8) .|. b3

pushU16BE :: forall h. Int -> STArray h Int -> ST h Unit
pushU16BE v out = do
  void (STArray.push ((v `zshr` 8) .&. 255) out)
  void (STArray.push (v .&. 255) out)

pushU32BE :: forall h. Int -> STArray h Int -> ST h Unit
pushU32BE v out = do
  void (STArray.push ((v `zshr` 24) .&. 255) out)
  void (STArray.push ((v `zshr` 16) .&. 255) out)
  void (STArray.push ((v `zshr` 8) .&. 255) out)
  void (STArray.push (v .&. 255) out)

-- | PNG chunk type bytes must be ASCII letters A-Z (65..90) or a-z (97..122).
isChunkTypeByte :: Int -> Boolean
isChunkTypeByte b = (b >= 65 && b <= 90) || (b >= 97 && b <= 122)

chunkTypeString :: Int -> Int -> Int -> Int -> String
chunkTypeString b0 b1 b2 b3 =
  byteToChar b0 <> byteToChar b1 <> byteToChar b2 <> byteToChar b3
  where
  byteToChar b = case fromCharCode b of
    Just c -> SCU.singleton c
    Nothing -> "?"

-- | Check the 8-byte PNG signature at offset 0.
checkSignature :: Array Int -> Either PngError Unit
checkSignature bytes =
  if Array.length bytes < 8 then
    Left InvalidSignature
  else if
    (unsafeIdx bytes 0 .&. 255) == 137
      && (unsafeIdx bytes 1 .&. 255) == 80
      && (unsafeIdx bytes 2 .&. 255) == 78
      && (unsafeIdx bytes 3 .&. 255) == 71
      && (unsafeIdx bytes 4 .&. 255) == 13
      && (unsafeIdx bytes 5 .&. 255) == 10
      && (unsafeIdx bytes 6 .&. 255) == 26
      && (unsafeIdx bytes 7 .&. 255) == 10
  then
    Right unit
  else
    Left InvalidSignature

-- | Validate and inspect all chunks in a PNG datastream (including CRC-32
-- | checks and structural IHDR/IEND framing).
inspectChunks :: Array Int -> Either PngError (Array ChunkInfo)
inspectChunks bytes = do
  checkSignature bytes
  let n = Array.length bytes
  ST.run do
    out <- STArray.new
    posRef <- STRef.new 8
    errRef <- STRef.new (Nothing :: Maybe PngError)
    hasIhdrRef <- STRef.new false
    doneRef <- STRef.new false
    ST.while ((\p -> p < n) <$> STRef.read posRef) do
      err <- STRef.read errRef
      done <- STRef.read doneRef
      case err of
        Just _ -> void (STRef.write n posRef)
        Nothing ->
          if done then do
            pos <- STRef.read posRef
            void (STRef.write (Just (TrailingData (n - pos))) errRef)
            void (STRef.write n posRef)
          else do
            pos <- STRef.read posRef
            if n - pos < 12 then do
              void (STRef.write (Just (UnexpectedEOF "truncated chunk header")) errRef)
              void (STRef.write n posRef)
            else do
              let len = readU32BE bytes pos
              if len < 0 then do
                void (STRef.write (Just (InvalidChunkLength len)) errRef)
                void (STRef.write n posRef)
              else if len > n - pos - 12 then do
                void (STRef.write (Just (UnexpectedEOF "truncated chunk payload")) errRef)
                void (STRef.write n posRef)
              else do
                let b0 = (unsafeIdx bytes (pos + 4)) .&. 255
                let b1 = (unsafeIdx bytes (pos + 5)) .&. 255
                let b2 = (unsafeIdx bytes (pos + 6)) .&. 255
                let b3 = (unsafeIdx bytes (pos + 7)) .&. 255
                let ctype = chunkTypeString b0 b1 b2 b3
                if not (isChunkTypeByte b0 && isChunkTypeByte b1 && isChunkTypeByte b2 && isChunkTypeByte b3) then do
                  void (STRef.write (Just (InvalidChunkType ctype)) errRef)
                  void (STRef.write n posRef)
                else do
                  let crcOff = pos + 8 + len
                  let expectedCrc = readU32BE bytes crcOff
                  let actualCrc = crc32Slice 0 bytes (pos + 4) crcOff
                  if expectedCrc /= actualCrc then do
                    void (STRef.write (Just (ChunkCrcMismatch { chunkType: ctype, expected: expectedCrc, actual: actualCrc })) errRef)
                    void (STRef.write n posRef)
                  else do
                    hasIhdr <- STRef.read hasIhdrRef
                    if not hasIhdr then
                      if ctype /= "IHDR" then do
                        void (STRef.write (Just MissingIHDR) errRef)
                        void (STRef.write n posRef)
                      else do
                        void (STRef.write true hasIhdrRef)
                        void (STArray.push { chunkType: ctype, length: len, crc: actualCrc } out)
                        void (STRef.write (crcOff + 4) posRef)
                    else if ctype == "IHDR" then do
                      void (STRef.write (Just (DuplicateChunk "IHDR")) errRef)
                      void (STRef.write n posRef)
                    else if ctype == "IEND" then
                      if len /= 0 then do
                        void (STRef.write (Just (InvalidChunkLength len)) errRef)
                        void (STRef.write n posRef)
                      else do
                        void (STArray.push { chunkType: ctype, length: len, crc: actualCrc } out)
                        void (STRef.write true doneRef)
                        void (STRef.write (crcOff + 4) posRef)
                    else do
                      void (STArray.push { chunkType: ctype, length: len, crc: actualCrc } out)
                      void (STRef.write (crcOff + 4) posRef)
    finalErr <- STRef.read errRef
    case finalErr of
      Just e -> pure (Left e)
      Nothing -> do
        hasIhdr <- STRef.read hasIhdrRef
        done <- STRef.read doneRef
        if not hasIhdr then
          pure (Left MissingIHDR)
        else if not done then
          pure (Left MissingIEND)
        else do
          arr <- STArray.unsafeFreeze out
          pure (Right arr)

-- | Parse IHDR chunk payload (13 bytes at `dataOff`).
parseIHDR :: Array Int -> Int -> Int -> Either PngError PngHeader
parseIHDR bytes dataOff len =
  if len /= 13 then
    Left (InvalidIHDR ("IHDR length must be 13, got " <> show len))
  else
    let
      w = readU32BE bytes dataOff
      h = readU32BE bytes (dataOff + 4)
      bd = (unsafeIdx bytes (dataOff + 8)) .&. 255
      ctCode = (unsafeIdx bytes (dataOff + 9)) .&. 255
      comp = (unsafeIdx bytes (dataOff + 10)) .&. 255
      filt = (unsafeIdx bytes (dataOff + 11)) .&. 255
      interCode = (unsafeIdx bytes (dataOff + 12)) .&. 255
    in
      if w <= 0 || h <= 0 then
        Left (InvalidIHDR ("invalid dimensions " <> show w <> "x" <> show h))
      else if w > maxPngDimension || h > maxPngDimension then
        Left (ImageTooLarge w h)
      else if comp /= 0 then
        Left (InvalidIHDR ("unsupported compression method " <> show comp))
      else if filt /= 0 then
        Left (InvalidIHDR ("unsupported filter method " <> show filt))
      else
        case colorTypeFromCode ctCode of
          Nothing ->
            Left (InvalidIHDR ("invalid color type " <> show ctCode))
          Just ct ->
            if not (isValidBitDepth ct bd) then
              Left (InvalidIHDR ("invalid bit depth " <> show bd <> " for color type " <> show ct))
            else
              case interlaceFromCode interCode of
                Nothing ->
                  Left (InvalidIHDR ("invalid interlace method " <> show interCode))
                Just interlace ->
                  Right { width: w, height: h, bitDepth: bd, colorType: ct, interlace }

-- | Parse all PNG chunks with full CRC-32 validation, ordering rules,
-- | critical/ancillary checks, PLTE, tRNS, consecutive IDAT concatenation, and IEND.
parsePngChunks :: Array Int -> Either PngError ParsedPngChunks
parsePngChunks bytes = do
  checkSignature bytes
  let n = Array.length bytes
  ST.run do
    posRef <- STRef.new 8
    headerRef <- STRef.new (Nothing :: Maybe PngHeader)
    hasPlteRef <- STRef.new false
    plteRef <- STRef.new ([] :: Array Int)
    hasTrnsRef <- STRef.new false
    trnsRef <- STRef.new NoTransparency
    -- idatState: 0 = before IDAT, 1 = inside IDAT run, 2 = after IDAT run
    idatStateRef <- STRef.new 0
    idatBuf <- STArray.new
    hasIendRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe PngError)

    ST.while ((\p -> p < n) <$> STRef.read posRef) do
      errNow <- STRef.read errRef
      case errNow of
        Just _ -> void (STRef.write n posRef)
        Nothing -> do
          hasIend <- STRef.read hasIendRef
          pos <- STRef.read posRef
          if hasIend then do
            void (STRef.write (Just (TrailingData (n - pos))) errRef)
            void (STRef.write n posRef)
          else if n - pos < 12 then do
            void (STRef.write (Just (UnexpectedEOF "truncated chunk header")) errRef)
            void (STRef.write n posRef)
          else do
            let len = readU32BE bytes pos
            if len < 0 then do
              void (STRef.write (Just (InvalidChunkLength len)) errRef)
              void (STRef.write n posRef)
            else if len > n - pos - 12 then do
              void (STRef.write (Just (UnexpectedEOF "truncated chunk payload")) errRef)
              void (STRef.write n posRef)
            else do
              let b0 = (unsafeIdx bytes (pos + 4)) .&. 255
              let b1 = (unsafeIdx bytes (pos + 5)) .&. 255
              let b2 = (unsafeIdx bytes (pos + 6)) .&. 255
              let b3 = (unsafeIdx bytes (pos + 7)) .&. 255
              let ctype = chunkTypeString b0 b1 b2 b3
              if not (isChunkTypeByte b0 && isChunkTypeByte b1 && isChunkTypeByte b2 && isChunkTypeByte b3) then do
                void (STRef.write (Just (InvalidChunkType ctype)) errRef)
                void (STRef.write n posRef)
              else do
                let dataOff = pos + 8
                let crcOff = dataOff + len
                let expectedCrc = readU32BE bytes crcOff
                let actualCrc = crc32Slice 0 bytes (pos + 4) crcOff
                if expectedCrc /= actualCrc then do
                  void (STRef.write (Just (ChunkCrcMismatch { chunkType: ctype, expected: expectedCrc, actual: actualCrc })) errRef)
                  void (STRef.write n posRef)
                else do
                  let nextPos = crcOff + 4
                  mHdr <- STRef.read headerRef
                  case mHdr of
                    Nothing ->
                      if ctype /= "IHDR" then do
                        void (STRef.write (Just MissingIHDR) errRef)
                        void (STRef.write n posRef)
                      else
                        case parseIHDR bytes dataOff len of
                          Left e -> do
                            void (STRef.write (Just e) errRef)
                            void (STRef.write n posRef)
                          Right hdr -> do
                            void (STRef.write (Just hdr) headerRef)
                            void (STRef.write nextPos posRef)
                    Just hdr -> do
                      -- Transition IDAT state from "inside" (1) to "after" (2) when non-IDAT arrives
                      st0 <- STRef.read idatStateRef
                      if ctype /= "IDAT" && st0 == 1 then
                        void (STRef.write 2 idatStateRef)
                      else
                        pure unit
                      if ctype == "IHDR" then do
                        void (STRef.write (Just (DuplicateChunk "IHDR")) errRef)
                        void (STRef.write n posRef)
                      else if ctype == "PLTE" then do
                        hasPlte <- STRef.read hasPlteRef
                        hasTrns <- STRef.read hasTrnsRef
                        st <- STRef.read idatStateRef
                        if hasPlte then do
                          void (STRef.write (Just (DuplicateChunk "PLTE")) errRef)
                          void (STRef.write n posRef)
                        else if st /= 0 then do
                          void (STRef.write (Just (InvalidChunkOrder "PLTE after IDAT")) errRef)
                          void (STRef.write n posRef)
                        else if hasTrns then do
                          void (STRef.write (Just (InvalidChunkOrder "PLTE after tRNS")) errRef)
                          void (STRef.write n posRef)
                        else if hdr.colorType == Grayscale || hdr.colorType == GrayscaleAlpha then do
                          void (STRef.write (Just (InvalidPLTE ("PLTE not allowed for color type " <> show hdr.colorType))) errRef)
                          void (STRef.write n posRef)
                        else if len == 0 || (len `mod` 3) /= 0 || len > 768 then do
                          void (STRef.write (Just (InvalidPLTE ("invalid PLTE byte length " <> show len))) errRef)
                          void (STRef.write n posRef)
                        else if hdr.colorType == Indexed && (len / 3) > (1 `shl` hdr.bitDepth) then do
                          void (STRef.write (Just (InvalidPLTE ("PLTE entries " <> show (len / 3) <> " exceed 2^" <> show hdr.bitDepth))) errRef)
                          void (STRef.write n posRef)
                        else do
                          plteArr <- STArray.new
                          ST.for 0 len \i ->
                            void (STArray.push ((unsafeIdx bytes (dataOff + i)) .&. 255) plteArr)
                          frozenPlte <- STArray.unsafeFreeze plteArr
                          void (STRef.write frozenPlte plteRef)
                          void (STRef.write true hasPlteRef)
                          void (STRef.write nextPos posRef)
                      else if ctype == "tRNS" then do
                        hasTrns <- STRef.read hasTrnsRef
                        hasPlte <- STRef.read hasPlteRef
                        st <- STRef.read idatStateRef
                        if hasTrns then do
                          void (STRef.write (Just (DuplicateChunk "tRNS")) errRef)
                          void (STRef.write n posRef)
                        else if st /= 0 then do
                          void (STRef.write (Just (InvalidChunkOrder "tRNS after IDAT")) errRef)
                          void (STRef.write n posRef)
                        else case hdr.colorType of
                          Grayscale ->
                            if len /= 2 then do
                              void (STRef.write (Just (InvalidTRNS ("Grayscale tRNS length must be 2, got " <> show len))) errRef)
                              void (STRef.write n posRef)
                            else do
                              let gVal = readU16BE bytes dataOff
                              let maxVal = maxSampleValue hdr.bitDepth
                              if gVal > maxVal then do
                                void (STRef.write (Just (InvalidTRNS ("Grayscale tRNS value " <> show gVal <> " exceeds max sample " <> show maxVal))) errRef)
                                void (STRef.write n posRef)
                              else do
                                void (STRef.write (TrnsGray gVal) trnsRef)
                                void (STRef.write true hasTrnsRef)
                                void (STRef.write nextPos posRef)
                          RGB ->
                            if len /= 6 then do
                              void (STRef.write (Just (InvalidTRNS ("RGB tRNS length must be 6, got " <> show len))) errRef)
                              void (STRef.write n posRef)
                            else do
                              let rVal = readU16BE bytes dataOff
                              let gVal = readU16BE bytes (dataOff + 2)
                              let bVal = readU16BE bytes (dataOff + 4)
                              let maxVal = maxSampleValue hdr.bitDepth
                              if rVal > maxVal || gVal > maxVal || bVal > maxVal then do
                                void (STRef.write (Just (InvalidTRNS ("RGB tRNS value exceeds max sample " <> show maxVal))) errRef)
                                void (STRef.write n posRef)
                              else do
                                void (STRef.write (TrnsRGB { r: rVal, g: gVal, b: bVal }) trnsRef)
                                void (STRef.write true hasTrnsRef)
                                void (STRef.write nextPos posRef)
                          Indexed ->
                            if not hasPlte then do
                              void (STRef.write (Just (InvalidChunkOrder "tRNS before PLTE for indexed image")) errRef)
                              void (STRef.write n posRef)
                            else do
                              plte <- STRef.read plteRef
                              let maxEntries = Array.length plte / 3
                              if len > maxEntries then do
                                void (STRef.write (Just (InvalidTRNS ("Indexed tRNS length " <> show len <> " exceeds palette size " <> show maxEntries))) errRef)
                                void (STRef.write n posRef)
                              else if len == 0 then do
                                -- Empty Indexed tRNS leaves all palette entries opaque (255).
                                -- Normalize to NoTransparency for round-trip equality while recording presence.
                                void (STRef.write true hasTrnsRef)
                                void (STRef.write nextPos posRef)
                              else do
                                trnsArr <- STArray.new
                                ST.for 0 len \i ->
                                  void (STArray.push ((unsafeIdx bytes (dataOff + i)) .&. 255) trnsArr)
                                frozenTrns <- STArray.unsafeFreeze trnsArr
                                void (STRef.write (TrnsIndexed frozenTrns) trnsRef)
                                void (STRef.write true hasTrnsRef)
                                void (STRef.write nextPos posRef)
                          GrayscaleAlpha -> do
                            void (STRef.write (Just (InvalidTRNS "tRNS not allowed for GrayscaleAlpha")) errRef)
                            void (STRef.write n posRef)
                          RGBA -> do
                            void (STRef.write (Just (InvalidTRNS "tRNS not allowed for RGBA")) errRef)
                            void (STRef.write n posRef)
                      else if ctype == "IDAT" then do
                        st <- STRef.read idatStateRef
                        if st == 2 then do
                          void (STRef.write (Just (InvalidChunkOrder "non-consecutive IDAT chunk")) errRef)
                          void (STRef.write n posRef)
                        else do
                          void (STRef.write 1 idatStateRef)
                          ST.for 0 len \i ->
                            void (STArray.push ((unsafeIdx bytes (dataOff + i)) .&. 255) idatBuf)
                          void (STRef.write nextPos posRef)
                      else if ctype == "IEND" then do
                        if len /= 0 then do
                          void (STRef.write (Just (InvalidChunkLength len)) errRef)
                          void (STRef.write n posRef)
                        else do
                          void (STRef.write true hasIendRef)
                          void (STRef.write nextPos posRef)
                      else do
                        -- Unknown chunk: bit 5 of b0 == 0 means critical (must reject)
                        if (b0 .&. 32) == 0 then do
                          void (STRef.write (Just (UnknownCriticalChunk ctype)) errRef)
                          void (STRef.write n posRef)
                        else
                          void (STRef.write nextPos posRef)

    finalErr <- STRef.read errRef
    case finalErr of
      Just e -> pure (Left e)
      Nothing -> do
        mHdr <- STRef.read headerRef
        case mHdr of
          Nothing -> pure (Left MissingIHDR)
          Just hdr -> do
            hasPlte <- STRef.read hasPlteRef
            st <- STRef.read idatStateRef
            hasIend <- STRef.read hasIendRef
            if hdr.colorType == Indexed && not hasPlte then
              pure (Left (InvalidPLTE "missing required PLTE chunk for indexed image"))
            else if st == 0 then
              pure (Left MissingIDAT)
            else if not hasIend then
              pure (Left MissingIEND)
            else do
              plte <- STRef.read plteRef
              trns <- STRef.read trnsRef
              idat <- STArray.unsafeFreeze idatBuf
              pure (Right { header: hdr, palette: plte, transparency: trns, idatData: idat })

-- | Emit a single PNG chunk (4-byte length + 4-byte type + payload + 4-byte CRC-32)
-- | into an STArray byte buffer.
writeChunk :: forall h. Int -> Int -> Int -> Int -> Array Int -> Int -> Int -> STArray h Int -> ST h Unit
writeChunk b0 b1 b2 b3 payload start len out = do
  pushU32BE len out
  let c0 = b0 .&. 255
  let c1 = b1 .&. 255
  let c2 = b2 .&. 255
  let c3 = b3 .&. 255
  void (STArray.push c0 out)
  void (STArray.push c1 out)
  void (STArray.push c2 out)
  void (STArray.push c3 out)
  ST.for 0 len \i ->
    void (STArray.push ((unsafeIdx payload (start + i)) .&. 255) out)
  let crc0 = crc32 [ c0, c1, c2, c3 ]
  let crc = crc32Slice crc0 payload start (start + len)
  pushU32BE crc out

-- | Assemble a complete PNG container: signature, IHDR, optional PLTE, optional tRNS,
-- | one or more IDAT chunks, and IEND.
writePngContainer :: PngHeader -> Array Int -> Transparency -> Array Int -> Int -> Array Int
writePngContainer hdr palette trns zlibBytes idatChunkSize = STArray.run do
  out <- STArray.new
  -- 8-byte PNG signature
  ST.for 0 8 \i ->
    void (STArray.push (unsafeIdx pngSignature i) out)
  -- IHDR (73 72 68 82)
  let
    ihdrPayload = STArray.run do
      p <- STArray.new
      pushU32BE hdr.width p
      pushU32BE hdr.height p
      void (STArray.push hdr.bitDepth p)
      void (STArray.push (colorTypeCode hdr.colorType) p)
      void (STArray.push 0 p) -- compression method 0
      void (STArray.push 0 p) -- filter method 0
      void (STArray.push (interlaceCode hdr.interlace) p)
      pure p
  writeChunk 73 72 68 82 ihdrPayload 0 13 out

  -- Optional PLTE (80 76 84 69)
  let plteLen = Array.length palette
  if plteLen > 0 then
    writeChunk 80 76 84 69 palette 0 plteLen out
  else
    pure unit

  -- Optional tRNS (116 82 78 83)
  case trns of
    NoTransparency -> pure unit
    TrnsGray g -> do
      let
        payload = STArray.run do
          p <- STArray.new
          pushU16BE g p
          pure p
      writeChunk 116 82 78 83 payload 0 2 out
    TrnsRGB rgb -> do
      let
        payload = STArray.run do
          p <- STArray.new
          pushU16BE rgb.r p
          pushU16BE rgb.g p
          pushU16BE rgb.b p
          pure p
      writeChunk 116 82 78 83 payload 0 6 out
    TrnsIndexed alphas ->
      let
        aLen = Array.length alphas
      in
        if aLen > 0 then
          writeChunk 116 82 78 83 alphas 0 aLen out
        else
          pure unit

  -- IDAT (73 68 65 84), optionally split into multiple chunks
  let zLen = Array.length zlibBytes
  if idatChunkSize <= 0 || zLen <= idatChunkSize then
    writeChunk 73 68 65 84 zlibBytes 0 zLen out
  else do
    offRef <- STRef.new 0
    ST.while ((\o -> o < zLen) <$> STRef.read offRef) do
      off <- STRef.read offRef
      let chunkLen = min idatChunkSize (zLen - off)
      writeChunk 73 68 65 84 zlibBytes off chunkLen out
      void (STRef.write (off + chunkLen) offRef)

  -- IEND (73 69 78 68), 0 bytes
  writeChunk 73 69 78 68 [] 0 0 out
  pure out
