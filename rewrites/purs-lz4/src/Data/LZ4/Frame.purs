module Data.LZ4.Frame
  ( BlockMaxSize(..)
  , FrameOptions
  , FrameInfo
  , defaultFrameOptions
  , blockMaxSizeBytes
  , blockMaxSizeCode
  , lz4FrameMagic
  , compressFrame
  , compressFrameWith
  , compressFrameWithClean
  , decompressFrame
  , decompressFrameWithLimit
  , decompressFrameWithDict
  , decompressFrameWithDictAndLimit
  , inspectFrameHeader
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
import Data.LZ4.Bits (pokeU32LE, pushU32LE, readU32LE, unsafeByteAt)
import Data.LZ4.Block (compressBlockHCSliceInto, compressBlockSliceTo, compressBlockSliceToClean, compressBound, decompressBlockSliceDirect, decompressBlockSliceInto, maxDistance)
import Data.LZ4.Error (LZ4Error(..))
import Data.LZ4.XXHash32 as XXH32
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

-- | Standard LZ4 Frame magic number (0x184D2204 little-endian: 04 22 4D 18).
lz4FrameMagic :: Int
lz4FrameMagic = 0x184D2204

-- | Skippable Frame magic range: 0x184D2A50 .. 0x184D2A5F.
skippableMagicLow :: Int
skippableMagicLow = 0x184D2A50

skippableMagicHigh :: Int
skippableMagicHigh = 0x184D2A5F

-- | High bit (bit 31) marking an uncompressed block in a 4-byte block header.
uncompressedFlag :: Int
uncompressedFlag = -2147483648 -- 0x80000000

-- | Default safety limit on decompressed output (256 MiB).
defaultMaxOutputSize :: Int
defaultMaxOutputSize = 268435456

-- | Valid LZ4 Frame block maximum sizes (BD bits 6..4).
data BlockMaxSize
  = Block64KB
  | Block256KB
  | Block1MB
  | Block4MB

derive instance eqBlockMaxSize :: Eq BlockMaxSize

instance showBlockMaxSize :: Show BlockMaxSize where
  show = case _ of
    Block64KB -> "Block64KB"
    Block256KB -> "Block256KB"
    Block1MB -> "Block1MB"
    Block4MB -> "Block4MB"

blockMaxSizeCode :: BlockMaxSize -> Int
blockMaxSizeCode = case _ of
  Block64KB -> 4
  Block256KB -> 5
  Block1MB -> 6
  Block4MB -> 7

blockMaxSizeBytes :: BlockMaxSize -> Int
blockMaxSizeBytes = case _ of
  Block64KB -> 65536
  Block256KB -> 262144
  Block1MB -> 1048576
  Block4MB -> 4194304

decodeBlockMaxSize :: Int -> Maybe BlockMaxSize
decodeBlockMaxSize = case _ of
  4 -> Just Block64KB
  5 -> Just Block256KB
  6 -> Just Block1MB
  7 -> Just Block4MB
  _ -> Nothing

-- | Configuration options for LZ4 Frame compression.
type FrameOptions =
  { blockMaxSize :: BlockMaxSize
  , blockIndependence :: Boolean
  , blockChecksum :: Boolean
  , contentChecksum :: Boolean
  , contentSize :: Boolean
  , compressionLevel :: Int
  }

-- | Parsed metadata from an LZ4 Frame header.
type FrameInfo =
  { blockMaxSize :: BlockMaxSize
  , blockIndependence :: Boolean
  , blockChecksum :: Boolean
  , contentChecksum :: Boolean
  , contentSize :: Maybe Int
  , dictId :: Maybe Int
  , headerLength :: Int
  }

-- | Default LZ4 Frame options matching official lz4 CLI defaults (-1 -B7 -BI).
defaultFrameOptions :: FrameOptions
defaultFrameOptions =
  { blockMaxSize: Block4MB
  , blockIndependence: true
  , blockChecksum: false
  , contentChecksum: true
  , contentSize: false
  , compressionLevel: 1
  }

-- | Copy `len` masked bytes from immutable `src[start .. start + len - 1]` into `out`.
appendSlice :: forall h. Array Int -> Int -> Int -> STArray h Int -> ST h Unit
appendSlice src start len out = do
  ST.for 0 len \i ->
    void (STArray.push (unsafeByteAt src (start + i) .&. 0xFF) out)
  pure unit

-- | Copy `len` bytes from mutable `src[start .. start + len - 1]` into `out`.
appendSTSlice :: forall h. STArray h Int -> Int -> Int -> STArray h Int -> ST h Unit
appendSTSlice src start len out = do
  ST.for 0 len \i -> do
    b <- unsafePartial (STArrayPartial.peek (start + i) src)
    void (STArray.push b out)
  pure unit

-- | Copy `len` masked bytes from `src[start .. start + len - 1]` into pre-allocated `out[dstStart ..]`.
copySliceTo :: forall h. Array Int -> Int -> Int -> STArray h Int -> Int -> ST h Unit
copySliceTo src start len out dstStart = do
  ST.for 0 len \i ->
    unsafePartial (STArrayPartial.poke (dstStart + i) (unsafeByteAt src (start + i) .&. 0xFF) out)
  pure unit

-- | Compress bytes into a standard LZ4 Frame with default options.
compressFrame :: Array Int -> Array Int
compressFrame = compressFrameWith defaultFrameOptions

-- | Compress bytes into a standard LZ4 Frame with custom options.
compressFrameWith :: FrameOptions -> Array Int -> Array Int
compressFrameWith = compressFrameWithCore false

-- | Compress pre-validated (0..255) bytes into a standard LZ4 Frame with custom options,
-- | using `xxh32Clean` / `xxh32SliceClean` for checksums.
compressFrameWithClean :: FrameOptions -> Array Int -> Array Int
compressFrameWithClean = compressFrameWithCore true

-- | Core LZ4 Frame compressor.
-- | Fast mode (level <= 2) pre-allocates a single frame buffer sized by `compressBound`,
-- | optionally using clean-byte `xxh32Clean` / `xxh32SliceClean` when input bytes are known 0..255.
compressFrameWithCore :: Boolean -> FrameOptions -> Array Int -> Array Int
compressFrameWithCore isClean opts input =
  let
    totalLen = Array.length input
    maxBlkBytes = blockMaxSizeBytes opts.blockMaxSize
  in
    if opts.compressionLevel <= 2 then
      ST.run do
        let numBlks = if totalLen == 0 then 0 else ((totalLen - 1) / maxBlkBytes) + 1
        let maxSingleBlk = min totalLen maxBlkBytes
        let totalCap = 64 + totalLen + numBlks * 16 + (compressBound maxSingleBlk - maxSingleBlk)
        out <- STArray.unsafeThaw (Array.replicate totalCap 0)

        -- 1. Magic Number (4 bytes LE).
        pokeU32LE 0 lz4FrameMagic out

        -- 2. Frame Descriptor (FLG, BD, optional Content Size, HC).
        let
          flg =
            0x40
              .|. (if opts.blockIndependence then 0x20 else 0)
              .|. (if opts.blockChecksum then 0x10 else 0)
              .|. (if opts.contentSize then 0x08 else 0)
              .|. (if opts.contentChecksum then 0x04 else 0)
        let bd = (blockMaxSizeCode opts.blockMaxSize) `shl` 4
        let descLen = if opts.contentSize then 10 else 2
        unsafePartial (STArrayPartial.poke 4 (flg .&. 0xFF) out)
        unsafePartial (STArrayPartial.poke 5 (bd .&. 0xFF) out)
        if opts.contentSize then do
          pokeU32LE 6 totalLen out
          pokeU32LE 10 0 out
        else pure unit
        hcHash <- XXH32.xxh32STSlice 0 out 4 descLen
        unsafePartial (STArrayPartial.poke (4 + descLen) ((hcHash `zshr` 8) .&. 0xFF) out)

        outPosRef <- STRef.new (5 + descLen)
        posRef <- STRef.new 0
        ST.while ((_ < totalLen) <$> STRef.read posRef) do
          pos <- STRef.read posRef
          let blkLen = min maxBlkBytes (totalLen - pos)
          let dictStart = if opts.blockIndependence then pos else max 0 (pos - maxDistance)
          hdrPos <- STRef.read outPosRef
          compLen <-
            if isClean then compressBlockSliceToClean input pos blkLen dictStart out (hdrPos + 4)
            else compressBlockSliceTo input pos blkLen dictStart out (hdrPos + 4)
          if compLen < blkLen then do
            pokeU32LE hdrPos compLen out
            let afterBlk = hdrPos + 4 + compLen
            if opts.blockChecksum then do
              blkCrc <- XXH32.xxh32STSlice 0 out (hdrPos + 4) compLen
              pokeU32LE afterBlk blkCrc out
              _ <- STRef.write (afterBlk + 4) outPosRef
              pure unit
            else do
              _ <- STRef.write afterBlk outPosRef
              pure unit
          else do
            -- Incompressible fallback: overwrite in place starting at `hdrPos` (zero buffer rebuild).
            pokeU32LE hdrPos (blkLen .|. uncompressedFlag) out
            copySliceTo input pos blkLen out (hdrPos + 4)
            let afterBlk = hdrPos + 4 + blkLen
            if opts.blockChecksum then do
              let rawCrc = if isClean then XXH32.xxh32SliceClean 0 input pos blkLen else XXH32.xxh32Slice 0 input pos blkLen
              pokeU32LE afterBlk rawCrc out
              _ <- STRef.write (afterBlk + 4) outPosRef
              pure unit
            else do
              _ <- STRef.write afterBlk outPosRef
              pure unit
          _ <- STRef.write (pos + blkLen) posRef
          pure unit

        endHdrPos <- STRef.read outPosRef
        -- 4. EndMark (4 zero bytes).
        pokeU32LE endHdrPos 0 out
        -- 5. Optional Content Checksum (xxHash32 with seed 0 of uncompressed input).
        finalLen <-
          if opts.contentChecksum then do
            let contentCrc = if isClean then XXH32.xxh32Clean 0 input else XXH32.xxh32 0 input
            pokeU32LE (endHdrPos + 4) contentCrc out
            pure (endHdrPos + 8)
          else
            pure (endHdrPos + 4)

        arr <- STArray.unsafeFreeze out
        pure (Array.slice 0 finalLen arr)
    else
      ST.run do
        out0 <- STArray.new

        -- 1. Magic Number (4 bytes LE).
        pushU32LE lz4FrameMagic out0

        -- 2. Frame Descriptor (FLG, BD, optional Content Size, HC).
        descArr <- STArray.new
        let
          flg =
            0x40
              .|. (if opts.blockIndependence then 0x20 else 0)
              .|. (if opts.blockChecksum then 0x10 else 0)
              .|. (if opts.contentSize then 0x08 else 0)
              .|. (if opts.contentChecksum then 0x04 else 0)
        let bd = (blockMaxSizeCode opts.blockMaxSize) `shl` 4
        _ <- STArray.push flg descArr
        _ <- STArray.push bd descArr
        if opts.contentSize then do
          pushU32LE totalLen descArr
          pushU32LE 0 descArr
        else pure unit

        descFrozen <- STArray.unsafeFreeze descArr
        let hc = (XXH32.xxh32Clean 0 descFrozen `zshr` 8) .&. 0xFF
        ST.for 0 (Array.length descFrozen) \i -> do
          _ <- STArray.push (unsafeByteAt descFrozen i) out0
          pure unit
        _ <- STArray.push hc out0

        -- 3. Data Blocks (HC mode).
        outRef <- STRef.new out0
        posRef <- STRef.new 0
        ST.while ((_ < totalLen) <$> STRef.read posRef) do
          pos <- STRef.read posRef
          let blkLen = min maxBlkBytes (totalLen - pos)
          let dictStart = if opts.blockIndependence then pos else max 0 (pos - maxDistance)
          curOut <- STRef.read outRef
          hdrPosRaw <- STArray.length curOut
          let hdrPos = hdrPosRaw .|. 0
          pushU32LE 0 curOut
          compLen <- compressBlockHCSliceInto opts.compressionLevel input pos blkLen dictStart curOut
          if compLen < blkLen then do
            pokeU32LE hdrPos compLen curOut
            if opts.blockChecksum then do
              blkCrc <- XXH32.xxh32STSlice 0 curOut (hdrPos + 4) compLen
              pushU32LE blkCrc curOut
            else pure unit
          else do
            rebuilt <- STArray.new
            appendSTSlice curOut 0 hdrPos rebuilt
            pushU32LE (blkLen .|. uncompressedFlag) rebuilt
            appendSlice input pos blkLen rebuilt
            if opts.blockChecksum then
              pushU32LE (XXH32.xxh32Slice 0 input pos blkLen) rebuilt
            else pure unit
            void (STRef.write rebuilt outRef)
          _ <- STRef.write (pos + blkLen) posRef
          pure unit

        finalOut <- STRef.read outRef

        -- 4. EndMark (4 zero bytes).
        pushU32LE 0 finalOut

        -- 5. Optional Content Checksum (xxHash32 with seed 0 of uncompressed input).
        if opts.contentChecksum then
          pushU32LE (XXH32.xxh32 0 input) finalOut
        else pure unit

        STArray.unsafeFreeze finalOut

-- | Parse and validate an LZ4 Frame header starting at offset `start` in `input`.
parseHeaderAt :: Array Int -> Int -> Either LZ4Error FrameInfo
parseHeaderAt input start =
  let
    totalLen = Array.length input
  in
    if start + 4 > totalLen then Left (UnexpectedEOF "frame magic")
    else
      let
        magic = readU32LE input start
      in
        if magic /= lz4FrameMagic then Left (InvalidMagic magic)
        else if start + 7 > totalLen then Left (UnexpectedEOF "frame descriptor")
        else
          let
            flg = unsafeByteAt input (start + 4) .&. 0xFF
            bd = unsafeByteAt input (start + 5) .&. 0xFF
            version = (flg `zshr` 6) .&. 0x03
          in
            if version /= 1 then Left (UnsupportedVersion version)
            else if (flg .&. 0x02) /= 0 then Left (ReservedBitsSet "FLG" flg)
            else if (bd .&. 0x8F) /= 0 then Left (ReservedBitsSet "BD" bd)
            else
              let
                bMaxCode = (bd `zshr` 4) .&. 0x07
              in
                case decodeBlockMaxSize bMaxCode of
                  Nothing -> Left (InvalidBlockMaxSize bMaxCode)
                  Just bMax ->
                    let
                      bIndep = (flg .&. 0x20) /= 0
                      bChecksum = (flg .&. 0x10) /= 0
                      hasCSize = (flg .&. 0x08) /= 0
                      hasCChecksum = (flg .&. 0x04) /= 0
                      hasDictId = (flg .&. 0x01) /= 0
                      cSizeLen = if hasCSize then 8 else 0
                      dictIdLen = if hasDictId then 4 else 0
                      hcPos = start + 6 + cSizeLen + dictIdLen
                    in
                      if hcPos >= totalLen then Left (UnexpectedEOF "frame header checksum")
                      else
                        let
                          descStart = start + 4
                          descLen = hcPos - descStart
                          expectedHC = (XXH32.xxh32Slice 0 input descStart descLen `zshr` 8) .&. 0xFF
                          actualHC = unsafeByteAt input hcPos .&. 0xFF
                        in
                          if actualHC /= expectedHC then
                            Left (HeaderChecksumMismatch expectedHC actualHC)
                          else
                            let
                              cSizeRes =
                                if hasCSize then
                                  let
                                    lo = readU32LE input (start + 6)
                                    hi = readU32LE input (start + 10)
                                  in
                                    if hi /= 0 || lo < 0 then Left (UnsupportedContentSize lo hi)
                                    else Right (Just lo)
                                else
                                  Right Nothing
                            in
                              case cSizeRes of
                                Left err -> Left err
                                Right mCSize ->
                                  let
                                    mDictId =
                                      if hasDictId then Just (readU32LE input (start + 6 + cSizeLen))
                                      else Nothing
                                  in
                                    Right
                                      { blockMaxSize: bMax
                                      , blockIndependence: bIndep
                                      , blockChecksum: bChecksum
                                      , contentChecksum: hasCChecksum
                                      , contentSize: mCSize
                                      , dictId: mDictId
                                      , headerLength: (hcPos + 1) - start
                                      }

-- | Inspect and validate the header of an LZ4 Frame at offset 0.
inspectFrameHeader :: Array Int -> Either LZ4Error FrameInfo
inspectFrameHeader input = parseHeaderAt input 0

-- | Decompress one or more concatenated LZ4 Frames (skipping any skippable frames).
decompressFrame :: Array Int -> Either LZ4Error (Array Int)
decompressFrame = decompressFrameWithLimit defaultMaxOutputSize

-- | Decompress LZ4 Frames with a custom total output size limit.
decompressFrameWithLimit :: Int -> Array Int -> Either LZ4Error (Array Int)
decompressFrameWithLimit = decompressFrameWithDictAndLimit []

-- | Decompress LZ4 Frames with an external prefix dictionary (up to 64 KiB tail used).
decompressFrameWithDict :: Array Int -> Array Int -> Either LZ4Error (Array Int)
decompressFrameWithDict dict = decompressFrameWithDictAndLimit dict defaultMaxOutputSize

-- | Zero-push fast path for a single compressed-block LZ4 frame with no external dictionary.
-- | Returns `Nothing` if the stream has multiple blocks, uncompressed/empty blocks, skippable
-- | frames, concatenated frames, or expands past the initial pre-allocated capacity, so the
-- | caller seamlessly falls back to the general streaming decoder.
tryFastSingleBlockFrame :: Int -> Array Int -> Int -> Maybe (Either LZ4Error (Array Int))
tryFastSingleBlockFrame maxTotalOut input totalLen =
  if totalLen < 15 then Nothing
  else if readU32LE input 0 /= lz4FrameMagic then Nothing
  else case parseHeaderAt input 0 of
    Left _ -> Nothing
    Right info ->
      let
        bp = info.headerLength
      in
        if bp + 4 > totalLen then Nothing
        else
          let
            blkHdr = readU32LE input bp
            isUncomp = (blkHdr .&. uncompressedFlag) /= 0
            blkSize = blkHdr .&. 0x7FFFFFFF
            maxBlkBytes = blockMaxSizeBytes info.blockMaxSize
            payloadStart = bp + 4
            afterPayload = payloadStart + blkSize
            blkCrcBytes = if info.blockChecksum then 4 else 0
            afterBlkCrc = afterPayload + blkCrcBytes
            footerBytes = 4 + (if info.contentChecksum then 4 else 0)
          in
            if blkHdr == 0 || isUncomp || blkSize > maxBlkBytes || afterBlkCrc + footerBytes /= totalLen then
              Nothing
            else if readU32LE input afterBlkCrc /= 0 then
              Nothing
            else
              let
                blkCrcErr =
                  if info.blockChecksum then
                    let
                      expectedBlkCRC = readU32LE input afterPayload
                      actualBlkCRC = XXH32.xxh32Slice 0 input payloadStart blkSize
                    in
                      if actualBlkCRC /= expectedBlkCRC then
                        Just (BlockChecksumMismatch expectedBlkCRC actualBlkCRC)
                      else Nothing
                  else Nothing
              in
                case blkCrcErr of
                  Just err -> Just (Left err)
                  Nothing ->
                    let
                      maxThisBlk = min maxBlkBytes maxTotalOut
                      cap0 =
                        case info.contentSize of
                          Just cSize | cSize >= 0 && cSize <= maxThisBlk && cSize <= max 65536 (blkSize * 16) -> cSize
                          _ -> min maxThisBlk (max 4096 (blkSize * 2 + (blkSize `zshr` 1)))
                      res = ST.run do
                        out <- STArray.unsafeThaw (Array.replicate cap0 0)
                        decRes <- decompressBlockSliceDirect input payloadStart blkSize 0 maxThisBlk out 0 cap0
                        case decRes of
                          Left err -> pure (Just (Left err))
                          Right decLen ->
                            if decLen < 0 then pure Nothing
                            else do
                              frozen <- STArray.unsafeFreeze out
                              let arr = if decLen == cap0 then frozen else Array.slice 0 decLen frozen
                              let
                                crcCheck =
                                  if info.contentChecksum then
                                    let
                                      expectedCRC = readU32LE input (afterBlkCrc + 4)
                                      actualCRC = XXH32.xxh32Clean 0 arr
                                    in
                                      if actualCRC /= expectedCRC then
                                        Just (ContentChecksumMismatch expectedCRC actualCRC)
                                      else Nothing
                                  else Nothing
                              case crcCheck of
                                Just err -> pure (Just (Left err))
                                Nothing ->
                                  case info.contentSize of
                                    Just expectedSize | decLen /= expectedSize ->
                                      pure (Just (Left (ContentSizeMismatch expectedSize decLen)))
                                    _ -> pure (Just (Right arr))
                    in
                      res

-- | Decompress LZ4 Frames with an external prefix dictionary and custom output size limit.
decompressFrameWithDictAndLimit :: Array Int -> Int -> Array Int -> Either LZ4Error (Array Int)
decompressFrameWithDictAndLimit dict maxTotalOut input =
  let
    totalLen = Array.length input
  in
    if maxTotalOut < 0 then Left (OutputLimitExceeded 0 maxTotalOut)
    else if totalLen == 0 then Left (UnexpectedEOF "empty frame input")
    else
      let
        fastRes =
          if Array.length dict == 0 then tryFastSingleBlockFrame maxTotalOut input totalLen
          else Nothing
      in
        case fastRes of
          Just done -> done
          Nothing -> decompressFrameStream dict maxTotalOut input totalLen

decompressFrameStream :: Array Int -> Int -> Array Int -> Int -> Either LZ4Error (Array Int)
decompressFrameStream dict maxTotalOut input totalLen = ST.run do
      let dictLen = Array.length dict
      let keptDict = min maxDistance dictLen
      let dictBase = dictLen - keptDict
      out <- STArray.new
      posRef <- STRef.new 0
      errRef <- STRef.new Nothing
      -- Deferred checksum on the final frame so single-frame streams freeze `out`
      -- and run pure zero-ST xxh32Slice directly over the immutable Int32Array.
      pendingCRCActiveRef <- STRef.new false
      pendingCRCStartRef <- STRef.new 0
      pendingCRCLenRef <- STRef.new 0
      pendingCRCExpRef <- STRef.new 0

      ST.while (do
        p <- STRef.read posRef
        e <- STRef.read errRef
        pure (p < totalLen && e == Nothing)
      ) do
        p0 <- STRef.read posRef
        if p0 + 4 > totalLen then do
          _ <- STRef.write (Just (UnexpectedEOF "frame magic")) errRef
          pure unit
        else do
          let magic = readU32LE input p0
          if magic >= skippableMagicLow && magic <= skippableMagicHigh then do
            -- Skippable frame: 4-byte magic + 4-byte LE size + payload.
            if p0 + 8 > totalLen then do
              _ <- STRef.write (Just (UnexpectedEOF "skippable frame size")) errRef
              pure unit
            else do
              let skipSize = readU32LE input (p0 + 4)
              if skipSize < 0 || skipSize > totalLen - (p0 + 8) then do
                _ <- STRef.write (Just (UnexpectedEOF "skippable frame payload")) errRef
                pure unit
              else do
                _ <- STRef.write (p0 + 8 + skipSize) posRef
                pure unit
          else case parseHeaderAt input p0 of
            Left err -> do
              _ <- STRef.write (Just err) errRef
              pure unit
            Right info -> do
              _ <- STRef.write (p0 + info.headerLength) posRef
              let maxBlkBytes = blockMaxSizeBytes info.blockMaxSize
              frameStartOut <- STArray.length out
              frameOutLenRef <- STRef.new 0
              endMarkRef <- STRef.new false

              -- For dependent frames with an external dictionary, maintain a per-frame
              -- history buffer preloaded with the dictionary tail.
              depFrameBuf <- STArray.new
              if keptDict > 0 && not info.blockIndependence then
                appendSlice dict dictBase keptDict depFrameBuf
              else pure unit

              ST.while (do
                done <- STRef.read endMarkRef
                e <- STRef.read errRef
                pure (not done && e == Nothing)
              ) do
                bp <- STRef.read posRef
                if bp + 4 > totalLen then do
                  _ <- STRef.write (Just (UnexpectedEOF "block header")) errRef
                  pure unit
                else do
                  let blkHdr = readU32LE input bp
                  _ <- STRef.write (bp + 4) posRef
                  if blkHdr == 0 then do
                    _ <- STRef.write true endMarkRef
                    pure unit
                  else do
                    let isUncomp = (blkHdr .&. uncompressedFlag) /= 0
                    let blkSize = blkHdr .&. 0x7FFFFFFF
                    let payloadStart = bp + 4
                    if blkSize > maxBlkBytes then do
                      _ <- STRef.write (Just (BlockTooLarge blkSize maxBlkBytes)) errRef
                      pure unit
                    else if blkSize > totalLen - payloadStart then do
                      _ <- STRef.write (Just (UnexpectedEOF "block payload")) errRef
                      pure unit
                    else do
                      let afterPayload = payloadStart + blkSize
                      _ <- STRef.write afterPayload posRef

                      -- Optional block checksum (computed on stored block payload).
                      if info.blockChecksum then do
                        if afterPayload + 4 > totalLen then do
                          _ <- STRef.write (Just (UnexpectedEOF "block checksum")) errRef
                          pure unit
                        else do
                          let expectedBlkCRC = readU32LE input afterPayload
                          _ <- STRef.write (afterPayload + 4) posRef
                          let actualBlkCRC = XXH32.xxh32Slice 0 input payloadStart blkSize
                          if actualBlkCRC /= expectedBlkCRC then do
                            _ <- STRef.write (Just (BlockChecksumMismatch expectedBlkCRC actualBlkCRC)) errRef
                            pure unit
                          else pure unit
                      else pure unit

                      eBlk <- STRef.read errRef
                      if eBlk == Nothing then do
                        curOutTotal <- STArray.length out
                        let remOutBudget = maxTotalOut - curOutTotal
                        if isUncomp then do
                          if blkSize > remOutBudget then do
                            _ <- STRef.write (Just (OutputLimitExceeded (curOutTotal + blkSize) maxTotalOut)) errRef
                            pure unit
                          else do
                            if keptDict > 0 && not info.blockIndependence then do
                              appendSlice input payloadStart blkSize out
                              appendSlice input payloadStart blkSize depFrameBuf
                            else
                              appendSlice input payloadStart blkSize out
                            prevFL <- STRef.read frameOutLenRef
                            _ <- STRef.write (prevFL + blkSize) frameOutLenRef
                            pure unit
                        else do
                          let maxThisBlk = min maxBlkBytes remOutBudget
                          if keptDict == 0 then do
                            let histStart = if info.blockIndependence then curOutTotal else frameStartOut
                            res <- decompressBlockSliceInto input payloadStart blkSize histStart maxThisBlk out
                            case res of
                              Left err -> do
                                _ <- STRef.write (Just err) errRef
                                pure unit
                              Right decLen -> do
                                prevFL <- STRef.read frameOutLenRef
                                _ <- STRef.write (prevFL + decLen) frameOutLenRef
                                pure unit
                          else if info.blockIndependence then do
                            -- Independent block with external dictionary: preload dict per block.
                            blkBuf <- STArray.new
                            appendSlice dict dictBase keptDict blkBuf
                            res <- decompressBlockSliceInto input payloadStart blkSize 0 maxThisBlk blkBuf
                            case res of
                              Left err -> do
                                _ <- STRef.write (Just err) errRef
                                pure unit
                              Right decLen -> do
                                appendSTSlice blkBuf keptDict decLen out
                                prevFL <- STRef.read frameOutLenRef
                                _ <- STRef.write (prevFL + decLen) frameOutLenRef
                                pure unit
                          else do
                            -- Dependent block with external dictionary: decode into per-frame depFrameBuf.
                            prevDepLen <- STArray.length depFrameBuf
                            res <- decompressBlockSliceInto input payloadStart blkSize 0 maxThisBlk depFrameBuf
                            case res of
                              Left err -> do
                                _ <- STRef.write (Just err) errRef
                                pure unit
                              Right decLen -> do
                                appendSTSlice depFrameBuf prevDepLen decLen out
                                prevFL <- STRef.read frameOutLenRef
                                _ <- STRef.write (prevFL + decLen) frameOutLenRef
                                pure unit
                      else pure unit

              -- Validate optional Content Checksum and Content Size after EndMark.
              eAfterBlk <- STRef.read errRef
              if eAfterBlk == Nothing && info.contentChecksum then do
                cp <- STRef.read posRef
                if cp + 4 > totalLen then do
                  _ <- STRef.write (Just (UnexpectedEOF "content checksum")) errRef
                  pure unit
                else do
                  let expectedCRC = readU32LE input cp
                  let nextP = cp + 4
                  _ <- STRef.write nextP posRef
                  frameOutLen <- STRef.read frameOutLenRef
                  if nextP == totalLen then do
                    -- Final frame in stream: defer checksum until after unsafeFreeze.
                    _ <- STRef.write true pendingCRCActiveRef
                    _ <- STRef.write frameStartOut pendingCRCStartRef
                    _ <- STRef.write frameOutLen pendingCRCLenRef
                    _ <- STRef.write expectedCRC pendingCRCExpRef
                    pure unit
                  else do
                    actualCRC <- XXH32.xxh32STSlice 0 out frameStartOut frameOutLen
                    if actualCRC /= expectedCRC then do
                      _ <- STRef.write (Just (ContentChecksumMismatch expectedCRC actualCRC)) errRef
                      pure unit
                    else pure unit
              else pure unit

              eAfterCRC <- STRef.read errRef
              if eAfterCRC == Nothing then do
                case info.contentSize of
                  Nothing -> pure unit
                  Just expectedSize -> do
                    actualSize <- STRef.read frameOutLenRef
                    if actualSize /= expectedSize then do
                      _ <- STRef.write (Just (ContentSizeMismatch expectedSize actualSize)) errRef
                      pure unit
                    else pure unit
              else pure unit

      finalErr <- STRef.read errRef
      case finalErr of
        Just err -> pure (Left err)
        Nothing -> do
          frozen <- STArray.unsafeFreeze out
          hasPendingCRC <- STRef.read pendingCRCActiveRef
          if hasPendingCRC then do
            cStart <- STRef.read pendingCRCStartRef
            cLen <- STRef.read pendingCRCLenRef
            cExp <- STRef.read pendingCRCExpRef
            let actualCRC = XXH32.xxh32SliceClean 0 frozen cStart cLen
            if actualCRC /= cExp then
              pure (Left (ContentChecksumMismatch cExp actualCRC))
            else
              pure (Right frozen)
          else
            pure (Right frozen)
