module Codec.Deflate.Inflate
  ( inflateRaw
  , inflateRawFrom
  , inflateRawBounded
  , inflateRawFromBounded
  ) where

import Prelude

import Codec.Deflate.BitStream (BitReader, alignByte, newBitReader, readBits, readU16LE, readerBytePos, readerRemainingBytes)
import Codec.Deflate.Huffman (HuffTable, HuffTreeKind(..), buildDecodeTable, decodeSymbol, fixedDistTable, fixedLitLenTable)
import Codec.Deflate.Tables (codeLengthOrder, unsafeIdx)
import Codec.Deflate.Types (DeflateError(..))
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), (.^.), shl, zshr)
import Partial.Unsafe (unsafePartial)

indirectFlag :: Int
indirectFlag = 1048576 -- 0x100000

indirectPayloadMask :: Int
indirectPayloadMask = 1048575 -- 0x0FFFFF

-- | Inflate a raw RFC 1951 DEFLATE stream starting at byte 0.
inflateRaw :: Array Int -> Either DeflateError (Array Int)
inflateRaw bytes =
  case inflateRawFrom bytes 0 of
    Left err -> Left err
    Right res -> Right res.bytes

-- | Inflate a raw RFC 1951 DEFLATE stream starting at byte 0, aborting with
-- | `OutputLimitExceeded` as soon as output would exceed `maxBytes`.
inflateRawBounded :: Int -> Array Int -> Either DeflateError (Array Int)
inflateRawBounded maxBytes bytes =
  case inflateRawFromBounded maxBytes bytes 0 of
    Left err -> Left err
    Right res -> Right res.bytes

-- | Inflate a raw RFC 1951 DEFLATE stream starting at `startOffset`,
-- | returning both the decompressed bytes and the aligned byte offset
-- | immediately after the final block (for zlib/gzip trailer parsing).
inflateRawFrom :: Array Int -> Int -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
inflateRawFrom bytes startOffset =
  inflateRawFromWithLimit (-1) bytes startOffset

-- | Bounded variant of `inflateRawFrom` that aborts immediately if output
-- | would exceed `maxBytes` (`maxBytes >= 0`).
inflateRawFromBounded :: Int -> Array Int -> Int -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
inflateRawFromBounded maxBytes bytes startOffset =
  if maxBytes < 0 then
    Left (OutputLimitExceeded { maxBytes, attempted: 0 })
  else
    inflateRawFromWithLimit maxBytes bytes startOffset

-- | Internal worker where `maxBytes < 0` means unbounded and `maxBytes >= 0`
-- | enforces a strict output byte ceiling before any overflowing push.
inflateRawFromWithLimit :: Int -> Array Int -> Int -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
inflateRawFromWithLimit maxBytes bytes startOffset =
  let
    n = Array.length bytes
  in
    if startOffset < 0 || startOffset > n then
      Left (UnexpectedEOF ("inflateRawFrom startOffset out of range: " <> show startOffset))
    else
      ST.run do
        r <- newBitReader bytes startOffset
        out <- STArray.new
        doneRef <- STRef.new false
        errRef <- STRef.new (Right unit :: Either DeflateError Unit)

        ST.while (do
          done <- STRef.read doneRef
          if done then
            pure false
          else do
            err <- STRef.read errRef
            case err of
              Left _ -> pure false
              Right _ -> pure true
        ) do
          hdrRes <- readBits r 3
          case hdrRes of
            Left e -> void (STRef.write (Left e) errRef)
            Right hdr -> do
              let bfinal = hdr .&. 1
              let btype = hdr `zshr` 1
              blockRes <-
                if btype == 0 then
                  decodeStoredBlock maxBytes r out
                else if btype == 1 then
                  decodeHuffmanBlock maxBytes r out fixedLitLenTable fixedDistTable
                else if btype == 2 then
                  decodeDynamicBlock maxBytes r out
                else
                  pure (Left (InvalidBlockType btype))
              case blockRes of
                Left e -> void (STRef.write (Left e) errRef)
                Right _ ->
                  if bfinal == 1 then
                    void (STRef.write true doneRef)
                  else
                    pure unit

        finalErr <- STRef.read errRef
        case finalErr of
          Left e -> pure (Left e)
          Right _ -> do
            alignByte r
            nextOffset <- readerBytePos r
            frozen <- STArray.unsafeFreeze out
            pure (Right { bytes: frozen, nextOffset })

-- | Saturating 32-bit signed addition for error reporting.
saturatingAdd :: Int -> Int -> Int
saturatingAdd a b =
  if b > 2147483647 - a then 2147483647 else a + b

-- | Decode an uncompressed (stored, BTYPE=0) block.
decodeStoredBlock :: forall h. Int -> BitReader h -> STArray h Int -> ST h (Either DeflateError Unit)
decodeStoredBlock maxBytes r out = do
  alignByte r
  lenRes <- readU16LE r
  case lenRes of
    Left e -> pure (Left e)
    Right len -> do
      nlenRes <- readU16LE r
      case nlenRes of
        Left e -> pure (Left e)
        Right nlen ->
          if (len .^. nlen) /= 65535 then
            pure (Left (StoredLengthMismatch len nlen))
          else do
            rem <- readerRemainingBytes r
            if rem < len then
              pure (Left (UnexpectedEOF "stored block payload"))
            else do
              outLen <- STArray.length out
              if maxBytes >= 0 && len > maxBytes - outLen then
                pure (Left (OutputLimitExceeded { maxBytes, attempted: saturatingAdd outLen len }))
              else do
                pos <- readerBytePos r
                let src = r.bytes
                ST.for 0 len \i ->
                  void (STArray.push ((unsafeIdx src (pos + i)) .&. 255) out)
                void (STRef.write (pos + len) r.posRef)
                pure (Right unit)

-- | Decode a dynamic Huffman (BTYPE=2) block header and payload.
decodeDynamicBlock :: forall h. Int -> BitReader h -> STArray h Int -> ST h (Either DeflateError Unit)
decodeDynamicBlock maxBytes r out = do
  hlitRes <- readBits r 5
  case hlitRes of
    Left e -> pure (Left e)
    Right hlitRaw -> do
      hdistRes <- readBits r 5
      case hdistRes of
        Left e -> pure (Left e)
        Right hdistRaw -> do
          hclenRes <- readBits r 4
          case hclenRes of
            Left e -> pure (Left e)
            Right hclenRaw -> do
              let hlit = hlitRaw + 257
              let hdist = hdistRaw + 1
              let hclen = hclenRaw + 4
              if hlit > 286 then
                pure (Left (InvalidHuffmanTree ("HLIT out of range: " <> show hlit)))
              else do
                clLens <- STArray.unsafeThaw (Array.replicate 19 0)
                clErrRef <- STRef.new (Right unit :: Either DeflateError Unit)
                let order = codeLengthOrder
                ST.for 0 hclen \i -> do
                  curErr <- STRef.read clErrRef
                  case curErr of
                    Left _ -> pure unit
                    Right _ -> do
                      bRes <- readBits r 3
                      case bRes of
                        Left e -> void (STRef.write (Left e) clErrRef)
                        Right v -> unsafePartial (STArrayPartial.poke (unsafeIdx order i) v clLens)

                clErr <- STRef.read clErrRef
                case clErr of
                  Left e -> pure (Left e)
                  Right _ -> do
                    clFrozen <- STArray.unsafeFreeze clLens
                    case buildDecodeTable PrecodeTree 7 clFrozen 0 19 of
                      Left e -> pure (Left e)
                      Right precodeTbl -> do
                        let totalLens = hlit + hdist
                        allLens <- STArray.unsafeThaw (Array.replicate totalLens 0)
                        idxRef <- STRef.new 0
                        lensErrRef <- STRef.new (Right unit :: Either DeflateError Unit)

                        ST.while (do
                          idx <- STRef.read idxRef
                          if idx >= totalLens then
                            pure false
                          else do
                            err <- STRef.read lensErrRef
                            case err of
                              Left _ -> pure false
                              Right _ -> pure true
                        ) do
                          symRes <- decodeSymbol r precodeTbl
                          case symRes of
                            Left e -> void (STRef.write (Left e) lensErrRef)
                            Right sym -> do
                              idx <- STRef.read idxRef
                              if sym < 16 then do
                                unsafePartial (STArrayPartial.poke idx sym allLens)
                                void (STRef.write (idx + 1) idxRef)
                              else if sym == 16 then do
                                if idx == 0 then
                                  void (STRef.write (Left (InvalidHuffmanTree "repeat code 16 at index 0")) lensErrRef)
                                else do
                                  exRes <- readBits r 2
                                  case exRes of
                                    Left e -> void (STRef.write (Left e) lensErrRef)
                                    Right ex -> do
                                      let rep = ex + 3
                                      if idx + rep > totalLens then
                                        void (STRef.write (Left (InvalidHuffmanTree "repeat code 16 overflow")) lensErrRef)
                                      else do
                                        prevVal <- unsafePartial (STArrayPartial.peek (idx - 1) allLens)
                                        ST.for 0 rep \k -> unsafePartial (STArrayPartial.poke (idx + k) prevVal allLens)
                                        void (STRef.write (idx + rep) idxRef)
                              else if sym == 17 then do
                                exRes <- readBits r 3
                                case exRes of
                                  Left e -> void (STRef.write (Left e) lensErrRef)
                                  Right ex -> do
                                    let rep = ex + 3
                                    if idx + rep > totalLens then
                                      void (STRef.write (Left (InvalidHuffmanTree "repeat code 17 overflow")) lensErrRef)
                                    else
                                      void (STRef.write (idx + rep) idxRef)
                              else if sym == 18 then do
                                exRes <- readBits r 7
                                case exRes of
                                  Left e -> void (STRef.write (Left e) lensErrRef)
                                  Right ex -> do
                                    let rep = ex + 11
                                    if idx + rep > totalLens then
                                      void (STRef.write (Left (InvalidHuffmanTree "repeat code 18 overflow")) lensErrRef)
                                    else
                                      void (STRef.write (idx + rep) idxRef)
                              else
                                void (STRef.write (Left (InvalidSymbol sym)) lensErrRef)

                        lensErr <- STRef.read lensErrRef
                        case lensErr of
                          Left e -> pure (Left e)
                          Right _ -> do
                            eobLen <- unsafePartial (STArrayPartial.peek 256 allLens)
                            if eobLen == 0 then
                              pure (Left (InvalidHuffmanTree "missing end-of-block symbol 256"))
                            else do
                              allFrozen <- STArray.unsafeFreeze allLens
                              case buildDecodeTable LitLenTree 10 allFrozen 0 hlit of
                                Left e -> pure (Left e)
                                Right litLenTbl ->
                                  case buildDecodeTable DistTree 9 allFrozen hlit hdist of
                                    Left e -> pure (Left e)
                                    Right distTbl ->
                                      decodeHuffmanBlock maxBytes r out litLenTbl distTbl

lookupHuffSecondary :: Array Int -> Int -> Int -> Int -> Int -> Int
lookupHuffSecondary tbl pBits entry buf cnt =
  if cnt <= pBits then
    -4
  else
    let
      subBits = entry .&. 15
      subOffset = (entry .&. indirectPayloadMask) `zshr` 4
      subIdx = (buf `zshr` pBits) .&. ((1 `shl` subBits) - 1)
      subEntry = unsafeIdx tbl (subOffset + subIdx)
    in
      if subEntry == 0 then
        -5
      else if cnt < (subEntry .&. 31) then
        -6
      else
        subEntry

-- | Cold error constructor for negative codes returned by Huffman lookup.
decodeHuffErr :: Int -> Int -> HuffTable -> DeflateError
decodeHuffErr code buf tbl =
  if code == -1 then UnexpectedEOF "decodeSymbol"
  else if code == -2 then InvalidHuffmanCode (buf .&. tbl.primaryMask)
  else if code == -3 then UnexpectedEOF "decodeSymbol primary"
  else if code == -4 then UnexpectedEOF "decodeSymbol secondary prefix"
  else if code == -5 then
    let
      entry = unsafeIdx tbl.table (buf .&. tbl.primaryMask)
      subBits = entry .&. 15
    in
      InvalidHuffmanCode (buf .&. ((1 `shl` (tbl.primaryBits + subBits)) - 1))
  else
    UnexpectedEOF "decodeSymbol secondary"

-- | Fast RLE match copy (distance == 1) with 4x unrolling.
copyMatch1 :: forall h. Int -> Int -> STArray h Int -> ST h Unit
copyMatch1 srcIdx matchLen out = do
  b <- unsafePartial (STArrayPartial.peek srcIdx out)
  let q = matchLen `zshr` 2
  ST.for 0 q \_ -> do
    void (STArray.push b out)
    void (STArray.push b out)
    void (STArray.push b out)
    void (STArray.push b out)
  let rem = matchLen .&. 3
  ST.for 0 rem \_ -> void (STArray.push b out)

-- | Fast non-overlapping or dist >= 4 LZ77 match copy (4x unrolled).
copyMatch4 :: forall h. Int -> Int -> STArray h Int -> ST h Unit
copyMatch4 srcStart matchLen out = do
  let q = matchLen `zshr` 2
  ST.for 0 q \qi -> do
    let k = srcStart + (qi `shl` 2)
    b0 <- unsafePartial (STArrayPartial.peek k out)
    b1 <- unsafePartial (STArrayPartial.peek (k + 1) out)
    b2 <- unsafePartial (STArrayPartial.peek (k + 2) out)
    b3 <- unsafePartial (STArrayPartial.peek (k + 3) out)
    void (STArray.push b0 out)
    void (STArray.push b1 out)
    void (STArray.push b2 out)
    void (STArray.push b3 out)
  let tailStart = srcStart + (q `shl` 2)
  let rem = matchLen .&. 3
  ST.for 0 rem \r -> do
    b <- unsafePartial (STArrayPartial.peek (tailStart + r) out)
    void (STArray.push b out)

-- | Fast overlapping LZ77 match copy (distance 2 or 3) using STArray.Partial.peek.
copyMatchSmall :: forall h. Int -> Int -> STArray h Int -> ST h Unit
copyMatchSmall srcStart matchLen out =
  ST.for 0 matchLen \k -> do
    b <- unsafePartial (STArrayPartial.peek (srcStart + k) out)
    void (STArray.push b out)

-- | Hot inflate symbol-decoding wrapper unpacking the 3 lookup arrays into direct parameters
-- | (8 total params <= 12 direct-effect cap) so `inBytes`, `litTable`, and `distTable` are
-- | all slice-hoisted and `out` is unboxed to `&mut Vec<i32>`.
decodeHuffmanBlock
  :: forall h
   . Int
  -> BitReader h
  -> STArray h Int
  -> HuffTable
  -> HuffTable
  -> ST h (Either DeflateError Unit)
decodeHuffmanBlock maxBytes r out litLenTbl distTbl =
  if litLenTbl.empty then
    pure (Left (InvalidHuffmanCode 0))
  else
    decodeHuffmanLoop maxBytes r.bytes out litLenTbl.table distTbl.table r litLenTbl distTbl

decodeHuffmanLoop
  :: forall h
   . Int
  -> Array Int
  -> STArray h Int
  -> Array Int
  -> Array Int
  -> BitReader h
  -> HuffTable
  -> HuffTable
  -> ST h (Either DeflateError Unit)
decodeHuffmanLoop maxBytes inBytes out litTable distTable r litLenTbl distTbl = do
  let inLen = r.len
  let litMask = litLenTbl.primaryMask
  let litPBits = litLenTbl.primaryBits
  let distMask = distTbl.primaryMask
  let distPBits = distTbl.primaryBits
  let distEmpty = distTbl.empty
  initPos <- STRef.read r.posRef
  initBuf <- STRef.read r.bufRef
  initCnt <- STRef.read r.cntRef
  initLenRaw <- STArray.length out
  let initLen = initLenRaw .|. 0

  posRef <- STRef.new initPos
  bufRef <- STRef.new initBuf
  cntRef <- STRef.new initCnt
  outLenRef <- STRef.new initLen
  doneRef <- STRef.new false
  errRef <- STRef.new (Right unit :: Either DeflateError Unit)

  ST.while (not <$> STRef.read doneRef) do
    c0 <- STRef.read cntRef
    if c0 < 16 then do
      p0 <- STRef.read posRef
      if p0 < inLen then do
        b0 <- STRef.read bufRef
        let b1 = b0 .|. (((unsafeIdx inBytes p0) .&. 255) `shl` c0)
        let c1 = c0 + 8
        let p1 = p0 + 1
        if p1 < inLen then do
          _ <- STRef.write (b1 .|. (((unsafeIdx inBytes p1) .&. 255) `shl` c1)) bufRef
          _ <- STRef.write (c1 + 8) cntRef
          _ <- STRef.write (p1 + 1) posRef
          pure unit
        else do
          _ <- STRef.write b1 bufRef
          _ <- STRef.write c1 cntRef
          _ <- STRef.write p1 posRef
          pure unit
      else pure unit
    else pure unit
    buf0 <- STRef.read bufRef
    cnt0 <- STRef.read cntRef
    -- Inline primary lit/len lookup over hoisted `litTable`
    let
      res =
        if cnt0 == 0 then -1
        else
          let
            entry = unsafeIdx litTable (buf0 .&. litMask)
          in
            if entry == 0 then -2
            else if (entry .&. indirectFlag) == 0 then
              if cnt0 < (entry .&. 31) then -3 else entry
            else
              lookupHuffSecondary litTable litPBits entry buf0 cnt0
    if res < 0 then do
      _ <- STRef.write (Left (decodeHuffErr res buf0 litLenTbl)) errRef
      _ <- STRef.write true doneRef
      pure unit
    else do
      let codeLen = res .&. 31
      let sym = res `zshr` 5
      let b1 = buf0 `zshr` codeLen
      let c1 = cnt0 - codeLen
      _ <- STRef.write b1 bufRef
      _ <- STRef.write c1 cntRef
      if sym < 256 then do
        outLen <- STRef.read outLenRef
        if maxBytes >= 0 && outLen >= maxBytes then do
          _ <- STRef.write (Left (OutputLimitExceeded { maxBytes, attempted: saturatingAdd outLen 1 })) errRef
          _ <- STRef.write true doneRef
          pure unit
        else do
          _ <- STArray.push sym out
          _ <- STRef.write (outLen + 1) outLenRef
          pure unit
      else if sym == 256 then do
        _ <- STRef.write true doneRef
        pure unit
      else if sym <= 285 then do
        let lenIdx = sym - 257
        let lExtra = if lenIdx < 8 || lenIdx == 28 then 0 else (lenIdx - 4) `zshr` 2
        if lExtra > 0 && c1 < lExtra then do
          p0 <- STRef.read posRef
          if p0 < inLen then do
            _ <- STRef.write (b1 .|. (((unsafeIdx inBytes p0) .&. 255) `shl` c1)) bufRef
            _ <- STRef.write (c1 + 8) cntRef
            _ <- STRef.write (p0 + 1) posRef
            pure unit
          else pure unit
        else pure unit
        cL <- STRef.read cntRef
        if cL < lExtra then do
          _ <- STRef.write (Left (UnexpectedEOF "readBits")) errRef
          _ <- STRef.write true doneRef
          pure unit
        else do
          bL <- STRef.read bufRef
          let exLen = if lExtra > 0 then bL .&. ((1 `shl` lExtra) - 1) else 0
          let bM = if lExtra > 0 then bL `zshr` lExtra else bL
          let cM = cL - lExtra
          let lBase = if lenIdx < 8 then lenIdx + 3 else if lenIdx == 28 then 258 else ((4 + (lenIdx .&. 3)) `shl` lExtra) + 3
          let matchLen = lBase + exLen
          if distEmpty then do
            _ <- STRef.write bM bufRef
            _ <- STRef.write cM cntRef
            _ <- STRef.write (Left (InvalidHuffmanCode 0)) errRef
            _ <- STRef.write true doneRef
            pure unit
          else do
            if cM < 16 then do
              p0 <- STRef.read posRef
              if p0 < inLen then do
                let bD1 = bM .|. (((unsafeIdx inBytes p0) .&. 255) `shl` cM)
                let cD1 = cM + 8
                let pD1 = p0 + 1
                if pD1 < inLen then do
                  _ <- STRef.write (bD1 .|. (((unsafeIdx inBytes pD1) .&. 255) `shl` cD1)) bufRef
                  _ <- STRef.write (cD1 + 8) cntRef
                  _ <- STRef.write (pD1 + 1) posRef
                  pure unit
                else do
                  _ <- STRef.write bD1 bufRef
                  _ <- STRef.write cD1 cntRef
                  _ <- STRef.write pD1 posRef
                  pure unit
              else do
                _ <- STRef.write bM bufRef
                _ <- STRef.write cM cntRef
                pure unit
            else do
              _ <- STRef.write bM bufRef
              _ <- STRef.write cM cntRef
              pure unit
            bD0 <- STRef.read bufRef
            cD0 <- STRef.read cntRef
            -- Inline primary distance lookup over hoisted `distTable`
            let
              dRes =
                if cD0 == 0 then -1
                else
                  let
                    entry = unsafeIdx distTable (bD0 .&. distMask)
                  in
                    if entry == 0 then -2
                    else if (entry .&. indirectFlag) == 0 then
                      if cD0 < (entry .&. 31) then -3 else entry
                    else
                      lookupHuffSecondary distTable distPBits entry bD0 cD0
            if dRes < 0 then do
              _ <- STRef.write (Left (decodeHuffErr dRes bD0 distTbl)) errRef
              _ <- STRef.write true doneRef
              pure unit
            else do
              let dCodeLen = dRes .&. 31
              let dSym = dRes `zshr` 5
              let bE0 = bD0 `zshr` dCodeLen
              let cE0 = cD0 - dCodeLen
              if dSym >= 30 then do
                _ <- STRef.write bE0 bufRef
                _ <- STRef.write cE0 cntRef
                _ <- STRef.write (Left (InvalidDistance dSym 0)) errRef
                _ <- STRef.write true doneRef
                pure unit
              else do
                let dExtra = if dSym < 4 then 0 else (dSym - 2) `zshr` 1
                if dExtra > 0 && cE0 < dExtra then do
                  p0 <- STRef.read posRef
                  if p0 < inLen then do
                    let bE1 = bE0 .|. (((unsafeIdx inBytes p0) .&. 255) `shl` cE0)
                    let cE1 = cE0 + 8
                    let pE1 = p0 + 1
                    if cE1 < dExtra && pE1 < inLen then do
                      _ <- STRef.write (bE1 .|. (((unsafeIdx inBytes pE1) .&. 255) `shl` cE1)) bufRef
                      _ <- STRef.write (cE1 + 8) cntRef
                      _ <- STRef.write (pE1 + 1) posRef
                      pure unit
                    else do
                      _ <- STRef.write bE1 bufRef
                      _ <- STRef.write cE1 cntRef
                      _ <- STRef.write pE1 posRef
                      pure unit
                  else do
                    _ <- STRef.write bE0 bufRef
                    _ <- STRef.write cE0 cntRef
                    pure unit
                else do
                  _ <- STRef.write bE0 bufRef
                  _ <- STRef.write cE0 cntRef
                  pure unit
                cE <- STRef.read cntRef
                if cE < dExtra then do
                  _ <- STRef.write (Left (UnexpectedEOF "readBits")) errRef
                  _ <- STRef.write true doneRef
                  pure unit
                else do
                  bE <- STRef.read bufRef
                  let exDist = if dExtra > 0 then bE .&. ((1 `shl` dExtra) - 1) else 0
                  _ <- STRef.write (if dExtra > 0 then bE `zshr` dExtra else bE) bufRef
                  _ <- STRef.write (cE - dExtra) cntRef
                  let dBase = if dSym < 4 then dSym + 1 else ((2 + (dSym .&. 1)) `shl` dExtra) + 1
                  let dist = dBase + exDist
                  outLen <- STRef.read outLenRef
                  if dist <= 0 || dist > outLen then do
                    _ <- STRef.write (Left (InvalidDistance dist outLen)) errRef
                    _ <- STRef.write true doneRef
                    pure unit
                  else if maxBytes >= 0 && matchLen > maxBytes - outLen then do
                    _ <- STRef.write (Left (OutputLimitExceeded { maxBytes, attempted: saturatingAdd outLen matchLen })) errRef
                    _ <- STRef.write true doneRef
                    pure unit
                  else do
                    if dist == 1 then
                      copyMatch1 (outLen - 1) matchLen out
                    else if dist >= 4 then
                      copyMatch4 (outLen - dist) matchLen out
                    else
                      copyMatchSmall (outLen - dist) matchLen out
                    _ <- STRef.write (outLen + matchLen) outLenRef
                    pure unit
      else do
        _ <- STRef.write (Left (InvalidSymbol sym)) errRef
        _ <- STRef.write true doneRef
        pure unit

  finalPos <- STRef.read posRef
  finalBuf <- STRef.read bufRef
  finalCnt <- STRef.read cntRef
  void (STRef.write finalPos r.posRef)
  void (STRef.write finalBuf r.bufRef)
  void (STRef.write finalCnt r.cntRef)
  STRef.read errRef
