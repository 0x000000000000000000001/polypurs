module Codec.Deflate.Inflate
  ( inflateRaw
  , inflateRawFrom
  , inflateRawFromHint
  ) where

import Prelude

import Codec.Deflate.BitStream (BitReader, alignByte, newBitReader, readBits, readU16LE, readerBytePos, readerRemainingBytes, refillBits)
import Codec.Deflate.Huffman (HuffTable, HuffTreeKind(..), buildDecodeTable, buildFastDecodeTable, decodeSymbol, fixedDistFastTable, fixedLitLenFastTable)
import Codec.Deflate.Tables (codeLengthOrder, unsafeIdx)
import Codec.Deflate.Types (DeflateError(..))
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), (.^.), shl, zshr)
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)

indirectFlag :: Int
indirectFlag = 1048576 -- 0x100000

indirectPayloadMask :: Int
indirectPayloadMask = 1048575 -- 0x0FFFFF

distIndirectFlag :: Int
distIndirectFlag = 33554432 -- 0x2000000

distIndirectPayloadMask :: Int
distIndirectPayloadMask = 33554431 -- 0x1FFFFFF

-- | Inflate a raw RFC 1951 DEFLATE stream starting at byte 0.
inflateRaw :: Array Int -> Either DeflateError (Array Int)
inflateRaw bytes =
  case inflateRawFromHint 0 bytes 0 of
    Left err -> Left err
    Right res -> Right res.bytes

-- | Inflate a raw RFC 1951 DEFLATE stream starting at `startOffset`,
-- | returning both the decompressed bytes and the aligned byte offset
-- | immediately after the final block (for zlib/gzip trailer parsing).
inflateRawFrom :: Array Int -> Int -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
inflateRawFrom bytes startOffset = inflateRawFromHint 0 bytes startOffset

-- | Inflate a raw RFC 1951 DEFLATE stream with an optional uncompressed size hint
-- | (e.g. gzip ISIZE). Uses a zero-push pre-allocated fast path and falls back
-- | seamlessly to dynamic growth if output exceeds the initial capacity.
inflateRawFromHint :: Int -> Array Int -> Int -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
inflateRawFromHint sizeHint bytes startOffset =
  let
    n = Array.length bytes
  in
    if startOffset < 0 || startOffset > n then
      Left (UnexpectedEOF ("inflateRawFrom startOffset out of range: " <> show startOffset))
    else
      case inflateRawDirect sizeHint bytes startOffset n of
        Just res -> res
        Nothing -> inflateRawDyn bytes startOffset

-- | Pre-allocated zero-push inflate fast path. Returns `Nothing` if the output
-- | exceeds initial capacity `outCap` so the caller falls back to `inflateRawDyn`.
inflateRawDirect :: Int -> Array Int -> Int -> Int -> Maybe (Either DeflateError { bytes :: Array Int, nextOffset :: Int })
inflateRawDirect sizeHint bytes startOffset n =
  let
    rem = n - startOffset
    est =
      if sizeHint > 0 then sizeHint + 16
      else
        let e0 = rem * 4 + 16
        in if e0 < 4096 then 4096 else if e0 > 4194304 then 4194304 else e0
  in
    ST.run do
      r <- newBitReader bytes startOffset
      out <- STArray.unsafeThaw (Array.replicate est 0)
      outLenRef <- STRef.new 0
      doneRef <- STRef.new false
      growRef <- STRef.new false
      errRef <- STRef.new (Right unit :: Either DeflateError Unit)

      ST.while (do
        done <- STRef.read doneRef
        if done then pure false
        else do
          g <- STRef.read growRef
          if g then pure false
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
                decodeStoredBlockDirect r out outLenRef est
              else if btype == 1 then
                decodeHuffmanBlockDirect r out outLenRef est fixedLitLenFastTable fixedDistFastTable
              else if btype == 2 then
                decodeDynamicBlockDirect r out outLenRef est
              else
                pure (Left (InvalidBlockType btype))
            case blockRes of
              Left e -> void (STRef.write (Left e) errRef)
              Right ok ->
                if not ok then
                  void (STRef.write true growRef)
                else if bfinal == 1 then
                  void (STRef.write true doneRef)
                else
                  pure unit

      needGrow <- STRef.read growRef
      if needGrow then
        pure Nothing
      else do
        finalErr <- STRef.read errRef
        case finalErr of
          Left e -> pure (Just (Left e))
          Right _ -> do
            alignByte r
            nextOffset <- readerBytePos r
            finalLen <- STRef.read outLenRef
            frozen <- STArray.unsafeFreeze out
            let outArr = if finalLen == est then frozen else Array.slice 0 finalLen frozen
            pure (Just (Right { bytes: outArr, nextOffset }))

-- | Decode an uncompressed (stored, BTYPE=0) block directly into pre-allocated `out`.
decodeStoredBlockDirect :: forall h. BitReader h -> STArray h Int -> STRef h Int -> Int -> ST h (Either DeflateError Boolean)
decodeStoredBlockDirect r out outLenRef outCap = do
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
              outLen <- STRef.read outLenRef
              if outLen + len > outCap then
                pure (Right false)
              else do
                pos <- readerBytePos r
                let src = r.bytes
                ST.for 0 len \i ->
                  unsafePartial (STArrayPartial.poke (outLen + i) ((unsafeIdx src (pos + i)) .&. 255) out)
                void (STRef.write (pos + len) r.posRef)
                void (STRef.write (outLen + len) outLenRef)
                pure (Right true)

-- | Shared RFC 1951 dynamic block header parser producing (hlit, hdist, allLens).
parseDynamicHeader :: forall h. BitReader h -> ST h (Either DeflateError { hlit :: Int, hdist :: Int, allLens :: Array Int })
parseDynamicHeader r = do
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
                              pure (Right { hlit, hdist, allLens: allFrozen })

-- | Compact match-copy helpers (out-only STArray params so they compile to tiny
-- | __stb routines with copy_within / 8-byte copy_nonoverlapping / .fill).
copyMatch8Direct :: forall h. Int -> Int -> Int -> STArray h Int -> ST h Unit
copyMatch8Direct srcIdx dstIdx matchLen out = do
  let q8 = (matchLen + 7) `zshr` 3
  ST.for 0 q8 \qi -> do
    let off = qi `shl` 3
    let si = srcIdx + off
    let di = dstIdx + off
    x0 <- unsafePartial (STArrayPartial.peek si out)
    x1 <- unsafePartial (STArrayPartial.peek (si + 1) out)
    x2 <- unsafePartial (STArrayPartial.peek (si + 2) out)
    x3 <- unsafePartial (STArrayPartial.peek (si + 3) out)
    x4 <- unsafePartial (STArrayPartial.peek (si + 4) out)
    x5 <- unsafePartial (STArrayPartial.peek (si + 5) out)
    x6 <- unsafePartial (STArrayPartial.peek (si + 6) out)
    x7 <- unsafePartial (STArrayPartial.peek (si + 7) out)
    unsafePartial (STArrayPartial.poke di x0 out)
    unsafePartial (STArrayPartial.poke (di + 1) x1 out)
    unsafePartial (STArrayPartial.poke (di + 2) x2 out)
    unsafePartial (STArrayPartial.poke (di + 3) x3 out)
    unsafePartial (STArrayPartial.poke (di + 4) x4 out)
    unsafePartial (STArrayPartial.poke (di + 5) x5 out)
    unsafePartial (STArrayPartial.poke (di + 6) x6 out)
    unsafePartial (STArrayPartial.poke (di + 7) x7 out)

copyMatch1Direct :: forall h. Int -> Int -> Int -> STArray h Int -> ST h Unit
copyMatch1Direct srcIdx dstIdx matchLen out = do
  b <- unsafePartial (STArrayPartial.peek srcIdx out)
  ST.for 0 matchLen \k ->
    unsafePartial (STArrayPartial.poke (dstIdx + k) b out)

copyMatchSmallDirect :: forall h. Int -> Int -> Int -> STArray h Int -> ST h Unit
copyMatchSmallDirect srcIdx dstIdx matchLen out =
  ST.for 0 matchLen \k -> do
    b <- unsafePartial (STArrayPartial.peek (srcIdx + k) out)
    unsafePartial (STArrayPartial.poke (dstIdx + k) b out)

decodeDynamicBlockDirect :: forall h. BitReader h -> STArray h Int -> STRef h Int -> Int -> ST h (Either DeflateError Boolean)
decodeDynamicBlockDirect r out outLenRef outCap = do
  hdrRes <- parseDynamicHeader r
  case hdrRes of
    Left e -> pure (Left e)
    Right hdr ->
      case buildFastDecodeTable LitLenTree 10 hdr.allLens 0 hdr.hlit of
        Left e -> pure (Left e)
        Right litLenTbl ->
          case buildFastDecodeTable DistTree 9 hdr.allLens hdr.hlit hdr.hdist of
            Left e -> pure (Left e)
            Right distTbl ->
              decodeHuffmanBlockDirect r out outLenRef outCap litLenTbl distTbl

decodeHuffmanBlockDirect
  :: forall h
   . BitReader h
  -> STArray h Int
  -> STRef h Int
  -> Int
  -> HuffTable
  -> HuffTable
  -> ST h (Either DeflateError Boolean)
decodeHuffmanBlockDirect r out outLenRef outCap litLenTbl distTbl =
  if litLenTbl.empty then
    pure (Left (InvalidHuffmanCode 0))
  else do
    done <- decodeHuffmanFast r.bytes out litLenTbl.table distTbl.table r distTbl.empty outLenRef outCap
    if done then
      pure (Right true)
    else
      decodeHuffmanTail r out outLenRef outCap litLenTbl distTbl

-- | Compact hot-loop Huffman decoder writing directly via `STArrayPartial.poke`.
-- | Single-clause `ST.while (p <= fastInLimit)` guarantees BCE-free input reads;
-- | delegates match copies to compact helpers so codegen stays small and fast.
-- | Returns `true` if EOB was reached, `false` to hand off to `decodeHuffmanTail`.
decodeHuffmanFast
  :: forall h
   . Array Int
  -> STArray h Int
  -> Array Int
  -> Array Int
  -> BitReader h
  -> Boolean
  -> STRef h Int
  -> Int
  -> ST h Boolean
decodeHuffmanFast inBytes out litTable distTable r distEmpty outLenRef outCap = do
  let fastInLimit = r.len - 8
  let fastOutLimit = outCap - 266
  if fastInLimit < 0 || fastOutLimit < 0 then
    pure false
  else do
    initPos <- STRef.read r.posRef
    initBuf <- STRef.read r.bufRef
    initCnt <- STRef.read r.cntRef
    initOut <- STRef.read outLenRef

    posRef <- STRef.new initPos
    bufRef <- STRef.new initBuf
    cntRef <- STRef.new initCnt
    outRef <- STRef.new initOut
    -- 0 = EOB done, 1 = normal loop, 2 = early handoff already saved
    stateRef <- STRef.new 1

    ST.while ((_ <= fastInLimit) <$> STRef.read posRef) do
      savePos <- STRef.read posRef
      ol <- STRef.read outRef
      if ol > fastOutLimit then do
        curBuf <- STRef.read bufRef
        curCnt <- STRef.read cntRef
        _ <- STRef.write savePos r.posRef
        _ <- STRef.write curBuf r.bufRef
        _ <- STRef.write curCnt r.cntRef
        _ <- STRef.write ol outLenRef
        _ <- STRef.write 2 stateRef
        _ <- STRef.write (fastInLimit + 1) posRef
        pure unit
      else do
        saveBuf <- STRef.read bufRef
        saveCnt <- STRef.read cntRef
        let
          needRefill1 = saveCnt < 16
          w16 =
            if needRefill1 then
              ((unsafeIdx inBytes savePos) .&. 255)
                .|. (((unsafeIdx inBytes (savePos + 1)) .&. 255) `shl` 8)
            else 0
          b0 = if needRefill1 then saveBuf .|. (w16 `shl` saveCnt) else saveBuf
          c0 = if needRefill1 then saveCnt + 16 else saveCnt
          p0 = if needRefill1 then savePos + 2 else savePos
          rawEntry = unsafeIdx litTable (b0 .&. 1023)
          entry =
            if (rawEntry .&. indirectFlag) == 0 then rawEntry
            else
              let
                subBits = rawEntry .&. 15
                subOff = (rawEntry .&. indirectPayloadMask) `zshr` 4
              in
                unsafeIdx litTable (subOff + ((b0 `zshr` 10) .&. ((1 `shl` subBits) - 1)))

        if entry == 0 then do
          _ <- STRef.write savePos r.posRef
          _ <- STRef.write saveBuf r.bufRef
          _ <- STRef.write saveCnt r.cntRef
          _ <- STRef.write ol outLenRef
          _ <- STRef.write 2 stateRef
          _ <- STRef.write (fastInLimit + 1) posRef
          pure unit
        else if entry < 8192 then do
          let codeLen = entry .&. 31
          unsafePartial (STArrayPartial.poke ol ((entry `zshr` 5) .&. 255) out)
          _ <- STRef.write (ol + 1) outRef
          _ <- STRef.write (b0 `zshr` codeLen) bufRef
          _ <- STRef.write (c0 - codeLen) cntRef
          _ <- STRef.write p0 posRef
          pure unit
        else if (entry .&. 524288) /= 0 then do
          let codeLen = entry .&. 31
          let lExtra = (entry `zshr` 5) .&. 7
          let lBase = (entry `zshr` 8) .&. 511
          let b1 = b0 `zshr` codeLen
          let c1 = c0 - codeLen
          let
            needL = lExtra > 0 && c1 < lExtra
            bL = if needL then b1 .|. (((unsafeIdx inBytes p0) .&. 255) `shl` c1) else b1
            cL = if needL then c1 + 8 else c1
            pL = if needL then p0 + 1 else p0
            exLen = if lExtra > 0 then bL .&. ((1 `shl` lExtra) - 1) else 0
            matchLen = lBase + exLen
            bM = if lExtra > 0 then bL `zshr` lExtra else bL
            cM = cL - lExtra
          if distEmpty then do
            _ <- STRef.write savePos r.posRef
            _ <- STRef.write saveBuf r.bufRef
            _ <- STRef.write saveCnt r.cntRef
            _ <- STRef.write ol outLenRef
            _ <- STRef.write 2 stateRef
            _ <- STRef.write (fastInLimit + 1) posRef
            pure unit
          else do
            let
              needD = cM < 16
              d16 =
                if needD then
                  ((unsafeIdx inBytes pL) .&. 255)
                    .|. (((unsafeIdx inBytes (pL + 1)) .&. 255) `shl` 8)
                else 0
              bD0 = if needD then bM .|. (d16 `shl` cM) else bM
              cD0 = if needD then cM + 16 else cM
              pD0 = if needD then pL + 2 else pL
              rawD = unsafeIdx distTable (bD0 .&. 511)
              dEntry =
                if (rawD .&. distIndirectFlag) == 0 then rawD
                else
                  let
                    subBits = rawD .&. 15
                    subOff = (rawD .&. distIndirectPayloadMask) `zshr` 4
                  in
                    unsafeIdx distTable (subOff + ((bD0 `zshr` 9) .&. ((1 `shl` subBits) - 1)))
            if dEntry == 0 || (dEntry .&. 16777216) /= 0 then do
              _ <- STRef.write savePos r.posRef
              _ <- STRef.write saveBuf r.bufRef
              _ <- STRef.write saveCnt r.cntRef
              _ <- STRef.write ol outLenRef
              _ <- STRef.write 2 stateRef
              _ <- STRef.write (fastInLimit + 1) posRef
              pure unit
            else do
              let dCodeLen = dEntry .&. 31
              let dExtra = (dEntry `zshr` 5) .&. 15
              let dBase = dEntry `zshr` 9
              let bE0 = bD0 `zshr` dCodeLen
              let cE0 = cD0 - dCodeLen
              let
                needE1 = dExtra > 0 && cE0 < dExtra
                bE1 = if needE1 then bE0 .|. (((unsafeIdx inBytes pD0) .&. 255) `shl` cE0) else bE0
                cE1 = if needE1 then cE0 + 8 else cE0
                pE1 = if needE1 then pD0 + 1 else pD0
                needE2 = needE1 && cE1 < dExtra
                bE = if needE2 then bE1 .|. (((unsafeIdx inBytes pE1) .&. 255) `shl` cE1) else bE1
                cE = if needE2 then cE1 + 8 else cE1
                pE = if needE2 then pE1 + 1 else pE1
                exDist = if dExtra > 0 then bE .&. ((1 `shl` dExtra) - 1) else 0
                dist = dBase + exDist
              if dist <= 0 || dist > ol then do
                _ <- STRef.write savePos r.posRef
                _ <- STRef.write saveBuf r.bufRef
                _ <- STRef.write saveCnt r.cntRef
                _ <- STRef.write ol outLenRef
                _ <- STRef.write 2 stateRef
                _ <- STRef.write (fastInLimit + 1) posRef
                pure unit
              else do
                let matchSrc = ol - dist
                if dist >= 8 then
                  copyMatch8Direct matchSrc ol matchLen out
                else if dist == 1 then
                  copyMatch1Direct (ol - 1) ol matchLen out
                else
                  copyMatchSmallDirect matchSrc ol matchLen out
                _ <- STRef.write (ol + matchLen) outRef
                _ <- STRef.write (if dExtra > 0 then bE `zshr` dExtra else bE) bufRef
                _ <- STRef.write (cE - dExtra) cntRef
                _ <- STRef.write pE posRef
                pure unit
        else if entry < 16384 then do
          let codeLen = entry .&. 31
          _ <- STRef.write p0 r.posRef
          _ <- STRef.write (b0 `zshr` codeLen) r.bufRef
          _ <- STRef.write (c0 - codeLen) r.cntRef
          _ <- STRef.write ol outLenRef
          _ <- STRef.write 0 stateRef
          _ <- STRef.write (fastInLimit + 1) posRef
          pure unit
        else do
          _ <- STRef.write savePos r.posRef
          _ <- STRef.write saveBuf r.bufRef
          _ <- STRef.write saveCnt r.cntRef
          _ <- STRef.write ol outLenRef
          _ <- STRef.write 2 stateRef
          _ <- STRef.write (fastInLimit + 1) posRef
          pure unit

    st <- STRef.read stateRef
    if st == 0 then
      pure true
    else do
      if st == 1 then do
        fp <- STRef.read posRef
        fb <- STRef.read bufRef
        fc <- STRef.read cntRef
        fo <- STRef.read outRef
        _ <- STRef.write fp r.posRef
        _ <- STRef.write fb r.bufRef
        _ <- STRef.write fc r.cntRef
        _ <- STRef.write fo outLenRef
        pure unit
      else pure unit
      pure false

-- | Cold single-symbol fast-table decoder with full EOF/error checks (used by
-- | `decodeHuffmanTail` and `inflateRawDyn`).
decodeFastEntry :: forall h. BitReader h -> HuffTable -> Boolean -> ST h (Either DeflateError Int)
decodeFastEntry r tbl isDist =
  if tbl.empty then
    pure (Left (InvalidHuffmanCode 0))
  else do
    refillBits r tbl.maxLen
    cnt <- STRef.read r.cntRef
    if cnt == 0 then
      pure (Left (UnexpectedEOF "decodeSymbol"))
    else do
      buf <- STRef.read r.bufRef
      let indFlag = if isDist then distIndirectFlag else indirectFlag
      let indMask = if isDist then distIndirectPayloadMask else indirectPayloadMask
      let entry = unsafeIdx tbl.table (buf .&. tbl.primaryMask)
      if entry == 0 then
        pure (Left (InvalidHuffmanCode (buf .&. tbl.primaryMask)))
      else if (entry .&. indFlag) == 0 then do
        let len = entry .&. 31
        if cnt < len then
          pure (Left (UnexpectedEOF "decodeSymbol primary"))
        else do
          void (STRef.write (buf `zshr` len) r.bufRef)
          void (STRef.write (cnt - len) r.cntRef)
          pure (Right entry)
      else if cnt <= tbl.primaryBits then
        pure (Left (UnexpectedEOF "decodeSymbol secondary prefix"))
      else do
        let subBits = entry .&. 15
        let subOff = (entry .&. indMask) `zshr` 4
        let subIdx = (buf `zshr` tbl.primaryBits) .&. ((1 `shl` subBits) - 1)
        let subEntry = unsafeIdx tbl.table (subOff + subIdx)
        if subEntry == 0 then
          pure (Left (InvalidHuffmanCode (buf .&. ((1 `shl` (tbl.primaryBits + subBits)) - 1))))
        else do
          let len = subEntry .&. 31
          if cnt < len then
            pure (Left (UnexpectedEOF "decodeSymbol secondary"))
          else do
            void (STRef.write (buf `zshr` len) r.bufRef)
            void (STRef.write (cnt - len) r.cntRef)
            pure (Right subEntry)

-- | Cold tail & error-reporting decoder for the final <= 8 bytes or `outCap` boundary.
decodeHuffmanTail
  :: forall h
   . BitReader h
  -> STArray h Int
  -> STRef h Int
  -> Int
  -> HuffTable
  -> HuffTable
  -> ST h (Either DeflateError Boolean)
decodeHuffmanTail r out outLenRef outCap litLenTbl distTbl = do
  doneRef <- STRef.new false
  growRef <- STRef.new false
  errRef <- STRef.new (Right unit :: Either DeflateError Unit)

  ST.while (do
    done <- STRef.read doneRef
    if done then pure false
    else do
      g <- STRef.read growRef
      if g then pure false
      else do
        e <- STRef.read errRef
        case e of
          Left _ -> pure false
          Right _ -> pure true
  ) do
    eRes <- decodeFastEntry r litLenTbl false
    case eRes of
      Left e -> void (STRef.write (Left e) errRef)
      Right entry ->
        if entry < 8192 then do
          ol <- STRef.read outLenRef
          if ol >= outCap then
            void (STRef.write true growRef)
          else do
            unsafePartial (STArrayPartial.poke ol ((entry `zshr` 5) .&. 255) out)
            void (STRef.write (ol + 1) outLenRef)
        else if entry < 16384 then
          void (STRef.write true doneRef)
        else if (entry .&. 524288) /= 0 then do
          let lExtra = (entry `zshr` 5) .&. 7
          let lBase = (entry `zshr` 8) .&. 511
          exLenRes <- if lExtra > 0 then readBits r lExtra else pure (Right 0)
          case exLenRes of
            Left e -> void (STRef.write (Left e) errRef)
            Right exLen -> do
              let matchLen = lBase + exLen
              dRes <- decodeFastEntry r distTbl true
              case dRes of
                Left e -> void (STRef.write (Left e) errRef)
                Right dEntry ->
                  if (dEntry .&. 16777216) /= 0 then
                    void (STRef.write (Left (InvalidDistance ((dEntry `zshr` 5) .&. 31) 0)) errRef)
                  else do
                    let dExtra = (dEntry `zshr` 5) .&. 15
                    let dBase = dEntry `zshr` 9
                    exDistRes <- if dExtra > 0 then readBits r dExtra else pure (Right 0)
                    case exDistRes of
                      Left e -> void (STRef.write (Left e) errRef)
                      Right exDist -> do
                        let dist = dBase + exDist
                        ol <- STRef.read outLenRef
                        if dist <= 0 || dist > ol then
                          void (STRef.write (Left (InvalidDistance dist ol)) errRef)
                        else if ol + matchLen > outCap then
                          void (STRef.write true growRef)
                        else do
                          let matchSrc = ol - dist
                          if dist >= 8 && ol + (((matchLen + 7) `zshr` 3) `shl` 3) <= outCap then
                            copyMatch8Direct matchSrc ol matchLen out
                          else if dist == 1 then
                            copyMatch1Direct (ol - 1) ol matchLen out
                          else
                            copyMatchSmallDirect matchSrc ol matchLen out
                          void (STRef.write (ol + matchLen) outLenRef)
        else
          void (STRef.write (Left (InvalidSymbol ((entry `zshr` 5) .&. 511))) errRef)

  needGrow <- STRef.read growRef
  if needGrow then pure (Right false)
  else do
    err <- STRef.read errRef
    case err of
      Left e -> pure (Left e)
      Right _ -> pure (Right true)

-- | Dynamic-growth fallback inflate when output exceeds initial `inflateRawDirect` estimate.
inflateRawDyn :: Array Int -> Int -> Either DeflateError { bytes :: Array Int, nextOffset :: Int }
inflateRawDyn bytes startOffset = ST.run do
  r <- newBitReader bytes startOffset
  out <- STArray.new
  doneRef <- STRef.new false
  errRef <- STRef.new (Right unit :: Either DeflateError Unit)

  ST.while (do
    done <- STRef.read doneRef
    if done then pure false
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
            decodeStoredBlockDyn r out
          else if btype == 1 then
            decodeHuffmanDyn r out fixedLitLenFastTable fixedDistFastTable
          else if btype == 2 then
            decodeDynamicBlockDyn r out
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

decodeStoredBlockDyn :: forall h. BitReader h -> STArray h Int -> ST h (Either DeflateError Unit)
decodeStoredBlockDyn r out = do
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
              pos <- readerBytePos r
              let src = r.bytes
              ST.for 0 len \i ->
                void (STArray.push ((unsafeIdx src (pos + i)) .&. 255) out)
              void (STRef.write (pos + len) r.posRef)
              pure (Right unit)

decodeDynamicBlockDyn :: forall h. BitReader h -> STArray h Int -> ST h (Either DeflateError Unit)
decodeDynamicBlockDyn r out = do
  hdrRes <- parseDynamicHeader r
  case hdrRes of
    Left e -> pure (Left e)
    Right hdr ->
      case buildFastDecodeTable LitLenTree 10 hdr.allLens 0 hdr.hlit of
        Left e -> pure (Left e)
        Right litLenTbl ->
          case buildFastDecodeTable DistTree 9 hdr.allLens hdr.hlit hdr.hdist of
            Left e -> pure (Left e)
            Right distTbl ->
              decodeHuffmanDyn r out litLenTbl distTbl

decodeHuffmanDyn :: forall h. BitReader h -> STArray h Int -> HuffTable -> HuffTable -> ST h (Either DeflateError Unit)
decodeHuffmanDyn r out litLenTbl distTbl = do
  doneRef <- STRef.new false
  errRef <- STRef.new (Right unit :: Either DeflateError Unit)
  ST.while (do
    done <- STRef.read doneRef
    if done then pure false
    else do
      e <- STRef.read errRef
      case e of
        Left _ -> pure false
        Right _ -> pure true
  ) do
    eRes <- decodeFastEntry r litLenTbl false
    case eRes of
      Left e -> void (STRef.write (Left e) errRef)
      Right entry ->
        if entry < 8192 then
          void (STArray.push ((entry `zshr` 5) .&. 255) out)
        else if entry < 16384 then
          void (STRef.write true doneRef)
        else if (entry .&. 524288) /= 0 then do
          let lExtra = (entry `zshr` 5) .&. 7
          let lBase = (entry `zshr` 8) .&. 511
          exLenRes <- if lExtra > 0 then readBits r lExtra else pure (Right 0)
          case exLenRes of
            Left e -> void (STRef.write (Left e) errRef)
            Right exLen -> do
              let matchLen = lBase + exLen
              dRes <- decodeFastEntry r distTbl true
              case dRes of
                Left e -> void (STRef.write (Left e) errRef)
                Right dEntry ->
                  if (dEntry .&. 16777216) /= 0 then
                    void (STRef.write (Left (InvalidDistance ((dEntry `zshr` 5) .&. 31) 0)) errRef)
                  else do
                    let dExtra = (dEntry `zshr` 5) .&. 15
                    let dBase = dEntry `zshr` 9
                    exDistRes <- if dExtra > 0 then readBits r dExtra else pure (Right 0)
                    case exDistRes of
                      Left e -> void (STRef.write (Left e) errRef)
                      Right exDist -> do
                        let dist = dBase + exDist
                        ol <- STArray.length out
                        if dist <= 0 || dist > ol then
                          void (STRef.write (Left (InvalidDistance dist ol)) errRef)
                        else do
                          let matchSrc = ol - dist
                          if dist == 1 then do
                            b <- unsafePartial (STArrayPartial.peek (ol - 1) out)
                            ST.for 0 matchLen \_ -> void (STArray.push b out)
                          else
                            ST.for 0 matchLen \k -> do
                              b <- unsafePartial (STArrayPartial.peek (matchSrc + k) out)
                              void (STArray.push b out)
        else
          void (STRef.write (Left (InvalidSymbol ((entry `zshr` 5) .&. 511))) errRef)
  STRef.read errRef
