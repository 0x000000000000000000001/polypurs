module Codec.Deflate.Huffman
  ( HuffTreeKind(..)
  , HuffTable
  , reverseBits
  , buildDecodeTable
  , buildFastDecodeTable
  , decodeSymbol
  , buildEncodeCodes
  , buildPackedEncodeCodes
  , buildCombinedPackedCodes
  , buildCodeLengths
  , fixedLitLenTable
  , fixedDistTable
  , fixedLitLenFastTable
  , fixedDistFastTable
  , fixedLitLenCodes
  , fixedDistCodes
  , fixedLitLenPacked
  , fixedDistPacked
  , fixedCombinedPacked
  ) where

import Prelude

import Codec.Deflate.BitStream (BitReader, refillBits)
import Codec.Deflate.Tables (distBase, distExtra, fixedDistLengths, fixedLitLenLengths, lengthBase, lengthExtra, unsafeIdx)
import Codec.Deflate.Types (DeflateError(..))
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (fromMaybe)
import Partial.Unsafe (unsafePartial)

-- | Tree validation rules differ subtly per RFC 1951 / zlib:
-- | - PrecodeTree: max 7 bits, must be complete (no unused codes).
-- | - LitLenTree: max 15 bits, complete or single symbol of length 1.
-- | - DistTree: max 15 bits, empty, single symbol of length 1, or complete.
data HuffTreeKind
  = PrecodeTree
  | LitLenTree
  | DistTree

derive instance eqHuffTreeKind :: Eq HuffTreeKind

-- | Packed 2-level Huffman lookup table.
-- | Entry encoding in `table`:
-- | - 0: invalid code
-- | - (entry .&. 0x100000) == 0: direct hit, len = entry .&. 31, sym = entry `zshr` 5
-- | - (entry .&. 0x100000) /= 0: indirect hit to secondary table,
-- |   subBits = entry .&. 15, subOffset = (entry .&. 0x0FFFFF) `zshr` 4
type HuffTable =
  { table :: Array Int
  , primaryBits :: Int
  , primaryMask :: Int
  , maxLen :: Int
  , empty :: Boolean
  }

indirectFlag :: Int
indirectFlag = 1048576 -- 0x100000

indirectPayloadMask :: Int
indirectPayloadMask = 1048575 -- 0x0FFFFF

-- | Fast pre-baked Huffman table flags (used by `buildFastDecodeTable` and `Inflate`).
-- | - LitLenTree:
-- |   * indirectFlag = 0x100000 (bit 20)
-- |   * literal (0..255): (sym << 5) | codeLen  (< 8192)
-- |   * EOB (256):        8192 | codeLen        (8192..16383)
-- |   * length (257..285): 0x80000 | (lBase << 8) | (lExtra << 5) | codeLen
-- |   * invalid (286..287): 0x40000 | (sym << 5) | codeLen
-- | - DistTree:
-- |   * indirectFlag = 0x2000000 (bit 25)
-- |   * valid dist (0..29): (dBase << 9) | (dExtra << 5) | codeLen
-- |   * invalid dist (30..31): 0x1000000 | (sym << 5) | codeLen
distIndirectFlag :: Int
distIndirectFlag = 33554432 -- 0x2000000

distIndirectPayloadMask :: Int
distIndirectPayloadMask = 33554431 -- 0x1FFFFFF

packFastEntry :: HuffTreeKind -> Int -> Int -> Int
packFastEntry kind sym len =
  if kind == LitLenTree then
    if sym < 256 then (sym `shl` 5) .|. len
    else if sym == 256 then 8192 .|. len
    else if sym <= 285 then
      let
        idx = sym - 257
        lBase = unsafeIdx lengthBase idx
        lEx = unsafeIdx lengthExtra idx
      in
        524288 .|. (lBase `shl` 8) .|. (lEx `shl` 5) .|. len
    else
      262144 .|. (sym `shl` 5) .|. len
  else if kind == DistTree then
    if sym < 30 then
      let
        dBase = unsafeIdx distBase sym
        dEx = unsafeIdx distExtra sym
      in
        (dBase `shl` 9) .|. (dEx `shl` 5) .|. len
    else
      16777216 .|. (sym `shl` 5) .|. len
  else
    (sym `shl` 5) .|. len

-- | Build a fast 2-level canonical Huffman decode table with pre-baked length/distance
-- | base and extra-bit fields for zero-branch symbol decoding in `Inflate`.
buildFastDecodeTable :: HuffTreeKind -> Int -> Array Int -> Int -> Int -> Either DeflateError HuffTable
buildFastDecodeTable kind reqPrimaryBits lengths offset count =
  let
    arrLen = Array.length lengths
  in
    if offset < 0 || count < 0 || offset + count > arrLen then
      Left (InvalidHuffmanTree "code lengths slice out of bounds")
    else
      buildFastDecodeTableChecked kind reqPrimaryBits lengths offset count

buildFastDecodeTableChecked :: HuffTreeKind -> Int -> Array Int -> Int -> Int -> Either DeflateError HuffTable
buildFastDecodeTableChecked kind reqPrimaryBits lengths offset count = ST.run do
  let maxAllowed = if kind == PrecodeTree then 7 else 15
  let indFlag = if kind == DistTree then distIndirectFlag else indirectFlag
  let indMask = if kind == DistTree then distIndirectPayloadMask else indirectPayloadMask
  blCount <- STArray.unsafeThaw (Array.replicate 16 0)
  maxLenRef <- STRef.new 0
  numSymsRef <- STRef.new 0
  errRef <- STRef.new ""

  ST.for 0 count \i -> do
    errNow <- STRef.read errRef
    if errNow /= "" then
      pure unit
    else do
      let l = unsafeIdx lengths (offset + i)
      if l < 0 || l > maxAllowed then
        void (STRef.write ("code length " <> show l <> " out of range 0.." <> show maxAllowed) errRef)
      else if l > 0 then do
        c <- unsafePartial (STArrayPartial.peek l blCount)
        unsafePartial (STArrayPartial.poke l (c + 1) blCount)
        ns <- STRef.read numSymsRef
        _ <- STRef.write (ns + 1) numSymsRef
        ml <- STRef.read maxLenRef
        if l > ml then do
          _ <- STRef.write l maxLenRef
          pure unit
        else pure unit
      else
        pure unit

  err1 <- STRef.read errRef
  if err1 /= "" then
    pure (Left (InvalidHuffmanTree err1))
  else do
    numSyms <- STRef.read numSymsRef
    if numSyms == 0 then
      if kind == DistTree then
        pure (Right { table: [], primaryBits: 0, primaryMask: 0, maxLen: 0, empty: true })
      else
        pure (Left (InvalidHuffmanTree "empty Huffman tree"))
    else do
      maxLen <- STRef.read maxLenRef
      leftRef <- STRef.new 1
      oversubRef <- STRef.new false
      ST.for 1 (maxLen + 1) \bits -> do
        left <- STRef.read leftRef
        c <- unsafePartial (STArrayPartial.peek bits blCount)
        let left' = (left `shl` 1) - c
        _ <- STRef.write left' leftRef
        if left' < 0 then do
          _ <- STRef.write true oversubRef
          pure unit
        else pure unit

      oversub <- STRef.read oversubRef
      leftFinal <- STRef.read leftRef
      if oversub then
        pure (Left (InvalidHuffmanTree "oversubscribed Huffman tree"))
      else if leftFinal > 0 && (kind == PrecodeTree || maxLen /= 1) then
        pure (Left (InvalidHuffmanTree "incomplete Huffman tree"))
      else do
        nextCode <- STArray.unsafeThaw (Array.replicate 16 0)
        codeRef <- STRef.new 0
        ST.for 1 (maxLen + 1) \bits -> do
          prevCount <- unsafePartial (STArrayPartial.peek (bits - 1) blCount)
          code <- STRef.read codeRef
          let code' = (code + prevCount) `shl` 1
          _ <- STRef.write code' codeRef
          unsafePartial (STArrayPartial.poke bits code' nextCode)

        -- Always allocate primary table to full `1 << reqPrimaryBits` so hot decoders
        -- can index with compile-time constant masks (1023 / 511) for zero bounds checks,
        -- while keeping `primaryBits`/`primaryMask` capped at `maxLen` for exact error reporting.
        let pBits = if reqPrimaryBits < maxLen then reqPrimaryBits else maxLen
        let pSize = 1 `shl` reqPrimaryBits
        let pMask = (1 `shl` pBits) - 1
        table <- STArray.unsafeThaw (Array.replicate pSize 0)

        if maxLen <= pBits then do
          ST.for 0 count \sym -> do
            let len = unsafeIdx lengths (offset + sym)
            if len > 0 then do
              c <- unsafePartial (STArrayPartial.peek len nextCode)
              unsafePartial (STArrayPartial.poke len (c + 1) nextCode)
              let rev = reverseBits c len
              let entry = packFastEntry kind sym len
              let step = 1 `shl` len
              idxRef <- STRef.new rev
              ST.while ((_ < pSize) <$> STRef.read idxRef) do
                idx <- STRef.read idxRef
                unsafePartial (STArrayPartial.poke idx entry table)
                _ <- STRef.write (idx + step) idxRef
                pure unit
            else
              pure unit
          frozen <- STArray.unsafeFreeze table
          pure (Right { table: frozen, primaryBits: pBits, primaryMask: pMask, maxLen, empty: false })
        else do
          symRevs <- STArray.unsafeThaw (Array.replicate count 0)
          subMaxLen <- STArray.unsafeThaw (Array.replicate pSize 0)
          ST.for 0 count \sym -> do
            let len = unsafeIdx lengths (offset + sym)
            if len > 0 then do
              c <- unsafePartial (STArrayPartial.peek len nextCode)
              unsafePartial (STArrayPartial.poke len (c + 1) nextCode)
              let rev = reverseBits c len
              unsafePartial (STArrayPartial.poke sym rev symRevs)
              if len <= pBits then do
                let entry = packFastEntry kind sym len
                let step = 1 `shl` len
                idxRef <- STRef.new rev
                ST.while ((_ < pSize) <$> STRef.read idxRef) do
                  idx <- STRef.read idxRef
                  unsafePartial (STArrayPartial.poke idx entry table)
                  _ <- STRef.write (idx + step) idxRef
                  pure unit
              else do
                let prefix = rev .&. pMask
                let extra = len - pBits
                curMax <- unsafePartial (STArrayPartial.peek prefix subMaxLen)
                if extra > curMax then unsafePartial (STArrayPartial.poke prefix extra subMaxLen) else pure unit
            else
              pure unit

          ST.for 0 pSize \prefix -> do
            subBits <- unsafePartial (STArrayPartial.peek prefix subMaxLen)
            if subBits > 0 then do
              subOffset <- STArray.length table
              let subSize = 1 `shl` subBits
              ST.for 0 subSize \_ -> void (STArray.push 0 table)
              let indirect = indFlag .|. (subOffset `shl` 4) .|. subBits
              unsafePartial (STArrayPartial.poke prefix indirect table)
            else
              pure unit

          ST.for 0 count \sym -> do
            let len = unsafeIdx lengths (offset + sym)
            if len > pBits then do
              rev <- unsafePartial (STArrayPartial.peek sym symRevs)
              let prefix = rev .&. pMask
              indirect <- unsafePartial (STArrayPartial.peek prefix table)
              let subBits = indirect .&. 15
              let subOffset = (indirect .&. indMask) `zshr` 4
              let subSize = 1 `shl` subBits
              let hiCode = rev `zshr` pBits
              let extraLen = len - pBits
              let step = 1 `shl` extraLen
              let entry = packFastEntry kind sym len
              idxRef <- STRef.new hiCode
              ST.while ((_ < subSize) <$> STRef.read idxRef) do
                idx <- STRef.read idxRef
                unsafePartial (STArrayPartial.poke (subOffset + idx) entry table)
                _ <- STRef.write (idx + step) idxRef
                pure unit
            else
              pure unit

          frozen <- STArray.unsafeFreeze table
          pure (Right { table: frozen, primaryBits: pBits, primaryMask: pMask, maxLen, empty: false })

-- | 256-entry table reversing the 8 bits of a byte.
rev8Table :: Array Int
rev8Table = STArray.run do
  arr <- STArray.new
  ST.for 0 256 \i -> do
    let r =
          (((i .&. 1) `shl` 7)
            .|. ((i .&. 2) `shl` 5)
            .|. ((i .&. 4) `shl` 3)
            .|. ((i .&. 8) `shl` 1)
            .|. ((i .&. 16) `zshr` 1)
            .|. ((i .&. 32) `zshr` 3)
            .|. ((i .&. 64) `zshr` 5)
            .|. ((i .&. 128) `zshr` 7))
    void (STArray.push r arr)
  pure arr

-- | Reverse the lowest `len` bits (1 <= len <= 16) of `code`.
reverseBits :: Int -> Int -> Int
reverseBits code len =
  let
    rev8 = rev8Table
    lo = unsafeIdx rev8 (code .&. 255)
    hi = unsafeIdx rev8 ((code `zshr` 8) .&. 255)
    rev16 = (lo `shl` 8) .|. hi
  in
    rev16 `zshr` (16 - len)

-- | Build a fast 2-level canonical Huffman decode table from `lengths[offset .. offset + count)`.
buildDecodeTable :: HuffTreeKind -> Int -> Array Int -> Int -> Int -> Either DeflateError HuffTable
buildDecodeTable kind reqPrimaryBits lengths offset count =
  let
    arrLen = Array.length lengths
  in
    if offset < 0 || count < 0 || offset + count > arrLen then
      Left (InvalidHuffmanTree "code lengths slice out of bounds")
    else
      buildDecodeTableChecked kind reqPrimaryBits lengths offset count

buildDecodeTableChecked :: HuffTreeKind -> Int -> Array Int -> Int -> Int -> Either DeflateError HuffTable
buildDecodeTableChecked kind reqPrimaryBits lengths offset count = ST.run do
  let maxAllowed = if kind == PrecodeTree then 7 else 15
  blCount <- STArray.unsafeThaw (Array.replicate 16 0)
  maxLenRef <- STRef.new 0
  numSymsRef <- STRef.new 0
  errRef <- STRef.new ""

  ST.for 0 count \i -> do
    errNow <- STRef.read errRef
    if errNow /= "" then
      pure unit
    else do
      let l = unsafeIdx lengths (offset + i)
      if l < 0 || l > maxAllowed then
        void (STRef.write ("code length " <> show l <> " out of range 0.." <> show maxAllowed) errRef)
      else if l > 0 then do
        mc <- STArray.peek l blCount
        void (STArray.poke l (fromMaybe 0 mc + 1) blCount)
        ns <- STRef.read numSymsRef
        void (STRef.write (ns + 1) numSymsRef)
        ml <- STRef.read maxLenRef
        if l > ml then void (STRef.write l maxLenRef) else pure unit
      else
        pure unit

  err1 <- STRef.read errRef
  if err1 /= "" then
    pure (Left (InvalidHuffmanTree err1))
  else do
    numSyms <- STRef.read numSymsRef
    if numSyms == 0 then
      if kind == DistTree then
        pure (Right { table: [], primaryBits: 0, primaryMask: 0, maxLen: 0, empty: true })
      else
        pure (Left (InvalidHuffmanTree "empty Huffman tree"))
    else do
      maxLen <- STRef.read maxLenRef
      -- Validate Kraft inequality
      leftRef <- STRef.new 1
      oversubRef <- STRef.new false
      ST.for 1 (maxLen + 1) \bits -> do
        left <- STRef.read leftRef
        mc <- STArray.peek bits blCount
        let left' = (left `shl` 1) - fromMaybe 0 mc
        void (STRef.write left' leftRef)
        if left' < 0 then void (STRef.write true oversubRef) else pure unit

      oversub <- STRef.read oversubRef
      leftFinal <- STRef.read leftRef
      if oversub then
        pure (Left (InvalidHuffmanTree "oversubscribed Huffman tree"))
      else if leftFinal > 0 && (kind == PrecodeTree || maxLen /= 1) then
        pure (Left (InvalidHuffmanTree "incomplete Huffman tree"))
      else do
        -- Compute canonical starting codes for each bit length
        nextCode <- STArray.unsafeThaw (Array.replicate 16 0)
        codeRef <- STRef.new 0
        ST.for 1 (maxLen + 1) \bits -> do
          mPrevCount <- STArray.peek (bits - 1) blCount
          code <- STRef.read codeRef
          let code' = (code + fromMaybe 0 mPrevCount) `shl` 1
          void (STRef.write code' codeRef)
          void (STArray.poke bits code' nextCode)

        let pBits = min reqPrimaryBits maxLen
        let pSize = 1 `shl` pBits
        let pMask = pSize - 1
        table <- STArray.unsafeThaw (Array.replicate pSize 0)

        if maxLen <= pBits then do
          -- Single-level table: all codes fit directly in primary table
          ST.for 0 count \sym -> do
            let len = unsafeIdx lengths (offset + sym)
            if len > 0 then do
              mc <- STArray.peek len nextCode
              let c = fromMaybe 0 mc
              void (STArray.poke len (c + 1) nextCode)
              let rev = reverseBits c len
              let entry = (sym `shl` 5) .|. len
              let step = 1 `shl` len
              idxRef <- STRef.new rev
              ST.while ((_ < pSize) <$> STRef.read idxRef) do
                idx <- STRef.read idxRef
                void (STArray.poke idx entry table)
                void (STRef.write (idx + step) idxRef)
            else
              pure unit
          frozen <- STArray.unsafeFreeze table
          pure (Right { table: frozen, primaryBits: pBits, primaryMask: pMask, maxLen, empty: false })
        else do
          -- Two-level table: store reversed codes first, size secondary subtables, then fill
          symRevs <- STArray.unsafeThaw (Array.replicate count 0)
          subMaxLen <- STArray.unsafeThaw (Array.replicate pSize 0)
          ST.for 0 count \sym -> do
            let len = unsafeIdx lengths (offset + sym)
            if len > 0 then do
              mc <- STArray.peek len nextCode
              let c = fromMaybe 0 mc
              void (STArray.poke len (c + 1) nextCode)
              let rev = reverseBits c len
              void (STArray.poke sym rev symRevs)
              if len <= pBits then do
                let entry = (sym `shl` 5) .|. len
                let step = 1 `shl` len
                idxRef <- STRef.new rev
                ST.while ((_ < pSize) <$> STRef.read idxRef) do
                  idx <- STRef.read idxRef
                  void (STArray.poke idx entry table)
                  void (STRef.write (idx + step) idxRef)
              else do
                let prefix = rev .&. pMask
                let extra = len - pBits
                mCurMax <- STArray.peek prefix subMaxLen
                if extra > fromMaybe 0 mCurMax then void (STArray.poke prefix extra subMaxLen) else pure unit
            else
              pure unit

          -- Allocate secondary tables sequentially at the end of `table`
          ST.for 0 pSize \prefix -> do
            mSubBits <- STArray.peek prefix subMaxLen
            let subBits = fromMaybe 0 mSubBits
            if subBits > 0 then do
              subOffset <- STArray.length table
              let subSize = 1 `shl` subBits
              ST.for 0 subSize \_ -> void (STArray.push 0 table)
              let indirect = indirectFlag .|. (subOffset `shl` 4) .|. subBits
              void (STArray.poke prefix indirect table)
            else
              pure unit

          -- Populate secondary tables
          ST.for 0 count \sym -> do
            let len = unsafeIdx lengths (offset + sym)
            if len > pBits then do
              mRev <- STArray.peek sym symRevs
              let rev = fromMaybe 0 mRev
              let prefix = rev .&. pMask
              mIndirect <- STArray.peek prefix table
              let indirect = fromMaybe 0 mIndirect
              let subBits = indirect .&. 15
              let subOffset = (indirect .&. indirectPayloadMask) `zshr` 4
              let subSize = 1 `shl` subBits
              let hiCode = rev `zshr` pBits
              let extraLen = len - pBits
              let step = 1 `shl` extraLen
              let entry = (sym `shl` 5) .|. len
              idxRef <- STRef.new hiCode
              ST.while ((_ < subSize) <$> STRef.read idxRef) do
                idx <- STRef.read idxRef
                void (STArray.poke (subOffset + idx) entry table)
                void (STRef.write (idx + step) idxRef)
            else
              pure unit

          frozen <- STArray.unsafeFreeze table
          pure (Right { table: frozen, primaryBits: pBits, primaryMask: pMask, maxLen, empty: false })

-- | Decode one Huffman symbol from `BitReader` using the fast 2-level table.
decodeSymbol :: forall h. BitReader h -> HuffTable -> ST h (Either DeflateError Int)
decodeSymbol r tbl =
  if tbl.empty then
    pure (Left (InvalidHuffmanCode 0))
  else do
    refillBits r tbl.maxLen
    cnt <- STRef.read r.cntRef
    if cnt == 0 then
      pure (Left (UnexpectedEOF "decodeSymbol"))
    else do
      buf <- STRef.read r.bufRef
      let entry = unsafeIdx tbl.table (buf .&. tbl.primaryMask)
      if entry == 0 then
        pure (Left (InvalidHuffmanCode (buf .&. tbl.primaryMask)))
      else if (entry .&. indirectFlag) == 0 then do
        let codeLen = entry .&. 31
        if cnt < codeLen then
          pure (Left (UnexpectedEOF "decodeSymbol primary"))
        else do
          void (STRef.write (buf `zshr` codeLen) r.bufRef)
          void (STRef.write (cnt - codeLen) r.cntRef)
          pure (Right (entry `zshr` 5))
      else do
        if cnt <= tbl.primaryBits then
          pure (Left (UnexpectedEOF "decodeSymbol secondary prefix"))
        else do
          let subBits = entry .&. 15
          let subOffset = (entry .&. indirectPayloadMask) `zshr` 4
          let subMask = (1 `shl` subBits) - 1
          let subIdx = (buf `zshr` tbl.primaryBits) .&. subMask
          let subEntry = unsafeIdx tbl.table (subOffset + subIdx)
          if subEntry == 0 then
            pure (Left (InvalidHuffmanCode (buf .&. ((1 `shl` (tbl.primaryBits + subBits)) - 1))))
          else do
            let totalLen = subEntry .&. 31
            if cnt < totalLen then
              pure (Left (UnexpectedEOF "decodeSymbol secondary"))
            else do
              void (STRef.write (buf `zshr` totalLen) r.bufRef)
              void (STRef.write (cnt - totalLen) r.cntRef)
              pure (Right (subEntry `zshr` 5))

-- | Given canonical code lengths (0..15), produce LSB-first reversed codes for encoding.
buildEncodeCodes :: Array Int -> { codes :: Array Int, lengths :: Array Int }
buildEncodeCodes lengths = ST.run do
  let n = Array.length lengths
  blCount <- STArray.unsafeThaw (Array.replicate 16 0)
  maxLenRef <- STRef.new 0
  ST.for 0 n \i -> do
    let l = unsafeIdx lengths i
    if l > 0 then do
      mc <- STArray.peek l blCount
      void (STArray.poke l (fromMaybe 0 mc + 1) blCount)
      ml <- STRef.read maxLenRef
      if l > ml then void (STRef.write l maxLenRef) else pure unit
    else
      pure unit
  maxLen <- STRef.read maxLenRef
  nextCode <- STArray.unsafeThaw (Array.replicate 16 0)
  codeRef <- STRef.new 0
  ST.for 1 (maxLen + 1) \bits -> do
    mPrevCount <- STArray.peek (bits - 1) blCount
    code <- STRef.read codeRef
    let code' = (code + fromMaybe 0 mPrevCount) `shl` 1
    void (STRef.write code' codeRef)
    void (STArray.poke bits code' nextCode)
  codes <- STArray.unsafeThaw (Array.replicate n 0)
  ST.for 0 n \i -> do
    let l = unsafeIdx lengths i
    if l > 0 then do
      mc <- STArray.peek l nextCode
      let c = fromMaybe 0 mc
      void (STArray.poke l (c + 1) nextCode)
      void (STArray.poke i (reverseBits c l) codes)
    else
      pure unit
  frozenCodes <- STArray.unsafeFreeze codes
  pure { codes: frozenCodes, lengths }

-- | Given canonical code lengths (0..15), produce a single packed Array Int where
-- | each entry is `(revCode << 5) | len`, halving table count in hot encoding loops.
buildPackedEncodeCodes :: Array Int -> Array Int
buildPackedEncodeCodes lengths = ST.run do
  let n = Array.length lengths
  blCount <- STArray.unsafeThaw (Array.replicate 16 0)
  maxLenRef <- STRef.new 0
  ST.for 0 n \i -> do
    let l = unsafeIdx lengths i
    if l > 0 then do
      c <- unsafePartial (STArrayPartial.peek l blCount)
      unsafePartial (STArrayPartial.poke l (c + 1) blCount)
      ml <- STRef.read maxLenRef
      if l > ml then void (STRef.write l maxLenRef) else pure unit
    else
      pure unit
  maxLen <- STRef.read maxLenRef
  nextCode <- STArray.unsafeThaw (Array.replicate 16 0)
  codeRef <- STRef.new 0
  ST.for 1 (maxLen + 1) \bits -> do
    prevCount <- unsafePartial (STArrayPartial.peek (bits - 1) blCount)
    code <- STRef.read codeRef
    let code' = (code + prevCount) `shl` 1
    void (STRef.write code' codeRef)
    unsafePartial (STArrayPartial.poke bits code' nextCode)
  packed <- STArray.unsafeThaw (Array.replicate n 0)
  ST.for 0 n \i -> do
    let l = unsafeIdx lengths i
    if l > 0 then do
      c <- unsafePartial (STArrayPartial.peek l nextCode)
      unsafePartial (STArrayPartial.poke l (c + 1) nextCode)
      unsafePartial (STArrayPartial.poke i (((reverseBits c l) `shl` 5) .|. l) packed)
    else
      pure unit
  STArray.unsafeFreeze packed

-- | Optimal length-limited Huffman code lengths via the Package-Merge algorithm
-- | (Larmore & Hirschberg 1990). Guarantees 1 <= len <= maxBits for all symbols
-- | with freq > 0, and exact Kraft sum == 1.0 whenever >= 2 symbols are active.
buildCodeLengths :: Array Int -> Int -> Int -> Array Int
buildCodeLengths freqs numSyms maxBits = ST.run do
  -- Collect active symbols (freq > 0)
  activeSyms <- STArray.new
  activeFreqs <- STArray.new
  ST.for 0 numSyms \sym -> do
    let f = unsafeIdx freqs sym
    if f > 0 then do
      void (STArray.push sym activeSyms)
      void (STArray.push f activeFreqs)
    else
      pure unit

  m <- STArray.length activeSyms
  outLens <- STArray.unsafeThaw (Array.replicate numSyms 0)

  if m == 0 then
    STArray.unsafeFreeze outLens
  else if m == 1 then do
    mSym0 <- STArray.peek 0 activeSyms
    void (STArray.poke (fromMaybe 0 mSym0) 1 outLens)
    STArray.unsafeFreeze outLens
  else do
    -- Insertion sort active symbols ascending by (freq, sym) (m <= 286, fast and zero-alloc)
    ST.for 1 m \i -> do
      mKeyF <- STArray.peek i activeFreqs
      mKeyS <- STArray.peek i activeSyms
      let keyF = fromMaybe 0 mKeyF
      let keyS = fromMaybe 0 mKeyS
      jRef <- STRef.new (i - 1)
      ST.while (do
        j <- STRef.read jRef
        if j >= 0 then do
          mjf <- STArray.peek j activeFreqs
          mjs <- STArray.peek j activeSyms
          let jf = fromMaybe 0 mjf
          let js = fromMaybe 0 mjs
          pure (jf > keyF || (jf == keyF && js > keyS))
        else
          pure false
      ) do
        j <- STRef.read jRef
        mjf <- STArray.peek j activeFreqs
        mjs <- STArray.peek j activeSyms
        void (STArray.poke (j + 1) (fromMaybe 0 mjf) activeFreqs)
        void (STArray.poke (j + 1) (fromMaybe 0 mjs) activeSyms)
        void (STRef.write (j - 1) jRef)
      jEnd <- STRef.read jRef
      void (STArray.poke (jEnd + 1) keyF activeFreqs)
      void (STArray.poke (jEnd + 1) keyS activeSyms)

    -- Freeze sorted activeSyms / activeFreqs for fast read-only indexing.
    sortedSyms <- STArray.unsafeFreeze activeSyms
    sortedFreqs <- STArray.unsafeFreeze activeFreqs

    let stride = 2 * m + 1
    -- leafCounts[d * stride + t] = number of leaves among the first t items of level d
    leafCounts <- STArray.unsafeThaw (Array.replicate (maxBits * stride) 0)
    -- Current level weights (at level 0: just the m sorted leaf weights)
    curWeights <- STArray.unsafeThaw (Array.replicate (2 * m) 0)
    ST.for 0 m \i -> do
      void (STArray.poke i (unsafeIdx sortedFreqs i) curWeights)
      void (STArray.poke (i + 1) (i + 1) leafCounts)
    curLenRef <- STRef.new m

    pkgWeights <- STArray.unsafeThaw (Array.replicate m 0)
    nextWeights <- STArray.unsafeThaw (Array.replicate (2 * m) 0)

    -- Build levels 1 .. maxBits - 1 by packaging pairs from previous level and merging with leaves
    ST.for 1 maxBits \d -> do
      prevLen <- STRef.read curLenRef
      let numPkgs = prevLen `zshr` 1
      ST.for 0 numPkgs \p -> do
        mw0 <- STArray.peek (p `shl` 1) curWeights
        mw1 <- STArray.peek ((p `shl` 1) + 1) curWeights
        void (STArray.poke p (fromMaybe 0 mw0 + fromMaybe 0 mw1) pkgWeights)

      let rowOff = d * stride
      void (STArray.poke rowOff 0 leafCounts)
      liRef <- STRef.new 0
      piRef <- STRef.new 0
      let total = m + numPkgs
      ST.for 0 total \outIdx -> do
        li <- STRef.read liRef
        pi <- STRef.read piRef
        if li >= m then do
          mpw <- STArray.peek pi pkgWeights
          void (STArray.poke outIdx (fromMaybe 0 mpw) nextWeights)
          void (STRef.write (pi + 1) piRef)
          void (STArray.poke (rowOff + outIdx + 1) li leafCounts)
        else if pi >= numPkgs then do
          let lw = unsafeIdx sortedFreqs li
          void (STArray.poke outIdx lw nextWeights)
          let li' = li + 1
          void (STRef.write li' liRef)
          void (STArray.poke (rowOff + outIdx + 1) li' leafCounts)
        else do
          let lw = unsafeIdx sortedFreqs li
          mpw <- STArray.peek pi pkgWeights
          let pw = fromMaybe 0 mpw
          if lw <= pw then do
            void (STArray.poke outIdx lw nextWeights)
            let li' = li + 1
            void (STRef.write li' liRef)
            void (STArray.poke (rowOff + outIdx + 1) li' leafCounts)
          else do
            void (STArray.poke outIdx pw nextWeights)
            void (STRef.write (pi + 1) piRef)
            void (STArray.poke (rowOff + outIdx + 1) li leafCounts)

      ST.for 0 total \i -> do
        mw <- STArray.peek i nextWeights
        void (STArray.poke i (fromMaybe 0 mw) curWeights)
      void (STRef.write total curLenRef)

    -- Traceback from top level (maxBits - 1) down to 0
    takeRef <- STRef.new (2 * m - 2)
    ST.for 0 maxBits \step -> do
      let d = maxBits - 1 - step
      take <- STRef.read takeRef
      if take > 0 then do
        mk <- STArray.peek (d * stride + take) leafCounts
        let k = fromMaybe 0 mk
        ST.for 0 k \i -> do
          let sym = unsafeIdx sortedSyms i
          mOldL <- STArray.peek sym outLens
          void (STArray.poke sym (fromMaybe 0 mOldL + 1) outLens)
        let pkgs = take - k
        void (STRef.write (pkgs `shl` 1) takeRef)
      else
        pure unit

    STArray.unsafeFreeze outLens

-- | Prebuilt RFC 1951 Section 3.2.6 fixed Huffman tables and encoder codes.
fixedLitLenTable :: HuffTable
fixedLitLenTable =
  case buildDecodeTable LitLenTree 9 fixedLitLenLengths 0 288 of
    Right t -> t
    Left _ -> { table: [], primaryBits: 0, primaryMask: 0, maxLen: 0, empty: true }

fixedDistTable :: HuffTable
fixedDistTable =
  case buildDecodeTable DistTree 5 fixedDistLengths 0 32 of
    Right t -> t
    Left _ -> { table: [], primaryBits: 0, primaryMask: 0, maxLen: 0, empty: true }

fixedLitLenFastTable :: HuffTable
fixedLitLenFastTable =
  case buildFastDecodeTable LitLenTree 10 fixedLitLenLengths 0 288 of
    Right t -> t
    Left _ -> { table: [], primaryBits: 0, primaryMask: 0, maxLen: 0, empty: true }

fixedDistFastTable :: HuffTable
fixedDistFastTable =
  case buildFastDecodeTable DistTree 9 fixedDistLengths 0 32 of
    Right t -> t
    Left _ -> { table: [], primaryBits: 0, primaryMask: 0, maxLen: 0, empty: true }

fixedLitLenCodes :: { codes :: Array Int, lengths :: Array Int }
fixedLitLenCodes = buildEncodeCodes fixedLitLenLengths

fixedDistCodes :: { codes :: Array Int, lengths :: Array Int }
fixedDistCodes = buildEncodeCodes fixedDistLengths

fixedLitLenPacked :: Array Int
fixedLitLenPacked = buildPackedEncodeCodes fixedLitLenLengths

fixedDistPacked :: Array Int
fixedDistPacked = buildPackedEncodeCodes fixedDistLengths

-- | Pack lit/len codes [0..285] and distance codes [286..315] into one 316-entry table.
buildCombinedPackedCodes :: Array Int -> Array Int -> Array Int
buildCombinedPackedCodes litLens distLens =
  let
    litP = buildPackedEncodeCodes litLens
    distP = buildPackedEncodeCodes distLens
    nLit = min 286 (Array.length litP)
    nDist = min 30 (Array.length distP)
  in
    ST.run do
      out <- STArray.unsafeThaw (Array.replicate 316 0)
      ST.for 0 nLit \i -> unsafePartial (STArrayPartial.poke i (unsafeIdx litP i) out)
      ST.for 0 nDist \i -> unsafePartial (STArrayPartial.poke (286 + i) (unsafeIdx distP i) out)
      STArray.unsafeFreeze out

fixedCombinedPacked :: Array Int
fixedCombinedPacked = buildCombinedPackedCodes fixedLitLenLengths fixedDistLengths
