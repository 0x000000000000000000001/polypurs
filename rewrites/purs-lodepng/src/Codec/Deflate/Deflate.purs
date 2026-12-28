module Codec.Deflate.Deflate
  ( deflateRaw
  , deflateRawWith
  , deflateIntoBitWriter
  ) where

import Prelude

import Codec.Deflate.BitStream (BitWriter, alignByteWrite, finishBitWriter, newBitWriter, writeBits, writeBytesSlice, writeU16LE)
import Codec.Deflate.Huffman (buildCodeLengths, buildCombinedPackedCodes, buildEncodeCodes, fixedCombinedPacked)
import Codec.Deflate.Tables (codeLengthOrder, distCodeTable, distExtra, fixedLitLenLengths, lengthCodeTable, lengthExtra, matchEncTable, normalizeBytes, unsafeIdx)
import Codec.Deflate.Types (BlockMode(..), DeflateOptions)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayPartial
import Data.Int.Bits ((.&.), (.|.), (.^.), shl, zshr)
import Partial.Unsafe (unsafePartial)

windowSize :: Int
windowSize = 32768

windowMask :: Int
windowMask = 32767

hash3Size :: Int
hash3Size = 16384

hash4Size :: Int
hash4Size = 32768

-- | Max distance for O(1) 3-byte matches (standard zlib/libdeflate far-match filter).
maxDist3 :: Int
maxDist3 = 8192

maxMatch :: Int
maxMatch = 258

maxStoredBlock :: Int
maxStoredBlock = 65535

maxBlockTokens :: Int
maxBlockTokens = 32768

-- | Flush before raw block span exceeds 65276 so any pending lazy byte + 258-byte match
-- | still keeps the block <= 65535 bytes for single-header Stored fallback.
maxBlockRawSoft :: Int
maxBlockRawSoft = 65276

matchFlag :: Int
matchFlag = 8388608 -- 0x800000

type LevelConfig =
  { maxChain :: Int
  , goodLen :: Int
  , niceLen :: Int
  , maxLazy :: Int
  , maxInsert :: Int
  }

levelConfig :: Int -> LevelConfig
levelConfig lvl
  | lvl <= 1 = { maxChain: 2, goodLen: 4, niceLen: 8, maxLazy: 0, maxInsert: 4 }
  | lvl == 2 = { maxChain: 4, goodLen: 4, niceLen: 16, maxLazy: 0, maxInsert: 8 }
  | lvl == 3 = { maxChain: 8, goodLen: 8, niceLen: 32, maxLazy: 0, maxInsert: 16 }
  | lvl == 4 = { maxChain: 12, goodLen: 8, niceLen: 32, maxLazy: 4, maxInsert: 16 }
  | lvl == 5 = { maxChain: 16, goodLen: 8, niceLen: 64, maxLazy: 16, maxInsert: 32 }
  | otherwise = { maxChain: 36, goodLen: 10, niceLen: 96, maxLazy: 20, maxInsert: 64 }

-- | Compress bytes to a raw RFC 1951 DEFLATE stream at level 0..6 (auto block mode).
deflateRaw :: Int -> Array Int -> Array Int
deflateRaw level input =
  deflateRawWith { level, blockMode: AutoBlock } input

-- | Compress bytes to a raw RFC 1951 DEFLATE stream with explicit options.
deflateRawWith :: DeflateOptions -> Array Int -> Array Int
deflateRawWith opts input =
  let
    cleanInput = normalizeBytes input
  in
    ST.run do
      w <- newBitWriter
      deflateIntoBitWriter w opts cleanInput
      finishBitWriter w

-- | Compress a normalized (0..255) byte array directly into an existing BitWriter.
deflateIntoBitWriter :: forall h. BitWriter h -> DeflateOptions -> Array Int -> ST h Unit
deflateIntoBitWriter w opts cleanInput = do
  let lvl = if opts.level < 0 then 0 else if opts.level > 6 then 6 else opts.level
  if lvl == 0 || opts.blockMode == ForceStored then
    writeAllStoredBlocks w cleanInput
  else
    deflateLZ77 w (levelConfig lvl) opts.blockMode cleanInput lengthCodeTable distCodeTable

-- | Emit pure stored blocks (BTYPE=0), chunked at 65535 bytes.
writeAllStoredBlocks :: forall h. BitWriter h -> Array Int -> ST h Unit
writeAllStoredBlocks w input = do
  let n = Array.length input
  if n == 0 then
    writeStoredBlock w true input 0 0
  else do
    posRef <- STRef.new 0
    ST.while ((_ < n) <$> STRef.read posRef) do
      pos <- STRef.read posRef
      let chunkLen = min maxStoredBlock (n - pos)
      let isFinal = pos + chunkLen >= n
      writeStoredBlock w isFinal input pos chunkLen
      void (STRef.write (pos + chunkLen) posRef)

-- | Write one RFC 1951 stored block (BTYPE=0).
writeStoredBlock :: forall h. BitWriter h -> Boolean -> Array Int -> Int -> Int -> ST h Unit
writeStoredBlock w isFinal input start len = do
  writeBits w (if isFinal then 1 else 0) 3
  alignByteWrite w
  writeU16LE w len
  writeU16LE w (len .^. 65535)
  writeBytesSlice w input start (start + len)

-- | Cross-backend bit-exact 14-bit multiplicative hash of 3 normalized bytes (0..255).
-- | Folds 3 bytes into 21 bits (`<= 2^21 - 1`), so multiplying by Knuth prime 0x9E3779B1
-- | (-1640531535) stays below 2^52 < 2^53 (100% exact in JS float64) AND compiles to a
-- | single native 32-bit wrapping multiply in purust/gopurs/purjs (zero f64 conversion).
hash3 :: Int -> Int -> Int -> Int
hash3 b0 b1 b2 =
  ((((b0 `shl` 13) .^. (b1 `shl` 6) .^. b2) .&. 2097151) * (-1640531535)) `zshr` 18

-- | Cross-backend bit-exact 15-bit multiplicative hash of 4 normalized bytes (0..255).
-- | Same 21-bit folded domain -> single native 32-bit wrapping multiply on all backends.
hash4 :: Int -> Int -> Int -> Int -> Int
hash4 b0 b1 b2 b3 =
  (((((b0 .|. (b1 `shl` 8) .|. (b2 `shl` 13)) + (b3 `shl` 5)) .&. 2097151) * (-1640531535)) `zshr` 17)

-- | Pure zero-reread match extension starting at offset `ml` (compiles via `__vborrow`
-- | with zero `input` clone, zero `STRef`, and zero `OnceCell` checks).
extendMatch :: Array Int -> Int -> Int -> Int -> Int -> Int
extendMatch input cand pos ml maxLen
  | ml + 4 <= maxLen =
      if unsafeIdx input (cand + ml) /= unsafeIdx input (pos + ml) then ml
      else if unsafeIdx input (cand + ml + 1) /= unsafeIdx input (pos + ml + 1) then ml + 1
      else if unsafeIdx input (cand + ml + 2) /= unsafeIdx input (pos + ml + 2) then ml + 2
      else if unsafeIdx input (cand + ml + 3) /= unsafeIdx input (pos + ml + 3) then ml + 3
      else extendMatch input cand pos (ml + 4) maxLen
  | ml < maxLen && unsafeIdx input (cand + ml) == unsafeIdx input (pos + ml) =
      extendMatch input cand pos (ml + 1) maxLen
  | otherwise = ml

-- | Search the 4-byte hash chain starting at `firstCand` for a match longer than `minBest`
-- | (pass 3 for a fresh 4+ byte match, or `prevLen` >= 3 for lazy matching).
-- | Takes 8 parameters (<= 12 direct-effect limit in purust/gopurs) by packing:
-- | - `limitNice  = (limit << 16) | niceLen`
-- | - `minBestEnd = (minBest << 16) | (endByte0 << 8) | endPrev0`
-- | - `b012       = b0 | (b1 << 8) | (b2 << 16)`
-- | Uses `_ <- STRef.write ...` instead of `void` to avoid TLS `Data_Unit_unit()` checks
-- | inside the hot chain loop.
-- | Packs result as `(bestLen `shl` 16) .|. bestDist` (0 if no match > minBest).
findBestMatch
  :: forall h
   . Array Int
  -> STArray h Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST h Int
findBestMatch input prevTbl pos firstCand maxLen limitNice minBestEnd b012 = do
  let minBest = minBestEnd `zshr` 16
  let minPos = max 0 (pos - windowSize)
  if maxLen < 4 || firstCand < minPos || minBest >= maxLen then
    pure 0
  else do
    let limit = limitNice `zshr` 16
    let niceLen = limitNice .&. 65535
    let endByte0 = (minBestEnd `zshr` 8) .&. 255
    let endPrev0 = minBestEnd .&. 255
    let b0 = b012 .&. 255
    let b1 = (b012 `zshr` 8) .&. 255
    let b2 = (b012 `zshr` 16) .&. 255

    bestLenRef <- STRef.new minBest
    bestDistRef <- STRef.new 0
    endByteRef <- STRef.new endByte0
    endPrevRef <- STRef.new endPrev0
    candRef <- STRef.new firstCand
    remRef <- STRef.new limit

    ST.while (do
      c <- STRef.read candRef
      if c < minPos then pure false
      else do
        r <- STRef.read remRef
        pure (r > 0)
    ) do
      cand <- STRef.read candRef
      rem <- STRef.read remRef
      _ <- STRef.write (rem - 1) remRef
      bestLen <- STRef.read bestLenRef
      endByte <- STRef.read endByteRef
      endPrev <- STRef.read endPrevRef
      if unsafeIdx input (cand + bestLen) == endByte
        && unsafeIdx input (cand + bestLen - 1) == endPrev
        && unsafeIdx input cand == b0
        && unsafeIdx input (cand + 1) == b1
        && unsafeIdx input (cand + 2) == b2
      then do
        let mLen = extendMatch input cand pos 3 maxLen
        if mLen > bestLen then do
          _ <- STRef.write mLen bestLenRef
          _ <- STRef.write (pos - cand) bestDistRef
          if mLen >= niceLen || mLen >= maxLen then do
            _ <- STRef.write 0 remRef
            pure unit
          else do
            _ <- STRef.write (unsafeIdx input (pos + mLen)) endByteRef
            _ <- STRef.write (unsafeIdx input (pos + mLen - 1)) endPrevRef
            pure unit
        else
          pure unit
      else
        pure unit
      nextCand <- unsafePartial (STArrayPartial.peek (cand .&. windowMask) prevTbl)
      _ <- STRef.write (if nextCand >= cand then -1 else nextCand) candRef
      pure unit

    finalDist <- STRef.read bestDistRef
    if finalDist == 0 then
      pure 0
    else do
      finalLen <- STRef.read bestLenRef
      pure ((finalLen `shl` 16) .|. finalDist)

-- | Insert a single position into both `head3` (1-slot direct 3-byte table) and
-- | `head4`/`prev4` (4-byte hash chain). Stashes the previous `head3` candidate in
-- | `head3[hash3Size]` and returns the previous `head4` head (or `-1` if `pos + 3 >= n`).
insertPos :: forall h. Array Int -> Int -> Int -> STArray h Int -> STArray h Int -> STArray h Int -> ST h Int
insertPos input pos n head3 head4 prev4 = do
  let b0 = unsafeIdx input pos
  let b1 = unsafeIdx input (pos + 1)
  let b2 = unsafeIdx input (pos + 2)
  let h3 = hash3 b0 b1 b2
  prev3 <- unsafePartial (STArrayPartial.peek h3 head3)
  unsafePartial (STArrayPartial.poke h3 pos head3)
  unsafePartial (STArrayPartial.poke hash3Size prev3 head3)
  if pos + 3 < n then do
    let h4 = hash4 b0 b1 b2 (unsafeIdx input (pos + 3))
    prev4Head <- unsafePartial (STArrayPartial.peek h4 head4)
    unsafePartial (STArrayPartial.poke (pos .&. windowMask) prev4Head prev4)
    unsafePartial (STArrayPartial.poke h4 pos head4)
    pure (prev4Head .|. 0)
  else
    pure (-1)

-- | Lazy-probe position insert: updates `head3` (no stash read) and `head4`/`prev4`.
insertPosLazy :: forall h. Array Int -> Int -> Int -> STArray h Int -> STArray h Int -> STArray h Int -> ST h Int
insertPosLazy input pos n head3 head4 prev4 = do
  let b0 = unsafeIdx input pos
  let b1 = unsafeIdx input (pos + 1)
  let b2 = unsafeIdx input (pos + 2)
  unsafePartial (STArrayPartial.poke (hash3 b0 b1 b2) pos head3)
  if pos + 3 < n then do
    let h4 = hash4 b0 b1 b2 (unsafeIdx input (pos + 3))
    prev4Head <- unsafePartial (STArrayPartial.peek h4 head4)
    unsafePartial (STArrayPartial.poke (pos .&. windowMask) prev4Head prev4)
    unsafePartial (STArrayPartial.poke h4 pos head4)
    pure (prev4Head .|. 0)
  else
    pure (-1)

-- | Bulk-insert hash positions `[start, end)` after emitting a match (`end <= n - 2`).
insertRange :: forall h. Array Int -> Int -> Int -> Int -> STArray h Int -> STArray h Int -> STArray h Int -> ST h Unit
insertRange input start end n head3 head4 prev4 =
  ST.for start end \p -> do
    let b0 = unsafeIdx input p
    let b1 = unsafeIdx input (p + 1)
    let b2 = unsafeIdx input (p + 2)
    unsafePartial (STArrayPartial.poke (hash3 b0 b1 b2) p head3)
    if p + 3 < n then do
      let h4 = hash4 b0 b1 b2 (unsafeIdx input (p + 3))
      prevHead <- unsafePartial (STArrayPartial.peek h4 head4)
      unsafePartial (STArrayPartial.poke (p .&. windowMask) prevHead prev4)
      unsafePartial (STArrayPartial.poke h4 p head4)
    else
      pure unit

-- | Insert hash entries after emitting a match ending at `matchEnd`.
-- | For long matches (`doFull == false`), inserts only the trailing position so RLE runs keep dist=1.
afterMatchInsert :: forall h. Array Int -> Int -> Int -> Int -> Boolean -> STArray h Int -> STArray h Int -> STArray h Int -> ST h Unit
afterMatchInsert input start matchEnd n doFull head3 head4 prev4 =
  if doFull then do
    let insEnd = min matchEnd (n - 2)
    if start < insEnd then
      insertRange input start insEnd n head3 head4 prev4
    else
      pure unit
  else do
    let pLast = matchEnd - 1
    if pLast >= start && pLast + 2 < n then do
      let b0 = unsafeIdx input pLast
      let b1 = unsafeIdx input (pLast + 1)
      let b2 = unsafeIdx input (pLast + 2)
      unsafePartial (STArrayPartial.poke (hash3 b0 b1 b2) pLast head3)
      if pLast + 3 < n then do
        let h4 = hash4 b0 b1 b2 (unsafeIdx input (pLast + 3))
        prevLast <- unsafePartial (STArrayPartial.peek h4 head4)
        unsafePartial (STArrayPartial.poke (pLast .&. windowMask) prevLast prev4)
        unsafePartial (STArrayPartial.poke h4 pLast head4)
      else
        pure unit
    else
      pure unit

-- | Append one literal token and increment its frequency.
recordLiteral :: forall h. Int -> Int -> STArray h Int -> STArray h Int -> ST h Unit
recordLiteral byte tc tokens litFreqs = do
  unsafePartial (STArrayPartial.poke tc byte tokens)
  lf <- unsafePartial (STArrayPartial.peek byte litFreqs)
  unsafePartial (STArrayPartial.poke byte (lf + 1) litFreqs)

-- | Append one (length, distance) match token and increment literal/distance frequencies.
recordMatch
  :: forall h
   . Array Int
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> STArray h Int
  -> STArray h Int
  -> STArray h Int
  -> ST h Unit
recordMatch lenCodeTbl dCodeTbl mLen mDist tc tokens litFreqs distFreqs = do
  let packed = matchFlag .|. ((mLen - 3) `shl` 15) .|. (mDist - 1)
  unsafePartial (STArrayPartial.poke tc packed tokens)
  let lSym = 257 + unsafeIdx lenCodeTbl mLen
  lf <- unsafePartial (STArrayPartial.peek lSym litFreqs)
  unsafePartial (STArrayPartial.poke lSym (lf + 1) litFreqs)
  let dCode = if mDist <= 256 then unsafeIdx dCodeTbl (mDist - 1) else unsafeIdx dCodeTbl (256 + ((mDist - 1) `zshr` 7))
  df <- unsafePartial (STArrayPartial.peek dCode distFreqs)
  unsafePartial (STArrayPartial.poke dCode (df + 1) distFreqs)

-- | Reset frequency tables after flushing a block.
resetFreqs :: forall h. STArray h Int -> STArray h Int -> ST h Unit
resetFreqs litFreqs distFreqs = do
  ST.for 0 286 \i -> unsafePartial (STArrayPartial.poke i 0 litFreqs)
  ST.for 0 30 \i -> unsafePartial (STArrayPartial.poke i 0 distFreqs)

-- | Main LZ77 sliding-window compressor with optional lazy matching and block flushing.
-- | All 5 working STArrays (`headTbl`, `prevTbl`, `tokens`, `litFreqs`, `distFreqs`) stay
-- | private to `__st` workers and direct `STArray.Partial` ops so AOT compilers allocate them
-- | as lock-free scratch vectors and scalarize every STRef.
deflateLZ77
  :: forall h
   . BitWriter h
  -> LevelConfig
  -> BlockMode
  -> Array Int
  -> Array Int
  -> Array Int
  -> ST h Unit
deflateLZ77 w cfg blockMode input lenCodeTbl dCodeTbl = do
  let n = Array.length input
  if n == 0 then do
    litTmp <- STArray.unsafeThaw (Array.replicate 286 0)
    unsafePartial (STArrayPartial.poke 256 1 litTmp)
    emptyLit <- STArray.unsafeFreeze litTmp
    let emptyDist = Array.replicate 30 0
    plan <- prepareBlock w blockMode true input 0 0 emptyLit emptyDist
    if plan.mode /= 0 then
      writeEncodedTokens w.out w.bufRef w.cntRef [] 0 plan.encTbl matchEncTable
    else
      pure unit
  else do
    let maxChain = cfg.maxChain
    let goodLen = cfg.goodLen
    let niceLen = cfg.niceLen
    let maxLazy = cfg.maxLazy
    let maxInsert = cfg.maxInsert
    let reducedChain = max 1 (maxChain `zshr` 2)

    head3 <- STArray.unsafeThaw (Array.replicate (hash3Size + 1) (-1))
    head4 <- STArray.unsafeThaw (Array.replicate hash4Size (-1))
    prev4 <- STArray.unsafeThaw (Array.replicate windowSize (-1))
    tokens <- STArray.unsafeThaw (Array.replicate maxBlockTokens 0)
    litFreqs <- STArray.unsafeThaw (Array.replicate 286 0)
    distFreqs <- STArray.unsafeThaw (Array.replicate 30 0)

    tokCountRef <- STRef.new 0
    blockStartRef <- STRef.new 0
    posRef <- STRef.new 0

    -- Pending match state for lazy matching (levels 4..6)
    hasPrevRef <- STRef.new false
    prevPosRef <- STRef.new 0
    prevLenRef <- STRef.new 0
    prevDistRef <- STRef.new 0

    ST.while ((_ < n) <$> STRef.read posRef) do
      pos <- STRef.read posRef
      hasPrev <- STRef.read hasPrevRef

      if not hasPrev then do
        if pos + 2 < n then do
          c4 <- insertPos input pos n head3 head4 prev4
          c3 <- unsafePartial (STArrayPartial.peek hash3Size head3)
          let b0 = unsafeIdx input pos
          let b1 = unsafeIdx input (pos + 1)
          let b2 = unsafeIdx input (pos + 2)
          let minPos = max 0 (pos - windowSize)
          let maxLen0 = min maxMatch (n - pos)
          found4 <-
            if c4 >= minPos && maxLen0 >= 4 then do
              let b3 = unsafeIdx input (pos + 3)
              let limit0 = if 3 >= goodLen then reducedChain else maxChain
              let b012 = b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16)
              let minBestEnd0 = (3 `shl` 16) .|. (b3 `shl` 8) .|. b2
              findBestMatch input prev4 pos c4 maxLen0 ((limit0 `shl` 16) .|. niceLen) minBestEnd0 b012
            else
              pure 0
          let
            found =
              if found4 /= 0 then found4
              else if c3 >= minPos && (pos - c3) <= maxDist3 && unsafeIdx input c3 == b0 && unsafeIdx input (c3 + 1) == b1 && unsafeIdx input (c3 + 2) == b2 then
                (3 `shl` 16) .|. (pos - c3)
              else
                0
          if found /= 0 then do
            let mLen = found `zshr` 16
            let mDist = found .&. 65535
            if maxLazy > 0 && mLen < maxLazy && pos + 3 < n then do
              void (STRef.write true hasPrevRef)
              void (STRef.write (pos .|. 0) prevPosRef)
              void (STRef.write mLen prevLenRef)
              void (STRef.write mDist prevDistRef)
              void (STRef.write (pos + 1) posRef)
            else do
              tc0 <- STRef.read tokCountRef
              recordMatch lenCodeTbl dCodeTbl mLen mDist tc0 tokens litFreqs distFreqs
              void (STRef.write (tc0 + 1) tokCountRef)
              let nextPos = pos + mLen
              afterMatchInsert input (pos + 1) nextPos n (mLen <= maxInsert) head3 head4 prev4
              void (STRef.write nextPos posRef)
          else do
            tc0 <- STRef.read tokCountRef
            recordLiteral b0 tc0 tokens litFreqs
            void (STRef.write (tc0 + 1) tokCountRef)
            void (STRef.write (pos + 1) posRef)
        else do
          tc0 <- STRef.read tokCountRef
          recordLiteral (unsafeIdx input pos) tc0 tokens litFreqs
          void (STRef.write (tc0 + 1) tokCountRef)
          void (STRef.write (pos + 1) posRef)
      else do
        -- Pending lazy match at prevPos = pos - 1 (caller guaranteed pos + 2 < n).
        pPos <- STRef.read prevPosRef
        pLen <- STRef.read prevLenRef
        pDist <- STRef.read prevDistRef
        c4 <- insertPosLazy input pos n head3 head4 prev4
        let minPos = max 0 (pos - windowSize)
        let maxLenHere = min maxMatch (n - pos)
        found <-
          if c4 >= minPos && pLen < maxLenHere then do
            let b0 = unsafeIdx input pos
            let b1 = unsafeIdx input (pos + 1)
            let b2 = unsafeIdx input (pos + 2)
            let limitL = if pLen >= goodLen then reducedChain else maxChain
            let eb = unsafeIdx input (pos + pLen)
            let ep = unsafeIdx input (pos + pLen - 1)
            let b012 = b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16)
            let minBestEndL = (pLen `shl` 16) .|. (eb `shl` 8) .|. ep
            findBestMatch input prev4 pos c4 maxLenHere ((limitL `shl` 16) .|. niceLen) minBestEndL b012
          else
            pure 0
        if found /= 0 then do
          -- Better match found at pos: emit previous position as literal and update/emit new match.
          tc0 <- STRef.read tokCountRef
          recordLiteral (unsafeIdx input pPos) tc0 tokens litFreqs
          let tc1 = tc0 + 1
          let mLen = found `zshr` 16
          let mDist = found .&. 65535
          if mLen < maxLazy && pos + 3 < n then do
            void (STRef.write tc1 tokCountRef)
            void (STRef.write (pos .|. 0) prevPosRef)
            void (STRef.write mLen prevLenRef)
            void (STRef.write mDist prevDistRef)
            void (STRef.write (pos + 1) posRef)
          else do
            void (STRef.write false hasPrevRef)
            recordMatch lenCodeTbl dCodeTbl mLen mDist tc1 tokens litFreqs distFreqs
            void (STRef.write (tc1 + 1) tokCountRef)
            let nextPos = pos + mLen
            afterMatchInsert input (pos + 1) nextPos n (mLen <= maxInsert) head3 head4 prev4
            void (STRef.write nextPos posRef)
        else do
          -- Previous match wins: emit pending match at pPos (pos = pPos + 1 was already inserted).
          void (STRef.write false hasPrevRef)
          tc0 <- STRef.read tokCountRef
          recordMatch lenCodeTbl dCodeTbl pLen pDist tc0 tokens litFreqs distFreqs
          void (STRef.write (tc0 + 1) tokCountRef)
          let nextPos = pPos + pLen
          afterMatchInsert input (pPos + 2) nextPos n (pLen <= maxInsert) head3 head4 prev4
          void (STRef.write nextPos posRef)

      -- Single unified block-flush check at loop tail (leaves room for up to 2 tokens next iter).
      tcNow <- STRef.read tokCountRef
      hpNow <- STRef.read hasPrevRef
      emittedEnd <- if hpNow then STRef.read prevPosRef else STRef.read posRef
      bStart <- STRef.read blockStartRef
      if tcNow >= (maxBlockTokens - 1) || (emittedEnd - bStart) >= maxBlockRawSoft then do
        let isFin = (not hpNow) && emittedEnd >= n
        unsafePartial (STArrayPartial.poke 256 1 litFreqs)
        litTmp <- STArray.unsafeThaw (Array.replicate 286 0)
        ST.for 0 286 \i -> do
          v <- unsafePartial (STArrayPartial.peek i litFreqs)
          unsafePartial (STArrayPartial.poke i v litTmp)
        litFreqsArr <- STArray.unsafeFreeze litTmp
        distTmp <- STArray.unsafeThaw (Array.replicate 30 0)
        ST.for 0 30 \i -> do
          v <- unsafePartial (STArrayPartial.peek i distFreqs)
          unsafePartial (STArrayPartial.poke i v distTmp)
        distFreqsArr <- STArray.unsafeFreeze distTmp
        plan <- prepareBlock w blockMode isFin input bStart (emittedEnd - bStart) litFreqsArr distFreqsArr
        if plan.mode /= 0 then do
          tokTmp <- STArray.unsafeThaw (Array.replicate tcNow 0)
          ST.for 0 tcNow \i -> do
            v <- unsafePartial (STArrayPartial.peek i tokens)
            unsafePartial (STArrayPartial.poke i v tokTmp)
          tokArr <- STArray.unsafeFreeze tokTmp
          writeEncodedTokens w.out w.bufRef w.cntRef tokArr tcNow plan.encTbl matchEncTable
        else
          pure unit
        void (STRef.write 0 tokCountRef)
        void (STRef.write emittedEnd blockStartRef)
        resetFreqs litFreqs distFreqs
      else
        pure unit

    -- Flush any remaining pending lazy match (defensive; normally cleared before loop exit)
    hasPrevEnd <- STRef.read hasPrevRef
    if hasPrevEnd then do
      pLen <- STRef.read prevLenRef
      pDist <- STRef.read prevDistRef
      tc0 <- STRef.read tokCountRef
      recordMatch lenCodeTbl dCodeTbl pLen pDist tc0 tokens litFreqs distFreqs
      void (STRef.write (tc0 + 1) tokCountRef)
    else
      pure unit

    -- Flush final block if not already flushed as final at end of input
    bStartFinal <- STRef.read blockStartRef
    tcFinal <- STRef.read tokCountRef
    if bStartFinal < n || tcFinal > 0 then do
      unsafePartial (STArrayPartial.poke 256 1 litFreqs)
      litTmp <- STArray.unsafeThaw (Array.replicate 286 0)
      ST.for 0 286 \i -> do
        v <- unsafePartial (STArrayPartial.peek i litFreqs)
        unsafePartial (STArrayPartial.poke i v litTmp)
      litFreqsArr <- STArray.unsafeFreeze litTmp
      distTmp <- STArray.unsafeThaw (Array.replicate 30 0)
      ST.for 0 30 \i -> do
        v <- unsafePartial (STArrayPartial.peek i distFreqs)
        unsafePartial (STArrayPartial.poke i v distTmp)
      distFreqsArr <- STArray.unsafeFreeze distTmp
      plan <- prepareBlock w blockMode true input bStartFinal (n - bStartFinal) litFreqsArr distFreqsArr
      if plan.mode /= 0 then do
        tokTmp <- STArray.unsafeThaw (Array.replicate tcFinal 0)
        ST.for 0 tcFinal \i -> do
          v <- unsafePartial (STArrayPartial.peek i tokens)
          unsafePartial (STArrayPartial.poke i v tokTmp)
        tokArr <- STArray.unsafeFreeze tokTmp
        writeEncodedTokens w.out w.bufRef w.cntRef tokArr tcFinal plan.encTbl matchEncTable
      else
        pure unit
    else
      pure unit

type BlockPlan =
  { mode :: Int -- 0 = Stored (already emitted), 1 = Fixed, 2 = Dynamic
  , encTbl :: Array Int -- combined packed table: [0..285]=lit/len, [286..315]=dist
  }

-- | Choose between Stored (0), Fixed (1), and Dynamic (2) for one buffered block,
-- | emit either the complete Stored block or the Fixed/Dynamic header bits to `w`,
-- | and return the combined packed encode table for `writeEncodedTokens`.
prepareBlock
  :: forall h
   . BitWriter h
  -> BlockMode
  -> Boolean
  -> Array Int
  -> Int
  -> Int
  -> Array Int
  -> Array Int
  -> ST h BlockPlan
prepareBlock w blockMode isFinal input blockStart rawLen litFreqsFrozen distFreqsFrozen = do
  if blockMode == ForceStored then do
    writeStoredBlock w isFinal input blockStart rawLen
    pure { mode: 0, encTbl: [] }
  else if blockMode == ForceFixed then do
    writeBits w ((if isFinal then 1 else 0) .|. (1 `shl` 1)) 3
    pure { mode: 1, encTbl: fixedCombinedPacked }
  else do
    -- Compute Stored cost (bits)
    curCnt <- STRef.read w.cntRef
    let padBits = (8 - ((curCnt + 3) .&. 7)) .&. 7
    let storedBits = 3 + padBits + 32 + rawLen * 8

    -- Compute Fixed cost (bits)
    let lenExTbl = lengthExtra
    let fixLitTbl = fixedLitLenLengths
    let dExTbl = distExtra
    fixedBitsRef <- STRef.new 3
    ST.for 0 286 \sym -> do
      let f = unsafeIdx litFreqsFrozen sym
      if f > 0 then do
        let extra = if sym >= 257 then unsafeIdx lenExTbl (sym - 257) else 0
        let bits = unsafeIdx fixLitTbl sym + extra
        fb <- STRef.read fixedBitsRef
        void (STRef.write (fb + f * bits) fixedBitsRef)
      else
        pure unit
    ST.for 0 30 \sym -> do
      let f = unsafeIdx distFreqsFrozen sym
      if f > 0 then do
        let bits = 5 + unsafeIdx dExTbl sym
        fb <- STRef.read fixedBitsRef
        void (STRef.write (fb + f * bits) fixedBitsRef)
      else
        pure unit
    fixedBits <- STRef.read fixedBitsRef

    -- Build optimal Dynamic Huffman trees via Package-Merge
    let litLens = buildCodeLengths litFreqsFrozen 286 15
    let distLens = buildCodeLengths distFreqsFrozen 30 15

    let hlit = findTrimmedCount litLens 286 257
    let hdist = findTrimmedCount distLens 30 1

    -- RLE-encode combined (litLens[0..hlit) ++ distLens[0..hdist))
    rle <- encodeCodeLengthsRLE litLens hlit distLens hdist
    let clLens = buildCodeLengths rle.clFreqs 19 7
    let hclen = findHclen clLens

    -- Exact Dynamic cost in bits
    dynBitsRef <- STRef.new (3 + 5 + 5 + 4 + hclen * 3)
    ST.for 0 19 \sym -> do
      let f = unsafeIdx rle.rawClFreqs sym
      if f > 0 then do
        let ex = if sym == 16 then 2 else if sym == 17 then 3 else if sym == 18 then 7 else 0
        let bits = unsafeIdx clLens sym + ex
        db <- STRef.read dynBitsRef
        void (STRef.write (db + f * bits) dynBitsRef)
      else
        pure unit
    ST.for 0 hlit \sym -> do
      let f = unsafeIdx litFreqsFrozen sym
      if f > 0 then do
        let extra = if sym >= 257 then unsafeIdx lenExTbl (sym - 257) else 0
        let bits = unsafeIdx litLens sym + extra
        db <- STRef.read dynBitsRef
        void (STRef.write (db + f * bits) dynBitsRef)
      else
        pure unit
    ST.for 0 hdist \sym -> do
      let f = unsafeIdx distFreqsFrozen sym
      if f > 0 then do
        let bits = unsafeIdx distLens sym + unsafeIdx dExTbl sym
        db <- STRef.read dynBitsRef
        void (STRef.write (db + f * bits) dynBitsRef)
      else
        pure unit
    dynBits <- STRef.read dynBitsRef

    if blockMode == ForceDynamic then do
      writeDynamicHeader w isFinal hlit hdist hclen clLens rle.syms rle.extras
      pure { mode: 2, encTbl: buildCombinedPackedCodes litLens distLens }
    else if rawLen <= maxStoredBlock && storedBits <= fixedBits && storedBits <= dynBits then do
      writeStoredBlock w isFinal input blockStart rawLen
      pure { mode: 0, encTbl: [] }
    else if fixedBits <= dynBits then do
      writeBits w ((if isFinal then 1 else 0) .|. (1 `shl` 1)) 3
      pure { mode: 1, encTbl: fixedCombinedPacked }
    else do
      writeDynamicHeader w isFinal hlit hdist hclen clLens rle.syms rle.extras
      pure { mode: 2, encTbl: buildCombinedPackedCodes litLens distLens }

-- | Find smallest count >= minCount such that all entries at index >= count are 0.
findTrimmedCount :: Array Int -> Int -> Int -> Int
findTrimmedCount arr maxCount minCount = go maxCount
  where
  go n
    | n > minCount && unsafeIdx arr (n - 1) == 0 = go (n - 1)
    | otherwise = n

-- | Find smallest hclen in 4..19 such that all remaining codeLengthOrder slots are 0.
findHclen :: Array Int -> Int
findHclen clLens = go codeLengthOrder 19
  where
  go order n
    | n > 4 && unsafeIdx clLens (unsafeIdx order (n - 1)) == 0 = go order (n - 1)
    | otherwise = n

-- | RFC 1951 Section 3.2.7 RLE encoding of combined litlen + dist code lengths.
-- | Ensures at least 2 symbols have nonzero frequency in `clFreqs` so the precode
-- | Huffman tree is always complete (required by zlib's strict CODES validator).
encodeCodeLengthsRLE
  :: forall h
   . Array Int
  -> Int
  -> Array Int
  -> Int
  -> ST h
       { syms :: Array Int
       , extras :: Array Int
       , clFreqs :: Array Int
       , rawClFreqs :: Array Int
       }
encodeCodeLengthsRLE litLens hlit distLens hdist = do
  let total = hlit + hdist
  combined <- STArray.unsafeThaw (Array.replicate total 0)
  ST.for 0 hlit \i -> unsafePartial (STArrayPartial.poke i (unsafeIdx litLens i) combined)
  ST.for 0 hdist \i -> unsafePartial (STArrayPartial.poke (hlit + i) (unsafeIdx distLens i) combined)
  combFrozen <- STArray.unsafeFreeze combined

  syms <- STArray.new
  extras <- STArray.new
  clFreqs <- STArray.unsafeThaw (Array.replicate 19 0)

  let
    emit :: Int -> Int -> ST h Unit
    emit sym extraVal = do
      void (STArray.push sym syms)
      void (STArray.push extraVal extras)
      f <- unsafePartial (STArrayPartial.peek sym clFreqs)
      unsafePartial (STArrayPartial.poke sym (f + 1) clFreqs)

  iRef <- STRef.new 0
  ST.while ((_ < total) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let cur = unsafeIdx combFrozen i
    runRef <- STRef.new 1
    ST.while (do
      r <- STRef.read runRef
      pure (i + r < total && unsafeIdx combFrozen (i + r) == cur)
    ) do
      r <- STRef.read runRef
      void (STRef.write (r + 1) runRef)
    runLen <- STRef.read runRef

    if cur == 0 then do
      remRef <- STRef.new runLen
      ST.while ((_ > 0) <$> STRef.read remRef) do
        rem <- STRef.read remRef
        if rem >= 11 then do
          let chunk = min 138 rem
          emit 18 (chunk - 11)
          void (STRef.write (rem - chunk) remRef)
        else if rem >= 3 then do
          emit 17 (rem - 3)
          void (STRef.write 0 remRef)
        else do
          emit 0 0
          void (STRef.write (rem - 1) remRef)
    else do
      emit cur 0
      remRef <- STRef.new (runLen - 1)
      ST.while ((_ > 0) <$> STRef.read remRef) do
        rem <- STRef.read remRef
        if rem >= 3 then do
          let chunk = min 6 rem
          emit 16 (chunk - 3)
          void (STRef.write (rem - chunk) remRef)
        else do
          emit cur 0
          void (STRef.write (rem - 1) remRef)

    void (STRef.write (i + runLen) iRef)

  rawClFreqsFrozen <- STArray.freeze clFreqs

  activeRef <- STRef.new 0
  onlySymRef <- STRef.new 0
  ST.for 0 19 \s -> do
    f <- unsafePartial (STArrayPartial.peek s clFreqs)
    if f > 0 then do
      a <- STRef.read activeRef
      void (STRef.write (a + 1) activeRef)
      void (STRef.write s onlySymRef)
    else
      pure unit
  active <- STRef.read activeRef
  if active == 1 then do
    onlySym <- STRef.read onlySymRef
    let dummySym = if onlySym == 0 then 1 else 0
    unsafePartial (STArrayPartial.poke dummySym 1 clFreqs)
  else
    pure unit

  symsFrozen <- STArray.unsafeFreeze syms
  extrasFrozen <- STArray.unsafeFreeze extras
  clFreqsFrozen <- STArray.unsafeFreeze clFreqs
  pure
    { syms: symsFrozen
    , extras: extrasFrozen
    , clFreqs: clFreqsFrozen
    , rawClFreqs: rawClFreqsFrozen
    }

-- | Emit a dynamic Huffman block header (BTYPE=2) without taking `tokens` so the caller's
-- | token buffer stays unboxed as a scratch vector.
writeDynamicHeader
  :: forall h
   . BitWriter h
  -> Boolean
  -> Int
  -> Int
  -> Int
  -> Array Int
  -> Array Int
  -> Array Int
  -> ST h Unit
writeDynamicHeader w isFinal hlit hdist hclen clLens rleSyms rleExtras = do
  writeBits w ((if isFinal then 1 else 0) .|. (2 `shl` 1)) 3
  writeBits w (hlit - 257) 5
  writeBits w (hdist - 1) 5
  writeBits w (hclen - 4) 4
  let order = codeLengthOrder
  ST.for 0 hclen \i ->
    writeBits w (unsafeIdx clLens (unsafeIdx order i)) 3

  let clEnc = buildEncodeCodes clLens
  let nRle = Array.length rleSyms
  ST.for 0 nRle \i -> do
    let sym = unsafeIdx rleSyms i
    let extraVal = unsafeIdx rleExtras i
    writeBits w (unsafeIdx clEnc.codes sym) (unsafeIdx clEnc.lengths sym)
    if sym == 16 then
      writeBits w extraVal 2
    else if sym == 17 then
      writeBits w extraVal 3
    else if sym == 18 then
      writeBits w extraVal 7
    else
      pure unit

-- | Emit buffered LZ77 tokens + EOB symbol 256 using combined packed Huffman codes.
-- | Takes `tokArr`, `encTbl` ([0..285]=lit/len, [286..315]=dist), and `matchTbl` as
-- | 3 immutable array parameters so all 3 are slice-hoisted while `tokens` in `deflateLZ77`
-- | stays a private scratch vector.
writeEncodedTokens
  :: forall h
   . STArray h Int
  -> STRef h Int
  -> STRef h Int
  -> Array Int
  -> Int
  -> Array Int
  -> Array Int
  -> ST h Unit
writeEncodedTokens out outBufRef outCntRef tokArr tokCount encTbl matchTbl = do
  initBuf <- STRef.read outBufRef
  initCnt <- STRef.read outCntRef
  bufRef <- STRef.new initBuf
  cntRef <- STRef.new initCnt

  ST.for 0 tokCount \i -> do
    let tok = unsafeIdx tokArr i
    if (tok .&. matchFlag) == 0 then do
      let le = unsafeIdx encTbl tok
      let code = le `zshr` 5
      let len = le .&. 31
      buf0 <- STRef.read bufRef
      cnt0 <- STRef.read cntRef
      let b1 = buf0 .|. (code `shl` cnt0)
      let c1 = cnt0 + len
      if c1 >= 8 then do
        void (STArray.push (b1 .&. 255) out)
        let b2 = b1 `zshr` 8
        let c2 = c1 - 8
        if c2 >= 8 then do
          void (STArray.push (b2 .&. 255) out)
          _ <- STRef.write (b2 `zshr` 8) bufRef
          _ <- STRef.write (c2 - 8) cntRef
          pure unit
        else do
          _ <- STRef.write b2 bufRef
          _ <- STRef.write c2 cntRef
          pure unit
      else do
        _ <- STRef.write b1 bufRef
        _ <- STRef.write c1 cntRef
        pure unit
    else do
      let mLen = ((tok `zshr` 15) .&. 255) + 3
      let mDist = (tok .&. 32767) + 1
      let lenPacked = unsafeIdx matchTbl mLen
      let lCode = lenPacked `zshr` 8
      let lExBits = (lenPacked `zshr` 5) .&. 7
      let lExVal = lenPacked .&. 31
      let le = unsafeIdx encTbl (257 + lCode)
      let lCodeBits = le `zshr` 5
      let lBits = le .&. 31
      buf0 <- STRef.read bufRef
      cnt0 <- STRef.read cntRef
      let bL0 = buf0 .|. (lCodeBits `shl` cnt0)
      let cL0 = cnt0 + lBits
      let bL1 = if lExBits > 0 then bL0 .|. (lExVal `shl` cL0) else bL0
      let cL1 = cL0 + lExBits
      bA <-
        if cL1 >= 8 then do
          void (STArray.push (bL1 .&. 255) out)
          let b2 = bL1 `zshr` 8
          let c2 = cL1 - 8
          if c2 >= 8 then do
            void (STArray.push (b2 .&. 255) out)
            let b3 = b2 `zshr` 8
            let c3 = c2 - 8
            if c3 >= 8 then do
              void (STArray.push (b3 .&. 255) out)
              _ <- STRef.write (c3 - 8) cntRef
              pure (b3 `zshr` 8)
            else do
              _ <- STRef.write c3 cntRef
              pure b3
          else do
            _ <- STRef.write c2 cntRef
            pure b2
        else do
          _ <- STRef.write cL1 cntRef
          pure bL1

      let dCode = if mDist <= 256 then unsafeIdx matchTbl (258 + mDist) else unsafeIdx matchTbl (515 + ((mDist - 1) `zshr` 7))
      let de = unsafeIdx encTbl (286 + dCode)
      cA <- STRef.read cntRef
      let bD1 = bA .|. ((de `zshr` 5) `shl` cA)
      let cD1 = cA + (de .&. 31)
      bB <-
        if cD1 >= 8 then do
          void (STArray.push (bD1 .&. 255) out)
          let b2 = bD1 `zshr` 8
          let c2 = cD1 - 8
          if c2 >= 8 then do
            void (STArray.push (b2 .&. 255) out)
            _ <- STRef.write (c2 - 8) cntRef
            pure (b2 `zshr` 8)
          else do
            _ <- STRef.write c2 cntRef
            pure b2
        else do
          _ <- STRef.write cD1 cntRef
          pure bD1

      let dInfo = unsafeIdx matchTbl (771 + dCode)
      let dExBits = dInfo `zshr` 16
      if dExBits > 0 then do
        let dBase = dInfo .&. 65535
        cB <- STRef.read cntRef
        let bE1 = bB .|. ((mDist - dBase) `shl` cB)
        let cE1 = cB + dExBits
        if cE1 >= 8 then do
          void (STArray.push (bE1 .&. 255) out)
          let b2 = bE1 `zshr` 8
          let c2 = cE1 - 8
          if c2 >= 8 then do
            void (STArray.push (b2 .&. 255) out)
            _ <- STRef.write (b2 `zshr` 8) bufRef
            _ <- STRef.write (c2 - 8) cntRef
            pure unit
          else do
            _ <- STRef.write b2 bufRef
            _ <- STRef.write c2 cntRef
            pure unit
        else do
          _ <- STRef.write bE1 bufRef
          _ <- STRef.write cE1 cntRef
          pure unit
      else do
        _ <- STRef.write bB bufRef
        pure unit

  -- Emit end-of-block symbol 256 and sync back to BitWriter.
  eobBuf0 <- STRef.read bufRef
  eobCnt0 <- STRef.read cntRef
  let eobEntry = unsafeIdx encTbl 256
  let bEob = eobBuf0 .|. ((eobEntry `zshr` 5) `shl` eobCnt0)
  let cEob = eobCnt0 + (eobEntry .&. 31)
  if cEob >= 8 then do
    void (STArray.push (bEob .&. 255) out)
    let b2 = bEob `zshr` 8
    let c2 = cEob - 8
    if c2 >= 8 then do
      void (STArray.push (b2 .&. 255) out)
      _ <- STRef.write (b2 `zshr` 8) outBufRef
      _ <- STRef.write (c2 - 8) outCntRef
      pure unit
    else do
      _ <- STRef.write b2 outBufRef
      _ <- STRef.write c2 outCntRef
      pure unit
  else do
    _ <- STRef.write bEob outBufRef
    _ <- STRef.write cEob outCntRef
    pure unit
