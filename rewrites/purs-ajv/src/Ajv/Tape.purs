module Ajv.Tape
  ( module Ajv.TapeData
  , validateDoc
  , validateBatchBits
  ) where

import Prelude

import Ajv.Json (JValue(..))
import Ajv.Schema
  ( CompiledBatch(..)
  , CompiledSchema(..)
  , VmPools
  , maskArray
  , maskBool
  , maskInt
  , maskNull
  , maskNumber
  , maskObject
  , maskString
  , opFalse
  , opObjExact
  , opPrimConst
  , opStrLen
  , opStrPat
  )
import Ajv.TapeData
  ( DocBatch(..)
  , DocCold
  , JDoc(..)
  , evalTapeGeneral
  , evalTapeKeyPatSlow
  , evalTapePropNameSlow
  , evalTapeStrPatSlow
  , fromJDoc
  , fromJDocAt
  , tapeEqJValueComplex
  , toDocBatch
  , toJDoc
  , validateTapeUniqueLarge
  )
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Number as Number
import Partial.Unsafe (unsafePartial)

-- ============================================================================
-- High-Speed Modular Flat-Tape Bytecode Validator (`Ajv.Tape` v17e)
--
-- Cross-backend codegen invariants (`purjs`, `gopurs`, `purust`):
-- - Zero `void`, zero `pure unit`, all `STRef`s hold `Int` (`0`/`1` flags) and
--   every `ST.while` body returns `ST r Int`: eliminates 100% of `Data_Unit_unit()`
--   thread-local `OnceCell` calls in `purust`!
-- - Zero `when`, zero `map`, zero `STArray`, <= 8 args: 0 boxed `STRef`s in both
--   Go and Rust, 0 `___gopurs_rslab`.
-- - Self-tail-recursive ASCII regex runners (`runOpsFixedSwar`, `runOpsDfaAnc`,
--   `runOpsDfaUnanc`, `runOpsAsciiClass`, `runOpsLeadAsciiLoop`): `purust` hoists
--   `(ops, bytes)` ONCE at entry with ZERO `.array_get_int()` calls!
-- - Single-outer-`ST.while` container validators with tail-call looping on
--   recursive `opOneOfShape`, `opObjClosed`, and `opObjExact`!
-- ============================================================================

validateDoc :: CompiledSchema -> JDoc -> Boolean
validateDoc (CompiledSchema cs) (JDoc d) =
  case cs.rootOp of
    25 -> validateTapeObjClosed cs.ops cs.pools d.buf d.cold cs.rootPc d.root
    26 -> validateTapeOneOfShape cs.ops cs.pools d.buf d.cold cs.rootPc d.root
    0 -> validateTapeObjExact cs.ops cs.pools d.buf d.cold cs.rootPc d.root
    15 -> validateTapeAllOf cs.ops cs.pools d.buf d.cold (cs.rootPc + 2) (unsafePartial (Array.unsafeIndex cs.ops (cs.rootPc + 1))) d.root
    _ -> validateTapePc cs.ops cs.pools d.buf d.cold cs.rootPc d.root

-- | Validate an indexed batch of pre-parsed documents in a single contiguous tape arena
-- | against a compiled multi-schema registry, returning a 32-bit-packed validity bitset.
-- | Zero per-document reference-count cloning across all backends.
validateBatchBits :: CompiledBatch -> Array Int -> DocBatch -> Array Int
validateBatchBits (CompiledBatch sb) schemaIdxs (DocBatch db) =
  validateBatchBitsInner sb.ops sb.pools sb.rootPcs sb.rootOps schemaIdxs db.buf db.cold db.roots

validateBatchBitsInner
  :: Array Int
  -> VmPools
  -> Array Int
  -> Array Int
  -> Array Int
  -> Array Int
  -> DocCold
  -> Array Int
  -> Array Int
validateBatchBitsInner ops pools rootPcs rootOps schemaIdxs buf cold roots =
  let n = Array.length roots
  in if n <= 0 then []
     else ST.run do
       let nWords = (n + 31) `zshr` 5
       out <- STArray.new
       wiRef <- STRef.new 0
       biRef <- STRef.new 0
       wordRef <- STRef.new 0
       _ <- ST.while
         ( do
             wi <- STRef.read wiRef
             pure (wi < nWords)
         )
         ( do
             wi <- STRef.read wiRef
             let base = wi `shl` 5
             let lim = min 32 (n - base)
             _ <- STRef.write 0 biRef
             _ <- STRef.write 0 wordRef
             _ <- ST.while
               ( do
                   bi <- STRef.read biRef
                   pure (bi < lim)
               )
               ( do
                   bi <- STRef.read biRef
                   let idx = base + bi
                   let sIdx = unsafePartial (Array.unsafeIndex schemaIdxs idx)
                   let rPc = unsafePartial (Array.unsafeIndex rootPcs sIdx)
                   let rOp = unsafePartial (Array.unsafeIndex rootOps sIdx)
                   let rTi = unsafePartial (Array.unsafeIndex roots idx)
                   let
                     ok =
                       case rOp of
                         25 -> validateTapeObjClosed ops pools buf cold rPc rTi
                         26 -> validateTapeOneOfShape ops pools buf cold rPc rTi
                         0 -> validateTapeObjExact ops pools buf cold rPc rTi
                         15 -> validateTapeAllOf ops pools buf cold (rPc + 2) (unsafePartial (Array.unsafeIndex ops (rPc + 1))) rTi
                         _ -> validateTapePc ops pools buf cold rPc rTi
                   _ <-
                     if ok then do
                       curW <- STRef.read wordRef
                       STRef.write (curW .|. (1 `shl` bi)) wordRef
                     else pure 0
                   STRef.write (bi + 1) biRef
               )
             finalW <- STRef.read wordRef
             _ <- STArray.push finalW out
             STRef.write (wi + 1) wiRef
         )
       STArray.unsafeFreeze out

isLeafOp :: Int -> Boolean
isLeafOp op = (op >= opStrLen && op <= opFalse) || op == opPrimConst

eqIntSlice2 :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Boolean
eqIntSlice2 a aOff b bOff len i =
  if i + 3 < len then
    if unsafePartial (Array.unsafeIndex a (aOff + i)) == unsafePartial (Array.unsafeIndex b (bOff + i))
         && unsafePartial (Array.unsafeIndex a (aOff + i + 1)) == unsafePartial (Array.unsafeIndex b (bOff + i + 1))
         && unsafePartial (Array.unsafeIndex a (aOff + i + 2)) == unsafePartial (Array.unsafeIndex b (bOff + i + 2))
         && unsafePartial (Array.unsafeIndex a (aOff + i + 3)) == unsafePartial (Array.unsafeIndex b (bOff + i + 3)) then
      eqIntSlice2 a aOff b bOff len (i + 4)
    else false
  else if i >= len then true
  else if unsafePartial (Array.unsafeIndex a (aOff + i)) == unsafePartial (Array.unsafeIndex b (bOff + i)) then
    eqIntSlice2 a aOff b bOff len (i + 1)
  else false

-- ============================================================================
-- Zero-`.array_get_int()` Self-Tail-Recursive Flat-`ops` Regex Runners
-- ============================================================================

-- | 5-arg SWAR 4-bytes-at-a-time anchored fixed-length ASCII range matcher (`kind == 7`).
runOpsFixedSwar :: Array Int -> Int -> Array Int -> Int -> Int -> Boolean
runOpsFixedSwar ops pOff buf wi remW
  | remW <= 0 = true
  | otherwise =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        loW = unsafePartial (Array.unsafeIndex ops pOff)
        hiM = unsafePartial (Array.unsafeIndex ops (pOff + 1))
        m = -2139062144
      in if ((((w .|. m) - loW) .&. (hiM - w)) .&. m) == m then
           runOpsFixedSwar ops (pOff + 2) buf (wi + 1) (remW - 1)
         else false

-- | 6-arg 4x-unrolled pre-relocated anchored DFA (`kind == 5`).
-- | Zero multiply, zero `trBase +`, zero division, zero `.array_get_int()`!
runOpsDfaAnc :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Boolean
runOpsDfaAnc ops cmBase buf wi rem st
  | rem >= 4 =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        s1 = unsafePartial (Array.unsafeIndex ops (st + unsafePartial (Array.unsafeIndex ops (cmBase + (w .&. 0x7F)))))
      in if s1 < 0 then false
         else
           let s2 = unsafePartial (Array.unsafeIndex ops (s1 + unsafePartial (Array.unsafeIndex ops (cmBase + ((w `zshr` 8) .&. 0x7F)))))
           in if s2 < 0 then false
              else
                let s3 = unsafePartial (Array.unsafeIndex ops (s2 + unsafePartial (Array.unsafeIndex ops (cmBase + ((w `zshr` 16) .&. 0x7F)))))
                in if s3 < 0 then false
                   else
                     let s4 = unsafePartial (Array.unsafeIndex ops (s3 + unsafePartial (Array.unsafeIndex ops (cmBase + (w `zshr` 24)))))
                     in if s4 < 0 then false
                        else runOpsDfaAnc ops cmBase buf (wi + 1) (rem - 4) s4
  | rem == 0 = unsafePartial (Array.unsafeIndex ops st) == 1
  | otherwise =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        s1 = unsafePartial (Array.unsafeIndex ops (st + unsafePartial (Array.unsafeIndex ops (cmBase + (w .&. 0x7F)))))
      in if s1 < 0 then false
         else if rem == 1 then unsafePartial (Array.unsafeIndex ops s1) == 1
         else
           let s2 = unsafePartial (Array.unsafeIndex ops (s1 + unsafePartial (Array.unsafeIndex ops (cmBase + ((w `zshr` 8) .&. 0x7F)))))
           in if s2 < 0 then false
              else if rem == 2 then unsafePartial (Array.unsafeIndex ops s2) == 1
              else
                let s3 = unsafePartial (Array.unsafeIndex ops (s2 + unsafePartial (Array.unsafeIndex ops (cmBase + ((w `zshr` 16) .&. 0x7F)))))
                in if s3 < 0 then false
                   else unsafePartial (Array.unsafeIndex ops s3) == 1

-- | 7-arg pre-relocated unanchored DFA (`kind == 6`). Zero division, zero `.array_get_int()`!
runOpsDfaUnanc :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Int -> Boolean
runOpsDfaUnanc ops cmBase buf wi bi totalLen st
  | unsafePartial (Array.unsafeIndex ops st) == 1 = true
  | bi >= totalLen = false
  | otherwise =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        b = (w `zshr` ((bi .&. 3) * 8)) .&. 0x7F
        nxt = unsafePartial (Array.unsafeIndex ops (st + unsafePartial (Array.unsafeIndex ops (cmBase + b))))
      in if nxt < 0 then false
         else
           let nextBi = bi + 1
           in runOpsDfaUnanc ops cmBase buf (if (nextBi .&. 3) == 0 then wi + 1 else wi) nextBi totalLen nxt

-- | 5-arg 4x-unrolled ASCII class loop (`kind == 2`). Zero `.array_get_int()`!
runOpsAsciiClass :: Array Int -> Int -> Array Int -> Int -> Int -> Boolean
runOpsAsciiClass ops tblBase buf wi rem
  | rem >= 4 =
      let w = unsafePartial (Array.unsafeIndex buf wi)
      in if unsafePartial (Array.unsafeIndex ops (tblBase + (w .&. 0x7F))) == 1
              && unsafePartial (Array.unsafeIndex ops (tblBase + ((w `zshr` 8) .&. 0x7F))) == 1
              && unsafePartial (Array.unsafeIndex ops (tblBase + ((w `zshr` 16) .&. 0x7F))) == 1
              && unsafePartial (Array.unsafeIndex ops (tblBase + (w `zshr` 24))) == 1 then
           runOpsAsciiClass ops tblBase buf (wi + 1) (rem - 4)
         else false
  | rem == 0 = true
  | otherwise =
      let w = unsafePartial (Array.unsafeIndex buf wi)
      in if unsafePartial (Array.unsafeIndex ops (tblBase + (w .&. 0x7F))) /= 1 then false
         else if rem >= 2 && unsafePartial (Array.unsafeIndex ops (tblBase + ((w `zshr` 8) .&. 0x7F))) /= 1 then false
         else if rem >= 3 && unsafePartial (Array.unsafeIndex ops (tblBase + ((w `zshr` 16) .&. 0x7F))) /= 1 then false
         else true

-- | 6-arg self-tail-recursive lead + tail ASCII class loop (`kind == 4`). Zero `.array_get_int()`!
runOpsLeadAsciiLoop :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Boolean
runOpsLeadAsciiLoop ops tailBase buf wi rem leadBase
  | leadBase >= 0 =
      let w0 = unsafePartial (Array.unsafeIndex buf wi)
      in if unsafePartial (Array.unsafeIndex ops (leadBase + (w0 .&. 0x7F))) /= 1 then false
         else if rem == 1 then true
         else if unsafePartial (Array.unsafeIndex ops (tailBase + ((w0 `zshr` 8) .&. 0x7F))) /= 1 then false
         else if rem == 2 then true
         else if unsafePartial (Array.unsafeIndex ops (tailBase + ((w0 `zshr` 16) .&. 0x7F))) /= 1 then false
         else if rem == 3 then true
         else if unsafePartial (Array.unsafeIndex ops (tailBase + (w0 `zshr` 24))) /= 1 then false
         else if rem == 4 then true
         else runOpsLeadAsciiLoop ops tailBase buf (wi + 1) (rem - 4) (-1)
  | rem >= 4 =
      let w = unsafePartial (Array.unsafeIndex buf wi)
      in if unsafePartial (Array.unsafeIndex ops (tailBase + (w .&. 0x7F))) == 1
              && unsafePartial (Array.unsafeIndex ops (tailBase + ((w `zshr` 8) .&. 0x7F))) == 1
              && unsafePartial (Array.unsafeIndex ops (tailBase + ((w `zshr` 16) .&. 0x7F))) == 1
              && unsafePartial (Array.unsafeIndex ops (tailBase + (w `zshr` 24))) == 1 then
           runOpsLeadAsciiLoop ops tailBase buf (wi + 1) (rem - 4) (-1)
         else false
  | rem == 0 = true
  | otherwise =
      let w = unsafePartial (Array.unsafeIndex buf wi)
      in if unsafePartial (Array.unsafeIndex ops (tailBase + (w .&. 0x7F))) /= 1 then false
         else if rem >= 2 && unsafePartial (Array.unsafeIndex ops (tailBase + ((w `zshr` 8) .&. 0x7F))) /= 1 then false
         else if rem >= 3 && unsafePartial (Array.unsafeIndex ops (tailBase + ((w `zshr` 16) .&. 0x7F))) /= 1 then false
         else true

runOpsPrefixAsciiClass5 :: Array Int -> Int -> Array Int -> Int -> Int -> Boolean
runOpsPrefixAsciiClass5 ops rxOff buf baseOff totalLen =
  if totalLen <= 0 then false
  else ST.run do
    let pLen = unsafePartial (Array.unsafeIndex ops (rxOff + 3))
    let pBase = rxOff + 4
    let tblBase = pBase + pLen
    iRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < pLen)
      )
      ( do
          i <- STRef.read iRef
          let w = unsafePartial (Array.unsafeIndex buf (baseOff + (i `zshr` 2)))
          let b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
          if b == unsafePartial (Array.unsafeIndex ops (pBase + i)) then
            STRef.write (i + 1) iRef
          else
            STRef.write 0 okRef
      )
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < totalLen)
      )
      ( do
          i <- STRef.read iRef
          if (i .&. 3) == 0 && (totalLen - i) >= 4 then do
            let w = unsafePartial (Array.unsafeIndex buf (baseOff + (i `zshr` 2)))
            if unsafePartial (Array.unsafeIndex ops (tblBase + (w .&. 0x7F))) == 1
                 && unsafePartial (Array.unsafeIndex ops (tblBase + ((w `zshr` 8) .&. 0x7F))) == 1
                 && unsafePartial (Array.unsafeIndex ops (tblBase + ((w `zshr` 16) .&. 0x7F))) == 1
                 && unsafePartial (Array.unsafeIndex ops (tblBase + (w `zshr` 24))) == 1 then
              STRef.write (i + 4) iRef
            else
              STRef.write 0 okRef
          else do
            let w = unsafePartial (Array.unsafeIndex buf (baseOff + (i `zshr` 2)))
            let b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
            if unsafePartial (Array.unsafeIndex ops (tblBase + b)) == 1 then
              STRef.write (i + 1) iRef
            else
              STRef.write 0 okRef
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- | 6-arg SWAR fixed-prefix (0..4 bytes) + single-range tail matcher (`kind == 8`).
-- | Zero table lookups, zero `.array_get_int()`!
runOpsPrefixRangeSwar :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Boolean
runOpsPrefixRangeSwar ops rxOff buf wi rem step
  | step == 0 =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        w0Lo = unsafePartial (Array.unsafeIndex ops (rxOff + 3))
        w0HiM = unsafePartial (Array.unsafeIndex ops (rxOff + 4))
      in if rem >= 4 then
           let m = -2139062144
           in if ((((w .|. m) - w0Lo) .&. (w0HiM - w)) .&. m) == m then
                runOpsPrefixRangeSwar ops rxOff buf (wi + 1) (rem - 4) 1
              else false
         else
           let
             b0 = w .&. 0x7F
             lo0 = w0Lo .&. 0x7F
             hi0 = w0HiM .&. 0x7F
           in if b0 < lo0 || b0 > hi0 then false
              else if rem == 1 then true
              else
                let
                  b1 = (w `zshr` 8) .&. 0x7F
                  lo1 = (w0Lo `zshr` 8) .&. 0x7F
                  hi1 = (w0HiM `zshr` 8) .&. 0x7F
                in if b1 < lo1 || b1 > hi1 then false
                   else if rem == 2 then true
                   else
                     let
                       b2 = (w `zshr` 16) .&. 0x7F
                       lo2 = (w0Lo `zshr` 16) .&. 0x7F
                       hi2 = (w0HiM `zshr` 16) .&. 0x7F
                     in b2 >= lo2 && b2 <= hi2
  | rem >= 4 =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        tLoW = unsafePartial (Array.unsafeIndex ops (rxOff + 5))
        tHiM = unsafePartial (Array.unsafeIndex ops (rxOff + 6))
        m = -2139062144
      in if ((((w .|. m) - tLoW) .&. (tHiM - w)) .&. m) == m then
           runOpsPrefixRangeSwar ops rxOff buf (wi + 1) (rem - 4) 1
         else false
  | rem == 0 = true
  | otherwise =
      let
        w = unsafePartial (Array.unsafeIndex buf wi)
        tLo = unsafePartial (Array.unsafeIndex ops (rxOff + 7))
        tHi = unsafePartial (Array.unsafeIndex ops (rxOff + 8))
        b0 = w .&. 0x7F
      in if b0 < tLo || b0 > tHi then false
         else if rem == 1 then true
         else
           let b1 = (w `zshr` 8) .&. 0x7F
           in if b1 < tLo || b1 > tHi then false
              else if rem == 2 then true
              else
                let b2 = (w `zshr` 16) .&. 0x7F
                in b2 >= tLo && b2 <= tHi

-- | Single-function pure self-tail-recursive `^C1{min1,max1} D C2{min2,max2}$` (`kind == 9`).
-- | `pos >= 0` scans C1 4 bytes/word for `D`; `pos < 0` (`i = -1 - pos`) scans C2 4 bytes/word.
-- | Zero `STRef`, zero stack stores, single `(ops, buf)` slice hoist!
runOpsRunDelimRun :: Array Int -> Int -> Array Int -> Int -> Int -> Int -> Boolean
runOpsRunDelimRun ops rxOff buf pwOff cpLen pos =
  if pos >= 0 then
    if pos >= cpLen then false
    else
      let
        d = unsafePartial (Array.unsafeIndex ops (rxOff + 7))
        lo1 = unsafePartial (Array.unsafeIndex ops (rxOff + 3))
        hi1 = unsafePartial (Array.unsafeIndex ops (rxOff + 4))
      in if pos + 3 < cpLen then
           let
             w = unsafePartial (Array.unsafeIndex buf (pwOff + (pos `zshr` 2)))
             b0 = w .&. 0x7F
           in if b0 == d then
                let
                  min1 = unsafePartial (Array.unsafeIndex ops (rxOff + 5))
                  max1 = unsafePartial (Array.unsafeIndex ops (rxOff + 6))
                  min2 = unsafePartial (Array.unsafeIndex ops (rxOff + 10))
                  max2 = unsafePartial (Array.unsafeIndex ops (rxOff + 11))
                  len2 = cpLen - 1 - pos
                in if pos >= min1 && (max1 < 0 || pos <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                     runOpsRunDelimRun ops rxOff buf pwOff cpLen (-2 - pos)
                   else false
              else if b0 < lo1 || b0 > hi1 then false
              else
                let b1 = (w `zshr` 8) .&. 0x7F
                in if b1 == d then
                     let
                       p = pos + 1
                       min1 = unsafePartial (Array.unsafeIndex ops (rxOff + 5))
                       max1 = unsafePartial (Array.unsafeIndex ops (rxOff + 6))
                       min2 = unsafePartial (Array.unsafeIndex ops (rxOff + 10))
                       max2 = unsafePartial (Array.unsafeIndex ops (rxOff + 11))
                       len2 = cpLen - 1 - p
                     in if p >= min1 && (max1 < 0 || p <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                          runOpsRunDelimRun ops rxOff buf pwOff cpLen (-2 - p)
                        else false
                   else if b1 < lo1 || b1 > hi1 then false
                   else
                     let b2 = (w `zshr` 16) .&. 0x7F
                     in if b2 == d then
                          let
                            p = pos + 2
                            min1 = unsafePartial (Array.unsafeIndex ops (rxOff + 5))
                            max1 = unsafePartial (Array.unsafeIndex ops (rxOff + 6))
                            min2 = unsafePartial (Array.unsafeIndex ops (rxOff + 10))
                            max2 = unsafePartial (Array.unsafeIndex ops (rxOff + 11))
                            len2 = cpLen - 1 - p
                          in if p >= min1 && (max1 < 0 || p <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                               runOpsRunDelimRun ops rxOff buf pwOff cpLen (-2 - p)
                             else false
                        else if b2 < lo1 || b2 > hi1 then false
                        else
                          let b3 = w `zshr` 24
                          in if b3 == d then
                               let
                                 p = pos + 3
                                 min1 = unsafePartial (Array.unsafeIndex ops (rxOff + 5))
                                 max1 = unsafePartial (Array.unsafeIndex ops (rxOff + 6))
                                 min2 = unsafePartial (Array.unsafeIndex ops (rxOff + 10))
                                 max2 = unsafePartial (Array.unsafeIndex ops (rxOff + 11))
                                 len2 = cpLen - 1 - p
                               in if p >= min1 && (max1 < 0 || p <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                                    runOpsRunDelimRun ops rxOff buf pwOff cpLen (-2 - p)
                                  else false
                             else if b3 >= lo1 && b3 <= hi1 then
                               runOpsRunDelimRun ops rxOff buf pwOff cpLen (pos + 4)
                             else false
         else
           let
             w = unsafePartial (Array.unsafeIndex buf (pwOff + (pos `zshr` 2)))
             b = (w `zshr` ((pos .&. 3) * 8)) .&. 0x7F
           in if b == d then
                let
                  min1 = unsafePartial (Array.unsafeIndex ops (rxOff + 5))
                  max1 = unsafePartial (Array.unsafeIndex ops (rxOff + 6))
                  min2 = unsafePartial (Array.unsafeIndex ops (rxOff + 10))
                  max2 = unsafePartial (Array.unsafeIndex ops (rxOff + 11))
                  len2 = cpLen - 1 - pos
                in if pos >= min1 && (max1 < 0 || pos <= max1) && len2 >= min2 && (max2 < 0 || len2 <= max2) then
                     runOpsRunDelimRun ops rxOff buf pwOff cpLen (-2 - pos)
                   else false
              else if b >= lo1 && b <= hi1 then
                runOpsRunDelimRun ops rxOff buf pwOff cpLen (pos + 1)
              else false
  else
    let i = -1 - pos
    in if i >= cpLen then true
       else
         let
           lo2 = unsafePartial (Array.unsafeIndex ops (rxOff + 8))
           hi2 = unsafePartial (Array.unsafeIndex ops (rxOff + 9))
         in if (i .&. 3) == 0 && i + 4 <= cpLen then
              let
                w = unsafePartial (Array.unsafeIndex buf (pwOff + (i `zshr` 2)))
                lo2W = unsafePartial (Array.unsafeIndex ops (rxOff + 12))
                hi2M = unsafePartial (Array.unsafeIndex ops (rxOff + 13))
                m = -2139062144
              in if ((((w .|. m) - lo2W) .&. (hi2M - w)) .&. m) == m then
                   runOpsRunDelimRun ops rxOff buf pwOff cpLen (pos - 4)
                 else false
            else
              let
                w = unsafePartial (Array.unsafeIndex buf (pwOff + (i `zshr` 2)))
                b = (w `zshr` ((i .&. 3) * 8)) .&. 0x7F
              in if b >= lo2 && b <= hi2 then
                   runOpsRunDelimRun ops rxOff buf pwOff cpLen (pos - 1)
                 else false

-- | 6-arg zero-`.array_get_int()` packed-regex dispatcher (caller passes hoisted `kind = ops[rxOff]`).
runOpsPackedRx :: Array Int -> Int -> Int -> Array Int -> Int -> Int -> Boolean
runOpsPackedRx ops rxOff kind buf pwOff cpLen =
  if kind == 7 then runOpsFixedSwar ops (rxOff + 4) buf pwOff ((cpLen + 3) `zshr` 2)
  else if kind == 8 then runOpsPrefixRangeSwar ops rxOff buf pwOff cpLen 0
  else if kind == 9 then runOpsRunDelimRun ops rxOff buf pwOff cpLen 0
  else if kind == 5 then runOpsDfaAnc ops (rxOff + 3) buf pwOff cpLen (rxOff + 131)
  else if kind == 2 then runOpsAsciiClass ops (rxOff + 3) buf pwOff cpLen
  else if kind == 4 then runOpsLeadAsciiLoop ops (rxOff + 131) buf pwOff cpLen (rxOff + 3)
  else if kind == 6 then runOpsDfaUnanc ops (rxOff + 3) buf pwOff 0 cpLen (rxOff + 131)
  else if kind == 3 then runOpsPrefixAsciiClass5 ops rxOff buf pwOff cpLen
  else kind == 0

-- | Fallback / standalone `opStrPat` validator (`effMin`/`effMax` are already pre-merged at `pc+1`/`pc+2`).
validateTapeStrPat
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeStrPat ops pools buf dCold pc ti =
  if unsafePartial (Array.unsafeIndex buf ti) /= 4 then false
  else
    let
      cpLen = unsafePartial (Array.unsafeIndex buf (ti + 2))
      minL = unsafePartial (Array.unsafeIndex ops (pc + 1))
      maxL = unsafePartial (Array.unsafeIndex ops (pc + 2))
    in if minL >= 0 && cpLen < minL then false
       else if maxL >= 0 && cpLen > maxL then false
       else
         let rxOff = unsafePartial (Array.unsafeIndex ops (pc + 4))
         in if rxOff < 0 then
              evalTapeStrPatSlow pools dCold (unsafePartial (Array.unsafeIndex ops (pc + 3))) (unsafePartial (Array.unsafeIndex buf (ti + 1))) cpLen
            else
              let
                kind = unsafePartial (Array.unsafeIndex ops rxOff)
                pwOff = unsafePartial (Array.unsafeIndex buf (ti + 4))
                pwLen = unsafePartial (Array.unsafeIndex buf (ti + 5))
              in if cpLen == 0 then
                   if kind == 5 || kind == 6 then unsafePartial (Array.unsafeIndex ops (rxOff + 131)) == 1
                   else kind == 0 || kind == 2 || kind == 8
                 else if pwLen <= 0 then
                   evalTapeStrPatSlow pools dCold (unsafePartial (Array.unsafeIndex ops (pc + 3))) (unsafePartial (Array.unsafeIndex buf (ti + 1))) cpLen
                 else
                   runOpsPackedRx ops rxOff kind buf pwOff cpLen

-- | 5-arg zero-pool flat-`ops` regex matcher for packed ASCII object keys (`opObjMap`).
validateTapeKeyPat :: Array Int -> Int -> Int -> Array Int -> Int -> Boolean
validateTapeKeyPat ops rxOff kLen buf kPwOff =
  if rxOff < 0 then false
  else
    let kind = unsafePartial (Array.unsafeIndex ops rxOff)
    in if kind == 0 then true
       else if kind == 1 then false
       else
         let
           rMin = unsafePartial (Array.unsafeIndex ops (rxOff + 1))
           rMax = unsafePartial (Array.unsafeIndex ops (rxOff + 2))
         in if kLen < rMin then false
            else if rMax >= 0 && kLen > rMax then false
            else if kLen == 0 then
              if kind == 5 || kind == 6 then unsafePartial (Array.unsafeIndex ops (rxOff + 131)) == 1
              else kind == 2 || kind == 8
            else
              runOpsPackedRx ops rxOff kind buf kPwOff kLen

-- ============================================================================
-- Key Search, Type Mask, Deep Equality & Fused `uniqueItems`
-- ============================================================================

findTapeKeyIndex :: VmPools -> DocCold -> Array Int -> Int -> Int -> Int -> Int
findTapeKeyIndex pools dCold buf kvBase n targetPoolIdx =
  if n <= 0 then -1
  else ST.run do
    let target = unsafePartial (Array.unsafeIndex pools.strPool targetPoolIdx)
    let dStrs = dCold.strs
    loRef <- STRef.new 0
    hiRef <- STRef.new (n - 1)
    foundRef <- STRef.new (-1)
    _ <- ST.while
      ( do
          f <- STRef.read foundRef
          lo <- STRef.read loRef
          hi <- STRef.read hiRef
          pure (f < 0 && lo <= hi)
      )
      ( do
          lo <- STRef.read loRef
          hi <- STRef.read hiRef
          let mid = zshr (lo + hi) 1
          let kIdx = unsafePartial (Array.unsafeIndex buf (kvBase + mid * 5))
          let k = unsafePartial (Array.unsafeIndex dStrs kIdx)
          if k == target then STRef.write mid foundRef
          else if k < target then STRef.write (mid + 1) loRef
          else STRef.write (mid - 1) hiRef
      )
    STRef.read foundRef

findTapeKeyPacked :: Array Int -> Array Int -> Int -> Int -> Int -> Int
findTapeKeyPacked ops buf kvBase n tripleOff =
  if n <= 0 then -1
  else ST.run do
    let sLen = unsafePartial (Array.unsafeIndex ops tripleOff)
    let sW0 = unsafePartial (Array.unsafeIndex ops (tripleOff + 1))
    let sW1OrOff = unsafePartial (Array.unsafeIndex ops (tripleOff + 2))
    iRef <- STRef.new 0
    foundRef <- STRef.new (-1)
    kRef <- STRef.new 0
    eqRef <- STRef.new 1
    _ <- ST.while
      ( do
          f <- STRef.read foundRef
          i <- STRef.read iRef
          pure (f < 0 && i < n)
      )
      ( do
          i <- STRef.read iRef
          let slot = kvBase + i * 5
          if unsafePartial (Array.unsafeIndex buf (slot + 2)) == sLen
               && unsafePartial (Array.unsafeIndex buf (slot + 3)) == sW0 then do
            if sLen <= 4 then
              STRef.write i foundRef
            else do
              let oPwOff = unsafePartial (Array.unsafeIndex buf (slot + 4))
              if sLen <= 8 then do
                if unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == sW1OrOff then
                  STRef.write i foundRef
                else
                  STRef.write (i + 1) iRef
              else if sLen <= 12 then do
                if unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops sW1OrOff)
                     && unsafePartial (Array.unsafeIndex buf (oPwOff + 2)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + 1)) then
                  STRef.write i foundRef
                else
                  STRef.write (i + 1) iRef
              else if sLen <= 16 then do
                if unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops sW1OrOff)
                     && unsafePartial (Array.unsafeIndex buf (oPwOff + 2)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + 1))
                     && unsafePartial (Array.unsafeIndex buf (oPwOff + 3)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + 2)) then
                  STRef.write i foundRef
                else
                  STRef.write (i + 1) iRef
              else do
                let remW = ((sLen + 3) `zshr` 2) - 1
                _ <- STRef.write 0 kRef
                _ <- STRef.write 1 eqRef
                _ <- ST.while
                  ( do
                      eq <- STRef.read eqRef
                      k <- STRef.read kRef
                      pure (eq /= 0 && k < remW)
                  )
                  ( do
                      k <- STRef.read kRef
                      if unsafePartial (Array.unsafeIndex buf (oPwOff + 1 + k)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + k)) then
                        STRef.write (k + 1) kRef
                      else
                        STRef.write 0 eqRef
                  )
                eq <- STRef.read eqRef
                if eq /= 0 then STRef.write i foundRef
                else STRef.write (i + 1) iRef
          else
            STRef.write (i + 1) iRef
      )
    STRef.read foundRef

matchesTapeTypeMask :: Array Int -> DocCold -> Int -> Int -> Boolean
matchesTapeTypeMask buf dCold mask ti =
  case unsafePartial (Array.unsafeIndex buf ti) of
    0 -> (mask .&. maskNull) /= 0
    1 -> (mask .&. maskBool) /= 0
    2 -> (mask .&. (maskInt .|. maskNumber)) /= 0
    3 ->
      if (mask .&. maskNumber) /= 0 then true
      else if (mask .&. maskInt) /= 0 then
        let x = unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1))))
        in Number.isFinite x && Number.floor x == x
      else false
    4 -> (mask .&. maskString) /= 0
    5 -> (mask .&. maskArray) /= 0
    _ -> (mask .&. maskObject) /= 0

tapeEqJValue :: Array Int -> DocCold -> Int -> JValue -> Boolean
tapeEqJValue buf dCold ti expected = case expected of
  JNull -> unsafePartial (Array.unsafeIndex buf ti) == 0
  JBool eb ->
    if unsafePartial (Array.unsafeIndex buf ti) == 1 then
      (unsafePartial (Array.unsafeIndex buf (ti + 1)) /= 0) == eb
    else false
  JInt en ->
    case unsafePartial (Array.unsafeIndex buf ti) of
      2 -> unsafePartial (Array.unsafeIndex buf (ti + 1)) == en
      3 -> unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1)))) == Int.toNumber en
      _ -> false
  JNumber ex ->
    case unsafePartial (Array.unsafeIndex buf ti) of
      2 -> Int.toNumber (unsafePartial (Array.unsafeIndex buf (ti + 1))) == ex
      3 -> unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1)))) == ex
      _ -> false
  JString es eCpLen eW0 _ ->
    if unsafePartial (Array.unsafeIndex buf ti) /= 4 then false
    else if unsafePartial (Array.unsafeIndex buf (ti + 2)) /= eCpLen then false
    else
      let w0 = unsafePartial (Array.unsafeIndex buf (ti + 3))
      in if w0 /= eW0 then false
         else if eCpLen <= 4 && eW0 > 0 then true
         else unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (ti + 1)))) == es
  _ -> tapeEqJValueComplex buf dCold ti expected

tapeEqNode :: Array Int -> DocCold -> Int -> Int -> Boolean
tapeEqNode buf dCold tiA tiB =
  let
    tagA = unsafePartial (Array.unsafeIndex buf tiA)
    tagB = unsafePartial (Array.unsafeIndex buf tiB)
  in if tagA == tagB then
       case tagA of
         0 -> true
         1 -> unsafePartial (Array.unsafeIndex buf (tiA + 1)) == unsafePartial (Array.unsafeIndex buf (tiB + 1))
         2 -> unsafePartial (Array.unsafeIndex buf (tiA + 1)) == unsafePartial (Array.unsafeIndex buf (tiB + 1))
         3 ->
           unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (tiA + 1))))
             == unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (tiB + 1))))
         4 ->
           let cpA = unsafePartial (Array.unsafeIndex buf (tiA + 2))
           in if cpA /= unsafePartial (Array.unsafeIndex buf (tiB + 2)) then false
              else
                let w0A = unsafePartial (Array.unsafeIndex buf (tiA + 3))
                in if w0A /= unsafePartial (Array.unsafeIndex buf (tiB + 3)) then false
                   else if cpA <= 4 && w0A > 0 then true
                   else
                     let
                       pwLenA = unsafePartial (Array.unsafeIndex buf (tiA + 5))
                       pwLenB = unsafePartial (Array.unsafeIndex buf (tiB + 5))
                     in if pwLenA > 0 && pwLenB > 0 then
                          let
                            pwOffA = unsafePartial (Array.unsafeIndex buf (tiA + 4))
                            pwOffB = unsafePartial (Array.unsafeIndex buf (tiB + 4))
                          in if pwLenA == 2 then
                               unsafePartial (Array.unsafeIndex buf (pwOffA + 1))
                                 == unsafePartial (Array.unsafeIndex buf (pwOffB + 1))
                             else eqIntSlice2 buf (pwOffA + 1) buf (pwOffB + 1) (pwLenA - 1) 0
                        else
                          unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (tiA + 1))))
                            == unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (tiB + 1))))
         5 ->
           let n = unsafePartial (Array.unsafeIndex buf (tiA + 1))
           in if n /= unsafePartial (Array.unsafeIndex buf (tiB + 1)) then false
              else tapeEqArrLoop buf dCold (tiA + 2) (tiB + 2) n 0
         _ ->
           let n = unsafePartial (Array.unsafeIndex buf (tiA + 1))
           in if n /= unsafePartial (Array.unsafeIndex buf (tiB + 1)) then false
              else tapeEqObjLoop buf dCold (tiA + 4) (tiB + 4) n 0
     else if tagA == 2 && tagB == 3 then
       Int.toNumber (unsafePartial (Array.unsafeIndex buf (tiA + 1)))
         == unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (tiB + 1))))
     else if tagA == 3 && tagB == 2 then
       unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (tiA + 1))))
         == Int.toNumber (unsafePartial (Array.unsafeIndex buf (tiB + 1)))
     else false

tapeEqArrLoop :: Array Int -> DocCold -> Int -> Int -> Int -> Int -> Boolean
tapeEqArrLoop buf dCold baseA baseB n i
  | i >= n = true
  | otherwise =
      if tapeEqNode buf dCold (unsafePartial (Array.unsafeIndex buf (baseA + i))) (unsafePartial (Array.unsafeIndex buf (baseB + i))) then
        tapeEqArrLoop buf dCold baseA baseB n (i + 1)
      else false

tapeEqObjLoop :: Array Int -> DocCold -> Int -> Int -> Int -> Int -> Boolean
tapeEqObjLoop buf dCold baseA baseB n i
  | i >= n = true
  | otherwise =
      let
        kA = unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (baseA + i * 5))))
        kB = unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (baseB + i * 5))))
      in if kA == kB then
           if tapeEqNode buf dCold
                (unsafePartial (Array.unsafeIndex buf (baseA + i * 5 + 1)))
                (unsafePartial (Array.unsafeIndex buf (baseB + i * 5 + 1))) then
             tapeEqObjLoop buf dCold baseA baseB n (i + 1)
           else false
         else false

validateTapeUniqueItems :: Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeUniqueItems buf dCold elemBase n
  | n <= 1 = true
  | n <= 12 = validateTapeUniqueSmall buf dCold elemBase n
  | otherwise = validateTapeUniqueLarge buf dCold elemBase n

-- | Fused single-loop zero-memcmp `uniqueItems` for small arrays (n <= 12).
validateTapeUniqueSmall :: Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeUniqueSmall buf dCold elemBase n =
  if n <= 1 then true
  else ST.run do
    let lastI = n - 1
    iRef <- STRef.new 0
    jRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < lastI)
      )
      ( do
          i <- STRef.read iRef
          let tiA = unsafePartial (Array.unsafeIndex buf (elemBase + i))
          let tagA = unsafePartial (Array.unsafeIndex buf tiA)
          if tagA == 4 then do
            let cpA = unsafePartial (Array.unsafeIndex buf (tiA + 2))
            let w0A = unsafePartial (Array.unsafeIndex buf (tiA + 3))
            let pwOffA = unsafePartial (Array.unsafeIndex buf (tiA + 4))
            let pwLenA = unsafePartial (Array.unsafeIndex buf (tiA + 5))
            _ <- STRef.write (i + 1) jRef
            _ <- ST.while
              ( do
                  ok <- STRef.read okRef
                  j <- STRef.read jRef
                  pure (ok /= 0 && j < n)
              )
              ( do
                  j <- STRef.read jRef
                  let tiB = unsafePartial (Array.unsafeIndex buf (elemBase + j))
                  if unsafePartial (Array.unsafeIndex buf tiB) == 4
                       && unsafePartial (Array.unsafeIndex buf (tiB + 2)) == cpA
                       && unsafePartial (Array.unsafeIndex buf (tiB + 3)) == w0A then do
                    if cpA <= 4 && w0A > 0 then
                      STRef.write 0 okRef
                    else do
                      let pwLenB = unsafePartial (Array.unsafeIndex buf (tiB + 5))
                      if pwLenA > 0 && pwLenB > 0 then do
                        let pwOffB = unsafePartial (Array.unsafeIndex buf (tiB + 4))
                        if pwLenA == 2 then do
                          if unsafePartial (Array.unsafeIndex buf (pwOffA + 1))
                               == unsafePartial (Array.unsafeIndex buf (pwOffB + 1)) then
                            STRef.write 0 okRef
                          else
                            STRef.write (j + 1) jRef
                        else if pwLenA == 3 then do
                          if unsafePartial (Array.unsafeIndex buf (pwOffA + 1))
                               == unsafePartial (Array.unsafeIndex buf (pwOffB + 1))
                               && unsafePartial (Array.unsafeIndex buf (pwOffA + 2))
                                    == unsafePartial (Array.unsafeIndex buf (pwOffB + 2)) then
                            STRef.write 0 okRef
                          else
                            STRef.write (j + 1) jRef
                        else if eqIntSlice2 buf (pwOffA + 1) buf (pwOffB + 1) (pwLenA - 1) 0 then
                          STRef.write 0 okRef
                        else
                          STRef.write (j + 1) jRef
                      else do
                        let sIdxA = unsafePartial (Array.unsafeIndex buf (tiA + 1))
                        let sIdxB = unsafePartial (Array.unsafeIndex buf (tiB + 1))
                        if unsafePartial (Array.unsafeIndex dCold.strs sIdxA)
                             == unsafePartial (Array.unsafeIndex dCold.strs sIdxB) then
                          STRef.write 0 okRef
                        else
                          STRef.write (j + 1) jRef
                  else
                    STRef.write (j + 1) jRef
              )
            STRef.write (i + 1) iRef
          else if tagA == 2 then do
            let valA = unsafePartial (Array.unsafeIndex buf (tiA + 1))
            _ <- STRef.write (i + 1) jRef
            _ <- ST.while
              ( do
                  ok <- STRef.read okRef
                  j <- STRef.read jRef
                  pure (ok /= 0 && j < n)
              )
              ( do
                  j <- STRef.read jRef
                  let tiB = unsafePartial (Array.unsafeIndex buf (elemBase + j))
                  let tagB = unsafePartial (Array.unsafeIndex buf tiB)
                  if tagB == 2 && unsafePartial (Array.unsafeIndex buf (tiB + 1)) == valA then
                    STRef.write 0 okRef
                  else if tagB == 3 && unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (tiB + 1)))) == Int.toNumber valA then
                    STRef.write 0 okRef
                  else
                    STRef.write (j + 1) jRef
              )
            STRef.write (i + 1) iRef
          else do
            _ <- STRef.write (i + 1) jRef
            _ <- ST.while
              ( do
                  ok <- STRef.read okRef
                  j <- STRef.read jRef
                  pure (ok /= 0 && j < n)
              )
              ( do
                  j <- STRef.read jRef
                  if tapeEqNode buf dCold tiA (unsafePartial (Array.unsafeIndex buf (elemBase + j))) then
                    STRef.write 0 okRef
                  else
                    STRef.write (j + 1) jRef
              )
            STRef.write (i + 1) iRef
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- ============================================================================
-- Leaf Evaluators (Zero-Memcmp Packed ASCII, Flat Zero-Cold-Branch Numeric)
-- ============================================================================

containsTapeHashString :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
containsTapeHashString ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    let mask = unsafePartial (Array.unsafeIndex ops (pc + 1))
    let strBase = unsafePartial (Array.unsafeIndex ops (pc + 2))
    let occBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
    let cpLen = unsafePartial (Array.unsafeIndex buf (ti + 2))
    let w0 = unsafePartial (Array.unsafeIndex buf (ti + 3))
    let pwOff = unsafePartial (Array.unsafeIndex buf (ti + 4))
    let pwLen = unsafePartial (Array.unsafeIndex buf (ti + 5))
    slRef <- STRef.new (if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask)
    resRef <- STRef.new (-1)
    kRef <- STRef.new 0
    eqRef <- STRef.new 1
    _ <- ST.while
      ( do
          r <- STRef.read resRef
          pure (r < 0)
      )
      ( do
          sl <- STRef.read slRef
          let sOff = occBase + sl * 3
          let sLen = unsafePartial (Array.unsafeIndex ops sOff)
          if sLen < 0 then
            STRef.write 0 resRef
          else if sLen == cpLen then do
            let sW0 = unsafePartial (Array.unsafeIndex ops (sOff + 1))
            if sW0 == w0 then do
              if cpLen == 0 then
                STRef.write 1 resRef
              else if cpLen <= 4 then do
                if sW0 > 0 then
                  STRef.write 1 resRef
                else do
                  let strIdx = unsafePartial (Array.unsafeIndex buf (ti + 1))
                  if unsafePartial (Array.unsafeIndex pools.strPool (strBase + sl)) == unsafePartial (Array.unsafeIndex dCold.strs strIdx) then
                    STRef.write 1 resRef
                  else
                    STRef.write ((sl + 1) .&. mask) slRef
              else do
                let sW1 = unsafePartial (Array.unsafeIndex ops (sOff + 2))
                if sW0 > 0 && sW1 >= 0 && pwLen > 0 then do
                  if cpLen <= 8 then do
                    if unsafePartial (Array.unsafeIndex buf (pwOff + 1)) == sW1 then
                      STRef.write 1 resRef
                    else
                      STRef.write ((sl + 1) .&. mask) slRef
                  else do
                    let remW = pwLen - 1
                    _ <- STRef.write 0 kRef
                    _ <- STRef.write 1 eqRef
                    _ <- ST.while
                      ( do
                          eq <- STRef.read eqRef
                          k <- STRef.read kRef
                          pure (eq /= 0 && k < remW)
                      )
                      ( do
                          k <- STRef.read kRef
                          if unsafePartial (Array.unsafeIndex buf (pwOff + 1 + k)) == unsafePartial (Array.unsafeIndex ops (sW1 + k)) then
                            STRef.write (k + 1) kRef
                          else
                            STRef.write 0 eqRef
                      )
                    eq <- STRef.read eqRef
                    if eq /= 0 then STRef.write 1 resRef
                    else STRef.write ((sl + 1) .&. mask) slRef
                else do
                  let strIdx = unsafePartial (Array.unsafeIndex buf (ti + 1))
                  if unsafePartial (Array.unsafeIndex pools.strPool (strBase + sl)) == unsafePartial (Array.unsafeIndex dCold.strs strIdx) then
                    STRef.write 1 resRef
                  else
                    STRef.write ((sl + 1) .&. mask) slRef
            else
              STRef.write ((sl + 1) .&. mask) slRef
          else
            STRef.write ((sl + 1) .&. mask) slRef
      )
    r <- STRef.read resRef
    pure (r == 1)

lookupTapeTaggedBranch :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int
lookupTapeTaggedBranch ops pools buf dCold pc vTi =
  if vTi < 0 then -1
  else ST.run do
    let mask = unsafePartial (Array.unsafeIndex ops (pc + 2))
    let tagBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
    let branchBase = unsafePartial (Array.unsafeIndex ops (pc + 4))
    let cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
    let w0 = unsafePartial (Array.unsafeIndex buf (vTi + 3))
    let strIdx = unsafePartial (Array.unsafeIndex buf (vTi + 1))
    slRef <- STRef.new (if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask)
    resRef <- STRef.new (-2)
    _ <- ST.while
      ( do
          r <- STRef.read resRef
          pure (r == -2)
      )
      ( do
          sl <- STRef.read slRef
          let bid = unsafePartial (Array.unsafeIndex ops (branchBase + sl * 2))
          if bid < 0 then
            STRef.write (-1) resRef
          else do
            let kw = unsafePartial (Array.unsafeIndex ops (branchBase + sl * 2 + 1))
            if kw > 0 then do
              if kw == w0 && cpLen <= 4 then
                STRef.write bid resRef
              else
                STRef.write ((sl + 1) .&. mask) slRef
            else if unsafePartial (Array.unsafeIndex pools.strPool (tagBase + sl)) == unsafePartial (Array.unsafeIndex dCold.strs strIdx) then
              STRef.write bid resRef
            else
              STRef.write ((sl + 1) .&. mask) slRef
      )
    STRef.read resRef

-- | Flat 7-arg numeric bound validator:
-- | - Flat `&&` avoids Go's `//go:noinline` cold-branch outlining completely!
-- | - Short-circuit `||` skips unused `numPool` loads in Rust!
checkTapeNumDirect :: VmPools -> DocCold -> Int -> Int -> Int -> Int -> Int -> Boolean
checkTapeNumDirect pools dCold fl multI nBase tag valOrIdx =
  let
    x =
      if tag == 3 then unsafePartial (Array.unsafeIndex dCold.nums valOrIdx)
      else Int.toNumber valOrIdx
    okIntAndBounds =
      (tag /= 3 || (fl .&. 1) == 0 || (Number.isFinite x && Number.floor x == x))
        && ((fl .&. 2) == 0 || x >= unsafePartial (Array.unsafeIndex pools.numPool nBase))
        && ((fl .&. 4) == 0 || x > unsafePartial (Array.unsafeIndex pools.numPool (nBase + 1)))
        && ((fl .&. 8) == 0 || x <= unsafePartial (Array.unsafeIndex pools.numPool (nBase + 2)))
        && ((fl .&. 16) == 0 || x < unsafePartial (Array.unsafeIndex pools.numPool (nBase + 3)))
  in if not okIntAndBounds then false
     else if (fl .&. 32) == 0 then true
     else if tag == 2 && multI > 0 then Int.rem valOrIdx multI == 0
     else
       let m = unsafePartial (Array.unsafeIndex pools.numPool (nBase + 4))
       in if m <= 0.0 then false
          else
            let q = x / m
            in Number.isFinite q && Number.floor q == q

validateTapeNumPool :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeNumPool ops pools buf dCold pc ti =
  let tag = unsafePartial (Array.unsafeIndex buf ti)
  in if tag /= 2 && tag /= 3 then false
     else
       checkTapeNumDirect
         pools
         dCold
         (unsafePartial (Array.unsafeIndex ops (pc + 1)))
         (unsafePartial (Array.unsafeIndex ops (pc + 2)))
         (unsafePartial (Array.unsafeIndex ops (pc + 3)))
         tag
         (unsafePartial (Array.unsafeIndex buf (ti + 1)))

validateTapeStrConst :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeStrConst ops pools buf dCold pc ti =
  if unsafePartial (Array.unsafeIndex buf ti) /= 4 then false
  else
    let eCpLen = unsafePartial (Array.unsafeIndex ops (pc + 2))
    in if unsafePartial (Array.unsafeIndex buf (ti + 2)) /= eCpLen then false
       else
         let eW0 = unsafePartial (Array.unsafeIndex ops (pc + 3))
         in if unsafePartial (Array.unsafeIndex buf (ti + 3)) /= eW0 then false
            else if eCpLen == 0 then true
            else if eCpLen <= 4 then
              if eW0 > 0 then true
              else
                unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (ti + 1))))
                  == unsafePartial (Array.unsafeIndex pools.strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))
            else
              let w1OrOff = unsafePartial (Array.unsafeIndex ops (pc + 4))
              in if eW0 > 0 && w1OrOff >= 0 then
                   let pwLen = unsafePartial (Array.unsafeIndex buf (ti + 5))
                   in if pwLen > 0 then
                        let pwOff = unsafePartial (Array.unsafeIndex buf (ti + 4))
                        in if eCpLen <= 8 then
                             unsafePartial (Array.unsafeIndex buf (pwOff + 1)) == w1OrOff
                           else
                             eqIntSlice2 buf (pwOff + 1) ops w1OrOff (pwLen - 1) 0
                      else
                        unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (ti + 1))))
                          == unsafePartial (Array.unsafeIndex pools.strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))
                 else
                   unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf (ti + 1))))
                     == unsafePartial (Array.unsafeIndex pools.strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))

validateTapeLeaf
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeLeaf ops pools buf dCold pc op ti = case op of
  2 ->
    if unsafePartial (Array.unsafeIndex buf ti) /= 4 then false
    else
      let
        cpLen = unsafePartial (Array.unsafeIndex buf (ti + 2))
        minL = unsafePartial (Array.unsafeIndex ops (pc + 1))
        maxL = unsafePartial (Array.unsafeIndex ops (pc + 2))
      in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
  3 -> validateTapeStrPat ops pools buf dCold pc ti
  4 ->
    if unsafePartial (Array.unsafeIndex buf ti) /= 4 then false
    else containsTapeHashString ops pools buf dCold pc ti
  5 ->
    let
      tag = unsafePartial (Array.unsafeIndex buf ti)
      fl = unsafePartial (Array.unsafeIndex ops (pc + 1))
      minI = unsafePartial (Array.unsafeIndex ops (pc + 2))
      maxI = unsafePartial (Array.unsafeIndex ops (pc + 3))
      multI = unsafePartial (Array.unsafeIndex ops (pc + 4))
    in if tag == 2 then
         let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
         in if (fl .&. 1) /= 0 && n < minI then false
            else if (fl .&. 2) /= 0 && n > maxI then false
            else if (fl .&. 4) /= 0 then Int.rem n multI == 0
            else true
       else if tag == 3 then
         let x = unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1))))
         in if not (Number.isFinite x && Number.floor x == x) then false
            else if (fl .&. 1) /= 0 && x < Int.toNumber minI then false
            else if (fl .&. 2) /= 0 && x > Int.toNumber maxI then false
            else if (fl .&. 4) /= 0 then
              let q = x / Int.toNumber multI
              in Number.isFinite q && Number.floor q == q
            else true
       else false
  6 -> validateTapeNumPool ops pools buf dCold pc ti
  7 -> matchesTapeTypeMask buf dCold (unsafePartial (Array.unsafeIndex ops (pc + 1))) ti
  8 -> tapeEqJValue buf dCold ti (unsafePartial (Array.unsafeIndex pools.valPool (unsafePartial (Array.unsafeIndex ops (pc + 1)))))
  9 -> validateTapeStrConst ops pools buf dCold pc ti
  10 -> true
  27 ->
    let
      tag = unsafePartial (Array.unsafeIndex ops (pc + 1))
      ev = unsafePartial (Array.unsafeIndex ops (pc + 2))
      vTag = unsafePartial (Array.unsafeIndex buf ti)
    in if tag == 0 then vTag == 0
       else if tag == 1 then vTag == 1 && unsafePartial (Array.unsafeIndex buf (ti + 1)) == ev
       else if vTag == 2 then unsafePartial (Array.unsafeIndex buf (ti + 1)) == ev
       else if vTag == 3 then unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1)))) == Int.toNumber ev
       else false
  _ -> false

validateTapeRemReq :: Array Int -> Int -> Int -> Int -> Boolean
validateTapeRemReq ops pBase m j
  | j >= m = true
  | unsafePartial (Array.unsafeIndex ops (pBase + j * 5 + 1)) == 1 = false
  | otherwise = validateTapeRemReq ops pBase m (j + 1)

validateTapeReqPackedLoop
  :: Array Int -> VmPools -> DocCold -> Array Int -> Int -> Int -> Int -> Boolean
validateTapeReqPackedLoop ops pools dCold buf pc ti m =
  if m <= 0 then true
  else ST.run do
    let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
    let kvBase = ti + 4
    let isDep = unsafePartial (Array.unsafeIndex ops pc) == 21
    let kBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
    let tBase = if isDep then pc + 7 else pc + 4
    iRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < m)
      )
      ( do
          i <- STRef.read iRef
          let tOff = tBase + i * 3
          let sLen = unsafePartial (Array.unsafeIndex ops tOff)
          let idx =
                if sLen >= 0 then findTapeKeyPacked ops buf kvBase n tOff
                else findTapeKeyIndex pools dCold buf kvBase n (kBase + i)
          if idx < 0 then
            STRef.write 0 okRef
          else
            STRef.write (i + 1) iRef
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- ============================================================================
-- Single-Hoist, Tail-Looping Hot Container Validators (Zero `Data_Unit_unit()`!)
-- ============================================================================

probeShapeSlotSlow :: Array Int -> Int -> Int -> Array Int -> Int -> Int -> Int -> Int
probeShapeSlotSlow ops slotBase mask buf oKwOff oKwLen sl =
  let
    sOff = slotBase + sl * 4
    slKwLen = unsafePartial (Array.unsafeIndex ops sOff)
  in if slKwLen < 0 then -1
     else if slKwLen == oKwLen then
       let kwOff = unsafePartial (Array.unsafeIndex ops (sOff + 1))
       in if eqIntSlice2 buf oKwOff ops kwOff oKwLen 0 then sOff
          else probeShapeSlotSlow ops slotBase mask buf oKwOff oKwLen ((sl + 1) .&. mask)
     else
       probeShapeSlotSlow ops slotBase mask buf oKwOff oKwLen ((sl + 1) .&. mask)

-- | Fused, single-hoist, tail-looping `opOneOfShape` (zero `Data_Unit_unit()`, 0 boxed STRefs!).
-- | Inline `oKwLen <= 4` + 4x-unrolled zero-stack-store `eqIntSlice2` for `> 4`!
validateTapeOneOfShape
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeOneOfShape ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    pcRef <- STRef.new pc
    tiRef <- STRef.new ti
    okRef <- STRef.new 1
    iRef <- STRef.new 0
    tailPcRef <- STRef.new (-1)
    tailTiRef <- STRef.new (-1)
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          curPc <- STRef.read pcRef
          pure (ok /= 0 && curPc >= 0)
      )
      ( do
          curPc <- STRef.read pcRef
          curTi <- STRef.read tiRef
          _ <- STRef.write (-1) pcRef
          let
            hitOff =
              if unsafePartial (Array.unsafeIndex buf curTi) /= 6 then -1
              else
                let oKwLen = unsafePartial (Array.unsafeIndex buf (curTi + 3))
                in if oKwLen < 2 then -1
                   else
                     let
                       mask = unsafePartial (Array.unsafeIndex ops (curPc + 1))
                       slotBase = curPc + 2
                       oKwOff = unsafePartial (Array.unsafeIndex buf (curTi + 2))
                       w0 = unsafePartial (Array.unsafeIndex buf oKwOff)
                       w1 = unsafePartial (Array.unsafeIndex buf (oKwOff + 1))
                       sl0 = ((w0 * 31) + w1) .&. mask
                       sOff0 = slotBase + sl0 * 4
                       slKwLen = unsafePartial (Array.unsafeIndex ops sOff0)
                     in if slKwLen < 0 then -1
                        else if slKwLen == oKwLen then
                          let kwOff = unsafePartial (Array.unsafeIndex ops (sOff0 + 1))
                          in if unsafePartial (Array.unsafeIndex ops kwOff) == w0
                                  && unsafePartial (Array.unsafeIndex ops (kwOff + 1)) == w1
                                  && ( if oKwLen == 2 then true
                                       else if unsafePartial (Array.unsafeIndex buf (oKwOff + 2)) /= unsafePartial (Array.unsafeIndex ops (kwOff + 2)) then false
                                       else if oKwLen == 3 then true
                                       else if unsafePartial (Array.unsafeIndex buf (oKwOff + 3)) /= unsafePartial (Array.unsafeIndex ops (kwOff + 3)) then false
                                       else if oKwLen == 4 then true
                                       else eqIntSlice2 buf (oKwOff + 4) ops (kwOff + 4) (oKwLen - 4) 0
                                     ) then sOff0
                             else probeShapeSlotSlow ops slotBase mask buf oKwOff oKwLen ((sl0 + 1) .&. mask)
                        else probeShapeSlotSlow ops slotBase mask buf oKwOff oKwLen ((sl0 + 1) .&. mask)
          if hitOff < 0 then
            STRef.write 0 okRef
          else do
            let m = unsafePartial (Array.unsafeIndex ops (hitOff + 2))
            let cBase = unsafePartial (Array.unsafeIndex ops (hitOff + 3))
            let kvBase = curTi + 4
            _ <- STRef.write 0 iRef
            _ <- STRef.write (-1) tailPcRef
            _ <- STRef.write (-1) tailTiRef
            _ <- ST.while
              ( do
                  ok <- STRef.read okRef
                  i <- STRef.read iRef
                  pure (ok /= 0 && i < m)
              )
              ( do
                  i <- STRef.read iRef
                  let cPc = unsafePartial (Array.unsafeIndex ops (cBase + i))
                  if cPc < 0 then
                    STRef.write (i + 1) iRef
                  else do
                    let cOp = unsafePartial (Array.unsafeIndex ops cPc)
                    let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))
                    if cOp == 26 then do
                      prevTailPc <- STRef.read tailPcRef
                      if prevTailPc < 0 then do
                        _ <- STRef.write cPc tailPcRef
                        _ <- STRef.write vTi tailTiRef
                        STRef.write (i + 1) iRef
                      else do
                        prevTailTi <- STRef.read tailTiRef
                        if validateTapeOneOfShape ops pools buf dCold prevTailPc prevTailTi then do
                          _ <- STRef.write cPc tailPcRef
                          _ <- STRef.write vTi tailTiRef
                          STRef.write (i + 1) iRef
                        else
                          STRef.write 0 okRef
                    else do
                      let
                        okField =
                          if cOp == 9 then
                            if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                            else
                              let eCpLen = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                              in if unsafePartial (Array.unsafeIndex buf (vTi + 2)) /= eCpLen then false
                                 else
                                   let eW0 = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                   in if unsafePartial (Array.unsafeIndex buf (vTi + 3)) /= eW0 then false
                                      else if eCpLen <= 4 && eW0 > 0 then true
                                      else if eCpLen <= 8 && eW0 > 0 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                        unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (vTi + 4)) + 1))
                                          == unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                      else validateTapeStrConst ops pools buf dCold cPc vTi
                          else if cOp == 3 then
                            if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                            else
                              let
                                cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                              in if (minL >= 0 && cpLen < minL) || (maxL >= 0 && cpLen > maxL) then false
                                 else
                                   let rxOff = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                   in if rxOff >= 0 && cpLen > 0 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                        runOpsPackedRx ops rxOff (unsafePartial (Array.unsafeIndex ops rxOff)) buf (unsafePartial (Array.unsafeIndex buf (vTi + 4))) cpLen
                                      else validateTapeStrPat ops pools buf dCold cPc vTi
                          else if cOp == 4 then
                            if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                            else
                              let
                                cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                w0v = unsafePartial (Array.unsafeIndex buf (vTi + 3))
                                eMask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                occBase = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0v + (w0v `zshr` 8)) .&. eMask
                                sOff = occBase + sl * 3
                                sLen = unsafePartial (Array.unsafeIndex ops sOff)
                              in if sLen < 0 then false
                                 else if sLen == cpLen && unsafePartial (Array.unsafeIndex ops (sOff + 1)) == w0v && w0v > 0 && cpLen <= 4 then true
                                 else containsTapeHashString ops pools buf dCold cPc vTi
                          else if cOp == 5 then
                            let fl = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                            in if unsafePartial (Array.unsafeIndex buf vTi) == 2 && (fl .&. 4) == 0 then
                                 let nv = unsafePartial (Array.unsafeIndex buf (vTi + 1))
                                 in ((fl .&. 1) == 0 || nv >= unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                                      && ((fl .&. 2) == 0 || nv <= unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                               else validateTapeLeaf ops pools buf dCold cPc cOp vTi
                          else if cOp == 12 then validateTapeArrSimple ops pools buf dCold cPc vTi
                          else if cOp == 16 then
                            let
                              ak = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                              b0Pc = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                            in if ak == 2 && unsafePartial (Array.unsafeIndex ops b0Pc) == 7 then
                                 let
                                   m0 = unsafePartial (Array.unsafeIndex ops (b0Pc + 1))
                                   tg = unsafePartial (Array.unsafeIndex buf vTi)
                                 in if tg == 2 && (m0 .&. 12) /= 0 then true
                                    else if tg == 3 && (m0 .&. 8) /= 0 then true
                                    else if tg == 1 && (m0 .&. 2) /= 0 then true
                                    else if tg == 0 && (m0 .&. 1) /= 0 then true
                                    else validateTapeAnyOf ops pools buf dCold (cPc + 2) 2 vTi
                               else validateTapeAnyOf ops pools buf dCold (cPc + 2) ak vTi
                          else if cOp == 6 then
                            let tagV = unsafePartial (Array.unsafeIndex buf vTi)
                            in if tagV == 2 || tagV == 3 then
                                 checkTapeNumDirect pools dCold
                                   (unsafePartial (Array.unsafeIndex ops (cPc + 1)))
                                   (unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                                   (unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                                   tagV
                                   (unsafePartial (Array.unsafeIndex buf (vTi + 1)))
                               else false
                          else if cOp == 0 then validateTapeObjExact ops pools buf dCold cPc vTi
                          else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                          else validateTapePc ops pools buf dCold cPc vTi
                      if okField then STRef.write (i + 1) iRef
                      else STRef.write 0 okRef
              )
            okNow <- STRef.read okRef
            if okNow /= 0 then do
              nextTailPc <- STRef.read tailPcRef
              if nextTailPc >= 0 then do
                nextTailTi <- STRef.read tailTiRef
                _ <- STRef.write nextTailPc pcRef
                STRef.write nextTailTi tiRef
              else pure 0
            else pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- | Single-hoist, tail-looping `opObjExact` (4 Int STRefs, zero `Data_Unit_unit()`!).
validateTapeObjExact
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeObjExact ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    pcRef <- STRef.new pc
    tiRef <- STRef.new ti
    okRef <- STRef.new 1
    iRef <- STRef.new 0
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          curPc <- STRef.read pcRef
          pure (ok /= 0 && curPc >= 0)
      )
      ( do
          curPc <- STRef.read pcRef
          curTi <- STRef.read tiRef
          _ <- STRef.write (-1) pcRef
          if unsafePartial (Array.unsafeIndex buf curTi) /= 6 then
            STRef.write 0 okRef
          else do
            let m = unsafePartial (Array.unsafeIndex ops (curPc + 1))
            let n = unsafePartial (Array.unsafeIndex buf (curTi + 1))
            if n /= m then
              STRef.write 0 okRef
            else do
              let kwLen = unsafePartial (Array.unsafeIndex ops (curPc + 3))
              let oKwLen = unsafePartial (Array.unsafeIndex buf (curTi + 3))
              if kwLen > 0 && oKwLen > 0 then do
                if oKwLen /= kwLen then
                  STRef.write 0 okRef
                else do
                  let oKwOff = unsafePartial (Array.unsafeIndex buf (curTi + 2))
                  let sKwOff = curPc + 4 + m
                  _ <- STRef.write 0 iRef
                  _ <- ST.while
                    ( do
                        ok <- STRef.read okRef
                        k <- STRef.read iRef
                        pure (ok /= 0 && k < kwLen)
                    )
                    ( do
                        k <- STRef.read iRef
                        if k + 3 < kwLen then
                          if unsafePartial (Array.unsafeIndex buf (oKwOff + k)) == unsafePartial (Array.unsafeIndex ops (sKwOff + k))
                               && unsafePartial (Array.unsafeIndex buf (oKwOff + k + 1)) == unsafePartial (Array.unsafeIndex ops (sKwOff + k + 1))
                               && unsafePartial (Array.unsafeIndex buf (oKwOff + k + 2)) == unsafePartial (Array.unsafeIndex ops (sKwOff + k + 2))
                               && unsafePartial (Array.unsafeIndex buf (oKwOff + k + 3)) == unsafePartial (Array.unsafeIndex ops (sKwOff + k + 3)) then
                            STRef.write (k + 4) iRef
                          else STRef.write 0 okRef
                        else if unsafePartial (Array.unsafeIndex buf (oKwOff + k)) == unsafePartial (Array.unsafeIndex ops (sKwOff + k)) then
                          STRef.write (k + 1) iRef
                        else
                          STRef.write 0 okRef
                    )
                  okEq <- STRef.read okRef
                  if okEq /= 0 then do
                    let cBase = curPc + 4
                    let kvBase = curTi + 4
                    _ <- STRef.write 0 iRef
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < m)
                      )
                      ( do
                          i <- STRef.read iRef
                          let cPc = unsafePartial (Array.unsafeIndex ops (cBase + i))
                          if cPc < 0 then
                            STRef.write (i + 1) iRef
                          else do
                            let cOp = unsafePartial (Array.unsafeIndex ops cPc)
                            let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))
                            if cOp == 0 && i == m - 1 then do
                              _ <- STRef.write cPc pcRef
                              _ <- STRef.write vTi tiRef
                              STRef.write m iRef
                            else do
                              let
                                okField =
                                  if cOp == 2 then
                                    if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                                    else
                                      let
                                        cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                        minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                        maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                                      in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
                                  else if cOp == 3 then
                                    if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                                    else
                                      let
                                        cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                        minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                        maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                                      in if (minL >= 0 && cpLen < minL) || (maxL >= 0 && cpLen > maxL) then false
                                         else
                                           let rxOff = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                           in if rxOff >= 0 && cpLen > 0 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                                runOpsPackedRx ops rxOff (unsafePartial (Array.unsafeIndex ops rxOff)) buf (unsafePartial (Array.unsafeIndex buf (vTi + 4))) cpLen
                                              else validateTapeStrPat ops pools buf dCold cPc vTi
                                  else if cOp == 4 then
                                    if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                                    else
                                      let
                                        cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                        w0 = unsafePartial (Array.unsafeIndex buf (vTi + 3))
                                        mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                        occBase = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                        sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask
                                        sOff = occBase + sl * 3
                                        sLen = unsafePartial (Array.unsafeIndex ops sOff)
                                      in if sLen < 0 then false
                                         else if sLen == cpLen && unsafePartial (Array.unsafeIndex ops (sOff + 1)) == w0 && w0 > 0 then
                                           if cpLen <= 4 then true
                                           else if cpLen <= 8 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0
                                                     && unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (vTi + 4)) + 1))
                                                          == unsafePartial (Array.unsafeIndex ops (sOff + 2)) then true
                                           else if cpLen <= 12 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                             let
                                               pO = unsafePartial (Array.unsafeIndex buf (vTi + 4))
                                               eO = unsafePartial (Array.unsafeIndex ops (sOff + 2))
                                             in if eO >= 0 && unsafePartial (Array.unsafeIndex buf (pO + 1)) == unsafePartial (Array.unsafeIndex ops eO)
                                                     && unsafePartial (Array.unsafeIndex buf (pO + 2)) == unsafePartial (Array.unsafeIndex ops (eO + 1)) then true
                                                else containsTapeHashString ops pools buf dCold cPc vTi
                                           else containsTapeHashString ops pools buf dCold cPc vTi
                                         else containsTapeHashString ops pools buf dCold cPc vTi
                                  else if cOp == 5 then
                                    if unsafePartial (Array.unsafeIndex buf vTi) == 2 then
                                      let
                                        nv = unsafePartial (Array.unsafeIndex buf (vTi + 1))
                                        fl = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                        minI = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                                        maxI = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                        multI = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                      in if (fl .&. 1) /= 0 && nv < minI then false
                                         else if (fl .&. 2) /= 0 && nv > maxI then false
                                         else if (fl .&. 4) /= 0 then Int.rem nv multI == 0
                                         else true
                                    else validateTapeLeaf ops pools buf dCold cPc cOp vTi
                                  else if cOp == 6 then
                                    let tagV = unsafePartial (Array.unsafeIndex buf vTi)
                                    in if tagV == 2 || tagV == 3 then
                                         checkTapeNumDirect pools dCold
                                           (unsafePartial (Array.unsafeIndex ops (cPc + 1)))
                                           (unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                                           (unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                                           tagV
                                           (unsafePartial (Array.unsafeIndex buf (vTi + 1)))
                                       else false
                                  else if cOp == 7 then
                                    let mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                    in if mask == maskBool then unsafePartial (Array.unsafeIndex buf vTi) == 1
                                       else matchesTapeTypeMask buf dCold mask vTi
                                  else if cOp == 0 then validateTapeObjExact ops pools buf dCold cPc vTi
                                  else if cOp == 12 then validateTapeArrSimple ops pools buf dCold cPc vTi
                                  else if cOp == 23 then validateTapeArrTuple ops pools buf dCold cPc vTi
                                  else if cOp == 24 then validateTapeObjMap ops pools buf dCold cPc vTi
                                  else if cOp == 25 then validateTapeObjClosed ops pools buf dCold cPc vTi
                                  else if cOp == 26 then validateTapeOneOfShape ops pools buf dCold cPc vTi
                                  else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                                  else validateTapePc ops pools buf dCold cPc vTi
                              if okField then STRef.write (i + 1) iRef
                              else STRef.write 0 okRef
                      )
                    pure 0
                  else pure 0
              else if not (validateTapeObjExactStr ops pools buf dCold curPc (curTi + 4) m) then
                STRef.write 0 okRef
              else pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- | Merged, single-hoist, tail-looping `opObjClosed` (4 Int STRefs, zero `Data_Unit_unit()`!).
validateTapeObjClosed
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeObjClosed ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    pcRef <- STRef.new pc
    tiRef <- STRef.new ti
    okRef <- STRef.new 1
    iRef <- STRef.new 0
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          curPc <- STRef.read pcRef
          pure (ok /= 0 && curPc >= 0)
      )
      ( do
          curPc <- STRef.read pcRef
          curTi <- STRef.read tiRef
          _ <- STRef.write (-1) pcRef
          let
            hdrMode =
              if unsafePartial (Array.unsafeIndex buf curTi) /= 6 then
                if unsafePartial (Array.unsafeIndex ops (curPc + 6)) == 0 then 0 else -1
              else
                let
                  n = unsafePartial (Array.unsafeIndex buf (curTi + 1))
                  m = unsafePartial (Array.unsafeIndex ops (curPc + 1))
                  reqCount = unsafePartial (Array.unsafeIndex ops (curPc + 2))
                  minP = unsafePartial (Array.unsafeIndex ops (curPc + 3))
                  maxP = unsafePartial (Array.unsafeIndex ops (curPc + 4))
                in if n < reqCount || n > m || (minP >= 0 && n < minP) || (maxP >= 0 && n > maxP) then -1
                   else if m == 0 then 0
                   else
                     let
                       allKwLen = unsafePartial (Array.unsafeIndex ops (curPc + 7))
                       reqKwLen = unsafePartial (Array.unsafeIndex ops (curPc + 8))
                       oKwLen = unsafePartial (Array.unsafeIndex buf (curTi + 3))
                     in if n == m && allKwLen > 0 && oKwLen > 0 then
                          if oKwLen == allKwLen then 5 else -1
                        else if n == reqCount && reqKwLen > 0 && oKwLen > 0 then
                          if oKwLen == reqKwLen then 1 else -1
                        else -2
          if hdrMode <= 0 then
            if hdrMode == -1 then STRef.write 0 okRef
            else if hdrMode == -2 then STRef.write (if validateTapeObjClosedMerge ops pools buf dCold curPc curTi then 1 else 0) okRef
            else pure 0
          else do
            let m = unsafePartial (Array.unsafeIndex ops (curPc + 1))
            let allKwLen = unsafePartial (Array.unsafeIndex ops (curPc + 7))
            let allKwOff = curPc + 9 + m * 5
            let oKwOff = unsafePartial (Array.unsafeIndex buf (curTi + 2))
            let kwOff = if hdrMode == 5 then allKwOff else allKwOff + allKwLen
            let kwLen = if hdrMode == 5 then allKwLen else unsafePartial (Array.unsafeIndex ops (curPc + 8))
            let vBase = if hdrMode == 5 then curPc + 9 else kwOff + kwLen
            let vCount = if hdrMode == 5 then m else unsafePartial (Array.unsafeIndex ops (curPc + 2))
            _ <- STRef.write 0 iRef
            _ <- ST.while
              ( do
                  ok <- STRef.read okRef
                  k <- STRef.read iRef
                  pure (ok /= 0 && k < kwLen)
              )
              ( do
                  k <- STRef.read iRef
                  if k + 1 < kwLen then
                    if unsafePartial (Array.unsafeIndex buf (oKwOff + k)) == unsafePartial (Array.unsafeIndex ops (kwOff + k))
                         && unsafePartial (Array.unsafeIndex buf (oKwOff + k + 1)) == unsafePartial (Array.unsafeIndex ops (kwOff + k + 1)) then
                      STRef.write (k + 2) iRef
                    else STRef.write 0 okRef
                  else if unsafePartial (Array.unsafeIndex buf (oKwOff + k)) == unsafePartial (Array.unsafeIndex ops (kwOff + k)) then
                    STRef.write (k + 1) iRef
                  else
                    STRef.write 0 okRef
              )
            okEq <- STRef.read okRef
            if okEq /= 0 then do
              let kvBase = curTi + 4
              _ <- STRef.write 0 iRef
              _ <- ST.while
                ( do
                    ok <- STRef.read okRef
                    i <- STRef.read iRef
                    pure (ok /= 0 && i < vCount)
                )
                ( do
                    i <- STRef.read iRef
                    let cPc = unsafePartial (Array.unsafeIndex ops (vBase + i * hdrMode))
                    if cPc < 0 then
                      STRef.write (i + 1) iRef
                    else do
                      let cOp = unsafePartial (Array.unsafeIndex ops cPc)
                      let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))
                      if cOp == 25 && i == vCount - 1 then do
                        _ <- STRef.write cPc pcRef
                        _ <- STRef.write vTi tiRef
                        STRef.write vCount iRef
                      else do
                        let
                          okField =
                            if cOp == 2 then
                              if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                              else
                                let
                                  cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                  minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                  maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                                in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
                            else if cOp == 3 then
                              if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                              else
                                let
                                  cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                  minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                  maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                                in if (minL >= 0 && cpLen < minL) || (maxL >= 0 && cpLen > maxL) then false
                                   else
                                     let rxOff = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                     in if rxOff >= 0 && cpLen > 0 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                          runOpsPackedRx ops rxOff (unsafePartial (Array.unsafeIndex ops rxOff)) buf (unsafePartial (Array.unsafeIndex buf (vTi + 4))) cpLen
                                        else validateTapeStrPat ops pools buf dCold cPc vTi
                            else if cOp == 4 then
                              if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                              else
                                let
                                  cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                  w0 = unsafePartial (Array.unsafeIndex buf (vTi + 3))
                                  mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                  occBase = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                  sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask
                                  sOff = occBase + sl * 3
                                  sLen = unsafePartial (Array.unsafeIndex ops sOff)
                                in if sLen < 0 then false
                                   else if sLen == cpLen && unsafePartial (Array.unsafeIndex ops (sOff + 1)) == w0 && w0 > 0 then
                                     if cpLen <= 4 then true
                                     else if cpLen <= 8 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0
                                               && unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (vTi + 4)) + 1))
                                                    == unsafePartial (Array.unsafeIndex ops (sOff + 2)) then true
                                     else containsTapeHashString ops pools buf dCold cPc vTi
                                   else containsTapeHashString ops pools buf dCold cPc vTi
                            else if cOp == 5 then
                              let fl = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                              in if unsafePartial (Array.unsafeIndex buf vTi) == 2 && (fl .&. 4) == 0 then
                                   let nv = unsafePartial (Array.unsafeIndex buf (vTi + 1))
                                   in ((fl .&. 1) == 0 || nv >= unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                                        && ((fl .&. 2) == 0 || nv <= unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                                 else validateTapeLeaf ops pools buf dCold cPc cOp vTi
                            else if cOp == 6 then
                              let tagV = unsafePartial (Array.unsafeIndex buf vTi)
                              in if tagV == 2 || tagV == 3 then
                                   checkTapeNumDirect pools dCold
                                     (unsafePartial (Array.unsafeIndex ops (cPc + 1)))
                                     (unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                                     (unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                                     tagV
                                     (unsafePartial (Array.unsafeIndex buf (vTi + 1)))
                                 else false
                            else if cOp == 7 then
                              let mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                              in if mask == maskBool then unsafePartial (Array.unsafeIndex buf vTi) == 1
                                 else matchesTapeTypeMask buf dCold mask vTi
                            else if cOp == 12 then validateTapeArrSimple ops pools buf dCold cPc vTi
                            else if cOp == 25 then validateTapeObjClosed ops pools buf dCold cPc vTi
                            else if cOp == 26 then validateTapeOneOfShape ops pools buf dCold cPc vTi
                            else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                            else validateTapePc ops pools buf dCold cPc vTi
                        if okField then STRef.write (i + 1) iRef
                        else STRef.write 0 okRef
                )
              pure 0
            else pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- | Zero-memcmp closed-object merge (single outer ST.while -> zero pre-loop array_get_int, zero `Data_Unit_unit()`!).
validateTapeObjClosedMerge
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeObjClosedMerge ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    doneRef <- STRef.new 0
    iRef <- STRef.new 0
    jRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          dn <- STRef.read doneRef
          pure (dn == 0)
      )
      ( do
          _ <- STRef.write 1 doneRef
          let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
          let kvBase = ti + 4
          let m = unsafePartial (Array.unsafeIndex ops (pc + 1))
          let kBase = unsafePartial (Array.unsafeIndex ops (pc + 5))
          let pBase = pc + 9
          _ <- ST.while
            ( do
                ok <- STRef.read okRef
                i <- STRef.read iRef
                j <- STRef.read jRef
                pure (ok /= 0 && i < n && j < m)
            )
            ( do
                i <- STRef.read iRef
                j <- STRef.read jRef
                let oSlot = kvBase + i * 5
                let pSlot = pBase + j * 5
                let sLen = unsafePartial (Array.unsafeIndex ops (pSlot + 2))
                let
                  matched =
                    if sLen > 0 then
                      if unsafePartial (Array.unsafeIndex buf (oSlot + 2)) /= sLen then false
                      else if unsafePartial (Array.unsafeIndex buf (oSlot + 3)) /= unsafePartial (Array.unsafeIndex ops (pSlot + 3)) then false
                      else if sLen <= 4 then true
                      else
                        let oPwOff = unsafePartial (Array.unsafeIndex buf (oSlot + 4))
                        in if sLen <= 8 then
                             unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops (pSlot + 4))
                           else
                             let sExt = unsafePartial (Array.unsafeIndex ops (pSlot + 4))
                             in if sLen <= 12 then
                                  unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops sExt)
                                    && unsafePartial (Array.unsafeIndex buf (oPwOff + 2)) == unsafePartial (Array.unsafeIndex ops (sExt + 1))
                                else if sLen <= 16 then
                                  unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops sExt)
                                    && unsafePartial (Array.unsafeIndex buf (oPwOff + 2)) == unsafePartial (Array.unsafeIndex ops (sExt + 1))
                                    && unsafePartial (Array.unsafeIndex buf (oPwOff + 3)) == unsafePartial (Array.unsafeIndex ops (sExt + 2))
                                else
                                  eqIntSlice2 buf (oPwOff + 1) ops sExt (((sLen + 3) `zshr` 2) - 1) 0
                    else if sLen == 0 then
                      unsafePartial (Array.unsafeIndex buf (oSlot + 2)) == 0
                    else
                      unsafePartial (Array.unsafeIndex dCold.strs (unsafePartial (Array.unsafeIndex buf oSlot)))
                        == unsafePartial (Array.unsafeIndex pools.strPool (kBase + j))
                if matched then do
                  let cPc = unsafePartial (Array.unsafeIndex ops pSlot)
                  let
                    passed =
                      if cPc >= 0 then
                        let
                          cOp = unsafePartial (Array.unsafeIndex ops cPc)
                          vTi = unsafePartial (Array.unsafeIndex buf (oSlot + 1))
                        in if cOp == 2 then
                             if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                             else
                               let
                                 cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                 minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                 maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                               in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
                           else if cOp == 3 then
                             if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                             else
                               let
                                 cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                 minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                 maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                               in if (minL >= 0 && cpLen < minL) || (maxL >= 0 && cpLen > maxL) then false
                                  else
                                    let rxOff = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                    in if rxOff >= 0 && cpLen > 0 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                         runOpsPackedRx ops rxOff (unsafePartial (Array.unsafeIndex ops rxOff)) buf (unsafePartial (Array.unsafeIndex buf (vTi + 4))) cpLen
                                       else validateTapeStrPat ops pools buf dCold cPc vTi
                           else if cOp == 4 then
                             if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                             else
                               let
                                 cpLen = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                 w0 = unsafePartial (Array.unsafeIndex buf (vTi + 3))
                                 mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                 occBase = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                 sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask
                                 eSOff = occBase + sl * 3
                                 eSLen = unsafePartial (Array.unsafeIndex ops eSOff)
                               in if eSLen < 0 then false
                                  else if eSLen == cpLen && unsafePartial (Array.unsafeIndex ops (eSOff + 1)) == w0 && w0 > 0 then
                                    if cpLen <= 4 then true
                                    else if cpLen <= 8 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0
                                              && unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (vTi + 4)) + 1))
                                                   == unsafePartial (Array.unsafeIndex ops (eSOff + 2)) then true
                                    else containsTapeHashString ops pools buf dCold cPc vTi
                                  else if unsafePartial (Array.unsafeIndex ops (occBase + (((sl + 1) .&. mask) * 3))) < 0 then false
                                  else containsTapeHashString ops pools buf dCold cPc vTi
                           else if cOp == 5 then
                             if unsafePartial (Array.unsafeIndex buf vTi) == 2 then
                               let
                                 nv = unsafePartial (Array.unsafeIndex buf (vTi + 1))
                                 fl = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                                 minI = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                                 maxI = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                 multI = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                               in if (fl .&. 1) /= 0 && nv < minI then false
                                  else if (fl .&. 2) /= 0 && nv > maxI then false
                                  else if (fl .&. 4) /= 0 then Int.rem nv multI == 0
                                  else true
                             else validateTapeLeaf ops pools buf dCold cPc cOp vTi
                           else if cOp == 6 then
                             let tagV = unsafePartial (Array.unsafeIndex buf vTi)
                             in if tagV == 2 || tagV == 3 then
                                  checkTapeNumDirect pools dCold
                                    (unsafePartial (Array.unsafeIndex ops (cPc + 1)))
                                    (unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                                    (unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                                    tagV
                                    (unsafePartial (Array.unsafeIndex buf (vTi + 1)))
                                else false
                           else if cOp == 7 then
                             let mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                             in if mask == maskBool then unsafePartial (Array.unsafeIndex buf vTi) == 1
                                else matchesTapeTypeMask buf dCold mask vTi
                           else if cOp == 12 then validateTapeArrSimple ops pools buf dCold cPc vTi
                           else if cOp == 25 then validateTapeObjClosed ops pools buf dCold cPc vTi
                           else if cOp == 26 then validateTapeOneOfShape ops pools buf dCold cPc vTi
                           else if cOp == 24 then validateTapeObjMap ops pools buf dCold cPc vTi
                           else if cOp == 0 then validateTapeObjExact ops pools buf dCold cPc vTi
                           else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                           else validateTapePc ops pools buf dCold cPc vTi
                      else cPc == -2
                  if passed then do
                    _ <- STRef.write (i + 1) iRef
                    STRef.write (j + 1) jRef
                  else STRef.write 0 okRef
                else if unsafePartial (Array.unsafeIndex ops (pSlot + 1)) == 1 then
                  STRef.write 0 okRef
                else if (n - i) >= (m - j) then
                  STRef.write 0 okRef
                else
                  STRef.write (j + 1) jRef
            )
          okNow <- STRef.read okRef
          if okNow /= 0 then do
            iEnd <- STRef.read iRef
            jEnd <- STRef.read jRef
            if iEnd < n then STRef.write 0 okRef
            else if validateTapeRemReq ops pBase m jEnd then pure 0
            else STRef.write 0 okRef
          else pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- | Merged, single-hoist `opArrSimple` (3 Int STRefs, zero `Data_Unit_unit()`!).
validateTapeArrSimple
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeArrSimple ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    doneRef <- STRef.new 0
    okRef <- STRef.new 1
    iRef <- STRef.new 0
    _ <- ST.while
      ( do
          d <- STRef.read doneRef
          pure (d == 0)
      )
      ( do
          _ <- STRef.write 1 doneRef
          if unsafePartial (Array.unsafeIndex buf ti) /= 5 then
            if unsafePartial (Array.unsafeIndex ops (pc + 6)) /= 0 then STRef.write 0 okRef
            else pure 0
          else do
            let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
            let minI = unsafePartial (Array.unsafeIndex ops (pc + 2))
            let maxI = unsafePartial (Array.unsafeIndex ops (pc + 3))
            if (minI >= 0 && n < minI) || (maxI >= 0 && n > maxI) then
              STRef.write 0 okRef
            else do
              let elemBase = ti + 2
              let itemPc = unsafePartial (Array.unsafeIndex ops (pc + 1))
              _ <-
                if itemPc >= 0 && n > 0 then do
                  let itemOp = unsafePartial (Array.unsafeIndex ops itemPc)
                  _ <- STRef.write 0 iRef
                  if itemOp == 2 then do
                    let minL = unsafePartial (Array.unsafeIndex ops (itemPc + 1))
                    let maxL = unsafePartial (Array.unsafeIndex ops (itemPc + 2))
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < n)
                      )
                      ( do
                          i <- STRef.read iRef
                          let eTi = unsafePartial (Array.unsafeIndex buf (elemBase + i))
                          if unsafePartial (Array.unsafeIndex buf eTi) == 4 then do
                            let cpLen = unsafePartial (Array.unsafeIndex buf (eTi + 2))
                            if (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL) then
                              STRef.write (i + 1) iRef
                            else
                              STRef.write 0 okRef
                          else
                            STRef.write 0 okRef
                      )
                    pure 0
                  else if itemOp == 4 then do
                    let mask = unsafePartial (Array.unsafeIndex ops (itemPc + 1))
                    let occBase = unsafePartial (Array.unsafeIndex ops (itemPc + 3))
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < n)
                      )
                      ( do
                          i <- STRef.read iRef
                          let eTi = unsafePartial (Array.unsafeIndex buf (elemBase + i))
                          if unsafePartial (Array.unsafeIndex buf eTi) == 4 then do
                            let cpLen = unsafePartial (Array.unsafeIndex buf (eTi + 2))
                            let w0 = unsafePartial (Array.unsafeIndex buf (eTi + 3))
                            let sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask
                            let sOff = occBase + sl * 3
                            let sLen = unsafePartial (Array.unsafeIndex ops sOff)
                            if sLen < 0 then
                              STRef.write 0 okRef
                            else if sLen == cpLen && unsafePartial (Array.unsafeIndex ops (sOff + 1)) == w0 && w0 > 0 then do
                              if cpLen <= 4 then
                                STRef.write (i + 1) iRef
                              else if cpLen <= 8 && unsafePartial (Array.unsafeIndex buf (eTi + 5)) > 0
                                        && unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (eTi + 4)) + 1))
                                             == unsafePartial (Array.unsafeIndex ops (sOff + 2)) then
                                STRef.write (i + 1) iRef
                              else if cpLen <= 12 && unsafePartial (Array.unsafeIndex buf (eTi + 5)) > 0
                                        && unsafePartial (Array.unsafeIndex ops (sOff + 2)) >= 0
                                        && unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (eTi + 4)) + 1))
                                             == unsafePartial (Array.unsafeIndex ops (unsafePartial (Array.unsafeIndex ops (sOff + 2))))
                                        && unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (eTi + 4)) + 2))
                                             == unsafePartial (Array.unsafeIndex ops (unsafePartial (Array.unsafeIndex ops (sOff + 2)) + 1)) then
                                STRef.write (i + 1) iRef
                              else if containsTapeHashString ops pools buf dCold itemPc eTi then
                                STRef.write (i + 1) iRef
                              else
                                STRef.write 0 okRef
                            else if unsafePartial (Array.unsafeIndex ops (occBase + (((sl + 1) .&. mask) * 3))) < 0 then
                              STRef.write 0 okRef
                            else if containsTapeHashString ops pools buf dCold itemPc eTi then
                              STRef.write (i + 1) iRef
                            else
                              STRef.write 0 okRef
                          else
                            STRef.write 0 okRef
                      )
                    pure 0
                  else if itemOp == 25 then do
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < n)
                      )
                      ( do
                          i <- STRef.read iRef
                          if validateTapeObjClosed ops pools buf dCold itemPc (unsafePartial (Array.unsafeIndex buf (elemBase + i))) then
                            STRef.write (i + 1) iRef
                          else
                            STRef.write 0 okRef
                      )
                    pure 0
                  else if itemOp == 0 then do
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < n)
                      )
                      ( do
                          i <- STRef.read iRef
                          if validateTapeObjExact ops pools buf dCold itemPc (unsafePartial (Array.unsafeIndex buf (elemBase + i))) then
                            STRef.write (i + 1) iRef
                          else
                            STRef.write 0 okRef
                      )
                    pure 0
                  else if itemOp == 26 then do
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < n)
                      )
                      ( do
                          i <- STRef.read iRef
                          if validateTapeOneOfShape ops pools buf dCold itemPc (unsafePartial (Array.unsafeIndex buf (elemBase + i))) then
                            STRef.write (i + 1) iRef
                          else
                            STRef.write 0 okRef
                      )
                    pure 0
                  else do
                    let leaf = isLeafOp itemOp
                    _ <- ST.while
                      ( do
                          ok <- STRef.read okRef
                          i <- STRef.read iRef
                          pure (ok /= 0 && i < n)
                      )
                      ( do
                          i <- STRef.read iRef
                          let eTi = unsafePartial (Array.unsafeIndex buf (elemBase + i))
                          let passed =
                                if leaf then validateTapeLeaf ops pools buf dCold itemPc itemOp eTi
                                else validateTapePc ops pools buf dCold itemPc eTi
                          if passed then STRef.write (i + 1) iRef
                          else STRef.write 0 okRef
                      )
                    pure 0
                else pure 0
              okAfterItems <- STRef.read okRef
              _ <-
                if okAfterItems /= 0 then do
                  let uniq = unsafePartial (Array.unsafeIndex ops (pc + 4))
                  if uniq == 1 && n > 1 then
                    if not (validateTapeUniqueItems buf dCold elemBase n) then STRef.write 0 okRef
                    else pure 0
                  else pure 0
                else pure 0
              okAfterUniq <- STRef.read okRef
              if okAfterUniq /= 0 then do
                let containsPc = unsafePartial (Array.unsafeIndex ops (pc + 5))
                if containsPc >= 0 then
                  if not (validateTapeContains ops pools buf dCold containsPc elemBase n) then STRef.write 0 okRef
                  else pure 0
                else pure 0
              else pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

validateTapeObjExactStr
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeObjExactStr ops pools buf dCold pc kvBase m =
  if m <= 0 then true
  else ST.run do
    let kBase = unsafePartial (Array.unsafeIndex ops (pc + 2))
    let cBase = pc + 4
    iRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < m)
      )
      ( do
          i <- STRef.read iRef
          let kIdx = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5))
          if unsafePartial (Array.unsafeIndex dCold.strs kIdx) == unsafePartial (Array.unsafeIndex pools.strPool (kBase + i)) then do
            let cPc = unsafePartial (Array.unsafeIndex ops (cBase + i))
            if cPc < 0 then
              STRef.write (i + 1) iRef
            else do
              let cOp = unsafePartial (Array.unsafeIndex ops cPc)
              let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))
              let passed =
                    if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                    else validateTapePc ops pools buf dCold cPc vTi
              if passed then STRef.write (i + 1) iRef
              else STRef.write 0 okRef
          else
            STRef.write 0 okRef
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

validateTapeObjSimpleSparse
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeObjSimpleSparse ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    doneRef <- STRef.new 0
    jRef <- STRef.new 0
    okRef <- STRef.new 1
    kRef <- STRef.new 0
    foundRef <- STRef.new (-1)
    _ <- ST.while
      ( do
          dn <- STRef.read doneRef
          pure (dn == 0)
      )
      ( do
          _ <- STRef.write 1 doneRef
          let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
          let kvBase = ti + 4
          let m = unsafePartial (Array.unsafeIndex ops (pc + 1))
          let kBase = unsafePartial (Array.unsafeIndex ops (pc + 6))
          let pBase = pc + 8
          _ <- ST.while
            ( do
                ok <- STRef.read okRef
                j <- STRef.read jRef
                pure (ok /= 0 && j < m)
            )
            ( do
                j <- STRef.read jRef
                let pSlot = pBase + j * 5
                let sLen = unsafePartial (Array.unsafeIndex ops (pSlot + 2))
                _ <-
                  if sLen >= 0 && sLen <= 16 then do
                    let sW0 = unsafePartial (Array.unsafeIndex ops (pSlot + 3))
                    let sW1OrOff = unsafePartial (Array.unsafeIndex ops (pSlot + 4))
                    _ <- STRef.write (-1) foundRef
                    _ <- STRef.write 0 kRef
                    _ <- ST.while
                      ( do
                          f <- STRef.read foundRef
                          ki <- STRef.read kRef
                          pure (f < 0 && ki < n)
                      )
                      ( do
                          ki <- STRef.read kRef
                          let oSlot = kvBase + ki * 5
                          if unsafePartial (Array.unsafeIndex buf (oSlot + 2)) == sLen
                               && unsafePartial (Array.unsafeIndex buf (oSlot + 3)) == sW0 then do
                            if sLen <= 4 then STRef.write ki foundRef
                            else do
                              let oPwOff = unsafePartial (Array.unsafeIndex buf (oSlot + 4))
                              let
                                eqRest =
                                  if sLen <= 8 then
                                    unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == sW1OrOff
                                  else if sLen <= 12 then
                                    unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops sW1OrOff)
                                      && unsafePartial (Array.unsafeIndex buf (oPwOff + 2)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + 1))
                                  else
                                    unsafePartial (Array.unsafeIndex buf (oPwOff + 1)) == unsafePartial (Array.unsafeIndex ops sW1OrOff)
                                      && unsafePartial (Array.unsafeIndex buf (oPwOff + 2)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + 1))
                                      && unsafePartial (Array.unsafeIndex buf (oPwOff + 3)) == unsafePartial (Array.unsafeIndex ops (sW1OrOff + 2))
                              if eqRest then STRef.write ki foundRef
                              else STRef.write (ki + 1) kRef
                          else
                            STRef.write (ki + 1) kRef
                      )
                    pure 0
                  else if sLen >= 0 then
                    STRef.write (findTapeKeyPacked ops buf kvBase n (pSlot + 2)) foundRef
                  else
                    STRef.write (findTapeKeyIndex pools dCold buf kvBase n (kBase + j)) foundRef
                idx <- STRef.read foundRef
                if idx < 0 then
                  if unsafePartial (Array.unsafeIndex ops (pSlot + 1)) == 1 then
                    STRef.write 0 okRef
                  else
                    STRef.write (j + 1) jRef
                else do
                  let cPc = unsafePartial (Array.unsafeIndex ops pSlot)
                  if cPc < 0 then
                    STRef.write (j + 1) jRef
                  else do
                    let cOp = unsafePartial (Array.unsafeIndex ops cPc)
                    let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + idx * 5 + 1))
                    let
                      passed =
                        if cOp == 27 then
                          let
                            tag = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                            ev = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                            vTag = unsafePartial (Array.unsafeIndex buf vTi)
                          in if tag == 0 then vTag == 0
                             else if tag == 1 then vTag == 1 && unsafePartial (Array.unsafeIndex buf (vTi + 1)) == ev
                             else if vTag == 2 then unsafePartial (Array.unsafeIndex buf (vTi + 1)) == ev
                             else if vTag == 3 then unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (vTi + 1)))) == Int.toNumber ev
                             else false
                        else if cOp == 9 then
                          if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                          else
                            let eCpLen = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                            in if unsafePartial (Array.unsafeIndex buf (vTi + 2)) /= eCpLen then false
                               else
                                 let eW0 = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                                 in if unsafePartial (Array.unsafeIndex buf (vTi + 3)) /= eW0 then false
                                    else if eCpLen <= 4 && eW0 > 0 then true
                                    else if eCpLen <= 8 && eW0 > 0 && unsafePartial (Array.unsafeIndex buf (vTi + 5)) > 0 then
                                      unsafePartial (Array.unsafeIndex buf (unsafePartial (Array.unsafeIndex buf (vTi + 4)) + 1))
                                        == unsafePartial (Array.unsafeIndex ops (cPc + 4))
                                    else validateTapeStrConst ops pools buf dCold cPc vTi
                        else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                        else validateTapePc ops pools buf dCold cPc vTi
                    if passed then STRef.write (j + 1) jRef
                    else STRef.write 0 okRef
            )
          pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

validateTapeObjSimpleMerge
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeObjSimpleMerge ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
    let kvBase = ti + 4
    let m = unsafePartial (Array.unsafeIndex ops (pc + 1))
    let addMode = unsafePartial (Array.unsafeIndex ops (pc + 3))
    let kBase = unsafePartial (Array.unsafeIndex ops (pc + 6))
    let pBase = pc + 8
    iRef <- STRef.new 0
    jRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          j <- STRef.read jRef
          pure (ok /= 0 && i < n && j < m)
      )
      ( do
          i <- STRef.read iRef
          j <- STRef.read jRef
          let kIdx = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5))
          let okStr = unsafePartial (Array.unsafeIndex dCold.strs kIdx)
          let skStr = unsafePartial (Array.unsafeIndex pools.strPool (kBase + j))
          let pSlot = pBase + j * 5
          if okStr == skStr then do
            let cPc = unsafePartial (Array.unsafeIndex ops pSlot)
            if cPc >= 0 then do
              let cOp = unsafePartial (Array.unsafeIndex ops cPc)
              let vTi = unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))
              let passed =
                    if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp vTi
                    else validateTapePc ops pools buf dCold cPc vTi
              if passed then do
                _ <- STRef.write (i + 1) iRef
                STRef.write (j + 1) jRef
              else STRef.write 0 okRef
            else if cPc == -2 then do
              _ <- STRef.write (i + 1) iRef
              STRef.write (j + 1) jRef
            else if addMode == -1 then
              STRef.write 0 okRef
            else if addMode == -2 then do
              _ <- STRef.write (i + 1) iRef
              STRef.write (j + 1) jRef
            else if validateTapePc ops pools buf dCold addMode (unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))) then do
              _ <- STRef.write (i + 1) iRef
              STRef.write (j + 1) jRef
            else STRef.write 0 okRef
          else if okStr < skStr then do
            if addMode == -1 then
              STRef.write 0 okRef
            else if addMode == -2 then
              STRef.write (i + 1) iRef
            else if validateTapePc ops pools buf dCold addMode (unsafePartial (Array.unsafeIndex buf (kvBase + i * 5 + 1))) then
              STRef.write (i + 1) iRef
            else STRef.write 0 okRef
          else do
            if unsafePartial (Array.unsafeIndex ops (pSlot + 1)) == 1 then
              STRef.write 0 okRef
            else
              STRef.write (j + 1) jRef
      )
    ok <- STRef.read okRef
    if ok == 0 then pure false
    else do
      i <- STRef.read iRef
      j <- STRef.read jRef
      if i >= n then pure (validateTapeRemReq ops pBase m j)
      else if addMode == -2 then pure true
      else if addMode == -1 then pure false
      else pure (validateTapeObjAddVals ops pools buf dCold addMode (kvBase + i * 5 + 1) (n - i))

validateTapeObjAddVals :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeObjAddVals ops pools buf dCold addPc valSlotBase count =
  if count <= 0 then true
  else ST.run do
    iRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < count)
      )
      ( do
          i <- STRef.read iRef
          let vTi = unsafePartial (Array.unsafeIndex buf (valSlotBase + i * 5))
          if validateTapePc ops pools buf dCold addPc vTi then
            STRef.write (i + 1) iRef
          else
            STRef.write 0 okRef
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

-- | Single-hoist `opObjMap`: handles `propertyNames` (`opStrPat` with pre-merged `minL`/`maxL`)
-- | and `patternProperties` at 100% zero-alloc packed ASCII speed via `runOpsPackedRx`!
validateTapeObjMap
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeObjMap ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    doneRef <- STRef.new 0
    okRef <- STRef.new 1
    iRef <- STRef.new 0
    _ <- ST.while
      ( do
          d <- STRef.read doneRef
          pure (d == 0)
      )
      ( do
          _ <- STRef.write 1 doneRef
          if unsafePartial (Array.unsafeIndex buf ti) /= 6 then
            if unsafePartial (Array.unsafeIndex ops (pc + 1)) /= 0 then STRef.write 0 okRef
            else pure 0
          else do
            let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
            let minP = unsafePartial (Array.unsafeIndex ops (pc + 2))
            let maxP = unsafePartial (Array.unsafeIndex ops (pc + 3))
            if (minP >= 0 && n < minP) || (maxP >= 0 && n > maxP) then
              STRef.write 0 okRef
            else do
              let kvBase = ti + 4
              let pnPc = unsafePartial (Array.unsafeIndex ops (pc + 4))
              let addMode = unsafePartial (Array.unsafeIndex ops (pc + 5))
              let nPats = unsafePartial (Array.unsafeIndex ops (pc + 6))
              let patBase = pc + 7
              let pnIsFastPat = pnPc >= 0 && unsafePartial (Array.unsafeIndex ops pnPc) == opStrPat
              let pnMinL = if pnIsFastPat then unsafePartial (Array.unsafeIndex ops (pnPc + 1)) else (-1)
              let pnMaxL = if pnIsFastPat then unsafePartial (Array.unsafeIndex ops (pnPc + 2)) else (-1)
              let pnFastRxOff = if pnIsFastPat then unsafePartial (Array.unsafeIndex ops (pnPc + 4)) else (-1)
              let pnKind = if pnFastRxOff >= 0 then unsafePartial (Array.unsafeIndex ops pnFastRxOff) else (-1)
              _ <- STRef.write 0 iRef
              _ <- ST.while
                ( do
                    ok <- STRef.read okRef
                    i <- STRef.read iRef
                    pure (ok /= 0 && i < n)
                )
                ( do
                    i <- STRef.read iRef
                    let oSlot = kvBase + i * 5
                    let kIdx = unsafePartial (Array.unsafeIndex buf oSlot)
                    let kLen = unsafePartial (Array.unsafeIndex buf (oSlot + 2))
                    let kPwOff = unsafePartial (Array.unsafeIndex buf (oSlot + 4))
                    let pnOk =
                          if pnPc < 0 then true
                          else if pnIsFastPat && kLen >= 0 && pnFastRxOff >= 0 then
                            if (pnMinL >= 0 && kLen < pnMinL) || (pnMaxL >= 0 && kLen > pnMaxL) then false
                            else if kLen == 0 then
                              if pnKind == 5 || pnKind == 6 then unsafePartial (Array.unsafeIndex ops (pnFastRxOff + 131)) == 1
                              else pnKind == 0 || pnKind == 2 || pnKind == 8
                            else if pnKind == 4 then
                              runOpsLeadAsciiLoop ops (pnFastRxOff + 131) buf kPwOff kLen (pnFastRxOff + 3)
                            else if pnKind == 2 then
                              runOpsAsciiClass ops (pnFastRxOff + 3) buf kPwOff kLen
                            else
                              runOpsPackedRx ops pnFastRxOff pnKind buf kPwOff kLen
                          else
                            evalTapePropNameSlow ops pools dCold pnPc kIdx
                    if not pnOk then
                      STRef.write 0 okRef
                    else if nPats == 0 then do
                      if addMode == -2 then
                        STRef.write (i + 1) iRef
                      else if addMode == -1 then
                        STRef.write 0 okRef
                      else do
                        let vTi = unsafePartial (Array.unsafeIndex buf (oSlot + 1))
                        let aOp = unsafePartial (Array.unsafeIndex ops addMode)
                        let passed =
                              if aOp == 7 then
                                let
                                  mask = unsafePartial (Array.unsafeIndex ops (addMode + 1))
                                  tg = unsafePartial (Array.unsafeIndex buf vTi)
                                in case tg of
                                     0 -> (mask .&. maskNull) /= 0
                                     1 -> (mask .&. maskBool) /= 0
                                     2 -> (mask .&. (maskInt .|. maskNumber)) /= 0
                                     3 ->
                                       if (mask .&. maskNumber) /= 0 then true
                                       else if (mask .&. maskInt) /= 0 then
                                         let x = unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (vTi + 1))))
                                         in Number.isFinite x && Number.floor x == x
                                       else false
                                     4 -> (mask .&. maskString) /= 0
                                     5 -> (mask .&. maskArray) /= 0
                                     _ -> (mask .&. maskObject) /= 0
                              else if aOp == 2 then
                                if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                                else
                                  let
                                    cpL = unsafePartial (Array.unsafeIndex buf (vTi + 2))
                                    mnL = unsafePartial (Array.unsafeIndex ops (addMode + 1))
                                    mxL = unsafePartial (Array.unsafeIndex ops (addMode + 2))
                                  in (mnL < 0 || cpL >= mnL) && (mxL < 0 || cpL <= mxL)
                              else if isLeafOp aOp then validateTapeLeaf ops pools buf dCold addMode aOp vTi
                              else validateTapePc ops pools buf dCold addMode vTi
                        if passed then STRef.write (i + 1) iRef
                        else STRef.write 0 okRef
                    else if nPats == 1 then do
                      let rxIdx0 = unsafePartial (Array.unsafeIndex ops patBase)
                      let rxOff0 = unsafePartial (Array.unsafeIndex ops (patBase + 1))
                      let valPc0 = unsafePartial (Array.unsafeIndex ops (patBase + 2))
                      let vTi = unsafePartial (Array.unsafeIndex buf (oSlot + 1))
                      let matched0 =
                            if kLen >= 0 && rxOff0 >= 0 then
                              validateTapeKeyPat ops rxOff0 kLen buf kPwOff
                            else
                              evalTapeKeyPatSlow pools dCold rxIdx0 kIdx
                      if matched0 then do
                        let vOp = unsafePartial (Array.unsafeIndex ops valPc0)
                        let passed =
                              if isLeafOp vOp then validateTapeLeaf ops pools buf dCold valPc0 vOp vTi
                              else validateTapePc ops pools buf dCold valPc0 vTi
                        if passed then STRef.write (i + 1) iRef
                        else STRef.write 0 okRef
                      else if addMode == -2 then
                        STRef.write (i + 1) iRef
                      else if addMode == -1 then
                        STRef.write 0 okRef
                      else do
                        let aOp = unsafePartial (Array.unsafeIndex ops addMode)
                        let passed =
                              if isLeafOp aOp then validateTapeLeaf ops pools buf dCold addMode aOp vTi
                              else validateTapePc ops pools buf dCold addMode vTi
                        if passed then STRef.write (i + 1) iRef
                        else STRef.write 0 okRef
                    else do
                      let vTi = unsafePartial (Array.unsafeIndex buf (oSlot + 1))
                      let patRes = checkTapeMapPats ops pools buf dCold patBase nPats kIdx vTi
                      if patRes < 0 then STRef.write 0 okRef
                      else if patRes == 1 || addMode == -2 then STRef.write (i + 1) iRef
                      else if addMode == -1 then STRef.write 0 okRef
                      else if validateTapePc ops pools buf dCold addMode vTi then STRef.write (i + 1) iRef
                      else STRef.write 0 okRef
                )
              pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

checkTapeMapPats
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Int -> Int
checkTapeMapPats ops pools buf dCold patBase nPats kIdx vTi = ST.run do
  pRef <- STRef.new 0
  resRef <- STRef.new 0
  _ <- ST.while
    ( do
        r <- STRef.read resRef
        p <- STRef.read pRef
        pure (r >= 0 && p < nPats)
    )
    ( do
        p <- STRef.read pRef
        let rxIdx = unsafePartial (Array.unsafeIndex ops (patBase + p * 3))
        if evalTapeKeyPatSlow pools dCold rxIdx kIdx then do
          let valPc = unsafePartial (Array.unsafeIndex ops (patBase + p * 3 + 2))
          if validateTapePc ops pools buf dCold valPc vTi then do
            _ <- STRef.write 1 resRef
            STRef.write (p + 1) pRef
          else
            STRef.write (-1) resRef
        else
          STRef.write (p + 1) pRef
    )
  STRef.read resRef

validateTapeArrTuple
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapeArrTuple ops pools buf dCold pc ti =
  if ti < 0 then false
  else ST.run do
    doneRef <- STRef.new 0
    okRef <- STRef.new 1
    iRef <- STRef.new 0
    _ <- ST.while
      ( do
          d <- STRef.read doneRef
          pure (d == 0)
      )
      ( do
          _ <- STRef.write 1 doneRef
          if unsafePartial (Array.unsafeIndex buf ti) /= 5 then
            if unsafePartial (Array.unsafeIndex ops (pc + 1)) /= 0 then STRef.write 0 okRef
            else pure 0
          else do
            let n = unsafePartial (Array.unsafeIndex buf (ti + 1))
            let minI = unsafePartial (Array.unsafeIndex ops (pc + 2))
            let maxI = unsafePartial (Array.unsafeIndex ops (pc + 3))
            if (minI >= 0 && n < minI) || (maxI >= 0 && n > maxI) then
              STRef.write 0 okRef
            else do
              let elemBase = ti + 2
              let tLen = unsafePartial (Array.unsafeIndex ops (pc + 7))
              let tBase = pc + 8
              let prefixLen = min tLen n
              _ <- STRef.write 0 iRef
              _ <- ST.while
                ( do
                    ok <- STRef.read okRef
                    i <- STRef.read iRef
                    pure (ok /= 0 && i < prefixLen)
                )
                ( do
                    i <- STRef.read iRef
                    let cPc = unsafePartial (Array.unsafeIndex ops (tBase + i))
                    let cOp = unsafePartial (Array.unsafeIndex ops cPc)
                    let eTi = unsafePartial (Array.unsafeIndex buf (elemBase + i))
                    if cOp == 6 then do
                      let tagV = unsafePartial (Array.unsafeIndex buf eTi)
                      if tagV == 2 || tagV == 3 then
                        if checkTapeNumDirect pools dCold
                             (unsafePartial (Array.unsafeIndex ops (cPc + 1)))
                             (unsafePartial (Array.unsafeIndex ops (cPc + 2)))
                             (unsafePartial (Array.unsafeIndex ops (cPc + 3)))
                             tagV
                             (unsafePartial (Array.unsafeIndex buf (eTi + 1))) then
                          STRef.write (i + 1) iRef
                        else STRef.write 0 okRef
                      else STRef.write 0 okRef
                    else do
                      let passed =
                            if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp eTi
                            else validateTapePc ops pools buf dCold cPc eTi
                      if passed then STRef.write (i + 1) iRef
                      else STRef.write 0 okRef
                )
              okNow <- STRef.read okRef
              _ <- if okNow /= 0 && tLen < n then do
                let addMode = unsafePartial (Array.unsafeIndex ops (pc + 5))
                if addMode == -1 then
                  STRef.write 0 okRef
                else if addMode >= 0 then do
                  let addOp = unsafePartial (Array.unsafeIndex ops addMode)
                  let leaf = isLeafOp addOp
                  _ <- STRef.write tLen iRef
                  _ <- ST.while
                    ( do
                        ok <- STRef.read okRef
                        i <- STRef.read iRef
                        pure (ok /= 0 && i < n)
                    )
                    ( do
                        i <- STRef.read iRef
                        let eTi = unsafePartial (Array.unsafeIndex buf (elemBase + i))
                        let passed =
                              if leaf then validateTapeLeaf ops pools buf dCold addMode addOp eTi
                              else validateTapePc ops pools buf dCold addMode eTi
                        if passed then STRef.write (i + 1) iRef
                        else STRef.write 0 okRef
                    )
                  pure 0
                else pure 0
              else pure 0
              ok2 <- STRef.read okRef
              if ok2 /= 0 then do
                let uniq = unsafePartial (Array.unsafeIndex ops (pc + 4))
                let uniqOk = if uniq == 1 && n > 1 then validateTapeUniqueItems buf dCold elemBase n else true
                if not uniqOk then STRef.write 0 okRef
                else do
                  let containsPc = unsafePartial (Array.unsafeIndex ops (pc + 6))
                  if containsPc < 0 then pure 0
                  else if validateTapeContains ops pools buf dCold containsPc elemBase n then pure 0
                  else STRef.write 0 okRef
              else pure 0
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

validateTapeContains
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeContains ops pools buf dCold cPc elemBase n =
  if n <= 0 then false
  else ST.run do
    doneRef <- STRef.new 0
    iRef <- STRef.new 0
    hitRef <- STRef.new 0
    _ <- ST.while
      ( do
          dn <- STRef.read doneRef
          pure (dn == 0)
      )
      ( do
          _ <- STRef.write 1 doneRef
          let cOp = unsafePartial (Array.unsafeIndex ops cPc)
          let isSparseObj =
                cOp == 1
                  && unsafePartial (Array.unsafeIndex ops (cPc + 3)) == -2
                  && unsafePartial (Array.unsafeIndex ops (cPc + 1)) > 0
                  && unsafePartial (Array.unsafeIndex ops (cPc + 1)) <= 2
          _ <- ST.while
            ( do
                h <- STRef.read hitRef
                i <- STRef.read iRef
                pure (h == 0 && i < n)
            )
            ( do
                i <- STRef.read iRef
                let eTi = unsafePartial (Array.unsafeIndex buf (elemBase + i))
                let
                  matched =
                    if isSparseObj then
                      if unsafePartial (Array.unsafeIndex buf eTi) /= 6 then
                        unsafePartial (Array.unsafeIndex ops (cPc + 7)) == 0
                      else
                        let
                          en = unsafePartial (Array.unsafeIndex buf (eTi + 1))
                          reqC = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                          minP = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                          maxP = unsafePartial (Array.unsafeIndex ops (cPc + 5))
                        in if en < reqC || (minP >= 0 && en < minP) || (maxP >= 0 && en > maxP) then false
                           else validateTapeObjSimpleSparse ops pools buf dCold cPc eTi
                    else validateTapePc ops pools buf dCold cPc eTi
                if matched then STRef.write 1 hitRef
                else STRef.write (i + 1) iRef
            )
          pure 0
      )
    h <- STRef.read hitRef
    pure (h /= 0)

validateTapeAllOf
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeAllOf ops pools buf dCold base k ti =
  if k <= 0 then true
  else ST.run do
    iRef <- STRef.new 0
    okRef <- STRef.new 1
    _ <- ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok /= 0 && i < k)
      )
      ( do
          i <- STRef.read iRef
          let cPc = unsafePartial (Array.unsafeIndex ops (base + i))
          let cOp = unsafePartial (Array.unsafeIndex ops cPc)
          let passed =
                if cOp == 25 then validateTapeObjClosed ops pools buf dCold cPc ti
                else if cOp == 0 then validateTapeObjExact ops pools buf dCold cPc ti
                else if cOp == 26 then validateTapeOneOfShape ops pools buf dCold cPc ti
                else if cOp == 18 then
                  let sPc = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                  in not (validateTapePc ops pools buf dCold sPc ti)
                else if cOp == 19 then
                  let
                    ifPc = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                    thenPc = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                    elsePc = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                  in if validateTapePc ops pools buf dCold ifPc ti then
                       if thenPc >= 0 then validateTapePc ops pools buf dCold thenPc ti else true
                     else
                       if elsePc >= 0 then validateTapePc ops pools buf dCold elsePc ti else true
                else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp ti
                else validateTapePc ops pools buf dCold cPc ti
          if passed then STRef.write (i + 1) iRef
          else STRef.write 0 okRef
      )
    ok <- STRef.read okRef
    pure (ok /= 0)

validateTapeAnyOf
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeAnyOf ops pools buf dCold base k ti =
  if k <= 0 then false
  else ST.run do
    iRef <- STRef.new 0
    hitRef <- STRef.new 0
    _ <- ST.while
      ( do
          h <- STRef.read hitRef
          i <- STRef.read iRef
          pure (h == 0 && i < k)
      )
      ( do
          i <- STRef.read iRef
          let cPc = unsafePartial (Array.unsafeIndex ops (base + i))
          let cOp = unsafePartial (Array.unsafeIndex ops cPc)
          let
            passed =
              if cOp == 7 then
                let
                  mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                  tg = unsafePartial (Array.unsafeIndex buf ti)
                in case tg of
                     0 -> (mask .&. maskNull) /= 0
                     1 -> (mask .&. maskBool) /= 0
                     2 -> (mask .&. (maskInt .|. maskNumber)) /= 0
                     3 ->
                       if (mask .&. maskNumber) /= 0 then true
                       else if (mask .&. maskInt) /= 0 then
                         let x = unsafePartial (Array.unsafeIndex dCold.nums (unsafePartial (Array.unsafeIndex buf (ti + 1))))
                         in Number.isFinite x && Number.floor x == x
                       else false
                     4 -> (mask .&. maskString) /= 0
                     5 -> (mask .&. maskArray) /= 0
                     _ -> (mask .&. maskObject) /= 0
              else if cOp == 2 then
                if unsafePartial (Array.unsafeIndex buf ti) /= 4 then false
                else
                  let
                    cpL = unsafePartial (Array.unsafeIndex buf (ti + 2))
                    mnL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                    mxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                  in (mnL < 0 || cpL >= mnL) && (mxL < 0 || cpL <= mxL)
              else if isLeafOp cOp then validateTapeLeaf ops pools buf dCold cPc cOp ti
              else validateTapePc ops pools buf dCold cPc ti
          if passed then STRef.write 1 hitRef
          else STRef.write (i + 1) iRef
      )
    h <- STRef.read hitRef
    pure (h /= 0)

validateTapeOneOf
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Int -> Boolean
validateTapeOneOf ops pools buf dCold base k ti =
  if k <= 0 then false
  else ST.run do
    iRef <- STRef.new 0
    hitsRef <- STRef.new 0
    _ <- ST.while
      ( do
          h <- STRef.read hitsRef
          i <- STRef.read iRef
          pure (h <= 1 && i < k)
      )
      ( do
          i <- STRef.read iRef
          if validateTapePc ops pools buf dCold (unsafePartial (Array.unsafeIndex ops (base + i))) ti then do
            h <- STRef.read hitsRef
            _ <- STRef.write (h + 1) hitsRef
            STRef.write (i + 1) iRef
          else
            STRef.write (i + 1) iRef
      )
    h <- STRef.read hitsRef
    pure (h == 1)

-- | 7-arg top-level bytecode dispatcher (hot nested ops bypass this via direct calls!).
validateTapePc
  :: Array Int -> VmPools -> Array Int -> DocCold -> Int -> Int -> Boolean
validateTapePc ops pools buf dCold pc ti =
  let op = unsafePartial (Array.unsafeIndex ops pc)
  in if isLeafOp op then
       validateTapeLeaf ops pools buf dCold pc op ti
     else case op of
       0 -> validateTapeObjExact ops pools buf dCold pc ti
       1 ->
         if unsafePartial (Array.unsafeIndex buf ti) /= 6 then
           unsafePartial (Array.unsafeIndex ops (pc + 7)) == 0
         else
           let
             n = unsafePartial (Array.unsafeIndex buf (ti + 1))
             m = unsafePartial (Array.unsafeIndex ops (pc + 1))
             reqCount = unsafePartial (Array.unsafeIndex ops (pc + 2))
             addMode = unsafePartial (Array.unsafeIndex ops (pc + 3))
             minP = unsafePartial (Array.unsafeIndex ops (pc + 4))
             maxP = unsafePartial (Array.unsafeIndex ops (pc + 5))
           in if n < reqCount || (minP >= 0 && n < minP) || (maxP >= 0 && n > maxP) then false
              else if addMode == -2 && m > 0 && (m <= 2 || m * 3 < n) then
                validateTapeObjSimpleSparse ops pools buf dCold pc ti
              else if m == 0 then
                if addMode == -2 then true
                else validateTapeObjAddVals ops pools buf dCold addMode (ti + 5) n
              else
                validateTapeObjSimpleMerge ops pools buf dCold pc ti
       12 -> validateTapeArrSimple ops pools buf dCold pc ti
       13 ->
         if unsafePartial (Array.unsafeIndex buf ti) /= 6 then false
         else
           let
             n = unsafePartial (Array.unsafeIndex buf (ti + 1))
             discIdx = unsafePartial (Array.unsafeIndex ops (pc + 1))
             idx = findTapeKeyIndex pools dCold buf (ti + 4) n discIdx
           in if idx < 0 then false
              else
                let vTi = unsafePartial (Array.unsafeIndex buf (ti + 4 + idx * 5 + 1))
                in if unsafePartial (Array.unsafeIndex buf vTi) /= 4 then false
                   else
                     let bidPc = lookupTapeTaggedBranch ops pools buf dCold pc vTi
                     in if bidPc < 0 then false
                        else if unsafePartial (Array.unsafeIndex ops bidPc) == opObjExact then
                          validateTapeObjExact ops pools buf dCold bidPc ti
                        else validateTapePc ops pools buf dCold bidPc ti
       15 -> validateTapeAllOf ops pools buf dCold (pc + 2) (unsafePartial (Array.unsafeIndex ops (pc + 1))) ti
       16 -> validateTapeAnyOf ops pools buf dCold (pc + 2) (unsafePartial (Array.unsafeIndex ops (pc + 1))) ti
       17 -> validateTapeOneOf ops pools buf dCold (pc + 2) (unsafePartial (Array.unsafeIndex ops (pc + 1))) ti
       18 -> not (validateTapePc ops pools buf dCold (unsafePartial (Array.unsafeIndex ops (pc + 1))) ti)
       19 ->
         let
           ifPc = unsafePartial (Array.unsafeIndex ops (pc + 1))
           thenPc = unsafePartial (Array.unsafeIndex ops (pc + 2))
           elsePc = unsafePartial (Array.unsafeIndex ops (pc + 3))
         in if validateTapePc ops pools buf dCold ifPc ti then
              if thenPc >= 0 then validateTapePc ops pools buf dCold thenPc ti else true
            else
              if elsePc >= 0 then validateTapePc ops pools buf dCold elsePc ti else true
       20 ->
         if unsafePartial (Array.unsafeIndex buf ti) /= 6 then
           unsafePartial (Array.unsafeIndex ops (pc + 1)) == 0
         else
           let
             n = unsafePartial (Array.unsafeIndex buf (ti + 1))
             m = unsafePartial (Array.unsafeIndex ops (pc + 2))
           in if n < m then false
              else if m == 1 then
                let sLen = unsafePartial (Array.unsafeIndex ops (pc + 4))
                in if sLen >= 0 then findTapeKeyPacked ops buf (ti + 4) n (pc + 4) >= 0
                   else findTapeKeyIndex pools dCold buf (ti + 4) n (unsafePartial (Array.unsafeIndex ops (pc + 3))) >= 0
              else validateTapeReqPackedLoop ops pools dCold buf pc ti m
       21 ->
         if unsafePartial (Array.unsafeIndex buf ti) /= 6 then true
         else
           let
             n = unsafePartial (Array.unsafeIndex buf (ti + 1))
             kLen = unsafePartial (Array.unsafeIndex ops (pc + 4))
             hasTrigger =
               if kLen >= 0 then findTapeKeyPacked ops buf (ti + 4) n (pc + 4) >= 0
               else findTapeKeyIndex pools dCold buf (ti + 4) n (unsafePartial (Array.unsafeIndex ops (pc + 1))) >= 0
           in if not hasTrigger then true
              else validateTapeReqPackedLoop ops pools dCold buf pc ti (unsafePartial (Array.unsafeIndex ops (pc + 2)))
       22 ->
         if unsafePartial (Array.unsafeIndex buf ti) /= 6 then true
         else
           let
             n = unsafePartial (Array.unsafeIndex buf (ti + 1))
             kLen = unsafePartial (Array.unsafeIndex ops (pc + 3))
             hasTrigger =
               if kLen >= 0 then findTapeKeyPacked ops buf (ti + 4) n (pc + 3) >= 0
               else findTapeKeyIndex pools dCold buf (ti + 4) n (unsafePartial (Array.unsafeIndex ops (pc + 1))) >= 0
           in if not hasTrigger then true
              else validateTapePc ops pools buf dCold (unsafePartial (Array.unsafeIndex ops (pc + 2))) ti
       23 -> validateTapeArrTuple ops pools buf dCold pc ti
       24 -> validateTapeObjMap ops pools buf dCold pc ti
       25 -> validateTapeObjClosed ops pools buf dCold pc ti
       26 -> validateTapeOneOfShape ops pools buf dCold pc ti
       _ -> evalTapeGeneral ops pools buf dCold (unsafePartial (Array.unsafeIndex ops (pc + 1))) ti
