module Ajv.Validate
  ( validate
  , validatePc
  , validateErrors
  , validateGeneralAt
  , checkUniqueItems
  , checkMultipleOfFloat
  ) where

import Prelude

import Ajv.Json (JValue(..), computeStrW0, countCodePoints, hasKey, jsonEq, jsonHash, lookupKey)
import Ajv.Regex (matchRegex, matchRegexKey, matchRegexPacked)
import Ajv.Schema
  ( ArrSpec(..)
  , CombSpec(..)
  , CompiledSchema(..)
  , ConstEnumSpec(..)
  , DepRule(..)
  , GeneralSchema(..)
  , MaybeCompiledRegex(..)
  , NumSpec(..)
  , ObjSpec(..)
  , PatProp(..)
  , PropTable(..)
  , SchemaNode(..)
  , StrSpec(..)
  , ValidationError
  , VmPools
  , escapeJsonPointerToken
  , flagArray
  , flagCombinators
  , flagConstEnum
  , flagNumeric
  , flagObject
  , flagRef
  , flagString
  , maskAny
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
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), zshr)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Partial.Unsafe (unsafePartial)

-- ============================================================================
-- High-Speed Flat Bytecode Validator
--
-- Runs directly on flat unboxed `ops :: Array Int` + `strPool :: Array String`
-- + cold `VmPools` (5-arg `validatePc` -> borrowed `&ops`/`&strPool` in Rust,
-- direct uncurried calls in Go/Rust/JS, zero cold-pool unpacking on hot ops):
-- 1. Every loop helper has top-level `= ST.run do` + `<= 8` args so Go, Rust,
--    and JS all lower them to native stack-variable `for`/`while` loops with
--    hoisted array slices and zero closures or IIFEs!
-- 2. Zero `SchemaNode` ADT unpacking during `validate`; object + combinator +
--    dependency schemas execute directly on flat Int32 bytecode.
-- 3. 4-byte-packed ASCII Int32 DFA matching (zero alloc, L2-resident).
-- 4. O(1) open-addressed string hash lookup using inline `(cpLen, c0)`.
-- ============================================================================

validate :: CompiledSchema -> JValue -> Boolean
validate (CompiledSchema cs) val =
  validatePc cs.ops cs.strPool cs.pools cs.rootPc val

isLeafOp :: Int -> Boolean
isLeafOp op = (op >= opStrLen && op <= opFalse) || op == opPrimConst

-- | Local binary search so same-module calls borrow `oKeys` with zero Rc clone in purust.
findKeyIndexLocal :: String -> Array String -> Int
findKeyIndexLocal target keys = go 0 (Array.length keys - 1)
  where
  go lo hi
    | lo > hi = -1
    | otherwise =
        let
          mid = zshr (lo + hi) 1
          k = unsafePartial (Array.unsafeIndex keys mid)
        in if k == target then mid
           else if k < target then go (mid + 1) hi
           else go lo (mid - 1)

-- | Cold pool accessors (pools is a record so purust emits __vborrow across ALL hot loops!).
evalStrPatPool :: VmPools -> Int -> String -> Int -> Array Int -> Boolean
evalStrPatPool pools rxIdx s cpLen pw =
  matchRegexPacked (unsafePartial (Array.unsafeIndex pools.rxPool rxIdx)) s cpLen pw

evalStrPatKeyPool :: VmPools -> Int -> String -> Boolean
evalStrPatKeyPool pools rxIdx key =
  matchRegexKey (unsafePartial (Array.unsafeIndex pools.rxPool rxIdx)) key

evalNumSimplePool :: VmPools -> Int -> Int -> Int -> JValue -> Boolean
evalNumSimplePool pools fl multI nBase val =
  validateNumPool fl multI nBase pools.numPool val

evalConstPool :: VmPools -> Int -> JValue -> Boolean
evalConstPool pools valIdx val =
  jsonEq val (unsafePartial (Array.unsafeIndex pools.valPool valIdx))

evalGeneralPool :: Array Int -> Array String -> VmPools -> Int -> JValue -> Boolean
evalGeneralPool ops strPool pools gIdx val =
  validateGeneralVm ops strPool pools (unsafePartial (Array.unsafeIndex pools.genPool gIdx)) val

validateGeneralAt :: Array Int -> VmPools -> Int -> JValue -> Boolean
validateGeneralAt ops pools gIdx val =
  validateGeneralVm ops pools.strPool pools (unsafePartial (Array.unsafeIndex pools.genPool gIdx)) val

validateLeaf
  :: Array Int
  -> Array String
  -> VmPools
  -> Int
  -> Int
  -> JValue
  -> Boolean
validateLeaf ops strPool pools pc op val = case op of
  2 -> -- opStrLen
    case val of
      JString _ cpLen _ _ ->
        let
          minL = unsafePartial (Array.unsafeIndex ops (pc + 1))
          maxL = unsafePartial (Array.unsafeIndex ops (pc + 2))
        in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
      _ -> false
  3 -> -- opStrPat
    case val of
      JString s cpLen _ pw ->
        let
          minL = unsafePartial (Array.unsafeIndex ops (pc + 1))
          maxL = unsafePartial (Array.unsafeIndex ops (pc + 2))
        in if (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL) then
             evalStrPatPool pools (unsafePartial (Array.unsafeIndex ops (pc + 3))) s cpLen pw
           else false
      _ -> false
  4 -> -- opStrEnum
    case val of
      JString s cpLen w0 _ ->
        containsPoolHashString ops strPool pc s cpLen w0
      _ -> false
  5 -> -- opIntSimple
    let
      fl = unsafePartial (Array.unsafeIndex ops (pc + 1))
      minI = unsafePartial (Array.unsafeIndex ops (pc + 2))
      maxI = unsafePartial (Array.unsafeIndex ops (pc + 3))
      multI = unsafePartial (Array.unsafeIndex ops (pc + 4))
    in case val of
         JInt n ->
           if (fl .&. 1) /= 0 && n < minI then false
           else if (fl .&. 2) /= 0 && n > maxI then false
           else if (fl .&. 4) /= 0 then Int.rem n multI == 0
           else true
         JNumber x ->
           if not (Number.isFinite x && Number.floor x == x) then false
           else if (fl .&. 1) /= 0 && x < Int.toNumber minI then false
           else if (fl .&. 2) /= 0 && x > Int.toNumber maxI then false
           else if (fl .&. 4) /= 0 then checkMultipleOfFloat x (Int.toNumber multI)
           else true
         _ -> false
  6 -> -- opNumSimple
    let
      fl = unsafePartial (Array.unsafeIndex ops (pc + 1))
      multI = unsafePartial (Array.unsafeIndex ops (pc + 2))
      nBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
    in evalNumSimplePool pools fl multI nBase val
  7 -> -- opTypeMask
    matchesTypeMask (unsafePartial (Array.unsafeIndex ops (pc + 1))) val
  8 -> -- opConst
    evalConstPool pools (unsafePartial (Array.unsafeIndex ops (pc + 1))) val
  9 -> -- opStrConst: [9, strIdx, cpLen, w0]
    case val of
      JString s cpLen w0 _ ->
        if cpLen /= unsafePartial (Array.unsafeIndex ops (pc + 2)) then false
        else
          let eW0 = unsafePartial (Array.unsafeIndex ops (pc + 3))
          in if w0 /= eW0 then false
             else if cpLen <= 4 && eW0 > 0 then true
             else s == unsafePartial (Array.unsafeIndex strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))
      _ -> false
  10 -> true -- opTrue
  27 -> -- opPrimConst: [27, tag, val]
    let
      tag = unsafePartial (Array.unsafeIndex ops (pc + 1))
      ev = unsafePartial (Array.unsafeIndex ops (pc + 2))
    in case tag of
         0 -> case val of
                JNull -> true
                _ -> false
         1 -> case val of
                JBool b -> (if b then 1 else 0) == ev
                _ -> false
         _ -> case val of
                JInt n -> n == ev
                JNumber x -> x == Int.toNumber ev
                _ -> false
  _ -> false -- opFalse

-- | 6-arg O(1) string enum probe with zero-memcmp `w0` fast-path for 1..4-byte ASCII strings.
containsPoolHashString :: Array Int -> Array String -> Int -> String -> Int -> Int -> Boolean
containsPoolHashString ops strPool pc s cpLen w0 =
  let
    mask = unsafePartial (Array.unsafeIndex ops (pc + 1))
    strBase = unsafePartial (Array.unsafeIndex ops (pc + 2))
    occBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
    go sl =
      let sLen = unsafePartial (Array.unsafeIndex ops (occBase + sl * 3))
      in if sLen < 0 then false
         else if sLen == cpLen then
           let k = unsafePartial (Array.unsafeIndex ops (occBase + sl * 3 + 1))
           in if k > 0 && cpLen <= 4 then
                if k == w0 then true
                else go ((sl + 1) .&. mask)
              else if unsafePartial (Array.unsafeIndex strPool (strBase + sl)) == s then true
              else go ((sl + 1) .&. mask)
         else go ((sl + 1) .&. mask)
  in go (if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask)

-- | 6-arg O(1) tagged-oneOf discriminator lookup (zero Apply in Go, zero memcmp for 1..4-byte ASCII tags!).
lookupTaggedBranch :: Array Int -> Array String -> Int -> String -> Int -> Int -> Int
lookupTaggedBranch ops strPool pc tag cpLen w0 =
  let
    mask = unsafePartial (Array.unsafeIndex ops (pc + 2))
    tagBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
    branchBase = unsafePartial (Array.unsafeIndex ops (pc + 4))
    go sl =
      let bid = unsafePartial (Array.unsafeIndex ops (branchBase + sl * 2))
      in if bid < 0 then -1
         else
           let kw = unsafePartial (Array.unsafeIndex ops (branchBase + sl * 2 + 1))
           in if kw > 0 then
                if kw == w0 && cpLen <= 4 then bid
                else go ((sl + 1) .&. mask)
              else if unsafePartial (Array.unsafeIndex strPool (tagBase + sl)) == tag then bid
              else go ((sl + 1) .&. mask)
  in go (if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask)

validateNumPool :: Int -> Int -> Int -> Array Number -> JValue -> Boolean
validateNumPool fl multI nBase numPool val = case val of
  JInt n ->
    let x = Int.toNumber n
    in if (fl .&. 2) /= 0 && x < unsafePartial (Array.unsafeIndex numPool nBase) then false
       else if (fl .&. 4) /= 0 && x <= unsafePartial (Array.unsafeIndex numPool (nBase + 1)) then false
       else if (fl .&. 8) /= 0 && x > unsafePartial (Array.unsafeIndex numPool (nBase + 2)) then false
       else if (fl .&. 16) /= 0 && x >= unsafePartial (Array.unsafeIndex numPool (nBase + 3)) then false
       else if (fl .&. 32) == 0 then true
       else if multI > 0 then Int.rem n multI == 0
       else checkMultipleOfFloat x (unsafePartial (Array.unsafeIndex numPool (nBase + 4)))
  JNumber x ->
    if (fl .&. 1) /= 0 && not (Number.isFinite x && Number.floor x == x) then false
    else if (fl .&. 2) /= 0 && x < unsafePartial (Array.unsafeIndex numPool nBase) then false
    else if (fl .&. 4) /= 0 && x <= unsafePartial (Array.unsafeIndex numPool (nBase + 1)) then false
    else if (fl .&. 8) /= 0 && x > unsafePartial (Array.unsafeIndex numPool (nBase + 2)) then false
    else if (fl .&. 16) /= 0 && x >= unsafePartial (Array.unsafeIndex numPool (nBase + 3)) then false
    else if (fl .&. 32) == 0 then true
    else checkMultipleOfFloat x (unsafePartial (Array.unsafeIndex numPool (nBase + 4)))
  _ -> false

validateObjSimpleRemReq :: Array Int -> Int -> Int -> Int -> Boolean
validateObjSimpleRemReq ops pBase m j
  | j >= m = true
  | unsafePartial (Array.unsafeIndex ops (pBase + j * 5 + 1)) == 1 = false
  | otherwise = validateObjSimpleRemReq ops pBase m (j + 1)

validateObjReqOnlyLoop :: Array String -> Array String -> Int -> Int -> Int -> Boolean
validateObjReqOnlyLoop strPool oKeys kBase m i
  | i >= m = true
  | findKeyIndexLocal (unsafePartial (Array.unsafeIndex strPool (kBase + i))) oKeys < 0 = false
  | otherwise = validateObjReqOnlyLoop strPool oKeys kBase m (i + 1)

validateArrLeafLoop
  :: Array Int
  -> Array String
  -> VmPools
  -> Int
  -> Int
  -> Array JValue
  -> Int
  -> Int
  -> Boolean
validateArrLeafLoop ops strPool pools itemPc itemOp xs n i
  | i >= n = true
  | validateLeaf ops strPool pools itemPc itemOp (unsafePartial (Array.unsafeIndex xs i)) =
      validateArrLeafLoop ops strPool pools itemPc itemOp xs n (i + 1)
  | otherwise = false

-- | Unboxed Int32 slice equality (bijective packed key signature comparison: zero String clone/memcmp!).
eqIntSlice :: Array Int -> Array Int -> Int -> Int -> Int -> Boolean
eqIntSlice a b bOff len i
  | i >= len = true
  | unsafePartial (Array.unsafeIndex a i) == unsafePartial (Array.unsafeIndex b (bOff + i)) =
      eqIntSlice a b bOff len (i + 1)
  | otherwise = false

-- | Guarded `if ... then ... else ST.run do` loop helpers (<= 8 args):
-- | The top-level guard ensures `purust` emits `__vborrow` for EVERY array/record param
-- | AND all 3 backends unbox `STRef`/`ST.while` into native stack-variable `for`/`while` loops!

-- | Value-only stride-1 validator (used after bijective packed-key verification: ZERO oKeys/strPool reads!
-- | Inlines top 4 leaf ops [opStrLen, opStrEnum 1-probe w0, opIntSimple, opTypeMask] directly on hoisted `ops`!).
validateValsStride1Bc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array JValue
  -> Int
  -> Int
  -> Boolean
validateValsStride1Bc ops strPool pools oVals cBase m =
  if m <= 0 then true
  else ST.run do
    iRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < m)
      )
      ( do
          i <- STRef.read iRef
          let cPc = unsafePartial (Array.unsafeIndex ops (cBase + i))
          if cPc < 0 then
            void (STRef.write (i + 1) iRef)
          else do
            let cOp = unsafePartial (Array.unsafeIndex ops cPc)
            let v = unsafePartial (Array.unsafeIndex oVals i)
            let passed =
                  if cOp == 2 then
                    case v of
                      JString _ cpLen _ _ ->
                        let
                          minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                          maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                        in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
                      _ -> false
                  else if cOp == 5 then
                    case v of
                      JInt n ->
                        let
                          fl = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                          minI = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                          maxI = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                          multI = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                        in if (fl .&. 1) /= 0 && n < minI then false
                           else if (fl .&. 2) /= 0 && n > maxI then false
                           else if (fl .&. 4) /= 0 then Int.rem n multI == 0
                           else true
                      _ -> validateLeaf ops strPool pools cPc cOp v
                  else if cOp == 7 then
                    let mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                    in if mask == maskBool then
                         case v of
                           JBool _ -> true
                           _ -> false
                       else matchesTypeMask mask v
                  else if cOp == 4 then
                    case v of
                      JString s cpLen w0 _ ->
                        let
                          mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                          occBase = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                          sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask
                          sLen = unsafePartial (Array.unsafeIndex ops (occBase + sl * 3))
                        in if sLen < 0 then false
                           else if sLen == cpLen && cpLen <= 4 && w0 > 0 && unsafePartial (Array.unsafeIndex ops (occBase + sl * 3 + 1)) == w0 then true
                           else containsPoolHashString ops strPool cPc s cpLen w0
                      _ -> false
                  else if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                  else validatePc ops strPool pools cPc v
            if passed then void (STRef.write (i + 1) iRef)
            else void (STRef.write false okRef)
      )
    STRef.read okRef

-- | Value-only stride-2 validator (for opObjClosed all-keys fast path: ZERO oKeys/strPool reads!).
validateValsStride2Bc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array JValue
  -> Int
  -> Int
  -> Boolean
validateValsStride2Bc ops strPool pools oVals pBase m =
  if m <= 0 then true
  else ST.run do
    iRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < m)
      )
      ( do
          i <- STRef.read iRef
          let cPc = unsafePartial (Array.unsafeIndex ops (pBase + i * 5))
          if cPc < 0 then
            void (STRef.write (i + 1) iRef)
          else do
            let cOp = unsafePartial (Array.unsafeIndex ops cPc)
            let v = unsafePartial (Array.unsafeIndex oVals i)
            let passed =
                  if cOp == 2 then
                    case v of
                      JString _ cpLen _ _ ->
                        let
                          minL = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                          maxL = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                        in (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL)
                      _ -> false
                  else if cOp == 5 then
                    case v of
                      JInt n ->
                        let
                          fl = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                          minI = unsafePartial (Array.unsafeIndex ops (cPc + 2))
                          maxI = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                          multI = unsafePartial (Array.unsafeIndex ops (cPc + 4))
                        in if (fl .&. 1) /= 0 && n < minI then false
                           else if (fl .&. 2) /= 0 && n > maxI then false
                           else if (fl .&. 4) /= 0 then Int.rem n multI == 0
                           else true
                      _ -> validateLeaf ops strPool pools cPc cOp v
                  else if cOp == 7 then
                    let mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                    in if mask == maskBool then
                         case v of
                           JBool _ -> true
                           _ -> false
                       else matchesTypeMask mask v
                  else if cOp == 4 then
                    case v of
                      JString s cpLen w0 _ ->
                        let
                          mask = unsafePartial (Array.unsafeIndex ops (cPc + 1))
                          occBase = unsafePartial (Array.unsafeIndex ops (cPc + 3))
                          sl = if cpLen == 0 then 0 else ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask
                          sLen = unsafePartial (Array.unsafeIndex ops (occBase + sl * 3))
                        in if sLen < 0 then false
                           else if sLen == cpLen && cpLen <= 4 && w0 > 0 && unsafePartial (Array.unsafeIndex ops (occBase + sl * 3 + 1)) == w0 then true
                           else containsPoolHashString ops strPool cPc s cpLen w0
                      _ -> false
                  else if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                  else validatePc ops strPool pools cPc v
            if passed then void (STRef.write (i + 1) iRef)
            else void (STRef.write false okRef)
      )
    STRef.read okRef

validateObjExactFallback :: Array Int -> Array String -> VmPools -> JValue -> Int -> Int -> Boolean
validateObjExactFallback ops strPool pools val pc m = case val of
  JObject oKeys oVals _ ->
    validateObjExactBc ops strPool pools oKeys oVals (unsafePartial (Array.unsafeIndex ops (pc + 2))) (pc + 4) m
  _ -> false

validateObjClosedFallback :: Array Int -> Array String -> VmPools -> JValue -> Int -> Int -> Boolean
validateObjClosedFallback ops strPool pools val pc n = case val of
  JObject oKeys oVals _ ->
    validateObjClosedBc ops strPool pools oKeys oVals pc n
  _ -> false

validateObjExactBc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array JValue
  -> Int
  -> Int
  -> Int
  -> Boolean
validateObjExactBc ops strPool pools oKeys oVals kBase cBase m =
  if m <= 0 then true
  else ST.run do
    iRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < m)
      )
      ( do
          i <- STRef.read iRef
          if unsafePartial (Array.unsafeIndex oKeys i) == unsafePartial (Array.unsafeIndex strPool (kBase + i)) then do
            let cPc = unsafePartial (Array.unsafeIndex ops (cBase + i))
            if cPc < 0 then
              void (STRef.write (i + 1) iRef)
            else do
              let cOp = unsafePartial (Array.unsafeIndex ops cPc)
              let v = unsafePartial (Array.unsafeIndex oVals i)
              let passed =
                    if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                    else validatePc ops strPool pools cPc v
              if passed then void (STRef.write (i + 1) iRef)
              else void (STRef.write false okRef)
          else
            void (STRef.write false okRef)
      )
    STRef.read okRef

validateObjSimpleSparseBc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array JValue
  -> Int
  -> Int
  -> Int
  -> Boolean
validateObjSimpleSparseBc ops strPool pools oKeys oVals kBase pBase m =
  if m <= 0 then true
  else ST.run do
    jRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          j <- STRef.read jRef
          pure (ok && j < m)
      )
      ( do
          j <- STRef.read jRef
          let sk = unsafePartial (Array.unsafeIndex strPool (kBase + j))
          let idx = findKeyIndexLocal sk oKeys
          if idx < 0 then
            if unsafePartial (Array.unsafeIndex ops (pBase + j * 5 + 1)) == 1 then
              void (STRef.write false okRef)
            else
              void (STRef.write (j + 1) jRef)
          else do
            let cPc = unsafePartial (Array.unsafeIndex ops (pBase + j * 5))
            if cPc < 0 then
              void (STRef.write (j + 1) jRef)
            else do
              let cOp = unsafePartial (Array.unsafeIndex ops cPc)
              let v = unsafePartial (Array.unsafeIndex oVals idx)
              let passed =
                    if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                    else validatePc ops strPool pools cPc v
              if passed then void (STRef.write (j + 1) jRef)
              else void (STRef.write false okRef)
      )
    STRef.read okRef

validateObjSimpleMergeBc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array JValue
  -> Int
  -> Int
  -> Boolean
validateObjSimpleMergeBc ops strPool pools oKeys oVals pc n =
  if n < 0 then false
  else ST.run do
    let m = unsafePartial (Array.unsafeIndex ops (pc + 1))
    let addMode = unsafePartial (Array.unsafeIndex ops (pc + 3))
    let kBase = unsafePartial (Array.unsafeIndex ops (pc + 6))
    let pBase = pc + 8
    iRef <- STRef.new 0
    jRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          j <- STRef.read jRef
          pure (ok && i < n && j < m)
      )
      ( do
          i <- STRef.read iRef
          j <- STRef.read jRef
          let okStr = unsafePartial (Array.unsafeIndex oKeys i)
          let skStr = unsafePartial (Array.unsafeIndex strPool (kBase + j))
          if okStr == skStr then do
            let cPc = unsafePartial (Array.unsafeIndex ops (pBase + j * 5))
            if cPc >= 0 then do
              let cOp = unsafePartial (Array.unsafeIndex ops cPc)
              let v = unsafePartial (Array.unsafeIndex oVals i)
              let passed =
                    if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                    else validatePc ops strPool pools cPc v
              if passed then do
                void (STRef.write (i + 1) iRef)
                void (STRef.write (j + 1) jRef)
              else void (STRef.write false okRef)
            else if cPc == -2 then do
              void (STRef.write (i + 1) iRef)
              void (STRef.write (j + 1) jRef)
            else if addMode == -1 then
              void (STRef.write false okRef)
            else if addMode == -2 then do
              void (STRef.write (i + 1) iRef)
              void (STRef.write (j + 1) jRef)
            else if validatePc ops strPool pools addMode (unsafePartial (Array.unsafeIndex oVals i)) then do
              void (STRef.write (i + 1) iRef)
              void (STRef.write (j + 1) jRef)
            else void (STRef.write false okRef)
          else if okStr < skStr then do
            if addMode == -1 then
              void (STRef.write false okRef)
            else if addMode == -2 then
              void (STRef.write (i + 1) iRef)
            else if validatePc ops strPool pools addMode (unsafePartial (Array.unsafeIndex oVals i)) then
              void (STRef.write (i + 1) iRef)
            else void (STRef.write false okRef)
          else do
            if unsafePartial (Array.unsafeIndex ops (pBase + j * 5 + 1)) == 1 then
              void (STRef.write false okRef)
            else
              void (STRef.write (j + 1) jRef)
      )
    ok <- STRef.read okRef
    if not ok then pure false
    else do
      i <- STRef.read iRef
      j <- STRef.read jRef
      if i >= n then pure (validateObjSimpleRemReq ops pBase m j)
      else if addMode == -2 then pure true
      else if addMode == -1 then pure false
      else pure (validateAllItemsVm ops strPool pools addMode oVals n i)

validateAllOfBc :: Array Int -> Array String -> VmPools -> JValue -> Int -> Int -> Boolean
validateAllOfBc ops strPool pools val base k =
  if k <= 0 then true
  else ST.run do
    iRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < k)
      )
      ( do
          i <- STRef.read iRef
          let cPc = unsafePartial (Array.unsafeIndex ops (base + i))
          let cOp = unsafePartial (Array.unsafeIndex ops cPc)
          let passed =
                if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp val
                else validatePc ops strPool pools cPc val
          if passed then void (STRef.write (i + 1) iRef)
          else void (STRef.write false okRef)
      )
    STRef.read okRef

validateAnyOfBc :: Array Int -> Array String -> VmPools -> JValue -> Int -> Int -> Boolean
validateAnyOfBc ops strPool pools val base k =
  if k <= 0 then false
  else ST.run do
    iRef <- STRef.new 0
    hitRef <- STRef.new false
    ST.while
      ( do
          h <- STRef.read hitRef
          i <- STRef.read iRef
          pure (not h && i < k)
      )
      ( do
          i <- STRef.read iRef
          if validatePc ops strPool pools (unsafePartial (Array.unsafeIndex ops (base + i))) val then
            void (STRef.write true hitRef)
          else
            void (STRef.write (i + 1) iRef)
      )
    STRef.read hitRef

validateOneOfBc :: Array Int -> Array String -> VmPools -> JValue -> Int -> Int -> Boolean
validateOneOfBc ops strPool pools val base k =
  if k <= 0 then false
  else ST.run do
    iRef <- STRef.new 0
    hitsRef <- STRef.new 0
    ST.while
      ( do
          h <- STRef.read hitsRef
          i <- STRef.read iRef
          pure (h <= 1 && i < k)
      )
      ( do
          i <- STRef.read iRef
          if validatePc ops strPool pools (unsafePartial (Array.unsafeIndex ops (base + i))) val then do
            h <- STRef.read hitsRef
            void (STRef.write (h + 1) hitsRef)
            void (STRef.write (i + 1) iRef)
          else
            void (STRef.write (i + 1) iRef)
      )
    h <- STRef.read hitsRef
    pure (h == 1)

-- | Fast closed-object fallback validator (opObjClosed, addMode == -1): ZERO `<` compares!
validateObjClosedBc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array JValue
  -> Int
  -> Int
  -> Boolean
validateObjClosedBc ops strPool pools oKeys oVals pc n =
  if n < 0 then false
  else ST.run do
    let m = unsafePartial (Array.unsafeIndex ops (pc + 1))
    let kBase = unsafePartial (Array.unsafeIndex ops (pc + 5))
    let pBase = pc + 9
    iRef <- STRef.new 0
    jRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          j <- STRef.read jRef
          pure (ok && i < n && j < m)
      )
      ( do
          i <- STRef.read iRef
          j <- STRef.read jRef
          if unsafePartial (Array.unsafeIndex oKeys i) == unsafePartial (Array.unsafeIndex strPool (kBase + j)) then do
            let cPc = unsafePartial (Array.unsafeIndex ops (pBase + j * 5))
            if cPc >= 0 then do
              let cOp = unsafePartial (Array.unsafeIndex ops cPc)
              let v = unsafePartial (Array.unsafeIndex oVals i)
              let passed =
                    if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                    else validatePc ops strPool pools cPc v
              if passed then do
                void (STRef.write (i + 1) iRef)
                void (STRef.write (j + 1) jRef)
              else void (STRef.write false okRef)
            else if cPc == -2 then do
              void (STRef.write (i + 1) iRef)
              void (STRef.write (j + 1) jRef)
            else
              void (STRef.write false okRef)
          else if unsafePartial (Array.unsafeIndex ops (pBase + j * 5 + 1)) == 1 then
            void (STRef.write false okRef)
          else if (n - i) >= (m - j) then
            void (STRef.write false okRef)
          else
            void (STRef.write (j + 1) jRef)
      )
    ok <- STRef.read okRef
    if not ok then pure false
    else do
      i <- STRef.read iRef
      j <- STRef.read jRef
      if i < n then pure false
      else pure (validateObjSimpleRemReq ops pBase m j)

validateObjMapBc
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array JValue
  -> Int
  -> Int
  -> Boolean
validateObjMapBc ops strPool pools oKeys oVals pc n =
  if n <= 0 then true
  else ST.run do
    let pnPc = unsafePartial (Array.unsafeIndex ops (pc + 4))
    let addMode = unsafePartial (Array.unsafeIndex ops (pc + 5))
    let nPats = unsafePartial (Array.unsafeIndex ops (pc + 6))
    let patBase = pc + 7
    let pnIsFastPat =
          pnPc >= 0
            && unsafePartial (Array.unsafeIndex ops pnPc) == opStrPat
            && unsafePartial (Array.unsafeIndex ops (pnPc + 1)) < 0
            && unsafePartial (Array.unsafeIndex ops (pnPc + 2)) < 0
    let pnFastRxIdx = if pnIsFastPat then unsafePartial (Array.unsafeIndex ops (pnPc + 3)) else 0
    iRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < n)
      )
      ( do
          i <- STRef.read iRef
          let okStr = unsafePartial (Array.unsafeIndex oKeys i)
          let pnOk =
                if pnPc < 0 then true
                else if pnIsFastPat then evalStrPatKeyPool pools pnFastRxIdx okStr
                else
                  let
                    okLen = countCodePoints okStr
                    w0 = computeStrW0 okStr okLen
                  in validatePc ops strPool pools pnPc (JString okStr okLen w0 [])
          if not pnOk then
            void (STRef.write false okRef)
          else if nPats == 0 then do
            if addMode == -2 then
              void (STRef.write (i + 1) iRef)
            else if addMode == -1 then
              void (STRef.write false okRef)
            else do
              let v = unsafePartial (Array.unsafeIndex oVals i)
              let aOp = unsafePartial (Array.unsafeIndex ops addMode)
              let passed =
                    if isLeafOp aOp then validateLeaf ops strPool pools addMode aOp v
                    else validatePc ops strPool pools addMode v
              if passed then void (STRef.write (i + 1) iRef)
              else void (STRef.write false okRef)
          else if nPats == 1 then do
            let rxIdx0 = unsafePartial (Array.unsafeIndex ops patBase)
            let valPc0 = unsafePartial (Array.unsafeIndex ops (patBase + 2))
            let v = unsafePartial (Array.unsafeIndex oVals i)
            if evalStrPatKeyPool pools rxIdx0 okStr then do
              let vOp = unsafePartial (Array.unsafeIndex ops valPc0)
              let passed =
                    if isLeafOp vOp then validateLeaf ops strPool pools valPc0 vOp v
                    else validatePc ops strPool pools valPc0 v
              if passed then void (STRef.write (i + 1) iRef)
              else void (STRef.write false okRef)
            else if addMode == -2 then
              void (STRef.write (i + 1) iRef)
            else if addMode == -1 then
              void (STRef.write false okRef)
            else do
              let aOp = unsafePartial (Array.unsafeIndex ops addMode)
              let passed =
                    if isLeafOp aOp then validateLeaf ops strPool pools addMode aOp v
                    else validatePc ops strPool pools addMode v
              if passed then void (STRef.write (i + 1) iRef)
              else void (STRef.write false okRef)
          else do
            let v = unsafePartial (Array.unsafeIndex oVals i)
            let patRes = checkMapPatLoop ops strPool pools patBase nPats okStr v 0 0
            if patRes < 0 then
              void (STRef.write false okRef)
            else if patRes == 1 || addMode == -2 then
              void (STRef.write (i + 1) iRef)
            else if addMode == -1 then
              void (STRef.write false okRef)
            else if validatePc ops strPool pools addMode v then
              void (STRef.write (i + 1) iRef)
            else
              void (STRef.write false okRef)
      )
    STRef.read okRef

checkMapPatLoop
  :: Array Int -> Array String -> VmPools -> Int -> Int -> String -> JValue -> Int -> Int -> Int
checkMapPatLoop ops strPool pools patBase nPats key val p matched
  | p >= nPats = matched
  | otherwise =
      let rxIdx = unsafePartial (Array.unsafeIndex ops (patBase + p * 3))
      in if evalStrPatKeyPool pools rxIdx key then
           let valPc = unsafePartial (Array.unsafeIndex ops (patBase + p * 3 + 2))
           in if validatePc ops strPool pools valPc val then
                checkMapPatLoop ops strPool pools patBase nPats key val (p + 1) 1
              else -1
         else
           checkMapPatLoop ops strPool pools patBase nPats key val (p + 1) matched

validateArrTupleBc :: Array Int -> Array String -> VmPools -> Array JValue -> Int -> Int -> Boolean
validateArrTupleBc ops strPool pools xs pc n =
  if n <= 0 then true
  else ST.run do
    let tLen = unsafePartial (Array.unsafeIndex ops (pc + 7))
    let tBase = pc + 8
    let prefixLen = min tLen n
    iRef <- STRef.new 0
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < prefixLen)
      )
      ( do
          i <- STRef.read iRef
          let cPc = unsafePartial (Array.unsafeIndex ops (tBase + i))
          let cOp = unsafePartial (Array.unsafeIndex ops cPc)
          let v = unsafePartial (Array.unsafeIndex xs i)
          let passed =
                if isLeafOp cOp then validateLeaf ops strPool pools cPc cOp v
                else validatePc ops strPool pools cPc v
          if passed then void (STRef.write (i + 1) iRef)
          else void (STRef.write false okRef)
      )
    ok <- STRef.read okRef
    if not ok then pure false
    else if tLen >= n then pure true
    else do
      let addMode = unsafePartial (Array.unsafeIndex ops (pc + 5))
      if addMode == -2 then pure true
      else if addMode == -1 then pure false
      else pure (validateAllItemsVm ops strPool pools addMode xs n tLen)

-- | 5-arg flat bytecode dispatcher with dense jump table + bijective packed key checks!
validatePc :: Array Int -> Array String -> VmPools -> Int -> JValue -> Boolean
validatePc ops strPool pools pc val =
  let op = unsafePartial (Array.unsafeIndex ops pc)
  in if isLeafOp op then
       validateLeaf ops strPool pools pc op val
     else case op of
       0 -> -- opObjExact: [0, m, kBase, kwLen, cPc_0..cPc_{m-1}, kw_0..kw_{kwLen-1}]
         case val of
           JObject _ oVals oKw ->
             let m = unsafePartial (Array.unsafeIndex ops (pc + 1))
             in if Array.length oVals /= m then false
                else
                  let
                    kwLen = unsafePartial (Array.unsafeIndex ops (pc + 3))
                    oKwLen = Array.length oKw
                  in if kwLen > 0 && oKwLen > 0 then
                       if oKwLen == kwLen && eqIntSlice oKw ops (pc + 4 + m) kwLen 0 then
                         validateValsStride1Bc ops strPool pools oVals (pc + 4) m
                       else false
                     else
                       validateObjExactFallback ops strPool pools val pc m
           _ -> false
       1 -> -- opObjSimple (addMode /= -1)
         case val of
           JObject oKeys oVals _ ->
             let
               m = unsafePartial (Array.unsafeIndex ops (pc + 1))
               reqCount = unsafePartial (Array.unsafeIndex ops (pc + 2))
               addMode = unsafePartial (Array.unsafeIndex ops (pc + 3))
               minP = unsafePartial (Array.unsafeIndex ops (pc + 4))
               maxP = unsafePartial (Array.unsafeIndex ops (pc + 5))
               n = Array.length oKeys
             in if n < reqCount || (minP >= 0 && n < minP) || (maxP >= 0 && n > maxP) then false
                else if addMode == -2 && m > 0 && (m <= 2 || m * 3 < n) then
                  validateObjSimpleSparseBc ops strPool pools oKeys oVals (unsafePartial (Array.unsafeIndex ops (pc + 6))) (pc + 8) m
                else if m == 0 then
                  if addMode == -2 then true
                  else validateAllItemsVm ops strPool pools addMode oVals n 0
                else
                  validateObjSimpleMergeBc ops strPool pools oKeys oVals pc n
           _ -> unsafePartial (Array.unsafeIndex ops (pc + 7)) == 0
       12 -> -- opArrSimple
         case val of
           JArray xs ->
             let
               itemPc = unsafePartial (Array.unsafeIndex ops (pc + 1))
               minI = unsafePartial (Array.unsafeIndex ops (pc + 2))
               maxI = unsafePartial (Array.unsafeIndex ops (pc + 3))
               uniq = unsafePartial (Array.unsafeIndex ops (pc + 4))
               containsPc = unsafePartial (Array.unsafeIndex ops (pc + 5))
               n = Array.length xs
             in if (minI >= 0 && n < minI) || (maxI >= 0 && n > maxI) then false
                else if uniq == 1 && n > 1 && not (checkUniqueItems xs n) then false
                else
                  let
                    itemsOk =
                      if itemPc < 0 then true
                      else
                        let itemOp = unsafePartial (Array.unsafeIndex ops itemPc)
                        in if isLeafOp itemOp then
                             validateArrLeafLoop ops strPool pools itemPc itemOp xs n 0
                           else
                             validateAllItemsVm ops strPool pools itemPc xs n 0
                  in if not itemsOk then false
                     else if containsPc < 0 then true
                     else checkContainsVm ops strPool pools containsPc xs n
           _ -> unsafePartial (Array.unsafeIndex ops (pc + 6)) == 0
       13 -> -- opOneOfTagged
         case val of
           JObject oKeys oVals oKw ->
             let
               discKey = unsafePartial (Array.unsafeIndex strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))
               idx = findKeyIndexLocal discKey oKeys
             in if idx < 0 then false
                else case unsafePartial (Array.unsafeIndex oVals idx) of
                  JString tag cpLen w0 _ ->
                    let bidPc = lookupTaggedBranch ops strPool pc tag cpLen w0
                    in if bidPc < 0 then false
                       else if unsafePartial (Array.unsafeIndex ops bidPc) == opObjExact then
                         let m = unsafePartial (Array.unsafeIndex ops (bidPc + 1))
                         in if Array.length oVals /= m then false
                            else
                              let
                                kwLen = unsafePartial (Array.unsafeIndex ops (bidPc + 3))
                                oKwLen = Array.length oKw
                              in if kwLen > 0 && oKwLen > 0 then
                                   if oKwLen == kwLen && eqIntSlice oKw ops (bidPc + 4 + m) kwLen 0 then
                                     validateValsStride1Bc ops strPool pools oVals (bidPc + 4) m
                                   else false
                                 else
                                   validateObjExactBc ops strPool pools oKeys oVals (unsafePartial (Array.unsafeIndex ops (bidPc + 2))) (bidPc + 4) m
                       else validatePc ops strPool pools bidPc val
                  _ -> false
           _ -> false
       15 -> -- opAllOf
         validateAllOfBc ops strPool pools val (pc + 2) (unsafePartial (Array.unsafeIndex ops (pc + 1)))
       16 -> -- opAnyOf
         validateAnyOfBc ops strPool pools val (pc + 2) (unsafePartial (Array.unsafeIndex ops (pc + 1)))
       17 -> -- opOneOf
         validateOneOfBc ops strPool pools val (pc + 2) (unsafePartial (Array.unsafeIndex ops (pc + 1)))
       18 -> -- opNot
         not (validatePc ops strPool pools (unsafePartial (Array.unsafeIndex ops (pc + 1))) val)
       19 -> -- opIfThenElse
         let
           ifPc = unsafePartial (Array.unsafeIndex ops (pc + 1))
           thenPc = unsafePartial (Array.unsafeIndex ops (pc + 2))
           elsePc = unsafePartial (Array.unsafeIndex ops (pc + 3))
         in if validatePc ops strPool pools ifPc val then
              if thenPc >= 0 then validatePc ops strPool pools thenPc val else true
            else
              if elsePc >= 0 then validatePc ops strPool pools elsePc val else true
       20 -> -- opObjReqOnly
         case val of
           JObject oKeys _ _ ->
             let
               m = unsafePartial (Array.unsafeIndex ops (pc + 2))
               kBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
             in if Array.length oKeys < m then false
                else validateObjReqOnlyLoop strPool oKeys kBase m 0
           _ -> unsafePartial (Array.unsafeIndex ops (pc + 1)) == 0
       21 -> -- opDepRequired
         case val of
           JObject oKeys _ _ ->
             let k = unsafePartial (Array.unsafeIndex strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))
             in if findKeyIndexLocal k oKeys < 0 then true
                else
                  let
                    nr = unsafePartial (Array.unsafeIndex ops (pc + 2))
                    rBase = unsafePartial (Array.unsafeIndex ops (pc + 3))
                  in validateObjReqOnlyLoop strPool oKeys rBase nr 0
           _ -> true
       22 -> -- opDepSchema
         case val of
           JObject oKeys _ _ ->
             let k = unsafePartial (Array.unsafeIndex strPool (unsafePartial (Array.unsafeIndex ops (pc + 1))))
             in if findKeyIndexLocal k oKeys < 0 then true
                else validatePc ops strPool pools (unsafePartial (Array.unsafeIndex ops (pc + 2))) val
           _ -> true
       23 -> -- opArrTuple
         case val of
           JArray xs ->
             let
               minI = unsafePartial (Array.unsafeIndex ops (pc + 2))
               maxI = unsafePartial (Array.unsafeIndex ops (pc + 3))
               uniq = unsafePartial (Array.unsafeIndex ops (pc + 4))
               containsPc = unsafePartial (Array.unsafeIndex ops (pc + 6))
               n = Array.length xs
             in if (minI >= 0 && n < minI) || (maxI >= 0 && n > maxI) then false
                else if uniq == 1 && n > 1 && not (checkUniqueItems xs n) then false
                else if not (validateArrTupleBc ops strPool pools xs pc n) then false
                else if containsPc < 0 then true
                else checkContainsVm ops strPool pools containsPc xs n
           _ -> unsafePartial (Array.unsafeIndex ops (pc + 1)) == 0
       24 -> -- opObjMap
         case val of
           JObject oKeys oVals _ ->
             let
               minP = unsafePartial (Array.unsafeIndex ops (pc + 2))
               maxP = unsafePartial (Array.unsafeIndex ops (pc + 3))
               n = Array.length oKeys
             in if (minP >= 0 && n < minP) || (maxP >= 0 && n > maxP) then false
                else validateObjMapBc ops strPool pools oKeys oVals pc n
           _ -> unsafePartial (Array.unsafeIndex ops (pc + 1)) == 0
       25 -> -- opObjClosed: [25, m, reqCount, minP, maxP, kBase, requireObj, allKwLen, reqKwLen, pairs(2*m), allKw, reqKw, reqCpcs]
         case val of
           JObject _ oVals oKw ->
             let
               m = unsafePartial (Array.unsafeIndex ops (pc + 1))
               reqCount = unsafePartial (Array.unsafeIndex ops (pc + 2))
               minP = unsafePartial (Array.unsafeIndex ops (pc + 3))
               maxP = unsafePartial (Array.unsafeIndex ops (pc + 4))
               n = Array.length oVals
             in if n < reqCount || n > m || (minP >= 0 && n < minP) || (maxP >= 0 && n > maxP) then false
                else if m == 0 then true
                else
                  let
                    allKwLen = unsafePartial (Array.unsafeIndex ops (pc + 7))
                    reqKwLen = unsafePartial (Array.unsafeIndex ops (pc + 8))
                    oKwLen = Array.length oKw
                    allKwOff = pc + 9 + m * 5
                  in if n == m && allKwLen > 0 && oKwLen > 0 then
                       if oKwLen == allKwLen && eqIntSlice oKw ops allKwOff allKwLen 0 then
                         validateValsStride2Bc ops strPool pools oVals (pc + 9) m
                       else false
                     else if n == reqCount && reqKwLen > 0 && oKwLen > 0 then
                       let reqKwOff = allKwOff + allKwLen
                       in if oKwLen == reqKwLen && eqIntSlice oKw ops reqKwOff reqKwLen 0 then
                            validateValsStride1Bc ops strPool pools oVals (reqKwOff + reqKwLen) reqCount
                          else false
                     else
                       validateObjClosedFallback ops strPool pools val pc n
           _ -> unsafePartial (Array.unsafeIndex ops (pc + 6)) == 0
       26 -> -- opOneOfShape: [26, mask, (kwLen, kwOff, m, cBase) * (mask + 1)]
         case val of
           JObject _ oVals oKw ->
             let oKwLen = Array.length oKw
             in if oKwLen < 2 then false
                else
                  let
                    mask = unsafePartial (Array.unsafeIndex ops (pc + 1))
                    slotBase = pc + 2
                    w0 = unsafePartial (Array.unsafeIndex oKw 0)
                    w1 = unsafePartial (Array.unsafeIndex oKw 1)
                    go sl =
                      let
                        sOff = slotBase + sl * 4
                        slKwLen = unsafePartial (Array.unsafeIndex ops sOff)
                      in if slKwLen < 0 then false
                         else if slKwLen == oKwLen
                              && eqIntSlice oKw ops (unsafePartial (Array.unsafeIndex ops (sOff + 1))) oKwLen 0 then
                           validateValsStride1Bc ops strPool pools oVals
                             (unsafePartial (Array.unsafeIndex ops (sOff + 3)))
                             (unsafePartial (Array.unsafeIndex ops (sOff + 2)))
                         else go ((sl + 1) .&. mask)
                  in go (((w0 * 31) + w1) .&. mask)
           _ -> false
       _ -> -- opGeneral (14)
         evalGeneralPool ops strPool pools (unsafePartial (Array.unsafeIndex ops (pc + 1))) val

-- ============================================================================
-- General Draft-07 VM Evaluator (cold fallback, compact 5-arg calls)
-- ============================================================================

validateGeneralVm :: Array Int -> Array String -> VmPools -> GeneralSchema -> JValue -> Boolean
validateGeneralVm ops strPool pools (GeneralSchema flags refPc typeMask ceSpec numSpec strSpec arrSpec objSpec combSpec) val =
  if typeMask /= maskAny && not (matchesTypeMask typeMask val) then false
  else if (flags .&. flagRef) /= 0 && not (validatePc ops strPool pools refPc val) then false
  else if (flags .&. flagConstEnum) /= 0 && not (validateConstEnumSpec ceSpec val) then false
  else if not (validateTypeSpecificVm ops strPool pools flags numSpec strSpec arrSpec objSpec val) then false
  else if (flags .&. flagCombinators) /= 0 then validateCombinatorsVm ops strPool pools combSpec val
  else true

validateTypeSpecificVm
  :: Array Int
  -> Array String
  -> VmPools
  -> Int
  -> NumSpec
  -> StrSpec
  -> ArrSpec
  -> ObjSpec
  -> JValue
  -> Boolean
validateTypeSpecificVm ops strPool pools flags numSpec strSpec arrSpec objSpec val = case val of
  JObject oKeys oVals _ ->
    if (flags .&. flagObject) == 0 then true
    else case objSpec of
      ObjSpec minP maxP props addMode patProps propNamesPc deps ->
        validateGeneralObjectVm ops strPool pools minP maxP props addMode patProps propNamesPc deps val oKeys oVals
      NoObjSpec -> true
  JString s cpLen _ pw ->
    if (flags .&. flagString) == 0 then true
    else case strSpec of
      StrSpec minL maxL mPat _ ->
        if (minL < 0 || cpLen >= minL) && (maxL < 0 || cpLen <= maxL) then
          case mPat of
            NoRegex -> true
            HasRegex rx -> matchRegexPacked rx s cpLen pw
        else false
      NoStrSpec -> true
  JArray xs ->
    if (flags .&. flagArray) == 0 then true
    else case arrSpec of
      ArrSpec minI maxI uniq itemsPc hasTuple tupleItems addItemsMode containsPc ->
        validateGeneralArrayVm ops strPool pools minI maxI uniq itemsPc hasTuple tupleItems addItemsMode containsPc xs
      NoArrSpec -> true
  JInt _ ->
    if (flags .&. flagNumeric) == 0 then true
    else validateNumSpec false numSpec val
  JNumber _ ->
    if (flags .&. flagNumeric) == 0 then true
    else validateNumSpec false numSpec val
  _ -> true

validateAllItemsVm :: Array Int -> Array String -> VmPools -> Int -> Array JValue -> Int -> Int -> Boolean
validateAllItemsVm ops strPool pools itemPc xs n startIdx =
  if startIdx >= n then true
  else ST.run do
    iRef <- STRef.new startIdx
    okRef <- STRef.new true
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < n)
      )
      ( do
          i <- STRef.read iRef
          if validatePc ops strPool pools itemPc (unsafePartial (Array.unsafeIndex xs i)) then
            void (STRef.write (i + 1) iRef)
          else
            void (STRef.write false okRef)
      )
    STRef.read okRef

validateGeneralArrayVm
  :: Array Int -> Array String -> VmPools -> Int -> Int -> Boolean -> Int -> Boolean -> Array Int -> Int -> Int -> Array JValue -> Boolean
validateGeneralArrayVm ops strPool pools minI maxI uniq itemsPc hasTuple tupleItems addItemsMode containsPc xs =
  let n = Array.length xs
  in if minI >= 0 && n < minI then false
     else if maxI >= 0 && n > maxI then false
     else if itemsPc >= 0 && not (validateAllItemsVm ops strPool pools itemsPc xs n 0) then false
     else if hasTuple && not (validateTupleItemsVm ops strPool pools tupleItems addItemsMode xs n) then false
     else if uniq && not (checkUniqueItems xs n) then false
     else if containsPc >= 0 then checkContainsVm ops strPool pools containsPc xs n
     else true

validateTupleItemsVm :: Array Int -> Array String -> VmPools -> Array Int -> Int -> Array JValue -> Int -> Boolean
validateTupleItemsVm ops strPool pools tuplePcs addMode xs n =
  let
    tLen = Array.length tuplePcs
    prefixLen = min tLen n
    prefixOk = ST.run do
      iRef <- STRef.new 0
      okRef <- STRef.new true
      ST.while
        ( do
            ok <- STRef.read okRef
            i <- STRef.read iRef
            pure (ok && i < prefixLen)
        )
        ( do
            i <- STRef.read iRef
            if validatePc ops strPool pools (unsafePartial (Array.unsafeIndex tuplePcs i)) (unsafePartial (Array.unsafeIndex xs i)) then
              void (STRef.write (i + 1) iRef)
            else
              void (STRef.write false okRef)
        )
      STRef.read okRef
  in if not prefixOk then false
     else if tLen >= n then true
     else if addMode == -2 then true
     else if addMode == -1 then false
     else validateAllItemsVm ops strPool pools addMode xs n tLen

checkContainsVm :: Array Int -> Array String -> VmPools -> Int -> Array JValue -> Int -> Boolean
checkContainsVm ops strPool pools cPc xs n =
  if n <= 0 then false
  else ST.run do
    iRef <- STRef.new 0
    hitRef <- STRef.new false
    ST.while
      ( do
          h <- STRef.read hitRef
          i <- STRef.read iRef
          pure (not h && i < n)
      )
      ( do
          i <- STRef.read iRef
          if validatePc ops strPool pools cPc (unsafePartial (Array.unsafeIndex xs i)) then
            void (STRef.write true hitRef)
          else
            void (STRef.write (i + 1) iRef)
      )
    STRef.read hitRef

validateGeneralObjectVm
  :: Array Int
  -> Array String
  -> VmPools
  -> Int
  -> Int
  -> PropTable
  -> Int
  -> Array PatProp
  -> Int
  -> Array DepRule
  -> JValue
  -> Array String
  -> Array JValue
  -> Boolean
validateGeneralObjectVm ops strPool pools minP maxP (PropTable pKeys pPcs pReq reqCount) addMode patProps propNamesPc deps fullObj oKeys oVals =
  let
    n = Array.length oKeys
    hasPat = Array.length patProps > 0
    hasPropNames = propNamesPc >= 0
  in if n < reqCount then false
     else if minP >= 0 && n < minP then false
     else if maxP >= 0 && n > maxP then false
     else
       let
         propsOk =
           if not hasPat && not hasPropNames then
             validateSimpleObjVm ops strPool pools pKeys pPcs pReq addMode oKeys oVals n
           else
             mergeGeneralPropsVm ops strPool pools pKeys pPcs pReq addMode patProps propNamesPc oKeys oVals n
       in if not propsOk then false
          else if Array.length deps == 0 then true
          else validateDepsVm ops strPool pools deps fullObj oKeys (Array.length deps)

validateSimpleObjVm
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array Int
  -> Array Int
  -> Int
  -> Array String
  -> Array JValue
  -> Int
  -> Boolean
validateSimpleObjVm ops strPool pools pKeys pPcs pReq addMode oKeys oVals n =
  let m = Array.length pKeys
  in if addMode == -2 && m > 0 && m * 3 < n then
       ST.run do
         jRef <- STRef.new 0
         okRef <- STRef.new true
         ST.while
           ( do
               ok <- STRef.read okRef
               j <- STRef.read jRef
               pure (ok && j < m)
           )
           ( do
               j <- STRef.read jRef
               case lookupKey (unsafePartial (Array.unsafeIndex pKeys j)) oKeys oVals of
                 Nothing ->
                   if unsafePartial (Array.unsafeIndex pReq j) == 1 then void (STRef.write false okRef)
                   else void (STRef.write (j + 1) jRef)
                 Just v ->
                   let cPc = unsafePartial (Array.unsafeIndex pPcs j)
                   in if cPc < 0 || validatePc ops strPool pools cPc v then
                        void (STRef.write (j + 1) jRef)
                      else void (STRef.write false okRef)
           )
         STRef.read okRef
     else if m == 0 then
       if addMode == -2 then true
       else if addMode == -1 then n == 0
       else validateAllItemsVm ops strPool pools addMode oVals n 0
     else
       ST.run do
         iRef <- STRef.new 0
         jRef <- STRef.new 0
         okRef <- STRef.new true
         ST.while
           ( do
               ok <- STRef.read okRef
               i <- STRef.read iRef
               j <- STRef.read jRef
               pure (ok && i < n && j < m)
           )
           ( do
               i <- STRef.read iRef
               j <- STRef.read jRef
               let okStr = unsafePartial (Array.unsafeIndex oKeys i)
               let skStr = unsafePartial (Array.unsafeIndex pKeys j)
               if okStr == skStr then do
                 let cPc = unsafePartial (Array.unsafeIndex pPcs j)
                 if cPc >= 0 then
                   if validatePc ops strPool pools cPc (unsafePartial (Array.unsafeIndex oVals i)) then do
                     void (STRef.write (i + 1) iRef)
                     void (STRef.write (j + 1) jRef)
                   else void (STRef.write false okRef)
                 else if addMode == -1 then void (STRef.write false okRef)
                 else if addMode == -2 then do
                   void (STRef.write (i + 1) iRef)
                   void (STRef.write (j + 1) jRef)
                 else if validatePc ops strPool pools addMode (unsafePartial (Array.unsafeIndex oVals i)) then do
                   void (STRef.write (i + 1) iRef)
                   void (STRef.write (j + 1) jRef)
                 else void (STRef.write false okRef)
               else if okStr < skStr then do
                 if addMode == -1 then void (STRef.write false okRef)
                 else if addMode == -2 then void (STRef.write (i + 1) iRef)
                 else if validatePc ops strPool pools addMode (unsafePartial (Array.unsafeIndex oVals i)) then
                   void (STRef.write (i + 1) iRef)
                 else void (STRef.write false okRef)
               else do
                 if unsafePartial (Array.unsafeIndex pReq j) == 1 then void (STRef.write false okRef)
                 else void (STRef.write (j + 1) jRef)
           )
         ok <- STRef.read okRef
         if not ok then pure false
         else do
           i <- STRef.read iRef
           j <- STRef.read jRef
           if i >= n then pure (checkRemainingReq pReq m j)
           else if addMode == -2 then pure true
           else if addMode == -1 then pure false
           else pure (validateAllItemsVm ops strPool pools addMode oVals n i)

mergeGeneralPropsVm
  :: Array Int
  -> Array String
  -> VmPools
  -> Array String
  -> Array Int
  -> Array Int
  -> Int
  -> Array PatProp
  -> Int
  -> Array String
  -> Array JValue
  -> Int
  -> Boolean
mergeGeneralPropsVm ops strPool pools pKeys pPcs pReq addMode patProps propNamesPc oKeys oVals n = ST.run do
  let m = Array.length pKeys
  iRef <- STRef.new 0
  jRef <- STRef.new 0
  okRef <- STRef.new true
  ST.while
    ( do
        ok <- STRef.read okRef
        i <- STRef.read iRef
        j <- STRef.read jRef
        pure (ok && i < n && j < m)
    )
    ( do
        i <- STRef.read iRef
        j <- STRef.read jRef
        let okStr = unsafePartial (Array.unsafeIndex oKeys i)
        let skStr = unsafePartial (Array.unsafeIndex pKeys j)
        if okStr == skStr then do
          let cPc = unsafePartial (Array.unsafeIndex pPcs j)
          let ov = unsafePartial (Array.unsafeIndex oVals i)
          let isInProps = cPc >= 0
          let propOk = not isInProps || validatePc ops strPool pools cPc ov
          if propOk && checkGeneralKeyExtraVm ops strPool pools addMode patProps propNamesPc okStr ov isInProps then do
            void (STRef.write (i + 1) iRef)
            void (STRef.write (j + 1) jRef)
          else void (STRef.write false okRef)
        else if okStr < skStr then do
          let ov = unsafePartial (Array.unsafeIndex oVals i)
          if checkGeneralKeyExtraVm ops strPool pools addMode patProps propNamesPc okStr ov false then
            void (STRef.write (i + 1) iRef)
          else void (STRef.write false okRef)
        else do
          if unsafePartial (Array.unsafeIndex pReq j) == 1 then void (STRef.write false okRef)
          else void (STRef.write (j + 1) jRef)
    )
  ok <- STRef.read okRef
  if not ok then pure false
  else do
    i <- STRef.read iRef
    j <- STRef.read jRef
    if i >= n then pure (checkRemainingReq pReq m j)
    else do
      kRef <- STRef.new i
      tailOkRef <- STRef.new true
      ST.while
        ( do
            tok <- STRef.read tailOkRef
            k <- STRef.read kRef
            pure (tok && k < n)
        )
        ( do
            k <- STRef.read kRef
            let okStr = unsafePartial (Array.unsafeIndex oKeys k)
            let ov = unsafePartial (Array.unsafeIndex oVals k)
            if checkGeneralKeyExtraVm ops strPool pools addMode patProps propNamesPc okStr ov false then
              void (STRef.write (k + 1) kRef)
            else void (STRef.write false tailOkRef)
        )
      STRef.read tailOkRef

checkGeneralKeyExtraVm :: Array Int -> Array String -> VmPools -> Int -> Array PatProp -> Int -> String -> JValue -> Boolean -> Boolean
checkGeneralKeyExtraVm ops strPool pools addMode patProps propNamesPc ok ov inProperties =
  let
    okLen = countCodePoints ok
    w0 = computeStrW0 ok okLen
    propNameOk =
      propNamesPc < 0
        || validatePc ops strPool pools propNamesPc (JString ok okLen w0 [])
  in if not propNameOk then false
     else
       let
         patRes = checkPatPropsVm ops strPool pools patProps ok okLen ov (Array.length patProps)
       in if patRes < 0 then false
          else
            let matchedAny = inProperties || patRes == 1
            in if matchedAny then true
               else if addMode == -2 then true
               else if addMode == -1 then false
               else validatePc ops strPool pools addMode ov

checkPatPropsVm :: Array Int -> Array String -> VmPools -> Array PatProp -> String -> Int -> JValue -> Int -> Int
checkPatPropsVm ops strPool pools pps ok okLen ov len =
  if len == 0 then 0
  else ST.run do
    iRef <- STRef.new 0
    resRef <- STRef.new 0
    ST.while
      ( do
          r <- STRef.read resRef
          i <- STRef.read iRef
          pure (r >= 0 && i < len)
      )
      ( do
          i <- STRef.read iRef
          case unsafePartial (Array.unsafeIndex pps i) of
            PatProp rx _ cPc ->
              if matchRegex rx ok okLen then
                if validatePc ops strPool pools cPc ov then do
                  void (STRef.write 1 resRef)
                  void (STRef.write (i + 1) iRef)
                else void (STRef.write (-1) resRef)
              else void (STRef.write (i + 1) iRef)
      )
    STRef.read resRef

validateDepsVm :: Array Int -> Array String -> VmPools -> Array DepRule -> JValue -> Array String -> Int -> Boolean
validateDepsVm ops strPool pools deps fullObj oKeys len = ST.run do
  iRef <- STRef.new 0
  okRef <- STRef.new true
  ST.while
    ( do
        ok <- STRef.read okRef
        i <- STRef.read iRef
        pure (ok && i < len)
    )
    ( do
        i <- STRef.read iRef
        case unsafePartial (Array.unsafeIndex deps i) of
          DepKeys trigger reqs ->
            if not (hasKey trigger oKeys) then void (STRef.write (i + 1) iRef)
            else if allKeysPresent reqs oKeys (Array.length reqs) 0 then void (STRef.write (i + 1) iRef)
            else void (STRef.write false okRef)
          DepSchema trigger cPc ->
            if not (hasKey trigger oKeys) then void (STRef.write (i + 1) iRef)
            else if validatePc ops strPool pools cPc fullObj then void (STRef.write (i + 1) iRef)
            else void (STRef.write false okRef)
    )
  STRef.read okRef

validateCombinatorsVm :: Array Int -> Array String -> VmPools -> CombSpec -> JValue -> Boolean
validateCombinatorsVm _ _ _ NoCombSpec _ = true
validateCombinatorsVm ops strPool pools (CombSpec allOf anyOf oneOf notPc ifPc thenPc elsePc) val =
  (Array.length allOf == 0 || checkAllOfVm ops strPool pools allOf val (Array.length allOf))
    && (Array.length anyOf == 0 || checkAnyOfVm ops strPool pools anyOf val (Array.length anyOf))
    && (Array.length oneOf == 0 || checkOneOfVm ops strPool pools oneOf val (Array.length oneOf))
    && (notPc < 0 || not (validatePc ops strPool pools notPc val))
    && ( ifPc < 0
           || if validatePc ops strPool pools ifPc val then
                thenPc < 0 || validatePc ops strPool pools thenPc val
              else
                elsePc < 0 || validatePc ops strPool pools elsePc val
       )

checkAllOfVm :: Array Int -> Array String -> VmPools -> Array Int -> JValue -> Int -> Boolean
checkAllOfVm ops strPool pools pcs val len = ST.run do
  iRef <- STRef.new 0
  okRef <- STRef.new true
  ST.while
    ( do
        ok <- STRef.read okRef
        i <- STRef.read iRef
        pure (ok && i < len)
    )
    ( do
        i <- STRef.read iRef
        if validatePc ops strPool pools (unsafePartial (Array.unsafeIndex pcs i)) val then
          void (STRef.write (i + 1) iRef)
        else void (STRef.write false okRef)
    )
  STRef.read okRef

checkAnyOfVm :: Array Int -> Array String -> VmPools -> Array Int -> JValue -> Int -> Boolean
checkAnyOfVm ops strPool pools pcs val len = ST.run do
  iRef <- STRef.new 0
  hitRef <- STRef.new false
  ST.while
    ( do
        h <- STRef.read hitRef
        i <- STRef.read iRef
        pure (not h && i < len)
    )
    ( do
        i <- STRef.read iRef
        if validatePc ops strPool pools (unsafePartial (Array.unsafeIndex pcs i)) val then
          void (STRef.write true hitRef)
        else void (STRef.write (i + 1) iRef)
    )
  STRef.read hitRef

checkOneOfVm :: Array Int -> Array String -> VmPools -> Array Int -> JValue -> Int -> Boolean
checkOneOfVm ops strPool pools pcs val len = ST.run do
  iRef <- STRef.new 0
  hitsRef <- STRef.new 0
  ST.while
    ( do
        h <- STRef.read hitsRef
        i <- STRef.read iRef
        pure (h <= 1 && i < len)
    )
    ( do
        i <- STRef.read iRef
        if validatePc ops strPool pools (unsafePartial (Array.unsafeIndex pcs i)) val then do
          h <- STRef.read hitsRef
          void (STRef.write (h + 1) hitsRef)
          void (STRef.write (i + 1) iRef)
        else void (STRef.write (i + 1) iRef)
    )
  h <- STRef.read hitsRef
  pure (h == 1)

-- ============================================================================
-- Shared Helpers
-- ============================================================================

matchesTypeMask :: Int -> JValue -> Boolean
matchesTypeMask mask val = case val of
  JNull -> (mask .&. maskNull) /= 0
  JBool _ -> (mask .&. maskBool) /= 0
  JInt _ -> (mask .&. (maskInt .|. maskNumber)) /= 0
  JNumber x ->
    if (mask .&. maskNumber) /= 0 then true
    else (mask .&. maskInt) /= 0 && Number.isFinite x && Number.floor x == x
  JString _ _ _ _ -> (mask .&. maskString) /= 0
  JArray _ -> (mask .&. maskArray) /= 0
  JObject _ _ _ -> (mask .&. maskObject) /= 0

checkMultipleOfFloat :: Number -> Number -> Boolean
checkMultipleOfFloat x m =
  if m <= 0.0 then false
  else
    let q = x / m
    in Number.isFinite q && Number.floor q == q

validateNumSpec :: Boolean -> NumSpec -> JValue -> Boolean
validateNumSpec _ NoNumSpec _ = true
validateNumSpec isIntOnly (NumSpec hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI) val =
  case val of
    JInt n ->
      let x = Int.toNumber n
      in if hasMin && x < minV then false
         else if hasExclMin && x <= exclMinV then false
         else if hasMax && x > maxV then false
         else if hasExclMax && x >= exclMaxV then false
         else if not hasMult then true
         else if multI > 0 then Int.rem n multI == 0
         else checkMultipleOfFloat x multV
    JNumber x ->
      if isIntOnly && not (Number.isFinite x && Number.floor x == x) then false
      else if hasMin && x < minV then false
      else if hasExclMin && x <= exclMinV then false
      else if hasMax && x > maxV then false
      else if hasExclMax && x >= exclMaxV then false
      else if not hasMult then true
      else checkMultipleOfFloat x multV
    _ -> false

validateConstEnumSpec :: ConstEnumSpec -> JValue -> Boolean
validateConstEnumSpec NoConstEnum _ = true
validateConstEnumSpec (ConstOnly expected) val = jsonEq val expected
validateConstEnumSpec (EnumOnly vals hashes) val = checkEnumMatch val vals hashes
validateConstEnumSpec (ConstAndEnum expected vals hashes) val =
  jsonEq val expected && checkEnumMatch val vals hashes

checkEnumMatch :: JValue -> Array JValue -> Array Int -> Boolean
checkEnumMatch val vals hashes =
  let n = Array.length vals
  in if n <= 6 then goLinear 0 n
     else goHashed (jsonHash val) 0 n
  where
  goLinear i len
    | i >= len = false
    | jsonEq val (unsafePartial (Array.unsafeIndex vals i)) = true
    | otherwise = goLinear (i + 1) len

  goHashed h i len
    | i >= len = false
    | unsafePartial (Array.unsafeIndex hashes i) == h
        && jsonEq val (unsafePartial (Array.unsafeIndex vals i)) = true
    | otherwise = goHashed h (i + 1) len

checkRemainingReq :: Array Int -> Int -> Int -> Boolean
checkRemainingReq pReq m j
  | j >= m = true
  | unsafePartial (Array.unsafeIndex pReq j) == 1 = false
  | otherwise = checkRemainingReq pReq m (j + 1)

allKeysPresent :: Array String -> Array String -> Int -> Int -> Boolean
allKeysPresent reqs oKeys len i
  | i >= len = true
  | hasKey (unsafePartial (Array.unsafeIndex reqs i)) oKeys = allKeysPresent reqs oKeys len (i + 1)
  | otherwise = false

checkUniqueItems :: Array JValue -> Int -> Boolean
checkUniqueItems xs n
  | n <= 1 = true
  | n <= 12 = checkUniqueSmall xs n 0
  | n <= 64 = checkUniqueHashed xs n
  | otherwise = checkUniqueSortHashed xs n

checkUniqueSmall :: Array JValue -> Int -> Int -> Boolean
checkUniqueSmall xs n i
  | i >= n = true
  | otherwise =
      case unsafePartial (Array.unsafeIndex xs i) of
        JString s _ _ _ ->
          if hasDupStrAfter xs s n (i + 1) then false
          else checkUniqueSmall xs n (i + 1)
        JInt iv ->
          if hasDupIntAfter xs iv n (i + 1) then false
          else checkUniqueSmall xs n (i + 1)
        a ->
          if hasDupAfter xs a n (i + 1) then false
          else checkUniqueSmall xs n (i + 1)
  where
  hasDupStrAfter arr target len j
    | j >= len = false
    | otherwise =
        case unsafePartial (Array.unsafeIndex arr j) of
          JString s2 _ _ _ | s2 == target -> true
          _ -> hasDupStrAfter arr target len (j + 1)
  hasDupIntAfter arr target len j
    | j >= len = false
    | otherwise =
        case unsafePartial (Array.unsafeIndex arr j) of
          JInt iv2 | iv2 == target -> true
          JNumber x2 | Int.toNumber target == x2 -> true
          _ -> hasDupIntAfter arr target len (j + 1)
  hasDupAfter arr target len j
    | j >= len = false
    | jsonEq target (unsafePartial (Array.unsafeIndex arr j)) = true
    | otherwise = hasDupAfter arr target len (j + 1)

checkUniqueHashed :: Array JValue -> Int -> Boolean
checkUniqueHashed xs n = ST.run do
  hashes <- STArray.new
  ST.for 0 n \i ->
    void (STArray.push (jsonHash (unsafePartial (Array.unsafeIndex xs i))) hashes)
  fh <- STArray.unsafeFreeze hashes
  pure (scanHashed xs fh n 0)
  where
  scanHashed arr hs len i
    | i >= len = true
    | otherwise =
        let
          hi = unsafePartial (Array.unsafeIndex hs i)
          vi = unsafePartial (Array.unsafeIndex arr i)
        in if matchHashAfter arr hs hi vi len (i + 1) then false
           else scanHashed arr hs len (i + 1)

  matchHashAfter arr hs hi vi len j
    | j >= len = false
    | unsafePartial (Array.unsafeIndex hs j) == hi
        && jsonEq vi (unsafePartial (Array.unsafeIndex arr j)) = true
    | otherwise = matchHashAfter arr hs hi vi len (j + 1)

checkUniqueSortHashed :: Array JValue -> Int -> Boolean
checkUniqueSortHashed xs n = ST.run do
  hashes <- STArray.new
  idxs <- STArray.new
  ST.for 0 n \i -> do
    void (STArray.push (jsonHash (unsafePartial (Array.unsafeIndex xs i))) hashes)
    void (STArray.push i idxs)
  tmpH <- STArray.new
  tmpI <- STArray.new
  ST.for 0 n \i -> do
    h <- unsafePeekST hashes i
    void (STArray.push h tmpH)
    void (STArray.push i tmpI)
  wRef <- STRef.new 1
  ST.while
    (map (\w -> w < n) (STRef.read wRef))
    ( do
        w <- STRef.read wRef
        lRef <- STRef.new 0
        ST.while
          (map (\l -> l < n) (STRef.read lRef))
          ( do
              left <- STRef.read lRef
              let mid = min (left + w) n
              let right = min (left + w + w) n
              mergeHashRun hashes idxs tmpH tmpI left mid right
              void (STRef.write (left + w + w) lRef)
          )
        ST.for 0 n \i -> do
          h <- unsafePeekST tmpH i
          ix <- unsafePeekST tmpI i
          void (STArray.poke i h hashes)
          void (STArray.poke i ix idxs)
        void (STRef.write (w * 2) wRef)
    )
  fh <- STArray.unsafeFreeze hashes
  fi <- STArray.unsafeFreeze idxs
  pure (checkAdjacentHashes xs fh fi n 0)
  where
  checkAdjacentHashes arr hs is len i
    | i >= len = true
    | otherwise =
        let
          hi = unsafePartial (Array.unsafeIndex hs i)
          vi = unsafePartial (Array.unsafeIndex arr (unsafePartial (Array.unsafeIndex is i)))
        in if dupInSameHashBucket arr hs is hi vi len (i + 1) then false
           else checkAdjacentHashes arr hs is len (i + 1)

  dupInSameHashBucket arr hs is hi vi len j
    | j >= len = false
    | unsafePartial (Array.unsafeIndex hs j) /= hi = false
    | jsonEq vi (unsafePartial (Array.unsafeIndex arr (unsafePartial (Array.unsafeIndex is j)))) = true
    | otherwise = dupInSameHashBucket arr hs is hi vi len (j + 1)

mergeHashRun
  :: forall r
   . STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
mergeHashRun hs is tmpH tmpI left mid right = do
  iRef <- STRef.new left
  jRef <- STRef.new mid
  oRef <- STRef.new left
  ST.while
    ( do
        i <- STRef.read iRef
        j <- STRef.read jRef
        pure (i < mid && j < right)
    )
    ( do
        i <- STRef.read iRef
        j <- STRef.read jRef
        o <- STRef.read oRef
        hi <- unsafePeekST hs i
        hj <- unsafePeekST hs j
        if hi <= hj then do
          ii <- unsafePeekST is i
          void (STArray.poke o hi tmpH)
          void (STArray.poke o ii tmpI)
          void (STRef.write (i + 1) iRef)
        else do
          ij <- unsafePeekST is j
          void (STArray.poke o hj tmpH)
          void (STArray.poke o ij tmpI)
          void (STRef.write (j + 1) jRef)
        void (STRef.write (o + 1) oRef)
    )
  ST.while
    (map (\i -> i < mid) (STRef.read iRef))
    ( do
        i <- STRef.read iRef
        o <- STRef.read oRef
        hi <- unsafePeekST hs i
        ii <- unsafePeekST is i
        void (STArray.poke o hi tmpH)
        void (STArray.poke o ii tmpI)
        void (STRef.write (i + 1) iRef)
        void (STRef.write (o + 1) oRef)
    )
  ST.while
    (map (\j -> j < right) (STRef.read jRef))
    ( do
        j <- STRef.read jRef
        o <- STRef.read oRef
        hj <- unsafePeekST hs j
        ij <- unsafePeekST is j
        void (STArray.poke o hj tmpH)
        void (STArray.poke o ij tmpI)
        void (STRef.write (j + 1) jRef)
        void (STRef.write (o + 1) oRef)
    )

-- ============================================================================
-- Structured Error-Collecting Validator (`validateErrors`)
-- ============================================================================

validateErrors :: CompiledSchema -> JValue -> Either (Array ValidationError) Unit
validateErrors cs@(CompiledSchema r) val =
  if validate cs val then
    Right unit
  else
    let
      errs = ST.run do
        out <- STArray.new
        collectNode r.errorNodes r.errorRoot val "" out
        STArray.unsafeFreeze out
    in Left errs

pushErr :: forall r. STArray r ValidationError -> String -> String -> String -> ST.ST r Unit
pushErr out path kw msg =
  void (STArray.push { instancePath: path, keyword: kw, message: msg } out)

childPath :: String -> String -> String
childPath base tok = base <> "/" <> escapeJsonPointerToken tok

indexPath :: String -> Int -> String
indexPath base idx = base <> "/" <> show idx

containsHashNode :: String -> Int -> Int -> Int -> Array String -> Array Int -> Boolean
containsHashNode s cpLen c0 mask slots occ =
  go (if cpLen == 0 then 0 else ((cpLen * 31) + c0 + (c0 `zshr` 8)) .&. mask)
  where
  go sl
    | unsafePartial (Array.unsafeIndex occ sl) == 0 = false
    | unsafePartial (Array.unsafeIndex slots sl) == s = true
    | otherwise = go ((sl + 1) .&. mask)

lookupHashBranchNode :: String -> Int -> Int -> Int -> Array String -> Array Int -> Int
lookupHashBranchNode s cpLen c0 mask tagSlots branchSlots =
  go (if cpLen == 0 then 0 else ((cpLen * 31) + c0 + (c0 `zshr` 8)) .&. mask)
  where
  go sl =
    let bid = unsafePartial (Array.unsafeIndex branchSlots sl)
    in if bid < 0 then -1
       else if unsafePartial (Array.unsafeIndex tagSlots sl) == s then bid
       else go ((sl + 1) .&. mask)

-- | Helper predicate on errorNodes (only called on invalid documents during error reporting).
checkNodeErr :: Array SchemaNode -> Int -> JValue -> Boolean
checkNodeErr nodes nodeId val = ST.run do
  out <- STArray.new
  collectNode nodes nodeId val "" out
  n <- STArray.length out
  pure (n == 0)

collectNode :: forall r. Array SchemaNode -> Int -> JValue -> String -> STArray r ValidationError -> ST.ST r Unit
collectNode nodes nodeId val path out = do
  case unsafePartial (Array.unsafeIndex nodes nodeId) of
    NTrue -> pure unit
    NFalse -> pushErr out path "false schema" "boolean schema is false"
    NPending -> pure unit
    NRef target -> collectNode nodes target val path out
    NTypeMask mask ->
      if not (matchesTypeMask mask val) then
        pushErr out path "type" ("must match expected type mask " <> show mask)
      else pure unit
    NConst expected ->
      if not (jsonEq val expected) then
        pushErr out path "const" "must be equal to constant"
      else pure unit
    NStringEnum mask slots occ ->
      case val of
        JString s cpLen c0 _ ->
          if not (containsHashNode s cpLen c0 mask slots occ) then
            pushErr out path "enum" "must be equal to one of the allowed values"
          else pure unit
        _ -> pushErr out path "enum" "must be equal to one of the allowed values"
    NStringNoRegex minL maxL ->
      case val of
        JString _ cpLen _ _ -> do
          if minL >= 0 && cpLen < minL then
            pushErr out path "minLength" ("must NOT have fewer than " <> show minL <> " characters")
          else pure unit
          if maxL >= 0 && cpLen > maxL then
            pushErr out path "maxLength" ("must NOT have more than " <> show maxL <> " characters")
          else pure unit
        _ -> pushErr out path "type" "must be string"
    NStringPattern minL maxL rx patSrc ->
      case val of
        JString s cpLen _ pw -> do
          if minL >= 0 && cpLen < minL then
            pushErr out path "minLength" ("must NOT have fewer than " <> show minL <> " characters")
          else pure unit
          if maxL >= 0 && cpLen > maxL then
            pushErr out path "maxLength" ("must NOT have more than " <> show maxL <> " characters")
          else pure unit
          if not (matchRegexPacked rx s cpLen pw) then
            pushErr out path "pattern" ("must match pattern \"" <> patSrc <> "\"")
          else pure unit
        _ -> pushErr out path "type" "must be string"
    NIntSimple hasMin minI hasMax maxI multI ->
      case val of
        JInt n -> do
          if hasMin && n < minI then pushErr out path "minimum" ("must be >= " <> show minI) else pure unit
          if hasMax && n > maxI then pushErr out path "maximum" ("must be <= " <> show maxI) else pure unit
          if multI /= 0 && Int.rem n multI /= 0 then pushErr out path "multipleOf" ("must be multiple of " <> show multI) else pure unit
        JNumber x ->
          if not (Number.isFinite x && Number.floor x == x) then
            pushErr out path "type" "must be integer"
          else do
            if hasMin && x < Int.toNumber minI then pushErr out path "minimum" ("must be >= " <> show minI) else pure unit
            if hasMax && x > Int.toNumber maxI then pushErr out path "maximum" ("must be <= " <> show maxI) else pure unit
            if multI /= 0 && not (checkMultipleOfFloat x (Int.toNumber multI)) then pushErr out path "multipleOf" ("must be multiple of " <> show multI) else pure unit
        _ -> pushErr out path "type" "must be integer"
    NNumSimple isIntOnly numSpec ->
      case numSpec of
        NoNumSpec -> pure unit
        NumSpec hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI ->
          case val of
            JInt n ->
              collectNumChecks (Int.toNumber n) n true hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI path out
            JNumber x ->
              if isIntOnly && not (Number.isFinite x && Number.floor x == x) then
                pushErr out path "type" "must be integer"
              else
                collectNumChecks x 0 false hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI path out
            _ ->
              pushErr out path "type" (if isIntOnly then "must be integer" else "must be number")
    NArraySimple itemSid minI maxI uniq ->
      case val of
        JArray xs -> do
          let n = Array.length xs
          if minI >= 0 && n < minI then pushErr out path "minItems" ("must NOT have fewer than " <> show minI <> " items") else pure unit
          if maxI >= 0 && n > maxI then pushErr out path "maxItems" ("must NOT have more than " <> show maxI <> " items") else pure unit
          if itemSid >= 0 then
            ST.for 0 n \i ->
              collectNode nodes itemSid (unsafePartial (Array.unsafeIndex xs i)) (indexPath path i) out
          else pure unit
          if uniq && not (checkUniqueItems xs n) then pushErr out path "uniqueItems" "must NOT have duplicate items" else pure unit
        _ -> pushErr out path "type" "must be array"
    NObjectExact pKeys pSchemas ->
      case val of
        JObject oKeys oVals _ ->
          collectObjectPropsExact nodes pKeys pSchemas oKeys oVals path out
        _ -> pushErr out path "type" "must be object"
    NObjectSimple pKeys pSchemas pReq _ addMode minP maxP ->
      case val of
        JObject oKeys oVals _ -> do
          let n = Array.length oKeys
          if minP >= 0 && n < minP then pushErr out path "minProperties" ("must NOT have fewer than " <> show minP <> " properties") else pure unit
          if maxP >= 0 && n > maxP then pushErr out path "maxProperties" ("must NOT have more than " <> show maxP <> " properties") else pure unit
          collectObjectProps nodes pKeys pSchemas pReq addMode [] (-1) oKeys oVals path out
        _ -> pushErr out path "type" "must be object"
    NOneOfTagged discKey mask tagSlots branchSlots ->
      case val of
        JObject oKeys oVals _ ->
          case lookupKey discKey oKeys oVals of
            Just (JString tag cpLen c0 _) ->
              let bid = lookupHashBranchNode tag cpLen c0 mask tagSlots branchSlots
              in if bid < 0 then pushErr out path "oneOf" "must match exactly one schema in oneOf"
                 else collectNode nodes bid val path out
            _ -> pushErr out path "oneOf" "must match exactly one schema in oneOf"
        _ -> pushErr out path "oneOf" "must match exactly one schema in oneOf"
    NOneOfShape branchIds -> do
      hitsRef <- STRef.new 0
      let nb = Array.length branchIds
      ST.for 0 nb \i ->
        if checkNodeErr nodes (unsafePartial (Array.unsafeIndex branchIds i)) val then
          void (STRef.modify (\x -> x + 1) hitsRef)
        else pure unit
      hits <- STRef.read hitsRef
      if hits /= 1 then pushErr out path "oneOf" "must match exactly one schema in oneOf"
      else pure unit
    NGeneral g ->
      collectGeneral nodes g val path out

collectNumChecks
  :: forall r
   . Number -> Int -> Boolean -> Boolean -> Number -> Boolean -> Number -> Boolean -> Number -> Boolean -> Number -> Boolean -> Number -> Int -> String -> STArray r ValidationError -> ST.ST r Unit
collectNumChecks x n isInt hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI path out = do
  if hasMin && x < minV then pushErr out path "minimum" ("must be >= " <> show minV) else pure unit
  if hasExclMin && x <= exclMinV then pushErr out path "exclusiveMinimum" ("must be > " <> show exclMinV) else pure unit
  if hasMax && x > maxV then pushErr out path "maximum" ("must be <= " <> show maxV) else pure unit
  if hasExclMax && x >= exclMaxV then pushErr out path "exclusiveMaximum" ("must be < " <> show exclMaxV) else pure unit
  if hasMult then do
    let ok = if isInt && multI > 0 then Int.rem n multI == 0 else checkMultipleOfFloat x multV
    if not ok then pushErr out path "multipleOf" ("must be multiple of " <> show multV) else pure unit
  else pure unit

collectGeneral
  :: forall r. Array SchemaNode -> GeneralSchema -> JValue -> String -> STArray r ValidationError -> ST.ST r Unit
collectGeneral nodes (GeneralSchema flags refNode typeMask ceSpec numSpec strSpec arrSpec objSpec combSpec) val path out = do
  if typeMask /= maskAny && not (matchesTypeMask typeMask val) then pushErr out path "type" "must match expected type" else pure unit
  if refNode >= 0 then collectNode nodes refNode val path out else pure unit
  case ceSpec of
    NoConstEnum -> pure unit
    ConstOnly expected ->
      if not (jsonEq val expected) then pushErr out path "const" "must be equal to constant" else pure unit
    EnumOnly vals hashes ->
      if not (checkEnumMatch val vals hashes) then pushErr out path "enum" "must be equal to one of the allowed values" else pure unit
    ConstAndEnum expected vals hashes -> do
      if not (jsonEq val expected) then pushErr out path "const" "must be equal to constant" else pure unit
      if not (checkEnumMatch val vals hashes) then pushErr out path "enum" "must be equal to one of the allowed values" else pure unit

  case val of
    JInt n | (flags .&. flagNumeric) /= 0 ->
      case numSpec of
        NumSpec hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI ->
          collectNumChecks (Int.toNumber n) n true hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI path out
        NoNumSpec -> pure unit
    JNumber x | (flags .&. flagNumeric) /= 0 ->
      case numSpec of
        NumSpec hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI ->
          collectNumChecks x 0 false hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI path out
        NoNumSpec -> pure unit
    JString s cpLen _ pw | (flags .&. flagString) /= 0 ->
      case strSpec of
        StrSpec minL maxL mPat patSrc -> do
          if minL >= 0 && cpLen < minL then pushErr out path "minLength" ("must NOT have fewer than " <> show minL <> " characters") else pure unit
          if maxL >= 0 && cpLen > maxL then pushErr out path "maxLength" ("must NOT have more than " <> show maxL <> " characters") else pure unit
          case mPat of
            NoRegex -> pure unit
            HasRegex rx ->
              if not (matchRegexPacked rx s cpLen pw) then pushErr out path "pattern" ("must match pattern \"" <> patSrc <> "\"") else pure unit
        NoStrSpec -> pure unit
    JArray xs | (flags .&. flagArray) /= 0 ->
      case arrSpec of
        ArrSpec minI maxI uniq itemsSid hasTuple tupleItems addItemsMode containsSid -> do
          let n = Array.length xs
          if minI >= 0 && n < minI then pushErr out path "minItems" ("must NOT have fewer than " <> show minI <> " items") else pure unit
          if maxI >= 0 && n > maxI then pushErr out path "maxItems" ("must NOT have more than " <> show maxI <> " items") else pure unit
          if itemsSid >= 0 then
            ST.for 0 n \i ->
              collectNode nodes itemsSid (unsafePartial (Array.unsafeIndex xs i)) (indexPath path i) out
          else pure unit
          if hasTuple then do
            let tLen = Array.length tupleItems
            let pLen = min tLen n
            ST.for 0 pLen \i ->
              collectNode nodes (unsafePartial (Array.unsafeIndex tupleItems i)) (unsafePartial (Array.unsafeIndex xs i)) (indexPath path i) out
            if n > tLen then
              if addItemsMode == -1 then pushErr out path "additionalItems" ("must NOT have more than " <> show tLen <> " items")
              else if addItemsMode >= 0 then
                ST.for tLen n \i ->
                  collectNode nodes addItemsMode (unsafePartial (Array.unsafeIndex xs i)) (indexPath path i) out
              else pure unit
            else pure unit
          else pure unit
          if uniq && not (checkUniqueItems xs n) then pushErr out path "uniqueItems" "must NOT have duplicate items" else pure unit
          if containsSid >= 0 then do
            hitRef <- STRef.new false
            ST.for 0 n \i -> do
              h <- STRef.read hitRef
              if not h && checkNodeErr nodes containsSid (unsafePartial (Array.unsafeIndex xs i)) then
                void (STRef.write true hitRef)
              else pure unit
            hit <- STRef.read hitRef
            if not hit then pushErr out path "contains" "must contain at least 1 valid item" else pure unit
          else pure unit
        NoArrSpec -> pure unit
    JObject oKeys oVals _ | (flags .&. flagObject) /= 0 ->
      case objSpec of
        ObjSpec minP maxP (PropTable pKeys pSchemas pReq _) addMode patProps propNamesSid deps -> do
          let n = Array.length oKeys
          if minP >= 0 && n < minP then pushErr out path "minProperties" ("must NOT have fewer than " <> show minP <> " properties") else pure unit
          if maxP >= 0 && n > maxP then pushErr out path "maxProperties" ("must NOT have more than " <> show maxP <> " properties") else pure unit
          collectObjectProps nodes pKeys pSchemas pReq addMode patProps propNamesSid oKeys oVals path out
          let dn = Array.length deps
          ST.for 0 dn \i ->
            case unsafePartial (Array.unsafeIndex deps i) of
              DepKeys trigger reqs ->
                if hasKey trigger oKeys then do
                  let rn = Array.length reqs
                  ST.for 0 rn \ri -> do
                    let rk = unsafePartial (Array.unsafeIndex reqs ri)
                    if not (hasKey rk oKeys) then
                      pushErr out path "dependencies" ("must have property '" <> rk <> "' when property '" <> trigger <> "' is present")
                    else pure unit
                else pure unit
              DepSchema trigger sid ->
                if hasKey trigger oKeys then collectNode nodes sid val path out else pure unit
        NoObjSpec -> pure unit
    _ -> pure unit

  if (flags .&. flagCombinators) /= 0 then
    case combSpec of
      CombSpec allOf anyOf oneOf notSid ifSid thenSid elseSid -> do
        let nAll = Array.length allOf
        ST.for 0 nAll \i ->
          collectNode nodes (unsafePartial (Array.unsafeIndex allOf i)) val path out
        if Array.length anyOf > 0 then do
          hitRef <- STRef.new false
          let nAny = Array.length anyOf
          ST.for 0 nAny \i -> do
            h <- STRef.read hitRef
            if not h && checkNodeErr nodes (unsafePartial (Array.unsafeIndex anyOf i)) val then
              void (STRef.write true hitRef)
            else pure unit
          hit <- STRef.read hitRef
          if not hit then pushErr out path "anyOf" "must match a schema in anyOf" else pure unit
        else pure unit
        if Array.length oneOf > 0 then do
          hitsRef <- STRef.new 0
          let nOne = Array.length oneOf
          ST.for 0 nOne \i ->
            if checkNodeErr nodes (unsafePartial (Array.unsafeIndex oneOf i)) val then
              void (STRef.modify (\x -> x + 1) hitsRef)
            else pure unit
          hits <- STRef.read hitsRef
          if hits /= 1 then pushErr out path "oneOf" "must match exactly one schema in oneOf" else pure unit
        else pure unit
        if notSid >= 0 && checkNodeErr nodes notSid val then
          pushErr out path "not" "must NOT be valid"
        else pure unit
        if ifSid >= 0 then
          if checkNodeErr nodes ifSid val then
            if thenSid >= 0 then collectNode nodes thenSid val path out else pure unit
          else
            if elseSid >= 0 then collectNode nodes elseSid val path out else pure unit
        else pure unit
      NoCombSpec -> pure unit
  else pure unit

collectObjectPropsExact
  :: forall r
   . Array SchemaNode -> Array String -> Array Int -> Array String -> Array JValue -> String -> STArray r ValidationError -> ST.ST r Unit
collectObjectPropsExact nodes pKeys pSchemas oKeys oVals path out = do
  let m = Array.length pKeys
  let n = Array.length oKeys
  ST.for 0 m \j -> do
    let rk = unsafePartial (Array.unsafeIndex pKeys j)
    if not (hasKey rk oKeys) then pushErr out path "required" ("must have required property '" <> rk <> "'") else pure unit
  ST.for 0 n \i -> do
    let ok = unsafePartial (Array.unsafeIndex oKeys i)
    let ov = unsafePartial (Array.unsafeIndex oVals i)
    let cPath = childPath path ok
    case findSortedProp pKeys pSchemas ok of
      Just sid -> if sid >= 0 then collectNode nodes sid ov cPath out else pure unit
      Nothing -> pushErr out cPath "additionalProperties" ("must NOT have additional property '" <> ok <> "'")

collectObjectProps
  :: forall r
   . Array SchemaNode -> Array String -> Array Int -> Array Int -> Int -> Array PatProp -> Int -> Array String -> Array JValue -> String -> STArray r ValidationError -> ST.ST r Unit
collectObjectProps nodes pKeys pSchemas pReq addMode patProps propNamesSid oKeys oVals path out = do
  let m = Array.length pKeys
  let n = Array.length oKeys
  let np = Array.length patProps
  ST.for 0 m \j ->
    if unsafePartial (Array.unsafeIndex pReq j) == 1 then do
      let rk = unsafePartial (Array.unsafeIndex pKeys j)
      if not (hasKey rk oKeys) then pushErr out path "required" ("must have required property '" <> rk <> "'") else pure unit
    else pure unit
  ST.for 0 n \i -> do
    let ok = unsafePartial (Array.unsafeIndex oKeys i)
    let ov = unsafePartial (Array.unsafeIndex oVals i)
    let cPath = childPath path ok
    if propNamesSid >= 0 then do
      let okLen = countCodePoints ok
      let w0 = computeStrW0 ok okLen
      if not (checkNodeErr nodes propNamesSid (JString ok okLen w0 [])) then
        pushErr out cPath "propertyNames" ("property name '" <> ok <> "' is invalid")
      else pure unit
    else pure unit
    matchedRef <- STRef.new false
    case findSortedProp pKeys pSchemas ok of
      Just sid | sid >= 0 -> do
        void (STRef.write true matchedRef)
        collectNode nodes sid ov cPath out
      _ -> pure unit
    if np > 0 then do
      let okLen = countCodePoints ok
      ST.for 0 np \pi ->
        case unsafePartial (Array.unsafeIndex patProps pi) of
          PatProp rx _ sid ->
            if matchRegex rx ok okLen then do
              void (STRef.write true matchedRef)
              collectNode nodes sid ov cPath out
            else pure unit
    else pure unit
    matched <- STRef.read matchedRef
    if not matched then
      if addMode == -1 then pushErr out cPath "additionalProperties" ("must NOT have additional property '" <> ok <> "'")
      else if addMode >= 0 then collectNode nodes addMode ov cPath out
      else pure unit
    else pure unit

findSortedProp :: Array String -> Array Int -> String -> Maybe Int
findSortedProp pKeys pSchemas target = go 0 (Array.length pKeys - 1)
  where
  go lo hi
    | lo > hi = Nothing
    | otherwise =
        let
          mid = (lo + hi) / 2
          k = unsafePartial (Array.unsafeIndex pKeys mid)
        in case compare k target of
             EQ -> Just (unsafePartial (Array.unsafeIndex pSchemas mid))
             LT -> go (mid + 1) hi
             GT -> go lo (mid - 1)

unsafePeekST :: forall r a. STArray r a -> Int -> ST.ST r a
unsafePeekST arr idx = do
  m <- STArray.peek idx arr
  pure (unsafePartial (case m of Just x -> x))
