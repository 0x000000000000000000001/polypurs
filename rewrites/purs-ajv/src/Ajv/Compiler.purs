module Ajv.Compiler
  ( compileSchema
  , compileSchemaJson
  , compileSchemaBatch
  ) where

import Prelude

import Ajv.Json (JValue(..), computeStrW0, countCodePoints, isJsonInteger, jsonHash, lookupKey, packAsciiStringWords, packObjectKeys, parseJson, toJsonNumber)
import Ajv.Regex (CompiledRegex, compileRegex, packRegexToIntsWithBase, regexLenBounds)
import Ajv.Schema
  ( ArrSpec(..)
  , CombSpec(..)
  , CompiledBatch(..)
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
  , VmPools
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
  , opAllOf
  , opAnyOf
  , opArrSimple
  , opArrTuple
  , opConst
  , opDepRequired
  , opDepSchema
  , opFalse
  , opGeneral
  , opIfThenElse
  , opIntSimple
  , opNot
  , opNumSimple
  , opObjClosed
  , opObjExact
  , opObjMap
  , opObjReqOnly
  , opObjSimple
  , opOneOf
  , opOneOfShape
  , opOneOfTagged
  , opPrimConst
  , opStrConst
  , opStrEnum
  , opStrLen
  , opStrPat
  , opTrue
  , opTypeMask
  )
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

type CompileEnv r =
  { rootJson :: JValue
  , anchors :: Array (Tuple String JValue)
  , nodes :: STArray r SchemaNode
  , memo :: STArray r (Tuple String Int)
  , errRef :: STRef.STRef r (Maybe String)
  }

compileSchema :: String -> Either String CompiledSchema
compileSchema src =
  case parseJson src of
    Left err -> Left ("Schema JSON parse error: " <> err)
    Right jv -> compileSchemaJson jv

compileSchemaJson :: JValue -> Either String CompiledSchema
compileSchemaJson rootJson = ST.run do
  nodes <- STArray.new
  memo <- STArray.new
  errRef <- STRef.new (Nothing :: Maybe String)
  let anchors = collectIdAnchors rootJson
  let env = { rootJson, anchors, nodes, memo, errRef }
  void (STArray.push NPending nodes)
  void (STArray.push (Tuple "#" 0) memo)
  void (STArray.push (Tuple "" 0) memo)
  rootNode <- compileNode env rootJson
  void (STArray.poke 0 rootNode nodes)
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> do
      resolveRefNodes nodes
      frozen <- STArray.unsafeFreeze nodes
      pure (Right (assembleBytecode frozen 0))

-- | Compile an array of JSON Schema Draft-07 documents into one contiguous multi-schema
-- | bytecode registry (`CompiledBatch`) with isolated per-schema `$ref` resolution.
compileSchemaBatch :: Array JValue -> Either String CompiledBatch
compileSchemaBatch rawSchemas = ST.run do
  nodes <- STArray.new
  errRef <- STRef.new (Nothing :: Maybe String)
  rootIdsMut <- STArray.new
  let n = Array.length rawSchemas
  ST.for 0 n \i -> do
    curE <- STRef.read errRef
    case curE of
      Just _ -> pure unit
      Nothing -> do
        let rootJson = unsafePartial (Array.unsafeIndex rawSchemas i)
        memo <- STArray.new
        rootIdx <- STArray.length nodes
        void (STArray.push NPending nodes)
        void (STArray.push (Tuple "#" rootIdx) memo)
        void (STArray.push (Tuple "" rootIdx) memo)
        let anchors = collectIdAnchors rootJson
        let env = { rootJson, anchors, nodes, memo, errRef }
        rootNode <- compileNode env rootJson
        void (STArray.poke rootIdx rootNode nodes)
        void (STArray.push rootIdx rootIdsMut)
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> do
      resolveRefNodes nodes
      frozen <- STArray.unsafeFreeze nodes
      rootIds <- STArray.unsafeFreeze rootIdsMut
      let assembled = assembleBytecodeRaw frozen
      let rootPcs = map (\rid -> unsafePartial (Array.unsafeIndex assembled.nodePcs rid)) rootIds
      let rootOps = map (\pc -> unsafePartial (Array.unsafeIndex assembled.ops pc)) rootPcs
      pure (Right (CompiledBatch { ops: assembled.ops, pools: assembled.pools, rootPcs, rootOps }))

-- ============================================================================
-- Two-Pass Flat Bytecode Assembler (SchemaNode[] -> packed Int32 ops + pools)
-- ============================================================================

data BcChunk
  = BcRef Int
  | BcType Int
  | BcObjReqOnly Int (Array String)
  | BcObjExact (Array String) (Array Int)
  | BcObjSimple (Array String) (Array Int) (Array Int) Int Int Int Int Int
  | BcObjMap Int Int Int Int Int (Array PatProp)
  | BcArrSimple Int Int Int Boolean Int Int
  | BcArrTuple Int Int Int Boolean Int Int (Array Int)
  | BcDepReq String (Array String)
  | BcDepSchema String Int
  | BcAnyOf (Array Int)
  | BcOneOf (Array Int)
  | BcNot Int
  | BcIf Int Int Int

allNegative :: Array Int -> Boolean
allNegative xs = go 0
  where
  n = Array.length xs
  go i
    | i >= n = true
    | unsafePartial (Array.unsafeIndex xs i) >= 0 = false
    | otherwise = go (i + 1)

planGeneralChunks :: GeneralSchema -> Maybe (Array BcChunk)
planGeneralChunks (GeneralSchema flags refNode typeMask _ _ _ arrSpec objSpec combSpec) =
  if (flags .&. (flagNumeric .|. flagString .|. flagConstEnum)) /= 0 then
    Nothing
  else
    let
      objEligible = case objSpec of
        NoObjSpec -> true
        ObjSpec _ _ (PropTable ks _ _ _) _ patProps propNamesSid _ ->
          (Array.length patProps == 0 && propNamesSid < 0) || Array.length ks == 0
    in if not objEligible then Nothing
       else Just (ST.run do
         chunks <- STArray.new
         when (refNode >= 0) (void (STArray.push (BcRef refNode) chunks))
         let
           hasObjCheck = case objSpec of
             NoObjSpec -> false
             ObjSpec minP maxP (PropTable ks _ _ _) addMode patProps propNamesSid _ ->
               Array.length ks > 0 || addMode /= -2 || minP >= 0 || maxP >= 0 || Array.length patProps > 0 || propNamesSid >= 0
           hasArrCheck = case arrSpec of
             NoArrSpec -> false
             ArrSpec _ _ _ _ _ _ _ _ -> true
           fusedTypeObj = typeMask == maskObject && hasObjCheck
           fusedTypeArr = typeMask == maskArray && hasArrCheck && not hasObjCheck
         when (typeMask /= maskAny && not fusedTypeObj && not fusedTypeArr) do
           void (STArray.push (BcType typeMask) chunks)
         case arrSpec of
           NoArrSpec -> pure unit
           ArrSpec minI maxI uniq itemsSid hasTuple tupleItems addItemsMode containsSid -> do
             let reqArr = if fusedTypeArr then 1 else 0
             if hasTuple then
               void (STArray.push (BcArrTuple reqArr minI maxI uniq addItemsMode containsSid tupleItems) chunks)
             else
               void (STArray.push (BcArrSimple itemsSid minI maxI uniq containsSid reqArr) chunks)
         case objSpec of
           NoObjSpec -> pure unit
           ObjSpec minP maxP (PropTable pKeys pSids pReq reqCount) addMode patProps propNamesSid deps -> do
             when hasObjCheck do
               let reqObj = if fusedTypeObj then 1 else 0
               let m = Array.length pKeys
               if Array.length patProps > 0 || propNamesSid >= 0 then
                 void (STArray.push (BcObjMap reqObj minP maxP propNamesSid addMode patProps) chunks)
               else if addMode == -2 && minP < 0 && maxP < 0 && reqCount == m && m > 0 && allNegative pSids then
                 void (STArray.push (BcObjReqOnly reqObj pKeys) chunks)
               else if reqObj == 1 && addMode == -1 && reqCount == m && m > 0 && allNonNegative pSids && (minP < 0 || minP <= m) && (maxP < 0 || maxP >= m) then
                 void (STArray.push (BcObjExact pKeys pSids) chunks)
               else
                 void (STArray.push (BcObjSimple pKeys pSids pReq reqCount addMode minP maxP reqObj) chunks)
             let nDeps = Array.length deps
             ST.for 0 nDeps \di ->
               case unsafePartial (Array.unsafeIndex deps di) of
                 DepKeys k rks -> void (STArray.push (BcDepReq k rks) chunks)
                 DepSchema k sid -> void (STArray.push (BcDepSchema k sid) chunks)
         case combSpec of
           NoCombSpec -> pure unit
           CombSpec allOf anyOf oneOf notSid ifSid thenSid elseSid -> do
             let nAll = Array.length allOf
             ST.for 0 nAll \ai ->
               void (STArray.push (BcRef (unsafePartial (Array.unsafeIndex allOf ai))) chunks)
             when (Array.length anyOf > 0) (void (STArray.push (BcAnyOf anyOf) chunks))
             when (Array.length oneOf > 0) (void (STArray.push (BcOneOf oneOf) chunks))
             when (notSid >= 0) (void (STArray.push (BcNot notSid) chunks))
             when (ifSid >= 0) (void (STArray.push (BcIf ifSid thenSid elseSid) chunks))
         STArray.unsafeFreeze chunks)

extractReqProps :: Array String -> Array Int -> Array Int -> Tuple (Array String) (Array Int)
extractReqProps ks sids reqs = ST.run do
  let m = Array.length ks
  outK <- STArray.new
  outS <- STArray.new
  ST.for 0 m \j ->
    when (unsafePartial (Array.unsafeIndex reqs j) == 1) do
      void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) outK)
      void (STArray.push (unsafePartial (Array.unsafeIndex sids j)) outS)
  fk <- STArray.unsafeFreeze outK
  fs <- STArray.unsafeFreeze outS
  pure (Tuple fk fs)

exactObjBcSize :: Array String -> Int
exactObjBcSize ks =
  4 + Array.length ks + Array.length (packObjectKeys ks)

tryBuildClosedShapes
  :: Array String
  -> Array Int
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Maybe (Array { kw :: Array Int, sids :: Array Int })
tryBuildClosedShapes ks sids reqs reqCount minP maxP reqObj =
  let
    m = Array.length ks
    opt = m - reqCount
  in if reqObj /= 1 || reqCount < 1 || opt < 2 || opt > 3 || not (allNonNegative sids) then Nothing
     else ST.run do
       optPosMut <- STArray.new
       ST.for 0 m \j ->
         when (unsafePartial (Array.unsafeIndex reqs j) == 0) do
           void (STArray.push j optPosMut)
       optPos <- STArray.unsafeFreeze optPosMut
       let nSub = 1 `shl` opt
       shapesMut <- STArray.new
       okRef <- STRef.new true
       ST.for 0 nSub \mask -> do
         ok <- STRef.read okRef
         when ok do
           subKsMut <- STArray.new
           subSidsMut <- STArray.new
           ST.for 0 m \j -> do
             let isReq = unsafePartial (Array.unsafeIndex reqs j) == 1
             let
               includeOpt =
                 if isReq then true
                 else
                   let
                     bit0 = unsafePartial (Array.unsafeIndex optPos 0) == j && (mask .&. 1) /= 0
                     bit1 = unsafePartial (Array.unsafeIndex optPos 1) == j && (mask .&. 2) /= 0
                     bit2 = opt >= 3 && unsafePartial (Array.unsafeIndex optPos 2) == j && (mask .&. 4) /= 0
                   in bit0 || bit1 || bit2
             when includeOpt do
               void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) subKsMut)
               void (STArray.push (unsafePartial (Array.unsafeIndex sids j)) subSidsMut)
           subKs <- STArray.unsafeFreeze subKsMut
           let subLen = Array.length subKs
           when ((minP < 0 || subLen >= minP) && (maxP < 0 || subLen <= maxP)) do
             let kw = packObjectKeys subKs
             if Array.length kw < 2 then
               void (STRef.write false okRef)
             else do
               subSids <- STArray.unsafeFreeze subSidsMut
               void (STArray.push { kw, sids: subSids } shapesMut)
       ok <- STRef.read okRef
       shapes <- STArray.unsafeFreeze shapesMut
       if ok && Array.length shapes > 0 then pure (Just shapes)
       else pure Nothing

closedObjBcSize :: Array String -> Array Int -> Array Int -> Int -> Int -> Int -> Int -> Int
closedObjBcSize ks sids reqs reqCount minP maxP reqObj =
  case tryBuildClosedShapes ks sids reqs reqCount minP maxP reqObj of
    Just shapes -> 2 + nextPow2AtLeast (Array.length shapes * 4) * 4
    Nothing ->
      let
        m = Array.length ks
        allKwLen = if m > 0 && allNonNegative sids then Array.length (packObjectKeys ks) else 0
        Tuple reqKs reqSids = extractReqProps ks sids reqs
        reqKwLen =
          if reqCount > 0 && reqCount < m && allNonNegative reqSids then
            Array.length (packObjectKeys reqKs)
          else 0
        reqCpcLen = if reqKwLen > 0 then Array.length reqSids else 0
      in 9 + m * 5 + allKwLen + reqKwLen + reqCpcLen

bcChunkSize :: BcChunk -> Int
bcChunkSize c = case c of
  BcRef _ -> 0
  BcType _ -> 2
  BcObjReqOnly _ ks -> 4 + Array.length ks * 3
  BcObjExact ks _ -> exactObjBcSize ks
  BcObjSimple ks sids reqs reqCount addMode minP maxP reqObj ->
    if addMode == -1 then closedObjBcSize ks sids reqs reqCount minP maxP reqObj
    else 8 + Array.length ks * 5
  BcObjMap _ _ _ _ _ patProps -> 7 + Array.length patProps * 3
  BcArrSimple _ _ _ _ _ _ -> 7
  BcArrTuple _ _ _ _ _ _ tItems -> 8 + Array.length tItems
  BcDepReq _ rks -> 7 + Array.length rks * 3
  BcDepSchema _ _ -> 6
  BcAnyOf ids -> 2 + Array.length ids
  BcOneOf ids -> 2 + Array.length ids
  BcNot _ -> 2
  BcIf _ _ _ -> 4

plannedGeneralSize :: Array BcChunk -> Int
plannedGeneralSize chunks =
  let n = Array.length chunks
  in if n == 0 then 1
     else if n == 1 then
       case unsafePartial (Array.unsafeIndex chunks 0) of
         BcRef _ -> 3
         c -> bcChunkSize c
     else
       go n 0 (2 + n)
  where
  go n i acc
    | i >= n = acc
    | otherwise = go n (i + 1) (acc + bcChunkSize (unsafePartial (Array.unsafeIndex chunks i)))

nodeBytecodeSize :: SchemaNode -> Int
nodeBytecodeSize nd = case nd of
  NObjectExact ks _ -> exactObjBcSize ks
  NObjectSimple ks sids reqs reqCount addMode minP maxP ->
    if addMode == -1 then closedObjBcSize ks sids reqs reqCount minP maxP 1
    else 8 + Array.length ks * 5
  NStringNoRegex _ _ -> 3
  NStringPattern _ _ _ _ -> 5
  NStringEnum mask _ _ -> 4 + (mask + 1) * 3
  NIntSimple _ _ _ _ _ -> 5
  NNumSimple _ _ -> 4
  NTypeMask _ -> 2
  NArraySimple _ _ _ _ -> 7
  NOneOfTagged _ mask _ _ -> 5 + (mask + 1) * 2
  NOneOfShape branchIds -> 2 + nextPow2AtLeast (Array.length branchIds * 4) * 4
  NConst (JString _ _ _ _) -> 5
  NConst JNull -> 3
  NConst (JBool _) -> 3
  NConst (JInt _) -> 3
  NConst _ -> 2
  NGeneral g ->
    case planGeneralChunks g of
      Nothing -> 2
      Just chunks -> plannedGeneralSize chunks
  NTrue -> 1
  NFalse -> 1
  NRef _ -> 1
  NPending -> 1

isNodeTrue :: Array SchemaNode -> Int -> Boolean
isNodeTrue nodes sid =
  if sid < 0 then false
  else case unsafePartial (Array.unsafeIndex nodes sid) of
    NTrue -> true
    _ -> false

type EmitEnv r =
  { opsMut :: STArray r Int
  , strMut :: STArray r String
  , rxMut :: STArray r CompiledRegex
  , rxOpsMut :: STArray r Int
  , opsBodyLen :: Int
  }

emitPackedRegex :: forall r. EmitEnv r -> CompiledRegex -> ST.ST r Int
emitPackedRegex env rx = do
  cur <- STArray.length env.rxOpsMut
  let baseOff = env.opsBodyLen + cur
  let packed = packRegexToIntsWithBase baseOff rx
  let plen = Array.length packed
  if plen == 0 then pure (-1)
  else do
    ST.for 0 plen \k ->
      void (STArray.push (unsafePartial (Array.unsafeIndex packed k)) env.rxOpsMut)
    pure baseOff

-- | Emit packed ASCII key signature `(sLen, sW0, sW1OrOff)` into `env.opsMut`:
-- | - empty string `""`: `(0, -2, -1)`
-- | - non-ASCII / NUL string: `(-1, -2, -1)`
-- | - 1..4 ASCII bytes: `(len, w0, 0)`
-- | - 5..8 ASCII bytes: `(len, w0, w1)` (inline!)
-- | - 9+ ASCII bytes: `(len, w0, extOff)` where `ops[extOff ..]` holds `w1, w2, ...`
emitKeyAsciiTriple :: forall r. EmitEnv r -> String -> ST.ST r Unit
emitKeyAsciiTriple env s = do
  let pw = packAsciiStringWords s
  let pwLen = Array.length pw
  if pwLen == 0 then do
    void (STArray.push (if s == "" then 0 else (-1)) env.opsMut)
    void (STArray.push (-2) env.opsMut)
    void (STArray.push (-1) env.opsMut)
  else do
    let len = CodeUnits.length s
    let w0 = unsafePartial (Array.unsafeIndex pw 0)
    void (STArray.push len env.opsMut)
    void (STArray.push w0 env.opsMut)
    if pwLen == 1 then
      void (STArray.push 0 env.opsMut)
    else if pwLen == 2 then
      void (STArray.push (unsafePartial (Array.unsafeIndex pw 1)) env.opsMut)
    else do
      cur <- STArray.length env.rxOpsMut
      ST.for 1 pwLen \k ->
        void (STArray.push (unsafePartial (Array.unsafeIndex pw k)) env.rxOpsMut)
      void (STArray.push (env.opsBodyLen + cur) env.opsMut)

emitStrAsciiTriple :: forall r. EmitEnv r -> String -> ST.ST r Unit
emitStrAsciiTriple env s = do
  let cpLen = countCodePoints s
  let w0 = computeStrW0 s cpLen
  let pw = packAsciiStringWords s
  let pwLen = Array.length pw
  void (STArray.push cpLen env.opsMut)
  void (STArray.push w0 env.opsMut)
  if pwLen == 0 then
    void (STArray.push (if cpLen == 0 then 0 else (-1)) env.opsMut)
  else if pwLen == 1 then
    void (STArray.push 0 env.opsMut)
  else if pwLen == 2 then
    void (STArray.push (unsafePartial (Array.unsafeIndex pw 1)) env.opsMut)
  else do
    cur <- STArray.length env.rxOpsMut
    ST.for 1 pwLen \k ->
      void (STArray.push (unsafePartial (Array.unsafeIndex pw k)) env.rxOpsMut)
    void (STArray.push (env.opsBodyLen + cur) env.opsMut)

insertShapeSlot
  :: forall r
   . STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST.ST r Unit
insertShapeSlot slKwLen slKwOff slM slCBase startSlot mask kwLen kwOff m cBase = do
  slotRef <- STRef.new startSlot
  doneRef <- STRef.new false
  ST.while
    (map not (STRef.read doneRef))
    ( do
        sl <- STRef.read slotRef
        cur <- unsafePeekST slKwLen sl
        if cur < 0 then do
          void (STArray.poke sl kwLen slKwLen)
          void (STArray.poke sl kwOff slKwOff)
          void (STArray.poke sl m slM)
          void (STArray.poke sl cBase slCBase)
          void (STRef.write true doneRef)
        else
          void (STRef.write ((sl + 1) .&. mask) slotRef)
    )

emitClosedObj
  :: forall r
   . EmitEnv r
  -> (Int -> Int)
  -> (Int -> Int)
  -> Array String
  -> Array Int
  -> Array Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST.ST r Unit
emitClosedObj env mapPropSid mapExactSid ks sids reqs reqCount minP maxP reqObj =
  case tryBuildClosedShapes ks sids reqs reqCount minP maxP reqObj of
    Just shapes -> do
      let nb = Array.length shapes
      let cap = nextPow2AtLeast (nb * 4)
      let mask = cap - 1
      slKwLen <- STArray.new
      slKwOff <- STArray.new
      slM <- STArray.new
      slCBase <- STArray.new
      ST.for 0 cap \_ -> do
        void (STArray.push (-1) slKwLen)
        void (STArray.push 0 slKwOff)
        void (STArray.push 0 slM)
        void (STArray.push 0 slCBase)
      ST.for 0 nb \bi -> do
        let sh = unsafePartial (Array.unsafeIndex shapes bi)
        let sm = Array.length sh.sids
        let kwLen = Array.length sh.kw
        cBaseCur <- STArray.length env.rxOpsMut
        let cBase = env.opsBodyLen + cBaseCur
        ST.for 0 sm \j ->
          void (STArray.push (mapExactSid (unsafePartial (Array.unsafeIndex sh.sids j))) env.rxOpsMut)
        kwCur <- STArray.length env.rxOpsMut
        let kwOff = env.opsBodyLen + kwCur
        ST.for 0 kwLen \j ->
          void (STArray.push (unsafePartial (Array.unsafeIndex sh.kw j)) env.rxOpsMut)
        let w0 = unsafePartial (Array.unsafeIndex sh.kw 0)
        let w1 = unsafePartial (Array.unsafeIndex sh.kw 1)
        let h0 = ((w0 * 31) + w1) .&. mask
        insertShapeSlot slKwLen slKwOff slM slCBase h0 mask kwLen kwOff sm cBase
      void (STArray.push opOneOfShape env.opsMut)
      void (STArray.push mask env.opsMut)
      ST.for 0 cap \si -> do
        a <- unsafePeekST slKwLen si
        b <- unsafePeekST slKwOff si
        c <- unsafePeekST slM si
        d <- unsafePeekST slCBase si
        void (STArray.push a env.opsMut)
        void (STArray.push b env.opsMut)
        void (STArray.push c env.opsMut)
        void (STArray.push d env.opsMut)
    Nothing -> do
      let m = Array.length ks
      kBase <- STArray.length env.strMut
      ST.for 0 m \j -> void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) env.strMut)
      let allKw = if m > 0 && allNonNegative sids then packObjectKeys ks else []
      let allKwLen = Array.length allKw
      let Tuple reqKs reqSids = extractReqProps ks sids reqs
      let reqKw = if reqCount > 0 && reqCount < m && allNonNegative reqSids then packObjectKeys reqKs else []
      let reqKwLen = Array.length reqKw
      void (STArray.push opObjClosed env.opsMut)
      void (STArray.push m env.opsMut)
      void (STArray.push reqCount env.opsMut)
      void (STArray.push minP env.opsMut)
      void (STArray.push maxP env.opsMut)
      void (STArray.push kBase env.opsMut)
      void (STArray.push reqObj env.opsMut)
      void (STArray.push allKwLen env.opsMut)
      void (STArray.push reqKwLen env.opsMut)
      ST.for 0 m \j -> do
        void (STArray.push (mapPropSid (unsafePartial (Array.unsafeIndex sids j))) env.opsMut)
        void (STArray.push (unsafePartial (Array.unsafeIndex reqs j)) env.opsMut)
        emitKeyAsciiTriple env (unsafePartial (Array.unsafeIndex ks j))
      ST.for 0 allKwLen \j ->
        void (STArray.push (unsafePartial (Array.unsafeIndex allKw j)) env.opsMut)
      ST.for 0 reqKwLen \j ->
        void (STArray.push (unsafePartial (Array.unsafeIndex reqKw j)) env.opsMut)
      when (reqKwLen > 0) do
        let rn = Array.length reqSids
        ST.for 0 rn \j ->
          void (STArray.push (mapExactSid (unsafePartial (Array.unsafeIndex reqSids j))) env.opsMut)

emitBcChunk
  :: forall r
   . Array SchemaNode
  -> Array Int
  -> EmitEnv r
  -> BcChunk
  -> ST.ST r Unit
emitBcChunk nodes nodePcs env chunk =
  let
    opsMut = env.opsMut
    strMut = env.strMut
    rxMut = env.rxMut
    mapId sid = if sid < 0 then sid else unsafePartial (Array.unsafeIndex nodePcs sid)
    mapPropSid sid =
      if sid < 0 then -1
      else if isNodeTrue nodes sid then -2
      else unsafePartial (Array.unsafeIndex nodePcs sid)
    mapExactSid sid =
      if sid < 0 || isNodeTrue nodes sid then -1
      else unsafePartial (Array.unsafeIndex nodePcs sid)
  in case chunk of
       BcRef _ -> pure unit
       BcType mask -> do
         void (STArray.push opTypeMask opsMut)
         void (STArray.push mask opsMut)
       BcObjReqOnly reqObj ks -> do
         let m = Array.length ks
         kBase <- STArray.length strMut
         ST.for 0 m \j -> void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) strMut)
         void (STArray.push opObjReqOnly opsMut)
         void (STArray.push reqObj opsMut)
         void (STArray.push m opsMut)
         void (STArray.push kBase opsMut)
         ST.for 0 m \j -> emitKeyAsciiTriple env (unsafePartial (Array.unsafeIndex ks j))
       BcObjExact ks sids -> do
         let m = Array.length ks
         let kw = packObjectKeys ks
         let kwLen = Array.length kw
         kBase <- STArray.length strMut
         ST.for 0 m \j -> void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) strMut)
         void (STArray.push opObjExact opsMut)
         void (STArray.push m opsMut)
         void (STArray.push kBase opsMut)
         void (STArray.push kwLen opsMut)
         ST.for 0 m \j ->
           void (STArray.push (mapExactSid (unsafePartial (Array.unsafeIndex sids j))) opsMut)
         ST.for 0 kwLen \j ->
           void (STArray.push (unsafePartial (Array.unsafeIndex kw j)) opsMut)
       BcObjSimple ks sids reqs reqCount addMode minP maxP reqObj -> do
         if addMode == -1 then
           emitClosedObj env mapPropSid mapExactSid ks sids reqs reqCount minP maxP reqObj
         else do
           let m = Array.length ks
           kBase <- STArray.length strMut
           ST.for 0 m \j -> void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) strMut)
           void (STArray.push opObjSimple opsMut)
           void (STArray.push m opsMut)
           void (STArray.push reqCount opsMut)
           void (STArray.push (mapId addMode) opsMut)
           void (STArray.push minP opsMut)
           void (STArray.push maxP opsMut)
           void (STArray.push kBase opsMut)
           void (STArray.push reqObj opsMut)
           ST.for 0 m \j -> do
             void (STArray.push (mapPropSid (unsafePartial (Array.unsafeIndex sids j))) opsMut)
             void (STArray.push (unsafePartial (Array.unsafeIndex reqs j)) opsMut)
             emitKeyAsciiTriple env (unsafePartial (Array.unsafeIndex ks j))
       BcObjMap reqObj minP maxP propNamesSid addMode patProps -> do
         let np = Array.length patProps
         void (STArray.push opObjMap opsMut)
         void (STArray.push reqObj opsMut)
         void (STArray.push minP opsMut)
         void (STArray.push maxP opsMut)
         void (STArray.push (mapId propNamesSid) opsMut)
         void (STArray.push (mapId addMode) opsMut)
         void (STArray.push np opsMut)
         ST.for 0 np \pi ->
           case unsafePartial (Array.unsafeIndex patProps pi) of
             PatProp rx _ valSid -> do
               rxIdx <- STArray.length rxMut
               void (STArray.push rx rxMut)
               rxOff <- emitPackedRegex env rx
               void (STArray.push rxIdx opsMut)
               void (STArray.push rxOff opsMut)
               void (STArray.push (mapId valSid) opsMut)
       BcArrSimple itemSid minI maxI uniq containsSid reqArr -> do
         void (STArray.push opArrSimple opsMut)
         void (STArray.push (mapId itemSid) opsMut)
         void (STArray.push minI opsMut)
         void (STArray.push maxI opsMut)
         void (STArray.push (if uniq then 1 else 0) opsMut)
         void (STArray.push (mapId containsSid) opsMut)
         void (STArray.push reqArr opsMut)
       BcArrTuple reqArr minI maxI uniq addMode containsSid tItems -> do
         let tl = Array.length tItems
         void (STArray.push opArrTuple opsMut)
         void (STArray.push reqArr opsMut)
         void (STArray.push minI opsMut)
         void (STArray.push maxI opsMut)
         void (STArray.push (if uniq then 1 else 0) opsMut)
         void (STArray.push (mapId addMode) opsMut)
         void (STArray.push (mapId containsSid) opsMut)
         void (STArray.push tl opsMut)
         ST.for 0 tl \ti ->
           void (STArray.push (mapId (unsafePartial (Array.unsafeIndex tItems ti))) opsMut)
       BcDepReq k rks -> do
         kIdx <- STArray.length strMut
         void (STArray.push k strMut)
         rBase <- STArray.length strMut
         let nr = Array.length rks
         ST.for 0 nr \j -> void (STArray.push (unsafePartial (Array.unsafeIndex rks j)) strMut)
         void (STArray.push opDepRequired opsMut)
         void (STArray.push kIdx opsMut)
         void (STArray.push nr opsMut)
         void (STArray.push rBase opsMut)
         emitKeyAsciiTriple env k
         ST.for 0 nr \j -> emitKeyAsciiTriple env (unsafePartial (Array.unsafeIndex rks j))
       BcDepSchema k sid -> do
         kIdx <- STArray.length strMut
         void (STArray.push k strMut)
         void (STArray.push opDepSchema opsMut)
         void (STArray.push kIdx opsMut)
         void (STArray.push (mapId sid) opsMut)
         emitKeyAsciiTriple env k
       BcAnyOf ids -> do
         let k = Array.length ids
         void (STArray.push opAnyOf opsMut)
         void (STArray.push k opsMut)
         ST.for 0 k \j -> void (STArray.push (mapId (unsafePartial (Array.unsafeIndex ids j))) opsMut)
       BcOneOf ids -> do
         let k = Array.length ids
         void (STArray.push opOneOf opsMut)
         void (STArray.push k opsMut)
         ST.for 0 k \j -> void (STArray.push (mapId (unsafePartial (Array.unsafeIndex ids j))) opsMut)
       BcNot sid -> do
         void (STArray.push opNot opsMut)
         void (STArray.push (mapId sid) opsMut)
       BcIf ifSid thenSid elseSid -> do
         void (STArray.push opIfThenElse opsMut)
         void (STArray.push (mapId ifSid) opsMut)
         void (STArray.push (mapId thenSid) opsMut)
         void (STArray.push (mapId elseSid) opsMut)

assembleBytecode :: Array SchemaNode -> Int -> CompiledSchema
assembleBytecode nodes rootId =
  let
    assembled = assembleBytecodeRaw nodes
    rootPc = unsafePartial (Array.unsafeIndex assembled.nodePcs rootId)
    rootOp = unsafePartial (Array.unsafeIndex assembled.ops rootPc)
  in CompiledSchema
       { ops: assembled.ops
       , strPool: assembled.strPool
       , pools: assembled.pools
       , rootPc
       , rootOp
       , errorNodes: nodes
       , errorRoot: rootId
       }

assembleBytecodeRaw
  :: Array SchemaNode
  -> { ops :: Array Int, strPool :: Array String, pools :: VmPools, nodePcs :: Array Int }
assembleBytecodeRaw nodes = ST.run do
  let nNodes = Array.length nodes
  -- Pass 1: compute exact PC offset of every node in `ops`
  nodePcsMut <- STArray.new
  pcRef <- STRef.new 0
  ST.for 0 nNodes \i -> do
    curPc <- STRef.read pcRef
    void (STArray.push curPc nodePcsMut)
    let sz = nodeBytecodeSize (unsafePartial (Array.unsafeIndex nodes i))
    void (STRef.write (curPc + sz) pcRef)
  nodePcs <- STArray.unsafeFreeze nodePcsMut
  opsBodyLen <- STRef.read pcRef

  -- Pass 2: emit flat `ops` and constant pools
  opsMut <- STArray.new
  strMut <- STArray.new
  numMut <- STArray.new
  rxMut <- STArray.new
  rxOpsMut <- STArray.new
  valMut <- STArray.new
  genMut <- STArray.new
  let emitEnv = { opsMut, strMut, rxMut, rxOpsMut, opsBodyLen }

  let
    mapId :: Int -> Int
    mapId sid = if sid < 0 then sid else unsafePartial (Array.unsafeIndex nodePcs sid)
    mapPropSid :: Int -> Int
    mapPropSid sid =
      if sid < 0 then -1
      else if isNodeTrue nodes sid then -2
      else unsafePartial (Array.unsafeIndex nodePcs sid)
    mapExactSid :: Int -> Int
    mapExactSid sid =
      if sid < 0 || isNodeTrue nodes sid then -1
      else unsafePartial (Array.unsafeIndex nodePcs sid)

  ST.for 0 nNodes \i ->
    case unsafePartial (Array.unsafeIndex nodes i) of
      NObjectExact ks sids -> do
        let m = Array.length ks
        let kw = packObjectKeys ks
        let kwLen = Array.length kw
        kBase <- STArray.length strMut
        ST.for 0 m \j -> void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) strMut)
        void (STArray.push opObjExact opsMut)
        void (STArray.push m opsMut)
        void (STArray.push kBase opsMut)
        void (STArray.push kwLen opsMut)
        ST.for 0 m \j ->
          void (STArray.push (mapExactSid (unsafePartial (Array.unsafeIndex sids j))) opsMut)
        ST.for 0 kwLen \j ->
          void (STArray.push (unsafePartial (Array.unsafeIndex kw j)) opsMut)
      NObjectSimple ks sids reqs reqCount addMode minP maxP -> do
        if addMode == -1 then
          emitClosedObj emitEnv mapPropSid mapExactSid ks sids reqs reqCount minP maxP 1
        else do
          let m = Array.length ks
          kBase <- STArray.length strMut
          ST.for 0 m \j -> void (STArray.push (unsafePartial (Array.unsafeIndex ks j)) strMut)
          void (STArray.push opObjSimple opsMut)
          void (STArray.push m opsMut)
          void (STArray.push reqCount opsMut)
          void (STArray.push (mapId addMode) opsMut)
          void (STArray.push minP opsMut)
          void (STArray.push maxP opsMut)
          void (STArray.push kBase opsMut)
          void (STArray.push 1 opsMut)
          ST.for 0 m \j -> do
            void (STArray.push (mapPropSid (unsafePartial (Array.unsafeIndex sids j))) opsMut)
            void (STArray.push (unsafePartial (Array.unsafeIndex reqs j)) opsMut)
            emitKeyAsciiTriple emitEnv (unsafePartial (Array.unsafeIndex ks j))
      NStringNoRegex minL maxL -> do
        void (STArray.push opStrLen opsMut)
        void (STArray.push minL opsMut)
        void (STArray.push maxL opsMut)
      NStringPattern minL maxL rx _ -> do
        rxIdx <- STArray.length rxMut
        void (STArray.push rx rxMut)
        rxOff <- emitPackedRegex emitEnv rx
        let Tuple rMin rMax = regexLenBounds rx
        let effMin = if rMin > minL then rMin else minL
        let effMax = if maxL < 0 then rMax else if rMax < 0 then maxL else min maxL rMax
        void (STArray.push opStrPat opsMut)
        void (STArray.push effMin opsMut)
        void (STArray.push effMax opsMut)
        void (STArray.push rxIdx opsMut)
        void (STArray.push rxOff opsMut)
      NStringEnum mask slots occ -> do
        let cap = mask + 1
        strBase <- STArray.length strMut
        ST.for 0 cap \j -> void (STArray.push (unsafePartial (Array.unsafeIndex slots j)) strMut)
        occBase <- map (\l -> l + 4) (STArray.length opsMut)
        void (STArray.push opStrEnum opsMut)
        void (STArray.push mask opsMut)
        void (STArray.push strBase opsMut)
        void (STArray.push occBase opsMut)
        ST.for 0 cap \j -> do
          if unsafePartial (Array.unsafeIndex occ j) == 0 then do
            void (STArray.push (-1) opsMut)
            void (STArray.push 0 opsMut)
            void (STArray.push 0 opsMut)
          else
            emitStrAsciiTriple emitEnv (unsafePartial (Array.unsafeIndex slots j))
      NIntSimple hasMin minI hasMax maxI multI -> do
        let
          f =
            (if hasMin then 1 else 0)
              .|. (if hasMax then 2 else 0)
              .|. (if multI /= 0 then 4 else 0)
        void (STArray.push opIntSimple opsMut)
        void (STArray.push f opsMut)
        void (STArray.push minI opsMut)
        void (STArray.push maxI opsMut)
        void (STArray.push multI opsMut)
      NNumSimple isIntOnly numSpec -> do
        numBase <- STArray.length numMut
        case numSpec of
          NoNumSpec -> do
            void (STArray.push (-Number.infinity) numMut)
            void (STArray.push (-Number.infinity) numMut)
            void (STArray.push Number.infinity numMut)
            void (STArray.push Number.infinity numMut)
            void (STArray.push 0.0 numMut)
            void (STArray.push opNumSimple opsMut)
            void (STArray.push (if isIntOnly then 1 else 0) opsMut)
            void (STArray.push 0 opsMut)
            void (STArray.push numBase opsMut)
          NumSpec hasMin minV hasExclMin exclMinV hasMax maxV hasExclMax exclMaxV hasMult multV multI -> do
            let
              f =
                (if isIntOnly then 1 else 0)
                  .|. (if hasMin then 2 else 0)
                  .|. (if hasExclMin then 4 else 0)
                  .|. (if hasMax then 8 else 0)
                  .|. (if hasExclMax then 16 else 0)
                  .|. (if hasMult then 32 else 0)
            void (STArray.push (if hasMin then minV else -Number.infinity) numMut)
            void (STArray.push (if hasExclMin then exclMinV else -Number.infinity) numMut)
            void (STArray.push (if hasMax then maxV else Number.infinity) numMut)
            void (STArray.push (if hasExclMax then exclMaxV else Number.infinity) numMut)
            void (STArray.push multV numMut)
            void (STArray.push opNumSimple opsMut)
            void (STArray.push f opsMut)
            void (STArray.push multI opsMut)
            void (STArray.push numBase opsMut)
      NTypeMask mask -> do
        void (STArray.push opTypeMask opsMut)
        void (STArray.push mask opsMut)
      NArraySimple itemSid minI maxI uniq -> do
        void (STArray.push opArrSimple opsMut)
        void (STArray.push (mapId itemSid) opsMut)
        void (STArray.push minI opsMut)
        void (STArray.push maxI opsMut)
        void (STArray.push (if uniq then 1 else 0) opsMut)
        void (STArray.push (-1) opsMut)
        void (STArray.push 1 opsMut)
      NOneOfTagged discKey mask tagSlots branchSlots -> do
        let cap = mask + 1
        discIdx <- STArray.length strMut
        void (STArray.push discKey strMut)
        tagBase <- STArray.length strMut
        ST.for 0 cap \j -> void (STArray.push (unsafePartial (Array.unsafeIndex tagSlots j)) strMut)
        branchBase <- map (\l -> l + 5) (STArray.length opsMut)
        void (STArray.push opOneOfTagged opsMut)
        void (STArray.push discIdx opsMut)
        void (STArray.push mask opsMut)
        void (STArray.push tagBase opsMut)
        void (STArray.push branchBase opsMut)
        ST.for 0 cap \j -> do
          let bid = mapId (unsafePartial (Array.unsafeIndex branchSlots j))
          void (STArray.push bid opsMut)
          if bid < 0 then
            void (STArray.push (-1) opsMut)
          else do
            let t = unsafePartial (Array.unsafeIndex tagSlots j)
            let cpLen = countCodePoints t
            let w0 = computeStrW0 t cpLen
            void (STArray.push (if cpLen <= 4 && w0 > 0 then w0 else -2) opsMut)
      NOneOfShape branchIds -> do
        let nb = Array.length branchIds
        let cap = nextPow2AtLeast (nb * 4)
        let mask = cap - 1
        slKwLen <- STArray.new
        slKwOff <- STArray.new
        slM <- STArray.new
        slCBase <- STArray.new
        ST.for 0 cap \_ -> do
          void (STArray.push (-1) slKwLen)
          void (STArray.push 0 slKwOff)
          void (STArray.push 0 slM)
          void (STArray.push 0 slCBase)
        ST.for 0 nb \bi -> do
          let bid = unsafePartial (Array.unsafeIndex branchIds bi)
          case unsafePartial (Array.unsafeIndex nodes bid) of
            NObjectExact ks _ -> do
              let m = Array.length ks
              let kw = packObjectKeys ks
              let kwLen = Array.length kw
              let bidPc = mapId bid
              let cBase = bidPc + 4
              let kwOff = bidPc + 4 + m
              let w0 = unsafePartial (Array.unsafeIndex kw 0)
              let w1 = unsafePartial (Array.unsafeIndex kw 1)
              let h0 = ((w0 * 31) + w1) .&. mask
              insertShapeSlot slKwLen slKwOff slM slCBase h0 mask kwLen kwOff m cBase
            _ -> pure unit
        void (STArray.push opOneOfShape opsMut)
        void (STArray.push mask opsMut)
        ST.for 0 cap \si -> do
          a <- unsafePeekST slKwLen si
          b <- unsafePeekST slKwOff si
          c <- unsafePeekST slM si
          d <- unsafePeekST slCBase si
          void (STArray.push a opsMut)
          void (STArray.push b opsMut)
          void (STArray.push c opsMut)
          void (STArray.push d opsMut)
      NConst (JString s _ _ _) -> do
        sIdx <- STArray.length strMut
        void (STArray.push s strMut)
        void (STArray.push opStrConst opsMut)
        void (STArray.push sIdx opsMut)
        emitStrAsciiTriple emitEnv s
      NConst JNull -> do
        void (STArray.push opPrimConst opsMut)
        void (STArray.push 0 opsMut)
        void (STArray.push 0 opsMut)
      NConst (JBool b) -> do
        void (STArray.push opPrimConst opsMut)
        void (STArray.push 1 opsMut)
        void (STArray.push (if b then 1 else 0) opsMut)
      NConst (JInt n) -> do
        void (STArray.push opPrimConst opsMut)
        void (STArray.push 2 opsMut)
        void (STArray.push n opsMut)
      NConst v -> do
        vIdx <- STArray.length valMut
        void (STArray.push v valMut)
        void (STArray.push opConst opsMut)
        void (STArray.push vIdx opsMut)
      NGeneral g ->
        case planGeneralChunks g of
          Nothing -> do
            gIdx <- STArray.length genMut
            void (STArray.push (translateGeneral mapId g) genMut)
            void (STArray.push opGeneral opsMut)
            void (STArray.push gIdx opsMut)
          Just chunks -> do
            let k = Array.length chunks
            if k == 0 then
              void (STArray.push opTrue opsMut)
            else if k == 1 then
              case unsafePartial (Array.unsafeIndex chunks 0) of
                BcRef sid -> do
                  void (STArray.push opAllOf opsMut)
                  void (STArray.push 1 opsMut)
                  void (STArray.push (mapId sid) opsMut)
                c -> emitBcChunk nodes nodePcs emitEnv c
            else do
              basePc <- STArray.length opsMut
              void (STArray.push opAllOf opsMut)
              void (STArray.push k opsMut)
              nextPcRef <- STRef.new (basePc + 2 + k)
              ST.for 0 k \ci ->
                case unsafePartial (Array.unsafeIndex chunks ci) of
                  BcRef sid -> void (STArray.push (mapId sid) opsMut)
                  c -> do
                    subPc <- STRef.read nextPcRef
                    void (STArray.push subPc opsMut)
                    void (STRef.write (subPc + bcChunkSize c) nextPcRef)
              ST.for 0 k \ci ->
                emitBcChunk nodes nodePcs emitEnv (unsafePartial (Array.unsafeIndex chunks ci))
      NTrue -> void (STArray.push opTrue opsMut)
      NFalse -> void (STArray.push opFalse opsMut)
      NRef _ -> void (STArray.push opTrue opsMut)
      NPending -> void (STArray.push opTrue opsMut)

  rxLen <- STArray.length rxOpsMut
  ST.for 0 rxLen \k -> do
    v <- unsafePeekST rxOpsMut k
    void (STArray.push v opsMut)

  ops <- STArray.unsafeFreeze opsMut
  strPool <- STArray.unsafeFreeze strMut
  numPool <- STArray.unsafeFreeze numMut
  rxPool <- STArray.unsafeFreeze rxMut
  valPool <- STArray.unsafeFreeze valMut
  genPool <- STArray.unsafeFreeze genMut
  pure { ops, strPool, pools: { strPool, numPool, rxPool, valPool, genPool }, nodePcs }

translateGeneral :: (Int -> Int) -> GeneralSchema -> GeneralSchema
translateGeneral mapId (GeneralSchema flags refNode typeMask ceSpec numSpec strSpec arrSpec objSpec combSpec) =
  GeneralSchema
    flags
    (mapId refNode)
    typeMask
    ceSpec
    numSpec
    strSpec
    (translateArr mapId arrSpec)
    (translateObj mapId objSpec)
    (translateComb mapId combSpec)

translateArr :: (Int -> Int) -> ArrSpec -> ArrSpec
translateArr _ NoArrSpec = NoArrSpec
translateArr mapId (ArrSpec minI maxI uniq itemsSid hasTuple tupleItems addMode containsSid) =
  ArrSpec minI maxI uniq (mapId itemsSid) hasTuple (map mapId tupleItems) (mapId addMode) (mapId containsSid)

translateObj :: (Int -> Int) -> ObjSpec -> ObjSpec
translateObj _ NoObjSpec = NoObjSpec
translateObj mapId (ObjSpec minP maxP (PropTable ks sids reqs rc) addMode patProps propNamesSid deps) =
  ObjSpec
    minP
    maxP
    (PropTable ks (map mapId sids) reqs rc)
    (mapId addMode)
    (map (\(PatProp rx p sid) -> PatProp rx p (mapId sid)) patProps)
    (mapId propNamesSid)
    (map translateDep deps)
  where
  translateDep (DepKeys k rks) = DepKeys k rks
  translateDep (DepSchema k sid) = DepSchema k (mapId sid)

translateComb :: (Int -> Int) -> CombSpec -> CombSpec
translateComb _ NoCombSpec = NoCombSpec
translateComb mapId (CombSpec allOf anyOf oneOf notSid ifSid thenSid elseSid) =
  CombSpec (map mapId allOf) (map mapId anyOf) (map mapId oneOf) (mapId notSid) (mapId ifSid) (mapId thenSid) (mapId elseSid)

-- ============================================================================
-- Anchor Collection & Reference Resolution
-- ============================================================================

collectIdAnchors :: JValue -> Array (Tuple String JValue)
collectIdAnchors root = ST.run do
  out <- STArray.new
  walk out root
  STArray.unsafeFreeze out
  where
  walk :: forall r. STArray r (Tuple String JValue) -> JValue -> ST.ST r Unit
  walk out val = case val of
    JObject ks vs _ -> do
      case lookupKey "$id" ks vs of
        Just (JString idStr _ _ _) ->
          when (CodeUnits.take 1 idStr == "#" && idStr /= "#" && CodeUnits.take 2 idStr /= "#/") do
            void (STArray.push (Tuple idStr val) out)
        _ -> pure unit
      let n = Array.length vs
      ST.for 0 n \i ->
        walk out (unsafePartial (Array.unsafeIndex vs i))
    JArray xs -> do
      let n = Array.length xs
      ST.for 0 n \i ->
        walk out (unsafePartial (Array.unsafeIndex xs i))
    _ -> pure unit

resolveRefNodes :: forall r. STArray r SchemaNode -> ST.ST r Unit
resolveRefNodes nodes = do
  n <- STArray.length nodes
  ST.for 0 n \i -> do
    node <- unsafePeekST nodes i
    case node of
      NRef target -> do
        resolved <- followRef nodes target 0
        void (STArray.poke i resolved nodes)
      _ -> pure unit
  where
  followRef :: forall r'. STArray r' SchemaNode -> Int -> Int -> ST.ST r' SchemaNode
  followRef arr idx depth
    | depth > 64 = pure NTrue
    | otherwise = do
        nd <- unsafePeekST arr idx
        case nd of
          NRef nxt -> followRef arr nxt (depth + 1)
          other -> pure other

setErr :: forall r. CompileEnv r -> String -> ST.ST r Unit
setErr env msg = do
  cur <- STRef.read env.errRef
  case cur of
    Nothing -> void (STRef.write (Just msg) env.errRef)
    Just _ -> pure unit

pushNode :: forall r. CompileEnv r -> SchemaNode -> ST.ST r Int
pushNode env node = do
  idx <- STArray.length env.nodes
  void (STArray.push node env.nodes)
  pure idx

compileSub :: forall r. CompileEnv r -> JValue -> ST.ST r Int
compileSub env jv =
  case jv of
    JObject ks vs _ ->
      case lookupKey "$ref" ks vs of
        Just (JString refStr _ _ _) | not (hasSiblingValidationKeywords ks) ->
          compileRef env refStr
        _ -> do
          nd <- compileNode env jv
          pushNode env nd
    _ -> do
      nd <- compileNode env jv
      pushNode env nd

compileRef :: forall r. CompileEnv r -> String -> ST.ST r Int
compileRef env rawRef = do
  let ptr = if rawRef == "" then "#" else rawRef
  mCached <- lookupMemo env.memo ptr
  case mCached of
    Just idx -> pure idx
    Nothing ->
      case resolvePointer env.rootJson env.anchors ptr of
        Left err -> do
          setErr env err
          pure 0
        Right targetJson -> do
          slotId <- pushNode env NPending
          void (STArray.push (Tuple ptr slotId) env.memo)
          case targetJson of
            JObject ks vs _ ->
              case lookupKey "$ref" ks vs of
                Just (JString innerRef _ _ _) | not (hasSiblingValidationKeywords ks) -> do
                  innerId <- compileRef env innerRef
                  void (STArray.poke slotId (NRef innerId) env.nodes)
                  pure slotId
                _ -> do
                  compiled <- compileNode env targetJson
                  void (STArray.poke slotId compiled env.nodes)
                  pure slotId
            _ -> do
              compiled <- compileNode env targetJson
              void (STArray.poke slotId compiled env.nodes)
              pure slotId

lookupMemo :: forall r. STArray r (Tuple String Int) -> String -> ST.ST r (Maybe Int)
lookupMemo arr target = do
  n <- STArray.length arr
  foundRef <- STRef.new (-1)
  iRef <- STRef.new 0
  ST.while
    ( do
        f <- STRef.read foundRef
        i <- STRef.read iRef
        pure (f < 0 && i < n)
    )
    ( do
        i <- STRef.read iRef
        Tuple k v <- unsafePeekST arr i
        if k == target then
          void (STRef.write v foundRef)
        else
          void (STRef.write (i + 1) iRef)
    )
  f <- STRef.read foundRef
  pure (if f < 0 then Nothing else Just f)

hasSiblingValidationKeywords :: Array String -> Boolean
hasSiblingValidationKeywords ks = go 0
  where
  n = Array.length ks
  go i
    | i >= n = false
    | isValidationKeyword (unsafePartial (Array.unsafeIndex ks i)) = true
    | otherwise = go (i + 1)

isValidationKeyword :: String -> Boolean
isValidationKeyword = case _ of
  "type" -> true
  "const" -> true
  "enum" -> true
  "minimum" -> true
  "maximum" -> true
  "exclusiveMinimum" -> true
  "exclusiveMaximum" -> true
  "multipleOf" -> true
  "minLength" -> true
  "maxLength" -> true
  "pattern" -> true
  "items" -> true
  "additionalItems" -> true
  "minItems" -> true
  "maxItems" -> true
  "uniqueItems" -> true
  "contains" -> true
  "properties" -> true
  "required" -> true
  "additionalProperties" -> true
  "patternProperties" -> true
  "minProperties" -> true
  "maxProperties" -> true
  "propertyNames" -> true
  "dependencies" -> true
  "allOf" -> true
  "anyOf" -> true
  "oneOf" -> true
  "not" -> true
  "if" -> true
  _ -> false

-- ============================================================================
-- JSON Pointer (RFC 6901) + URI percent-decoding resolver
-- ============================================================================

resolvePointer :: JValue -> Array (Tuple String JValue) -> String -> Either String JValue
resolvePointer root anchors ptr
  | ptr == "" || ptr == "#" = Right root
  | CodeUnits.take 2 ptr == "#/" =
      let segs = splitSlash (CodeUnits.drop 2 ptr)
      in walkPointer root segs 0
  | CodeUnits.take 1 ptr == "#" =
      case findAnchor anchors ptr of
        Just target -> Right target
        Nothing -> Left ("Unresolved $ref anchor: " <> ptr)
  | otherwise = Left ("Unsupported external $ref: " <> ptr)

findAnchor :: Array (Tuple String JValue) -> String -> Maybe JValue
findAnchor anchors target = go 0
  where
  n = Array.length anchors
  go i
    | i >= n = Nothing
    | otherwise =
        let Tuple k v = unsafePartial (Array.unsafeIndex anchors i)
        in if k == target then Just v else go (i + 1)

splitSlash :: String -> Array String
splitSlash s = ST.run do
  let cps = CodePoints.toCodePointArray s
  let n = Array.length cps
  out <- STArray.new
  startRef <- STRef.new 0
  ST.for 0 n \i -> do
    let c = fromEnum (unsafePartial (Array.unsafeIndex cps i))
    when (c == 0x2F) do
      st <- STRef.read startRef
      void (STArray.push (CodePoints.fromCodePointArray (Array.slice st i cps)) out)
      void (STRef.write (i + 1) startRef)
  st <- STRef.read startRef
  void (STArray.push (CodePoints.fromCodePointArray (Array.slice st n cps)) out)
  STArray.unsafeFreeze out

walkPointer :: JValue -> Array String -> Int -> Either String JValue
walkPointer cur segs i
  | i >= Array.length segs = Right cur
  | otherwise =
      let rawSeg = unsafePartial (Array.unsafeIndex segs i)
      in let key = unescapeJsonPointer (percentDecode rawSeg)
         in case cur of
              JObject ks vs _ ->
                case lookupKey key ks vs of
                  Just nxt -> walkPointer nxt segs (i + 1)
                  Nothing -> Left ("Unresolved $ref segment: " <> key)
              JArray xs ->
                case parseNonNegInt key of
                  Just idx ->
                    case Array.index xs idx of
                      Just nxt -> walkPointer nxt segs (i + 1)
                      Nothing -> Left ("$ref array index out of bounds: " <> key)
                  Nothing -> Left ("$ref invalid array index: " <> key)
              _ -> Left ("$ref cannot traverse primitive at: " <> key)

parseNonNegInt :: String -> Maybe Int
parseNonNegInt s =
  let
    cps = CodePoints.toCodePointArray s
    n = Array.length cps
  in if n == 0 then Nothing
     else go cps n 0 0
  where
  go cps n i acc
    | i >= n = Just acc
    | otherwise =
        let c = fromEnum (unsafePartial (Array.unsafeIndex cps i))
        in if c >= 0x30 && c <= 0x39 then go cps n (i + 1) (acc * 10 + (c - 0x30))
           else Nothing

unescapeJsonPointer :: String -> String
unescapeJsonPointer s =
  let
    cps = CodePoints.toCodePointArray s
    n = Array.length cps
  in ST.run do
       out <- STArray.new
       iRef <- STRef.new 0
       ST.while
         (map (\i -> i < n) (STRef.read iRef))
         ( do
             i <- STRef.read iRef
             let cp = unsafePartial (Array.unsafeIndex cps i)
             if fromEnum cp == 0x7E && i + 1 < n then do
               let nxt = fromEnum (unsafePartial (Array.unsafeIndex cps (i + 1)))
               if nxt == 0x31 then do
                 void (STArray.push (codePointFromInt 0x2F) out)
                 void (STRef.write (i + 2) iRef)
               else if nxt == 0x30 then do
                 void (STArray.push (codePointFromInt 0x7E) out)
                 void (STRef.write (i + 2) iRef)
               else do
                 void (STArray.push cp out)
                 void (STRef.write (i + 1) iRef)
             else do
               void (STArray.push cp out)
               void (STRef.write (i + 1) iRef)
         )
       frozen <- STArray.unsafeFreeze out
       pure (CodePoints.fromCodePointArray frozen)

percentDecode :: String -> String
percentDecode s =
  let
    cps = CodePoints.toCodePointArray s
    n = Array.length cps
  in ST.run do
       out <- STArray.new
       iRef <- STRef.new 0
       ST.while
         (map (\i -> i < n) (STRef.read iRef))
         ( do
             i <- STRef.read iRef
             let cp = unsafePartial (Array.unsafeIndex cps i)
             if fromEnum cp == 0x25 && i + 2 < n then do
               let h1 = hexNib (fromEnum (unsafePartial (Array.unsafeIndex cps (i + 1))))
               let h2 = hexNib (fromEnum (unsafePartial (Array.unsafeIndex cps (i + 2))))
               if h1 >= 0 && h2 >= 0 then do
                 void (STArray.push (codePointFromInt (h1 * 16 + h2)) out)
                 void (STRef.write (i + 3) iRef)
               else do
                 void (STArray.push cp out)
                 void (STRef.write (i + 1) iRef)
             else do
               void (STArray.push cp out)
               void (STRef.write (i + 1) iRef)
         )
       frozen <- STArray.unsafeFreeze out
       pure (CodePoints.fromCodePointArray frozen)

hexNib :: Int -> Int
hexNib c
  | c >= 0x30 && c <= 0x39 = c - 0x30
  | c >= 0x61 && c <= 0x66 = c - 0x57
  | c >= 0x41 && c <= 0x46 = c - 0x37
  | otherwise = -1

codePointFromInt :: Int -> CodePoint
codePointFromInt n = fromMaybe (CodePoints.codePointFromChar '?') (toEnum n)

-- ============================================================================
-- O(1) Compile-Time Open-Addressed String Hash Table Builders
-- ============================================================================

nextPow2AtLeast :: Int -> Int
nextPow2AtLeast target = go 8
  where
  go cap
    | cap >= target = cap
    | otherwise = go (cap * 2)

stringSlotHash :: String -> Int -> Int
stringSlotHash s mask =
  let cpLen = countCodePoints s
  in if cpLen == 0 then 0
     else
       let w0 = computeStrW0 s cpLen
       in ((cpLen * 31) + w0 + (w0 `zshr` 8)) .&. mask

buildStringEnumNode :: Array String -> SchemaNode
buildStringEnumNode strs = ST.run do
  let n = Array.length strs
  let cap = nextPow2AtLeast (n * 4)
  let mask = cap - 1
  slots <- STArray.new
  occ <- STArray.new
  ST.for 0 cap \_ -> do
    void (STArray.push "" slots)
    void (STArray.push 0 occ)
  ST.for 0 n \i -> do
    let s = unsafePartial (Array.unsafeIndex strs i)
    let h0 = stringSlotHash s mask
    insertSlot slots occ s h0 mask
  fSlots <- STArray.unsafeFreeze slots
  fOcc <- STArray.unsafeFreeze occ
  pure (NStringEnum mask fSlots fOcc)
  where
  insertSlot :: forall r. STArray r String -> STArray r Int -> String -> Int -> Int -> ST.ST r Unit
  insertSlot slots occ s startSlot mask = do
    slotRef <- STRef.new startSlot
    doneRef <- STRef.new false
    ST.while
      (map not (STRef.read doneRef))
      ( do
          sl <- STRef.read slotRef
          o <- unsafePeekST occ sl
          if o == 0 then do
            void (STArray.poke sl s slots)
            void (STArray.poke sl 1 occ)
            void (STRef.write true doneRef)
          else do
            existing <- unsafePeekST slots sl
            if existing == s then
              void (STRef.write true doneRef)
            else
              void (STRef.write ((sl + 1) .&. mask) slotRef)
      )

buildTaggedOneOfNode :: String -> Array (Tuple String Int) -> SchemaNode
buildTaggedOneOfNode discKey pairs = ST.run do
  let n = Array.length pairs
  let cap = nextPow2AtLeast (n * 4)
  let mask = cap - 1
  tagSlots <- STArray.new
  branchSlots <- STArray.new
  ST.for 0 cap \_ -> do
    void (STArray.push "" tagSlots)
    void (STArray.push (-1) branchSlots)
  ST.for 0 n \i -> do
    let Tuple tag bid = unsafePartial (Array.unsafeIndex pairs i)
    let h0 = stringSlotHash tag mask
    insertPair tagSlots branchSlots tag bid h0 mask
  ft <- STArray.unsafeFreeze tagSlots
  fb <- STArray.unsafeFreeze branchSlots
  pure (NOneOfTagged discKey mask ft fb)
  where
  insertPair :: forall r. STArray r String -> STArray r Int -> String -> Int -> Int -> Int -> ST.ST r Unit
  insertPair tagSlots branchSlots tag bid startSlot mask = do
    slotRef <- STRef.new startSlot
    doneRef <- STRef.new false
    ST.while
      (map not (STRef.read doneRef))
      ( do
          sl <- STRef.read slotRef
          cur <- unsafePeekST branchSlots sl
          if cur < 0 then do
            void (STArray.poke sl tag tagSlots)
            void (STArray.poke sl bid branchSlots)
            void (STRef.write true doneRef)
          else
            void (STRef.write ((sl + 1) .&. mask) slotRef)
      )

-- ============================================================================
-- Schema Node Compiler + General Specialization Passes
-- ============================================================================

compileNode :: forall r. CompileEnv r -> JValue -> ST.ST r SchemaNode
compileNode env jv = case jv of
  JBool true -> pure NTrue
  JBool false -> pure NFalse
  JObject ks vs _ -> compileObjectSchema env ks vs
  _ -> do
    setErr env "Schema must be an object or boolean"
    pure NFalse

compileObjectSchema :: forall r. CompileEnv r -> Array String -> Array JValue -> ST.ST r SchemaNode
compileObjectSchema env ks vs =
  case lookupKey "$ref" ks vs of
    Just (JString refStr _ _ _) | not (hasSiblingValidationKeywords ks) -> do
      targetId <- compileRef env refStr
      pure (NRef targetId)
    _ -> compileObjectSchemaBody env ks vs

compileObjectSchemaBody :: forall r. CompileEnv r -> Array String -> Array JValue -> ST.ST r SchemaNode
compileObjectSchemaBody env ks vs = do
  refNode <- case lookupKey "$ref" ks vs of
    Just (JString refStr _ _ _) -> compileRef env refStr
    _ -> pure (-1)

  typeMask <- case lookupKey "type" ks vs of
    Nothing -> pure maskAny
    Just tv -> case parseTypeMask tv of
      Left e -> do
        setErr env e
        pure maskAny
      Right m -> pure m

  let
    Tuple hasConst constVal = case lookupKey "const" ks vs of
      Just v -> Tuple true v
      Nothing -> Tuple false JNull

  Tuple hasEnum enumVals <- case lookupKey "enum" ks vs of
    Nothing -> pure (Tuple false [])
    Just (JArray xs) -> pure (Tuple true xs)
    Just _ -> do
      setErr env "enum must be an array"
      pure (Tuple false [])
  let enumHashes = map jsonHash enumVals

  let
    Tuple hasMin minVal = extractNum "minimum" ks vs
    Tuple hasExclMin exclMinVal = extractNum "exclusiveMinimum" ks vs
    Tuple hasMax maxVal = extractNum "maximum" ks vs
    Tuple hasExclMax exclMaxVal = extractNum "exclusiveMaximum" ks vs
    Tuple hasMult multVal = extractNum "multipleOf" ks vs
    multInt =
      if hasMult && Number.isFinite multVal && multVal >= 1.0 && multVal <= 2147483647.0 && Number.floor multVal == multVal then
        Int.floor multVal
      else 0
    hasNumKw = hasMin || hasExclMin || hasMax || hasExclMax || hasMult

  let
    rawMinLen = extractIntDefault (-1) "minLength" ks vs
    minLength = if rawMinLen <= 0 then -1 else rawMinLen
    maxLength = extractIntDefault (-1) "maxLength" ks vs
  Tuple mPattern patternSrc <- case lookupKey "pattern" ks vs of
    Just (JString patStr _ _ _) ->
      case compileRegex patStr of
        Left err -> do
          setErr env ("Invalid pattern '" <> patStr <> "': " <> err)
          pure (Tuple NoRegex "")
        Right rx -> pure (Tuple (HasRegex rx) patStr)
    _ -> pure (Tuple NoRegex "")
  let hasStrKw = minLength >= 0 || maxLength >= 0 || isHasRegex mPattern

  let
    rawMinItems = extractIntDefault (-1) "minItems" ks vs
    minItems = if rawMinItems <= 0 then -1 else rawMinItems
    maxItems = extractIntDefault (-1) "maxItems" ks vs
    uniqueItems = case lookupKey "uniqueItems" ks vs of
      Just (JBool true) -> true
      _ -> false
  Tuple itemsSchema (Tuple hasTupleItems tupleItems) <- case lookupKey "items" ks vs of
    Nothing -> pure (Tuple (-1) (Tuple false []))
    Just (JArray xs) -> do
      compiled <- compileSchemaArray env xs
      pure (Tuple (-1) (Tuple true compiled))
    Just itemSch -> do
      sid <- compileSub env itemSch
      isTrue <- isTriviallyTrue env.nodes sid
      pure (Tuple (if isTrue then -1 else sid) (Tuple false []))
  addItemsMode <-
    if not hasTupleItems then pure (-2)
    else case lookupKey "additionalItems" ks vs of
      Nothing -> pure (-2)
      Just (JBool true) -> pure (-2)
      Just (JBool false) -> pure (-1)
      Just addSch -> do
        sid <- compileSub env addSch
        isTrue <- isTriviallyTrue env.nodes sid
        pure (if isTrue then -2 else sid)
  containsSchema <- case lookupKey "contains" ks vs of
    Nothing -> pure (-1)
    Just cSch -> compileSub env cSch
  let
    hasArrKw =
      minItems >= 0
        || maxItems >= 0
        || uniqueItems
        || itemsSchema >= 0
        || hasTupleItems
        || containsSchema >= 0

  let
    rawMinProps = extractIntDefault (-1) "minProperties" ks vs
    minProperties = if rawMinProps <= 0 then -1 else rawMinProps
    maxProperties = extractIntDefault (-1) "maxProperties" ks vs
  props@(PropTable pKeys pSchemas pReq reqCount) <- buildPropTable env ks vs
  addPropsMode <- case lookupKey "additionalProperties" ks vs of
    Nothing -> pure (-2)
    Just (JBool true) -> pure (-2)
    Just (JBool false) -> pure (-1)
    Just apSch -> do
      sid <- compileSub env apSch
      isTrue <- isTriviallyTrue env.nodes sid
      pure (if isTrue then -2 else sid)
  patProps <- compilePatternProps env ks vs
  propNamesSchema <- case lookupKey "propertyNames" ks vs of
    Nothing -> pure (-1)
    Just pnSch -> do
      sid <- compileSub env pnSch
      isTrue <- isTriviallyTrue env.nodes sid
      pure (if isTrue then -2 else sid)
  deps <- compileDependencies env ks vs
  let
    hasObjKw =
      minProperties >= 0
        || maxProperties >= 0
        || Array.length pKeys > 0
        || addPropsMode /= -2
        || Array.length patProps > 0
        || propNamesSchema >= 0
        || Array.length deps > 0

  allOfRaw <- case lookupKey "allOf" ks vs of
    Just (JArray xs) -> compileSchemaArray env xs
    _ -> pure []
  allOf <- pruneTrivialTrue env.nodes allOfRaw
  anyOfRaw <- case lookupKey "anyOf" ks vs of
    Just (JArray xs) -> compileSchemaArray env xs
    _ -> pure []
  anyOf <- mergeAnyOfTypeMasks env anyOfRaw
  oneOf <- case lookupKey "oneOf" ks vs of
    Just (JArray xs) -> compileSchemaArray env xs
    _ -> pure []
  notSchema <- case lookupKey "not" ks vs of
    Just nSch -> compileSub env nSch
    _ -> pure (-1)
  ifSchema <- case lookupKey "if" ks vs of
    Just iSch -> compileSub env iSch
    _ -> pure (-1)
  thenSchema <-
    if ifSchema < 0 then pure (-1)
    else case lookupKey "then" ks vs of
      Just tSch -> compileSub env tSch
      _ -> pure (-1)
  elseSchema <-
    if ifSchema < 0 then pure (-1)
    else case lookupKey "else" ks vs of
      Just eSch -> compileSub env eSch
      _ -> pure (-1)
  let effIfSchema = if thenSchema < 0 && elseSchema < 0 then -1 else ifSchema
  let
    hasCombKw =
      Array.length allOf > 0
        || Array.length anyOf > 0
        || Array.length oneOf > 0
        || notSchema >= 0
        || effIfSchema >= 0

  let
    hasCEKw = hasConst || hasEnum
    hasRefKw = refNode >= 0
    ceSpec =
      if hasConst && hasEnum then ConstAndEnum constVal enumVals enumHashes
      else if hasConst then ConstOnly constVal
      else if hasEnum then EnumOnly enumVals enumHashes
      else NoConstEnum
    flags =
      (if hasNumKw then flagNumeric else 0)
        .|. (if hasStrKw then flagString else 0)
        .|. (if hasArrKw then flagArray else 0)
        .|. (if hasObjKw then flagObject else 0)
        .|. (if hasCombKw then flagCombinators else 0)
        .|. (if hasCEKw then flagConstEnum else 0)
        .|. (if hasRefKw then flagRef else 0)

  allOfHasFalse <- anyIsFalse env.nodes allOf
  if typeMask == 0 || (hasEnum && Array.length enumVals == 0) || allOfHasFalse then
    pure NFalse
  else if flags == 0 then
    if typeMask == maskAny then pure NTrue
    else pure (NTypeMask typeMask)
  else if flags == flagConstEnum && hasConst && not hasEnum then
    if matchesTypeMaskStatic typeMask constVal then pure (NConst constVal)
    else pure NFalse
  else if flags == flagConstEnum && hasEnum && not hasConst then
    case tryExtractAllStrings enumVals of
      Just strs | (typeMask .&. maskString) /= 0 -> pure (buildStringEnumNode strs)
      Just _ -> pure NFalse
      Nothing ->
        pure (NGeneral (GeneralSchema flags refNode typeMask ceSpec NoNumSpec NoStrSpec NoArrSpec NoObjSpec NoCombSpec))
  else if flags == flagString && typeMask == maskString then
    case mPattern of
      NoRegex -> pure (NStringNoRegex minLength maxLength)
      HasRegex rx -> pure (NStringPattern minLength maxLength rx patternSrc)
  else if flags == flagNumeric && (typeMask == maskInt || typeMask == maskNumber) then
    if typeMask == maskInt
         && not hasExclMin
         && not hasExclMax
         && (not hasMin || isSafeInt32 minVal)
         && (not hasMax || isSafeInt32 maxVal)
         && (not hasMult || multInt > 0) then
      pure
        ( NIntSimple
            hasMin
            (if hasMin then Int.floor minVal else 0)
            hasMax
            (if hasMax then Int.floor maxVal else 0)
            (if hasMult then multInt else 0)
        )
    else
      pure
        ( NNumSimple
            (typeMask == maskInt)
            (NumSpec hasMin minVal hasExclMin exclMinVal hasMax maxVal hasExclMax exclMaxVal hasMult multVal multInt)
        )
  else if flags == flagArray && typeMask == maskArray && not hasTupleItems && containsSchema < 0 then
    pure (NArraySimple itemsSchema minItems maxItems uniqueItems)
  else if flags == flagObject
       && typeMask == maskObject
       && Array.length patProps == 0
       && propNamesSchema < 0
       && Array.length deps == 0 then do
    let m = Array.length pKeys
    if addPropsMode == -1
         && reqCount == m
         && m > 0
         && allNonNegative pSchemas
         && (minProperties < 0 || minProperties <= m)
         && (maxProperties < 0 || maxProperties >= m) then
      pure (NObjectExact pKeys pSchemas)
    else
      pure (NObjectSimple pKeys pSchemas pReq reqCount addPropsMode minProperties maxProperties)
  else if flags == flagCombinators
       && (typeMask == maskAny || typeMask == maskObject)
       && Array.length allOf == 0
       && Array.length anyOf == 0
       && Array.length oneOf >= 2
       && notSchema < 0
       && effIfSchema < 0 then do
    mShape <- tryInferShapeOneOf env oneOf
    case mShape of
      Just shapeNode -> pure shapeNode
      Nothing -> do
        mTagged <- tryInferTaggedOneOf env oneOf
        case mTagged of
          Just taggedNode -> pure taggedNode
          Nothing ->
            let combSpec = CombSpec allOf anyOf oneOf notSchema effIfSchema thenSchema elseSchema
            in pure (NGeneral (GeneralSchema flags refNode typeMask ceSpec NoNumSpec NoStrSpec NoArrSpec NoObjSpec combSpec))
  else if flags == flagCombinators
       && typeMask == maskAny
       && Array.length allOf == 0
       && Array.length anyOf == 1
       && Array.length oneOf == 0
       && notSchema < 0
       && effIfSchema < 0 then
    unsafePeekST env.nodes (unsafePartial (Array.unsafeIndex anyOf 0))
  else if flags == flagCombinators
       && typeMask == maskAny
       && Array.length allOf == 0
       && Array.length anyOf == 0
       && Array.length oneOf == 0
       && effIfSchema < 0
       && notSchema >= 0 then do
    nt <- unsafePeekST env.nodes notSchema
    case nt of
      NTrue -> pure NFalse
      NFalse -> pure NTrue
      _ ->
        let combSpec = CombSpec allOf anyOf oneOf notSchema effIfSchema thenSchema elseSchema
        in pure (NGeneral (GeneralSchema flags refNode typeMask ceSpec NoNumSpec NoStrSpec NoArrSpec NoObjSpec combSpec))
  else do
    let numSpec = if hasNumKw then NumSpec hasMin minVal hasExclMin exclMinVal hasMax maxVal hasExclMax exclMaxVal hasMult multVal multInt else NoNumSpec
    let strSpec = if hasStrKw then StrSpec minLength maxLength mPattern patternSrc else NoStrSpec
    let arrSpec = if hasArrKw then ArrSpec minItems maxItems uniqueItems itemsSchema hasTupleItems tupleItems addItemsMode containsSchema else NoArrSpec
    let objSpec = if hasObjKw then ObjSpec minProperties maxProperties props addPropsMode patProps propNamesSchema deps else NoObjSpec
    let combSpec = if hasCombKw then CombSpec allOf anyOf oneOf notSchema effIfSchema thenSchema elseSchema else NoCombSpec
    pure (NGeneral (GeneralSchema flags refNode typeMask ceSpec numSpec strSpec arrSpec objSpec combSpec))

-- ============================================================================
-- Automatic Sound Shape & Discriminator Inference for `oneOf` + `anyOf` Merging
-- ============================================================================

-- | Merge multiple pure `NTypeMask` branches inside `anyOf` into a single leading
-- | `NTypeMask (m0 .|. m1 .|. ...)` (pure boolean-algebra simplification).
mergeAnyOfTypeMasks :: forall r. CompileEnv r -> Array Int -> ST.ST r (Array Int)
mergeAnyOfTypeMasks env ids = do
  let n = Array.length ids
  if n < 2 then pure ids
  else do
    maskRef <- STRef.new 0
    maskCountRef <- STRef.new 0
    restMut <- STArray.new
    ST.for 0 n \i -> do
      let sid = unsafePartial (Array.unsafeIndex ids i)
      nd <- unsafePeekST env.nodes sid
      case nd of
        NTypeMask m -> do
          cur <- STRef.read maskRef
          void (STRef.write (cur .|. m) maskRef)
          c <- STRef.read maskCountRef
          void (STRef.write (c + 1) maskCountRef)
        _ -> void (STArray.push sid restMut)
    mc <- STRef.read maskCountRef
    if mc < 2 then pure ids
    else do
      mergedMask <- STRef.read maskRef
      maskNodeId <- pushNode env (if mergedMask == maskAny then NTrue else NTypeMask mergedMask)
      if mergedMask == maskAny then pure [maskNodeId]
      else do
        out <- STArray.new
        void (STArray.push maskNodeId out)
        rn <- STArray.length restMut
        ST.for 0 rn \i -> do
          s <- unsafePeekST restMut i
          void (STArray.push s out)
        STArray.unsafeFreeze out

followRefST :: forall r. STArray r SchemaNode -> Int -> Int -> ST.ST r Int
followRefST nodes sid depth
  | depth > 8 || sid < 0 = pure (-1)
  | otherwise = do
      nd <- unsafePeekST nodes sid
      case nd of
        NRef nxt -> followRefST nodes nxt (depth + 1)
        NPending -> pure (-1)
        _ -> pure sid

eqIntArrays :: Array Int -> Array Int -> Boolean
eqIntArrays a b =
  let n = Array.length a
  in if n /= Array.length b then false
     else go 0 n
  where
  go i len
    | i >= len = true
    | unsafePartial (Array.unsafeIndex a i) == unsafePartial (Array.unsafeIndex b i) = go (i + 1) len
    | otherwise = false

allDistinctIntArrays :: Array (Array Int) -> Boolean
allDistinctIntArrays arrs = goI 0
  where
  n = Array.length arrs
  goI i
    | i >= n = true
    | hasDupAfter (unsafePartial (Array.unsafeIndex arrs i)) (i + 1) = false
    | otherwise = goI (i + 1)
  hasDupAfter a j
    | j >= n = false
    | eqIntArrays a (unsafePartial (Array.unsafeIndex arrs j)) = true
    | otherwise = hasDupAfter a (j + 1)

-- | Sound O(1) packed-key-set dispatch inference for `oneOf`:
-- | Applies whenever every branch resolves to `NObjectExact` with non-empty pure-ASCII
-- | keys (`packObjectKeys` bijective) and pairwise-distinct key signatures.
tryInferShapeOneOf :: forall r. CompileEnv r -> Array Int -> ST.ST r (Maybe SchemaNode)
tryInferShapeOneOf env branchIds = do
  let n = Array.length branchIds
  if n < 2 then pure Nothing
  else do
    resolvedMut <- STArray.new
    kwsMut <- STArray.new
    okRef <- STRef.new true
    iRef <- STRef.new 0
    ST.while
      ( do
          ok <- STRef.read okRef
          i <- STRef.read iRef
          pure (ok && i < n)
      )
      ( do
          i <- STRef.read iRef
          rid <- followRefST env.nodes (unsafePartial (Array.unsafeIndex branchIds i)) 0
          if rid < 0 then
            void (STRef.write false okRef)
          else do
            nd <- unsafePeekST env.nodes rid
            case nd of
              NObjectExact ks _ -> do
                let kw = packObjectKeys ks
                if Array.length kw >= 2 then do
                  void (STArray.push rid resolvedMut)
                  void (STArray.push kw kwsMut)
                  void (STRef.write (i + 1) iRef)
                else
                  void (STRef.write false okRef)
              _ ->
                void (STRef.write false okRef)
      )
    ok <- STRef.read okRef
    if not ok then pure Nothing
    else do
      kws <- STArray.unsafeFreeze kwsMut
      if allDistinctIntArrays kws then do
        resolved <- STArray.unsafeFreeze resolvedMut
        pure (Just (NOneOfShape resolved))
      else pure Nothing

tryInferTaggedOneOf :: forall r. CompileEnv r -> Array Int -> ST.ST r (Maybe SchemaNode)
tryInferTaggedOneOf env branchIds = do
  let nBranches = Array.length branchIds
  if nBranches < 2 then pure Nothing
  else do
    cands0 <- extractRequiredStringConsts env.nodes (unsafePartial (Array.unsafeIndex branchIds 0))
    let nCands = Array.length cands0
    if nCands == 0 then pure Nothing
    else findDiscKeyLoop env branchIds 0 nCands cands0 nBranches

findDiscKeyLoop
  :: forall r
   . CompileEnv r
  -> Array Int
  -> Int
  -> Int
  -> Array (Tuple String String)
  -> Int
  -> ST.ST r (Maybe SchemaNode)
findDiscKeyLoop env branchIds ci nCands cands0 nBranches
  | ci >= nCands = pure Nothing
  | otherwise = do
      let Tuple discKey tag0 = unsafePartial (Array.unsafeIndex cands0 ci)
      tagsMut <- STArray.new
      void (STArray.push (Tuple tag0 (unsafePartial (Array.unsafeIndex branchIds 0))) tagsMut)
      okRef <- STRef.new true
      biRef <- STRef.new 1
      ST.while
        ( do
            ok <- STRef.read okRef
            bi <- STRef.read biRef
            pure (ok && bi < nBranches)
        )
        ( do
            bi <- STRef.read biRef
            let bid = unsafePartial (Array.unsafeIndex branchIds bi)
            mTag <- findRequiredStringConstForKey env.nodes bid discKey
            case mTag of
              Just t -> do
                void (STArray.push (Tuple t bid) tagsMut)
                void (STRef.write (bi + 1) biRef)
              Nothing ->
                void (STRef.write false okRef)
        )
      ok <- STRef.read okRef
      if not ok then
        findDiscKeyLoop env branchIds (ci + 1) nCands cands0 nBranches
      else do
        pairs <- STArray.unsafeFreeze tagsMut
        let sorted = Array.sortBy (\(Tuple a _) (Tuple b _) -> compare a b) pairs
        if allDistinctFirst sorted then do
          specPairsMut <- STArray.new
          ST.for 0 nBranches \i -> do
            let Tuple tag bid = unsafePartial (Array.unsafeIndex sorted i)
            specBid <- specializeSkipDiscKey env bid discKey
            void (STArray.push (Tuple tag specBid) specPairsMut)
          specPairs <- STArray.unsafeFreeze specPairsMut
          pure (Just (buildTaggedOneOfNode discKey specPairs))
        else
          findDiscKeyLoop env branchIds (ci + 1) nCands cands0 nBranches

specializeSkipDiscKey :: forall r. CompileEnv r -> Int -> String -> ST.ST r Int
specializeSkipDiscKey env bid discKey = do
  nd <- unsafePeekST env.nodes bid
  case nd of
    NObjectExact ks sids ->
      let idx = binSearchString discKey ks 0 (Array.length ks - 1)
      in if idx < 0 then pure bid
         else do
           newSids <- STArray.thaw sids
           void (STArray.poke idx (-1) newSids)
           frozen <- STArray.unsafeFreeze newSids
           pushNode env (NObjectExact ks frozen)
    _ -> pure bid

extractRequiredStringConsts :: forall r. STArray r SchemaNode -> Int -> ST.ST r (Array (Tuple String String))
extractRequiredStringConsts nodes nodeId = do
  nd <- unsafePeekST nodes nodeId
  case nd of
    NObjectExact ks sids -> collectFromArrays nodes ks sids Nothing
    NObjectSimple ks sids reqs _ _ _ _ -> collectFromArrays nodes ks sids (Just reqs)
    NGeneral (GeneralSchema _ _ typeMask _ _ _ _ (ObjSpec _ _ (PropTable ks sids reqs _) _ _ _ _) _)
      | typeMask == maskObject -> collectFromArrays nodes ks sids (Just reqs)
    _ -> pure []
  where
  collectFromArrays :: forall r'. STArray r' SchemaNode -> Array String -> Array Int -> Maybe (Array Int) -> ST.ST r' (Array (Tuple String String))
  collectFromArrays arr ks sids mReqs = do
    let m = Array.length ks
    out <- STArray.new
    ST.for 0 m \j -> do
      let isReq = case mReqs of
            Nothing -> true
            Just reqs -> unsafePartial (Array.unsafeIndex reqs j) == 1
      let sid = unsafePartial (Array.unsafeIndex sids j)
      if isReq && sid >= 0 then do
        propNd <- unsafePeekST arr sid
        case propNd of
          NConst (JString tag _ _ _) ->
            void (STArray.push (Tuple (unsafePartial (Array.unsafeIndex ks j)) tag) out)
          _ -> pure unit
      else pure unit
    STArray.unsafeFreeze out

findRequiredStringConstForKey :: forall r. STArray r SchemaNode -> Int -> String -> ST.ST r (Maybe String)
findRequiredStringConstForKey nodes nodeId key = do
  nd <- unsafePeekST nodes nodeId
  case nd of
    NObjectExact ks sids -> lookupConstInArrays nodes ks sids Nothing key
    NObjectSimple ks sids reqs _ _ _ _ -> lookupConstInArrays nodes ks sids (Just reqs) key
    NGeneral (GeneralSchema _ _ typeMask _ _ _ _ (ObjSpec _ _ (PropTable ks sids reqs _) _ _ _ _) _)
      | typeMask == maskObject -> lookupConstInArrays nodes ks sids (Just reqs) key
    _ -> pure Nothing
  where
  lookupConstInArrays :: forall r'. STArray r' SchemaNode -> Array String -> Array Int -> Maybe (Array Int) -> String -> ST.ST r' (Maybe String)
  lookupConstInArrays arr ks sids mReqs target =
    let idx = binSearchString target ks 0 (Array.length ks - 1)
    in if idx < 0 then pure Nothing
       else
         let
           isReq = case mReqs of
             Nothing -> true
             Just reqs -> unsafePartial (Array.unsafeIndex reqs idx) == 1
           sid = unsafePartial (Array.unsafeIndex sids idx)
         in if not isReq || sid < 0 then pure Nothing
            else do
              propNd <- unsafePeekST arr sid
              pure case propNd of
                NConst (JString tag _ _ _) -> Just tag
                _ -> Nothing

binSearchString :: String -> Array String -> Int -> Int -> Int
binSearchString target arr lo hi
  | lo > hi = -1
  | otherwise =
      let
        mid = (lo + hi) / 2
        v = unsafePartial (Array.unsafeIndex arr mid)
      in case compare v target of
           EQ -> mid
           LT -> binSearchString target arr (mid + 1) hi
           GT -> binSearchString target arr lo (mid - 1)

allDistinctFirst :: Array (Tuple String Int) -> Boolean
allDistinctFirst xs = go 1
  where
  n = Array.length xs
  go i
    | i >= n = true
    | otherwise =
        let Tuple a _ = unsafePartial (Array.unsafeIndex xs (i - 1))
            Tuple b _ = unsafePartial (Array.unsafeIndex xs i)
        in if a == b then false else go (i + 1)

allNonNegative :: Array Int -> Boolean
allNonNegative xs = go 0
  where
  n = Array.length xs
  go i
    | i >= n = true
    | unsafePartial (Array.unsafeIndex xs i) < 0 = false
    | otherwise = go (i + 1)

isHasRegex :: MaybeCompiledRegex -> Boolean
isHasRegex (HasRegex _) = true
isHasRegex NoRegex = false

isSafeInt32 :: Number -> Boolean
isSafeInt32 x =
  Number.isFinite x && Number.floor x == x && x >= -2147483640.0 && x <= 2147483640.0

matchesTypeMaskStatic :: Int -> JValue -> Boolean
matchesTypeMaskStatic mask val = case val of
  JNull -> (mask .&. maskNull) /= 0
  JBool _ -> (mask .&. maskBool) /= 0
  JInt _ -> (mask .&. (maskInt .|. maskNumber)) /= 0
  JNumber x ->
    (mask .&. maskNumber) /= 0
      || ((mask .&. maskInt) /= 0 && isJsonInteger (JNumber x))
  JString _ _ _ _ -> (mask .&. maskString) /= 0
  JArray _ -> (mask .&. maskArray) /= 0
  JObject _ _ _ -> (mask .&. maskObject) /= 0

tryExtractAllStrings :: Array JValue -> Maybe (Array String)
tryExtractAllStrings vals = ST.run do
  let n = Array.length vals
  out <- STArray.new
  okRef <- STRef.new true
  iRef <- STRef.new 0
  ST.while
    ( do
        ok <- STRef.read okRef
        i <- STRef.read iRef
        pure (ok && i < n)
    )
    ( do
        i <- STRef.read iRef
        case unsafePartial (Array.unsafeIndex vals i) of
          JString s _ _ _ -> do
            void (STArray.push s out)
            void (STRef.write (i + 1) iRef)
          _ -> void (STRef.write false okRef)
    )
  ok <- STRef.read okRef
  if ok then map Just (STArray.unsafeFreeze out)
  else pure Nothing

isTriviallyTrue :: forall r. STArray r SchemaNode -> Int -> ST.ST r Boolean
isTriviallyTrue nodes sid = do
  nd <- unsafePeekST nodes sid
  pure case nd of
    NTrue -> true
    _ -> false

anyIsFalse :: forall r. STArray r SchemaNode -> Array Int -> ST.ST r Boolean
anyIsFalse nodes ids = do
  let n = Array.length ids
  foundRef <- STRef.new false
  iRef <- STRef.new 0
  ST.while
    ( do
        f <- STRef.read foundRef
        i <- STRef.read iRef
        pure (not f && i < n)
    )
    ( do
        i <- STRef.read iRef
        nd <- unsafePeekST nodes (unsafePartial (Array.unsafeIndex ids i))
        case nd of
          NFalse -> void (STRef.write true foundRef)
          _ -> void (STRef.write (i + 1) iRef)
    )
  STRef.read foundRef

pruneTrivialTrue :: forall r. STArray r SchemaNode -> Array Int -> ST.ST r (Array Int)
pruneTrivialTrue nodes ids = do
  let n = Array.length ids
  out <- STArray.new
  ST.for 0 n \i -> do
    let sid = unsafePartial (Array.unsafeIndex ids i)
    t <- isTriviallyTrue nodes sid
    when (not t) (void (STArray.push sid out))
  STArray.unsafeFreeze out

compileSchemaArray :: forall r. CompileEnv r -> Array JValue -> ST.ST r (Array Int)
compileSchemaArray env xs = do
  let n = Array.length xs
  out <- STArray.new
  ST.for 0 n \i -> do
    sid <- compileSub env (unsafePartial (Array.unsafeIndex xs i))
    void (STArray.push sid out)
  STArray.unsafeFreeze out

buildPropTable :: forall r. CompileEnv r -> Array String -> Array JValue -> ST.ST r PropTable
buildPropTable env ks vs = do
  Tuple pKeys pSchemas <- case lookupKey "properties" ks vs of
    Just (JObject pk pv _) -> do
      let pn = Array.length pk
      sArr <- STArray.new
      ST.for 0 pn \i -> do
        sid <- compileSub env (unsafePartial (Array.unsafeIndex pv i))
        void (STArray.push sid sArr)
      fs <- STArray.unsafeFreeze sArr
      pure (Tuple pk fs)
    _ -> pure (Tuple [] [])

  let
    reqKeysRaw = case lookupKey "required" ks vs of
      Just (JArray rxs) -> extractStrings rxs
      _ -> []
    reqKeys = dedupSortedStrings (sortStrings reqKeysRaw)

  let pn = Array.length pKeys
  let rn = Array.length reqKeys
  outKeys <- STArray.new
  outSchemas <- STArray.new
  outReq <- STArray.new
  iRef <- STRef.new 0
  jRef <- STRef.new 0
  ST.while
    ( do
        i <- STRef.read iRef
        j <- STRef.read jRef
        pure (i < pn && j < rn)
    )
    ( do
        i <- STRef.read iRef
        j <- STRef.read jRef
        let pk = unsafePartial (Array.unsafeIndex pKeys i)
        let rk = unsafePartial (Array.unsafeIndex reqKeys j)
        if pk == rk then do
          void (STArray.push pk outKeys)
          void (STArray.push (unsafePartial (Array.unsafeIndex pSchemas i)) outSchemas)
          void (STArray.push 1 outReq)
          void (STRef.write (i + 1) iRef)
          void (STRef.write (j + 1) jRef)
        else if pk < rk then do
          void (STArray.push pk outKeys)
          void (STArray.push (unsafePartial (Array.unsafeIndex pSchemas i)) outSchemas)
          void (STArray.push 0 outReq)
          void (STRef.write (i + 1) iRef)
        else do
          void (STArray.push rk outKeys)
          void (STArray.push (-1) outSchemas)
          void (STArray.push 1 outReq)
          void (STRef.write (j + 1) jRef)
    )
  ST.while
    (map (\i -> i < pn) (STRef.read iRef))
    ( do
        i <- STRef.read iRef
        void (STArray.push (unsafePartial (Array.unsafeIndex pKeys i)) outKeys)
        void (STArray.push (unsafePartial (Array.unsafeIndex pSchemas i)) outSchemas)
        void (STArray.push 0 outReq)
        void (STRef.write (i + 1) iRef)
    )
  ST.while
    (map (\j -> j < rn) (STRef.read jRef))
    ( do
        j <- STRef.read jRef
        void (STArray.push (unsafePartial (Array.unsafeIndex reqKeys j)) outKeys)
        void (STArray.push (-1) outSchemas)
        void (STArray.push 1 outReq)
        void (STRef.write (j + 1) jRef)
    )
  fk <- STArray.unsafeFreeze outKeys
  fs <- STArray.unsafeFreeze outSchemas
  fr <- STArray.unsafeFreeze outReq
  pure (PropTable fk fs fr rn)

compilePatternProps :: forall r. CompileEnv r -> Array String -> Array JValue -> ST.ST r (Array PatProp)
compilePatternProps env ks vs = case lookupKey "patternProperties" ks vs of
  Just (JObject pk pv _) -> do
    let n = Array.length pk
    out <- STArray.new
    ST.for 0 n \i -> do
      let patStr = unsafePartial (Array.unsafeIndex pk i)
      let sch = unsafePartial (Array.unsafeIndex pv i)
      case compileRegex patStr of
        Left err -> setErr env ("Invalid patternProperties regex '" <> patStr <> "': " <> err)
        Right rx -> do
          sid <- compileSub env sch
          void (STArray.push (PatProp rx patStr sid) out)
    STArray.unsafeFreeze out
  _ -> pure []

compileDependencies :: forall r. CompileEnv r -> Array String -> Array JValue -> ST.ST r (Array DepRule)
compileDependencies env ks vs = case lookupKey "dependencies" ks vs of
  Just (JObject dk dv _) -> do
    let n = Array.length dk
    out <- STArray.new
    ST.for 0 n \i -> do
      let k = unsafePartial (Array.unsafeIndex dk i)
      let v = unsafePartial (Array.unsafeIndex dv i)
      case v of
        JArray reqs -> do
          let rks = dedupSortedStrings (sortStrings (extractStrings reqs))
          when (Array.length rks > 0) (void (STArray.push (DepKeys k rks) out))
        _ -> do
          sid <- compileSub env v
          void (STArray.push (DepSchema k sid) out)
    STArray.unsafeFreeze out
  _ -> pure []

parseTypeMask :: JValue -> Either String Int
parseTypeMask (JString s _ _ _) = typeNameToMask s
parseTypeMask (JArray xs) = go 0 0
  where
  n = Array.length xs
  go i acc
    | i >= n = Right acc
    | otherwise =
        case unsafePartial (Array.unsafeIndex xs i) of
          JString s _ _ _ ->
            case typeNameToMask s of
              Left e -> Left e
              Right m -> go (i + 1) (acc .|. m)
          _ -> Left "type array must contain strings"
parseTypeMask _ = Left "type must be a string or array of strings"

typeNameToMask :: String -> Either String Int
typeNameToMask = case _ of
  "null" -> Right maskNull
  "boolean" -> Right maskBool
  "integer" -> Right maskInt
  "number" -> Right maskNumber
  "string" -> Right maskString
  "array" -> Right maskArray
  "object" -> Right maskObject
  other -> Left ("Unknown schema type: " <> other)

extractNum :: String -> Array String -> Array JValue -> Tuple Boolean Number
extractNum key ks vs = case lookupKey key ks vs of
  Just v -> case toJsonNumber v of
    Just x -> Tuple true x
    Nothing -> Tuple false 0.0
  Nothing -> Tuple false 0.0

extractIntDefault :: Int -> String -> Array String -> Array JValue -> Int
extractIntDefault def key ks vs = case lookupKey key ks vs of
  Just (JInt n) -> n
  Just (JNumber x) | Number.isFinite x -> Int.floor x
  _ -> def

extractStrings :: Array JValue -> Array String
extractStrings xs = ST.run do
  let n = Array.length xs
  out <- STArray.new
  ST.for 0 n \i ->
    case unsafePartial (Array.unsafeIndex xs i) of
      JString s _ _ _ -> void (STArray.push s out)
      _ -> pure unit
  STArray.unsafeFreeze out

sortStrings :: Array String -> Array String
sortStrings xs =
  if Array.length xs <= 1 then xs
  else Array.sort xs

dedupSortedStrings :: Array String -> Array String
dedupSortedStrings xs =
  let n = Array.length xs
  in if n <= 1 then xs
     else ST.run do
       out <- STArray.new
       let s0 = unsafePartial (Array.unsafeIndex xs 0)
       void (STArray.push s0 out)
       prevRef <- STRef.new s0
       ST.for 1 n \i -> do
         let s = unsafePartial (Array.unsafeIndex xs i)
         prev <- STRef.read prevRef
         when (s /= prev) do
           void (STArray.push s out)
           void (STRef.write s prevRef)
       STArray.unsafeFreeze out

unsafePeekST :: forall r a. STArray r a -> Int -> ST.ST r a
unsafePeekST arr idx = do
  m <- STArray.peek idx arr
  pure (unsafePartial (case m of Just x -> x))
