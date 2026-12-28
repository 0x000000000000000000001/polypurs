module Jq.VM
  ( runProgram
  , runProgramWithLimit
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..))
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Jq.Builtins (delPaths, evalBinOpTag, evalBuiltin0Tag, evalBuiltin1Tag, evalField, evalFormat, evalIndex, evalSlice, evalUnaryNeg, getPath, indexToPathSeg, jValueToPath, pathToJValue, setPath, sliceToPathSeg, valueToString)
import Jq.Bytecode (Builtin0(..), CtrlInstr(..), Instr(..), PathSeg(..), Program)
import Jq.Json (JValue(..), isTruthy, jqType, objDelete, objLookup, objSet)

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Monomorphic value stack below the register top-of-stack (`tos`):
-- |   []           <-> (JNull, VEmpty)
-- |   [x]          <-> (x, VNil)
-- |   [x, y, ...]  <-> (x, VCons y ...)
data ValStack
  = VEmpty
  | VNil
  | VCons JValue ValStack

-- | Monomorphic reverse accumulator list for arrays/outputs (zero Value boxing).
data ValList
  = VLNil
  | VLCons JValue ValList

-- | Monomorphic reverse accumulator list for object key-value pairs.
data PairList
  = PLNil
  | PLCons String JValue PairList

data PathSegsList
  = PSNil
  | PSCons (Array PathSeg) PathSegsList

-- | Monomorphic intrusive Int-keyed association lists (arena-allocated, zero Value boxing).
data VarAssoc
  = VAssocNil
  | VAssocCons Int JValue VarAssoc

data FuncAssoc
  = FAssocNil
  | FAssocCons Int Closure FuncAssoc

data SlotAssoc
  = SAssocNil
  | SAssocCons Int Int SlotAssoc

data Closure = Closure Int (Array (Tuple Int (Maybe Int))) ScopeStack (Maybe Int)

data ScopeFrame = ScopeFrame VarAssoc FuncAssoc SlotAssoc

data ScopeStack
  = SNil
  | SCons ScopeFrame ScopeStack

data CallStack
  = CNil
  | CCons Int ScopeStack CallStack

data PathList
  = PathNil
  | PathCons (Maybe (Array PathSeg)) PathList

data CollectStack
  = CollNil
  | CollCons ValList CollectStack

data ReduceStack
  = RedNil
  | RedCons Int JValue ReduceStack

data AltStack
  = AltNil
  | AltCons Int Boolean AltStack

data LimitStack
  = LimNil
  | LimCons Int Number Number Int Int Int Int Int LimitStack

data CatchStack
  = CatchNil
  | CatchCons Int SavedSnapshot Int Int Int Int Int CatchStack

data LabelStack
  = LabelNil
  | LabelCons Int Int SavedSnapshot Int Int Int Int Int LabelStack

data SavedSnapshot = SavedSnapshot
  JValue
  ValStack
  PathList
  Int
  ScopeStack
  CallStack
  CatchStack
  LabelStack

data ForkKind
  = ForkPc Int
  | ForkIterArr (Array JValue) Int Int (Maybe (Array PathSeg))
  | ForkIterObj (Array (Tuple String JValue)) Int Int (Maybe (Array PathSeg))
  | ForkRange Number Number Number Int
  | ForkCollect Int
  | ForkAlt Int Int
  | ForkReduce Int Int
  | ForkForeachCleanup Int
  | ForkPathCleanup
  | ForkLimitCleanup Int
  | ForkUpdateField String JValue Int Int Int Int Int
  | ForkMapObj (Array (Tuple String JValue)) Int String PairList Int Int Int Int Int Int
  | ForkMapArr (Array JValue) Int ValList Int Int Int Int Int Int
  | ForkUpdate (Array (Array PathSeg)) Int JValue PathSegsList Int Int Int Int Int Int

data ForkStack
  = FNil
  | FCons ForkKind SavedSnapshot ForkStack

-- | Auxiliary VM stacks; AuxNone enables Perceus in-place reuse on purust.
data AuxState
  = AuxNone
  | AuxState
      PathList      -- pathStack
      CallStack     -- callStack
      CatchStack    -- catchStack
      LabelStack    -- labelStack
      CollectStack  -- collectStack
      ReduceStack   -- reduceStack
      AltStack      -- altStack
      LimitStack    -- limitStack
      ValList       -- outputs
      Int           -- nextFrameId

-- | Cold resume state returned from execCtrl / backtrack / raiseError.
data VMState = VMState
  Int        -- pc
  Int        -- steps
  JValue     -- tos
  ValStack   -- rest
  Int        -- pathDepth
  ScopeStack -- scopes
  ForkStack  -- forkStack
  AuxState   -- aux

emptyScope :: ScopeFrame
emptyScope = ScopeFrame VAssocNil FAssocNil SAssocNil

pushSlotScope :: Int -> Int -> ScopeStack -> ScopeStack
pushSlotScope slotId fid scopes =
  SCons (ScopeFrame VAssocNil FAssocNil (SAssocCons slotId fid SAssocNil)) scopes

popTopScope :: ScopeStack -> ScopeStack
popTopScope = case _ of
  SCons _ rest -> rest
  SNil -> SNil

defaultMaxSteps :: Int
defaultMaxSteps = 5000000

runProgram :: Program -> JValue -> Either String (Array JValue)
runProgram = runProgramWithLimit defaultMaxSteps

runProgramWithLimit :: Int -> Program -> JValue -> Either String (Array JValue)
runProgramWithLimit maxSteps prog input =
  let
    ops = prog.ops
    args = prog.args
    args2 = prog.args2
    strPool = prog.strPool
    valPool = prog.valPool
    extraPool = prog.extraPool
    codeLen = Array.length ops
    initAux = AuxState PathNil CNil CatchNil LabelNil CollNil RedNil AltNil LimNil VLNil 1
  in
    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen prog.entryPc 0 input VNil 0 (SCons emptyScope SNil) FNil initAux

-- | Fast monomorphic ValList reversal to Array JValue (special-cases small 0..4 lengths).
valListRevToArray :: ValList -> Array JValue
valListRevToArray = case _ of
  VLNil -> []
  VLCons a VLNil -> [ a ]
  VLCons b (VLCons a VLNil) -> [ a, b ]
  VLCons c (VLCons b (VLCons a VLNil)) -> [ a, b, c ]
  VLCons d (VLCons c (VLCons b (VLCons a VLNil))) -> [ a, b, c, d ]
  xs -> ST.run do
    out <- STArray.new
    curRef <- STRef.new xs
    ST.while
      ( do
          cur <- STRef.read curRef
          pure (case cur of
            VLNil -> false
            VLCons _ _ -> true)
      )
      ( do
          cur <- STRef.read curRef
          case cur of
            VLNil -> pure 0
            VLCons h t -> do
              _ <- STArray.push h out
              _ <- STRef.write t curRef
              pure 0
      )
    arr <- STArray.unsafeFreeze out
    pure (Array.reverse arr)

-- | Fast monomorphic PairList reversal to Array (Tuple String JValue) (special-cases 0..4 keys).
pairListRevToArray :: PairList -> Array (Tuple String JValue)
pairListRevToArray = case _ of
  PLNil -> []
  PLCons k0 v0 PLNil -> [ Tuple k0 v0 ]
  PLCons k1 v1 (PLCons k0 v0 PLNil) -> [ Tuple k0 v0, Tuple k1 v1 ]
  PLCons k2 v2 (PLCons k1 v1 (PLCons k0 v0 PLNil)) -> [ Tuple k0 v0, Tuple k1 v1, Tuple k2 v2 ]
  PLCons k3 v3 (PLCons k2 v2 (PLCons k1 v1 (PLCons k0 v0 PLNil))) ->
    [ Tuple k0 v0, Tuple k1 v1, Tuple k2 v2, Tuple k3 v3 ]
  xs -> ST.run do
    out <- STArray.new
    curRef <- STRef.new xs
    ST.while
      ( do
          cur <- STRef.read curRef
          pure (case cur of
            PLNil -> false
            PLCons _ _ _ -> true)
      )
      ( do
          cur <- STRef.read curRef
          case cur of
            PLNil -> pure 0
            PLCons k v t -> do
              _ <- STArray.push (Tuple k v) out
              _ <- STRef.write t curRef
              pure 0
      )
    arr <- STArray.unsafeFreeze out
    pure (Array.reverse arr)

pathSegsListRevToArray :: PathSegsList -> Array (Array PathSeg)
pathSegsListRevToArray = case _ of
  PSNil -> []
  PSCons a PSNil -> [ a ]
  xs -> ST.run do
    out <- STArray.new
    curRef <- STRef.new xs
    ST.while
      ( do
          cur <- STRef.read curRef
          pure (case cur of
            PSNil -> false
            PSCons _ _ -> true)
      )
      ( do
          cur <- STRef.read curRef
          case cur of
            PSNil -> pure 0
            PSCons h t -> do
              _ <- STArray.push h out
              _ <- STRef.write t curRef
              pure 0
      )
    arr <- STArray.unsafeFreeze out
    pure (Array.reverse arr)

-- | Direct self-tail-recursive flat-bytecode VM dispatch loop.
-- | Keeps pc/steps/tos/pathDepth in registers and dispatches dense Int opcodes via jump table.
vmLoop
  :: Int
  -> Array Int
  -> Array Int
  -> Array Int
  -> Array String
  -> Array JValue
  -> Array Instr
  -> Int
  -> Int
  -> Int
  -> JValue
  -> ValStack
  -> Int
  -> ScopeStack
  -> ForkStack
  -> AuxState
  -> Either String (Array JValue)
vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc steps tos rest pathDepth scopes forkStack aux
  | steps >= maxSteps = Left "VM execution step limit exceeded"
  | pc < 0 || pc >= codeLen =
      case backtrack (steps + 1) forkStack aux of
        Done res -> res
        Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
          vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
  | otherwise =
      let
        steps1 = steps + 1
        nextPc = pc + 1
        op = unsafeIdx ops pc
      in
        case op of
          -- 0: OpField
          0 -> case rest of
            VEmpty -> Left "VM stack underflow on OpField"
            _ ->
              let k = unsafeIdx strPool (unsafeIdx args pc)
              in case evalField k tos of
                Left err ->
                  case raiseStr err steps1 forkStack (dropPath1 pathDepth aux) of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
                Right res ->
                  if pathDepth == 0 then
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res rest 0 scopes forkStack aux
                  else
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res rest pathDepth scopes forkStack (extendTopPath (PathKey k) aux)

          -- 1: OpLoadConst
          1 -> case rest of
            VEmpty -> Left "VM stack underflow on OpLoadConst"
            _ ->
              let v = unsafeIdx valPool (unsafeIdx args pc)
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v rest 0 scopes forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v rest pathDepth scopes forkStack (replacePath1Nothing aux)

          -- 2: OpPushConst
          2 ->
            let
              v = unsafeIdx valPool (unsafeIdx args pc)
              rest' = case rest of
                VEmpty -> VNil
                _ -> VCons tos rest
            in
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v rest' 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v rest' pathDepth scopes forkStack (pushPathNothing aux)

          -- 3: OpDup
          3 -> case rest of
            VEmpty -> Left "VM stack underflow on OpDup"
            _ ->
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos (VCons tos rest) 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos (VCons tos rest) pathDepth scopes forkStack (dupTopPath aux)

          -- 4: OpPop
          4 -> case rest of
            VEmpty -> Left "VM stack underflow on OpPop"
            VNil ->
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 JNull VEmpty 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 JNull VEmpty pathDepth scopes forkStack (dropPath1 pathDepth aux)
            VCons nextTos tailRest ->
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 nextTos tailRest 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 nextTos tailRest pathDepth scopes forkStack (dropPath1 pathDepth aux)

          -- 5: OpSwap
          5 -> case rest of
            VCons b tailRest ->
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 b (VCons tos tailRest) 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 b (VCons tos tailRest) pathDepth scopes forkStack (swapTopPath aux)
            _ -> Left "VM stack underflow on OpSwap"

          -- 6: OpOver
          6 -> case rest of
            VCons b _ ->
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 b (VCons tos rest) 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 b (VCons tos rest) pathDepth scopes forkStack (overTopPath aux)
            _ -> Left "VM stack underflow on OpOver"

          -- 7: OpJump
          7 ->
            vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen (unsafeIdx args pc) steps1 tos rest pathDepth scopes forkStack aux

          -- 8: OpJumpIfFalse
          8 -> case rest of
            VEmpty -> Left "VM stack underflow on OpJumpIfFalse"
            VNil ->
              let dstPc = if isTruthy tos then nextPc else unsafeIdx args pc
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 JNull VEmpty 0 scopes forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 JNull VEmpty pathDepth scopes forkStack (dropPath1 pathDepth aux)
            VCons nextTos tailRest ->
              let dstPc = if isTruthy tos then nextPc else unsafeIdx args pc
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 nextTos tailRest 0 scopes forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 nextTos tailRest pathDepth scopes forkStack (dropPath1 pathDepth aux)

          -- 9: OpJumpIfTrue
          9 -> case rest of
            VEmpty -> Left "VM stack underflow on OpJumpIfTrue"
            VNil ->
              let dstPc = if isTruthy tos then unsafeIdx args pc else nextPc
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 JNull VEmpty 0 scopes forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 JNull VEmpty pathDepth scopes forkStack (dropPath1 pathDepth aux)
            VCons nextTos tailRest ->
              let dstPc = if isTruthy tos then unsafeIdx args pc else nextPc
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 nextTos tailRest 0 scopes forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen dstPc steps1 nextTos tailRest pathDepth scopes forkStack (dropPath1 pathDepth aux)

          -- 10: OpBinOp
          10 -> case rest of
            VCons rhs tailRest -> case evalBinOpTag (unsafeIdx args pc) tos rhs of
              Left err ->
                case raiseStr err steps1 forkStack (dropPath2 pathDepth aux) of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              Right res ->
                if pathDepth == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest 0 scopes forkStack aux
                else
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest pathDepth scopes forkStack (replacePath2Nothing aux)
            _ -> Left "VM stack underflow on OpBinOp"

          -- 11: OpEach
          11 -> case rest of
            VEmpty -> Left "VM stack underflow on OpEach"
            _ ->
              let Tuple mPath aux1 = popPathOpt pathDepth aux
              in case tos of
                JArr arr ->
                  let alen = Array.length arr
                  in if alen == 0 then
                       case backtrack steps1 forkStack aux1 of
                         Done res -> res
                         Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                           vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
                     else
                       let
                         firstElem = unsafeIdx arr 0
                         forkStack2 =
                           if alen > 1 then
                             FCons (ForkIterArr arr 1 nextPc mPath) (mkSnap JNull rest pathDepth scopes aux1) forkStack
                           else forkStack
                       in
                         if pathDepth == 0 then
                           vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 firstElem rest 0 scopes forkStack2 aux1
                         else
                           let childPath = map (\p -> Array.snoc p (PathIdx 0.0)) mPath
                           in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 firstElem rest pathDepth scopes forkStack2 (pushPathTracked childPath aux1)
                JObj pairs ->
                  let plen = Array.length pairs
                  in if plen == 0 then
                       case backtrack steps1 forkStack aux1 of
                         Done res -> res
                         Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                           vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
                     else
                       let
                         Tuple k0 v0 = unsafeIdx pairs 0
                         forkStack2 =
                           if plen > 1 then
                             FCons (ForkIterObj pairs 1 nextPc mPath) (mkSnap JNull rest pathDepth scopes aux1) forkStack
                           else forkStack
                       in
                         if pathDepth == 0 then
                           vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v0 rest 0 scopes forkStack2 aux1
                         else
                           let childPath = map (\p -> Array.snoc p (PathKey k0)) mPath
                           in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v0 rest pathDepth scopes forkStack2 (pushPathTracked childPath aux1)
                _ ->
                  case raiseStr ("Cannot iterate over " <> jqType tos <> " (" <> valueToString tos <> ")") steps1 forkStack aux1 of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 12: OpIndex
          12 -> case rest of
            VCons target tailRest -> case evalIndex tos target of
              Left err ->
                case raiseStr err steps1 forkStack (dropPath2 pathDepth aux) of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              Right res ->
                if pathDepth == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest 0 scopes forkStack aux
                else
                  let Tuple targetPath auxBase = popPath2Second aux
                  in case targetPath of
                    Nothing ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest pathDepth scopes forkStack (pushPathNothing auxBase)
                    Just p -> case indexToPathSeg tos target of
                      Left err ->
                        case raiseStr err steps1 forkStack auxBase of
                          Done res2 -> res2
                          Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                            vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
                      Right seg ->
                        vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest pathDepth scopes forkStack (pushPathTracked (Just (Array.snoc p seg)) auxBase)
            _ -> Left "VM stack underflow on OpIndex"

          -- 13: OpLoadVar
          13 -> case rest of
            VEmpty -> Left "VM stack underflow on OpLoadVar"
            _ ->
              let vid = unsafeIdx args pc
              in case lookupVar vid scopes of
                Just v ->
                  if pathDepth == 0 then
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v rest 0 scopes forkStack aux
                  else
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v rest pathDepth scopes forkStack (replacePath1Nothing aux)
                Nothing ->
                  let dispName = unsafeIdx strPool (unsafeIdx args2 pc)
                  in case raiseStr ("$" <> dispName <> " is not defined") steps1 forkStack (dropPath1 pathDepth aux) of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 14: OpBindVar
          14 -> case rest of
            VEmpty -> Left "VM stack underflow on OpBindVar"
            VNil ->
              let scopes' = bindVarTop (unsafeIdx args pc) tos scopes
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 JNull VEmpty 0 scopes' forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 JNull VEmpty pathDepth scopes' forkStack (dropPath1 pathDepth aux)
            VCons nextTos tailRest ->
              let scopes' = bindVarTop (unsafeIdx args pc) tos scopes
              in if pathDepth == 0 then
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 nextTos tailRest 0 scopes' forkStack aux
                 else
                   vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 nextTos tailRest pathDepth scopes' forkStack (dropPath1 pathDepth aux)

          -- 15: OpPushScope
          15 ->
            vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth (SCons emptyScope scopes) forkStack aux

          -- 16: OpPopScope
          16 ->
            vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth (popTopScope scopes) forkStack aux

          -- 17: OpCall0 (0-argument function call fast path)
          17 ->
            let fid = unsafeIdx args pc
            in case lookupFunc fid scopes of
              Nothing ->
                let dispName = unsafeIdx strPool (unsafeIdx args2 pc)
                in case raiseStr (dispName <> " is not defined") steps1 forkStack aux of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              Just fn@(Closure bodyPc _ capturedScopes selfKey) ->
                let
                  calleeFuncs = case selfKey of
                    Just sk -> FAssocCons sk fn FAssocNil
                    Nothing -> FAssocNil
                  calleeFrame = ScopeFrame VAssocNil calleeFuncs SAssocNil
                  aux' = pushCallFrame nextPc scopes aux
                in
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen bodyPc steps1 tos rest pathDepth (SCons calleeFrame capturedScopes) forkStack aux'

          -- 18: OpRet
          18 -> case aux of
            AuxState ps callStack cs ls colls reds alts lims outs nfid -> case callStack of
              CNil -> Left "VM call stack underflow on OpRet"
              CCons retPc savedScopes restCalls ->
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen retPc steps1 tos rest pathDepth savedScopes forkStack (AuxState ps restCalls cs ls colls reds alts lims outs nfid)
            AuxNone -> Left "VM internal error: AuxNone on OpRet"

          -- 19: OpBuiltin0Tag
          19 -> case rest of
            VEmpty -> Left "VM stack underflow on OpBuiltin0"
            _ -> case evalBuiltin0Tag (unsafeIdx args pc) tos of
              Left err ->
                case raiseStr err steps1 forkStack (dropPath1 pathDepth aux) of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              Right res ->
                if pathDepth == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res rest 0 scopes forkStack aux
                else
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res rest pathDepth scopes forkStack (replacePath1Nothing aux)

          -- 20: OpBuiltin1Tag
          20 -> case rest of
            VCons targetVal tailRest -> case evalBuiltin1Tag (unsafeIdx args pc) tos targetVal of
              Left err ->
                case raiseStr err steps1 forkStack (dropPath2 pathDepth aux) of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              Right res ->
                if pathDepth == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest 0 scopes forkStack aux
                else
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest pathDepth scopes forkStack (replacePath2Nothing aux)
            _ -> Left "VM stack underflow on OpBuiltin1"

          -- 21: OpFork
          21 ->
            let
              target = unsafeIdx args pc
              forkStack' = FCons (ForkPc target) (mkSnap tos rest pathDepth scopes aux) forkStack
            in
              vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack' aux

          -- 22: OpBacktrack
          22 -> case forkStack of
            FCons (ForkPc targetPc) (SavedSnapshot sTos sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
              case aux of
                AuxState _ _ _ _ colls reds alts lims outs nfid ->
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen targetPc steps1 sTos sRest sPd sScopes restForks (AuxState sPs sCallS sCatchS sLabelS colls reds alts lims outs nfid)
                AuxNone -> Left "VM internal error: AuxNone"
            FCons (ForkIterArr arr idx nextPc2 basePath) snap@(SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
              let alen = Array.length arr
              in if idx >= 0 && idx < alen then
                   case aux of
                     AuxState _ _ _ _ colls reds alts lims outs nfid ->
                       let
                         elem = unsafeIdx arr idx
                         forks' =
                           if idx + 1 < alen then
                             FCons (ForkIterArr arr (idx + 1) nextPc2 basePath) snap restForks
                           else restForks
                         ps' = if sPd > 0 then PathCons (map (\p -> Array.snoc p (PathIdx (Int.toNumber idx))) basePath) sPs else sPs
                       in
                         vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc2 steps1 elem sRest sPd sScopes forks' (AuxState ps' sCallS sCatchS sLabelS colls reds alts lims outs nfid)
                     AuxNone -> Left "VM internal error: AuxNone"
                 else
                   case backtrack steps1 forkStack aux of
                     Done res -> res
                     Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                       vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
            FCons (ForkIterObj pairs idx nextPc2 basePath) snap@(SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
              let plen = Array.length pairs
              in if idx >= 0 && idx < plen then
                   case aux of
                     AuxState _ _ _ _ colls reds alts lims outs nfid ->
                       let
                         Tuple k v = unsafeIdx pairs idx
                         forks' =
                           if idx + 1 < plen then
                             FCons (ForkIterObj pairs (idx + 1) nextPc2 basePath) snap restForks
                           else restForks
                         ps' = if sPd > 0 then PathCons (map (\p -> Array.snoc p (PathKey k)) basePath) sPs else sPs
                       in
                         vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc2 steps1 v sRest sPd sScopes forks' (AuxState ps' sCallS sCatchS sLabelS colls reds alts lims outs nfid)
                     AuxNone -> Left "VM internal error: AuxNone"
                 else
                   case backtrack steps1 forkStack aux of
                     Done res -> res
                     Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                       vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
            FCons (ForkRange cur upto stepVal nextPc2) snap@(SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
              let
                inBounds =
                  if stepVal > 0.0 then cur < upto
                  else if stepVal < 0.0 then cur > upto
                  else false
              in
                if inBounds then
                  case aux of
                    AuxState _ _ _ _ colls reds alts lims outs nfid ->
                      let
                        nextCur = cur + stepVal
                        more = if stepVal > 0.0 then nextCur < upto else nextCur > upto
                        forks' =
                          if more then FCons (ForkRange nextCur upto stepVal nextPc2) snap restForks
                          else restForks
                        ps' = if sPd > 0 then PathCons Nothing sPs else sPs
                      in
                        vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc2 steps1 (JNum cur) sRest sPd sScopes forks' (AuxState ps' sCallS sCatchS sLabelS colls reds alts lims outs nfid)
                    AuxNone -> Left "VM internal error: AuxNone"
                else
                  case backtrack steps1 restForks (restoreAuxBase sPs sCallS sCatchS sLabelS aux) of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
            FCons (ForkCollect endPc) (SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
              case aux of
                AuxState _ _ _ _ (CollCons acc restCollect) reds alts lims outs nfid ->
                  let
                    arrVal = JArr (valListRevToArray acc)
                    ps' = if sPd > 0 then PathCons Nothing sPs else sPs
                  in
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 arrVal sRest sPd sScopes restForks (AuxState ps' sCallS sCatchS sLabelS restCollect reds alts lims outs nfid)
                _ -> Left "VM internal error: empty collectStack"
            _ ->
              case backtrack steps1 forkStack aux of
                Done res -> res
                Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 23: OpEmit
          23 -> case rest of
            VEmpty -> Left "VM stack underflow on OpEmit"
            _ ->
              let aux1 = pushOutput tos (dropPath1 pathDepth aux)
              in case backtrack steps1 forkStack aux1 of
                Done res -> res
                Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 24: OpCollectPush
          24 -> case rest of
            VEmpty -> Left "VM stack underflow on OpCollectPush"
            _ -> case dropPath1 pathDepth aux of
              AuxState ps callS cs ls (CollCons acc restColls) reds alts lims outs nfid ->
                let colls' = CollCons (VLCons tos acc) restColls
                in case forkStack of
                  FCons (ForkIterArr arr idx nextPc2 basePath) snap@(SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
                    let alen = Array.length arr
                    in if idx >= 0 && idx < alen then
                         let
                           elem = unsafeIdx arr idx
                           forks' =
                             if idx + 1 < alen then
                               FCons (ForkIterArr arr (idx + 1) nextPc2 basePath) snap restForks
                             else restForks
                           ps' = if sPd > 0 then PathCons (map (\p -> Array.snoc p (PathIdx (Int.toNumber idx))) basePath) sPs else sPs
                         in
                           vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc2 steps1 elem sRest sPd sScopes forks' (AuxState ps' sCallS sCatchS sLabelS colls' reds alts lims outs nfid)
                       else
                         case backtrack steps1 forkStack (AuxState ps callS cs ls colls' reds alts lims outs nfid) of
                           Done res -> res
                           Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                             vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
                  FCons (ForkIterObj pairs idx nextPc2 basePath) snap@(SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
                    let plen = Array.length pairs
                    in if idx >= 0 && idx < plen then
                         let
                           Tuple k v2 = unsafeIdx pairs idx
                           forks' =
                             if idx + 1 < plen then
                               FCons (ForkIterObj pairs (idx + 1) nextPc2 basePath) snap restForks
                             else restForks
                           ps' = if sPd > 0 then PathCons (map (\p -> Array.snoc p (PathKey k)) basePath) sPs else sPs
                         in
                           vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc2 steps1 v2 sRest sPd sScopes forks' (AuxState ps' sCallS sCatchS sLabelS colls' reds alts lims outs nfid)
                       else
                         case backtrack steps1 forkStack (AuxState ps callS cs ls colls' reds alts lims outs nfid) of
                           Done res -> res
                           Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                             vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
                  FCons (ForkCollect endPc) (SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
                    let
                      arrVal = JArr (valListRevToArray (VLCons tos acc))
                      ps' = if sPd > 0 then PathCons Nothing sPs else sPs
                    in
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 arrVal sRest sPd sScopes restForks (AuxState ps' sCallS sCatchS sLabelS restColls reds alts lims outs nfid)
                  _ ->
                    case backtrack steps1 forkStack (AuxState ps callS cs ls colls' reds alts lims outs nfid) of
                      Done res -> res
                      Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                        vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              _ -> Left "VM internal error: OpCollectPush with empty collectStack"

          -- 25: OpObjNew
          25 ->
            let
              rest' = case rest of
                VEmpty -> VNil
                _ -> VCons tos rest
            in
              if pathDepth == 0 then
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 (JObj []) rest' 0 scopes forkStack aux
              else
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 (JObj []) rest' pathDepth scopes forkStack (pushPathNothing aux)

          -- 26: OpObjSet
          26 -> case rest of
            VCons vVal (VCons objVal tailRest) -> case tos, objVal of
              JStr k, JObj pairs ->
                let res = JObj (objSet k vVal pairs)
                in if pathDepth == 0 then
                     vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest 0 scopes forkStack aux
                   else
                     vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res tailRest pathDepth scopes forkStack (replacePath3Nothing aux)
              _, JObj _ ->
                case raiseStr ("Cannot use " <> jqType tos <> " (" <> valueToString tos <> ") as object key") steps1 forkStack (dropPath3 pathDepth aux) of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              _, _ -> Left "VM internal error: OpObjSet target is not object"
            _ -> Left "VM stack underflow on OpObjSet"

          -- 27: OpUnaryNeg
          27 -> case rest of
            VEmpty -> Left "VM stack underflow on OpUnaryNeg"
            _ -> case evalUnaryNeg tos of
              Left err ->
                case raiseStr err steps1 forkStack (dropPath1 pathDepth aux) of
                  Done res -> res
                  Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'
              Right res ->
                if pathDepth == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res rest 0 scopes forkStack aux
                else
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 res rest pathDepth scopes forkStack (replacePath1Nothing aux)

          -- 28: CtrlCollectStart
          28 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlCollectStart"
            _ ->
              let
                endPc = unsafeIdx args pc
                aux1 = dropPath1 pathDepth aux
                forkStack' = FCons (ForkCollect endPc) (mkSnap JNull rest pathDepth scopes aux1) forkStack
              in case aux1 of
                AuxState ps callS cs ls colls reds alts lims outs nfid ->
                  let ps' = if pathDepth > 0 then PathCons Nothing ps else ps
                  in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack' (AuxState ps' callS cs ls (CollCons VLNil colls) reds alts lims outs nfid)
                AuxNone -> Left "VM internal error: AuxNone"

          -- 29: CtrlReducePrep
          29 ->
            let slotId = unsafeIdx args pc
            in case lookupSlot slotId scopes of
              Nothing -> Left "VM internal error: missing reduce slot"
              Just fid -> case aux of
                AuxState ps callS cs ls colls reds alts lims outs nfid -> case swapReduceVal fid JNull reds of
                  Nothing -> Left "VM internal error: CtrlReducePrep missing reduceStack frame"
                  Just (Tuple acc reds') ->
                    let
                      rest' = case rest of
                        VEmpty -> VNil
                        _ -> VCons tos rest
                      ps' = if pathDepth > 0 then PathCons Nothing ps else ps
                    in
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 acc rest' pathDepth scopes forkStack (AuxState ps' callS cs ls colls reds' alts lims outs nfid)
                AuxNone -> Left "VM internal error: AuxNone"

          -- 30: CtrlReduceStore
          30 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlReduceStore"
            _ ->
              let slotId = unsafeIdx args pc
              in case lookupSlot slotId scopes of
                Nothing -> Left "VM internal error: missing reduce slot on store"
                Just fid -> case dropPath1 pathDepth aux of
                  AuxState ps callS cs ls colls reds alts lims outs nfid -> case swapReduceVal fid tos reds of
                    Nothing -> Left "VM internal error: CtrlReduceStore missing reduceStack frame"
                    Just (Tuple _ reds') ->
                      let
                        aux' = AuxState ps callS cs ls colls reds' alts lims outs nfid
                      in case rest of
                        VNil -> vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 JNull VEmpty pathDepth scopes forkStack aux'
                        VCons nextTos tailRest -> vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 nextTos tailRest pathDepth scopes forkStack aux'
                        VEmpty -> Left "VM stack underflow on CtrlReduceStore"
                  AuxNone -> Left "VM internal error: AuxNone"

          -- 31: CtrlSelectType
          31 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlSelectType"
            _ ->
              let
                tag = unsafeIdx args pc
                ok = matchesTypeTag tag tos
              in
                if ok then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack aux
                else
                  case backtrack steps1 forkStack aux of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 32: CtrlBranchContainer
          32 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlBranchContainer"
            _ -> case tos of
              JObj _ ->
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen (unsafeIdx args pc) steps1 tos rest pathDepth scopes forkStack aux
              JArr _ ->
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen (unsafeIdx args2 pc) steps1 tos rest pathDepth scopes forkStack aux
              _ ->
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack aux

          -- 33: CtrlRecurse0 (.. / recurse/0 with exact pre-order DFS and path(..) support)
          33 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlRecurse0"
            _ -> case tos of
              JArr arr ->
                if Array.length arr == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack aux
                else
                  let
                    Tuple mPath auxBelow = popPathOpt pathDepth aux
                    forkStack' = FCons (ForkIterArr arr 0 pc mPath) (mkSnap JNull rest pathDepth scopes auxBelow) forkStack
                  in
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack' aux
              JObj pairs ->
                if Array.length pairs == 0 then
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack aux
                else
                  let
                    Tuple mPath auxBelow = popPathOpt pathDepth aux
                    forkStack' = FCons (ForkIterObj pairs 0 pc mPath) (mkSnap JNull rest pathDepth scopes auxBelow) forkStack
                  in
                    vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack' aux
              _ ->
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 tos rest pathDepth scopes forkStack aux

          -- 34: CtrlUpdateField (.k |= rhs)
          34 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlUpdateField"
            _ ->
              let
                k = unsafeIdx strPool (unsafeIdx args pc)
                endPc = unsafeIdx args2 pc
                aux1 = dropPath1 pathDepth aux
              in case tos of
                JObj pairs ->
                  let
                    oldVal = fromMaybe JNull (objLookup k pairs)
                  in case aux1 of
                    AuxState ps callS cs ls colls reds alts lims outs nfid ->
                      let
                        fk = ForkUpdateField k tos endPc (collLen colls) (redLen reds) (altLen alts) (limLen lims)
                        forkStack' = FCons fk (mkSnap JNull rest pathDepth scopes aux1) forkStack
                        aux2 = if pathDepth > 0 then AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid else aux1
                      in
                        vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 oldVal rest pathDepth scopes forkStack' aux2
                    AuxNone -> Left "VM internal error: AuxNone"
                JNull -> case aux1 of
                  AuxState ps callS cs ls colls reds alts lims outs nfid ->
                    let
                      fk = ForkUpdateField k JNull endPc (collLen colls) (redLen reds) (altLen alts) (limLen lims)
                      forkStack' = FCons fk (mkSnap JNull rest pathDepth scopes aux1) forkStack
                      aux2 = if pathDepth > 0 then AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid else aux1
                    in
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 JNull rest pathDepth scopes forkStack' aux2
                  AuxNone -> Left "VM internal error: AuxNone"
                _ ->
                  case raiseStr ("Cannot index " <> jqType tos <> " with string \"" <> k <> "\"") steps1 forkStack aux1 of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 35: CtrlUpdateFieldDone
          35 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlUpdateFieldDone"
            _ -> case popToUpdateField forkStack of
              Nothing -> Left "VM internal error: missing ForkUpdateField"
              Just (Tuple (ForkUpdateField k origRoot endPc collD redD altD limD) (Tuple (SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks)) ->
                let
                  updated = case origRoot of
                    JObj pairs -> JObj (objSet k tos pairs)
                    _ -> JObj [ Tuple k tos ]
                  aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD aux
                in
                  vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 updated sRest sPd sScopes restForks aux'
              Just _ -> Left "VM internal error: bad ForkUpdateField"

          -- 36: CtrlMapValues (map_values(f) / .[] |= f)
          36 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlMapValues"
            _ ->
              let
                endPc = unsafeIdx args pc
                aux1 = dropPath1 pathDepth aux
              in case tos of
                JObj pairs ->
                  if Array.length pairs == 0 then
                    let aux2 = pushPathOpt pathDepth Nothing aux1
                    in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 (JObj []) rest pathDepth scopes forkStack aux2
                  else case aux1 of
                    AuxState ps callS cs ls colls reds alts lims outs nfid ->
                      let
                        Tuple k0 v0 = unsafeIdx pairs 0
                        fk = ForkMapObj pairs 0 k0 PLNil nextPc endPc (collLen colls) (redLen reds) (altLen alts) (limLen lims)
                        forkStack' = FCons fk (mkSnap JNull rest pathDepth scopes aux1) forkStack
                        aux2 = if pathDepth > 0 then AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid else aux1
                      in
                        vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v0 rest pathDepth scopes forkStack' aux2
                    AuxNone -> Left "VM internal error: AuxNone"
                JArr arr ->
                  if Array.length arr == 0 then
                    let aux2 = pushPathOpt pathDepth Nothing aux1
                    in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 (JArr []) rest pathDepth scopes forkStack aux2
                  else case aux1 of
                    AuxState ps callS cs ls colls reds alts lims outs nfid ->
                      let
                        v0 = unsafeIdx arr 0
                        fk = ForkMapArr arr 0 VLNil nextPc endPc (collLen colls) (redLen reds) (altLen alts) (limLen lims)
                        forkStack' = FCons fk (mkSnap JNull rest pathDepth scopes aux1) forkStack
                        aux2 = if pathDepth > 0 then AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid else aux1
                      in
                        vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen nextPc steps1 v0 rest pathDepth scopes forkStack' aux2
                    AuxNone -> Left "VM internal error: AuxNone"
                _ ->
                  case raiseStr ("Cannot iterate over " <> jqType tos <> " (" <> valueToString tos <> ")") steps1 forkStack aux1 of
                    Done res -> res
                    Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                      vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

          -- 37: CtrlMapValuesDone
          37 -> case rest of
            VEmpty -> Left "VM stack underflow on CtrlMapValuesDone"
            _ -> case popToMapValues forkStack of
              Nothing -> Left "VM internal error: missing ForkMapValues"
              Just (Tuple kind (Tuple snap@(SavedSnapshot _ sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks)) ->
                case kind of
                  ForkMapObj pairs idx curKey acc bodyPc endPc collD redD altD limD ->
                    let
                      acc' = PLCons curKey tos acc
                      nextIdx = idx + 1
                      aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD aux
                    in
                      if nextIdx < Array.length pairs then
                        let
                          Tuple nextK nextV = unsafeIdx pairs nextIdx
                          forkStack' = FCons (ForkMapObj pairs nextIdx nextK acc' bodyPc endPc collD redD altD limD) snap restForks
                        in
                          vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen bodyPc steps1 nextV sRest sPd sScopes forkStack' aux'
                      else
                        let resObj = JObj (pairListRevToArray acc')
                        in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 resObj sRest sPd sScopes restForks aux'
                  ForkMapArr arr idx acc bodyPc endPc collD redD altD limD ->
                    let
                      acc' = VLCons tos acc
                      nextIdx = idx + 1
                      aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD aux
                    in
                      if nextIdx < Array.length arr then
                        let
                          nextV = unsafeIdx arr nextIdx
                          forkStack' = FCons (ForkMapArr arr nextIdx acc' bodyPc endPc collD redD altD limD) snap restForks
                        in
                          vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen bodyPc steps1 nextV sRest sPd sScopes forkStack' aux'
                      else
                        let resArr = JArr (valListRevToArray acc')
                        in vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen endPc steps1 resArr sRest sPd sScopes restForks aux'
                  _ -> Left "VM internal error: bad ForkMapValues"

          -- 38: OpExtra (OpCall with args, B0Format, and cold CtrlInstr)
          _ ->
            let extraInstr = unsafeIdx extraPool (unsafeIdx args pc)
            in case execExtra extraInstr nextPc steps1 tos rest pathDepth scopes forkStack aux of
              Done res -> res
              Loop (VMState pc' s' t' r' pd' sc' fk' ax') ->
                vmLoop maxSteps ops args args2 strPool valPool extraPool codeLen pc' s' t' r' pd' sc' fk' ax'

matchesTypeTag :: Int -> JValue -> Boolean
matchesTypeTag tag v = case tag of
  0 -> case v of
    JNull -> true
    _ -> false
  1 -> case v of
    JBool _ -> true
    _ -> false
  2 -> case v of
    JNum _ -> true
    _ -> false
  3 -> case v of
    JStr _ -> true
    _ -> false
  4 -> case v of
    JArr _ -> true
    _ -> false
  5 -> case v of
    JObj _ -> true
    _ -> false
  6 -> case v of
    JArr _ -> true
    JObj _ -> true
    _ -> false
  _ -> case v of
    JArr _ -> false
    JObj _ -> false
    _ -> true

-- | Cold opcode handler: OpCall with args, B0Format, and cold CtrlInstr.
execExtra :: Instr -> Int -> Int -> JValue -> ValStack -> Int -> ScopeStack -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
execExtra instr nextPc steps tos rest pathDepth scopes forkStack aux = case instr of
  OpCall fid dispName argPcs -> case lookupFunc fid scopes of
    Nothing -> raiseStr (dispName <> " is not defined") steps forkStack aux
    Just fn@(Closure bodyPc paramSpecs capturedScopes selfKey) ->
      let
        paramFuncs = bindParamThunks paramSpecs argPcs scopes
        calleeFuncs = case selfKey of
          Just sk -> FAssocCons sk fn paramFuncs
          Nothing -> paramFuncs
        calleeFrame = ScopeFrame VAssocNil calleeFuncs SAssocNil
        aux' = pushCallFrame nextPc scopes aux
      in
        Loop (VMState bodyPc steps tos rest pathDepth (SCons calleeFrame capturedScopes) forkStack aux')

  OpBuiltin0 (B0Format fmt) -> case rest of
    VEmpty -> Done (Left "VM stack underflow on B0Format")
    _ -> case evalFormat fmt tos of
      Left err -> raiseStr err steps forkStack (dropPath1 pathDepth aux)
      Right res ->
        if pathDepth == 0 then
          Loop (VMState nextPc steps res rest 0 scopes forkStack aux)
        else
          Loop (VMState nextPc steps res rest pathDepth scopes forkStack (replacePath1Nothing aux))

  OpCtrl ci -> execCtrl ci nextPc steps tos rest pathDepth scopes forkStack aux

  _ -> Done (Left "VM internal error: unexpected instruction in extraPool")

-- | Cold control-flow, path, range, slice, def, and general update handler.
execCtrl :: CtrlInstr -> Int -> Int -> JValue -> ValStack -> Int -> ScopeStack -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
execCtrl ci nextPc steps tos rest pathDepth scopes forkStack aux = case ci of
  CtrlSlice hasStart hasEnd -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlSlice (target)")
    _ ->
      let
        target = tos
        Tuple mPath a0 = popPathOpt pathDepth aux
        step1 =
          if hasEnd then case rest of
            VCons eVal s1 -> Right { mEnd: Just eVal, s: s1, a: dropPath1 pathDepth a0 }
            _ -> Left "VM stack underflow on CtrlSlice (end)"
          else Right { mEnd: Nothing, s: rest, a: a0 }
      in
        case step1 of
          Left err -> Done (Left err)
          Right r1 ->
            let
              step2 =
                if hasStart then case r1.s of
                  VCons sVal s2 -> Right { mStart: Just sVal, s: s2, a: dropPath1 pathDepth r1.a }
                  _ -> Left "VM stack underflow on CtrlSlice (start)"
                else Right { mStart: Nothing, s: r1.s, a: r1.a }
            in
              case step2 of
                Left err -> Done (Left err)
                Right r2 ->
                  let
                    tailRest = r2.s
                    auxBase = r2.a
                  in
                    case evalSlice r2.mStart r1.mEnd target of
                      Left err -> raiseStr err steps forkStack auxBase
                      Right res ->
                        if pathDepth == 0 then
                          Loop (VMState nextPc steps res tailRest 0 scopes forkStack auxBase)
                        else
                          case mPath of
                            Nothing -> Loop (VMState nextPc steps res tailRest pathDepth scopes forkStack (pushPathNothing auxBase))
                            Just p -> case sliceToPathSeg r2.mStart r1.mEnd target of
                              Left err -> raiseStr err steps forkStack auxBase
                              Right seg -> Loop (VMState nextPc steps res tailRest pathDepth scopes forkStack (pushPathTracked (Just (Array.snoc p seg)) auxBase))

  CtrlToStringInterp -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlToStringInterp")
    _ ->
      if pathDepth == 0 then
        Loop (VMState nextPc steps (JStr (valueToString tos)) rest 0 scopes forkStack aux)
      else
        Loop (VMState nextPc steps (JStr (valueToString tos)) rest pathDepth scopes forkStack (replacePath1Nothing aux))

  CtrlStrConcat -> case rest of
    VCons rhs tailRest -> case tos, rhs of
      JStr sa, JStr sb ->
        if pathDepth == 0 then
          Loop (VMState nextPc steps (JStr (sa <> sb)) tailRest 0 scopes forkStack aux)
        else
          Loop (VMState nextPc steps (JStr (sa <> sb)) tailRest pathDepth scopes forkStack (replacePath2Nothing aux))
      _, _ -> raiseStr "Internal error: non-string in string interpolation" steps forkStack (dropPath2 pathDepth aux)
    _ -> Done (Left "VM stack underflow on CtrlStrConcat")

  CtrlDefFunc fnId bodyPc paramSpecs ->
    let fn = Closure bodyPc paramSpecs scopes (Just fnId)
    in Loop (VMState nextPc steps tos rest pathDepth (bindFuncTop fnId fn scopes) forkStack aux)

  CtrlAltStart rhsPc slotId -> case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid ->
      let
        forkStack' = FCons (ForkAlt rhsPc nfid) (mkSnap tos rest pathDepth scopes aux) forkStack
        aux' = AuxState ps callS cs ls colls reds (AltCons nfid false alts) lims outs (nfid + 1)
      in
        Loop (VMState nextPc steps tos rest pathDepth (pushSlotScope slotId nfid scopes) forkStack' aux')
    AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlAltCheck slotId -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlAltCheck")
    _ ->
      if isTruthy tos then
        case lookupSlot slotId scopes of
          Nothing -> Done (Left "VM internal error: missing alt slot")
          Just fid -> case aux of
            AuxState ps callS cs ls colls reds alts lims outs nfid ->
              Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack (AuxState ps callS cs ls colls reds (markAltFound fid alts) lims outs nfid))
            AuxNone -> Done (Left "VM internal error: AuxNone")
      else
        backtrack steps forkStack aux

  CtrlReduceStart endPc slotId -> case rest of
    VCons input tailRest ->
      let auxBase = dropPath2 pathDepth aux
      in case auxBase of
        AuxState ps callS cs ls colls reds alts lims outs nfid ->
          let
            forkStack' = FCons (ForkReduce endPc nfid) (mkSnap JNull tailRest pathDepth scopes auxBase) forkStack
            ps' = if pathDepth > 0 then PathCons Nothing ps else ps
            aux' = AuxState ps' callS cs ls colls (RedCons nfid tos reds) alts lims outs (nfid + 1)
          in
            Loop (VMState nextPc steps input tailRest pathDepth (pushSlotScope slotId nfid scopes) forkStack' aux')
        AuxNone -> Done (Left "VM internal error: AuxNone")
    _ -> Done (Left "VM stack underflow on CtrlReduceStart")

  CtrlForeachStart slotId -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlForeachStart")
    _ ->
      let aux1 = dropPath1 pathDepth aux
      in case aux1 of
        AuxState ps callS cs ls colls reds alts lims outs nfid ->
          let
            Tuple nextTos nextRest = case rest of
              VNil -> Tuple JNull VEmpty
              VCons b t -> Tuple b t
              VEmpty -> Tuple JNull VEmpty
            forkStack' = FCons (ForkForeachCleanup nfid) (mkSnap nextTos nextRest pathDepth scopes aux1) forkStack
            aux' = AuxState ps callS cs ls colls (RedCons nfid tos reds) alts lims outs (nfid + 1)
          in
            Loop (VMState nextPc steps nextTos nextRest pathDepth (pushSlotScope slotId nfid scopes) forkStack' aux')
        AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlForeachPrep slotId -> case lookupSlot slotId scopes of
    Nothing -> Done (Left "VM internal error: missing foreach slot")
    Just fid -> case aux of
      AuxState ps callS cs ls colls reds alts lims outs nfid -> case swapReduceVal fid JNull reds of
        Nothing -> Done (Left "VM internal error: CtrlForeachPrep missing reduceStack frame")
        Just (Tuple acc reds') ->
          let
            rest' = case rest of
              VEmpty -> VNil
              _ -> VCons tos rest
            ps' = if pathDepth > 0 then PathCons Nothing ps else ps
          in
            Loop (VMState nextPc steps acc rest' pathDepth scopes forkStack (AuxState ps' callS cs ls colls reds' alts lims outs nfid))
      AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlForeachStore slotId -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlForeachStore")
    _ -> case lookupSlot slotId scopes of
      Nothing -> Done (Left "VM internal error: missing foreach slot on store")
      Just fid -> case aux of
        AuxState ps callS cs ls colls reds alts lims outs nfid -> case swapReduceVal fid tos reds of
          Nothing -> Done (Left "VM internal error: CtrlForeachStore missing reduceStack frame")
          Just (Tuple _ reds') ->
            Loop (VMState nextPc steps tos rest pathDepth scopes forkStack (AuxState ps callS cs ls colls reds' alts lims outs nfid))
        AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlTryBegin catchPc -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlTryBegin")
    _ ->
      let Tuple mPath aux1 = popPathOpt pathDepth aux
      in case aux1 of
        AuxState ps callS cs ls colls reds alts lims outs nfid ->
          let
            cs' = CatchCons catchPc (mkSnap JNull rest pathDepth scopes aux1)
              (forkLen forkStack) (collLen colls) (redLen reds) (altLen alts) (limLen lims) cs
            ps' = if pathDepth > 0 then PathCons mPath ps else ps
            aux' = AuxState ps' callS cs' ls colls reds alts lims outs nfid
          in
            Loop (VMState nextPc steps tos rest pathDepth scopes forkStack aux')
        AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlTryEnd -> case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid ->
      let
        cs' = case cs of
          CatchCons _ _ _ _ _ _ _ r -> r
          CatchNil -> CatchNil
      in
        Loop (VMState nextPc steps tos rest pathDepth scopes forkStack (AuxState ps callS cs' ls colls reds alts lims outs nfid))
    AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlLabelBegin slotId endPc -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlLabelBegin")
    _ ->
      let Tuple mPath aux1 = popPathOpt pathDepth aux
      in case aux1 of
        AuxState ps callS cs ls colls reds alts lims outs nfid ->
          let
            ls' = LabelCons nfid endPc (mkSnap JNull rest pathDepth scopes aux1)
              (forkLen forkStack) (collLen colls) (redLen reds) (altLen alts) (limLen lims) ls
            ps' = if pathDepth > 0 then PathCons mPath ps else ps
            aux' = AuxState ps' callS cs ls' colls reds alts lims outs (nfid + 1)
          in
            Loop (VMState nextPc steps tos rest pathDepth (pushSlotScope slotId nfid scopes) forkStack aux')
        AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlLabelEnd -> case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid ->
      let
        ls' = case ls of
          LabelCons _ _ _ _ _ _ _ _ r -> r
          LabelNil -> LabelNil
      in
        Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack (AuxState ps callS cs ls' colls reds alts lims outs nfid))
    AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlBreak slotId -> case lookupSlot slotId scopes of
    Nothing -> raiseStr "label is not defined" steps forkStack aux
    Just fid -> case aux of
      AuxState _ _ _ ls colls reds alts lims outs nfid -> case findLabel fid ls of
        Nothing -> raiseStr "label is not active" steps forkStack aux
        Just (Tuple (LabelCons _ _ snap forkD collD redD altD limD _) restLabels) ->
          case snap of
            SavedSnapshot _ _ sPathS _ _ sCallS sCatchS _ ->
              let
                aux' = AuxState sPathS sCallS sCatchS restLabels
                  (dropCollTo collD colls) (dropRedTo redD reds) (dropAltTo altD alts) (dropLimTo limD lims) outs nfid
                forks' = dropForkTo forkD forkStack
              in
                backtrack steps forks' aux'
        Just _ -> raiseStr "label is not active" steps forkStack aux
      AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlRange1 -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlRange1")
    _ -> startRange 0.0 tos 1.0 nextPc steps rest pathDepth scopes forkStack (dropPath1 pathDepth aux)

  CtrlRange2 -> case rest of
    VCons fromV tailRest ->
      let aux1 = dropPath2 pathDepth aux
      in case fromV of
        JNum f -> startRange f tos 1.0 nextPc steps tailRest pathDepth scopes forkStack aux1
        _ -> raiseStr "Range bounds must be numeric" steps forkStack aux1
    _ -> Done (Left "VM stack underflow on CtrlRange2")

  CtrlRange3 -> case rest of
    VCons uptoV (VCons fromV tailRest) ->
      let aux1 = dropPath3 pathDepth aux
      in case fromV, tos of
        JNum f, JNum s -> startRange f uptoV s nextPc steps tailRest pathDepth scopes forkStack aux1
        _, _ -> raiseStr "Range bounds must be numeric" steps forkStack aux1
    _ -> Done (Left "VM stack underflow on CtrlRange3")

  CtrlPathStart -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlPathStart")
    _ -> case aux of
      AuxState ps callS cs ls colls reds alts lims outs nfid ->
        let
          newDepth = pathDepth + 1
          newPathStack =
            if pathDepth == 0 then
              PathCons (Just []) (replicatePath (valStackLen rest) Nothing)
            else
              case ps of
                PathCons _ prest -> PathCons (Just []) prest
                PathNil -> PathCons (Just []) PathNil
          forkStack' = FCons ForkPathCleanup (mkSnap tos rest pathDepth scopes aux) forkStack
          aux' = AuxState newPathStack callS cs ls colls reds alts lims outs nfid
        in
          Loop (VMState nextPc steps tos rest newDepth scopes forkStack' aux')
      AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlPathEmit -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlPathEmit")
    _ ->
      let Tuple mPath aux1 = popPathOpt pathDepth aux
      in case mPath of
        Nothing -> raiseStr "Invalid path expression" steps forkStack aux1
        Just segs ->
          let
            newDepth = max 0 (pathDepth - 1)
            aux2 = case aux1 of
              AuxState ps callS cs ls colls reds alts lims outs nfid ->
                let ps' = if newDepth == 0 then PathNil else PathCons Nothing ps
                in AuxState ps' callS cs ls colls reds alts lims outs nfid
              AuxNone -> AuxNone
          in
            Loop (VMState nextPc steps (pathToJValue segs) rest newDepth scopes forkStack aux2)

  CtrlAssignApply -> case rest of
    VCons rhsVal (VCons rootVal tailRest) ->
      let aux1 = dropPath3 pathDepth aux
      in case tos of
        JArr rawPaths -> case applyAssignPaths rawPaths rhsVal rootVal of
          Left err -> raiseStr err steps forkStack aux1
          Right updated ->
            Loop (VMState nextPc steps updated tailRest pathDepth scopes forkStack (pushPathOpt pathDepth Nothing aux1))
        _ -> raiseStr "Invalid paths array in assignment" steps forkStack aux1
    _ -> Done (Left "VM stack underflow on CtrlAssignApply")

  CtrlLimitStart isNth slotId -> case rest of
    VCons input tailRest ->
      let Tuple mPath auxBase = popPath2SecondOpt pathDepth aux
      in if isNth then
           case tos of
             JNum n
               | Number.isNaN n || n < 0.0 -> raiseStr "nth doesn't support negative indices" steps forkStack auxBase
               | otherwise -> startLimitFrame n 1.0 slotId nextPc steps input mPath tailRest pathDepth scopes forkStack auxBase
             JNull -> raiseStr "nth doesn't support negative indices" steps forkStack auxBase
             _ -> raiseStr ("nth index must be a number, not " <> jqType tos) steps forkStack auxBase
         else
           case tos of
             JNum n
               | n == 0.0 -> backtrack steps forkStack auxBase
               | otherwise ->
                   let
                     remInit =
                       if Number.isNaN n || n < 0.0 || not (Number.isFinite n) then Number.infinity
                       else n
                   in
                     startLimitFrame 0.0 remInit slotId nextPc steps input mPath tailRest pathDepth scopes forkStack auxBase
             JNull -> startLimitFrame 0.0 Number.infinity slotId nextPc steps input mPath tailRest pathDepth scopes forkStack auxBase
             _ -> raiseStr ("limit count must be a number, not " <> jqType tos) steps forkStack auxBase
    _ -> Done (Left "VM stack underflow on CtrlLimitStart")

  CtrlLimitCheck slotId -> case lookupSlot slotId scopes of
    Nothing -> Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack aux)
    Just fid -> case aux of
      AuxState ps callS cs ls colls reds alts lims outs nfid -> case findLimit fid lims of
        Nothing -> Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack aux)
        Just (LimCons _ sk rem forkD collD redD altD limD _) ->
          if sk > 0.0 then
            if Number.isFinite sk then
              backtrack steps forkStack (AuxState ps callS cs ls colls reds alts (updateLimitRem fid (sk - 1.0) rem lims) outs nfid)
            else
              backtrack steps forkStack aux
          else if not (Number.isFinite rem) then
            Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack aux)
          else
            let rem' = rem - 1.0
            in if rem' <= 0.0 then
                 let
                   aux' = AuxState ps callS cs ls
                     (dropCollTo collD colls) (dropRedTo redD reds) (dropAltTo altD alts) (dropLimTo limD lims) outs nfid
                 in
                   Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) (dropForkTo forkD forkStack) aux')
               else
                 Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack (AuxState ps callS cs ls colls reds alts (updateLimitRem fid 0.0 rem' lims) outs nfid))
        Just LimNil -> Loop (VMState nextPc steps tos rest pathDepth (popTopScope scopes) forkStack aux)
      AuxNone -> Done (Left "VM internal error: AuxNone")

  CtrlGetPath -> case rest of
    VCons input tailRest ->
      let Tuple mPath auxBase = popPath2SecondOpt pathDepth aux
      in case jValueToPath tos of
        Left err -> raiseStr err steps forkStack auxBase
        Right segs -> case getPath segs input of
          Left err -> raiseStr err steps forkStack auxBase
          Right res ->
            if pathDepth == 0 then
              Loop (VMState nextPc steps res tailRest 0 scopes forkStack auxBase)
            else
              Loop (VMState nextPc steps res tailRest pathDepth scopes forkStack (pushPathTracked (map (\p -> p <> segs) mPath) auxBase))
    _ -> Done (Left "VM stack underflow on CtrlGetPath")

  CtrlSetPath -> case rest of
    VCons pVal (VCons input tailRest) ->
      let auxBase = dropPath3 pathDepth aux
      in case jValueToPath pVal of
        Left err -> raiseStr err steps forkStack auxBase
        Right segs -> case setPath segs tos input of
          Left err -> raiseStr err steps forkStack auxBase
          Right res ->
            if pathDepth == 0 then
              Loop (VMState nextPc steps res tailRest 0 scopes forkStack auxBase)
            else
              Loop (VMState nextPc steps res tailRest pathDepth scopes forkStack (pushPathNothing auxBase))
    _ -> Done (Left "VM stack underflow on CtrlSetPath")

  CtrlError0 -> case rest of
    VEmpty -> Done (Left "VM stack underflow on error/0")
    _ -> raiseError tos steps forkStack (dropPath1 pathDepth aux)

  CtrlError1 -> case rest of
    VCons _ _ -> raiseError tos steps forkStack (dropPath2 pathDepth aux)
    _ -> Done (Left "VM stack underflow on error/1")

  -- Native general pathExpr |= rhsExpr loop (zero JObj {r,d}, zero reduce/limit bytecode).
  CtrlUpdateStart endPc -> case rest of
    VCons rootVal tailRest ->
      let auxBase = dropPath2 pathDepth aux
      in case tos of
        JArr rawPaths ->
          let n = Array.length rawPaths
          in if n == 0 then
               Loop (VMState endPc steps rootVal tailRest pathDepth scopes forkStack (pushPathOpt pathDepth Nothing auxBase))
             else case decodePathsArray rawPaths of
               Left err -> raiseStr err steps forkStack auxBase
               Right segsArr -> case getPath (unsafeIdx segsArr 0) rootVal of
                 Left err -> raiseStr err steps forkStack auxBase
                 Right curVal -> case auxBase of
                   AuxState ps callS cs ls colls reds alts lims outs nfid ->
                     let
                       fk = ForkUpdate segsArr 0 rootVal PSNil nextPc endPc (collLen colls) (redLen reds) (altLen alts) (limLen lims)
                       forkStack' = FCons fk (mkSnap JNull tailRest pathDepth scopes auxBase) forkStack
                       aux2 = if pathDepth > 0 then AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid else auxBase
                     in
                       Loop (VMState nextPc steps curVal tailRest pathDepth scopes forkStack' aux2)
                   AuxNone -> Done (Left "VM internal error: AuxNone")
        _ -> raiseStr "Invalid paths array in update" steps forkStack auxBase
    _ -> Done (Left "VM stack underflow on CtrlUpdateStart")

  CtrlUpdateDone -> case rest of
    VEmpty -> Done (Left "VM stack underflow on CtrlUpdateDone")
    _ -> case popToUpdate forkStack of
      Nothing -> Done (Left "VM internal error: missing ForkUpdate")
      Just (Tuple (ForkUpdate segsArr idx curRoot delAcc bodyPc endPc collD redD altD limD) (Tuple snap@(SavedSnapshot _ _ sPs sPd _ sCallS sCatchS sLabelS) restForks)) ->
        let auxBase = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD aux
        in case setPath (unsafeIdx segsArr idx) tos curRoot of
          Left err -> raiseStr err steps restForks (dropPath1 sPd auxBase)
          Right nextRoot -> advanceUpdate segsArr (idx + 1) nextRoot delAcc bodyPc endPc collD redD altD limD snap steps restForks auxBase
      Just _ -> Done (Left "VM internal error: bad ForkUpdate")

  _ -> Done (Left "VM internal error: unexpected CtrlInstr in execCtrl")

decodePathsArray :: Array JValue -> Either String (Array (Array PathSeg))
decodePathsArray rawPaths = ST.run do
  let len = Array.length rawPaths
  out <- STArray.new
  idxRef <- STRef.new 0
  errRef <- STRef.new (Nothing :: Maybe String)
  ST.while
    ( do
        i <- STRef.read idxRef
        e <- STRef.read errRef
        pure (i < len && e == Nothing)
    )
    ( do
        i <- STRef.read idxRef
        case jValueToPath (unsafeIdx rawPaths i) of
          Left err -> STRef.write (Just err) errRef
          Right segs -> do
            _ <- STArray.push segs out
            _ <- STRef.write (i + 1) idxRef
            pure (Nothing :: Maybe String)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just err -> pure (Left err)
    Nothing -> do
      arr <- STArray.unsafeFreeze out
      pure (Right arr)

advanceUpdate
  :: Array (Array PathSeg)
  -> Int
  -> JValue
  -> PathSegsList
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> SavedSnapshot
  -> Int
  -> ForkStack
  -> AuxState
  -> Step VMState (Either String (Array JValue))
advanceUpdate segsArr nextIdx curRoot delAcc bodyPc endPc collD redD altD limD snap@(SavedSnapshot _ sRest _ sPd sScopes _ _ _) steps restForks auxBase =
  if nextIdx < Array.length segsArr then
    case getPath (unsafeIdx segsArr nextIdx) curRoot of
      Left err -> raiseStr err steps restForks (dropPath1 sPd auxBase)
      Right nextVal ->
        let forkStack' = FCons (ForkUpdate segsArr nextIdx curRoot delAcc bodyPc endPc collD redD altD limD) snap restForks
        in Loop (VMState bodyPc steps nextVal sRest sPd sScopes forkStack' auxBase)
  else
    case delAcc of
      PSNil -> Loop (VMState endPc steps curRoot sRest sPd sScopes restForks auxBase)
      _ -> case delPaths (pathSegsListRevToArray delAcc) curRoot of
        Left err -> raiseStr err steps restForks (dropPath1 sPd auxBase)
        Right finalRoot -> Loop (VMState endPc steps finalRoot sRest sPd sScopes restForks auxBase)

startLimitFrame :: Number -> Number -> Int -> Int -> Int -> JValue -> Maybe (Array PathSeg) -> ValStack -> Int -> ScopeStack -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
startLimitFrame skipInit remInit slotId nextPc steps input mPath tailRest pathDepth scopes forkStack auxBase =
  case auxBase of
    AuxState ps callS cs ls colls reds alts lims outs nfid ->
      let
        lims' = LimCons nfid skipInit remInit
          (forkLen forkStack) (collLen colls) (redLen reds) (altLen alts) (limLen lims) lims
        forkStack' = FCons (ForkLimitCleanup nfid) (mkSnap JNull tailRest pathDepth scopes auxBase) forkStack
        ps' = if pathDepth > 0 then PathCons mPath ps else ps
        aux' = AuxState ps' callS cs ls colls reds alts lims' outs (nfid + 1)
      in
        Loop (VMState nextPc steps input tailRest pathDepth (pushSlotScope slotId nfid scopes) forkStack' aux')
    AuxNone -> Done (Left "VM internal error: AuxNone")

mkSnap :: JValue -> ValStack -> Int -> ScopeStack -> AuxState -> SavedSnapshot
mkSnap tos rest pathDepth scopes = case _ of
  AuxState ps callS cs ls _ _ _ _ _ _ -> SavedSnapshot tos rest ps pathDepth scopes callS cs ls
  AuxNone -> SavedSnapshot tos rest PathNil pathDepth scopes CNil CatchNil LabelNil

restoreAuxBase :: PathList -> CallStack -> CatchStack -> LabelStack -> AuxState -> AuxState
restoreAuxBase sPs sCallS sCatchS sLabelS = case _ of
  AuxState _ _ _ _ colls reds alts lims outs nfid -> AuxState sPs sCallS sCatchS sLabelS colls reds alts lims outs nfid
  AuxNone -> AuxNone

unwindAuxTo :: PathList -> Int -> CallStack -> CatchStack -> LabelStack -> Int -> Int -> Int -> Int -> AuxState -> AuxState
unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD = case _ of
  AuxState _ _ _ _ colls reds alts lims outs nfid ->
    let ps' = if sPd > 0 then PathCons Nothing sPs else sPs
    in AuxState ps' sCallS sCatchS sLabelS
      (dropCollTo collD colls) (dropRedTo redD reds) (dropAltTo altD alts) (dropLimTo limD lims) outs nfid
  AuxNone -> AuxNone

-- | Path-stack helpers (all bypassed on the pathDepth == 0 fast path).
pushPathNothing :: AuxState -> AuxState
pushPathNothing = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

pushPathTracked :: Maybe (Array PathSeg) -> AuxState -> AuxState
pushPathTracked mp = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    AuxState (PathCons mp ps) callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

pushPathOpt :: Int -> Maybe (Array PathSeg) -> AuxState -> AuxState
pushPathOpt pathDepth mp aux =
  if pathDepth > 0 then pushPathTracked mp aux else aux

popPathOpt :: Int -> AuxState -> Tuple (Maybe (Array PathSeg)) AuxState
popPathOpt pathDepth aux =
  if pathDepth == 0 then Tuple Nothing aux
  else case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid -> case ps of
      PathCons mp prest -> Tuple mp (AuxState prest callS cs ls colls reds alts lims outs nfid)
      PathNil -> Tuple Nothing aux
    AuxNone -> Tuple Nothing aux

popPath2Second :: AuxState -> Tuple (Maybe (Array PathSeg)) AuxState
popPath2Second aux = case aux of
  AuxState ps callS cs ls colls reds alts lims outs nfid -> case ps of
    PathCons _ (PathCons mp prest) -> Tuple mp (AuxState prest callS cs ls colls reds alts lims outs nfid)
    PathCons _ PathNil -> Tuple Nothing (AuxState PathNil callS cs ls colls reds alts lims outs nfid)
    PathNil -> Tuple Nothing aux
  AuxNone -> Tuple Nothing aux

popPath2SecondOpt :: Int -> AuxState -> Tuple (Maybe (Array PathSeg)) AuxState
popPath2SecondOpt pathDepth aux =
  if pathDepth == 0 then Tuple Nothing aux else popPath2Second aux

dropPath1 :: Int -> AuxState -> AuxState
dropPath1 pathDepth aux =
  if pathDepth == 0 then aux
  else case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid -> case ps of
      PathCons _ prest -> AuxState prest callS cs ls colls reds alts lims outs nfid
      PathNil -> aux
    AuxNone -> aux

dropPath2 :: Int -> AuxState -> AuxState
dropPath2 pathDepth aux =
  if pathDepth == 0 then aux
  else case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid ->
      AuxState (dropPathN 2 ps) callS cs ls colls reds alts lims outs nfid
    AuxNone -> aux

dropPath3 :: Int -> AuxState -> AuxState
dropPath3 pathDepth aux =
  if pathDepth == 0 then aux
  else case aux of
    AuxState ps callS cs ls colls reds alts lims outs nfid ->
      AuxState (dropPathN 3 ps) callS cs ls colls reds alts lims outs nfid
    AuxNone -> aux

dropPathN :: Int -> PathList -> PathList
dropPathN n ps
  | n <= 0 = ps
  | otherwise = case ps of
      PathCons _ rest -> dropPathN (n - 1) rest
      PathNil -> PathNil

replacePath1Nothing :: AuxState -> AuxState
replacePath1Nothing = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    let
      ps' = case ps of
        PathCons _ prest -> PathCons Nothing prest
        PathNil -> PathCons Nothing PathNil
    in
      AuxState ps' callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

replacePath2Nothing :: AuxState -> AuxState
replacePath2Nothing = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    AuxState (PathCons Nothing (dropPathN 2 ps)) callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

replacePath3Nothing :: AuxState -> AuxState
replacePath3Nothing = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    AuxState (PathCons Nothing (dropPathN 3 ps)) callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

extendTopPath :: PathSeg -> AuxState -> AuxState
extendTopPath seg = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    let
      ps' = case ps of
        PathCons mp prest -> PathCons (map (\p -> Array.snoc p seg) mp) prest
        PathNil -> PathCons Nothing PathNil
    in
      AuxState ps' callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

dupTopPath :: AuxState -> AuxState
dupTopPath = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    let
      mp = case ps of
        PathCons h _ -> h
        PathNil -> Nothing
    in
      AuxState (PathCons mp ps) callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

swapTopPath :: AuxState -> AuxState
swapTopPath aux = case aux of
  AuxState ps callS cs ls colls reds alts lims outs nfid -> case ps of
    PathCons pa (PathCons pb prest) -> AuxState (PathCons pb (PathCons pa prest)) callS cs ls colls reds alts lims outs nfid
    _ -> aux
  AuxNone -> aux

overTopPath :: AuxState -> AuxState
overTopPath = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid -> case ps of
    PathCons _ (PathCons pb _) -> AuxState (PathCons pb ps) callS cs ls colls reds alts lims outs nfid
    _ -> AuxState (PathCons Nothing ps) callS cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

pushCallFrame :: Int -> ScopeStack -> AuxState -> AuxState
pushCallFrame retPc savedScopes = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    AuxState ps (CCons retPc savedScopes callS) cs ls colls reds alts lims outs nfid
  AuxNone -> AuxNone

pushOutput :: JValue -> AuxState -> AuxState
pushOutput v = case _ of
  AuxState ps callS cs ls colls reds alts lims outs nfid ->
    AuxState ps callS cs ls colls reds alts lims (VLCons v outs) nfid
  AuxNone -> AuxNone

-- | Monomorphic length & depth-unwinding helpers (fast O(1) when already at depth 0).
valStackLen :: ValStack -> Int
valStackLen = go 0
  where
  go acc = case _ of
    VEmpty -> acc
    VNil -> acc
    VCons _ t -> go (acc + 1) t

forkLen :: ForkStack -> Int
forkLen = go 0
  where
  go acc = case _ of
    FNil -> acc
    FCons _ _ t -> go (acc + 1) t

dropForkTo :: Int -> ForkStack -> ForkStack
dropForkTo target xs =
  let toDrop = forkLen xs - target
  in if toDrop <= 0 then xs else dropN toDrop xs
  where
  dropN n = case _ of
    FNil -> FNil
    FCons _ _ t -> if n <= 1 then t else dropN (n - 1) t

collLen :: CollectStack -> Int
collLen = go 0
  where
  go acc = case _ of
    CollNil -> acc
    CollCons _ t -> go (acc + 1) t

dropCollTo :: Int -> CollectStack -> CollectStack
dropCollTo target xs = case xs of
  CollNil -> CollNil
  _ ->
    let toDrop = collLen xs - target
    in if toDrop <= 0 then xs else dropN toDrop xs
  where
  dropN n = case _ of
    CollNil -> CollNil
    CollCons _ t -> if n <= 1 then t else dropN (n - 1) t

redLen :: ReduceStack -> Int
redLen = go 0
  where
  go acc = case _ of
    RedNil -> acc
    RedCons _ _ t -> go (acc + 1) t

dropRedTo :: Int -> ReduceStack -> ReduceStack
dropRedTo target xs = case xs of
  RedNil -> RedNil
  _ ->
    let toDrop = redLen xs - target
    in if toDrop <= 0 then xs else dropN toDrop xs
  where
  dropN n = case _ of
    RedNil -> RedNil
    RedCons _ _ t -> if n <= 1 then t else dropN (n - 1) t

altLen :: AltStack -> Int
altLen = go 0
  where
  go acc = case _ of
    AltNil -> acc
    AltCons _ _ t -> go (acc + 1) t

dropAltTo :: Int -> AltStack -> AltStack
dropAltTo target xs = case xs of
  AltNil -> AltNil
  _ ->
    let toDrop = altLen xs - target
    in if toDrop <= 0 then xs else dropN toDrop xs
  where
  dropN n = case _ of
    AltNil -> AltNil
    AltCons _ _ t -> if n <= 1 then t else dropN (n - 1) t

limLen :: LimitStack -> Int
limLen = go 0
  where
  go acc = case _ of
    LimNil -> acc
    LimCons _ _ _ _ _ _ _ _ t -> go (acc + 1) t

dropLimTo :: Int -> LimitStack -> LimitStack
dropLimTo target xs = case xs of
  LimNil -> LimNil
  _ ->
    let toDrop = limLen xs - target
    in if toDrop <= 0 then xs else dropN toDrop xs
  where
  dropN n = case _ of
    LimNil -> LimNil
    LimCons _ _ _ _ _ _ _ _ t -> if n <= 1 then t else dropN (n - 1) t

popToUpdateField :: ForkStack -> Maybe (Tuple ForkKind (Tuple SavedSnapshot ForkStack))
popToUpdateField = case _ of
  FNil -> Nothing
  FCons fk@(ForkUpdateField _ _ _ _ _ _ _) snap rest -> Just (Tuple fk (Tuple snap rest))
  FCons _ _ rest -> popToUpdateField rest

popToMapValues :: ForkStack -> Maybe (Tuple ForkKind (Tuple SavedSnapshot ForkStack))
popToMapValues = case _ of
  FNil -> Nothing
  FCons fk@(ForkMapObj _ _ _ _ _ _ _ _ _ _) snap rest -> Just (Tuple fk (Tuple snap rest))
  FCons fk@(ForkMapArr _ _ _ _ _ _ _ _ _) snap rest -> Just (Tuple fk (Tuple snap rest))
  FCons _ _ rest -> popToMapValues rest

popToUpdate :: ForkStack -> Maybe (Tuple ForkKind (Tuple SavedSnapshot ForkStack))
popToUpdate = case _ of
  FNil -> Nothing
  FCons fk@(ForkUpdate _ _ _ _ _ _ _ _ _ _) snap rest -> Just (Tuple fk (Tuple snap rest))
  FCons _ _ rest -> popToUpdate rest

raiseError :: JValue -> Int -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
raiseError errVal steps forkStack = case _ of
  AuxState _ _ cs _ colls reds alts lims outs nfid -> case cs of
    CatchNil ->
      let
        msg = case errVal of
          JStr s -> s
          v -> valueToString v
      in
        Done (Left msg)
    CatchCons catchPc (SavedSnapshot _ sRest sPs sPd sScopes sCallS _ sLabelS) forkD collD redD altD limD restCatch ->
      let
        ps' = if sPd > 0 then PathCons Nothing sPs else sPs
        aux' = AuxState ps' sCallS restCatch sLabelS
          (dropCollTo collD colls) (dropRedTo redD reds) (dropAltTo altD alts) (dropLimTo limD lims) outs nfid
      in
        Loop (VMState catchPc steps errVal sRest sPd sScopes (dropForkTo forkD forkStack) aux')
  AuxNone -> Done (Left "VM internal error: AuxNone")

raiseStr :: String -> Int -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
raiseStr msg = raiseError (JStr msg)

backtrack :: Int -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
backtrack steps forkStack aux = case aux of
  AuxNone -> Done (Left "VM internal error: AuxNone")
  AuxState _ _ _ _ colls reds alts lims outs nfid -> case forkStack of
    FNil -> Done (Right (valListRevToArray outs))
    FCons kind snap@(SavedSnapshot sTos sRest sPs sPd sScopes sCallS sCatchS sLabelS) restForks ->
      let
        baseAux = AuxState sPs sCallS sCatchS sLabelS colls reds alts lims outs nfid
      in
        case kind of
          ForkPc targetPc ->
            Loop (VMState targetPc steps sTos sRest sPd sScopes restForks baseAux)

          ForkIterArr arr idx nextPc basePath ->
            let alen = Array.length arr
            in if idx < 0 || idx >= alen then backtrack steps restForks baseAux
               else
                 let
                   elem = unsafeIdx arr idx
                   forks' =
                     if idx + 1 < alen then
                       FCons (ForkIterArr arr (idx + 1) nextPc basePath) snap restForks
                     else restForks
                   aux' = if sPd > 0 then pushPathTracked (map (\p -> Array.snoc p (PathIdx (Int.toNumber idx))) basePath) baseAux else baseAux
                 in
                   Loop (VMState nextPc steps elem sRest sPd sScopes forks' aux')

          ForkIterObj pairs idx nextPc basePath ->
            let plen = Array.length pairs
            in if idx < 0 || idx >= plen then backtrack steps restForks baseAux
               else
                 let
                   Tuple k v = unsafeIdx pairs idx
                   forks' =
                     if idx + 1 < plen then
                       FCons (ForkIterObj pairs (idx + 1) nextPc basePath) snap restForks
                     else restForks
                   aux' = if sPd > 0 then pushPathTracked (map (\p -> Array.snoc p (PathKey k)) basePath) baseAux else baseAux
                 in
                   Loop (VMState nextPc steps v sRest sPd sScopes forks' aux')

          ForkRange cur upto stepVal nextPc ->
            let
              inBounds =
                if stepVal > 0.0 then cur < upto
                else if stepVal < 0.0 then cur > upto
                else false
            in
              if not inBounds then backtrack steps restForks baseAux
              else
                let
                  nextCur = cur + stepVal
                  moreInBounds = if stepVal > 0.0 then nextCur < upto else nextCur > upto
                  forks' =
                    if moreInBounds then
                      FCons (ForkRange nextCur upto stepVal nextPc) snap restForks
                    else restForks
                  aux' = pushPathOpt sPd Nothing baseAux
                in
                  Loop (VMState nextPc steps (JNum cur) sRest sPd sScopes forks' aux')

          ForkCollect endPc ->
            case colls of
              CollCons acc restCollect ->
                let
                  arrVal = JArr (valListRevToArray acc)
                  ps' = if sPd > 0 then PathCons Nothing sPs else sPs
                  aux' = AuxState ps' sCallS sCatchS sLabelS restCollect reds alts lims outs nfid
                in
                  Loop (VMState endPc steps arrVal sRest sPd sScopes restForks aux')
              CollNil -> Done (Left "VM internal error: empty collectStack")

          ForkAlt rhsPc fid ->
            case removeAlt fid alts of
              Just (Tuple found restAlt) ->
                let aux' = AuxState sPs sCallS sCatchS sLabelS colls reds restAlt lims outs nfid
                in if found then backtrack steps restForks aux'
                   else Loop (VMState rhsPc steps sTos sRest sPd sScopes restForks aux')
              Nothing -> Done (Left "VM internal error: missing altStack frame")

          ForkReduce endPc fid ->
            case removeReduce fid reds of
              Just (Tuple val restRed) ->
                let
                  ps' = if sPd > 0 then PathCons Nothing sPs else sPs
                  aux' = AuxState ps' sCallS sCatchS sLabelS colls restRed alts lims outs nfid
                in
                  Loop (VMState endPc steps val sRest sPd sScopes restForks aux')
              Nothing -> Done (Left "VM internal error: missing reduceStack frame")

          ForkForeachCleanup fid ->
            case removeReduce fid reds of
              Just (Tuple _ restRed) ->
                backtrack steps restForks (AuxState sPs sCallS sCatchS sLabelS colls restRed alts lims outs nfid)
              Nothing -> backtrack steps restForks baseAux

          ForkPathCleanup ->
            backtrack steps restForks baseAux

          ForkLimitCleanup fid ->
            case removeLimit fid lims of
              Just restLim ->
                backtrack steps restForks (AuxState sPs sCallS sCatchS sLabelS colls reds alts restLim outs nfid)
              Nothing -> backtrack steps restForks baseAux

          -- rhs of .k |= rhs produced empty -> delete key k from origRoot
          ForkUpdateField k origRoot endPc collD redD altD limD ->
            let
              updated = case origRoot of
                JObj pairs -> JObj (objDelete k pairs)
                _ -> JNull
              aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD baseAux
            in
              Loop (VMState endPc steps updated sRest sPd sScopes restForks aux')

          -- rhs of map_values(f) on JObj produced empty -> omit key and advance
          ForkMapObj pairs idx _ acc bodyPc endPc collD redD altD limD ->
            let
              nextIdx = idx + 1
              aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD baseAux
            in
              if nextIdx < Array.length pairs then
                let
                  Tuple nextK nextV = unsafeIdx pairs nextIdx
                  forks' = FCons (ForkMapObj pairs nextIdx nextK acc bodyPc endPc collD redD altD limD) snap restForks
                in
                  Loop (VMState bodyPc steps nextV sRest sPd sScopes forks' aux')
              else
                Loop (VMState endPc steps (JObj (pairListRevToArray acc)) sRest sPd sScopes restForks aux')

          -- rhs of map_values(f) on JArr produced empty -> omit element and advance
          ForkMapArr arr idx acc bodyPc endPc collD redD altD limD ->
            let
              nextIdx = idx + 1
              aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD baseAux
            in
              if nextIdx < Array.length arr then
                let
                  nextV = unsafeIdx arr nextIdx
                  forks' = FCons (ForkMapArr arr nextIdx acc bodyPc endPc collD redD altD limD) snap restForks
                in
                  Loop (VMState bodyPc steps nextV sRest sPd sScopes forks' aux')
              else
                Loop (VMState endPc steps (JArr (valListRevToArray acc)) sRest sPd sScopes restForks aux')

          -- rhs of general pathExpr |= rhs produced empty -> record path in delAcc and advance
          ForkUpdate segsArr idx curRoot delAcc bodyPc endPc collD redD altD limD ->
            let
              delAcc' = PSCons (unsafeIdx segsArr idx) delAcc
              aux' = unwindAuxTo sPs sPd sCallS sCatchS sLabelS collD redD altD limD baseAux
            in
              advanceUpdate segsArr (idx + 1) curRoot delAcc' bodyPc endPc collD redD altD limD snap steps restForks aux'

bindParamThunks :: Array (Tuple Int (Maybe Int)) -> Array Int -> ScopeStack -> FuncAssoc
bindParamThunks specs argPcs callerScopes = go 0 FAssocNil
  where
  len = min (Array.length specs) (Array.length argPcs)
  go i acc
    | i >= len = acc
    | otherwise =
        let
          Tuple fId mVpId = unsafeIdx specs i
          argPc = unsafeIdx argPcs i
          thunk = Closure argPc [] callerScopes Nothing
          acc1 = FAssocCons fId thunk acc
          acc2 = case mVpId of
            Just vpId -> FAssocCons vpId thunk acc1
            Nothing -> acc1
        in
          go (i + 1) acc2

lookupVarAssoc :: Int -> VarAssoc -> Maybe JValue
lookupVarAssoc k = case _ of
  VAssocNil -> Nothing
  VAssocCons k2 v rest -> if k == k2 then Just v else lookupVarAssoc k rest

lookupFuncAssoc :: Int -> FuncAssoc -> Maybe Closure
lookupFuncAssoc k = case _ of
  FAssocNil -> Nothing
  FAssocCons k2 v rest -> if k == k2 then Just v else lookupFuncAssoc k rest

lookupSlotAssoc :: Int -> SlotAssoc -> Maybe Int
lookupSlotAssoc k = case _ of
  SAssocNil -> Nothing
  SAssocCons k2 v rest -> if k == k2 then Just v else lookupSlotAssoc k rest

lookupSlot :: Int -> ScopeStack -> Maybe Int
lookupSlot slotId = case _ of
  SNil -> Nothing
  SCons (ScopeFrame _ _ slots) rest -> case lookupSlotAssoc slotId slots of
    Just fid -> Just fid
    Nothing -> lookupSlot slotId rest

lookupVar :: Int -> ScopeStack -> Maybe JValue
lookupVar vid = case _ of
  SNil -> Nothing
  SCons (ScopeFrame vars _ _) rest -> case lookupVarAssoc vid vars of
    Just v -> Just v
    Nothing -> lookupVar vid rest

lookupFunc :: Int -> ScopeStack -> Maybe Closure
lookupFunc fid = case _ of
  SNil -> Nothing
  SCons (ScopeFrame _ funcs _) rest -> case lookupFuncAssoc fid funcs of
    Just fn -> Just fn
    Nothing -> lookupFunc fid rest

bindVarTop :: Int -> JValue -> ScopeStack -> ScopeStack
bindVarTop vid val = case _ of
  SNil -> SCons (ScopeFrame (VAssocCons vid val VAssocNil) FAssocNil SAssocNil) SNil
  SCons (ScopeFrame vars funcs slots) rest -> SCons (ScopeFrame (VAssocCons vid val vars) funcs slots) rest

bindFuncTop :: Int -> Closure -> ScopeStack -> ScopeStack
bindFuncTop fid fn = case _ of
  SNil -> SCons (ScopeFrame VAssocNil (FAssocCons fid fn FAssocNil) SAssocNil) SNil
  SCons (ScopeFrame vars funcs slots) rest -> SCons (ScopeFrame vars (FAssocCons fid fn funcs) slots) rest

markAltFound :: Int -> AltStack -> AltStack
markAltFound fid xs = go xs AltNil
  where
  go rem rev = case rem of
    AltNil -> xs
    AltCons id b rest ->
      if id == fid then revAppendAlt rev (AltCons id true rest)
      else go rest (AltCons id b rev)

removeAlt :: Int -> AltStack -> Maybe (Tuple Boolean AltStack)
removeAlt fid xs = go xs AltNil
  where
  go rem rev = case rem of
    AltNil -> Nothing
    AltCons id b rest ->
      if id == fid then Just (Tuple b (revAppendAlt rev rest))
      else go rest (AltCons id b rev)

revAppendAlt :: AltStack -> AltStack -> AltStack
revAppendAlt xs acc = case xs of
  AltNil -> acc
  AltCons id b t -> revAppendAlt t (AltCons id b acc)

swapReduceVal :: Int -> JValue -> ReduceStack -> Maybe (Tuple JValue ReduceStack)
swapReduceVal fid newVal xs = go xs RedNil
  where
  go rem rev = case rem of
    RedNil -> Nothing
    RedCons id val rest ->
      if id == fid then Just (Tuple val (revAppendRed rev (RedCons id newVal rest)))
      else go rest (RedCons id val rev)

removeReduce :: Int -> ReduceStack -> Maybe (Tuple JValue ReduceStack)
removeReduce fid xs = go xs RedNil
  where
  go rem rev = case rem of
    RedNil -> Nothing
    RedCons id val rest ->
      if id == fid then Just (Tuple val (revAppendRed rev rest))
      else go rest (RedCons id val rev)

revAppendRed :: ReduceStack -> ReduceStack -> ReduceStack
revAppendRed xs acc = case xs of
  RedNil -> acc
  RedCons id v t -> revAppendRed t (RedCons id v acc)

findLimit :: Int -> LimitStack -> Maybe LimitStack
findLimit fid = case _ of
  LimNil -> Nothing
  lp@(LimCons id _ _ _ _ _ _ _ rest) ->
    if id == fid then Just lp
    else findLimit fid rest

updateLimitRem :: Int -> Number -> Number -> LimitStack -> LimitStack
updateLimitRem fid newSkip newRem xs = go xs LimNil
  where
  go rem rev = case rem of
    LimNil -> xs
    LimCons id sk r fd cd rd ad ld rest ->
      if id == fid then revAppendLim rev (LimCons id newSkip newRem fd cd rd ad ld rest)
      else go rest (LimCons id sk r fd cd rd ad ld rev)

removeLimit :: Int -> LimitStack -> Maybe LimitStack
removeLimit fid xs = go xs LimNil
  where
  go rem rev = case rem of
    LimNil -> Nothing
    LimCons id sk r fd cd rd ad ld rest ->
      if id == fid then Just (revAppendLim rev rest)
      else go rest (LimCons id sk r fd cd rd ad ld rev)

revAppendLim :: LimitStack -> LimitStack -> LimitStack
revAppendLim xs acc = case xs of
  LimNil -> acc
  LimCons id sk r fd cd rd ad ld t -> revAppendLim t (LimCons id sk r fd cd rd ad ld acc)

startRange :: Number -> JValue -> Number -> Int -> Int -> ValStack -> Int -> ScopeStack -> ForkStack -> AuxState -> Step VMState (Either String (Array JValue))
startRange fromN uptoVal stepN nextPc steps tailRest pathDepth scopes forkStack aux = case uptoVal of
  JNum uptoN ->
    let
      inBounds =
        if stepN > 0.0 then fromN < uptoN
        else if stepN < 0.0 then fromN > uptoN
        else false
    in
      if not inBounds then backtrack steps forkStack aux
      else
        let
          nextCur = fromN + stepN
          more = if stepN > 0.0 then nextCur < uptoN else nextCur > uptoN
          forks' =
            if more then
              FCons (ForkRange nextCur uptoN stepN nextPc) (mkSnap JNull tailRest pathDepth scopes aux) forkStack
            else forkStack
          aux' = pushPathOpt pathDepth Nothing aux
        in
          Loop (VMState nextPc steps (JNum fromN) tailRest pathDepth scopes forks' aux')
  _ -> raiseStr "Range bounds must be numeric" steps forkStack aux

replicatePath :: Int -> Maybe (Array PathSeg) -> PathList
replicatePath n x = go n PathNil
  where
  go rem acc
    | rem <= 0 = acc
    | otherwise = go (rem - 1) (PathCons x acc)

findLabel :: Int -> LabelStack -> Maybe (Tuple LabelStack LabelStack)
findLabel fid = case _ of
  LabelNil -> Nothing
  lp@(LabelCons id _ _ _ _ _ _ _ rest) ->
    if id == fid then Just (Tuple lp rest)
    else findLabel fid rest

applyAssignPaths :: Array JValue -> JValue -> JValue -> Either String JValue
applyAssignPaths rawPaths rhsVal root = go 0 root
  where
  len = Array.length rawPaths
  go i cur
    | i >= len = Right cur
    | otherwise = case jValueToPath (unsafeIdx rawPaths i) of
        Left err -> Left err
        Right segs -> case setPath segs rhsVal cur of
          Left err -> Left err
          Right next -> go (i + 1) next
