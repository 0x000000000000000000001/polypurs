module Jq.Compiler
  ( compileExpr
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Jq.Ast (AssignOp(..), BinOp(..), Expr(..), FuncDef, FuncParam(..), ObjEntry(..), ObjPatEntry(..), Pattern(..), StrPart(..))
import Jq.Bytecode (Builtin0(..), Builtin1(..), CtrlInstr(..), Instr(..), Program, binOpToTag, builtin0ToTag, builtin1ToTag)
import Jq.Json (JValue(..))

type CompState =
  { codeRev :: List Instr
  , codeLen :: Int
  , patches :: List (Tuple Int Instr)
  , nextId :: Int
  , varIds :: Map String Int
  , funcIds :: Map String Int
  }

type CompEnv =
  { localFuncs :: Set String -- keys formatted as "name/arity"
  , labels :: Map String Int -- lexical label name -> static slot ID
  }

emptyState :: CompState
emptyState = { codeRev: Nil, codeLen: 0, patches: Nil, nextId: 0, varIds: Map.empty, funcIds: Map.empty }

emptyEnv :: CompEnv
emptyEnv = { localFuncs: Set.empty, labels: Map.empty }

funcKey :: String -> Int -> String
funcKey name arity = name <> "/" <> show arity

emit :: Instr -> CompState -> CompState
emit instr st = st { codeRev = Cons instr st.codeRev, codeLen = st.codeLen + 1 }

emitCtrl :: CtrlInstr -> CompState -> CompState
emitCtrl ci st = emit (OpCtrl ci) st

curPc :: CompState -> Int
curPc st = st.codeLen

patchAt :: Int -> Instr -> CompState -> CompState
patchAt idx instr st = st { patches = Cons (Tuple idx instr) st.patches }

freshName :: String -> CompState -> Tuple String CompState
freshName prefix st = Tuple ("$" <> prefix <> show st.nextId) (st { nextId = st.nextId + 1 })

freshSlot :: CompState -> Tuple Int CompState
freshSlot st = Tuple st.nextId (st { nextId = st.nextId + 1 })

internVar :: String -> CompState -> Tuple Int CompState
internVar name st = case Map.lookup name st.varIds of
  Just vid -> Tuple vid st
  Nothing ->
    let
      vid = st.nextId
    in
      Tuple vid (st { nextId = vid + 1, varIds = Map.insert name vid st.varIds })

internFuncKey :: String -> CompState -> Tuple Int CompState
internFuncKey key st = case Map.lookup key st.funcIds of
  Just fid -> Tuple fid st
  Nothing ->
    let
      fid = st.nextId
    in
      Tuple fid (st { nextId = fid + 1, funcIds = Map.insert key fid st.funcIds })

internFunc :: String -> Int -> CompState -> Tuple Int CompState
internFunc name arity st = internFuncKey (funcKey name arity) st

compileExpr :: Expr -> Either String Program
compileExpr expr = do
  st1 <- compile emptyEnv expr emptyState
  let st2 = emit OpEmit st1
  Right (finalizeProgram st2)

finalizeProgram :: CompState -> Program
finalizeProgram st = ST.run do
  let n = st.codeLen
  instrArr <- STArray.new
  revRef <- STRef.new (List.reverse st.codeRev)
  ST.while
    ( do
        xs <- STRef.read revRef
        pure (case xs of
          Nil -> false
          Cons _ _ -> true)
    )
    ( do
        xs <- STRef.read revRef
        case xs of
          Nil -> pure unit
          Cons h t -> do
            _ <- STArray.push h instrArr
            _ <- STRef.write t revRef
            pure unit
    )
  pRef <- STRef.new (List.reverse st.patches)
  ST.while
    ( do
        ps <- STRef.read pRef
        pure (case ps of
          Nil -> false
          Cons _ _ -> true)
    )
    ( do
        ps <- STRef.read pRef
        case ps of
          Nil -> pure unit
          Cons (Tuple idx ins) t -> do
            _ <- STArray.poke idx ins instrArr
            _ <- STRef.write t pRef
            pure unit
    )
  instrs <- STArray.unsafeFreeze instrArr
  opsBuf <- STArray.new
  argsBuf <- STArray.new
  args2Buf <- STArray.new
  strBuf <- STArray.new
  valBuf <- STArray.new
  extraBuf <- STArray.new
  ST.for 0 n \i -> do
    let instr = unsafePartial (Array.unsafeIndex instrs i)
    case instr of
      OpField k -> do
        kLen <- STArray.push k strBuf
        _ <- STArray.push 0 opsBuf
        _ <- STArray.push (kLen - 1) argsBuf
        STArray.push 0 args2Buf
      OpLoadConst v -> do
        vLen <- STArray.push v valBuf
        _ <- STArray.push 1 opsBuf
        _ <- STArray.push (vLen - 1) argsBuf
        STArray.push 0 args2Buf
      OpPushConst v -> do
        vLen <- STArray.push v valBuf
        _ <- STArray.push 2 opsBuf
        _ <- STArray.push (vLen - 1) argsBuf
        STArray.push 0 args2Buf
      OpDup -> do
        _ <- STArray.push 3 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpPop -> do
        _ <- STArray.push 4 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpSwap -> do
        _ <- STArray.push 5 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpOver -> do
        _ <- STArray.push 6 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpJump t -> do
        _ <- STArray.push 7 opsBuf
        _ <- STArray.push t argsBuf
        STArray.push 0 args2Buf
      OpJumpIfFalse t -> do
        _ <- STArray.push 8 opsBuf
        _ <- STArray.push t argsBuf
        STArray.push 0 args2Buf
      OpJumpIfTrue t -> do
        _ <- STArray.push 9 opsBuf
        _ <- STArray.push t argsBuf
        STArray.push 0 args2Buf
      OpBinOp op -> do
        _ <- STArray.push 10 opsBuf
        _ <- STArray.push (binOpToTag op) argsBuf
        STArray.push 0 args2Buf
      OpEach -> do
        _ <- STArray.push 11 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpIndex -> do
        _ <- STArray.push 12 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpLoadVar vid dispName -> do
        sLen <- STArray.push dispName strBuf
        _ <- STArray.push 13 opsBuf
        _ <- STArray.push vid argsBuf
        STArray.push (sLen - 1) args2Buf
      OpBindVar vid -> do
        _ <- STArray.push 14 opsBuf
        _ <- STArray.push vid argsBuf
        STArray.push 0 args2Buf
      OpPushScope -> do
        _ <- STArray.push 15 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpPopScope -> do
        _ <- STArray.push 16 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpCall fid dispName argPcs ->
        if Array.null argPcs then do
          sLen <- STArray.push dispName strBuf
          _ <- STArray.push 17 opsBuf
          _ <- STArray.push fid argsBuf
          STArray.push (sLen - 1) args2Buf
        else do
          eLen <- STArray.push instr extraBuf
          _ <- STArray.push 38 opsBuf
          _ <- STArray.push (eLen - 1) argsBuf
          STArray.push 0 args2Buf
      OpRet -> do
        _ <- STArray.push 18 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpBuiltin0 b0 ->
        let t = builtin0ToTag b0
        in if t >= 0 then do
             _ <- STArray.push 19 opsBuf
             _ <- STArray.push t argsBuf
             STArray.push 0 args2Buf
           else do
             eLen <- STArray.push instr extraBuf
             _ <- STArray.push 38 opsBuf
             _ <- STArray.push (eLen - 1) argsBuf
             STArray.push 0 args2Buf
      OpBuiltin1 b1 -> do
        _ <- STArray.push 20 opsBuf
        _ <- STArray.push (builtin1ToTag b1) argsBuf
        STArray.push 0 args2Buf
      OpFork t -> do
        _ <- STArray.push 21 opsBuf
        _ <- STArray.push t argsBuf
        STArray.push 0 args2Buf
      OpBacktrack -> do
        _ <- STArray.push 22 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpEmit -> do
        _ <- STArray.push 23 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpCollectPush -> do
        _ <- STArray.push 24 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpObjNew -> do
        _ <- STArray.push 25 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpObjSet -> do
        _ <- STArray.push 26 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpUnaryNeg -> do
        _ <- STArray.push 27 opsBuf
        _ <- STArray.push 0 argsBuf
        STArray.push 0 args2Buf
      OpCtrl ci -> case ci of
        CtrlCollectStart endPc -> do
          _ <- STArray.push 28 opsBuf
          _ <- STArray.push endPc argsBuf
          STArray.push 0 args2Buf
        CtrlReducePrep slotId -> do
          _ <- STArray.push 29 opsBuf
          _ <- STArray.push slotId argsBuf
          STArray.push 0 args2Buf
        CtrlReduceStore slotId -> do
          _ <- STArray.push 30 opsBuf
          _ <- STArray.push slotId argsBuf
          STArray.push 0 args2Buf
        CtrlSelectType tag -> do
          _ <- STArray.push 31 opsBuf
          _ <- STArray.push tag argsBuf
          STArray.push 0 args2Buf
        CtrlBranchContainer objPc arrPc -> do
          _ <- STArray.push 32 opsBuf
          _ <- STArray.push objPc argsBuf
          STArray.push arrPc args2Buf
        CtrlRecurse0 -> do
          _ <- STArray.push 33 opsBuf
          _ <- STArray.push 0 argsBuf
          STArray.push 0 args2Buf
        CtrlUpdateField k endPc -> do
          kLen <- STArray.push k strBuf
          _ <- STArray.push 34 opsBuf
          _ <- STArray.push (kLen - 1) argsBuf
          STArray.push endPc args2Buf
        CtrlUpdateFieldDone -> do
          _ <- STArray.push 35 opsBuf
          _ <- STArray.push 0 argsBuf
          STArray.push 0 args2Buf
        CtrlMapValues endPc -> do
          _ <- STArray.push 36 opsBuf
          _ <- STArray.push endPc argsBuf
          STArray.push 0 args2Buf
        CtrlMapValuesDone -> do
          _ <- STArray.push 37 opsBuf
          _ <- STArray.push 0 argsBuf
          STArray.push 0 args2Buf
        _ -> do
          eLen <- STArray.push instr extraBuf
          _ <- STArray.push 38 opsBuf
          _ <- STArray.push (eLen - 1) argsBuf
          STArray.push 0 args2Buf
  ops <- STArray.unsafeFreeze opsBuf
  args <- STArray.unsafeFreeze argsBuf
  args2 <- STArray.unsafeFreeze args2Buf
  strPool <- STArray.unsafeFreeze strBuf
  valPool <- STArray.unsafeFreeze valBuf
  extraPool <- STArray.unsafeFreeze extraBuf
  pure { ops, args, args2, strPool, valPool, extraPool, entryPc: 0 }

compile :: CompEnv -> Expr -> CompState -> Either String CompState
compile env expr st0 = case expr of
  EIdentity -> Right st0

  ERecurse -> compile env (EBuiltin "recurse" []) st0

  ELit v -> Right (emit (OpLoadConst v) st0)

  EVar name ->
    let
      Tuple vid st1 = internVar name st0
    in
      Right (emit (OpLoadVar vid name) st1)

  EField name -> Right (emit (OpField name) st0)

  EEach -> Right (emit OpEach st0)

  EIndex opt base idxExpr -> compileIndex env opt base idxExpr st0

  ESlice opt base mStart mEnd -> compileSlice env opt base mStart mEnd st0

  EOpt inner -> compile env (ETry inner Nothing) st0

  EPipe lhs rhs -> do
    st1 <- compile env lhs st0
    compile env rhs st1

  EComma lhs rhs -> do
    let forkPos = curPc st0
    let st1 = emit (OpFork 0) st0
    st2 <- compile env lhs st1
    let jmpPos = curPc st2
    let st3 = emit (OpJump 0) st2
    let rhsPc = curPc st3
    st4 <- compile env rhs (patchAt forkPos (OpFork rhsPc) st3)
    let endPc = curPc st4
    Right (patchAt jmpPos (OpJump endPc) st4)

  EBinOp OpAnd lhs rhs -> compileAnd env lhs rhs st0
  EBinOp OpOr lhs rhs -> compileOr env lhs rhs st0
  EBinOp OpAlt lhs rhs -> compileAlt env lhs rhs st0
  EBinOp op lhs rhs -> do
    -- jq evaluates RHS first (outer loop), LHS second (inner loop).
    let st1 = emit OpDup st0
    st2 <- compile env rhs st1
    let st3 = emit OpSwap st2
    st4 <- compile env lhs st3
    Right (emit (OpBinOp op) st4)

  EUnaryNeg inner -> do
    st1 <- compile env inner st0
    Right (emit OpUnaryNeg st1)

  EArr Nothing -> Right (emit (OpLoadConst (JArr [])) st0)
  EArr (Just inner) -> do
    let startPos = curPc st0
    let st1 = emitCtrl (CtrlCollectStart 0) st0
    st2 <- compile env inner st1
    let st3 = emit OpCollectPush st2
    let endPc = curPc st3
    Right (patchAt startPos (OpCtrl (CtrlCollectStart endPc)) st3)

  EObj entries -> compileObj env entries st0

  EStrInterp parts -> compileStrInterp env parts st0

  EIf cond thenBr elifs mElse -> compileIf env cond thenBr elifs mElse st0

  ETry body mHandler -> compileTry env body mHandler st0

  EAs src pat body -> compileAs env src pat body st0

  EReduce src pat initExpr updExpr -> compileReduce env src pat initExpr updExpr st0

  EForeach src pat initExpr updExpr mExt -> compileForeach env src pat initExpr updExpr mExt st0

  EDef defRec rest -> compileDef env defRec rest st0

  ELabel name body -> do
    let Tuple slotId st1 = freshSlot st0
    let startPos = curPc st1
    let st2 = emitCtrl (CtrlLabelBegin slotId 0) st1
    let bodyEnv = env { labels = Map.insert name slotId env.labels }
    st3 <- compile bodyEnv body st2
    let st4 = emitCtrl CtrlLabelEnd st3
    let endPc = curPc st4
    Right (patchAt startPos (OpCtrl (CtrlLabelBegin slotId endPc)) st4)

  EBreak name -> case Map.lookup name env.labels of
    Nothing -> Left ("label $" <> name <> " is not defined")
    Just slotId -> Right (emitCtrl (CtrlBreak slotId) st0)

  EFormat fmt -> Right (emit (OpBuiltin0 (B0Format fmt)) st0)

  EAssign op pathExpr rhsExpr -> compileAssign env op pathExpr rhsExpr st0

  ECall name args -> compileCall env name args st0

  EBuiltin name args -> case compileBuiltinCall env name args st0 of
    Just res -> res
    Nothing -> Left ("Internal error: unknown builtin " <> name <> "/" <> show (Array.length args))

compileIndex :: CompEnv -> Boolean -> Expr -> Expr -> CompState -> Either String CompState
compileIndex env opt base idxExpr st0 = case base of
  EIdentity -> do
    let st1 = emit OpDup st0
    st2 <- compile env idxExpr st1
    emitOptOp opt OpIndex st2
  _ -> do
    -- jq evaluates index outer and base inner while preserving path tracking on base.
    let st1 = emit OpDup st0
    st2 <- compile env idxExpr st1
    let st3 = emit OpSwap st2
    st4 <- compile env base st3
    let st5 = emit OpSwap st4
    emitOptOp opt OpIndex st5

compileSlice :: CompEnv -> Boolean -> Expr -> Maybe Expr -> Maybe Expr -> CompState -> Either String CompState
compileSlice env opt base mStart mEnd st0 = do
  let hasStart = case mStart of
        Just _ -> true
        Nothing -> false
  let hasEnd = case mEnd of
        Just _ -> true
        Nothing -> false
  -- Save root input, evaluate optional start (outer), optional end (middle), then base (inner)
  -- so Cartesian order and path tracking on base match jq/gojq.
  let Tuple rootVar st1 = freshName "__slice_in_" st0
  let Tuple rootVid st1b = internVar rootVar st1
  let st2 = emit OpDup (emit OpPushScope st1b)
  let st3 = emit (OpBindVar rootVid) st2
  st4 <- case mStart of
    Nothing -> Right st3
    Just sExpr -> do
      let stA = emit (OpLoadVar rootVid rootVar) (emit (OpPushConst JNull) st3)
      stB <- compile env sExpr stA
      Right (emit OpSwap stB)
  st5 <- case mEnd of
    Nothing -> Right st4
    Just eExpr -> do
      let stA = emit (OpLoadVar rootVid rootVar) (emit (OpPushConst JNull) st4)
      stB <- compile env eExpr stA
      Right (emit OpSwap stB)
  st6 <- compile env base st5
  st7 <- emitOptOp opt (OpCtrl (CtrlSlice hasStart hasEnd)) st6
  Right (emit OpPopScope st7)

emitOptOp :: Boolean -> Instr -> CompState -> Either String CompState
emitOptOp false instr st = Right (emit instr st)
emitOptOp true instr st0 = do
  let tryPos = curPc st0
  let st1 = emitCtrl (CtrlTryBegin 0) st0
  let st2 = emit instr st1
  let st3 = emitCtrl CtrlTryEnd st2
  let jmpPos = curPc st3
  let st4 = emit (OpJump 0) st3
  let catchPc = curPc st4
  let st5 = emit OpBacktrack (patchAt tryPos (OpCtrl (CtrlTryBegin catchPc)) st4)
  let endPc = curPc st5
  Right (patchAt jmpPos (OpJump endPc) st5)

compileAnd :: CompEnv -> Expr -> Expr -> CompState -> Either String CompState
compileAnd env lhs rhs st0 = do
  let st1 = emit OpDup st0
  st2 <- compile env lhs st1
  let jf1 = curPc st2
  let st3 = emit (OpJumpIfFalse 0) st2
  st4 <- compile env rhs st3
  let jf2 = curPc st4
  let st5 = emit (OpJumpIfFalse 0) st4
  let st6 = emit (OpPushConst (JBool true)) st5
  let jmpEnd = curPc st6
  let st7 = emit (OpJump 0) st6
  let falsyPc = curPc st7
  let st8 = emit OpPop (patchAt jf1 (OpJumpIfFalse falsyPc) st7)
  let emitFalsePc = curPc st8
  let st9 = emit (OpPushConst (JBool false)) (patchAt jf2 (OpJumpIfFalse emitFalsePc) st8)
  let endPc = curPc st9
  Right (patchAt jmpEnd (OpJump endPc) st9)

compileOr :: CompEnv -> Expr -> Expr -> CompState -> Either String CompState
compileOr env lhs rhs st0 = do
  let st1 = emit OpDup st0
  st2 <- compile env lhs st1
  let jt1 = curPc st2
  let st3 = emit (OpJumpIfTrue 0) st2
  st4 <- compile env rhs st3
  let jt2 = curPc st4
  let st5 = emit (OpJumpIfTrue 0) st4
  let st6 = emit (OpPushConst (JBool false)) st5
  let jmpEnd = curPc st6
  let st7 = emit (OpJump 0) st6
  let truthyPc = curPc st7
  let st8 = emit OpPop (patchAt jt1 (OpJumpIfTrue truthyPc) st7)
  let emitTruePc = curPc st8
  let st9 = emit (OpPushConst (JBool true)) (patchAt jt2 (OpJumpIfTrue emitTruePc) st8)
  let endPc = curPc st9
  Right (patchAt jmpEnd (OpJump endPc) st9)

compileAlt :: CompEnv -> Expr -> Expr -> CompState -> Either String CompState
compileAlt env lhs rhs st0 = do
  let Tuple slotId st1 = freshSlot st0
  let altPos = curPc st1
  let st2 = emitCtrl (CtrlAltStart 0 slotId) st1
  st3 <- compile env lhs st2
  let st4 = emitCtrl (CtrlAltCheck slotId) st3
  let jmpEnd = curPc st4
  let st5 = emit (OpJump 0) st4
  let rhsPc = curPc st5
  st6 <- compile env rhs (patchAt altPos (OpCtrl (CtrlAltStart rhsPc slotId)) st5)
  let endPc = curPc st6
  Right (patchAt jmpEnd (OpJump endPc) st6)

compileObj :: CompEnv -> Array ObjEntry -> CompState -> Either String CompState
compileObj env entries st0 =
  if Array.null entries then Right (emit (OpLoadConst (JObj [])) st0)
  else do
    let st1 = emit OpObjNew st0 -- [obj, in]
    st2 <- foldComp (compileObjEntry env) st1 entries
    Right (emit OpPop (emit OpSwap st2))

compileObjEntry :: CompEnv -> CompState -> ObjEntry -> Either String CompState
compileObjEntry env st0 = case _ of
  ObjShorthandKey k -> compileObjEntry env st0 (ObjKeyLit k (EField k))
  ObjShorthandVar v -> compileObjEntry env st0 (ObjKeyLit v (EVar v))
  ObjShorthandExpr keyExpr -> do
    -- Stack: [obj, in]; evaluate keyExpr once, then index input with key.
    let st1 = emit OpDup (emit OpOver st0) -- [in, in, obj, in]
    st2 <- compile env keyExpr st1         -- [k, in, obj, in]
    let st3 = emit OpOver (emit OpSwap st2) -- [k, in, k, obj, in]
    let st4 = emit OpSwap (emit OpIndex st3) -- [k, in[k], obj, in]
    Right (emit OpObjSet st4)              -- [obj', in]
  ObjKeyLit k valExpr -> do
    let st1 = emit OpOver st0 -- [in, obj, in]
    st2 <- compile env valExpr st1 -- [v, obj, in]
    let st3 = emit (OpPushConst (JStr k)) st2 -- [k, v, obj, in]
    Right (emit OpObjSet st3) -- [obj', in]
  ObjKeyExpr keyExpr valExpr -> do
    let st1 = emit OpDup (emit OpOver st0) -- [in, in, obj, in]
    st2 <- compile env keyExpr st1 -- [k, in, obj, in]
    let st3 = emit OpSwap st2 -- [in, k, obj, in]
    st4 <- compile env valExpr st3 -- [v, k, obj, in]
    let st5 = emit OpSwap st4 -- [k, v, obj, in]
    Right (emit OpObjSet st5) -- [obj', in]

compileStrInterp :: CompEnv -> Array StrPart -> CompState -> Either String CompState
compileStrInterp env parts st0 = case Array.uncons parts of
  Nothing -> Right (emit (OpLoadConst (JStr "")) st0)
  Just { head, tail } ->
    let
      compilePart part st = case part of
        StrLit s -> Right (emit (OpLoadConst (JStr s)) st)
        StrInterp e -> do
          st1 <- compile env e st
          Right (emitCtrl CtrlToStringInterp st1)
      compileConcat lhsFn rhsFn st = do
        -- Preserve jq's RHS-outer, LHS-inner evaluation order for interpolated generators.
        let st1 = emit OpDup st
        st2 <- rhsFn st1
        let st3 = emit OpSwap st2
        st4 <- lhsFn st3
        Right (emitCtrl CtrlStrConcat st4)
      combinedFn = Array.foldl (\accFn p -> compileConcat accFn (compilePart p)) (compilePart head) tail
    in
      combinedFn st0

compileIf :: CompEnv -> Expr -> Expr -> Array (Tuple Expr Expr) -> Maybe Expr -> CompState -> Either String CompState
compileIf env cond thenBr elifs mElse st0 =
  let
    elseExpr = case Array.uncons elifs of
      Nothing -> fromMaybe EIdentity mElse
      Just { head: Tuple c2 b2, tail } -> EIf c2 b2 tail mElse
  in do
    let st1 = emit OpDup st0
    st2 <- compile env cond st1
    let jfPos = curPc st2
    let st3 = emit (OpJumpIfFalse 0) st2
    st4 <- compile env thenBr st3
    let jmpEnd = curPc st4
    let st5 = emit (OpJump 0) st4
    let elsePc = curPc st5
    st6 <- compile env elseExpr (patchAt jfPos (OpJumpIfFalse elsePc) st5)
    let endPc = curPc st6
    Right (patchAt jmpEnd (OpJump endPc) st6)

compileTry :: CompEnv -> Expr -> Maybe Expr -> CompState -> Either String CompState
compileTry env body mHandler st0 = do
  let tryPos = curPc st0
  let st1 = emitCtrl (CtrlTryBegin 0) st0
  st2 <- compile env body st1
  let st3 = emitCtrl CtrlTryEnd st2
  let jmpEnd = curPc st3
  let st4 = emit (OpJump 0) st3
  let catchPc = curPc st4
  let st5 = patchAt tryPos (OpCtrl (CtrlTryBegin catchPc)) st4
  st6 <- case mHandler of
    Nothing -> Right (emit OpBacktrack st5)
    Just handler -> compile env handler st5
  let endPc = curPc st6
  Right (patchAt jmpEnd (OpJump endPc) st6)

compileAs :: CompEnv -> Expr -> Pattern -> Expr -> CompState -> Either String CompState
compileAs env src pat body st0 = do
  let st1 = emit OpPushScope (emit OpDup st0) -- [in, in]
  st2 <- compile env src st1 -- [val, in]
  st3 <- compilePattern env pat st2 -- [in]
  st4 <- compile env body st3
  Right (emit OpPopScope st4)

compilePattern :: CompEnv -> Pattern -> CompState -> Either String CompState
compilePattern env pat st0 = case pat of
  PatVar name ->
    let
      Tuple vid st1 = internVar name st0
    in
      Right (emit (OpBindVar vid) st1)
  PatArr subPats -> do
    st1 <- foldCompIdx (compileArrPatElem env) st0 subPats
    Right (emit OpPop st1)
  PatObj entries -> do
    st1 <- foldComp (compileObjPatEntry env) st0 entries
    Right (emit OpPop st1)
  PatAlt p1 p2 -> do
    let vars1 = patternVars p1
    let vars2 = patternVars p2
    let onlyIn2 = Array.filter (\v -> not (Array.elem v vars1)) vars2
    let onlyIn1 = Array.filter (\v -> not (Array.elem v vars2)) vars1
    -- Save val on stack, try p1; if p1 errors, null-bind vars exclusive to p1 and run p2.
    let st1 = emit OpDup st0 -- [val, val]
    let tryPos = curPc st1
    let st2 = emitCtrl (CtrlTryBegin 0) st1
    st3 <- compilePattern env p1 st2 -- [val]
    let st4 = bindNulls onlyIn2 st3
    let st5 = emit OpPop (emitCtrl CtrlTryEnd st4) -- []
    let jmpEnd = curPc st5
    let st6 = emit (OpJump 0) st5
    let catchPc = curPc st6
    let st7 = emit OpPop (patchAt tryPos (OpCtrl (CtrlTryBegin catchPc)) st6) -- drop error -> [val]
    let st8 = bindNulls onlyIn1 st7
    st9 <- compilePattern env p2 st8 -- []
    let endPc = curPc st9
    Right (patchAt jmpEnd (OpJump endPc) st9)

bindNulls :: Array String -> CompState -> CompState
bindNulls vars st0 = go 0 st0
  where
  len = Array.length vars
  go i st
    | i >= len = st
    | otherwise = case Array.index vars i of
        Nothing -> st
        Just v ->
          let
            Tuple vid st1 = internVar v st
            st2 = emit (OpPushConst JNull) st1
          in
            go (i + 1) (emit (OpBindVar vid) st2)

patternVars :: Pattern -> Array String
patternVars = case _ of
  PatVar v -> [ v ]
  PatArr ps -> Array.concatMap patternVars ps
  PatObj es -> Array.concatMap entryVars es
  PatAlt p1 p2 -> patternVars p1 <> patternVars p2
  where
  entryVars = case _ of
    PatKeyLit _ p -> patternVars p
    PatKeyVar v Nothing -> [ v ]
    PatKeyVar v (Just p) -> Array.cons v (patternVars p)
    PatKeyExpr _ p -> patternVars p

compileArrPatElem :: CompEnv -> Int -> CompState -> Pattern -> Either String CompState
compileArrPatElem env idx st0 subPat = do
  let st1 = emit OpIndex (emit (OpPushConst (JNum (Int.toNumber idx))) (emit OpDup st0))
  compilePattern env subPat st1

compileObjPatEntry :: CompEnv -> CompState -> ObjPatEntry -> Either String CompState
compileObjPatEntry env st0 = case _ of
  PatKeyLit k subPat -> do
    let st1 = emit (OpField k) (emit OpDup st0)
    compilePattern env subPat st1
  PatKeyVar name Nothing ->
    let
      Tuple vid st1 = internVar name st0
    in
      Right (emit (OpBindVar vid) (emit (OpField name) (emit OpDup st1)))
  PatKeyVar name (Just subPat) -> do
    let Tuple vid st1 = internVar name st0
    let st2 = emit (OpBindVar vid) (emit OpDup (emit (OpField name) (emit OpDup st1)))
    compilePattern env subPat st2
  PatKeyExpr kExpr subPat -> do
    -- Evaluate dynamic key expression against the destructured value itself.
    let st1 = emit OpDup (emit OpDup st0) -- [val, val, val]
    st2 <- compile env kExpr st1 -- [k, val, val]
    let st3 = emit OpIndex st2 -- [val[k], val]
    compilePattern env subPat st3

compileReduce :: CompEnv -> Expr -> Pattern -> Expr -> Expr -> CompState -> Either String CompState
compileReduce env src pat initExpr updExpr st0 = do
  let Tuple slotId st1 = freshSlot st0
  let st2 = emit OpDup st1 -- [in, in]
  st3 <- compile env initExpr st2 -- [acc0, in]
  let startPos = curPc st3
  let st4 = emitCtrl (CtrlReduceStart 0 slotId) st3 -- pops acc0, pushes slot scope -> [in]
  st5 <- compile env src st4 -- [v]
  st6 <- compilePattern env pat st5 -- []
  let st7 = emitCtrl (CtrlReducePrep slotId) st6 -- [acc]
  st8 <- compile env updExpr st7 -- [acc']
  let st9 = emit OpBacktrack (emitCtrl (CtrlReduceStore slotId) st8)
  let endPc = curPc st9
  Right (patchAt startPos (OpCtrl (CtrlReduceStart endPc slotId)) st9)

compileForeach :: CompEnv -> Expr -> Pattern -> Expr -> Expr -> Maybe Expr -> CompState -> Either String CompState
compileForeach env src pat initExpr updExpr mExt st0 = do
  let Tuple slotId st1 = freshSlot st0
  let st2 = emit OpDup st1 -- [in, in]
  st3 <- compile env initExpr st2 -- [acc0, in]
  let st4 = emitCtrl (CtrlForeachStart slotId) st3 -- pops acc0, pushes slot scope -> [in]
  st5 <- compile env src st4 -- [v]
  st6 <- compilePattern env pat st5 -- []
  let st7 = emitCtrl (CtrlForeachPrep slotId) st6 -- [acc]
  st8 <- compile env updExpr st7 -- [acc']
  let st9 = emitCtrl (CtrlForeachStore slotId) st8 -- [acc'] (also stored in reduceStack)
  st10 <- case mExt of
    Nothing -> Right st9
    Just extExpr -> compile env extExpr st9
  Right (emit OpPopScope st10)

compileDef :: CompEnv -> FuncDef -> Expr -> CompState -> Either String CompState
compileDef env defRec rest st0 = do
  let arity = Array.length defRec.params
  let
    paramInfo = Array.mapWithIndex
      (\idx p -> case p of
        ParamFilter n -> { filterName: n, valInfo: Nothing }
        ParamValue v -> { filterName: v, valInfo: Just (Tuple ("$__vp_" <> show idx) v) })
      defRec.params
  let Tuple fnId stA = internFunc defRec.name arity st0
  let Tuple paramSpecs stB = internParamSpecs paramInfo stA
  let
    wrappedBody = Array.foldr
      (\pi acc -> case pi.valInfo of
        Nothing -> acc
        Just (Tuple vpFn vName) -> EAs (ECall vpFn []) (PatVar vName) acc)
      defRec.body
      paramInfo
  let
    addParamFuncs s pi =
      let
        s1 = Set.insert (funcKey pi.filterName 0) s
      in
        case pi.valInfo of
          Nothing -> s1
          Just (Tuple vpFn _) -> Set.insert (funcKey vpFn 0) s1
  let bodyEnv = env { localFuncs = Set.insert (funcKey defRec.name arity) (Array.foldl addParamFuncs env.localFuncs paramInfo) }
  let restEnv = env { localFuncs = Set.insert (funcKey defRec.name arity) env.localFuncs }
  let jmpPos = curPc stB
  let st1 = emit (OpJump 0) stB
  let bodyPc = curPc st1
  st2 <- compile bodyEnv wrappedBody st1
  let st3 = emit OpRet st2
  let afterBodyPc = curPc st3
  let st4 = patchAt jmpPos (OpJump afterBodyPc) st3
  let st5 = emitCtrl (CtrlDefFunc fnId bodyPc paramSpecs) (emit OpPushScope st4)
  st6 <- compile restEnv rest st5
  Right (emit OpPopScope st6)
  where
  internParamSpecs pis stInit = go 0 stInit Nil
    where
    len = Array.length pis
    go i st acc
      | i >= len = Tuple (Array.fromFoldable (List.reverse acc)) st
      | otherwise = case Array.index pis i of
          Nothing -> Tuple (Array.fromFoldable (List.reverse acc)) st
          Just pi ->
            let
              Tuple fId st1 = internFunc pi.filterName 0 st
            in
              case pi.valInfo of
                Nothing -> go (i + 1) st1 (Cons (Tuple fId Nothing) acc)
                Just (Tuple vpFn _) ->
                  let
                    Tuple vpId st2 = internFunc vpFn 0 st1
                  in
                    go (i + 1) st2 (Cons (Tuple fId (Just vpId)) acc)

compileAssign :: CompEnv -> AssignOp -> Expr -> Expr -> CompState -> Either String CompState
compileAssign env op pathExpr rhsExpr st0 = case op of
  AsgEq -> do
    -- Evaluate rhs on root first (each rhs value updates all paths of pathExpr).
    let st1 = emit OpDup st0 -- [root, root]
    st2 <- compile env rhsExpr st1 -- [rhsVal, root]
    let st3 = emit OpOver st2 -- [root, rhsVal, root]
    st4 <- compile env (EArr (Just (EBuiltin "path" [ pathExpr ]))) st3 -- [pathsArr, rhsVal, root]
    Right (emitCtrl CtrlAssignApply st4)
  AsgPipe -> case pathExpr of
    EField k -> do
      let startPos = curPc st0
      let st1 = emitCtrl (CtrlUpdateField k 0) st0
      st2 <- compile env rhsExpr st1
      let st3 = emitCtrl CtrlUpdateFieldDone st2
      let endPc = curPc st3
      Right (patchAt startPos (OpCtrl (CtrlUpdateField k endPc)) st3)
    EEach -> do
      let startPos = curPc st0
      let st1 = emitCtrl (CtrlMapValues 0) st0
      st2 <- compile env rhsExpr st1
      let st3 = emitCtrl CtrlMapValuesDone st2
      let endPc = curPc st3
      Right (patchAt startPos (OpCtrl (CtrlMapValues endPc)) st3)
    _ ->
      let
        isBareEmpty = case rhsExpr of
          EBuiltin "empty" [] -> true
          ECall "empty" [] -> not (Set.member "empty/0" env.localFuncs)
          _ -> false
      in
        if isBareEmpty then do
          let st1 = emit OpDup st0
          st2 <- compile env (EArr (Just (EBuiltin "path" [ pathExpr ]))) st1
          Right (emit (OpBuiltin1 B1DelPaths) st2)
        else do
          let st1 = emit OpDup st0
          st2 <- compile env (EArr (Just (EBuiltin "path" [ pathExpr ]))) st1
          let startPos = curPc st2
          let st3 = emitCtrl (CtrlUpdateStart 0) st2
          st4 <- compile env rhsExpr st3
          let st5 = emitCtrl CtrlUpdateDone st4
          let endPc = curPc st5
          Right (patchAt startPos (OpCtrl (CtrlUpdateStart endPc)) st5)
  _ ->
    let
      binOp = case op of
        AsgAdd -> OpAdd
        AsgSub -> OpSub
        AsgMul -> OpMul
        AsgDiv -> OpDiv
        AsgMod -> OpMod
        AsgAlt -> OpAlt
        _ -> OpAdd
      Tuple inV st1 = freshName "__opasg_in_" st0
      Tuple rhsV st2 = freshName "__opasg_rhs_" st1
      desugared =
        EAs EIdentity (PatVar inV)
          (EAs rhsExpr (PatVar rhsV)
            (EPipe (EVar inV) (EAssign AsgPipe pathExpr (EBinOp binOp EIdentity (EVar rhsV)))))
    in
      compile env desugared st2

-- | Function calls: user lexical defs take priority over builtins when shadowed.
compileCall :: CompEnv -> String -> Array Expr -> CompState -> Either String CompState
compileCall env name args st0 =
  let
    arity = Array.length args
  in
    if Set.member (funcKey name arity) env.localFuncs then
      compileUserCall env name args st0
    else
      case compileBuiltinCall env name args st0 of
        Just res -> res
        Nothing -> compileUserCall env name args st0

compileUserCall :: CompEnv -> String -> Array Expr -> CompState -> Either String CompState
compileUserCall env name args st0 =
  let
    arity = Array.length args
    dispName = funcKey name arity
    Tuple fid stA = internFuncKey dispName st0
  in
    if Array.null args then
      Right (emit (OpCall fid dispName []) stA)
    else do
      let jmpPos = curPc stA
      let st1 = emit (OpJump 0) stA
      Tuple argPcs st2 <- compileArgThunks env args st1 Nil
      let afterArgsPc = curPc st2
      let st3 = patchAt jmpPos (OpJump afterArgsPc) st2
      Right (emit (OpCall fid dispName argPcs) st3)

compileArgThunks :: CompEnv -> Array Expr -> CompState -> List Int -> Either String (Tuple (Array Int) CompState)
compileArgThunks env args st0 acc = go 0 st0 acc
  where
  len = Array.length args
  go i st pcs
    | i >= len = Right (Tuple (Array.fromFoldable (List.reverse pcs)) st)
    | otherwise = case Array.index args i of
        Nothing -> Right (Tuple (Array.fromFoldable (List.reverse pcs)) st)
        Just argExpr -> do
          let argPc = curPc st
          st1 <- compile env argExpr st
          let st2 = emit OpRet st1
          go (i + 1) st2 (Cons argPc pcs)

-- | Builtin dispatch: zero-arg, 1-arg, 2-arg, 3-arg standard library & higher-order filters.
compileBuiltinCall :: CompEnv -> String -> Array Expr -> CompState -> Maybe (Either String CompState)
compileBuiltinCall env name args st0 = case name, args of
  -- Stream & control builtins
  "empty", [] -> Just (Right (emit OpBacktrack st0))
  "select", [ predExpr ] -> Just $ do
    let st1 = emit OpDup st0
    st2 <- compile env predExpr st1
    let jfPos = curPc st2
    let st3 = emit (OpJumpIfFalse 0) st2
    let jmpOk = curPc st3
    let st4 = emit (OpJump 0) st3
    let failPc = curPc st4
    let st5 = emit OpBacktrack (emit OpPop (patchAt jfPos (OpJumpIfFalse failPc) st4))
    let okPc = curPc st5
    Right (patchAt jmpOk (OpJump okPc) st5)

  -- Type selector builtins (native 1-opcode filters)
  "values", [] -> Just (compile env (EBuiltin "select" [ EBinOp OpNe EIdentity (ELit JNull) ]) st0)
  "nulls", [] -> Just (Right (emitCtrl (CtrlSelectType 0) st0))
  "booleans", [] -> Just (Right (emitCtrl (CtrlSelectType 1) st0))
  "numbers", [] -> Just (Right (emitCtrl (CtrlSelectType 2) st0))
  "strings", [] -> Just (Right (emitCtrl (CtrlSelectType 3) st0))
  "arrays", [] -> Just (Right (emitCtrl (CtrlSelectType 4) st0))
  "objects", [] -> Just (Right (emitCtrl (CtrlSelectType 5) st0))
  "iterables", [] -> Just (Right (emitCtrl (CtrlSelectType 6) st0))
  "scalars", [] -> Just (Right (emitCtrl (CtrlSelectType 7) st0))
  "normals", [] -> Just (compile env (EBuiltin "select" [ EBuiltin "isnormal" [] ]) st0)
  "finites", [] -> Just (compile env (EBuiltin "select" [ EBuiltin "isfinite" [] ]) st0)

  -- Higher-order collection builtins
  "map", [ f ] -> Just (compile env (EArr (Just (EPipe EEach f))) st0)
  "map_values", [ f ] -> Just $ do
    let startPos = curPc st0
    let st1 = emitCtrl (CtrlMapValues 0) st0
    st2 <- compile env f st1
    let st3 = emitCtrl CtrlMapValuesDone st2
    let endPc = curPc st3
    Right (patchAt startPos (OpCtrl (CtrlMapValues endPc)) st3)
  "with_entries", [ f ] -> Just (compile env (EPipe (EBuiltin "to_entries" []) (EPipe (EBuiltin "map" [ f ]) (EBuiltin "from_entries" []))) st0)
  "in", [ xs ] -> Just $
    let Tuple kV st1 = freshName "__in_k_" st0 in
    compile env (EAs EIdentity (PatVar kV) (EPipe xs (EBuiltin "has" [ EVar kV ]))) st1

  -- Range streaming builtins (O(1) memory via ForkRange)
  "range", [ upto ] -> Just $ do
    st1 <- compile env upto st0
    Right (emitCtrl CtrlRange1 st1)
  "range", [ fromE, uptoE ] -> Just $ do
    let st1 = emit OpDup st0
    st2 <- compile env fromE st1
    let st3 = emit OpSwap st2
    st4 <- compile env uptoE st3
    Right (emitCtrl CtrlRange2 st4)
  "range", [ fromE, uptoE, stepE ] -> Just $ do
    let Tuple inV st1 = freshName "__rng_in_" st0
    let Tuple inVid st1b = internVar inV st1
    let st2 = emit OpPushScope st1b
    let st3 = emit (OpBindVar inVid) st2
    st4 <- compile env fromE (emit (OpLoadVar inVid inV) (emit (OpPushConst JNull) st3))
    st5 <- compile env uptoE (emit (OpLoadVar inVid inV) (emit (OpPushConst JNull) st4))
    st6 <- compile env stepE (emit (OpLoadVar inVid inV) (emit (OpPushConst JNull) st5))
    Right (emit OpPopScope (emitCtrl CtrlRange3 st6))

  -- limit / first / last / nth / isempty
  "limit", [ nExpr, bodyExpr ] -> Just $ do
    let Tuple slotId st1 = freshSlot st0
    let st2 = emit OpDup st1 -- [in, in]
    st3 <- compile env nExpr st2 -- [n, in]
    let st4 = emitCtrl (CtrlLimitStart false slotId) st3 -- pops n, sets limit + slot scope; leaves [in]
    st5 <- compile env bodyExpr st4
    Right (emitCtrl (CtrlLimitCheck slotId) st5)

  "first", [] -> Just (compile env (EIndex false EIdentity (ELit (JNum 0.0))) st0)
  "first", [ e ] -> Just (compile env (EBuiltin "limit" [ ELit (JNum 1.0), e ]) st0)
  "last", [] -> Just (compile env (EIndex false EIdentity (ELit (JNum (-1.0)))) st0)
  "last", [ e ] -> Just $
    let Tuple xV st1 = freshName "__last_" st0 in
    compile env (EReduce e (PatVar xV) (ELit JNull) (EVar xV)) st1
  "nth", [ nExpr ] -> Just (compile env (EIndex false EIdentity nExpr) st0)
  "nth", [ nExpr, genExpr ] -> Just $ do
    let Tuple slotId st1 = freshSlot st0
    let st2 = emit OpDup st1 -- [in, in]
    st3 <- compile env nExpr st2 -- [n, in]
    let st4 = emitCtrl (CtrlLimitStart true slotId) st3 -- pops n, validates n >= 0, sets skip=n, rem=1; leaves [in] with path
    st5 <- compile env genExpr st4
    Right (emitCtrl (CtrlLimitCheck slotId) st5)
  "isempty", [ e ] -> Just (compile env (EBuiltin "first" [ EComma (EPipe e (ELit (JBool false))) (ELit (JBool true)) ]) st0)

  -- any / all (0, 1, 2 args) with short-circuiting via isempty/select
  "any", [] -> Just (compile env (EBuiltin "any" [ EEach, EIdentity ]) st0)
  "any", [ cond ] -> Just (compile env (EBuiltin "any" [ EEach, cond ]) st0)
  "any", [ gen, cond ] -> Just $
    compile env (EPipe (EBuiltin "isempty" [ EPipe gen (EBuiltin "select" [ cond ]) ]) (EBuiltin "not" [])) st0
  "all", [] -> Just (compile env (EBuiltin "all" [ EEach, EIdentity ]) st0)
  "all", [ cond ] -> Just (compile env (EBuiltin "all" [ EEach, cond ]) st0)
  "all", [ gen, cond ] -> Just $
    compile env (EBuiltin "isempty" [ EPipe gen (EBuiltin "select" [ EPipe cond (EBuiltin "not" []) ]) ]) st0

  -- add/0 and add/1 (jq 1.7 supports add(f))
  "add", [] -> Just (Right (emit (OpBuiltin0 B0Add) st0))
  "add", [ f ] -> Just (compile env (EPipe (EArr (Just f)) (EBuiltin "add" [])) st0)

  -- Keyed array higher-order ops: sort_by, group_by, unique_by, min_by, max_by
  "sort_by", [ f ] -> Just (compileKeyedBy env B0SortByPairs f st0)
  "group_by", [ f ] -> Just (compileKeyedBy env B0GroupByPairs f st0)
  "unique_by", [ f ] -> Just (compileKeyedBy env B0UniqueByPairs f st0)
  "min_by", [ f ] -> Just (compileKeyedBy env B0MinByPairs f st0)
  "max_by", [ f ] -> Just (compileKeyedBy env B0MaxByPairs f st0)

  -- path / paths / leaf_paths / del / pick
  "path", [ pExpr ] -> Just $ do
    let st1 = emitCtrl CtrlPathStart st0
    st2 <- compile env pExpr st1
    Right (emitCtrl CtrlPathEmit st2)

  "del", [ pExpr ] -> Just $ do
    let st1 = emit OpDup st0
    st2 <- compile env (EArr (Just (EBuiltin "path" [ pExpr ]))) st1
    Right (emit (OpBuiltin1 B1DelPaths) st2)

  "pick", [ pExpr ] -> Just $
    let
      Tuple inV st1 = freshName "__pick_in_" st0
      Tuple pV st2 = freshName "__pick_p_" st1
      desugared =
        EAs EIdentity (PatVar inV)
          (EReduce (EBuiltin "path" [ pExpr ]) (PatVar pV) (ELit JNull)
            (EBuiltin "setpath" [ EVar pV, EPipe (EVar inV) (EBuiltin "getpath" [ EVar pV ]) ]))
    in
      compile env desugared st2

  "paths", [] -> Just $
    -- All non-empty paths in depth-first pre-order.
    let
      Tuple fnName st1 = freshName "__paths_" st0
      Tuple kV st2 = freshName "__pk_" st1
      Tuple pV st3 = freshName "__pp_" st2
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body:
              EIf (EBinOp OpOr (EBinOp OpEq (EBuiltin "type" []) (ELit (JStr "array"))) (EBinOp OpEq (EBuiltin "type" []) (ELit (JStr "object"))))
                (EAs EIdentity (PatVar pV)
                  (EPipe
                    (EPipe (EBuiltin "keys_unsorted" []) EEach)
                    (EAs EIdentity (PatVar kV)
                      (EComma
                        (EArr (Just (EVar kV)))
                        (EPipe
                          (EPipe (EIndex false (EVar pV) (EVar kV)) (ECall fnName []))
                          (EBinOp OpAdd (EArr (Just (EVar kV))) EIdentity))))))
                []
                (Just (EBuiltin "empty" []))
          }
          (ECall fnName [])
    in
      compile env defExpr st3

  "paths", [ predExpr ] -> Just $
    let
      Tuple inV st1 = freshName "__pf_in_" st0
      Tuple pV st2 = freshName "__pf_p_" st1
      desugared =
        EAs EIdentity (PatVar inV)
          (EPipe (EBuiltin "paths" [])
            (EAs EIdentity (PatVar pV)
              (EPipe (EPipe (EVar inV) (EBuiltin "getpath" [ EVar pV ]))
                (EPipe (EBuiltin "select" [ predExpr ]) (EVar pV)))))
    in
      compile env desugared st2

  "leaf_paths", [] -> Just (compile env (EBuiltin "paths" [ EBuiltin "scalars" [] ]) st0)

  -- recurse /0, /1, /2
  "recurse", [] -> Just (Right (emitCtrl CtrlRecurse0 st0))

  "recurse", [ f ] -> Just $
    let
      Tuple fnName st1 = freshName "__rec1_" st0
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body: EComma EIdentity (EPipe f (ECall fnName []))
          }
          (ECall fnName [])
    in
      compile env defExpr st1

  "recurse", [ f, cond ] -> Just $
    let
      Tuple fnName st1 = freshName "__rec2_" st0
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body: EComma EIdentity (EPipe f (EPipe (EBuiltin "select" [ cond ]) (ECall fnName [])))
          }
          (ECall fnName [])
    in
      compile env defExpr st1

  -- walk(f): native container dispatch with single-pass map_values on objects and map on arrays.
  "walk", [ f ] -> Just $ do
    let Tuple fnName st1 = freshName "__walk_" st0
    let Tuple fnId st2 = internFunc fnName 0 st1
    let jmpPos = curPc st2
    let st3 = emit (OpJump 0) st2
    let bodyPc = curPc st3
    let branchPos = curPc st3
    let st4 = emitCtrl (CtrlBranchContainer 0 0) st3
    let fPc = curPc st4
    st5 <- compile env f st4
    let st6 = emit OpRet st5
    let objPc = curPc st6
    let st7 = emitCtrl (CtrlMapValues fPc) st6
    let st8 = emit (OpCall fnId (funcKey fnName 0) []) st7
    let st9 = emitCtrl CtrlMapValuesDone st8
    let arrPc = curPc st9
    let st10 = emitCtrl (CtrlCollectStart fPc) st9
    let st11 = emit OpEach st10
    let st12 = emit (OpCall fnId (funcKey fnName 0) []) st11
    let st13 = emit OpCollectPush st12
    let afterBodyPc = curPc st13
    let st14 = patchAt branchPos (OpCtrl (CtrlBranchContainer objPc arrPc)) (patchAt jmpPos (OpJump afterBodyPc) st13)
    let st15 = emitCtrl (CtrlDefFunc fnId bodyPc []) (emit OpPushScope st14)
    let st16 = emit (OpCall fnId (funcKey fnName 0) []) st15
    Right (emit OpPopScope st16)

  -- while(cond; update), until(cond; next), repeat(f)
  "while", [ cond, upd ] -> Just $
    let
      Tuple fnName st1 = freshName "__while_" st0
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body: EIf cond (EComma EIdentity (EPipe upd (ECall fnName []))) [] (Just (EBuiltin "empty" []))
          }
          (ECall fnName [])
    in
      compile env defExpr st1

  "until", [ cond, next ] -> Just $
    let
      Tuple fnName st1 = freshName "__until_" st0
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body: EIf cond EIdentity [] (Just (EPipe next (ECall fnName [])))
          }
          (ECall fnName [])
    in
      compile env defExpr st1

  "repeat", [ f ] -> Just $
    let
      Tuple fnName st1 = freshName "__repeat_" st0
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body: EComma f (ECall fnName [])
          }
          (ECall fnName [])
    in
      compile env defExpr st1

  -- combinations/0 and combinations/1
  "combinations", [] -> Just $
    let
      Tuple fnName st1 = freshName "__comb_" st0
      Tuple xV st2 = freshName "__cx_" st1
      defExpr =
        EDef
          { name: fnName
          , params: []
          , body:
              EIf (EBinOp OpEq (EBuiltin "length" []) (ELit (JNum 0.0)))
                (EArr Nothing)
                []
                (Just
                  (EAs (EPipe (EIndex false EIdentity (ELit (JNum 0.0))) EEach) (PatVar xV)
                    (EPipe (ESlice false EIdentity (Just (ELit (JNum 1.0))) Nothing)
                      (EPipe (ECall fnName []) (EBinOp OpAdd (EArr (Just (EVar xV))) EIdentity)))))
          }
          (ECall fnName [])
    in
      compile env defExpr st2

  "combinations", [ nExpr ] -> Just $
    let
      Tuple inV st1 = freshName "__cn_in_" st0
      desugared =
        EAs EIdentity (PatVar inV)
          (EPipe (EArr (Just (EPipe (EBuiltin "range" [ nExpr ]) (EVar inV)))) (EBuiltin "combinations" []))
    in
      compile env desugared st1

  -- Zero-arg direct builtins
  "keys", [] -> Just (Right (emit (OpBuiltin0 B0Keys) st0))
  "keys_unsorted", [] -> Just (Right (emit (OpBuiltin0 B0KeysUnsorted) st0))
  "length", [] -> Just (Right (emit (OpBuiltin0 B0Length) st0))
  "utf8bytelength", [] -> Just (Right (emit (OpBuiltin0 B0Utf8ByteLength) st0))
  "type", [] -> Just (Right (emit (OpBuiltin0 B0Type) st0))
  "flatten", [] -> Just (Right (emit (OpBuiltin0 B0Flatten) st0))
  "reverse", [] -> Just (Right (emit (OpBuiltin0 B0Reverse) st0))
  "sort", [] -> Just (Right (emit (OpBuiltin0 B0Sort) st0))
  "unique", [] -> Just (Right (emit (OpBuiltin0 B0Unique) st0))
  "min", [] -> Just (Right (emit (OpBuiltin0 B0Min) st0))
  "max", [] -> Just (Right (emit (OpBuiltin0 B0Max) st0))
  "to_entries", [] -> Just (Right (emit (OpBuiltin0 B0ToEntries) st0))
  "from_entries", [] -> Just (Right (emit (OpBuiltin0 B0FromEntries) st0))
  "ascii_downcase", [] -> Just (Right (emit (OpBuiltin0 B0AsciiDowncase) st0))
  "ascii_upcase", [] -> Just (Right (emit (OpBuiltin0 B0AsciiUpcase) st0))
  "tonumber", [] -> Just (Right (emit (OpBuiltin0 B0ToNumber) st0))
  "tostring", [] -> Just (Right (emit (OpBuiltin0 B0ToString) st0))
  "toboolean", [] -> Just (Right (emit (OpBuiltin0 B0ToBoolean) st0))
  "fromjson", [] -> Just (Right (emit (OpBuiltin0 B0FromJson) st0))
  "tojson", [] -> Just (Right (emit (OpBuiltin0 B0ToJson) st0))
  "floor", [] -> Just (Right (emit (OpBuiltin0 B0Floor) st0))
  "ceil", [] -> Just (Right (emit (OpBuiltin0 B0Ceil) st0))
  "round", [] -> Just (Right (emit (OpBuiltin0 B0Round) st0))
  "trunc", [] -> Just (Right (emit (OpBuiltin0 B0Trunc) st0))
  "abs", [] -> Just (Right (emit (OpBuiltin0 B0Abs) st0))
  "fabs", [] -> Just (Right (emit (OpBuiltin0 B0FAbs) st0))
  "sqrt", [] -> Just (Right (emit (OpBuiltin0 B0Sqrt) st0))
  "not", [] -> Just (Right (emit (OpBuiltin0 B0Not) st0))
  "explode", [] -> Just (Right (emit (OpBuiltin0 B0Explode) st0))
  "implode", [] -> Just (Right (emit (OpBuiltin0 B0Implode) st0))
  "transpose", [] -> Just (Right (emit (OpBuiltin0 B0Transpose) st0))
  "infinite", [] -> Just (Right (emit (OpBuiltin0 B0Infinite) st0))
  "nan", [] -> Just (Right (emit (OpBuiltin0 B0Nan) st0))
  "isinfinite", [] -> Just (Right (emit (OpBuiltin0 B0IsInfinite) st0))
  "isnan", [] -> Just (Right (emit (OpBuiltin0 B0IsNan) st0))
  "isfinite", [] -> Just (Right (emit (OpBuiltin0 B0IsFinite) st0))
  "isnormal", [] -> Just (Right (emit (OpBuiltin0 B0IsNormal) st0))
  "error", [] -> Just (Right (emitCtrl CtrlError0 st0))

  -- 1-arg value builtins: evaluate arg against input `.`, then run OpBuiltin1 or Ctrl
  "has", [ a ] -> Just (compileBuiltin1 env B1Has a st0)
  "flatten", [ a ] -> Just (compileBuiltin1 env B1FlattenN a st0)
  "getpath", [ a ] -> Just $ do
    let st1 = emit OpDup st0
    st2 <- compile env a st1
    Right (emitCtrl CtrlGetPath st2)
  "delpaths", [ a ] -> Just (compileBuiltin1 env B1DelPaths a st0)
  "split", [ a ] -> Just (compileBuiltin1 env B1Split a st0)
  "join", [ a ] -> Just (compileBuiltin1 env B1Join a st0)
  "startswith", [ a ] -> Just (compileBuiltin1 env B1StartsWith a st0)
  "endswith", [ a ] -> Just (compileBuiltin1 env B1EndsWith a st0)
  "ltrimstr", [ a ] -> Just (compileBuiltin1 env B1LTrimStr a st0)
  "rtrimstr", [ a ] -> Just (compileBuiltin1 env B1RTrimStr a st0)
  "contains", [ a ] -> Just (compileBuiltin1 env B1Contains a st0)
  "inside", [ a ] -> Just (compileBuiltin1 env B1Inside a st0)
  "indices", [ a ] -> Just (compileBuiltin1 env B1Indices a st0)
  "index", [ a ] -> Just (compileBuiltin1 env B1Index a st0)
  "rindex", [ a ] -> Just (compileBuiltin1 env B1RIndex a st0)
  "bsearch", [ a ] -> Just (compileBuiltin1 env B1BSearch a st0)
  "error", [ a ] -> Just $ do
    let st1 = emit OpDup st0
    st2 <- compile env a st1
    Right (emitCtrl CtrlError1 st2)

  -- 2-arg value builtin: setpath(path; val) evaluates val outer, path inner (matching jq/gojq).
  "setpath", [ pExpr, vExpr ] -> Just $ do
    let Tuple inV st1 = freshName "__sp_in_" st0
    let Tuple inVid st1b = internVar inV st1
    let st2 = emit OpPushScope st1b
    let st3 = emit (OpBindVar inVid) (emit OpDup st2) -- [in] with inV bound
    st4 <- compile env vExpr (emit (OpLoadVar inVid inV) (emit (OpPushConst JNull) st3)) -- [v, in]
    st5 <- compile env pExpr (emit (OpLoadVar inVid inV) (emit (OpPushConst JNull) st4)) -- [p, v, in]
    Right (emit OpPopScope (emitCtrl CtrlSetPath (emit OpSwap st5)))

  _, _ -> Nothing

compileBuiltin1 :: CompEnv -> Builtin1 -> Expr -> CompState -> Either String CompState
compileBuiltin1 env bid argExpr st0 = do
  let st1 = emit OpDup st0 -- [in, in]
  st2 <- compile env argExpr st1 -- [arg, in]
  Right (emit (OpBuiltin1 bid) st2)

-- | Compiles `sort_by(f)`, `group_by(f)`, `unique_by(f)`, `min_by(f)`, `max_by(f)`.
-- | Builds `[[keys, idx, elem], ...]` preserving original index for guaranteed stability,
-- | then dispatches to the native helper builtin.
compileKeyedBy :: CompEnv -> Builtin0 -> Expr -> CompState -> Either String CompState
compileKeyedBy env bid keyExpr st0 =
  let
    Tuple arrV st1 = freshName "__kb_arr_" st0
    Tuple iV st2 = freshName "__kb_i_" st1
    Tuple xV st3 = freshName "__kb_x_" st2
    keyedArrExpr =
      EIf (EBinOp OpNe (EBuiltin "type" []) (ELit (JStr "array")))
        (EBuiltin "error" [ ELit (JStr "Cannot apply *_by to non-array") ])
        []
        (Just
          (EAs EIdentity (PatVar arrV)
            (EArr
              (Just
                (EPipe (EBuiltin "range" [ EBuiltin "length" [] ])
                  (EAs EIdentity (PatVar iV)
                    (EAs (EIndex false (EVar arrV) (EVar iV)) (PatVar xV)
                      (EArr (Just (EComma (EArr (Just (EPipe (EVar xV) keyExpr))) (EComma (EVar iV) (EVar xV))))))))))))
  in do
    st4 <- compile env keyedArrExpr st3
    Right (emit (OpBuiltin0 bid) st4)

foldComp :: forall a. (CompState -> a -> Either String CompState) -> CompState -> Array a -> Either String CompState
foldComp f st0 arr = go 0 st0
  where
  len = Array.length arr
  go i st
    | i >= len = Right st
    | otherwise = case Array.index arr i of
        Nothing -> Right st
        Just x -> case f st x of
          Left err -> Left err
          Right st' -> go (i + 1) st'

foldCompIdx :: forall a. (Int -> CompState -> a -> Either String CompState) -> CompState -> Array a -> Either String CompState
foldCompIdx f st0 arr = go 0 st0
  where
  len = Array.length arr
  go i st
    | i >= len = Right st
    | otherwise = case Array.index arr i of
        Nothing -> Right st
        Just x -> case f i st x of
          Left err -> Left err
          Right st' -> go (i + 1) st'
