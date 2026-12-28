module Black.Format
  ( FormatOptions
  , defaultOptions
  , formatModule
  ) where

import Prelude

import Black.Ast (Arg(..), ArgItem, BinOp(..), BoolOp(..), CmpOp(..), CommentLine, CompClause, Decorator, DictEntry(..), DictItem, ElifBranch, ExceptHandler, Expr(..), ExprItem, Module(..), Param(..), ParamItem, SlicePart(..), Stmt(..), StmtItem, UnaryOp(..), WithItem, WithItemWrap, isSimpleAtomForPower, isSimpleSlicePart)
import Black.Normalize (hasUnderscoreInNumber, isFStringLiteral, normalizeComment, normalizeDocstring, normalizeNumericLiteral, normalizeStringLiteral, spacesOf)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Int.Bits ((.&.), (.|.))
import Data.Maybe (Maybe(..), isJust)
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

type FormatOptions =
  { lineLength :: Int
  }

defaultOptions :: FormatOptions
defaultOptions =
  { lineLength: 88
  }

-- Leaf kinds (unboxed Int constants)
lkNormal :: Int
lkNormal = 0

lkOpen :: Int
lkOpen = 1

lkClose :: Int
lkClose = 2

lkInvOpen :: Int
lkInvOpen = 3

lkInvClose :: Int
lkInvClose = 4

lkComma :: Int
lkComma = 5

lkDot :: Int
lkDot = 6

lkOp :: Int
lkOp = 7

lkCompKw :: Int
lkCompKw = 8

lkTernaryKw :: Int
lkTernaryKw = 9

lkStringPart :: Int
lkStringPart = 10

-- Bitflags packed into Leaf flags Int
flSpace :: Int
flSpace = 1

flSplitBefore :: Int
flSplitBefore = 2

flMagicComma :: Int
flMagicComma = 4

flExplodeOnSplit :: Int
flExplodeOnSplit = 8

flIsDefParens :: Int
flIsDefParens = 16

flDefHasStar :: Int
flDefHasStar = 32

flIsImportParens :: Int
flIsImportParens = 64

flIsSingleTuple :: Int
flIsSingleTuple = 128

-- Delimiter priorities (higher = split first)
prioNone :: Int
prioNone = 0

prioDot :: Int
prioDot = 20

prioString :: Int
prioString = 30

prioPow :: Int
prioPow = 35

prioMul :: Int
prioMul = 40

prioAdd :: Int
prioAdd = 45

prioShift :: Int
prioShift = 48

prioBitAnd :: Int
prioBitAnd = 50

prioBitXor :: Int
prioBitXor = 52

prioBitOr :: Int
prioBitOr = 55

prioCmp :: Int
prioCmp = 60

prioAnd :: Int
prioAnd = 65

prioOr :: Int
prioOr = 70

prioTernary :: Int
prioTernary = 80

prioComp :: Int
prioComp = 85

prioComma :: Int
prioComma = 100

data LeafComments = LeafComments (Array CommentLine) (Maybe String)

-- | Compact 6-field ADT Leaf (zero dynamic RecordGet overhead, cached textLen, packed bitflags,
-- | Nothing for 99%+ commentless leaves):
-- | Leaf text textLen kind delimPrio flags mComments
data Leaf = Leaf String Int Int Int Int (Maybe LeafComments)

hasFlag :: Int -> Int -> Boolean
hasFlag flags bit = (flags .&. bit) /= 0

mkLeaf :: Boolean -> String -> Leaf
mkLeaf hasSp text = Leaf text (CU.length text) lkNormal prioNone (if hasSp then flSpace else 0) Nothing

mkLeafEx :: Boolean -> String -> Int -> Int -> Int -> Maybe LeafComments -> Leaf
mkLeafEx hasSp text kind prio extraFlags mCom =
  Leaf text (CU.length text) kind prio (if hasSp then flSpace .|. extraFlags else extraFlags) mCom

leafLeading :: Maybe LeafComments -> Array CommentLine
leafLeading = case _ of
  Nothing -> []
  Just (LeafComments cs _) -> cs

leafInline :: Maybe LeafComments -> Maybe String
leafInline = case _ of
  Nothing -> Nothing
  Just (LeafComments _ ic) -> ic

leafHasComments :: Maybe LeafComments -> Boolean
leafHasComments = case _ of
  Nothing -> false
  Just (LeafComments cs ic) -> Array.length cs > 0 || isJust ic

mkComments :: Array CommentLine -> Maybe String -> Maybe LeafComments
mkComments cs ic =
  if Array.length cs == 0 && ic == Nothing then Nothing
  else Just (LeafComments cs ic)

-- Block contexts for EmptyLineTracker
blkModule :: Int
blkModule = 0

blkClass :: Int
blkClass = 1

blkFunc :: Int
blkFunc = 2

-- Previous item kinds for EmptyLineTracker
prevNone :: Int
prevNone = 0

prevDocstring :: Int
prevDocstring = 1

prevImport :: Int
prevImport = 2

prevDefOrClass :: Int
prevDefOrClass = 3

prevStub :: Int
prevStub = 4

prevSimple :: Int
prevSimple = 5

prevComment :: Int
prevComment = 6

-- | Compact 4-field ADT formatting environment: FmtEnv lineLength py36Plus py310Plus out
data FmtEnv r = FmtEnv Int Boolean Boolean (STArray r String)

-- | Format a parsed Python Module into Black 25.11.0 canonical source code.
formatModule :: FormatOptions -> Module -> String
formatModule opts mod@(Module { stmts }) =
  if Array.length stmts == 0 then ""
  else
    let
      py36 = detectPy36Module mod
      py310 = detectPy310Module mod
    in
      ST.run do
        out <- STArray.new
        let env = FmtEnv opts.lineLength py36 py310 out
        formatBlock env blkModule 0 stmts
        parts <- STArray.unsafeFreeze out
        pure (String.joinWith "" parts)

-- ============================================================================
-- Target-version feature auto-detection (TCO loops, zero record allocation)
-- ============================================================================

detectPy36Module :: Module -> Boolean
detectPy36Module (Module { stmts }) = anyStmtPy36 stmts 0 (Array.length stmts)

anyStmtPy36 :: Array StmtItem -> Int -> Int -> Boolean
anyStmtPy36 stmts i n
  | i >= n = false
  | otherwise =
      if stmtIsPy36 (unsafePartial (Array.unsafeIndex stmts i)).stmt then true
      else anyStmtPy36 stmts (i + 1) n

stmtIsPy36 :: Stmt -> Boolean
stmtIsPy36 = case _ of
  SComment _ -> false
  SExpr e -> exprIsPy36 e
  SAssign { targets, value } -> anyExprPy36 targets 0 (Array.length targets) || exprIsPy36 value
  SAnnAssign { target, ann, value } -> exprIsPy36 target || exprIsPy36 ann || maybeExprPy36 value
  SAugAssign { target, value } -> exprIsPy36 target || exprIsPy36 value
  SReturn me -> maybeExprPy36 me
  SYield me -> maybeExprPy36 me
  SYieldFrom e -> exprIsPy36 e
  SRaise m1 m2 -> maybeExprPy36 m1 || maybeExprPy36 m2
  SAssert e m -> exprIsPy36 e || maybeExprPy36 m
  SPass -> false
  SBreak -> false
  SContinue -> false
  SDel es -> anyExprPy36 es 0 (Array.length es)
  SGlobal _ -> false
  SNonlocal _ -> false
  SImport _ -> false
  SFromImport _ -> false
  SFuncDef f ->
    anyDecPy36 f.decorators 0 (Array.length f.decorators)
      || anyParamPy36 f.params 0 (Array.length f.params)
      || maybeExprPy36 f.returnAnn
      || anyStmtPy36 f.body 0 (Array.length f.body)
  SClassDef c ->
    anyDecPy36 c.decorators 0 (Array.length c.decorators)
      || anyArgPy36 c.bases 0 (Array.length c.bases)
      || anyStmtPy36 c.body 0 (Array.length c.body)
  SIf r ->
    exprIsPy36 r.test
      || anyStmtPy36 r.body 0 (Array.length r.body)
      || anyElifPy36 r.elifs 0 (Array.length r.elifs)
      || maybeStmtsPy36 r.elseBody
  SFor r ->
    exprIsPy36 r.target || exprIsPy36 r.iter || anyStmtPy36 r.body 0 (Array.length r.body) || maybeStmtsPy36 r.elseBody
  SWhile r ->
    exprIsPy36 r.test || anyStmtPy36 r.body 0 (Array.length r.body) || maybeStmtsPy36 r.elseBody
  SWith r ->
    anyWithPy36 r.items 0 (Array.length r.items) || anyStmtPy36 r.body 0 (Array.length r.body)
  STry r ->
    anyStmtPy36 r.body 0 (Array.length r.body)
      || anyHandlerPy36 r.handlers 0 (Array.length r.handlers)
      || maybeStmtsPy36 r.elseBody
      || maybeStmtsPy36 r.finallyBody

maybeExprPy36 :: Maybe Expr -> Boolean
maybeExprPy36 = case _ of
  Nothing -> false
  Just e -> exprIsPy36 e

maybeStmtsPy36 :: Maybe (Array StmtItem) -> Boolean
maybeStmtsPy36 = case _ of
  Nothing -> false
  Just ss -> anyStmtPy36 ss 0 (Array.length ss)

anyDecPy36 :: Array Decorator -> Int -> Int -> Boolean
anyDecPy36 ds i n
  | i >= n = false
  | otherwise = if exprIsPy36 (unsafePartial (Array.unsafeIndex ds i)).expr then true else anyDecPy36 ds (i + 1) n

anyParamPy36 :: Array ParamItem -> Int -> Int -> Boolean
anyParamPy36 ps i n
  | i >= n = false
  | otherwise =
      case (unsafePartial (Array.unsafeIndex ps i)).param of
        ParamPosOnly -> true
        ParamRegular r -> if maybeExprPy36 r.ann || maybeExprPy36 r.defaultVal then true else anyParamPy36 ps (i + 1) n
        ParamStarArg r -> if maybeExprPy36 r.ann then true else anyParamPy36 ps (i + 1) n
        ParamKwArg r -> if maybeExprPy36 r.ann then true else anyParamPy36 ps (i + 1) n
        ParamStarOnly -> anyParamPy36 ps (i + 1) n

anyArgPy36 :: Array ArgItem -> Int -> Int -> Boolean
anyArgPy36 as i n
  | i >= n = false
  | otherwise =
      let
        hit = case (unsafePartial (Array.unsafeIndex as i)).arg of
          ArgPos e -> exprIsPy36 e
          ArgKw r -> exprIsPy36 r.value
          ArgStar e -> exprIsPy36 e
          ArgKwStar e -> exprIsPy36 e
      in if hit then true else anyArgPy36 as (i + 1) n

anyElifPy36 :: Array ElifBranch -> Int -> Int -> Boolean
anyElifPy36 es i n
  | i >= n = false
  | otherwise =
      let b = unsafePartial (Array.unsafeIndex es i)
      in if exprIsPy36 b.test || anyStmtPy36 b.body 0 (Array.length b.body) then true else anyElifPy36 es (i + 1) n

anyWithPy36 :: Array WithItemWrap -> Int -> Int -> Boolean
anyWithPy36 ws i n
  | i >= n = false
  | otherwise =
      let w = (unsafePartial (Array.unsafeIndex ws i)).item
      in if exprIsPy36 w.ctxExpr || maybeExprPy36 w.optionalVar then true else anyWithPy36 ws (i + 1) n

anyHandlerPy36 :: Array ExceptHandler -> Int -> Int -> Boolean
anyHandlerPy36 hs i n
  | i >= n = false
  | otherwise =
      let h = unsafePartial (Array.unsafeIndex hs i)
      in if h.isStar || maybeExprPy36 h.typ || anyStmtPy36 h.body 0 (Array.length h.body) then true else anyHandlerPy36 hs (i + 1) n

anyExprPy36 :: Array Expr -> Int -> Int -> Boolean
anyExprPy36 es i n
  | i >= n = false
  | otherwise = if exprIsPy36 (unsafePartial (Array.unsafeIndex es i)) then true else anyExprPy36 es (i + 1) n

anyExprItemPy36 :: Array ExprItem -> Int -> Int -> Boolean
anyExprItemPy36 es i n
  | i >= n = false
  | otherwise = if exprIsPy36 (unsafePartial (Array.unsafeIndex es i)).expr then true else anyExprItemPy36 es (i + 1) n

exprIsPy36 :: Expr -> Boolean
exprIsPy36 = case _ of
  EName _ -> false
  ENumber s -> hasUnderscoreInNumber s
  EStrings ss -> anyFStr ss 0 (Array.length ss)
  EBool _ -> false
  ENone -> false
  EEllipsis -> false
  EUnary _ e -> exprIsPy36 e
  EBinOp _ l r -> exprIsPy36 l || exprIsPy36 r
  EBoolOp _ es -> anyExprPy36 es 0 (Array.length es)
  ECompare l ps -> exprIsPy36 l || anyCmpPy36 ps 0 (Array.length ps)
  ETernary r -> exprIsPy36 r.body || exprIsPy36 r.test || exprIsPy36 r.orelse
  ELambda r -> exprIsPy36 r.body
  ENamedExpr _ -> true
  EAwait e -> exprIsPy36 e
  EYield m -> maybeExprPy36 m
  EYieldFrom e -> exprIsPy36 e
  EStarred e -> exprIsPy36 e
  EAttr e _ -> exprIsPy36 e
  ESubscript r -> exprIsPy36 r.value || anySlicePy36 r.slices 0 (Array.length r.slices)
  ECall r -> exprIsPy36 r.func || anyArgPy36 r.args 0 (Array.length r.args)
  EList r -> anyExprItemPy36 r.items 0 (Array.length r.items)
  ESet r -> anyExprItemPy36 r.items 0 (Array.length r.items)
  ETuple r -> anyExprItemPy36 r.items 0 (Array.length r.items)
  EDict r -> anyDictPy36 r.items 0 (Array.length r.items)
  EListComp r -> exprIsPy36 r.elt || anyClausePy36 r.clauses 0 (Array.length r.clauses)
  ESetComp r -> exprIsPy36 r.elt || anyClausePy36 r.clauses 0 (Array.length r.clauses)
  EGenExp r -> exprIsPy36 r.elt || anyClausePy36 r.clauses 0 (Array.length r.clauses)
  EDictComp r -> exprIsPy36 r.key || exprIsPy36 r.val || anyClausePy36 r.clauses 0 (Array.length r.clauses)
  EParen r -> exprIsPy36 r.expr

anyFStr :: Array String -> Int -> Int -> Boolean
anyFStr ss i n
  | i >= n = false
  | otherwise = if isFStringLiteral (unsafePartial (Array.unsafeIndex ss i)) then true else anyFStr ss (i + 1) n

anyCmpPy36 :: Array (Tuple CmpOp Expr) -> Int -> Int -> Boolean
anyCmpPy36 ps i n
  | i >= n = false
  | otherwise =
      let Tuple _ e = unsafePartial (Array.unsafeIndex ps i)
      in if exprIsPy36 e then true else anyCmpPy36 ps (i + 1) n

anySlicePy36 :: Array SlicePart -> Int -> Int -> Boolean
anySlicePy36 ss i n
  | i >= n = false
  | otherwise =
      let
        hit = case unsafePartial (Array.unsafeIndex ss i) of
          SliceIndex e -> exprIsPy36 e
          SliceRange a b c -> maybeExprPy36 a || maybeExprPy36 b || maybeExprPy36 c
      in if hit then true else anySlicePy36 ss (i + 1) n

anyDictPy36 :: Array DictItem -> Int -> Int -> Boolean
anyDictPy36 ds i n
  | i >= n = false
  | otherwise =
      let
        hit = case (unsafePartial (Array.unsafeIndex ds i)).entry of
          DictKV k v -> exprIsPy36 k || exprIsPy36 v
          DictUnpack e -> exprIsPy36 e
      in if hit then true else anyDictPy36 ds (i + 1) n

anyClausePy36 :: Array CompClause -> Int -> Int -> Boolean
anyClausePy36 cs i n
  | i >= n = false
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex cs i)
      in if c.isAsync || exprIsPy36 c.target || exprIsPy36 c.iter || anyExprPy36 c.ifs 0 (Array.length c.ifs) then true else anyClausePy36 cs (i + 1) n

detectPy310Module :: Module -> Boolean
detectPy310Module (Module { stmts }) = anyStmtPy310 stmts 0 (Array.length stmts)

anyStmtPy310 :: Array StmtItem -> Int -> Int -> Boolean
anyStmtPy310 stmts i n
  | i >= n = false
  | otherwise =
      if stmtIsPy310 (unsafePartial (Array.unsafeIndex stmts i)).stmt then true
      else anyStmtPy310 stmts (i + 1) n

stmtIsPy310 :: Stmt -> Boolean
stmtIsPy310 = case _ of
  SWith r -> r.hasParens || anyStmtPy310 r.body 0 (Array.length r.body)
  SFuncDef f -> anyStmtPy310 f.body 0 (Array.length f.body)
  SClassDef c -> anyStmtPy310 c.body 0 (Array.length c.body)
  SIf r ->
    anyStmtPy310 r.body 0 (Array.length r.body)
      || anyElifPy310 r.elifs 0 (Array.length r.elifs)
      || maybeStmtsPy310 r.elseBody
  SFor r ->
    anyStmtPy310 r.body 0 (Array.length r.body) || maybeStmtsPy310 r.elseBody
  SWhile r ->
    anyStmtPy310 r.body 0 (Array.length r.body) || maybeStmtsPy310 r.elseBody
  STry r ->
    anyStmtPy310 r.body 0 (Array.length r.body)
      || anyHandlerPy310 r.handlers 0 (Array.length r.handlers)
      || maybeStmtsPy310 r.elseBody
      || maybeStmtsPy310 r.finallyBody
  _ -> false

maybeStmtsPy310 :: Maybe (Array StmtItem) -> Boolean
maybeStmtsPy310 = case _ of
  Nothing -> false
  Just ss -> anyStmtPy310 ss 0 (Array.length ss)

anyElifPy310 :: Array ElifBranch -> Int -> Int -> Boolean
anyElifPy310 es i n
  | i >= n = false
  | otherwise =
      let b = unsafePartial (Array.unsafeIndex es i)
      in if anyStmtPy310 b.body 0 (Array.length b.body) then true else anyElifPy310 es (i + 1) n

anyHandlerPy310 :: Array ExceptHandler -> Int -> Int -> Boolean
anyHandlerPy310 hs i n
  | i >= n = false
  | otherwise =
      let h = unsafePartial (Array.unsafeIndex hs i)
      in if h.isStar || anyStmtPy310 h.body 0 (Array.length h.body) then true else anyHandlerPy310 hs (i + 1) n

-- ============================================================================
-- EmptyLineTracker & Block Formatting
-- ============================================================================

isStubBody :: Array StmtItem -> Boolean
isStubBody body =
  Array.length body == 1
    && case (unsafePartial (Array.unsafeIndex body 0)).stmt of
      SExpr EEllipsis -> (unsafePartial (Array.unsafeIndex body 0)).inlineComment == Nothing
      _ -> false

isDocstringStmt :: Stmt -> Boolean
isDocstringStmt = case _ of
  SExpr (EStrings ss) -> Array.length ss == 1
  _ -> false

isImportStmt :: Stmt -> Boolean
isImportStmt = case _ of
  SImport _ -> true
  SFromImport _ -> true
  _ -> false

isDefOrClassStmt :: Stmt -> Boolean
isDefOrClassStmt = case _ of
  SFuncDef _ -> true
  SClassDef _ -> true
  _ -> false

isStubDefOrClass :: Stmt -> Boolean
isStubDefOrClass = case _ of
  SFuncDef f -> Array.length f.decorators == 0 && isStubBody f.body
  SClassDef c -> Array.length c.decorators == 0 && (isStubBody c.body || allStmtsAreStubs c.body 0 (Array.length c.body))
  _ -> false

allStmtsAreStubs :: Array StmtItem -> Int -> Int -> Boolean
allStmtsAreStubs body i n
  | n == 0 = false
  | i >= n = true
  | otherwise =
      if isStubDefOrClass (unsafePartial (Array.unsafeIndex body i)).stmt then allStmtsAreStubs body (i + 1) n
      else false

commentAttachedToDefOrClass :: Array StmtItem -> Int -> Int -> Boolean
commentAttachedToDefOrClass stmts i n
  | i >= n = false
  | otherwise =
      let it = unsafePartial (Array.unsafeIndex stmts i)
      in
        if it.blanks > 0 then false
        else case it.stmt of
          SComment _ -> commentAttachedToDefOrClass stmts (i + 1) n
          s -> isDefOrClassStmt s && not (isStubDefOrClass s)

emitBlankLines :: forall r. STArray r String -> Int -> ST r Unit
emitBlankLines out n
  | n <= 0 = pure unit
  | n == 1 = void (STArray.push "\n" out)
  | n == 2 = void (STArray.push "\n\n" out)
  | otherwise = ST.for 0 n \_ -> void (STArray.push "\n" out)

formatBlock :: forall r. FmtEnv r -> Int -> Int -> Array StmtItem -> ST r Unit
formatBlock env@(FmtEnv _ _ _ out) blkKind depth stmts = do
  let n = Array.length stmts
  let maxUserBlanks = if blkKind == blkModule then 2 else 1
  let defBlanks = if blkKind == blkModule then 2 else 1
  prevRef <- STRef.new prevNone
  attachedRef <- STRef.new false
  ST.for 0 n \i -> do
    let item = unsafePartial (Array.unsafeIndex stmts i)
    prev <- STRef.read prevRef
    wasAttached <- STRef.read attachedRef
    let isFirstDoc = prev == prevNone && isDocstringStmt item.stmt
    let curIsDef = isDefOrClassStmt item.stmt
    let curIsStub = isStubDefOrClass item.stmt
    let curIsImport = isImportStmt item.stmt
    let curIsComment = case item.stmt of
          SComment _ -> true
          _ -> false
    let curAttached = curIsComment && commentAttachedToDefOrClass stmts (i + 1) n
    let
      blanksBefore =
        if prev == prevNone then 0
        else if prev == prevComment && wasAttached then 0
        else if curIsComment then
          if curAttached then
            if prev == prevComment && item.blanks == 0 then 0 else defBlanks
          else if prev == prevDefOrClass then defBlanks
          else if prev == prevDocstring then
            if blkKind == blkFunc then min 1 item.blanks else 1
          else if prev == prevImport then
            max 1 (min maxUserBlanks item.blanks)
          else
            min maxUserBlanks item.blanks
        else if curIsDef then
          if curIsStub then
            if prev == prevStub then min maxUserBlanks item.blanks
            else if prev == prevDocstring then 1
            else if prev == prevDefOrClass then defBlanks
            else if prev == prevImport then max 1 (min maxUserBlanks item.blanks)
            else min maxUserBlanks item.blanks
          else
            defBlanks
        else if prev == prevDefOrClass then
          defBlanks
        else if prev == prevStub then
          if curIsImport then max 1 (min maxUserBlanks item.blanks)
          else max defBlanks (min maxUserBlanks item.blanks)
        else if prev == prevDocstring then
          if blkKind == blkModule || blkKind == blkClass then 1
          else min 1 item.blanks
        else if prev == prevImport && not curIsImport then
          max 1 (min maxUserBlanks item.blanks)
        else
          min maxUserBlanks item.blanks

    emitBlankLines out blanksBefore

    if isFirstDoc then do
      case item.stmt of
        SExpr (EStrings ss) -> do
          let rawDoc = unsafePartial (Array.unsafeIndex ss 0)
          let doc = normalizeDocstring depth rawDoc
          _ <- STArray.push (spacesOf depth) out
          _ <- STArray.push doc out
          case item.inlineComment of
            Nothing -> pure unit
            Just ic -> do
              _ <- STArray.push "  " out
              _ <- STArray.push (normalizeComment ic) out
              pure unit
          _ <- STArray.push "\n" out
          _ <- STRef.write prevDocstring prevRef
          _ <- STRef.write false attachedRef
          pure unit
        _ -> pure unit
    else do
      formatStmt env depth item
      let
        nextPrev =
          if curIsComment then prevComment
          else if curIsStub then prevStub
          else if curIsDef then prevDefOrClass
          else if curIsImport then prevImport
          else prevSimple
      _ <- STRef.write nextPrev prevRef
      _ <- STRef.write curAttached attachedRef
      pure unit

-- ============================================================================
-- Statement Formatting
-- ============================================================================

emitStandaloneComment :: forall r. STArray r String -> Int -> String -> ST r Unit
emitStandaloneComment out depth raw = do
  _ <- STArray.push (spacesOf depth) out
  _ <- STArray.push (normalizeComment raw) out
  void (STArray.push "\n" out)

emitLeadingComments :: forall r. STArray r String -> Int -> Array CommentLine -> ST r Unit
emitLeadingComments out depth cs = do
  let n = Array.length cs
  ST.for 0 n \i -> do
    let c = unsafePartial (Array.unsafeIndex cs i)
    when (i > 0 && c.blanks > 0) (emitBlankLines out (min 1 c.blanks))
    emitStandaloneComment out depth c.text

emitKeywordLine :: forall r. STArray r String -> Int -> String -> Maybe String -> ST r Unit
emitKeywordLine out depth text mComment = do
  _ <- STArray.push (spacesOf depth) out
  _ <- STArray.push text out
  case mComment of
    Nothing -> pure unit
    Just ic -> do
      _ <- STArray.push "  " out
      _ <- STArray.push (normalizeComment ic) out
      pure unit
  void (STArray.push "\n" out)

formatStmt :: forall r. FmtEnv r -> Int -> StmtItem -> ST r Unit
formatStmt env@(FmtEnv _ _ py310 out) depth item = case item.stmt of
  SComment raw ->
    emitStandaloneComment out depth raw

  SPass ->
    emitKeywordLine out depth "pass" item.inlineComment

  SBreak ->
    emitKeywordLine out depth "break" item.inlineComment

  SContinue ->
    emitKeywordLine out depth "continue" item.inlineComment

  SGlobal names -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "global")
      pushIdentCSV arr names
    emitFormattedLine env depth ls false item.inlineComment

  SNonlocal names -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "nonlocal")
      pushIdentCSV arr names
    emitFormattedLine env depth ls false item.inlineComment

  SDel targets -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "del")
      let n = Array.length targets
      ST.for 0 n \i -> do
        when (i > 0) (pushComma arr)
        lowerExpr arr true (unsafePartial (Array.unsafeIndex targets i))
    emitFormattedLine env depth ls false item.inlineComment

  SExpr expr -> do
    ls <- buildLeaves \arr ->
      lowerExpr arr false expr
    emitFormattedLine env depth ls false item.inlineComment

  SAssign { targets, value } -> do
    ls <- buildLeaves \arr -> do
      let n = Array.length targets
      ST.for 0 n \i -> do
        lowerExpr arr (i > 0) (unsafePartial (Array.unsafeIndex targets i))
        pushLeaf arr (mkLeaf true "=")
      lowerRhsWithInvParens arr true value
    emitFormattedLine env depth ls false item.inlineComment

  SAnnAssign { target, ann, value } -> do
    ls <- buildLeaves \arr -> do
      lowerExpr arr false target
      pushLeaf arr (mkLeaf false ":")
      lowerExpr arr true ann
      case value of
        Nothing -> pure unit
        Just v -> do
          pushLeaf arr (mkLeaf true "=")
          lowerRhsWithInvParens arr true v
    emitFormattedLine env depth ls false item.inlineComment

  SAugAssign { target, op, value } -> do
    ls <- buildLeaves \arr -> do
      lowerExpr arr false target
      pushLeaf arr (mkLeaf true op)
      lowerRhsWithInvParens arr true value
    emitFormattedLine env depth ls false item.inlineComment

  SReturn mExpr -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "return")
      case mExpr of
        Nothing -> pure unit
        Just e -> lowerRhsWithInvParens arr true e
    emitFormattedLine env depth ls false item.inlineComment

  SYield mExpr -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "yield")
      case mExpr of
        Nothing -> pure unit
        Just e -> lowerRhsWithInvParens arr true e
    emitFormattedLine env depth ls false item.inlineComment

  SYieldFrom expr -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "yield")
      pushLeaf arr (mkLeaf true "from")
      lowerRhsWithInvParens arr true expr
    emitFormattedLine env depth ls false item.inlineComment

  SRaise mExc mCause -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "raise")
      case mExc of
        Nothing -> pure unit
        Just e -> do
          lowerExpr arr true e
          case mCause of
            Nothing -> pure unit
            Just c -> do
              pushLeaf arr (mkLeaf true "from")
              lowerExpr arr true c
    emitFormattedLine env depth ls false item.inlineComment

  SAssert test mMsg -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "assert")
      lowerRhsWithInvParens arr true test
      case mMsg of
        Nothing -> pure unit
        Just msg -> do
          pushComma arr
          lowerExpr arr true msg
    emitFormattedLine env depth ls false item.inlineComment

  SImport aliases -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "import")
      let n = Array.length aliases
      ST.for 0 n \i -> do
        when (i > 0) (pushComma arr)
        let a = unsafePartial (Array.unsafeIndex aliases i)
        pushLeaf arr (mkLeaf true a.name)
        case a.asName of
          Nothing -> pure unit
          Just an -> do
            pushLeaf arr (mkLeaf true "as")
            pushLeaf arr (mkLeaf true an)
    emitFormattedLine env depth ls false item.inlineComment

  SFromImport imp -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "from")
      let dots = repeatDots imp.level
      let modStr = case imp.moduleName of
            Nothing -> dots
            Just mn -> dots <> mn
      pushLeaf arr (mkLeaf true modStr)
      pushLeaf arr (mkLeaf true "import")
      if imp.isStar then
        pushLeaf arr (mkLeaf true "*")
      else do
        let openFlags = flIsImportParens .|. (if imp.hasTrailingComma then flMagicComma else 0)
        pushLeaf arr (mkLeafEx true "(" lkInvOpen prioNone openFlags Nothing)
        let n = Array.length imp.names
        ST.for 0 n \i -> do
          let ni = unsafePartial (Array.unsafeIndex imp.names i)
          let isLast = i == n - 1
          let hasSp = i > 0
          case ni.alias.asName of
            Nothing ->
              if isLast then
                pushLeaf arr (mkLeafEx hasSp ni.alias.name lkNormal prioNone 0 (mkComments ni.leadingComments ni.inlineComment))
              else do
                pushLeaf arr (mkLeafEx hasSp ni.alias.name lkNormal prioNone 0 (mkComments ni.leadingComments Nothing))
                pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] ni.inlineComment))
            Just an -> do
              pushLeaf arr (mkLeafEx hasSp ni.alias.name lkNormal prioNone 0 (mkComments ni.leadingComments Nothing))
              pushLeaf arr (mkLeaf true "as")
              if isLast then
                pushLeaf arr (mkLeafEx true an lkNormal prioNone 0 (mkComments [] ni.inlineComment))
              else do
                pushLeaf arr (mkLeaf true an)
                pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] ni.inlineComment))
        pushLeaf arr (mkLeafEx false ")" lkInvClose prioNone 0 (mkComments imp.trailingComments Nothing))
    emitFormattedLine env depth ls false item.inlineComment

  SFuncDef f -> do
    emitDecorators env depth f.decorators
    let isStub = isStubBody f.body && item.inlineComment == Nothing
    let hasStar = paramsHasStar f.params 0 (Array.length f.params)
    ls <- buildLeaves \arr -> do
      if f.isAsync then do
        pushLeaf arr (mkLeaf false "async")
        pushLeaf arr (mkLeaf true "def")
      else
        pushLeaf arr (mkLeaf false "def")
      pushLeaf arr (mkLeaf true f.name)
      let
        openFlags =
          flIsDefParens
            .|. (if f.hasTrailingComma then flMagicComma else 0)
            .|. (if hasStar then flDefHasStar else 0)
      pushLeaf arr (mkLeafEx false "(" lkOpen prioNone openFlags Nothing)
      let n = Array.length f.params
      ST.for 0 n \i -> do
        let pi = unsafePartial (Array.unsafeIndex f.params i)
        let isLast = i == n - 1
        lowerParam arr (i > 0) pi.leadingComments pi.param (if isLast then pi.inlineComment else Nothing)
        when (not isLast) do
          pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] pi.inlineComment))
      pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 (mkComments f.trailingComments Nothing))
      case f.returnAnn of
        Nothing -> pure unit
        Just ra -> do
          pushLeaf arr (mkLeaf true "->")
          lowerExpr arr true ra
      pushLeaf arr (mkLeaf false ":")
      when isStub (pushLeaf arr (mkLeaf true "..."))
    emitFormattedLine env depth ls true item.inlineComment
    when (not isStub) (formatBlock env blkFunc (depth + 1) f.body)

  SClassDef c -> do
    emitDecorators env depth c.decorators
    let isStub = isStubBody c.body && item.inlineComment == Nothing
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "class")
      pushLeaf arr (mkLeaf true c.name)
      when (Array.length c.bases > 0 || Array.length c.trailingComments > 0) do
        let openFlags = if c.hasTrailingComma then flMagicComma else 0
        pushLeaf arr (mkLeafEx false "(" lkOpen prioNone openFlags Nothing)
        lowerArgItems arr c.bases
        pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 (mkComments c.trailingComments Nothing))
      pushLeaf arr (mkLeaf false ":")
      when isStub (pushLeaf arr (mkLeaf true "..."))
    emitFormattedLine env depth ls false item.inlineComment
    when (not isStub) (formatBlock env blkClass (depth + 1) c.body)

  SIf r -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "if")
      lowerCondWithInvParens arr true r.test
      pushLeaf arr (mkLeaf false ":")
    emitFormattedLine env depth ls false item.inlineComment
    formatBlock env blkFunc (depth + 1) r.body
    let nElifs = Array.length r.elifs
    ST.for 0 nElifs \i -> do
      let eb = unsafePartial (Array.unsafeIndex r.elifs i)
      emitLeadingComments out depth eb.leadingComments
      els <- buildLeaves \arr -> do
        pushLeaf arr (mkLeaf false "elif")
        lowerCondWithInvParens arr true eb.test
        pushLeaf arr (mkLeaf false ":")
      emitFormattedLine env depth els false eb.inlineComment
      formatBlock env blkFunc (depth + 1) eb.body
    case r.elseBody of
      Nothing -> pure unit
      Just eb -> do
        emitLeadingComments out depth r.elseLeadingComments
        emitKeywordLine out depth "else:" r.elseInlineComment
        formatBlock env blkFunc (depth + 1) eb

  SFor r -> do
    ls <- buildLeaves \arr -> do
      if r.isAsync then do
        pushLeaf arr (mkLeaf false "async")
        pushLeaf arr (mkLeaf true "for")
      else
        pushLeaf arr (mkLeaf false "for")
      lowerForTarget arr true r.target
      pushLeaf arr (mkLeaf true "in")
      case r.target of
        ETuple { hasParens: false } -> lowerExpr arr true r.iter
        _ -> lowerRhsWithInvParens arr true r.iter
      pushLeaf arr (mkLeaf false ":")
    emitFormattedLine env depth ls false item.inlineComment
    formatBlock env blkFunc (depth + 1) r.body
    case r.elseBody of
      Nothing -> pure unit
      Just eb -> do
        emitLeadingComments out depth r.elseLeadingComments
        emitKeywordLine out depth "else:" r.elseInlineComment
        formatBlock env blkFunc (depth + 1) eb

  SWhile r -> do
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "while")
      lowerCondWithInvParens arr true r.test
      pushLeaf arr (mkLeaf false ":")
    emitFormattedLine env depth ls false item.inlineComment
    formatBlock env blkFunc (depth + 1) r.body
    case r.elseBody of
      Nothing -> pure unit
      Just eb -> do
        emitLeadingComments out depth r.elseLeadingComments
        emitKeywordLine out depth "else:" r.elseInlineComment
        formatBlock env blkFunc (depth + 1) eb

  SWith r -> do
    ls <- buildLeaves \arr -> do
      if r.isAsync then do
        pushLeaf arr (mkLeaf false "async")
        pushLeaf arr (mkLeaf true "with")
      else
        pushLeaf arr (mkLeaf false "with")
      let useVisibleParens = r.hasParens && (r.hasTrailingComma || Array.length r.trailingComments > 0 || withItemsHaveComments r.items 0 (Array.length r.items))
      let useInvParens = not useVisibleParens && py310 && Array.length r.items > 1
      when useVisibleParens do
        pushLeaf arr (mkLeafEx true "(" lkOpen prioNone (if r.hasTrailingComma then flMagicComma else 0) Nothing)
      when useInvParens do
        pushLeaf arr (mkLeafEx true "(" lkInvOpen prioNone 0 Nothing)
      let n = Array.length r.items
      ST.for 0 n \i -> do
        let wi = unsafePartial (Array.unsafeIndex r.items i)
        let isLast = i == n - 1
        let hasSp = if i == 0 then not (useVisibleParens || useInvParens) else true
        lowerWithItem arr hasSp wi.leadingComments wi.item (if isLast then wi.inlineComment else Nothing)
        when (not isLast) do
          pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] wi.inlineComment))
      when useVisibleParens do
        pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 (mkComments r.trailingComments Nothing))
      when useInvParens do
        pushLeaf arr (mkLeafEx false ")" lkInvClose prioNone 0 Nothing)
      pushLeaf arr (mkLeaf false ":")
    emitFormattedLine env depth ls false item.inlineComment
    formatBlock env blkFunc (depth + 1) r.body

  STry r -> do
    emitKeywordLine out depth "try:" item.inlineComment
    formatBlock env blkFunc (depth + 1) r.body
    let nH = Array.length r.handlers
    ST.for 0 nH \i -> do
      let h = unsafePartial (Array.unsafeIndex r.handlers i)
      emitLeadingComments out depth h.leadingComments
      hls <- buildLeaves \arr -> do
        pushLeaf arr (mkLeaf false "except")
        when h.isStar (pushLeaf arr (mkLeaf false "*"))
        case h.typ of
          Nothing -> pure unit
          Just ty -> do
            lowerExpr arr true ty
            case h.name of
              Nothing -> pure unit
              Just nm -> do
                pushLeaf arr (mkLeaf true "as")
                pushLeaf arr (mkLeaf true nm)
        pushLeaf arr (mkLeaf false ":")
      emitFormattedLine env depth hls false h.inlineComment
      formatBlock env blkFunc (depth + 1) h.body
    case r.elseBody of
      Nothing -> pure unit
      Just eb -> do
        emitLeadingComments out depth r.elseLeadingComments
        emitKeywordLine out depth "else:" r.elseInlineComment
        formatBlock env blkFunc (depth + 1) eb
    case r.finallyBody of
      Nothing -> pure unit
      Just fb -> do
        emitLeadingComments out depth r.finallyLeadingComments
        emitKeywordLine out depth "finally:" r.finallyInlineComment
        formatBlock env blkFunc (depth + 1) fb

emitDecorators :: forall r. FmtEnv r -> Int -> Array Decorator -> ST r Unit
emitDecorators env@(FmtEnv _ _ _ out) depth decs = do
  let n = Array.length decs
  ST.for 0 n \i -> do
    let d = unsafePartial (Array.unsafeIndex decs i)
    emitLeadingComments out depth d.leadingComments
    ls <- buildLeaves \arr -> do
      pushLeaf arr (mkLeaf false "@")
      lowerExpr arr false d.expr
    emitFormattedLine env depth ls false d.inlineComment

paramsHasStar :: Array ParamItem -> Int -> Int -> Boolean
paramsHasStar ps i n
  | i >= n = false
  | otherwise =
      case (unsafePartial (Array.unsafeIndex ps i)).param of
        ParamStarOnly -> true
        ParamStarArg _ -> true
        ParamKwArg _ -> true
        _ -> paramsHasStar ps (i + 1) n

withItemsHaveComments :: Array WithItemWrap -> Int -> Int -> Boolean
withItemsHaveComments ws i n
  | i >= n = false
  | otherwise =
      let w = unsafePartial (Array.unsafeIndex ws i)
      in if Array.length w.leadingComments > 0 || isJust w.inlineComment then true else withItemsHaveComments ws (i + 1) n

repeatDots :: Int -> String
repeatDots n
  | n <= 0 = ""
  | n == 1 = "."
  | n == 2 = ".."
  | n == 3 = "..."
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push "." arr)
        ps <- STArray.unsafeFreeze arr
        pure (String.joinWith "" ps)

-- ============================================================================
-- Expression & Parameter Lowering to Compact Leaves
-- ============================================================================

buildLeaves :: forall r. (STArray r Leaf -> ST r Unit) -> ST r (Array Leaf)
buildLeaves fn = do
  arr <- STArray.new
  fn arr
  STArray.unsafeFreeze arr

pushLeaf :: forall r. STArray r Leaf -> Leaf -> ST r Unit
pushLeaf arr l = void (STArray.push l arr)

commaLeaf :: Leaf
commaLeaf = Leaf "," 1 lkComma prioComma 0 Nothing

pushComma :: forall r. STArray r Leaf -> ST r Unit
pushComma arr = pushLeaf arr commaLeaf

pushIdentCSV :: forall r. STArray r Leaf -> Array String -> ST r Unit
pushIdentCSV arr names = do
  let n = Array.length names
  ST.for 0 n \i -> do
    when (i > 0) (pushComma arr)
    pushLeaf arr (mkLeaf true (unsafePartial (Array.unsafeIndex names i)))

stripRedundantParens :: Expr -> Expr
stripRedundantParens = case _ of
  EParen r
    | Array.length r.leadingComments == 0
    , Array.length r.trailingComments == 0
    , r.inlineComment == Nothing
    , canStripInner r.expr -> stripRedundantParens r.expr
  e -> e

canStripInner :: Expr -> Boolean
canStripInner = case _ of
  ENamedExpr _ -> false
  EYield _ -> false
  EYieldFrom _ -> false
  ETuple { hasParens: false } -> false
  EGenExp { hasParens: false } -> false
  _ -> true

lowerRhsWithInvParens :: forall r. STArray r Leaf -> Boolean -> Expr -> ST r Unit
lowerRhsWithInvParens arr hasSp rawExpr =
  let e = stripRedundantParens rawExpr
  in
    case e of
      ETuple { items, hasParens: false, hasTrailingComma } -> do
        let fl = flExplodeOnSplit .|. (if hasTrailingComma then flMagicComma else 0)
        pushLeaf arr (mkLeafEx hasSp "(" lkInvOpen prioNone fl Nothing)
        lowerExprItems arr items
        pushLeaf arr (mkLeafEx false ")" lkInvClose prioNone 0 Nothing)
      _ ->
        if isSelfBracketed e then
          lowerExpr arr hasSp e
        else do
          pushLeaf arr (mkLeafEx hasSp "(" lkInvOpen prioNone 0 Nothing)
          lowerExpr arr false e
          pushLeaf arr (mkLeafEx false ")" lkInvClose prioNone 0 Nothing)

lowerCondWithInvParens :: forall r. STArray r Leaf -> Boolean -> Expr -> ST r Unit
lowerCondWithInvParens arr hasSp rawExpr =
  let e = stripRedundantParens rawExpr
  in
    if isSelfBracketed e then
      lowerExpr arr hasSp e
    else do
      pushLeaf arr (mkLeafEx hasSp "(" lkInvOpen prioNone 0 Nothing)
      lowerExpr arr false e
      pushLeaf arr (mkLeafEx false ")" lkInvClose prioNone 0 Nothing)

lowerForTarget :: forall r. STArray r Leaf -> Boolean -> Expr -> ST r Unit
lowerForTarget arr hasSp = case _ of
  ETuple { items, hasParens: false, hasTrailingComma } -> do
    let fl = flExplodeOnSplit .|. (if hasTrailingComma then flMagicComma else 0)
    pushLeaf arr (mkLeafEx hasSp "(" lkInvOpen prioNone fl Nothing)
    lowerExprItems arr items
    pushLeaf arr (mkLeafEx false ")" lkInvClose prioNone 0 Nothing)
  e -> lowerExpr arr hasSp e

isSelfBracketed :: Expr -> Boolean
isSelfBracketed = case _ of
  EList _ -> true
  EDict _ -> true
  ESet _ -> true
  ETuple { hasParens: true } -> true
  EListComp _ -> true
  ESetComp _ -> true
  EDictComp _ -> true
  EGenExp { hasParens: true } -> true
  _ -> false

lowerParam :: forall r. STArray r Leaf -> Boolean -> Array CommentLine -> Param -> Maybe String -> ST r Unit
lowerParam arr hasSp lead p lastIc = case p of
  ParamPosOnly ->
    pushLeaf arr (mkLeafEx hasSp "/" lkNormal prioNone 0 (mkComments lead lastIc))
  ParamStarOnly ->
    pushLeaf arr (mkLeafEx hasSp "*" lkNormal prioNone 0 (mkComments lead lastIc))
  ParamStarArg { name, ann } -> do
    pushLeaf arr (mkLeafEx hasSp "*" lkNormal prioNone 0 (mkComments lead Nothing))
    case ann of
      Nothing -> pushLeaf arr (mkLeafEx false name lkNormal prioNone 0 (mkComments [] lastIc))
      Just a -> do
        pushLeaf arr (mkLeaf false name)
        pushLeaf arr (mkLeaf false ":")
        lowerExpr arr true a
        attachLastInline arr lastIc
  ParamKwArg { name, ann } -> do
    pushLeaf arr (mkLeafEx hasSp "**" lkNormal prioNone 0 (mkComments lead Nothing))
    case ann of
      Nothing -> pushLeaf arr (mkLeafEx false name lkNormal prioNone 0 (mkComments [] lastIc))
      Just a -> do
        pushLeaf arr (mkLeaf false name)
        pushLeaf arr (mkLeaf false ":")
        lowerExpr arr true a
        attachLastInline arr lastIc
  ParamRegular { name, ann, defaultVal } -> do
    pushLeaf arr (mkLeafEx hasSp name lkNormal prioNone 0 (mkComments lead Nothing))
    case ann of
      Nothing ->
        case defaultVal of
          Nothing -> attachLastInline arr lastIc
          Just dv -> do
            pushLeaf arr (mkLeaf false "=")
            lowerExpr arr false dv
            attachLastInline arr lastIc
      Just a -> do
        pushLeaf arr (mkLeaf false ":")
        lowerExpr arr true a
        case defaultVal of
          Nothing -> attachLastInline arr lastIc
          Just dv -> do
            pushLeaf arr (mkLeaf true "=")
            lowerExpr arr true dv
            attachLastInline arr lastIc

lowerWithItem :: forall r. STArray r Leaf -> Boolean -> Array CommentLine -> WithItem -> Maybe String -> ST r Unit
lowerWithItem arr hasSp lead wi lastIc = do
  startIdx <- STArray.length arr
  lowerExpr arr hasSp wi.ctxExpr
  attachLeadingAt arr startIdx lead
  case wi.optionalVar of
    Nothing -> pure unit
    Just v -> do
      pushLeaf arr (mkLeaf true "as")
      lowerExpr arr true v
  attachLastInline arr lastIc

attachLeadingAt :: forall r. STArray r Leaf -> Int -> Array CommentLine -> ST r Unit
attachLeadingAt arr idx lead =
  when (Array.length lead > 0) do
    mL <- STArray.peek idx arr
    case mL of
      Nothing -> pure unit
      Just (Leaf txt tlen kind prio fl mCom) ->
        let
          newCom = case mCom of
            Nothing -> Just (LeafComments lead Nothing)
            Just (LeafComments oldLead ic) -> Just (LeafComments (lead <> oldLead) ic)
        in void (STArray.poke idx (Leaf txt tlen kind prio fl newCom) arr)

attachLastInline :: forall r. STArray r Leaf -> Maybe String -> ST r Unit
attachLastInline arr mIc = case mIc of
  Nothing -> pure unit
  Just _ -> do
    n <- STArray.length arr
    when (n > 0) do
      mL <- STArray.peek (n - 1) arr
      case mL of
        Nothing -> pure unit
        Just (Leaf txt tlen kind prio fl mCom) ->
          let
            newCom = case mCom of
              Nothing -> Just (LeafComments [] mIc)
              Just (LeafComments lead _) -> Just (LeafComments lead mIc)
          in void (STArray.poke (n - 1) (Leaf txt tlen kind prio fl newCom) arr)

lowerArgItems :: forall r. STArray r Leaf -> Array ArgItem -> ST r Unit
lowerArgItems arr args = do
  let n = Array.length args
  ST.for 0 n \i -> do
    let ai = unsafePartial (Array.unsafeIndex args i)
    let isLast = i == n - 1
    let hasSp = i > 0
    startIdx <- STArray.length arr
    case ai.arg of
      ArgPos e -> lowerExpr arr hasSp e
      ArgKw { name, value } -> do
        pushLeaf arr (mkLeaf hasSp name)
        pushLeaf arr (mkLeaf false "=")
        lowerExpr arr false value
      ArgStar e -> do
        pushLeaf arr (mkLeaf hasSp "*")
        lowerExpr arr false e
      ArgKwStar e -> do
        pushLeaf arr (mkLeaf hasSp "**")
        lowerExpr arr false e
    attachLeadingAt arr startIdx ai.leadingComments
    if isLast then
      attachLastInline arr ai.inlineComment
    else
      pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] ai.inlineComment))

lowerExprItems :: forall r. STArray r Leaf -> Array ExprItem -> ST r Unit
lowerExprItems arr items = do
  let n = Array.length items
  ST.for 0 n \i -> do
    let ei = unsafePartial (Array.unsafeIndex items i)
    let isLast = i == n - 1
    startIdx <- STArray.length arr
    lowerExpr arr (i > 0) ei.expr
    attachLeadingAt arr startIdx ei.leadingComments
    if isLast then
      attachLastInline arr ei.inlineComment
    else
      pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] ei.inlineComment))

lowerDictItems :: forall r. STArray r Leaf -> Array DictItem -> ST r Unit
lowerDictItems arr items = do
  let n = Array.length items
  ST.for 0 n \i -> do
    let di = unsafePartial (Array.unsafeIndex items i)
    let isLast = i == n - 1
    let hasSp = i > 0
    startIdx <- STArray.length arr
    case di.entry of
      DictKV k v -> do
        lowerExpr arr hasSp k
        pushLeaf arr (mkLeaf false ":")
        lowerExpr arr true v
      DictUnpack e -> do
        pushLeaf arr (mkLeaf hasSp "**")
        lowerExpr arr false e
    attachLeadingAt arr startIdx di.leadingComments
    if isLast then
      attachLastInline arr di.inlineComment
    else
      pushLeaf arr (mkLeafEx false "," lkComma prioComma 0 (mkComments [] di.inlineComment))

lowerCompClauses :: forall r. STArray r Leaf -> Array CompClause -> ST r Unit
lowerCompClauses arr clauses = do
  let n = Array.length clauses
  ST.for 0 n \i -> do
    let c = unsafePartial (Array.unsafeIndex clauses i)
    if c.isAsync then do
      pushLeaf arr (mkLeafEx true "async" lkCompKw prioComp flSplitBefore Nothing)
      pushLeaf arr (mkLeaf true "for")
    else
      pushLeaf arr (mkLeafEx true "for" lkCompKw prioComp flSplitBefore Nothing)
    lowerCompTarget arr true c.target
    pushLeaf arr (mkLeaf true "in")
    lowerExpr arr true c.iter
    let nIf = Array.length c.ifs
    ST.for 0 nIf \j -> do
      pushLeaf arr (mkLeafEx true "if" lkCompKw prioComp flSplitBefore Nothing)
      lowerExpr arr true (unsafePartial (Array.unsafeIndex c.ifs j))

lowerCompTarget :: forall r. STArray r Leaf -> Boolean -> Expr -> ST r Unit
lowerCompTarget arr hasSp = case _ of
  ETuple { items, hasParens: false } -> do
    let n = Array.length items
    ST.for 0 n \i -> do
      let ei = unsafePartial (Array.unsafeIndex items i)
      lowerExpr arr (if i == 0 then hasSp else true) ei.expr
      when (i < n - 1) (pushLeaf arr (mkLeafEx false "," lkComma prioNone 0 Nothing))
  e -> lowerExpr arr hasSp e

lowerExpr :: forall r. STArray r Leaf -> Boolean -> Expr -> ST r Unit
lowerExpr arr hasSp expr = case expr of
  EName s -> pushLeaf arr (mkLeaf hasSp s)
  ENumber s -> pushLeaf arr (mkLeaf hasSp (normalizeNumericLiteral s))
  EStrings ss -> do
    let n = Array.length ss
    ST.for 0 n \i -> do
      let s = normalizeStringLiteral (unsafePartial (Array.unsafeIndex ss i))
      if i == 0 then
        pushLeaf arr (mkLeaf hasSp s)
      else
        pushLeaf arr (mkLeafEx true s lkStringPart prioString flSplitBefore Nothing)
  EBool b -> pushLeaf arr (mkLeaf hasSp (if b then "True" else "False"))
  ENone -> pushLeaf arr (mkLeaf hasSp "None")
  EEllipsis -> pushLeaf arr (mkLeaf hasSp "...")

  EUnary op e -> case op of
    UNot -> do
      pushLeaf arr (mkLeaf hasSp "not")
      lowerExpr arr true e
    _ -> do
      let sym = case op of
            UPos -> "+"
            UNeg -> "-"
            UInvert -> "~"
            UNot -> "not"
      pushLeaf arr (mkLeaf hasSp sym)
      case e of
        EBinOp OpPow _ _ -> do
          pushLeaf arr (mkLeafEx false "(" lkOpen prioNone 0 Nothing)
          lowerExpr arr false e
          pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 Nothing)
        _ -> lowerExpr arr false e

  EBinOp OpPow l r -> do
    lowerExpr arr hasSp l
    let tight = isSimpleAtomForPower l && isSimpleAtomForPower r
    let sp = not tight
    pushLeaf arr (mkLeafEx sp "**" lkOp prioPow flSplitBefore Nothing)
    lowerExpr arr sp r

  EBinOp op l r -> do
    lowerExpr arr hasSp l
    let
      Tuple sym prio = case op of
        OpAdd -> Tuple "+" prioAdd
        OpSub -> Tuple "-" prioAdd
        OpMul -> Tuple "*" prioMul
        OpMatMul -> Tuple "@" prioMul
        OpDiv -> Tuple "/" prioMul
        OpFloorDiv -> Tuple "//" prioMul
        OpMod -> Tuple "%" prioMul
        OpPow -> Tuple "**" prioPow
        OpLShift -> Tuple "<<" prioShift
        OpRShift -> Tuple ">>" prioShift
        OpBitOr -> Tuple "|" prioBitOr
        OpBitXor -> Tuple "^" prioBitXor
        OpBitAnd -> Tuple "&" prioBitAnd
    pushLeaf arr (mkLeafEx true sym lkOp prio flSplitBefore Nothing)
    lowerExpr arr true r

  EBoolOp op es -> do
    let Tuple sym prio = case op of
          OpOr -> Tuple "or" prioOr
          OpAnd -> Tuple "and" prioAnd
    let n = Array.length es
    ST.for 0 n \i -> do
      if i == 0 then
        lowerExpr arr hasSp (unsafePartial (Array.unsafeIndex es 0))
      else do
        pushLeaf arr (mkLeafEx true sym lkOp prio flSplitBefore Nothing)
        lowerExpr arr true (unsafePartial (Array.unsafeIndex es i))

  ECompare left pairs -> do
    lowerExpr arr hasSp left
    let n = Array.length pairs
    ST.for 0 n \i -> do
      let Tuple op r = unsafePartial (Array.unsafeIndex pairs i)
      let
        sym = case op of
          CmpEq -> "=="
          CmpNeq -> "!="
          CmpLt -> "<"
          CmpLe -> "<="
          CmpGt -> ">"
          CmpGe -> ">="
          CmpIs -> "is"
          CmpIsNot -> "is not"
          CmpIn -> "in"
          CmpNotIn -> "not in"
      pushLeaf arr (mkLeafEx true sym lkOp prioCmp flSplitBefore Nothing)
      lowerExpr arr true r

  ETernary r -> do
    lowerExpr arr hasSp r.body
    pushLeaf arr (mkLeafEx true "if" lkTernaryKw prioTernary flSplitBefore Nothing)
    lowerExpr arr true r.test
    pushLeaf arr (mkLeafEx true "else" lkTernaryKw prioTernary flSplitBefore Nothing)
    lowerExpr arr true r.orelse

  ELambda r -> do
    pushLeaf arr (mkLeaf hasSp "lambda")
    let n = Array.length r.params
    ST.for 0 n \i -> do
      when (i > 0) (pushComma arr)
      lowerParam arr true [] (unsafePartial (Array.unsafeIndex r.params i)) Nothing
    pushLeaf arr (mkLeaf false ":")
    lowerExpr arr true r.body

  ENamedExpr r -> do
    pushLeaf arr (mkLeaf hasSp r.target)
    pushLeaf arr (mkLeaf true ":=")
    lowerExpr arr true r.value

  EAwait e -> do
    pushLeaf arr (mkLeaf hasSp "await")
    lowerExpr arr true e

  EYield m -> do
    pushLeaf arr (mkLeaf hasSp "yield")
    case m of
      Nothing -> pure unit
      Just e -> lowerExpr arr true e

  EYieldFrom e -> do
    pushLeaf arr (mkLeaf hasSp "yield")
    pushLeaf arr (mkLeaf true "from")
    lowerExpr arr true e

  EStarred e -> do
    pushLeaf arr (mkLeaf hasSp "*")
    lowerExpr arr false e

  EAttr base attr -> do
    lowerExpr arr hasSp base
    let isChainDot = case base of
          ECall _ -> true
          ESubscript _ -> true
          _ -> false
    pushLeaf arr (mkLeafEx false "." lkDot (if isChainDot then prioDot else prioNone) flSplitBefore Nothing)
    pushLeaf arr (mkLeaf false attr)

  ESubscript r -> do
    lowerExpr arr hasSp r.value
    pushLeaf arr (mkLeafEx false "[" lkOpen prioNone (if r.hasTrailingComma then flMagicComma else 0) Nothing)
    let n = Array.length r.slices
    ST.for 0 n \i -> do
      when (i > 0) (pushComma arr)
      let spSp = i > 0
      case unsafePartial (Array.unsafeIndex r.slices i) of
        SliceIndex e -> lowerExpr arr spSp e
        SliceRange mStart mStop mStep -> do
          let simple = isSimpleSlicePart mStart && isSimpleSlicePart mStop && isSimpleSlicePart mStep
          let colonSp = not simple
          case mStart of
            Nothing -> pure unit
            Just s -> lowerExpr arr spSp s
          let c1Sp = if isJust mStart then colonSp else spSp
          pushLeaf arr (mkLeaf c1Sp ":")
          case mStop of
            Nothing -> pure unit
            Just st -> lowerExpr arr colonSp st
          case mStep of
            Nothing -> pure unit
            Just step -> do
              let c2Sp = if isJust mStop then colonSp else false
              pushLeaf arr (mkLeaf c2Sp ":")
              lowerExpr arr colonSp step
    pushLeaf arr (mkLeafEx false "]" lkClose prioNone 0 Nothing)

  ECall r -> do
    lowerExpr arr hasSp r.func
    pushLeaf arr (mkLeafEx false "(" lkOpen prioNone (if r.hasTrailingComma then flMagicComma else 0) Nothing)
    lowerArgItems arr r.args
    pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 (mkComments r.trailingComments Nothing))

  EList r -> do
    let fl = (if r.hasTrailingComma then flMagicComma else 0) .|. (if Array.length r.items > 1 then flExplodeOnSplit else 0)
    pushLeaf arr (mkLeafEx hasSp "[" lkOpen prioNone fl Nothing)
    lowerExprItems arr r.items
    pushLeaf arr (mkLeafEx false "]" lkClose prioNone 0 (mkComments r.trailingComments Nothing))

  ESet r -> do
    let fl = (if r.hasTrailingComma then flMagicComma else 0) .|. (if Array.length r.items > 1 then flExplodeOnSplit else 0)
    pushLeaf arr (mkLeafEx hasSp "{" lkOpen prioNone fl Nothing)
    lowerExprItems arr r.items
    pushLeaf arr (mkLeafEx false "}" lkClose prioNone 0 (mkComments r.trailingComments Nothing))

  ETuple r -> do
    let isSingle = Array.length r.items == 1
    if r.hasParens then do
      let
        fl =
          (if r.hasTrailingComma && not isSingle then flMagicComma else 0)
            .|. (if Array.length r.items > 1 then flExplodeOnSplit else 0)
            .|. (if isSingle then flIsSingleTuple else 0)
      pushLeaf arr (mkLeafEx hasSp "(" lkOpen prioNone fl Nothing)
      lowerExprItems arr r.items
      when isSingle (pushLeaf arr (mkLeafEx false "," lkComma prioNone 0 Nothing))
      pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 (mkComments r.trailingComments Nothing))
    else do
      let n = Array.length r.items
      ST.for 0 n \i -> do
        let ei = unsafePartial (Array.unsafeIndex r.items i)
        lowerExpr arr (if i == 0 then hasSp else true) ei.expr
        when (i < n - 1 || isSingle) (pushComma arr)

  EDict r -> do
    let fl = (if r.hasTrailingComma then flMagicComma else 0) .|. (if Array.length r.items > 1 then flExplodeOnSplit else 0)
    pushLeaf arr (mkLeafEx hasSp "{" lkOpen prioNone fl Nothing)
    lowerDictItems arr r.items
    pushLeaf arr (mkLeafEx false "}" lkClose prioNone 0 (mkComments r.trailingComments Nothing))

  EListComp r -> do
    pushLeaf arr (mkLeafEx hasSp "[" lkOpen prioNone 0 Nothing)
    lowerExpr arr false r.elt
    lowerCompClauses arr r.clauses
    pushLeaf arr (mkLeafEx false "]" lkClose prioNone 0 Nothing)

  ESetComp r -> do
    pushLeaf arr (mkLeafEx hasSp "{" lkOpen prioNone 0 Nothing)
    lowerExpr arr false r.elt
    lowerCompClauses arr r.clauses
    pushLeaf arr (mkLeafEx false "}" lkClose prioNone 0 Nothing)

  EGenExp r -> do
    if r.hasParens then do
      pushLeaf arr (mkLeafEx hasSp "(" lkOpen prioNone 0 Nothing)
      lowerExpr arr false r.elt
      lowerCompClauses arr r.clauses
      pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 Nothing)
    else do
      lowerExpr arr hasSp r.elt
      lowerCompClauses arr r.clauses

  EDictComp r -> do
    pushLeaf arr (mkLeafEx hasSp "{" lkOpen prioNone 0 Nothing)
    lowerExpr arr false r.key
    pushLeaf arr (mkLeaf false ":")
    lowerExpr arr true r.val
    lowerCompClauses arr r.clauses
    pushLeaf arr (mkLeafEx false "}" lkClose prioNone 0 Nothing)

  EParen r -> do
    pushLeaf arr (mkLeafEx hasSp "(" lkOpen prioNone 0 Nothing)
    startIdx <- STArray.length arr
    lowerExpr arr false r.expr
    attachLeadingAt arr startIdx r.leadingComments
    attachLastInline arr r.inlineComment
    pushLeaf arr (mkLeafEx false ")" lkClose prioNone 0 (mkComments r.trailingComments Nothing))

-- ============================================================================
-- Black 25.11.0 Line Splitting & Zero-Allocation Fast-Path Emission
-- ============================================================================

-- | Zero-allocation direct TCO flat width calculation using cached textLen!
flatLineWidth :: Int -> Array Leaf -> Int -> Int -> Maybe String -> Int
flatLineWidth depth leaves lo hi mComment = go lo (depth * 4) false false
  where
  go i acc emittedAny pendSp
    | i >= hi =
        case mComment of
          Nothing -> acc
          Just ic -> acc + 2 + CU.length (normalizeComment ic)
    | otherwise =
        let Leaf _ tlen kind _ fl _ = unsafePartial (Array.unsafeIndex leaves i)
        in
          if kind == lkInvOpen then
            go (i + 1) acc emittedAny (pendSp || (emittedAny && hasFlag fl flSpace))
          else if kind == lkInvClose then
            go (i + 1) acc emittedAny pendSp
          else
            let spLen = if emittedAny && (pendSp || hasFlag fl flSpace) then 1 else 0
            in go (i + 1) (acc + spLen + tlen) true false

hasForcedSplit :: Array Leaf -> Int -> Int -> Boolean
hasForcedSplit leaves lo hi = go lo
  where
  go i
    | i >= hi = false
    | otherwise =
        let Leaf _ _ _ _ fl mCom = unsafePartial (Array.unsafeIndex leaves i)
        in
          if hasFlag fl flMagicComma || leafHasComments mCom then true
          else go (i + 1)

computeBracketMatches :: Array Leaf -> Int -> Int -> Array Int
computeBracketMatches leaves lo hi =
  let len = hi - lo
  in
    ST.run do
      matches <- STArray.new
      ST.for 0 len \_ -> void (STArray.push (-1) matches)
      stack <- STArray.new
      ST.for 0 len \k -> do
        let Leaf _ _ kind _ _ _ = unsafePartial (Array.unsafeIndex leaves (lo + k))
        if kind == lkOpen || kind == lkInvOpen then
          void (STArray.push k stack)
        else if kind == lkClose || kind == lkInvClose then do
          mTop <- STArray.pop stack
          case mTop of
            Nothing -> pure unit
            Just openK -> do
              _ <- STArray.poke openK (lo + k) matches
              _ <- STArray.poke k (lo + openK) matches
              pure unit
        else
          pure unit
      STArray.unsafeFreeze matches

emitFlatRange :: forall r. STArray r String -> Int -> Array Leaf -> Int -> Int -> Maybe String -> ST r Unit
emitFlatRange out depth leaves lo hi mComment = do
  when (depth > 0) (void (STArray.push (spacesOf depth) out))
  firstRef <- STRef.new true
  pendSpRef <- STRef.new false
  ST.for lo hi \i -> do
    let Leaf txt _ kind _ fl _ = unsafePartial (Array.unsafeIndex leaves i)
    if kind == lkInvOpen then do
      isFirst <- STRef.read firstRef
      when (not isFirst && hasFlag fl flSpace) do
        _ <- STRef.write true pendSpRef
        pure unit
    else if kind == lkInvClose then
      pure unit
    else do
      isFirst <- STRef.read firstRef
      pendSp <- STRef.read pendSpRef
      _ <- STRef.write false pendSpRef
      when (not isFirst && (pendSp || hasFlag fl flSpace)) (void (STArray.push " " out))
      _ <- STRef.write false firstRef
      void (STArray.push txt out)
  case mComment of
    Nothing -> pure unit
    Just ic -> do
      _ <- STArray.push "  " out
      _ <- STArray.push (normalizeComment ic) out
      pure unit
  void (STArray.push "\n" out)

emitFormattedLine :: forall r. FmtEnv r -> Int -> Array Leaf -> Boolean -> Maybe String -> ST r Unit
emitFormattedLine env@(FmtEnv lineLen _ _ out) depth leaves isDef mComment = do
  let n = Array.length leaves
  if n == 0 then pure unit
  else if not (hasForcedSplit leaves 0 n) && flatLineWidth depth leaves 0 n mComment <= lineLen then
    emitFlatRange out depth leaves 0 n mComment
  else
    splitAndEmit env depth leaves 0 n isDef false false false false mComment

splitAndEmit
  :: forall r
   . FmtEnv r
  -> Int
  -> Array Leaf
  -> Int
  -> Int
  -> Boolean
  -> Boolean
  -> Boolean
  -> Boolean
  -> Boolean
  -> Maybe String
  -> ST r Unit
splitAndEmit env@(FmtEnv lineLen _ _ out) depth leaves lo hi isDef insideBracket forceDelim allowTrailingComma forceSingleTrailingComma mComment = do
  let
    cleanWidth = flatLineWidth depth leaves lo hi mComment
    forced = forceDelim || hasForcedSplit leaves lo hi
  if not forced && cleanWidth <= lineLen then
    emitFlatRange out depth leaves lo hi mComment
  else do
    let matches = computeBracketMatches leaves lo hi
    let bestBits = findBestDelimiterBits leaves lo hi
    let bestPrio = bestBits / 65536
    let bestBefore = ((bestBits / 32768) `mod` 2) /= 0
    let bestCount = bestBits `mod` 32768
    let
      shouldDelimFirst =
        insideBracket
          && ( bestPrio >= prioComma
                || (bestPrio > prioNone && bestCount > 0 && (forceDelim || bestPrio >= prioDot))
             )
    if shouldDelimFirst then
      doDelimiterSplit env depth leaves lo hi bestPrio bestBefore insideBracket allowTrailingComma forceSingleTrailingComma mComment
    else if insideBracket && (forceSingleTrailingComma || (forceDelim && hasLeadingOrInlineCommentsAtDepth0 leaves lo hi)) then
      emitSingleBracketBodyWithComments env depth leaves lo hi forceSingleTrailingComma mComment
    else do
      let mBracket = findSplitBracket lineLen depth leaves lo hi matches isDef
      case mBracket of
        Just br ->
          doBracketSplit env depth leaves lo hi br mComment
        Nothing ->
          if bestPrio > prioNone then
            doDelimiterSplit env depth leaves lo hi bestPrio bestBefore insideBracket allowTrailingComma forceSingleTrailingComma mComment
          else
            emitFlatRange out depth leaves lo hi mComment

-- | Pack (bestPrio, bestBefore, bestCount) into a single unboxed Int (zero heap/slab allocation).
findBestDelimiterBits :: Array Leaf -> Int -> Int -> Int
findBestDelimiterBits leaves lo hi = go lo 0 prioNone 0 0
  where
  go i d bestPrio bestBefore bestCount
    | i >= hi = bestPrio * 65536 + bestBefore * 32768 + min 32767 bestCount
    | otherwise =
        let Leaf _ _ kind prio fl _ = unsafePartial (Array.unsafeIndex leaves i)
        in
          if kind == lkOpen || kind == lkInvOpen then
            go (i + 1) (d + 1) bestPrio bestBefore bestCount
          else if kind == lkClose || kind == lkInvClose then
            go (i + 1) (max 0 (d - 1)) bestPrio bestBefore bestCount
          else
            let sBefore = hasFlag fl flSplitBefore
            in
              if d == 0 && prio > prioNone && (if sBefore then i > lo else i < hi - 1) then
                if prio > bestPrio then
                  go (i + 1) d prio (if sBefore then 1 else 0) 1
                else if prio == bestPrio then
                  go (i + 1) d bestPrio bestBefore (bestCount + 1)
                else
                  go (i + 1) d bestPrio bestBefore bestCount
              else
                go (i + 1) d bestPrio bestBefore bestCount

hasLeadingOrInlineCommentsAtDepth0 :: Array Leaf -> Int -> Int -> Boolean
hasLeadingOrInlineCommentsAtDepth0 leaves lo hi = go lo 0
  where
  go i d
    | i >= hi = false
    | otherwise =
        let Leaf _ _ kind _ _ mCom = unsafePartial (Array.unsafeIndex leaves i)
        in
          if d == 0 && leafHasComments mCom then true
          else if kind == lkOpen || kind == lkInvOpen then go (i + 1) (d + 1)
          else if kind == lkClose || kind == lkInvClose then go (i + 1) (max 0 (d - 1))
          else go (i + 1) d

data SplitBracket = SplitBracket Int Int Boolean

findSplitBracket :: Int -> Int -> Array Leaf -> Int -> Int -> Array Int -> Boolean -> Maybe SplitBracket
findSplitBracket lineLen depth leaves lo hi matches isDef =
  let
    pairs = collectDepth0Brackets leaves lo hi matches
    nPairs = Array.length pairs
  in
    if nPairs == 0 then Nothing
    else if isDef then
      let defIdx = findDefParenIdx pairs leaves 0 nPairs
      in
        if defIdx >= 0 then Just (unsafePartial (Array.unsafeIndex pairs defIdx))
        else selectBestBracket lineLen depth leaves lo pairs nPairs
    else
      selectBestBracket lineLen depth leaves lo pairs nPairs

collectDepth0Brackets :: Array Leaf -> Int -> Int -> Array Int -> Array SplitBracket
collectDepth0Brackets leaves lo hi matches =
  ST.run do
    out <- STArray.new
    iRef <- STRef.new lo
    ST.while (map (_ < hi) (STRef.read iRef)) do
      i <- STRef.read iRef
      let Leaf _ _ kind _ _ _ = unsafePartial (Array.unsafeIndex leaves i)
      if kind == lkOpen || kind == lkInvOpen then do
        let closeIdx = unsafePartial (Array.unsafeIndex matches (i - lo))
        if closeIdx > i && closeIdx < hi then do
          let Leaf _ _ _ _ _ closeCom = unsafePartial (Array.unsafeIndex leaves closeIdx)
          let hasBody = closeIdx > i + 1 || Array.length (leafLeading closeCom) > 0
          when hasBody (void (STArray.push (SplitBracket i closeIdx (kind == lkInvOpen)) out))
          _ <- STRef.write (closeIdx + 1) iRef
          pure unit
        else do
          _ <- STRef.write (i + 1) iRef
          pure unit
      else do
        _ <- STRef.write (i + 1) iRef
        pure unit
    STArray.unsafeFreeze out

findDefParenIdx :: Array SplitBracket -> Array Leaf -> Int -> Int -> Int
findDefParenIdx pairs leaves i n
  | i >= n = -1
  | otherwise =
      let
        SplitBracket openIdx _ _ = unsafePartial (Array.unsafeIndex pairs i)
        Leaf _ _ _ _ fl _ = unsafePartial (Array.unsafeIndex leaves openIdx)
      in
        if hasFlag fl flIsDefParens then i
        else findDefParenIdx pairs leaves (i + 1) n

selectBestBracket :: Int -> Int -> Array Leaf -> Int -> Array SplitBracket -> Int -> Maybe SplitBracket
selectBestBracket lineLen depth leaves lo pairs nPairs =
  case findForcedBracket leaves pairs 0 nPairs of
    Just br -> Just br
    Nothing ->
      let lastBr@(SplitBracket openIdx closeIdx isInv) = unsafePartial (Array.unsafeIndex pairs (nPairs - 1))
      in
        if not isInv then
          Just lastBr
        else
          let
            Leaf _ _ _ _ olFl _ = unsafePartial (Array.unsafeIndex leaves openIdx)
            innerLo = openIdx + 1
            innerHi = closeIdx
            innerBits = findBestDelimiterBits leaves innerLo innerHi
            innerPrio = innerBits / 65536
            innerCount = innerBits `mod` 32768
          in
            if hasFlag olFl flIsImportParens then
              Just lastBr
            else
              let
                innerMatches = computeBracketMatches leaves innerLo innerHi
                innerPairs = collectDepth0Brackets leaves innerLo innerHi innerMatches
                visIdx = findRightmostVisibleIdx innerPairs (Array.length innerPairs - 1)
              in
                if innerPrio >= prioString || (innerPrio == prioDot && innerCount >= 2) then
                  if visIdx >= 0 then
                    let realBr@(SplitBracket rOpen rClose _) = unsafePartial (Array.unsafeIndex innerPairs visIdx)
                    in
                      if rClose == innerHi - 1
                        && innerPrio /= prioComma
                        && not (innerPrio == prioDot && innerCount >= 2)
                        && flatLineWidth depth leaves lo (rOpen + 1) Nothing <= lineLen
                      then Just realBr
                      else Just lastBr
                  else Just lastBr
                else
                  if visIdx >= 0 then Just (unsafePartial (Array.unsafeIndex innerPairs visIdx))
                  else Just lastBr

findForcedBracket :: Array Leaf -> Array SplitBracket -> Int -> Int -> Maybe SplitBracket
findForcedBracket leaves pairs i nPairs =
  let idx = findForcedPairIdx leaves pairs i nPairs
  in
    if idx < 0 then Nothing
    else
      let
        br@(SplitBracket openIdx closeIdx isInv) = unsafePartial (Array.unsafeIndex pairs idx)
        Leaf _ _ _ _ olFl _ = unsafePartial (Array.unsafeIndex leaves openIdx)
        Leaf _ _ _ _ _ clCom = unsafePartial (Array.unsafeIndex leaves closeIdx)
        directForced = hasFlag olFl flMagicComma || Array.length (leafLeading clCom) > 0
      in
        if directForced || not isInv || hasFlag olFl flIsImportParens then Just br
        else
          let
            innerLo = openIdx + 1
            innerHi = closeIdx
            innerMatches = computeBracketMatches leaves innerLo innerHi
            innerPairs = collectDepth0Brackets leaves innerLo innerHi innerMatches
          in
            case findForcedBracket leaves innerPairs 0 (Array.length innerPairs) of
              Just innerBr -> Just innerBr
              Nothing -> Just br

findForcedPairIdx :: Array Leaf -> Array SplitBracket -> Int -> Int -> Int
findForcedPairIdx leaves pairs i nPairs
  | i >= nPairs = -1
  | otherwise =
      let
        SplitBracket openIdx closeIdx _ = unsafePartial (Array.unsafeIndex pairs i)
        Leaf _ _ _ _ olFl _ = unsafePartial (Array.unsafeIndex leaves openIdx)
        Leaf _ _ _ _ _ clCom = unsafePartial (Array.unsafeIndex leaves closeIdx)
      in
        if hasFlag olFl flMagicComma || Array.length (leafLeading clCom) > 0 || hasForcedSplit leaves (openIdx + 1) closeIdx then i
        else findForcedPairIdx leaves pairs (i + 1) nPairs

findRightmostVisibleIdx :: Array SplitBracket -> Int -> Int
findRightmostVisibleIdx pairs i
  | i < 0 = -1
  | otherwise =
      let SplitBracket _ _ isInv = unsafePartial (Array.unsafeIndex pairs i)
      in if not isInv then i else findRightmostVisibleIdx pairs (i - 1)

doBracketSplit
  :: forall r
   . FmtEnv r
  -> Int
  -> Array Leaf
  -> Int
  -> Int
  -> SplitBracket
  -> Maybe String
  -> ST r Unit
doBracketSplit env@(FmtEnv lineLen py36 _ out) depth leaves lo hi (SplitBracket openIdx closeIdx _) mComment = do
  let openLeaf@(Leaf _ _ _ _ olFl _) = unsafePartial (Array.unsafeIndex leaves openIdx)
  let closeLeaf@(Leaf _ _ _ _ _ clCom) = unsafePartial (Array.unsafeIndex leaves closeIdx)
  let bodyLo = openIdx + 1
  let bodyHi = closeIdx
  let headLeaves = buildHeadLeaves leaves lo openIdx openLeaf
  let headLen = Array.length headLeaves
  if not (hasForcedSplit headLeaves 0 headLen) && flatLineWidth depth headLeaves 0 headLen Nothing <= lineLen then
    emitFlatRange out depth headLeaves 0 headLen Nothing
  else
    splitAndEmit env depth headLeaves 0 headLen false false false false false Nothing

  let
    isMagic = hasFlag olFl flMagicComma
    isImport = hasFlag olFl flIsImportParens
    isExplode = hasFlag olFl flExplodeOnSplit
    isDefP = hasFlag olFl flIsDefParens
    defStar = hasFlag olFl flDefHasStar
    closeLeading = leafLeading clCom
    allowTC =
      if isDefP && defStar && not py36 && not isMagic then false
      else true
    forceSingleTC = isImport || isMagic
    forceDelim = isMagic || isExplode || isImport || Array.length closeLeading > 0 || hasBodyDirectComments leaves bodyLo bodyHi

  when (bodyHi > bodyLo) do
    splitAndEmit env (depth + 1) leaves bodyLo bodyHi false true forceDelim allowTC forceSingleTC Nothing

  when (Array.length closeLeading > 0) do
    emitLeadingComments out (depth + 1) closeLeading

  let tailLeaves = buildTailLeaves leaves closeIdx hi closeLeaf
  let tailLen = Array.length tailLeaves
  if not (hasForcedSplit tailLeaves 0 tailLen) && flatLineWidth depth tailLeaves 0 tailLen mComment <= lineLen then
    emitFlatRange out depth tailLeaves 0 tailLen mComment
  else
    splitAndEmit env depth tailLeaves 0 tailLen false false false false false mComment

buildHeadLeaves :: Array Leaf -> Int -> Int -> Leaf -> Array Leaf
buildHeadLeaves leaves lo openIdx (Leaf txt tlen _ prio fl mCom) =
  ST.run do
    out <- STArray.new
    ST.for lo openIdx \i ->
      void (STArray.push (unsafePartial (Array.unsafeIndex leaves i)) out)
    let matFlags = fl .&. (flSpace .|. flSplitBefore .|. flExplodeOnSplit .|. flIsDefParens .|. flDefHasStar .|. flIsImportParens .|. flIsSingleTuple)
    _ <- STArray.push (Leaf txt tlen lkNormal prio matFlags mCom) out
    STArray.unsafeFreeze out

buildTailLeaves :: Array Leaf -> Int -> Int -> Leaf -> Array Leaf
buildTailLeaves leaves closeIdx hi (Leaf txt tlen _ prio fl mCom) =
  ST.run do
    out <- STArray.new
    let matFlags = fl .&. (flSplitBefore .|. flExplodeOnSplit .|. flIsDefParens .|. flDefHasStar .|. flIsImportParens .|. flIsSingleTuple)
    let matCom = case mCom of
          Nothing -> Nothing
          Just (LeafComments _ ic) -> mkComments [] ic
    _ <- STArray.push (Leaf txt tlen lkNormal prio matFlags matCom) out
    ST.for (closeIdx + 1) hi \i ->
      void (STArray.push (unsafePartial (Array.unsafeIndex leaves i)) out)
    STArray.unsafeFreeze out

hasBodyDirectComments :: Array Leaf -> Int -> Int -> Boolean
hasBodyDirectComments leaves lo hi = go lo 0
  where
  go i d
    | i >= hi = false
    | otherwise =
        let Leaf _ _ kind _ _ mCom = unsafePartial (Array.unsafeIndex leaves i)
        in
          if d == 0 && leafHasComments mCom then true
          else if kind == lkOpen || kind == lkInvOpen then go (i + 1) (d + 1)
          else if kind == lkClose || kind == lkInvClose then go (i + 1) (max 0 (d - 1))
          else go (i + 1) d

emitSingleBracketBodyWithComments
  :: forall r
   . FmtEnv r
  -> Int
  -> Array Leaf
  -> Int
  -> Int
  -> Boolean
  -> Maybe String
  -> ST r Unit
emitSingleBracketBodyWithComments env@(FmtEnv _ _ _ out) depth leaves lo hi addComma mComment = do
  if hi <= lo then pure unit
  else do
    let Leaf _ _ _ _ _ firstCom = unsafePartial (Array.unsafeIndex leaves lo)
    let Leaf _ _ _ _ _ lastCom = unsafePartial (Array.unsafeIndex leaves (hi - 1))
    emitLeadingComments out depth (leafLeading firstCom)
    let lastIc = leafInline lastCom
    let itemIc = if isJust lastIc then lastIc else mComment
    let cleanLeaves = buildCleanChunk leaves lo hi addComma
    splitAndEmit env depth cleanLeaves 0 (Array.length cleanLeaves) false false false false false itemIc

doDelimiterSplit
  :: forall r
   . FmtEnv r
  -> Int
  -> Array Leaf
  -> Int
  -> Int
  -> Int
  -> Boolean
  -> Boolean
  -> Boolean
  -> Boolean
  -> Maybe String
  -> ST r Unit
doDelimiterSplit env@(FmtEnv _ _ _ out) depth leaves lo hi targetPrio splitBefore insideBracket allowTrailingComma forceSingleTrailingComma mComment = do
  let splitPoints = findSplitPoints leaves lo hi targetPrio splitBefore
  let nSp = Array.length splitPoints
  if nSp == 0 then
    emitFlatRange out depth leaves lo hi mComment
  else if not splitBefore then do
    let
      chunks = buildAfterChunks lo hi splitPoints
      nChunks = Array.length chunks
    ST.for 0 nChunks \ci -> do
      let Tuple cLo cHi = unsafePartial (Array.unsafeIndex chunks ci)
      let isLastChunk = ci == nChunks - 1
      let Leaf _ _ _ _ _ firstCom = unsafePartial (Array.unsafeIndex leaves cLo)
      let Leaf _ _ lastKind _ _ lastCom = unsafePartial (Array.unsafeIndex leaves (cHi - 1))
      emitLeadingComments out depth (leafLeading firstCom)
      let
        alreadyHasComma = lastKind == lkComma
        needsTrailingComma =
          isLastChunk
            && not alreadyHasComma
            && allowTrailingComma
            && (nChunks > 1 || forceSingleTrailingComma)
        lastIc = leafInline lastCom
        chunkIc =
          if isJust lastIc then lastIc
          else if isLastChunk then mComment
          else Nothing
        chunkLeaves = buildCleanChunk leaves cLo cHi needsTrailingComma
      splitAndEmit env depth chunkLeaves 0 (Array.length chunkLeaves) false insideBracket false false false chunkIc
  else do
    let
      chunks = buildBeforeChunks lo hi splitPoints
      nChunks = Array.length chunks
    ST.for 0 nChunks \ci -> do
      let Tuple cLo cHi = unsafePartial (Array.unsafeIndex chunks ci)
      let isLastChunk = ci == nChunks - 1
      let Leaf _ _ _ _ _ firstCom = unsafePartial (Array.unsafeIndex leaves cLo)
      let Leaf _ _ _ _ _ lastCom = unsafePartial (Array.unsafeIndex leaves (cHi - 1))
      emitLeadingComments out depth (leafLeading firstCom)
      let
        lastIc = leafInline lastCom
        chunkIc =
          if isJust lastIc then lastIc
          else if isLastChunk then mComment
          else Nothing
        chunkLeaves = buildCleanChunk leaves cLo cHi false
      splitAndEmit env depth chunkLeaves 0 (Array.length chunkLeaves) false insideBracket false false false chunkIc

findSplitPoints :: Array Leaf -> Int -> Int -> Int -> Boolean -> Array Int
findSplitPoints leaves lo hi targetPrio splitBefore =
  ST.run do
    out <- STArray.new
    dRef <- STRef.new 0
    ST.for lo hi \i -> do
      let Leaf _ _ kind prio _ _ = unsafePartial (Array.unsafeIndex leaves i)
      d <- STRef.read dRef
      if kind == lkOpen || kind == lkInvOpen then do
        _ <- STRef.write (d + 1) dRef
        pure unit
      else if kind == lkClose || kind == lkInvClose then do
        _ <- STRef.write (max 0 (d - 1)) dRef
        pure unit
      else when (d == 0 && prio == targetPrio && (if splitBefore then i > lo else i < hi - 1)) do
        void (STArray.push i out)
    STArray.unsafeFreeze out

buildAfterChunks :: Int -> Int -> Array Int -> Array (Tuple Int Int)
buildAfterChunks lo hi splitPoints =
  ST.run do
    out <- STArray.new
    curRef <- STRef.new lo
    let n = Array.length splitPoints
    ST.for 0 n \i -> do
      let sp = unsafePartial (Array.unsafeIndex splitPoints i)
      cur <- STRef.read curRef
      when (sp + 1 > cur) (void (STArray.push (Tuple cur (sp + 1)) out))
      _ <- STRef.write (sp + 1) curRef
      pure unit
    cur <- STRef.read curRef
    when (hi > cur) (void (STArray.push (Tuple cur hi) out))
    STArray.unsafeFreeze out

buildBeforeChunks :: Int -> Int -> Array Int -> Array (Tuple Int Int)
buildBeforeChunks lo hi splitPoints =
  ST.run do
    out <- STArray.new
    curRef <- STRef.new lo
    let n = Array.length splitPoints
    ST.for 0 n \i -> do
      let sp = unsafePartial (Array.unsafeIndex splitPoints i)
      cur <- STRef.read curRef
      when (sp > cur) (void (STArray.push (Tuple cur sp) out))
      _ <- STRef.write sp curRef
      pure unit
    cur <- STRef.read curRef
    when (hi > cur) (void (STArray.push (Tuple cur hi) out))
    STArray.unsafeFreeze out

plainCommaLeaf :: Leaf
plainCommaLeaf = Leaf "," 1 lkNormal prioNone 0 Nothing

buildCleanChunk :: Array Leaf -> Int -> Int -> Boolean -> Array Leaf
buildCleanChunk leaves cLo cHi appendComma =
  ST.run do
    out <- STArray.new
    ST.for cLo cHi \i -> do
      let Leaf txt tlen kind prio fl mCom = unsafePartial (Array.unsafeIndex leaves i)
      let isFirst = i == cLo
      let isLast = i == cHi - 1
      let
        newFl = if isFirst then fl .&. (flSplitBefore .|. flMagicComma .|. flExplodeOnSplit .|. flIsDefParens .|. flDefHasStar .|. flIsImportParens .|. flIsSingleTuple) else fl
        newPrio =
          if isFirst then prioNone
          else if isLast && not (hasFlag fl flSplitBefore) then prioNone
          else prio
        newCom =
          case mCom of
            Nothing -> Nothing
            Just (LeafComments lead ic) ->
              mkComments (if isFirst then [] else lead) (if isLast then Nothing else ic)
      void (STArray.push (Leaf txt tlen kind newPrio newFl newCom) out)
    when appendComma (void (STArray.push plainCommaLeaf out))
    STArray.unsafeFreeze out
