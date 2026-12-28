-- | Dependent bidirectional/inference typechecker for Dhall matching
-- | `dhall-haskell` (`Dhall.TypeCheck`), including exact universe rules
-- | (`Type : Kind : Sort`), NbE conversion checking, and full error checks.
module Dhall.TypeCheck
  ( TypeError(..)
  , typeOf
  , typeOfVal
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Dhall.Normalize
  ( Environment(..)
  , Names(..)
  , Val(..)
  , arrow
  , conv
  , countNames
  , envNames
  , eval
  , quote
  , toVHPi
  )
import Dhall.Syntax
  ( Chunks(..)
  , Const(..)
  , Expr(..)
  , Var(..)
  , WithComponent(..)
  )

newtype TypeError = TypeError String

derive instance Eq TypeError

instance Show TypeError where
  show (TypeError msg) = "TypeError: " <> msg

data Types
  = TypesEmpty
  | TypesBind Types String Val

type Ctx =
  { values :: Environment
  , types :: Types
  }

emptyCtx :: Ctx
emptyCtx = { values: Empty, types: TypesEmpty }

addType :: String -> Val -> Ctx -> Ctx
addType x t ctx =
  { values: Skip ctx.values x
  , types: TypesBind ctx.types x t
  }

addTypeValue :: String -> Val -> Val -> Ctx -> Ctx
addTypeValue x t v ctx =
  { values: Extend ctx.values x v
  , types: TypesBind ctx.types x t
  }

typesToNames :: Types -> Names
typesToNames TypesEmpty = EmptyNames
typesToNames (TypesBind ts x _) = Bind (typesToNames ts) x

freshVar :: Ctx -> String -> Val
freshVar ctx x = VVar x (countNames x (envNames ctx.values))

axiom :: Const -> Either TypeError Const
axiom Type = Right Kind
axiom Kind = Right Sort
axiom Sort = Left (TypeError "Sort has no type")

rule :: Const -> Const -> Const
rule _ Type = Type
rule kA kB = if kA > kB then kA else kB

die :: forall a. String -> Either TypeError a
die = Left <<< TypeError

-- | Infer the normalized type of a closed Dhall expression.
typeOf :: Expr -> Either TypeError Expr
typeOf expr = map (quote EmptyNames) (infer emptyCtx expr)

-- | Infer the semantic `Val` type of a closed Dhall expression.
typeOfVal :: Expr -> Either TypeError Val
typeOfVal = infer emptyCtx

infer :: Ctx -> Expr -> Either TypeError Val
infer ctx expr = case expr of
  Const c -> map VConst (axiom c)

  Var (V x0 n0) -> lookupVar ctx.types x0 n0

  Lam x a b -> do
    tA <- infer ctx a
    case tA of
      VConst _ -> pure unit
      _ -> die ("Invalid function input type for parameter `" <> x <> "`")
    let aVal = eval ctx.values a
    let ctx' = addType x aVal ctx
    bType <- infer ctx' b
    let bTypeExpr = quote (Bind (envNames ctx.values) x) bType
    tB <- infer ctx' bTypeExpr
    case tB of
      VConst _ -> pure unit
      _ -> die ("Invalid function output type for parameter `" <> x <> "`")
    pure (VHPi x aVal (\u -> eval (Extend ctx.values x u) bTypeExpr))

  Pi x a b -> do
    tA <- infer ctx a
    kA <- case tA of
      VConst k -> pure k
      _ -> die ("Invalid forall input type for `" <> x <> "`")
    let aVal = eval ctx.values a
    let ctx' = addType x aVal ctx
    tB <- infer ctx' b
    kB <- case tB of
      VConst k -> pure k
      _ -> die ("Invalid forall output type for `" <> x <> "`")
    pure (VConst (rule kA kB))

  App f a -> do
    tf <- infer ctx f
    case toVHPi tf of
      Just { dom, cod } -> do
        ta <- infer ctx a
        if conv ctx.values dom ta then
          pure (cod (eval ctx.values a))
        else
          die "Function application argument type mismatch"
      Nothing ->
        die "Expression is not a function"

  Let x mAnn a0 body -> do
    typVal <- case mAnn of
      Nothing -> infer ctx a0
      Just ann -> do
        case ann of
          Const _ -> pure unit
          _ -> void (infer ctx ann)
        let annVal = eval ctx.values ann
        aType <- infer ctx a0
        if conv ctx.values annVal aType then
          pure annVal
        else
          die ("Let binding annotation mismatch for `" <> x <> "`")
    let aVal = eval ctx.values a0
    infer (addTypeValue x typVal aVal ctx) body

  Annot t typ -> do
    case typ of
      Const _ -> pure unit
      _ -> void (infer ctx typ)
    let typVal = eval ctx.values typ
    tVal <- infer ctx t
    if conv ctx.values typVal tVal then
      pure tVal
    else
      die "Type annotation mismatch"

  Bool -> pure (VConst Type)
  BoolLit _ -> pure VBool
  BoolAnd l r -> checkBinOp ctx "&&" VBool l r
  BoolOr l r -> checkBinOp ctx "||" VBool l r
  BoolEQ l r -> checkBinOp ctx "==" VBool l r
  BoolNE l r -> checkBinOp ctx "!=" VBool l r

  BoolIf cond l r -> do
    tc <- infer ctx cond
    case tc of
      VBool -> pure unit
      _ -> die "Predicate of `if` must have type `Bool`"
    tl <- infer ctx l
    tr <- infer ctx r
    let names = typesToNames ctx.types
    _ <- infer ctx (quote names tl)
    _ <- infer ctx (quote names tr)
    if conv ctx.values tl tr then
      pure tl
    else
      die "`if` branches have different types"

  Natural -> pure (VConst Type)
  NaturalLit _ -> pure VNatural
  NaturalFold ->
    pure
      ( arrow VNatural
          ( VHPi "natural" (VConst Type) \natural ->
              VHPi "succ" (arrow natural natural) \_ ->
                VHPi "zero" natural \_ -> natural
          )
      )
  NaturalBuild ->
    pure
      ( arrow
          ( VHPi "natural" (VConst Type) \natural ->
              VHPi "succ" (arrow natural natural) \_ ->
                VHPi "zero" natural \_ -> natural
          )
          VNatural
      )
  NaturalIsZero -> pure (arrow VNatural VBool)
  NaturalEven -> pure (arrow VNatural VBool)
  NaturalOdd -> pure (arrow VNatural VBool)
  NaturalToInteger -> pure (arrow VNatural VInteger)
  NaturalShow -> pure (arrow VNatural VText)
  NaturalSubtract -> pure (arrow VNatural (arrow VNatural VNatural))
  NaturalPlus l r -> checkBinOp ctx "+" VNatural l r
  NaturalTimes l r -> checkBinOp ctx "*" VNatural l r

  Integer -> pure (VConst Type)
  IntegerLit _ -> pure VInteger
  IntegerClamp -> pure (arrow VInteger VNatural)
  IntegerNegate -> pure (arrow VInteger VInteger)
  IntegerShow -> pure (arrow VInteger VText)
  IntegerToDouble -> pure (arrow VInteger VDouble)

  Double -> pure (VConst Type)
  DoubleLit _ -> pure VDouble
  DoubleShow -> pure (arrow VDouble VText)

  Text -> pure (VConst Type)
  TextLit (Chunks pairs _) -> do
    checkChunks ctx pairs
    pure VText
  TextAppend l r -> checkBinOp ctx "++" VText l r
  TextShow -> pure (arrow VText VText)
  TextReplace ->
    pure
      ( VHPi "needle" VText \_ ->
          VHPi "replacement" VText \_ ->
            VHPi "haystack" VText \_ -> VText
      )

  List -> pure (arrow (VConst Type) (VConst Type))

  ListLit Nothing elems -> case Array.uncons elems of
    Nothing -> die "Empty list literal requires a type annotation"
    Just { head: e0, tail: rest } -> do
      t0 <- infer ctx e0
      let names = typesToNames ctx.types
      tt0 <- infer ctx (quote names t0)
      case tt0 of
        VConst Type -> pure unit
        _ -> die "List elements must have a type of kind `Type`"
      checkListElems ctx t0 rest
      pure (VList t0)

  ListLit (Just typ) elems ->
    if Array.null elems then do
      _ <- infer ctx typ
      let typVal = eval ctx.values typ
      case typVal of
        VList _ -> pure typVal
        _ -> die "Empty list annotation must be `List T`"
    else
      die "Internal invariant violation: annotated non-empty list literal"

  ListAppend l r -> do
    tl <- infer ctx l
    aL <- case tl of
      VList a -> pure a
      _ -> die "Left operand of `#` must be a `List`"
    tr <- infer ctx r
    aR <- case tr of
      VList a -> pure a
      _ -> die "Right operand of `#` must be a `List`"
    if conv ctx.values aL aR then
      pure (VList aL)
    else
      die "Operands of `#` have different element types"

  ListBuild ->
    pure
      ( VHPi "a" (VConst Type) \a ->
          arrow
            ( VHPi "list" (VConst Type) \list ->
                VHPi "cons" (arrow a (arrow list list)) \_ ->
                  VHPi "nil" list \_ -> list
            )
            (VList a)
      )
  ListFold ->
    pure
      ( VHPi "a" (VConst Type) \a ->
          arrow (VList a)
            ( VHPi "list" (VConst Type) \list ->
                VHPi "cons" (arrow a (arrow list list)) \_ ->
                  VHPi "nil" list \_ -> list
            )
      )
  ListLength -> pure (VHPi "a" (VConst Type) \a -> arrow (VList a) VNatural)
  ListHead -> pure (VHPi "a" (VConst Type) \a -> arrow (VList a) (VOptional a))
  ListLast -> pure (VHPi "a" (VConst Type) \a -> arrow (VList a) (VOptional a))
  ListIndexed ->
    pure
      ( VHPi "a" (VConst Type) \a ->
          arrow (VList a)
            (VList (VRecord (Map.insert "index" VNatural (Map.singleton "value" a))))
      )
  ListReverse -> pure (VHPi "a" (VConst Type) \a -> arrow (VList a) (VList a))

  Optional -> pure (arrow (VConst Type) (VConst Type))
  None -> pure (VHPi "A" (VConst Type) \a -> VOptional a)
  Some a -> do
    ta <- infer ctx a
    let names = typesToNames ctx.types
    tta <- infer ctx (quote names ta)
    case tta of
      VConst Type -> pure (VOptional ta)
      _ -> die "`Some` argument must have a type of kind `Type`"

  Record fields -> do
    let entries = (Map.toUnfoldable fields :: Array (Tuple String Expr))
    c <- checkRecordTypeFields ctx Type entries
    pure (VConst c)

  RecordLit fields -> do
    let entries = (Map.toUnfoldable fields :: Array (Tuple String Expr))
    typedMap <- checkRecordLitFields ctx entries
    pure (VRecord typedMap)

  Union alts -> do
    let entries = (Map.toUnfoldable alts :: Array (Tuple String (Maybe Expr)))
    c <- checkUnionAlts ctx Type entries
    pure (VConst c)

  Combine _ l r -> do
    tl <- infer ctx l
    xLs <- case tl of
      VRecord m -> pure m
      _ -> die "Left operand of `/\\` must be a record"
    tr <- infer ctx r
    xRs <- case tr of
      VRecord m -> pure m
      _ -> die "Right operand of `/\\` must be a record"
    combineRecordTypes xLs xRs

  CombineTypes l r -> do
    tl <- infer ctx l
    cL <- case tl of
      VConst c -> pure c
      _ -> die "Left operand of `//\\\\` must be a record type"
    tr <- infer ctx r
    cR <- case tr of
      VConst c -> pure c
      _ -> die "Right operand of `//\\\\` must be a record type"
    let lVal = eval ctx.values l
    let rVal = eval ctx.values r
    xLs <- case lVal of
      VRecord m -> pure m
      _ -> die "Left operand of `//\\\\` must evaluate to a record type"
    xRs <- case rVal of
      VRecord m -> pure m
      _ -> die "Right operand of `//\\\\` must evaluate to a record type"
    _ <- combineRecordTypes xLs xRs
    pure (VConst (if cL > cR then cL else cR))

  Prefer l r -> do
    tl <- infer ctx l
    xLs <- case tl of
      VRecord m -> pure m
      _ -> die "Left operand of `//` must be a record"
    tr <- infer ctx r
    xRs <- case tr of
      VRecord m -> pure m
      _ -> die "Right operand of `//` must be a record"
    pure (VRecord (Map.union xRs xLs))

  RecordCompletion l r -> do
    tl <- infer ctx l
    case tl of
      VRecord m
        | not (Map.member "default" m) -> die "Record completion schema missing `default`"
        | not (Map.member "Type" m) -> die "Record completion schema missing `Type`"
        | otherwise -> infer ctx (Annot (Prefer (Field l "default") r) (Field l "Type"))
      _ -> die "Left operand of `::` must be a record"

  Merge handlers unionExpr mAnnot -> do
    tH <- infer ctx handlers
    yTs <- case tH of
      VRecord m -> pure m
      _ -> die "First argument of `merge` must be a record of handlers"
    tU <- infer ctx unionExpr
    yUs <- case tU of
      VUnion m -> pure m
      VOptional o -> pure (Map.insert "None" Nothing (Map.singleton "Some" (Just o)))
      _ -> die "Second argument of `merge` must be a union or Optional"
    let keysH = Map.keys yTs
    let keysU = Map.keys yUs
    if not (Set.isEmpty (Set.difference keysH keysU)) then
      die "Unused handler in `merge`"
    else if not (Set.isEmpty (Set.difference keysU keysH)) then
      die "Missing handler in `merge`"
    else
      pure unit
    let names = typesToNames ctx.types
    mInferred <- checkMergeHandlers ctx names (Map.toUnfoldable yUs :: Array (Tuple String (Maybe Val))) yTs Nothing
    mExpected <- case mAnnot of
      Nothing -> pure Nothing
      Just ann -> do
        _ <- infer ctx ann
        pure (Just (eval ctx.values ann))
    case mInferred, mExpected of
      Nothing, Nothing -> die "Empty `merge` requires a type annotation"
      Nothing, Just e -> pure e
      Just t0, Nothing -> pure t0
      Just t0, Just e ->
        if conv ctx.values t0 e then pure t0
        else die "`merge` annotation does not match handler output type"

  ToMap e mAnnot -> do
    tE <- infer ctx e
    let names = typesToNames ctx.types
    xTs <- case tE of
      VRecord m -> pure m
      _ -> die "`toMap` argument must be a record"
    ttE <- infer ctx (quote names tE)
    case ttE of
      VConst Type -> pure unit
      _ -> die "`toMap` record must have kind `Type`"
    mExpected <- case mAnnot of
      Nothing -> pure Nothing
      Just ann -> do
        _ <- infer ctx ann
        pure (Just (eval ctx.values ann))
    let
      mkMapType vType =
        VList (VRecord (Map.insert "mapKey" VText (Map.singleton "mapValue" vType)))
    let entries = (Map.toUnfoldable xTs :: Array (Tuple String Val))
    case Array.uncons entries of
      Nothing -> case mExpected of
        Nothing -> die "`toMap {=}` requires a type annotation"
        Just expVal -> case expVal of
          VList (VRecord itemTypes) -> case Map.lookup "mapValue" itemTypes of
            Just vt | conv ctx.values (mkMapType vt) expVal -> pure expVal
            _ -> die "Invalid `toMap` type annotation"
          _ -> die "Invalid `toMap` type annotation"
      Just { head: Tuple _ firstVal, tail: rest } -> do
        checkAllSameVal ctx firstVal rest
        let resultType = mkMapType firstVal
        case mExpected of
          Nothing -> pure resultType
          Just expVal ->
            if conv ctx.values resultType expVal then pure resultType
            else die "`toMap` annotation type mismatch"

  ShowConstructor e -> do
    tE <- infer ctx e
    case tE of
      VUnion _ -> pure VText
      VOptional _ -> pure VText
      _ -> die "`showConstructor` requires a union or Optional value"

  Field e k -> do
    tE <- infer ctx e
    case tE of
      VRecord m -> case Map.lookup k m of
        Just ft -> pure ft
        Nothing -> die ("Missing record field `" <> k <> "`")
      _ -> case eval ctx.values e of
        u@(VUnion m) -> case Map.lookup k m of
          Just (Just payloadT) -> pure (VHPi k payloadT (\_ -> u))
          Just Nothing -> pure u
          Nothing -> die ("Missing union constructor `" <> k <> "`")
        _ -> die ("Cannot access field `" <> k <> "` on non-record/non-union")

  ProjectByFields e ks -> do
    checkUniqueLabels ks
    tE <- infer ctx e
    case tE of
      VRecord m -> do
        projected <- projectFieldsMap m ks
        pure (VRecord projected)
      _ -> die "Cannot project fields from non-record"

  ProjectByType e s -> do
    tE <- infer ctx e
    xEs <- case tE of
      VRecord m -> pure m
      _ -> die "Cannot project by type from non-record"
    _ <- infer ctx s
    let sVal = eval ctx.values s
    case sVal of
      VRecord xSs -> do
        checkProjectedTypes ctx xEs (Map.toUnfoldable xSs :: Array (Tuple String Val))
        pure sVal
      _ -> die "Type projection argument must evaluate to a record type"

  Assert t -> do
    _ <- infer ctx t
    let tVal = eval ctx.values t
    case tVal of
      VEquivalent x y ->
        if conv ctx.values x y then
          pure tVal
        else
          die "Assertion failed: expressions are not equivalent"
      _ -> die "`assert` expects an equivalence `a === b`"

  Equivalent x y -> do
    tx <- infer ctx x
    let names = typesToNames ctx.types
    ttx <- infer ctx (quote names tx)
    case ttx of
      VConst Type -> pure unit
      _ -> die "Left side of `===` must have a type of kind `Type`"
    ty <- infer ctx y
    tty <- infer ctx (quote names ty)
    case tty of
      VConst Type -> pure unit
      _ -> die "Right side of `===` must have a type of kind `Type`"
    if conv ctx.values tx ty then
      pure (VConst Type)
    else
      die "Both sides of `===` must have the same type"

  With e0 ks v0 -> do
    tE0 <- infer ctx e0
    checkWith ctx tE0 ks v0

  ImportAlt l _ -> infer ctx l

lookupVar :: Types -> String -> Int -> Either TypeError Val
lookupVar TypesEmpty x _ = die ("Unbound variable `" <> x <> "`")
lookupVar (TypesBind ts x t) x0 n
  | x == x0 = if n == 0 then Right t else lookupVar ts x0 (n - 1)
  | otherwise = lookupVar ts x0 n

checkBinOp :: Ctx -> String -> Val -> Expr -> Expr -> Either TypeError Val
checkBinOp ctx op expected l r = do
  tl <- infer ctx l
  if conv ctx.values expected tl then pure unit
  else die ("Left operand of `" <> op <> "` has wrong type")
  tr <- infer ctx r
  if conv ctx.values expected tr then pure expected
  else die ("Right operand of `" <> op <> "` has wrong type")

checkChunks :: Ctx -> Array (Tuple String Expr) -> Either TypeError Unit
checkChunks ctx pairs = go 0 (Array.length pairs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index pairs i of
        Nothing -> pure unit
        Just (Tuple _ e) -> do
          te <- infer ctx e
          case te of
            VText -> go (i + 1) len
            _ -> die "Interpolated expression in Text literal must have type `Text`"

checkListElems :: Ctx -> Val -> Array Expr -> Either TypeError Unit
checkListElems ctx expected xs = go 0 (Array.length xs)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index xs i of
        Nothing -> pure unit
        Just e -> do
          te <- infer ctx e
          if conv ctx.values expected te then
            go (i + 1) len
          else
            die "List elements must all have the same type"

checkRecordTypeFields :: Ctx -> Const -> Array (Tuple String Expr) -> Either TypeError Const
checkRecordTypeFields ctx maxC entries = go 0 maxC (Array.length entries)
  where
  go i acc len
    | i >= len = pure acc
    | otherwise = case Array.index entries i of
        Nothing -> pure acc
        Just (Tuple k t) -> do
          tt <- infer ctx t
          case tt of
            VConst c -> go (i + 1) (if c > acc then c else acc) len
            _ -> die ("Invalid record field type for `" <> k <> "`")

checkRecordLitFields :: Ctx -> Array (Tuple String Expr) -> Either TypeError (Map String Val)
checkRecordLitFields ctx entries =
  let names = typesToNames ctx.types
  in go 0 Map.empty (Array.length entries) names
  where
  go i acc len names
    | i >= len = pure acc
    | otherwise = case Array.index entries i of
        Nothing -> pure acc
        Just (Tuple k e) -> do
          te <- infer ctx e
          _ <- infer ctx (quote names te)
          go (i + 1) (Map.insert k te acc) len names

checkUnionAlts :: Ctx -> Const -> Array (Tuple String (Maybe Expr)) -> Either TypeError Const
checkUnionAlts ctx maxC entries = go 0 maxC (Array.length entries)
  where
  go i acc len
    | i >= len = pure acc
    | otherwise = case Array.index entries i of
        Nothing -> pure acc
        Just (Tuple _ Nothing) -> go (i + 1) acc len
        Just (Tuple k (Just t)) -> do
          tt <- infer ctx t
          case tt of
            VConst c -> go (i + 1) (if c > acc then c else acc) len
            _ -> die ("Invalid union alternative type for `" <> k <> "`")

combineRecordTypes :: Map String Val -> Map String Val -> Either TypeError Val
combineRecordTypes mL mR = do
  let entriesR = (Map.toUnfoldable mR :: Array (Tuple String Val))
  merged <- go 0 mL entriesR (Array.length entriesR)
  pure (VRecord merged)
  where
  go i acc arr len
    | i >= len = pure acc
    | otherwise = case Array.index arr i of
        Nothing -> pure acc
        Just (Tuple k vR) -> case Map.lookup k acc of
          Nothing -> go (i + 1) (Map.insert k vR acc) arr len
          Just vL -> case vL, vR of
            VRecord subL, VRecord subR -> do
              sub <- combineRecordTypes subL subR
              go (i + 1) (Map.insert k sub acc) arr len
            _, _ -> die ("Record field collision on `" <> k <> "`")

containsBadVar :: Expr -> Boolean
containsBadVar expr = case expr of
  Var (V _ n) -> n < 0
  Const _ -> false
  Lam _ a b -> containsBadVar a || containsBadVar b
  Pi _ a b -> containsBadVar a || containsBadVar b
  App a b -> containsBadVar a || containsBadVar b
  Let _ ma a b -> maybeHasBad ma || containsBadVar a || containsBadVar b
  Annot a b -> containsBadVar a || containsBadVar b
  Bool -> false
  BoolLit _ -> false
  BoolAnd a b -> containsBadVar a || containsBadVar b
  BoolOr a b -> containsBadVar a || containsBadVar b
  BoolEQ a b -> containsBadVar a || containsBadVar b
  BoolNE a b -> containsBadVar a || containsBadVar b
  BoolIf a b c -> containsBadVar a || containsBadVar b || containsBadVar c
  Natural -> false
  NaturalLit _ -> false
  NaturalFold -> false
  NaturalBuild -> false
  NaturalIsZero -> false
  NaturalEven -> false
  NaturalOdd -> false
  NaturalToInteger -> false
  NaturalShow -> false
  NaturalSubtract -> false
  NaturalPlus a b -> containsBadVar a || containsBadVar b
  NaturalTimes a b -> containsBadVar a || containsBadVar b
  Integer -> false
  IntegerLit _ -> false
  IntegerClamp -> false
  IntegerNegate -> false
  IntegerShow -> false
  IntegerToDouble -> false
  Double -> false
  DoubleLit _ -> false
  DoubleShow -> false
  Text -> false
  TextLit (Chunks pairs _) -> Array.any (\(Tuple _ e) -> containsBadVar e) pairs
  TextAppend a b -> containsBadVar a || containsBadVar b
  TextShow -> false
  TextReplace -> false
  List -> false
  ListLit ma xs -> maybeHasBad ma || Array.any containsBadVar xs
  ListAppend a b -> containsBadVar a || containsBadVar b
  ListBuild -> false
  ListFold -> false
  ListLength -> false
  ListHead -> false
  ListLast -> false
  ListIndexed -> false
  ListReverse -> false
  Optional -> false
  Some a -> containsBadVar a
  None -> false
  Record m -> Array.any (\(Tuple _ e) -> containsBadVar e) (Map.toUnfoldable m :: Array (Tuple String Expr))
  RecordLit m -> Array.any (\(Tuple _ e) -> containsBadVar e) (Map.toUnfoldable m :: Array (Tuple String Expr))
  Union m -> Array.any (\(Tuple _ me) -> maybeHasBad me) (Map.toUnfoldable m :: Array (Tuple String (Maybe Expr)))
  Combine _ a b -> containsBadVar a || containsBadVar b
  CombineTypes a b -> containsBadVar a || containsBadVar b
  Prefer a b -> containsBadVar a || containsBadVar b
  RecordCompletion a b -> containsBadVar a || containsBadVar b
  Merge a b mc -> containsBadVar a || containsBadVar b || maybeHasBad mc
  ToMap a mb -> containsBadVar a || maybeHasBad mb
  ShowConstructor a -> containsBadVar a
  Field a _ -> containsBadVar a
  ProjectByFields a _ -> containsBadVar a
  ProjectByType a b -> containsBadVar a || containsBadVar b
  Assert a -> containsBadVar a
  Equivalent a b -> containsBadVar a || containsBadVar b
  With a _ b -> containsBadVar a || containsBadVar b
  ImportAlt a b -> containsBadVar a || containsBadVar b
  where
  maybeHasBad Nothing = false
  maybeHasBad (Just e) = containsBadVar e

checkMergeHandlers
  :: Ctx
  -> Names
  -> Array (Tuple String (Maybe Val))
  -> Map String Val
  -> Maybe Val
  -> Either TypeError (Maybe Val)
checkMergeHandlers ctx names entries handlers acc0 = go 0 acc0 (Array.length entries)
  where
  go i acc len
    | i >= len = pure acc
    | otherwise = case Array.index entries i of
        Nothing -> pure acc
        Just (Tuple altName mPayload) -> case Map.lookup altName handlers of
          Nothing -> die ("Missing handler for `" <> altName <> "`")
          Just hType -> do
            outType <- case mPayload of
              Nothing -> pure hType
              Just payloadT -> case toVHPi hType of
                Nothing -> die ("Handler `" <> altName <> "` must be a function")
                Just { name: x, dom, cod } ->
                  if conv ctx.values dom payloadT then do
                    let outVal = cod (freshVar ctx x)
                    let outExpr = quote names outVal
                    if containsBadVar outExpr then
                      die ("Handler `" <> altName <> "` output type depends on its input")
                    else
                      pure outVal
                  else
                    die ("Handler `" <> altName <> "` input type mismatch")
            case acc of
              Nothing -> go (i + 1) (Just outType) len
              Just prev ->
                if conv ctx.values prev outType then
                  go (i + 1) acc len
                else
                  die ("Handler `" <> altName <> "` output type disagrees with other handlers")

checkAllSameVal :: Ctx -> Val -> Array (Tuple String Val) -> Either TypeError Unit
checkAllSameVal ctx expected entries = go 0 (Array.length entries)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index entries i of
        Nothing -> pure unit
        Just (Tuple _ v) ->
          if conv ctx.values expected v then go (i + 1) len
          else die "`toMap` requires a homogeneous record"

checkUniqueLabels :: Array String -> Either TypeError Unit
checkUniqueLabels ks = go 0 Set.empty (Array.length ks)
  where
  go i seen len
    | i >= len = pure unit
    | otherwise = case Array.index ks i of
        Nothing -> pure unit
        Just k ->
          if Set.member k seen then
            die ("Duplicate projection label `" <> k <> "`")
          else
            go (i + 1) (Set.insert k seen) len

projectFieldsMap :: Map String Val -> Array String -> Either TypeError (Map String Val)
projectFieldsMap m ks = go 0 Map.empty (Array.length ks)
  where
  go i acc len
    | i >= len = pure acc
    | otherwise = case Array.index ks i of
        Nothing -> pure acc
        Just k -> case Map.lookup k m of
          Nothing -> die ("Missing projected field `" <> k <> "`")
          Just v -> go (i + 1) (Map.insert k v acc) len

checkProjectedTypes :: Ctx -> Map String Val -> Array (Tuple String Val) -> Either TypeError Unit
checkProjectedTypes ctx actual expectedEntries = go 0 (Array.length expectedEntries)
  where
  go i len
    | i >= len = pure unit
    | otherwise = case Array.index expectedEntries i of
        Nothing -> pure unit
        Just (Tuple k expT) -> case Map.lookup k actual of
          Nothing -> die ("Missing projected field `" <> k <> "`")
          Just actT ->
            if conv ctx.values actT expT then go (i + 1) len
            else die ("Projected field `" <> k <> "` type mismatch")

checkWith :: Ctx -> Val -> Array WithComponent -> Expr -> Either TypeError Val
checkWith ctx tE ks v = case Array.uncons ks of
  Nothing -> die "Empty `with` path"
  Just { head: k0, tail: rest } -> case tE of
    VRecord m -> case k0 of
      WithLabel k ->
        if Array.null rest then do
          tV <- infer ctx v
          pure (VRecord (Map.insert k tV m))
        else do
          let innerT = case Map.lookup k m of
                Just t -> t
                Nothing -> VRecord Map.empty
          tV <- checkWith ctx innerT rest v
          pure (VRecord (Map.insert k tV m))
      WithQuestion -> die "Cannot use `?` in `with` on a record"
    VOptional o -> case k0 of
      WithQuestion ->
        if Array.null rest then do
          tV <- infer ctx v
          if conv ctx.values o tV then pure (VOptional o)
          else die "`with ?` value type mismatch"
        else do
          tV <- checkWith ctx o rest v
          if conv ctx.values o tV then pure (VOptional o)
          else die "`with ?` nested value type mismatch"
      WithLabel k -> die ("Cannot use label `" <> k <> "` in `with` on an Optional")
    _ -> die "`with` requires a record or Optional"
