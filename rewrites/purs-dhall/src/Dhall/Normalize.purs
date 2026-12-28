-- | Normalization by Evaluation (NbE) engine matching `dhall-haskell`'s
-- | `Dhall.Eval` (closure-based evaluation, eta-aware conversion checking,
-- | capture-avoiding readback/quoting, and canonical alpha-normalization).
module Dhall.Normalize
  ( Environment(..)
  , Names(..)
  , Closure(..)
  , VChunks(..)
  , HLamInfo(..)
  , Val(..)
  , arrow
  , envNames
  , countNames
  , countEnvironment
  , toVHPi
  , instantiate
  , eval
  , vApp
  , quote
  , conv
  , normalize
  , alphaNormalize
  , judgmentallyEqual
  , textShow
  , doubleShow
  ) where

import Prelude

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.Int.Bits ((.&.), zshr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodePoints as SCP
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Dhall.BigNat
  ( DhallInt
  , Nat(..)
  , intClamp
  , intFromNat
  , intNegate
  , intShow
  , intToDouble
  , natAdd
  , natIsEven
  , natIsOdd
  , natIsZero
  , natMul
  , natShow
  , natSubClamp
  , oneNat
  , zeroNat
  )
import Dhall.Syntax
  ( Chunks(..)
  , Const
  , DhallDouble(..)
  , Expr(..)
  , Var(..)
  , WithComponent(..)
  , isNaN'
  , isNegZero
  )

data Environment
  = Empty
  | Skip Environment String
  | Extend Environment String Val

data Names
  = EmptyNames
  | Bind Names String

data Closure = Closure String Environment Expr

data VChunks = VChunks (Array (Tuple String Val)) String

vChunksAppend :: VChunks -> VChunks -> VChunks
vChunksAppend (VChunks xysL zL) (VChunks xysR zR) =
  case Array.uncons xysR of
    Nothing -> VChunks xysL (zL <> zR)
    Just { head: Tuple x y, tail } ->
      VChunks (xysL <> Array.cons (Tuple (zL <> x) y) tail) zR

data HLamInfo
  = Prim
  | Typed String Val
  | NaturalSubtractZero
  | TextReplaceEmpty
  | TextReplaceEmptyArg Val

data Val
  = VConst Const
  | VVar String Int
  | VPrimVar
  | VApp Val Val
  | VLam Val Closure
  | VHLam HLamInfo (Val -> Val)
  | VPi Val Closure
  | VHPi String Val (Val -> Val)
  -- Bool
  | VBool
  | VBoolLit Boolean
  | VBoolAnd Val Val
  | VBoolOr Val Val
  | VBoolEQ Val Val
  | VBoolNE Val Val
  | VBoolIf Val Val Val
  -- Natural
  | VNatural
  | VNaturalLit Nat
  | VNaturalFold Val Val Val Val
  | VNaturalBuild Val
  | VNaturalIsZero Val
  | VNaturalEven Val
  | VNaturalOdd Val
  | VNaturalToInteger Val
  | VNaturalShow Val
  | VNaturalSubtract Val Val
  | VNaturalPlus Val Val
  | VNaturalTimes Val Val
  -- Integer
  | VInteger
  | VIntegerLit DhallInt
  | VIntegerClamp Val
  | VIntegerNegate Val
  | VIntegerShow Val
  | VIntegerToDouble Val
  -- Double
  | VDouble
  | VDoubleLit DhallDouble
  | VDoubleShow Val
  -- Text
  | VText
  | VTextLit VChunks
  | VTextAppend Val Val
  | VTextShow Val
  | VTextReplace Val Val Val
  -- List
  | VList Val
  | VListLit (Maybe Val) (Array Val)
  | VListAppend Val Val
  | VListBuild Val Val
  | VListFold Val Val Val Val Val
  | VListLength Val Val
  | VListHead Val Val
  | VListLast Val Val
  | VListIndexed Val Val
  | VListReverse Val Val
  -- Optional
  | VOptional Val
  | VSome Val
  | VNone Val
  -- Records & Unions
  | VRecord (Map String Val)
  | VRecordLit (Map String Val)
  | VUnion (Map String (Maybe Val))
  | VCombine (Maybe String) Val Val
  | VCombineTypes Val Val
  | VPrefer Val Val
  | VMerge Val Val (Maybe Val)
  | VToMap Val (Maybe Val)
  | VShowConstructor Val
  | VField Val String
  | VInject (Map String (Maybe Val)) String (Maybe Val)
  | VProjectByFields Val (Set String)
  | VProjectByType Val Val
  | VAssert Val
  | VEquivalent Val Val
  | VWith Val (Array WithComponent) Val

vPrim :: (Val -> Val) -> Val
vPrim f = VHLam Prim f

arrow :: Val -> Val -> Val
arrow a b = VHPi "_" a (\_ -> b)

toVHPi :: Val -> Maybe { name :: String, dom :: Val, cod :: Val -> Val }
toVHPi (VPi a b@(Closure x _ _)) = Just { name: x, dom: a, cod: instantiate b }
toVHPi (VHPi x a b) = Just { name: x, dom: a, cod: b }
toVHPi _ = Nothing

envNames :: Environment -> Names
envNames Empty = EmptyNames
envNames (Skip env x) = Bind (envNames env) x
envNames (Extend env x _) = Bind (envNames env) x

countNames :: String -> Names -> Int
countNames x = go 0
  where
  go acc EmptyNames = acc
  go acc (Bind env x') = go (if x == x' then acc + 1 else acc) env

countEnvironment :: String -> Environment -> Int
countEnvironment x = go 0
  where
  go acc Empty = acc
  go acc (Skip env x') = go (if x == x' then acc + 1 else acc) env
  go acc (Extend env x' _) = go (if x == x' then acc + 1 else acc) env

instantiate :: Closure -> Val -> Val
instantiate (Closure x env body) u = eval (Extend env x u) body

vVar :: Environment -> Var -> Val
vVar env0 (V x i0) = go env0 i0
  where
  go (Extend env x' v) i
    | x == x' = if i == 0 then v else go env (i - 1)
    | otherwise = go env i
  go (Skip env x') i
    | x == x' = if i == 0 then VVar x (countEnvironment x env) else go env (i - 1)
    | otherwise = go env i
  go Empty i = VVar x (negate i - 1)

vApp :: Val -> Val -> Val
vApp t u = case t of
  VLam _ cl -> instantiate cl u
  VHLam _ f -> f u
  _ -> VApp t u

vPrefer :: Environment -> Val -> Val -> Val
vPrefer env t u = case t, u of
  VRecordLit m, u' | Map.isEmpty m -> u'
  t', VRecordLit m | Map.isEmpty m -> t'
  VRecordLit m, VRecordLit m' -> VRecordLit (Map.union m' m)
  t', u' | conv env t' u' -> t'
  t', u' -> VPrefer t' u'

vCombine :: Maybe String -> Val -> Val -> Val
vCombine mk t u = case t, u of
  VRecordLit m, u' | Map.isEmpty m -> u'
  t', VRecordLit m | Map.isEmpty m -> t'
  VRecordLit m, VRecordLit m' -> VRecordLit (Map.unionWith (vCombine Nothing) m m')
  t', u' -> VCombine mk t' u'

vCombineTypes :: Val -> Val -> Val
vCombineTypes t u = case t, u of
  VRecord m, u' | Map.isEmpty m -> u'
  t', VRecord m | Map.isEmpty m -> t'
  VRecord m, VRecord m' -> VRecord (Map.unionWith vCombineTypes m m')
  t', u' -> VCombineTypes t' u'

vListAppend :: Val -> Val -> Val
vListAppend t u = case t, u of
  VListLit _ xs, u' | Array.null xs -> u'
  t', VListLit _ ys | Array.null ys -> t'
  VListLit t' xs, VListLit _ ys -> VListLit t' (xs <> ys)
  t', u' -> VListAppend t' u'

vNaturalPlus :: Val -> Val -> Val
vNaturalPlus t u = case t, u of
  VNaturalLit n, u' | natIsZero n -> u'
  t', VNaturalLit n | natIsZero n -> t'
  VNaturalLit m, VNaturalLit n -> VNaturalLit (natAdd m n)
  t', u' -> VNaturalPlus t' u'

vField :: Val -> String -> Val
vField t0 k = go t0
  where
  go = case _ of
    VUnion m -> case Map.lookup k m of
      Just (Just _) -> vPrim (\u -> VInject m k (Just u))
      Just Nothing -> VInject m k Nothing
      Nothing -> VField (VUnion m) k
    VRecordLit m -> case Map.lookup k m of
      Just v -> v
      Nothing -> VField (VRecordLit m) k
    VProjectByFields t _ -> go t
    VProjectByType t _ -> go t
    VPrefer (VRecordLit m) r -> case Map.lookup k m of
      Just v -> VField (VPrefer (VRecordLit (Map.singleton k v)) r) k
      Nothing -> go r
    VPrefer l (VRecordLit m) -> case Map.lookup k m of
      Just v -> v
      Nothing -> go l
    VCombine mk (VRecordLit m) r -> case Map.lookup k m of
      Just v -> VField (VCombine mk (VRecordLit (Map.singleton k v)) r) k
      Nothing -> go r
    VCombine mk l (VRecordLit m) -> case Map.lookup k m of
      Just v -> VField (VCombine mk l (VRecordLit (Map.singleton k v))) k
      Nothing -> go l
    t -> VField t k

restrictMapKeys :: forall v. Set String -> Map String v -> Map String v
restrictMapKeys ks m =
  Map.filterWithKey (\k _ -> Set.member k ks) m

vProjectByFields :: Environment -> Val -> Set String -> Val
vProjectByFields env t ks
  | Set.isEmpty ks = VRecordLit Map.empty
  | otherwise = case t of
      VRecordLit kvs ->
        VRecordLit (restrictMapKeys ks kvs)
      VProjectByFields t' _ ->
        vProjectByFields env t' ks
      VProjectByType t' _ ->
        vProjectByFields env t' ks
      VPrefer l (VRecordLit kvs) ->
        let
          kvs' = restrictMapKeys ks kvs
          ks' = Set.difference ks (Map.keys kvs')
        in
          vPrefer env (vProjectByFields env l ks') (VRecordLit kvs')
      t' ->
        VProjectByFields t' ks

vWith :: Val -> Array WithComponent -> Val -> Val
vWith e0 ks v = case Array.uncons ks of
  Nothing -> v
  Just { head: k0, tail: rest } -> case e0, k0 of
    VRecordLit kvs, WithLabel k ->
      if Array.null rest then
        VRecordLit (Map.insert k v kvs)
      else
        let
          e1 = case Map.lookup k kvs of
            Nothing -> VRecordLit Map.empty
            Just inner -> inner
          e2 = vWith e1 rest v
        in
          VRecordLit (Map.insert k e2 kvs)
    VNone t, WithQuestion -> VNone t
    VSome inner, WithQuestion ->
      if Array.null rest then VSome v
      else VSome (vWith inner rest v)
    _, _ -> VWith e0 ks v

vTextReplace :: String -> Val -> String -> VChunks
vTextReplace needle replacement haystack = go haystack
  where
  nLen = SCU.length needle
  pat = String.Pattern needle

  go t = case String.indexOf pat t of
    Nothing -> VChunks [] t
    Just idx ->
      let
        prefix = SCU.take idx t
        remainder = SCU.drop (idx + nLen) t
        rest = go remainder
      in
        case replacement of
          VTextLit repChunks ->
            vChunksAppend (VChunks [] prefix) (vChunksAppend repChunks rest)
          _ ->
            vChunksAppend (VChunks [ Tuple prefix replacement ] "") rest

-- | Exact match with `Dhall.Eval.textShow`.
textShow :: String -> String
textShow s = "\"" <> go 0 (Array.length cps) "" <> "\""
  where
  cps = SCP.toCodePointArray s

  go i len acc
    | i >= len = acc
    | otherwise = case Array.index cps i of
        Nothing -> go (i + 1) len acc
        Just cp -> go (i + 1) len (acc <> escapeCp cp)

  escapeCp cp =
    let n = fromEnum cp
    in case n of
      0x22 -> "\\\""
      0x24 -> "\\u0024"
      0x5C -> "\\\\"
      0x08 -> "\\b"
      0x0A -> "\\n"
      0x0D -> "\\r"
      0x09 -> "\\t"
      0x0C -> "\\f"
      _ | n <= 0x1F -> "\\u00" <> hexByte n
        | otherwise -> SCP.singleton cp

  hexByte b =
    SCU.singleton (hexNibble ((zshr b 4) .&. 15))
      <> SCU.singleton (hexNibble (b .&. 15))

  hexNibble n = case n of
    0 -> '0'
    1 -> '1'
    2 -> '2'
    3 -> '3'
    4 -> '4'
    5 -> '5'
    6 -> '6'
    7 -> '7'
    8 -> '8'
    9 -> '9'
    10 -> 'a'
    11 -> 'b'
    12 -> 'c'
    13 -> 'd'
    14 -> 'e'
    _ -> 'f'

-- | Format a `Double` consistently with Haskell `show :: Double -> String`.
doubleShow :: Number -> String
doubleShow d
  | isNaN' d = "NaN"
  | d == Number.infinity = "Infinity"
  | d == negate Number.infinity = "-Infinity"
  | d == 0.0 = if isNegZero d then "-0.0" else "0.0"
  | otherwise =
      let s = show d
      in
        if String.contains (String.Pattern ".") s
          || String.contains (String.Pattern "e") s
          || String.contains (String.Pattern "E") s
        then s
        else s <> ".0"

isPrimVar :: Val -> Boolean
isPrimVar VPrimVar = true
isPrimVar _ = false

-- | Evaluate an `Expr` into a semantic `Val` in the given `Environment`.
eval :: Environment -> Expr -> Val
eval env expr = case expr of
  Const k -> VConst k
  Var v -> vVar env v
  Lam x a t -> VLam (eval env a) (Closure x env t)
  Pi x a b -> VPi (eval env a) (Closure x env b)
  App t u -> vApp (eval env t) (eval env u)
  Let x _ a b ->
    let v = eval env a
    in eval (Extend env x v) b
  Annot t _ -> eval env t

  Bool -> VBool
  BoolLit b -> VBoolLit b
  BoolAnd t u -> case eval env t, eval env u of
    VBoolLit true, u' -> u'
    VBoolLit false, _ -> VBoolLit false
    t', VBoolLit true -> t'
    _, VBoolLit false -> VBoolLit false
    t', u' | conv env t' u' -> t'
    t', u' -> VBoolAnd t' u'
  BoolOr t u -> case eval env t, eval env u of
    VBoolLit false, u' -> u'
    VBoolLit true, _ -> VBoolLit true
    t', VBoolLit false -> t'
    _, VBoolLit true -> VBoolLit true
    t', u' | conv env t' u' -> t'
    t', u' -> VBoolOr t' u'
  BoolEQ t u -> case eval env t, eval env u of
    VBoolLit true, u' -> u'
    t', VBoolLit true -> t'
    t', u' | conv env t' u' -> VBoolLit true
    t', u' -> VBoolEQ t' u'
  BoolNE t u -> case eval env t, eval env u of
    VBoolLit false, u' -> u'
    t', VBoolLit false -> t'
    t', u' | conv env t' u' -> VBoolLit false
    t', u' -> VBoolNE t' u'
  BoolIf b t f -> case eval env b, eval env t, eval env f of
    VBoolLit true, t', _ -> t'
    VBoolLit false, _, f' -> f'
    b', VBoolLit true, VBoolLit false -> b'
    _, t', f' | conv env t' f' -> t'
    b', t', f' -> VBoolIf b' t' f'

  Natural -> VNatural
  NaturalLit n -> VNaturalLit n
  NaturalFold ->
    vPrim \n ->
    vPrim \natural ->
    vPrim \succ ->
    vPrim \zero ->
      let inert = VNaturalFold n natural succ zero
      in
        if isPrimVar zero || isPrimVar succ || isPrimVar natural then inert
        else case n of
          VNaturalLit (NatSmall k) -> foldSmall env succ zero k
          VNaturalLit nBig -> foldBig env succ zero nBig
          _ -> inert
  NaturalBuild ->
    vPrim \t -> case t of
      VPrimVar -> VNaturalBuild VPrimVar
      _ ->
        vApp
          (vApp
            (vApp t VNatural)
            (VHLam (Typed "n" VNatural) (\n -> vNaturalPlus n (VNaturalLit oneNat))))
          (VNaturalLit zeroNat)
  NaturalIsZero -> vPrim \n -> case n of
    VNaturalLit k -> VBoolLit (natIsZero k)
    _ -> VNaturalIsZero n
  NaturalEven -> vPrim \n -> case n of
    VNaturalLit k -> VBoolLit (natIsEven k)
    _ -> VNaturalEven n
  NaturalOdd -> vPrim \n -> case n of
    VNaturalLit k -> VBoolLit (natIsOdd k)
    _ -> VNaturalOdd n
  NaturalToInteger -> vPrim \n -> case n of
    VNaturalLit k -> VIntegerLit (intFromNat k)
    _ -> VNaturalToInteger n
  NaturalShow -> vPrim \n -> case n of
    VNaturalLit k -> VTextLit (VChunks [] (natShow k))
    _ -> VNaturalShow n
  NaturalSubtract -> vPrim \x -> case x of
    VNaturalLit n | natIsZero n ->
      VHLam NaturalSubtractZero identity
    VNaturalLit m ->
      vPrim \y -> case y of
        VNaturalLit n -> VNaturalLit (natSubClamp m n)
        _ -> VNaturalSubtract x y
    _ ->
      vPrim \y -> case y of
        VNaturalLit n | natIsZero n -> VNaturalLit zeroNat
        _ | conv env x y -> VNaturalLit zeroNat
        _ -> VNaturalSubtract x y
  NaturalPlus t u -> vNaturalPlus (eval env t) (eval env u)
  NaturalTimes t u -> case eval env t, eval env u of
    VNaturalLit m, u' | m == oneNat -> u'
    t', VNaturalLit n | n == oneNat -> t'
    VNaturalLit m, _ | natIsZero m -> VNaturalLit zeroNat
    _, VNaturalLit n | natIsZero n -> VNaturalLit zeroNat
    VNaturalLit m, VNaturalLit n -> VNaturalLit (natMul m n)
    t', u' -> VNaturalTimes t' u'

  Integer -> VInteger
  IntegerLit n -> VIntegerLit n
  IntegerClamp -> vPrim \n -> case n of
    VIntegerLit k -> VNaturalLit (intClamp k)
    _ -> VIntegerClamp n
  IntegerNegate -> vPrim \n -> case n of
    VIntegerLit k -> VIntegerLit (intNegate k)
    _ -> VIntegerNegate n
  IntegerShow -> vPrim \n -> case n of
    VIntegerLit k -> VTextLit (VChunks [] (intShow k))
    _ -> VIntegerShow n
  IntegerToDouble -> vPrim \n -> case n of
    VIntegerLit k -> VDoubleLit (DhallDouble (intToDouble k))
    _ -> VIntegerToDouble n

  Double -> VDouble
  DoubleLit d -> VDoubleLit d
  DoubleShow -> vPrim \n -> case n of
    VDoubleLit (DhallDouble d) -> VTextLit (VChunks [] (doubleShow d))
    _ -> VDoubleShow n

  Text -> VText
  TextLit cs -> case evalChunks env cs of
    VChunks [ Tuple "" t ] "" -> t
    vcs -> VTextLit vcs
  TextAppend t u ->
    eval env (TextLit (Chunks [ Tuple "" t, Tuple "" u ] ""))
  TextShow -> vPrim \t -> case t of
    VTextLit (VChunks [] x) -> VTextLit (VChunks [] (textShow x))
    _ -> VTextShow t
  TextReplace ->
    vPrim \needle ->
      let
        isEmptyNeedle = case needle of
          VTextLit (VChunks [] "") -> true
          _ -> false
        info0 = if isEmptyNeedle then TextReplaceEmpty else Prim
      in
        VHLam info0 \replacement ->
          let info1 = if isEmptyNeedle then TextReplaceEmptyArg replacement else Prim
          in
            VHLam info1 \haystack ->
              case needle of
                VTextLit (VChunks [] "") -> haystack
                VTextLit (VChunks [] needleText) ->
                  case haystack of
                    VTextLit (VChunks [] haystackText) ->
                      case replacement of
                        VTextLit (VChunks [] repText) ->
                          VTextLit (VChunks [] (String.replaceAll (String.Pattern needleText) (String.Replacement repText) haystackText))
                        _ ->
                          VTextLit (vTextReplace needleText replacement haystackText)
                    _ -> VTextReplace needle replacement haystack
                _ -> VTextReplace needle replacement haystack

  List -> vPrim VList
  ListLit mt ts -> VListLit (map (eval env) mt) (map (eval env) ts)
  ListAppend t u -> vListAppend (eval env t) (eval env u)
  ListBuild ->
    vPrim \a ->
    vPrim \t -> case t of
      VPrimVar -> VListBuild a VPrimVar
      _ ->
        vApp
          (vApp
            (vApp t (VList a))
            (VHLam (Typed "a" a) \x ->
              VHLam (Typed "as" (VList a)) \as ->
                vListAppend (VListLit Nothing [ x ]) as))
          (VListLit (Just (VList a)) [])
  ListFold ->
    vPrim \a ->
    vPrim \as ->
    vPrim \list ->
    vPrim \cons ->
    vPrim \nil ->
      let inert = VListFold a as list cons nil
      in
        if isPrimVar nil || isPrimVar cons || isPrimVar list || isPrimVar a then inert
        else case as of
          VListLit _ xs ->
            foldRightVal cons nil xs
          _ -> inert
  ListLength ->
    vPrim \a ->
    vPrim \as -> case as of
      VListLit _ xs -> VNaturalLit (NatSmall (Array.length xs))
      _ -> VListLength a as
  ListHead ->
    vPrim \a ->
    vPrim \as -> case as of
      VListLit _ xs -> case Array.index xs 0 of
        Just y -> VSome y
        Nothing -> VNone a
      _ -> VListHead a as
  ListLast ->
    vPrim \a ->
    vPrim \as -> case as of
      VListLit _ xs ->
        let n = Array.length xs
        in case Array.index xs (n - 1) of
          Just y -> VSome y
          Nothing -> VNone a
      _ -> VListLast a as
  ListIndexed ->
    vPrim \a ->
    vPrim \as -> case as of
      VListLit _ xs ->
        if Array.null xs then
          let
            elemTyp = VRecord (Map.insert "index" VNatural (Map.singleton "value" a))
          in
            VListLit (Just (VList elemTyp)) []
        else
          let
            mkEntry i t =
              VRecordLit (Map.insert "index" (VNaturalLit (NatSmall i)) (Map.singleton "value" t))
          in
            VListLit Nothing (Array.mapWithIndex mkEntry xs)
      _ -> VListIndexed a as
  ListReverse ->
    vPrim \a ->
    vPrim \as -> case as of
      VListLit mt xs
        | Array.null xs -> VListLit mt xs
        | otherwise -> VListLit Nothing (Array.reverse xs)
      _ -> VListReverse a as

  Optional -> vPrim VOptional
  Some t -> VSome (eval env t)
  None -> vPrim VNone

  Record kts -> VRecord (map (eval env) kts)
  RecordLit kts -> VRecordLit (map (eval env) kts)
  Union kts -> VUnion (map (map (eval env)) kts)
  Combine mk t u -> vCombine mk (eval env t) (eval env u)
  CombineTypes t u -> vCombineTypes (eval env t) (eval env u)
  Prefer t u -> vPrefer env (eval env t) (eval env u)
  RecordCompletion t u ->
    eval env (Annot (Prefer (Field t "default") u) (Field t "Type"))
  Merge x y ma ->
    case eval env x, eval env y, map (eval env) ma of
      VRecordLit m, VInject _ k mt, _ -> case Map.lookup k m of
        Just f -> case mt of
          Nothing -> f
          Just arg -> vApp f arg
        Nothing -> VMerge (VRecordLit m) (VInject Map.empty k mt) (map (eval env) ma)
      VRecordLit m, VSome t, _ -> case Map.lookup "Some" m of
        Just f -> vApp f t
        Nothing -> VMerge (VRecordLit m) (VSome t) (map (eval env) ma)
      VRecordLit m, VNone a, _ -> case Map.lookup "None" m of
        Just t -> t
        Nothing -> VMerge (VRecordLit m) (VNone a) (map (eval env) ma)
      x', y', ma' -> VMerge x' y' ma'
  ToMap x ma ->
    case eval env x, map (eval env) ma of
      VRecordLit m, ma'@(Just _) | Map.isEmpty m ->
        VListLit ma' []
      VRecordLit m, _ ->
        let
          entries = (Map.toUnfoldable m :: Array (Tuple String Val))
          mkEntry (Tuple k v) =
            VRecordLit (Map.insert "mapKey" (VTextLit (VChunks [] k)) (Map.singleton "mapValue" v))
        in
          VListLit Nothing (map mkEntry entries)
      x', ma' -> VToMap x' ma'
  ShowConstructor x -> case eval env x of
    VInject m k _ | Map.member k m -> VTextLit (VChunks [] k)
    VSome _ -> VTextLit (VChunks [] "Some")
    VNone _ -> VTextLit (VChunks [] "None")
    x' -> VShowConstructor x'
  Field t k -> vField (eval env t) k
  ProjectByFields t ks ->
    vProjectByFields env (eval env t) (Set.fromFoldable ks)
  ProjectByType t e -> case eval env e of
    VRecord kts -> vProjectByFields env (eval env t) (Map.keys kts)
    e' -> VProjectByType (eval env t) e'
  Assert t -> VAssert (eval env t)
  Equivalent t u -> VEquivalent (eval env t) (eval env u)
  With e0 ks v -> vWith (eval env e0) ks (eval env v)
  ImportAlt t _ -> eval env t

foldSmall :: Environment -> Val -> Val -> Int -> Val
foldSmall env succ acc0 n0 = go acc0 n0
  where
  go acc n
    | n <= 0 = acc
    | otherwise =
        let next = vApp succ acc
        in if conv env next acc then acc else go next (n - 1)

foldBig :: Environment -> Val -> Val -> Nat -> Val
foldBig env succ acc0 n0 = go acc0 n0
  where
  go acc n
    | natIsZero n = acc
    | otherwise =
        let next = vApp succ acc
        in if conv env next acc then acc else go next (natSubClamp oneNat n)

foldRightVal :: Val -> Val -> Array Val -> Val
foldRightVal cons nil xs = go (Array.length xs - 1) nil
  where
  go i acc
    | i < 0 = acc
    | otherwise = case Array.index xs i of
        Nothing -> acc
        Just x -> go (i - 1) (vApp (vApp cons x) acc)

evalChunks :: Environment -> Chunks -> VChunks
evalChunks env (Chunks xys z) = go (Array.length xys - 1) (VChunks [] z)
  where
  go i acc
    | i < 0 = acc
    | otherwise = case Array.index xys i of
        Nothing -> acc
        Just (Tuple x t) ->
          let
            next = case eval env t of
              VTextLit vcs' -> vChunksAppend (VChunks [] x) (vChunksAppend vcs' acc)
              t' -> vChunksAppend (VChunks [ Tuple x t' ] "") acc
          in
            go (i - 1) next

-- Conversion checking (judgmental equality with eta-equivalence)

eqArrayBy :: forall a. (a -> a -> Boolean) -> Array a -> Array a -> Boolean
eqArrayBy f xs ys =
  let lx = Array.length xs
  in if lx /= Array.length ys then false else go 0 lx
  where
  go i n
    | i >= n = true
    | otherwise = case Array.index xs i, Array.index ys i of
        Just a, Just b -> if f a b then go (i + 1) n else false
        _, _ -> false

eqMapsBy :: forall v. (v -> v -> Boolean) -> Map String v -> Map String v -> Boolean
eqMapsBy f mL mR =
  Map.size mL == Map.size mR
    && eqArrayBy
      (\(Tuple kL vL) (Tuple kR vR) -> kL == kR && f vL vR)
      (Map.toUnfoldable mL :: Array (Tuple String v))
      (Map.toUnfoldable mR :: Array (Tuple String v))

eqMaybeBy :: forall a. (a -> a -> Boolean) -> Maybe a -> Maybe a -> Boolean
eqMaybeBy f (Just x) (Just y) = f x y
eqMaybeBy _ Nothing Nothing = true
eqMaybeBy _ _ _ = false

conv :: Environment -> Val -> Val -> Boolean
conv env t0 t0' = case t0, t0' of
  VConst k, VConst k' -> k == k'
  VVar x i, VVar x' i' -> x == x' && i == i'

  VLam _ cl@(Closure x _ _), VLam _ cl' ->
    let v = fresh env x
    in conv (Skip env x) (instantiate cl v) (instantiate cl' v)
  VLam _ cl@(Closure x _ _), VHLam _ f ->
    let v = fresh env x
    in conv (Skip env x) (instantiate cl v) (f v)
  VLam _ cl@(Closure x _ _), other ->
    let v = fresh env x
    in conv (Skip env x) (instantiate cl v) (vApp other v)
  VHLam _ f, VLam _ cl'@(Closure x _ _) ->
    let v = fresh env x
    in conv (Skip env x) (f v) (instantiate cl' v)
  VHLam _ f, VHLam _ f' ->
    let v = fresh env "x"
    in conv (Skip env "x") (f v) (f' v)
  VHLam _ f, other ->
    let v = fresh env "x"
    in conv (Skip env "x") (f v) (vApp other v)
  other, VLam _ cl'@(Closure x _ _) ->
    let v = fresh env x
    in conv (Skip env x) (vApp other v) (instantiate cl' v)
  other, VHLam _ f' ->
    let v = fresh env "x"
    in conv (Skip env "x") (vApp other v) (f' v)

  VApp t u, VApp t' u' -> conv env t t' && conv env u u'
  VPi a cl, VPi a' cl'@(Closure x _ _) ->
    let v = fresh env x
    in conv env a a' && conv (Skip env x) (instantiate cl v) (instantiate cl' v)
  VPi a cl, VHPi x a' f' ->
    let v = fresh env x
    in conv env a a' && conv (Skip env x) (instantiate cl v) (f' v)
  VHPi _ a f, VPi a' cl'@(Closure x _ _) ->
    let v = fresh env x
    in conv env a a' && conv (Skip env x) (f v) (instantiate cl' v)
  VHPi _ a f, VHPi x a' f' ->
    let v = fresh env x
    in conv env a a' && conv (Skip env x) (f v) (f' v)

  VBool, VBool -> true
  VBoolLit b, VBoolLit b' -> b == b'
  VBoolAnd t u, VBoolAnd t' u' -> conv env t t' && conv env u u'
  VBoolOr t u, VBoolOr t' u' -> conv env t t' && conv env u u'
  VBoolEQ t u, VBoolEQ t' u' -> conv env t t' && conv env u u'
  VBoolNE t u, VBoolNE t' u' -> conv env t t' && conv env u u'
  VBoolIf t u v, VBoolIf t' u' v' -> conv env t t' && conv env u u' && conv env v v'

  VNatural, VNatural -> true
  VNaturalLit n, VNaturalLit n' -> n == n'
  VNaturalFold t _ u v, VNaturalFold t' _ u' v' ->
    conv env t t' && conv env u u' && conv env v v'
  VNaturalBuild t, VNaturalBuild t' -> conv env t t'
  VNaturalIsZero t, VNaturalIsZero t' -> conv env t t'
  VNaturalEven t, VNaturalEven t' -> conv env t t'
  VNaturalOdd t, VNaturalOdd t' -> conv env t t'
  VNaturalToInteger t, VNaturalToInteger t' -> conv env t t'
  VNaturalShow t, VNaturalShow t' -> conv env t t'
  VNaturalSubtract x y, VNaturalSubtract x' y' -> conv env x x' && conv env y y'
  VNaturalPlus t u, VNaturalPlus t' u' -> conv env t t' && conv env u u'
  VNaturalTimes t u, VNaturalTimes t' u' -> conv env t t' && conv env u u'

  VInteger, VInteger -> true
  VIntegerLit t, VIntegerLit t' -> t == t'
  VIntegerClamp t, VIntegerClamp t' -> conv env t t'
  VIntegerNegate t, VIntegerNegate t' -> conv env t t'
  VIntegerShow t, VIntegerShow t' -> conv env t t'
  VIntegerToDouble t, VIntegerToDouble t' -> conv env t t'

  VDouble, VDouble -> true
  VDoubleLit n, VDoubleLit n' -> n == n'
  VDoubleShow t, VDoubleShow t' -> conv env t t'

  VText, VText -> true
  VTextLit (VChunks xys z), VTextLit (VChunks xys' z') ->
    z == z' && eqArrayBy (\(Tuple s a) (Tuple s' a') -> s == s' && conv env a a') xys xys'
  VTextAppend t u, VTextAppend t' u' -> conv env t t' && conv env u u'
  VTextShow t, VTextShow t' -> conv env t t'
  VTextReplace a b c, VTextReplace a' b' c' ->
    conv env a a' && conv env b b' && conv env c c'

  VList a, VList a' -> conv env a a'
  VListLit _ xs, VListLit _ xs' -> eqArrayBy (conv env) xs xs'
  VListAppend t u, VListAppend t' u' -> conv env t t' && conv env u u'
  VListBuild _ t, VListBuild _ t' -> conv env t t'
  VListLength a t, VListLength a' t' -> conv env a a' && conv env t t'
  VListHead _ t, VListHead _ t' -> conv env t t'
  VListLast _ t, VListLast _ t' -> conv env t t'
  VListIndexed _ t, VListIndexed _ t' -> conv env t t'
  VListReverse _ t, VListReverse _ t' -> conv env t t'
  VListFold a l _ t u, VListFold a' l' _ t' u' ->
    conv env a a' && conv env l l' && conv env t t' && conv env u u'

  VOptional a, VOptional a' -> conv env a a'
  VSome t, VSome t' -> conv env t t'
  VNone _, VNone _ -> true

  VRecord m, VRecord m' -> eqMapsBy (conv env) m m'
  VRecordLit m, VRecordLit m' -> eqMapsBy (conv env) m m'
  VUnion m, VUnion m' -> eqMapsBy (eqMaybeBy (conv env)) m m'
  VCombine _ t u, VCombine _ t' u' -> conv env t t' && conv env u u'
  VCombineTypes t u, VCombineTypes t' u' -> conv env t t' && conv env u u'
  VPrefer t u, VPrefer t' u' -> conv env t t' && conv env u u'
  VMerge t u _, VMerge t' u' _ -> conv env t t' && conv env u u'
  VToMap t _, VToMap t' _ -> conv env t t'
  VShowConstructor t, VShowConstructor t' -> conv env t t'
  VField t k, VField t' k' -> conv env t t' && k == k'
  VProjectByFields t ks, VProjectByFields t' ks' -> conv env t t' && ks == ks'
  VProjectByType t e, VProjectByType t' e' -> conv env t t' && conv env e e'
  VAssert t, VAssert t' -> conv env t t'
  VEquivalent t u, VEquivalent t' u' -> conv env t t' && conv env u u'
  VWith e ks v, VWith e' ks' v' -> conv env e e' && ks == ks' && conv env v v'
  VInject m k mt, VInject m' k' mt' ->
    eqMapsBy (eqMaybeBy (conv env)) m m' && k == k' && eqMaybeBy (conv env) mt mt'
  _, _ -> false
  where
  fresh e x = VVar x (countEnvironment x e)

judgmentallyEqual :: Expr -> Expr -> Boolean
judgmentallyEqual t u = conv Empty (eval Empty t) (eval Empty u)

-- Readback / Quoting from Val back to beta-normal Expr

quote :: Names -> Val -> Expr
quote env val = case val of
  VConst k -> Const k
  VVar x i -> Var (V x (countNames x env - i - 1))
  VApp t u -> qApp env (quote env t) u
  VLam a cl@(Closure x _ _) ->
    let v = VVar x (countNames x env)
    in Lam x (quote env a) (quote (Bind env x) (instantiate cl v))
  VHLam info f -> case info of
    Typed x a ->
      let v = VVar x (countNames x env)
      in Lam x (quote env a) (quote (Bind env x) (f v))
    Prim -> quote env (f VPrimVar)
    NaturalSubtractZero -> App NaturalSubtract (NaturalLit zeroNat)
    TextReplaceEmpty -> App TextReplace (TextLit (Chunks [] ""))
    TextReplaceEmptyArg rep -> App (App TextReplace (TextLit (Chunks [] ""))) (quote env rep)
  VPi a cl@(Closure x _ _) ->
    let v = VVar x (countNames x env)
    in Pi x (quote env a) (quote (Bind env x) (instantiate cl v))
  VHPi x a f ->
    let v = VVar x (countNames x env)
    in Pi x (quote env a) (quote (Bind env x) (f v))

  VBool -> Bool
  VBoolLit b -> BoolLit b
  VBoolAnd t u -> BoolAnd (quote env t) (quote env u)
  VBoolOr t u -> BoolOr (quote env t) (quote env u)
  VBoolEQ t u -> BoolEQ (quote env t) (quote env u)
  VBoolNE t u -> BoolNE (quote env t) (quote env u)
  VBoolIf t u v -> BoolIf (quote env t) (quote env u) (quote env v)

  VNatural -> Natural
  VNaturalLit n -> NaturalLit n
  VNaturalFold a t u v ->
    qApp env (qApp env (qApp env (qApp env NaturalFold a) t) u) v
  VNaturalBuild t -> qApp env NaturalBuild t
  VNaturalIsZero t -> qApp env NaturalIsZero t
  VNaturalEven t -> qApp env NaturalEven t
  VNaturalOdd t -> qApp env NaturalOdd t
  VNaturalToInteger t -> qApp env NaturalToInteger t
  VNaturalShow t -> qApp env NaturalShow t
  VNaturalSubtract x y -> qApp env (qApp env NaturalSubtract x) y
  VNaturalPlus t u -> NaturalPlus (quote env t) (quote env u)
  VNaturalTimes t u -> NaturalTimes (quote env t) (quote env u)

  VInteger -> Integer
  VIntegerLit n -> IntegerLit n
  VIntegerClamp t -> qApp env IntegerClamp t
  VIntegerNegate t -> qApp env IntegerNegate t
  VIntegerShow t -> qApp env IntegerShow t
  VIntegerToDouble t -> qApp env IntegerToDouble t

  VDouble -> Double
  VDoubleLit d -> DoubleLit d
  VDoubleShow t -> qApp env DoubleShow t

  VText -> Text
  VTextLit (VChunks xys z) ->
    TextLit (Chunks (map (\(Tuple s v) -> Tuple s (quote env v)) xys) z)
  VTextAppend t u -> TextAppend (quote env t) (quote env u)
  VTextShow t -> qApp env TextShow t
  VTextReplace a b c -> qApp env (qApp env (qApp env TextReplace a) b) c

  VList t -> qApp env List t
  VListLit ma ts -> ListLit (map (quote env) ma) (map (quote env) ts)
  VListAppend t u -> ListAppend (quote env t) (quote env u)
  VListBuild a t -> qApp env (qApp env ListBuild a) t
  VListFold a l t u v ->
    qApp env (qApp env (qApp env (qApp env (qApp env ListFold a) l) t) u) v
  VListLength a t -> qApp env (qApp env ListLength a) t
  VListHead a t -> qApp env (qApp env ListHead a) t
  VListLast a t -> qApp env (qApp env ListLast a) t
  VListIndexed a t -> qApp env (qApp env ListIndexed a) t
  VListReverse a t -> qApp env (qApp env ListReverse a) t

  VOptional a -> qApp env Optional a
  VSome t -> Some (quote env t)
  VNone t -> qApp env None t

  VRecord m -> Record (map (quote env) m)
  VRecordLit m -> RecordLit (map (quote env) m)
  VUnion m -> Union (map (map (quote env)) m)
  VCombine mk t u -> Combine mk (quote env t) (quote env u)
  VCombineTypes t u -> CombineTypes (quote env t) (quote env u)
  VPrefer t u -> Prefer (quote env t) (quote env u)
  VMerge t u ma -> Merge (quote env t) (quote env u) (map (quote env) ma)
  VToMap t ma -> ToMap (quote env t) (map (quote env) ma)
  VShowConstructor t -> ShowConstructor (quote env t)
  VField t k -> Field (quote env t) k
  VProjectByFields t ks ->
    ProjectByFields (quote env t) (Set.toUnfoldable ks :: Array String)
  VProjectByType t e -> ProjectByType (quote env t) (quote env e)
  VAssert t -> Assert (quote env t)
  VEquivalent t u -> Equivalent (quote env t) (quote env u)
  VWith e ks v -> With (quote env e) ks (quote env v)
  VInject m k Nothing -> Field (Union (map (map (quote env)) m)) k
  VInject m k (Just t) -> qApp env (Field (Union (map (map (quote env)) m)) k) t
  VPrimVar -> Var (V "_prim_bug" 0)

qApp :: Names -> Expr -> Val -> Expr
qApp _ t VPrimVar = t
qApp env t u = App t (quote env u)

-- | Beta-normalize an expression via NbE.
normalize :: Expr -> Expr
normalize e = quote EmptyNames (eval Empty e)

-- | Alpha-normalize an expression by renaming all bound variables to `"_"`
-- | with canonical De Bruijn indices, leaving free variables untouched.
alphaNormalize :: Expr -> Expr
alphaNormalize = goEnv EmptyNames
  where
  goVar e topX topI = go 0 e topI
    where
    go acc (Bind env x) i
      | x == topX = if i == 0 then Var (V "_" acc) else go (acc + 1) env (i - 1)
      | otherwise = go (acc + 1) env i
    go _ EmptyNames i = Var (V topX i)

  goEnv env expr = case expr of
    Const k -> Const k
    Var (V x i) -> goVar env x i
    Lam x t u -> Lam "_" (goEnv env t) (goEnv (Bind env x) u)
    Pi x a b -> Pi "_" (goEnv env a) (goEnv (Bind env x) b)
    App t u -> App (goEnv env t) (goEnv env u)
    Let x mA a b -> Let "_" (map (goEnv env) mA) (goEnv env a) (goEnv (Bind env x) b)
    Annot t u -> Annot (goEnv env t) (goEnv env u)
    Bool -> Bool
    BoolLit b -> BoolLit b
    BoolAnd t u -> BoolAnd (goEnv env t) (goEnv env u)
    BoolOr t u -> BoolOr (goEnv env t) (goEnv env u)
    BoolEQ t u -> BoolEQ (goEnv env t) (goEnv env u)
    BoolNE t u -> BoolNE (goEnv env t) (goEnv env u)
    BoolIf b t f -> BoolIf (goEnv env b) (goEnv env t) (goEnv env f)
    Natural -> Natural
    NaturalLit n -> NaturalLit n
    NaturalFold -> NaturalFold
    NaturalBuild -> NaturalBuild
    NaturalIsZero -> NaturalIsZero
    NaturalEven -> NaturalEven
    NaturalOdd -> NaturalOdd
    NaturalToInteger -> NaturalToInteger
    NaturalShow -> NaturalShow
    NaturalSubtract -> NaturalSubtract
    NaturalPlus t u -> NaturalPlus (goEnv env t) (goEnv env u)
    NaturalTimes t u -> NaturalTimes (goEnv env t) (goEnv env u)
    Integer -> Integer
    IntegerLit n -> IntegerLit n
    IntegerClamp -> IntegerClamp
    IntegerNegate -> IntegerNegate
    IntegerShow -> IntegerShow
    IntegerToDouble -> IntegerToDouble
    Double -> Double
    DoubleLit d -> DoubleLit d
    DoubleShow -> DoubleShow
    Text -> Text
    TextLit (Chunks pairs z) ->
      TextLit (Chunks (map (\(Tuple s e) -> Tuple s (goEnv env e)) pairs) z)
    TextAppend t u -> TextAppend (goEnv env t) (goEnv env u)
    TextShow -> TextShow
    TextReplace -> TextReplace
    List -> List
    ListLit ma ts -> ListLit (map (goEnv env) ma) (map (goEnv env) ts)
    ListAppend t u -> ListAppend (goEnv env t) (goEnv env u)
    ListBuild -> ListBuild
    ListFold -> ListFold
    ListLength -> ListLength
    ListHead -> ListHead
    ListLast -> ListLast
    ListIndexed -> ListIndexed
    ListReverse -> ListReverse
    Optional -> Optional
    Some t -> Some (goEnv env t)
    None -> None
    Record m -> Record (map (goEnv env) m)
    RecordLit m -> RecordLit (map (goEnv env) m)
    Union m -> Union (map (map (goEnv env)) m)
    Combine mk t u -> Combine mk (goEnv env t) (goEnv env u)
    CombineTypes t u -> CombineTypes (goEnv env t) (goEnv env u)
    Prefer t u -> Prefer (goEnv env t) (goEnv env u)
    RecordCompletion t u -> RecordCompletion (goEnv env t) (goEnv env u)
    Merge x y ma -> Merge (goEnv env x) (goEnv env y) (map (goEnv env) ma)
    ToMap x ma -> ToMap (goEnv env x) (map (goEnv env) ma)
    ShowConstructor x -> ShowConstructor (goEnv env x)
    Field t k -> Field (goEnv env t) k
    ProjectByFields t ks -> ProjectByFields (goEnv env t) ks
    ProjectByType t e -> ProjectByType (goEnv env t) (goEnv env e)
    Assert t -> Assert (goEnv env t)
    Equivalent t u -> Equivalent (goEnv env t) (goEnv env u)
    With e ks v -> With (goEnv env e) ks (goEnv env v)
    ImportAlt t u -> ImportAlt (goEnv env t) (goEnv env u)
