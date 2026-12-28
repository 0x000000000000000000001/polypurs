-- | Core Dhall Abstract Syntax Tree matching `dhall-lang` standard and
-- | `dhall-haskell` (`Dhall.Syntax.Expr`).
module Dhall.Syntax
  ( Const(..)
  , Var(..)
  , DhallDouble(..)
  , Chunks(..)
  , WithComponent(..)
  , Expr(..)
  , isNaN'
  , isNegZero
  , chunksEmpty
  , chunksFromText
  , chunksAppend
  , toDoubleQuoted
  , shift
  , unApply
  , multiLet
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Dhall.BigNat (DhallInt, Nat)

-- | Universe constants: `Type : Kind : Sort`.
data Const
  = Type
  | Kind
  | Sort

derive instance Eq Const
derive instance Ord Const

instance Show Const where
  show Type = "Type"
  show Kind = "Kind"
  show Sort = "Sort"

-- | Variable with name and De Bruijn index (`x@0`, `x@1`, ...).
data Var = V String Int

derive instance Eq Var
derive instance Ord Var

instance Show Var where
  show (V x 0) = x
  show (V x n) = x <> "@" <> show n

-- | Double wrapper with semantic equality matching Dhall's CBOR representation:
-- | `NaN == NaN` is true, and `-0.0` is distinct from `+0.0`.
newtype DhallDouble = DhallDouble Number

isNaN' :: Number -> Boolean
isNaN' x = Number.isNaN x

isNegZero :: Number -> Boolean
isNegZero x = x == 0.0 && (1.0 / x) < 0.0

instance Eq DhallDouble where
  eq (DhallDouble a) (DhallDouble b)
    | isNaN' a && isNaN' b = true
    | a == 0.0 && b == 0.0 = isNegZero a == isNegZero b
    | otherwise = a == b

instance Show DhallDouble where
  show (DhallDouble n) = show n

-- | Interpolated text chunks: `Chunks [(t1, e1), (t2, e2)] t3` represents
-- | `"t1${e1}t2${e2}t3"`.
data Chunks = Chunks (Array (Tuple String Expr)) String

derive instance Eq Chunks

chunksEmpty :: Chunks
chunksEmpty = Chunks [] ""

chunksFromText :: String -> Chunks
chunksFromText s = Chunks [] s

chunksAppend :: Chunks -> Chunks -> Chunks
chunksAppend (Chunks xysL zL) (Chunks xysR zR) =
  case Array.uncons xysR of
    Nothing -> Chunks xysL (zL <> zR)
    Just { head: Tuple x y, tail } ->
      Chunks (xysL <> Array.cons (Tuple (zL <> x) y) tail) zR

instance Semigroup Chunks where
  append = chunksAppend

instance Monoid Chunks where
  mempty = chunksEmpty

-- | Path component for `with` record/Optional updates.
data WithComponent
  = WithLabel String
  | WithQuestion

derive instance Eq WithComponent
derive instance Ord WithComponent

-- | Core Dhall expression AST.
data Expr
  = Const Const
  | Var Var
  | Lam String Expr Expr
  | Pi String Expr Expr
  | App Expr Expr
  | Let String (Maybe Expr) Expr Expr
  | Annot Expr Expr
  -- Bool
  | Bool
  | BoolLit Boolean
  | BoolAnd Expr Expr
  | BoolOr Expr Expr
  | BoolEQ Expr Expr
  | BoolNE Expr Expr
  | BoolIf Expr Expr Expr
  -- Natural
  | Natural
  | NaturalLit Nat
  | NaturalFold
  | NaturalBuild
  | NaturalIsZero
  | NaturalEven
  | NaturalOdd
  | NaturalToInteger
  | NaturalShow
  | NaturalSubtract
  | NaturalPlus Expr Expr
  | NaturalTimes Expr Expr
  -- Integer
  | Integer
  | IntegerLit DhallInt
  | IntegerClamp
  | IntegerNegate
  | IntegerShow
  | IntegerToDouble
  -- Double
  | Double
  | DoubleLit DhallDouble
  | DoubleShow
  -- Text
  | Text
  | TextLit Chunks
  | TextAppend Expr Expr
  | TextShow
  | TextReplace
  -- List
  | List
  | ListLit (Maybe Expr) (Array Expr)
  | ListAppend Expr Expr
  | ListBuild
  | ListFold
  | ListLength
  | ListHead
  | ListLast
  | ListIndexed
  | ListReverse
  -- Optional
  | Optional
  | Some Expr
  | None
  -- Records & Unions
  | Record (Map String Expr)
  | RecordLit (Map String Expr)
  | Union (Map String (Maybe Expr))
  | Combine (Maybe String) Expr Expr
  | CombineTypes Expr Expr
  | Prefer Expr Expr
  | RecordCompletion Expr Expr
  | Merge Expr Expr (Maybe Expr)
  | ToMap Expr (Maybe Expr)
  | ShowConstructor Expr
  | Field Expr String
  | ProjectByFields Expr (Array String)
  | ProjectByType Expr Expr
  -- Assertions & Updates
  | Assert Expr
  | Equivalent Expr Expr
  | With Expr (Array WithComponent) Expr
  | ImportAlt Expr Expr

derive instance Eq Expr

-- | Flatten nested left-associated applications `App (App f a) b -> (f, [a, b])`.
unApply :: Expr -> { fn :: Expr, args :: Array Expr }
unApply expr =
  let res = go expr []
  in { fn: res.fn, args: Array.reverse res.revArgs }
  where
  go (App f a) acc = go f (Array.snoc acc a)
  go fn acc = { fn, revArgs: acc }

-- | Flatten chained `Let` bindings into a list of bindings + final body.
multiLet :: Expr -> { bindings :: Array { name :: String, typ :: Maybe Expr, val :: Expr }, body :: Expr }
multiLet expr = go expr []
  where
  go (Let x mt v b) acc = go b (Array.snoc acc { name: x, typ: mt, val: v })
  go body acc = { bindings: acc, body }

-- | De Bruijn index shifting matching `Dhall.Syntax.shift`.
shift :: Int -> Var -> Expr -> Expr
shift d v@(V x n) e = case e of
  Const k -> Const k
  Var (V x' n') ->
    let n'' = if x == x' && n <= n' then n' + d else n'
    in Var (V x' n'')
  Lam y t b ->
    let n' = if x == y then n + 1 else n
    in Lam y (shift d v t) (shift d (V x n') b)
  Pi y t b ->
    let n' = if x == y then n + 1 else n
    in Pi y (shift d v t) (shift d (V x n') b)
  App f a -> App (shift d v f) (shift d v a)
  Let y mt r b ->
    let n' = if x == y then n + 1 else n
    in Let y (map (shift d v) mt) (shift d v r) (shift d (V x n') b)
  Annot a b -> Annot (shift d v a) (shift d v b)
  Bool -> Bool
  BoolLit b -> BoolLit b
  BoolAnd a b -> BoolAnd (shift d v a) (shift d v b)
  BoolOr a b -> BoolOr (shift d v a) (shift d v b)
  BoolEQ a b -> BoolEQ (shift d v a) (shift d v b)
  BoolNE a b -> BoolNE (shift d v a) (shift d v b)
  BoolIf c t f -> BoolIf (shift d v c) (shift d v t) (shift d v f)
  Natural -> Natural
  NaturalLit k -> NaturalLit k
  NaturalFold -> NaturalFold
  NaturalBuild -> NaturalBuild
  NaturalIsZero -> NaturalIsZero
  NaturalEven -> NaturalEven
  NaturalOdd -> NaturalOdd
  NaturalToInteger -> NaturalToInteger
  NaturalShow -> NaturalShow
  NaturalSubtract -> NaturalSubtract
  NaturalPlus a b -> NaturalPlus (shift d v a) (shift d v b)
  NaturalTimes a b -> NaturalTimes (shift d v a) (shift d v b)
  Integer -> Integer
  IntegerLit k -> IntegerLit k
  IntegerClamp -> IntegerClamp
  IntegerNegate -> IntegerNegate
  IntegerShow -> IntegerShow
  IntegerToDouble -> IntegerToDouble
  Double -> Double
  DoubleLit k -> DoubleLit k
  DoubleShow -> DoubleShow
  Text -> Text
  TextLit (Chunks xys z) ->
    TextLit (Chunks (map (\(Tuple s sub) -> Tuple s (shift d v sub)) xys) z)
  TextAppend a b -> TextAppend (shift d v a) (shift d v b)
  TextShow -> TextShow
  TextReplace -> TextReplace
  List -> List
  ListLit mt xs -> ListLit (map (shift d v) mt) (map (shift d v) xs)
  ListAppend a b -> ListAppend (shift d v a) (shift d v b)
  ListBuild -> ListBuild
  ListFold -> ListFold
  ListLength -> ListLength
  ListHead -> ListHead
  ListLast -> ListLast
  ListIndexed -> ListIndexed
  ListReverse -> ListReverse
  Optional -> Optional
  Some a -> Some (shift d v a)
  None -> None
  Record m -> Record (map (shift d v) m)
  RecordLit m -> RecordLit (map (shift d v) m)
  Union m -> Union (map (map (shift d v)) m)
  Combine mk a b -> Combine mk (shift d v a) (shift d v b)
  CombineTypes a b -> CombineTypes (shift d v a) (shift d v b)
  Prefer a b -> Prefer (shift d v a) (shift d v b)
  RecordCompletion a b -> RecordCompletion (shift d v a) (shift d v b)
  Merge a b mt -> Merge (shift d v a) (shift d v b) (map (shift d v) mt)
  ToMap a mt -> ToMap (shift d v a) (map (shift d v) mt)
  ShowConstructor a -> ShowConstructor (shift d v a)
  Field a k -> Field (shift d v a) k
  ProjectByFields a ks -> ProjectByFields (shift d v a) ks
  ProjectByType a t -> ProjectByType (shift d v a) (shift d v t)
  Assert a -> Assert (shift d v a)
  Equivalent a b -> Equivalent (shift d v a) (shift d v b)
  With a ks b -> With (shift d v a) ks (shift d v b)
  ImportAlt a b -> ImportAlt (shift d v a) (shift d v b)

-- | Convert a single-quoted multiline `Chunks` literal to the equivalent
-- | double-quoted `Chunks` literal by stripping the longest shared leading
-- | whitespace prefix (exact match with `Dhall.Syntax.Chunks.toDoubleQuoted`).
toDoubleQuoted :: Chunks -> Chunks
toDoubleQuoted literal =
  let
    ls = linesLiteral literal
    prefix = longestSharedWhitespacePrefix ls
    indent = SCU.length prefix
  in
    unlinesLiteral (map (dropLiteral indent) ls)

linesLiteral :: Chunks -> Array Chunks
linesLiteral (Chunks pairs suffix) = go 0
  where
  len = Array.length pairs

  go i
    | i >= len = map chunksFromText (splitLines suffix)
    | otherwise = case Array.index pairs i of
        Nothing -> [ chunksFromText suffix ]
        Just (Tuple pref expr) ->
          let
            parts = splitLines pref
            pLen = Array.length parts
            initParts = if pLen <= 1 then [] else Array.slice 0 (pLen - 1) parts
            lastPart = case Array.index parts (pLen - 1) of
              Just s -> s
              Nothing -> ""
            rest = go (i + 1)
          in
            case Array.uncons rest of
              Nothing ->
                map chunksFromText initParts <> [ Chunks [ Tuple lastPart expr ] "" ]
              Just { head: Chunks rPairs rSuf, tail: rTail } ->
                map chunksFromText initParts
                  <> Array.cons (Chunks (Array.cons (Tuple lastPart expr) rPairs) rSuf) rTail

splitLines :: String -> Array String
splitLines s =
  let arr = String.split (String.Pattern "\n") s
  in if Array.null arr then [ "" ] else arr

unlinesLiteral :: Array Chunks -> Chunks
unlinesLiteral xs = case Array.uncons xs of
  Nothing -> chunksEmpty
  Just { head, tail } ->
    go 0 head (Array.length tail) tail
  where
  go i acc len arr
    | i >= len = acc
    | otherwise = case Array.index arr i of
        Nothing -> acc
        Just c -> go (i + 1) (acc <> chunksFromText "\n" <> c) len arr

emptyLine :: Chunks -> Boolean
emptyLine (Chunks pairs s)
  | Array.null pairs && (s == "" || s == "\r") = true
  | otherwise = false

leadingSpaces :: Chunks -> String
leadingSpaces (Chunks pairs s) =
  let
    firstText = case Array.index pairs 0 of
      Just (Tuple pref _) -> pref
      Nothing -> s
  in
    takeWhileSpace firstText
  where
  takeWhileSpace str =
    let
      n = SCU.length str
      go i
        | i >= n = n
        | otherwise = case SCU.charAt i str of
            Just ' ' -> go (i + 1)
            Just '\t' -> go (i + 1)
            _ -> i
    in
      SCU.take (go 0) str

commonPrefix :: String -> String -> String
commonPrefix a b =
  let
    la = SCU.length a
    lb = SCU.length b
    lim = if la < lb then la else lb
    go i
      | i >= lim = lim
      | SCU.charAt i a == SCU.charAt i b = go (i + 1)
      | otherwise = i
  in
    SCU.take (go 0) a

longestSharedWhitespacePrefix :: Array Chunks -> String
longestSharedWhitespacePrefix ls =
  let
    n = Array.length ls
  in
    if n == 0 then ""
    else
      let
        initLs = Array.filter (not <<< emptyLine) (Array.slice 0 (n - 1) ls)
        lastL = case Array.index ls (n - 1) of
          Just c -> [ c ]
          Nothing -> []
        filtered = initLs <> lastL
        spaces = map leadingSpaces filtered
      in
        case Array.uncons spaces of
          Nothing -> ""
          Just { head, tail } ->
            go 0 head (Array.length tail) tail
  where
  go i acc len arr
    | i >= len = acc
    | otherwise = case Array.index arr i of
        Nothing -> acc
        Just s -> go (i + 1) (commonPrefix acc s) len arr

dropLiteral :: Int -> Chunks -> Chunks
dropLiteral n (Chunks pairs s) =
  case Array.uncons pairs of
    Nothing -> Chunks [] (SCU.drop n s)
    Just { head: Tuple pref expr, tail } ->
      Chunks (Array.cons (Tuple (SCU.drop n pref) expr) tail) s
