-- | Canonical pretty-printer for Dhall expressions (valid round-trippable
-- | Dhall ASCII syntax matching `dhall-lang` formatting conventions).
module Dhall.Pretty
  ( pretty
  , prettyLabel
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Dhall.BigNat (intShow, natShow)
import Dhall.Normalize (doubleShow, textShow)
import Dhall.Syntax
  ( Chunks(..)
  , Const(..)
  , DhallDouble(..)
  , Expr(..)
  , Var(..)
  , WithComponent(..)
  , unApply
  )

reservedSet :: Set String
reservedSet = Set.fromFoldable
  [ "if", "then", "else", "let", "in", "using", "missing", "assert", "as"
  , "Infinity", "NaN", "merge", "Some", "toMap", "forall", "with", "showConstructor"
  , "Bool", "Optional", "None", "Natural", "Integer", "Double", "Text", "List"
  , "True", "False", "Type", "Kind", "Sort"
  , "Natural/fold", "Natural/build", "Natural/isZero", "Natural/even", "Natural/odd"
  , "Natural/toInteger", "Natural/show", "Natural/subtract"
  , "Integer/toDouble", "Integer/show", "Integer/negate", "Integer/clamp"
  , "Double/show", "List/build", "List/fold", "List/length", "List/head", "List/last"
  , "List/indexed", "List/reverse", "Text/show", "Text/replace"
  ]

isSimpleLabel :: String -> Boolean
isSimpleLabel s =
  let len = SCU.length s
  in
    len > 0
      && not (Set.member s reservedSet)
      && case SCU.charAt 0 s of
        Just c0 -> isHead c0 && checkTail 1 len
        Nothing -> false
  where
  isHead c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
  isTail c = isHead c || (c >= '0' && c <= '9') || c == '-' || c == '/'
  checkTail i len
    | i >= len = true
    | otherwise = case SCU.charAt i s of
        Just c | isTail c -> checkTail (i + 1) len
        _ -> false

prettyLabel :: String -> String
prettyLabel s = if isSimpleLabel s then s else "`" <> s <> "`"

prettyFieldLabel :: String -> String
prettyFieldLabel s =
  let len = SCU.length s
  in
    if len > 0 && not (Set.member s keywordOnly) && validChars len then s
    else "`" <> s <> "`"
  where
  keywordOnly = Set.fromFoldable
    [ "if", "then", "else", "let", "in", "using", "missing", "assert", "as"
    , "Infinity", "NaN", "merge", "toMap", "forall", "with", "showConstructor"
    ]
  isHead c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
  isTail c = isHead c || (c >= '0' && c <= '9') || c == '-' || c == '/'
  validChars len = case SCU.charAt 0 s of
    Just c0 -> isHead c0 && go 1 len
    Nothing -> false
  go i len
    | i >= len = true
    | otherwise = case SCU.charAt i s of
        Just c | isTail c -> go (i + 1) len
        _ -> false

-- Precedence levels:
-- 0: top-level (Lam, Pi, Let, If, Assert, Annot, With)
-- 1..13: operators matching parser levels + 1
-- 14: application (App, Merge, Some, ToMap, ShowConstructor)
-- 15: completion (::)
-- 16: selector (., .{...}, .(...))
-- 17: primitive / atomic

-- | Pretty-print a Dhall expression in canonical single-line ASCII syntax.
pretty :: Expr -> String
pretty = pp 0

parensIf :: Boolean -> String -> String
parensIf true s = "(" <> s <> ")"
parensIf false s = s

pp :: Int -> Expr -> String
pp prec expr = case expr of
  Const Type -> "Type"
  Const Kind -> "Kind"
  Const Sort -> "Sort"
  Var (V x 0) -> prettyLabel x
  Var (V x n) -> prettyLabel x <> "@" <> show n

  Lam x a b ->
    parensIf (prec > 0) ("\\(" <> prettyLabel x <> " : " <> pp 0 a <> ") -> " <> pp 0 b)
  Pi "_" a b ->
    parensIf (prec > 0) (pp 1 a <> " -> " <> pp 0 b)
  Pi x a b ->
    parensIf (prec > 0) ("forall (" <> prettyLabel x <> " : " <> pp 0 a <> ") -> " <> pp 0 b)
  Let x mAnn a b ->
    let
      annStr = case mAnn of
        Nothing -> ""
        Just t -> " : " <> pp 0 t
    in
      parensIf (prec > 0) ("let " <> prettyLabel x <> annStr <> " = " <> pp 0 a <> " in " <> pp 0 b)
  Annot a t ->
    parensIf (prec > 0) (pp 1 a <> " : " <> pp 0 t)
  BoolIf c t f ->
    parensIf (prec > 0) ("if " <> pp 0 c <> " then " <> pp 0 t <> " else " <> pp 0 f)
  Assert t ->
    parensIf (prec > 0) ("assert : " <> pp 0 t)

  App _ _ ->
    let
      u = unApply expr
      parts = Array.cons (pp 15 u.fn) (map (pp 16) u.args)
    in
      parensIf (prec > 14) (String.joinWith " " parts)

  Bool -> "Bool"
  BoolLit true -> "True"
  BoolLit false -> "False"
  BoolOr l r -> ppBin prec 3 " || " l r
  BoolAnd l r -> ppBin prec 7 " && " l r
  BoolEQ l r -> ppBin prec 12 " == " l r
  BoolNE l r -> ppBin prec 13 " != " l r

  Natural -> "Natural"
  NaturalLit n -> natShow n
  NaturalFold -> "Natural/fold"
  NaturalBuild -> "Natural/build"
  NaturalIsZero -> "Natural/isZero"
  NaturalEven -> "Natural/even"
  NaturalOdd -> "Natural/odd"
  NaturalToInteger -> "Natural/toInteger"
  NaturalShow -> "Natural/show"
  NaturalSubtract -> "Natural/subtract"
  NaturalPlus l r -> ppBin prec 4 " + " l r
  NaturalTimes l r -> ppBin prec 11 " * " l r

  Integer -> "Integer"
  IntegerLit n -> intShow n
  IntegerClamp -> "Integer/clamp"
  IntegerNegate -> "Integer/negate"
  IntegerShow -> "Integer/show"
  IntegerToDouble -> "Integer/toDouble"

  Double -> "Double"
  DoubleLit (DhallDouble d) -> doubleShow d
  DoubleShow -> "Double/show"

  Text -> "Text"
  TextLit chunks -> ppChunks chunks
  TextAppend l r -> ppBin prec 5 " ++ " l r
  TextShow -> "Text/show"
  TextReplace -> "Text/replace"

  List -> "List"
  ListLit mTyp xs ->
    if Array.null xs then
      case mTyp of
        Nothing -> "[]"
        Just t -> parensIf (prec > 0) ("[] : " <> pp 0 t)
    else
      "[ " <> String.joinWith ", " (map (pp 0) xs) <> " ]"
  ListAppend l r -> ppBin prec 6 " # " l r
  ListBuild -> "List/build"
  ListFold -> "List/fold"
  ListLength -> "List/length"
  ListHead -> "List/head"
  ListLast -> "List/last"
  ListIndexed -> "List/indexed"
  ListReverse -> "List/reverse"

  Optional -> "Optional"
  Some a -> parensIf (prec > 14) ("Some " <> pp 16 a)
  None -> "None"

  Record m -> ppRecordMap ": " "{}" m
  RecordLit m -> ppRecordMap "= " "{=}" m
  Union m -> ppUnionMap m

  Combine _ l r -> ppBin prec 8 " /\\ " l r
  Prefer l r -> ppBin prec 9 " // " l r
  CombineTypes l r -> ppBin prec 10 " //\\\\ " l r
  RecordCompletion l r ->
    parensIf (prec > 15) (pp 16 l <> "::" <> pp 16 r)

  Merge h u mAnn ->
    let
      core = "merge " <> pp 16 h <> " " <> pp 16 u
    in
      case mAnn of
        Nothing -> parensIf (prec > 14) core
        Just t -> parensIf (prec > 0) (core <> " : " <> pp 0 t)

  ToMap e mAnn ->
    let
      core = "toMap " <> pp 16 e
    in
      case mAnn of
        Nothing -> parensIf (prec > 14) core
        Just t -> parensIf (prec > 0) (core <> " : " <> pp 0 t)

  ShowConstructor e ->
    parensIf (prec > 14) ("showConstructor " <> pp 16 e)

  Field e k ->
    parensIf (prec > 16) (pp 16 e <> "." <> prettyFieldLabel k)

  ProjectByFields e ks ->
    let
      body =
        if Array.null ks then "{}"
        else "{ " <> String.joinWith ", " (map prettyFieldLabel ks) <> " }"
    in
      parensIf (prec > 16) (pp 16 e <> "." <> body)

  ProjectByType e t ->
    parensIf (prec > 16) (pp 16 e <> ".(" <> pp 0 t <> ")")

  Equivalent l r -> ppBin prec 1 " === " l r
  ImportAlt l r -> ppBin prec 2 " ? " l r

  With e ks v ->
    let
      pathStr = String.joinWith "." (map ppWithComp ks)
    in
      parensIf (prec > 0) (pp 16 e <> " with " <> pathStr <> " = " <> pp 1 v)

ppWithComp :: WithComponent -> String
ppWithComp WithQuestion = "?"
ppWithComp (WithLabel k) = prettyFieldLabel k

ppBin :: Int -> Int -> String -> Expr -> Expr -> String
ppBin ctxPrec opPrec sep l r =
  parensIf (ctxPrec > opPrec) (pp opPrec l <> sep <> pp (opPrec + 1) r)

ppChunks :: Chunks -> String
ppChunks (Chunks pairs suffix)
  | Array.null pairs = textShow suffix
  | otherwise =
      "\"" <> go 0 (Array.length pairs) "" <> escapeInner suffix <> "\""
  where
  go i len acc
    | i >= len = acc
    | otherwise = case Array.index pairs i of
        Nothing -> acc
        Just (Tuple s e) ->
          go (i + 1) len (acc <> escapeInner s <> "${" <> pp 0 e <> "}")

  escapeInner s =
    let quoted = textShow s
    in SCU.slice 1 (SCU.length quoted - 1) quoted

ppRecordMap :: String -> String -> Map String Expr -> String
ppRecordMap sep emptyStr m =
  let entries = (Map.toUnfoldable m :: Array (Tuple String Expr))
  in
    if Array.null entries then emptyStr
    else "{ " <> String.joinWith ", " (map fmt entries) <> " }"
  where
  fmt (Tuple k v) = prettyFieldLabel k <> " " <> sep <> pp 0 v

ppUnionMap :: Map String (Maybe Expr) -> String
ppUnionMap m =
  let entries = (Map.toUnfoldable m :: Array (Tuple String (Maybe Expr)))
  in
    if Array.null entries then "<>"
    else "< " <> String.joinWith " | " (map fmt entries) <> " >"
  where
  fmt (Tuple k Nothing) = prettyFieldLabel k
  fmt (Tuple k (Just t)) = prettyFieldLabel k <> " : " <> pp 0 t
