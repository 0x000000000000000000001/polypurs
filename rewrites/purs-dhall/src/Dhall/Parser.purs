-- | Complete zero-dependency recursive-descent lexer and parser for Dhall
-- | matching `dhall-haskell` (`Dhall.Parser.Expression` and `Dhall.Parser.Token`)
-- | grammar, comments, literals, Unicode operators, precedence, and desugaring.
module Dhall.Parser
  ( ParseError(..)
  , parse
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Set (Set)
import Data.Set as Set
import Data.String.CodePoints as SCP
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Dhall.BigNat
  ( Nat
  , intFromNat
  , intNegate
  , natParseBin
  , natParseDec
  , natParseHex
  , natToInt
  , zeroNat
  )
import Dhall.Syntax
  ( Chunks(..)
  , Const(..)
  , DhallDouble(..)
  , Expr(..)
  , Var(..)
  , WithComponent(..)
  , chunksEmpty
  , chunksFromText
  , toDoubleQuoted
  )

newtype ParseError = ParseError String

derive instance Eq ParseError

instance Show ParseError where
  show (ParseError msg) = "ParseError: " <> msg

type State =
  { input :: String
  , len :: Int
  , pos :: Int
  }

type Result a = Either ParseError { val :: a, st :: State }

mkError :: State -> String -> ParseError
mkError st msg =
  let
    snippet = SCU.take 24 (SCU.drop st.pos st.input)
  in
    ParseError (msg <> " at offset " <> show st.pos <> " near `" <> snippet <> "`")

failAt :: forall a. State -> String -> Result a
failAt st msg = Left (mkError st msg)

ok :: forall a. a -> State -> Result a
ok val st = Right { val, st }

peekAt :: State -> Int -> Maybe Char
peekAt st offset =
  let i = st.pos + offset
  in if i < st.len then SCU.charAt i st.input else Nothing

peek :: State -> Maybe Char
peek st = if st.pos < st.len then SCU.charAt st.pos st.input else Nothing

startsWith :: State -> String -> Boolean
startsWith st s =
  let n = SCU.length s
  in st.pos + n <= st.len && SCU.slice st.pos (st.pos + n) st.input == s

advance :: Int -> State -> State
advance n st = st { pos = st.pos + n }

-- Character classification

isAlpha :: Char -> Boolean
isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

isDigit :: Char -> Boolean
isDigit c = c >= '0' && c <= '9'

isHexDigit :: Char -> Boolean
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

isAlphaNum :: Char -> Boolean
isAlphaNum c = isAlpha c || isDigit c

isHeadChar :: Char -> Boolean
isHeadChar c = isAlpha c || c == '_'

isTailChar :: Char -> Boolean
isTailChar c = isAlphaNum c || c == '_' || c == '-' || c == '/'

isBacktickChar :: Char -> Boolean
isBacktickChar c = c >= ' ' && c <= '~' && c /= '`'

reservedKeywords :: Set String
reservedKeywords = Set.fromFoldable
  [ "if"
  , "then"
  , "else"
  , "let"
  , "in"
  , "using"
  , "missing"
  , "assert"
  , "as"
  , "Infinity"
  , "NaN"
  , "merge"
  , "Some"
  , "toMap"
  , "forall"
  , "with"
  , "showConstructor"
  ]

reservedIdentifiers :: Set String
reservedIdentifiers = Set.fromFoldable
  [ "Bool"
  , "Optional"
  , "None"
  , "Natural"
  , "Integer"
  , "Double"
  , "Text"
  , "List"
  , "True"
  , "False"
  , "Type"
  , "Kind"
  , "Sort"
  , "Bytes"
  , "Date"
  , "Date/show"
  , "Time"
  , "Time/show"
  , "TimeZone"
  , "TimeZone/show"
  , "Location"
  , "Natural/fold"
  , "Natural/build"
  , "Natural/isZero"
  , "Natural/even"
  , "Natural/odd"
  , "Natural/toInteger"
  , "Natural/show"
  , "Natural/subtract"
  , "Integer/toDouble"
  , "Integer/show"
  , "Integer/negate"
  , "Integer/clamp"
  , "Double/show"
  , "List/build"
  , "List/fold"
  , "List/length"
  , "List/head"
  , "List/last"
  , "List/indexed"
  , "List/reverse"
  , "Text/show"
  , "Text/replace"
  ]

-- Whitespace and comments

skipWhitespace :: State -> Either ParseError State
skipWhitespace st0 = go st0
  where
  go st = case peek st of
    Nothing -> Right st
    Just ' ' -> go (advance 1 st)
    Just '\t' -> go (advance 1 st)
    Just '\n' -> go (advance 1 st)
    Just '\r' ->
      if peekAt st 1 == Just '\n' then go (advance 2 st)
      else Right st
    Just '-' ->
      if peekAt st 1 == Just '-' then
        go (skipLineComment (advance 2 st))
      else Right st
    Just '{' ->
      if peekAt st 1 == Just '-' then do
        st' <- skipBlockComment (advance 2 st) 1
        go st'
      else Right st
    _ -> Right st

skipLineComment :: State -> State
skipLineComment st = case peek st of
  Nothing -> st
  Just '\n' -> advance 1 st
  Just '\r' ->
    if peekAt st 1 == Just '\n' then advance 2 st
    else skipLineComment (advance 1 st)
  Just _ -> skipLineComment (advance 1 st)

skipBlockComment :: State -> Int -> Either ParseError State
skipBlockComment st depth
  | depth <= 0 = Right st
  | st.pos >= st.len = Left (mkError st "Unterminated block comment `{-`")
  | startsWith st "{-" = skipBlockComment (advance 2 st) (depth + 1)
  | startsWith st "-}" = skipBlockComment (advance 2 st) (depth - 1)
  | otherwise = skipBlockComment (advance 1 st) depth

skipWhitespace1 :: State -> Either ParseError State
skipWhitespace1 st = do
  st' <- skipWhitespace st
  if st'.pos > st.pos then Right st'
  else Left (mkError st "Expected whitespace")

-- Keyword matching (ensures boundary: next char is not a tail char)

matchKeyword :: String -> State -> Maybe State
matchKeyword kw st =
  let n = SCU.length kw
  in
    if startsWith st kw then
      case peekAt st n of
        Just c | isTailChar c -> Nothing
        _ -> Just (advance n st)
    else Nothing

matchArrow :: State -> Maybe State
matchArrow st
  | startsWith st "->" = Just (advance 2 st)
  | startsWith st "→" = Just (advance (SCU.length "→") st)
  | otherwise = Nothing

matchLambda :: State -> Maybe State
matchLambda st
  | startsWith st "\\" = Just (advance 1 st)
  | startsWith st "λ" = Just (advance (SCU.length "λ") st)
  | otherwise = Nothing

matchForall :: State -> Maybe State
matchForall st
  | startsWith st "∀" = Just (advance (SCU.length "∀") st)
  | otherwise = matchKeyword "forall" st

-- Labels

parseBacktickLabel :: State -> Result String
parseBacktickLabel st =
  if peek st /= Just '`' then failAt st "Expected backtick label"
  else
    let
      start = st.pos + 1
      go i
        | i >= st.len = failAt st "Unterminated backtick label"
        | otherwise = case SCU.charAt i st.input of
            Just '`' ->
              if i == start then failAt st "Empty backtick label"
              else ok (SCU.slice start i st.input) (st { pos = i + 1 })
            Just c | isBacktickChar c -> go (i + 1)
            _ -> failAt (st { pos = i }) "Invalid character in backtick label"
    in
      go start

parseSimpleLabel :: Boolean -> State -> Result String
parseSimpleLabel allowReserved st = case peek st of
  Just c | isHeadChar c ->
    let
      start = st.pos
      go i
        | i >= st.len = i
        | otherwise = case SCU.charAt i st.input of
            Just ch | isTailChar ch -> go (i + 1)
            _ -> i
      end = go (start + 1)
      tok = SCU.slice start end st.input
    in
      if Set.member tok reservedKeywords then
        failAt st ("Reserved keyword `" <> tok <> "` cannot be used as label")
      else if not allowReserved && Set.member tok reservedIdentifiers then
        failAt st ("Reserved identifier `" <> tok <> "` cannot be used as label")
      else
        ok tok (st { pos = end })
  _ -> failAt st "Expected label"

parseLabel :: State -> Result String
parseLabel st =
  if peek st == Just '`' then parseBacktickLabel st
  else parseSimpleLabel false st

parseAnyLabel :: State -> Result String
parseAnyLabel st =
  if peek st == Just '`' then parseBacktickLabel st
  else parseSimpleLabel true st

parseAnyLabelOrSome :: State -> Result String
parseAnyLabelOrSome st = case parseAnyLabel st of
  Right r -> Right r
  Left _ -> case matchKeyword "Some" st of
    Just st' -> ok "Some" st'
    Nothing -> failAt st "Expected label or `Some`"

-- Entry point

-- | Parse a complete Dhall expression.
parse :: String -> Either ParseError Expr
parse src = do
  let st0 = { input: src, len: SCU.length src, pos: 0 }
  st1 <- skipWhitespace st0
  res <- parseExpr st1
  st2 <- skipWhitespace res.st
  if st2.pos == st2.len then Right res.val
  else Left (mkError st2 "Unexpected trailing input")

-- Expression grammar

parseExpr :: State -> Result Expr
parseExpr st =
  case matchLambda st of
    Just st1 -> parseLambda st1
    Nothing -> case matchKeyword "if" st of
      Just st1 -> parseIf st1
      Nothing -> case matchKeyword "let" st of
        Just _ -> parseLet st
        Nothing -> case matchForall st of
          Just st1 -> parseForall st st1
          Nothing -> case matchKeyword "assert" st of
            Just st1 -> parseAssert st1
            Nothing -> parseAppOrOpExpr st

parseLambda :: State -> Result Expr
parseLambda st = do
  st1 <- skipWhitespace st
  st2 <- expectChar '(' st1
  st3 <- skipWhitespace st2
  lbl <- parseLabel st3
  st4 <- skipWhitespace lbl.st
  st5 <- expectChar ':' st4
  st6 <- skipWhitespace1 st5
  typ <- parseExpr st6
  st7 <- skipWhitespace typ.st
  st8 <- expectChar ')' st7
  st9 <- skipWhitespace st8
  st10 <- case matchArrow st9 of
    Just s -> Right s
    Nothing -> Left (mkError st9 "Expected `->` or `→` in lambda")
  st11 <- skipWhitespace st10
  body <- parseExpr st11
  ok (Lam lbl.val typ.val body.val) body.st

parseIf :: State -> Result Expr
parseIf st = do
  st1 <- skipWhitespace1 st
  cond <- parseExpr st1
  st2 <- skipWhitespace cond.st
  st3 <- expectKeyword "then" st2
  st4 <- skipWhitespace1 st3
  tBr <- parseExpr st4
  st5 <- skipWhitespace tBr.st
  st6 <- expectKeyword "else" st5
  st7 <- skipWhitespace1 st6
  fBr <- parseExpr st7
  ok (BoolIf cond.val tBr.val fBr.val) fBr.st

parseLet :: State -> Result Expr
parseLet st = do
  bindings <- parseLetBindings st []
  stIn <- expectKeyword "in" bindings.st
  stBody <- skipWhitespace1 stIn
  body <- parseExpr stBody
  let expr = wrapLets bindings.val body.val
  ok expr body.st

type LetBinding = { name :: String, typ :: Maybe Expr, val :: Expr }

parseLetBindings :: State -> Array LetBinding -> Result (Array LetBinding)
parseLetBindings st acc = case matchKeyword "let" st of
  Nothing ->
    if Array.null acc then failAt st "Expected `let`"
    else ok acc st
  Just st1 -> do
    st2 <- skipWhitespace1 st1
    lbl <- parseLabel st2
    st3 <- skipWhitespace lbl.st
    annRes <-
      if peek st3 == Just ':' && peekAt st3 1 /= Just ':' then do
        st4 <- skipWhitespace1 (advance 1 st3)
        tRes <- parseExpr st4
        st5 <- skipWhitespace tRes.st
        ok (Just tRes.val) st5
      else
        ok Nothing st3
    stEq <- expectChar '=' annRes.st
    stVal <- skipWhitespace stEq
    valRes <- parseExpr stVal
    stNext <- skipWhitespace valRes.st
    let b = { name: lbl.val, typ: annRes.val, val: valRes.val }
    parseLetBindings stNext (Array.snoc acc b)

wrapLets :: Array LetBinding -> Expr -> Expr
wrapLets bs body = go (Array.length bs - 1) body
  where
  go i acc
    | i < 0 = acc
    | otherwise = case Array.index bs i of
        Nothing -> acc
        Just b -> go (i - 1) (Let b.name b.typ b.val acc)

parseForall :: State -> State -> Result Expr
parseForall origSt stAfterForall = do
  st1 <- skipWhitespace stAfterForall
  if peek st1 /= Just '(' then
    -- Not a forall expression (only valid if backticked? No, `forall` is a keyword)
    failAt origSt "Expected `(` after `forall`"
  else do
    st2 <- skipWhitespace (advance 1 st1)
    lbl <- parseLabel st2
    st3 <- skipWhitespace lbl.st
    st4 <- expectChar ':' st3
    st5 <- skipWhitespace1 st4
    typ <- parseExpr st5
    st6 <- skipWhitespace typ.st
    st7 <- expectChar ')' st6
    st8 <- skipWhitespace st7
    st9 <- case matchArrow st8 of
      Just s -> Right s
      Nothing -> Left (mkError st8 "Expected `->` or `→` in forall")
    st10 <- skipWhitespace st9
    body <- parseExpr st10
    ok (Pi lbl.val typ.val body.val) body.st

parseAssert :: State -> Result Expr
parseAssert st = do
  st1 <- skipWhitespace st
  st2 <- expectChar ':' st1
  st3 <- skipWhitespace1 st2
  e <- parseExpr st3
  ok (Assert e.val) e.st

-- Application / With / Operator precedence / Arrow / Annotation

data AppInfo
  = InfoImport
  | InfoNakedKeyword
  | InfoApp

derive instance Eq AppInfo

parseAppOrOpExpr :: State -> Result Expr
parseAppOrOpExpr st = do
  appRes <- parseApplicationWithInfo st
  let a0 = appRes.val.expr
  let info = appRes.val.info
  -- Check `with` expression if a0 was a simple import/selector expression
  case tryWithClause info a0 appRes.st of
    Just res -> res
    Nothing -> do
      opRes <- parseOpFrom 0 a0 appRes.st
      stAfter <- skipWhitespace opRes.st
      case matchArrow stAfter of
        Just stArr -> do
          stB <- skipWhitespace stArr
          bRes <- parseExpr stB
          ok (Pi "_" opRes.val bRes.val) bRes.st
        Nothing ->
          if peek stAfter == Just ':' && peekAt stAfter 1 /= Just ':' then do
            stT <- skipWhitespace1 (advance 1 stAfter)
            tRes <- parseExpr stT
            let
              annotated = case opRes.val, info of
                ListLit Nothing xs, _ | Array.null xs -> ListLit (Just tRes.val) []
                Merge c d Nothing, InfoNakedKeyword -> Merge c d (Just tRes.val)
                ToMap c Nothing, InfoNakedKeyword -> ToMap c (Just tRes.val)
                _, _ -> Annot opRes.val tRes.val
            ok annotated tRes.st
          else
            case opRes.val of
              ListLit Nothing xs | Array.null xs ->
                failAt opRes.st "Empty list literal without type annotation"
              _ ->
                ok opRes.val opRes.st

tryWithClause :: AppInfo -> Expr -> State -> Maybe (Result Expr)
tryWithClause info a0 st
  | info /= InfoImport = Nothing
  | otherwise = case skipWhitespace1 st of
      Left _ -> Nothing
      Right st1 -> case matchKeyword "with" st1 of
        Nothing -> Nothing
        Just st2 -> Just (parseWithLoop a0 st2)

parseWithLoop :: Expr -> State -> Result Expr
parseWithLoop acc stAfterWith = do
  st1 <- skipWhitespace1 stAfterWith
  pathRes <- parseWithPath st1 []
  st2 <- skipWhitespace pathRes.st
  st3 <- expectChar '=' st2
  st4 <- skipWhitespace st3
  valRes <- parseOpExpr st4
  let nextExpr = With acc pathRes.val valRes.val
  case skipWhitespace1 valRes.st of
    Right stNext -> case matchKeyword "with" stNext of
      Just stW -> parseWithLoop nextExpr stW
      Nothing -> ok nextExpr valRes.st
    Left _ -> ok nextExpr valRes.st

parseWithPath :: State -> Array WithComponent -> Result (Array WithComponent)
parseWithPath st acc = do
  compRes <-
    if peek st == Just '?' then ok WithQuestion (advance 1 st)
    else do
      lbl <- parseAnyLabelOrSome st
      ok (WithLabel lbl.val) lbl.st
  let acc' = Array.snoc acc compRes.val
  st1 <- skipWhitespace compRes.st
  if peek st1 == Just '.' then do
    st2 <- skipWhitespace (advance 1 st1)
    parseWithPath st2 acc'
  else
    ok acc' compRes.st

-- Operator precedence climbing (levels 0..12, lowest to highest, all left-assoc)
-- 0: === / ≡
-- 1: ? (followed by whsp1)
-- 2: ||
-- 3: + (followed by whsp1)
-- 4: ++
-- 5: #
-- 6: &&
-- 7: /\ / ∧
-- 8: // / ⫽
-- 9: //\\ / ⩓
-- 10: *
-- 11: == (not followed by =)
-- 12: !=

parseOpExpr :: State -> Result Expr
parseOpExpr st = do
  lhs <- parseApplicationWithInfo st
  parseOpFrom 0 lhs.val.expr lhs.st

parseOpFrom :: Int -> Expr -> State -> Result Expr
parseOpFrom minPrec lhs0 st0 = go lhs0 st0
  where
  go lhs st = case skipWhitespace st of
    Left err -> Left err
    Right stW -> case matchOp minPrec stW of
      Nothing -> ok lhs st
      Just matched -> do
        rhsApp <- parseApplicationWithInfo matched.stAfter
        rhs <- parseOpFrom (matched.prec + 1) rhsApp.val.expr rhsApp.st
        go (matched.build lhs rhs.val) rhs.st

type MatchedOp =
  { prec :: Int
  , build :: Expr -> Expr -> Expr
  , stAfter :: State
  }

matchOp :: Int -> State -> Maybe MatchedOp
matchOp minPrec st =
  if minPrec <= 0 && startsWith st "===" then
    afterWhsp 0 Equivalent (advance 3 st)
  else if minPrec <= 0 && startsWith st "≡" then
    afterWhsp 0 Equivalent (advance (SCU.length "≡") st)
  else if minPrec <= 1 && peek st == Just '?' then
    afterWhsp1 1 ImportAlt (advance 1 st)
  else if minPrec <= 2 && startsWith st "||" then
    afterWhsp 2 BoolOr (advance 2 st)
  else if minPrec <= 4 && startsWith st "++" then
    afterWhsp 4 TextAppend (advance 2 st)
  else if minPrec <= 3 && peek st == Just '+' then
    afterWhsp1 3 NaturalPlus (advance 1 st)
  else if minPrec <= 5 && peek st == Just '#' then
    afterWhsp 5 ListAppend (advance 1 st)
  else if minPrec <= 6 && startsWith st "&&" then
    afterWhsp 6 BoolAnd (advance 2 st)
  else if minPrec <= 7 && startsWith st "/\\" then
    afterWhsp 7 (Combine Nothing) (advance 2 st)
  else if minPrec <= 7 && startsWith st "∧" then
    afterWhsp 7 (Combine Nothing) (advance (SCU.length "∧") st)
  else if minPrec <= 9 && startsWith st "//\\\\" then
    afterWhsp 9 CombineTypes (advance 4 st)
  else if minPrec <= 9 && startsWith st "⩓" then
    afterWhsp 9 CombineTypes (advance (SCU.length "⩓") st)
  else if minPrec <= 8 && startsWith st "//" then
    afterWhsp 8 Prefer (advance 2 st)
  else if minPrec <= 8 && startsWith st "⫽" then
    afterWhsp 8 Prefer (advance (SCU.length "⫽") st)
  else if minPrec <= 10 && peek st == Just '*' then
    afterWhsp 10 NaturalTimes (advance 1 st)
  else if minPrec <= 11 && startsWith st "==" && peekAt st 2 /= Just '=' then
    afterWhsp 11 BoolEQ (advance 2 st)
  else if minPrec <= 12 && startsWith st "!=" then
    afterWhsp 12 BoolNE (advance 2 st)
  else
    Nothing
  where
  afterWhsp prec build s = case skipWhitespace s of
    Right s' -> Just { prec, build, stAfter: s' }
    Left _ -> Nothing

  afterWhsp1 prec build s = case skipWhitespace1 s of
    Right s' -> Just { prec, build, stAfter: s' }
    Left _ -> Nothing

-- Application expressions

parseApplicationWithInfo :: State -> Result { info :: AppInfo, expr :: Expr }
parseApplicationWithInfo st = do
  headRes <- parseAppHead st
  argsRes <- parseAppArgs headRes.val.expr headRes.st false
  let
    finalInfo =
      if argsRes.val.hadArgs then InfoApp
      else headRes.val.info
  ok { info: finalInfo, expr: argsRes.val.expr } argsRes.st

parseAppHead :: State -> Result { info :: AppInfo, expr :: Expr }
parseAppHead st = case matchKeyword "merge" st of
  Just st1 -> do
    st2 <- skipWhitespace1 st1
    h <- parseCompletionExpr st2
    st3 <- skipWhitespace1 h.st
    u <- parseCompletionExpr st3
    ok { info: InfoNakedKeyword, expr: Merge h.val u.val Nothing } u.st
  Nothing -> case matchKeyword "Some" st of
    Just st1 -> do
      st2 <- skipWhitespace1 st1
      a <- parseCompletionExpr st2
      ok { info: InfoNakedKeyword, expr: Some a.val } a.st
    Nothing -> case matchKeyword "toMap" st of
      Just st1 -> do
        st2 <- skipWhitespace1 st1
        a <- parseCompletionExpr st2
        ok { info: InfoNakedKeyword, expr: ToMap a.val Nothing } a.st
      Nothing -> case matchKeyword "showConstructor" st of
        Just st1 -> do
          st2 <- skipWhitespace1 st1
          a <- parseCompletionExpr st2
          ok { info: InfoNakedKeyword, expr: ShowConstructor a.val } a.st
        Nothing -> do
          a <- parseCompletionExpr st
          ok { info: InfoImport, expr: a.val } a.st

parseAppArgs :: Expr -> State -> Boolean -> Result { expr :: Expr, hadArgs :: Boolean }
parseAppArgs acc st hadArgs = case skipWhitespace1 st of
  Left _ -> ok { expr: acc, hadArgs } st
  Right st1 ->
    if canStartCompletion st1 then
      case parseCompletionExpr st1 of
        Right arg -> parseAppArgs (App acc arg.val) arg.st true
        Left _ -> ok { expr: acc, hadArgs } st
    else
      ok { expr: acc, hadArgs } st

-- Quick lookahead to avoid mis-consuming keywords/operators as application arguments
canStartCompletion :: State -> Boolean
canStartCompletion st = case peek st of
  Nothing -> false
  Just c
    | c == '(' || c == '[' || c == '{' || c == '<' || c == '"' || c == '\'' || c == '`' -> true
    | isDigit c -> true
    | c == '+' -> case peekAt st 1 of
        Just d -> isDigit d
        Nothing -> false
    | c == '-' -> case peekAt st 1 of
        Just d -> isDigit d || startsWith (advance 1 st) "Infinity"
        Nothing -> false
    | isHeadChar c ->
        -- Must not be a stopping keyword like `in`, `then`, `else`, `with`, `merge`, `Some`, `toMap`, `assert`, `forall`, `let`, `if`
        not (isStopKeyword st)
    | otherwise -> false

isStopKeyword :: State -> Boolean
isStopKeyword st =
  let
    go i
      | i >= st.len = i
      | otherwise = case SCU.charAt i st.input of
          Just c | isTailChar c -> go (i + 1)
          _ -> i
    tok = SCU.slice st.pos (go st.pos) st.input
  in
    tok == "in"
      || tok == "then"
      || tok == "else"
      || tok == "with"
      || tok == "as"
      || tok == "using"
      || tok == "if"
      || tok == "let"
      || tok == "forall"
      || tok == "assert"
      || tok == "merge"
      || tok == "Some"
      || tok == "toMap"
      || tok == "showConstructor"

-- Record completion `a::b`

parseCompletionExpr :: State -> Result Expr
parseCompletionExpr st = do
  a <- parseSelectorExpr st
  st1 <- skipWhitespace a.st
  if startsWith st1 "::" then do
    st2 <- skipWhitespace (advance 2 st1)
    b <- parseSelectorExpr st2
    ok (RecordCompletion a.val b.val) b.st
  else
    ok a.val a.st

-- Selector expression `e.a`, `e.{ a, b }`, `e.(T)`

parseSelectorExpr :: State -> Result Expr
parseSelectorExpr st = do
  prim <- parsePrimitiveExpr st
  parseSelectors prim.val prim.st

parseSelectors :: Expr -> State -> Result Expr
parseSelectors acc st = case skipWhitespace st of
  Left _ -> ok acc st
  Right st1 ->
    if peek st1 == Just '.' then do
      st2 <- skipWhitespace (advance 1 st1)
      case peek st2 of
        Just '{' -> do
          lbls <- parseProjectionLabels st2
          parseSelectors (ProjectByFields acc lbls.val) lbls.st
        Just '(' -> do
          st3 <- skipWhitespace (advance 1 st2)
          tRes <- parseExpr st3
          st4 <- skipWhitespace tRes.st
          st5 <- expectChar ')' st4
          parseSelectors (ProjectByType acc tRes.val) st5
        _ -> do
          lbl <- parseAnyLabel st2
          parseSelectors (Field acc lbl.val) lbl.st
    else
      ok acc st

parseProjectionLabels :: State -> Result (Array String)
parseProjectionLabels st = do
  st1 <- expectChar '{' st
  st2 <- skipWhitespace st1
  -- Optional leading comma
  st3 <-
    if peek st2 == Just ',' then skipWhitespace (advance 1 st2)
    else Right st2
  if peek st3 == Just '}' then
    ok [] (advance 1 st3)
  else
    go st3 []
  where
  go s acc = do
    lbl <- parseAnyLabelOrSome s
    let acc' = Array.snoc acc lbl.val
    s1 <- skipWhitespace lbl.st
    case peek s1 of
      Just ',' -> do
        s2 <- skipWhitespace (advance 1 s1)
        if peek s2 == Just '}' then ok acc' (advance 1 s2)
        else go s2 acc'
      Just '}' -> ok acc' (advance 1 s1)
      _ -> failAt s1 "Expected `,` or `}` in field projection"

-- Primitive expressions

parsePrimitiveExpr :: State -> Result Expr
parsePrimitiveExpr st = case peek st of
  Nothing -> failAt st "Unexpected end of input"
  Just '(' -> do
    st1 <- skipWhitespace (advance 1 st)
    e <- parseExpr st1
    st2 <- skipWhitespace e.st
    st3 <- expectChar ')' st2
    ok e.val st3
  Just '[' -> parseListLiteral st
  Just '{' -> parseRecordLiteralOrType st
  Just '<' -> parseUnionType st
  Just '"' -> do
    chunks <- parseDoubleQuoted st
    ok (TextLit chunks.val) chunks.st
  Just '\'' ->
    if startsWith st "''" then do
      chunks <- parseSingleQuoted st
      ok (TextLit chunks.val) chunks.st
    else failAt st "Unexpected single quote"
  Just '`' -> parseIdentifierExpr st
  Just '+' -> parseSignedNumber st
  Just '-' ->
    if startsWith st "-Infinity" && not (nextIsTail st 9) then
      ok (DoubleLit (DhallDouble (negate Number.infinity))) (advance 9 st)
    else
      parseSignedNumber st
  Just c
    | isDigit c -> parseUnsignedNumber st
    | isHeadChar c -> parseWordOrBuiltin st
    | otherwise -> failAt st ("Unexpected character `" <> SCU.singleton c <> "`")

nextIsTail :: State -> Int -> Boolean
nextIsTail st offset = case peekAt st offset of
  Just c -> isTailChar c
  Nothing -> false

-- Numeric literals

parseSignedNumber :: State -> Result Expr
parseSignedNumber st =
  case tryParseDouble st of
    Just r -> r
    Nothing -> do
      let isNeg = peek st == Just '-'
      natRes <- parseNaturalLit (advance 1 st)
      let iVal = intFromNat natRes.val
      ok (IntegerLit (if isNeg then intNegate iVal else iVal)) natRes.st

parseUnsignedNumber :: State -> Result Expr
parseUnsignedNumber st =
  case tryParseDouble st of
    Just r -> r
    Nothing -> do
      natRes <- parseNaturalLit st
      ok (NaturalLit natRes.val) natRes.st

-- Try to parse a double literal: [+-]?[0-9]+(\.[0-9]+([eE][+-]?[0-9]+)?|[eE][+-]?[0-9]+)
tryParseDouble :: State -> Maybe (Result Expr)
tryParseDouble st =
  let
    start = st.pos
    p1 = case peek st of
      Just '+' -> start + 1
      Just '-' -> start + 1
      _ -> start
    p2 = scanDigits st.input st.len p1
  in
    if p2 == p1 then Nothing
    else
      let
        cAt = SCU.charAt p2 st.input
      in
        case cAt of
          Just '.' ->
            let p3 = scanDigits st.input st.len (p2 + 1)
            in
              if p3 == p2 + 1 then Nothing
              else
                let p4 = scanOptionalExp st.input st.len p3
                in Just (finishDouble st start p4)
          Just 'e' -> parseExpOnly start p2
          Just 'E' -> parseExpOnly start p2
          _ -> Nothing
  where
  parseExpOnly start p2 =
    let p4 = scanRequiredExp st.input st.len p2
    in if p4 < 0 then Nothing else Just (finishDouble st start p4)

  finishDouble s start end =
    let raw = SCU.slice start end s.input
    in case Number.fromString raw of
      Nothing -> failAt s ("Invalid double literal `" <> raw <> "`")
      Just d ->
        if Number.isFinite d then ok (DoubleLit (DhallDouble d)) (s { pos = end })
        else failAt s ("Double literal out of bounds `" <> raw <> "`")

scanDigits :: String -> Int -> Int -> Int
scanDigits s len i
  | i >= len = i
  | otherwise = case SCU.charAt i s of
      Just c | isDigit c -> scanDigits s len (i + 1)
      _ -> i

scanRequiredExp :: String -> Int -> Int -> Int
scanRequiredExp s len i =
  case SCU.charAt i s of
    Just c | c == 'e' || c == 'E' ->
      let
        j = case SCU.charAt (i + 1) s of
          Just '+' -> i + 2
          Just '-' -> i + 2
          _ -> i + 1
        k = scanDigits s len j
      in
        if k > j then k else -1
    _ -> -1

scanOptionalExp :: String -> Int -> Int -> Int
scanOptionalExp s len i =
  let k = scanRequiredExp s len i
  in if k < 0 then i else k

parseNaturalLit :: State -> Result Nat
parseNaturalLit st =
  if startsWith st "0x" then
    let
      start = st.pos + 2
      end = scanHex st.input st.len start
    in
      if end == start then failAt st "Expected hex digits after `0x`"
      else case natParseHex (SCU.slice start end st.input) of
        Just n -> ok n (st { pos = end })
        Nothing -> failAt st "Invalid hex natural literal"
  else if startsWith st "0b" then
    let
      start = st.pos + 2
      end = scanBin st.input st.len start
    in
      if end == start then failAt st "Expected binary digits after `0b`"
      else case natParseBin (SCU.slice start end st.input) of
        Just n -> ok n (st { pos = end })
        Nothing -> failAt st "Invalid binary natural literal"
  else case peek st of
    Just '0' ->
      case peekAt st 1 of
        Just d | isDigit d -> failAt st "Natural literals cannot have leading zeros"
        _ -> ok zeroNat (advance 1 st)
    Just c | c >= '1' && c <= '9' ->
      let
        start = st.pos
        end = scanDigits st.input st.len (start + 1)
      in
        case natParseDec (SCU.slice start end st.input) of
          Just n -> ok n (st { pos = end })
          Nothing -> failAt st "Invalid natural literal"
    _ -> failAt st "Expected natural literal"

scanHex :: String -> Int -> Int -> Int
scanHex s len i
  | i >= len = i
  | otherwise = case SCU.charAt i s of
      Just c | isHexDigit c -> scanHex s len (i + 1)
      _ -> i

scanBin :: String -> Int -> Int -> Int
scanBin s len i
  | i >= len = i
  | otherwise = case SCU.charAt i s of
      Just '0' -> scanBin s len (i + 1)
      Just '1' -> scanBin s len (i + 1)
      _ -> i

-- Builtins and identifiers

parseWordOrBuiltin :: State -> Result Expr
parseWordOrBuiltin st =
  let
    start = st.pos
    go i
      | i >= st.len = i
      | otherwise = case SCU.charAt i st.input of
          Just c | isTailChar c -> go (i + 1)
          _ -> i
    end = go (start + 1)
    tok = SCU.slice start end st.input
    stEnd = st { pos = end }
  in
    case lookupBuiltin tok of
      Just expr -> ok expr stEnd
      Nothing ->
        if Set.member tok reservedKeywords then
          failAt st ("Unexpected keyword `" <> tok <> "`")
        else
          parseOptionalDeBruijn tok stEnd

parseIdentifierExpr :: State -> Result Expr
parseIdentifierExpr st = do
  lbl <- parseBacktickLabel st
  parseOptionalDeBruijn lbl.val lbl.st

parseOptionalDeBruijn :: String -> State -> Result Expr
parseOptionalDeBruijn name st = case skipWhitespace st of
  Left _ -> ok (Var (V name 0)) st
  Right st1 ->
    if peek st1 == Just '@' then do
      st2 <- skipWhitespace (advance 1 st1)
      nRes <- parseNaturalLit st2
      case natToInt nRes.val of
        Just idx -> ok (Var (V name idx)) nRes.st
        Nothing -> failAt st2 "De Bruijn index too large"
    else
      ok (Var (V name 0)) st

lookupBuiltin :: String -> Maybe Expr
lookupBuiltin = case _ of
  "True" -> Just (BoolLit true)
  "False" -> Just (BoolLit false)
  "NaN" -> Just (DoubleLit (DhallDouble Number.nan))
  "Infinity" -> Just (DoubleLit (DhallDouble Number.infinity))
  "Type" -> Just (Const Type)
  "Kind" -> Just (Const Kind)
  "Sort" -> Just (Const Sort)
  "Bool" -> Just Bool
  "Natural" -> Just Natural
  "Natural/fold" -> Just NaturalFold
  "Natural/build" -> Just NaturalBuild
  "Natural/isZero" -> Just NaturalIsZero
  "Natural/even" -> Just NaturalEven
  "Natural/odd" -> Just NaturalOdd
  "Natural/toInteger" -> Just NaturalToInteger
  "Natural/show" -> Just NaturalShow
  "Natural/subtract" -> Just NaturalSubtract
  "Integer" -> Just Integer
  "Integer/clamp" -> Just IntegerClamp
  "Integer/negate" -> Just IntegerNegate
  "Integer/show" -> Just IntegerShow
  "Integer/toDouble" -> Just IntegerToDouble
  "Double" -> Just Double
  "Double/show" -> Just DoubleShow
  "Text" -> Just Text
  "Text/show" -> Just TextShow
  "Text/replace" -> Just TextReplace
  "List" -> Just List
  "List/build" -> Just ListBuild
  "List/fold" -> Just ListFold
  "List/length" -> Just ListLength
  "List/head" -> Just ListHead
  "List/last" -> Just ListLast
  "List/indexed" -> Just ListIndexed
  "List/reverse" -> Just ListReverse
  "Optional" -> Just Optional
  "None" -> Just None
  _ -> Nothing

-- Double-quoted Text literals

parseDoubleQuoted :: State -> Result Chunks
parseDoubleQuoted st = do
  st1 <- expectChar '"' st
  go st1 chunksEmpty
  where
  go s acc = case peek s of
    Nothing -> failAt s "Unterminated string literal"
    Just '"' -> ok acc (advance 1 s)
    Just '\\' -> do
      esc <- parseEscape (advance 1 s)
      go esc.st (acc <> chunksFromText esc.val)
    Just '$' ->
      if peekAt s 1 == Just '{' then do
        stE <- skipWhitespace (advance 2 s)
        eRes <- parseExpr stE
        stEnd <- skipWhitespace eRes.st
        stClose <- expectChar '}' stEnd
        go stClose (acc <> Chunks [ Tuple "" eRes.val ] "")
      else
        go (advance 1 s) (acc <> chunksFromText "$")
    Just _ ->
      let
        start = s.pos
        scan i
          | i >= s.len = i
          | otherwise = case SCU.charAt i s.input of
              Just '"' -> i
              Just '\\' -> i
              Just '$' -> i
              Just '\n' -> i
              Just '\r' -> i
              Just _ -> scan (i + 1)
              Nothing -> i
        end = scan start
      in
        if end == start then failAt s "Invalid unescaped control character in double-quoted string"
        else go (s { pos = end }) (acc <> chunksFromText (SCU.slice start end s.input))

parseEscape :: State -> Result String
parseEscape st = case peek st of
  Just '"' -> ok "\"" (advance 1 st)
  Just '$' -> ok "$" (advance 1 st)
  Just '\\' -> ok "\\" (advance 1 st)
  Just '/' -> ok "/" (advance 1 st)
  Just 'b' -> ok "\x08" (advance 1 st)
  Just 'f' -> ok "\x0C" (advance 1 st)
  Just 'n' -> ok "\n" (advance 1 st)
  Just 'r' -> ok "\r" (advance 1 st)
  Just 't' -> ok "\t" (advance 1 st)
  Just 'u' -> parseUnicodeEscape (advance 1 st)
  _ -> failAt st "Invalid escape sequence"

parseUnicodeEscape :: State -> Result String
parseUnicodeEscape st =
  if peek st == Just '{' then
    let
      start = st.pos + 1
      end = scanHex st.input st.len start
    in
      if end == start || SCU.charAt end st.input /= Just '}' then
        failAt st "Invalid braced unicode escape"
      else
        decodeHexCp st (SCU.slice start end st.input) (st { pos = end + 1 })
  else
    let
      start = st.pos
      end = start + 4
    in
      if end > st.len then failAt st "Truncated unicode escape"
      else
        let hexStr = SCU.slice start end st.input
        in if scanHex st.input end start == end then
             decodeHexCp st hexStr (st { pos = end })
           else
             failAt st "Invalid 4-digit unicode escape"

decodeHexCp :: State -> String -> State -> Result String
decodeHexCp errSt hexStr nextSt =
  case natParseHex hexStr >>= natToInt of
    Nothing -> failAt errSt "Invalid unicode code point"
    Just code ->
      if code > 0x10FFFD || (code >= 0xD800 && code <= 0xDFFF) then
        failAt errSt "Surrogate or out-of-range unicode code point"
      else case toEnum code of
        Nothing -> failAt errSt "Invalid unicode code point"
        Just cp -> ok (SCP.singleton cp) nextSt

-- Multiline single-quoted Text literals `''\n ... ''`

parseSingleQuoted :: State -> Result Chunks
parseSingleQuoted st = do
  st1 <-
    if startsWith st "''\n" then Right (advance 3 st)
    else if startsWith st "''\r\n" then Right (advance 4 st)
    else Left (mkError st "Multiline string `''` must be followed by a newline")
  raw <- go st1 chunksEmpty
  ok (toDoubleQuoted raw.val) raw.st
  where
  go s acc
    | s.pos >= s.len = failAt s "Unterminated multiline string `''`"
    | startsWith s "'''" = go (advance 3 s) (acc <> chunksFromText "''")
    | startsWith s "''${" = go (advance 4 s) (acc <> chunksFromText "${")
    | startsWith s "''" = ok acc (advance 2 s)
    | startsWith s "${" = do
        stE <- skipWhitespace (advance 2 s)
        eRes <- parseExpr stE
        stEnd <- skipWhitespace eRes.st
        stClose <- expectChar '}' stEnd
        go stClose (acc <> Chunks [ Tuple "" eRes.val ] "")
    | startsWith s "\r\n" = go (advance 2 s) (acc <> chunksFromText "\n")
    | otherwise =
        let
          start = s.pos
          scan i
            | i >= s.len = i
            | otherwise = case SCU.charAt i s.input of
                Just '\'' -> i
                Just '$' -> i
                Just '\r' -> i
                Just _ -> scan (i + 1)
                Nothing -> i
          end = scan start
        in
          if end == start then
            -- Single `'` or `$` or `\r` that didn't trigger special sequences above
            go (advance 1 s) (acc <> chunksFromText (SCU.slice start (start + 1) s.input))
          else
            go (s { pos = end }) (acc <> chunksFromText (SCU.slice start end s.input))

-- List literals `[1, 2, 3]` and `[]`

parseListLiteral :: State -> Result Expr
parseListLiteral st = do
  st1 <- expectChar '[' st
  st2 <- skipWhitespace st1
  st3 <-
    if peek st2 == Just ',' then skipWhitespace (advance 1 st2)
    else Right st2
  if peek st3 == Just ']' then
    ok (ListLit Nothing []) (advance 1 st3)
  else
    go st3 []
  where
  go s acc = do
    e <- parseExpr s
    let acc' = Array.snoc acc e.val
    s1 <- skipWhitespace e.st
    case peek s1 of
      Just ',' -> do
        s2 <- skipWhitespace (advance 1 s1)
        if peek s2 == Just ']' then ok (ListLit Nothing acc') (advance 1 s2)
        else go s2 acc'
      Just ']' -> ok (ListLit Nothing acc') (advance 1 s1)
      _ -> failAt s1 "Expected `,` or `]` in list literal"

-- Record types and literals: `{}`, `{=}`, `{ a : T }`, `{ a = 1, b.c = 2, pun }`

parseRecordLiteralOrType :: State -> Result Expr
parseRecordLiteralOrType st = do
  st1 <- expectChar '{' st
  st2 <- skipWhitespace st1
  st3 <-
    if peek st2 == Just ',' then skipWhitespace (advance 1 st2)
    else Right st2
  case peek st3 of
    Just '}' -> ok (Record Map.empty) (advance 1 st3)
    Just '=' -> do
      st4 <- skipWhitespace (advance 1 st3)
      st5 <-
        if peek st4 == Just ',' then skipWhitespace (advance 1 st4)
        else Right st4
      st6 <- expectChar '}' st5
      ok (RecordLit Map.empty) st6
    _ -> do
      -- Peek first field label and check whether `:` follows (record type) or `.`/`=`/`,`/`}` (record literal)
      firstLbl <- parseAnyLabelOrSome st3
      stAfterLbl <- skipWhitespace firstLbl.st
      if peek stAfterLbl == Just ':' && peekAt stAfterLbl 1 /= Just ':' then
        parseRecordTypeRest firstLbl.val (advance 1 stAfterLbl)
      else
        parseRecordLitRest firstLbl.val stAfterLbl

parseRecordTypeRest :: String -> State -> Result Expr
parseRecordTypeRest firstKey stAfterColon = do
  st1 <- skipWhitespace1 stAfterColon
  t0 <- parseExpr st1
  let m0 = Map.singleton firstKey t0.val
  st2 <- skipWhitespace t0.st
  go st2 m0
  where
  go s acc = case peek s of
    Just '}' -> ok (Record acc) (advance 1 s)
    Just ',' -> do
      s1 <- skipWhitespace (advance 1 s)
      if peek s1 == Just '}' then ok (Record acc) (advance 1 s1)
      else do
        lbl <- parseAnyLabelOrSome s1
        s2 <- skipWhitespace lbl.st
        s3 <- expectChar ':' s2
        s4 <- skipWhitespace1 s3
        t <- parseExpr s4
        s5 <- skipWhitespace t.st
        if Map.member lbl.val acc then
          failAt s1 ("Duplicate field `" <> lbl.val <> "` in record type")
        else
          go s5 (Map.insert lbl.val t.val acc)
    _ -> failAt s "Expected `,` or `}` in record type"

parseRecordLitRest :: String -> State -> Result Expr
parseRecordLitRest firstKey stAfterFirstLbl = do
  firstEntry <- parseRecordEntryRest firstKey stAfterFirstLbl
  let m0 = Map.singleton firstEntry.val.key firstEntry.val.expr
  st1 <- skipWhitespace firstEntry.st
  go st1 m0
  where
  go s acc = case peek s of
    Just '}' -> ok (RecordLit acc) (advance 1 s)
    Just ',' -> do
      s1 <- skipWhitespace (advance 1 s)
      if peek s1 == Just '}' then ok (RecordLit acc) (advance 1 s1)
      else do
        lbl <- parseAnyLabelOrSome s1
        s2 <- skipWhitespace lbl.st
        entry <- parseRecordEntryRest lbl.val s2
        let
          acc' = case Map.lookup entry.val.key acc of
            Nothing -> Map.insert entry.val.key entry.val.expr acc
            Just prev -> Map.insert entry.val.key (Combine (Just entry.val.key) prev entry.val.expr) acc
        s3 <- skipWhitespace entry.st
        go s3 acc'
    _ -> failAt s "Expected `,` or `}` in record literal"

parseRecordEntryRest :: String -> State -> Result { key :: String, expr :: Expr }
parseRecordEntryRest firstKey st = do
  dotted <- parseDottedLabels st [ firstKey ]
  let keys = dotted.val
  st1 <- skipWhitespace dotted.st
  if peek st1 == Just '=' then do
    st2 <- skipWhitespace (advance 1 st1)
    v <- parseExpr st2
    let nested = nestDotted keys v.val
    ok nested v.st
  else
    case keys of
      [ k ] -> ok { key: k, expr: Var (V k 0) } st1
      _ -> failAt st1 "Expected `=` after dotted record field"

parseDottedLabels :: State -> Array String -> Result (Array String)
parseDottedLabels st acc =
  if peek st == Just '.' then do
    st1 <- skipWhitespace (advance 1 st)
    lbl <- parseAnyLabelOrSome st1
    st2 <- skipWhitespace lbl.st
    parseDottedLabels st2 (Array.snoc acc lbl.val)
  else
    ok acc st

nestDotted :: Array String -> Expr -> { key :: String, expr :: Expr }
nestDotted keys val = case Array.uncons keys of
  Nothing -> { key: "", expr: val }
  Just { head: k0, tail: rest } ->
    { key: k0, expr: go rest }
  where
  go ks = case Array.uncons ks of
    Nothing -> val
    Just { head: k, tail: r } -> RecordLit (Map.singleton k (go r))

-- Union types `<>` and `< A : T | B >`

parseUnionType :: State -> Result Expr
parseUnionType st = do
  st1 <- expectChar '<' st
  st2 <- skipWhitespace st1
  st3 <-
    if peek st2 == Just '|' then skipWhitespace (advance 1 st2)
    else Right st2
  if peek st3 == Just '>' then
    ok (Union Map.empty) (advance 1 st3)
  else
    go st3 Map.empty
  where
  go s acc = do
    lbl <- parseAnyLabelOrSome s
    s1 <- skipWhitespace lbl.st
    altRes <-
      if peek s1 == Just ':' && peekAt s1 1 /= Just ':' then do
        s2 <- skipWhitespace1 (advance 1 s1)
        t <- parseExpr s2
        s3 <- skipWhitespace t.st
        ok (Just t.val) s3
      else
        ok Nothing s1
    if Map.member lbl.val acc then
      failAt s ("Duplicate union alternative `" <> lbl.val <> "`")
    else do
      let acc' = Map.insert lbl.val altRes.val acc
      case peek altRes.st of
        Just '|' -> do
          sNext <- skipWhitespace (advance 1 altRes.st)
          if peek sNext == Just '>' then ok (Union acc') (advance 1 sNext)
          else go sNext acc'
        Just '>' -> ok (Union acc') (advance 1 altRes.st)
        _ -> failAt altRes.st "Expected `|` or `>` in union type"

-- Helpers

expectChar :: Char -> State -> Either ParseError State
expectChar expected st = case peek st of
  Just c | c == expected -> Right (advance 1 st)
  _ -> Left (mkError st ("Expected `" <> SCU.singleton expected <> "`"))

expectKeyword :: String -> State -> Either ParseError State
expectKeyword kw st = case matchKeyword kw st of
  Just st' -> Right st'
  Nothing -> Left (mkError st ("Expected keyword `" <> kw <> "`"))
