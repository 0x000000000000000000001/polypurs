module Jq.Parser
  ( parseQuery
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Jq.Ast (AssignOp(..), BinOp(..), Expr(..), FuncDef, FuncParam(..), ObjEntry(..), ObjPatEntry(..), Pattern(..), StrPart(..))
import Jq.Json (JValue(..))
import Jq.Lexer (TokKind(..), Token, keywordName, tokenize)

type PRes a = Either String (Tuple a Int)

parseQuery :: String -> Either String Expr
parseQuery src = do
  toks <- tokenize src
  Tuple expr idx <- parseExpr toks 0
  let t = peek toks idx
  if t.kind == TokEOF then Right expr
  else Left ("Unexpected token at position " <> show t.pos)

peek :: Array Token -> Int -> Token
peek toks i = case Array.index toks i of
  Just t -> t
  Nothing -> { kind: TokEOF, pos: -1, adjacent: false }

expect :: Array Token -> Int -> TokKind -> String -> Either String Int
expect toks i k msg =
  let
    t = peek toks i
  in
    if t.kind == k then Right (i + 1)
    else Left (msg <> " at position " <> show t.pos)

-- | Top-level expression: optional `def` chain, `label`, then pipe.
parseExpr :: Array Token -> Int -> PRes Expr
parseExpr toks i = case (peek toks i).kind of
  TokKwDef -> parseDef toks i
  TokKwLabel -> parseLabel toks i
  _ -> parsePipe toks i

parseDef :: Array Token -> Int -> PRes Expr
parseDef toks i0 = do
  let tName = peek toks (i0 + 1)
  Tuple name i1 <- case tName.kind of
    TokIdent s -> Right (Tuple s (i0 + 2))
    _ -> Left ("Expected function name after 'def' at position " <> show tName.pos)
  Tuple params i2 <-
    if (peek toks i1).kind == TokLParen then parseDefParams toks (i1 + 1)
    else Right (Tuple [] i1)
  i3 <- expect toks i2 TokColon "Expected ':' after function header"
  Tuple body i4 <- parseExpr toks i3
  i5 <- expect toks i4 TokSemi "Expected ';' after function body"
  Tuple rest i6 <- parseExpr toks i5
  let defRec :: FuncDef
      defRec = { name, params, body }
  Right (Tuple (EDef defRec rest) i6)

parseDefParams :: Array Token -> Int -> PRes (Array FuncParam)
parseDefParams toks i0 = go i0 Nil
  where
  go i acc = do
    let t = peek toks i
    Tuple param i1 <- case t.kind of
      TokIdent s -> Right (Tuple (ParamFilter s) (i + 1))
      TokVar s -> Right (Tuple (ParamValue s) (i + 1))
      _ -> Left ("Expected parameter name in 'def' at position " <> show t.pos)
    let acc' = Cons param acc
    case (peek toks i1).kind of
      TokSemi -> go (i1 + 1) acc'
      TokRParen -> Right (Tuple (Array.fromFoldable (List.reverse acc')) (i1 + 1))
      _ -> Left ("Expected ';' or ')' in 'def' parameter list at position " <> show (peek toks i1).pos)

parseLabel :: Array Token -> Int -> PRes Expr
parseLabel toks i0 = do
  let tVar = peek toks (i0 + 1)
  Tuple name i1 <- case tVar.kind of
    TokVar s -> Right (Tuple s (i0 + 2))
    _ -> Left ("Expected '$label' after 'label' at position " <> show tVar.pos)
  i2 <- expect toks i1 TokPipe "Expected '|' after label variable"
  Tuple body i3 <- parseExpr toks i2
  Right (Tuple (ELabel name body) i3)

-- | Pipe (`|`): right-associative, lowest precedence below `,`.
parsePipe :: Array Token -> Int -> PRes Expr
parsePipe toks i0 = do
  Tuple lhs i1 <- parseComma toks i0
  case (peek toks i1).kind of
    TokPipe -> do
      Tuple rhs i2 <- parseExpr toks (i1 + 1)
      Right (Tuple (EPipe lhs rhs) i2)
    _ -> Right (Tuple lhs i1)

-- | Comma (`,`): left-associative.
-- | Each comma item may bind `expr as pattern | body` (jq precedence).
parseComma :: Array Token -> Int -> PRes Expr
parseComma toks i0 = do
  Tuple first i1 <- parseCommaItem toks i0
  go first i1
  where
  go lhs i = case (peek toks i).kind of
    TokComma -> do
      Tuple rhs i2 <- parseCommaItem toks (i + 1)
      go (EComma lhs rhs) i2
    _ -> Right (Tuple lhs i)

parseCommaItem :: Array Token -> Int -> PRes Expr
parseCommaItem toks i0 = case (peek toks i0).kind of
  TokKwDef -> parseDef toks i0
  TokKwLabel -> parseLabel toks i0
  _ -> do
    Tuple expr i1 <- parseAlt toks i0
    case (peek toks i1).kind of
      TokKwAs -> do
        Tuple pat i2 <- parsePattern toks (i1 + 1)
        i3 <- expect toks i2 TokPipe "Expected '|' after 'as' pattern"
        Tuple body i4 <- parseExpr toks i3
        Right (Tuple (EAs expr pat body) i4)
      _ -> Right (Tuple expr i1)

-- | Object literal value (`ExpD` in jq grammar): pipe chain of unary/postfix terms,
-- | rejecting unparenthesized commas, binary ops, if/try/reduce/foreach/def/label/as.
parseObjectValue :: Array Token -> Int -> PRes Expr
parseObjectValue toks i0 = do
  Tuple lhs i1 <- parseObjUnary toks i0
  case (peek toks i1).kind of
    TokPipe -> do
      Tuple rhs i2 <- parseObjectValue toks (i1 + 1)
      Right (Tuple (EPipe lhs rhs) i2)
    _ -> Right (Tuple lhs i1)

parseObjUnary :: Array Token -> Int -> PRes Expr
parseObjUnary toks i0 = case (peek toks i0).kind of
  TokMinus -> do
    Tuple e i1 <- parseObjUnary toks (i0 + 1)
    Right (Tuple (EUnaryNeg e) i1)
  _ -> parseObjPostfix toks i0

parseObjPostfix :: Array Token -> Int -> PRes Expr
parseObjPostfix toks i0 = do
  Tuple base i1 <- parseTerm toks i0
  parsePostfixLoop toks base i1

-- | Alternative (`//`): right-associative (higher than `,`, lower than assignment).
parseAlt :: Array Token -> Int -> PRes Expr
parseAlt toks i0 = do
  Tuple lhs i1 <- parseAssign toks i0
  case (peek toks i1).kind of
    TokAlt -> do
      let nextI = i1 + 1
      Tuple rhs i2 <- case (peek toks nextI).kind of
        TokKwDef -> parseDef toks nextI
        TokKwLabel -> parseLabel toks nextI
        _ -> parseAlt toks nextI
      Right (Tuple (EBinOp OpAlt lhs rhs) i2)
    _ -> Right (Tuple lhs i1)

-- | Update / assignment operators: `=`, `|=`, `+=`, `-=`, `*=`, `/=`, `%=`, `//=`.
-- | Non-associative, higher precedence than `//`, lower than `or`.
parseAssign :: Array Token -> Int -> PRes Expr
parseAssign toks i0 = do
  Tuple lhs i1 <- parseOr toks i0
  case assignOpOf (peek toks i1).kind of
    Just op -> do
      Tuple rhs i2 <- parseOr toks (i1 + 1)
      Right (Tuple (EAssign op lhs rhs) i2)
    Nothing -> Right (Tuple lhs i1)

assignOpOf :: TokKind -> Maybe AssignOp
assignOpOf = case _ of
  TokEq -> Just AsgEq
  TokPipeEq -> Just AsgPipe
  TokPlusEq -> Just AsgAdd
  TokMinusEq -> Just AsgSub
  TokStarEq -> Just AsgMul
  TokSlashEq -> Just AsgDiv
  TokPercentEq -> Just AsgMod
  TokAltEq -> Just AsgAlt
  _ -> Nothing

-- | Logical `or`: left-associative.
parseOr :: Array Token -> Int -> PRes Expr
parseOr toks i0 = do
  Tuple first i1 <- parseAnd toks i0
  go first i1
  where
  go lhs i = case (peek toks i).kind of
    TokKwOr -> do
      Tuple rhs i2 <- parseAnd toks (i + 1)
      go (EBinOp OpOr lhs rhs) i2
    _ -> Right (Tuple lhs i)

-- | Logical `and`: left-associative.
parseAnd :: Array Token -> Int -> PRes Expr
parseAnd toks i0 = do
  Tuple first i1 <- parseCmp toks i0
  go first i1
  where
  go lhs i = case (peek toks i).kind of
    TokKwAnd -> do
      Tuple rhs i2 <- parseCmp toks (i + 1)
      go (EBinOp OpAnd lhs rhs) i2
    _ -> Right (Tuple lhs i)

-- | Comparison operators: `==`, `!=`, `<`, `<=`, `>`, `>=`.
parseCmp :: Array Token -> Int -> PRes Expr
parseCmp toks i0 = do
  Tuple lhs i1 <- parseAdd toks i0
  case cmpOpOf (peek toks i1).kind of
    Just op -> do
      Tuple rhs i2 <- parseAdd toks (i1 + 1)
      Right (Tuple (EBinOp op lhs rhs) i2)
    Nothing -> Right (Tuple lhs i1)

cmpOpOf :: TokKind -> Maybe BinOp
cmpOpOf = case _ of
  TokEqEq -> Just OpEq
  TokNotEq -> Just OpNe
  TokLt -> Just OpLt
  TokLe -> Just OpLe
  TokGt -> Just OpGt
  TokGe -> Just OpGe
  _ -> Nothing

-- | Additive: `+`, `-` (left-associative).
parseAdd :: Array Token -> Int -> PRes Expr
parseAdd toks i0 = do
  Tuple first i1 <- parseMul toks i0
  go first i1
  where
  go lhs i = case (peek toks i).kind of
    TokPlus -> do
      Tuple rhs i2 <- parseMul toks (i + 1)
      go (EBinOp OpAdd lhs rhs) i2
    TokMinus -> do
      Tuple rhs i2 <- parseMul toks (i + 1)
      go (EBinOp OpSub lhs rhs) i2
    _ -> Right (Tuple lhs i)

-- | Multiplicative: `*`, `/`, `%` (left-associative).
parseMul :: Array Token -> Int -> PRes Expr
parseMul toks i0 = do
  Tuple first i1 <- parseUnary toks i0
  go first i1
  where
  go lhs i = case (peek toks i).kind of
    TokStar -> do
      Tuple rhs i2 <- parseUnary toks (i + 1)
      go (EBinOp OpMul lhs rhs) i2
    TokSlash -> do
      Tuple rhs i2 <- parseUnary toks (i + 1)
      go (EBinOp OpDiv lhs rhs) i2
    TokPercent -> do
      Tuple rhs i2 <- parseUnary toks (i + 1)
      go (EBinOp OpMod lhs rhs) i2
    _ -> Right (Tuple lhs i)

-- | Unary negation `-e`. (Unary `+` is not valid in jq.)
parseUnary :: Array Token -> Int -> PRes Expr
parseUnary toks i0 = case (peek toks i0).kind of
  TokMinus -> do
    Tuple e i1 <- parseUnary toks (i0 + 1)
    Right (Tuple (EUnaryNeg e) i1)
  _ -> parsePostfix toks i0

-- | Postfix indexing / field / slice / iterate / optional `?`.
parsePostfix :: Array Token -> Int -> PRes Expr
parsePostfix toks i0 = do
  Tuple base i1 <- parsePrimary toks i0
  parsePostfixLoop toks base i1

parsePostfixLoop :: Array Token -> Expr -> Int -> PRes Expr
parsePostfixLoop toks expr i =
  let
    t = peek toks i
  in
    case t.kind of
      TokQuestion ->
        parsePostfixLoop toks (EOpt expr) (i + 1)
      TokLBracket -> do
        Tuple stepExpr i2 <- parseBracketStep toks expr (i + 1)
        parsePostfixLoop toks stepExpr i2
      TokDot -> do
        let tNext = peek toks (i + 1)
        case parseDotTarget toks expr (i + 1) tNext of
          Just res -> do
            Tuple stepExpr i2 <- res
            parsePostfixLoop toks stepExpr i2
          Nothing -> Right (Tuple expr i)
      _ -> Right (Tuple expr i)

consumeOptFlag :: Array Token -> Int -> Tuple Boolean Int
consumeOptFlag toks i =
  if (peek toks i).kind == TokQuestion then
    let Tuple _ nextI = consumeOptFlag toks (i + 1) in Tuple true nextI
  else Tuple false i

chainStep :: Expr -> Expr -> Expr
chainStep EIdentity step = step
chainStep base step = EPipe base step

parseDotTarget :: Array Token -> Expr -> Int -> Token -> Maybe (PRes Expr)
parseDotTarget toks base i tNext = case tNext.kind of
  TokIdent s ->
    if tNext.adjacent then
      Just $
        let
          Tuple opt i2 = consumeOptFlag toks (i + 1)
          step = if opt then EOpt (EField s) else EField s
        in
          Right (Tuple (chainStep base step) i2)
    else Nothing
  TokStr s -> Just $
    let
      Tuple opt i2 = consumeOptFlag toks (i + 1)
      step = if opt then EOpt (EField s) else EField s
    in
      Right (Tuple (chainStep base step) i2)
  TokStrStart -> Just (do
    Tuple interpExpr i2 <- parseInterpStr toks i
    let Tuple opt i3 = consumeOptFlag toks i2
    Right (Tuple (EIndex opt base interpExpr) i3))
  _ ->
    if tNext.adjacent then
      case keywordName tNext.kind of
        Just kw -> Just $
          let
            Tuple opt i2 = consumeOptFlag toks (i + 1)
            step = if opt then EOpt (EField kw) else EField kw
          in
            Right (Tuple (chainStep base step) i2)
        Nothing -> Nothing
    else Nothing

-- | Parses `[...]`: `[]` (iterate), `[expr]` (index), `[a:b]`, `[a:]`, `[:b]`.
parseBracketStep :: Array Token -> Expr -> Int -> PRes Expr
parseBracketStep toks base i0 =
  case (peek toks i0).kind of
    TokRBracket ->
      let
        Tuple opt i2 = consumeOptFlag toks (i0 + 1)
        step = if opt then EOpt EEach else EEach
      in
        Right (Tuple (chainStep base step) i2)
    TokColon -> do
      Tuple endExpr i1 <- parseExpr toks (i0 + 1)
      i2 <- expect toks i1 TokRBracket "Expected ']' after slice end"
      let Tuple opt i3 = consumeOptFlag toks i2
      Right (Tuple (ESlice opt base Nothing (Just endExpr)) i3)
    _ -> do
      Tuple firstExpr i1 <- parseExpr toks i0
      case (peek toks i1).kind of
        TokColon ->
          if (peek toks (i1 + 1)).kind == TokRBracket then
            let Tuple opt i3 = consumeOptFlag toks (i1 + 2) in
            Right (Tuple (ESlice opt base (Just firstExpr) Nothing) i3)
          else do
            Tuple endExpr i2 <- parseExpr toks (i1 + 1)
            i3 <- expect toks i2 TokRBracket "Expected ']' after slice end"
            let Tuple opt i4 = consumeOptFlag toks i3
            Right (Tuple (ESlice opt base (Just firstExpr) (Just endExpr)) i4)
        TokRBracket ->
          let Tuple opt i2 = consumeOptFlag toks (i1 + 1) in
          Right (Tuple (EIndex opt base firstExpr) i2)
        _ -> Left ("Expected ']' or ':' in bracket expression at position " <> show (peek toks i1).pos)

parsePrimary :: Array Token -> Int -> PRes Expr
parsePrimary toks i0 = case (peek toks i0).kind of
  TokKwIf -> parseIf toks i0
  TokKwTry -> parseTry toks i0
  TokKwReduce -> parseReduce toks i0
  TokKwForeach -> parseForeach toks i0
  _ -> parseTerm toks i0

parseTerm :: Array Token -> Int -> PRes Expr
parseTerm toks i0 =
  let
    t = peek toks i0
  in
    case t.kind of
      TokDot ->
        let
          tNext = peek toks (i0 + 1)
        in
          case parseDotTarget toks EIdentity (i0 + 1) tNext of
            Just res -> res
            Nothing -> Right (Tuple EIdentity (i0 + 1))
      TokDotDot -> Right (Tuple ERecurse (i0 + 1))
      TokKwNull -> Right (Tuple (ELit JNull) (i0 + 1))
      TokKwTrue -> Right (Tuple (ELit (JBool true)) (i0 + 1))
      TokKwFalse -> Right (Tuple (ELit (JBool false)) (i0 + 1))
      TokNum n -> Right (Tuple (ELit (JNum n)) (i0 + 1))
      TokStr s -> Right (Tuple (ELit (JStr s)) (i0 + 1))
      TokStrStart -> parseInterpStr toks i0
      TokVar name -> Right (Tuple (EVar name) (i0 + 1))
      TokFormat fmt ->
        case (peek toks (i0 + 1)).kind of
          TokStr s -> Right (Tuple (ELit (JStr s)) (i0 + 2))
          TokStrStart -> parseFormattedInterpStr toks fmt (i0 + 1)
          _ -> Right (Tuple (EFormat fmt) (i0 + 1))
      TokLParen -> do
        Tuple e i1 <- parseExpr toks (i0 + 1)
        i2 <- expect toks i1 TokRParen "Expected ')'"
        Right (Tuple e i2)
      TokLBracket ->
        if (peek toks (i0 + 1)).kind == TokRBracket then
          Right (Tuple (EArr Nothing) (i0 + 2))
        else do
          Tuple e i1 <- parseExpr toks (i0 + 1)
          i2 <- expect toks i1 TokRBracket "Expected ']' in array construction"
          Right (Tuple (EArr (Just e)) i2)
      TokLBrace -> parseObjectLiteral toks (i0 + 1)
      TokKwBreak ->
        let
          tVar = peek toks (i0 + 1)
        in
          case tVar.kind of
            TokVar name -> Right (Tuple (EBreak name) (i0 + 2))
            _ -> Left ("Expected '$label' after 'break' at position " <> show tVar.pos)
      TokIdent name ->
        if (peek toks (i0 + 1)).kind == TokLParen then do
          Tuple args i2 <- parseCallArgs toks (i0 + 2)
          Right (Tuple (ECall name args) i2)
        else
          Right (Tuple (ECall name []) (i0 + 1))
      _ -> Left ("Unexpected token in expression at position " <> show t.pos)

parseCallArgs :: Array Token -> Int -> PRes (Array Expr)
parseCallArgs toks i0 =
  if (peek toks i0).kind == TokRParen then
    Left ("Unexpected ')' in empty function argument list at position " <> show (peek toks i0).pos)
  else go i0 Nil
  where
  go i acc = do
    Tuple arg i1 <- parseExpr toks i
    let acc' = Cons arg acc
    case (peek toks i1).kind of
      TokSemi -> go (i1 + 1) acc'
      TokRParen -> Right (Tuple (Array.fromFoldable (List.reverse acc')) (i1 + 1))
      _ -> Left ("Expected ';' or ')' in function arguments at position " <> show (peek toks i1).pos)

parseInterpStr :: Array Token -> Int -> PRes Expr
parseInterpStr toks i0 = go (i0 + 1) Nil
  where
  go i acc = case (peek toks i).kind of
    TokStrEnd -> Right (Tuple (EStrInterp (Array.fromFoldable (List.reverse acc))) (i + 1))
    TokStrChunk s -> go (i + 1) (Cons (StrLit s) acc)
    TokInterpStart -> do
      Tuple e i1 <- parseExpr toks (i + 1)
      i2 <- expect toks i1 TokInterpEnd "Expected ')' closing string interpolation"
      go i2 (Cons (StrInterp e) acc)
    _ -> Left ("Malformed interpolated string at position " <> show (peek toks i).pos)

parseFormattedInterpStr :: Array Token -> String -> Int -> PRes Expr
parseFormattedInterpStr toks fmt i0 = go (i0 + 1) Nil
  where
  go i acc = case (peek toks i).kind of
    TokStrEnd -> Right (Tuple (EStrInterp (Array.fromFoldable (List.reverse acc))) (i + 1))
    TokStrChunk s -> go (i + 1) (Cons (StrLit s) acc)
    TokInterpStart -> do
      Tuple e i1 <- parseExpr toks (i + 1)
      i2 <- expect toks i1 TokInterpEnd "Expected ')' closing formatted string interpolation"
      go i2 (Cons (StrInterp (EPipe e (EFormat fmt))) acc)
    _ -> Left ("Malformed formatted string at position " <> show (peek toks i).pos)

parseObjectLiteral :: Array Token -> Int -> PRes Expr
parseObjectLiteral toks i0 =
  if (peek toks i0).kind == TokRBrace then Right (Tuple (EObj []) (i0 + 1))
  else go i0 Nil
  where
  go i acc = do
    Tuple entry i1 <- parseObjectEntry toks i
    let acc' = Cons entry acc
    case (peek toks i1).kind of
      TokComma ->
        if (peek toks (i1 + 1)).kind == TokRBrace then
          Right (Tuple (EObj (Array.fromFoldable (List.reverse acc'))) (i1 + 2))
        else go (i1 + 1) acc'
      TokRBrace -> Right (Tuple (EObj (Array.fromFoldable (List.reverse acc'))) (i1 + 1))
      _ -> Left ("Expected ',' or '}' in object literal at position " <> show (peek toks i1).pos)

parseObjectEntry :: Array Token -> Int -> PRes ObjEntry
parseObjectEntry toks i0 =
  let
    t = peek toks i0
  in
    case t.kind of
      TokLParen -> do
        Tuple keyExpr i1 <- parseExpr toks (i0 + 1)
        i2 <- expect toks i1 TokRParen "Expected ')' after dynamic object key"
        i3 <- expect toks i2 TokColon "Expected ':' after dynamic object key"
        Tuple valExpr i4 <- parseObjectValue toks i3
        Right (Tuple (ObjKeyExpr keyExpr valExpr) i4)
      TokVar name ->
        if (peek toks (i0 + 1)).kind == TokColon then do
          Tuple valExpr i2 <- parseObjectValue toks (i0 + 2)
          Right (Tuple (ObjKeyExpr (EVar name) valExpr) i2)
        else
          Right (Tuple (ObjShorthandVar name) (i0 + 1))
      TokStr s ->
        if (peek toks (i0 + 1)).kind == TokColon then do
          Tuple valExpr i2 <- parseObjectValue toks (i0 + 2)
          Right (Tuple (ObjKeyLit s valExpr) i2)
        else
          Right (Tuple (ObjShorthandKey s) (i0 + 1))
      TokStrStart -> do
        Tuple keyExpr i1 <- parseInterpStr toks i0
        if (peek toks i1).kind == TokColon then do
          Tuple valExpr i2 <- parseObjectValue toks (i1 + 1)
          Right (Tuple (ObjKeyExpr keyExpr valExpr) i2)
        else
          -- Shorthand {"\(k)"} evaluates k once and indexes input by k.
          Right (Tuple (ObjShorthandExpr keyExpr) i1)
      TokIdent name ->
        if (peek toks (i0 + 1)).kind == TokColon then do
          Tuple valExpr i2 <- parseObjectValue toks (i0 + 2)
          Right (Tuple (ObjKeyLit name valExpr) i2)
        else
          Right (Tuple (ObjShorthandKey name) (i0 + 1))
      _ ->
        case keywordName t.kind of
          Just kw ->
            if (peek toks (i0 + 1)).kind == TokColon then do
              Tuple valExpr i2 <- parseObjectValue toks (i0 + 2)
              Right (Tuple (ObjKeyLit kw valExpr) i2)
            else
              Right (Tuple (ObjShorthandKey kw) (i0 + 1))
          Nothing -> Left ("Expected object key at position " <> show t.pos)

parseIf :: Array Token -> Int -> PRes Expr
parseIf toks i0 = do
  Tuple cond i1 <- parseExpr toks (i0 + 1)
  i2 <- expect toks i1 TokKwThen "Expected 'then' in if-expression"
  Tuple thenBr i3 <- parseExpr toks i2
  Tuple elifs i4 <- parseElifs toks i3 Nil
  case (peek toks i4).kind of
    TokKwElse -> do
      Tuple elseBr i5 <- parseExpr toks (i4 + 1)
      i6 <- expect toks i5 TokKwEnd "Expected 'end' closing if-expression"
      Right (Tuple (EIf cond thenBr elifs (Just elseBr)) i6)
    TokKwEnd ->
      Right (Tuple (EIf cond thenBr elifs Nothing) (i4 + 1))
    _ -> Left ("Expected 'elif', 'else', or 'end' at position " <> show (peek toks i4).pos)

parseElifs :: Array Token -> Int -> List (Tuple Expr Expr) -> PRes (Array (Tuple Expr Expr))
parseElifs toks i acc = case (peek toks i).kind of
  TokKwElif -> do
    Tuple c i1 <- parseExpr toks (i + 1)
    i2 <- expect toks i1 TokKwThen "Expected 'then' after 'elif'"
    Tuple b i3 <- parseExpr toks i2
    parseElifs toks i3 (Cons (Tuple c b) acc)
  _ -> Right (Tuple (Array.fromFoldable (List.reverse acc)) i)

parseTry :: Array Token -> Int -> PRes Expr
parseTry toks i0 = do
  Tuple body i1 <- parseUnary toks (i0 + 1)
  case (peek toks i1).kind of
    TokKwCatch -> do
      Tuple handler i2 <- parseUnary toks (i1 + 1)
      Right (Tuple (ETry body (Just handler)) i2)
    _ -> Right (Tuple (ETry body Nothing) i1)

parseReduce :: Array Token -> Int -> PRes Expr
parseReduce toks i0 = do
  Tuple srcExpr i1 <- parseAlt toks (i0 + 1)
  i2 <- expect toks i1 TokKwAs "Expected 'as' in reduce expression"
  Tuple pat i3 <- parsePattern toks i2
  i4 <- expect toks i3 TokLParen "Expected '(' in reduce expression"
  Tuple initExpr i5 <- parseExpr toks i4
  i6 <- expect toks i5 TokSemi "Expected ';' between init and update in reduce"
  Tuple updExpr i7 <- parseExpr toks i6
  i8 <- expect toks i7 TokRParen "Expected ')' closing reduce expression"
  Right (Tuple (EReduce srcExpr pat initExpr updExpr) i8)

parseForeach :: Array Token -> Int -> PRes Expr
parseForeach toks i0 = do
  Tuple srcExpr i1 <- parseAlt toks (i0 + 1)
  i2 <- expect toks i1 TokKwAs "Expected 'as' in foreach expression"
  Tuple pat i3 <- parsePattern toks i2
  i4 <- expect toks i3 TokLParen "Expected '(' in foreach expression"
  Tuple initExpr i5 <- parseExpr toks i4
  i6 <- expect toks i5 TokSemi "Expected ';' between init and update in foreach"
  Tuple updExpr i7 <- parseExpr toks i6
  case (peek toks i7).kind of
    TokSemi -> do
      Tuple extExpr i8 <- parseExpr toks (i7 + 1)
      i9 <- expect toks i8 TokRParen "Expected ')' closing foreach expression"
      Right (Tuple (EForeach srcExpr pat initExpr updExpr (Just extExpr)) i9)
    TokRParen ->
      Right (Tuple (EForeach srcExpr pat initExpr updExpr Nothing) (i7 + 1))
    _ -> Left ("Expected ';' or ')' in foreach expression at position " <> show (peek toks i7).pos)

parsePattern :: Array Token -> Int -> PRes Pattern
parsePattern toks i0 = do
  Tuple first i1 <- parsePatternAtom toks i0
  case (peek toks i1).kind of
    TokPatAlt -> do
      Tuple second i2 <- parsePattern toks (i1 + 1)
      Right (Tuple (PatAlt first second) i2)
    _ -> Right (Tuple first i1)

parsePatternAtom :: Array Token -> Int -> PRes Pattern
parsePatternAtom toks i0 =
  let
    t = peek toks i0
  in
    case t.kind of
      TokVar name -> Right (Tuple (PatVar name) (i0 + 1))
      TokLBracket -> parseArrPattern toks (i0 + 1)
      TokLBrace -> parseObjPattern toks (i0 + 1)
      _ -> Left ("Expected destructuring pattern ($var, [...], or {...}) at position " <> show t.pos)

parseArrPattern :: Array Token -> Int -> PRes Pattern
parseArrPattern toks i0 =
  if (peek toks i0).kind == TokRBracket then
    Left ("Empty array destructuring pattern at position " <> show (peek toks i0).pos)
  else go i0 Nil
  where
  go i acc = do
    Tuple p i1 <- parsePatternAtom toks i
    let acc' = Cons p acc
    case (peek toks i1).kind of
      TokComma -> go (i1 + 1) acc'
      TokRBracket -> Right (Tuple (PatArr (Array.fromFoldable (List.reverse acc'))) (i1 + 1))
      _ -> Left ("Expected ',' or ']' in array pattern at position " <> show (peek toks i1).pos)

parseObjPattern :: Array Token -> Int -> PRes Pattern
parseObjPattern toks i0 =
  if (peek toks i0).kind == TokRBrace then
    Left ("Empty object destructuring pattern at position " <> show (peek toks i0).pos)
  else go i0 Nil
  where
  go i acc = do
    Tuple entry i1 <- parseObjPatEntry toks i
    let acc' = Cons entry acc
    case (peek toks i1).kind of
      TokComma -> go (i1 + 1) acc'
      TokRBrace -> Right (Tuple (PatObj (Array.fromFoldable (List.reverse acc'))) (i1 + 1))
      _ -> Left ("Expected ',' or '}' in object pattern at position " <> show (peek toks i1).pos)

parseObjPatEntry :: Array Token -> Int -> PRes ObjPatEntry
parseObjPatEntry toks i0 =
  let
    t = peek toks i0
  in
    case t.kind of
      TokVar name ->
        if (peek toks (i0 + 1)).kind == TokColon then do
          Tuple p i2 <- parsePatternAtom toks (i0 + 2)
          Right (Tuple (PatKeyVar name (Just p)) i2)
        else
          Right (Tuple (PatKeyVar name Nothing) (i0 + 1))
      TokIdent name -> do
        i1 <- expect toks (i0 + 1) TokColon "Expected ':' after key in object pattern"
        Tuple p i2 <- parsePatternAtom toks i1
        Right (Tuple (PatKeyLit name p) i2)
      TokStr name -> do
        i1 <- expect toks (i0 + 1) TokColon "Expected ':' after string key in object pattern"
        Tuple p i2 <- parsePatternAtom toks i1
        Right (Tuple (PatKeyLit name p) i2)
      TokLParen -> do
        Tuple kExpr i1 <- parseExpr toks (i0 + 1)
        i2 <- expect toks i1 TokRParen "Expected ')' after dynamic key in object pattern"
        i3 <- expect toks i2 TokColon "Expected ':' after dynamic key in object pattern"
        Tuple p i4 <- parsePatternAtom toks i3
        Right (Tuple (PatKeyExpr kExpr p) i4)
      _ ->
        case keywordName t.kind of
          Just kw -> do
            i1 <- expect toks (i0 + 1) TokColon "Expected ':' after keyword key in object pattern"
            Tuple p i2 <- parsePatternAtom toks i1
            Right (Tuple (PatKeyLit kw p) i2)
          Nothing -> Left ("Expected key in object pattern at position " <> show t.pos)
