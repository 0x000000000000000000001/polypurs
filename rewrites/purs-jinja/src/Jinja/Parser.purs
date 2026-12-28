module Jinja.Parser
  ( parseTemplate
  , parseExprTokens
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Jinja.Ast (BinOp(..), Expr(..), Literal(..), MacroDef, Node(..), Template, UnaryOp(..))
import Jinja.Lexer (ExprTok(..), TemplateTok(..))
import Partial.Unsafe (unsafePartial)

-- ---------------------------------------------------------------------------
-- Expression Parser
-- ---------------------------------------------------------------------------

type ExprCursor =
  { toks :: Array ExprTok
  , len :: Int
  , pos :: Int
  }

type ERes a = Either String { val :: a, cur :: ExprCursor }

peekE :: ExprCursor -> Maybe ExprTok
peekE c =
  if c.pos < c.len then Just (unsafePartial (Array.unsafeIndex c.toks c.pos))
  else Nothing

peekAtE :: ExprCursor -> Int -> Maybe ExprTok
peekAtE c off =
  let i = c.pos + off
  in if i >= 0 && i < c.len then Just (unsafePartial (Array.unsafeIndex c.toks i))
     else Nothing

advE :: ExprCursor -> ExprCursor
advE c = c { pos = c.pos + 1 }

parseExprTokens :: Array ExprTok -> Either String Expr
parseExprTokens toks =
  let cur0 = { toks, len: Array.length toks, pos: 0 }
  in do
    r <- parseExpr cur0
    if r.cur.pos == r.cur.len then Right r.val
    else Left "Unexpected trailing tokens in expression"

parseExpr :: ExprCursor -> ERes Expr
parseExpr c = parseCondExpr c

parseCondExpr :: ExprCursor -> ERes Expr
parseCondExpr c0 = do
  r1 <- parseOr c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: expr1, cur: c1 }) =
    case peekE c1 of
      Just (ETIdent "if") ->
        case parseOr (advE c1) of
          Left err -> Done (Left err)
          Right { val: cond, cur: c2 } ->
            case peekE c2 of
              Just (ETIdent "else") ->
                case parseCondExpr (advE c2) of
                  Left err -> Done (Left err)
                  Right { val: expr3, cur: c3 } ->
                    Loop (Right { val: ETernary expr1 cond (Just expr3), cur: c3 })
              _ ->
                Loop (Right { val: ETernary expr1 cond Nothing, cur: c2 })
      _ -> Done (Right { val: expr1, cur: c1 })

parseOr :: ExprCursor -> ERes Expr
parseOr c0 = do
  r1 <- parseAnd c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: lhs, cur: c1 }) =
    case peekE c1 of
      Just (ETIdent "or") ->
        case parseAnd (advE c1) of
          Left err -> Done (Left err)
          Right { val: rhs, cur: c2 } ->
            Loop (Right { val: EBin BOr lhs rhs, cur: c2 })
      _ -> Done (Right { val: lhs, cur: c1 })

parseAnd :: ExprCursor -> ERes Expr
parseAnd c0 = do
  r1 <- parseNot c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: lhs, cur: c1 }) =
    case peekE c1 of
      Just (ETIdent "and") ->
        case parseNot (advE c1) of
          Left err -> Done (Left err)
          Right { val: rhs, cur: c2 } ->
            Loop (Right { val: EBin BAnd lhs rhs, cur: c2 })
      _ -> Done (Right { val: lhs, cur: c1 })

parseNot :: ExprCursor -> ERes Expr
parseNot c0 =
  case peekE c0 of
    Just (ETIdent "not") -> do
      r <- parseNot (advE c0)
      Right { val: EUnary UNot r.val, cur: r.cur }
    _ -> parseCompare c0

parseCompare :: ExprCursor -> ERes Expr
parseCompare c0 = do
  r1 <- parseMath1 c0
  tailRec go (Right { acc: r1.val, prev: r1.val, hasOp: false, cur: r1.cur })
  where
  go (Left err) = Done (Left err)
  go (Right st) =
    case matchCompareOp st.cur of
      Nothing -> Done (Right { val: st.acc, cur: st.cur })
      Just { op, nextCur } ->
        case parseMath1 nextCur of
          Left err -> Done (Left err)
          Right { val: rhs, cur: c2 } ->
            let
              cmp = EBin op st.prev rhs
              nextAcc = if st.hasOp then EBin BAnd st.acc cmp else cmp
            in
              Loop (Right { acc: nextAcc, prev: rhs, hasOp: true, cur: c2 })

matchCompareOp :: ExprCursor -> Maybe { op :: BinOp, nextCur :: ExprCursor }
matchCompareOp c = case peekE c of
  Just ETEq -> Just { op: BEq, nextCur: advE c }
  Just ETNe -> Just { op: BNe, nextCur: advE c }
  Just ETLt -> Just { op: BLt, nextCur: advE c }
  Just ETLe -> Just { op: BLe, nextCur: advE c }
  Just ETGt -> Just { op: BGt, nextCur: advE c }
  Just ETGe -> Just { op: BGe, nextCur: advE c }
  Just (ETIdent "in") -> Just { op: BIn, nextCur: advE c }
  Just (ETIdent "not") ->
    case peekAtE c 1 of
      Just (ETIdent "in") -> Just { op: BNotIn, nextCur: advE (advE c) }
      _ -> Nothing
  _ -> Nothing

parseMath1 :: ExprCursor -> ERes Expr
parseMath1 c0 = do
  r1 <- parseConcat c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: lhs, cur: c1 }) =
    case peekE c1 of
      Just ETPlus -> step BAdd (advE c1) lhs
      Just ETMinus -> step BSub (advE c1) lhs
      _ -> Done (Right { val: lhs, cur: c1 })
  step op cNext lhs =
    case parseConcat cNext of
      Left err -> Done (Left err)
      Right { val: rhs, cur: c2 } -> Loop (Right { val: EBin op lhs rhs, cur: c2 })

parseConcat :: ExprCursor -> ERes Expr
parseConcat c0 = do
  r1 <- parseMath2 c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: lhs, cur: c1 }) =
    case peekE c1 of
      Just ETTilde ->
        case parseMath2 (advE c1) of
          Left err -> Done (Left err)
          Right { val: rhs, cur: c2 } -> Loop (Right { val: EBin BConcat lhs rhs, cur: c2 })
      _ -> Done (Right { val: lhs, cur: c1 })

parseMath2 :: ExprCursor -> ERes Expr
parseMath2 c0 = do
  r1 <- parsePow c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: lhs, cur: c1 }) =
    case peekE c1 of
      Just ETStar -> step BMul (advE c1) lhs
      Just ETSlash -> step BDiv (advE c1) lhs
      Just ETFloorDiv -> step BFloorDiv (advE c1) lhs
      Just ETPercent -> step BMod (advE c1) lhs
      _ -> Done (Right { val: lhs, cur: c1 })
  step op cNext lhs =
    case parsePow cNext of
      Left err -> Done (Left err)
      Right { val: rhs, cur: c2 } -> Loop (Right { val: EBin op lhs rhs, cur: c2 })

parsePow :: ExprCursor -> ERes Expr
parsePow c0 = do
  r1 <- parseUnary true c0
  tailRec go (Right r1)
  where
  go (Left err) = Done (Left err)
  go (Right { val: lhs, cur: c1 }) =
    case peekE c1 of
      Just ETPow ->
        case parseUnary true (advE c1) of
          Left err -> Done (Left err)
          Right { val: rhs, cur: c2 } -> Loop (Right { val: EBin BPow lhs rhs, cur: c2 })
      _ -> Done (Right { val: lhs, cur: c1 })

parseUnary :: Boolean -> ExprCursor -> ERes Expr
parseUnary withFilter c0 = do
  r1 <- case peekE c0 of
    Just ETMinus -> do
      r <- parseUnary false (advE c0)
      Right { val: EUnary UNeg r.val, cur: r.cur }
    Just ETPlus -> do
      r <- parseUnary false (advE c0)
      Right { val: EUnary UPos r.val, cur: r.cur }
    _ -> parsePrimary c0
  r2 <- parsePostfix r1.val r1.cur
  if withFilter then parseFilterAndTest r2.val r2.cur
  else Right r2

parsePostfix :: Expr -> ExprCursor -> ERes Expr
parsePostfix expr0 c0 = tailRec go (Right { val: expr0, cur: c0 })
  where
  go (Left err) = Done (Left err)
  go (Right { val: expr, cur: c }) =
    case peekE c of
      Just ETDot ->
        case peekE (advE c) of
          Just (ETIdent attr) ->
            Loop (Right { val: EAttr expr attr, cur: advE (advE c) })
          Just (ETInt idx) ->
            Loop (Right { val: ESubscript expr (ELit (LInt idx)), cur: advE (advE c) })
          _ -> Done (Left "Expected attribute name after '.'")
      Just ETLBracket ->
        case parseSubscriptOrSlice expr (advE c) of
          Left err -> Done (Left err)
          Right r -> Loop (Right r)
      Just ETLParen ->
        case parseCallArgs (advE c) of
          Left err -> Done (Left err)
          Right r -> Loop (Right { val: ECall expr r.val.args r.val.kwargs, cur: r.cur })
      _ -> Done (Right { val: expr, cur: c })

parseSubscriptOrSlice :: Expr -> ExprCursor -> ERes Expr
parseSubscriptOrSlice target c0 =
  case peekE c0 of
    Just ETColon -> parseSliceRest target Nothing (advE c0)
    _ -> do
      r1 <- parseExpr c0
      case peekE r1.cur of
        Just ETColon -> parseSliceRest target (Just r1.val) (advE r1.cur)
        Just ETRBracket -> Right { val: ESubscript target r1.val, cur: advE r1.cur }
        _ -> Left "Expected ']' or ':' in subscript"

parseSliceRest :: Expr -> Maybe Expr -> ExprCursor -> ERes Expr
parseSliceRest target mbStart c0 = do
  rStop <- case peekE c0 of
    Just ETRBracket -> Right { val: Nothing, cur: c0 }
    Just ETColon -> Right { val: Nothing, cur: c0 }
    _ -> do
      r <- parseExpr c0
      Right { val: Just r.val, cur: r.cur }
  case peekE rStop.cur of
    Just ETRBracket ->
      Right { val: ESlice target mbStart rStop.val Nothing, cur: advE rStop.cur }
    Just ETColon -> do
      let c1 = advE rStop.cur
      rStep <- case peekE c1 of
        Just ETRBracket -> Right { val: Nothing, cur: c1 }
        _ -> do
          r <- parseExpr c1
          Right { val: Just r.val, cur: r.cur }
      case peekE rStep.cur of
        Just ETRBracket ->
          Right { val: ESlice target mbStart rStop.val rStep.val, cur: advE rStep.cur }
        _ -> Left "Expected ']' closing slice"
    _ -> Left "Expected ']' or ':' in slice"

parseFilterAndTest :: Expr -> ExprCursor -> ERes Expr
parseFilterAndTest expr0 c0 = tailRec go (Right { val: expr0, cur: c0 })
  where
  go (Left err) = Done (Left err)
  go (Right { val: expr, cur: c }) =
    case peekE c of
      Just ETPipe ->
        case peekE (advE c) of
          Just (ETIdent fname) ->
            let cAfter = advE (advE c)
            in
              case peekE cAfter of
                Just ETLParen ->
                  case parseCallArgs (advE cAfter) of
                    Left err -> Done (Left err)
                    Right r ->
                      Loop (Right { val: EFilter expr fname r.val.args r.val.kwargs, cur: r.cur })
                _ ->
                  Loop (Right { val: EFilter expr fname [] [], cur: cAfter })
          _ -> Done (Left "Expected filter name after '|'")
      Just (ETIdent "is") ->
        let
          c1 = advE c
          negated = peekE c1 == Just (ETIdent "not")
          c2 = if negated then advE c1 else c1
        in
          case parseTestName c2 of
            Left err -> Done (Left err)
            Right { val: tname, cur: c3 } ->
              case peekE c3 of
                Just ETLParen ->
                  case parseCallArgs (advE c3) of
                    Left err -> Done (Left err)
                    Right r ->
                      Loop (Right { val: ETest expr tname negated r.val.args r.val.kwargs, cur: r.cur })
                _ ->
                  if canStartTestArg c3 then
                    case parseUnary false c3 of
                      Left err -> Done (Left err)
                      Right r ->
                        Loop (Right { val: ETest expr tname negated [r.val] [], cur: r.cur })
                  else
                    Loop (Right { val: ETest expr tname negated [] [], cur: c3 })
      _ -> Done (Right { val: expr, cur: c })

parseTestName :: ExprCursor -> ERes String
parseTestName c = case peekE c of
  Just (ETIdent name) -> Right { val: name, cur: advE c }
  Just ETEq -> Right { val: "eq", cur: advE c }
  Just ETNe -> Right { val: "ne", cur: advE c }
  Just ETLt -> Right { val: "lt", cur: advE c }
  Just ETLe -> Right { val: "le", cur: advE c }
  Just ETGt -> Right { val: "gt", cur: advE c }
  Just ETGe -> Right { val: "ge", cur: advE c }
  _ -> Left "Expected test name after 'is'"

canStartTestArg :: ExprCursor -> Boolean
canStartTestArg c = case peekE c of
  Just (ETInt _) -> true
  Just (ETFloat _) -> true
  Just (ETString _) -> true
  Just ETLBracket -> true
  Just ETLBrace -> true
  Just ETMinus -> true
  Just ETPlus -> true
  Just (ETIdent s) ->
    s /= "and" && s /= "or" && s /= "else" && s /= "if" && s /= "is" && s /= "in" && s /= "not"
  _ -> false

parseCallArgs :: ExprCursor -> ERes { args :: Array Expr, kwargs :: Array (Tuple String Expr) }
parseCallArgs c0 =
  case peekE c0 of
    Just ETRParen -> Right { val: { args: [], kwargs: [] }, cur: advE c0 }
    _ ->
      ST.run do
        argsArr <- STArray.new
        kwArr <- STArray.new
        curRef <- STRef.new c0
        doneRef <- STRef.new false
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.while
          ( do
              d <- STRef.read doneRef
              e <- STRef.read errRef
              pure (not d && e == Nothing)
          )
          do
            c <- STRef.read curRef
            case peekE c of
              Just ETRParen -> do
                _ <- STRef.write (advE c) curRef
                void (STRef.write true doneRef)
              Just (ETIdent kw) | peekAtE c 1 == Just ETAssign ->
                case parseExpr (advE (advE c)) of
                  Left err -> void (STRef.write (Just err) errRef)
                  Right r -> do
                    _ <- STArray.push (Tuple kw r.val) kwArr
                    advanceArgSep r.cur curRef doneRef errRef
              _ ->
                case parseExpr c of
                  Left err -> void (STRef.write (Just err) errRef)
                  Right r -> do
                    _ <- STArray.push r.val argsArr
                    advanceArgSep r.cur curRef doneRef errRef
        e <- STRef.read errRef
        cFinal <- STRef.read curRef
        case e of
          Just err -> pure (Left err)
          Nothing -> do
            args <- STArray.unsafeFreeze argsArr
            kwargs <- STArray.unsafeFreeze kwArr
            pure (Right { val: { args, kwargs }, cur: cFinal })
  where
  advanceArgSep :: forall r. ExprCursor -> STRef.STRef r ExprCursor -> STRef.STRef r Boolean -> STRef.STRef r (Maybe String) -> ST.ST r Unit
  advanceArgSep c curRef doneRef errRef = case peekE c of
    Just ETComma -> void (STRef.write (advE c) curRef)
    Just ETRParen -> do
      _ <- STRef.write (advE c) curRef
      void (STRef.write true doneRef)
    _ -> void (STRef.write (Just "Expected ',' or ')' in argument list") errRef)

parsePrimary :: ExprCursor -> ERes Expr
parsePrimary c = case peekE c of
  Nothing -> Left "Unexpected end of expression"
  Just (ETInt n) -> Right { val: ELit (LInt n), cur: advE c }
  Just (ETFloat f) -> Right { val: ELit (LFloat f), cur: advE c }
  Just (ETString s) ->
    -- Concatenate adjacent string literals
    let
      go { acc, cur } = case peekE cur of
        Just (ETString s2) -> Loop { acc: acc <> s2, cur: advE cur }
        _ -> Done { acc, cur }
      res = tailRec go { acc: s, cur: advE c }
    in Right { val: ELit (LString res.acc), cur: res.cur }
  Just (ETIdent "true") -> Right { val: ELit (LBool true), cur: advE c }
  Just (ETIdent "True") -> Right { val: ELit (LBool true), cur: advE c }
  Just (ETIdent "false") -> Right { val: ELit (LBool false), cur: advE c }
  Just (ETIdent "False") -> Right { val: ELit (LBool false), cur: advE c }
  Just (ETIdent "none") -> Right { val: ELit LNull, cur: advE c }
  Just (ETIdent "None") -> Right { val: ELit LNull, cur: advE c }
  Just (ETIdent name) -> Right { val: EVar name, cur: advE c }
  Just ETLParen -> parseParenOrTuple (advE c)
  Just ETLBracket -> parseListLit (advE c)
  Just ETLBrace -> parseDictLit (advE c)
  _ -> Left "Unexpected token in primary expression"

parseParenOrTuple :: ExprCursor -> ERes Expr
parseParenOrTuple c0 =
  case peekE c0 of
    Just ETRParen -> Right { val: EList [], cur: advE c0 }
    _ -> do
      r1 <- parseExpr c0
      case peekE r1.cur of
        Just ETRParen -> Right { val: r1.val, cur: advE r1.cur }
        Just ETComma -> parseTupleRest r1.val (advE r1.cur)
        _ -> Left "Expected ')' or ',' in parenthesized expression"

parseTupleRest :: Expr -> ExprCursor -> ERes Expr
parseTupleRest first c0 =
  ST.run do
    arr <- STArray.new
    _ <- STArray.push first arr
    curRef <- STRef.new c0
    doneRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe String)
    ST.while
      ( do
          d <- STRef.read doneRef
          e <- STRef.read errRef
          pure (not d && e == Nothing)
      )
      do
        c <- STRef.read curRef
        case peekE c of
          Just ETRParen -> do
            _ <- STRef.write (advE c) curRef
            void (STRef.write true doneRef)
          _ ->
            case parseExpr c of
              Left err -> void (STRef.write (Just err) errRef)
              Right r -> do
                _ <- STArray.push r.val arr
                case peekE r.cur of
                  Just ETComma -> void (STRef.write (advE r.cur) curRef)
                  Just ETRParen -> do
                    _ <- STRef.write (advE r.cur) curRef
                    void (STRef.write true doneRef)
                  _ -> void (STRef.write (Just "Expected ',' or ')' in tuple") errRef)
    e <- STRef.read errRef
    cFinal <- STRef.read curRef
    case e of
      Just err -> pure (Left err)
      Nothing -> do
        xs <- STArray.unsafeFreeze arr
        pure (Right { val: EList xs, cur: cFinal })

parseListLit :: ExprCursor -> ERes Expr
parseListLit c0 =
  case peekE c0 of
    Just ETRBracket -> Right { val: EList [], cur: advE c0 }
    _ ->
      ST.run do
        arr <- STArray.new
        curRef <- STRef.new c0
        doneRef <- STRef.new false
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.while
          ( do
              d <- STRef.read doneRef
              e <- STRef.read errRef
              pure (not d && e == Nothing)
          )
          do
            c <- STRef.read curRef
            case peekE c of
              Just ETRBracket -> do
                _ <- STRef.write (advE c) curRef
                void (STRef.write true doneRef)
              _ ->
                case parseExpr c of
                  Left err -> void (STRef.write (Just err) errRef)
                  Right r -> do
                    _ <- STArray.push r.val arr
                    case peekE r.cur of
                      Just ETComma -> void (STRef.write (advE r.cur) curRef)
                      Just ETRBracket -> do
                        _ <- STRef.write (advE r.cur) curRef
                        void (STRef.write true doneRef)
                      _ -> void (STRef.write (Just "Expected ',' or ']' in list literal") errRef)
        e <- STRef.read errRef
        cFinal <- STRef.read curRef
        case e of
          Just err -> pure (Left err)
          Nothing -> do
            xs <- STArray.unsafeFreeze arr
            pure (Right { val: EList xs, cur: cFinal })

parseDictLit :: ExprCursor -> ERes Expr
parseDictLit c0 =
  case peekE c0 of
    Just ETRBrace -> Right { val: EDict [], cur: advE c0 }
    _ ->
      ST.run do
        arr <- STArray.new
        curRef <- STRef.new c0
        doneRef <- STRef.new false
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.while
          ( do
              d <- STRef.read doneRef
              e <- STRef.read errRef
              pure (not d && e == Nothing)
          )
          do
            c <- STRef.read curRef
            case peekE c of
              Just ETRBrace -> do
                _ <- STRef.write (advE c) curRef
                void (STRef.write true doneRef)
              _ ->
                case parseExpr c of
                  Left err -> void (STRef.write (Just err) errRef)
                  Right kr ->
                    case peekE kr.cur of
                      Just ETColon ->
                        case parseExpr (advE kr.cur) of
                          Left err -> void (STRef.write (Just err) errRef)
                          Right vr -> do
                            _ <- STArray.push (Tuple kr.val vr.val) arr
                            case peekE vr.cur of
                              Just ETComma -> void (STRef.write (advE vr.cur) curRef)
                              Just ETRBrace -> do
                                _ <- STRef.write (advE vr.cur) curRef
                                void (STRef.write true doneRef)
                              _ -> void (STRef.write (Just "Expected ',' or '}' in dict literal") errRef)
                      _ -> void (STRef.write (Just "Expected ':' in dict literal") errRef)
        e <- STRef.read errRef
        cFinal <- STRef.read curRef
        case e of
          Just err -> pure (Left err)
          Nothing -> do
            ps <- STArray.unsafeFreeze arr
            pure (Right { val: EDict ps, cur: cFinal })

-- ---------------------------------------------------------------------------
-- Template Statement Parser
-- ---------------------------------------------------------------------------

type TplCursor =
  { toks :: Array TemplateTok
  , len :: Int
  , pos :: Int
  }

peekT :: TplCursor -> Maybe TemplateTok
peekT c =
  if c.pos < c.len then Just (unsafePartial (Array.unsafeIndex c.toks c.pos))
  else Nothing

advT :: TplCursor -> TplCursor
advT c = c { pos = c.pos + 1 }

blockKeyword :: Array ExprTok -> Maybe String
blockKeyword toks =
  if Array.length toks > 0 then
    case unsafePartial (Array.unsafeIndex toks 0) of
      ETIdent kw -> Just kw
      _ -> Nothing
  else
    Nothing

parseTemplate :: String -> Array TemplateTok -> Either String Template
parseTemplate name toks = do
  let c0 = { toks, len: Array.length toks, pos: 0 }
  r <- parseNodes (const false) c0
  if r.cur.pos /= r.cur.len then
    Left ("Unexpected closing tag in template '" <> name <> "'")
  else
    let
      ext = findExtends r.nodes
      blks = collectBlocks r.nodes Map.empty
      macs = collectMacros r.nodes
    in
      Right { name, nodes: r.nodes, extends: ext, blocks: blks, macros: macs }

findExtends :: Array Node -> Maybe String
findExtends nodes = tailRec go 0
  where
  len = Array.length nodes
  go i
    | i >= len = Done Nothing
    | otherwise = case unsafePartial (Array.unsafeIndex nodes i) of
        NExtends p -> Done (Just p)
        _ -> Loop (i + 1)

collectBlocks :: Array Node -> Map String (Array Node) -> Map String (Array Node)
collectBlocks nodes acc0 = Array.foldl go acc0 nodes
  where
  go acc = case _ of
    NBlock bname body -> collectBlocks body (Map.insert bname body acc)
    NIf branches elseBody ->
      let acc1 = Array.foldl (\m (Tuple _ b) -> collectBlocks b m) acc branches
      in collectBlocks elseBody acc1
    NFor _ _ _ body elseBody -> collectBlocks elseBody (collectBlocks body acc)
    NSetBlock _ body -> collectBlocks body acc
    NMacro m -> collectBlocks m.body acc
    NCall _ _ body -> collectBlocks body acc
    _ -> acc

collectMacros :: Array Node -> Array MacroDef
collectMacros nodes =
  ST.run do
    out <- STArray.new
    let len = Array.length nodes
    ST.for 0 len \i ->
      case unsafePartial (Array.unsafeIndex nodes i) of
        NMacro m -> void (STArray.push m out)
        _ -> pure unit
    STArray.unsafeFreeze out

parseNodes :: (String -> Boolean) -> TplCursor -> Either String { nodes :: Array Node, cur :: TplCursor }
parseNodes isStop c0 =
  ST.run do
    out <- STArray.new
    curRef <- STRef.new c0
    doneRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe String)
    ST.while
      ( do
          d <- STRef.read doneRef
          e <- STRef.read errRef
          pure (not d && e == Nothing)
      )
      do
        c <- STRef.read curRef
        case peekT c of
          Nothing -> void (STRef.write true doneRef)
          Just (TTText s) -> do
            _ <- STArray.push (NText s) out
            void (STRef.write (advT c) curRef)
          Just (TTVar etoks) ->
            case parseExprTokens etoks of
              Left err -> void (STRef.write (Just err) errRef)
              Right expr -> do
                _ <- STArray.push (NOutput expr) out
                void (STRef.write (advT c) curRef)
          Just (TTBlock etoks) ->
            case blockKeyword etoks of
              Nothing -> void (STRef.write (Just "Empty or invalid {% %} block tag") errRef)
              Just kw ->
                if isStop kw then
                  void (STRef.write true doneRef)
                else
                  case parseStatement kw etoks (advT c) of
                    Left err -> void (STRef.write (Just err) errRef)
                    Right r -> do
                      _ <- STArray.push r.node out
                      void (STRef.write r.cur curRef)
    e <- STRef.read errRef
    cFinal <- STRef.read curRef
    case e of
      Just err -> pure (Left err)
      Nothing -> do
        nodes <- STArray.unsafeFreeze out
        pure (Right { nodes, cur: cFinal })

parseStatement :: String -> Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseStatement kw etoks cAfter =
  let rest = Array.drop 1 etoks
  in case kw of
    "if" -> parseIfStmt rest cAfter
    "for" -> parseForStmt rest cAfter
    "set" -> parseSetStmt rest cAfter
    "block" -> parseBlockStmt rest cAfter
    "extends" -> parseExtendsStmt rest cAfter
    "include" -> parseIncludeStmt rest cAfter
    "macro" -> parseMacroStmt rest cAfter
    "call" -> parseCallStmt rest cAfter
    "filter" -> parseFilterStmt rest cAfter
    _ -> Left ("Unknown or unexpected Jinja tag: '" <> kw <> "'")

parseIfStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseIfStmt condToks c0 = do
  cond0 <- parseExprTokens condToks
  r0 <- parseNodes (\k -> k == "elif" || k == "else" || k == "endif") c0
  ST.run do
    branches <- STArray.new
    _ <- STArray.push (Tuple cond0 r0.nodes) branches
    curRef <- STRef.new r0.cur
    elseRef <- STRef.new ([] :: Array Node)
    doneRef <- STRef.new false
    errRef <- STRef.new (Nothing :: Maybe String)
    ST.while
      ( do
          d <- STRef.read doneRef
          e <- STRef.read errRef
          pure (not d && e == Nothing)
      )
      do
        c <- STRef.read curRef
        case peekT c of
          Just (TTBlock btoks) -> case blockKeyword btoks of
            Just "elif" ->
              case parseExprTokens (Array.drop 1 btoks) of
                Left err -> void (STRef.write (Just err) errRef)
                Right elifCond ->
                  case parseNodes (\k -> k == "elif" || k == "else" || k == "endif") (advT c) of
                    Left err -> void (STRef.write (Just err) errRef)
                    Right rb -> do
                      _ <- STArray.push (Tuple elifCond rb.nodes) branches
                      void (STRef.write rb.cur curRef)
            Just "else" ->
              case parseNodes (\k -> k == "endif") (advT c) of
                Left err -> void (STRef.write (Just err) errRef)
                Right re -> do
                  _ <- STRef.write re.nodes elseRef
                  case peekT re.cur of
                    Just (TTBlock endToks) | blockKeyword endToks == Just "endif" -> do
                      _ <- STRef.write (advT re.cur) curRef
                      void (STRef.write true doneRef)
                    _ -> void (STRef.write (Just "Expected {% endif %}") errRef)
            Just "endif" -> do
              _ <- STRef.write (advT c) curRef
              void (STRef.write true doneRef)
            _ -> void (STRef.write (Just "Expected {% elif %}, {% else %}, or {% endif %}") errRef)
          _ -> void (STRef.write (Just "Unterminated {% if %} block") errRef)
    e <- STRef.read errRef
    cFinal <- STRef.read curRef
    elseBody <- STRef.read elseRef
    case e of
      Just err -> pure (Left err)
      Nothing -> do
        bs <- STArray.unsafeFreeze branches
        pure (Right { node: NIf bs elseBody, cur: cFinal })

parseForStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseForStmt rest c0 = do
  let ec0 = { toks: rest, len: Array.length rest, pos: 0 }
  tr <- parseTargetNames ec0
  ecIn <- case peekE tr.cur of
    Just (ETIdent "in") -> Right (advE tr.cur)
    _ -> Left "Expected 'in' in {% for %} tag"
  -- Parse iterable using parseOr so trailing `if cond` is NOT consumed as ternary
  ir <- parseOr ecIn
  rFilt <- case peekE ir.cur of
    Just (ETIdent "if") -> do
      fr <- parseExpr (advE ir.cur)
      Right { filt: Just fr.val, cur: fr.cur }
    _ -> Right { filt: Nothing, cur: ir.cur }
  -- Ignore optional `recursive` keyword
  let
    ecEnd = case peekE rFilt.cur of
      Just (ETIdent "recursive") -> advE rFilt.cur
      _ -> rFilt.cur
  if ecEnd.pos /= ecEnd.len then
    Left "Unexpected trailing tokens in {% for %} tag"
  else do
    rBody <- parseNodes (\k -> k == "else" || k == "endfor") c0
    case peekT rBody.cur of
      Just (TTBlock btoks) | blockKeyword btoks == Just "else" -> do
        rElse <- parseNodes (\k -> k == "endfor") (advT rBody.cur)
        case peekT rElse.cur of
          Just (TTBlock endToks) | blockKeyword endToks == Just "endfor" ->
            Right { node: NFor tr.val ir.val rFilt.filt rBody.nodes rElse.nodes, cur: advT rElse.cur }
          _ -> Left "Expected {% endfor %} after {% else %}"
      Just (TTBlock btoks) | blockKeyword btoks == Just "endfor" ->
        Right { node: NFor tr.val ir.val rFilt.filt rBody.nodes [], cur: advT rBody.cur }
      _ -> Left "Unterminated {% for %} block"

parseTargetNames :: ExprCursor -> ERes (Array String)
parseTargetNames c0 =
  let
    hasParen = peekE c0 == Just ETLParen
    c1 = if hasParen then advE c0 else c0
  in
    ST.run do
      arr <- STArray.new
      curRef <- STRef.new c1
      doneRef <- STRef.new false
      errRef <- STRef.new (Nothing :: Maybe String)
      ST.while
        ( do
            d <- STRef.read doneRef
            e <- STRef.read errRef
            pure (not d && e == Nothing)
        )
        do
          c <- STRef.read curRef
          case peekE c of
            Just (ETIdent name) -> do
              _ <- STArray.push name arr
              let cNext = advE c
              case peekE cNext of
                Just ETComma -> void (STRef.write (advE cNext) curRef)
                _ -> do
                  _ <- STRef.write cNext curRef
                  void (STRef.write true doneRef)
            _ -> void (STRef.write (Just "Expected variable identifier in target list") errRef)
      e <- STRef.read errRef
      cAfter <- STRef.read curRef
      case e of
        Just err -> pure (Left err)
        Nothing -> do
          names <- STArray.unsafeFreeze arr
          if hasParen then
            case peekE cAfter of
              Just ETRParen -> pure (Right { val: names, cur: advE cAfter })
              _ -> pure (Left "Expected ')' closing target tuple")
          else
            pure (Right { val: names, cur: cAfter })

parseSetStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseSetStmt rest c0 = do
  let ec0 = { toks: rest, len: Array.length rest, pos: 0 }
  tr <- parseTargetNames ec0
  case peekE tr.cur of
    Just ETAssign -> do
      er <- parseExpr (advE tr.cur)
      if er.cur.pos /= er.cur.len then Left "Unexpected tokens in {% set %} statement"
      else Right { node: NSet tr.val er.val, cur: c0 }
    Nothing ->
      case Array.index tr.val 0 of
        Just targetName | Array.length tr.val == 1 -> do
          rBody <- parseNodes (\k -> k == "endset") c0
          case peekT rBody.cur of
            Just (TTBlock endToks) | blockKeyword endToks == Just "endset" ->
              Right { node: NSetBlock targetName rBody.nodes, cur: advT rBody.cur }
            _ -> Left "Unterminated {% set %} block (expected {% endset %})"
        _ -> Left "Block {% set %} requires a single target variable"
    _ -> Left "Expected '=' or end of tag in {% set %}"

parseBlockStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseBlockStmt rest c0 =
  case Array.index rest 0 of
    Just (ETIdent bname) -> do
      rBody <- parseNodes (\k -> k == "endblock") c0
      case peekT rBody.cur of
        Just (TTBlock endToks) | blockKeyword endToks == Just "endblock" ->
          Right { node: NBlock bname rBody.nodes, cur: advT rBody.cur }
        _ -> Left ("Unterminated {% block " <> bname <> " %}")
    _ -> Left "Expected block name after 'block'"

parseExtendsStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseExtendsStmt rest c0 =
  case parseExprTokens rest of
    Right (ELit (LString parent)) -> Right { node: NExtends parent, cur: c0 }
    Right _ -> Left "{% extends %} requires a string literal template name"
    Left err -> Left err

parseIncludeStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseIncludeStmt rest c0 =
  let
    ec0 = { toks: rest, len: Array.length rest, pos: 0 }
  in do
    r <- parseExpr ec0
    case r.val of
      ELit (LString tplName) ->
        let
          ignoreMissing =
            peekE r.cur == Just (ETIdent "ignore")
              && peekAtE r.cur 1 == Just (ETIdent "missing")
        in
          Right { node: NInclude tplName ignoreMissing, cur: c0 }
      _ -> Left "{% include %} requires a string literal template name"

parseMacroStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseMacroStmt rest c0 =
  let ec0 = { toks: rest, len: Array.length rest, pos: 0 }
  in case peekE ec0 of
    Just (ETIdent mname) ->
      case peekE (advE ec0) of
        Just ETLParen -> do
          pr <- parseMacroParams (advE (advE ec0))
          if pr.cur.pos /= pr.cur.len then Left ("Unexpected tokens in macro '" <> mname <> "'")
          else do
            rBody <- parseNodes (\k -> k == "endmacro") c0
            case peekT rBody.cur of
              Just (TTBlock endToks) | blockKeyword endToks == Just "endmacro" ->
                Right { node: NMacro { name: mname, params: pr.val, body: rBody.nodes }, cur: advT rBody.cur }
              _ -> Left ("Unterminated {% macro " <> mname <> " %}")
        _ -> Left ("Expected '(' after macro name '" <> mname <> "'")
    _ -> Left "Expected macro name after 'macro'"

parseMacroParams :: ExprCursor -> ERes (Array (Tuple String (Maybe Expr)))
parseMacroParams c0 =
  case peekE c0 of
    Just ETRParen -> Right { val: [], cur: advE c0 }
    _ ->
      ST.run do
        arr <- STArray.new
        curRef <- STRef.new c0
        doneRef <- STRef.new false
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.while
          ( do
              d <- STRef.read doneRef
              e <- STRef.read errRef
              pure (not d && e == Nothing)
          )
          do
            c <- STRef.read curRef
            case peekE c of
              Just ETRParen -> do
                _ <- STRef.write (advE c) curRef
                void (STRef.write true doneRef)
              Just (ETIdent pname) -> do
                let c1 = advE c
                case peekE c1 of
                  Just ETAssign ->
                    case parseExpr (advE c1) of
                      Left err -> void (STRef.write (Just err) errRef)
                      Right dr -> do
                        _ <- STArray.push (Tuple pname (Just dr.val)) arr
                        stepSep dr.cur curRef doneRef errRef
                  _ -> do
                    _ <- STArray.push (Tuple pname Nothing) arr
                    stepSep c1 curRef doneRef errRef
              _ -> void (STRef.write (Just "Expected parameter name in macro definition") errRef)
        e <- STRef.read errRef
        cFinal <- STRef.read curRef
        case e of
          Just err -> pure (Left err)
          Nothing -> do
            ps <- STArray.unsafeFreeze arr
            pure (Right { val: ps, cur: cFinal })
  where
  stepSep :: forall r. ExprCursor -> STRef.STRef r ExprCursor -> STRef.STRef r Boolean -> STRef.STRef r (Maybe String) -> ST.ST r Unit
  stepSep c curRef doneRef errRef = case peekE c of
    Just ETComma -> void (STRef.write (advE c) curRef)
    Just ETRParen -> do
      _ <- STRef.write (advE c) curRef
      void (STRef.write true doneRef)
    _ -> void (STRef.write (Just "Expected ',' or ')' in macro parameter list") errRef)

parseCallStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseCallStmt rest c0 =
  let ec0 = { toks: rest, len: Array.length rest, pos: 0 }
  in do
    rArgs <- case peekE ec0 of
      Just ETLParen -> parseTargetNames ec0
      _ -> Right { val: [], cur: ec0 }
    rCall <- parseExpr rArgs.cur
    if rCall.cur.pos /= rCall.cur.len then Left "Unexpected trailing tokens in {% call %}"
    else do
      rBody <- parseNodes (\k -> k == "endcall") c0
      case peekT rBody.cur of
        Just (TTBlock endToks) | blockKeyword endToks == Just "endcall" ->
          Right { node: NCall rCall.val rArgs.val rBody.nodes, cur: advT rBody.cur }
        _ -> Left "Unterminated {% call %} block"

parseFilterStmt :: Array ExprTok -> TplCursor -> Either String { node :: Node, cur :: TplCursor }
parseFilterStmt rest c0 = do
  -- Desugar {% filter foo | bar %}body{% endfilter %} into:
  -- {% set __filter_tmp %}body{% endset %}{{ __filter_tmp | foo | bar }}
  let wrappedToks = Array.cons (ETIdent "__jinja_filter_tmp") (Array.cons ETPipe rest)
  expr <- parseExprTokens wrappedToks
  rBody <- parseNodes (\k -> k == "endfilter") c0
  case peekT rBody.cur of
    Just (TTBlock endToks) | blockKeyword endToks == Just "endfilter" ->
      let
        bodyNodes =
          [ NSetBlock "__jinja_filter_tmp" rBody.nodes
          , NOutput expr
          ]
      in
        Right { node: NIf [ Tuple (ELit (LBool true)) bodyNodes ] [], cur: advT rBody.cur }
    _ -> Left "Unterminated {% filter %} block"
