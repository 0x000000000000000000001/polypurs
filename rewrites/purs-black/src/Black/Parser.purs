module Black.Parser
  ( parseModule
  ) where

import Prelude

import Black.Ast (Arg(..), ArgItem, BinOp(..), BoolOp(..), CmpOp(..), CommentLine, CompClause, Decorator, DictEntry(..), Expr(..), Module(..), Param(..), ParamItem, SlicePart(..), Stmt(..), StmtItem, UnaryOp(..), WithItem)
import Black.Tokenizer (Token(..), tkAmp, tkArrow, tkAssign, tkAt, tkAugAssign, tkCaret, tkColon, tkComma, tkComment, tkDedent, tkDot, tkDoubleSlash, tkDoubleStar, tkEllipsis, tkEof, tkEq, tkGe, tkGt, tkIdent, tkIndent, tkInlineComment, tkKwAnd, tkKwAs, tkKwAssert, tkKwAsync, tkKwAwait, tkKwBreak, tkKwClass, tkKwContinue, tkKwDef, tkKwDel, tkKwElif, tkKwElse, tkKwExcept, tkKwFalse, tkKwFinally, tkKwFor, tkKwFrom, tkKwGlobal, tkKwIf, tkKwImport, tkKwIn, tkKwIs, tkKwLambda, tkKwNone, tkKwNonlocal, tkKwNot, tkKwOr, tkKwPass, tkKwRaise, tkKwReturn, tkKwTrue, tkKwTry, tkKwWhile, tkKwWith, tkKwYield, tkLBrace, tkLBracket, tkLParen, tkLShift, tkLe, tkLt, tkMinus, tkNeq, tkNewline, tkNumber, tkPercent, tkPipe, tkPlus, tkRBrace, tkRBracket, tkRParen, tkRShift, tkSemi, tkSlash, tkStar, tkString, tkTilde, tkWalrus, tokKind)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

-- | Compact 4-field ADT parser state (zero dynamic RecordGet overhead).
data PState r = PState (Array Token) Int (STRef r Int) (STRef r (Maybe String))

eofTok :: Token
eofTok = Token tkEof "" 0 0 0

parseModule :: Array Token -> Either String Module
parseModule toks =
  ST.run do
    posRef <- STRef.new 0
    errRef <- STRef.new (Nothing :: Maybe String)
    let st = PState toks (Array.length toks) posRef errRef
    stmts <- parseStmtList st tkEof
    mErr <- STRef.read errRef
    case mErr of
      Just e -> pure (Left e)
      Nothing -> pure (Right (Module { stmts }))

peek :: forall r. PState r -> ST r Token
peek (PState toks len posRef _) = do
  p <- STRef.read posRef
  pure (if p < len then unsafePartial (Array.unsafeIndex toks p) else eofTok)

peekKind :: forall r. PState r -> ST r Int
peekKind (PState toks len posRef _) = do
  p <- STRef.read posRef
  pure (if p < len then tokKind (unsafePartial (Array.unsafeIndex toks p)) else tkEof)

peekKindAt :: forall r. PState r -> Int -> ST r Int
peekKindAt (PState toks len posRef _) off = do
  p <- STRef.read posRef
  let idx = p + off
  pure (if idx >= 0 && idx < len then tokKind (unsafePartial (Array.unsafeIndex toks idx)) else tkEof)

advance :: forall r. PState r -> ST r Token
advance (PState toks len posRef _) = do
  p <- STRef.read posRef
  if p < len then do
    _ <- STRef.write (p + 1) posRef
    pure (unsafePartial (Array.unsafeIndex toks p))
  else
    pure eofTok

skipOne :: forall r. PState r -> ST r Unit
skipOne (PState _ len posRef _) = do
  p <- STRef.read posRef
  when (p < len) do
    _ <- STRef.write (p + 1) posRef
    pure unit

hasError :: forall r. PState r -> ST r Boolean
hasError (PState _ _ _ errRef) = map isJust (STRef.read errRef)

fail :: forall r. PState r -> String -> ST r Unit
fail st@(PState _ _ _ errRef) msg = do
  cur <- STRef.read errRef
  when (cur == Nothing) do
    Token _ txt line _ _ <- peek st
    _ <- STRef.write (Just ("Parse error at line " <> show line <> ": " <> msg <> " (got '" <> txt <> "')")) errRef
    pure unit

expect :: forall r. PState r -> Int -> String -> ST r Token
expect st k desc = do
  tok <- peek st
  if tokKind tok == k then advance st
  else do
    fail st ("expected " <> desc)
    pure tok

expectSkip :: forall r. PState r -> Int -> String -> ST r Unit
expectSkip st k desc = do
  tk <- peekKind st
  if tk == k then skipOne st
  else fail st ("expected " <> desc)

skipNewlines :: forall r. PState r -> ST r Unit
skipNewlines (PState toks len posRef _) = do
  p0 <- STRef.read posRef
  let p1 = go p0
  when (p1 /= p0) do
    _ <- STRef.write p1 posRef
    pure unit
  where
  go p
    | p >= len = p
    | tokKind (unsafePartial (Array.unsafeIndex toks p)) == tkNewline = go (p + 1)
    | otherwise = p

consumeInlineComment :: forall r. PState r -> ST r (Maybe String)
consumeInlineComment st = do
  tk <- peekKind st
  if tk == tkInlineComment then do
    Token _ txt _ _ _ <- advance st
    pure (Just txt)
  else
    pure Nothing

consumeComments :: forall r. PState r -> ST r (Array CommentLine)
consumeComments st = do
  tk <- peekKind st
  if tk /= tkComment then pure []
  else do
    arr <- STArray.new
    ST.while (map (_ == tkComment) (peekKind st)) do
      Token _ txt _ _ bl <- advance st
      void (STArray.push { text: txt, blanks: bl } arr)
    STArray.unsafeFreeze arr

consumeLineEnd :: forall r. PState r -> ST r (Maybe String)
consumeLineEnd st = do
  ic <- consumeInlineComment st
  tk <- peekKind st
  when (tk == tkNewline) (skipOne st)
  pure ic

parseStmtList :: forall r. PState r -> Int -> ST r (Array StmtItem)
parseStmtList st stopKind = do
  out <- STArray.new
  done <- STRef.new false
  ST.while (map not (STRef.read done)) do
    err <- hasError st
    if err then do
      _ <- STRef.write true done
      pure unit
    else do
      skipNewlines st
      tk <- peekKind st
      if tk == stopKind || tk == tkEof then do
        _ <- STRef.write true done
        pure unit
      else do
        items <- parseStmt st
        let n = Array.length items
        ST.for 0 n \i ->
          void (STArray.push (unsafePartial (Array.unsafeIndex items i)) out)
  STArray.unsafeFreeze out

parseStmt :: forall r. PState r -> ST r (Array StmtItem)
parseStmt st = do
  Token tk txt _ _ bl <- peek st
  if tk == tkComment then do
    skipOne st
    pure [ { stmt: SComment txt, blanks: bl, inlineComment: Nothing } ]
  else if tk == tkAt then
    parseDecorated st
  else if tk == tkKwDef then do
    item <- parseFuncDef st false [] bl
    pure [ item ]
  else if tk == tkKwClass then do
    item <- parseClassDef st [] bl
    pure [ item ]
  else if tk == tkKwAsync then do
    k1 <- peekKindAt st 1
    if k1 == tkKwDef then do
      skipOne st
      item <- parseFuncDef st true [] bl
      pure [ item ]
    else if k1 == tkKwFor then do
      skipOne st
      item <- parseFor st true bl
      pure [ item ]
    else if k1 == tkKwWith then do
      skipOne st
      item <- parseWith st true bl
      pure [ item ]
    else
      parseSimpleStmtLine st
  else if tk == tkKwIf then do
    item <- parseIf st bl
    pure [ item ]
  else if tk == tkKwFor then do
    item <- parseFor st false bl
    pure [ item ]
  else if tk == tkKwWhile then do
    item <- parseWhile st bl
    pure [ item ]
  else if tk == tkKwWith then do
    item <- parseWith st false bl
    pure [ item ]
  else if tk == tkKwTry then do
    item <- parseTry st bl
    pure [ item ]
  else
    parseSimpleStmtLine st

parseDecorated :: forall r. PState r -> ST r (Array StmtItem)
parseDecorated st = do
  Token _ _ _ _ firstBlanks <- peek st
  decs <- STArray.new
  decDone <- STRef.new false
  leadRef <- STRef.new ([] :: Array CommentLine)
  ST.while (map not (STRef.read decDone)) do
    Token tk _ _ _ bl <- peek st
    if tk == tkAt then do
      skipOne st
      expr <- parseExpr st
      ic <- consumeLineEnd st
      lead <- STRef.read leadRef
      _ <- STRef.write [] leadRef
      _ <- STArray.push { expr, blanks: bl, inlineComment: ic, leadingComments: lead } decs
      skipNewlines st
      nextLead <- consumeComments st
      _ <- STRef.write nextLead leadRef
      pure unit
    else do
      _ <- STRef.write true decDone
      pure unit
  decArr <- STArray.unsafeFreeze decs
  tk <- peekKind st
  if tk == tkKwDef then do
    item <- parseFuncDef st false decArr firstBlanks
    pure [ item ]
  else if tk == tkKwAsync then do
    k1 <- peekKindAt st 1
    if k1 == tkKwDef then do
      skipOne st
      item <- parseFuncDef st true decArr firstBlanks
      pure [ item ]
    else do
      fail st "expected def after async decorator"
      pure []
  else if tk == tkKwClass then do
    item <- parseClassDef st decArr firstBlanks
    pure [ item ]
  else do
    fail st "expected def or class after decorator"
    pure []

parseFuncDef :: forall r. PState r -> Boolean -> Array Decorator -> Int -> ST r StmtItem
parseFuncDef st isAsync decorators blanks = do
  expectSkip st tkKwDef "'def'"
  Token _ name _ _ _ <- expect st tkIdent "function name"
  expectSkip st tkLParen "'('"
  pRes <- parseParams st
  expectSkip st tkRParen "')'"
  kRet <- peekKind st
  retAnn <-
    if kRet == tkArrow then do
      skipOne st
      map Just (parseExpr st)
    else
      pure Nothing
  expectSkip st tkColon "':'"
  sRes <- parseSuite st
  pure
    { stmt: SFuncDef
        { isAsync
        , decorators
        , name
        , params: pRes.params
        , hasTrailingComma: pRes.hasTrailingComma
        , trailingComments: pRes.trailingComments
        , returnAnn: retAnn
        , body: sRes.body
        }
    , blanks
    , inlineComment: sRes.headerComment
    }

parseParams
  :: forall r
   . PState r
  -> ST r { params :: Array ParamItem, hasTrailingComma :: Boolean, trailingComments :: Array CommentLine }
parseParams st = do
  k0 <- peekKind st
  if k0 == tkRParen then
    pure { params: [], hasTrailingComma: false, trailingComments: [] }
  else do
    out <- STArray.new
    trailingCommaRef <- STRef.new false
    trailingCommentsRef <- STRef.new ([] :: Array CommentLine)
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      err <- hasError st
      if err then do
        _ <- STRef.write true done
        pure unit
      else do
        lead <- consumeComments st
        tk <- peekKind st
        if tk == tkRParen || tk == tkEof then do
          _ <- STRef.write lead trailingCommentsRef
          _ <- STRef.write true done
          pure unit
        else do
          _ <- STRef.write false trailingCommaRef
          param <- parseOneParam st
          ic1 <- consumeInlineComment st
          kNext <- peekKind st
          ic <-
            if kNext == tkComma then do
              skipOne st
              _ <- STRef.write true trailingCommaRef
              ic2 <- consumeInlineComment st
              pure (if isJust ic2 then ic2 else ic1)
            else do
              _ <- STRef.write true done
              pure ic1
          void (STArray.push { leadingComments: lead, param, inlineComment: ic } out)
    params <- STArray.unsafeFreeze out
    hasTC <- STRef.read trailingCommaRef
    trCom <- STRef.read trailingCommentsRef
    pure { params, hasTrailingComma: hasTC, trailingComments: trCom }

parseOneParam :: forall r. PState r -> ST r Param
parseOneParam st = do
  tk <- peekKind st
  if tk == tkSlash then do
    skipOne st
    pure ParamPosOnly
  else if tk == tkStar then do
    skipOne st
    Token k1 txt1 _ _ _ <- peek st
    if k1 == tkIdent then do
      skipOne st
      ann <- parseOptionalAnn st
      pure (ParamStarArg { name: txt1, ann })
    else
      pure ParamStarOnly
  else if tk == tkDoubleStar then do
    skipOne st
    Token _ nm _ _ _ <- expect st tkIdent "parameter name after **"
    ann <- parseOptionalAnn st
    pure (ParamKwArg { name: nm, ann })
  else do
    Token _ nm _ _ _ <- expect st tkIdent "parameter name"
    ann <- parseOptionalAnn st
    kEq <- peekKind st
    defVal <-
      if kEq == tkAssign then do
        skipOne st
        map Just (parseExpr st)
      else
        pure Nothing
    pure (ParamRegular { name: nm, ann, defaultVal: defVal })

parseOptionalAnn :: forall r. PState r -> ST r (Maybe Expr)
parseOptionalAnn st = do
  tk <- peekKind st
  if tk == tkColon then do
    skipOne st
    map Just (parseExpr st)
  else
    pure Nothing

parseClassDef :: forall r. PState r -> Array Decorator -> Int -> ST r StmtItem
parseClassDef st decorators blanks = do
  expectSkip st tkKwClass "'class'"
  Token _ name _ _ _ <- expect st tkIdent "class name"
  k1 <- peekKind st
  baseRes <-
    if k1 == tkLParen then do
      skipOne st
      aRes <- parseArgList st tkRParen
      expectSkip st tkRParen "')'"
      pure { hasParens: true, bases: aRes.args, hasTrailingComma: aRes.hasTrailingComma, trailingComments: aRes.trailingComments }
    else
      pure { hasParens: false, bases: [], hasTrailingComma: false, trailingComments: [] }
  expectSkip st tkColon "':'"
  sRes <- parseSuite st
  pure
    { stmt: SClassDef
        { decorators
        , name
        , bases: baseRes.bases
        , hasParens: baseRes.hasParens
        , hasTrailingComma: baseRes.hasTrailingComma
        , trailingComments: baseRes.trailingComments
        , body: sRes.body
        }
    , blanks
    , inlineComment: sRes.headerComment
    }

parseSuite :: forall r. PState r -> ST r { body :: Array StmtItem, headerComment :: Maybe String }
parseSuite st = do
  ic <- consumeInlineComment st
  tk <- peekKind st
  if tk == tkNewline then do
    skipOne st
    skipNewlines st
    leadComments <- consumeComments st
    kInd <- peekKind st
    if kInd == tkIndent then do
      skipOne st
      body <- parseStmtList st tkDedent
      kDed <- peekKind st
      when (kDed == tkDedent) (skipOne st)
      let
        fullBody =
          if Array.length leadComments == 0 then body
          else map (\c -> { stmt: SComment c.text, blanks: c.blanks, inlineComment: Nothing }) leadComments <> body
      pure { body: fullBody, headerComment: ic }
    else do
      fail st "expected indented block"
      pure { body: [], headerComment: ic }
  else do
    stmts <- parseSimpleStmtLine st
    pure { body: stmts, headerComment: ic }

peekKindAfterComments :: forall r. PState r -> ST r Int
peekKindAfterComments (PState toks len posRef _) = do
  p0 <- STRef.read posRef
  pure (go p0)
  where
  go idx
    | idx >= len = tkEof
    | otherwise =
        let k = tokKind (unsafePartial (Array.unsafeIndex toks idx))
        in if k == tkComment || k == tkNewline then go (idx + 1) else k

parseIf :: forall r. PState r -> Int -> ST r StmtItem
parseIf st blanks = do
  expectSkip st tkKwIf "'if'"
  test <- parseNamedExpr st
  expectSkip st tkColon "':'"
  sRes <- parseSuite st
  elifsArr <- STArray.new
  elifDone <- STRef.new false
  ST.while (map not (STRef.read elifDone)) do
    nxtK <- peekKindAfterComments st
    if nxtK == tkKwElif then do
      skipNewlines st
      lead <- consumeComments st
      Token _ _ _ _ eBl <- advance st
      eTest <- parseNamedExpr st
      expectSkip st tkColon "':'"
      eSuite <- parseSuite st
      void (STArray.push
        { leadingComments: lead
        , test: eTest
        , inlineComment: eSuite.headerComment
        , body: eSuite.body
        , blanks: eBl
        }
        elifsArr)
    else do
      _ <- STRef.write true elifDone
      pure unit
  elifs <- STArray.unsafeFreeze elifsArr
  elseRes <- parseOptionalElse st
  pure
    { stmt: SIf
        { test
        , body: sRes.body
        , elifs
        , elseLeadingComments: elseRes.lead
        , elseInlineComment: elseRes.ic
        , elseBody: elseRes.body
        , elseBlanks: elseRes.blanks
        }
    , blanks
    , inlineComment: sRes.headerComment
    }

parseFor :: forall r. PState r -> Boolean -> Int -> ST r StmtItem
parseFor st isAsync blanks = do
  expectSkip st tkKwFor "'for'"
  target <- parseStarTargets st
  expectSkip st tkKwIn "'in'"
  iter <- parseExprList st true
  expectSkip st tkColon "':'"
  sRes <- parseSuite st
  elseRes <- parseOptionalElse st
  pure
    { stmt: SFor
        { isAsync
        , target
        , iter
        , body: sRes.body
        , elseLeadingComments: elseRes.lead
        , elseInlineComment: elseRes.ic
        , elseBody: elseRes.body
        , elseBlanks: elseRes.blanks
        }
    , blanks
    , inlineComment: sRes.headerComment
    }

parseWhile :: forall r. PState r -> Int -> ST r StmtItem
parseWhile st blanks = do
  expectSkip st tkKwWhile "'while'"
  test <- parseNamedExpr st
  expectSkip st tkColon "':'"
  sRes <- parseSuite st
  elseRes <- parseOptionalElse st
  pure
    { stmt: SWhile
        { test
        , body: sRes.body
        , elseLeadingComments: elseRes.lead
        , elseInlineComment: elseRes.ic
        , elseBody: elseRes.body
        , elseBlanks: elseRes.blanks
        }
    , blanks
    , inlineComment: sRes.headerComment
    }

parseOptionalElse
  :: forall r
   . PState r
  -> ST r { lead :: Array CommentLine, ic :: Maybe String, body :: Maybe (Array StmtItem), blanks :: Int }
parseOptionalElse st = do
  nxtK <- peekKindAfterComments st
  if nxtK == tkKwElse then do
    skipNewlines st
    lead <- consumeComments st
    Token _ _ _ _ bl <- advance st
    expectSkip st tkColon "':'"
    sRes <- parseSuite st
    pure { lead, ic: sRes.headerComment, body: Just sRes.body, blanks: bl }
  else
    pure { lead: [], ic: Nothing, body: Nothing, blanks: 0 }

isParenthesizedWith :: forall r. PState r -> ST r Boolean
isParenthesizedWith (PState toks len posRef _) = do
  p0 <- STRef.read posRef
  if p0 >= len || tokKind (unsafePartial (Array.unsafeIndex toks p0)) /= tkLParen then pure false
  else pure (go p0 0 false)
  where
  go i d saw
    | i >= len = false
    | otherwise =
        let k = tokKind (unsafePartial (Array.unsafeIndex toks i))
        in
          if k == tkLParen || k == tkLBracket || k == tkLBrace then go (i + 1) (d + 1) saw
          else if k == tkRParen || k == tkRBracket || k == tkRBrace then
            let nd = d - 1
            in
              if nd == 0 then
                let afterK = if i + 1 < len then tokKind (unsafePartial (Array.unsafeIndex toks (i + 1))) else tkEof
                in afterK == tkColon && saw
              else go (i + 1) nd saw
          else
            go (i + 1) d (saw || (d == 1 && (k == tkKwAs || k == tkComma)))

parseWith :: forall r. PState r -> Boolean -> Int -> ST r StmtItem
parseWith st isAsync blanks = do
  expectSkip st tkKwWith "'with'"
  parenWith <- isParenthesizedWith st
  wRes <-
    if parenWith then do
      skipOne st
      itemsArr <- STArray.new
      tcRef <- STRef.new false
      trComRef <- STRef.new ([] :: Array CommentLine)
      done <- STRef.new false
      ST.while (map not (STRef.read done)) do
        err <- hasError st
        if err then do
          _ <- STRef.write true done
          pure unit
        else do
          lead <- consumeComments st
          tk <- peekKind st
          if tk == tkRParen || tk == tkEof then do
            _ <- STRef.write lead trComRef
            _ <- STRef.write true done
            pure unit
          else do
            _ <- STRef.write false tcRef
            wItem <- parseOneWithItem st
            ic1 <- consumeInlineComment st
            kNext <- peekKind st
            ic <-
              if kNext == tkComma then do
                skipOne st
                _ <- STRef.write true tcRef
                ic2 <- consumeInlineComment st
                pure (if isJust ic2 then ic2 else ic1)
              else do
                _ <- STRef.write true done
                pure ic1
            void (STArray.push { leadingComments: lead, item: wItem, inlineComment: ic } itemsArr)
      expectSkip st tkRParen "')'"
      items <- STArray.unsafeFreeze itemsArr
      tc <- STRef.read tcRef
      trCom <- STRef.read trComRef
      pure { items, hasParens: true, hasTrailingComma: tc, trailingComments: trCom }
    else do
      itemsArr <- STArray.new
      done <- STRef.new false
      ST.while (map not (STRef.read done)) do
        wItem <- parseOneWithItem st
        _ <- STArray.push { leadingComments: [], item: wItem, inlineComment: Nothing } itemsArr
        kNext <- peekKind st
        if kNext == tkComma then skipOne st
        else do
          _ <- STRef.write true done
          pure unit
      items <- STArray.unsafeFreeze itemsArr
      pure { items, hasParens: false, hasTrailingComma: false, trailingComments: [] }
  expectSkip st tkColon "':'"
  sRes <- parseSuite st
  pure
    { stmt: SWith
        { isAsync
        , items: wRes.items
        , hasParens: wRes.hasParens
        , hasTrailingComma: wRes.hasTrailingComma
        , trailingComments: wRes.trailingComments
        , body: sRes.body
        }
    , blanks
    , inlineComment: sRes.headerComment
    }

parseOneWithItem :: forall r. PState r -> ST r WithItem
parseOneWithItem st = do
  ctxExpr <- parseExpr st
  tk <- peekKind st
  optVar <-
    if tk == tkKwAs then do
      skipOne st
      map Just (parseStarTargetSingle st)
    else
      pure Nothing
  pure { ctxExpr, optionalVar: optVar }

parseTry :: forall r. PState r -> Int -> ST r StmtItem
parseTry st blanks = do
  expectSkip st tkKwTry "'try'"
  expectSkip st tkColon "':'"
  bodyRes <- parseSuite st
  handlersArr <- STArray.new
  hDone <- STRef.new false
  ST.while (map not (STRef.read hDone)) do
    nxtK <- peekKindAfterComments st
    if nxtK == tkKwExcept then do
      skipNewlines st
      lead <- consumeComments st
      Token _ _ _ _ excBl <- advance st
      kStar <- peekKind st
      isStar <-
        if kStar == tkStar then do
          skipOne st
          pure true
        else pure false
      kAfter <- peekKind st
      typ <-
        if kAfter == tkColon then pure Nothing
        else map Just (parseExpr st)
      kAs <- peekKind st
      name <-
        if kAs == tkKwAs then do
          skipOne st
          Token _ nm _ _ _ <- expect st tkIdent "exception alias"
          pure (Just nm)
        else pure Nothing
      expectSkip st tkColon "':'"
      hSuite <- parseSuite st
      void (STArray.push
        { leadingComments: lead
        , isStar
        , typ
        , name
        , inlineComment: hSuite.headerComment
        , body: hSuite.body
        , blanks: excBl
        }
        handlersArr)
    else do
      _ <- STRef.write true hDone
      pure unit
  handlers <- STArray.unsafeFreeze handlersArr
  elseRes <- parseOptionalElse st
  nxtFin <- peekKindAfterComments st
  finRes <-
    if nxtFin == tkKwFinally then do
      skipNewlines st
      lead <- consumeComments st
      Token _ _ _ _ fBl <- advance st
      expectSkip st tkColon "':'"
      fSuite <- parseSuite st
      pure { lead, ic: fSuite.headerComment, body: Just fSuite.body, blanks: fBl }
    else
      pure { lead: [], ic: Nothing, body: Nothing, blanks: 0 }
  pure
    { stmt: STry
        { body: bodyRes.body
        , handlers
        , elseLeadingComments: elseRes.lead
        , elseInlineComment: elseRes.ic
        , elseBody: elseRes.body
        , elseBlanks: elseRes.blanks
        , finallyLeadingComments: finRes.lead
        , finallyInlineComment: finRes.ic
        , finallyBody: finRes.body
        , finallyBlanks: finRes.blanks
        }
    , blanks
    , inlineComment: bodyRes.headerComment
    }

parseSimpleStmtLine :: forall r. PState r -> ST r (Array StmtItem)
parseSimpleStmtLine st = do
  Token _ _ _ _ firstBlanks <- peek st
  firstStmt <- parseSmallStmt st
  kNext <- peekKind st
  if kNext /= tkSemi then do
    -- 99% fast path: single simple statement on the line (no STArray / ST.while!)
    ic <- consumeLineEnd st
    pure [ { stmt: firstStmt, blanks: firstBlanks, inlineComment: ic } ]
  else do
    arr <- STArray.new
    skipOne st
    kAfter0 <- peekKind st
    if kAfter0 == tkNewline || kAfter0 == tkInlineComment || kAfter0 == tkEof || kAfter0 == tkDedent then do
      ic <- consumeLineEnd st
      pure [ { stmt: firstStmt, blanks: firstBlanks, inlineComment: ic } ]
    else do
      _ <- STArray.push { stmt: firstStmt, blanks: firstBlanks, inlineComment: Nothing } arr
      done <- STRef.new false
      ST.while (map not (STRef.read done)) do
        err <- hasError st
        if err then do
          _ <- STRef.write true done
          pure unit
        else do
          stmt <- parseSmallStmt st
          kN <- peekKind st
          if kN == tkSemi then do
            skipOne st
            kA <- peekKind st
            if kA == tkNewline || kA == tkInlineComment || kA == tkEof || kA == tkDedent then do
              ic <- consumeLineEnd st
              _ <- STArray.push { stmt, blanks: 0, inlineComment: ic } arr
              _ <- STRef.write true done
              pure unit
            else
              void (STArray.push { stmt, blanks: 0, inlineComment: Nothing } arr)
          else do
            ic <- consumeLineEnd st
            _ <- STArray.push { stmt, blanks: 0, inlineComment: ic } arr
            _ <- STRef.write true done
            pure unit
      STArray.unsafeFreeze arr

parseSmallStmt :: forall r. PState r -> ST r Stmt
parseSmallStmt st = do
  tk <- peekKind st
  if tk == tkKwPass then do
    skipOne st
    pure SPass
  else if tk == tkKwBreak then do
    skipOne st
    pure SBreak
  else if tk == tkKwContinue then do
    skipOne st
    pure SContinue
  else if tk == tkKwReturn then do
    skipOne st
    k1 <- peekKind st
    if isStmtEnd k1 then pure (SReturn Nothing)
    else map (SReturn <<< Just) (parseExprList st true)
  else if tk == tkKwYield then do
    skipOne st
    k1 <- peekKind st
    if k1 == tkKwFrom then do
      skipOne st
      map SYieldFrom (parseExpr st)
    else if isStmtEnd k1 then pure (SYield Nothing)
    else map (SYield <<< Just) (parseExprList st true)
  else if tk == tkKwRaise then do
    skipOne st
    k1 <- peekKind st
    if isStmtEnd k1 then pure (SRaise Nothing Nothing)
    else do
      exc <- parseExpr st
      k2 <- peekKind st
      cause <-
        if k2 == tkKwFrom then do
          skipOne st
          map Just (parseExpr st)
        else pure Nothing
      pure (SRaise (Just exc) cause)
  else if tk == tkKwAssert then do
    skipOne st
    test <- parseExpr st
    k1 <- peekKind st
    msg <-
      if k1 == tkComma then do
        skipOne st
        map Just (parseExpr st)
      else pure Nothing
    pure (SAssert test msg)
  else if tk == tkKwDel then do
    skipOne st
    arr <- STArray.new
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      e <- parseExpr st
      _ <- STArray.push e arr
      k1 <- peekKind st
      if k1 == tkComma then do
        skipOne st
        k2 <- peekKind st
        when (isStmtEnd k2) do
          _ <- STRef.write true done
          pure unit
      else do
        _ <- STRef.write true done
        pure unit
    targets <- STArray.unsafeFreeze arr
    pure (SDel targets)
  else if tk == tkKwGlobal then do
    skipOne st
    map SGlobal (parseIdentList st)
  else if tk == tkKwNonlocal then do
    skipOne st
    map SNonlocal (parseIdentList st)
  else if tk == tkKwImport then
    parseImportStmt st
  else if tk == tkKwFrom then
    parseFromImportStmt st
  else
    parseExprOrAssignStmt st

isStmtEnd :: Int -> Boolean
isStmtEnd k =
  k == tkNewline || k == tkSemi || k == tkInlineComment || k == tkEof || k == tkDedent

parseIdentList :: forall r. PState r -> ST r (Array String)
parseIdentList st = do
  arr <- STArray.new
  done <- STRef.new false
  ST.while (map not (STRef.read done)) do
    Token _ txt _ _ _ <- expect st tkIdent "identifier"
    _ <- STArray.push txt arr
    k1 <- peekKind st
    if k1 == tkComma then skipOne st
    else do
      _ <- STRef.write true done
      pure unit
  STArray.unsafeFreeze arr

parseDottedName :: forall r. PState r -> ST r String
parseDottedName st = do
  Token _ first _ _ _ <- expect st tkIdent "module name"
  k1 <- peekKind st
  if k1 /= tkDot then pure first
  else do
    accRef <- STRef.new first
    ST.while (map (_ == tkDot) (peekKind st)) do
      skipOne st
      Token _ part _ _ _ <- expect st tkIdent "identifier after '.'"
      _ <- STRef.modify (\s -> s <> "." <> part) accRef
      pure unit
    STRef.read accRef

parseImportStmt :: forall r. PState r -> ST r Stmt
parseImportStmt st = do
  expectSkip st tkKwImport "'import'"
  arr <- STArray.new
  done <- STRef.new false
  ST.while (map not (STRef.read done)) do
    name <- parseDottedName st
    kAs <- peekKind st
    asName <-
      if kAs == tkKwAs then do
        skipOne st
        Token _ nm _ _ _ <- expect st tkIdent "alias"
        pure (Just nm)
      else pure Nothing
    _ <- STArray.push { name, asName } arr
    k1 <- peekKind st
    if k1 == tkComma then skipOne st
    else do
      _ <- STRef.write true done
      pure unit
  aliases <- STArray.unsafeFreeze arr
  pure (SImport aliases)

parseFromImportStmt :: forall r. PState r -> ST r Stmt
parseFromImportStmt st = do
  expectSkip st tkKwFrom "'from'"
  levelRef <- STRef.new 0
  ST.while (map (\k -> k == tkDot || k == tkEllipsis) (peekKind st)) do
    Token k _ _ _ _ <- advance st
    let inc = if k == tkEllipsis then 3 else 1
    _ <- STRef.modify (_ + inc) levelRef
    pure unit
  level <- STRef.read levelRef
  kMod <- peekKind st
  moduleName <-
    if kMod == tkIdent then map Just (parseDottedName st)
    else pure Nothing
  expectSkip st tkKwImport "'import'"
  kNext <- peekKind st
  if kNext == tkStar then do
    skipOne st
    pure
      ( SFromImport
          { level
          , moduleName
          , names: []
          , isStar: true
          , hasParens: false
          , hasTrailingComma: false
          , trailingComments: []
          }
      )
  else if kNext == tkLParen then do
    skipOne st
    arr <- STArray.new
    tcRef <- STRef.new false
    trComRef <- STRef.new ([] :: Array CommentLine)
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      err <- hasError st
      if err then do
        _ <- STRef.write true done
        pure unit
      else do
        lead <- consumeComments st
        tk <- peekKind st
        if tk == tkRParen || tk == tkEof then do
          _ <- STRef.write lead trComRef
          _ <- STRef.write true done
          pure unit
        else do
          _ <- STRef.write false tcRef
          Token _ nm _ _ _ <- expect st tkIdent "imported name"
          kAs <- peekKind st
          asName <-
            if kAs == tkKwAs then do
              skipOne st
              Token _ an _ _ _ <- expect st tkIdent "import alias"
              pure (Just an)
            else pure Nothing
          ic1 <- consumeInlineComment st
          kC <- peekKind st
          ic <-
            if kC == tkComma then do
              skipOne st
              _ <- STRef.write true tcRef
              ic2 <- consumeInlineComment st
              pure (if isJust ic2 then ic2 else ic1)
            else do
              _ <- STRef.write true done
              pure ic1
          void (STArray.push { leadingComments: lead, alias: { name: nm, asName }, inlineComment: ic } arr)
    expectSkip st tkRParen "')'"
    names <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    trCom <- STRef.read trComRef
    pure
      ( SFromImport
          { level
          , moduleName
          , names
          , isStar: false
          , hasParens: true
          , hasTrailingComma: tc
          , trailingComments: trCom
          }
      )
  else do
    arr <- STArray.new
    tcRef <- STRef.new false
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      err <- hasError st
      if err then do
        _ <- STRef.write true done
        pure unit
      else do
        tk <- peekKind st
        if isStmtEnd tk then do
          _ <- STRef.write true done
          pure unit
        else do
          _ <- STRef.write false tcRef
          Token _ nm _ _ _ <- expect st tkIdent "imported name"
          kAs <- peekKind st
          asName <-
            if kAs == tkKwAs then do
              skipOne st
              Token _ an _ _ _ <- expect st tkIdent "import alias"
              pure (Just an)
            else pure Nothing
          _ <- STArray.push { leadingComments: [], alias: { name: nm, asName }, inlineComment: Nothing } arr
          kC <- peekKind st
          if kC == tkComma then do
            skipOne st
            _ <- STRef.write true tcRef
            pure unit
          else do
            _ <- STRef.write true done
            pure unit
    names <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    pure
      ( SFromImport
          { level
          , moduleName
          , names
          , isStar: false
          , hasParens: false
          , hasTrailingComma: tc
          , trailingComments: []
          }
      )

parseExprOrAssignStmt :: forall r. PState r -> ST r Stmt
parseExprOrAssignStmt st = do
  first <- parseExprList st true
  tk <- peekKind st
  if tk == tkColon then do
    skipOne st
    ann <- parseExpr st
    kEq <- peekKind st
    val <-
      if kEq == tkAssign then do
        skipOne st
        map Just (parseExprList st true)
      else pure Nothing
    pure (SAnnAssign { target: first, ann, value: val })
  else if tk == tkAugAssign then do
    Token _ op _ _ _ <- advance st
    val <- parseExprList st true
    pure (SAugAssign { target: first, op, value: val })
  else if tk == tkAssign then do
    skipOne st
    rhs0 <- parseRhsExpr st
    kNext <- peekKind st
    if kNext /= tkAssign then
      -- 99% fast path: single assignment (no STArray / STRef!)
      pure (SAssign { targets: [ first ], value: rhs0 })
    else do
      targetsArr <- STArray.new
      _ <- STArray.push first targetsArr
      _ <- STArray.push rhs0 targetsArr
      rhsRef <- STRef.new rhs0
      done <- STRef.new false
      ST.while (map not (STRef.read done)) do
        kEq <- peekKind st
        if kEq == tkAssign then do
          skipOne st
          e <- parseRhsExpr st
          kN <- peekKind st
          if kN == tkAssign then
            void (STArray.push e targetsArr)
          else do
            _ <- STRef.write e rhsRef
            _ <- STRef.write true done
            pure unit
        else do
          _ <- STRef.write true done
          pure unit
      targets <- STArray.unsafeFreeze targetsArr
      rhs <- STRef.read rhsRef
      pure (SAssign { targets, value: rhs })
  else
    pure (SExpr first)

parseRhsExpr :: forall r. PState r -> ST r Expr
parseRhsExpr st = do
  tk <- peekKind st
  if tk == tkKwYield then do
    skipOne st
    k1 <- peekKind st
    if k1 == tkKwFrom then do
      skipOne st
      map EYieldFrom (parseExpr st)
    else if isStmtEnd k1 then pure (EYield Nothing)
    else map (EYield <<< Just) (parseExprList st true)
  else
    parseExprList st true

parseExprList :: forall r. PState r -> Boolean -> ST r Expr
parseExprList st allowStar = do
  first <- if allowStar then parseStarOrNamedExpr st else parseNamedExpr st
  tk <- peekKind st
  if tk /= tkComma then pure first
  else do
    arr <- STArray.new
    _ <- STArray.push { leadingComments: [], expr: first, inlineComment: Nothing } arr
    tcRef <- STRef.new false
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      kC <- peekKind st
      if kC == tkComma then do
        skipOne st
        kAfter <- peekKind st
        if isStmtEnd kAfter || kAfter == tkAssign || kAfter == tkColon || kAfter == tkAugAssign then do
          _ <- STRef.write true tcRef
          _ <- STRef.write true done
          pure unit
        else do
          e <- if allowStar then parseStarOrNamedExpr st else parseNamedExpr st
          void (STArray.push { leadingComments: [], expr: e, inlineComment: Nothing } arr)
      else do
        _ <- STRef.write true done
        pure unit
    items <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    pure (ETuple { items, hasParens: false, hasTrailingComma: tc, trailingComments: [] })

parseStarOrNamedExpr :: forall r. PState r -> ST r Expr
parseStarOrNamedExpr st = do
  tk <- peekKind st
  if tk == tkStar then do
    skipOne st
    map EStarred (parsePrec st precBitOr)
  else
    parseNamedExpr st

parseStarTargets :: forall r. PState r -> ST r Expr
parseStarTargets st = do
  first <- parseStarTargetSingle st
  tk <- peekKind st
  if tk /= tkComma then pure first
  else do
    arr <- STArray.new
    _ <- STArray.push { leadingComments: [], expr: first, inlineComment: Nothing } arr
    tcRef <- STRef.new false
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      kC <- peekKind st
      if kC == tkComma then do
        skipOne st
        kAfter <- peekKind st
        if kAfter == tkKwIn || kAfter == tkColon then do
          _ <- STRef.write true tcRef
          _ <- STRef.write true done
          pure unit
        else do
          e <- parseStarTargetSingle st
          void (STArray.push { leadingComments: [], expr: e, inlineComment: Nothing } arr)
      else do
        _ <- STRef.write true done
        pure unit
    items <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    pure (ETuple { items, hasParens: false, hasTrailingComma: tc, trailingComments: [] })

parseStarTargetSingle :: forall r. PState r -> ST r Expr
parseStarTargetSingle st = do
  tk <- peekKind st
  if tk == tkStar then do
    skipOne st
    map EStarred (parsePrimary st)
  else
    parsePrimary st

parseNamedExpr :: forall r. PState r -> ST r Expr
parseNamedExpr st = do
  k0 <- peekKind st
  if k0 == tkIdent then do
    k1 <- peekKindAt st 1
    if k1 == tkWalrus then do
      Token _ nm _ _ _ <- advance st
      skipOne st
      val <- parseExpr st
      pure (ENamedExpr { target: nm, value: val })
    else
      parseExpr st
  else
    parseExpr st

-- ============================================================================
-- Pratt / Precedence-Climbing Expression Parser (1 call for atoms, 0 STRefs!)
-- ============================================================================

precOr :: Int
precOr = 10

precAnd :: Int
precAnd = 20

precNot :: Int
precNot = 30

precCmp :: Int
precCmp = 40

precBitOr :: Int
precBitOr = 50

precBitXor :: Int
precBitXor = 60

precBitAnd :: Int
precBitAnd = 70

precShift :: Int
precShift = 80

precSum :: Int
precSum = 90

precTerm :: Int
precTerm = 100

precUnary :: Int
precUnary = 110

precPow :: Int
precPow = 120

-- | Fast O(1) infix operator precedence table (0 = not an infix operator).
infixPrec :: Int -> Int
infixPrec k
  | k == tkKwOr = precOr
  | k == tkKwAnd = precAnd
  | k == tkEq || k == tkNeq || k == tkLt || k == tkLe || k == tkGt || k == tkGe || k == tkKwIn || k == tkKwIs = precCmp
  | k == tkKwNot = precCmp -- only when followed by `in` (checked in parsePrecLoop)
  | k == tkPipe = precBitOr
  | k == tkCaret = precBitXor
  | k == tkAmp = precBitAnd
  | k == tkLShift || k == tkRShift = precShift
  | k == tkPlus || k == tkMinus = precSum
  | k == tkStar || k == tkAt || k == tkSlash || k == tkDoubleSlash || k == tkPercent = precTerm
  | k == tkDoubleStar = precPow
  | otherwise = 0

parseExpr :: forall r. PState r -> ST r Expr
parseExpr st = do
  tk <- peekKind st
  if tk == tkKwLambda then
    parseLambda st
  else do
    body <- parsePrec st precOr
    kIf <- peekKind st
    if kIf == tkKwIf then do
      skipOne st
      test <- parsePrec st precOr
      expectSkip st tkKwElse "'else'"
      orelse <- parseExpr st
      pure (ETernary { body, test, orelse })
    else
      pure body

parsePrec :: forall r. PState r -> Int -> ST r Expr
parsePrec st minPrec = do
  left <- parsePrefix st
  parsePrecLoop st minPrec left

parsePrefix :: forall r. PState r -> ST r Expr
parsePrefix st = do
  tk <- peekKind st
  if tk == tkKwNot then do
    skipOne st
    map (EUnary UNot) (parsePrec st precNot)
  else if tk == tkMinus then do
    skipOne st
    map (EUnary UNeg) (parsePrec st precUnary)
  else if tk == tkPlus then do
    skipOne st
    map (EUnary UPos) (parsePrec st precUnary)
  else if tk == tkTilde then do
    skipOne st
    map (EUnary UInvert) (parsePrec st precUnary)
  else if tk == tkKwAwait then do
    skipOne st
    map EAwait (parsePrimary st)
  else
    parsePrimary st

parsePrecLoop :: forall r. PState r -> Int -> Expr -> ST r Expr
parsePrecLoop st minPrec left = do
  tk <- peekKind st
  let p = infixPrec tk
  if p < minPrec then
    pure left
  else if p == precOr then do
    arr <- STArray.new
    _ <- STArray.push left arr
    ST.while (map (_ == tkKwOr) (peekKind st)) do
      skipOne st
      rhs <- parsePrec st precAnd
      void (STArray.push rhs arr)
    parts <- STArray.unsafeFreeze arr
    parsePrecLoop st minPrec (EBoolOp OpOr parts)
  else if p == precAnd then do
    arr <- STArray.new
    _ <- STArray.push left arr
    ST.while (map (_ == tkKwAnd) (peekKind st)) do
      skipOne st
      rhs <- parsePrec st precNot
      void (STArray.push rhs arr)
    parts <- STArray.unsafeFreeze arr
    parsePrecLoop st minPrec (EBoolOp OpAnd parts)
  else if p == precCmp then do
    mOp0 <- tryParseCmpOp st
    case mOp0 of
      Nothing -> pure left
      Just op0 -> do
        r0 <- parsePrec st precBitOr
        -- Check fast path: single comparison (98% of comparisons!)
        mOp1 <- tryParseCmpOp st
        case mOp1 of
          Nothing ->
            parsePrecLoop st minPrec (ECompare left [ Tuple op0 r0 ])
          Just op1 -> do
            arr <- STArray.new
            _ <- STArray.push (Tuple op0 r0) arr
            r1 <- parsePrec st precBitOr
            _ <- STArray.push (Tuple op1 r1) arr
            done <- STRef.new false
            ST.while (map not (STRef.read done)) do
              mOp <- tryParseCmpOp st
              case mOp of
                Nothing -> do
                  _ <- STRef.write true done
                  pure unit
                Just op -> do
                  r <- parsePrec st precBitOr
                  void (STArray.push (Tuple op r) arr)
            pairs <- STArray.unsafeFreeze arr
            parsePrecLoop st minPrec (ECompare left pairs)
  else if p == precPow then do
    skipOne st
    -- Power is right-associative and RHS binds tighter than unary (`2 ** -3`)
    rhs <- parsePrec st precUnary
    parsePrecLoop st minPrec (EBinOp OpPow left rhs)
  else do
    skipOne st
    rhs <- parsePrec st (p + 1)
    let
      op =
        if tk == tkPlus then OpAdd
        else if tk == tkMinus then OpSub
        else if tk == tkStar then OpMul
        else if tk == tkSlash then OpDiv
        else if tk == tkDoubleSlash then OpFloorDiv
        else if tk == tkPercent then OpMod
        else if tk == tkAt then OpMatMul
        else if tk == tkPipe then OpBitOr
        else if tk == tkCaret then OpBitXor
        else if tk == tkAmp then OpBitAnd
        else if tk == tkLShift then OpLShift
        else OpRShift
    parsePrecLoop st minPrec (EBinOp op left rhs)

parseLambda :: forall r. PState r -> ST r Expr
parseLambda st = do
  expectSkip st tkKwLambda "'lambda'"
  arr <- STArray.new
  k0 <- peekKind st
  when (k0 /= tkColon) do
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      tk <- peekKind st
      if tk == tkColon || tk == tkEof then do
        _ <- STRef.write true done
        pure unit
      else do
        p <- parseLambdaParam st
        _ <- STArray.push p arr
        kNext <- peekKind st
        if kNext == tkComma then skipOne st
        else do
          _ <- STRef.write true done
          pure unit
  expectSkip st tkColon "':'"
  body <- parseExpr st
  params <- STArray.unsafeFreeze arr
  pure (ELambda { params, body })

parseLambdaParam :: forall r. PState r -> ST r Param
parseLambdaParam st = do
  tk <- peekKind st
  if tk == tkSlash then do
    skipOne st
    pure ParamPosOnly
  else if tk == tkStar then do
    skipOne st
    Token k1 txt1 _ _ _ <- peek st
    if k1 == tkIdent then do
      skipOne st
      pure (ParamStarArg { name: txt1, ann: Nothing })
    else
      pure ParamStarOnly
  else if tk == tkDoubleStar then do
    skipOne st
    Token _ nm _ _ _ <- expect st tkIdent "lambda param name"
    pure (ParamKwArg { name: nm, ann: Nothing })
  else do
    Token _ nm _ _ _ <- expect st tkIdent "lambda param name"
    kEq <- peekKind st
    defVal <-
      if kEq == tkAssign then do
        skipOne st
        map Just (parseExpr st)
      else pure Nothing
    pure (ParamRegular { name: nm, ann: Nothing, defaultVal: defVal })

tryParseCmpOp :: forall r. PState r -> ST r (Maybe CmpOp)
tryParseCmpOp st = do
  tk <- peekKind st
  if tk == tkEq then do
    skipOne st
    pure (Just CmpEq)
  else if tk == tkNeq then do
    skipOne st
    pure (Just CmpNeq)
  else if tk == tkLt then do
    skipOne st
    pure (Just CmpLt)
  else if tk == tkLe then do
    skipOne st
    pure (Just CmpLe)
  else if tk == tkGt then do
    skipOne st
    pure (Just CmpGt)
  else if tk == tkGe then do
    skipOne st
    pure (Just CmpGe)
  else if tk == tkKwIn then do
    skipOne st
    pure (Just CmpIn)
  else if tk == tkKwIs then do
    skipOne st
    k1 <- peekKind st
    if k1 == tkKwNot then do
      skipOne st
      pure (Just CmpIsNot)
    else
      pure (Just CmpIs)
  else if tk == tkKwNot then do
    k1 <- peekKindAt st 1
    if k1 == tkKwIn then do
      skipOne st
      skipOne st
      pure (Just CmpNotIn)
    else
      pure Nothing
  else
    pure Nothing

parsePrimary :: forall r. PState r -> ST r Expr
parsePrimary st = do
  base <- parseAtom st
  parsePrimaryTail st base

parsePrimaryTail :: forall r. PState r -> Expr -> ST r Expr
parsePrimaryTail st cur = do
  tk <- peekKind st
  if tk == tkDot then do
    skipOne st
    Token _ attr _ _ _ <- expect st tkIdent "attribute name"
    parsePrimaryTail st (EAttr cur attr)
  else if tk == tkLParen then do
    skipOne st
    aRes <- parseArgList st tkRParen
    expectSkip st tkRParen "')'"
    parsePrimaryTail st
      ( ECall
          { func: cur
          , args: aRes.args
          , hasTrailingComma: aRes.hasTrailingComma
          , trailingComments: aRes.trailingComments
          }
      )
  else if tk == tkLBracket then do
    skipOne st
    sRes <- parseSubscriptSlices st
    expectSkip st tkRBracket "']'"
    parsePrimaryTail st
      ( ESubscript
          { value: cur
          , slices: sRes.slices
          , hasTrailingComma: sRes.hasTrailingComma
          }
      )
  else
    pure cur

parseArgList
  :: forall r
   . PState r
  -> Int
  -> ST r { args :: Array ArgItem, hasTrailingComma :: Boolean, trailingComments :: Array CommentLine }
parseArgList st closeKind = do
  k0 <- peekKind st
  if k0 == closeKind then
    pure { args: [], hasTrailingComma: false, trailingComments: [] }
  else do
    arr <- STArray.new
    tcRef <- STRef.new false
    trComRef <- STRef.new ([] :: Array CommentLine)
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      err <- hasError st
      if err then do
        _ <- STRef.write true done
        pure unit
      else do
        lead <- consumeComments st
        tk <- peekKind st
        if tk == closeKind || tk == tkEof then do
          _ <- STRef.write lead trComRef
          _ <- STRef.write true done
          pure unit
        else do
          _ <- STRef.write false tcRef
          arg <- parseOneArg st
          ic1 <- consumeInlineComment st
          kNext <- peekKind st
          ic <-
            if kNext == tkComma then do
              skipOne st
              _ <- STRef.write true tcRef
              ic2 <- consumeInlineComment st
              pure (if isJust ic2 then ic2 else ic1)
            else do
              _ <- STRef.write true done
              pure ic1
          void (STArray.push { leadingComments: lead, arg, inlineComment: ic } arr)
    args <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    trCom <- STRef.read trComRef
    pure { args, hasTrailingComma: tc, trailingComments: trCom }

parseOneArg :: forall r. PState r -> ST r Arg
parseOneArg st = do
  k0 <- peekKind st
  if k0 == tkDoubleStar then do
    skipOne st
    map ArgKwStar (parseExpr st)
  else if k0 == tkStar then do
    skipOne st
    map ArgStar (parseExpr st)
  else if k0 == tkIdent then do
    k1 <- peekKindAt st 1
    if k1 == tkAssign then do
      Token _ nm _ _ _ <- advance st
      skipOne st
      val <- parseExpr st
      pure (ArgKw { name: nm, value: val })
    else do
      e <- parseNamedExpr st
      kComp <- peekKind st
      if isCompStart kComp then do
        clauses <- parseCompClauses st
        pure (ArgPos (EGenExp { elt: e, clauses, hasParens: false }))
      else
        pure (ArgPos e)
  else do
    e <- parseNamedExpr st
    kComp <- peekKind st
    if isCompStart kComp then do
      clauses <- parseCompClauses st
      pure (ArgPos (EGenExp { elt: e, clauses, hasParens: false }))
    else
      pure (ArgPos e)

isCompStart :: Int -> Boolean
isCompStart k = k == tkKwFor || k == tkKwAsync

parseCompClauses :: forall r. PState r -> ST r (Array CompClause)
parseCompClauses st = do
  arr <- STArray.new
  done <- STRef.new false
  ST.while (map not (STRef.read done)) do
    tk <- peekKind st
    if tk == tkKwAsync then do
      k1 <- peekKindAt st 1
      if k1 == tkKwFor then do
        skipOne st
        skipOne st
        clause <- parseOneCompClause st true
        void (STArray.push clause arr)
      else do
        _ <- STRef.write true done
        pure unit
    else if tk == tkKwFor then do
      skipOne st
      clause <- parseOneCompClause st false
      void (STArray.push clause arr)
    else do
      _ <- STRef.write true done
      pure unit
  STArray.unsafeFreeze arr

parseOneCompClause :: forall r. PState r -> Boolean -> ST r CompClause
parseOneCompClause st isAsync = do
  target <- parseStarTargets st
  expectSkip st tkKwIn "'in'"
  iter <- parsePrec st precOr
  kIf <- peekKind st
  ifs <-
    if kIf /= tkKwIf then pure []
    else do
      ifsArr <- STArray.new
      ST.while (map (_ == tkKwIf) (peekKind st)) do
        skipOne st
        cond <- parsePrec st precOr
        void (STArray.push cond ifsArr)
      STArray.unsafeFreeze ifsArr
  pure { isAsync, target, iter, ifs }

parseSubscriptSlices :: forall r. PState r -> ST r { slices :: Array SlicePart, hasTrailingComma :: Boolean }
parseSubscriptSlices st = do
  first <- parseOneSlicePart st
  kNext <- peekKind st
  if kNext /= tkComma then
    pure { slices: [ first ], hasTrailingComma: false }
  else do
    arr <- STArray.new
    _ <- STArray.push first arr
    skipOne st
    tcRef <- STRef.new true
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      err <- hasError st
      if err then do
        _ <- STRef.write true done
        pure unit
      else do
        tk <- peekKind st
        if tk == tkRBracket || tk == tkEof then do
          _ <- STRef.write true done
          pure unit
        else do
          _ <- STRef.write false tcRef
          part <- parseOneSlicePart st
          _ <- STArray.push part arr
          kN <- peekKind st
          if kN == tkComma then do
            skipOne st
            _ <- STRef.write true tcRef
            pure unit
          else do
            _ <- STRef.write true done
            pure unit
    slices <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    pure { slices, hasTrailingComma: tc }

parseOneSlicePart :: forall r. PState r -> ST r SlicePart
parseOneSlicePart st = do
  k0 <- peekKind st
  if k0 == tkColon then do
    skipOne st
    parseSliceTail st Nothing
  else do
    e0 <- parseNamedExpr st
    k1 <- peekKind st
    if k1 == tkColon then do
      skipOne st
      parseSliceTail st (Just e0)
    else
      pure (SliceIndex e0)

parseSliceTail :: forall r. PState r -> Maybe Expr -> ST r SlicePart
parseSliceTail st mStart = do
  k1 <- peekKind st
  mStop <-
    if k1 == tkColon || k1 == tkComma || k1 == tkRBracket then pure Nothing
    else map Just (parseExpr st)
  k2 <- peekKind st
  mStep <-
    if k2 == tkColon then do
      skipOne st
      k3 <- peekKind st
      if k3 == tkComma || k3 == tkRBracket then pure Nothing
      else map Just (parseExpr st)
    else pure Nothing
  pure (SliceRange mStart mStop mStep)

parseAtom :: forall r. PState r -> ST r Expr
parseAtom st = do
  Token tk txt _ _ _ <- peek st
  if tk == tkIdent then do
    skipOne st
    pure (EName txt)
  else if tk == tkNumber then do
    skipOne st
    pure (ENumber txt)
  else if tk == tkString then do
    skipOne st
    kNext <- peekKind st
    if kNext /= tkString then pure (EStrings [ txt ])
    else do
      arr <- STArray.new
      _ <- STArray.push txt arr
      ST.while (map (_ == tkString) (peekKind st)) do
        Token _ sTxt _ _ _ <- advance st
        void (STArray.push sTxt arr)
      ss <- STArray.unsafeFreeze arr
      pure (EStrings ss)
  else if tk == tkKwTrue then do
    skipOne st
    pure (EBool true)
  else if tk == tkKwFalse then do
    skipOne st
    pure (EBool false)
  else if tk == tkKwNone then do
    skipOne st
    pure ENone
  else if tk == tkEllipsis then do
    skipOne st
    pure EEllipsis
  else if tk == tkLParen then
    parseParenExpr st
  else if tk == tkLBracket then
    parseListOrComp st
  else if tk == tkLBrace then
    parseDictOrSet st
  else do
    fail st "expected expression"
    skipOne st
    pure ENone

parseParenExpr :: forall r. PState r -> ST r Expr
parseParenExpr st = do
  expectSkip st tkLParen "'('"
  lead0 <- consumeComments st
  k0 <- peekKind st
  if k0 == tkRParen then do
    skipOne st
    pure (ETuple { items: [], hasParens: true, hasTrailingComma: false, trailingComments: lead0 })
  else if k0 == tkKwYield then do
    skipOne st
    k1 <- peekKind st
    yExpr <-
      if k1 == tkKwFrom then do
        skipOne st
        map EYieldFrom (parseExpr st)
      else if k1 == tkRParen then pure (EYield Nothing)
      else map (EYield <<< Just) (parseExprList st true)
    ic <- consumeInlineComment st
    tr <- consumeComments st
    expectSkip st tkRParen "')'"
    pure (EParen { expr: yExpr, leadingComments: lead0, inlineComment: ic, trailingComments: tr })
  else do
    first <- parseStarOrNamedExpr st
    k1 <- peekKind st
    if isCompStart k1 then do
      clauses <- parseCompClauses st
      expectSkip st tkRParen "')'"
      pure (EGenExp { elt: first, clauses, hasParens: true })
    else do
      ic0 <- consumeInlineComment st
      kAfter <- peekKind st
      if kAfter == tkComma then do
        skipOne st
        ic0b <- consumeInlineComment st
        let firstIc = if isJust ic0b then ic0b else ic0
        arr <- STArray.new
        _ <- STArray.push { leadingComments: lead0, expr: first, inlineComment: firstIc } arr
        tcRef <- STRef.new true
        trComRef <- STRef.new ([] :: Array CommentLine)
        done <- STRef.new false
        ST.while (map not (STRef.read done)) do
          err <- hasError st
          if err then do
            _ <- STRef.write true done
            pure unit
          else do
            lead <- consumeComments st
            tk <- peekKind st
            if tk == tkRParen || tk == tkEof then do
              _ <- STRef.write lead trComRef
              _ <- STRef.write true done
              pure unit
            else do
              _ <- STRef.write false tcRef
              e <- parseStarOrNamedExpr st
              ic1 <- consumeInlineComment st
              kNext <- peekKind st
              ic <-
                if kNext == tkComma then do
                  skipOne st
                  _ <- STRef.write true tcRef
                  ic2 <- consumeInlineComment st
                  pure (if isJust ic2 then ic2 else ic1)
                else do
                  _ <- STRef.write true done
                  pure ic1
              void (STArray.push { leadingComments: lead, expr: e, inlineComment: ic } arr)
        expectSkip st tkRParen "')'"
        items <- STArray.unsafeFreeze arr
        tc <- STRef.read tcRef
        trCom <- STRef.read trComRef
        pure (ETuple { items, hasParens: true, hasTrailingComma: tc, trailingComments: trCom })
      else do
        tr <- consumeComments st
        expectSkip st tkRParen "')'"
        pure (EParen { expr: first, leadingComments: lead0, inlineComment: ic0, trailingComments: tr })

parseListOrComp :: forall r. PState r -> ST r Expr
parseListOrComp st = do
  expectSkip st tkLBracket "'['"
  lead0 <- consumeComments st
  k0 <- peekKind st
  if k0 == tkRBracket then do
    skipOne st
    pure (EList { items: [], hasTrailingComma: false, trailingComments: lead0 })
  else do
    first <- parseStarOrNamedExpr st
    k1 <- peekKind st
    if isCompStart k1 then do
      clauses <- parseCompClauses st
      expectSkip st tkRBracket "']'"
      pure (EListComp { elt: first, clauses })
    else do
      ic0 <- consumeInlineComment st
      kAfter <- peekKind st
      if kAfter == tkComma then do
        skipOne st
        arr <- STArray.new
        tcRef <- STRef.new true
        trComRef <- STRef.new ([] :: Array CommentLine)
        ic0b <- consumeInlineComment st
        let firstIc = if isJust ic0b then ic0b else ic0
        _ <- STArray.push { leadingComments: lead0, expr: first, inlineComment: firstIc } arr
        done <- STRef.new false
        ST.while (map not (STRef.read done)) do
          err <- hasError st
          if err then do
            _ <- STRef.write true done
            pure unit
          else do
            lead <- consumeComments st
            tk <- peekKind st
            if tk == tkRBracket || tk == tkEof then do
              _ <- STRef.write lead trComRef
              _ <- STRef.write true done
              pure unit
            else do
              _ <- STRef.write false tcRef
              e <- parseStarOrNamedExpr st
              ic1 <- consumeInlineComment st
              kNext <- peekKind st
              ic <-
                if kNext == tkComma then do
                  skipOne st
                  _ <- STRef.write true tcRef
                  ic2 <- consumeInlineComment st
                  pure (if isJust ic2 then ic2 else ic1)
                else do
                  _ <- STRef.write true done
                  pure ic1
              void (STArray.push { leadingComments: lead, expr: e, inlineComment: ic } arr)
        expectSkip st tkRBracket "']'"
        items <- STArray.unsafeFreeze arr
        tc <- STRef.read tcRef
        trCom <- STRef.read trComRef
        pure (EList { items, hasTrailingComma: tc, trailingComments: trCom })
      else do
        tr <- consumeComments st
        expectSkip st tkRBracket "']'"
        pure (EList { items: [ { leadingComments: lead0, expr: first, inlineComment: ic0 } ], hasTrailingComma: false, trailingComments: tr })

parseDictOrSet :: forall r. PState r -> ST r Expr
parseDictOrSet st = do
  expectSkip st tkLBrace "'{'"
  lead0 <- consumeComments st
  k0 <- peekKind st
  if k0 == tkRBrace then do
    skipOne st
    pure (EDict { items: [], hasTrailingComma: false, trailingComments: lead0 })
  else if k0 == tkDoubleStar then do
    skipOne st
    uExpr <- parsePrec st precBitOr
    parseRestOfDict st lead0 (DictUnpack uExpr)
  else do
    first <- parseStarOrNamedExpr st
    k1 <- peekKind st
    if k1 == tkColon then do
      skipOne st
      val0 <- parseExpr st
      kComp <- peekKind st
      if isCompStart kComp then do
        clauses <- parseCompClauses st
        expectSkip st tkRBrace "'}'"
        pure (EDictComp { key: first, val: val0, clauses })
      else
        parseRestOfDict st lead0 (DictKV first val0)
    else if isCompStart k1 then do
      clauses <- parseCompClauses st
      expectSkip st tkRBrace "'}'"
      pure (ESetComp { elt: first, clauses })
    else do
      ic0 <- consumeInlineComment st
      kAfter <- peekKind st
      if kAfter == tkComma then do
        skipOne st
        arr <- STArray.new
        tcRef <- STRef.new true
        trComRef <- STRef.new ([] :: Array CommentLine)
        ic0b <- consumeInlineComment st
        let firstIc = if isJust ic0b then ic0b else ic0
        _ <- STArray.push { leadingComments: lead0, expr: first, inlineComment: firstIc } arr
        done <- STRef.new false
        ST.while (map not (STRef.read done)) do
          err <- hasError st
          if err then do
            _ <- STRef.write true done
            pure unit
          else do
            lead <- consumeComments st
            tk <- peekKind st
            if tk == tkRBrace || tk == tkEof then do
              _ <- STRef.write lead trComRef
              _ <- STRef.write true done
              pure unit
            else do
              _ <- STRef.write false tcRef
              e <- parseStarOrNamedExpr st
              ic1 <- consumeInlineComment st
              kNext <- peekKind st
              ic <-
                if kNext == tkComma then do
                  skipOne st
                  _ <- STRef.write true tcRef
                  ic2 <- consumeInlineComment st
                  pure (if isJust ic2 then ic2 else ic1)
                else do
                  _ <- STRef.write true done
                  pure ic1
              void (STArray.push { leadingComments: lead, expr: e, inlineComment: ic } arr)
        expectSkip st tkRBrace "'}'"
        items <- STArray.unsafeFreeze arr
        tc <- STRef.read tcRef
        trCom <- STRef.read trComRef
        pure (ESet { items, hasTrailingComma: tc, trailingComments: trCom })
      else do
        tr <- consumeComments st
        expectSkip st tkRBrace "'}'"
        pure (ESet { items: [ { leadingComments: lead0, expr: first, inlineComment: ic0 } ], hasTrailingComma: false, trailingComments: tr })

parseRestOfDict :: forall r. PState r -> Array CommentLine -> DictEntry -> ST r Expr
parseRestOfDict st lead0 entry0 = do
  ic0 <- consumeInlineComment st
  kAfter <- peekKind st
  if kAfter == tkComma then do
    skipOne st
    arr <- STArray.new
    tcRef <- STRef.new true
    trComRef <- STRef.new ([] :: Array CommentLine)
    ic0b <- consumeInlineComment st
    let firstIc = if isJust ic0b then ic0b else ic0
    _ <- STArray.push { leadingComments: lead0, entry: entry0, inlineComment: firstIc } arr
    done <- STRef.new false
    ST.while (map not (STRef.read done)) do
      err <- hasError st
      if err then do
        _ <- STRef.write true done
        pure unit
      else do
        lead <- consumeComments st
        tk <- peekKind st
        if tk == tkRBrace || tk == tkEof then do
          _ <- STRef.write lead trComRef
          _ <- STRef.write true done
          pure unit
        else do
          _ <- STRef.write false tcRef
          entry <-
            if tk == tkDoubleStar then do
              skipOne st
              map DictUnpack (parsePrec st precBitOr)
            else do
              k <- parseExpr st
              expectSkip st tkColon "':'"
              v <- parseExpr st
              pure (DictKV k v)
          ic1 <- consumeInlineComment st
          kNext <- peekKind st
          ic <-
            if kNext == tkComma then do
              skipOne st
              _ <- STRef.write true tcRef
              ic2 <- consumeInlineComment st
              pure (if isJust ic2 then ic2 else ic1)
            else do
              _ <- STRef.write true done
              pure ic1
          void (STArray.push { leadingComments: lead, entry, inlineComment: ic } arr)
    expectSkip st tkRBrace "'}'"
    items <- STArray.unsafeFreeze arr
    tc <- STRef.read tcRef
    trCom <- STRef.read trComRef
    pure (EDict { items, hasTrailingComma: tc, trailingComments: trCom })
  else do
    tr <- consumeComments st
    expectSkip st tkRBrace "'}'"
    pure (EDict { items: [ { leadingComments: lead0, entry: entry0, inlineComment: ic0 } ], hasTrailingComma: false, trailingComments: tr })
