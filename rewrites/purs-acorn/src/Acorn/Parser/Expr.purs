module Acorn.Parser.Expr
  ( stepExpr
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Int.Bits ((.|.), shl)
import Acorn.Ast
  ( litBigInt
  , litFalse
  , litNull
  , litNumber
  , litString
  , litTrue
  , nkArrayExpression
  , nkIdentifier
  , nkLiteral
  , nkMetaProperty
  , nkObjectExpression
  , nkPrivateIdentifier
  , nkSuper
  , nkThisExpression
  , nkYieldExpression
  )
import Acorn.Parser.Core
  ( eat
  , goBinding
  , goExpr
  , kImportCall
  , kNewCallee
  , kParenItem
  , kPostExpr
  , kUnary
  , kYieldArg
  , lvlAssign
  , lvlSeq
  , lvlSubNoCall
  , lvlUnary
  , mdObjProp
  , packPostCtx
  , parseIdent
  , parseRegexpAtom
  , restoreLex
  , retVal
  , runPostBinary
  , runPostExpr
  , saveLex
  , startArrayNextElem
  , startArrowBody
  , startClass
  , startFunction
  , startTemplate
  )
import Acorn.Token
  ( cwAsync
  , cwEsc
  , cwMeta
  , cwTarget
  , tkArrow
  , tkAwait
  , tkBang
  , tkColon
  , tkComma
  , tkDelete
  , tkDot
  , tkEllipsis
  , tkEof
  , tkFunction
  , tkIdent
  , tkLParen
  , tkMinus
  , tkMinusMinus
  , tkPlus
  , tkPlusPlus
  , tkRBrace
  , tkRBracket
  , tkRParen
  , tkSemi
  , tkStar
  , tkTilde
  , tkTypeof
  , tkVoid
  , tkYield
  )
import Acorn.Tokenizer
  ( beginList
  , commitList
  , eExpectedMeta
  , eExpectedTarget
  , eUnexpectedImport
  , eUnexpectedRParen
  , eUnexpectedTok
  , emitNode
  , getReg
  , nextToken
  , pushF2
  , pushF5
  , pushF6
  , pushList
  , rArg0
  , rArg1
  , rHadNl
  , rInAsync
  , rInGen
  , rMode
  , rPrevEnd
  , rTokEnd
  , rTokExtra
  , rTokKind
  , rTokStart
  , setErr
  , setReg
  )

tryLeafAtom :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Int
tryLeafAtom cu len regs nodes tk startPos = case tk of
  1 -> do
    ex <- getReg regs rTokExtra
    if ex /= cwAsync then do
      e <- getReg regs rTokEnd
      nextToken cu len regs
      let hasEscFlag = if ex == cwEsc then 1 else 0
      emitNode regs nodes nkIdentifier startPos e (hasEscFlag .|. (ex `shl` 4)) (-1) (-1) (-1) (-1)
    else pure (-1)
  3 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral startPos e litNumber (-1) (-1) (-1) (-1)
  5 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral startPos e litString (-1) (-1) (-1) (-1)
  36 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkThisExpression startPos e 0 (-1) (-1) (-1) (-1)
  38 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral startPos e litTrue (-1) (-1) (-1) (-1)
  23 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral startPos e litFalse (-1) (-1) (-1) (-1)
  32 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral startPos e litNull (-1) (-1) (-1) (-1)
  4 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral startPos e litBigInt (-1) (-1) (-1) (-1)
  2 -> do
    e <- getReg regs rTokEnd
    ex <- getReg regs rTokExtra
    nextToken cu len regs
    emitNode regs nodes nkPrivateIdentifier startPos e ex (-1) (-1) (-1) (-1)
  34 -> do
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkSuper startPos e 0 (-1) (-1) (-1) (-1)
  90 -> parseRegexpAtom cu len regs nodes
  99 -> parseRegexpAtom cu len regs nodes
  _ -> pure (-1)

stepExprAsync :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
stepExprAsync cu len regs nodes children fStack scratch startPos level allowIn = do
  snap <- saveLex regs
  nextToken cu len regs
  tk1 <- getReg regs rTokKind
  nl1 <- getReg regs rHadNl
  if tk1 == tkFunction && nl1 == 0 then do
    pushF5 regs fStack startPos level allowIn 0 kPostExpr
    startFunction cu len regs nodes children fStack scratch startPos false true 1
  else if (tk1 == tkIdent || tk1 == tkAwait || tk1 == tkYield) && nl1 == 0 then do
    snap2 <- saveLex regs
    nextToken cu len regs
    tk2 <- getReg regs rTokKind
    nl2 <- getReg regs rHadNl
    if tk2 == tkArrow && nl2 == 0 then do
      restoreLex regs snap2
      pId <- parseIdent cu len regs nodes false
      base <- beginList regs
      pushList regs scratch pId
      pStart <- commitList regs children scratch base
      if level == lvlSeq then
        pushF5 regs fStack startPos level allowIn 0 kPostExpr
      else pure unit
      startArrowBody cu len regs fStack startPos pStart 1 1 allowIn
    else do
      restoreLex regs snap
      id <- parseIdent cu len regs nodes false
      runPostExpr cu len regs nodes children fStack scratch id startPos (packPostCtx level allowIn 0 0)
  else do
    restoreLex regs snap
    id <- parseIdent cu len regs nodes false
    runPostExpr cu len regs nodes children fStack scratch id startPos (packPostCtx level allowIn 0 0)

stepExprNewImport :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
stepExprNewImport cu len regs nodes children fStack scratch tk startPos level allowIn =
  if tk == 31 then do -- new / new.target
    metaEnd <- getReg regs rTokEnd
    nextToken cu len regs
    hasDot <- eat cu len regs tkDot
    if hasDot then do
      tkT <- getReg regs rTokKind
      exT <- getReg regs rTokExtra
      if tkT /= tkIdent || exT /= cwTarget then do
        p <- getReg regs rTokStart
        setErr regs p eExpectedTarget
      else do
        tStart <- getReg regs rTokStart
        tEnd <- getReg regs rTokEnd
        nextToken cu len regs
        metaId <- emitNode regs nodes nkIdentifier startPos metaEnd 0 (-1) (-1) (-1) (-1)
        propId <- emitNode regs nodes nkIdentifier tStart tEnd 0 (-1) (-1) (-1) (-1)
        mp <- emitNode regs nodes nkMetaProperty startPos tEnd 0 metaId propId (-1) (-1)
        runPostExpr cu len regs nodes children fStack scratch mp startPos (packPostCtx level allowIn 0 0)
    else do
      pushF5 regs fStack startPos level allowIn 0 kPostExpr
      pushF2 regs fStack startPos kNewCallee
      goExpr regs lvlSubNoCall 1
  else do -- import() / import.meta
    metaEnd <- getReg regs rTokEnd
    nextToken cu len regs
    tkI <- getReg regs rTokKind
    if tkI == tkDot then do
      nextToken cu len regs
      tkM <- getReg regs rTokKind
      exM <- getReg regs rTokExtra
      if tkM /= tkIdent || exM /= cwMeta then do
        p <- getReg regs rTokStart
        setErr regs p eExpectedMeta
      else do
        mStart <- getReg regs rTokStart
        mEnd <- getReg regs rTokEnd
        nextToken cu len regs
        metaId <- emitNode regs nodes nkIdentifier startPos metaEnd 0 (-1) (-1) (-1) (-1)
        propId <- emitNode regs nodes nkIdentifier mStart mEnd 0 (-1) (-1) (-1) (-1)
        mp <- emitNode regs nodes nkMetaProperty startPos mEnd 0 metaId propId (-1) (-1)
        runPostExpr cu len regs nodes children fStack scratch mp startPos (packPostCtx level allowIn 0 0)
    else if tkI == tkLParen then do
      nextToken cu len regs
      pushF5 regs fStack startPos level allowIn 0 kPostExpr
      pushF2 regs fStack startPos kImportCall
      goExpr regs lvlAssign 1
    else
      setErr regs startPos eUnexpectedImport

stepExprCompound :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
stepExprCompound cu len regs nodes children fStack scratch tk startPos level allowIn = case tk of
  1 -> stepExprAsync cu len regs nodes children fStack scratch startPos level allowIn
  7 -> startTemplate cu len regs nodes children fStack scratch (-1) startPos (packPostCtx level allowIn 0 0)
  52 -> do -- '(' paren or arrow
    nextToken cu len regs
    tk0 <- getReg regs rTokKind
    if tk0 == tkRParen then do
      nextToken cu len regs
      tkAfter <- getReg regs rTokKind
      nl <- getReg regs rHadNl
      if tkAfter == tkArrow && nl == 0 then do
        if level == lvlSeq then
          pushF5 regs fStack startPos level allowIn 0 kPostExpr
        else pure unit
        startArrowBody cu len regs fStack startPos 0 0 0 allowIn
      else do
        p <- getReg regs rTokStart
        setErr regs p eUnexpectedRParen
    else do
      pushF5 regs fStack startPos level allowIn 0 kPostExpr
      base <- beginList regs
      if tk0 == tkEllipsis then do
        rStart <- getReg regs rTokStart
        nextToken cu len regs
        pushF6 regs fStack startPos base 1 rStart 1 kParenItem
        goBinding regs
      else do
        pushF6 regs fStack startPos base 0 0 0 kParenItem
        goExpr regs lvlAssign 1
  54 -> do -- '[' array literal
    nextToken cu len regs
    tk0 <- getReg regs rTokKind
    if tk0 == tkRBracket then do
      end <- getReg regs rTokEnd
      nextToken cu len regs
      n <- emitNode regs nodes nkArrayExpression startPos end 0 0 0 (-1) (-1)
      runPostExpr cu len regs nodes children fStack scratch n startPos (packPostCtx level allowIn 0 0)
    else do
      pushF5 regs fStack startPos level allowIn 0 kPostExpr
      base <- beginList regs
      startArrayNextElem cu len regs nodes children fStack scratch startPos base
  50 -> do -- '{' object literal
    nextToken cu len regs
    tk0 <- getReg regs rTokKind
    if tk0 == tkRBrace then do
      end <- getReg regs rTokEnd
      nextToken cu len regs
      n <- emitNode regs nodes nkObjectExpression startPos end 0 0 0 (-1) (-1)
      runPostExpr cu len regs nodes children fStack scratch n startPos (packPostCtx level allowIn 0 0)
    else do
      pushF5 regs fStack startPos level allowIn 0 kPostExpr
      base <- beginList regs
      pushF2 regs fStack startPos base
      setReg regs rMode mdObjProp
  26 -> do -- function expression
    pushF5 regs fStack startPos level allowIn 0 kPostExpr
    startFunction cu len regs nodes children fStack scratch startPos false true 0
  13 -> do -- class expression
    pushF5 regs fStack startPos level allowIn 0 kPostExpr
    startClass cu len regs nodes fStack startPos false true
  31 -> stepExprNewImport cu len regs nodes children fStack scratch tk startPos level allowIn
  28 -> stepExprNewImport cu len regs nodes children fStack scratch tk startPos level allowIn
  _ -> setErr regs startPos eUnexpectedTok

stepExprAtom :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
stepExprAtom cu len regs nodes children fStack scratch tk startPos level allowIn = do
  nid <- tryLeafAtom cu len regs nodes tk startPos
  if nid >= 0 then
    runPostExpr cu len regs nodes children fStack scratch nid startPos (packPostCtx level allowIn 0 0)
  else
    stepExprCompound cu len regs nodes children fStack scratch tk startPos level allowIn

stepExprUnaryOrAtom :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
stepExprUnaryOrAtom cu len regs nodes children fStack scratch tk startPos level allowIn = do
  if level <= lvlUnary && (tk == tkPlus || tk == tkMinus || tk == tkBang || tk == tkTilde || tk == tkTypeof || tk == tkVoid || tk == tkDelete) then do
    nextToken cu len regs
    pushF6 regs fStack startPos tk 0 level allowIn kUnary
    goExpr regs lvlUnary allowIn
  else if level <= lvlUnary && (tk == tkPlusPlus || tk == tkMinusMinus) then do
    nextToken cu len regs
    pushF6 regs fStack startPos tk 1 level allowIn kUnary
    goExpr regs lvlUnary allowIn
  else if level <= lvlUnary && tk == tkAwait then do
    inA <- getReg regs rInAsync
    if inA > 0 then do
      nextToken cu len regs
      pushF6 regs fStack startPos tk 2 level allowIn kUnary
      goExpr regs lvlUnary allowIn
    else
      stepExprAtom cu len regs nodes children fStack scratch tk startPos level allowIn
  else
    stepExprAtom cu len regs nodes children fStack scratch tk startPos level allowIn

stepExpr :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepExpr cu len regs nodes children fStack scratch = do
  level <- getReg regs rArg0
  allowIn <- getReg regs rArg1
  tk <- getReg regs rTokKind
  startPos <- getReg regs rTokStart
  if tk == tkYield && level <= lvlAssign then do
    inGen <- getReg regs rInGen
    if inGen > 0 then do
      nextToken cu len regs
      nl <- getReg regs rHadNl
      tkY <- getReg regs rTokKind
      if nl /= 0 || tkY == tkSemi || tkY == tkRBrace || tkY == tkRParen || tkY == tkRBracket || tkY == tkComma || tkY == tkColon || tkY == tkEof then do
        end <- getReg regs rPrevEnd
        yn <- emitNode regs nodes nkYieldExpression startPos end 0 (-1) (-1) (-1) (-1)
        if level == lvlSeq then
          runPostBinary cu len regs nodes children fStack scratch yn startPos level allowIn
        else
          retVal regs yn
      else do
        del <- eat cu len regs tkStar
        pushF5 regs fStack startPos (if del then 1 else 0) level allowIn kYieldArg
        goExpr regs lvlAssign allowIn
    else
      stepExprUnaryOrAtom cu len regs nodes children fStack scratch tk startPos level allowIn
  else
    stepExprUnaryOrAtom cu len regs nodes children fStack scratch tk startPos level allowIn
