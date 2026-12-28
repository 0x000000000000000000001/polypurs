module Acorn.Parser
  ( parse
  , parseModule
  , parseScript
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Acorn.Ast
  ( AstArena
  , ParseError
  , SourceOptions
  , callFlagOptional
  , fnFlagAsync
  , fnFlagExpression
  , fnFlagGenerator
  , litBigInt
  , litNumber
  , memberFlagComputed
  , memberFlagOptional
  , methodFlagComputed
  , methodFlagStatic
  , methodKindConstructor
  , methodKindGet
  , methodKindMethod
  , methodKindSet
  , nkArrayExpression
  , nkArrayPattern
  , nkArrowFunctionExpression
  , nkAssignmentExpression
  , nkAssignmentPattern
  , nkAwaitExpression
  , nkBinaryExpression
  , nkBlockStatement
  , nkBreakStatement
  , nkCallExpression
  , nkCatchClause
  , nkClassBody
  , nkClassDeclaration
  , nkClassExpression
  , nkConditionalExpression
  , nkContinueStatement
  , nkDebuggerStatement
  , nkDoWhileStatement
  , nkEmptyStatement
  , nkExportAllDeclaration
  , nkExportDefaultDeclaration
  , nkExportNamedDeclaration
  , nkExportSpecifier
  , nkExpressionStatement
  , nkForInStatement
  , nkForOfStatement
  , nkForStatement
  , nkFunctionExpression
  , nkIdentifier
  , nkIfStatement
  , nkImportDeclaration
  , nkImportDefaultSpecifier
  , nkImportExpression
  , nkImportNamespaceSpecifier
  , nkImportSpecifier
  , nkLabeledStatement
  , nkLiteral
  , nkLogicalExpression
  , nkMemberExpression
  , nkMethodDefinition
  , nkNewExpression
  , nkObjectExpression
  , nkObjectPattern
  , nkPrivateIdentifier
  , nkProgram
  , nkProperty
  , nkPropertyDefinition
  , nkRestElement
  , nkReturnStatement
  , nkSequenceExpression
  , nkSpreadElement
  , nkStaticBlock
  , nkSwitchCase
  , nkSwitchStatement
  , nkTaggedTemplateExpression
  , nkTemplateElement
  , nkTemplateLiteral
  , nkThrowStatement
  , nkTryStatement
  , nkUnaryExpression
  , nkUpdateExpression
  , nkVariableDeclaration
  , nkVariableDeclarator
  , nkWhileStatement
  , nkWithStatement
  , nkYieldExpression
  , propDefFlagComputed
  , propDefFlagStatic
  , propFlagComputed
  , propFlagMethod
  , propFlagShorthand
  , propKindGet
  , propKindInit
  , propKindSet
  , varKindConst
  , varKindLet
  , varKindVar
  )
import Acorn.Parser.Core
  ( eat
  , expect
  , expectWord
  , goBinding
  , goBlock
  , goExpr
  , goStmt
  , isAsyncFunctionAhead
  , isLetDeclAhead
  , kBindArr
  , kBindArrDef
  , kBindObjDef
  , kBindObjKey
  , kBindObjVal
  , kBlock
  , kClassElemKey
  , kClassFieldVal
  , kClassMethodVal
  , kClassStaticBlock
  , kCondAlt
  , kDoBody
  , kDoTest
  , kExportDecl
  , kExprStmt
  , kForBody
  , kForInOfBody
  , kForInOfRight
  , kForLeft
  , kForTest
  , kForUpd
  , kFuncBody
  , kFuncParam
  , kFuncParamDef
  , kIfAlt
  , kIfCons
  , kIfTest
  , kLabeled
  , kObjPropDef
  , kObjPropKey
  , kObjPropMethod
  , kObjPropVal
  , kObjSpread
  , kParenItem
  , kPostExpr
  , kRetThrow
  , kSeqItem
  , kSwitchCaseStmt
  , kSwitchCaseTest
  , kSwitchDisc
  , kTopLevel
  , kTplExpr
  , kTryBlock
  , kTryCatchBody
  , kTryCatchParam
  , kTryFinally
  , kVarInit
  , kVarPat
  , kWhileBody
  , kWhileTest
  , kWithBody
  , kWithObj
  , lvlAssign
  , lvlSeq
  , mdBindObj
  , mdClassElem
  , mdDone
  , mdObjProp
  , mdSwitchCase
  , mdTplChunk
  , packPostCtx
  , parseIdent
  , parseStringLiteral
  , restoreLex
  , retVal
  , runPostAfterSub
  , runPostBinary
  , runPostExpr
  , saveLex
  , semicolon
  , startArrayNextElem
  , startArrowBody
  , startCallArg
  , startClass
  , startFuncParams
  , startFunction
  )
import Acorn.Parser.Expr (stepExpr)
import Acorn.Token
  ( cwAs
  , cwAsync
  , cwConstructor
  , cwFrom
  , cwGet
  , cwLet
  , cwOf
  , cwSet
  , cwStatic
  , isLogicalOp
  , tkAmpAmp
  , tkArrow
  , tkAwait
  , tkBigInt
  , tkCase
  , tkCatch
  , tkClass
  , tkColon
  , tkComma
  , tkConst
  , tkDefault
  , tkDot
  , tkEllipsis
  , tkElse
  , tkEof
  , tkEq
  , tkFinally
  , tkFunction
  , tkIdent
  , tkIn
  , tkLBrace
  , tkLBracket
  , tkLParen
  , tkNullish
  , tkNum
  , tkPipePipe
  , tkPrivateId
  , tkRBrace
  , tkRBracket
  , tkRParen
  , tkSemi
  , tkStar
  , tkStr
  , tkVar
  , tkWhile
  , tkYield
  )
import Acorn.Tokenizer
  ( abortList
  , beginList
  , commitList
  , commitTpl
  , dropF
  , eExpectedAs
  , eExpectedFrom
  , eExpectedTplRBrace
  , eExportScript
  , eForInAwait
  , eImportScript
  , eInvalidForAwait
  , eInvalidTplEsc
  , eMissingCatchFinally
  , eNullishMix
  , eReturnOutside
  , eThrowNewline
  , eUnexpectedImportTok
  , eUnexpectedParen
  , eUnexpectedSwitch
  , eUntermTpl
  , eWithStrict
  , emitNode
  , errMsgOf
  , getChild
  , getNode
  , getReg
  , getScratch
  , initRegs
  , isConstructorSlice
  , nextToken
  , peekF
  , peekFAt
  , popF
  , pushF
  , pushF2
  , pushF3
  , pushF4
  , pushF5
  , pushF6
  , pushF7
  , pushList
  , rArg0
  , rArg1
  , rAux
  , rErrCode
  , rErrPos
  , rFTop
  , rHadNl
  , rInAsync
  , rInFn
  , rInGen
  , rIsMod
  , rLoopCur
  , rLoopDone
  , rLoopFlags
  , rLoopTmp
  , rMode
  , rNodeCount
  , rPos
  , rPrevEnd
  , rScratchLen
  , rTokEnd
  , rTokExtra
  , rTokKind
  , rTokStart
  , rVal
  , readTplChunk
  , setErr
  , setReg
  , stringToCodeUnits
  , toAssignable
  )

-- ============================================================================
-- Level 1: Leaf helpers (strictly bottom-up so purust emits __st on pass 1!)
-- ============================================================================

parseNonComputedKey :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Boolean -> ST.ST r Int
parseNonComputedKey cu len regs nodes allowPrivate = do
  tk <- getReg regs rTokKind
  if tk == tkPrivateId && allowPrivate then do
    s <- getReg regs rTokStart
    e <- getReg regs rTokEnd
    ex <- getReg regs rTokExtra
    nextToken cu len regs
    emitNode regs nodes nkPrivateIdentifier s e ex (-1) (-1) (-1) (-1)
  else if tk == tkStr then
    parseStringLiteral cu len regs nodes
  else if tk == tkNum then do
    s <- getReg regs rTokStart
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral s e litNumber (-1) (-1) (-1) (-1)
  else if tk == tkBigInt then do
    s <- getReg regs rTokStart
    e <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral s e litBigInt (-1) (-1) (-1) (-1)
  else
    parseIdent cu len regs nodes true

parseBreakContinue :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Boolean -> ST.ST r Unit
parseBreakContinue cu len regs nodes start isBreak = do
  let nk = if isBreak then nkBreakStatement else nkContinueStatement
  nextToken cu len regs
  tk <- getReg regs rTokKind
  nl <- getReg regs rHadNl
  if tk == tkSemi then do
    nextToken cu len regs
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nk start end 0 (-1) (-1) (-1) (-1)
    retVal regs n
  else if nl /= 0 || tk == tkRBrace || tk == tkEof then do
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nk start end 0 (-1) (-1) (-1) (-1)
    retVal regs n
  else do
    id <- parseIdent cu len regs nodes false
    semicolon cu len regs
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nk start end 0 id (-1) (-1) (-1)
    retVal regs n

finishVarDecl :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
finishVarDecl cu len regs nodes children scratch vStart packed base = do
  let kind = packed `zshr` 2
  let noSemi = packed .&. 1
  lStart <- commitList regs children scratch base
  lLen <- getReg regs rAux
  if noSemi == 0 then semicolon cu len regs else pure unit
  end <- getReg regs rPrevEnd
  n <- emitNode regs nodes nkVariableDeclaration vStart end kind lStart lLen (-1) (-1)
  retVal regs n

finishVarDeclarator :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
finishVarDeclarator cu len regs nodes children fStack scratch packed base pat initNode = do
  vStart <- getReg regs rArg0
  dStart <- getReg regs rArg1
  dEnd <- getReg regs rPrevEnd
  decl <- emitNode regs nodes nkVariableDeclarator dStart dEnd 0 pat initNode (-1) (-1)
  pushList regs scratch decl
  more <- eat cu len regs tkComma
  if more then do
    let allowIn = (packed `zshr` 1) .&. 1
    dStart2 <- getReg regs rTokStart
    tk2 <- getReg regs rTokKind
    if tk2 == tkIdent || tk2 == tkAwait || tk2 == tkYield then do
      pat2 <- parseIdent cu len regs nodes false
      hasEq <- eat cu len regs tkEq
      if hasEq then do
        pushF7 regs fStack vStart packed base dStart2 pat2 0 kVarInit
        goExpr regs lvlAssign allowIn
      else do
        dEnd2 <- getReg regs rPrevEnd
        decl2 <- emitNode regs nodes nkVariableDeclarator dStart2 dEnd2 0 pat2 (-1) (-1) (-1)
        pushList regs scratch decl2
        more2 <- eat cu len regs tkComma
        if more2 then do
          dStart3 <- getReg regs rTokStart
          pushF5 regs fStack vStart packed base dStart3 kVarPat
          goBinding regs
        else
          finishVarDecl cu len regs nodes children scratch vStart packed base
    else do
      pushF5 regs fStack vStart packed base dStart2 kVarPat
      goBinding regs
  else
    finishVarDecl cu len regs nodes children scratch vStart packed base

startVar :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
startVar cu len regs nodes children fStack scratch kind start allowIn noSemi = do
  nextToken cu len regs
  base <- beginList regs
  let packed = (kind `shl` 2) .|. (allowIn `shl` 1) .|. noSemi
  dStart <- getReg regs rTokStart
  tk <- getReg regs rTokKind
  if tk == tkIdent || tk == tkAwait || tk == tkYield then do
    pat <- parseIdent cu len regs nodes false
    hasEq <- eat cu len regs tkEq
    if hasEq then do
      pushF7 regs fStack start packed base dStart pat 0 kVarInit
      goExpr regs lvlAssign allowIn
    else do
      setReg regs rArg0 start
      setReg regs rArg1 dStart
      finishVarDeclarator cu len regs nodes children fStack scratch packed base pat (-1)
  else do
    pushF5 regs fStack start packed base dStart kVarPat
    goBinding regs

startForUpd :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
startForUpd cu len regs fStack start initNode testNode = do
  tk2 <- getReg regs rTokKind
  if tk2 == tkRParen then do
    nextToken cu len regs
    pushF5 regs fStack start initNode testNode (-1) kForBody
    goStmt regs 0
  else do
    pushF4 regs fStack start initNode testNode kForUpd
    goExpr regs lvlSeq 1

startForTest :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
startForTest cu len regs fStack start initNode = do
  tk1 <- getReg regs rTokKind
  if tk1 == tkSemi then do
    nextToken cu len regs
    startForUpd cu len regs fStack start initNode (-1)
  else do
    pushF3 regs fStack start initNode kForTest
    goExpr regs lvlSeq 1

startFor :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
startFor cu len regs nodes children fStack scratch start = do
  nextToken cu len regs
  isAwait <- eat cu len regs tkAwait
  let awBit = if isAwait then 1 else 0
  expect cu len regs tkLParen
  tk <- getReg regs rTokKind
  if tk == tkSemi then do
    if isAwait then setErr regs start eInvalidForAwait
    else do
      nextToken cu len regs
      startForTest cu len regs fStack start (-1)
  else if tk == tkVar || tk == tkConst then do
    let vk = if tk == tkVar then varKindVar else varKindConst
    vStart <- getReg regs rTokStart
    pushF4 regs fStack start awBit 1 kForLeft
    startVar cu len regs nodes children fStack scratch vk vStart 0 1
  else if tk == tkIdent then do
    isLet <- isLetDeclAhead cu len regs
    if isLet then do
      vStart <- getReg regs rTokStart
      pushF4 regs fStack start awBit 1 kForLeft
      startVar cu len regs nodes children fStack scratch varKindLet vStart 0 1
    else do
      pushF4 regs fStack start awBit 0 kForLeft
      goExpr regs lvlSeq 0
  else do
    pushF4 regs fStack start awBit 0 kForLeft
    goExpr regs lvlSeq 0

parseImportAfterDefault :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
parseImportAfterDefault cu len regs nodes scratch = do
  tk <- getReg regs rTokKind
  if tk == tkStar then do
    nsStart <- getReg regs rTokStart
    nextToken cu len regs
    expectWord cu len regs cwAs eExpectedAs
    localId <- parseIdent cu len regs nodes false
    nsEnd <- getReg regs rPrevEnd
    nsSpec <- emitNode regs nodes nkImportNamespaceSpecifier nsStart nsEnd 0 localId (-1) (-1) (-1)
    pushList regs scratch nsSpec
  else if tk == tkLBrace then do
    nextToken cu len regs
    setReg regs rLoopDone 0
    ST.while
      ( do
          d <- getReg regs rLoopDone
          ep <- getReg regs rErrPos
          tk2 <- getReg regs rTokKind
          pure (d == 0 && ep < 0 && tk2 /= tkRBrace && tk2 /= tkEof)
      )
      ( do
          tk2 <- getReg regs rTokKind
          sStart <- getReg regs rTokStart
          if tk2 == tkStr then do
            s <- parseStringLiteral cu len regs nodes
            setReg regs rLoopCur s
          else do
            id <- parseIdent cu len regs nodes true
            setReg regs rLoopCur id
          imported <- getReg regs rLoopCur
          tkAs <- getReg regs rTokKind
          exAs <- getReg regs rTokExtra
          setReg regs rLoopTmp imported
          if tkAs == tkIdent && exAs == cwAs then do
            nextToken cu len regs
            loc <- parseIdent cu len regs nodes false
            setReg regs rLoopTmp loc
          else pure unit
          localId <- getReg regs rLoopTmp
          sEnd <- getReg regs rPrevEnd
          spec <- emitNode regs nodes nkImportSpecifier sStart sEnd 0 imported localId (-1) (-1)
          pushList regs scratch spec
          more <- eat cu len regs tkComma
          if not more then setReg regs rLoopDone 1 else pure unit
      )
    expect cu len regs tkRBrace
  else do
    p <- getReg regs rTokStart
    setErr regs p eUnexpectedImportTok

parseImportDecl :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
parseImportDecl cu len regs nodes children scratch start = do
  nextToken cu len regs
  base <- beginList regs
  tk <- getReg regs rTokKind
  if tk == tkStr then do
    srcLit <- parseStringLiteral cu len regs nodes
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    semicolon cu len regs
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nkImportDeclaration start end 0 lStart lLen srcLit (-1)
    retVal regs n
  else do
    if tk == tkIdent || tk == tkAwait || tk == tkYield then do
      dStart <- getReg regs rTokStart
      localId <- parseIdent cu len regs nodes false
      dEnd <- getReg regs rPrevEnd
      defSpec <- emitNode regs nodes nkImportDefaultSpecifier dStart dEnd 0 localId (-1) (-1) (-1)
      pushList regs scratch defSpec
      more <- eat cu len regs tkComma
      if more then parseImportAfterDefault cu len regs nodes scratch else pure unit
    else
      parseImportAfterDefault cu len regs nodes scratch
    expectWord cu len regs cwFrom eExpectedFrom
    srcLit <- parseStringLiteral cu len regs nodes
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    semicolon cu len regs
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nkImportDeclaration start end 0 lStart lLen srcLit (-1)
    retVal regs n

startExportDecl :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
startExportDecl cu len regs nodes children fStack scratch start = do
  nextToken cu len regs
  tk <- getReg regs rTokKind
  if tk == tkStar then do
    nextToken cu len regs
    tkAs <- getReg regs rTokKind
    exAs <- getReg regs rTokExtra
    setReg regs rLoopTmp (-1)
    if tkAs == tkIdent && exAs == cwAs then do
      nextToken cu len regs
      tkN <- getReg regs rTokKind
      if tkN == tkStr then do
        s <- parseStringLiteral cu len regs nodes
        setReg regs rLoopTmp s
      else do
        id <- parseIdent cu len regs nodes true
        setReg regs rLoopTmp id
    else pure unit
    exported <- getReg regs rLoopTmp
    expectWord cu len regs cwFrom eExpectedFrom
    srcLit <- parseStringLiteral cu len regs nodes
    semicolon cu len regs
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nkExportAllDeclaration start end 0 exported srcLit (-1) (-1)
    retVal regs n
  else if tk == tkDefault then do
    nextToken cu len regs
    tk2 <- getReg regs rTokKind
    declStart <- getReg regs rTokStart
    if tk2 == tkFunction then do
      pushF4 regs fStack start 1 0 kExportDecl
      startFunction cu len regs nodes children fStack scratch declStart true true 0
    else if tk2 == tkClass then do
      pushF4 regs fStack start 1 0 kExportDecl
      startClass cu len regs nodes fStack declStart true true
    else do
      isAsyncFn <- isAsyncFunctionAhead cu len regs
      if isAsyncFn then do
        nextToken cu len regs
        pushF4 regs fStack start 1 0 kExportDecl
        startFunction cu len regs nodes children fStack scratch declStart true true 1
      else do
        pushF4 regs fStack start 1 1 kExportDecl
        goExpr regs lvlAssign 1
  else if tk == tkLBrace then do
    nextToken cu len regs
    base <- beginList regs
    setReg regs rLoopDone 0
    ST.while
      ( do
          d <- getReg regs rLoopDone
          ep <- getReg regs rErrPos
          tk2 <- getReg regs rTokKind
          pure (d == 0 && ep < 0 && tk2 /= tkRBrace && tk2 /= tkEof)
      )
      ( do
          tk2 <- getReg regs rTokKind
          sStart <- getReg regs rTokStart
          if tk2 == tkStr then do
            s <- parseStringLiteral cu len regs nodes
            setReg regs rLoopCur s
          else do
            id <- parseIdent cu len regs nodes true
            setReg regs rLoopCur id
          localNode <- getReg regs rLoopCur
          tkAs <- getReg regs rTokKind
          exAs <- getReg regs rTokExtra
          setReg regs rLoopTmp localNode
          if tkAs == tkIdent && exAs == cwAs then do
            nextToken cu len regs
            tk3 <- getReg regs rTokKind
            if tk3 == tkStr then do
              s <- parseStringLiteral cu len regs nodes
              setReg regs rLoopTmp s
            else do
              id <- parseIdent cu len regs nodes true
              setReg regs rLoopTmp id
          else pure unit
          exportedNode <- getReg regs rLoopTmp
          sEnd <- getReg regs rPrevEnd
          spec <- emitNode regs nodes nkExportSpecifier sStart sEnd 0 localNode exportedNode (-1) (-1)
          pushList regs scratch spec
          more <- eat cu len regs tkComma
          if not more then setReg regs rLoopDone 1 else pure unit
      )
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    expect cu len regs tkRBrace
    tkF <- getReg regs rTokKind
    exF <- getReg regs rTokExtra
    setReg regs rLoopTmp (-1)
    if tkF == tkIdent && exF == cwFrom then do
      nextToken cu len regs
      s <- parseStringLiteral cu len regs nodes
      setReg regs rLoopTmp s
    else pure unit
    srcLit <- getReg regs rLoopTmp
    semicolon cu len regs
    end <- getReg regs rPrevEnd
    n <- emitNode regs nodes nkExportNamedDeclaration start end 0 (-1) lStart lLen srcLit
    retVal regs n
  else do
    pushF4 regs fStack start 0 0 kExportDecl
    goStmt regs 0

advanceBindArr :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
advanceBindArr cu len regs nodes children fStack scratch start base = do
  ST.while
    ( do
        tk <- getReg regs rTokKind
        pure (tk == tkComma)
    )
    ( do
        pushList regs scratch (-1)
        nextToken cu len regs
    )
  tk <- getReg regs rTokKind
  if tk == tkRBracket || tk == tkEof then do
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBracket
    n <- emitNode regs nodes nkArrayPattern start end 0 lStart lLen (-1) (-1)
    retVal regs n
  else if tk == tkEllipsis then do
    rStart <- getReg regs rTokStart
    nextToken cu len regs
    pushF5 regs fStack start base rStart 1 kBindArr
    goBinding regs
  else do
    eStart <- getReg regs rTokStart
    pushF5 regs fStack start base eStart 0 kBindArr
    goBinding regs

finishBindObjKey :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
finishBindObjKey cu len regs nodes children fStack scratch oStart base pStart keyNode isComp = do
  hasColon <- eat cu len regs tkColon
  if hasColon then do
    vStart <- getReg regs rTokStart
    pushF7 regs fStack oStart base pStart keyNode isComp vStart kBindObjVal
    goBinding regs
  else do
    hasDef <- eat cu len regs tkEq
    if hasDef then do
      pushF7 regs fStack oStart base pStart keyNode isComp 1 kBindObjDef
      goExpr regs lvlAssign 1
    else do
      pEnd <- getReg regs rPrevEnd
      prop <- emitNode regs nodes nkProperty pStart pEnd (propKindInit .|. propFlagShorthand) keyNode keyNode (-1) (-1)
      pushList regs scratch prop
      more <- eat cu len regs tkComma
      if more then do
        pushF2 regs fStack oStart base
        setReg regs rMode mdBindObj
      else do
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        end <- getReg regs rTokEnd
        expect cu len regs tkRBrace
        n <- emitNode regs nodes nkObjectPattern oStart end 0 lStart lLen (-1) (-1)
        retVal regs n

finishClassElemKey :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
finishClassElemKey cu len regs nodes children fStack scratch eStart mMeta keyNode = do
  let isStatic = (mMeta .&. 16) /= 0
  let isAsyncBit = (mMeta `zshr` 3) .&. 1
  let isGenBit = (mMeta `zshr` 2) .&. 1
  let mKind = mMeta .&. 3
  let isComp = (mMeta .&. 32) /= 0
  tkAfter <- getReg regs rTokKind
  if tkAfter == tkLParen || isAsyncBit /= 0 || isGenBit /= 0 || mKind /= methodKindMethod then do
    fnStart <- getReg regs rTokStart
    pushF4 regs fStack eStart mMeta keyNode kClassMethodVal
    startFuncParams cu len regs children fStack scratch fnStart nkFunctionExpression (-1) isAsyncBit isGenBit
  else do
    hasEq <- eat cu len regs tkEq
    if hasEq then do
      pushF4 regs fStack eStart mMeta keyNode kClassFieldVal
      goExpr regs lvlAssign 1
    else do
      semicolon cu len regs
      pEnd <- getReg regs rPrevEnd
      let pFlags = (if isStatic then propDefFlagStatic else 0) .|. (if isComp then propDefFlagComputed else 0)
      pd <- emitNode regs nodes nkPropertyDefinition eStart pEnd pFlags keyNode (-1) (-1) (-1)
      pushList regs scratch pd
      setReg regs rMode mdClassElem

finishObjPropEmit :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Unit
finishObjPropEmit cu len regs nodes children fStack scratch prop = do
  pushList regs scratch prop
  more <- eat cu len regs tkComma
  if more then setReg regs rMode mdObjProp
  else do
    base <- popF regs fStack
    oStart <- popF regs fStack
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    n <- emitNode regs nodes nkObjectExpression oStart end 0 lStart lLen (-1) (-1)
    retVal regs n

finishObjPropKey :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
finishObjPropKey cu len regs nodes children fStack scratch pStart pMeta keyNode = do
  let isAsyncBit = (pMeta `zshr` 3) .&. 1
  let isGenBit = (pMeta `zshr` 2) .&. 1
  let pKind = pMeta .&. 3
  let isComp = (pMeta .&. 16) /= 0
  tkAfter <- getReg regs rTokKind
  if tkAfter == tkLParen || isAsyncBit /= 0 || isGenBit /= 0 || pKind /= propKindInit then do
    fnStart <- getReg regs rTokStart
    pushF4 regs fStack pStart pMeta keyNode kObjPropMethod
    startFuncParams cu len regs children fStack scratch fnStart nkFunctionExpression (-1) isAsyncBit isGenBit
  else if tkAfter == tkColon then do
    nextToken cu len regs
    pushF4 regs fStack pStart (if isComp then propFlagComputed else 0) keyNode kObjPropVal
    goExpr regs lvlAssign 1
  else if tkAfter == tkEq then do
    nextToken cu len regs
    pushF3 regs fStack pStart keyNode kObjPropDef
    goExpr regs lvlAssign 1
  else do
    pEnd <- getReg regs rPrevEnd
    prop <- emitNode regs nodes nkProperty pStart pEnd (propKindInit .|. propFlagShorthand) keyNode keyNode (-1) (-1)
    finishObjPropEmit cu len regs nodes children fStack scratch prop

advanceSwitchConsequent :: forall r. STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
advanceSwitchConsequent regs nodes children fStack scratch swStart disc swBase cStart testNode cBase = do
  tk <- getReg regs rTokKind
  if tk == tkCase || tk == tkDefault || tk == tkRBrace || tk == tkEof then do
    cStartL <- commitList regs children scratch cBase
    cLenL <- getReg regs rAux
    cEnd <- getReg regs rPrevEnd
    cn <- emitNode regs nodes nkSwitchCase cStart cEnd 0 testNode cStartL cLenL (-1)
    pushList regs scratch cn
    pushF3 regs fStack swStart disc swBase
    setReg regs rMode mdSwitchCase
  else do
    pushF7 regs fStack swStart disc swBase cStart testNode cBase kSwitchCaseStmt
    goStmt regs 0

finishFuncParams :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
finishFuncParams cu len regs children fStack scratch fStart idNode packedMeta base = do
  pStart <- commitList regs children scratch base
  pLen <- getReg regs rAux
  expect cu len regs tkRParen
  pushF6 regs fStack fStart idNode packedMeta pStart pLen kFuncBody
  goBlock regs

nextFuncParam :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
nextFuncParam cu len regs children fStack scratch fStart idNode packedMeta base = do
  more <- eat cu len regs tkComma
  if not more then
    finishFuncParams cu len regs children fStack scratch fStart idNode packedMeta base
  else do
    tk <- getReg regs rTokKind
    if tk == tkRParen || tk == tkEof then
      finishFuncParams cu len regs children fStack scratch fStart idNode packedMeta base
    else if tk == tkEllipsis then do
      rStart <- getReg regs rTokStart
      nextToken cu len regs
      pushF7 regs fStack fStart idNode packedMeta base rStart 1 kFuncParam
      goBinding regs
    else do
      pStart <- getReg regs rTokStart
      pushF7 regs fStack fStart idNode packedMeta base pStart 0 kFuncParam
      goBinding regs

finishParen :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
finishParen cu len regs nodes children fStack scratch lparenStart base pFlags = do
  expect cu len regs tkRParen
  tkAfter <- getReg regs rTokKind
  nl <- getReg regs rHadNl
  if tkAfter == tkArrow && nl == 0 then do
    pStart <- commitList regs children scratch base
    pLen <- getReg regs rAux
    setReg regs rLoopDone 0
    ST.while
      ( do
          i <- getReg regs rLoopDone
          pure (i < pLen)
      )
      ( do
          i <- getReg regs rLoopDone
          setReg regs rLoopDone (i + 1)
          pid <- getChild children (pStart + i)
          toAssignable regs nodes children scratch pid
      )
    outerAllowIn <- peekF regs fStack 2
    startArrowBody cu len regs fStack lparenStart pStart pLen 0 outerAllowIn
  else if pFlags /= 0 then do
    abortList regs base
    setErr regs lparenStart eUnexpectedParen
  else do
    top <- getReg regs rScratchLen
    let cnt = top - base
    if cnt == 1 then do
      single <- getScratch scratch base
      abortList regs base
      retVal regs single
    else do
      lStart <- commitList regs children scratch base
      lLen <- getReg regs rAux
      first <- getChild children lStart
      lastN <- getChild children (lStart + lLen - 1)
      fStart <- getNode nodes ((first `shl` 3) + 1)
      lEnd <- getNode nodes ((lastN `shl` 3) + 2)
      n <- emitNode regs nodes nkSequenceExpression fStart lEnd 0 lStart lLen (-1) (-1)
      retVal regs n

-- ============================================================================
-- Level 2: Non-recursive mode steppers (bottom-up!)
-- ============================================================================

stepBlock :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepBlock cu len regs nodes fStack = do
  start <- getReg regs rTokStart
  expect cu len regs tkLBrace
  tk <- getReg regs rTokKind
  if tk == tkRBrace || tk == tkEof then do
    end <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    n <- emitNode regs nodes nkBlockStatement start end 0 0 0 (-1) (-1)
    retVal regs n
  else do
    base <- beginList regs
    pushF4 regs fStack start base 0 kBlock
    goStmt regs 0

stepStmt :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepStmt cu len regs nodes children fStack scratch = do
  topLevel <- getReg regs rArg0
  tk <- getReg regs rTokKind
  start <- getReg regs rTokStart
  case tk of
    50 -> goBlock regs -- {
    56 -> do -- ;
      e <- getReg regs rTokEnd
      nextToken cu len regs
      n <- emitNode regs nodes nkEmptyStatement start e 0 (-1) (-1) (-1) (-1)
      retVal regs n
    41 -> startVar cu len regs nodes children fStack scratch varKindVar start 1 0 -- var
    14 -> startVar cu len regs nodes children fStack scratch varKindConst start 1 0 -- const
    26 -> startFunction cu len regs nodes children fStack scratch start true false 0 -- function
    13 -> startClass cu len regs nodes fStack start true false -- class
    27 -> do -- if
      nextToken cu len regs
      expect cu len regs tkLParen
      pushF2 regs fStack start kIfTest
      goExpr regs lvlSeq 1
    25 -> startFor cu len regs nodes children fStack scratch start -- for
    43 -> do -- while
      nextToken cu len regs
      expect cu len regs tkLParen
      pushF2 regs fStack start kWhileTest
      goExpr regs lvlSeq 1
    19 -> do -- do
      nextToken cu len regs
      pushF2 regs fStack start kDoBody
      goStmt regs 0
    35 -> do -- switch
      nextToken cu len regs
      expect cu len regs tkLParen
      pushF2 regs fStack start kSwitchDisc
      goExpr regs lvlSeq 1
    39 -> do -- try
      nextToken cu len regs
      pushF2 regs fStack start kTryBlock
      goBlock regs
    33 -> do -- return
      inFn <- getReg regs rInFn
      if inFn <= 0 then setErr regs start eReturnOutside
      else do
        nextToken cu len regs
        tkR <- getReg regs rTokKind
        nlR <- getReg regs rHadNl
        if tkR == tkSemi then do
          nextToken cu len regs
          end <- getReg regs rPrevEnd
          n <- emitNode regs nodes nkReturnStatement start end 0 (-1) (-1) (-1) (-1)
          retVal regs n
        else if nlR /= 0 || tkR == tkRBrace || tkR == tkEof then do
          end <- getReg regs rPrevEnd
          n <- emitNode regs nodes nkReturnStatement start end 0 (-1) (-1) (-1) (-1)
          retVal regs n
        else do
          pushF3 regs fStack start 0 kRetThrow
          goExpr regs lvlSeq 1
    37 -> do -- throw
      nextToken cu len regs
      nlT <- getReg regs rHadNl
      if nlT /= 0 then setErr regs start eThrowNewline
      else do
        pushF3 regs fStack start 1 kRetThrow
        goExpr regs lvlSeq 1
    10 -> parseBreakContinue cu len regs nodes start true
    15 -> parseBreakContinue cu len regs nodes start false
    44 -> do -- with
      isMod <- getReg regs rIsMod
      if isMod /= 0 then setErr regs start eWithStrict
      else do
        nextToken cu len regs
        expect cu len regs tkLParen
        pushF2 regs fStack start kWithObj
        goExpr regs lvlSeq 1
    16 -> do -- debugger
      nextToken cu len regs
      semicolon cu len regs
      e <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkDebuggerStatement start e 0 (-1) (-1) (-1) (-1)
      retVal regs n
    28 -> do -- import
      snap <- saveLex regs
      nextToken cu len regs
      tkN <- getReg regs rTokKind
      restoreLex regs snap
      if tkN == tkLParen || tkN == tkDot then do
        pushF3 regs fStack start 0 kExprStmt
        goExpr regs lvlSeq 1
      else do
        isMod <- getReg regs rIsMod
        if topLevel /= 0 && isMod /= 0 then
          parseImportDecl cu len regs nodes children scratch start
        else
          setErr regs start eImportScript
    21 -> do -- export
      isMod <- getReg regs rIsMod
      if topLevel /= 0 && isMod /= 0 then
        startExportDecl cu len regs nodes children fStack scratch start
      else
        setErr regs start eExportScript
    1 -> do -- identifier: check let, async function, or expr/label
      ex <- getReg regs rTokExtra
      if ex == cwLet then do
        isLet <- isLetDeclAhead cu len regs
        if isLet then startVar cu len regs nodes children fStack scratch varKindLet start 1 0
        else do
          pushF3 regs fStack start 1 kExprStmt
          goExpr regs lvlSeq 1
      else if ex == cwAsync then do
        isAsyncFn <- isAsyncFunctionAhead cu len regs
        if isAsyncFn then do
          nextToken cu len regs
          startFunction cu len regs nodes children fStack scratch start true false 1
        else do
          pushF3 regs fStack start 1 kExprStmt
          goExpr regs lvlSeq 1
      else do
        pushF3 regs fStack start 1 kExprStmt
        goExpr regs lvlSeq 1
    _ -> do
      pushF3 regs fStack start 0 kExprStmt
      goExpr regs lvlSeq 1

stepBinding :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepBinding cu len regs nodes children fStack scratch = do
  tk <- getReg regs rTokKind
  if tk == tkLBracket then do
    start <- getReg regs rTokStart
    nextToken cu len regs
    base <- beginList regs
    advanceBindArr cu len regs nodes children fStack scratch start base
  else if tk == tkLBrace then do
    start <- getReg regs rTokStart
    nextToken cu len regs
    base <- beginList regs
    pushF2 regs fStack start base
    setReg regs rMode mdBindObj
  else do
    id <- parseIdent cu len regs nodes false
    retVal regs id

stepBindObj :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepBindObj cu len regs nodes children fStack scratch = do
  tk <- getReg regs rTokKind
  if tk == tkRBrace || tk == tkEof then do
    base <- popF regs fStack
    oStart <- popF regs fStack
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    n <- emitNode regs nodes nkObjectPattern oStart end 0 lStart lLen (-1) (-1)
    retVal regs n
  else if tk == tkEllipsis then do
    base <- popF regs fStack
    oStart <- popF regs fStack
    rStart <- getReg regs rTokStart
    nextToken cu len regs
    pushF5 regs fStack oStart base rStart 1 kBindObjKey
    goBinding regs
  else do
    base <- popF regs fStack
    oStart <- popF regs fStack
    pStart <- getReg regs rTokStart
    if tk == tkLBracket then do
      nextToken cu len regs
      pushF5 regs fStack oStart base pStart 2 kBindObjKey
      goExpr regs lvlAssign 1
    else do
      keyNode <- parseNonComputedKey cu len regs nodes false
      finishBindObjKey cu len regs nodes children fStack scratch oStart base pStart keyNode 0

stepClassElem :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepClassElem cu len regs nodes children fStack scratch = do
  ST.while
    ( do
        tk <- getReg regs rTokKind
        pure (tk == tkSemi)
    )
    ( do
        _ <- getReg regs rTokKind
        nextToken cu len regs
    )
  tk <- getReg regs rTokKind
  if tk == tkRBrace || tk == tkEof then do
    dropF regs 1 -- kClassStaticBlock
    base <- popF regs fStack
    bodyStart <- popF regs fStack
    superNode <- popF regs fStack
    idNode <- popF regs fStack
    isDecl <- popF regs fStack
    cStart <- popF regs fStack
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    bodyEnd <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    bodyNode <- emitNode regs nodes nkClassBody bodyStart bodyEnd 0 lStart lLen (-1) (-1)
    cls <- emitNode regs nodes (if isDecl /= 0 then nkClassDeclaration else nkClassExpression) cStart bodyEnd 0 idNode superNode bodyNode (-1)
    retVal regs cls
  else do
    eStart <- getReg regs rTokStart
    ex0 <- getReg regs rTokExtra
    setReg regs rLoopFlags 0 -- staticMode
    if tk == tkIdent && ex0 == cwStatic then do
      snap <- saveLex regs
      nextToken cu len regs
      tkN <- getReg regs rTokKind
      if tkN == tkLBrace then setReg regs rLoopFlags 2
      else if tkN == tkLParen || tkN == tkEq || tkN == tkSemi || tkN == tkRBrace then
        restoreLex regs snap
      else setReg regs rLoopFlags 1
    else pure unit
    staticMode <- getReg regs rLoopFlags
    if staticMode == 2 then do
      nextToken cu len regs
      tkS <- getReg regs rTokKind
      if tkS == tkRBrace || tkS == tkEof then do
        sbEnd <- getReg regs rTokEnd
        expect cu len regs tkRBrace
        sb <- emitNode regs nodes nkStaticBlock eStart sbEnd 0 0 0 (-1) (-1)
        pushList regs scratch sb
        setReg regs rMode mdClassElem
      else do
        sbBase <- beginList regs
        pushF4 regs fStack eStart sbBase 1 kBlock
        goStmt regs 0
    else do
      let isStaticBit = if staticMode == 1 then 1 else 0
      tk1 <- getReg regs rTokKind
      ex1 <- getReg regs rTokExtra
      setReg regs rLoopTmp 0 -- isAsyncBit
      if tk1 == tkIdent && ex1 == cwAsync then do
        snap <- saveLex regs
        nextToken cu len regs
        tkN <- getReg regs rTokKind
        nlN <- getReg regs rHadNl
        if nlN == 0 && tkN /= tkLParen && tkN /= tkEq && tkN /= tkSemi && tkN /= tkRBrace then
          setReg regs rLoopTmp 1
        else
          restoreLex regs snap
      else pure unit
      isAsyncBit <- getReg regs rLoopTmp
      isGen <- eat cu len regs tkStar
      let isGenBit = if isGen then 1 else 0
      setReg regs rLoopTmp methodKindMethod
      if isAsyncBit == 0 && isGenBit == 0 then do
        tkG <- getReg regs rTokKind
        exG <- getReg regs rTokExtra
        if tkG == tkIdent && (exG == cwGet || exG == cwSet) then do
          snap <- saveLex regs
          nextToken cu len regs
          tkN <- getReg regs rTokKind
          if tkN /= tkLParen && tkN /= tkEq && tkN /= tkSemi && tkN /= tkRBrace then
            setReg regs rLoopTmp (if exG == cwGet then methodKindGet else methodKindSet)
          else
            restoreLex regs snap
        else pure unit
      else pure unit
      mKind <- getReg regs rLoopTmp
      let mMeta = (isStaticBit `shl` 4) .|. (isAsyncBit `shl` 3) .|. (isGenBit `shl` 2) .|. mKind
      tkK <- getReg regs rTokKind
      if tkK == tkLBracket then do
        nextToken cu len regs
        pushF4 regs fStack eStart (mMeta .|. 32) 0 kClassElemKey
        goExpr regs lvlAssign 1
      else do
        keyNode <- parseNonComputedKey cu len regs nodes true
        finishClassElemKey cu len regs nodes children fStack scratch eStart mMeta keyNode

stepObjProp :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepObjProp cu len regs nodes children fStack scratch = do
  tk <- getReg regs rTokKind
  if tk == tkRBrace || tk == tkEof then do
    base <- popF regs fStack
    oStart <- popF regs fStack
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    n <- emitNode regs nodes nkObjectExpression oStart end 0 lStart lLen (-1) (-1)
    retVal regs n
  else if tk == tkEllipsis then do
    sStart <- getReg regs rTokStart
    nextToken cu len regs
    pushF2 regs fStack sStart kObjSpread
    goExpr regs lvlAssign 1
  else do
    pStart <- getReg regs rTokStart
    ex0 <- getReg regs rTokExtra
    setReg regs rLoopTmp 0 -- isAsyncBit
    if tk == tkIdent && ex0 == cwAsync then do
      snap <- saveLex regs
      nextToken cu len regs
      tkN <- getReg regs rTokKind
      nlN <- getReg regs rHadNl
      if nlN == 0 && tkN /= tkColon && tkN /= tkComma && tkN /= tkRBrace && tkN /= tkLParen && tkN /= tkEq then
        setReg regs rLoopTmp 1
      else
        restoreLex regs snap
    else pure unit
    isAsyncBit <- getReg regs rLoopTmp
    isGen <- eat cu len regs tkStar
    let isGenBit = if isGen then 1 else 0
    setReg regs rLoopTmp propKindInit
    if isAsyncBit == 0 && isGenBit == 0 then do
      tkG <- getReg regs rTokKind
      exG <- getReg regs rTokExtra
      if tkG == tkIdent && (exG == cwGet || exG == cwSet) then do
        snap <- saveLex regs
        nextToken cu len regs
        tkN <- getReg regs rTokKind
        if tkN /= tkColon && tkN /= tkComma && tkN /= tkRBrace && tkN /= tkLParen && tkN /= tkEq then
          setReg regs rLoopTmp (if exG == cwGet then propKindGet else propKindSet)
        else
          restoreLex regs snap
      else pure unit
    else pure unit
    pKind <- getReg regs rLoopTmp
    let pMeta = (isAsyncBit `shl` 3) .|. (isGenBit `shl` 2) .|. pKind
    tkK <- getReg regs rTokKind
    if tkK == tkLBracket then do
      nextToken cu len regs
      pushF3 regs fStack pStart (pMeta .|. 16) kObjPropKey
      goExpr regs lvlAssign 1
    else do
      keyNode <- parseNonComputedKey cu len regs nodes false
      finishObjPropKey cu len regs nodes children fStack scratch pStart pMeta keyNode

stepTplChunk :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepTplChunk cu len regs nodes children fStack scratch = do
  cStart <- getReg regs rArg0
  tagNode <- peekF regs fStack 3
  let isTagged = tagNode >= 0
  let res = readTplChunk cu len cStart isTagged
  if res == (-1) then
    setErr regs cStart eUntermTpl
  else if res == (-2) then
    setErr regs cStart eInvalidTplEsc
  else do
    let cEnd = res `zshr` 1
    let isTail = (res .&. 1) /= 0
    qNode <- emitNode regs nodes nkTemplateElement cStart cEnd (if isTail then 1 else 0) (-1) (-1) (-1) (-1)
    pushList regs scratch qNode
    if isTail then do
      dropF regs 2 -- kTplExpr, 0
      qBase <- popF regs fStack
      tNode <- popF regs fStack
      tagStart <- popF regs fStack
      tStart <- popF regs fStack
      setReg regs rTokEnd (cEnd + 1)
      setReg regs rPos (cEnd + 1)
      nextToken cu len regs
      end <- getReg regs rPrevEnd
      qStart <- commitTpl regs children scratch qBase
      qLen <- getReg regs rAux
      let eStart = qStart + qLen
      let eLen = qLen - 1
      tpl <- emitNode regs nodes nkTemplateLiteral tStart end 0 qStart qLen eStart eLen
      if tNode >= 0 then do
        tagged <- emitNode regs nodes nkTaggedTemplateExpression tagStart end 0 tNode tpl (-1) (-1)
        retVal regs tagged
      else
        retVal regs tpl
    else do
      setReg regs rTokEnd (cEnd + 2)
      setReg regs rPos (cEnd + 2)
      nextToken cu len regs
      goExpr regs lvlSeq 1

stepSwitchCase :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
stepSwitchCase cu len regs nodes children fStack scratch = do
  swBase <- popF regs fStack
  disc <- popF regs fStack
  swStart <- popF regs fStack
  tk <- getReg regs rTokKind
  if tk == tkRBrace || tk == tkEof then do
    lStart <- commitList regs children scratch swBase
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    n <- emitNode regs nodes nkSwitchStatement swStart end 0 disc lStart lLen (-1)
    retVal regs n
  else do
    cStart <- getReg regs rTokStart
    if tk == tkCase then do
      nextToken cu len regs
      pushF5 regs fStack swStart disc swBase cStart kSwitchCaseTest
      goExpr regs lvlSeq 1
    else if tk == tkDefault then do
      nextToken cu len regs
      expect cu len regs tkColon
      cBase <- beginList regs
      advanceSwitchConsequent regs nodes children fStack scratch swStart disc swBase cStart (-1) cBase
    else
      setErr regs cStart eUnexpectedSwitch

-- ============================================================================
-- Level 3: Compact Continuation Return Dispatchers (bottom-up!)
-- ============================================================================

stepRetStmt1 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetStmt1 cu len regs nodes children fStack scratch tag v = do
  case tag of
    1 -> do -- kTopLevel
      t <- getReg regs rFTop
      base <- peekFAt fStack (t - 1)
      pushList regs scratch v
      tk <- getReg regs rTokKind
      if tk == tkEof then do
        setReg regs rFTop (t - 1)
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        isMod <- getReg regs rIsMod
        root <- emitNode regs nodes nkProgram 0 len isMod lStart lLen (-1) (-1)
        setReg regs rVal root
        setReg regs rMode mdDone
      else do
        setReg regs rFTop (t + 1)
        goStmt regs 1
    2 -> do -- kBlock
      t <- getReg regs rFTop
      kind <- peekFAt fStack (t - 1)
      base <- peekFAt fStack (t - 2)
      start <- peekFAt fStack (t - 3)
      pushList regs scratch v
      tk <- getReg regs rTokKind
      if tk == tkRBrace || tk == tkEof then do
        setReg regs rFTop (t - 3)
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        end <- getReg regs rTokEnd
        expect cu len regs tkRBrace
        if kind == 0 then do
          n <- emitNode regs nodes nkBlockStatement start end 0 lStart lLen (-1) (-1)
          retVal regs n
        else do
          sb <- emitNode regs nodes nkStaticBlock start end 0 lStart lLen (-1) (-1)
          pushList regs scratch sb
          setReg regs rMode mdClassElem
      else do
        setReg regs rFTop (t + 1)
        goStmt regs 0
    3 -> do -- kExprStmt
      t <- getReg regs rFTop
      isIdentStart <- peekFAt fStack (t - 1)
      start <- peekFAt fStack (t - 2)
      setReg regs rFTop (t - 2)
      tk <- getReg regs rTokKind
      setReg regs rLoopTmp 0
      if isIdentStart /= 0 && tk == tkColon && v >= 0 then do
        let voff = v `shl` 3
        ek <- getNode nodes voff
        es <- getNode nodes (voff + 1)
        if ek == nkIdentifier && es == start then do
          setReg regs rLoopTmp 1
          nextToken cu len regs
          pushF3 regs fStack start v kLabeled
          goStmt regs 0
        else pure unit
      else pure unit
      wasLbl <- getReg regs rLoopTmp
      if wasLbl == 0 then do
        semicolon cu len regs
        end <- getReg regs rPrevEnd
        n <- emitNode regs nodes nkExpressionStatement start end 0 v (-1) (-1) (-1)
        retVal regs n
      else pure unit
    4 -> do -- kLabeled
      lbl <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkLabeledStatement start end 0 lbl v (-1) (-1)
      retVal regs n
    5 -> do -- kVarPat
      t <- getReg regs rFTop
      dStart <- peekFAt fStack (t - 1)
      base <- peekFAt fStack (t - 2)
      packed <- peekFAt fStack (t - 3)
      vStart <- peekFAt fStack (t - 4)
      setReg regs rFTop (t - 4)
      let allowIn = (packed `zshr` 1) .&. 1
      hasInit <- eat cu len regs tkEq
      if hasInit then do
        pushF7 regs fStack vStart packed base dStart v 0 kVarInit
        goExpr regs lvlAssign allowIn
      else do
        setReg regs rArg0 vStart
        setReg regs rArg1 dStart
        finishVarDeclarator cu len regs nodes children fStack scratch packed base v (-1)
    6 -> do -- kVarInit
      t <- getReg regs rFTop
      pat <- peekFAt fStack (t - 2)
      dStart <- peekFAt fStack (t - 3)
      base <- peekFAt fStack (t - 4)
      packed <- peekFAt fStack (t - 5)
      vStart <- peekFAt fStack (t - 6)
      setReg regs rFTop (t - 6)
      setReg regs rArg0 vStart
      setReg regs rArg1 dStart
      finishVarDeclarator cu len regs nodes children fStack scratch packed base pat v
    7 -> do -- kIfTest
      start <- popF regs fStack
      expect cu len regs tkRParen
      pushF3 regs fStack start v kIfCons
      goStmt regs 0
    8 -> do -- kIfCons
      t <- getReg regs rFTop
      test <- peekFAt fStack (t - 1)
      start <- peekFAt fStack (t - 2)
      setReg regs rFTop (t - 2)
      hasElse <- eat cu len regs tkElse
      if hasElse then do
        pushF4 regs fStack start test v kIfAlt
        goStmt regs 0
      else do
        end <- getReg regs rPrevEnd
        n <- emitNode regs nodes nkIfStatement start end 0 test v (-1) (-1)
        retVal regs n
    9 -> do -- kIfAlt
      t <- getReg regs rFTop
      cons <- peekFAt fStack (t - 1)
      test <- peekFAt fStack (t - 2)
      start <- peekFAt fStack (t - 3)
      setReg regs rFTop (t - 3)
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkIfStatement start end 0 test cons v (-1)
      retVal regs n
    10 -> do -- kWhileTest
      start <- popF regs fStack
      expect cu len regs tkRParen
      pushF3 regs fStack start v kWhileBody
      goStmt regs 0
    11 -> do -- kWhileBody
      test <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkWhileStatement start end 0 test v (-1) (-1)
      retVal regs n
    _ -> setReg regs rMode mdDone

stepRetStmt12 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetStmt12 cu len regs nodes children fStack scratch tag v = do
  case tag of
    12 -> do -- kDoBody
      start <- popF regs fStack
      expect cu len regs tkWhile
      expect cu len regs tkLParen
      pushF3 regs fStack start v kDoTest
      goExpr regs lvlSeq 1
    13 -> do -- kDoTest
      body <- popF regs fStack
      start <- popF regs fStack
      expect cu len regs tkRParen
      void (eat cu len regs tkSemi)
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkDoWhileStatement start end 0 v body (-1) (-1)
      retVal regs n
    14 -> do -- kForLeft
      leftIsDecl <- popF regs fStack
      awBit <- popF regs fStack
      start <- popF regs fStack
      tkA <- getReg regs rTokKind
      exA <- getReg regs rTokExtra
      if tkA == tkIn then do
        if awBit /= 0 then setErr regs start eForInAwait
        else do
          if leftIsDecl == 0 then toAssignable regs nodes children scratch v else pure unit
          nextToken cu len regs
          pushF5 regs fStack start 0 0 v kForInOfRight
          goExpr regs lvlSeq 1
      else if tkA == tkIdent && exA == cwOf then do
        if leftIsDecl == 0 then toAssignable regs nodes children scratch v else pure unit
        nextToken cu len regs
        pushF5 regs fStack start 1 awBit v kForInOfRight
        goExpr regs lvlAssign 1
      else do
        if awBit /= 0 then setErr regs start eInvalidForAwait
        else do
          expect cu len regs tkSemi
          startForTest cu len regs fStack start v
    15 -> do -- kForInOfRight
      left <- popF regs fStack
      awBit <- popF regs fStack
      isOf <- popF regs fStack
      start <- popF regs fStack
      expect cu len regs tkRParen
      pushF6 regs fStack start isOf awBit left v kForInOfBody
      goStmt regs 0
    16 -> do -- kForInOfBody
      right <- popF regs fStack
      left <- popF regs fStack
      awBit <- popF regs fStack
      isOf <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      if isOf /= 0 then do
        n <- emitNode regs nodes nkForOfStatement start end awBit left right v (-1)
        retVal regs n
      else do
        n <- emitNode regs nodes nkForInStatement start end 0 left right v (-1)
        retVal regs n
    17 -> do -- kForTest
      initNode <- popF regs fStack
      start <- popF regs fStack
      expect cu len regs tkSemi
      startForUpd cu len regs fStack start initNode v
    18 -> do -- kForUpd
      testNode <- popF regs fStack
      initNode <- popF regs fStack
      start <- popF regs fStack
      expect cu len regs tkRParen
      pushF5 regs fStack start initNode testNode v kForBody
      goStmt regs 0
    19 -> do -- kForBody
      updNode <- popF regs fStack
      testNode <- popF regs fStack
      initNode <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkForStatement start end 0 initNode testNode updNode v
      retVal regs n
    20 -> do -- kSwitchDisc
      start <- popF regs fStack
      expect cu len regs tkRParen
      expect cu len regs tkLBrace
      base <- beginList regs
      pushF3 regs fStack start v base
      setReg regs rMode mdSwitchCase
    21 -> do -- kSwitchCaseTest
      cStart <- popF regs fStack
      swBase <- popF regs fStack
      disc <- popF regs fStack
      swStart <- popF regs fStack
      expect cu len regs tkColon
      cBase <- beginList regs
      advanceSwitchConsequent regs nodes children fStack scratch swStart disc swBase cStart v cBase
    22 -> do -- kSwitchCaseStmt
      cBase <- popF regs fStack
      testNode <- popF regs fStack
      cStart <- popF regs fStack
      swBase <- popF regs fStack
      disc <- popF regs fStack
      swStart <- popF regs fStack
      pushList regs scratch v
      advanceSwitchConsequent regs nodes children fStack scratch swStart disc swBase cStart testNode cBase
    _ -> setReg regs rMode mdDone

stepRetMid23 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetMid23 cu len regs nodes children fStack scratch tag v = do
  case tag of
    23 -> do -- kTryBlock
      start <- popF regs fStack
      tk1 <- getReg regs rTokKind
      if tk1 == tkCatch then do
        hStart <- getReg regs rTokStart
        nextToken cu len regs
        hasParam <- eat cu len regs tkLParen
        if hasParam then do
          pushF4 regs fStack start v hStart kTryCatchParam
          goBinding regs
        else do
          pushF5 regs fStack start v hStart (-1) kTryCatchBody
          goBlock regs
      else if tk1 == tkFinally then do
        nextToken cu len regs
        pushF4 regs fStack start v (-1) kTryFinally
        goBlock regs
      else
        setErr regs start eMissingCatchFinally
    24 -> do -- kTryCatchParam
      hStart <- popF regs fStack
      block <- popF regs fStack
      start <- popF regs fStack
      expect cu len regs tkRParen
      pushF5 regs fStack start block hStart v kTryCatchBody
      goBlock regs
    25 -> do -- kTryCatchBody
      param <- popF regs fStack
      hStart <- popF regs fStack
      block <- popF regs fStack
      start <- popF regs fStack
      hEnd <- getReg regs rPrevEnd
      handler <- emitNode regs nodes nkCatchClause hStart hEnd 0 param v (-1) (-1)
      tk2 <- getReg regs rTokKind
      if tk2 == tkFinally then do
        nextToken cu len regs
        pushF4 regs fStack start block handler kTryFinally
        goBlock regs
      else do
        end <- getReg regs rPrevEnd
        n <- emitNode regs nodes nkTryStatement start end 0 block handler (-1) (-1)
        retVal regs n
    26 -> do -- kTryFinally
      handler <- popF regs fStack
      block <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkTryStatement start end 0 block handler v (-1)
      retVal regs n
    27 -> do -- kRetThrow
      t <- getReg regs rFTop
      isThrow <- peekFAt fStack (t - 1)
      start <- peekFAt fStack (t - 2)
      setReg regs rFTop (t - 2)
      semicolon cu len regs
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes (if isThrow /= 0 then nkThrowStatement else nkReturnStatement) start end 0 v (-1) (-1) (-1)
      retVal regs n
    28 -> do -- kWithObj
      start <- popF regs fStack
      expect cu len regs tkRParen
      pushF3 regs fStack start v kWithBody
      goStmt regs 0
    29 -> do -- kWithBody
      obj <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkWithStatement start end 0 obj v (-1) (-1)
      retVal regs n
    30 -> do -- kExportDecl
      needSemi <- popF regs fStack
      isDefault <- popF regs fStack
      start <- popF regs fStack
      if needSemi /= 0 then semicolon cu len regs else pure unit
      end <- getReg regs rPrevEnd
      if isDefault /= 0 then do
        n <- emitNode regs nodes nkExportDefaultDeclaration start end 0 v (-1) (-1) (-1)
        retVal regs n
      else do
        n <- emitNode regs nodes nkExportNamedDeclaration start end 0 v 0 0 (-1)
        retVal regs n
    31 -> do -- kFuncParam
      isRest <- popF regs fStack
      pStart <- popF regs fStack
      base <- popF regs fStack
      packedMeta <- popF regs fStack
      idNode <- popF regs fStack
      fStart <- popF regs fStack
      if isRest /= 0 then do
        rEnd <- getReg regs rPrevEnd
        rest <- emitNode regs nodes nkRestElement pStart rEnd 0 v (-1) (-1) (-1)
        pushList regs scratch rest
        finishFuncParams cu len regs children fStack scratch fStart idNode packedMeta base
      else do
        hasDef <- eat cu len regs tkEq
        if hasDef then do
          pushF7 regs fStack fStart idNode packedMeta base pStart v kFuncParamDef
          goExpr regs lvlAssign 1
        else do
          pushList regs scratch v
          nextFuncParam cu len regs children fStack scratch fStart idNode packedMeta base
    32 -> do -- kFuncParamDef
      pat <- popF regs fStack
      pStart <- popF regs fStack
      base <- popF regs fStack
      packedMeta <- popF regs fStack
      idNode <- popF regs fStack
      fStart <- popF regs fStack
      pEnd <- getReg regs rPrevEnd
      ap <- emitNode regs nodes nkAssignmentPattern pStart pEnd 0 pat v (-1) (-1)
      pushList regs scratch ap
      nextFuncParam cu len regs children fStack scratch fStart idNode packedMeta base
    33 -> do -- kFuncBody
      pLen <- popF regs fStack
      pStart <- popF regs fStack
      packedMeta <- popF regs fStack
      idNode <- popF regs fStack
      fStart <- popF regs fStack
      let oldFn = packedMeta `zshr` 12
      let oldAsync = (packedMeta `zshr` 11) .&. 1
      let oldGen = (packedMeta `zshr` 10) .&. 1
      let nk = (packedMeta `zshr` 2) .&. 255
      let isAsyncBit = (packedMeta `zshr` 1) .&. 1
      let isGenBit = packedMeta .&. 1
      setReg regs rInFn oldFn
      setReg regs rInAsync oldAsync
      setReg regs rInGen oldGen
      end <- getReg regs rPrevEnd
      let flags = (if isAsyncBit /= 0 then fnFlagAsync else 0) .|. (if isGenBit /= 0 then fnFlagGenerator else 0)
      n <- emitNode regs nodes nk fStart end flags idNode pStart pLen v
      retVal regs n
    34 -> do -- kArrowBody
      packedFlags <- popF regs fStack
      pLen <- popF regs fStack
      pStart <- popF regs fStack
      startPos <- popF regs fStack
      let oldFn = packedFlags `zshr` 4
      let oldAsync = (packedFlags `zshr` 3) .&. 1
      let oldGen = (packedFlags `zshr` 2) .&. 1
      let isAsyncBit = (packedFlags `zshr` 1) .&. 1
      let isExprBit = packedFlags .&. 1
      setReg regs rInFn oldFn
      setReg regs rInAsync oldAsync
      setReg regs rInGen oldGen
      end <- getReg regs rPrevEnd
      let flags = (if isAsyncBit /= 0 then fnFlagAsync else 0) .|. (if isExprBit /= 0 then fnFlagExpression else 0)
      n <- emitNode regs nodes nkArrowFunctionExpression startPos end flags (-1) pStart pLen v
      retVal regs n
    _ -> setReg regs rMode mdDone

finishBindArrElem :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
finishBindArrElem cu len regs nodes children fStack scratch aStart base elemNode = do
  pushList regs scratch elemNode
  more <- eat cu len regs tkComma
  if more then advanceBindArr cu len regs nodes children fStack scratch aStart base
  else do
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBracket
    n <- emitNode regs nodes nkArrayPattern aStart end 0 lStart lLen (-1) (-1)
    retVal regs n

finishBindObjProp :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
finishBindObjProp cu len regs nodes children fStack scratch oStart base propNode = do
  pushList regs scratch propNode
  more <- eat cu len regs tkComma
  if more then do
    pushF2 regs fStack oStart base
    setReg regs rMode mdBindObj
  else do
    lStart <- commitList regs children scratch base
    lLen <- getReg regs rAux
    end <- getReg regs rTokEnd
    expect cu len regs tkRBrace
    n <- emitNode regs nodes nkObjectPattern oStart end 0 lStart lLen (-1) (-1)
    retVal regs n

stepRetMid35 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetMid35 cu len regs nodes children fStack scratch tag v = do
  case tag of
    35 -> do -- kClassSuper
      idNode <- popF regs fStack
      isDeclBit <- popF regs fStack
      cStart <- popF regs fStack
      bodyStart <- getReg regs rTokStart
      expect cu len regs tkLBrace
      base <- beginList regs
      pushF7 regs fStack cStart isDeclBit idNode v bodyStart base kClassStaticBlock
      setReg regs rMode mdClassElem
    36 -> do -- kClassElemKey
      dropF regs 1
      mMeta <- popF regs fStack
      eStart <- popF regs fStack
      expect cu len regs tkRBracket
      finishClassElemKey cu len regs nodes children fStack scratch eStart mMeta v
    37 -> do -- kClassMethodVal
      keyNode <- popF regs fStack
      mMeta <- popF regs fStack
      eStart <- popF regs fStack
      let isStatic = (mMeta .&. 16) /= 0
      let isAsync = (mMeta .&. 8) /= 0
      let isGen = (mMeta .&. 4) /= 0
      let mKind = mMeta .&. 3
      let isComp = (mMeta .&. 32) /= 0
      mEnd <- getReg regs rPrevEnd
      setReg regs rLoopTmp mKind
      if not isStatic && not isComp && mKind == methodKindMethod && not isAsync && not isGen then do
        let koff = keyNode `shl` 3
        kk <- getNode nodes koff
        if kk == nkIdentifier then do
          kfl <- getNode nodes (koff + 3)
          if (kfl `zshr` 4) == cwConstructor then setReg regs rLoopTmp methodKindConstructor else pure unit
        else if kk == nkLiteral then do
          ks <- getNode nodes (koff + 1)
          ke <- getNode nodes (koff + 2)
          if isConstructorSlice cu (ks + 1) (ke - 1) then setReg regs rLoopTmp methodKindConstructor else pure unit
        else pure unit
      else pure unit
      finalKind <- getReg regs rLoopTmp
      let mFlags = finalKind .|. (if isStatic then methodFlagStatic else 0) .|. (if isComp then methodFlagComputed else 0)
      md <- emitNode regs nodes nkMethodDefinition eStart mEnd mFlags keyNode v (-1) (-1)
      pushList regs scratch md
      setReg regs rMode mdClassElem
    38 -> do -- kClassFieldVal
      keyNode <- popF regs fStack
      mMeta <- popF regs fStack
      eStart <- popF regs fStack
      let isStatic = (mMeta .&. 16) /= 0
      let isComp = (mMeta .&. 32) /= 0
      semicolon cu len regs
      pEnd <- getReg regs rPrevEnd
      let pFlags = (if isStatic then propDefFlagStatic else 0) .|. (if isComp then propDefFlagComputed else 0)
      pd <- emitNode regs nodes nkPropertyDefinition eStart pEnd pFlags keyNode v (-1) (-1)
      pushList regs scratch pd
      setReg regs rMode mdClassElem
    40 -> do -- kBindArr
      isRest <- popF regs fStack
      eStart <- popF regs fStack
      base <- popF regs fStack
      aStart <- popF regs fStack
      if isRest /= 0 then do
        rEnd <- getReg regs rPrevEnd
        rest <- emitNode regs nodes nkRestElement eStart rEnd 0 v (-1) (-1) (-1)
        pushList regs scratch rest
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        end <- getReg regs rTokEnd
        expect cu len regs tkRBracket
        n <- emitNode regs nodes nkArrayPattern aStart end 0 lStart lLen (-1) (-1)
        retVal regs n
      else do
        hasDef <- eat cu len regs tkEq
        if hasDef then do
          pushF5 regs fStack aStart base eStart v kBindArrDef
          goExpr regs lvlAssign 1
        else
          finishBindArrElem cu len regs nodes children fStack scratch aStart base v
    41 -> do -- kBindArrDef
      pat <- popF regs fStack
      eStart <- popF regs fStack
      base <- popF regs fStack
      aStart <- popF regs fStack
      eEnd <- getReg regs rPrevEnd
      ap <- emitNode regs nodes nkAssignmentPattern eStart eEnd 0 pat v (-1) (-1)
      finishBindArrElem cu len regs nodes children fStack scratch aStart base ap
    42 -> do -- kBindObjKey
      mode_ <- popF regs fStack
      pStart <- popF regs fStack
      base <- popF regs fStack
      oStart <- popF regs fStack
      if mode_ == 1 then do
        rEnd <- getReg regs rPrevEnd
        rest <- emitNode regs nodes nkRestElement pStart rEnd 0 v (-1) (-1) (-1)
        pushList regs scratch rest
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        end <- getReg regs rTokEnd
        expect cu len regs tkRBrace
        n <- emitNode regs nodes nkObjectPattern oStart end 0 lStart lLen (-1) (-1)
        retVal regs n
      else do
        expect cu len regs tkRBracket
        finishBindObjKey cu len regs nodes children fStack scratch oStart base pStart v 1
    43 -> do -- kBindObjVal
      vStart <- popF regs fStack
      isComp <- popF regs fStack
      keyNode <- popF regs fStack
      pStart <- popF regs fStack
      base <- popF regs fStack
      oStart <- popF regs fStack
      hasDef <- eat cu len regs tkEq
      if hasDef then do
        pushF4 regs fStack oStart base pStart keyNode
        pushF5 regs fStack isComp vStart v 0 kBindObjDef
        goExpr regs lvlAssign 1
      else do
        pEnd <- getReg regs rPrevEnd
        let pFlags = propKindInit .|. (if isComp /= 0 then propFlagComputed else 0)
        prop <- emitNode regs nodes nkProperty pStart pEnd pFlags keyNode v (-1) (-1)
        finishBindObjProp cu len regs nodes children fStack scratch oStart base prop
    44 -> do -- kBindObjDef
      sh <- popF regs fStack
      if sh == 1 then do
        dropF regs 1 -- isComp
        keyNode <- popF regs fStack
        pStart <- popF regs fStack
        base <- popF regs fStack
        oStart <- popF regs fStack
        pEnd <- getReg regs rPrevEnd
        ap <- emitNode regs nodes nkAssignmentPattern pStart pEnd 0 keyNode v (-1) (-1)
        prop <- emitNode regs nodes nkProperty pStart pEnd (propKindInit .|. propFlagShorthand) keyNode ap (-1) (-1)
        finishBindObjProp cu len regs nodes children fStack scratch oStart base prop
      else do
        pat <- popF regs fStack
        vStart <- popF regs fStack
        isComp <- popF regs fStack
        keyNode <- popF regs fStack
        pStart <- popF regs fStack
        base <- popF regs fStack
        oStart <- popF regs fStack
        pEnd <- getReg regs rPrevEnd
        ap <- emitNode regs nodes nkAssignmentPattern vStart pEnd 0 pat v (-1) (-1)
        let pFlags = propKindInit .|. (if isComp /= 0 then propFlagComputed else 0)
        prop <- emitNode regs nodes nkProperty pStart pEnd pFlags keyNode ap (-1) (-1)
        finishBindObjProp cu len regs nodes children fStack scratch oStart base prop
    _ -> setReg regs rMode mdDone

stepRetExpr50 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetExpr50 cu len regs nodes children fStack scratch tag v = do
  case tag of
    50 -> do -- kPostExpr
      t <- getReg regs rFTop
      sawUnary <- peekFAt fStack (t - 1)
      allowIn <- peekFAt fStack (t - 2)
      level <- peekFAt fStack (t - 3)
      startPos <- peekFAt fStack (t - 4)
      setReg regs rFTop (t - 4)
      runPostExpr cu len regs nodes children fStack scratch v startPos (packPostCtx level allowIn sawUnary 0)
    51 -> do -- kUnary
      t <- getReg regs rFTop
      allowIn <- peekFAt fStack (t - 1)
      level <- peekFAt fStack (t - 2)
      kind <- peekFAt fStack (t - 3)
      op <- peekFAt fStack (t - 4)
      startPos <- peekFAt fStack (t - 5)
      setReg regs rFTop (t - 5)
      end <- getReg regs rPrevEnd
      if kind == 0 then do
        n <- emitNode regs nodes nkUnaryExpression startPos end (op .|. 256) v (-1) (-1) (-1)
        runPostAfterSub cu len regs nodes children fStack scratch n startPos level allowIn 1
      else if kind == 1 then do
        n <- emitNode regs nodes nkUpdateExpression startPos end (op .|. 256) v (-1) (-1) (-1)
        runPostAfterSub cu len regs nodes children fStack scratch n startPos level allowIn 0
      else do
        n <- emitNode regs nodes nkAwaitExpression startPos end 0 v (-1) (-1) (-1)
        runPostAfterSub cu len regs nodes children fStack scratch n startPos level allowIn 1
    52 -> do -- kSubBracket
      t <- getReg regs rFTop
      sawUnary <- peekFAt fStack (t - 1)
      allowIn <- peekFAt fStack (t - 2)
      level <- peekFAt fStack (t - 3)
      flags <- peekFAt fStack (t - 4)
      cur <- peekFAt fStack (t - 5)
      startPos <- peekFAt fStack (t - 6)
      setReg regs rFTop (t - 6)
      expect cu len regs tkRBracket
      end <- getReg regs rPrevEnd
      let isOptAcc = (flags .&. 2) /= 0
      let mFlags = memberFlagComputed .|. (if isOptAcc then memberFlagOptional else 0)
      node <- emitNode regs nodes nkMemberExpression startPos end mFlags cur v (-1) (-1)
      runPostExpr cu len regs nodes children fStack scratch node startPos (packPostCtx level allowIn sawUnary (flags .&. 1))
    53 -> do -- kCallArg
      t <- getReg regs rFTop
      sStart <- peekFAt fStack (t - 1)
      isSpread <- peekFAt fStack (t - 2)
      base <- peekFAt fStack (t - 3)
      sawUnary <- peekFAt fStack (t - 4)
      allowIn <- peekFAt fStack (t - 5)
      level <- peekFAt fStack (t - 6)
      cFlags <- peekFAt fStack (t - 7)
      cur <- peekFAt fStack (t - 8)
      startPos <- peekFAt fStack (t - 9)
      setReg regs rFTop (t - 9)
      if isSpread /= 0 then do
        sEnd <- getReg regs rPrevEnd
        sp <- emitNode regs nodes nkSpreadElement sStart sEnd 0 v (-1) (-1) (-1)
        pushList regs scratch sp
      else
        pushList regs scratch v
      more <- eat cu len regs tkComma
      tk <- getReg regs rTokKind
      if more && tk /= tkRParen && tk /= tkEof then
        startCallArg cu len regs fStack startPos cur cFlags level allowIn sawUnary base
      else do
        aStart <- commitList regs children scratch base
        aLen <- getReg regs rAux
        expect cu len regs tkRParen
        let isNew = (cFlags .&. 16) /= 0
        if isNew then do
          end <- getReg regs rPrevEnd
          n <- emitNode regs nodes nkNewExpression startPos end 0 cur aStart aLen (-1)
          retVal regs n
        else do
          let isAsyncCallee = (cFlags .&. 8) /= 0
          tkAfter <- getReg regs rTokKind
          nlAfter <- getReg regs rHadNl
          if isAsyncCallee && tkAfter == tkArrow && nlAfter == 0 then do
            setReg regs rLoopDone 0
            ST.while
              ( do
                  i <- getReg regs rLoopDone
                  pure (i < aLen)
              )
              ( do
                  i <- getReg regs rLoopDone
                  setReg regs rLoopDone (i + 1)
                  aid <- getChild children (aStart + i)
                  toAssignable regs nodes children scratch aid
              )
            if level == lvlSeq then
              pushF5 regs fStack startPos level allowIn sawUnary kPostExpr
            else pure unit
            startArrowBody cu len regs fStack startPos aStart aLen 1 allowIn
          else do
            let isOptCall = (cFlags .&. 2) /= 0
            end <- getReg regs rPrevEnd
            node <- emitNode regs nodes nkCallExpression startPos end (if isOptCall then callFlagOptional else 0) cur aStart aLen (-1)
            runPostExpr cu len regs nodes children fStack scratch node startPos (packPostCtx level allowIn sawUnary (cFlags .&. 1))
    54 -> do -- kParenItem
      t <- getReg regs rFTop
      isRest <- peekFAt fStack (t - 1)
      rStart <- peekFAt fStack (t - 2)
      pFlags <- peekFAt fStack (t - 3)
      base <- peekFAt fStack (t - 4)
      lparenStart <- peekFAt fStack (t - 5)
      setReg regs rFTop (t - 5)
      if isRest /= 0 then do
        rEnd <- getReg regs rPrevEnd
        rest <- emitNode regs nodes nkRestElement rStart rEnd 0 v (-1) (-1) (-1)
        pushList regs scratch rest
        finishParen cu len regs nodes children fStack scratch lparenStart base (pFlags .|. 1)
      else do
        pushList regs scratch v
        more <- eat cu len regs tkComma
        if not more then
          finishParen cu len regs nodes children fStack scratch lparenStart base pFlags
        else do
          tkN <- getReg regs rTokKind
          if tkN == tkRParen || tkN == tkEof then
            finishParen cu len regs nodes children fStack scratch lparenStart base (pFlags .|. 2)
          else if tkN == tkEllipsis then do
            rS <- getReg regs rTokStart
            nextToken cu len regs
            pushF6 regs fStack lparenStart base (pFlags .|. 1) rS 1 kParenItem
            goBinding regs
          else do
            pushF6 regs fStack lparenStart base pFlags 0 0 kParenItem
            goExpr regs lvlAssign 1
    _ -> setReg regs rMode mdDone

stepRetExpr55 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetExpr55 cu len regs nodes children fStack scratch tag v = do
  case tag of
    55 -> do -- kArrayElem
      t <- getReg regs rFTop
      sStart <- peekFAt fStack (t - 1)
      isSpread <- peekFAt fStack (t - 2)
      base <- peekFAt fStack (t - 3)
      aStart <- peekFAt fStack (t - 4)
      setReg regs rFTop (t - 4)
      if isSpread /= 0 then do
        sEnd <- getReg regs rPrevEnd
        sp <- emitNode regs nodes nkSpreadElement sStart sEnd 0 v (-1) (-1) (-1)
        pushList regs scratch sp
      else
        pushList regs scratch v
      more <- eat cu len regs tkComma
      if more then startArrayNextElem cu len regs nodes children fStack scratch aStart base
      else do
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        end <- getReg regs rTokEnd
        expect cu len regs tkRBracket
        n <- emitNode regs nodes nkArrayExpression aStart end 0 lStart lLen (-1) (-1)
        retVal regs n
    56 -> do -- kObjSpread
      sStart <- popF regs fStack
      sEnd <- getReg regs rPrevEnd
      sp <- emitNode regs nodes nkSpreadElement sStart sEnd 0 v (-1) (-1) (-1)
      finishObjPropEmit cu len regs nodes children fStack scratch sp
    57 -> do -- kObjPropKey
      pMeta <- popF regs fStack
      pStart <- popF regs fStack
      expect cu len regs tkRBracket
      finishObjPropKey cu len regs nodes children fStack scratch pStart pMeta v
    58 -> do -- kObjPropVal
      t <- getReg regs rFTop
      keyNode <- peekFAt fStack (t - 1)
      pFlags <- peekFAt fStack (t - 2)
      pStart <- peekFAt fStack (t - 3)
      setReg regs rFTop (t - 3)
      pEnd <- getReg regs rPrevEnd
      prop <- emitNode regs nodes nkProperty pStart pEnd pFlags keyNode v (-1) (-1)
      finishObjPropEmit cu len regs nodes children fStack scratch prop
    59 -> do -- kObjPropDef
      keyNode <- popF regs fStack
      pStart <- popF regs fStack
      pEnd <- getReg regs rPrevEnd
      ap <- emitNode regs nodes nkAssignmentPattern pStart pEnd 0 keyNode v (-1) (-1)
      prop <- emitNode regs nodes nkProperty pStart pEnd (propKindInit .|. propFlagShorthand) keyNode ap (-1) (-1)
      finishObjPropEmit cu len regs nodes children fStack scratch prop
    _ -> setReg regs rMode mdDone

stepRetExpr60 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetExpr60 cu len regs nodes children fStack scratch tag v = do
  case tag of
    60 -> do -- kObjPropMethod
      keyNode <- popF regs fStack
      pMeta <- popF regs fStack
      pStart <- popF regs fStack
      let pKind = pMeta .&. 3
      let isComp = (pMeta .&. 16) /= 0
      let isMethod = pKind == propKindInit
      pEnd <- getReg regs rPrevEnd
      let flags = pKind .|. (if isMethod then propFlagMethod else 0) .|. (if isComp then propFlagComputed else 0)
      prop <- emitNode regs nodes nkProperty pStart pEnd flags keyNode v (-1) (-1)
      finishObjPropEmit cu len regs nodes children fStack scratch prop
    61 -> do -- kTplExpr
      pushF regs fStack kTplExpr
      pushList regs scratch v
      tkB <- getReg regs rTokKind
      if tkB /= tkRBrace then do
        p <- getReg regs rTokStart
        setErr regs p eExpectedTplRBrace
      else do
        bEnd <- getReg regs rTokEnd
        setReg regs rArg0 bEnd
        setReg regs rMode mdTplChunk
    62 -> do -- kNewCallee
      start <- popF regs fStack
      tk <- getReg regs rTokKind
      if tk == tkLParen then do
        nextToken cu len regs
        tkA <- getReg regs rTokKind
        if tkA == tkRParen then do
          nextToken cu len regs
          end <- getReg regs rPrevEnd
          n <- emitNode regs nodes nkNewExpression start end 0 v 0 0 (-1)
          retVal regs n
        else do
          base <- beginList regs
          startCallArg cu len regs fStack start v 16 0 1 0 base
      else do
        end <- getReg regs rPrevEnd
        n <- emitNode regs nodes nkNewExpression start end 0 v 0 0 (-1)
        retVal regs n
    63 -> do -- kImportCall
      start <- popF regs fStack
      void (eat cu len regs tkComma)
      expect cu len regs tkRParen
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkImportExpression start end 0 v (-1) (-1) (-1)
      retVal regs n
    64 -> do -- kYieldArg
      allowIn <- popF regs fStack
      level <- popF regs fStack
      del <- popF regs fStack
      start <- popF regs fStack
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkYieldExpression start end del v (-1) (-1) (-1)
      if level == lvlSeq then
        runPostBinary cu len regs nodes children fStack scratch n start level allowIn
      else
        retVal regs n
    _ -> setReg regs rMode mdDone

stepRetExpr65 :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
stepRetExpr65 cu len regs nodes children fStack scratch tag v = do
  case tag of
    65 -> do -- kCondCons
      t <- getReg regs rFTop
      allowIn <- peekFAt fStack (t - 1)
      level <- peekFAt fStack (t - 2)
      test <- peekFAt fStack (t - 3)
      startPos <- peekFAt fStack (t - 4)
      setReg regs rFTop (t - 4)
      expect cu len regs tkColon
      pushF6 regs fStack startPos test v level allowIn kCondAlt
      goExpr regs lvlAssign allowIn
    66 -> do -- kCondAlt
      t <- getReg regs rFTop
      allowIn <- peekFAt fStack (t - 1)
      level <- peekFAt fStack (t - 2)
      cons <- peekFAt fStack (t - 3)
      test <- peekFAt fStack (t - 4)
      startPos <- peekFAt fStack (t - 5)
      setReg regs rFTop (t - 5)
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkConditionalExpression startPos end 0 test cons v (-1)
      if level == lvlSeq then
        runPostBinary cu len regs nodes children fStack scratch n startPos level allowIn
      else
        retVal regs n
    67 -> do -- kAssignRhs
      t <- getReg regs rFTop
      allowIn <- peekFAt fStack (t - 1)
      level <- peekFAt fStack (t - 2)
      left <- peekFAt fStack (t - 3)
      op <- peekFAt fStack (t - 4)
      startPos <- peekFAt fStack (t - 5)
      setReg regs rFTop (t - 5)
      end <- getReg regs rPrevEnd
      n <- emitNode regs nodes nkAssignmentExpression startPos end op left v (-1) (-1)
      if level == lvlSeq then
        runPostBinary cu len regs nodes children fStack scratch n startPos level allowIn
      else
        retVal regs n
    68 -> do -- kSeqItem
      t <- getReg regs rFTop
      allowIn <- peekFAt fStack (t - 1)
      base <- peekFAt fStack (t - 2)
      fStart <- peekFAt fStack (t - 3)
      setReg regs rFTop (t - 3)
      pushList regs scratch v
      more <- eat cu len regs tkComma
      if more then do
        pushF4 regs fStack fStart base allowIn kSeqItem
        goExpr regs lvlAssign allowIn
      else do
        lStart <- commitList regs children scratch base
        lLen <- getReg regs rAux
        end <- getReg regs rPrevEnd
        n <- emitNode regs nodes nkSequenceExpression fStart end 0 lStart lLen (-1) (-1)
        retVal regs n
    69 -> do -- kBinRhs
      t <- getReg regs rFTop
      allowIn <- peekFAt fStack (t - 1)
      level <- peekFAt fStack (t - 2)
      rightStart <- peekFAt fStack (t - 3)
      left <- peekFAt fStack (t - 4)
      op <- peekFAt fStack (t - 5)
      leftStart <- peekFAt fStack (t - 6)
      setReg regs rFTop (t - 6)
      if (op == tkNullish || op == tkPipePipe || op == tkAmpAmp) && v >= 0 then do
        let roff = v `shl` 3
        rk <- getNode nodes roff
        rs <- getNode nodes (roff + 1)
        if rk == nkLogicalExpression && rs == rightStart then do
          rop <- getNode nodes (roff + 3)
          if (op == tkNullish && (rop == tkPipePipe || rop == tkAmpAmp))
            || ((op == tkPipePipe || op == tkAmpAmp) && rop == tkNullish)
          then setErr regs leftStart eNullishMix
          else pure unit
        else pure unit
      else pure unit
      end <- getReg regs rPrevEnd
      let nk = if isLogicalOp op then nkLogicalExpression else nkBinaryExpression
      node <- emitNode regs nodes nk leftStart end op left v (-1) (-1)
      runPostBinary cu len regs nodes children fStack scratch node leftStart level allowIn
    _ -> setReg regs rMode mdDone

runParserLoop :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> ST.ST r Unit
runParserLoop cu len regs nodes children fStack scratch = do
  mRef <- STRef.new 0
  ST.while
    ( do
        m <- getReg regs rMode
        ep <- getReg regs rErrPos
        _ <- STRef.write m mRef
        pure (m /= mdDone && ep < 0)
    )
    ( do
        m <- STRef.read mRef
        case m of
          2 -> stepExpr cu len regs nodes children fStack scratch
          7 -> do
            t <- getReg regs rFTop
            let t1 = t - 1
            setReg regs rFTop t1
            tag <- peekFAt fStack t1
            v <- getReg regs rVal
            if tag >= 65 then
              stepRetExpr65 cu len regs nodes children fStack scratch tag v
            else if tag >= 60 then
              stepRetExpr60 cu len regs nodes children fStack scratch tag v
            else if tag >= 55 then
              stepRetExpr55 cu len regs nodes children fStack scratch tag v
            else if tag >= 50 then
              stepRetExpr50 cu len regs nodes children fStack scratch tag v
            else if tag >= 35 then
              stepRetMid35 cu len regs nodes children fStack scratch tag v
            else if tag >= 23 then
              stepRetMid23 cu len regs nodes children fStack scratch tag v
            else if tag >= 12 then
              stepRetStmt12 cu len regs nodes children fStack scratch tag v
            else
              stepRetStmt1 cu len regs nodes children fStack scratch tag v
          0 -> stepStmt cu len regs nodes children fStack scratch
          1 -> stepBlock cu len regs nodes fStack
          3 -> stepBinding cu len regs nodes children fStack scratch
          4 -> stepClassElem cu len regs nodes children fStack scratch
          5 -> stepObjProp cu len regs nodes children fStack scratch
          6 -> stepTplChunk cu len regs nodes children fStack scratch
          8 -> stepBindObj cu len regs nodes children fStack scratch
          9 -> stepSwitchCase cu len regs nodes children fStack scratch
          _ -> setReg regs rMode mdDone
    )

-- ============================================================================
-- Level 4: Top-level Entry Points (5 local non-escaping STArrays -> raw Vec<i32>!)
-- ============================================================================

parse :: SourceOptions -> String -> Either ParseError AstArena
parse opts src = ST.run do
  let cu = stringToCodeUnits src
  let len = Array.length cu
  regs <- STArray.new
  nodes <- STArray.new
  children <- STArray.new
  fStack <- STArray.new
  scratch <- STArray.new
  initRegs cu len opts.isModule regs
  base <- beginList regs
  tk0 <- getReg regs rTokKind
  if tk0 == tkEof then do
    let progFlags = if opts.isModule then 1 else 0
    root <- emitNode regs nodes nkProgram 0 len progFlags 0 0 (-1) (-1)
    ep <- getReg regs rErrPos
    if ep >= 0 then do
      ec <- getReg regs rErrCode
      pure (Left { pos: ep, message: errMsgOf ec })
    else do
      nc <- getReg regs rNodeCount
      ns <- STArray.unsafeFreeze nodes
      ch <- STArray.unsafeFreeze children
      pure (Right { src, root, nodeCount: nc, nodes: ns, children: ch })
  else do
    pushF2 regs fStack base kTopLevel
    goStmt regs 1
    runParserLoop cu len regs nodes children fStack scratch
    ep <- getReg regs rErrPos
    if ep >= 0 then do
      ec <- getReg regs rErrCode
      pure (Left { pos: ep, message: errMsgOf ec })
    else do
      root <- getReg regs rVal
      nc <- getReg regs rNodeCount
      ns <- STArray.unsafeFreeze nodes
      ch <- STArray.unsafeFreeze children
      pure (Right { src, root, nodeCount: nc, nodes: ns, children: ch })

parseModule :: String -> Either ParseError AstArena
parseModule src = parse { isModule: true } src

parseScript :: String -> Either ParseError AstArena
parseScript src = parse { isModule: false } src
