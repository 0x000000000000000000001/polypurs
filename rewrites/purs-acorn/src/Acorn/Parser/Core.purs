module Acorn.Parser.Core where

import Prelude

import Control.Monad.ST as ST
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Acorn.Ast
  ( callFlagOptional
  , litFalse
  , litNull
  , litNumber
  , litRegex
  , litString
  , litTrue
  , memberFlagOptional
  , nkArrayExpression
  , nkArrowFunctionExpression
  , nkBinaryExpression
  , nkCallExpression
  , nkChainExpression
  , nkIdentifier
  , nkLiteral
  , nkLogicalExpression
  , nkMemberExpression
  , nkPrivateIdentifier
  , nkTaggedTemplateExpression
  , nkTemplateElement
  , nkTemplateLiteral
  , nkThisExpression
  , nkUpdateExpression
  )
import Acorn.Token
  ( binPrec
  , cwAsync
  , cwEsc
  , cwLet
  , isAssignOp
  , isIdentOrKeyword
  , isLogicalOp
  , tkAmpAmp
  , tkArrow
  , tkAwait
  , tkBackQuote
  , tkComma
  , tkDot
  , tkEllipsis
  , tkEof
  , tkEq
  , tkExtends
  , tkFunction
  , tkIdent
  , tkLBrace
  , tkLBracket
  , tkLParen
  , tkMinusMinus
  , tkNullish
  , tkPipePipe
  , tkPlusPlus
  , tkPrivateId
  , tkQuestion
  , tkQuestionDot
  , tkRBrace
  , tkRBracket
  , tkRParen
  , tkSemi
  , tkStar
  , tkStarStar
  , tkStr
  , tkYield
  )
import Acorn.Tokenizer
  ( beginList
  , commitList
  , eExpectedClsName
  , eExpectedFnName
  , eExpectedIdent
  , eExpectedStr
  , eInvalidTplEsc
  , eNullishMix
  , eTaggedOptChain
  , eUnaryBeforeExp
  , eUnexpectedTok
  , eUntermTpl
  , emitNode
  , getNode
  , getReg
  , nextToken
  , pushF10
  , pushF4
  , pushF5
  , pushF6
  , pushF7
  , pushList
  , rArg0
  , rArg1
  , rAux
  , rChildrenLen
  , rErrPos
  , rHadNl
  , rInAsync
  , rInFn
  , rInGen
  , rLoopCur
  , rLoopDone
  , rLoopFlags
  , rLoopTmp
  , rMode
  , rPos
  , rPrevEnd
  , rTokEnd
  , rTokExtra
  , rTokKind
  , rTokStart
  , rVal
  , readTplChunk
  , rescanRegexp
  , setErr
  , setReg
  , toAssignable
  )

-- Driver modes
mdStmt :: Int
mdStmt = 0

mdBlock :: Int
mdBlock = 1

mdExpr :: Int
mdExpr = 2

mdBinding :: Int
mdBinding = 3

mdClassElem :: Int
mdClassElem = 4

mdObjProp :: Int
mdObjProp = 5

mdTplChunk :: Int
mdTplChunk = 6

mdRet :: Int
mdRet = 7

mdBindObj :: Int
mdBindObj = 8

mdSwitchCase :: Int
mdSwitchCase = 9

mdDone :: Int
mdDone = 99

-- Expression precedence levels
lvlSeq :: Int
lvlSeq = 0

lvlAssign :: Int
lvlAssign = 1

lvlBin0 :: Int
lvlBin0 = 2

lvlUnary :: Int
lvlUnary = 20

lvlSub :: Int
lvlSub = 21

lvlSubNoCall :: Int
lvlSubNoCall = 22

-- Continuation frame tags (matching stepRet* dispatch tables 1-to-1!)
kTopLevel :: Int
kTopLevel = 1

kBlock :: Int
kBlock = 2

kExprStmt :: Int
kExprStmt = 3

kLabeled :: Int
kLabeled = 4

kVarPat :: Int
kVarPat = 5

kVarInit :: Int
kVarInit = 6

kIfTest :: Int
kIfTest = 7

kIfCons :: Int
kIfCons = 8

kIfAlt :: Int
kIfAlt = 9

kWhileTest :: Int
kWhileTest = 10

kWhileBody :: Int
kWhileBody = 11

kDoBody :: Int
kDoBody = 12

kDoTest :: Int
kDoTest = 13

kForLeft :: Int
kForLeft = 14

kForInOfRight :: Int
kForInOfRight = 15

kForInOfBody :: Int
kForInOfBody = 16

kForTest :: Int
kForTest = 17

kForUpd :: Int
kForUpd = 18

kForBody :: Int
kForBody = 19

kSwitchDisc :: Int
kSwitchDisc = 20

kSwitchCaseTest :: Int
kSwitchCaseTest = 21

kSwitchCaseStmt :: Int
kSwitchCaseStmt = 22

kTryBlock :: Int
kTryBlock = 23

kTryCatchParam :: Int
kTryCatchParam = 24

kTryCatchBody :: Int
kTryCatchBody = 25

kTryFinally :: Int
kTryFinally = 26

kRetThrow :: Int
kRetThrow = 27

kWithObj :: Int
kWithObj = 28

kWithBody :: Int
kWithBody = 29

kExportDecl :: Int
kExportDecl = 30

kFuncParam :: Int
kFuncParam = 31

kFuncParamDef :: Int
kFuncParamDef = 32

kFuncBody :: Int
kFuncBody = 33

kArrowBody :: Int
kArrowBody = 34

kClassSuper :: Int
kClassSuper = 35

kClassElemKey :: Int
kClassElemKey = 36

kClassMethodVal :: Int
kClassMethodVal = 37

kClassFieldVal :: Int
kClassFieldVal = 38

kClassStaticBlock :: Int
kClassStaticBlock = 39

kBindArr :: Int
kBindArr = 40

kBindArrDef :: Int
kBindArrDef = 41

kBindObjKey :: Int
kBindObjKey = 42

kBindObjVal :: Int
kBindObjVal = 43

kBindObjDef :: Int
kBindObjDef = 44

kPostExpr :: Int
kPostExpr = 50

kUnary :: Int
kUnary = 51

kSubBracket :: Int
kSubBracket = 52

kCallArg :: Int
kCallArg = 53

kParenItem :: Int
kParenItem = 54

kArrayElem :: Int
kArrayElem = 55

kObjSpread :: Int
kObjSpread = 56

kObjPropKey :: Int
kObjPropKey = 57

kObjPropVal :: Int
kObjPropVal = 58

kObjPropDef :: Int
kObjPropDef = 59

kObjPropMethod :: Int
kObjPropMethod = 60

kTplExpr :: Int
kTplExpr = 61

kNewCallee :: Int
kNewCallee = 62

kImportCall :: Int
kImportCall = 63

kYieldArg :: Int
kYieldArg = 64

kCondCons :: Int
kCondCons = 65

kCondAlt :: Int
kCondAlt = 66

kAssignRhs :: Int
kAssignRhs = 67

kSeqItem :: Int
kSeqItem = 68

kBinRhs :: Int
kBinRhs = 69

-- ============================================================================
-- Level 0: Mode transition & lexer helpers (bottom-up for 1-pass __st workers!)
-- ============================================================================

goStmt :: forall r. STArray r Int -> Int -> ST.ST r Unit
goStmt regs topLevel = do
  setReg regs rArg0 topLevel
  setReg regs rMode mdStmt

goBlock :: forall r. STArray r Int -> ST.ST r Unit
goBlock regs = setReg regs rMode mdBlock

goExpr :: forall r. STArray r Int -> Int -> Int -> ST.ST r Unit
goExpr regs level allowIn = do
  setReg regs rArg0 level
  setReg regs rArg1 allowIn
  setReg regs rMode mdExpr

goBinding :: forall r. STArray r Int -> ST.ST r Unit
goBinding regs = setReg regs rMode mdBinding

retVal :: forall r. STArray r Int -> Int -> ST.ST r Unit
retVal regs nid = do
  setReg regs rVal nid
  setReg regs rMode mdRet

-- Lexer snapshot helpers (ONLY regs!)

type LexSnapshot =
  { pos :: Int
  , tokKind :: Int
  , tokStart :: Int
  , tokEnd :: Int
  , tokExtra :: Int
  , prevEnd :: Int
  , hadNl :: Int
  }

saveLex :: forall r. STArray r Int -> ST.ST r LexSnapshot
saveLex regs = do
  pos <- getReg regs rPos
  tokKind <- getReg regs rTokKind
  tokStart <- getReg regs rTokStart
  tokEnd <- getReg regs rTokEnd
  tokExtra <- getReg regs rTokExtra
  prevEnd <- getReg regs rPrevEnd
  hadNl <- getReg regs rHadNl
  pure { pos, tokKind, tokStart, tokEnd, tokExtra, prevEnd, hadNl }

restoreLex :: forall r. STArray r Int -> LexSnapshot -> ST.ST r Unit
restoreLex regs snap = do
  setReg regs rPos snap.pos
  setReg regs rTokKind snap.tokKind
  setReg regs rTokStart snap.tokStart
  setReg regs rTokEnd snap.tokEnd
  setReg regs rTokExtra snap.tokExtra
  setReg regs rPrevEnd snap.prevEnd
  setReg regs rHadNl snap.hadNl

eat :: forall r. Array Int -> Int -> STArray r Int -> Int -> ST.ST r Boolean
eat cu len regs kind = do
  tk <- getReg regs rTokKind
  if tk == kind then do
    nextToken cu len regs
    pure true
  else pure false

expect :: forall r. Array Int -> Int -> STArray r Int -> Int -> ST.ST r Unit
expect cu len regs kind = do
  tk <- getReg regs rTokKind
  if tk == kind then nextToken cu len regs
  else do
    p <- getReg regs rTokStart
    setErr regs p eUnexpectedTok

expectWord :: forall r. Array Int -> Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
expectWord cu len regs cw errCode = do
  tk <- getReg regs rTokKind
  ex <- getReg regs rTokExtra
  if tk == tkIdent && ex == cw then nextToken cu len regs
  else do
    p <- getReg regs rTokStart
    setErr regs p errCode

semicolon :: forall r. Array Int -> Int -> STArray r Int -> ST.ST r Unit
semicolon cu len regs = do
  tk <- getReg regs rTokKind
  if tk == tkSemi then nextToken cu len regs
  else if tk == tkEof || tk == tkRBrace then pure unit
  else do
    nl <- getReg regs rHadNl
    if nl /= 0 then pure unit
    else do
      p <- getReg regs rTokStart
      setErr regs p eUnexpectedTok

isAsyncFunctionAhead :: forall r. Array Int -> Int -> STArray r Int -> ST.ST r Boolean
isAsyncFunctionAhead cu len regs = do
  tk0 <- getReg regs rTokKind
  ex0 <- getReg regs rTokExtra
  if tk0 /= tkIdent || ex0 /= cwAsync then pure false
  else do
    snap <- saveLex regs
    nextToken cu len regs
    tk <- getReg regs rTokKind
    nl <- getReg regs rHadNl
    restoreLex regs snap
    pure (tk == tkFunction && nl == 0)

isLetDeclAhead :: forall r. Array Int -> Int -> STArray r Int -> ST.ST r Boolean
isLetDeclAhead cu len regs = do
  tk0 <- getReg regs rTokKind
  ex0 <- getReg regs rTokExtra
  if tk0 /= tkIdent || ex0 /= cwLet then pure false
  else do
    snap <- saveLex regs
    nextToken cu len regs
    tk <- getReg regs rTokKind
    restoreLex regs snap
    pure (tk == tkIdent || tk == tkLBrace || tk == tkLBracket || tk == tkAwait || tk == tkYield)

parseIdent :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Boolean -> ST.ST r Int
parseIdent cu len regs nodes allowKeywords = do
  tk <- getReg regs rTokKind
  s <- getReg regs rTokStart
  e <- getReg regs rTokEnd
  ex <- getReg regs rTokExtra
  let ok = if allowKeywords then isIdentOrKeyword tk else (tk == tkIdent || tk == tkAwait || tk == tkYield)
  if ok then do
    nextToken cu len regs
    let hasEscFlag = if tk == tkIdent && ex == cwEsc then 1 else 0
    let fl = if tk == tkIdent then (hasEscFlag .|. (ex `shl` 4)) else 0
    emitNode regs nodes nkIdentifier s e fl (-1) (-1) (-1) (-1)
  else do
    setErr regs s eExpectedIdent
    pure (-1)

parseStringLiteral :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> ST.ST r Int
parseStringLiteral cu len regs nodes = do
  tk <- getReg regs rTokKind
  s <- getReg regs rTokStart
  e <- getReg regs rTokEnd
  if tk == tkStr then do
    nextToken cu len regs
    emitNode regs nodes nkLiteral s e litString (-1) (-1) (-1) (-1)
  else do
    setErr regs s eExpectedStr
    pure (-1)

parseRegexpAtom :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> ST.ST r Int
parseRegexpAtom cu len regs nodes = do
  rescanRegexp cu len regs
  s <- getReg regs rTokStart
  e <- getReg regs rTokEnd
  slashPos <- getReg regs rTokExtra
  nextToken cu len regs
  emitNode regs nodes nkLiteral s e litRegex slashPos (-1) (-1) (-1)

parseMemberPropName :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> ST.ST r Int
parseMemberPropName cu len regs nodes = do
  tk <- getReg regs rTokKind
  if tk == tkPrivateId then do
    s <- getReg regs rTokStart
    e <- getReg regs rTokEnd
    ex <- getReg regs rTokExtra
    nextToken cu len regs
    emitNode regs nodes nkPrivateIdentifier s e ex (-1) (-1) (-1) (-1)
  else
    parseIdent cu len regs nodes true

-- ============================================================================
-- Level 1: Construct starters (bottom-up!)
-- ============================================================================

startArrowBody :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
startArrowBody cu len regs fStack startPos pStart pLen isAsyncBit allowIn = do
  expect cu len regs tkArrow
  oldFn <- getReg regs rInFn
  oldAsync <- getReg regs rInAsync
  oldGen <- getReg regs rInGen
  setReg regs rInFn (oldFn + 1)
  setReg regs rInAsync isAsyncBit
  setReg regs rInGen 0
  tk <- getReg regs rTokKind
  let isExpr = if tk == tkLBrace then 0 else 1
  let packedFlags = (oldFn `shl` 4) .|. (oldAsync `shl` 3) .|. (oldGen `shl` 2) .|. (isAsyncBit `shl` 1) .|. isExpr
  pushF5 regs fStack startPos pStart pLen packedFlags kArrowBody
  if tk == tkLBrace then goBlock regs
  else goExpr regs lvlAssign allowIn

startFuncParams :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
startFuncParams cu len regs children fStack scratch fStart nk idNode isAsyncBit isGenBit = do
  oldFn <- getReg regs rInFn
  oldAsync <- getReg regs rInAsync
  oldGen <- getReg regs rInGen
  setReg regs rInFn (oldFn + 1)
  setReg regs rInAsync isAsyncBit
  setReg regs rInGen isGenBit
  expect cu len regs tkLParen
  base <- beginList regs
  let packedMeta = (oldFn `shl` 12) .|. (oldAsync `shl` 11) .|. (oldGen `shl` 10) .|. (nk `shl` 2) .|. (isAsyncBit `shl` 1) .|. isGenBit
  tk <- getReg regs rTokKind
  if tk == tkRParen || tk == tkEof then do
    pStart <- commitList regs children scratch base
    pLen <- getReg regs rAux
    expect cu len regs tkRParen
    pushF6 regs fStack fStart idNode packedMeta pStart pLen kFuncBody
    goBlock regs
  else if tk == tkEllipsis then do
    rStart <- getReg regs rTokStart
    nextToken cu len regs
    pushF7 regs fStack fStart idNode packedMeta base rStart 1 kFuncParam
    goBinding regs
  else do
    pStart <- getReg regs rTokStart
    pushF7 regs fStack fStart idNode packedMeta base pStart 0 kFuncParam
    goBinding regs

startFunction :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Boolean -> Boolean -> Int -> ST.ST r Unit
startFunction cu len regs nodes children fStack scratch start isDecl allowAnon isAsyncBit = do
  nextToken cu len regs -- consume 'function'
  isGen <- eat cu len regs tkStar
  let isGenBit = if isGen then 1 else 0
  let nk = if isDecl then 4 else 5 -- nkFunctionDeclaration / nkFunctionExpression
  tk <- getReg regs rTokKind
  if tk == tkIdent || tk == tkAwait || tk == tkYield then do
    idNode <- parseIdent cu len regs nodes false
    startFuncParams cu len regs children fStack scratch start nk idNode isAsyncBit isGenBit
  else if isDecl && not allowAnon then do
    p <- getReg regs rTokStart
    setErr regs p eExpectedFnName
  else
    startFuncParams cu len regs children fStack scratch start nk (-1) isAsyncBit isGenBit

startClassAfterId :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
startClassAfterId cu len regs fStack start isDeclBit idNode = do
  hasExt <- eat cu len regs tkExtends
  if hasExt then do
    pushF4 regs fStack start isDeclBit idNode kClassSuper
    goExpr regs lvlSub 1
  else do
    bodyStart <- getReg regs rTokStart
    expect cu len regs tkLBrace
    base <- beginList regs
    pushF7 regs fStack start isDeclBit idNode (-1) bodyStart base kClassStaticBlock
    setReg regs rMode mdClassElem

startClass :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Boolean -> Boolean -> ST.ST r Unit
startClass cu len regs nodes fStack start isDecl allowAnon = do
  nextToken cu len regs -- consume 'class'
  let isDeclBit = if isDecl then 1 else 0
  tk <- getReg regs rTokKind
  if tk == tkIdent || tk == tkAwait || tk == tkYield then do
    idNode <- parseIdent cu len regs nodes false
    startClassAfterId cu len regs fStack start isDeclBit idNode
  else if isDecl && not allowAnon then do
    p <- getReg regs rTokStart
    setErr regs p eExpectedClsName
  else
    startClassAfterId cu len regs fStack start isDeclBit (-1)

-- Pack (level, allowIn, sawUnary, flagBit) into a single Int so hot workers stay <= 10 args
packPostCtx :: Int -> Int -> Int -> Int -> Int
packPostCtx level allowIn sawUnary flagBit =
  (level `shl` 3) .|. (allowIn `shl` 2) .|. (sawUnary `shl` 1) .|. flagBit

-- Start template literal (opening '`' is current token!) using LIFO `scratch`!
startTemplate :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
startTemplate cu len regs nodes children fStack scratch tagNode startPos ctx = do
  let level = ctx `zshr` 3
  let allowIn = (ctx `zshr` 2) .&. 1
  let sawUnary = (ctx `zshr` 1) .&. 1
  let isTagged = ctx .&. 1
  tStart <- getReg regs rTokStart
  let cStart = tStart + 1
  let res = readTplChunk cu len cStart (isTagged /= 0)
  if res == (-1) then
    setErr regs cStart eUntermTpl
  else if res == (-2) then
    setErr regs cStart eInvalidTplEsc
  else do
    let cEnd = res `zshr` 1
    let isTail = (res .&. 1) /= 0
    if isTail then do
      qNode <- emitNode regs nodes nkTemplateElement cStart cEnd 1 (-1) (-1) (-1) (-1)
      qStart <- getReg regs rChildrenLen
      void (STArray.push qNode children)
      setReg regs rChildrenLen (qStart + 1)
      setReg regs rTokEnd (cEnd + 1)
      setReg regs rPos (cEnd + 1)
      nextToken cu len regs
      tplEnd <- getReg regs rPrevEnd
      tplNode <- emitNode regs nodes nkTemplateLiteral tStart tplEnd 0 qStart 1 0 0
      pushF5 regs fStack startPos level allowIn sawUnary kPostExpr
      if isTagged /= 0 then do
        tagged <- emitNode regs nodes nkTaggedTemplateExpression startPos tplEnd 0 tagNode tplNode (-1) (-1)
        retVal regs tagged
      else
        retVal regs tplNode
    else do
      pushF5 regs fStack startPos level allowIn sawUnary kPostExpr
      qBase <- beginList regs
      qNode <- emitNode regs nodes nkTemplateElement cStart cEnd 0 (-1) (-1) (-1) (-1)
      pushList regs scratch qNode
      setReg regs rTokEnd (cEnd + 2)
      setReg regs rPos (cEnd + 2)
      nextToken cu len regs
      let tagFlag = if isTagged /= 0 then tagNode else (-1)
      pushF6 regs fStack tStart startPos tagFlag qBase 0 kTplExpr
      goExpr regs lvlSeq 1

startArrayNextElem :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> ST.ST r Unit
startArrayNextElem cu len regs nodes children fStack scratch start base = do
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
    n <- emitNode regs nodes nkArrayExpression start end 0 lStart lLen (-1) (-1)
    retVal regs n
  else if tk == tkEllipsis then do
    sStart <- getReg regs rTokStart
    nextToken cu len regs
    pushF5 regs fStack start base 1 sStart kArrayElem
    goExpr regs lvlAssign 1
  else do
    pushF5 regs fStack start base 0 0 kArrayElem
    goExpr regs lvlAssign 1

startCallArg :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
startCallArg cu len regs fStack startPos cur cFlags level allowIn sawUnary base = do
  tk <- getReg regs rTokKind
  if tk == tkEllipsis then do
    sStart <- getReg regs rTokStart
    nextToken cu len regs
    pushF10 regs fStack startPos cur cFlags level allowIn sawUnary base 1 sStart kCallArg
    goExpr regs lvlAssign 1
  else do
    pushF10 regs fStack startPos cur cFlags level allowIn sawUnary base 0 0 kCallArg
    goExpr regs lvlAssign 1

-- ============================================================================
-- Level 2: Non-Recursive Inline Pratt Expression Engine (strictly bottom-up!)
-- ============================================================================

finishPostBinary :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
finishPostBinary cu len regs nodes children fStack scratch cur startPos level allowIn = do
  if level >= lvlBin0 then
    retVal regs cur
  else do
    tk <- getReg regs rTokKind
    if tk == tkQuestion then do
      if cur >= 0 then do
        let coff = cur `shl` 3
        ck <- getNode nodes coff
        cs <- getNode nodes (coff + 1)
        if ck == nkArrowFunctionExpression && cs == startPos then
          retVal regs cur
        else do
          nextToken cu len regs
          pushF5 regs fStack startPos cur level allowIn kCondCons
          goExpr regs lvlAssign 1
      else do
        nextToken cu len regs
        pushF5 regs fStack startPos cur level allowIn kCondCons
        goExpr regs lvlAssign 1
    else do
      nl <- getReg regs rHadNl
      if tk == tkArrow && nl == 0 && cur >= 0 then do
        let coff = cur `shl` 3
        ck <- getNode nodes coff
        cs <- getNode nodes (coff + 1)
        if ck == nkIdentifier && cs == startPos then do
          base <- beginList regs
          pushList regs scratch cur
          pStart <- commitList regs children scratch base
          if level == lvlSeq then
            pushF5 regs fStack startPos level allowIn 0 kPostExpr
          else pure unit
          startArrowBody cu len regs fStack startPos pStart 1 0 allowIn
        else
          retVal regs cur
      else if isAssignOp tk then do
        if tk == tkEq then toAssignable regs nodes children scratch cur else pure unit
        nextToken cu len regs
        pushF6 regs fStack startPos tk cur level allowIn kAssignRhs
        goExpr regs lvlAssign allowIn
      else if level == lvlSeq && tk == tkComma then do
        fStart <- getNode nodes ((cur `shl` 3) + 1)
        base <- beginList regs
        pushList regs scratch cur
        nextToken cu len regs
        pushF4 regs fStack fStart base allowIn kSeqItem
        goExpr regs lvlAssign allowIn
      else
        retVal regs cur

trySimpleAtom :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> Int -> ST.ST r Int
trySimpleAtom cu len regs nodes rightStart = do
  rtk <- getReg regs rTokKind
  if rtk == 1 then do
    rex <- getReg regs rTokExtra
    if rex /= cwAsync then do
      re <- getReg regs rTokEnd
      nextToken cu len regs
      let hasEscFlag = if rex == cwEsc then 1 else 0
      emitNode regs nodes nkIdentifier rightStart re (hasEscFlag .|. (rex `shl` 4)) (-1) (-1) (-1) (-1)
    else pure (-1)
  else if rtk == 3 then do
    re <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral rightStart re litNumber (-1) (-1) (-1) (-1)
  else if rtk == 5 then do
    re <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral rightStart re litString (-1) (-1) (-1) (-1)
  else if rtk == 38 then do
    re <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral rightStart re litTrue (-1) (-1) (-1) (-1)
  else if rtk == 23 then do
    re <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral rightStart re litFalse (-1) (-1) (-1) (-1)
  else if rtk == 32 then do
    re <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkLiteral rightStart re litNull (-1) (-1) (-1) (-1)
  else if rtk == 36 then do
    re <- getReg regs rTokEnd
    nextToken cu len regs
    emitNode regs nodes nkThisExpression rightStart re 0 (-1) (-1) (-1) (-1)
  else pure (-1)

stepBinaryOp :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
stepBinaryOp cu len regs nodes fStack startPos level allowIn minPrec tk = do
  cur <- getReg regs rLoopCur
  let allowInBool = allowIn /= 0
  let prec = binPrec tk allowInBool
  if prec <= minPrec then
    setReg regs rLoopDone 1
  else do
    setReg regs rLoopTmp 0
    if cur >= 0 then do
      let coff = cur `shl` 3
      ck <- getNode nodes coff
      cs <- getNode nodes (coff + 1)
      if ck == nkArrowFunctionExpression && cs == startPos then
        setReg regs rLoopTmp 1
      else pure unit
    else pure unit
    isArr <- getReg regs rLoopTmp
    if isArr /= 0 then
      setReg regs rLoopDone 1
    else do
      if (tk == tkNullish || tk == tkPipePipe || tk == tkAmpAmp) && cur >= 0 then do
        let loff = cur `shl` 3
        lk <- getNode nodes loff
        ls <- getNode nodes (loff + 1)
        if lk == nkLogicalExpression && ls == startPos then do
          lop <- getNode nodes (loff + 3)
          if (tk == tkNullish && (lop == tkPipePipe || lop == tkAmpAmp))
            || ((tk == tkPipePipe || tk == tkAmpAmp) && lop == tkNullish)
          then do
            p <- getReg regs rTokStart
            setErr regs p eNullishMix
          else pure unit
        else pure unit
      else pure unit
      nextToken cu len regs
      rightStart <- getReg regs rTokStart
      let nextMin = if tk == tkStarStar then prec - 1 else prec
      rSimple <- trySimpleAtom cu len regs nodes rightStart
      if rSimple >= 0 then do
        ntk <- getReg regs rTokKind
        let nprec = binPrec ntk allowInBool
        if nprec <= nextMin
          && ntk /= tkDot
          && ntk /= tkLBracket
          && ntk /= tkLParen
          && ntk /= tkQuestionDot
          && ntk /= tkBackQuote
          && ntk /= tkPlusPlus
          && ntk /= tkMinusMinus
        then do
          end <- getReg regs rPrevEnd
          let nk = if isLogicalOp tk then nkLogicalExpression else nkBinaryExpression
          node <- emitNode regs nodes nk startPos end tk cur rSimple (-1) (-1)
          setReg regs rLoopCur node
        else do
          pushF7 regs fStack startPos tk cur rightStart level allowIn kBinRhs
          pushF5 regs fStack rightStart (lvlBin0 + nextMin) allowIn 0 kPostExpr
          retVal regs rSimple
          setReg regs rLoopDone 2
      else do
        pushF7 regs fStack startPos tk cur rightStart level allowIn kBinRhs
        goExpr regs (lvlBin0 + nextMin) allowIn
        setReg regs rLoopDone 2

runPostBinary :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
runPostBinary cu len regs nodes children fStack scratch initCur startPos level allowIn = do
  let minPrec = if level >= lvlBin0 then level - lvlBin0 else 0
  tk0 <- getReg regs rTokKind
  if binPrec tk0 (allowIn /= 0) <= minPrec then
    finishPostBinary cu len regs nodes children fStack scratch initCur startPos level allowIn
  else do
    setReg regs rLoopCur initCur
    setReg regs rLoopDone 0
    ST.while
      ( do
          d <- getReg regs rLoopDone
          ep <- getReg regs rErrPos
          pure (d == 0 && ep < 0)
      )
      ( do
          tk <- getReg regs rTokKind
          stepBinaryOp cu len regs nodes fStack startPos level allowIn minPrec tk
      )
    stDone <- getReg regs rLoopDone
    if stDone == 2 then pure unit
    else do
      cur <- getReg regs rLoopCur
      finishPostBinary cu len regs nodes children fStack scratch cur startPos level allowIn

runPostAfterSub :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> Int -> Int -> ST.ST r Unit
runPostAfterSub cu len regs nodes children fStack scratch cur startPos level allowIn sawUnary = do
  if level >= lvlSub then
    retVal regs cur
  else do
    tk <- getReg regs rTokKind
    nl <- getReg regs rHadNl
    if (tk == tkPlusPlus || tk == tkMinusMinus) && nl == 0 then do
      nextToken cu len regs
      end <- getReg regs rPrevEnd
      upd <- emitNode regs nodes nkUpdateExpression startPos end tk cur (-1) (-1) (-1)
      if sawUnary /= 0 then do
        tkS <- getReg regs rTokKind
        if tkS == tkStarStar then do
          p <- getReg regs rTokStart
          setErr regs p eUnaryBeforeExp
        else if level == lvlUnary then
          retVal regs upd
        else
          runPostBinary cu len regs nodes children fStack scratch upd startPos level allowIn
      else if level == lvlUnary then
        retVal regs upd
      else
        runPostBinary cu len regs nodes children fStack scratch upd startPos level allowIn
    else if sawUnary /= 0 then do
      tkS <- getReg regs rTokKind
      if tkS == tkStarStar then do
        p <- getReg regs rTokStart
        setErr regs p eUnaryBeforeExp
      else if level == lvlUnary then
        retVal regs cur
      else
        runPostBinary cu len regs nodes children fStack scratch cur startPos level allowIn
    else if level == lvlUnary then
      retVal regs cur
    else
      runPostBinary cu len regs nodes children fStack scratch cur startPos level allowIn

stepSubscript :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
stepSubscript cu len regs nodes children fStack scratch startPos ctx tk = do
  let level = ctx `zshr` 3
  let allowIn = (ctx `zshr` 2) .&. 1
  let sawUnary = (ctx `zshr` 1) .&. 1
  let noCalls = level == lvlSubNoCall
  cur <- getReg regs rLoopCur
  case tk of
    60 -> do -- tkDot
      nextToken cu len regs
      prop <- parseMemberPropName cu len regs nodes
      end <- getReg regs rPrevEnd
      node <- emitNode regs nodes nkMemberExpression startPos end 0 cur prop (-1) (-1)
      setReg regs rLoopCur node
    62 -> do -- tkQuestionDot
      setReg regs rLoopFlags 1
      nextToken cu len regs
      tk2 <- getReg regs rTokKind
      if tk2 == tkLBracket then do
        nextToken cu len regs
        let flags = 3 .|. (if noCalls then 4 else 0)
        pushF7 regs fStack startPos cur flags level allowIn sawUnary kSubBracket
        goExpr regs lvlSeq 1
        setReg regs rLoopDone 2
      else if tk2 == tkLParen && not noCalls then do
        nextToken cu len regs
        tkA <- getReg regs rTokKind
        if tkA == tkRParen then do
          nextToken cu len regs
          end <- getReg regs rPrevEnd
          node <- emitNode regs nodes nkCallExpression startPos end callFlagOptional cur 0 0 (-1)
          setReg regs rLoopCur node
        else do
          base <- beginList regs
          let cFlags = 3 .|. (if noCalls then 4 else 0)
          startCallArg cu len regs fStack startPos cur cFlags level allowIn sawUnary base
          setReg regs rLoopDone 2
      else do
        prop <- parseMemberPropName cu len regs nodes
        end <- getReg regs rPrevEnd
        node <- emitNode regs nodes nkMemberExpression startPos end memberFlagOptional cur prop (-1) (-1)
        setReg regs rLoopCur node
    54 -> do -- tkLBracket
      nextToken cu len regs
      opt <- getReg regs rLoopFlags
      let flags = opt .|. (if noCalls then 4 else 0)
      pushF7 regs fStack startPos cur flags level allowIn sawUnary kSubBracket
      goExpr regs lvlSeq 1
      setReg regs rLoopDone 2
    52 -> do -- tkLParen
      if noCalls then
        setReg regs rLoopDone 1
      else do
        opt <- getReg regs rLoopFlags
        setReg regs rLoopTmp 0
        if opt == 0 && cur >= 0 then do
          let coff = cur `shl` 3
          ck <- getNode nodes coff
          cs <- getNode nodes (coff + 1)
          cfl <- getNode nodes (coff + 3)
          if ck == nkIdentifier && cs == startPos && (cfl `zshr` 4) == cwAsync then
            setReg regs rLoopTmp 1
          else pure unit
        else pure unit
        isAsyncCallee <- getReg regs rLoopTmp
        nextToken cu len regs
        tkA <- getReg regs rTokKind
        if tkA == tkRParen then do
          nextToken cu len regs
          tkAfter <- getReg regs rTokKind
          nlAfter <- getReg regs rHadNl
          if isAsyncCallee /= 0 && tkAfter == tkArrow && nlAfter == 0 then do
            if level == lvlSeq then
              pushF5 regs fStack startPos level allowIn sawUnary kPostExpr
            else pure unit
            startArrowBody cu len regs fStack startPos 0 0 1 allowIn
            setReg regs rLoopDone 2
          else do
            end <- getReg regs rPrevEnd
            node <- emitNode regs nodes nkCallExpression startPos end 0 cur 0 0 (-1)
            setReg regs rLoopCur node
        else do
          base <- beginList regs
          let cFlags = opt .|. (if isAsyncCallee /= 0 then 8 else 0)
          startCallArg cu len regs fStack startPos cur cFlags level allowIn sawUnary base
          setReg regs rLoopDone 2
    7 -> do -- tkBackQuote
      opt <- getReg regs rLoopFlags
      if opt /= 0 then do
        setErr regs startPos eTaggedOptChain
        setReg regs rLoopDone 2
      else do
        startTemplate cu len regs nodes children fStack scratch cur startPos (packPostCtx level allowIn sawUnary 1)
        setReg regs rLoopDone 2
    _ ->
      setReg regs rLoopDone 1

runPostExpr :: forall r. Array Int -> Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> STArray r Int -> Int -> Int -> Int -> ST.ST r Unit
runPostExpr cu len regs nodes children fStack scratch initCur startPos ctx = do
  let level = ctx `zshr` 3
  let allowIn = (ctx `zshr` 2) .&. 1
  let sawUnary = (ctx `zshr` 1) .&. 1
  let initOpt = (ctx .&. 1) /= 0
  if initCur < 0 then
    retVal regs initCur
  else do
    tk0 <- getReg regs rTokKind
    if not initOpt && tk0 >= 51 && tk0 <= 58 && tk0 /= 52 && tk0 /= 54 && (tk0 /= 57 || level /= lvlSeq) then
      retVal regs initCur
    else do
      let ioff = initCur `shl` 3
      ik <- getNode nodes ioff
      is_ <- getNode nodes (ioff + 1)
      if ik == nkArrowFunctionExpression && is_ == startPos then do
        if level == lvlSeq then
          runPostBinary cu len regs nodes children fStack scratch initCur startPos level allowIn
        else
          retVal regs initCur
      else do
        let noCalls = level == lvlSubNoCall
        let isSubTok t = t == tkDot || t == tkLBracket || t == tkQuestionDot || t == tkBackQuote || (t == tkLParen && not noCalls)
        if not initOpt && not (isSubTok tk0) then
          runPostAfterSub cu len regs nodes children fStack scratch initCur startPos level allowIn sawUnary
        else do
          setReg regs rLoopCur initCur
          setReg regs rLoopFlags (if initOpt then 1 else 0)
          setReg regs rLoopDone 0
          ST.while
            ( do
                d <- getReg regs rLoopDone
                ep <- getReg regs rErrPos
                pure (d == 0 && ep < 0)
            )
            ( do
                tk <- getReg regs rTokKind
                stepSubscript cu len regs nodes children fStack scratch startPos ctx tk
            )
          stDone <- getReg regs rLoopDone
          if stDone == 2 then pure unit
          else do
            cur <- getReg regs rLoopCur
            opt <- getReg regs rLoopFlags
            if opt /= 0 then do
              cEnd <- getNode nodes ((cur `shl` 3) + 2)
              chain <- emitNode regs nodes nkChainExpression startPos cEnd 0 cur (-1) (-1) (-1)
              runPostAfterSub cu len regs nodes children fStack scratch chain startPos level allowIn sawUnary
            else
              runPostAfterSub cu len regs nodes children fStack scratch cur startPos level allowIn sawUnary
