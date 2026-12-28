module Pygments.Lexers.Python
  ( lexPython
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Partial.Unsafe (unsafePartial)
import Pygments.Engine
  ( StateStack
  , TokenSink
  , at
  , atEnd
  , emitTok
  , isBinDigit
  , isDigit
  , isHexDigit
  , isHorizWhitespace
  , isOctDigit
  , isUnicodeIdentCont
  , isUnicodeIdentStart
  , isUnicodeWhitespace
  , isUnicodeWord
  , newStateStack
  , pack2
  , pack3
  , pack4
  , peekState
  , popState
  , pushState
  , resetState
  )
import Pygments.Token
  ( tidCommentHashbang
  , tidCommentSingle
  , tidError
  , tidKeyword
  , tidKeywordConstant
  , tidKeywordNamespace
  , tidName
  , tidNameBuiltin
  , tidNameBuiltinPseudo
  , tidNameClass
  , tidNameDecorator
  , tidNameException
  , tidNameFunction
  , tidNameFunctionMagic
  , tidNameNamespace
  , tidNameVariableMagic
  , tidNumberBin
  , tidNumberFloat
  , tidNumberHex
  , tidNumberInteger
  , tidNumberOct
  , tidOperator
  , tidOperatorWord
  , tidPunctuation
  , tidStringAffix
  , tidStringDoc
  , tidStringDouble
  , tidStringEscape
  , tidStringInterpol
  , tidStringSingle
  , tidText
  , tidWhitespace
  )

-- State IDs
stRoot :: Int
stRoot = 0

stFuncName :: Int
stFuncName = 1

stClassName :: Int
stClassName = 2

stImport :: Int
stImport = 3

stFromImport :: Int
stFromImport = 4

stSoftKwInner :: Int
stSoftKwInner = 5

stExprFStr :: Int
stExprFStr = 6

stExprFStrInner :: Int
stExprFStrInner = 7

-- String states: 16 + isDouble + isTriple*2 + isFStr*4 + escMode*8
-- escMode: 0=none(r/rb), 1=rf, 2=bytes, 3=string, 4=fstring
mkStrState :: Int -> Int -> Int -> Int -> Int
mkStrState isDbl isTrp isF esc = 16 + isDbl + isTrp * 2 + isF * 4 + esc * 8

-- | Exact Pygments 2.21.1 PythonLexer over unboxed code-unit array.
lexPython :: forall r. TokenSink r -> ST r Unit
lexPython sink = do
  let len = Array.length sink.codes
  lexPythonRange sink 0 len

lexPythonRange :: forall r. TokenSink r -> Int -> Int -> ST r Unit
lexPythonRange sink startOff endOff = do
  stack <- newStateStack stRoot
  posRef <- STRef.new startOff
  ST.while ((\p -> p < endOff) <$> STRef.read posRef) do
    pos <- STRef.read posRef
    st <- peekState stack
    nextPos <-
      if st == stRoot then stepRoot sink stack pos startOff endOff
      else if st >= 16 then stepString sink stack st pos endOff
      else if st == stExprFStr then stepExprFStr sink stack pos endOff
      else if st == stExprFStrInner then stepExprFStrInner sink stack pos endOff
      else if st == stImport then stepImport sink stack pos endOff
      else if st == stFromImport then stepFromImport sink stack pos endOff
      else if st == stFuncName then stepFuncName sink stack pos endOff
      else if st == stClassName then stepClassName sink stack pos endOff
      else stepSoftKwInner sink stack pos endOff
    void (STRef.write nextPos posRef)

-- ---------------------------------------------------------------------------
-- State: root
-- ---------------------------------------------------------------------------

stepRoot :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> ST r Int
stepRoot sink stack pos startOff endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x0A then do
    emitTok sink tidWhitespace pos (pos + 1)
    pure (pos + 1)
  else do
    let atBol = pos == startOff || at codes (pos - 1) endOff == 0x0A
    docRes <- if atBol then tryDocstring sink pos endOff else pure (-1)
    if docRes >= 0 then pure docRes
    else if c == 0x23 then do
      let endPos = scanToNl codes (pos + 1) endOff
      if pos == startOff && atEnd codes (pos + 1) endOff == 0x21 && atEnd codes (pos + 2) endOff > 0 && atEnd codes (pos + 2) endOff /= 0x0A then
        emitTok sink tidCommentHashbang pos endPos
      else
        emitTok sink tidCommentSingle pos endPos
      pure endPos
    else if c == 0x5C then do
      if atEnd codes (pos + 1) endOff == 0x0A then do
        emitTok sink tidText pos (pos + 2)
        pure (pos + 2)
      else do
        emitTok sink tidText pos (pos + 1)
        pure (pos + 1)
    else if atBol && (c == 0x20 || c == 0x09) then do
      skRes <- trySoftKeyword sink stack pos endOff
      if skRes >= 0 then pure skRes
      else do
        let endPos = scanHorizWs codes (pos + 1) endOff
        emitTok sink tidText pos endPos
        pure endPos
    else if isUnicodeIdentStart c then do
      skRes <- if atBol && (c == 0x6D || c == 0x63) then trySoftKeyword sink stack pos endOff else pure (-1)
      if skRes >= 0 then pure skRes
      else stepRootIdent sink stack pos atBol endOff
    else
      stepExprNonIdent sink stack pos endOff

stepRootIdent :: forall r. TokenSink r -> StateStack r -> Int -> Boolean -> Int -> ST r Int
stepRootIdent sink stack pos atBol endOff = do
  let codes = sink.codes
  let c0 = unsafePartial (Array.unsafeIndex codes pos)
  let wordEnd = scanIdentCont codes (pos + 1) endOff
  let wlen = wordEnd - pos
  let kwTok = matchRootKeyword codes pos wlen
  if kwTok /= 0 then do
    if kwTok == tidKeyword && wlen == 5 && c0 == 0x79 then do -- 'yield' -> check 'yield from\b'
      if wordEnd + 5 <= endOff then
        if unsafePartial (Array.unsafeIndex codes wordEnd) == 0x20
          && pack4 codes (wordEnd + 1) == 215791597 -- "from"
          && not (isUnicodeWord (atEnd codes (wordEnd + 5) endOff))
        then do
          emitTok sink tidKeyword pos (wordEnd + 5)
          pure (wordEnd + 5)
        else do
          emitTok sink tidKeyword pos wordEnd
          pure wordEnd
      else do
        emitTok sink tidKeyword pos wordEnd
        pure wordEnd
    else do
      emitTok sink kwTok pos wordEnd
      pure wordEnd
  else do
    declRes <-
      case wlen of
        3 ->
          if c0 == 0x64 && pack3 codes pos == 1651430 then -- 'def'
            tryDeclKeyword sink stack pos wordEnd tidKeyword stFuncName endOff
          else pure (-1)
        4 ->
          if c0 == 0x66 && pack4 codes pos == 215791597 then -- 'from'
            tryDeclKeyword sink stack pos wordEnd tidKeywordNamespace stFromImport endOff
          else if atBol && c0 == 0x6C && isLazyWord codes pos then -- 'lazy'
            tryLazyImport sink stack pos wordEnd endOff
          else pure (-1)
        5 ->
          if c0 == 0x63 && pack4 codes pos == 209400051 && unsafePartial (Array.unsafeIndex codes (pos + 4)) == 0x73 then -- 'class'
            tryDeclKeyword sink stack pos wordEnd tidKeyword stClassName endOff
          else pure (-1)
        6 ->
          if c0 == 0x69 && pack4 codes pos == 222001263 && pack2 codes (pos + 4) == 14708 then -- 'import'
            tryDeclKeyword sink stack pos wordEnd tidKeywordNamespace stImport endOff
          else pure (-1)
        _ -> pure (-1)
    if declRes >= 0 then pure declRes
    else stepExprIdentAlreadyScanned sink stack pos wordEnd wlen c0 false endOff

isLazyWord :: Array Int -> Int -> Boolean
isLazyWord codes pos =
  unsafePartial (Array.unsafeIndex codes pos) == 0x6C
    && unsafePartial (Array.unsafeIndex codes (pos + 1)) == 0x61
    && unsafePartial (Array.unsafeIndex codes (pos + 2)) == 0x7A
    && unsafePartial (Array.unsafeIndex codes (pos + 3)) == 0x79

tryDeclKeyword :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> Int -> Int -> ST r Int
tryDeclKeyword sink stack pos wordEnd kwTok nextState endOff = do
  let wsEnd = scanPySpaceOrEscSpace sink.codes wordEnd endOff
  if wsEnd > wordEnd then do
    emitTok sink kwTok pos wordEnd
    emitTok sink tidWhitespace wordEnd wsEnd
    pushState stack nextState
    pure wsEnd
  else pure (-1)

tryLazyImport :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> ST r Int
tryLazyImport sink stack pos wordEnd endOff = do
  let codes = sink.codes
  let ws1 = scanPySpaceOrEscSpace codes wordEnd endOff
  if ws1 <= wordEnd then pure (-1)
  else do
    fromHit <-
      if ws1 + 4 <= endOff then
        if pack4 codes ws1 == 215791597 then do -- 'from'
          let ws2 = scanPySpaceOrEscSpace codes (ws1 + 4) endOff
          if ws2 > ws1 + 4 then do
            emitTok sink tidKeywordNamespace pos wordEnd
            emitTok sink tidWhitespace wordEnd ws1
            emitTok sink tidKeywordNamespace ws1 (ws1 + 4)
            emitTok sink tidWhitespace (ws1 + 4) ws2
            pushState stack stFromImport
            pure ws2
          else pure (-1)
        else pure (-1)
      else pure (-1)
    if fromHit >= 0 then pure fromHit
    else if ws1 + 6 <= endOff then
      if pack4 codes ws1 == 222001263 && pack2 codes (ws1 + 4) == 14708 then do -- 'import'
        let ws2 = scanPySpaceOrEscSpace codes (ws1 + 6) endOff
        if ws2 > ws1 + 6 then do
          emitTok sink tidKeywordNamespace pos wordEnd
          emitTok sink tidWhitespace wordEnd ws1
          emitTok sink tidKeywordNamespace ws1 (ws1 + 6)
          emitTok sink tidWhitespace (ws1 + 6) ws2
          pushState stack stImport
          pure ws2
        else pure (-1)
      else pure (-1)
    else pure (-1)

-- | Match (?:\s|\\\s)+
scanPySpaceOrEscSpace :: Array Int -> Int -> Int -> Int
scanPySpaceOrEscSpace codes start endOff = ST.run do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < endOff then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isUnicodeWhitespace c then
        void (STRef.write (i + 1) iRef)
      else if c == 0x5C && isUnicodeWhitespace (atEnd codes (i + 1) endOff) then
        void (STRef.write (i + 2) iRef)
      else
        void (STRef.write true doneRef)
    else
      void (STRef.write true doneRef)
  STRef.read iRef

-- | Start-of-line docstring: ^([^\S\n]*)([rRuUbB]{,2})("""[\s\S]*?""" | '''[\s\S]*?''')
tryDocstring :: forall r. TokenSink r -> Int -> Int -> ST r Int
tryDocstring sink pos endOff = do
  let codes = sink.codes
  let wsEnd = scanHorizWs codes pos endOff
  let
    affEnd =
      if isDocAffix (atEnd codes wsEnd endOff) then
        if isDocAffix (atEnd codes (wsEnd + 1) endOff) then wsEnd + 2 else wsEnd + 1
      else wsEnd
  if affEnd + 3 <= endOff then do
    let q = unsafePartial (Array.unsafeIndex codes affEnd)
    if (q == 0x22 || q == 0x27)
      && unsafePartial (Array.unsafeIndex codes (affEnd + 1)) == q
      && unsafePartial (Array.unsafeIndex codes (affEnd + 2)) == q
    then do
      let closePos = findTripleQuote codes (affEnd + 3) endOff q
      if closePos >= 0 then do
        if wsEnd > pos then emitTok sink tidWhitespace pos wsEnd else pure unit
        if affEnd > wsEnd then emitTok sink tidStringAffix wsEnd affEnd else pure unit
        emitTok sink tidStringDoc affEnd (closePos + 3)
        pure (closePos + 3)
      else pure (-1)
    else pure (-1)
  else pure (-1)

isDocAffix :: Int -> Boolean
isDocAffix c = c == 0x72 || c == 0x52 || c == 0x75 || c == 0x55 || c == 0x62 || c == 0x42

findTripleQuote :: Array Int -> Int -> Int -> Int -> Int
findTripleQuote codes start endOff q = ST.run do
  let limit = endOff - 2
  iRef <- STRef.new start
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < limit) <$> STRef.read iRef) do
    i <- STRef.read iRef
    if unsafePartial (Array.unsafeIndex codes i) == q
      && unsafePartial (Array.unsafeIndex codes (i + 1)) == q
      && unsafePartial (Array.unsafeIndex codes (i + 2)) == q
    then do
      _ <- STRef.write i resRef
      void (STRef.write limit iRef)
    else
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

-- | Soft keywords rule at start of line:
-- | (^[ \t]*)(match|case)\b(?![ \t]*(?:[:,;=^&|@~)\]}]|(?:<lower kwlist>)\b))
trySoftKeyword :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
trySoftKeyword sink stack pos endOff = do
  let codes = sink.codes
  let spEnd = scanSpaceTab codes pos endOff
  let
    kwEnd =
      if spEnd + 5 <= endOff then
        if unsafePartial (Array.unsafeIndex codes spEnd) == 0x6D
          && unsafePartial (Array.unsafeIndex codes (spEnd + 1)) == 0x61
          && unsafePartial (Array.unsafeIndex codes (spEnd + 2)) == 0x74
          && unsafePartial (Array.unsafeIndex codes (spEnd + 3)) == 0x63
          && unsafePartial (Array.unsafeIndex codes (spEnd + 4)) == 0x68
          && not (isUnicodeWord (atEnd codes (spEnd + 5) endOff))
        then spEnd + 5
        else if pack4 codes spEnd == 209222117 && not (isUnicodeWord (atEnd codes (spEnd + 4) endOff)) then spEnd + 4
        else -1
      else if spEnd + 4 <= endOff then
        if pack4 codes spEnd == 209222117 && not (isUnicodeWord (atEnd codes (spEnd + 4) endOff)) then spEnd + 4
        else -1
      else -1
  if kwEnd < 0 then pure (-1)
  else do
    let afterSp = scanSpaceTab codes kwEnd endOff
    let nc = atEnd codes afterSp endOff
    let
      blocked =
        if nc < 0 then false
        else if isSoftKwBlockedChar nc then true
        else if nc >= 0x61 && nc <= 0x7A then
          let nEnd = scanIdentCont codes (afterSp + 1) endOff
          in isLowerPyKeyword codes afterSp (nEnd - afterSp) nc
        else false
    if blocked then pure (-1)
    else do
      if spEnd > pos then emitTok sink tidText pos spEnd else pure unit
      emitTok sink tidKeyword spEnd kwEnd
      pushState stack stSoftKwInner
      pure kwEnd

isSoftKwBlockedChar :: Int -> Boolean
isSoftKwBlockedChar c =
  c == 0x3A || c == 0x2C || c == 0x3B || c == 0x3D || c == 0x5E
    || c == 0x26 || c == 0x7C || c == 0x40 || c == 0x7E
    || c == 0x29 || c == 0x5D || c == 0x7D

scanSpaceTab :: Array Int -> Int -> Int -> Int
scanSpaceTab codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && (let c = atEnd codes i endOff in c == 0x20 || c == 0x09)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

-- | State `soft-keywords-inner`:
-- | (\s+)([^\n_]*)(_\b) -> bygroups(Whitespace, using(this), Keyword)
-- | default('#pop')
stepSoftKwInner :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepSoftKwInner sink stack pos endOff = do
  let codes = sink.codes
  let wsEnd = scanAllWs codes pos endOff
  if wsEnd > pos then do
    let usPos = findFirstUnderscoreOnLine codes wsEnd endOff
    if usPos >= 0 && not (isUnicodeWord (atEnd codes (usPos + 1) endOff)) then do
      emitTok sink tidWhitespace pos wsEnd
      if usPos > wsEnd then lexPythonRange sink wsEnd usPos else pure unit
      emitTok sink tidKeyword usPos (usPos + 1)
      pure (usPos + 1)
    else do
      popState stack
      pure pos
  else do
    popState stack
    pure pos

findFirstUnderscoreOnLine :: Array Int -> Int -> Int -> Int
findFirstUnderscoreOnLine codes start endOff = ST.run do
  iRef <- STRef.new start
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < endOff) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x0A then
      void (STRef.write endOff iRef)
    else if c == 0x5F then do
      _ <- STRef.write i resRef
      void (STRef.write endOff iRef)
    else
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

-- ---------------------------------------------------------------------------
-- States: funcname, classname, import, fromimport
-- ---------------------------------------------------------------------------

stepFuncName :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepFuncName sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if isUnicodeIdentStart c then do
    let wordEnd = scanIdentCont codes (pos + 1) endOff
    let wlen = wordEnd - pos
    let
      isMagic =
        if c == 0x5F && wlen >= 6 && wlen <= 17 then
          unsafePartial (Array.unsafeIndex codes (pos + 1)) == 0x5F
            && unsafePartial (Array.unsafeIndex codes (wordEnd - 1)) == 0x5F
            && unsafePartial (Array.unsafeIndex codes (wordEnd - 2)) == 0x5F
            && matchMagicName codes pos wlen == tidNameFunctionMagic
        else false
    if isMagic then do
      emitTok sink tidNameFunctionMagic pos wordEnd
      pure wordEnd
    else do
      emitTok sink tidNameFunction pos wordEnd
      popState stack
      pure wordEnd
  else do
    popState stack
    pure pos

stepClassName :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepClassName sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if isUnicodeIdentStart c then do
    let wordEnd = scanIdentCont codes (pos + 1) endOff
    emitTok sink tidNameClass pos wordEnd
    popState stack
    pure wordEnd
  else if c == 0x0A then do
    resetState stack
    emitTok sink tidWhitespace pos (pos + 1)
    pure (pos + 1)
  else do
    emitTok sink tidError pos (pos + 1)
    pure (pos + 1)

stepImport :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepImport sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x2E then do
    emitTok sink tidNameNamespace pos (pos + 1)
    pure (pos + 1)
  else if isUnicodeIdentStart c then do
    let wordEnd = scanIdentCont codes (pos + 1) endOff
    emitTok sink tidNameNamespace pos wordEnd
    pure wordEnd
  else if c == 0x2C then do
    let ws2 = scanAllWs codes (pos + 1) endOff
    emitTok sink tidOperator pos (pos + 1)
    if ws2 > pos + 1 then emitTok sink tidWhitespace (pos + 1) ws2 else pure unit
    pure ws2
  else if isUnicodeWhitespace c then do
    let ws1 = scanAllWs codes (pos + 1) endOff
    let
      isAs =
        if ws1 + 2 < endOff then
          unsafePartial (Array.unsafeIndex codes ws1) == 0x61
            && unsafePartial (Array.unsafeIndex codes (ws1 + 1)) == 0x73
            && isUnicodeWhitespace (unsafePartial (Array.unsafeIndex codes (ws1 + 2)))
        else false
    if isAs then do
      let ws2 = scanAllWs codes (ws1 + 3) endOff
      emitTok sink tidWhitespace pos ws1
      emitTok sink tidKeyword ws1 (ws1 + 2)
      emitTok sink tidWhitespace (ws1 + 2) ws2
      pure ws2
    else if atEnd codes ws1 endOff == 0x2C then do
      let ws2 = scanAllWs codes (ws1 + 1) endOff
      emitTok sink tidWhitespace pos ws1
      emitTok sink tidOperator ws1 (ws1 + 1)
      if ws2 > ws1 + 1 then emitTok sink tidWhitespace (ws1 + 1) ws2 else pure unit
      pure ws2
    else do
      popState stack
      pure pos
  else do
    popState stack
    pure pos

stepFromImport :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepFromImport sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x2E then do
    emitTok sink tidNameNamespace pos (pos + 1)
    pure (pos + 1)
  else if isUnicodeWhitespace c then do
    let ws1 = scanAllWs codes (pos + 1) endOff
    let
      isImp =
        if ws1 + 6 <= endOff then
          pack4 codes ws1 == 222001263
            && pack2 codes (ws1 + 4) == 14708
            && not (isUnicodeWord (atEnd codes (ws1 + 6) endOff))
        else false
    if isImp then do
      emitTok sink tidWhitespace pos ws1
      emitTok sink tidKeywordNamespace ws1 (ws1 + 6)
      popState stack
      pure (ws1 + 6)
    else do
      popState stack
      pure pos
  else if isUnicodeIdentStart c then do
    let wordEnd = scanIdentCont codes (pos + 1) endOff
    let isNone = if wordEnd - pos == 4 then pack4 codes pos == 165410661 else false
    if isNone then do
      emitTok sink tidKeywordConstant pos wordEnd
      popState stack
      pure wordEnd
    else do
      emitTok sink tidNameNamespace pos wordEnd
      pure wordEnd
  else do
    popState stack
    pure pos

-- ---------------------------------------------------------------------------
-- States: expr-inside-fstring & expr-inside-fstring-inner
-- ---------------------------------------------------------------------------

stepExprFStr :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepExprFStr sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x7B || c == 0x28 || c == 0x5B then do
    emitTok sink tidPunctuation pos (pos + 1)
    pushState stack stExprFStrInner
    pure (pos + 1)
  else do
    let closeEnd = matchFStrClose codes pos endOff
    if closeEnd >= 0 then do
      emitTok sink tidStringInterpol pos closeEnd
      popState stack
      pure closeEnd
    else if isUnicodeWhitespace c then do
      let wsEnd = scanAllWs codes (pos + 1) endOff
      emitTok sink tidWhitespace pos wsEnd
      pure wsEnd
    else
      stepExpr sink stack pos endOff

stepExprFStrInner :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepExprFStrInner sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x7B || c == 0x28 || c == 0x5B then do
    emitTok sink tidPunctuation pos (pos + 1)
    pushState stack stExprFStrInner
    pure (pos + 1)
  else if c == 0x5D || c == 0x29 || c == 0x7D then do
    emitTok sink tidPunctuation pos (pos + 1)
    popState stack
    pure (pos + 1)
  else if isUnicodeWhitespace c then do
    let wsEnd = scanAllWs codes (pos + 1) endOff
    emitTok sink tidWhitespace pos wsEnd
    pure wsEnd
  else
    stepExpr sink stack pos endOff

matchFStrClose :: Array Int -> Int -> Int -> Int
matchFStrClose codes pos endOff =
  let
    p1 =
      if atEnd codes pos endOff == 0x3D then scanAllWs codes (pos + 1) endOff
      else pos
    p2 =
      if atEnd codes p1 endOff == 0x21 then
        let conv = atEnd codes (p1 + 1) endOff
        in if conv == 0x73 || conv == 0x72 || conv == 0x61 || conv == 0x66 then p1 + 2 else p1
      else p1
    endC = atEnd codes p2 endOff
  in
    if endC == 0x7D || endC == 0x3A then p2 + 1 else -1

-- ---------------------------------------------------------------------------
-- Shared `expr` rules
-- ---------------------------------------------------------------------------

stepExpr :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepExpr sink stack pos endOff = do
  let c = unsafePartial (Array.unsafeIndex sink.codes pos)
  if isUnicodeIdentStart c then do
    let wordEnd = scanIdentCont sink.codes (pos + 1) endOff
    stepExprIdentAlreadyScanned sink stack pos wordEnd (wordEnd - pos) c true endOff
  else
    stepExprNonIdent sink stack pos endOff

stepExprNonIdent :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepExprNonIdent sink stack pos endOff = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x22 || c == 0x27 then
    enterString sink stack pos pos c 0 3 endOff
  else if isHorizWhitespace c then do
    let endPos = scanHorizWs codes (pos + 1) endOff
    emitTok sink tidText pos endPos
    pure endPos
  else if isDigit c then
    stepNumber sink pos endOff
  else if c == 0x2E && isDigit (atEnd codes (pos + 1) endOff) then
    stepNumber sink pos endOff
  else if isPyOpStart c then do
    let c1 = atEnd codes (pos + 1) endOff
    let
      opLen =
        if (c == 0x21 && c1 == 0x3D)
          || (c == 0x3D && c1 == 0x3D)
          || (c == 0x3C && c1 == 0x3C)
          || (c == 0x3E && c1 == 0x3E)
          || (c == 0x3A && c1 == 0x3D)
        then 2
        else if c == 0x21 || c == 0x3A then 0
        else 1
    if opLen > 0 then do
      emitTok sink tidOperator pos (pos + opLen)
      pure (pos + opLen)
    else if c == 0x3A then do
      emitTok sink tidPunctuation pos (pos + 1)
      pure (pos + 1)
    else do
      emitTok sink tidError pos (pos + 1)
      pure (pos + 1)
  else if isPyPunct c then do
    emitTok sink tidPunctuation pos (pos + 1)
    pure (pos + 1)
  else if c == 0x40 then do
    if isUnicodeIdentStart (atEnd codes (pos + 1) endOff) then do
      let endPos = scanIdentCont codes (pos + 2) endOff
      emitTok sink tidNameDecorator pos endPos
      pure endPos
    else do
      emitTok sink tidOperator pos (pos + 1)
      pure (pos + 1)
  else if c == 0x0A then do
    resetState stack
    emitTok sink tidWhitespace pos (pos + 1)
    pure (pos + 1)
  else do
    emitTok sink tidError pos (pos + 1)
    pure (pos + 1)

isPyOpStart :: Int -> Boolean
isPyOpStart c =
  c == 0x21 || c == 0x3D || c == 0x3C || c == 0x3E || c == 0x3A
    || c == 0x2D || c == 0x7E || c == 0x2B || c == 0x2F || c == 0x2A
    || c == 0x25 || c == 0x26 || c == 0x5E || c == 0x7C || c == 0x2E

isPyPunct :: Int -> Boolean
isPyPunct c =
  c == 0x5B || c == 0x5D || c == 0x7B || c == 0x7D
    || c == 0x3A || c == 0x28 || c == 0x29 || c == 0x2C || c == 0x3B

stepExprIdentAlreadyScanned :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> Int -> Boolean -> Int -> ST r Int
stepExprIdentAlreadyScanned sink stack pos wordEnd wlen c0 checkExprKw endOff = do
  let codes = sink.codes
  -- 1. Check string affix followed immediately by quote (' or ")
  let qc = if wlen <= 2 then atEnd codes wordEnd endOff else -1
  strRes <-
    if qc == 0x22 || qc == 0x27 then tryAffixString sink stack pos wordEnd wlen c0 qc endOff
    else pure (-1)
  if strRes >= 0 then pure strRes
  else if isOperatorWord codes pos wlen c0 then do
    emitTok sink tidOperatorWord pos wordEnd
    pure wordEnd
  else do
    exprKwRes <-
      if checkExprKw then tryExprKeyword sink pos wordEnd wlen c0 endOff
      else pure (-1)
    if exprKwRes >= 0 then pure exprKwRes
    else do
      let afterDot = at codes (pos - 1) endOff == 0x2E
      let
        bTok =
          if afterDot then 0
          else if c0 >= 0x41 && c0 <= 0x5A then
            if wlen >= 7 && wlen <= 25 then matchBuiltinUpper codes pos wlen else 0
          else
            if wlen >= 2 && wlen <= 12 then matchBuiltinLower codes pos wlen else 0
      if bTok /= 0 then do
        emitTok sink bTok pos wordEnd
        pure wordEnd
      else if c0 == 0x5F && wlen >= 6 && wlen <= 17 then do
        let
          mTok =
            if unsafePartial (Array.unsafeIndex codes (pos + 1)) == 0x5F
              && unsafePartial (Array.unsafeIndex codes (wordEnd - 1)) == 0x5F
              && unsafePartial (Array.unsafeIndex codes (wordEnd - 2)) == 0x5F
            then matchMagicName codes pos wlen
            else 0
        emitTok sink (if mTok /= 0 then mTok else tidName) pos wordEnd
        pure wordEnd
      else do
        emitTok sink tidName pos wordEnd
        pure wordEnd

tryAffixString :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> Int -> Int -> Int -> ST r Int
tryAffixString sink stack pos wordEnd wlen c0 qc endOff =
  let l0 = toLowerAscii c0
  in
    if wlen == 1 then
      if l0 == 0x66 || l0 == 0x74 then enterString sink stack pos wordEnd qc 1 4 endOff
      else if l0 == 0x72 then enterString sink stack pos wordEnd qc 0 0 endOff
      else if l0 == 0x75 then enterString sink stack pos wordEnd qc 0 3 endOff
      else if l0 == 0x62 then enterString sink stack pos wordEnd qc 0 2 endOff
      else pure (-1)
    else
      let l1 = toLowerAscii (unsafePartial (Array.unsafeIndex sink.codes (pos + 1)))
      in
        if (l0 == 0x72 && (l1 == 0x66 || l1 == 0x74)) || ((l0 == 0x66 || l0 == 0x74) && l1 == 0x72) then
          enterString sink stack pos wordEnd qc 1 1 endOff
        else if (l0 == 0x72 && l1 == 0x62) || (l0 == 0x62 && l1 == 0x72) then
          enterString sink stack pos wordEnd qc 0 0 endOff
        else pure (-1)

enterString :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> Int -> Int -> Int -> ST r Int
enterString sink stack affixStart quotePos qc isF escMode endOff = do
  let codes = sink.codes
  let isDbl = if qc == 0x22 then 1 else 0
  let tokId = if qc == 0x22 then tidStringDouble else tidStringSingle
  let isTrp = if atEnd codes (quotePos + 1) endOff == qc && atEnd codes (quotePos + 2) endOff == qc then 1 else 0
  let qLen = if isTrp == 1 then 3 else 1
  if quotePos > affixStart then emitTok sink tidStringAffix affixStart quotePos else pure unit
  emitTok sink tokId quotePos (quotePos + qLen)
  pushState stack (mkStrState isDbl isTrp isF escMode)
  pure (quotePos + qLen)

-- ---------------------------------------------------------------------------
-- Numbers
-- ---------------------------------------------------------------------------

stepNumber :: forall r. TokenSink r -> Int -> Int -> ST r Int
stepNumber sink pos endOff = do
  let codes = sink.codes
  let c0 = unsafePartial (Array.unsafeIndex codes pos)
  if c0 == 0x2E then do
    let p1 = scanPyDigits codes (pos + 1) endOff
    let p2 = scanPyExp codes p1 endOff
    emitTok sink tidNumberFloat pos p2
    pure p2
  else do
    let intEnd = scanPyDigits codes pos endOff
    let nc = atEnd codes intEnd endOff
    if nc == 0x2E then do
      let afterDot = intEnd + 1
      let fracEnd = if isDigit (atEnd codes afterDot endOff) then scanPyDigits codes afterDot endOff else afterDot
      let expEnd = scanPyExp codes fracEnd endOff
      emitTok sink tidNumberFloat pos expEnd
      pure expEnd
    else if nc == 0x65 || nc == 0x45 then do
      let expEnd = scanPyExp codes intEnd endOff
      if expEnd > intEnd then do
        let finEnd = if atEnd codes expEnd endOff == 0x6A then expEnd + 1 else expEnd
        emitTok sink tidNumberFloat pos finEnd
        pure finEnd
      else do
        emitTok sink tidNumberInteger pos intEnd
        pure intEnd
    else if c0 == 0x30 && intEnd == pos + 1 then
      if nc == 0x6F || nc == 0x4F then do
        let oEnd = scanPyRadixOct codes (pos + 2) endOff
        if oEnd > pos + 2 then do
          emitTok sink tidNumberOct pos oEnd
          pure oEnd
        else do
          emitTok sink tidNumberInteger pos intEnd
          pure intEnd
      else if nc == 0x62 || nc == 0x42 then do
        let bEnd = scanPyRadixBin codes (pos + 2) endOff
        if bEnd > pos + 2 then do
          emitTok sink tidNumberBin pos bEnd
          pure bEnd
        else do
          emitTok sink tidNumberInteger pos intEnd
          pure intEnd
      else if nc == 0x78 || nc == 0x58 then do
        let hEnd = scanPyRadixHex codes (pos + 2) endOff
        if hEnd > pos + 2 then do
          emitTok sink tidNumberHex pos hEnd
          pure hEnd
        else do
          emitTok sink tidNumberInteger pos intEnd
          pure intEnd
      else do
        emitTok sink tidNumberInteger pos intEnd
        pure intEnd
    else do
      emitTok sink tidNumberInteger pos intEnd
      pure intEnd

scanPyDigits :: Array Int -> Int -> Int -> Int
scanPyDigits codes start endOff = ST.run do
  iRef <- STRef.new (start + 1)
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < endOff then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isDigit c then
        void (STRef.write (i + 1) iRef)
      else if c == 0x5F && isDigit (atEnd codes (i + 1) endOff) then
        void (STRef.write (i + 2) iRef)
      else
        void (STRef.write true doneRef)
    else
      void (STRef.write true doneRef)
  STRef.read iRef

scanPyExp :: Array Int -> Int -> Int -> Int
scanPyExp codes pos endOff =
  let c = atEnd codes pos endOff
  in
    if c == 0x65 || c == 0x45 then
      let
        s = atEnd codes (pos + 1) endOff
        p1 = if s == 0x2B || s == 0x2D then pos + 2 else pos + 1
      in
        if isDigit (atEnd codes p1 endOff) then scanPyDigits codes p1 endOff
        else pos
    else pos

scanPyRadixOct :: Array Int -> Int -> Int -> Int
scanPyRadixOct codes start endOff = ST.run do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < endOff then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isOctDigit c then void (STRef.write (i + 1) iRef)
      else if c == 0x5F && isOctDigit (atEnd codes (i + 1) endOff) then void (STRef.write (i + 2) iRef)
      else void (STRef.write true doneRef)
    else void (STRef.write true doneRef)
  STRef.read iRef

scanPyRadixBin :: Array Int -> Int -> Int -> Int
scanPyRadixBin codes start endOff = ST.run do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < endOff then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isBinDigit c then void (STRef.write (i + 1) iRef)
      else if c == 0x5F && isBinDigit (atEnd codes (i + 1) endOff) then void (STRef.write (i + 2) iRef)
      else void (STRef.write true doneRef)
    else void (STRef.write true doneRef)
  STRef.read iRef

scanPyRadixHex :: Array Int -> Int -> Int -> Int
scanPyRadixHex codes start endOff = ST.run do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < endOff then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isHexDigit c then void (STRef.write (i + 1) iRef)
      else if c == 0x5F && isHexDigit (atEnd codes (i + 1) endOff) then void (STRef.write (i + 2) iRef)
      else void (STRef.write true doneRef)
    else void (STRef.write true doneRef)
  STRef.read iRef

-- ---------------------------------------------------------------------------
-- String states (all 20 Pygments string/f-string/bytes/raw/triple combinations)
-- ---------------------------------------------------------------------------

stepString :: forall r. TokenSink r -> StateStack r -> Int -> Int -> Int -> ST r Int
stepString sink stack st pos endOff = do
  let codes = sink.codes
  let flags = st - 16
  let isDbl = flags `mod` 2
  let isTrp = (flags / 2) `mod` 2
  let isF = (flags / 4) `mod` 2
  let escMode = flags / 8
  let q = if isDbl == 1 then 0x22 else 0x27
  let ttype = if isDbl == 1 then tidStringDouble else tidStringSingle
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if (escMode == 1 || escMode == 4) && (c == 0x7B || c == 0x7D) && atEnd codes (pos + 1) endOff == c then do
    emitTok sink tidStringEscape pos (pos + 2)
    pure (pos + 2)
  else if c == 0x5C && escMode >= 2 then do
    let escEnd = matchPyEscape codes pos endOff (escMode >= 3)
    if escEnd > pos then do
      emitTok sink tidStringEscape pos escEnd
      pure escEnd
    else if isTrp == 0 then do
      let c1 = atEnd codes (pos + 1) endOff
      if c1 == 0x5C || c1 == q || c1 == 0x0A then do
        emitTok sink tidStringEscape pos (pos + 2)
        pure (pos + 2)
      else do
        emitTok sink ttype pos (pos + 1)
        pure (pos + 1)
    else do
      emitTok sink ttype pos (pos + 1)
      pure (pos + 1)
  else if c == q && (isTrp == 0 || (atEnd codes (pos + 1) endOff == q && atEnd codes (pos + 2) endOff == q)) then do
    let qLen = if isTrp == 1 then 3 else 1
    emitTok sink ttype pos (pos + qLen)
    popState stack
    pure (pos + qLen)
  else if isTrp == 0 && c == 0x5C && (let c1 = atEnd codes (pos + 1) endOff in c1 == 0x5C || c1 == q || c1 == 0x0A) then do
    emitTok sink tidStringEscape pos (pos + 2)
    pure (pos + 2)
  else if isF == 1 then
    if c == 0x7D then do
      emitTok sink tidStringInterpol pos (pos + 1)
      pure (pos + 1)
    else if c == 0x7B then do
      emitTok sink tidStringInterpol pos (pos + 1)
      pushState stack stExprFStr
      pure (pos + 1)
    else if c == 0x0A then
      if isTrp == 1 then do
        emitTok sink ttype pos (pos + 1)
        pure (pos + 1)
      else do
        resetState stack
        emitTok sink tidWhitespace pos (pos + 1)
        pure (pos + 1)
    else if c == 0x22 || c == 0x27 || c == 0x5C then do
      emitTok sink ttype pos (pos + 1)
      pure (pos + 1)
    else do
      let runEnd = scanFStrRun codes (pos + 1) endOff
      emitTok sink ttype pos runEnd
      pure runEnd
  else if c == 0x25 then do
    let fmtEnd = matchPercentFmt codes pos endOff
    if fmtEnd > pos then do
      emitTok sink tidStringInterpol pos fmtEnd
      pure fmtEnd
    else do
      emitTok sink ttype pos (pos + 1)
      pure (pos + 1)
  else if c == 0x7B then do
    let fmtEnd = matchBraceFmt codes pos endOff
    if fmtEnd > pos then do
      emitTok sink tidStringInterpol pos fmtEnd
      pure fmtEnd
    else if atEnd codes (pos + 1) endOff == 0x7B then do
      emitTok sink ttype pos (pos + 2)
      pure (pos + 2)
    else do
      emitTok sink ttype pos (pos + 1)
      pure (pos + 1)
  else if c == 0x0A then
    if isTrp == 1 then do
      emitTok sink ttype pos (pos + 1)
      pure (pos + 1)
    else do
      resetState stack
      emitTok sink tidWhitespace pos (pos + 1)
      pure (pos + 1)
  else if c == 0x22 || c == 0x27 || c == 0x5C then do
    emitTok sink ttype pos (pos + 1)
    pure (pos + 1)
  else do
    let runEnd = scanStrRun codes (pos + 1) endOff
    emitTok sink ttype pos runEnd
    pure runEnd

scanFStrRun :: Array Int -> Int -> Int -> Int
scanFStrRun codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && (let c = atEnd codes i endOff in c /= 0x5C && c /= 0x27 && c /= 0x22 && c /= 0x7B && c /= 0x7D && c /= 0x0A)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanStrRun :: Array Int -> Int -> Int -> Int
scanStrRun codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && (let c = atEnd codes i endOff in c /= 0x5C && c /= 0x27 && c /= 0x22 && c /= 0x25 && c /= 0x7B && c /= 0x0A)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

matchPyEscape :: Array Int -> Int -> Int -> Boolean -> Int
matchPyEscape codes pos endOff isUnicodeStr =
  let c1 = atEnd codes (pos + 1) endOff
  in
    if c1 < 0 then pos
    else if isUnicodeStr && c1 == 0x4E && atEnd codes (pos + 2) endOff == 0x7B then
      let closeIdx = findBraceOnLine codes (pos + 3) endOff
      in if closeIdx >= 0 then closeIdx + 1 else pos
    else if isUnicodeStr && c1 == 0x75
      && isHexDigit (atEnd codes (pos + 2) endOff)
      && isHexDigit (atEnd codes (pos + 3) endOff)
      && isHexDigit (atEnd codes (pos + 4) endOff)
      && isHexDigit (atEnd codes (pos + 5) endOff)
    then pos + 6
    else if isUnicodeStr && c1 == 0x55
      && isHexDigit (atEnd codes (pos + 2) endOff)
      && isHexDigit (atEnd codes (pos + 3) endOff)
      && isHexDigit (atEnd codes (pos + 4) endOff)
      && isHexDigit (atEnd codes (pos + 5) endOff)
      && isHexDigit (atEnd codes (pos + 6) endOff)
      && isHexDigit (atEnd codes (pos + 7) endOff)
      && isHexDigit (atEnd codes (pos + 8) endOff)
      && isHexDigit (atEnd codes (pos + 9) endOff)
    then pos + 10
    else if c1 == 0x5C || c1 == 0x61 || c1 == 0x62 || c1 == 0x66
      || c1 == 0x6E || c1 == 0x72 || c1 == 0x74 || c1 == 0x76
      || c1 == 0x22 || c1 == 0x27 || c1 == 0x0A
    then pos + 2
    else if c1 == 0x78
      && isHexDigit (atEnd codes (pos + 2) endOff)
      && isHexDigit (atEnd codes (pos + 3) endOff)
    then pos + 4
    else if isOctDigit c1 then
      if isOctDigit (atEnd codes (pos + 2) endOff) then
        if isOctDigit (atEnd codes (pos + 3) endOff) then pos + 4 else pos + 3
      else pos + 2
    else pos

findBraceOnLine :: Array Int -> Int -> Int -> Int
findBraceOnLine codes start endOff = ST.run do
  iRef <- STRef.new start
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < endOff) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x7D then do
      _ <- STRef.write i resRef
      void (STRef.write endOff iRef)
    else if c == 0x0A then
      void (STRef.write endOff iRef)
    else
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

matchPercentFmt :: Array Int -> Int -> Int -> Int
matchPercentFmt codes pos endOff =
  let
    p1 =
      if atEnd codes (pos + 1) endOff == 0x28 then
        let wEnd = scanWordPlus codes (pos + 2) endOff
        in if wEnd > pos + 2 && atEnd codes wEnd endOff == 0x29 then wEnd + 1 else pos + 1
      else pos + 1
    p2 = scanPercentFlags codes p1 endOff
    c2 = atEnd codes p2 endOff
    p3 =
      if c2 == 0x2A then p2 + 1
      else if isDigit c2 then scanAsciiDigits codes (p2 + 1) endOff
      else p2
    p4 =
      if atEnd codes p3 endOff == 0x2E then
        let c3 = atEnd codes (p3 + 1) endOff
        in
          if c3 == 0x2A then p3 + 2
          else if isDigit c3 then scanAsciiDigits codes (p3 + 2) endOff
          else p3
      else p3
    c4 = atEnd codes p4 endOff
    p5 = if c4 == 0x68 || c4 == 0x6C || c4 == 0x4C then p4 + 1 else p4
  in
    if isPercentConv (atEnd codes p5 endOff) then p5 + 1 else pos

scanPercentFlags :: Array Int -> Int -> Int -> Int
scanPercentFlags codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && (let c = atEnd codes i endOff in c == 0x2D || c == 0x23 || c == 0x30 || c == 0x20 || c == 0x2B)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

isPercentConv :: Int -> Boolean
isPercentConv c =
  (c >= 0x45 && c <= 0x47) || c == 0x58
    || (c >= 0x63 && c <= 0x67)
    || c == 0x69 || c == 0x6F || c == 0x72 || c == 0x73
    || c == 0x61 || c == 0x75 || c == 0x78 || c == 0x25

matchBraceFmt :: Array Int -> Int -> Int -> Int
matchBraceFmt codes pos endOff =
  let
    p1 =
      if isUnicodeWord (atEnd codes (pos + 1) endOff) then
        scanBraceFieldRest codes (scanWordPlus codes (pos + 1) endOff) endOff
      else pos + 1
    p2 =
      if atEnd codes p1 endOff == 0x21 then
        let cv = atEnd codes (p1 + 1) endOff
        in if cv == 0x73 || cv == 0x72 || cv == 0x61 then p1 + 2 else p1
      else p1
    c2 = atEnd codes p2 endOff
  in
    if c2 == 0x7D then p2 + 1
    else if c2 == 0x3A then
      let
        fs = p2 + 1
        cFs = atEnd codes fs endOff
        r1 =
          if cFs >= 0 && cFs /= 0x0A && isAlignChar (atEnd codes (fs + 1) endOff) then
            matchBraceFmtSpecTail codes (fs + 2) endOff
          else -1
      in
        if r1 >= 0 then r1
        else
          let
            r2 = if isAlignChar cFs then matchBraceFmtSpecTail codes (fs + 1) endOff else -1
          in
            if r2 >= 0 then r2
            else
              let r3 = matchBraceFmtSpecTail codes fs endOff
              in if r3 >= 0 then r3 else pos
    else pos

scanBraceFieldRest :: Array Int -> Int -> Int -> Int
scanBraceFieldRest codes start endOff = ST.run do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < endOff then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if c == 0x2E && isUnicodeWord (atEnd codes (i + 1) endOff) then
        void (STRef.write (scanWordPlus codes (i + 2) endOff) iRef)
      else if c == 0x5B then do
        let cl = findClosingBracket codes (i + 1) endOff
        if cl > i + 1 then void (STRef.write (cl + 1) iRef)
        else void (STRef.write true doneRef)
      else
        void (STRef.write true doneRef)
    else
      void (STRef.write true doneRef)
  STRef.read iRef

findClosingBracket :: Array Int -> Int -> Int -> Int
findClosingBracket codes start endOff = ST.run do
  iRef <- STRef.new start
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < endOff) <$> STRef.read iRef) do
    i <- STRef.read iRef
    if unsafePartial (Array.unsafeIndex codes i) == 0x5D then do
      _ <- STRef.write i resRef
      void (STRef.write endOff iRef)
    else
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

isAlignChar :: Int -> Boolean
isAlignChar c = c == 0x3C || c == 0x3E || c == 0x3D || c == 0x5E

matchBraceFmtSpecTail :: Array Int -> Int -> Int -> Int
matchBraceFmtSpecTail codes start endOff =
  let
    c0 = atEnd codes start endOff
    p1 = if c0 == 0x2D || c0 == 0x2B || c0 == 0x20 then start + 1 else start
    p2 = if atEnd codes p1 endOff == 0x23 then p1 + 1 else p1
    p3 = if atEnd codes p2 endOff == 0x30 then p2 + 1 else p2
    p4 = scanAsciiDigits codes p3 endOff
    p5 = if atEnd codes p4 endOff == 0x2C then p4 + 1 else p4
    p6 =
      if atEnd codes p5 endOff == 0x2E && isDigit (atEnd codes (p5 + 1) endOff) then
        scanAsciiDigits codes (p5 + 2) endOff
      else p5
    p7 = if isBraceTypeChar (atEnd codes p6 endOff) then p6 + 1 else p6
  in
    if atEnd codes p7 endOff == 0x7D then p7 + 1 else -1

isBraceTypeChar :: Int -> Boolean
isBraceTypeChar c =
  (c >= 0x45 && c <= 0x47) || c == 0x58
    || (c >= 0x62 && c <= 0x67)
    || c == 0x6E || c == 0x6F || c == 0x73 || c == 0x78 || c == 0x25

-- ---------------------------------------------------------------------------
-- Zero-Allocation Integer-Packed Keyword / Builtin / Exception / Magic Tables
-- ---------------------------------------------------------------------------

tryExprKeyword :: forall r. TokenSink r -> Int -> Int -> Int -> Int -> Int -> ST r Int
tryExprKeyword sink pos wordEnd wlen c0 endOff = do
  let codes = sink.codes
  case wlen of
    2 ->
      if pack2 codes pos == 13542 then do -- if
        emitTok sink tidKeyword pos wordEnd
        pure wordEnd
      else pure (-1)
    3 ->
      if pack3 codes pos == 1685490 then do -- for
        emitTok sink tidKeyword pos wordEnd
        pure wordEnd
      else pure (-1)
    4 ->
      case pack4 codes pos of
        213596645 -> do -- else
          emitTok sink tidKeyword pos wordEnd
          pure wordEnd
        178043621 -> do -- True
          emitTok sink tidKeywordConstant pos wordEnd
          pure wordEnd
        165410661 -> do -- None
          emitTok sink tidKeywordConstant pos wordEnd
          pure wordEnd
        _ -> pure (-1)
    5 ->
      case pack4 codes pos of
        148403827 -> -- False
          if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then do
            emitTok sink tidKeywordConstant pos wordEnd
            pure wordEnd
          else pure (-1)
        205385961 -> -- await
          if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then do
            emitTok sink tidKeyword pos wordEnd
            pure wordEnd
          else pure (-1)
        205323502 -> -- async -> check 'async for\b'
          if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 99 then
            if wordEnd + 4 <= endOff then
              if unsafePartial (Array.unsafeIndex codes wordEnd) == 0x20
                && pack3 codes (wordEnd + 1) == 1685490
                && not (isUnicodeWord (atEnd codes (wordEnd + 4) endOff))
              then do
                emitTok sink tidKeyword pos (wordEnd + 4)
                pure (wordEnd + 4)
              else pure (-1)
            else pure (-1)
          else pure (-1)
        255488748 -> -- yield / yield from
          if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 100 then
            if wordEnd + 5 <= endOff then
              if unsafePartial (Array.unsafeIndex codes wordEnd) == 0x20
                && pack4 codes (wordEnd + 1) == 215791597
                && not (isUnicodeWord (atEnd codes (wordEnd + 5) endOff))
              then do
                emitTok sink tidKeyword pos (wordEnd + 5)
                pure (wordEnd + 5)
              else do
                emitTok sink tidKeyword pos wordEnd
                pure wordEnd
            else do
              emitTok sink tidKeyword pos wordEnd
              pure wordEnd
          else pure (-1)
        _ -> pure (-1)
    6 ->
      if c0 == 0x6C && pack4 codes pos == 228095714 && pack2 codes (pos + 4) == 12897 then do -- lambda
        emitTok sink tidKeyword pos wordEnd
        pure wordEnd
      else pure (-1)
    _ -> pure (-1)

isOperatorWord :: Array Int -> Int -> Int -> Int -> Boolean
isOperatorWord codes pos wlen c0 =
  if wlen == 2 then
    let c1 = unsafePartial (Array.unsafeIndex codes (pos + 1))
    in (c0 == 0x69 && (c1 == 0x6E || c1 == 0x73)) || (c0 == 0x6F && c1 == 0x72)
  else if wlen == 3 then
    let
      c1 = unsafePartial (Array.unsafeIndex codes (pos + 1))
      c2 = unsafePartial (Array.unsafeIndex codes (pos + 2))
    in (c0 == 0x61 && c1 == 0x6E && c2 == 0x64) || (c0 == 0x6E && c1 == 0x6F && c2 == 0x74)
  else false

isLowerPyKeyword :: Array Int -> Int -> Int -> Int -> Boolean
isLowerPyKeyword codes pos wlen c0 =
  if isOperatorWord codes pos wlen c0 then true
  else if matchRootKeyword codes pos wlen == tidKeyword then true
  else
    case wlen of
      3 -> c0 == 0x64 && pack3 codes pos == 1651430 -- def
      4 -> c0 == 0x66 && pack4 codes pos == 215791597 -- from
      5 -> c0 == 0x63 && pack4 codes pos == 209400051 && unsafePartial (Array.unsafeIndex codes (pos + 4)) == 115 -- class
      6 -> c0 == 0x69 && pack4 codes pos == 222001263 && pack2 codes (pos + 4) == 14708 -- import
      _ -> false

matchRootKeyword :: Array Int -> Int -> Int -> Int
matchRootKeyword codes pos wlen =
  case wlen of
    2 -> case pack2 codes pos of
      12531 -> tidKeyword -- as
      13542 -> tidKeyword -- if
      _ -> 0
    3 -> case pack3 codes pos of
      1651436 -> tidKeyword -- del
      1685490 -> tidKeyword -- for
      1915257 -> tidKeyword -- try
      _ -> 0
    4 -> case pack4 codes pos of
      165410661 -> tidKeywordConstant -- None
      178043621 -> tidKeywordConstant -- True
      213595366 -> tidKeyword -- elif
      213596645 -> tidKeyword -- else
      236485107 -> tidKeyword -- pass
      251296360 -> tidKeyword -- with
      _ -> 0
    5 -> case pack4 codes pos of
      148403827 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidKeywordConstant else 0 -- False
      205323502 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 99 then tidKeyword else 0 -- async
      205385961 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then tidKeyword else 0 -- await
      207401697 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 107 then tidKeyword else 0 -- break
      240678131 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidKeyword else 0 -- raise
      251278572 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidKeyword else 0 -- while
      255488748 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 100 then tidKeyword else 0 -- yield
      _ -> 0
    6 -> case pack4 codes pos of
      205322725 -> if pack2 codes (pos + 4) == 14708 then tidKeyword else 0 -- assert
      213791205 -> if pack2 codes (pos + 4) == 14452 then tidKeyword else 0 -- except
      217790434 -> if pack2 codes (pos + 4) == 12524 then tidKeyword else 0 -- global
      228095714 -> if pack2 codes (pos + 4) == 12897 then tidKeyword else 0 -- lambda
      240745077 -> if pack2 codes (pos + 4) == 14702 then tidKeyword else 0 -- return
      _ -> 0
    7 -> case pack4 codes pos of
      215644001 -> if pack3 codes (pos + 4) == 1783417 then tidKeyword else 0 -- finally
      _ -> 0
    8 -> case pack4 codes pos of
      209450868 -> if pack4 codes (pos + 4) == 222018277 then tidKeyword else 0 -- continue
      232519532 -> if pack4 codes (pos + 4) == 234418412 then tidKeyword else 0 -- nonlocal
      _ -> 0
    _ -> 0

matchBuiltinLower :: Array Int -> Int -> Int -> Int
matchBuiltinLower codes pos wlen =
  case wlen of
    2 -> case pack2 codes pos of
      13540 -> tidNameBuiltin -- id
      _ -> 0
    3 -> case pack3 codes pos of
      1601907 -> tidNameBuiltin -- abs
      1603180 -> tidNameBuiltin -- all
      1603449 -> tidNameBuiltin -- any
      1619182 -> tidNameBuiltin -- bin
      1635442 -> tidNameBuiltin -- chr
      1635955 -> tidNameBuiltinPseudo -- cls
      1651954 -> tidNameBuiltin -- dir
      1716984 -> tidNameBuiltin -- hex
      1734516 -> tidNameBuiltin -- int
      1782510 -> tidNameBuiltin -- len
      1798384 -> tidNameBuiltin -- map
      1798392 -> tidNameBuiltin -- max
      1799406 -> tidNameBuiltin -- min
      1831412 -> tidNameBuiltin -- oct
      1833316 -> tidNameBuiltin -- ord
      1849335 -> tidNameBuiltin -- pow
      1897204 -> tidNameBuiltin -- set
      1899122 -> tidNameBuiltin -- str
      1899245 -> tidNameBuiltin -- sum
      2012400 -> tidNameBuiltin -- zip
      _ -> 0
    4 -> case pack4 codes pos of
      207353836 -> tidNameBuiltin -- bool
      211448308 -> tidNameBuiltin -- dict
      213758188 -> tidNameBuiltin -- eval
      219707880 -> tidNameBuiltin -- hash
      222114546 -> tidNameBuiltin -- iter
      228227572 -> tidNameBuiltin -- list
      232356980 -> tidNameBuiltin -- next
      234631918 -> tidNameBuiltin -- open
      240744562 -> tidNameBuiltin -- repr
      242841190 -> tidNameBuiltinPseudo -- self
      245266533 -> tidNameBuiltin -- type
      249067891 -> tidNameBuiltin -- vars
      _ -> 0
    5 -> case pack4 codes pos of
      205159013 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 114 then tidNameBuiltin else 0 -- aiter
      207518309 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 115 then tidNameBuiltin else 0 -- bytes
      215693281 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then tidNameBuiltin else 0 -- float
      222017653 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then tidNameBuiltin else 0 -- input
      236762350 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then tidNameBuiltin else 0 -- print
      240678759 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidNameBuiltin else 0 -- range
      240909038 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 100 then tidNameBuiltin else 0 -- round
      242955491 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidNameBuiltin else 0 -- slice
      243103845 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 114 then tidNameBuiltin else 0 -- super
      245201004 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidNameBuiltin else 0 -- tuple
      _ -> 0
    6 -> case pack4 codes pos of
      211450733 -> if pack2 codes (pos + 4) == 14308 then tidNameBuiltin else 0 -- divmod
      215643764 -> if pack2 codes (pos + 4) == 13042 then tidNameBuiltin else 0 -- filter
      215742829 -> if pack2 codes (pos + 4) == 12532 then tidNameBuiltin else 0 -- format
      228323809 -> if pack2 codes (pos + 4) == 13939 then tidNameBuiltin else 0 -- locals
      234403173 -> if pack2 codes (pos + 4) == 12788 then tidNameBuiltin else 0 -- object
      243005812 -> if pack2 codes (pos + 4) == 13028 then tidNameBuiltin else 0 -- sorted
      _ -> 0
    7 -> case pack4 codes pos of
      209450736 -> if pack3 codes (pos + 4) == 1734245 then tidNameBuiltin else (if pack3 codes (pos + 4) == 1782520 then tidNameBuiltin else 0) -- compile, complex
      211383905 -> if pack3 codes (pos + 4) == 1915506 then tidNameBuiltin else 0 -- delattr
      217676385 -> if pack3 codes (pos + 4) == 1915506 then tidNameBuiltin else 0 -- getattr
      217790434 -> if pack3 codes (pos + 4) == 1603187 then tidNameBuiltin else 0 -- globals
      219707873 -> if pack3 codes (pos + 4) == 1915506 then tidNameBuiltin else 0 -- hasattr
      242842209 -> if pack3 codes (pos + 4) == 1915506 then tidNameBuiltin else 0 -- setattr
      _ -> 0
    8 -> case pack4 codes pos of
      209221228 -> if pack4 codes (pos + 4) == 205043301 then tidNameBuiltin else 0 -- callable
      236763120 -> if pack4 codes (pos + 4) == 213695097 then tidNameBuiltin else 0 -- property
      240745317 -> if pack4 codes (pos + 4) == 240972516 then tidNameBuiltin else 0 -- reversed
      242841460 -> if pack4 codes (pos + 4) == 222016236 then tidNameBuiltin else 0 -- sentinel
      _ -> 0
    9 -> case pack4 codes pos of
      207518309 -> if pack4 codes (pos + 4) == 205306209 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 121 then tidNameBuiltin else 0 -- bytearray
      213629677 -> if pack4 codes (pos + 4) == 213692660 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 101 then tidNameBuiltin else 0 -- enumerate
      215791610 -> if pack4 codes (pos + 4) == 213629413 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 116 then tidNameBuiltin else 0 -- frozenset
      _ -> 0
    10 -> case pack4 codes pos of
      200799469 -> if pack4 codes (pos + 4) == 236714356 && pack2 codes (pos + 8) == 12255 then tidNameBuiltin else 0 -- __import__
      207401697 -> if pack4 codes (pos + 4) == 226244585 && pack2 codes (pos + 8) == 14196 then tidNameBuiltin else 0 -- breakpoint
      215791610 -> if pack4 codes (pos + 4) == 213627497 && pack2 codes (pos + 8) == 12788 then tidNameBuiltin else 0 -- frozendict
      222098670 -> if pack4 codes (pos + 4) == 243085550 && pack2 codes (pos + 8) == 12773 then tidNameBuiltin else 0 -- isinstance
      222099957 -> if pack4 codes (pos + 4) == 207156833 && pack2 codes (pos + 8) == 14835 then tidNameBuiltin else 0 -- issubclass
      230258415 -> if pack4 codes (pos + 4) == 241073001 && pack2 codes (pos + 8) == 13047 then tidNameBuiltin else 0 -- memoryview
      _ -> 0
    11 -> case pack4 codes pos of
      209400051 -> if pack4 codes (pos + 4) == 242971380 && pack3 codes (pos + 8) == 1718244 then tidNameBuiltin else 0 -- classmethod
      _ -> 0
    12 -> case pack4 codes pos of
      243085556 -> if pack4 codes (pos + 4) == 221837029 && pack4 codes (pos + 8) == 244987876 then tidNameBuiltin else 0 -- staticmethod
      _ -> 0
    _ -> 0

matchBuiltinUpper :: Array Int -> Int -> Int -> Int
matchBuiltinUpper codes pos wlen =
  case wlen of
    7 -> case pack4 codes pos of
      154395378 -> if pack3 codes (pos + 4) == 1882098 then tidNameException else 0 -- IOError
      167043826 -> if pack3 codes (pos + 4) == 1882098 then tidNameException else 0 -- OSError
      184056174 -> if pack3 codes (pos + 4) == 1734503 then tidNameException else 0 -- Warning
      _ -> 0
    8 -> case pack4 codes pos of
      146006853 -> if pack4 codes (pos + 4) == 240957426 then tidNameException else 0 -- EOFError
      146486889 -> if pack4 codes (pos + 4) == 236778739 then tidNameBuiltinPseudo else 0 -- Ellipsis
      158956741 -> if pack4 codes (pos + 4) == 240957426 then tidNameException else 0 -- KeyError
      177762629 -> if pack4 codes (pos + 4) == 240957426 then tidNameException else 0 -- TabError
      181627333 -> if pack4 codes (pos + 4) == 240957426 then tidNameException else 0 -- VMSError
      _ -> 0
    9 -> case pack4 codes pos of
      146682341 -> if pack4 codes (pos + 4) == 236795119 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 110 then tidNameException else 0 -- Exception
      165181157 -> if pack4 codes (pos + 4) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 114 then tidNameException else 0 -- NameError
      178157669 -> if pack4 codes (pos + 4) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 114 then tidNameException else 0 -- TypeError
      _ -> 0
    10 -> case pack4 codes pos of
      154907237 -> if pack4 codes (pos + 4) == 252803442 && pack2 codes (pos + 8) == 14322 then tidNameException else 0 -- IndexError
      176060916 -> if pack4 codes (pos + 4) == 213607160 && pack2 codes (pos + 8) == 13556 then tidNameException else 0 -- SystemExit
      181958261 -> if pack4 codes (pos + 4) == 212957554 && pack2 codes (pos + 8) == 14322 then tidNameException else 0 -- ValueError
      _ -> 0
    11 -> case pack4 codes pos of
      140342118 -> if pack4 codes (pos + 4) == 213689074 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- BufferError
      154892399 -> if pack4 codes (pos + 4) == 240984818 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- ImportError
      161216491 -> if pack4 codes (pos + 4) == 247210738 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- LookupError
      163149551 -> if pack4 codes (pos + 4) == 241066738 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- MemoryError
      176060276 -> if pack4 codes (pos + 4) == 205398770 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- SyntaxError
      176060916 -> if pack4 codes (pos + 4) == 213607154 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- SystemError
      180155122 -> if pack4 codes (pos + 4) == 184056174 && pack3 codes (pos + 8) == 1734503 then tidNameException else 0 -- UserWarning
      _ -> 0
    12 -> case pack4 codes pos of
      140409445 -> if pack4 codes (pos + 4) == 242610418 && pack4 codes (pos + 8) == 232421223 then tidNameException else 0 -- BytesWarning
      173897588 -> if pack4 codes (pos + 4) == 221999813 && pack4 codes (pos + 8) == 240957426 then tidNameException else 0 -- RuntimeError
      177895141 -> if pack4 codes (pos + 4) == 234715717 && pack4 codes (pos + 8) == 240957426 then tidNameException else 0 -- TimeoutError
      180073699 -> if pack4 codes (pos + 4) == 234435269 && pack4 codes (pos + 8) == 240957426 then tidNameException else 0 -- UnicodeError
      184186724 -> if pack4 codes (pos + 4) == 234748357 && pack4 codes (pos + 8) == 240957426 then tidNameException else 0 -- WindowsError
      _ -> 0
    13 -> case pack4 codes pos of
      140016101 -> if pack4 codes (pos + 4) == 146682341 && pack4 codes (pos + 8) == 236795119 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 110 then tidNameException else 0 -- BaseException
      148732533 -> if pack4 codes (pos + 4) == 240741345 && pack4 codes (pos + 8) == 240891118 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 103 then tidNameException else 0 -- FutureWarning
      150566757 -> if pack4 codes (pos + 4) == 240679535 && pack4 codes (pos + 8) == 240221289 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 116 then tidNameException else 0 -- GeneratorExit
      154892399 -> if pack4 codes (pos + 4) == 240987105 && pack4 codes (pos + 8) == 240891118 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 103 then tidNameException else 0 -- ImportWarning
      167621362 -> if pack4 codes (pos + 4) == 215693303 && pack4 codes (pos + 8) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 114 then tidNameException else 0 -- OverflowError
      175978480 -> if pack4 codes (pos + 4) == 155005682 && pack4 codes (pos + 8) == 205337839 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 110 then tidNameException else 0 -- StopIteration
      176060276 -> if pack4 codes (pos + 4) == 205401057 && pack4 codes (pos + 8) == 240891118 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 103 then tidNameException else 0 -- SyntaxWarning
      _ -> 0
    14 -> case pack4 codes pos of
      138213861 -> if pack4 codes (pos + 4) == 240989423 && pack4 codes (pos + 8) == 231831922 && pack2 codes (pos + 12) == 14322 then tidNameException else 0 -- AssertionError
      138230386 -> if pack4 codes (pos + 4) == 221821684 && pack4 codes (pos + 8) == 212957554 && pack2 codes (pos + 12) == 14322 then tidNameException else 0 -- AttributeError
      165411401 -> if pack4 codes (pos + 4) == 230438501 && pack4 codes (pos + 8) == 230258548 && pack2 codes (pos + 12) == 13028 then tidNameBuiltinPseudo else 0 -- NotImplemented
      173634037 -> if pack4 codes (pos + 4) == 240973039 && pack4 codes (pos + 8) == 231831922 && pack2 codes (pos + 12) == 14322 then tidNameException else 0 -- RecursionError
      173634405 -> if pack4 codes (pos + 4) == 240744291 && pack4 codes (pos + 8) == 212957554 && pack2 codes (pos + 12) == 14322 then tidNameException else 0 -- ReferenceError
      173897588 -> if pack4 codes (pos + 4) == 221999831 && pack4 codes (pos + 8) == 205305705 && pack2 codes (pos + 12) == 14183 then tidNameException else 0 -- RuntimeWarning
      180073699 -> if pack4 codes (pos + 4) == 234435287 && pack4 codes (pos + 8) == 205305705 && pack2 codes (pos + 12) == 14183 then tidNameException else 0 -- UnicodeWarning
      _ -> 0
    15 -> case pack4 codes pos of
      138196212 -> if pack4 codes (pos + 4) == 219902708 && pack4 codes (pos + 8) == 221831922 && pack3 codes (pos + 12) == 1882098 then tidNameException else 0 -- ArithmeticError
      140195811 -> if pack4 codes (pos + 4) == 226129767 && pack4 codes (pos + 8) == 154395378 && pack3 codes (pos + 12) == 1882098 then tidNameException else 0 -- BlockingIOError
      140294123 -> if pack4 codes (pos + 4) == 213624937 && pack4 codes (pos + 8) == 236544754 && pack3 codes (pos + 12) == 1882098 then tidNameException else 0 -- BrokenPipeError
      142341998 -> if pack4 codes (pos + 4) == 213449321 && pack4 codes (pos + 8) == 234595058 && pack3 codes (pos + 12) == 1882098 then tidNameException else 0 -- ConnectionError
      146518511 -> if pack4 codes (pos + 4) == 211449703 && pack4 codes (pos + 8) == 184056174 && pack3 codes (pos + 12) == 1734503 then tidNameException else 0 -- EncodingWarning
      148534885 -> if pack4 codes (pos + 4) == 146683123 && pack4 codes (pos + 8) == 245162738 && pack3 codes (pos + 12) == 1882098 then tidNameException else 0 -- FileExistsError
      169441645 -> if pack4 codes (pos + 4) == 222099945 && pack4 codes (pos + 8) == 234595058 && pack3 codes (pos + 12) == 1882098 then tidNameException else 0 -- PermissionError
      173636079 -> if pack4 codes (pos + 4) == 247247333 && pack4 codes (pos + 8) == 184056174 && pack3 codes (pos + 12) == 1734503 then tidNameException else 0 -- ResourceWarning
      _ -> 0
    16 -> case pack4 codes pos of
      146520937 -> if pack4 codes (pos + 4) == 240908141 && pack4 codes (pos + 8) == 213629509 && pack4 codes (pos + 12) == 240957426 then tidNameException else 0 -- EnvironmentError
      154907237 -> if pack4 codes (pos + 4) == 232599796 && pack4 codes (pos + 8) == 222033733 && pack4 codes (pos + 12) == 240957426 then tidNameException else 0 -- IndentationError
      154909285 -> if pack4 codes (pos + 4) == 240958192 && pack4 codes (pos + 8) == 244937285 && pack4 codes (pos + 12) == 240957426 then tidNameException else 0 -- InterruptedError
      _ -> 0
    17 -> case pack4 codes pos of
      142226668 -> if pack4 codes (pos + 4) == 211040623 && pack4 codes (pos + 8) == 209287667 && pack4 codes (pos + 12) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 114 then tidNameException else 0 -- ChildProcessError
      148534885 -> if pack4 codes (pos + 4) == 165411398 && pack4 codes (pos + 8) == 234714980 && pack4 codes (pos + 12) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 114 then tidNameException else 0 -- FileNotFoundError
      154984644 -> if pack4 codes (pos + 4) == 222081763 && pack4 codes (pos + 8) == 245102969 && pack4 codes (pos + 12) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 114 then tidNameException else 0 -- IsADirectoryError
      158956770 -> if pack4 codes (pos + 4) == 234387812 && pack4 codes (pos + 8) == 154909285 && pack4 codes (pos + 12) == 240958192 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 116 then tidNameException else 0 -- KeyboardInterrupt
      180072815 -> if pack4 codes (pos + 4) == 247181900 && pack4 codes (pos + 8) == 234418412 && pack4 codes (pos + 12) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 114 then tidNameException else 0 -- UnboundLocalError
      190413167 -> if pack4 codes (pos + 4) == 144341865 && pack4 codes (pos + 8) == 242907118 && pack4 codes (pos + 12) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 114 then tidNameException else 0 -- ZeroDivisionError
      _ -> 0
    18 -> case pack4 codes pos of
      144275570 -> if pack4 codes (pos + 4) == 213446900 && pack4 codes (pos + 8) == 222033751 && pack4 codes (pos + 12) == 205305705 && pack2 codes (pos + 16) == 14183 then tidNameException else 0 -- DeprecationWarning
      148584417 -> if pack4 codes (pos + 4) == 245004135 && pack4 codes (pos + 8) == 169604334 && pack4 codes (pos + 12) == 244414834 && pack2 codes (pos + 16) == 14322 then tidNameException else 0 -- FloatingPointError
      165411393 -> if pack4 codes (pos + 4) == 144341349 && pack4 codes (pos + 8) == 209532914 && pack4 codes (pos + 12) == 254900594 && pack2 codes (pos + 16) == 14322 then tidNameException else 0 -- NotADirectoryError
      169654243 -> if pack4 codes (pos + 4) == 213711308 && pack4 codes (pos + 8) == 234616309 && pack4 codes (pos + 12) == 236026226 && pack2 codes (pos + 16) == 14322 then tidNameException else 0 -- ProcessLookupError
      175978480 -> if pack4 codes (pos + 4) == 138214638 && pack4 codes (pos + 8) == 208829029 && pack4 codes (pos + 12) == 240679529 && pack2 codes (pos + 16) == 14318 then tidNameException else 0 -- StopAsyncIteration
      180073699 -> if pack4 codes (pos + 4) == 234435268 && pack4 codes (pos + 8) == 213448676 && pack4 codes (pos + 12) == 212957554 && pack2 codes (pos + 16) == 14322 then tidNameException else (if pack4 codes (pos + 4) == 234435269 && pack4 codes (pos + 8) == 232323044 && pack4 codes (pos + 12) == 212957554 && pack2 codes (pos + 16) == 14322 then tidNameException else 0) -- UnicodeDecodeError, UnicodeEncodeError
      _ -> 0
    19 -> case pack4 codes pos of
      163312245 -> if pack4 codes (pos + 4) == 228157295 && pack4 codes (pos + 8) == 244430837 && pack4 codes (pos + 12) == 232334066 && pack3 codes (pos + 16) == 1882098 then tidNameException else 0 -- ModuleNotFoundError
      165411401 -> if pack4 codes (pos + 4) == 230438501 && pack4 codes (pos + 8) == 230258548 && pack4 codes (pos + 12) == 213459698 && pack3 codes (pos + 16) == 1882098 then tidNameException else 0 -- NotImplementedError
      _ -> 0
    20 -> case pack4 codes pos of
      142341998 -> if pack4 codes (pos + 4) == 213449321 && pack4 codes (pos + 8) == 234596709 && pack4 codes (pos + 12) == 242842181 && pack4 codes (pos + 16) == 240957426 then tidNameException else 0 -- ConnectionResetError
      _ -> 0
    21 -> case pack4 codes pos of
      180073699 -> if pack4 codes (pos + 4) == 234435284 && pack4 codes (pos + 8) == 240678771 && pack4 codes (pos + 12) == 228096613 && pack4 codes (pos + 16) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 20)) == 114 then tidNameException else 0 -- UnicodeTranslateError
      _ -> 0
    22 -> case pack4 codes pos of
      142341998 -> if pack4 codes (pos + 4) == 213449321 && pack4 codes (pos + 8) == 234594530 && pack4 codes (pos + 12) == 234666597 && pack4 codes (pos + 16) == 210860402 && pack2 codes (pos + 20) == 14322 then tidNameException else (if pack4 codes (pos + 4) == 213449321 && pack4 codes (pos + 8) == 234596709 && pack4 codes (pos + 12) == 215841253 && pack4 codes (pos + 16) == 210860402 && pack2 codes (pos + 20) == 14322 then tidNameException else 0) -- ConnectionAbortedError, ConnectionRefusedError
      _ -> 0
    25 -> case pack4 codes pos of
      169441124 -> if pack4 codes (pos + 4) == 222016452 && pack4 codes (pos + 8) == 213662053 && pack4 codes (pos + 12) == 209222249 && pack4 codes (pos + 16) == 234597345 && pack4 codes (pos + 20) == 240891118 && unsafePartial (Array.unsafeIndex codes (pos + 24)) == 103 then tidNameException else 0 -- PendingDeprecationWarning
      _ -> 0
    _ -> 0

matchMagicName :: Array Int -> Int -> Int -> Int
matchMagicName codes pos wlen =
  case wlen of
    6 -> case pack4 codes pos of
      200798961 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __eq__
      200799205 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __ge__
      200799220 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __gt__
      200799845 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __le__
      200799860 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __lt__
      200800101 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __ne__
      200800242 -> if pack2 codes (pos + 4) == 12255 then tidNameFunctionMagic else 0 -- __or__
      _ -> 0
    7 -> case pack4 codes pos of
      200798434 -> if pack3 codes (pos + 4) == 1896415 then tidNameFunctionMagic else 0 -- __abs__
      200798436 -> if pack3 codes (pos + 4) == 1650655 then tidNameFunctionMagic else 0 -- __add__
      200798446 -> if pack3 codes (pos + 4) == 1650655 then tidNameFunctionMagic else 0 -- __and__
      200798821 -> if pack3 codes (pos + 4) == 1781727 then tidNameFunctionMagic else 0 -- __del__
      200798825 -> if pack3 codes (pos + 4) == 1880031 then tidNameFunctionMagic else 0 -- __dir__
      200798831 -> if pack3 codes (pos + 4) == 1634271 then tidNameVariableMagic else 0 -- __doc__
      200799205 -> if pack3 codes (pos + 4) == 1912799 then tidNameFunctionMagic else 0 -- __get__
      200799470 -> if pack3 codes (pos + 4) == 1912799 then tidNameFunctionMagic else 0 -- __int__
      200799471 -> if pack3 codes (pos + 4) == 1880031 then tidNameFunctionMagic else 0 -- __ior__
      200799845 -> if pack3 codes (pos + 4) == 1814495 then tidNameFunctionMagic else 0 -- __len__
      200799983 -> if pack3 codes (pos + 4) == 1650655 then tidNameFunctionMagic else 0 -- __mod__
      200799986 -> if pack3 codes (pos + 4) == 1830879 then tidNameVariableMagic else 0 -- __mro__
      200799989 -> if pack3 codes (pos + 4) == 1781727 then tidNameFunctionMagic else 0 -- __mul__
      200800101 -> if pack3 codes (pos + 4) == 1699807 then tidNameFunctionMagic else (if pack3 codes (pos + 4) == 1961951 then tidNameFunctionMagic else 0) -- __neg__, __new__
      200800367 -> if pack3 codes (pos + 4) == 1896415 then tidNameFunctionMagic else (if pack3 codes (pos + 4) == 1961951 then tidNameFunctionMagic else 0) -- __pos__, __pow__
      200800623 -> if pack3 codes (pos + 4) == 1880031 then tidNameFunctionMagic else 0 -- __ror__
      200800741 -> if pack3 codes (pos + 4) == 1912799 then tidNameFunctionMagic else 0 -- __set__
      200800756 -> if pack3 codes (pos + 4) == 1880031 then tidNameFunctionMagic else 0 -- __str__
      200800757 -> if pack3 codes (pos + 4) == 1617887 then tidNameFunctionMagic else 0 -- __sub__
      200801391 -> if pack3 codes (pos + 4) == 1880031 then tidNameFunctionMagic else 0 -- __xor__
      _ -> 0
    8 -> case pack4 codes pos of
      200798575 -> if pack4 codes (pos + 4) == 234565599 then tidNameFunctionMagic else 0 -- __bool__
      200798689 -> if pack4 codes (pos + 4) == 228274143 then tidNameFunctionMagic else 0 -- __call__
      200798703 -> if pack4 codes (pos + 4) == 211382239 then tidNameVariableMagic else 0 -- __code__
      200798825 -> if pack4 codes (pos + 4) == 209530847 then tidNameVariableMagic else 0 -- __dict__
      200798968 -> if pack4 codes (pos + 4) == 222113759 then tidNameFunctionMagic else 0 -- __exit__
      200799081 -> if pack4 codes (pos + 4) == 228159455 then tidNameVariableMagic else 0 -- __file__
      200799093 -> if pack4 codes (pos + 4) == 232320991 then tidNameVariableMagic else 0 -- __func__
      200799329 -> if pack4 codes (pos + 4) == 242888671 then tidNameFunctionMagic else 0 -- __hash__
      200799457 -> if pack4 codes (pos + 4) == 211365855 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 232337375 then tidNameFunctionMagic else 0) -- __iadd__, __iand__
      200799469 -> if pack4 codes (pos + 4) == 234434527 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 247148511 then tidNameFunctionMagic else 0) -- __imod__, __imul__
      200799470 -> if pack4 codes (pos + 4) == 222113759 then tidNameFunctionMagic else 0 -- __init__
      200799472 -> if pack4 codes (pos + 4) == 234745823 then tidNameFunctionMagic else 0 -- __ipow__
      200799475 -> if pack4 codes (pos + 4) == 246984671 then tidNameFunctionMagic else 0 -- __isub__
      200799476 -> if pack4 codes (pos + 4) == 213692383 then tidNameFunctionMagic else 0 -- __iter__
      200799480 -> if pack4 codes (pos + 4) == 234663903 then tidNameFunctionMagic else 0 -- __ixor__
      200800097 -> if pack4 codes (pos + 4) == 230256607 then tidNameVariableMagic else 0 -- __name__
      200800101 -> if pack4 codes (pos + 4) == 253571039 then tidNameFunctionMagic else 0 -- __next__
      200800609 -> if pack4 codes (pos + 4) == 211365855 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 232337375 then tidNameFunctionMagic else 0) -- __radd__, __rand__
      200800613 -> if pack4 codes (pos + 4) == 236761055 then tidNameFunctionMagic else 0 -- __repr__
      200800621 -> if pack4 codes (pos + 4) == 234434527 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 247148511 then tidNameFunctionMagic else 0) -- __rmod__, __rmul__
      200800624 -> if pack4 codes (pos + 4) == 234745823 then tidNameFunctionMagic else 0 -- __rpow__
      200800627 -> if pack4 codes (pos + 4) == 246984671 then tidNameFunctionMagic else 0 -- __rsub__
      200800632 -> if pack4 codes (pos + 4) == 234663903 then tidNameFunctionMagic else 0 -- __rxor__
      200800741 -> if pack4 codes (pos + 4) == 228175839 then tidNameVariableMagic else 0 -- __self__
      _ -> 0
    9 -> case pack4 codes pos of
      200798437 -> if pack4 codes (pos + 4) == 253393503 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __aexit__
      200798441 -> if pack4 codes (pos + 4) == 244939103 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __aiter__
      200798446 -> if pack4 codes (pos + 4) == 213793375 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __anext__
      200798455 -> if pack4 codes (pos + 4) == 205159007 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __await__
      200798561 -> if pack4 codes (pos + 4) == 242842079 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameVariableMagic else 0 -- __bases__
      200798585 -> if pack4 codes (pos + 4) == 244939231 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __bytes__
      200798700 -> if pack4 codes (pos + 4) == 205322719 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameVariableMagic else 0 -- __class__
      200798958 -> if pack4 codes (pos + 4) == 244939103 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __enter__
      200799084 -> if pack4 codes (pos + 4) == 234388063 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __float__
      200799470 -> if pack4 codes (pos + 4) == 211385439 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __index__
      200800623 -> if pack4 codes (pos + 4) == 247181919 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameFunctionMagic else 0 -- __round__
      200800748 -> if pack4 codes (pos + 4) == 234699231 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 95 then tidNameVariableMagic else 0 -- __slots__
      _ -> 0
    10 -> case pack4 codes pos of
      200798437 -> if pack4 codes (pos + 4) == 232600306 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __aenter__
      200798821 -> if pack4 codes (pos + 4) == 228162149 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __delete__
      200798825 -> if pack4 codes (pos + 4) == 249264100 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __divmod__
      200799087 -> if pack4 codes (pos + 4) == 240873716 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __format__
      200799470 -> if pack4 codes (pos + 4) == 249133428 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __invert__
      200799859 -> if pack4 codes (pos + 4) == 219837300 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __lshift__
      200799969 -> if pack4 codes (pos + 4) == 245070572 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __matmul__
      200799983 -> if pack4 codes (pos + 4) == 211646053 && pack2 codes (pos + 8) == 12255 then tidNameVariableMagic else 0 -- __module__
      200800627 -> if pack4 codes (pos + 4) == 219837300 && pack2 codes (pos + 8) == 12255 then tidNameFunctionMagic else 0 -- __rshift__
      _ -> 0
    11 -> case pack4 codes pos of
      200798700 -> if pack4 codes (pos + 4) == 234683122 && pack3 codes (pos + 8) == 1667039 then tidNameVariableMagic else 0 -- __closure__
      200798703 -> if pack4 codes (pos + 4) == 230438501 && pack3 codes (pos + 8) == 1978335 then tidNameFunctionMagic else 0 -- __complex__
      200798821 -> if pack4 codes (pos + 4) == 228096628 && pack3 codes (pos + 8) == 1880031 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 228227685 && pack3 codes (pos + 8) == 1798111 then tidNameFunctionMagic else 0) -- __delattr__, __delitem__
      200799205 -> if pack4 codes (pos + 4) == 244873844 && pack3 codes (pos + 8) == 1880031 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 245004901 && pack3 codes (pos + 8) == 1798111 then tidNameFunctionMagic else 0) -- __getattr__, __getitem__
      200799212 -> if pack4 codes (pos + 4) == 234402028 && pack3 codes (pos + 8) == 1896415 then tidNameVariableMagic else 0 -- __globals__
      200799468 -> if pack4 codes (pos + 4) == 242889958 && pack3 codes (pos + 8) == 1912799 then tidNameFunctionMagic else 0 -- __ilshift__
      200799469 -> if pack4 codes (pos + 4) == 205338357 && pack3 codes (pos + 8) == 1781727 then tidNameFunctionMagic else 0 -- __imatmul__
      200799474 -> if pack4 codes (pos + 4) == 242889958 && pack3 codes (pos + 8) == 1912799 then tidNameFunctionMagic else 0 -- __irshift__
      200799977 -> if pack4 codes (pos + 4) == 243070190 && pack3 codes (pos + 8) == 1699807 then tidNameFunctionMagic else 0 -- __missing__
      200800370 -> if pack4 codes (pos + 4) == 213659890 && pack3 codes (pos + 8) == 1667039 then tidNameFunctionMagic else 0 -- __prepare__
      200800612 -> if pack4 codes (pos + 4) == 222148335 && pack3 codes (pos + 8) == 1650655 then tidNameFunctionMagic else 0 -- __rdivmod__
      200800620 -> if pack4 codes (pos + 4) == 242889958 && pack3 codes (pos + 8) == 1912799 then tidNameFunctionMagic else 0 -- __rlshift__
      200800621 -> if pack4 codes (pos + 4) == 205338357 && pack3 codes (pos + 8) == 1781727 then tidNameFunctionMagic else 0 -- __rmatmul__
      200800626 -> if pack4 codes (pos + 4) == 242889958 && pack3 codes (pos + 8) == 1912799 then tidNameFunctionMagic else 0 -- __rrshift__
      200800741 -> if pack4 codes (pos + 4) == 244873844 && pack3 codes (pos + 8) == 1880031 then tidNameFunctionMagic else (if pack4 codes (pos + 4) == 245004901 && pack3 codes (pos + 8) == 1798111 then tidNameFunctionMagic else 0) -- __setattr__, __setitem__
      200800882 -> if pack4 codes (pos + 4) == 247034473 && pack3 codes (pos + 8) == 1945567 then tidNameFunctionMagic else 0 -- __truediv__
      200801253 -> if pack4 codes (pos + 4) == 205191525 && pack3 codes (pos + 8) == 1683423 then tidNameVariableMagic else 0 -- __weakref__
      _ -> 0
    12 -> case pack4 codes pos of
      200798703 -> if pack4 codes (pos + 4) == 232599785 && pack4 codes (pos + 8) == 232583135 then tidNameFunctionMagic else 0 -- __contains__
      200798821 -> if pack4 codes (pos + 4) == 215513836 && pack4 codes (pos + 8) == 245166047 then tidNameVariableMagic else 0 -- __defaults__
      200799084 -> if pack4 codes (pos + 4) == 234617188 && pack4 codes (pos + 8) == 222146527 then tidNameFunctionMagic else 0 -- __floordiv__
      200799476 -> if pack4 codes (pos + 4) == 241005284 && pack4 codes (pos + 8) == 222146527 then tidNameFunctionMagic else 0 -- __itruediv__
      200800226 -> if pack4 codes (pos + 4) == 223934049 && pack4 codes (pos + 8) == 243068895 then tidNameVariableMagic else 0 -- __objclass__
      200800501 -> if pack4 codes (pos + 4) == 205207393 && pack4 codes (pos + 8) == 230256607 then tidNameVariableMagic else 0 -- __qualname__
      200800613 -> if pack4 codes (pos + 4) == 249133427 && pack4 codes (pos + 8) == 213463007 then tidNameFunctionMagic else 0 -- __reversed__
      200800628 -> if pack4 codes (pos + 4) == 241005284 && pack4 codes (pos + 8) == 222146527 then tidNameFunctionMagic else 0 -- __rtruediv__
      _ -> 0
    13 -> case pack4 codes pos of
      200799462 -> if pack4 codes (pos + 4) == 228325362 && pack4 codes (pos + 8) == 211450719 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 95 then tidNameFunctionMagic else 0 -- __ifloordiv__
      200800614 -> if pack4 codes (pos + 4) == 228325362 && pack4 codes (pos + 8) == 211450719 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 95 then tidNameFunctionMagic else 0 -- __rfloordiv__
      _ -> 0
    14 -> case pack4 codes pos of
      200799735 -> if pack4 codes (pos + 4) == 211383137 && pack4 codes (pos + 8) == 247151219 && pack2 codes (pos + 12) == 12255 then tidNameVariableMagic else 0 -- __kwdefaults__
      _ -> 0
    15 -> case pack4 codes pos of
      200798446 -> if pack4 codes (pos + 4) == 232520289 && pack4 codes (pos + 8) == 245004270 && pack3 codes (pos + 12) == 1896415 then tidNameVariableMagic else 0 -- __annotations__
      200799845 -> if pack4 codes (pos + 4) == 232389224 && pack4 codes (pos + 8) == 200946926 && pack3 codes (pos + 12) == 1912799 then tidNameFunctionMagic else 0 -- __length_hint__
      _ -> 0
    16 -> case pack4 codes pos of
      200799205 -> if pack4 codes (pos + 4) == 244873844 && pack4 codes (pos + 8) == 240808309 && pack4 codes (pos + 12) == 244936671 then tidNameFunctionMagic else 0 -- __getattribute__
      _ -> 0
    17 -> case pack4 codes pos of
      200799470 -> if pack4 codes (pos + 4) == 243085550 && pack4 codes (pos + 8) == 209285608 && pack4 codes (pos + 12) == 213448159 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 95 then tidNameFunctionMagic else 0 -- __instancecheck__
      200800757 -> if pack4 codes (pos + 4) == 207156833 && pack4 codes (pos + 8) == 243069416 && pack4 codes (pos + 12) == 213448159 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 95 then tidNameFunctionMagic else 0 -- __subclasscheck__
      _ -> 0
    _ -> 0

-- ---------------------------------------------------------------------------
-- Tight Zero-Allocation Unboxed ST.while Scanners
-- ---------------------------------------------------------------------------

toLowerAscii :: Int -> Int
toLowerAscii c = if c >= 0x41 && c <= 0x5A then c + 32 else c

scanToNl :: Array Int -> Int -> Int -> Int
scanToNl codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && atEnd codes i endOff /= 0x0A) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanHorizWs :: Array Int -> Int -> Int -> Int
scanHorizWs codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && isHorizWhitespace (atEnd codes i endOff)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanAllWs :: Array Int -> Int -> Int -> Int
scanAllWs codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && isUnicodeWhitespace (atEnd codes i endOff)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanIdentCont :: Array Int -> Int -> Int -> Int
scanIdentCont codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && isUnicodeIdentCont (atEnd codes i endOff)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanWordPlus :: Array Int -> Int -> Int -> Int
scanWordPlus codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && isUnicodeWord (atEnd codes i endOff)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanAsciiDigits :: Array Int -> Int -> Int -> Int
scanAsciiDigits codes start endOff = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < endOff && isDigit (atEnd codes i endOff)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef
