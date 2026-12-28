module Pygments.Lexers.Javascript
  ( lexJavascript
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
  )
import Pygments.Token
  ( tidComment
  , tidCommentHashbang
  , tidCommentMultiline
  , tidCommentSingle
  , tidError
  , tidKeyword
  , tidKeywordConstant
  , tidKeywordDeclaration
  , tidKeywordReserved
  , tidName
  , tidNameBuiltin
  , tidNameException
  , tidNameOther
  , tidNumberBin
  , tidNumberFloat
  , tidNumberHex
  , tidNumberInteger
  , tidNumberOct
  , tidOperator
  , tidOperatorWord
  , tidPunctuation
  , tidStringBacktick
  , tidStringDouble
  , tidStringInterpol
  , tidStringRegex
  , tidStringSingle
  , tidWhitespace
  )

stRoot :: Int
stRoot = 0

stSlashRegex :: Int
stSlashRegex = 1

stBadRegex :: Int
stBadRegex = 2

stInterp :: Int
stInterp = 3

stInterpInside :: Int
stInterpInside = 4

-- | Exact Pygments 2.21.1 JavascriptLexer over unboxed code-unit array.
lexJavascript :: forall r. TokenSink r -> ST r Unit
lexJavascript sink = do
  let len = Array.length sink.codes
  stack <- newStateStack stRoot
  posRef <- STRef.new 0
  ST.while ((\p -> p < len) <$> STRef.read posRef) do
    pos <- STRef.read posRef
    st <- peekState stack
    nextPos <-
      if st == stRoot then stepRoot sink stack pos len
      else if st == stSlashRegex then stepSlashRegex sink stack pos len
      else if st == stInterp then stepInterp sink stack pos len
      else if st == stInterpInside then stepInterpInside sink stack pos len
      else stepBadRegex sink stack pos len
    void (STRef.write nextPos posRef)

-- ---------------------------------------------------------------------------
-- commentsandwhitespace helper
-- ---------------------------------------------------------------------------

tryCommentsAndWs :: forall r. TokenSink r -> Int -> Int -> ST r Int
tryCommentsAndWs sink pos len = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if isUnicodeWhitespace c then do
    let endPos = scanWs codes (pos + 1) len
    emitTok sink tidWhitespace pos endPos
    pure endPos
  else if c == 0x2F then do
    let c1 = atEnd codes (pos + 1) len
    if c1 == 0x2F then do
      let endPos = scanToNl codes (pos + 2) len
      emitTok sink tidCommentSingle pos endPos
      pure endPos
    else if c1 == 0x2A then do
      let closeIdx = scanBlockComment codes (pos + 2) len
      if closeIdx >= 0 then do
        emitTok sink tidCommentMultiline pos (closeIdx + 1)
        pure (closeIdx + 1)
      else pure (-1)
    else pure (-1)
  else if c == 0x3C
    && atEnd codes (pos + 1) len == 0x21
    && atEnd codes (pos + 2) len == 0x2D
    && atEnd codes (pos + 3) len == 0x2D
  then do
    emitTok sink tidComment pos (pos + 4)
    pure (pos + 4)
  else pure (-1)

-- ---------------------------------------------------------------------------
-- State: slashstartsregex & badregex
-- ---------------------------------------------------------------------------

stepSlashRegex :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepSlashRegex sink stack pos len = do
  cw <- tryCommentsAndWs sink pos len
  if cw >= 0 then pure cw
  else do
    let codes = sink.codes
    let c = unsafePartial (Array.unsafeIndex codes pos)
    if c == 0x2F then do
      let reEnd = matchJsRegex codes pos len
      if reEnd > pos then do
        emitTok sink tidStringRegex pos reEnd
        popState stack
        pure reEnd
      else do
        popState stack
        pushState stack stBadRegex
        pure pos
    else do
      popState stack
      pure pos

matchJsRegex :: Array Int -> Int -> Int -> Int
matchJsRegex codes pos len =
  let bodyEnd = scanBody codes (pos + 1) len
  in
    if bodyEnd > pos + 1 && atEnd codes bodyEnd len == 0x2F then
      let
        afterSlash = bodyEnd + 1
        flagEnd = scanRegexFlags codes afterSlash len
      in
        if flagEnd > afterSlash then
          if not (isUnicodeWord (atEnd codes flagEnd len)) then flagEnd else pos
        else
          if not (isUnicodeWord (atEnd codes afterSlash len)) then afterSlash else pos
    else pos

scanBody :: Array Int -> Int -> Int -> Int
scanBody codes start len = ST.run do
  iRef <- STRef.new start
  cntRef <- STRef.new 0
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x2F then do
      cnt <- STRef.read cntRef
      if cnt > 0 then void (STRef.write i resRef) else pure unit
      void (STRef.write len iRef)
    else if c == 0x0A then
      void (STRef.write len iRef)
    else if c == 0x5C then
      if i + 1 < len then do
        _ <- STRef.modify (_ + 1) cntRef
        void (STRef.write (i + 2) iRef)
      else
        void (STRef.write len iRef)
    else if c == 0x5B then do
      let ccEnd = scanCharClass codes (i + 1) len
      if ccEnd >= 0 then do
        _ <- STRef.modify (_ + 1) cntRef
        void (STRef.write (ccEnd + 1) iRef)
      else
        void (STRef.write len iRef)
    else do
      _ <- STRef.modify (_ + 1) cntRef
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

scanCharClass :: Array Int -> Int -> Int -> Int
scanCharClass codes start len = ST.run do
  iRef <- STRef.new start
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x5D then do
      _ <- STRef.write i resRef
      void (STRef.write len iRef)
    else if c == 0x0A then
      void (STRef.write len iRef)
    else if c == 0x5C then
      if i + 1 < len then void (STRef.write (i + 2) iRef)
      else void (STRef.write len iRef)
    else
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

scanRegexFlags :: Array Int -> Int -> Int -> Int
scanRegexFlags codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isRegexFlag (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

isRegexFlag :: Int -> Boolean
isRegexFlag c =
  c == 0x67 || c == 0x69 || c == 0x6D || c == 0x75 || c == 0x79 || c == 0x73 || c == 0x64

stepBadRegex :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepBadRegex sink stack pos _ = do
  let c = unsafePartial (Array.unsafeIndex sink.codes pos)
  if c == 0x0A then do
    emitTok sink tidWhitespace pos (pos + 1)
    popState stack
    pure (pos + 1)
  else do
    emitTok sink tidError pos (pos + 1)
    pure (pos + 1)

-- ---------------------------------------------------------------------------
-- State: interp & interp-inside
-- ---------------------------------------------------------------------------

stepInterp :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepInterp sink stack pos len = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if c == 0x60 then do
    emitTok sink tidStringBacktick pos (pos + 1)
    popState stack
    pure (pos + 1)
  else if c == 0x5C then do
    if pos + 1 < len then do
      emitTok sink tidStringBacktick pos (pos + 2)
      pure (pos + 2)
    else do
      emitTok sink tidError pos (pos + 1)
      pure (pos + 1)
  else if c == 0x24 then do
    if atEnd codes (pos + 1) len == 0x7B then do
      emitTok sink tidStringInterpol pos (pos + 2)
      pushState stack stInterpInside
      pure (pos + 2)
    else do
      emitTok sink tidStringBacktick pos (pos + 1)
      pure (pos + 1)
  else do
    let runEnd = scanInterpRun codes (pos + 1) len
    emitTok sink tidStringBacktick pos runEnd
    pure runEnd

scanInterpRun :: Array Int -> Int -> Int -> Int
scanInterpRun codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && (let c = atEnd codes i len in c /= 0x60 && c /= 0x5C && c /= 0x24)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

stepInterpInside :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepInterpInside sink stack pos len = do
  let c = unsafePartial (Array.unsafeIndex sink.codes pos)
  if c == 0x7D then do
    emitTok sink tidStringInterpol pos (pos + 1)
    popState stack
    pure (pos + 1)
  else
    stepRoot sink stack pos len

-- ---------------------------------------------------------------------------
-- State: root
-- ---------------------------------------------------------------------------

stepRoot :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepRoot sink stack pos len = do
  let codes = sink.codes
  let c = unsafePartial (Array.unsafeIndex codes pos)
  if pos == 0 && c == 0x23 && atEnd codes 1 len == 0x21
    && (atEnd codes 2 len == 0x2F || (atEnd codes 2 len == 0x20 && atEnd codes 3 len == 0x2F))
  then do
    let endPos = scanToNl codes 2 len
    emitTok sink tidCommentHashbang 0 endPos
    pure endPos
  else if (pos == 0 || at codes (pos - 1) len == 0x0A)
    && (isUnicodeWhitespace c || c == 0x2F
        || (c == 0x3C
            && atEnd codes (pos + 1) len == 0x21
            && atEnd codes (pos + 2) len == 0x2D
            && atEnd codes (pos + 3) len == 0x2D))
  then do
    pushState stack stSlashRegex
    pure pos
  else do
    cw <- tryCommentsAndWs sink pos len
    if cw >= 0 then pure cw
    else if isDigit c then
      stepJsNumber sink pos len
    else if c == 0x2E && isDigit (atEnd codes (pos + 1) len) then
      stepJsNumber sink pos len
    else if c == 0x2E && atEnd codes (pos + 1) len == 0x2E && atEnd codes (pos + 2) len == 0x2E then do
      emitTok sink tidPunctuation pos (pos + 3)
      pure (pos + 3)
    else if c == 0x3D && atEnd codes (pos + 1) len == 0x3E then do
      emitTok sink tidPunctuation pos (pos + 2)
      pure (pos + 2)
    else if c == 0x22 then
      stepJsQuotedString sink pos len 0x22 tidStringDouble
    else if c == 0x27 then
      stepJsQuotedString sink pos len 0x27 tidStringSingle
    else if c == 0x60 then do
      emitTok sink tidStringBacktick pos (pos + 1)
      pushState stack stInterp
      pure (pos + 1)
    else if c == 0x7B || c == 0x28 || c == 0x5B || c == 0x3B || c == 0x2C then do
      emitTok sink tidPunctuation pos (pos + 1)
      pushState stack stSlashRegex
      pure (pos + 1)
    else if c == 0x7D || c == 0x29 || c == 0x5D || c == 0x2E then do
      emitTok sink tidPunctuation pos (pos + 1)
      pure (pos + 1)
    else if isJsIdentStart c || (c == 0x5C && atEnd codes (pos + 1) len == 0x75) then
      stepJsIdent sink stack pos len
    else do
      let opLen = matchJsOperator codes pos len
      if opLen > 0 then do
        emitTok sink tidOperator pos (pos + opLen)
        pushState stack stSlashRegex
        pure (pos + opLen)
      else if c == 0x23 && isAsciiIdentStart (atEnd codes (pos + 1) len) then do
        let endPos = scanWordCont codes (pos + 2) len
        emitTok sink tidName pos endPos
        pure endPos
      else do
        emitTok sink tidError pos (pos + 1)
        pure (pos + 1)

matchJsOperator :: Array Int -> Int -> Int -> Int
matchJsOperator codes pos len =
  let
    c = unsafePartial (Array.unsafeIndex codes pos)
    c1 = atEnd codes (pos + 1) len
  in
    case c of
      0x2B -> if c1 == 0x2B || c1 == 0x3D then 2 else 1
      0x2D -> if c1 == 0x2D || c1 == 0x3D then 2 else 1
      0x7E -> 1
      0x3A -> 1
      0x3F -> if c1 == 0x3F then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2) else 1
      0x5C -> if c1 == 0x0A then 1 else 0
      0x3D -> if c1 == 0x3D then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2) else 1
      0x21 -> if c1 == 0x3D then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2) else 1
      0x3C ->
        if c1 == 0x3C then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2)
        else if c1 == 0x3D then 2
        else 1
      0x3E ->
        if c1 == 0x3E then
          let c2 = atEnd codes (pos + 2) len
          in
            if c2 == 0x3E then (if atEnd codes (pos + 3) len == 0x3D then 4 else 3)
            else if c2 == 0x3D then 3
            else 2
        else if c1 == 0x3D then 2
        else 1
      0x2A ->
        if c1 == 0x2A then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2)
        else if c1 == 0x3D then 2
        else 1
      0x7C ->
        if c1 == 0x7C then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2)
        else if c1 == 0x3D then 2
        else 1
      0x26 ->
        if c1 == 0x26 then (if atEnd codes (pos + 2) len == 0x3D then 3 else 2)
        else if c1 == 0x3D then 2
        else 1
      0x25 -> if c1 == 0x3D then 2 else 1
      0x5E -> if c1 == 0x3D then 2 else 1
      0x2F -> if c1 == 0x3D then 2 else 1
      _ -> 0

-- ---------------------------------------------------------------------------
-- JS Numbers
-- ---------------------------------------------------------------------------

stepJsNumber :: forall r. TokenSink r -> Int -> Int -> ST r Int
stepJsNumber sink pos len = do
  let codes = sink.codes
  let c0 = unsafePartial (Array.unsafeIndex codes pos)
  if c0 == 0x2E then do
    let dEnd = scanDigits codes (pos + 1) len
    let eEnd = scanJsExp codes dEnd len
    emitTok sink tidNumberFloat pos eEnd
    pure eEnd
  else if c0 == 0x30 then do
    let c1 = atEnd codes (pos + 1) len
    if (c1 == 0x62 || c1 == 0x42) && isBinDigit (atEnd codes (pos + 2) len) then do
      let bEnd = scanBinDigits codes (pos + 3) len
      let fin = if atEnd codes bEnd len == 0x6E then bEnd + 1 else bEnd
      emitTok sink tidNumberBin pos fin
      pure fin
    else if (c1 == 0x6F || c1 == 0x4F) && isOctDigit (atEnd codes (pos + 2) len) then do
      let oEnd = scanOctDigits codes (pos + 3) len
      let fin = if atEnd codes oEnd len == 0x6E then oEnd + 1 else oEnd
      emitTok sink tidNumberOct pos fin
      pure fin
    else if isOctDigit c1 then do
      let oEnd = scanOctDigits codes (pos + 2) len
      let fin = if atEnd codes oEnd len == 0x6E then oEnd + 1 else oEnd
      emitTok sink tidNumberOct pos fin
      pure fin
    else if (c1 == 0x78 || c1 == 0x58) && isHexDigit (atEnd codes (pos + 2) len) then do
      let hEnd = scanHexDigits codes (pos + 3) len
      let fin = if atEnd codes hEnd len == 0x6E then hEnd + 1 else hEnd
      emitTok sink tidNumberHex pos fin
      pure fin
    else stepJsDecNumber sink pos len
  else stepJsDecNumber sink pos len

stepJsDecNumber :: forall r. TokenSink r -> Int -> Int -> ST r Int
stepJsDecNumber sink pos len = do
  let codes = sink.codes
  let dEnd = scanDigits codes (pos + 1) len
  if atEnd codes dEnd len == 0x6E then do
    emitTok sink tidNumberInteger pos (dEnd + 1)
    pure (dEnd + 1)
  else do
    let fracEnd = if atEnd codes dEnd len == 0x2E then scanDigits codes (dEnd + 1) len else dEnd
    let eEnd = scanJsExp codes fracEnd len
    emitTok sink tidNumberFloat pos eEnd
    pure eEnd

scanJsExp :: Array Int -> Int -> Int -> Int
scanJsExp codes pos len =
  let c = atEnd codes pos len
  in
    if c == 0x65 || c == 0x45 then
      let
        s = atEnd codes (pos + 1) len
        p1 = if s == 0x2B || s == 0x2D then pos + 2 else pos + 1
      in
        if isDigit (atEnd codes p1 len) then scanDigits codes (p1 + 1) len
        else pos
    else pos

-- ---------------------------------------------------------------------------
-- JS Strings ("..." and '...')
-- ---------------------------------------------------------------------------

stepJsQuotedString :: forall r. TokenSink r -> Int -> Int -> Int -> Int -> ST r Int
stepJsQuotedString sink pos len quote tokId = do
  let closeIdx = scanJsStr sink.codes (pos + 1) len quote
  if closeIdx >= 0 then do
    emitTok sink tokId pos (closeIdx + 1)
    pure (closeIdx + 1)
  else do
    emitTok sink tidError pos (pos + 1)
    pure (pos + 1)

scanJsStr :: Array Int -> Int -> Int -> Int -> Int
scanJsStr codes start len quote = ST.run do
  iRef <- STRef.new start
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == quote then do
      _ <- STRef.write i resRef
      void (STRef.write len iRef)
    else if c == 0x5C then
      if i + 1 < len then void (STRef.write (i + 2) iRef)
      else void (STRef.write len iRef)
    else
      void (STRef.write (i + 1) iRef)
  STRef.read resRef

-- ---------------------------------------------------------------------------
-- JS Identifiers, Keywords, Builtins, Exceptions
-- ---------------------------------------------------------------------------

stepJsIdent :: forall r. TokenSink r -> StateStack r -> Int -> Int -> ST r Int
stepJsIdent sink stack pos len = do
  let codes = sink.codes
  let c0 = unsafePartial (Array.unsafeIndex codes pos)
  if c0 == 0x5C then do
    if isJsUniEsc codes pos len then do
      let endPos = scanJsIdentCont codes (pos + 6) len
      emitTok sink tidNameOther pos endPos
      pure endPos
    else do
      emitTok sink tidError pos (pos + 1)
      pure (pos + 1)
  else do
    let wordEnd = scanWordCont codes (pos + 1) len
    let wlen = wordEnd - pos
    let
      kwRes =
        if wlen >= 2 && wlen <= 18 && c0 /= 0x24 then
          matchJsWord codes pos wlen (not (isUnicodeWord (at codes (pos - 1) len)))
        else 0
    if kwRes /= 0 then do
      let tokId = kwRes `mod` 100
      let pushRe = kwRes >= 100
      emitTok sink tokId pos wordEnd
      if pushRe then pushState stack stSlashRegex else pure unit
      pure wordEnd
    else do
      -- Fast guard: only check method shorthand lookahead when followed by '(', '.', '?', or '$'
      let nc = atEnd codes wordEnd len
      let
        methEnd =
          if nc == 0x28 || nc == 0x2E || nc == 0x3F || nc == 0x24 then
            tryJsMethodLookahead codes pos len
          else -1
      if methEnd > pos then do
        emitTok sink tidNameOther pos methEnd
        pushState stack stSlashRegex
        pure methEnd
      else do
        -- Fast guard: skip scanJsIdentCont when next char cannot extend JS_IDENT
        let
          idEnd =
            if nc == 0x24 || nc == 0x5C || nc == 0x200C || nc == 0x200D then
              scanJsIdentCont codes wordEnd len
            else wordEnd
        emitTok sink tidNameOther pos idEnd
        pure idEnd

tryJsMethodLookahead :: Array Int -> Int -> Int -> Int
tryJsMethodLookahead codes pos len =
  let c0 = unsafePartial (Array.unsafeIndex codes pos)
  in
    if not (isAsciiIdentStart c0 || c0 == 0x24) then -1
    else
      let
        maxEnd = if pos + 101 < len then pos + 101 else len
        endPos = scanMethChars codes (pos + 1) maxEnd
      in
        if atEnd codes endPos len == 0x28
          && atEnd codes (endPos + 1) len == 0x29
          && atEnd codes (endPos + 2) len == 0x20
          && atEnd codes (endPos + 3) len == 0x7B
        then endPos
        else -1

scanMethChars :: Array Int -> Int -> Int -> Int
scanMethChars codes start maxEnd = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < maxEnd && (let c = atEnd codes i maxEnd in isUnicodeWord c || c == 0x3F || c == 0x2E || c == 0x24)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

-- | Zero-allocation integer-packed JS keyword / builtin / exception matcher.
-- | Returns `tokId` (no push) or `100 + tokId` (push slashstartsregex), or 0 if plain ident.
matchJsWord :: Array Int -> Int -> Int -> Boolean -> Int
matchJsWord codes pos wlen prevNotWord =
  case wlen of
    2 -> case pack2 codes pos of
      12531 -> if prevNotWord then tidKeywordReserved else 0 -- as
      12911 -> 100 + tidKeyword -- do
      13542 -> 100 + tidKeyword -- if
      13550 -> 100 + tidOperatorWord -- in
      14310 -> 100 + tidKeyword -- of
      _ -> 0
    3 -> case pack3 codes pos of
      1274096 -> tidNameBuiltin -- Map
      1290446 -> tidKeywordConstant -- NaN
      1372916 -> tidNameBuiltin -- Set
      1685490 -> 100 + tidKeyword -- for
      1734516 -> tidKeywordReserved -- int
      1782516 -> 100 + tidKeywordDeclaration -- let
      1815287 -> 100 + tidOperatorWord -- new
      1915257 -> 100 + tidKeyword -- try
      1945842 -> 100 + tidKeywordDeclaration -- var
      _ -> 0
    4 -> case pack4 codes pos of
      144210533 -> tidNameBuiltin -- Date
      154909292 -> tidNameBuiltin -- Intl
      156559310 -> tidNameBuiltin -- JSON
      163084904 -> tidNameBuiltin -- Math
      207518309 -> tidKeywordReserved -- byte
      209222117 -> 100 + tidKeyword -- case
      209334514 -> tidKeywordReserved -- char
      213596645 -> 100 + tidKeyword -- else
      213629677 -> tidKeywordReserved -- enum
      213758188 -> tidNameBuiltin -- eval
      215791597 -> if prevNotWord then tidKeywordReserved else 0 -- from
      217840239 -> tidKeywordReserved -- goto
      228325223 -> tidKeywordReserved -- long
      232617580 -> tidKeywordConstant -- null
      244987123 -> 100 + tidKeyword -- this
      245152485 -> tidKeywordConstant -- true
      249296100 -> 100 + tidOperatorWord -- void
      251296360 -> 100 + tidKeywordDeclaration -- with
      _ -> 0
    5 -> case pack4 codes pos of
      138197345 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 121 then tidNameBuiltin else 0 -- Array
      146585967 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 114 then tidNameException else 0 -- Error
      169654264 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 121 then tidNameBuiltin else 0 -- Proxy
      205323502 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 99 then 100 + tidKeyword else 0 -- async
      205385961 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then 100 + tidKeyword else 0 -- await
      207401697 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 107 then 100 + tidKeyword else 0 -- break
      209222243 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 104 then 100 + tidKeyword else 0 -- catch
      209400051 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 115 then 100 + tidKeywordDeclaration else 0 -- class
      209450867 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then 100 + tidKeywordDeclaration else 0 -- const
      215512691 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then tidKeywordConstant else 0 -- false
      215644001 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 108 then tidKeywordReserved else 0 -- final
      215693281 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then tidKeywordReserved else 0 -- float
      222095201 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 78 then tidNameBuiltin else 0 -- isNaN
      242890738 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 116 then tidKeywordReserved else 0 -- short
      243103845 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 114 then 100 + tidKeyword else 0 -- super
      244988271 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 119 then 100 + tidKeyword else 0 -- throw
      251278572 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 101 then 100 + tidKeyword else 0 -- while
      255488748 -> if unsafePartial (Array.unsafeIndex codes (pos + 4)) == 100 then 100 + tidKeyword else 0 -- yield
      _ -> 0
    6 -> case pack4 codes pos of
      140145609 -> if pack2 codes (pos + 4) == 14196 then tidNameBuiltin else 0 -- BigInt
      165508834 -> if pack2 codes (pos + 4) == 13042 then tidNameBuiltin else 0 -- Number
      167294309 -> if pack2 codes (pos + 4) == 12788 then tidNameBuiltin else 0 -- Object
      173634501 -> if pack2 codes (pos + 4) == 15472 then tidNameBuiltin else 0 -- RegExp
      175978857 -> if pack2 codes (pos + 4) == 14183 then tidNameBuiltin else 0 -- String
      176060130 -> if pack2 codes (pos + 4) == 14316 then tidNameBuiltin else 0 -- Symbol
      211383909 -> if pack2 codes (pos + 4) == 14949 then 100 + tidOperatorWord else 0 -- delete
      211548898 -> if pack2 codes (pos + 4) == 13925 then tidKeywordReserved else 0 -- double
      213792879 -> if pack2 codes (pos + 4) == 14708 then 100 + tidKeyword else 0 -- export
      217790434 -> if pack2 codes (pos + 4) == 12524 then tidNameBuiltin else 0 -- global
      222001263 -> if pack2 codes (pos + 4) == 14708 then 100 + tidKeyword else 0 -- import
      232290921 -> if pack2 codes (pos + 4) == 15205 then tidKeywordReserved else 0 -- native
      236810604 -> if pack2 codes (pos + 4) == 13539 then tidKeywordReserved else 0 -- public
      240745077 -> if pack2 codes (pos + 4) == 14702 then 100 + tidKeyword else 0 -- return
      243085556 -> if pack2 codes (pos + 4) == 13539 then 100 + tidKeyword else 0 -- static
      243135732 -> if pack2 codes (pos + 4) == 12776 then 100 + tidKeyword else 0 -- switch
      244988271 -> if pack2 codes (pos + 4) == 15347 then tidKeywordReserved else 0 -- throws
      245266533 -> if pack2 codes (pos + 4) == 14310 then 100 + tidOperatorWord else 0 -- typeof
      251295588 -> if pack2 codes (pos + 4) == 14327 then tidNameBuiltin else 0 -- window
      _ -> 0
    7 -> case pack4 codes pos of
      138229741 -> if pack3 codes (pos + 4) == 1733107 then tidNameBuiltin else 0 -- Atomics
      140244972 -> if pack3 codes (pos + 4) == 1667310 then tidNameBuiltin else 0 -- Boolean
      169654253 -> if pack3 codes (pos + 4) == 1735141 then tidNameBuiltin else 0 -- Promise
      173634412 -> if pack3 codes (pos + 4) == 1667572 then tidNameBuiltin else 0 -- Reflect
      184119531 -> if pack3 codes (pos + 4) == 1274096 then tidNameBuiltin else (if pack3 codes (pos + 4) == 1372916 then tidNameBuiltin else 0) -- WeakMap, WeakSet
      207353836 -> if pack3 codes (pos + 4) == 1667310 then tidKeywordReserved else 0 -- boolean
      211383137 -> if pack3 codes (pos + 4) == 1930868 then 100 + tidKeyword else 0 -- default
      213793381 -> if pack3 codes (pos + 4) == 1815155 then 100 + tidKeyword else 0 -- extends
      215644001 -> if pack3 codes (pos + 4) == 1783417 then 100 + tidKeyword else 0 -- finally
      236483051 -> if pack3 codes (pos + 4) == 1602533 then tidKeywordReserved else 0 -- package
      236762358 -> if pack3 codes (pos + 4) == 1604197 then tidKeywordReserved else 0 -- private
      _ -> 0
    8 -> case pack4 codes pos of
      144210529 -> if pack4 codes (pos + 4) == 182088439 then tidNameBuiltin else 0 -- DataView
      148731747 -> if pack4 codes (pos + 4) == 245004270 then tidNameBuiltin else 0 -- Function
      154907497 -> if pack4 codes (pos + 4) == 232422009 then tidKeywordConstant else 0 -- Infinity
      179610821 -> if pack4 codes (pos + 4) == 240957426 then tidNameException else 0 -- URIError
      205044212 -> if pack4 codes (pos + 4) == 240677364 then tidKeywordReserved else 0 -- abstract
      209450868 -> if pack4 codes (pos + 4) == 222018277 then 100 + tidKeyword else 0 -- continue
      211382645 -> if pack4 codes (pos + 4) == 217707250 then 100 + tidKeyword else 0 -- debugger
      211546613 -> if pack4 codes (pos + 4) == 230258548 then tidNameBuiltin else 0 -- document
      215840611 -> if pack4 codes (pos + 4) == 245004270 then 100 + tidKeywordDeclaration else 0 -- function
      222094185 -> if pack4 codes (pos + 4) == 232421989 then tidNameBuiltin else 0 -- isFinite
      236484979 -> if pack4 codes (pos + 4) == 213022580 then tidNameBuiltin else 0 -- parseInt
      249296481 -> if pack4 codes (pos + 4) == 245003877 then tidKeywordReserved else 0 -- volatile
      _ -> 0
    9 -> case pack4 codes pos of
      146649324 -> if pack4 codes (pos + 4) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 114 then tidNameException else 0 -- EvalError
      154909240 -> if pack4 codes (pos + 4) == 138197345 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 121 then tidNameBuiltin else 0 -- Int8Array
      178157669 -> if pack4 codes (pos + 4) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 114 then tidNameException else 0 -- TypeError
      205304821 -> if pack4 codes (pos + 4) == 230258548 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 115 then tidNameBuiltin else 0 -- arguments
      211382767 -> if pack4 codes (pos + 4) == 211380946 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 73 then tidNameBuiltin else 0 -- decodeURI
      213627375 -> if pack4 codes (pos + 4) == 211380946 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 73 then tidNameBuiltin else 0 -- encodeURI
      222018149 -> if pack4 codes (pos + 4) == 240759011 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 101 then tidKeywordReserved else 0 -- interface
      236763124 -> if pack4 codes (pos + 4) == 213449317 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 100 then tidKeywordReserved else 0 -- protected
      245149934 -> if pack4 codes (pos + 4) == 242905838 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 116 then tidKeywordReserved else 0 -- transient
      247181925 -> if pack4 codes (pos + 4) == 215644005 && unsafePartial (Array.unsafeIndex codes (pos + 8)) == 100 then tidKeywordConstant else 0 -- undefined
      _ -> 0
    10 -> case pack4 codes pos of
      154909233 -> if pack4 codes (pos + 4) == 114325874 && pack2 codes (pos + 8) == 12537 then tidNameBuiltin else 0 -- Int16Array
      154909235 -> if pack4 codes (pos + 4) == 105937266 && pack2 codes (pos + 8) == 12537 then tidNameBuiltin else 0 -- Int32Array
      173569895 -> if pack4 codes (pos + 4) == 212957554 && pack2 codes (pos + 8) == 14322 then tidNameException else 0 -- RangeError
      179992436 -> if pack4 codes (pos + 4) == 118520178 && pack2 codes (pos + 8) == 12537 then tidNameBuiltin else 0 -- Uint8Array
      217790434 -> if pack4 codes (pos + 4) == 205204072 && pack2 codes (pos + 8) == 13555 then tidNameBuiltin else 0 -- globalThis
      222001260 -> if pack4 codes (pos + 4) == 213611246 && pack2 codes (pos + 8) == 14963 then tidKeywordReserved else 0 -- implements
      222018036 -> if pack4 codes (pos + 4) == 205238757 && pack2 codes (pos + 8) == 14310 then 100 + tidOperatorWord else 0 -- instanceof
      236484979 -> if pack4 codes (pos + 4) == 212973167 && pack2 codes (pos + 8) == 12532 then tidNameBuiltin else 0 -- parseFloat
      _ -> 0
    11 -> case pack4 codes pos of
      138197345 -> if pack4 codes (pos + 4) == 254851814 && pack3 codes (pos + 8) == 1684210 then tidNameBuiltin else 0 -- ArrayBuffer
      176060276 -> if pack4 codes (pos + 4) == 205398770 && pack3 codes (pos + 8) == 1882098 then tidNameException else 0 -- SyntaxError
      179992436 -> if pack4 codes (pos + 4) == 103653618 && pack3 codes (pos + 8) == 1880313 then tidNameBuiltin else (if pack4 codes (pos + 4) == 107782386 && pack3 codes (pos + 8) == 1880313 then tidNameBuiltin else 0) -- Uint16Array, Uint32Array
      209450867 -> if pack4 codes (pos + 4) == 245152483 && pack3 codes (pos + 8) == 1914866 then (if prevNotWord then tidKeywordReserved else 0) else 0 -- constructor
      _ -> 0
    12 -> case pack4 codes pos of
      148584417 -> if pack4 codes (pos + 4) == 244111681 && pack4 codes (pos + 8) == 240955641 then tidNameBuiltin else (if pack4 codes (pos + 4) == 244161089 && pack4 codes (pos + 8) == 240955641 then tidNameBuiltin else 0) -- Float32Array, Float64Array
      243169123 -> if pack4 codes (pos + 4) == 219985902 && pack4 codes (pos + 8) == 222212836 then tidKeywordReserved else 0 -- synchronized
      _ -> 0
    13 -> case pack4 codes pos of
      140145609 -> if pack4 codes (pos + 4) == 232594228 && pack4 codes (pos + 8) == 138197345 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 121 then tidNameBuiltin else 0 -- BigInt64Array
      154909285 -> if pack4 codes (pos + 4) == 240890092 && pack4 codes (pos + 8) == 146585967 && unsafePartial (Array.unsafeIndex codes (pos + 12)) == 114 then tidNameException else 0 -- InternalError
      _ -> 0
    14 -> case pack4 codes pos of
      140145621 -> if pack4 codes (pos + 4) == 222018102 && pack4 codes (pos + 8) == 110131570 && pack2 codes (pos + 12) == 12537 then tidNameBuiltin else 0 -- BigUint64Array
      173634405 -> if pack4 codes (pos + 4) == 240744291 && pack4 codes (pos + 8) == 212957554 && pack2 codes (pos + 12) == 14322 then tidNameException else 0 -- ReferenceError
      _ -> 0
    17 -> case pack4 codes pos of
      179992436 -> if pack4 codes (pos + 4) == 118552161 && pack4 codes (pos + 8) == 230437604 && pack4 codes (pos + 12) == 138197345 && unsafePartial (Array.unsafeIndex codes (pos + 16)) == 121 then tidNameBuiltin else 0 -- Uint8ClampedArray
      _ -> 0
    18 -> case pack4 codes pos of
      211382767 -> if pack4 codes (pos + 4) == 211380946 && pack4 codes (pos + 8) == 154204141 && pack4 codes (pos + 12) == 236713829 && pack2 codes (pos + 16) == 14196 then tidNameBuiltin else 0 -- decodeURIComponent
      213627375 -> if pack4 codes (pos + 4) == 211380946 && pack4 codes (pos + 8) == 154204141 && pack4 codes (pos + 12) == 236713829 && pack2 codes (pos + 16) == 14196 then tidNameBuiltin else 0 -- encodeURIComponent
      _ -> 0
    _ -> 0

-- ---------------------------------------------------------------------------
-- Tight Zero-Allocation Unboxed ST.while Scanners
-- ---------------------------------------------------------------------------

isAsciiIdentStart :: Int -> Boolean
isAsciiIdentStart c =
  (c >= 0x61 && c <= 0x7A) || (c >= 0x41 && c <= 0x5A) || c == 0x5F

isJsIdentStart :: Int -> Boolean
isJsIdentStart c = c == 0x24 || isUnicodeIdentStart c

isJsIdentPart :: Int -> Boolean
isJsIdentPart c = c == 0x24 || c == 0x200C || c == 0x200D || isUnicodeIdentCont c

isJsUniEsc :: Array Int -> Int -> Int -> Boolean
isJsUniEsc codes pos len =
  atEnd codes pos len == 0x5C
    && atEnd codes (pos + 1) len == 0x75
    && isHexDigit (atEnd codes (pos + 2) len)
    && isHexDigit (atEnd codes (pos + 3) len)
    && isHexDigit (atEnd codes (pos + 4) len)
    && isHexDigit (atEnd codes (pos + 5) len)

scanJsIdentCont :: Array Int -> Int -> Int -> Int
scanJsIdentCont codes start len = ST.run do
  iRef <- STRef.new start
  doneRef <- STRef.new false
  ST.while ((\d -> not d) <$> STRef.read doneRef) do
    i <- STRef.read iRef
    if i < len then do
      let c = unsafePartial (Array.unsafeIndex codes i)
      if isJsIdentPart c then void (STRef.write (i + 1) iRef)
      else if c == 0x5C && isJsUniEsc codes i len then void (STRef.write (i + 6) iRef)
      else void (STRef.write true doneRef)
    else void (STRef.write true doneRef)
  STRef.read iRef

scanWordCont :: Array Int -> Int -> Int -> Int
scanWordCont codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isUnicodeWord (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanWs :: Array Int -> Int -> Int -> Int
scanWs codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isUnicodeWhitespace (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanToNl :: Array Int -> Int -> Int -> Int
scanToNl codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && atEnd codes i len /= 0x0A) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanBlockComment :: Array Int -> Int -> Int -> Int
scanBlockComment codes start len = ST.run do
  iRef <- STRef.new start
  starRef <- STRef.new false
  resRef <- STRef.new (-1)
  ST.while ((\i -> i < len) <$> STRef.read iRef) do
    i <- STRef.read iRef
    let c = unsafePartial (Array.unsafeIndex codes i)
    if c == 0x2A then do
      _ <- STRef.write true starRef
      void (STRef.write (i + 1) iRef)
    else do
      saw <- STRef.read starRef
      if saw && c == 0x2F then do
        _ <- STRef.write i resRef
        void (STRef.write len iRef)
      else do
        _ <- STRef.write false starRef
        void (STRef.write (i + 1) iRef)
  STRef.read resRef

scanDigits :: Array Int -> Int -> Int -> Int
scanDigits codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isDigit (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanBinDigits :: Array Int -> Int -> Int -> Int
scanBinDigits codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isBinDigit (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanOctDigits :: Array Int -> Int -> Int -> Int
scanOctDigits codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isOctDigit (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef

scanHexDigits :: Array Int -> Int -> Int -> Int
scanHexDigits codes start len = ST.run do
  iRef <- STRef.new start
  ST.while ((\i -> i < len && isHexDigit (atEnd codes i len)) <$> STRef.read iRef) do
    void (STRef.modify (_ + 1) iRef)
  STRef.read iRef
