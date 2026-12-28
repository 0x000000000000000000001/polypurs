module PostCSS.Parser
  ( parse
  , parseSource
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.&.), (.|.), zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Data.String.Common as SCommon
import Data.String.Pattern (Pattern(..))
import Partial.Unsafe (unsafePartial)
import PostCSS.Ast
  ( CssSyntaxError
  , Node(..)
  , RawValue(..)
  , Root
  , bitAfter
  , bitAfterName
  , bitBefore
  , bitBetween
  , bitImportant
  , bitLeft
  , bitOwnSemicolon
  , bitRight
  , bitSemicolon
  , hasFlag
  , setFlag
  )
import PostCSS.Source
  ( Source
  , byteAt
  , fromString
  , isAtEndByte
  , isBangSpan
  , isBareImportantSpan
  , isImportantSpan
  , isProgidSpan
  , isSingleCtrlByte
  , isSpaceByte
  , isUrlPrevByte
  , jsWhitespaceWidth
  , sliceSpan
  , sliceText
  , spanContainsByte
  , spanHasWordChar
  , spanLastByte
  , startsWithDoubleDash
  , syntaxErrorAt
  , syntaxErrorRange
  )
import PostCSS.Tokenizer
  ( scanBackslashEnd
  , scanParenOrBad
  , scanWordEnd
  , singleCtrlTag
  , tkAtWord
  , tkBrackets
  , tkCloseCurly
  , tkCloseParen
  , tkCloseSquare
  , tkColon
  , tkComment
  , tkErrUnclosedBracket
  , tkErrUnclosedComment
  , tkErrUnclosedString
  , tkOpenCurly
  , tkOpenParen
  , tkOpenSquare
  , tkSemicolon
  , tkSpace
  , tkString
  , tkWord
  )

-- | Local `__vborrow` `&[i32]` monotonic `+1` scanners (get `get_unchecked` + `i32` in purust,
-- | avoiding cross-module `bytes.clone()` and per-byte bounds checks).
scanSpaceEnd :: Array Int -> Int -> Int -> Int
scanSpaceEnd bytes len i
  | i >= len = i
  | otherwise =
      let b = byteAt bytes i
      in if isSpaceByte b then scanSpaceEnd bytes len (i + 1) else i

scanAtWordEnd :: Array Int -> Int -> Int -> Int
scanAtWordEnd bytes len i
  | i >= len = i
  | otherwise =
      let b = byteAt bytes i
      in if isAtEndByte b then i else scanAtWordEnd bytes len (i + 1)

findCommentEndLoop :: Array Int -> Int -> Int -> Int
findCommentEndLoop bytes limit i
  | i >= limit = -1
  | otherwise =
      let b = byteAt bytes i
      in
        if b == 42 then
          if byteAt bytes (i + 1) == 47 then i
          else findCommentEndLoop bytes limit (i + 1)
        else findCommentEndLoop bytes limit (i + 1)

findCommentEnd :: Array Int -> Int -> Int -> Int
findCommentEnd bytes len start = findCommentEndLoop bytes (len - 1) start

isQuotedAfterLocal :: Array Int -> Int -> Int -> Boolean
isQuotedAfterLocal bytes len i
  | i >= len = false
  | otherwise =
      let b = byteAt bytes i
      in
        if isSpaceByte b then isQuotedAfterLocal bytes len (i + 1)
        else b == 34 || b == 39

isUnquotedUrl :: Array Int -> Int -> Int -> Int -> Boolean
isUnquotedUrl bytes baseOff len pos =
  if pos - baseOff < 3 then false
  else
    let l = byteAt bytes (pos - 1) .|. 32
    in
      if l /= 108 then false
      else
        let
          r = byteAt bytes (pos - 2) .|. 32
          u = byteAt bytes (pos - 3) .|. 32
        in
          if r /= 114 || u /= 117 then false
          else
            let
              prevOk =
                if pos - baseOff == 3 then true
                else isUrlPrevByte (byteAt bytes (pos - 4))
            in
              if not prevOk then false
              else not (isQuotedAfterLocal bytes len (pos + 1))

-- | Local `__vborrow` `&[i32]` unescaped delimiter scanner (avoids cross-module `bytes.clone()` in purust).
findUnescapedByte :: Array Int -> Int -> Int -> Int -> Int
findUnescapedByte bytes len i target
  | i >= len = -1
  | otherwise =
      let b = byteAt bytes i
      in
        if b == target then i
        else if b == 92 then
          if i + 1 < len then findUnescapedByte bytes len (i + 2) target else -1
        else findUnescapedByte bytes len (i + 1) target

-- | Monotonic `+1` inner scanner for ordinary CSS declaration value bytes (incl. ASCII space).
-- | Gets `get_unchecked` + `i32` in purust! Stops at `;`, `!`, `(`, `)`, `"`, `'`, `/`, `\`,
-- | `:`, `[`, `]`, `{`, `}`, and non-space control whitespace (`\t`, `\n`, `\r`, `\f`).
scanSafeValBytes :: Array Int -> Int -> Int -> Int
scanSafeValBytes bytes len i
  | i >= len = i
  | otherwise =
      let c = byteAt bytes i
      in
        if (c >= 94 && c <= 122) || c == 32 || (c >= 42 && c <= 57 && c /= 47) || (c >= 60 && c <= 90) || (c >= 35 && c <= 38) then
          scanSafeValBytes bytes len (i + 1)
        else i

-- | Monotonic `+1` inner scanner for ordinary CSS selector / at-rule parameter bytes (incl. `:` and space).
-- | Gets `get_unchecked` + `i32` in purust! Stops at `{`, `}`, `;`, `"`, `'`, `(`, `)`, `/`, `\`, `[`, `]`.
scanSafeRuleBytes :: Array Int -> Int -> Int -> Int
scanSafeRuleBytes bytes len i
  | i >= len = i
  | otherwise =
      let c = byteAt bytes i
      in
        if (c >= 94 && c <= 122) || c == 32 || (c >= 42 && c <= 58 && c /= 47) || (c >= 60 && c <= 90) || (c >= 35 && c <= 38) then
          scanSafeRuleBytes bytes len (i + 1)
        else i

-- | Pure O(1) decode of fused whitespace code from `scanLeafDecls`.
wsFromCode :: Int -> String
wsFromCode code =
  if code == 1 then "\n    "
  else if code == 2 then "\n  "
  else if code == 3 then "\n      "
  else if code == 4 then "\n"
  else if code == 5 then " "
  else "\n\t"

-- Compact ADT stack frame (zero BoxRec map allocations in gopurs).
data Frame r
  = RootFrame (STArray r Node)
  | RuleFrame (STArray r Node) String String String (Maybe RawValue) Int Int
  | AtRuleFrame (STArray r Node) String String String String String (Maybe RawValue) Int Int

frameChildren :: forall r. Frame r -> STArray r Node
frameChildren = case _ of
  RootFrame ch -> ch
  RuleFrame ch _ _ _ _ _ _ -> ch
  AtRuleFrame ch _ _ _ _ _ _ _ _ -> ch

frameStartOffset :: forall r. Frame r -> Int
frameStartOffset = case _ of
  RootFrame _ -> 0
  RuleFrame _ _ _ _ _ _ s -> s
  AtRuleFrame _ _ _ _ _ _ _ _ s -> s

-- Compact mutable parser state (rarely mutated fields live in STRefs;
-- hot whitespace span [spStart, spEnd) and `semi` stay unboxed in `parseLoop`).
type ParserState r =
  { src :: Source
  , raw :: String
  , lastBadRef :: STRef r Int
  , spStartRef :: STRef r Int
  , spEndRef :: STRef r Int
  , spExtraRef :: STRef r String
  , semiRef :: STRef r Boolean
  , frames :: STArray r (Frame r)
  , errRef :: STRef r (Maybe CssSyntaxError)
  }

tokKind :: Array Int -> Int -> Int
tokKind arr i = unsafePartial (Array.unsafeIndex arr i)

tokPos :: Array Int -> Int -> Int
tokPos arr i = unsafePartial (Array.unsafeIndex arr i)

parse :: String -> Either CssSyntaxError Root
parse css = parseSource (fromString css)

-- | Fused single-pass streaming PostCSS parser.
-- | Scans clean declarations (including quoted strings, unquoted `url(...)`, custom properties,
-- | and `!important`), clean rule selectors (including escapes and attribute selectors), and
-- | clean at-rules directly from bytes with zero intermediate token arrays. Falls back
-- | seamlessly to an exact local PostCSS token buffer for comments-in-headers, IE hacks,
-- | missing semicolons, and all syntax errors.
parseSource :: Source -> Either CssSyntaxError Root
parseSource src = ST.run do
  rootChildren <- STArray.new
  frames <- STArray.new
  _ <- STArray.push (RootFrame rootChildren) frames
  lastBadRef <- STRef.new (-1)
  spStartRef <- STRef.new (-1)
  spEndRef <- STRef.new (-1)
  spExtraRef <- STRef.new ""
  semiRef <- STRef.new false
  errRef <- STRef.new Nothing
  let
    st =
      { src
      , raw: src.raw
      , lastBadRef
      , spStartRef
      , spEndRef
      , spExtraRef
      , semiRef
      , frames
      , errRef
      }
  parseLoop st src.bytes src.isAscii src.len src.baseOffset rootChildren src.baseOffset (-1) (-1) false false
  mErr <- STRef.read errRef
  case mErr of
    Just err -> pure (Left err)
    Nothing -> finishFile st

-- | Pure O(1) lookup for common ASCII whitespace/punctuation spans.
-- | Takes NO `String` parameter so purust never clones `raw` or calls `is_ascii_fast()` on hit.
-- | Returns `""` on miss (caller falls back to `SCU.slice`).
internAsciiWs :: Array Int -> Int -> Int -> String
internAsciiWs bytes start end =
  let
    n = end - start
    b0 = byteAt bytes start
  in
    if n == 1 then
      if b0 == 32 then " "
      else if b0 == 10 then "\n"
      else if b0 == 58 then ":"
      else ""
    else if b0 == 10 then
      if n == 5 then
        if byteAt bytes (start + 1) == 32
          && byteAt bytes (start + 2) == 32
          && byteAt bytes (start + 3) == 32
          && byteAt bytes (start + 4) == 32 then "\n    "
        else ""
      else if n == 3 then
        if byteAt bytes (start + 1) == 32 && byteAt bytes (start + 2) == 32 then "\n  "
        else ""
      else if n == 7 then
        if byteAt bytes (start + 1) == 32
          && byteAt bytes (start + 2) == 32
          && byteAt bytes (start + 3) == 32
          && byteAt bytes (start + 4) == 32
          && byteAt bytes (start + 5) == 32
          && byteAt bytes (start + 6) == 32 then "\n      "
        else ""
      else if n == 2 then
        let b1 = byteAt bytes (start + 1)
        in if b1 == 10 then "\n\n"
           else if b1 == 32 then "\n "
           else if b1 == 9 then "\n\t"
           else ""
      else if n == 4 then
        if byteAt bytes (start + 1) == 10
          && byteAt bytes (start + 2) == 32
          && byteAt bytes (start + 3) == 32 then "\n\n  "
        else ""
      else if n == 6 then
        if byteAt bytes (start + 1) == 10
          && byteAt bytes (start + 2) == 32
          && byteAt bytes (start + 3) == 32
          && byteAt bytes (start + 4) == 32
          && byteAt bytes (start + 5) == 32 then "\n\n    "
        else ""
      else ""
    else if n == 2 then
      let b1 = byteAt bytes (start + 1)
      in if b0 == 58 && b1 == 32 then ": "
         else if b0 == 32 && b1 == 32 then "  "
         else if b0 == 13 && b1 == 10 then "\r\n"
         else ""
    else ""

-- | Flush unboxed loop whitespace/semi state into `st` before calling a slow-path helper.
flushLoopState :: forall r. ParserState r -> Int -> Int -> Boolean -> ST r Unit
flushLoopState st spS spE semi = do
  _ <- STRef.write spS st.spStartRef
  _ <- STRef.write spE st.spEndRef
  _ <- STRef.write semi st.semiRef
  pure unit

-- | Fast whitespace consumer (always returns directly via Exec_ in gopurs with zero closures,
-- | preserving 100% `continue parseLoop` TCO).
consumeBefore :: forall r. ParserState r -> Array Int -> Boolean -> Int -> Int -> Boolean -> ST r String
consumeBefore st bytes isAscii spS spE hasExtra = do
  if not hasExtra then do
    if spS == -1 then pure ""
    else if isAscii then do
      let ws = internAsciiWs bytes spS spE
      pure (if ws /= "" then ws else SCU.slice spS spE st.raw)
    else pure (sliceSpan st.src spS spE)
  else do
    extra <- STRef.read st.spExtraRef
    _ <- STRef.write "" st.spExtraRef
    if spS == -1 then pure extra
    else if isAscii then do
      let ws = internAsciiWs bytes spS spE
      pure (extra <> if ws /= "" then ws else SCU.slice spS spE st.raw)
    else pure (extra <> sliceSpan st.src spS spE)

-- | Zero-closure `do`-headed streaming parser main loop with unboxed whitespace span,
-- | direct ASCII `st.raw` slicing, and 100% full TCO across purjs, gopurs, and purust.
parseLoop
  :: forall r
   . ParserState r
  -> Array Int
  -> Boolean
  -> Int
  -> Int
  -> STArray r Node
  -> Int
  -> Int
  -> Int
  -> Boolean
  -> Boolean
  -> ST r Unit
parseLoop st bytes isAscii len baseOff curChildren pos spS spE semi hasExtra = do
  if pos >= len then
    flushLoopState st spS spE semi
  else do
    let b = byteAt bytes pos
    if isSpaceByte b then do
      let next = scanSpaceEnd bytes len (pos + 1)
      if spE == -1 then
        parseLoop st bytes isAscii len baseOff curChildren next pos next semi hasExtra
      else if spE == pos then
        parseLoop st bytes isAscii len baseOff curChildren next spS next semi hasExtra
      else do
        prev <- consumeBefore st bytes isAscii spS spE hasExtra
        let
          seg =
            if isAscii then
              let ws = internAsciiWs bytes pos next
              in if ws /= "" then ws else SCU.slice pos next st.raw
            else sliceSpan st.src pos next
        _ <- STRef.write (prev <> seg) st.spExtraRef
        parseLoop st bytes isAscii len baseOff curChildren next (-1) (-1) semi true
    else if b == 125 then do
      -- '}' close block
      afterStr <- consumeBefore st bytes isAscii spS spE hasExtra
      mParent <- handleEndByteFast st pos afterStr semi
      case mParent of
        Nothing -> pure unit
        Just parentChildren ->
          parseLoop st bytes isAscii len baseOff parentChildren (pos + 1) (-1) (-1) false false
    else if b == 59 then do
      -- ';' free semicolon
      flushLoopState st spS spE semi
      handleFreeSemicolonByte st curChildren pos
      spS' <- STRef.read st.spStartRef
      spE' <- STRef.read st.spEndRef
      ex' <- STRef.read st.spExtraRef
      parseLoop st bytes isAscii len baseOff curChildren (pos + 1) spS' spE' semi (ex' /= "")
    else if b == 123 then do
      -- '{' nameless rule
      before <- consumeBefore st bytes isAscii spS spE hasExtra
      nextChildren <- handleEmptyRuleFast st pos before
      parseLoop st bytes isAscii len baseOff nextChildren (pos + 1) (-1) (-1) false false
    else if b == 64 then do
      -- '@' at-rule: try zero-allocation fast at-rule first
      let atEnd = scanAtWordEnd bytes len (pos + 1)
      if atEnd - pos > 1 then do
        let fastAt = scanFastAtRuleEnd bytes baseOff len atEnd 0 0
        if fastAt >= 0 then do
          let
            termPos = fastAt `zshr` 1
            isBlock = (fastAt .&. 1) /= 0
            pTrimEnd = trimAsciiSpacesBack bytes atEnd termPos
            name = if isAscii then SCU.slice (pos + 1) atEnd st.raw else sliceText st.src (pos + 1) atEnd
            between =
              if pTrimEnd >= termPos then ""
              else if isAscii then
                let ws = internAsciiWs bytes pTrimEnd termPos
                in if ws /= "" then ws else SCU.slice pTrimEnd termPos st.raw
              else sliceSpan st.src pTrimEnd termPos
            pTrimStart = if pTrimEnd > atEnd then skipAsciiSpaces bytes pTrimEnd atEnd else atEnd
            afterName =
              if pTrimEnd > atEnd then
                if atEnd >= pTrimStart then ""
                else if isAscii then
                  let ws = internAsciiWs bytes atEnd pTrimStart
                  in if ws /= "" then ws else SCU.slice atEnd pTrimStart st.raw
                else sliceSpan st.src atEnd pTrimStart
              else ""
            params =
              if pTrimEnd > atEnd then
                if isAscii then SCU.slice pTrimStart pTrimEnd st.raw else sliceText st.src pTrimStart pTrimEnd
              else ""
          before <- consumeBefore st bytes isAscii spS spE hasExtra
          if isBlock then do
            children <- STArray.new
            _ <- STArray.push (AtRuleFrame children name params before between afterName Nothing (bitBefore .|. bitBetween .|. bitAfterName) pos) st.frames
            parseLoop st bytes isAscii len baseOff children (termPos + 1) (-1) (-1) false false
          else do
            _ <- STArray.push (NodeAtRule name params Nothing before between afterName "" false Nothing (bitBefore .|. bitBetween .|. bitAfterName) pos (termPos + 1)) curChildren
            parseLoop st bytes isAscii len baseOff curChildren (termPos + 1) (-1) (-1) true false
        else do
          flushLoopState st spS spE semi
          nextPos <- handleAtRuleStream st curChildren pos
          if nextPos < 0 then pure unit
          else do
            topCh <- topChildren st
            spS' <- STRef.read st.spStartRef
            spE' <- STRef.read st.spEndRef
            semi' <- STRef.read st.semiRef
            ex' <- STRef.read st.spExtraRef
            parseLoop st bytes isAscii len baseOff topCh nextPos spS' spE' semi' (ex' /= "")
      else
        setError st (syntaxErrorRange st.src "At-rule without name" pos atEnd)
    else if b == 47 then do
      let
        isComment =
          if pos + 1 < len then byteAt bytes (pos + 1) == 42
          else false
      if isComment then do
        let closeStar = findCommentEnd bytes len (pos + 2)
        if closeStar < 0 then
          setError st (syntaxErrorAt st.src "Unclosed comment" pos)
        else do
          let endPos = closeStar + 2
          before <- consumeBefore st bytes isAscii spS spE hasExtra
          handleCommentFast st curChildren pos endPos before
          parseLoop st bytes isAscii len baseOff curChildren endPos (-1) (-1) semi false
      else do
        flushLoopState st spS spE semi
        nextPos <- handleOtherStream st curChildren pos
        if nextPos < 0 then pure unit
        else do
          topCh <- topChildren st
          spS' <- STRef.read st.spStartRef
          spE' <- STRef.read st.spEndRef
          semi' <- STRef.read st.semiRef
          ex' <- STRef.read st.spExtraRef
          parseLoop st bytes isAscii len baseOff topCh nextPos spS' spE' semi' (ex' /= "")
    else do
      -- Compact fast-path dispatch keeps parseLoop small for 100% TCO & Exec_ inlining in gopurs:
      --   tag 0 = fast decl (semi=true), tag 1 = opened RuleFrame (semi=false), tag 2 = closed leaf Rule (semi=false)
      fastRes <- tryFastStmt st bytes isAscii len baseOff curChildren pos b spS spE hasExtra
      if fastRes >= 0 then do
        let
          nextPos = fastRes `zshr` 2
          tag = fastRes .&. 3
        if tag == 0 then
          parseLoop st bytes isAscii len baseOff curChildren nextPos (-1) (-1) true false
        else if tag == 2 then
          parseLoop st bytes isAscii len baseOff curChildren nextPos (-1) (-1) false false
        else do
          topCh <- topChildren st
          parseLoop st bytes isAscii len baseOff topCh nextPos (-1) (-1) false false
      else do
        flushLoopState st spS spE semi
        nextPos <- handleOtherStream st curChildren pos
        if nextPos < 0 then pure unit
        else do
          topCh <- topChildren st
          spS' <- STRef.read st.spStartRef
          spE' <- STRef.read st.spEndRef
          semi' <- STRef.read st.semiRef
          ex' <- STRef.read st.spExtraRef
          parseLoop st bytes isAscii len baseOff topCh nextPos spS' spE' semi' (ex' /= "")

setError :: forall r. ParserState r -> CssSyntaxError -> ST r Unit
setError st err = do
  _ <- STRef.write (Just err) st.errRef
  pure unit

setTokenErrorAt :: forall r. ParserState r -> Int -> Int -> ST r Unit
setTokenErrorAt st pos k = do
  let
    reason =
      if k == tkErrUnclosedString then "Unclosed string"
      else if k == tkErrUnclosedComment then "Unclosed comment"
      else "Unclosed bracket"
  setError st (syntaxErrorAt st.src reason pos)

appendSpacesSpan :: forall r. ParserState r -> Int -> Int -> ST r Unit
appendSpacesSpan st s e = do
  if s >= e then pure unit
  else do
    curEnd <- STRef.read st.spEndRef
    if curEnd == -1 then do
      _ <- STRef.write s st.spStartRef
      _ <- STRef.write e st.spEndRef
      pure unit
    else if curEnd == s then do
      _ <- STRef.write e st.spEndRef
      pure unit
    else do
      prev <- takeSpaces st
      let nextStr = prev <> sliceSpan st.src s e
      _ <- STRef.write nextStr st.spExtraRef
      pure unit

takeSpaces :: forall r. ParserState r -> ST r String
takeSpaces st = do
  extra <- STRef.read st.spExtraRef
  spS <- STRef.read st.spStartRef
  spE <- STRef.read st.spEndRef
  if spS == -1 then do
    if extra == "" then pure ""
    else do
      _ <- STRef.write "" st.spExtraRef
      pure extra
  else do
    _ <- STRef.write (-1) st.spStartRef
    _ <- STRef.write (-1) st.spEndRef
    let spanStr = sliceSpan st.src spS spE
    if extra == "" then pure spanStr
    else do
      _ <- STRef.write "" st.spExtraRef
      pure (extra <> spanStr)

topFrame :: forall r. ParserState r -> ST r (Frame r)
topFrame st = do
  n <- STArray.length st.frames
  mFrame <- STArray.peek (n - 1) st.frames
  pure (unsafePartial (case mFrame of Just f -> f))

topChildren :: forall r. ParserState r -> ST r (STArray r Node)
topChildren st = do
  f <- topFrame st
  pure (frameChildren f)

handleFreeSemicolonByte :: forall r. ParserState r -> STArray r Node -> Int -> ST r Unit
handleFreeSemicolonByte st curChildren pos = do
  let endPos = pos + 1
  appendSpacesSpan st pos endPos
  len <- STArray.length curChildren
  if len > 0 then do
    mLast <- STArray.peek (len - 1) curChildren
    case mLast of
      Just (NodeRule sel ns bef bet aft sem _ rawSel rf sOff _) | not (hasFlag rf bitOwnSemicolon) -> do
        ownSemi <- takeSpaces st
        _ <- STArray.poke (len - 1) (NodeRule sel ns bef bet aft sem ownSemi rawSel (setFlag rf bitOwnSemicolon) sOff endPos) curChildren
        pure unit
      _ -> pure unit
  else
    pure unit

handleCommentFast :: forall r. ParserState r -> STArray r Node -> Int -> Int -> String -> ST r Unit
handleCommentFast st curChildren s e before = do
  let
    innerStart = s + 2
    innerEnd = e - 2
    bytes = st.src.bytes
    l = scanWsForward bytes innerStart innerEnd
  if l >= innerEnd then do
    _ <- STArray.push (NodeComment "" before (sliceSpan st.src innerStart innerEnd) "" (bitBefore .|. bitLeft .|. bitRight) s e) curChildren
    pure unit
  else do
    let r = scanWsBackward bytes l innerEnd
    _ <- STArray.push (NodeComment (sliceSpan st.src l r) before (sliceSpan st.src innerStart l) (sliceSpan st.src r innerEnd) (bitBefore .|. bitLeft .|. bitRight) s e) curChildren
    pure unit

scanWsForward :: Array Int -> Int -> Int -> Int
scanWsForward bytes i end
  | i >= end = end
  | otherwise =
      let w = jsWhitespaceWidth bytes i end
      in if w > 0 then scanWsForward bytes (i + w) end else i

scanWsBackward :: Array Int -> Int -> Int -> Int
scanWsBackward bytes start i
  | i <= start = start
  | otherwise =
      let b = byteAt bytes (i - 1)
      in
        if b < 0x80 then
          if b == 32 || (b >= 9 && b <= 13) then scanWsBackward bytes start (i - 1)
          else i
        else
          let
            lead = findUtf8Lead bytes start (i - 1)
            w = jsWhitespaceWidth bytes lead i
          in
            if w == i - lead then scanWsBackward bytes start lead
            else i

findUtf8Lead :: Array Int -> Int -> Int -> Int
findUtf8Lead bytes limit i
  | i <= limit = limit
  | otherwise =
      let b = byteAt bytes i
      in if b >= 0x80 && b < 0xC0 then findUtf8Lead bytes limit (i - 1) else i

handleEmptyRuleFast :: forall r. ParserState r -> Int -> String -> ST r (STArray r Node)
handleEmptyRuleFast st pos before = do
  children <- STArray.new
  _ <- STArray.push (RuleFrame children "" before "" Nothing (bitBefore .|. bitBetween) pos) st.frames
  pure children

handleEndByteFast :: forall r. ParserState r -> Int -> String -> Boolean -> ST r (Maybe (STArray r Node))
handleEndByteFast st pos afterStr curSemi = do
  nFrames <- STArray.length st.frames
  if nFrames <= 1 then do
    setError st (syntaxErrorRange st.src "Unexpected }" pos (pos + 1))
    pure Nothing
  else do
    mFrame <- STArray.pop st.frames
    mParent <- STArray.peek (nFrames - 2) st.frames
    let
      frame = unsafePartial (case mFrame of Just f -> f)
      parentFrame = unsafePartial (case mParent of Just f -> f)
      parentCh = frameChildren parentFrame
      endOff = pos + 1
    case frame of
      RuleFrame ch sel before between rawVal rawFlags startOffset -> do
        childArr <- STArray.unsafeFreeze ch
        let
          hasChildren = Array.length childArr > 0
          flags1 = if hasChildren then setFlag rawFlags bitSemicolon else rawFlags
          flags2 = setFlag flags1 bitAfter
          semiVal = if hasChildren then curSemi else false
        _ <- STArray.push (NodeRule sel childArr before between afterStr semiVal "" rawVal flags2 startOffset endOff) parentCh
        pure (Just parentCh)
      AtRuleFrame ch name params before between afterName rawVal rawFlags startOffset -> do
        childArr <- STArray.unsafeFreeze ch
        let
          hasChildren = Array.length childArr > 0
          flags1 = if hasChildren then setFlag rawFlags bitSemicolon else rawFlags
          flags2 = setFlag flags1 bitAfter
          semiVal = if hasChildren then curSemi else false
        _ <- STArray.push (NodeAtRule name params (Just childArr) before between afterName afterStr semiVal rawVal flags2 startOffset endOff) parentCh
        pure (Just parentCh)
      RootFrame _ -> pure Nothing

handleEndByte :: forall r. ParserState r -> Int -> ST r (Maybe (STArray r Node))
handleEndByte st pos = do
  curSemi <- STRef.read st.semiRef
  _ <- STRef.write false st.semiRef
  afterStr <- takeSpaces st
  handleEndByteFast st pos afterStr curSemi

finishFile :: forall r. ParserState r -> ST r (Either CssSyntaxError Root)
finishFile st = do
  nFrames <- STArray.length st.frames
  frame <- topFrame st
  if nFrames > 1 then
    pure (Left (syntaxErrorAt st.src "Unclosed block" (frameStartOffset frame)))
  else do
    curSemi <- STRef.read st.semiRef
    afterStr <- takeSpaces st
    childArr <- STArray.unsafeFreeze (frameChildren frame)
    let
      hasChildren = Array.length childArr > 0
      flags1 = if hasChildren then bitSemicolon else 0
      flags2 = flags1 .|. bitAfter
    pure (Right
      { nodes: childArr
      , after: afterStr
      , semicolon: if hasChildren then curSemi else false
      , indent: ""
      , rawFlags: flags2
      , hasBOM: st.src.hasBOM
      , startOffset: st.src.baseOffset
      , endOffset: st.src.len
      })

-- ============================================================================
-- Zero-allocation fast-path scanners (declarations, rules, at-rules)
-- ============================================================================

-- | Fused single-pass pure byte scanner for clean declarations starting at `pos`
-- | (where `bytes[pos]` is already known to be `[a-zA-Z-]`).
-- | Unwraps `bytes` once (no repeated slice checks or `array_get_int` in `tryFastStmt`),
-- | scans property name, colon + whitespace, value (with balanced parens, strings, unquoted
-- | `url(...)`), and optional standard `" !important;"`.
-- | Returns a packed 28-bit non-negative Int:
-- |   bit 0:       isStandardImportant (`" !important;"`)
-- |   bits 1..7:   propLen (0..127)
-- |   bits 8..11:  betLenCode (0 = standard `": "` of length 2; 1..15 = explicit length)
-- |   bits 12..27: valLen (0..65535)
-- | Returns `-1` to bail to rule fast path / general slow path.
-- | Exact lowercase `"!important"` check at `i` (caller guarantees `i + 10 < len`).
-- | Mixed-case forms like `!IMPORTANT` bail to the slow path to preserve exact `rawImportant`.
isLowerImportantAt :: Array Int -> Int -> Boolean
isLowerImportantAt bytes i =
  byteAt bytes (i + 1) == 105
    && byteAt bytes (i + 2) == 109
    && byteAt bytes (i + 3) == 112
    && byteAt bytes (i + 4) == 111
    && byteAt bytes (i + 5) == 114
    && byteAt bytes (i + 6) == 116
    && byteAt bytes (i + 7) == 97
    && byteAt bytes (i + 8) == 110
    && byteAt bytes (i + 9) == 116

-- | Top-level self-recursive property scanner (gets `__vborrow` `&[i32]` in purust!).
-- | Returns `propLen * 16 + betCode` (>= 0) on clean `prop: ` header, or `-1` on bail:
-- |   betCode == 0 means standard `": "` (len 2, valStart = pos + propLen + 2)
-- |   betCode in 1..15 means explicit between length (valStart = pos + propLen + betCode)
scanDeclPropHeader :: Array Int -> Int -> Int -> Int -> Int
scanDeclPropHeader bytes len pos i
  | i >= len = -1
  | otherwise =
      let b = byteAt bytes i
      in
        if (b >= 97 && b <= 122) || b == 45 then scanDeclPropHeader bytes len pos (i + 1)
        else if b == 58 then
          let propLen = i - pos
          in
            if propLen >= 128 then -1
            else if i + 2 < len then
              if byteAt bytes (i + 1) == 32 then
                if not (isSpaceByte (byteAt bytes (i + 2))) then
                  propLen * 16
                else
                  let vs = skipAsciiSpaces bytes len (i + 2)
                  in if vs >= len || vs - i >= 16 then -1 else (propLen * 16) + (vs - i)
              else
                let vs = skipAsciiSpaces bytes len (i + 1)
                in if vs >= len || vs - i >= 16 then -1 else (propLen * 16) + (vs - i)
            else -1
        else if (b >= 48 && b <= 57) || (b >= 65 && b <= 90) then scanDeclPropHeader bytes len pos (i + 1)
        else if isSpaceByte b then
          let
            propLen = i - pos
            colonPos = skipAsciiSpaces bytes len (i + 1)
          in
            if propLen >= 128 || colonPos >= len then -1
            else if byteAt bytes colonPos == 58 then
              let vs = skipAsciiSpaces bytes len (colonPos + 1)
              in if vs >= len || vs - i >= 16 then -1 else (propLen * 16) + (vs - i)
            else -1
        else -1

-- | Top-level self-recursive clean declaration value scanner using monotonic `+1`
-- | `scanSafeValBytes` (`get_unchecked` + `i32` in purust) for the common value body.
-- | Returns packed 29-bit Int `>= 0` (bits 0..1 = impCode: 0=none, 1=standard " !important;",
-- | 2=non-standard important; bits 2..5 = betCode; bits 6..12 = propLen; bits 13..28 = valLen),
-- | or `-1` to bail out.
scanDeclValPacked :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
scanDeclValPacked bytes baseOff len hdrCode valStart i0 parenDepth =
  let i = scanSafeValBytes bytes len i0
  in
    if i >= len then -1
    else
      let c = byteAt bytes i
      in
        if c == 59 then
          if parenDepth == 0 && i > valStart && not (isSpaceByte (byteAt bytes (i - 1))) then
            let valLen = i - valStart
            in if valLen < 65536 then ((valLen * 2048) + hdrCode) * 4 else -1
          else -1
        else if c == 40 then
          if isUnquotedUrl bytes baseOff len i then
            let closeIdx = findUnescapedByte bytes len (i + 1) 41
            in if closeIdx < 0 then -1
               else scanDeclValPacked bytes baseOff len hdrCode valStart (closeIdx + 1) parenDepth
          else
            scanDeclValPacked bytes baseOff len hdrCode valStart (i + 1) (parenDepth + 1)
        else if c == 41 then
          if parenDepth <= 0 then -1
          else scanDeclValPacked bytes baseOff len hdrCode valStart (i + 1) (parenDepth - 1)
        else if c == 34 || c == 39 then
          let closeIdx = findUnescapedByte bytes len (i + 1) c
          in if closeIdx < 0 then -1
             else scanDeclValPacked bytes baseOff len hdrCode valStart (closeIdx + 1) parenDepth
        else if c == 33 then
          if parenDepth == 0 && i + 10 < len then
            if byteAt bytes (i + 10) == 59 then
              if i >= valStart + 2 && byteAt bytes (i - 1) == 32 && not (isSpaceByte (byteAt bytes (i - 2))) && isLowerImportantAt bytes i then
                let valLen = (i - 1) - valStart
                in if valLen < 65536 then (((valLen * 2048) + hdrCode) * 4) + 1 else -1
              else if isImportantSpan bytes i (i + 10) then
                let impStart = trimAsciiSpacesBack bytes valStart i
                in
                  if impStart > valStart && i - valStart < 65536 then
                    (((i - valStart) * 2048) + hdrCode) * 4 + 2
                  else -1
              else -1
            else -1
          else -1
        else if c == 47 then
          if i + 1 < len then
            if byteAt bytes (i + 1) == 42 then -1
            else scanDeclValPacked bytes baseOff len hdrCode valStart (i + 1) parenDepth
          else
            scanDeclValPacked bytes baseOff len hdrCode valStart (i + 1) parenDepth
        else if isSpaceByte c then
          scanDeclValPacked bytes baseOff len hdrCode valStart (i + 1) parenDepth
        else if c == 58 || c == 92 || c == 91 || c == 93 || c == 123 || c == 125 then
          -1
        else
          scanDeclValPacked bytes baseOff len hdrCode valStart (i + 1) parenDepth

-- | Fused clean declaration scanner calling two top-level `__vborrow` `&[i32]` loops.
scanCleanDeclPacked :: Array Int -> Int -> Int -> Int -> Int
scanCleanDeclPacked bytes baseOff len pos =
  let hdrCode = scanDeclPropHeader bytes len pos (pos + 1)
  in
    if hdrCode < 0 then -1
    else
      let
        propLen = hdrCode `zshr` 4
        betCode = hdrCode .&. 15
        valStart = pos + propLen + (if betCode == 0 then 2 else betCode)
      in
        scanDeclValPacked bytes baseOff len hdrCode valStart valStart 0

skipAsciiSpaces :: Array Int -> Int -> Int -> Int
skipAsciiSpaces bytes len i
  | i >= len = i
  | otherwise =
      let b = byteAt bytes i
      in if isSpaceByte b then skipAsciiSpaces bytes len (i + 1) else i

trimAsciiSpacesBack :: Array Int -> Int -> Int -> Int
trimAsciiSpacesBack bytes lo hi
  | hi <= lo = lo
  | isSpaceByte (byteAt bytes (hi - 1)) = trimAsciiSpacesBack bytes lo (hi - 1)
  | otherwise = hi

-- | Scan a clean rule selector until `{` at parenDepth == 0 && sqDepth == 0.
-- | Delegates ordinary selector bytes to monotonic `+1` `scanSafeRuleBytes` (`get_unchecked` + `i32`).
scanFastRuleBrace :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int
scanFastRuleBrace bytes baseOff len i0 parenDepth sqDepth =
  let i = scanSafeRuleBytes bytes len i0
  in
    if i >= len then -1
    else
      let c = byteAt bytes i
      in
        if c == 123 then
          if parenDepth == 0 && sqDepth == 0 then i else -1
        else if c == 59 || c == 125 then
          -1
        else if c == 92 then
          if i + 1 < len then
            let nxt = byteAt bytes (i + 1)
            in if nxt == 10 || nxt == 13 || nxt == 12 then -1
               else scanFastRuleBrace bytes baseOff len (i + 2) parenDepth sqDepth
          else -1
        else if c == 91 then
          scanFastRuleBrace bytes baseOff len (i + 1) parenDepth (sqDepth + 1)
        else if c == 93 then
          if sqDepth <= 0 then -1
          else scanFastRuleBrace bytes baseOff len (i + 1) parenDepth (sqDepth - 1)
        else if c == 34 || c == 39 then
          let closeIdx = findUnescapedByte bytes len (i + 1) c
          in if closeIdx < 0 then -1
             else scanFastRuleBrace bytes baseOff len (closeIdx + 1) parenDepth sqDepth
        else if c == 40 then
          if isUnquotedUrl bytes baseOff len i then
            let closeIdx = findUnescapedByte bytes len (i + 1) 41
            in if closeIdx < 0 then -1
               else scanFastRuleBrace bytes baseOff len (closeIdx + 1) parenDepth sqDepth
          else
            scanFastRuleBrace bytes baseOff len (i + 1) (parenDepth + 1) sqDepth
        else if c == 41 then
          if parenDepth <= 0 then -1
          else scanFastRuleBrace bytes baseOff len (i + 1) (parenDepth - 1) sqDepth
        else if c == 47 then
          if i + 1 < len then
            if byteAt bytes (i + 1) == 42 then -1
            else scanFastRuleBrace bytes baseOff len (i + 1) parenDepth sqDepth
          else
            scanFastRuleBrace bytes baseOff len (i + 1) parenDepth sqDepth
        else
          scanFastRuleBrace bytes baseOff len (i + 1) parenDepth sqDepth

-- | Scan a clean at-rule header starting right after `@name` until `;` or `{` at depth 0.
-- | Delegates ordinary param bytes to monotonic `+1` `scanSafeAtRuleBytes` (`get_unchecked` + `i32`).
-- | Returns `termPos * 2` for `;`, `termPos * 2 + 1` for `{`, or `-1` to bail to slow path.
scanFastAtRuleEnd :: Array Int -> Int -> Int -> Int -> Int -> Int -> Int
scanFastAtRuleEnd bytes baseOff len i0 parenDepth sqDepth =
  let i = scanSafeRuleBytes bytes len i0
  in
    if i >= len then -1
    else
      let c = byteAt bytes i
      in
        if c == 123 then
          if parenDepth == 0 && sqDepth == 0 then (i * 2) + 1
          else -1
        else if c == 59 then
          if parenDepth == 0 && sqDepth == 0 then i * 2
          else scanFastAtRuleEnd bytes baseOff len (i + 1) parenDepth sqDepth
        else if c == 40 then
          if isUnquotedUrl bytes baseOff len i then
            let closeIdx = findUnescapedByte bytes len (i + 1) 41
            in if closeIdx < 0 then -1
               else scanFastAtRuleEnd bytes baseOff len (closeIdx + 1) parenDepth sqDepth
          else
            scanFastAtRuleEnd bytes baseOff len (i + 1) (parenDepth + 1) sqDepth
        else if c == 41 then
          if parenDepth <= 0 then -1
          else scanFastAtRuleEnd bytes baseOff len (i + 1) (parenDepth - 1) sqDepth
        else if c == 91 then
          scanFastAtRuleEnd bytes baseOff len (i + 1) parenDepth (sqDepth + 1)
        else if c == 93 then
          if sqDepth <= 0 then -1
          else scanFastAtRuleEnd bytes baseOff len (i + 1) parenDepth (sqDepth - 1)
        else if c == 34 || c == 39 then
          let closeIdx = findUnescapedByte bytes len (i + 1) c
          in if closeIdx < 0 then -1
             else scanFastAtRuleEnd bytes baseOff len (closeIdx + 1) parenDepth sqDepth
        else if c == 47 then
          if i + 1 < len then
            if byteAt bytes (i + 1) == 42 then -1
            else scanFastAtRuleEnd bytes baseOff len (i + 1) parenDepth sqDepth
          else
            scanFastAtRuleEnd bytes baseOff len (i + 1) parenDepth sqDepth
        else if c == 125 || c == 92 then
          -1
        else
          scanFastAtRuleEnd bytes baseOff len (i + 1) parenDepth sqDepth

-- | Tight self-recursive leaf-rule body parser pushing directly into a non-escaping local
-- | `STArray r Node` (promoted to stack-owned `&mut Vec` via `__st` in purust, zero Mutex locks,
-- | zero `RuleFrame`, zero `st.frames` push/pop, zero `handleEndByteFast`, full TCO in gopurs).
-- | Fuses common whitespace scanning and interning directly on the already-unwrapped `&[i32]`
-- | slice (`wsCode` in 0..6), eliminating `scanSpaceEnd` + `internAsciiWs` + `array_get_int`.
-- | Returns `(closePos * 16 + wsCode * 2 + semiBit)` on clean leaf rule, or `-1` to fall back.
scanLeafDecls
  :: forall r
   . ParserState r
  -> String
  -> Array Int
  -> Boolean
  -> Int
  -> Int
  -> STArray r Node
  -> Int
  -> Int
  -> Int
  -> Int
  -> Boolean
  -> ST r Int
scanLeafDecls st raw bytes isAscii len baseOff localCh i spS spE wsCode semi = do
  if i >= len then pure (-1)
  else do
    let b = byteAt bytes i
    if b == 10 && spE == -1 then
      if i + 5 < len && byteAt bytes (i + 1) == 32 && byteAt bytes (i + 2) == 32 && byteAt bytes (i + 3) == 32 && byteAt bytes (i + 4) == 32 && byteAt bytes (i + 5) > 32 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh (i + 5) i (i + 5) 1 semi
      else if i + 3 < len && byteAt bytes (i + 1) == 32 && byteAt bytes (i + 2) == 32 && byteAt bytes (i + 3) > 32 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh (i + 3) i (i + 3) 2 semi
      else if i + 7 < len && byteAt bytes (i + 1) == 32 && byteAt bytes (i + 2) == 32 && byteAt bytes (i + 3) == 32 && byteAt bytes (i + 4) == 32 && byteAt bytes (i + 5) == 32 && byteAt bytes (i + 6) == 32 && byteAt bytes (i + 7) > 32 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh (i + 7) i (i + 7) 3 semi
      else if i + 1 < len && byteAt bytes (i + 1) > 32 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh (i + 1) i (i + 1) 4 semi
      else if i + 2 < len && byteAt bytes (i + 1) == 9 && byteAt bytes (i + 2) > 32 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh (i + 2) i (i + 2) 6 semi
      else do
        let next = scanSpaceEnd bytes len (i + 1)
        scanLeafDecls st raw bytes isAscii len baseOff localCh next i next 0 semi
    else if b == 32 && spE == -1 then
      if i + 1 < len && byteAt bytes (i + 1) > 32 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh (i + 1) i (i + 1) 5 semi
      else do
        let next = scanSpaceEnd bytes len (i + 1)
        scanLeafDecls st raw bytes isAscii len baseOff localCh next i next 0 semi
    else if isSpaceByte b then do
      let next = scanSpaceEnd bytes len (i + 1)
      if spE == -1 then
        scanLeafDecls st raw bytes isAscii len baseOff localCh next i next 0 semi
      else if spE == i then
        scanLeafDecls st raw bytes isAscii len baseOff localCh next spS next 0 semi
      else
        pure (-1)
    else if b == 125 then
      if i < 134000000 then pure ((i * 16) + (wsCode * 2) + (if semi then 1 else 0))
      else pure (-1)
    else if (b >= 97 && b <= 122) || b == 45 || (b >= 65 && b <= 90) then do
      let packed = scanCleanDeclPacked bytes baseOff len i
      if packed >= 0 then do
        let
          impCode = packed .&. 3
          u0 = packed `zshr` 2
          betCode = u0 .&. 15
          u1 = u0 `zshr` 4
          propLen = u1 .&. 127
          valLen = u1 `zshr` 7
          propEnd = i + propLen
          valStart = if betCode == 0 then propEnd + 2 else propEnd + betCode
          before =
            if wsCode /= 0 then wsFromCode wsCode
            else if spS == -1 then ""
            else if isAscii then
              let ws = internAsciiWs bytes spS spE
              in if ws /= "" then ws else SCU.slice spS spE raw
            else sliceSpan st.src spS spE
          between =
            if betCode == 0 then ": "
            else if isAscii then
              let ws = internAsciiWs bytes propEnd valStart
              in if ws /= "" then ws else SCU.slice propEnd valStart raw
            else sliceSpan st.src propEnd valStart
          prop = if isAscii then SCU.slice i propEnd raw else sliceText st.src i propEnd
        if impCode <= 1 then do
          let
            imp = impCode == 1
            valEnd = valStart + valLen
            endOff = if imp then valEnd + 12 else valEnd + 1
            val = if isAscii then SCU.slice valStart valEnd raw else sliceText st.src valStart valEnd
          _ <- STArray.push (NodeDecl prop val imp before between "" Nothing (bitBefore .|. bitBetween) i endOff) localCh
          scanLeafDecls st raw bytes isAscii len baseOff localCh endOff (-1) (-1) 0 true
        else do
          let
            bangPos = valStart + valLen
            semiPos = bangPos + 10
            impStart = trimAsciiSpacesBack bytes valStart bangPos
            rawImpStr = if isAscii then SCU.slice impStart semiPos raw else sliceSpan st.src impStart semiPos
            needRawImp = rawImpStr /= " !important"
            flags = if needRawImp then bitBefore .|. bitBetween .|. bitImportant else bitBefore .|. bitBetween
            rawImpFinal = if needRawImp then rawImpStr else ""
            val = if isAscii then SCU.slice valStart impStart raw else sliceText st.src valStart impStart
            endOff = semiPos + 1
          _ <- STArray.push (NodeDecl prop val true before between rawImpFinal Nothing flags i endOff) localCh
          scanLeafDecls st raw bytes isAscii len baseOff localCh endOff (-1) (-1) 0 true
      else
        pure (-1)
    else if b == 47 then do
      if i + 1 < len && byteAt bytes (i + 1) == 42 then do
        let closeStar = findCommentEnd bytes len (i + 2)
        if closeStar < 0 then pure (-1)
        else do
          let
            endOff = closeStar + 2
            innerStart = i + 2
            before =
              if wsCode /= 0 then wsFromCode wsCode
              else if spS == -1 then ""
              else if isAscii then
                let ws = internAsciiWs bytes spS spE
                in if ws /= "" then ws else SCU.slice spS spE raw
              else sliceSpan st.src spS spE
            l = scanWsForward bytes innerStart closeStar
          if l >= closeStar then do
            let leftStr = if isAscii then SCU.slice innerStart closeStar raw else sliceSpan st.src innerStart closeStar
            _ <- STArray.push (NodeComment "" before leftStr "" (bitBefore .|. bitLeft .|. bitRight) i endOff) localCh
            scanLeafDecls st raw bytes isAscii len baseOff localCh endOff (-1) (-1) 0 semi
          else do
            let
              r = scanWsBackward bytes l closeStar
              txtStr = if isAscii then SCU.slice l r raw else sliceSpan st.src l r
              leftStr =
                if l <= innerStart then ""
                else if isAscii then
                  let ws = internAsciiWs bytes innerStart l
                  in if ws /= "" then ws else SCU.slice innerStart l raw
                else sliceSpan st.src innerStart l
              rightStr =
                if r >= closeStar then ""
                else if isAscii then
                  let ws = internAsciiWs bytes r closeStar
                  in if ws /= "" then ws else SCU.slice r closeStar raw
                else sliceSpan st.src r closeStar
            _ <- STArray.push (NodeComment txtStr before leftStr rightStr (bitBefore .|. bitLeft .|. bitRight) i endOff) localCh
            scanLeafDecls st raw bytes isAscii len baseOff localCh endOff (-1) (-1) 0 semi
      else
        pure (-1)
    else
      pure (-1)

-- | Returns `(nextPos * 4 + tag)` where:
-- |   tag 0 = fast decl (curChildren, semi=true)
-- |   tag 1 = opened non-leaf rule (RuleFrame pushed, semi=false)
-- |   tag 2 = closed leaf rule (NodeRule pushed to curChildren, semi=false)
-- | or `-1` to bail to slow path.
tryFastStmt
  :: forall r
   . ParserState r
  -> Array Int
  -> Boolean
  -> Int
  -> Int
  -> STArray r Node
  -> Int
  -> Int
  -> Int
  -> Int
  -> Boolean
  -> ST r Int
tryFastStmt st bytes isAscii len baseOff curChildren pos b spS spE hasExtra = do
  let canBeFastDecl = (b >= 97 && b <= 122) || b == 45 || (b >= 65 && b <= 90)
  if canBeFastDecl then do
    let packed = scanCleanDeclPacked bytes baseOff len pos
    if packed >= 0 then do
      before <- consumeBefore st bytes isAscii spS spE hasExtra
      let
        impCode = packed .&. 3
        u0 = packed `zshr` 2
        betCode = u0 .&. 15
        u1 = u0 `zshr` 4
        propLen = u1 .&. 127
        valLen = u1 `zshr` 7
        propEnd = pos + propLen
        valStart = if betCode == 0 then propEnd + 2 else propEnd + betCode
        between =
          if betCode == 0 then ": "
          else if isAscii then
            let ws = internAsciiWs bytes propEnd valStart
            in if ws /= "" then ws else SCU.slice propEnd valStart st.raw
          else sliceSpan st.src propEnd valStart
        prop = if isAscii then SCU.slice pos propEnd st.raw else sliceText st.src pos propEnd
      if impCode <= 1 then do
        let
          imp = impCode == 1
          valEnd = valStart + valLen
          endOff = if imp then valEnd + 12 else valEnd + 1
          val = if isAscii then SCU.slice valStart valEnd st.raw else sliceText st.src valStart valEnd
        _ <- STArray.push (NodeDecl prop val imp before between "" Nothing (bitBefore .|. bitBetween) pos endOff) curChildren
        pure (endOff * 4)
      else do
        let
          bangPos = valStart + valLen
          semiPos = bangPos + 10
          impStart = trimAsciiSpacesBack bytes valStart bangPos
          rawImpStr = if isAscii then SCU.slice impStart semiPos st.raw else sliceSpan st.src impStart semiPos
          needRawImp = rawImpStr /= " !important"
          flags = if needRawImp then bitBefore .|. bitBetween .|. bitImportant else bitBefore .|. bitBetween
          rawImpFinal = if needRawImp then rawImpStr else ""
          val = if isAscii then SCU.slice valStart impStart st.raw else sliceText st.src valStart impStart
          endOff = semiPos + 1
        _ <- STArray.push (NodeDecl prop val true before between rawImpFinal Nothing flags pos endOff) curChildren
        pure (endOff * 4)
    else
      tryFastRule st bytes isAscii len baseOff curChildren pos spS spE hasExtra
  else
    tryFastRule st bytes isAscii len baseOff curChildren pos spS spE hasExtra

tryFastRule
  :: forall r
   . ParserState r
  -> Array Int
  -> Boolean
  -> Int
  -> Int
  -> STArray r Node
  -> Int
  -> Int
  -> Int
  -> Boolean
  -> ST r Int
tryFastRule st bytes isAscii len baseOff curChildren pos spS spE hasExtra = do
  let bracePos = scanFastRuleBrace bytes baseOff len pos 0 0
  if bracePos >= 0 then do
    let
      raw = st.raw
      selEnd = trimAsciiSpacesBack bytes pos bracePos
      sel = if isAscii then SCU.slice pos selEnd raw else sliceText st.src pos selEnd
      between =
        if selEnd >= bracePos then ""
        else if bracePos - selEnd == 1 && byteAt bytes selEnd == 32 then " "
        else if isAscii then
          let ws = internAsciiWs bytes selEnd bracePos
          in if ws /= "" then ws else SCU.slice selEnd bracePos raw
        else sliceSpan st.src selEnd bracePos
    before <- consumeBefore st bytes isAscii spS spE hasExtra
    let bodyStart = bracePos + 1
    localCh <- STArray.new
    leafRes <- scanLeafDecls st raw bytes isAscii len baseOff localCh bodyStart (-1) (-1) 0 false
    childArr <- STArray.unsafeFreeze localCh
    if leafRes >= 0 then do
      let
        closePos = leafRes `zshr` 4
        afterWsCode = (leafRes `zshr` 1) .&. 7
        curSemi = (leafRes .&. 1) /= 0
        afterStr =
          if afterWsCode /= 0 then wsFromCode afterWsCode
          else
            let afterStart = trimAsciiSpacesBack bytes bodyStart closePos
            in
              if afterStart >= closePos then ""
              else if isAscii then
                let ws = internAsciiWs bytes afterStart closePos
                in if ws /= "" then ws else SCU.slice afterStart closePos raw
              else sliceSpan st.src afterStart closePos
        hasChildren = Array.length childArr > 0
        flags =
          if hasChildren then bitBefore .|. bitBetween .|. bitAfter .|. bitSemicolon
          else bitBefore .|. bitBetween .|. bitAfter
        semiVal = if hasChildren then curSemi else false
      _ <- STArray.push (NodeRule sel childArr before between afterStr semiVal "" Nothing flags pos (closePos + 1)) curChildren
      pure (((closePos + 1) * 4) + 2)
    else do
      children <- STArray.new
      _ <- STArray.push (RuleFrame children sel before between Nothing (bitBefore .|. bitBetween) pos) st.frames
      pure (((bracePos + 1) * 4) + 1)
  else
    pure (-1)

-- ============================================================================
-- Exact PostCSS streaming token puller for complex at-rules and slow path
-- ============================================================================

pullOneToken
  :: forall r
   . ParserState r
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> ST r Int
pullOneToken st kinds starts ends pos = do
  let
    bytes = st.src.bytes
    len = st.src.len
    b = byteAt bytes pos
  if isSpaceByte b then do
    let next = scanSpaceEnd bytes len (pos + 1)
    _ <- STArray.push tkSpace kinds
    _ <- STArray.push pos starts
    _ <- STArray.push next ends
    pure next
  else if isSingleCtrlByte b then do
    let next = pos + 1
    _ <- STArray.push (singleCtrlTag b) kinds
    _ <- STArray.push pos starts
    _ <- STArray.push next ends
    pure next
  else if b == 40 then do
    if isUnquotedUrl bytes st.src.baseOffset len pos then do
      let closeIdx = findUnescapedByte bytes len (pos + 1) 41
      if closeIdx < 0 then do
        setTokenErrorAt st pos tkErrUnclosedBracket
        pure (-1)
      else do
        let next = closeIdx + 1
        _ <- STArray.push tkBrackets kinds
        _ <- STArray.push pos starts
        _ <- STArray.push next ends
        pure next
    else do
      lastBad <- STRef.read st.lastBadRef
      if pos <= lastBad then do
        let next = pos + 1
        _ <- STArray.push tkOpenParen kinds
        _ <- STArray.push pos starts
        _ <- STArray.push next ends
        pure next
      else do
        let res = scanParenOrBad bytes len (pos + 1)
        if res < 0 then do
          let badLimit = (negate res) - 1
          _ <- STRef.write badLimit st.lastBadRef
          let next = pos + 1
          _ <- STArray.push tkOpenParen kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          pure next
        else do
          let next = res + 1
          _ <- STArray.push tkBrackets kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          pure next
  else if b == 39 || b == 34 then do
    let closeIdx = findUnescapedByte bytes len (pos + 1) b
    if closeIdx < 0 then do
      setTokenErrorAt st pos tkErrUnclosedString
      pure (-1)
    else do
      let next = closeIdx + 1
      _ <- STArray.push tkString kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      pure next
  else if b == 64 then do
    let next = scanAtWordEnd bytes len (pos + 1)
    _ <- STArray.push tkAtWord kinds
    _ <- STArray.push pos starts
    _ <- STArray.push next ends
    pure next
  else if b == 92 then do
    let next = scanBackslashEnd bytes len pos
    _ <- STArray.push tkWord kinds
    _ <- STArray.push pos starts
    _ <- STArray.push next ends
    pure next
  else if b == 47 then do
    let
      isComment =
        if pos + 1 < len then byteAt bytes (pos + 1) == 42
        else false
    if isComment then do
      let closeStar = findCommentEnd bytes len (pos + 2)
      if closeStar < 0 then do
        setTokenErrorAt st pos tkErrUnclosedComment
        pure (-1)
      else do
        let next = closeStar + 2
        _ <- STArray.push tkComment kinds
        _ <- STArray.push pos starts
        _ <- STArray.push next ends
        pure next
    else do
      let next = scanWordEnd bytes len (pos + 1)
      _ <- STArray.push tkWord kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      pure next
  else do
    let next = scanWordEnd bytes len (pos + 1)
    _ <- STArray.push tkWord kinds
    _ <- STArray.push pos starts
    _ <- STArray.push next ends
    pure next

closeCodeToTok :: Int -> Int
closeCodeToTok c =
  if c == 1 then tkCloseParen
  else if c == 2 then tkCloseSquare
  else tkCloseCurly

-- ============================================================================
-- General At-rule streaming parser (slow path: comments, escapes, EOF, `}`)
-- ============================================================================

handleAtRuleStream :: forall r. ParserState r -> STArray r Node -> Int -> ST r Int
handleAtRuleStream st curChildren atStart = do
  let atEnd = scanAtWordEnd st.src.bytes st.src.len (atStart + 1)
  if atEnd - atStart <= 1 then do
    setError st (syntaxErrorRange st.src "At-rule without name" atStart atEnd)
    pure (-1)
  else do
    let name = sliceSpan st.src (atStart + 1) atEnd
    before <- takeSpaces st
    _ <- STRef.write false st.semiRef
    kinds <- STArray.new
    starts <- STArray.new
    ends <- STArray.new
    brOverflow <- STArray.new
    res <- scanAtRuleTokens st kinds starts ends brOverflow atEnd 0 0
    if res.termKind < 0 then pure (-1)
    else do
      kArr <- STArray.unsafeFreeze kinds
      sArr <- STArray.unsafeFreeze starts
      eArr <- STArray.unsafeFreeze ends
      let
        pEnd = res.pEnd
        termKind = res.termKind
        termStart = res.termStart
        termEnd = res.termEnd
        pTrimEnd = trimSpacesCommentsEnd kArr 0 pEnd
        betweenInitial = sliceTokens st.src sArr eArr pTrimEnd pEnd
        isLast = termKind == 0
      if pTrimEnd > 0 then do
        let
          pTrimStart = trimSpacesCommentsStart kArr 0 pTrimEnd
          afterName = sliceTokens st.src sArr eArr 0 pTrimStart
          rawRes = extractRaw st.src kArr sArr eArr pTrimStart pTrimEnd false
        betweenFinal <-
          if isLast then do
            if pTrimEnd < pEnd then
              appendSpacesSpan st (tokPos sArr pTrimEnd) (tokPos eArr (pEnd - 1))
            else
              pure unit
            pure ""
          else
            pure betweenInitial
        let endOff = computeAtRuleEndBytes atEnd kArr eArr pEnd termKind termEnd pTrimEnd
        ok <- finishAtRuleStream st curChildren name rawRes.value before betweenFinal afterName rawRes.rawValue (bitBefore .|. bitBetween .|. bitAfterName) atStart endOff termKind termStart
        if ok then pure res.nextPos else pure (-1)
      else do
        let endOff = computeAtRuleEndBytes atEnd kArr eArr pEnd termKind termEnd pTrimEnd
        ok <- finishAtRuleStream st curChildren name "" before betweenInitial "" Nothing (bitBefore .|. bitBetween .|. bitAfterName) atStart endOff termKind termStart
        if ok then pure res.nextPos else pure (-1)

type AtScanResult =
  { termKind :: Int
  , termStart :: Int
  , termEnd :: Int
  , pEnd :: Int
  , nextPos :: Int
  }

scanAtRuleTokens
  :: forall r
   . ParserState r
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> Int
  -> ST r AtScanResult
scanAtRuleTokens st kinds starts ends brOverflow pos brLen brBits = do
  if pos >= st.src.len then do
    cnt <- STArray.length kinds
    pure { termKind: 0, termStart: pos, termEnd: pos, pEnd: cnt, nextPos: pos }
  else do
    let b = byteAt st.src.bytes pos
    if brLen == 0 && b == 59 then do
      cnt <- STArray.length kinds
      pure { termKind: 1, termStart: pos, termEnd: pos + 1, pEnd: cnt, nextPos: pos + 1 }
    else if brLen == 0 && b == 123 then do
      cnt <- STArray.length kinds
      pure { termKind: 2, termStart: pos, termEnd: pos + 1, pEnd: cnt, nextPos: pos + 1 }
    else if brLen == 0 && b == 125 then do
      cnt <- STArray.length kinds
      pure { termKind: 3, termStart: pos, termEnd: pos + 1, pEnd: cnt, nextPos: pos + 1 }
    else do
      nextPos <- pullOneToken st kinds starts ends pos
      if nextPos < 0 then
        pure { termKind: -1, termStart: pos, termEnd: pos, pEnd: 0, nextPos: -1 }
      else do
        cnt <- STArray.length kinds
        mK <- STArray.peek (cnt - 1) kinds
        let k = unsafePartial (case mK of Just v -> v)
        if k == tkOpenParen then do
          if brLen < 15 then
            scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen + 1) ((brBits * 4) + 1)
          else do
            _ <- STArray.push tkCloseParen brOverflow
            scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen + 1) brBits
        else if k == tkOpenSquare then do
          if brLen < 15 then
            scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen + 1) ((brBits * 4) + 2)
          else do
            _ <- STArray.push tkCloseSquare brOverflow
            scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen + 1) brBits
        else if k == tkOpenCurly && brLen > 0 then do
          if brLen < 15 then
            scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen + 1) ((brBits * 4) + 3)
          else do
            _ <- STArray.push tkCloseCurly brOverflow
            scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen + 1) brBits
        else if brLen > 0 then do
          if brLen <= 15 then do
            let expected = closeCodeToTok (brBits .&. 3)
            if k == expected then
              scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen - 1) (brBits `zshr` 2)
            else
              scanAtRuleTokens st kinds starts ends brOverflow nextPos brLen brBits
          else do
            ovLen <- STArray.length brOverflow
            mTop <- STArray.peek (ovLen - 1) brOverflow
            if mTop == Just k then do
              _ <- STArray.pop brOverflow
              scanAtRuleTokens st kinds starts ends brOverflow nextPos (brLen - 1) brBits
            else
              scanAtRuleTokens st kinds starts ends brOverflow nextPos brLen brBits
        else
          scanAtRuleTokens st kinds starts ends brOverflow nextPos brLen brBits

computeAtRuleEndBytes :: Int -> Array Int -> Array Int -> Int -> Int -> Int -> Int -> Int
computeAtRuleEndBytes atEnd kArr eArr pEnd termKind termEnd pTrimEnd =
  if termKind == 1 then termEnd
  else if termKind == 3 then
    let nonSp = trimSpacesEnd kArr 0 pEnd
    in if nonSp > 0 then tokPos eArr (nonSp - 1) else atEnd
  else if termKind == 0 && pTrimEnd > 0 then tokPos eArr (pTrimEnd - 1)
  else atEnd

finishAtRuleStream
  :: forall r
   . ParserState r
  -> STArray r Node
  -> String
  -> String
  -> String
  -> String
  -> String
  -> Maybe RawValue
  -> Int
  -> Int
  -> Int
  -> Int
  -> Int
  -> ST r Boolean
finishAtRuleStream st curChildren name params before between afterName rawParams rawFlags startOffset endOffset termKind termStart = do
  if termKind == 2 then do
    children <- STArray.new
    _ <- STArray.push (AtRuleFrame children name params before between afterName rawParams rawFlags startOffset) st.frames
    pure true
  else do
    _ <- STArray.push (NodeAtRule name params Nothing before between afterName "" false rawParams rawFlags startOffset endOffset) curChildren
    if termKind == 1 then do
      _ <- STRef.write true st.semiRef
      pure true
    else if termKind == 3 then do
      mParent <- handleEndByte st termStart
      case mParent of
        Nothing -> pure false
        Just _ -> pure true
    else
      pure true

-- ============================================================================
-- Exact PostCSS general slow path for complex declarations, rules, and errors
-- ============================================================================

type OtherScanResult =
  { outcome :: Int
  , hasColon :: Boolean
  , brLen :: Int
  , firstBracketPos :: Int
  , nextPos :: Int
  }

handleOtherStream :: forall r. ParserState r -> STArray r Node -> Int -> ST r Int
handleOtherStream st curChildren startPos = do
  let customProp = startsWithDoubleDash st.src.bytes startPos st.src.len
  kinds <- STArray.new
  starts <- STArray.new
  ends <- STArray.new
  brOverflow <- STArray.new
  res <- scanOtherTokens st kinds starts ends brOverflow customProp startPos false 0 0 (-1)
  if res.outcome < 0 then pure (-1)
  else do
    kArr <- STArray.unsafeFreeze kinds
    sArr <- STArray.unsafeFreeze starts
    eArr <- STArray.unsafeFreeze ends
    let cnt = Array.length kArr
    if res.outcome == 1 then do
      ok <- handleDecl st curChildren kArr sArr eArr 0 cnt customProp
      if ok then pure res.nextPos else pure (-1)
    else if res.outcome == 2 then do
      handleRule st kArr sArr eArr 0 cnt
      pure res.nextPos
    else if res.brLen > 0 then do
      let bs = res.firstBracketPos
      setError st (syntaxErrorRange st.src "Unclosed bracket" bs (bs + 1))
      pure (-1)
    else do
      let isEnd = res.outcome == 3 || res.nextPos >= st.src.len
      if isEnd && res.hasColon then do
        let
          declHi =
            if customProp then cnt
            else trimSpacesCommentsEnd kArr 0 cnt
          rewindPos =
            if declHi < cnt then tokPos sArr declHi
            else res.nextPos
        ok <- handleDecl st curChildren kArr sArr eArr 0 declHi customProp
        if ok then pure rewindPos else pure (-1)
      else do
        setUnknownWordError st sArr eArr 0
        pure (-1)

scanOtherTokens
  :: forall r
   . ParserState r
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Boolean
  -> Int
  -> Boolean
  -> Int
  -> Int
  -> Int
  -> ST r OtherScanResult
scanOtherTokens st kinds starts ends brOverflow customProp pos hasColon brLen brBits firstBrPos = do
  if pos >= st.src.len then
    pure { outcome: 0, hasColon, brLen, firstBracketPos: firstBrPos, nextPos: pos }
  else do
    let b = byteAt st.src.bytes pos
    if brLen == 0 && b == 125 then
      pure { outcome: 3, hasColon, brLen: 0, firstBracketPos: firstBrPos, nextPos: pos }
    else do
      nextPos <- pullOneToken st kinds starts ends pos
      if nextPos < 0 then
        pure { outcome: -1, hasColon, brLen, firstBracketPos: firstBrPos, nextPos: -1 }
      else do
        cnt <- STArray.length kinds
        mK <- STArray.peek (cnt - 1) kinds
        let k = unsafePartial (case mK of Just v -> v)
        if k == tkOpenParen || k == tkOpenSquare then do
          let
            fb' = if brLen == 0 then pos else firstBrPos
            code = if k == tkOpenParen then 1 else 2
            closeTok = if k == tkOpenParen then tkCloseParen else tkCloseSquare
          if brLen < 15 then
            scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon (brLen + 1) ((brBits * 4) + code) fb'
          else do
            _ <- STArray.push closeTok brOverflow
            scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon (brLen + 1) brBits fb'
        else if customProp && hasColon && k == tkOpenCurly then do
          let fb' = if brLen == 0 then pos else firstBrPos
          if brLen < 15 then
            scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon (brLen + 1) ((brBits * 4) + 3) fb'
          else do
            _ <- STArray.push tkCloseCurly brOverflow
            scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon (brLen + 1) brBits fb'
        else if brLen == 0 then do
          if k == tkSemicolon then
            if hasColon then
              pure { outcome: 1, hasColon: true, brLen: 0, firstBracketPos: -1, nextPos }
            else
              pure { outcome: 4, hasColon: false, brLen: 0, firstBracketPos: -1, nextPos }
          else if k == tkOpenCurly then
            pure { outcome: 2, hasColon, brLen: 0, firstBracketPos: -1, nextPos }
          else if k == tkColon then
            scanOtherTokens st kinds starts ends brOverflow customProp nextPos true 0 0 (-1)
          else
            scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon 0 0 (-1)
        else do
          if brLen <= 15 then do
            let expected = closeCodeToTok (brBits .&. 3)
            if k == expected then do
              let
                brLen' = brLen - 1
                fb' = if brLen' == 0 then -1 else firstBrPos
              scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon brLen' (brBits `zshr` 2) fb'
            else
              scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon brLen brBits firstBrPos
          else do
            ovLen <- STArray.length brOverflow
            mTop <- STArray.peek (ovLen - 1) brOverflow
            if mTop == Just k then do
              _ <- STArray.pop brOverflow
              let
                brLen' = brLen - 1
                fb' = if brLen' == 0 then -1 else firstBrPos
              scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon brLen' brBits fb'
            else
              scanOtherTokens st kinds starts ends brOverflow customProp nextPos hasColon brLen brBits firstBrPos

setUnknownWordError :: forall r. ParserState r -> Array Int -> Array Int -> Int -> ST r Unit
setUnknownWordError st starts ends idx = do
  let
    s = tokPos starts idx
    e = tokPos ends idx
    w = sliceSpan st.src s e
  setError st (syntaxErrorRange st.src ("Unknown word " <> w) s e)

handleRule :: forall r. ParserState r -> Array Int -> Array Int -> Array Int -> Int -> Int -> ST r Unit
handleRule st kinds starts ends lo hiWithBrace = do
  let
    hi = hiWithBrace - 1
    selEnd = trimSpacesCommentsEnd kinds lo hi
    between = sliceTokens st.src starts ends selEnd hi
    rawRes = extractRaw st.src kinds starts ends lo selEnd false
  before <- takeSpaces st
  _ <- STRef.write false st.semiRef
  children <- STArray.new
  _ <- STArray.push (RuleFrame children rawRes.value before between rawRes.rawValue (bitBefore .|. bitBetween) (tokPos starts lo)) st.frames
  pure unit

handleDecl :: forall r. ParserState r -> STArray r Node -> Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean -> ST r Boolean
handleDecl st curChildren kinds starts ends lo hi customProp = do
  beforeSp <- takeSpaces st
  _ <- STRef.write false st.semiRef
  let
    hasSemi = if hi > lo then tokKind kinds (hi - 1) == tkSemicolon else false
    curHi = if hasSemi then hi - 1 else hi
  if hasSemi then do
    _ <- STRef.write true st.semiRef
    pure unit
  else pure unit
  let firstWord = findFirstWord kinds lo curHi
  if firstWord < 0 then do
    setUnknownWordError st starts ends (curHi - 1)
    pure false
  else do
    let
      propEnd = scanPropEnd kinds firstWord curHi
      betweenEnc = scanDeclBetween st.src.bytes kinds starts ends propEnd curHi
    if betweenEnc < 0 then do
      setUnknownWordError st starts ends ((negate betweenEnc) - 1)
      pure false
    else do
      let
        betweenEnd = betweenEnc
        fsEnd = scanFirstSpacesEnd kinds betweenEnd curHi
        impRes = scanImportant st.src.bytes kinds starts ends fsEnd curHi
        valEnd = impRes.valEnd
        hasValWord = rangeHasWord kinds fsEnd valEnd
        prefixStr = if firstWord > lo then sliceTokens st.src starts ends lo firstWord else ""
        before0 =
          if beforeSp == "" then prefixStr
          else if prefixStr == "" then beforeSp
          else beforeSp <> prefixStr
        propByteStart = tokPos starts firstWord
        propByteEnd = if propEnd > firstWord then tokPos ends (propEnd - 1) else propByteStart
        firstPropByte = if propByteEnd > propByteStart then byteAt st.src.bytes propByteStart else -1
        isHack = firstPropByte == 95 || firstPropByte == 42
        beforeFinal =
          if isHack then before0 <> (if firstPropByte == 95 then "_" else "*")
          else before0
        propFinal =
          if isHack then sliceSpan st.src (propByteStart + 1) propByteEnd
          else sliceSpan st.src propByteStart propByteEnd
        betweenFinal =
          if hasValWord then sliceTokens st.src starts ends propEnd fsEnd
          else sliceTokens st.src starts ends propEnd betweenEnd
        valLo = if hasValWord then fsEnd else betweenEnd
        rawRes = extractRaw st.src kinds starts ends valLo valEnd customProp
        rawImpFlags =
          if impRes.hasRawImportant then bitBefore .|. bitBetween .|. bitImportant
          else bitBefore .|. bitBetween
        rawImpStr =
          if impRes.hasRawImportant then
            sliceTokens st.src starts ends impRes.impStart curHi
          else
            ""
        needRawImp =
          if not impRes.hasRawImportant then false
          else if impRes.alwaysSetRaw then true
          else rawImpStr /= " !important"
        finalFlags =
          if needRawImp then rawImpFlags
          else bitBefore .|. bitBetween
        finalRawImp = if needRawImp then rawImpStr else ""
        hasColonInVal =
          if customProp then false
          else case rawRes.rawValue of
            Nothing ->
              if valLo < valEnd then
                spanContainsByte st.src.bytes (tokPos starts valLo) (tokPos ends (valEnd - 1)) 58
              else false
            Just _ ->
              SCU.contains (Pattern ":") rawRes.value
      let dNode = NodeDecl propFinal rawRes.value impRes.important beforeFinal betweenFinal finalRawImp rawRes.rawValue finalFlags propByteStart (tokPos ends (hi - 1))
      if hasColonInVal then
        case checkMissedSemicolon st.src kinds starts ends fsEnd valEnd of
          Just err -> do
            setError st err
            pure false
          Nothing -> do
            _ <- STArray.push dNode curChildren
            pure true
      else do
        _ <- STArray.push dNode curChildren
        pure true

-- ============================================================================
-- Pure token-range helpers
-- ============================================================================

extractRaw :: Source -> Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean -> { value :: String, rawValue :: Maybe RawValue }
extractRaw src kinds starts ends lo hi customProp
  | lo >= hi = { value: "", rawValue: Nothing }
  | otherwise =
      let
        trailingSpace = not customProp && tokKind kinds (hi - 1) == tkSpace
        hasComment = rangeHasComment kinds lo hi
      in
        if not trailingSpace && not hasComment then
          { value: sliceSpan src (tokPos starts lo) (tokPos ends (hi - 1))
          , rawValue: Nothing
          }
        else
          extractRawSlow src kinds starts ends lo hi customProp

rangeHasComment :: Array Int -> Int -> Int -> Boolean
rangeHasComment kinds i hi
  | i >= hi = false
  | tokKind kinds i == tkComment = true
  | otherwise = rangeHasComment kinds (i + 1) hi

extractRawSlow :: Source -> Array Int -> Array Int -> Array Int -> Int -> Int -> Boolean -> { value :: String, rawValue :: Maybe RawValue }
extractRawSlow src kinds starts ends lo hi customProp = ST.run do
  parts <- STArray.new
  cleanRef <- STRef.new true
  lastByteRef <- STRef.new (-1)
  ST.for lo hi \i -> do
    let k = tokKind kinds i
    if k == tkSpace && i == hi - 1 && not customProp then do
      _ <- STRef.write false cleanRef
      pure unit
    else if k == tkComment then do
      let
        prevSafe = if i == lo then true else tokKind kinds (i - 1) == tkSpace
        nextSafe = if i == hi - 1 then true else tokKind kinds (i + 1) == tkSpace
      if not prevSafe && not nextSafe then do
        lastB <- STRef.read lastByteRef
        if lastB == 44 then do
          _ <- STRef.write false cleanRef
          pure unit
        else do
          let
            s = tokPos starts i
            e = tokPos ends i
          _ <- STArray.push (sliceSpan src s e) parts
          _ <- STRef.write (spanLastByte src.bytes s e) lastByteRef
          pure unit
      else do
        _ <- STRef.write false cleanRef
        pure unit
    else do
      let
        s = tokPos starts i
        e = tokPos ends i
      _ <- STArray.push (sliceSpan src s e) parts
      _ <- STRef.write (spanLastByte src.bytes s e) lastByteRef
      pure unit
  clean <- STRef.read cleanRef
  partArr <- STArray.unsafeFreeze parts
  let val = SCommon.joinWith "" partArr
  if clean then
    pure { value: val, rawValue: Nothing }
  else
    let raw = sliceSpan src (tokPos starts lo) (tokPos ends (hi - 1))
    in pure { value: val, rawValue: Just (RawValue val raw) }

trimSpacesCommentsEnd :: Array Int -> Int -> Int -> Int
trimSpacesCommentsEnd kinds lo hi
  | hi <= lo = lo
  | otherwise =
      let k = tokKind kinds (hi - 1)
      in if k == tkSpace || k == tkComment then trimSpacesCommentsEnd kinds lo (hi - 1) else hi

trimSpacesCommentsStart :: Array Int -> Int -> Int -> Int
trimSpacesCommentsStart kinds lo hi
  | lo >= hi = hi
  | otherwise =
      let k = tokKind kinds lo
      in if k == tkSpace || k == tkComment then trimSpacesCommentsStart kinds (lo + 1) hi else lo

trimSpacesEnd :: Array Int -> Int -> Int -> Int
trimSpacesEnd kinds lo hi
  | hi <= lo = lo
  | tokKind kinds (hi - 1) == tkSpace = trimSpacesEnd kinds lo (hi - 1)
  | otherwise = hi

sliceTokens :: Source -> Array Int -> Array Int -> Int -> Int -> String
sliceTokens src starts ends lo hi
  | lo >= hi = ""
  | otherwise = sliceSpan src (tokPos starts lo) (tokPos ends (hi - 1))

findFirstWord :: Array Int -> Int -> Int -> Int
findFirstWord kinds i hi
  | i >= hi = -1
  | tokKind kinds i == tkWord = i
  | i == hi - 1 = -1
  | otherwise = findFirstWord kinds (i + 1) hi

scanPropEnd :: Array Int -> Int -> Int -> Int
scanPropEnd kinds i hi
  | i >= hi = hi
  | otherwise =
      let k = tokKind kinds i
      in if k == tkColon || k == tkSpace || k == tkComment then i else scanPropEnd kinds (i + 1) hi

scanDeclBetween :: Array Int -> Array Int -> Array Int -> Array Int -> Int -> Int -> Int
scanDeclBetween bytes kinds starts ends i hi
  | i >= hi = hi
  | otherwise =
      let k = tokKind kinds i
      in
        if k == tkColon then i + 1
        else if k == tkWord then
          if spanHasWordChar bytes (tokPos starts i) (tokPos ends i) then
            negate (i + 1)
          else
            scanDeclBetween bytes kinds starts ends (i + 1) hi
        else
          scanDeclBetween bytes kinds starts ends (i + 1) hi

scanFirstSpacesEnd :: Array Int -> Int -> Int -> Int
scanFirstSpacesEnd kinds i hi
  | i >= hi = hi
  | otherwise =
      let k = tokKind kinds i
      in if k == tkSpace || k == tkComment then scanFirstSpacesEnd kinds (i + 1) hi else i

rangeHasWord :: Array Int -> Int -> Int -> Boolean
rangeHasWord kinds i hi
  | i >= hi = false
  | otherwise =
      let k = tokKind kinds i
      in if k /= tkSpace && k /= tkComment then true else rangeHasWord kinds (i + 1) hi

type ImportantScan =
  { important :: Boolean
  , valEnd :: Int
  , impStart :: Int
  , hasRawImportant :: Boolean
  , alwaysSetRaw :: Boolean
  }

scanImportant :: Array Int -> Array Int -> Array Int -> Array Int -> Int -> Int -> ImportantScan
scanImportant bytes kinds starts ends lo hi = go (hi - 1)
  where
  go i
    | i < lo =
        { important: false, valEnd: hi, impStart: hi, hasRawImportant: false, alwaysSetRaw: false }
    | otherwise =
        let
          s = tokPos starts i
          e = tokPos ends i
          k = tokKind kinds i
        in
          if isImportantSpan bytes s e then
            let spLo = trimSpacesEnd kinds lo i
            in
              { important: true
              , valEnd: spLo
              , impStart: spLo
              , hasRawImportant: true
              , alwaysSetRaw: false
              }
          else if isBareImportantSpan bytes s e then
            let
              j = skipSpacesCommentsBack kinds lo (i - 1)
              isBangBefore =
                if j >= lo then
                  if tokKind kinds j == tkWord then isBangSpan bytes (tokPos starts j) (tokPos ends j)
                  else false
                else false
            in
              if isBangBefore then
                let spLo = trimSpacesEnd kinds lo j
                in
                  { important: true
                  , valEnd: spLo
                  , impStart: spLo
                  , hasRawImportant: true
                  , alwaysSetRaw: true
                  }
              else if k /= tkSpace && k /= tkComment then
                { important: false, valEnd: hi, impStart: hi, hasRawImportant: false, alwaysSetRaw: false }
              else
                go (i - 1)
          else if k /= tkSpace && k /= tkComment then
            { important: false, valEnd: hi, impStart: hi, hasRawImportant: false, alwaysSetRaw: false }
          else
            go (i - 1)

skipSpacesCommentsBack :: Array Int -> Int -> Int -> Int
skipSpacesCommentsBack kinds lo j
  | j < lo = lo - 1
  | otherwise =
      let k = tokKind kinds j
      in if k == tkSpace || k == tkComment then skipSpacesCommentsBack kinds lo (j - 1) else j

checkMissedSemicolon :: Source -> Array Int -> Array Int -> Array Int -> Int -> Int -> Maybe CssSyntaxError
checkMissedSemicolon src kinds starts ends lo hi = goColon lo 0
  where
  goColon i brackets
    | i >= hi = Nothing
    | otherwise =
        let k = tokKind kinds i
        in
          if k == tkOpenParen then goColon (i + 1) (brackets + 1)
          else if k == tkCloseParen then goColon (i + 1) (brackets - 1)
          else if brackets == 0 && k == tkColon then
            if i == lo then
              let
                s = tokPos starts i
                e = tokPos ends i
              in Just (syntaxErrorRange src "Double colon" s e)
            else if tokKind kinds (i - 1) == tkWord then
              if isProgidSpan src.bytes (tokPos starts (i - 1)) (tokPos ends (i - 1)) then
                goColon (i + 1) brackets
              else
                Just (missedSemicolonErr src kinds starts ends lo i)
            else
              Just (missedSemicolonErr src kinds starts ends lo i)
          else
            goColon (i + 1) brackets

missedSemicolonErr :: Source -> Array Int -> Array Int -> Array Int -> Int -> Int -> CssSyntaxError
missedSemicolonErr src kinds starts ends lo colonIdx =
  let
    targetIdx = findSecondNonSpace kinds lo (colonIdx - 1) 0 (colonIdx - 1)
    k = tokKind kinds targetIdx
    errOff = if k == tkWord then tokPos ends targetIdx else tokPos starts targetIdx
  in
    syntaxErrorAt src "Missed semicolon" errOff

findSecondNonSpace :: Array Int -> Int -> Int -> Int -> Int -> Int
findSecondNonSpace kinds lo j found lastIdx
  | j < lo = lastIdx
  | tokKind kinds j /= tkSpace =
      let found' = found + 1
      in if found' == 2 then j else findSecondNonSpace kinds lo (j - 1) found' j
  | otherwise = findSecondNonSpace kinds lo (j - 1) found j
