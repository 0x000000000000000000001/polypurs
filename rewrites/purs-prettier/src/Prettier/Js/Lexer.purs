module Prettier.Js.Lexer
  ( lexJs
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Prettier.Js.Token (CommentKind(..), LexResult, TokenKind(..))

-- | Lex a JS/TS source string into tokens + separated comment stream with
-- | line numbers, byte/code-unit spans, and blank-line metadata.
lexJs :: String -> Either String LexResult
lexJs src = ST.run do
  let len = CU.length src
  posRef <- STRef.new 0
  lineRef <- STRef.new 1
  errRef <- STRef.new (Nothing :: Maybe String)
  tokens <- STArray.new
  comments <- STArray.new
  tplBraceDepths <- STArray.new
  braceDepthRef <- STRef.new 0
  let
    fail msg = do
      _ <- STRef.write (Just msg) errRef
      pure unit

    peekAt :: Int -> Int
    peekAt idx = case CU.charAt idx src of
      Just ch -> toCharCode ch
      Nothing -> -1

    advance :: Int -> ST.ST _ Unit
    advance n = do
      p <- STRef.read posRef
      _ <- STRef.write (p + n) posRef
      pure unit

    pushTok :: TokenKind -> Int -> Int -> Int -> Int -> Boolean -> Boolean -> ST.ST _ Unit
    pushTok kind start end startLine endLine hadNl blankBefore = do
      _ <- STArray.push { kind, start, end, startLine, endLine, hadNewlineBefore: hadNl, blankLineBefore: blankBefore } tokens
      pure unit

    scanTemplateChunk :: Boolean -> Int -> Int -> Boolean -> Boolean -> ST.ST _ Unit
    scanTemplateChunk isHead tokStart tokStartLine hadNl blankBefore = do
      p0 <- STRef.read posRef
      let contentStart = p0
      doneRef <- STRef.new false
      ST.while
        ( do
            d <- STRef.read doneRef
            e <- STRef.read errRef
            p <- STRef.read posRef
            pure (not d && e == Nothing && p < len)
        )
        do
          p <- STRef.read posRef
          let c = peekAt p
          if c == 0x60 then do -- '`'
            let raw = CU.slice contentStart p src
            _ <- STRef.write (p + 1) posRef
            endLine <- STRef.read lineRef
            let kind = if isHead then TkTplNoSub raw else TkTplTail raw
            pushTok kind tokStart (p + 1) tokStartLine endLine hadNl blankBefore
            _ <- STRef.write true doneRef
            pure unit
          else if c == 0x24 && peekAt (p + 1) == 0x7B then do -- '${'
            let raw = CU.slice contentStart p src
            _ <- STRef.write (p + 2) posRef
            endLine <- STRef.read lineRef
            bd <- STRef.read braceDepthRef
            _ <- STArray.push bd tplBraceDepths
            _ <- STRef.write (bd + 1) braceDepthRef
            let kind = if isHead then TkTplHead raw else TkTplMid raw
            pushTok kind tokStart (p + 2) tokStartLine endLine hadNl blankBefore
            _ <- STRef.write true doneRef
            pure unit
          else if c == 0x5C then do -- '\'
            if p + 1 >= len then
              fail "Unterminated escape in template literal"
            else do
              let nc = peekAt (p + 1)
              when (nc == 0x0A) do
                _ <- STRef.modify (_ + 1) lineRef
                pure unit
              _ <- STRef.write (p + 2) posRef
              pure unit
          else do
            when (c == 0x0A) do
              _ <- STRef.modify (_ + 1) lineRef
              pure unit
            _ <- STRef.write (p + 1) posRef
            pure unit
      d <- STRef.read doneRef
      e <- STRef.read errRef
      when (not d && e == Nothing) do
        fail "Unterminated template literal"

  ST.while
    ( do
        e <- STRef.read errRef
        p <- STRef.read posRef
        pure (e == Nothing && p < len)
    )
    do
      -- Skip whitespace and collect comments, tracking newlines
      nlCountRef <- STRef.new 0
      anyNlRef <- STRef.new false
      wsDoneRef <- STRef.new false
      ST.while
        ( do
            d <- STRef.read wsDoneRef
            e <- STRef.read errRef
            p <- STRef.read posRef
            pure (not d && e == Nothing && p < len)
        )
        do
          p <- STRef.read posRef
          let c = peekAt p
          if c == 0x20 || c == 0x09 || c == 0x0D || c == 0xA0 || c == 0xFEFF then
            advance 1
          else if c == 0x0A then do
            _ <- STRef.modify (_ + 1) lineRef
            _ <- STRef.modify (_ + 1) nlCountRef
            _ <- STRef.write true anyNlRef
            advance 1
          else if c == 0x2F && peekAt (p + 1) == 0x2F then do -- '//'
            let cStart = p
            cStartLine <- STRef.read lineRef
            nlBefore <- STRef.read nlCountRef
            _ <- STRef.write (p + 2) posRef
            cDone <- STRef.new false
            ST.while
              ( do
                  cd <- STRef.read cDone
                  cp <- STRef.read posRef
                  pure (not cd && cp < len)
              )
              do
                cp <- STRef.read posRef
                let cc = peekAt cp
                if cc == 0x0A || cc == 0x0D then do
                  _ <- STRef.write true cDone
                  pure unit
                else do
                  _ <- STRef.write (cp + 1) posRef
                  pure unit
            cEnd <- STRef.read posRef
            let raw = CU.slice cStart cEnd src
            _ <- STArray.push
              { kind: LineComment
              , raw
              , start: cStart
              , end: cEnd
              , startLine: cStartLine
              , endLine: cStartLine
              , hasBlankLineBefore: nlBefore >= 2
              }
              comments
            _ <- STRef.write 0 nlCountRef
            pure unit
          else if c == 0x2F && peekAt (p + 1) == 0x2A then do -- '/*'
            let cStart = p
            cStartLine <- STRef.read lineRef
            nlBefore <- STRef.read nlCountRef
            _ <- STRef.write (p + 2) posRef
            cDone <- STRef.new false
            ST.while
              ( do
                  cd <- STRef.read cDone
                  cp <- STRef.read posRef
                  pure (not cd && cp < len)
              )
              do
                cp <- STRef.read posRef
                let cc = peekAt cp
                if cc == 0x2A && peekAt (cp + 1) == 0x2F then do
                  _ <- STRef.write (cp + 2) posRef
                  _ <- STRef.write true cDone
                  pure unit
                else do
                  when (cc == 0x0A) do
                    _ <- STRef.modify (_ + 1) lineRef
                    pure unit
                  _ <- STRef.write (cp + 1) posRef
                  pure unit
            cd <- STRef.read cDone
            if not cd then
              fail ("Unterminated block comment at " <> show cStart)
            else do
              cEnd <- STRef.read posRef
              cEndLine <- STRef.read lineRef
              when (cEndLine > cStartLine) do
                _ <- STRef.write true anyNlRef
                pure unit
              let raw = CU.slice cStart cEnd src
              _ <- STArray.push
                { kind: BlockComment
                , raw
                , start: cStart
                , end: cEnd
                , startLine: cStartLine
                , endLine: cEndLine
                , hasBlankLineBefore: nlBefore >= 2
                }
                comments
              _ <- STRef.write 0 nlCountRef
              pure unit
          else do
            _ <- STRef.write true wsDoneRef
            pure unit

      eNow <- STRef.read errRef
      p <- STRef.read posRef
      when (eNow == Nothing && p < len) do
        nlCount <- STRef.read nlCountRef
        hadNl <- STRef.read anyNlRef
        let blankBefore = nlCount >= 2
        startLine <- STRef.read lineRef
        let c = peekAt p
        let c1 = peekAt (p + 1)
        let c2 = peekAt (p + 2)
        if isIdentStart c then do
          let endIdx = advanceIdent src (p + 1) len
          _ <- STRef.write endIdx posRef
          pushTok (TkIdent (CU.slice p endIdx src)) p endIdx startLine startLine hadNl blankBefore
        else if isDigit c || (c == 0x2E && isDigit c1) then do
          let endIdx = scanJsNumber src p len
          _ <- STRef.write endIdx posRef
          pushTok (TkNumber (CU.slice p endIdx src)) p endIdx startLine startLine hadNl blankBefore
        else if c == 0x22 || c == 0x27 then do -- '"' or '\''
          let quoteCode = c
          let quoteChar = if c == 0x22 then '"' else '\''
          _ <- STRef.write (p + 1) posRef
          sDone <- STRef.new false
          ST.while
            ( do
                sd <- STRef.read sDone
                se <- STRef.read errRef
                sp <- STRef.read posRef
                pure (not sd && se == Nothing && sp < len)
            )
            do
              sp <- STRef.read posRef
              let sc = peekAt sp
              if sc == quoteCode then do
                let rawInner = CU.slice (p + 1) sp src
                _ <- STRef.write (sp + 1) posRef
                pushTok (TkString rawInner quoteChar) p (sp + 1) startLine startLine hadNl blankBefore
                _ <- STRef.write true sDone
                pure unit
              else if sc == 0x5C then do
                if sp + 1 >= len then
                  fail ("Unterminated string escape at " <> show sp)
                else do
                  when (peekAt (sp + 1) == 0x0A) do
                    _ <- STRef.modify (_ + 1) lineRef
                    pure unit
                  _ <- STRef.write (sp + 2) posRef
                  pure unit
              else if sc == 0x0A then
                fail ("Unterminated string literal at line " <> show startLine)
              else do
                _ <- STRef.write (sp + 1) posRef
                pure unit
          sd <- STRef.read sDone
          se <- STRef.read errRef
          when (not sd && se == Nothing) do
            fail ("Unterminated string literal at " <> show p)
        else if c == 0x60 then do -- '`'
          _ <- STRef.write (p + 1) posRef
          scanTemplateChunk true p startLine hadNl blankBefore
        else if c == 0x7B then do -- '{'
          _ <- STRef.modify (_ + 1) braceDepthRef
          _ <- STRef.write (p + 1) posRef
          pushTok TkLBrace p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x7D then do -- '}'
          bd <- STRef.read braceDepthRef
          let nextBd = if bd > 0 then bd - 1 else 0
          _ <- STRef.write nextBd braceDepthRef
          tplLen <- STArray.length tplBraceDepths
          mTplDepth <- if tplLen > 0 then STArray.peek (tplLen - 1) tplBraceDepths else pure Nothing
          case mTplDepth of
            Just td | td == nextBd -> do
              _ <- STArray.pop tplBraceDepths
              _ <- STRef.write (p + 1) posRef
              scanTemplateChunk false p startLine hadNl blankBefore
            _ -> do
              _ <- STRef.write (p + 1) posRef
              pushTok TkRBrace p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x28 then do
          advance 1
          pushTok TkLParen p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x29 then do
          advance 1
          pushTok TkRParen p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x5B then do
          advance 1
          pushTok TkLBracket p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x5D then do
          advance 1
          pushTok TkRBracket p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x3B then do
          advance 1
          pushTok TkSemi p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x2C then do
          advance 1
          pushTok TkComma p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x3A then do
          advance 1
          pushTok TkColon p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x7E then do
          advance 1
          pushTok TkBitNot p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x5E then do
          advance 1
          pushTok TkBitXor p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x2E then do -- '.', '...'
          if c1 == 0x2E && c2 == 0x2E then do
            advance 3
            pushTok TkEllipsis p (p + 3) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkDot p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x3F then do -- '?', '?.', '??', '??='
          if c1 == 0x2E && not (isDigit c2) then do
            advance 2
            pushTok TkOptChain p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3F then
            if c2 == 0x3D then do
              advance 3
              pushTok TkNullishAssign p (p + 3) startLine startLine hadNl blankBefore
            else do
              advance 2
              pushTok TkNullish p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkQuestion p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x3D then do -- '=', '==', '===', '=>'
          if c1 == 0x3E then do
            advance 2
            pushTok TkArrow p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3D then
            if c2 == 0x3D then do
              advance 3
              pushTok TkStrictEq p (p + 3) startLine startLine hadNl blankBefore
            else do
              advance 2
              pushTok TkEq p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkAssign p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x21 then do -- '!', '!=', '!=='
          if c1 == 0x3D then
            if c2 == 0x3D then do
              advance 3
              pushTok TkStrictNeq p (p + 3) startLine startLine hadNl blankBefore
            else do
              advance 2
              pushTok TkNeq p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkBang p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x3C then do -- '<', '<=', '<<'
          if c1 == 0x3D then do
            advance 2
            pushTok TkLte p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3C then do
            advance 2
            pushTok TkShl p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkLt p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x3E then do -- '>', '>=', '>>', '>>>'
          if c1 == 0x3D then do
            advance 2
            pushTok TkGte p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3E then
            if c2 == 0x3E then do
              advance 3
              pushTok TkUShr p (p + 3) startLine startLine hadNl blankBefore
            else do
              advance 2
              pushTok TkShr p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkGt p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x2B then do -- '+', '++', '+='
          if c1 == 0x2B then do
            advance 2
            pushTok TkPlusPlus p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3D then do
            advance 2
            pushTok TkPlusAssign p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkPlus p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x2D then do -- '-', '--', '-='
          if c1 == 0x2D then do
            advance 2
            pushTok TkMinusMinus p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3D then do
            advance 2
            pushTok TkMinusAssign p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkMinus p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x2A then do -- '*', '**', '*='
          if c1 == 0x2A then do
            advance 2
            pushTok TkStarStar p (p + 2) startLine startLine hadNl blankBefore
          else if c1 == 0x3D then do
            advance 2
            pushTok TkStarAssign p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkStar p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x2F then do -- '/', '/='
          if c1 == 0x3D then do
            advance 2
            pushTok TkSlashAssign p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkSlash p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x25 then do -- '%', '%='
          if c1 == 0x3D then do
            advance 2
            pushTok TkModAssign p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkPercent p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x26 then do -- '&', '&&', '&&='
          if c1 == 0x26 then
            if c2 == 0x3D then do
              advance 3
              pushTok TkAndAssign p (p + 3) startLine startLine hadNl blankBefore
            else do
              advance 2
              pushTok TkAnd p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkBitAnd p (p + 1) startLine startLine hadNl blankBefore
        else if c == 0x7C then do -- '|', '||', '||='
          if c1 == 0x7C then
            if c2 == 0x3D then do
              advance 3
              pushTok TkOrAssign p (p + 3) startLine startLine hadNl blankBefore
            else do
              advance 2
              pushTok TkOr p (p + 2) startLine startLine hadNl blankBefore
          else do
            advance 1
            pushTok TkBitOr p (p + 1) startLine startLine hadNl blankBefore
        else
          fail ("Unexpected character at offset " <> show p <> " (line " <> show startLine <> ")")

  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> do
      endLine <- STRef.read lineRef
      pushTok TkEof len len endLine endLine false false
      toksArr <- STArray.unsafeFreeze tokens
      comsArr <- STArray.unsafeFreeze comments
      pure (Right { tokens: toksArr, comments: comsArr })

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

isIdentStart :: Int -> Boolean
isIdentStart c
  | c < 0x80 =
      (c >= 0x41 && c <= 0x5A)
        || (c >= 0x61 && c <= 0x7A)
        || c == 0x5F
        || c == 0x24
  | c >= 0xD800 && c <= 0xDBFF = true
  | otherwise = inPairs unicodeIdStartRanges c

isIdentPart :: Int -> Boolean
isIdentPart c
  | c < 0x80 =
      (c >= 0x41 && c <= 0x5A)
        || (c >= 0x61 && c <= 0x7A)
        || (c >= 0x30 && c <= 0x39)
        || c == 0x5F
        || c == 0x24
  | c == 0x200C || c == 0x200D = true
  | c >= 0xD800 && c <= 0xDFFF = true
  | otherwise = inPairs unicodeIdStartRanges c || inPairs unicodeIdContOnlyRanges c

inPairs :: Array Int -> Int -> Boolean
inPairs ranges cp = ST.run do
  let count = Array.length ranges / 2
  loRef <- STRef.new 0
  hiRef <- STRef.new (count - 1)
  foundRef <- STRef.new false
  ST.while
    ( do
        lo <- STRef.read loRef
        hi <- STRef.read hiRef
        f <- STRef.read foundRef
        pure (not f && lo <= hi)
    )
    do
      lo <- STRef.read loRef
      hi <- STRef.read hiRef
      let mid = (lo + hi) / 2
      let idx = mid * 2
      case Array.index ranges idx, Array.index ranges (idx + 1) of
        Just start, Just end ->
          if cp < start then do
            _ <- STRef.write (mid - 1) hiRef
            pure unit
          else if cp > end then do
            _ <- STRef.write (mid + 1) loRef
            pure unit
          else do
            _ <- STRef.write true foundRef
            pure unit
        _, _ -> do
          _ <- STRef.write (-1) hiRef
          pure unit
  STRef.read foundRef

unicodeIdStartRanges :: Array Int
unicodeIdStartRanges =
  [ 0xAA, 0xAA, 0xB5, 0xB5, 0xBA, 0xBA, 0xC0, 0xD6, 0xD8, 0xF6, 0xF8, 0x2C1
  , 0x2C6, 0x2D1, 0x2E0, 0x2E4, 0x2EC, 0x2EC, 0x2EE, 0x2EE, 0x370, 0x374, 0x376, 0x377
  , 0x37A, 0x37D, 0x37F, 0x37F, 0x386, 0x386, 0x388, 0x38A, 0x38C, 0x38C, 0x38E, 0x3A1
  , 0x3A3, 0x3F5, 0x3F7, 0x481, 0x48A, 0x52F, 0x531, 0x556, 0x559, 0x559, 0x560, 0x588
  , 0x5D0, 0x5EA, 0x5EF, 0x5F2, 0x620, 0x64A, 0x66E, 0x66F, 0x671, 0x6D3, 0x6D5, 0x6D5
  , 0x6E5, 0x6E6, 0x6EE, 0x6EF, 0x6FA, 0x6FC, 0x6FF, 0x6FF, 0x710, 0x710, 0x712, 0x72F
  , 0x74D, 0x7A5, 0x7B1, 0x7B1, 0x7CA, 0x7EA, 0x7F4, 0x7F5, 0x7FA, 0x7FA, 0x800, 0x815
  , 0x81A, 0x81A, 0x824, 0x824, 0x828, 0x828, 0x840, 0x858, 0x860, 0x86A, 0x870, 0x887
  , 0x889, 0x88E, 0x8A0, 0x8C9, 0x904, 0x939, 0x93D, 0x93D, 0x950, 0x950, 0x958, 0x961
  , 0x971, 0x980, 0x985, 0x98C, 0x98F, 0x990, 0x993, 0x9A8, 0x9AA, 0x9B0, 0x9B2, 0x9B2
  , 0x9B6, 0x9B9, 0x9BD, 0x9BD, 0x9CE, 0x9CE, 0x9DC, 0x9DD, 0x9DF, 0x9E1, 0x9F0, 0x9F1
  , 0x9FC, 0x9FC, 0xA05, 0xA0A, 0xA0F, 0xA10, 0xA13, 0xA28, 0xA2A, 0xA30, 0xA32, 0xA33
  , 0xA35, 0xA36, 0xA38, 0xA39, 0xA59, 0xA5C, 0xA5E, 0xA5E, 0xA72, 0xA74, 0xA85, 0xA8D
  , 0xA8F, 0xA91, 0xA93, 0xAA8, 0xAAA, 0xAB0, 0xAB2, 0xAB3, 0xAB5, 0xAB9, 0xABD, 0xABD
  , 0xAD0, 0xAD0, 0xAE0, 0xAE1, 0xAF9, 0xAF9, 0xB05, 0xB0C, 0xB0F, 0xB10, 0xB13, 0xB28
  , 0xB2A, 0xB30, 0xB32, 0xB33, 0xB35, 0xB39, 0xB3D, 0xB3D, 0xB5C, 0xB5D, 0xB5F, 0xB61
  , 0xB71, 0xB71, 0xB83, 0xB83, 0xB85, 0xB8A, 0xB8E, 0xB90, 0xB92, 0xB95, 0xB99, 0xB9A
  , 0xB9C, 0xB9C, 0xB9E, 0xB9F, 0xBA3, 0xBA4, 0xBA8, 0xBAA, 0xBAE, 0xBB9, 0xBD0, 0xBD0
  , 0xC05, 0xC0C, 0xC0E, 0xC10, 0xC12, 0xC28, 0xC2A, 0xC39, 0xC3D, 0xC3D, 0xC58, 0xC5A
  , 0xC5D, 0xC5D, 0xC60, 0xC61, 0xC80, 0xC80, 0xC85, 0xC8C, 0xC8E, 0xC90, 0xC92, 0xCA8
  , 0xCAA, 0xCB3, 0xCB5, 0xCB9, 0xCBD, 0xCBD, 0xCDD, 0xCDE, 0xCE0, 0xCE1, 0xCF1, 0xCF2
  , 0xD04, 0xD0C, 0xD0E, 0xD10, 0xD12, 0xD3A, 0xD3D, 0xD3D, 0xD4E, 0xD4E, 0xD54, 0xD56
  , 0xD5F, 0xD61, 0xD7A, 0xD7F, 0xD85, 0xD96, 0xD9A, 0xDB1, 0xDB3, 0xDBB, 0xDBD, 0xDBD
  , 0xDC0, 0xDC6, 0xE01, 0xE30, 0xE32, 0xE33, 0xE40, 0xE46, 0xE81, 0xE82, 0xE84, 0xE84
  , 0xE86, 0xE8A, 0xE8C, 0xEA3, 0xEA5, 0xEA5, 0xEA7, 0xEB0, 0xEB2, 0xEB3, 0xEBD, 0xEBD
  , 0xEC0, 0xEC4, 0xEC6, 0xEC6, 0xEDC, 0xEDF, 0xF00, 0xF00, 0xF40, 0xF47, 0xF49, 0xF6C
  , 0xF88, 0xF8C, 0x1000, 0x102A, 0x103F, 0x103F, 0x1050, 0x1055, 0x105A, 0x105D, 0x1061, 0x1061
  , 0x1065, 0x1066, 0x106E, 0x1070, 0x1075, 0x1081, 0x108E, 0x108E, 0x10A0, 0x10C5, 0x10C7, 0x10C7
  , 0x10CD, 0x10CD, 0x10D0, 0x10FA, 0x10FC, 0x1248, 0x124A, 0x124D, 0x1250, 0x1256, 0x1258, 0x1258
  , 0x125A, 0x125D, 0x1260, 0x1288, 0x128A, 0x128D, 0x1290, 0x12B0, 0x12B2, 0x12B5, 0x12B8, 0x12BE
  , 0x12C0, 0x12C0, 0x12C2, 0x12C5, 0x12C8, 0x12D6, 0x12D8, 0x1310, 0x1312, 0x1315, 0x1318, 0x135A
  , 0x1380, 0x138F, 0x13A0, 0x13F5, 0x13F8, 0x13FD, 0x1401, 0x166C, 0x166F, 0x167F, 0x1681, 0x169A
  , 0x16A0, 0x16EA, 0x16EE, 0x16F8, 0x1700, 0x1711, 0x171F, 0x1731, 0x1740, 0x1751, 0x1760, 0x176C
  , 0x176E, 0x1770, 0x1780, 0x17B3, 0x17D7, 0x17D7, 0x17DC, 0x17DC, 0x1820, 0x1878, 0x1880, 0x18A8
  , 0x18AA, 0x18AA, 0x18B0, 0x18F5, 0x1900, 0x191E, 0x1950, 0x196D, 0x1970, 0x1974, 0x1980, 0x19AB
  , 0x19B0, 0x19C9, 0x1A00, 0x1A16, 0x1A20, 0x1A54, 0x1AA7, 0x1AA7, 0x1B05, 0x1B33, 0x1B45, 0x1B4C
  , 0x1B83, 0x1BA0, 0x1BAE, 0x1BAF, 0x1BBA, 0x1BE5, 0x1C00, 0x1C23, 0x1C4D, 0x1C4F, 0x1C5A, 0x1C7D
  , 0x1C80, 0x1C8A, 0x1C90, 0x1CBA, 0x1CBD, 0x1CBF, 0x1CE9, 0x1CEC, 0x1CEE, 0x1CF3, 0x1CF5, 0x1CF6
  , 0x1CFA, 0x1CFA, 0x1D00, 0x1DBF, 0x1E00, 0x1F15, 0x1F18, 0x1F1D, 0x1F20, 0x1F45, 0x1F48, 0x1F4D
  , 0x1F50, 0x1F57, 0x1F59, 0x1F59, 0x1F5B, 0x1F5B, 0x1F5D, 0x1F5D, 0x1F5F, 0x1F7D, 0x1F80, 0x1FB4
  , 0x1FB6, 0x1FBC, 0x1FBE, 0x1FBE, 0x1FC2, 0x1FC4, 0x1FC6, 0x1FCC, 0x1FD0, 0x1FD3, 0x1FD6, 0x1FDB
  , 0x1FE0, 0x1FEC, 0x1FF2, 0x1FF4, 0x1FF6, 0x1FFC, 0x2071, 0x2071, 0x207F, 0x207F, 0x2090, 0x209C
  , 0x2102, 0x2102, 0x2107, 0x2107, 0x210A, 0x2113, 0x2115, 0x2115, 0x2118, 0x211D, 0x2124, 0x2124
  , 0x2126, 0x2126, 0x2128, 0x2128, 0x212A, 0x2139, 0x213C, 0x213F, 0x2145, 0x2149, 0x214E, 0x214E
  , 0x2160, 0x2188, 0x2C00, 0x2CE4, 0x2CEB, 0x2CEE, 0x2CF2, 0x2CF3, 0x2D00, 0x2D25, 0x2D27, 0x2D27
  , 0x2D2D, 0x2D2D, 0x2D30, 0x2D67, 0x2D6F, 0x2D6F, 0x2D80, 0x2D96, 0x2DA0, 0x2DA6, 0x2DA8, 0x2DAE
  , 0x2DB0, 0x2DB6, 0x2DB8, 0x2DBE, 0x2DC0, 0x2DC6, 0x2DC8, 0x2DCE, 0x2DD0, 0x2DD6, 0x2DD8, 0x2DDE
  , 0x3005, 0x3007, 0x3021, 0x3029, 0x3031, 0x3035, 0x3038, 0x303C, 0x3041, 0x3096, 0x309B, 0x309F
  , 0x30A1, 0x30FA, 0x30FC, 0x30FF, 0x3105, 0x312F, 0x3131, 0x318E, 0x31A0, 0x31BF, 0x31F0, 0x31FF
  , 0x3400, 0x4DBF, 0x4E00, 0xA48C, 0xA4D0, 0xA4FD, 0xA500, 0xA60C, 0xA610, 0xA61F, 0xA62A, 0xA62B
  , 0xA640, 0xA66E, 0xA67F, 0xA69D, 0xA6A0, 0xA6EF, 0xA717, 0xA71F, 0xA722, 0xA788, 0xA78B, 0xA7CD
  , 0xA7D0, 0xA7D1, 0xA7D3, 0xA7D3, 0xA7D5, 0xA7DC, 0xA7F2, 0xA801, 0xA803, 0xA805, 0xA807, 0xA80A
  , 0xA80C, 0xA822, 0xA840, 0xA873, 0xA882, 0xA8B3, 0xA8F2, 0xA8F7, 0xA8FB, 0xA8FB, 0xA8FD, 0xA8FE
  , 0xA90A, 0xA925, 0xA930, 0xA946, 0xA960, 0xA97C, 0xA984, 0xA9B2, 0xA9CF, 0xA9CF, 0xA9E0, 0xA9E4
  , 0xA9E6, 0xA9EF, 0xA9FA, 0xA9FE, 0xAA00, 0xAA28, 0xAA40, 0xAA42, 0xAA44, 0xAA4B, 0xAA60, 0xAA76
  , 0xAA7A, 0xAA7A, 0xAA7E, 0xAAAF, 0xAAB1, 0xAAB1, 0xAAB5, 0xAAB6, 0xAAB9, 0xAABD, 0xAAC0, 0xAAC0
  , 0xAAC2, 0xAAC2, 0xAADB, 0xAADD, 0xAAE0, 0xAAEA, 0xAAF2, 0xAAF4, 0xAB01, 0xAB06, 0xAB09, 0xAB0E
  , 0xAB11, 0xAB16, 0xAB20, 0xAB26, 0xAB28, 0xAB2E, 0xAB30, 0xAB5A, 0xAB5C, 0xAB69, 0xAB70, 0xABE2
  , 0xAC00, 0xD7A3, 0xD7B0, 0xD7C6, 0xD7CB, 0xD7FB, 0xF900, 0xFA6D, 0xFA70, 0xFAD9, 0xFB00, 0xFB06
  , 0xFB13, 0xFB17, 0xFB1D, 0xFB1D, 0xFB1F, 0xFB28, 0xFB2A, 0xFB36, 0xFB38, 0xFB3C, 0xFB3E, 0xFB3E
  , 0xFB40, 0xFB41, 0xFB43, 0xFB44, 0xFB46, 0xFBB1, 0xFBD3, 0xFD3D, 0xFD50, 0xFD8F, 0xFD92, 0xFDC7
  , 0xFDF0, 0xFDFB, 0xFE70, 0xFE74, 0xFE76, 0xFEFC, 0xFF21, 0xFF3A, 0xFF41, 0xFF5A, 0xFF66, 0xFFBE
  , 0xFFC2, 0xFFC7, 0xFFCA, 0xFFCF, 0xFFD2, 0xFFD7, 0xFFDA, 0xFFDC
  ]

unicodeIdContOnlyRanges :: Array Int
unicodeIdContOnlyRanges =
  [ 0xB7, 0xB7, 0x300, 0x36F, 0x387, 0x387, 0x483, 0x487, 0x591, 0x5BD, 0x5BF, 0x5BF
  , 0x5C1, 0x5C2, 0x5C4, 0x5C5, 0x5C7, 0x5C7, 0x610, 0x61A, 0x64B, 0x669, 0x670, 0x670
  , 0x6D6, 0x6DC, 0x6DF, 0x6E4, 0x6E7, 0x6E8, 0x6EA, 0x6ED, 0x6F0, 0x6F9, 0x711, 0x711
  , 0x730, 0x74A, 0x7A6, 0x7B0, 0x7C0, 0x7C9, 0x7EB, 0x7F3, 0x7FD, 0x7FD, 0x816, 0x819
  , 0x81B, 0x823, 0x825, 0x827, 0x829, 0x82D, 0x859, 0x85B, 0x897, 0x89F, 0x8CA, 0x8E1
  , 0x8E3, 0x903, 0x93A, 0x93C, 0x93E, 0x94F, 0x951, 0x957, 0x962, 0x963, 0x966, 0x96F
  , 0x981, 0x983, 0x9BC, 0x9BC, 0x9BE, 0x9C4, 0x9C7, 0x9C8, 0x9CB, 0x9CD, 0x9D7, 0x9D7
  , 0x9E2, 0x9E3, 0x9E6, 0x9EF, 0x9FE, 0x9FE, 0xA01, 0xA03, 0xA3C, 0xA3C, 0xA3E, 0xA42
  , 0xA47, 0xA48, 0xA4B, 0xA4D, 0xA51, 0xA51, 0xA66, 0xA71, 0xA75, 0xA75, 0xA81, 0xA83
  , 0xABC, 0xABC, 0xABE, 0xAC5, 0xAC7, 0xAC9, 0xACB, 0xACD, 0xAE2, 0xAE3, 0xAE6, 0xAEF
  , 0xAFA, 0xAFF, 0xB01, 0xB03, 0xB3C, 0xB3C, 0xB3E, 0xB44, 0xB47, 0xB48, 0xB4B, 0xB4D
  , 0xB55, 0xB57, 0xB62, 0xB63, 0xB66, 0xB6F, 0xB82, 0xB82, 0xBBE, 0xBC2, 0xBC6, 0xBC8
  , 0xBCA, 0xBCD, 0xBD7, 0xBD7, 0xBE6, 0xBEF, 0xC00, 0xC04, 0xC3C, 0xC3C, 0xC3E, 0xC44
  , 0xC46, 0xC48, 0xC4A, 0xC4D, 0xC55, 0xC56, 0xC62, 0xC63, 0xC66, 0xC6F, 0xC81, 0xC83
  , 0xCBC, 0xCBC, 0xCBE, 0xCC4, 0xCC6, 0xCC8, 0xCCA, 0xCCD, 0xCD5, 0xCD6, 0xCE2, 0xCE3
  , 0xCE6, 0xCEF, 0xCF3, 0xCF3, 0xD00, 0xD03, 0xD3B, 0xD3C, 0xD3E, 0xD44, 0xD46, 0xD48
  , 0xD4A, 0xD4D, 0xD57, 0xD57, 0xD62, 0xD63, 0xD66, 0xD6F, 0xD81, 0xD83, 0xDCA, 0xDCA
  , 0xDCF, 0xDD4, 0xDD6, 0xDD6, 0xDD8, 0xDDF, 0xDE6, 0xDEF, 0xDF2, 0xDF3, 0xE31, 0xE31
  , 0xE34, 0xE3A, 0xE47, 0xE4E, 0xE50, 0xE59, 0xEB1, 0xEB1, 0xEB4, 0xEBC, 0xEC8, 0xECE
  , 0xED0, 0xED9, 0xF18, 0xF19, 0xF20, 0xF29, 0xF35, 0xF35, 0xF37, 0xF37, 0xF39, 0xF39
  , 0xF3E, 0xF3F, 0xF71, 0xF84, 0xF86, 0xF87, 0xF8D, 0xF97, 0xF99, 0xFBC, 0xFC6, 0xFC6
  , 0x102B, 0x103E, 0x1040, 0x1049, 0x1056, 0x1059, 0x105E, 0x1060, 0x1062, 0x1064, 0x1067, 0x106D
  , 0x1071, 0x1074, 0x1082, 0x108D, 0x108F, 0x109D, 0x135D, 0x135F, 0x1369, 0x1371, 0x1712, 0x1715
  , 0x1732, 0x1734, 0x1752, 0x1753, 0x1772, 0x1773, 0x17B4, 0x17D3, 0x17DD, 0x17DD, 0x17E0, 0x17E9
  , 0x180B, 0x180D, 0x180F, 0x1819, 0x18A9, 0x18A9, 0x1920, 0x192B, 0x1930, 0x193B, 0x1946, 0x194F
  , 0x19D0, 0x19DA, 0x1A17, 0x1A1B, 0x1A55, 0x1A5E, 0x1A60, 0x1A7C, 0x1A7F, 0x1A89, 0x1A90, 0x1A99
  , 0x1AB0, 0x1ABD, 0x1ABF, 0x1ACE, 0x1B00, 0x1B04, 0x1B34, 0x1B44, 0x1B50, 0x1B59, 0x1B6B, 0x1B73
  , 0x1B80, 0x1B82, 0x1BA1, 0x1BAD, 0x1BB0, 0x1BB9, 0x1BE6, 0x1BF3, 0x1C24, 0x1C37, 0x1C40, 0x1C49
  , 0x1C50, 0x1C59, 0x1CD0, 0x1CD2, 0x1CD4, 0x1CE8, 0x1CED, 0x1CED, 0x1CF4, 0x1CF4, 0x1CF7, 0x1CF9
  , 0x1DC0, 0x1DFF, 0x200C, 0x200D, 0x203F, 0x2040, 0x2054, 0x2054, 0x20D0, 0x20DC, 0x20E1, 0x20E1
  , 0x20E5, 0x20F0, 0x2CEF, 0x2CF1, 0x2D7F, 0x2D7F, 0x2DE0, 0x2DFF, 0x302A, 0x302F, 0x3099, 0x309A
  , 0x30FB, 0x30FB, 0xA620, 0xA629, 0xA66F, 0xA66F, 0xA674, 0xA67D, 0xA69E, 0xA69F, 0xA6F0, 0xA6F1
  , 0xA802, 0xA802, 0xA806, 0xA806, 0xA80B, 0xA80B, 0xA823, 0xA827, 0xA82C, 0xA82C, 0xA880, 0xA881
  , 0xA8B4, 0xA8C5, 0xA8D0, 0xA8D9, 0xA8E0, 0xA8F1, 0xA8FF, 0xA909, 0xA926, 0xA92D, 0xA947, 0xA953
  , 0xA980, 0xA983, 0xA9B3, 0xA9C0, 0xA9D0, 0xA9D9, 0xA9E5, 0xA9E5, 0xA9F0, 0xA9F9, 0xAA29, 0xAA36
  , 0xAA43, 0xAA43, 0xAA4C, 0xAA4D, 0xAA50, 0xAA59, 0xAA7B, 0xAA7D, 0xAAB0, 0xAAB0, 0xAAB2, 0xAAB4
  , 0xAAB7, 0xAAB8, 0xAABE, 0xAABF, 0xAAC1, 0xAAC1, 0xAAEB, 0xAAEF, 0xAAF5, 0xAAF6, 0xABE3, 0xABEA
  , 0xABEC, 0xABED, 0xABF0, 0xABF9, 0xFB1E, 0xFB1E, 0xFE00, 0xFE0F, 0xFE20, 0xFE2F, 0xFE33, 0xFE34
  , 0xFE4D, 0xFE4F, 0xFF10, 0xFF19, 0xFF3F, 0xFF3F, 0xFF65, 0xFF65
  ]

advanceIdent :: String -> Int -> Int -> Int
advanceIdent s i len
  | i >= len = i
  | otherwise = case CU.charAt i s of
      Just ch | isIdentPart (toCharCode ch) -> advanceIdent s (i + 1) len
      _ -> i

scanJsNumber :: String -> Int -> Int -> Int
scanJsNumber s start len =
  let
    c0 = charCodeAt s start
    c1 = charCodeAt s (start + 1)
  in
    if c0 == 0x30 && (c1 == 0x78 || c1 == 0x58 || c1 == 0x62 || c1 == 0x42 || c1 == 0x6F || c1 == 0x4F) then
      advanceNumChars s (start + 2) len
    else
      let
        i1 = advanceDigitsSep s start len
        i2 =
          if charCodeAt s i1 == 0x2E && charCodeAt s (i1 + 1) /= 0x2E then
            advanceDigitsSep s (i1 + 1) len
          else
            i1
        ce = charCodeAt s i2
      in
        if ce == 0x65 || ce == 0x45 then
          let
            cs = charCodeAt s (i2 + 1)
            i3 = if cs == 0x2B || cs == 0x2D then i2 + 2 else i2 + 1
          in
            advanceDigitsSep s i3 len
        else
          i2

charCodeAt :: String -> Int -> Int
charCodeAt s i = case CU.charAt i s of
  Just ch -> toCharCode ch
  Nothing -> -1

advanceDigitsSep :: String -> Int -> Int -> Int
advanceDigitsSep s i len
  | i >= len = i
  | otherwise =
      let c = charCodeAt s i
      in if isDigit c || c == 0x5F then advanceDigitsSep s (i + 1) len else i

advanceNumChars :: String -> Int -> Int -> Int
advanceNumChars s i len
  | i >= len = i
  | otherwise =
      let c = charCodeAt s i
      in if isDigit c || (c >= 0x41 && c <= 0x46) || (c >= 0x61 && c <= 0x66) || c == 0x5F then
           advanceNumChars s (i + 1) len
         else i
