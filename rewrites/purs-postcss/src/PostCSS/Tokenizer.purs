module PostCSS.Tokenizer
  ( TokenKind(..)
  , Token
  , TokenStream
  , tkSpace
  , tkOpenSquare
  , tkCloseSquare
  , tkOpenCurly
  , tkCloseCurly
  , tkColon
  , tkSemicolon
  , tkCloseParen
  , tkOpenParen
  , tkBrackets
  , tkString
  , tkAtWord
  , tkWord
  , tkComment
  , tkErrUnclosedString
  , tkErrUnclosedComment
  , tkErrUnclosedBracket
  , scanSpaceEnd
  , scanAtWordEnd
  , scanWordEnd
  , scanBackslashEnd
  , findUnescapedByte
  , findCommentEnd
  , isUnquotedUrl
  , scanParenOrBad
  , singleCtrlTag
  , tokenizeStream
  , tokenize
  , tokenKindFromTag
  , tokenKindName
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int.Bits ((.|.))
import Partial.Unsafe (unsafePartial)
import PostCSS.Ast (CssSyntaxError, Position)
import PostCSS.Source
  ( Source
  , byteAt
  , fromString
  , isAtEndByte
  , isBadBracketByte
  , isHexByte
  , isSingleCtrlByte
  , isSpaceByte
  , isUrlPrevByte
  , isWordEndByte
  , offsetToPosition
  , sliceSpan
  , syntaxErrorAt
  , utf8CharWidth
  )

-- Compact unboxed token kind tags for zero-allocation scanning.
tkSpace :: Int
tkSpace = 0

tkOpenSquare :: Int
tkOpenSquare = 1

tkCloseSquare :: Int
tkCloseSquare = 2

tkOpenCurly :: Int
tkOpenCurly = 3

tkCloseCurly :: Int
tkCloseCurly = 4

tkColon :: Int
tkColon = 5

tkSemicolon :: Int
tkSemicolon = 6

tkCloseParen :: Int
tkCloseParen = 7

tkOpenParen :: Int
tkOpenParen = 8

tkBrackets :: Int
tkBrackets = 9

tkString :: Int
tkString = 10

tkAtWord :: Int
tkAtWord = 11

tkWord :: Int
tkWord = 12

tkComment :: Int
tkComment = 13

tkErrUnclosedString :: Int
tkErrUnclosedString = 14

tkErrUnclosedComment :: Int
tkErrUnclosedComment = 15

tkErrUnclosedBracket :: Int
tkErrUnclosedBracket = 16

data TokenKind
  = TokSpace
  | TokOpenSquare
  | TokCloseSquare
  | TokOpenCurly
  | TokCloseCurly
  | TokColon
  | TokSemicolon
  | TokCloseParen
  | TokOpenParen
  | TokBrackets
  | TokString
  | TokAtWord
  | TokWord
  | TokComment

derive instance eqTokenKind :: Eq TokenKind

instance showTokenKind :: Show TokenKind where
  show = tokenKindName

tokenKindName :: TokenKind -> String
tokenKindName = case _ of
  TokSpace -> "space"
  TokOpenSquare -> "["
  TokCloseSquare -> "]"
  TokOpenCurly -> "{"
  TokCloseCurly -> "}"
  TokColon -> ":"
  TokSemicolon -> ";"
  TokCloseParen -> ")"
  TokOpenParen -> "("
  TokBrackets -> "brackets"
  TokString -> "string"
  TokAtWord -> "at-word"
  TokWord -> "word"
  TokComment -> "comment"

tokenKindFromTag :: Int -> TokenKind
tokenKindFromTag tag = case tag of
  0 -> TokSpace
  1 -> TokOpenSquare
  2 -> TokCloseSquare
  3 -> TokOpenCurly
  4 -> TokCloseCurly
  5 -> TokColon
  6 -> TokSemicolon
  7 -> TokCloseParen
  8 -> TokOpenParen
  9 -> TokBrackets
  10 -> TokString
  11 -> TokAtWord
  13 -> TokComment
  _ -> TokWord

type Token =
  { kind :: TokenKind
  , text :: String
  , start :: Position
  , end :: Position
  }

type TokenStream =
  { kinds :: Array Int
  , starts :: Array Int
  , ends :: Array Int
  , count :: Int
  }

singleCtrlTag :: Int -> Int
singleCtrlTag b = case b of
  91 -> tkOpenSquare
  93 -> tkCloseSquare
  123 -> tkOpenCurly
  125 -> tkCloseCurly
  58 -> tkColon
  59 -> tkSemicolon
  _ -> tkCloseParen

-- | Check whether `(` at `pos` is an unquoted `url(...)` call.
-- | Mirrors PostCSS: `RE_URL_NAME.test(css.substring(pos - 4, pos)) && !RE_QUOTED.test(css)`.
isUnquotedUrl :: Array Int -> Int -> Int -> Int -> Boolean
isUnquotedUrl bytes baseOff len pos =
  if pos - baseOff < 3 then false
  else
    let
      l = byteAt bytes (pos - 1) .|. 32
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
              else not (isQuotedAfter bytes len (pos + 1))

isQuotedAfter :: Array Int -> Int -> Int -> Boolean
isQuotedAfter bytes len i
  | i >= len = false
  | otherwise =
      let b = byteAt bytes i
      in
        if isSpaceByte b then
          isQuotedAfter bytes len (i + 1)
        else
          b == 34 || b == 39

-- | Scan forward from `start` for an unescaped matching byte `target`.
-- | Returns the byte index of `target`, or -1 if not found before `len`.
findUnescapedByte :: Array Int -> Int -> Int -> Int -> Int
findUnescapedByte bytes len start target = go start
  where
  go i
    | i >= len = -1
    | byteAt bytes i == target =
        if isEscaped bytes (i - 1) false then go (i + 1)
        else i
    | otherwise = go (i + 1)

isEscaped :: Array Int -> Int -> Boolean -> Boolean
isEscaped bytes i oddCount
  | i < 0 = oddCount
  | byteAt bytes i == 92 = isEscaped bytes (i - 1) (not oddCount)
  | otherwise = oddCount

-- | Scan forward from `start` for `*/`. Returns index of `*`, or -1 if unclosed.
findCommentEnd :: Array Int -> Int -> Int -> Int
findCommentEnd bytes len start = go start
  where
  limit = len - 1
  go i
    | i >= limit = -1
    | byteAt bytes i == 42 =
        if byteAt bytes (i + 1) == 47 then i
        else go (i + 1)
    | otherwise = go (i + 1)

-- | Scan space run starting at `pos + 1`.
scanSpaceEnd :: Array Int -> Int -> Int -> Int
scanSpaceEnd bytes len i
  | i >= len = i
  | isSpaceByte (byteAt bytes i) = scanSpaceEnd bytes len (i + 1)
  | otherwise = i

-- | Scan at-word end starting at `pos + 1`.
scanAtWordEnd :: Array Int -> Int -> Int -> Int
scanAtWordEnd bytes len i
  | i >= len = i
  | isAtEndByte (byteAt bytes i) = i
  | otherwise = scanAtWordEnd bytes len (i + 1)

-- | Scan word end starting at `pos + 1`.
scanWordEnd :: Array Int -> Int -> Int -> Int
scanWordEnd bytes len i
  | i >= len = i
  | otherwise =
      let b = byteAt bytes i
      in
        if isWordEndByte b then i
        else if b == 47 then
          if i + 1 < len then
            if byteAt bytes (i + 1) == 42 then i
            else scanWordEnd bytes len (i + 1)
          else
            scanWordEnd bytes len (i + 1)
        else scanWordEnd bytes len (i + 1)

-- | Scan backslash-escaped word starting at `pos` (where `bytes[pos] == 92`).
-- | Returns exclusive end index.
scanBackslashEnd :: Array Int -> Int -> Int -> Int
scanBackslashEnd bytes len pos =
  let
    -- Count consecutive backslashes starting at pos (no record allocation)
    nextIdx = skipBackslashes bytes len pos
    isOdd = ((nextIdx - pos) `mod` 2) == 0
  in
    if not isOdd || nextIdx + 1 >= len then
      nextIdx + 1
    else
      let c = byteAt bytes (nextIdx + 1)
      in
        if c == 47 || isSpaceByte c then
          nextIdx + 1
        else if c >= 0x80 then
          min len (nextIdx + 1 + utf8CharWidth c)
        else
          let p1 = nextIdx + 1
          in
            if isHexByte c then
              let hexEnd = skipHex bytes len (p1 + 1)
              in
                if hexEnd < len then
                  let c2 = byteAt bytes hexEnd
                  in
                    if c2 == 13 then
                      if hexEnd + 1 < len then
                        if byteAt bytes (hexEnd + 1) == 10 then hexEnd + 2
                        else hexEnd + 1
                      else
                        hexEnd + 1
                    else if isSpaceByte c2 then
                      hexEnd + 1
                    else
                      hexEnd
                else
                  hexEnd
            else
              p1 + 1
  where
  skipBackslashes bs n cur
    | cur + 1 >= n = cur
    | byteAt bs (cur + 1) == 92 = skipBackslashes bs n (cur + 1)
    | otherwise = cur

  skipHex bs n i
    | i >= n = i
    | isHexByte (byteAt bs i) = skipHex bs n (i + 1)
    | otherwise = i

-- | Scan for `)` after `(` (not unquoted url) while checking for `RE_BAD_BRACKET`.
-- | If valid returns `closeIdx >= 0`; if bad/unclosed returns `-(badLimit + 1)`.
scanParenOrBad :: Array Int -> Int -> Int -> Int
scanParenOrBad bytes len start = go start false
  where
  go i bad
    | i >= len = negate (len + 1)
    | otherwise =
        let b = byteAt bytes i
        in
          if b == 41 then
            if bad then negate (i + 1) else i
          else
            let bad' = bad || isBadBracketByte b
            in go (i + 1) bad'

-- | Zero-closure tail-recursive ST tokenization loop emitting into 3 flat Int arrays.
tokLoop
  :: forall r
   . Array Int
  -> Int
  -> Int
  -> Boolean
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> Int
  -> Int
  -> ST r Unit
tokLoop bytes baseOff len ignoreErrors kinds starts ends pos lastBad =
  if pos >= len then pure unit
  else do
    let b = byteAt bytes pos
    if isSpaceByte b then do
      let next = scanSpaceEnd bytes len (pos + 1)
      _ <- STArray.push tkSpace kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else if isSingleCtrlByte b then do
      let next = pos + 1
      _ <- STArray.push (singleCtrlTag b) kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else if b == 40 then do
      if isUnquotedUrl bytes baseOff len pos then do
        let closeIdx = findUnescapedByte bytes len (pos + 1) 41
        if closeIdx < 0 then do
          if ignoreErrors then do
            let next = pos + 1
            _ <- STArray.push tkBrackets kinds
            _ <- STArray.push pos starts
            _ <- STArray.push next ends
            tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
          else do
            _ <- STArray.push tkErrUnclosedBracket kinds
            _ <- STArray.push pos starts
            _ <- STArray.push len ends
            pure unit
        else do
          let next = closeIdx + 1
          _ <- STArray.push tkBrackets kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
      else if pos <= lastBad then do
        let next = pos + 1
        _ <- STArray.push tkOpenParen kinds
        _ <- STArray.push pos starts
        _ <- STArray.push next ends
        tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
      else do
        let res = scanParenOrBad bytes len (pos + 1)
        if res < 0 then do
          let
            badLimit = (negate res) - 1
            next = pos + 1
          _ <- STArray.push tkOpenParen kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          tokLoop bytes baseOff len ignoreErrors kinds starts ends next badLimit
        else do
          let next = res + 1
          _ <- STArray.push tkBrackets kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else if b == 39 || b == 34 then do
      let closeIdx = findUnescapedByte bytes len (pos + 1) b
      if closeIdx < 0 then do
        if ignoreErrors then do
          let next = min len (pos + 2)
          _ <- STArray.push tkString kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
        else do
          _ <- STArray.push tkErrUnclosedString kinds
          _ <- STArray.push pos starts
          _ <- STArray.push len ends
          pure unit
      else do
        let next = closeIdx + 1
        _ <- STArray.push tkString kinds
        _ <- STArray.push pos starts
        _ <- STArray.push next ends
        tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else if b == 64 then do
      let next = scanAtWordEnd bytes len (pos + 1)
      _ <- STArray.push tkAtWord kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else if b == 92 then do
      let next = scanBackslashEnd bytes len pos
      _ <- STArray.push tkWord kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else if b == 47 then do
      let
        isCommentStart =
          if pos + 1 < len then byteAt bytes (pos + 1) == 42
          else false
      if isCommentStart then do
        let closeStar = findCommentEnd bytes len (pos + 2)
        if closeStar < 0 then do
          if ignoreErrors then do
            _ <- STArray.push tkComment kinds
            _ <- STArray.push pos starts
            _ <- STArray.push len ends
            pure unit
          else do
            _ <- STArray.push tkErrUnclosedComment kinds
            _ <- STArray.push pos starts
            _ <- STArray.push len ends
            pure unit
        else do
          let next = closeStar + 2
          _ <- STArray.push tkComment kinds
          _ <- STArray.push pos starts
          _ <- STArray.push next ends
          tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
      else do
        let next = scanWordEnd bytes len (pos + 1)
        _ <- STArray.push tkWord kinds
        _ <- STArray.push pos starts
        _ <- STArray.push next ends
        tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad
    else do
      let next = scanWordEnd bytes len (pos + 1)
      _ <- STArray.push tkWord kinds
      _ <- STArray.push pos starts
      _ <- STArray.push next ends
      tokLoop bytes baseOff len ignoreErrors kinds starts ends next lastBad

-- | Tokenize a `Source` into 3 parallel flat `Array Int` buffers (zero string allocations).
tokenizeStream :: Source -> Boolean -> TokenStream
tokenizeStream src ignoreErrors = ST.run do
  kinds <- STArray.new
  starts <- STArray.new
  ends <- STArray.new
  tokLoop src.bytes src.baseOffset src.len ignoreErrors kinds starts ends src.baseOffset (-1)
  kArr <- STArray.unsafeFreeze kinds
  sArr <- STArray.unsafeFreeze starts
  eArr <- STArray.unsafeFreeze ends
  pure { kinds: kArr, starts: sArr, ends: eArr, count: Array.length kArr }

-- | Public tokenizer API returning materialized tokens with exact line/column positions.
tokenize :: String -> Either CssSyntaxError (Array Token)
tokenize css =
  let
    src = fromString css
    ts = tokenizeStream src false
    n = ts.count
  in
    if n > 0 then
      if unsafePartial (Array.unsafeIndex ts.kinds (n - 1)) >= tkErrUnclosedString then
        let
          errTag = unsafePartial (Array.unsafeIndex ts.kinds (n - 1))
          errPos = unsafePartial (Array.unsafeIndex ts.starts (n - 1))
          reason =
            if errTag == tkErrUnclosedString then "Unclosed string"
            else if errTag == tkErrUnclosedComment then "Unclosed comment"
            else "Unclosed bracket"
        in
          Left (syntaxErrorAt src reason errPos)
      else
        Right (materializeTokens src ts n)
    else
      Right []
  where
  materializeTokens src ts n = ST.run do
    out <- STArray.new
    ST.for 0 n \i -> do
      let
        k = unsafePartial (Array.unsafeIndex ts.kinds i)
        s = unsafePartial (Array.unsafeIndex ts.starts i)
        e = unsafePartial (Array.unsafeIndex ts.ends i)
      _ <- STArray.push
        { kind: tokenKindFromTag k
        , text: sliceSpan src s e
        , start: offsetToPosition src s
        , end: offsetToPosition src e
        }
        out
      pure unit
    STArray.unsafeFreeze out
