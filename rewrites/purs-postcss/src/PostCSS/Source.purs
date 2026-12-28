module PostCSS.Source
  ( Source
  , fromString
  , byteAt
  , isSpaceByte
  , isAtEndByte
  , isWordEndByte
  , isBadBracketByte
  , isUrlPrevByte
  , isHexByte
  , isWordCharByte
  , isSingleCtrlByte
  , sliceText
  , sliceSpan
  , offsetToPosition
  , syntaxErrorAt
  , syntaxErrorRange
  , spanHasWordChar
  , isImportantSpan
  , isBareImportantSpan
  , isBangSpan
  , isProgidSpan
  , startsWithDoubleDash
  , spanContainsByte
  , spanLastByte
  , isAtNameEndByte
  , jsWhitespaceWidth
  , isJsWhitespaceString
  , stripNonSpace
  , trimTrailingNonNewline
  , utf8CharWidth
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Int.Bits ((.|.))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Node.Buffer.Immutable (ImmutableBuffer)
import Node.Buffer.Immutable as Buf
import Node.Encoding (Encoding(..))
import Partial.Unsafe (unsafePartial)
import PostCSS.Ast (CssSyntaxError(..), Position)

type Source =
  { raw :: String
  , buf :: ImmutableBuffer
  , bytes :: Array Int
  , len :: Int
  , hasBOM :: Boolean
  , isAscii :: Boolean
  , baseOffset :: Int
  }

-- Pure inline ASCII byte classifiers (zero CAF/thread-local/array lookup overhead
-- across purjs, gopurs, and purust).

isSpaceByte :: Int -> Boolean
isSpaceByte b =
  if b > 32 then false
  else b == 32 || b == 10 || b == 9 || b == 13 || b == 12

isWordEndByte :: Int -> Boolean
isWordEndByte b
  | b >= 97 && b <= 122 = false -- a..z
  | b == 45 || b == 46 = false  -- '-' '.'
  | b >= 48 && b <= 57 = false  -- 0..9
  | b >= 65 && b <= 90 = false  -- A..Z
  | b > 125 = false
  | b <= 32 = b == 32 || b == 10 || b == 9 || b == 13 || b == 12
  | b == 95 || b == 44 || b == 37 || b == 43 = false -- '_' ',' '%' '+'
  | otherwise =
      b == 58 || b == 59 || b == 40 || b == 41 || b == 123 || b == 125
        || b == 34 || b == 39 || b == 33 || b == 35 || b == 64
        || b == 91 || b == 92 || b == 93

isAtEndByte :: Int -> Boolean
isAtEndByte b
  | b >= 97 && b <= 122 = false
  | b == 45 = false
  | b >= 48 && b <= 57 = false
  | b >= 65 && b <= 90 = false
  | b > 125 = false
  | b <= 32 = b == 32 || b == 10 || b == 9 || b == 13 || b == 12
  | otherwise =
      b == 59 || b == 123 || b == 125 || b == 40 || b == 41
        || b == 34 || b == 39 || b == 35 || b == 47
        || b == 91 || b == 92 || b == 93

isBadBracketByte :: Int -> Boolean
isBadBracketByte b
  | b > 92 = false
  | b >= 48 && b <= 91 = false
  | otherwise =
      b == 10 || b == 13 || b == 34 || b == 39 || b == 40 || b == 47 || b == 92

isUrlPrevByte :: Int -> Boolean
isUrlPrevByte b
  | b > 125 = false
  | b <= 32 = b == 32 || b == 10 || b == 9 || b == 13 || b == 12
  | otherwise =
      b == 58 || b == 44 || b == 40 || b == 41 || b == 59
        || b == 34 || b == 39 || b == 47
        || b == 91 || b == 93 || b == 123 || b == 125

isHexByte :: Int -> Boolean
isHexByte b =
  (b >= 48 && b <= 57) || (b >= 97 && b <= 102) || (b >= 65 && b <= 70)

isWordCharByte :: Int -> Boolean
isWordCharByte b =
  (b >= 97 && b <= 122) || (b >= 48 && b <= 57) || (b >= 65 && b <= 90) || b == 95

isSingleCtrlByte :: Int -> Boolean
isSingleCtrlByte b =
  b == 58 || b == 59 || b == 123 || b == 125 || b == 41 || b == 91 || b == 93

-- | Build a `Source` from a CSS string.
-- | Mathematical invariant: for every Unicode string, `utf8ByteLen >= utf16CodeUnitLen`
-- | with equality iff every character is 7-bit ASCII (0x00..0x7F). Thus `SCU.length css == len`
-- | certifies pure ASCII in O(1) without scanning `bytes`, enabling direct O(1) zero-copy
-- | `SCU.slice` across purjs, gopurs, and purust.
fromString :: String -> Source
fromString css =
  let
    buf = Buf.fromString css UTF8
    bytes = Buf.toArray buf
    len = Array.length bytes
    hasBOM =
      if len < 3 then false
      else if unsafePartial (Array.unsafeIndex bytes 0) /= 0xEF then false
      else
        let
          b1 = unsafePartial (Array.unsafeIndex bytes 1)
          b2 = unsafePartial (Array.unsafeIndex bytes 2)
        in
          (b1 == 0xBB && b2 == 0xBF) || (b1 == 0xBF && b2 == 0xBE)
    baseOffset = if hasBOM then 3 else 0
    isAscii = if hasBOM then false else SCU.length css == len
  in
    { raw: css, buf, bytes, len, hasBOM, isAscii, baseOffset }

byteAt :: Array Int -> Int -> Int
byteAt bytes idx = unsafePartial (Array.unsafeIndex bytes idx)

-- | Direct O(1) slice for non-whitespace text tokens (props, values, selectors, at-rule names/params).
sliceText :: Source -> Int -> Int -> String
sliceText src start end
  | start >= end = ""
  | src.isAscii = SCU.slice start end src.raw
  | otherwise = Buf.readString UTF8 start end src.buf

-- | Slice UTF-8 byte range [start, end) into a PureScript String.
-- | Fast-paths empty, common ASCII whitespace/punctuation spans (avoiding allocations for
-- | `before` and `between` raws), and direct O(1) `SCU.slice` on pure-ASCII inputs.
sliceSpan :: Source -> Int -> Int -> String
sliceSpan src start end
  | start >= end = ""
  | otherwise =
      let
        bytes = src.bytes
        b0 = byteAt bytes start
      in
        if b0 > 59 then
          if src.isAscii then SCU.slice start end src.raw
          else Buf.readString UTF8 start end src.buf
        else
          let n = end - start
          in
            if n == 1 then
              if b0 == 32 then " "
              else if b0 == 10 then "\n"
              else if b0 == 58 then ":"
              else if b0 == 59 then ";"
              else if b0 == 48 then "0"
              else if b0 == 49 then "1"
              else if b0 == 9 then "\t"
              else if b0 == 44 then ","
              else if b0 == 42 then "*"
              else if src.isAscii then SCU.slice start end src.raw
              else Buf.readString UTF8 start end src.buf
            else if b0 == 10 then
              if n == 3 then
                let
                  b1 = byteAt bytes (start + 1)
                  b2 = byteAt bytes (start + 2)
                in
                  if b1 == 32 && b2 == 32 then "\n  "
                  else if b1 == 9 && b2 == 9 then "\n\t\t"
                  else if b1 == 10 && b2 == 32 then "\n\n "
                  else if src.isAscii then SCU.slice start end src.raw
                  else Buf.readString UTF8 start end src.buf
              else if n == 5 then
                if byteAt bytes (start + 1) == 32
                  && byteAt bytes (start + 2) == 32
                  && byteAt bytes (start + 3) == 32
                  && byteAt bytes (start + 4) == 32 then "\n    "
                else if src.isAscii then SCU.slice start end src.raw
                else Buf.readString UTF8 start end src.buf
              else if n == 2 then
                let b1 = byteAt bytes (start + 1)
                in
                  if b1 == 32 then "\n "
                  else if b1 == 10 then "\n\n"
                  else if b1 == 9 then "\n\t"
                  else if src.isAscii then SCU.slice start end src.raw
                  else Buf.readString UTF8 start end src.buf
              else if n == 4 then
                if byteAt bytes (start + 1) == 10
                  && byteAt bytes (start + 2) == 32
                  && byteAt bytes (start + 3) == 32 then "\n\n  "
                else if src.isAscii then SCU.slice start end src.raw
                else Buf.readString UTF8 start end src.buf
              else if n == 7 then
                if byteAt bytes (start + 1) == 32
                  && byteAt bytes (start + 2) == 32
                  && byteAt bytes (start + 3) == 32
                  && byteAt bytes (start + 4) == 32
                  && byteAt bytes (start + 5) == 32
                  && byteAt bytes (start + 6) == 32 then "\n      "
                else if src.isAscii then SCU.slice start end src.raw
                else Buf.readString UTF8 start end src.buf
              else if src.isAscii then SCU.slice start end src.raw
              else Buf.readString UTF8 start end src.buf
            else if n == 2 then
              let b1 = byteAt bytes (start + 1)
              in
                if b0 == 58 && b1 == 32 then ": "
                else if b0 == 32 && b1 == 32 then "  "
                else if b0 == 13 && b1 == 10 then "\r\n"
                else if b0 == 44 && b1 == 32 then ", "
                else if src.isAscii then SCU.slice start end src.raw
                else Buf.readString UTF8 start end src.buf
            else if src.isAscii then
              SCU.slice start end src.raw
            else
              Buf.readString UTF8 start end src.buf

utf8CharWidth :: Int -> Int
utf8CharWidth b
  | b < 0x80 = 1
  | b < 0xC0 = 1
  | b < 0xE0 = 2
  | b < 0xF0 = 3
  | otherwise = 4

-- | Convert a byte offset inside `src` to exact 1-based line, 1-based UTF-16 column,
-- | and 0-based UTF-16 code unit offset (matching PostCSS `Input.prototype.fromOffset`).
offsetToPosition :: Source -> Int -> Position
offsetToPosition src targetByte =
  let
    bytes = src.bytes
    limit = min src.len (max src.baseOffset targetByte)
  in
    go bytes limit src.baseOffset 1 1 0
  where
  go bytes limit i line col off
    | i >= limit = { line, column: col, offset: off }
    | otherwise =
        let b = byteAt bytes i
        in
          if b < 0x80 then
            if b == 10 then go bytes limit (i + 1) (line + 1) 1 (off + 1)
            else go bytes limit (i + 1) line (col + 1) (off + 1)
          else if b < 0xE0 then
            go bytes limit (min limit (i + 2)) line (col + 1) (off + 1)
          else if b < 0xF0 then
            go bytes limit (min limit (i + 3)) line (col + 1) (off + 1)
          else
            go bytes limit (min limit (i + 4)) line (col + 2) (off + 2)

syntaxErrorAt :: Source -> String -> Int -> CssSyntaxError
syntaxErrorAt src reason byteOff =
  let p = offsetToPosition src byteOff
  in CssSyntaxError
       { reason
       , line: p.line
       , column: p.column
       , offset: p.offset
       , endLine: Nothing
       , endColumn: Nothing
       , endOffset: Nothing
       }

syntaxErrorRange :: Source -> String -> Int -> Int -> CssSyntaxError
syntaxErrorRange src reason startByte endByte =
  let
    p1 = offsetToPosition src startByte
    p2 = offsetToPosition src endByte
  in
    CssSyntaxError
      { reason
      , line: p1.line
      , column: p1.column
      , offset: p1.offset
      , endLine: Just p2.line
      , endColumn: Just p2.column
      , endOffset: Just p2.offset
      }

spanHasWordChar :: Array Int -> Int -> Int -> Boolean
spanHasWordChar bytes start end = go start
  where
  go i
    | i >= end = false
    | isWordCharByte (byteAt bytes i) = true
    | otherwise = go (i + 1)

-- | Case-insensitive ASCII check for `!important` (length 10).
isImportantSpan :: Array Int -> Int -> Int -> Boolean
isImportantSpan bytes s e =
  if e - s /= 10 then false
  else
    byteAt bytes s == 33
      && (byteAt bytes (s + 1) .|. 32) == 105
      && (byteAt bytes (s + 2) .|. 32) == 109
      && (byteAt bytes (s + 3) .|. 32) == 112
      && (byteAt bytes (s + 4) .|. 32) == 111
      && (byteAt bytes (s + 5) .|. 32) == 114
      && (byteAt bytes (s + 6) .|. 32) == 116
      && (byteAt bytes (s + 7) .|. 32) == 97
      && (byteAt bytes (s + 8) .|. 32) == 110
      && (byteAt bytes (s + 9) .|. 32) == 116

-- | Case-insensitive ASCII check for `important` (length 9).
isBareImportantSpan :: Array Int -> Int -> Int -> Boolean
isBareImportantSpan bytes s e =
  if e - s /= 9 then false
  else
    (byteAt bytes s .|. 32) == 105
      && (byteAt bytes (s + 1) .|. 32) == 109
      && (byteAt bytes (s + 2) .|. 32) == 112
      && (byteAt bytes (s + 3) .|. 32) == 111
      && (byteAt bytes (s + 4) .|. 32) == 114
      && (byteAt bytes (s + 5) .|. 32) == 116
      && (byteAt bytes (s + 6) .|. 32) == 97
      && (byteAt bytes (s + 7) .|. 32) == 110
      && (byteAt bytes (s + 8) .|. 32) == 116

isBangSpan :: Array Int -> Int -> Int -> Boolean
isBangSpan bytes s e =
  if e - s /= 1 then false
  else byteAt bytes s == 33

isProgidSpan :: Array Int -> Int -> Int -> Boolean
isProgidSpan bytes s e =
  if e - s /= 6 then false
  else
    byteAt bytes s == 112
      && byteAt bytes (s + 1) == 114
      && byteAt bytes (s + 2) == 111
      && byteAt bytes (s + 3) == 103
      && byteAt bytes (s + 4) == 105
      && byteAt bytes (s + 5) == 100

startsWithDoubleDash :: Array Int -> Int -> Int -> Boolean
startsWithDoubleDash bytes s e =
  if e - s < 2 then false
  else byteAt bytes s == 45 && byteAt bytes (s + 1) == 45

spanContainsByte :: Array Int -> Int -> Int -> Int -> Boolean
spanContainsByte bytes s e target = go s
  where
  go i
    | i >= e = false
    | byteAt bytes i == target = true
    | otherwise = go (i + 1)

spanLastByte :: Array Int -> Int -> Int -> Int
spanLastByte bytes s e =
  if e > s then byteAt bytes (e - 1) else -1

isAtNameEndByte :: Int -> Boolean
isAtNameEndByte b =
  if b >= 0 && b < 256 then isAtEndByte b
  else false

-- | If UTF-8 bytes at `i` (with limit `end`) encode a JS `\s` whitespace character,
-- | returns its byte width (1, 2, or 3); otherwise returns 0.
jsWhitespaceWidth :: Array Int -> Int -> Int -> Int
jsWhitespaceWidth bytes i end
  | i >= end = 0
  | otherwise =
      let b0 = byteAt bytes i
      in
        if b0 < 0x80 then
          if b0 == 32 || (b0 >= 9 && b0 <= 13) then 1 else 0
        else if b0 == 0xC2 then
          if i + 1 < end then
            if byteAt bytes (i + 1) == 0xA0 then 2 else 0
          else 0
        else if i + 2 >= end then
          0
        else if b0 == 0xE1 then
          if byteAt bytes (i + 1) == 0x9A && byteAt bytes (i + 2) == 0x80 then 3 else 0
        else if b0 == 0xE2 then
          let
            b1 = byteAt bytes (i + 1)
            b2 = byteAt bytes (i + 2)
          in
            if b1 == 0x80 && ((b2 >= 0x80 && b2 <= 0x8A) || b2 == 0xA8 || b2 == 0xA9 || b2 == 0xAF) then 3
            else if b1 == 0x81 && b2 == 0x9F then 3
            else 0
        else if b0 == 0xE3 then
          if byteAt bytes (i + 1) == 0x80 && byteAt bytes (i + 2) == 0x80 then 3 else 0
        else if b0 == 0xEF then
          if byteAt bytes (i + 1) == 0xBB && byteAt bytes (i + 2) == 0xBF then 3 else 0
        else
          0

isJsWhitespaceString :: String -> Boolean
isJsWhitespaceString s =
  let
    src = fromString s
    bytes = src.bytes
    len = src.len
  in
    go bytes len 0
  where
  go bytes len i
    | i >= len = true
    | otherwise =
        let w = jsWhitespaceWidth bytes i len
        in if w > 0 then go bytes len (i + w) else false

-- | Equivalent to JS `str.replace(/\S/g, '')` (keeps only JS whitespace characters).
stripNonSpace :: String -> String
stripNonSpace s
  | s == "" = ""
  | otherwise =
      let
        src = fromString s
        bytes = src.bytes
        len = src.len
      in
        ST.run do
          out <- STArray.new
          changed <- goStrip bytes len out 0 false
          if not changed then pure s
          else do
            arr <- STArray.unsafeFreeze out
            pure (Buf.toString UTF8 (Buf.fromArray arr))

goStrip :: forall r. Array Int -> Int -> STArray r Int -> Int -> Boolean -> ST r Boolean
goStrip bytes len out i changed =
  if i >= len then pure changed
  else do
    let w = jsWhitespaceWidth bytes i len
    if w > 0 then do
      ST.for 0 w \k -> do
        _ <- STArray.push (byteAt bytes (i + k)) out
        pure unit
      goStrip bytes len out (i + w) changed
    else do
      let cw = utf8CharWidth (byteAt bytes i)
      goStrip bytes len out (min len (i + cw)) true

-- | Equivalent to JS `if (s.includes('\n')) s = s.replace(/[^\n]+$/, '')`.
trimTrailingNonNewline :: String -> String
trimTrailingNonNewline s =
  let
    src = fromString s
    bytes = src.bytes
    len = src.len
    lastNl = findLastNl bytes (len - 1)
  in
    if lastNl < 0 then s
    else sliceSpan src 0 (lastNl + 1)
  where
  findLastNl bytes i
    | i < 0 = -1
    | byteAt bytes i == 10 = i
    | otherwise = findLastNl bytes (i - 1)
