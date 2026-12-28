module SimdJson.Parser
  ( parseTape
  , parseTapeWith
  , parseString
  , parseStringWith
  , parseInto
  , parseIntoWith
  , skipWsBytes
  , scanPlainAsciiEnd
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as STArrayP
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Int.Bits (shl, xor, zshr, (.&.), (.|.))
import Partial.Unsafe (unsafePartial)
import SimdJson.Number (NumResult, numErrOverflow, parseNumberBytes, pow10Fast, pow10Quads)
import SimdJson.Stage1 (swarHasSpecialStringByte)
import SimdJson.Tape
  ( Tape(..)
  , TapeParser(..)
  , TapeView(..)
  , maxPackedStrLen
  , packStrTag
  , tagArrEnd
  , tagArrStart
  , tagFalse
  , tagFloat
  , tagInt32
  , tagKeyBuf
  , tagKeySrc
  , tagNull
  , tagObjEnd
  , tagObjStart
  , tagStrBuf
  , tagStrSrc
  , tagTrue
  )
import SimdJson.Types (ErrorKind(..), ParseConfig, ParseError(..), defaultParseConfig)
import SimdJson.Utf8
  ( combineSurrogates
  , isHighSurrogate
  , isLowSurrogate
  , parseHex4Bytes
  , stringToUtf8
  , unsafeByteAt
  )

-- | Skip optional UTF-8 BOM (EF BB BF), matching simdjson 3.13.0.
bomStartPos :: Array Int -> Int -> Int
bomStartPos bytes len =
  if len >= 3 then
    if unsafeByteAt bytes 0 == 0xEF then
      if unsafeByteAt bytes 1 == 0xBB then
        if unsafeByteAt bytes 2 == 0xBF then 3 else 0
      else 0
    else 0
  else 0

-- | Fast 16x unrolled branchless-SWAR RFC 8259 whitespace skipper with inline 1-space fast path.
-- | Single `pos < limit16` guard enables AOT pre-loop slice BCE across all 16 loads.
skipWsBytes :: Array Int -> Int -> Int -> Int
skipWsBytes bytes len pos =
  if pos < len then
    let b0 = unsafeByteAt bytes pos
    in if b0 > 0x20 then pos
       else if b0 == 0x20 && pos + 1 < len && unsafeByteAt bytes (pos + 1) > 0x20 then pos + 1
       else skipWsLoop16 bytes (len - 15) len pos
  else pos

skipWsLoop16 :: Array Int -> Int -> Int -> Int -> Int
skipWsLoop16 bytes limit16 len pos
  | pos < limit16 =
      let b0 = unsafeByteAt bytes pos
      in if b0 > 0x20 then
           pos
         else if b0 == 0x20 || b0 == 0x0A then
           let
             m1 =
               (unsafeByteAt bytes (pos + 1) `xor` 0x20)
                 .|. (unsafeByteAt bytes (pos + 2) `xor` 0x20)
                 .|. (unsafeByteAt bytes (pos + 3) `xor` 0x20)
           in if m1 == 0 then
                let
                  m2 =
                    (unsafeByteAt bytes (pos + 4) `xor` 0x20)
                      .|. (unsafeByteAt bytes (pos + 5) `xor` 0x20)
                      .|. (unsafeByteAt bytes (pos + 6) `xor` 0x20)
                      .|. (unsafeByteAt bytes (pos + 7) `xor` 0x20)
                in if m2 == 0 then
                     let
                       m3 =
                         (unsafeByteAt bytes (pos + 8) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 9) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 10) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 11) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 12) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 13) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 14) `xor` 0x20)
                           .|. (unsafeByteAt bytes (pos + 15) `xor` 0x20)
                     in if m3 == 0 then
                          skipWsLoop16 bytes limit16 len (pos + 16)
                        else
                          skipWsLoop16 bytes limit16 len (pos + 8)
                   else
                     skipWsLoop16 bytes limit16 len (pos + 4)
              else
                skipWsLoop16 bytes limit16 len (pos + 1)
         else if b0 == 0x0D || b0 == 0x09 then
           skipWsLoop16 bytes limit16 len (pos + 1)
         else pos
  | otherwise =
      skipWsTail bytes len pos

skipWsTail :: Array Int -> Int -> Int -> Int
skipWsTail bytes len pos
  | pos >= len = pos
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b > 0x20 then
           pos
         else if b == 0x20 || b == 0x0A || b == 0x0D || b == 0x09 then
           skipWsTail bytes len (pos + 1)
         else pos

-- | Fast 4x SWAR ASCII escape-free string scanner (zero LUT loads, zero bounds checks).
scanPlainAsciiEnd :: Array Int -> Int -> Int -> Int
scanPlainAsciiEnd bytes len pos =
  scanPlainAsciiEnd4 bytes (len - 3) len pos

scanPlainAsciiEnd4 :: Array Int -> Int -> Int -> Int -> Int
scanPlainAsciiEnd4 bytes limit4 len pos
  | pos < limit4 =
      let
        b0 = unsafeByteAt bytes pos
        b1 = unsafeByteAt bytes (pos + 1)
        b2 = unsafeByteAt bytes (pos + 2)
        b3 = unsafeByteAt bytes (pos + 3)
        w = b0 .|. (b1 `shl` 8) .|. (b2 `shl` 16) .|. (b3 `shl` 24)
      in if swarHasSpecialStringByte w == 0 then
           if ((b0 .|. b1 .|. b2 .|. b3) .&. (-256)) == 0 then
             scanPlainAsciiEnd4 bytes limit4 len (pos + 4)
           else
             scanPlainAsciiTail bytes len pos
         else if b0 == 0x22 then pos
         else if b0 < 0x20 || b0 == 0x5C || b0 >= 0x80 then negate (pos + 2)
         else if b1 == 0x22 then pos + 1
         else if b1 < 0x20 || b1 == 0x5C || b1 >= 0x80 then negate (pos + 3)
         else if b2 == 0x22 then pos + 2
         else if b2 < 0x20 || b2 == 0x5C || b2 >= 0x80 then negate (pos + 4)
         else if b3 == 0x22 then pos + 3
         else negate (pos + 5)
  | otherwise =
      scanPlainAsciiTail bytes len pos

scanPlainAsciiTail :: Array Int -> Int -> Int -> Int
scanPlainAsciiTail bytes len pos
  | pos >= len = -1
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b == 0x22 then
           pos
         else if b < 0x20 || b == 0x5C || b >= 0x80 then
           negate (pos + 2)
         else
           scanPlainAsciiTail bytes len (pos + 1)

-- | Inline module-local RFC 3629 UTF-8 validator so `scanUtf8ZeroCopy` and
-- | `decodeEscapedBytes` keep `__vborrow` + slice BCE with zero cross-module overhead.
validateUtf8Local :: Array Int -> Int -> Int -> Int
validateUtf8Local bytes len pos
  | pos >= len = -1
  | otherwise =
      let b0 = unsafeByteAt bytes pos
      in if b0 < 0 then -1
         else if b0 < 0x80 then pos + 1
         else if b0 < 0xC2 then -1
         else if b0 <= 0xDF then
           if pos + 1 < len then
             let b1 = unsafeByteAt bytes (pos + 1)
             in if (b1 .&. 0xC0) == 0x80 then pos + 2 else -1
           else -1
         else if b0 <= 0xEF then
           if pos + 2 < len then
             let
               b1 = unsafeByteAt bytes (pos + 1)
               b2 = unsafeByteAt bytes (pos + 2)
             in if (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 then
                  if b0 == 0xE0 && b1 < 0xA0 then -1
                  else if b0 == 0xED && b1 >= 0xA0 then -1
                  else pos + 3
                else -1
           else -1
         else if b0 <= 0xF4 then
           if pos + 3 < len then
             let
               b1 = unsafeByteAt bytes (pos + 1)
               b2 = unsafeByteAt bytes (pos + 2)
               b3 = unsafeByteAt bytes (pos + 3)
             in if (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 && (b3 .&. 0xC0) == 0x80 then
                  if b0 == 0xF0 && b1 < 0x90 then -1
                  else if b0 == 0xF4 && b1 > 0x8F then -1
                  else pos + 4
                else -1
           else -1
         else -1

-- | Continue scanning a string that encountered non-ASCII UTF-8 bytes without escapes.
-- | Uses a single `pos < limit4` (`len - 3`) guard so AOT pre-loop slice BCE validates
-- | 2/3/4-byte UTF-8 sequences directly on the slice with zero per-byte bounds checks.
scanUtf8ZeroCopy :: Array Int -> Int -> Int -> Int
scanUtf8ZeroCopy bytes len pos =
  scanUtf8ZeroCopy4 bytes (len - 3) len pos

scanUtf8ZeroCopy4 :: Array Int -> Int -> Int -> Int -> Int
scanUtf8ZeroCopy4 bytes limit4 len pos
  | pos < limit4 =
      let b0 = unsafeByteAt bytes pos
      in if b0 < 0 then negate (pos + 3)
         else if b0 < 0x80 then
           if b0 == 0x22 then pos
           else if b0 < 0x20 || b0 == 0x5C then negate (pos + 3)
           else
             let r = scanPlainAsciiEnd bytes len (pos + 1)
             in if r >= 0 then r
                else if r == -1 then -1
                else scanUtf8ZeroCopy4 bytes limit4 len ((negate r) - 2)
         else if b0 < 0xC2 then
           negate (pos + 3)
         else if b0 <= 0xDF then
           let b1 = unsafeByteAt bytes (pos + 1)
           in if (b1 .&. 0xC0) == 0x80 then
                scanUtf8ZeroCopy4 bytes limit4 len (pos + 2)
              else
                negate (pos + 3)
         else if b0 <= 0xEF then
           let
             b1 = unsafeByteAt bytes (pos + 1)
             b2 = unsafeByteAt bytes (pos + 2)
           in if (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 then
                if (b0 == 0xE0 && b1 < 0xA0) || (b0 == 0xED && b1 >= 0xA0) then
                  negate (pos + 3)
                else
                  scanUtf8ZeroCopy4 bytes limit4 len (pos + 3)
              else
                negate (pos + 3)
         else if b0 <= 0xF4 then
           let
             b1 = unsafeByteAt bytes (pos + 1)
             b2 = unsafeByteAt bytes (pos + 2)
             b3 = unsafeByteAt bytes (pos + 3)
           in if (b1 .&. 0xC0) == 0x80 && (b2 .&. 0xC0) == 0x80 && (b3 .&. 0xC0) == 0x80 then
                if (b0 == 0xF0 && b1 < 0x90) || (b0 == 0xF4 && b1 > 0x8F) then
                  negate (pos + 3)
                else
                  scanUtf8ZeroCopy4 bytes limit4 len (pos + 4)
              else
                negate (pos + 3)
         else
           negate (pos + 3)
  | otherwise =
      scanUtf8ZeroCopyTail bytes len pos

scanUtf8ZeroCopyTail :: Array Int -> Int -> Int -> Int
scanUtf8ZeroCopyTail bytes len pos
  | pos >= len = -1
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b < 0x80 then
           if b == 0x22 then pos
           else if b < 0x20 || b == 0x5C then negate (pos + 3)
           else scanUtf8ZeroCopyTail bytes len (pos + 1)
         else
           let nextPos = validateUtf8Local bytes len pos
           in if nextPos >= 0 then
                scanUtf8ZeroCopyTail bytes len nextPos
              else
                negate (pos + 3)

-- | Error codes packed into `stRef` (`>= stErrBase`) so error handling requires
-- | ZERO dedicated error STRefs inside `parseLoopCore`.
-- | Encoding: `errState code byte = stErrBase + code + ((byte .&. 0xFF) << 5)`.
stExpectVal :: Int
stExpectVal = 0

stAfterVal :: Int
stAfterVal = 1

stExpectValOrClose :: Int
stExpectValOrClose = 2

stExpectKey :: Int
stExpectKey = 3

stExpectKeyOrClose :: Int
stExpectKeyOrClose = 4

stDone :: Int
stDone = 5

stErrBase :: Int
stErrBase = 16

errUnexpectedEof :: Int
errUnexpectedEof = 1

errUnexpectedByte :: Int
errUnexpectedByte = 2

errTrailingData :: Int
errTrailingData = 3

errInvalidUtf8 :: Int
errInvalidUtf8 = 4

errUnescapedCtrl :: Int
errUnescapedCtrl = 5

errInvalidEscape :: Int
errInvalidEscape = 6

errInvalidUnicodeEsc :: Int
errInvalidUnicodeEsc = 7

errLoneSurrogate :: Int
errLoneSurrogate = 8

errInvalidNumber :: Int
errInvalidNumber = 9

errNumberOverflow :: Int
errNumberOverflow = 10

errMaxDepth :: Int
errMaxDepth = 11

errUnclosed :: Int
errUnclosed = 12

errEmptyInput :: Int
errEmptyInput = 13

errStringTooLong :: Int
errStringTooLong = 14

errState :: Int -> Int -> Int
errState code byte = (stErrBase .|. code) .|. ((byte .&. 0xFF) `shl` 5)

decodeErrState :: Int -> ErrorKind
decodeErrState st =
  let
    code = st .&. 15
    byte = (st `zshr` 5) .&. 0xFF
  in case code of
    1 -> UnexpectedEof
    2 -> UnexpectedByte byte
    3 -> TrailingData
    4 -> InvalidUtf8
    5 -> UnescapedControlChar byte
    6 -> InvalidEscape
    7 -> InvalidUnicodeEscape
    8 -> LoneSurrogate
    9 -> InvalidNumber
    10 -> NumberOverflow
    11 -> MaxDepthExceeded
    12 -> UnclosedContainer
    13 -> EmptyInput
    14 -> StringTooLong
    _ -> UnexpectedByte byte

-- | Pure literal matcher (`true`, `false`, `null`).
-- | Returns `tagTrue`/`tagFalse`/`tagNull`, `-1` on EOF, or `-2` on unexpected byte.
matchLiteral :: Array Int -> Int -> Int -> Int -> Int
matchLiteral bytes len pos b
  | b == 0x74 =
      if pos + 4 <= len then
        if unsafeByteAt bytes (pos + 1) == 0x72
             && unsafeByteAt bytes (pos + 2) == 0x75
             && unsafeByteAt bytes (pos + 3) == 0x65 then tagTrue
        else -2
      else -1
  | b == 0x66 =
      if pos + 5 <= len then
        if unsafeByteAt bytes (pos + 1) == 0x61
             && unsafeByteAt bytes (pos + 2) == 0x6C
             && unsafeByteAt bytes (pos + 3) == 0x73
             && unsafeByteAt bytes (pos + 4) == 0x65 then tagFalse
        else -2
      else -1
  | b == 0x6E =
      if pos + 4 <= len then
        if unsafeByteAt bytes (pos + 1) == 0x75
             && unsafeByteAt bytes (pos + 2) == 0x6C
             && unsafeByteAt bytes (pos + 3) == 0x6C then tagNull
        else -2
      else -1
  | otherwise = -2

-- | Flat record result of slow-path string scanning (handles non-ASCII UTF-8 zero-copy,
-- | backslash unescaping, AND trailing `:` validation for object keys cleanly out-of-line).
type SlowStrResult =
  { errSt :: Int
  , isBuf :: Boolean
  , bytes :: Array Int
  , strLen :: Int
  , next :: Int
  }

finishSlowStrKey :: Array Int -> Int -> Boolean -> SlowStrResult -> SlowStrResult
finishSlowStrKey bytes len isKey r
  | r.errSt /= 0 = r
  | not isKey = r
  | otherwise =
      let cp = skipWsBytes bytes len r.next
      in if cp >= len then
           { errSt: errState errUnexpectedEof 0, isBuf: false, bytes: [], strLen: 0, next: len }
         else
           let cb = unsafeByteAt bytes cp
           in if cb == 0x3A then
                { errSt: 0, isBuf: r.isBuf, bytes: r.bytes, strLen: r.strLen, next: cp + 1 }
              else
                { errSt: errState errUnexpectedByte cb, isBuf: false, bytes: [], strLen: 0, next: cp }

-- | Pure slow-path string handler (non-ASCII UTF-8 zero-copy OR escape decoding + key colon).
scanSlowString :: Array Int -> Int -> Int -> Int -> Boolean -> SlowStrResult
scanSlowString bytes len strStart fastCode isKey
  | fastCode == -1 =
      { errSt: errState errUnexpectedEof 0, isBuf: false, bytes: [], strLen: 0, next: len }
  | otherwise =
      let
        stopPos = (negate fastCode) - 2
        stopB = unsafeByteAt bytes stopPos
        zcRes =
          if stopB >= 0x80 then scanUtf8ZeroCopy bytes len stopPos
          else negate (stopPos + 3)
      in if zcRes >= 0 then
           let byteLen = zcRes - strStart
           in if byteLen > maxPackedStrLen then
                { errSt: errState errStringTooLong 0, isBuf: false, bytes: [], strLen: 0, next: strStart - 1 }
              else
                finishSlowStrKey bytes len isKey
                  { errSt: 0, isBuf: false, bytes: [], strLen: byteLen, next: zcRes + 1 }
         else if zcRes == -1 then
           { errSt: errState errUnexpectedEof 0, isBuf: false, bytes: [], strLen: 0, next: len }
         else
           finishSlowStrKey bytes len isKey (decodeEscapedBytes bytes len strStart ((negate zcRes) - 3))

-- | Pure RFC 8259 string unescaper + strict UTF-8 / UTF-16 surrogate pair decoder.
decodeEscapedBytes :: Array Int -> Int -> Int -> Int -> SlowStrResult
decodeEscapedBytes bytes len start stopPos = ST.run do
  out <- STArray.new
  ST.for start stopPos \i ->
    void (STArray.push (unsafeByteAt bytes i) out)
  posRef <- STRef.new stopPos
  doneRef <- STRef.new 0
  errStRef <- STRef.new 0
  errOffRef <- STRef.new 0
  ST.while
    ( do
        d <- STRef.read doneRef
        pure (d == 0)
    )
    ( do
        p <- STRef.read posRef
        if p >= len then do
          _ <- STRef.write len errOffRef
          _ <- STRef.write (errState errUnexpectedEof 0) errStRef
          void (STRef.write 2 doneRef)
        else do
          let b = unsafeByteAt bytes p
          if b == 0x22 then do
            _ <- STRef.write (p + 1) posRef
            void (STRef.write 1 doneRef)
          else if b == 0x5C then do
            let p1 = p + 1
            if p1 >= len then do
              _ <- STRef.write len errOffRef
              _ <- STRef.write (errState errUnexpectedEof 0) errStRef
              void (STRef.write 2 doneRef)
            else do
              let esc = unsafeByteAt bytes p1
              if esc == 0x22 then do
                _ <- STArray.push 0x22 out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x5C then do
                _ <- STArray.push 0x5C out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x2F then do
                _ <- STArray.push 0x2F out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x62 then do
                _ <- STArray.push 0x08 out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x66 then do
                _ <- STArray.push 0x0C out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x6E then do
                _ <- STArray.push 0x0A out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x72 then do
                _ <- STArray.push 0x0D out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x74 then do
                _ <- STArray.push 0x09 out
                void (STRef.write (p1 + 1) posRef)
              else if esc == 0x75 then do
                let hexPos = p1 + 1
                let u1 = parseHex4Bytes bytes len hexPos
                if u1 < 0 then do
                  _ <- STRef.write hexPos errOffRef
                  _ <- STRef.write (errState errInvalidUnicodeEsc 0) errStRef
                  void (STRef.write 2 doneRef)
                else if isHighSurrogate u1 then do
                  let nextEsc = hexPos + 4
                  if nextEsc + 6 <= len then
                    if unsafeByteAt bytes nextEsc == 0x5C then
                      if unsafeByteAt bytes (nextEsc + 1) == 0x75 then do
                        let u2 = parseHex4Bytes bytes len (nextEsc + 2)
                        if u2 < 0 then do
                          _ <- STRef.write (nextEsc + 2) errOffRef
                          _ <- STRef.write (errState errInvalidUnicodeEsc 0) errStRef
                          void (STRef.write 2 doneRef)
                        else if isLowSurrogate u2 then do
                          let cp = combineSurrogates u1 u2
                          _ <- STArray.push (0xF0 .|. (cp `zshr` 18)) out
                          _ <- STArray.push (0x80 .|. ((cp `zshr` 12) .&. 0x3F)) out
                          _ <- STArray.push (0x80 .|. ((cp `zshr` 6) .&. 0x3F)) out
                          _ <- STArray.push (0x80 .|. (cp .&. 0x3F)) out
                          void (STRef.write (nextEsc + 6) posRef)
                        else do
                          _ <- STRef.write nextEsc errOffRef
                          _ <- STRef.write (errState errLoneSurrogate 0) errStRef
                          void (STRef.write 2 doneRef)
                      else do
                        _ <- STRef.write p errOffRef
                        _ <- STRef.write (errState errLoneSurrogate 0) errStRef
                        void (STRef.write 2 doneRef)
                    else do
                      _ <- STRef.write p errOffRef
                      _ <- STRef.write (errState errLoneSurrogate 0) errStRef
                      void (STRef.write 2 doneRef)
                  else do
                    _ <- STRef.write p errOffRef
                    _ <- STRef.write (errState errLoneSurrogate 0) errStRef
                    void (STRef.write 2 doneRef)
                else if isLowSurrogate u1 then do
                  _ <- STRef.write p errOffRef
                  _ <- STRef.write (errState errLoneSurrogate 0) errStRef
                  void (STRef.write 2 doneRef)
                else if u1 < 0x80 then do
                  _ <- STArray.push u1 out
                  void (STRef.write (hexPos + 4) posRef)
                else if u1 < 0x800 then do
                  _ <- STArray.push (0xC0 .|. (u1 `zshr` 6)) out
                  _ <- STArray.push (0x80 .|. (u1 .&. 0x3F)) out
                  void (STRef.write (hexPos + 4) posRef)
                else do
                  _ <- STArray.push (0xE0 .|. (u1 `zshr` 12)) out
                  _ <- STArray.push (0x80 .|. ((u1 `zshr` 6) .&. 0x3F)) out
                  _ <- STArray.push (0x80 .|. (u1 .&. 0x3F)) out
                  void (STRef.write (hexPos + 4) posRef)
              else if esc >= 0 && esc < 0x20 then do
                _ <- STRef.write p1 errOffRef
                _ <- STRef.write (errState errUnescapedCtrl esc) errStRef
                void (STRef.write 2 doneRef)
              else do
                _ <- STRef.write p1 errOffRef
                _ <- STRef.write (errState errInvalidEscape 0) errStRef
                void (STRef.write 2 doneRef)
          else if b < 0 || b > 0xFF then do
            _ <- STRef.write p errOffRef
            _ <- STRef.write (errState errInvalidUtf8 0) errStRef
            void (STRef.write 2 doneRef)
          else if b < 0x20 then do
            _ <- STRef.write p errOffRef
            _ <- STRef.write (errState errUnescapedCtrl b) errStRef
            void (STRef.write 2 doneRef)
          else if b < 0x80 then do
            let run = scanPlainAsciiEnd bytes len (p + 1)
            if run >= 0 then do
              ST.for p run \i ->
                void (STArray.push (unsafeByteAt bytes i) out)
              _ <- STRef.write (run + 1) posRef
              void (STRef.write 1 doneRef)
            else if run == -1 then do
              _ <- STRef.write len errOffRef
              _ <- STRef.write (errState errUnexpectedEof 0) errStRef
              void (STRef.write 2 doneRef)
            else do
              let stopP = (negate run) - 2
              ST.for p stopP \i ->
                void (STArray.push (unsafeByteAt bytes i) out)
              void (STRef.write stopP posRef)
          else do
            let nextPos = validateUtf8Local bytes len p
            if nextPos >= 0 then do
              ST.for p nextPos \i ->
                void (STArray.push (unsafeByteAt bytes i) out)
              void (STRef.write nextPos posRef)
            else do
              _ <- STRef.write p errOffRef
              _ <- STRef.write (errState errInvalidUtf8 0) errStRef
              void (STRef.write 2 doneRef)
    )
  d <- STRef.read doneRef
  if d == 1 then do
    endP <- STRef.read posRef
    frozen <- STArray.unsafeFreeze out
    let byteLen = Array.length frozen
    if byteLen > maxPackedStrLen then
      pure { errSt: errState errStringTooLong 0, isBuf: false, bytes: [], strLen: 0, next: start - 1 }
    else
      pure { errSt: 0, isBuf: true, bytes: frozen, strLen: byteLen, next: endP }
  else do
    es <- STRef.read errStRef
    eo <- STRef.read errOffRef
    pure { errSt: es, isBuf: false, bytes: [], strLen: 0, next: eo }

-- | Module-local borrowed fast number parser (zero Value::clone, zero drop_in_place,
-- | zero TLS CAF lookup, zero fdiv). Delegates rare edge cases (exponents, >18 digits,
-- | big ints, leading zero, EOF tail, halfway ties) to `SimdJson.Number.parseNumberBytes`.
unsafeNumLocal :: Array Number -> Int -> Number
unsafeNumLocal arr i = unsafePartial (Array.unsafeIndex arr i)

mkInt32Local :: Int -> Int -> NumResult
mkInt32Local v end = { tagNext: (end `shl` 4) .|. ((tagInt32 + 2) .&. 15), lo: v, hi: 0, flt: 0.0 }

mkFloatLocal :: Number -> Int -> NumResult
mkFloatLocal v end = { tagNext: (end `shl` 4) .|. ((tagFloat + 2) .&. 15), lo: 0, hi: 0, flt: v }

-- | Fast number parser: handles plain `0` immediately, scans integer digits in compact BCE
-- | `scanIntFast` (zero `pow10Quads` touch on integers), and handles all fractional digits +
-- | float resolution inside one single BCE loop `scanFracFast` (hoisted `bytes` + `pow10Quads`,
-- | zero out-of-line finish/resolve calls).
parseNumberFast :: Array Number -> Array Int -> Int -> Int -> Int -> NumResult
parseNumberFast tbl bytes len start firstB =
  if firstB == 0x30 then
    let p1 = start + 1
    in if p1 >= len then
         mkInt32Local 0 p1
       else
         let b1 = unsafeByteAt bytes p1
         in if (b1 < 0x30 || b1 > 0x39) && b1 /= 0x2E && b1 /= 0x65 && b1 /= 0x45 then
              mkInt32Local 0 p1
            else
              parseNumberBytes bytes len start
  else
    let
      neg = firstB == 0x2D
      p0 = if neg then start + 1 else start
      limit4 = len - 3
    in if p0 >= limit4 then
         parseNumberBytes bytes len start
       else if neg then
         let d0 = unsafeByteAt bytes p0 - 0x30
         in if d0 < 1 || d0 > 9 then parseNumberBytes bytes len start
            else scanIntFast tbl bytes limit4 start true (p0 + 1) d0 1
       else
         scanIntFast tbl bytes limit4 start false (p0 + 1) (firstB - 0x30) 1

-- | Compact BCE integer digit scanner (never reads `tbl`; hands off directly to `scanFracFast` on `.`).
scanIntFast :: Array Number -> Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumResult
scanIntFast tbl bytes limit4 start neg pos acc digits
  | pos < limit4 =
      let b0 = unsafeByteAt bytes pos
      in if b0 == 0x2E then
           let
             f0 = pos + 1
             fd = unsafeByteAt bytes f0 - 0x30
           in if (fd .|. (9 - fd)) < 0 then parseNumberBytes bytes (limit4 + 3) start
              else if digits < 9 then
                scanFracFast tbl bytes limit4 start neg f0 (pos + 2) ((acc * 10) + fd) 0 (digits + 1)
              else
                scanFracFast tbl bytes limit4 start neg f0 (pos + 2) acc fd 10
         else
           let d0 = b0 - 0x30
           in if (d0 .|. (9 - d0)) >= 0 then
                if digits < 8 then
                  let
                    acc1 = (acc * 10) + d0
                    b1 = unsafeByteAt bytes (pos + 1)
                  in if b1 == 0x2E then
                       let
                         f0 = pos + 2
                         fd = unsafeByteAt bytes f0 - 0x30
                       in if (fd .|. (9 - fd)) < 0 then parseNumberBytes bytes (limit4 + 3) start
                          else scanFracFast tbl bytes limit4 start neg f0 (pos + 3) ((acc1 * 10) + fd) 0 (digits + 2)
                     else
                       let d1 = b1 - 0x30
                       in if (d1 .|. (9 - d1)) >= 0 then
                            let
                              acc2 = (acc1 * 10) + d1
                              b2 = unsafeByteAt bytes (pos + 2)
                            in if b2 == 0x2E then
                                 let
                                   f0 = pos + 3
                                   fd = unsafeByteAt bytes f0 - 0x30
                                 in if (fd .|. (9 - fd)) < 0 then parseNumberBytes bytes (limit4 + 3) start
                                    else if digits + 2 < 9 then
                                      scanFracFast tbl bytes limit4 start neg f0 (pos + 4) ((acc2 * 10) + fd) 0 (digits + 3)
                                    else
                                      scanFracFast tbl bytes limit4 start neg f0 (pos + 4) acc2 fd 10
                               else
                                 scanIntFast tbl bytes limit4 start neg (pos + 2) acc2 (digits + 2)
                          else if b1 == 0x65 || b1 == 0x45 then
                            parseNumberBytes bytes (limit4 + 3) start
                          else
                            mkInt32Local (if neg then negate acc1 else acc1) (pos + 1)
                else if digits == 8 then
                  scanIntFast tbl bytes limit4 start neg (pos + 1) ((acc * 10) + d0) 9
                else
                  parseNumberBytes bytes (limit4 + 3) start
              else if b0 == 0x65 || b0 == 0x45 then
                parseNumberBytes bytes (limit4 + 3) start
              else
                mkInt32Local (if neg then negate acc else acc) pos
  | otherwise =
      parseNumberBytes bytes (limit4 + 3) start

-- | Compact BCE fractional digit scanner AND single-exit inline float resolver (1..18 sig digits).
-- | Stays well below PBO's rewrite limit on all backends while hoisting both `bytes` (with BCE)
-- | and `pow10Quads` (`tbl`) once per float.
scanFracFast :: Array Number -> Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumResult
scanFracFast tbl bytes limit4 start neg fStart pos dHi dLo sigDigits
  | pos < limit4 =
      let
        b0 = unsafeByteAt bytes pos
        d0 = b0 - 0x30
      in if (d0 .|. (9 - d0)) >= 0 then
           let
             b1 = unsafeByteAt bytes (pos + 1)
             d1 = b1 - 0x30
           in if (d1 .|. (9 - d1)) >= 0 then
                let
                  b2 = unsafeByteAt bytes (pos + 2)
                  b3 = unsafeByteAt bytes (pos + 3)
                  d2 = b2 - 0x30
                  d3 = b3 - 0x30
                in if (d2 .|. (9 - d2) .|. d3 .|. (9 - d3)) >= 0 then
                     if sigDigits >= 9 then
                       if sigDigits <= 14 then
                         scanFracFast tbl bytes limit4 start neg fStart (pos + 4) dHi ((dLo * 10000) + (d0 * 1000) + (d1 * 100) + (d2 * 10) + d3) (sigDigits + 4)
                       else if sigDigits <= 16 then
                         scanFracFast tbl bytes limit4 start neg fStart (pos + 2) dHi ((dLo * 100) + (d0 * 10) + d1) (sigDigits + 2)
                       else if sigDigits == 17 then
                         scanFracFast tbl bytes limit4 start neg fStart (pos + 1) dHi ((dLo * 10) + d0) 18
                       else
                         parseNumberBytes bytes (limit4 + 3) start
                     else if sigDigits <= 5 then
                       scanFracFast tbl bytes limit4 start neg fStart (pos + 4) ((dHi * 10000) + (d0 * 1000) + (d1 * 100) + (d2 * 10) + d3) 0 (sigDigits + 4)
                     else if sigDigits == 6 then
                       scanFracFast tbl bytes limit4 start neg fStart (pos + 4) ((dHi * 1000) + (d0 * 100) + (d1 * 10) + d2) d3 10
                     else if sigDigits == 7 then
                       scanFracFast tbl bytes limit4 start neg fStart (pos + 4) ((dHi * 100) + (d0 * 10) + d1) ((d2 * 10) + d3) 11
                     else
                       scanFracFast tbl bytes limit4 start neg fStart (pos + 4) ((dHi * 10) + d0) ((d1 * 100) + (d2 * 10) + d3) 12
                   else if sigDigits >= 9 then
                     if sigDigits <= 16 then
                       scanFracFast tbl bytes limit4 start neg fStart (pos + 2) dHi ((dLo * 100) + (d0 * 10) + d1) (sigDigits + 2)
                     else if sigDigits == 17 then
                       scanFracFast tbl bytes limit4 start neg fStart (pos + 1) dHi ((dLo * 10) + d0) 18
                     else
                       parseNumberBytes bytes (limit4 + 3) start
                   else if sigDigits <= 7 then
                     scanFracFast tbl bytes limit4 start neg fStart (pos + 2) ((dHi * 100) + (d0 * 10) + d1) 0 (sigDigits + 2)
                   else
                     scanFracFast tbl bytes limit4 start neg fStart (pos + 2) ((dHi * 10) + d0) d1 10
              else if sigDigits < 9 then
                scanFracFast tbl bytes limit4 start neg fStart (pos + 1) ((dHi * 10) + d0) 0 (sigDigits + 1)
              else if sigDigits < 18 then
                scanFracFast tbl bytes limit4 start neg fStart (pos + 1) dHi ((dLo * 10) + d0) (sigDigits + 1)
              else
                parseNumberBytes bytes (limit4 + 3) start
         else if b0 == 0x65 || b0 == 0x45 then
           parseNumberBytes bytes (limit4 + 3) start
         else
           let fracLen = pos - fStart
           in if fracLen <= 22 then
                if sigDigits <= 9 then
                  let absVal = toNumber dHi / pow10Fast fracLen
                  in mkFloatLocal (if neg then negate absVal else absVal) pos
                else if sigDigits <= 15 || (sigDigits == 16 && (dHi < 900719925 || (dHi == 900719925 && dLo <= 4740991))) then
                  let absVal = ((toNumber dHi * pow10Fast (sigDigits - 9)) + toNumber dLo) / pow10Fast fracLen
                  in mkFloatLocal (if neg then negate absVal else absVal) pos
                else
                  let
                    hi4 = ((sigDigits - fracLen) + 13) `shl` 2
                    lo4 = (22 - fracLen) `shl` 2
                    fHi = toNumber dHi
                    fLo = toNumber dLo
                    pA = unsafeNumLocal tbl hi4
                    pB = unsafeNumLocal tbl (hi4 + 1)
                    pC = unsafeNumLocal tbl (hi4 + 2)
                    qA = unsafeNumLocal tbl lo4
                    qBC = unsafeNumLocal tbl (lo4 + 3)
                    t0 = fHi * pA
                    t1 = fHi * pB
                    t2 = fHi * pC
                    t3 = fLo * qA
                    t4 = fLo * qBC
                    hi0 = t0 + t1
                    e0 = t1 - (hi0 - t0)
                    hi = hi0 + t3
                    e1 = t3 - (hi - hi0)
                    rem = (e0 + e1) + (t2 + t4)
                    err = hi * 1.0e-24
                    r1 = hi + (rem + err)
                    r2 = hi + (rem - err)
                  in if r1 == r2 then
                       mkFloatLocal (if neg then negate r1 else r1) pos
                     else
                       parseNumberBytes bytes (limit4 + 3) start
              else
                parseNumberBytes bytes (limit4 + 3) start
  | otherwise =
      parseNumberBytes bytes (limit4 + 3) start

-- | Flat monomorphic outcome record returned by `parseLoopCore`.
type ParseCoreResult =
  { finalSt :: Int
  , finalPos :: Int
  , tapeLen :: Int
  , floatLen :: Int
  , i64Len :: Int
  , strLen :: Int
  }

-- | Ultra-compact Stage-2 flat-tape core worker (single `unsafePartial` scope,
-- | well below PBO's 1200-node inline cliff -> 0 residual `bindST` on purjs,
-- | gopurs, AND purust, enabling hoisted STArray slice locks!).
-- | Only 7 scalar STRefs and 6 pre-sized STArrays (zero `STArray.push` inside ST.while).
parseLoopCore
  :: forall r
   . Int
  -> Int
  -> Array Number
  -> Array Int
  -> STArray r Int
  -> STArray r Int
  -> STArray r Number
  -> STArray r Int
  -> STArray r Int
  -> STArray r Int
  -> ST r ParseCoreResult
parseLoopCore maxDepth startPos pTbl bytes tapeTags tapePayloads tapeFloats tapeInt64s strBuf stack = unsafePartial do
  let len = Array.length bytes
  posRef <- STRef.new startPos
  stRef <- STRef.new stExpectVal
  depthRef <- STRef.new 0
  tLenRef <- STRef.new 0
  fLenRef <- STRef.new 0
  iLenRef <- STRef.new 0
  sLenRef <- STRef.new 0

  ST.while
    ( do
        st <- STRef.read stRef
        pure (st < stDone)
    )
    ( do
        st <- STRef.read stRef
        p0 <- STRef.read posRef
        let
          pos =
            if p0 < len then
              let wb = unsafeByteAt bytes p0
              in if wb > 0x20 then p0
                 else if wb == 0x20 && p0 + 1 < len && unsafeByteAt bytes (p0 + 1) > 0x20 then p0 + 1
                 else skipWsLoop16 bytes (len - 15) len p0
            else p0

        if st == stAfterVal then do
          d <- STRef.read depthRef
          if d == 0 then do
            _ <- STRef.write pos posRef
            void (STRef.write (if pos < len then errState errTrailingData 0 else stDone) stRef)
          else if pos >= len then do
            _ <- STRef.write len posRef
            void (STRef.write (errState errUnclosed 0) stRef)
          else do
            let b = unsafeByteAt bytes pos
            let dPrev = d - 1
            entry <- STArrayP.peek dPrev stack
            let cKind = entry .&. 1
            if b == 0x2C then do
              _ <- STRef.write (pos + 1) posRef
              void (STRef.write (if cKind == 0 then stExpectVal else stExpectKey) stRef)
            else if (b == 0x5D && cKind == 0) || (b == 0x7D && cKind == 1) then do
              let openIdx = entry `zshr` 1
              t <- STRef.read tLenRef
              STArrayP.poke t (if cKind == 0 then tagArrEnd else tagObjEnd) tapeTags
              STArrayP.poke t openIdx tapePayloads
              STArrayP.poke openIdx t tapePayloads
              _ <- STRef.write (t + 1) tLenRef
              _ <- STRef.write dPrev depthRef
              void (STRef.write (pos + 1) posRef)
            else do
              _ <- STRef.write pos posRef
              void (STRef.write (errState errUnexpectedByte b) stRef)

        else if pos >= len then do
          tCur <- STRef.read tLenRef
          _ <- STRef.write pos posRef
          void (STRef.write (errState (if tCur == 0 && st == stExpectVal then errEmptyInput else errUnexpectedEof) 0) stRef)

        else do
          let b = unsafeByteAt bytes pos
          let isKey = st >= stExpectKey

          if b == 0x22 then do
            let strStart = pos + 1
            let fast = scanPlainAsciiEnd bytes len strStart
            if fast >= 0 then do
              let byteLen = fast - strStart
              let afterQ = fast + 1
              let
                nextP =
                  if isKey then
                    if afterQ < len && unsafeByteAt bytes afterQ == 0x3A then afterQ
                    else skipWsBytes bytes len afterQ
                  else afterQ
              let
                errCode =
                  if byteLen > maxPackedStrLen then errState errStringTooLong 0
                  else if isKey then
                    if nextP >= len then errState errUnexpectedEof 0
                    else
                      let cb = unsafeByteAt bytes nextP
                      in if cb /= 0x3A then errState errUnexpectedByte cb else 0
                  else 0
              if errCode /= 0 then do
                _ <- STRef.write (if byteLen > maxPackedStrLen then pos else nextP) posRef
                void (STRef.write errCode stRef)
              else do
                t <- STRef.read tLenRef
                STArrayP.poke t (packStrTag (if isKey then tagKeySrc else tagStrSrc) byteLen) tapeTags
                STArrayP.poke t strStart tapePayloads
                _ <- STRef.write (t + 1) tLenRef
                _ <- STRef.write (if isKey then nextP + 1 else afterQ) posRef
                void (STRef.write (if isKey then stExpectVal else stAfterVal) stRef)
            else do
              let sr = scanSlowString bytes len strStart fast isKey
              let es = sr.errSt + 0
              let srNext = sr.next + 0
              if es /= 0 then do
                _ <- STRef.write srNext posRef
                void (STRef.write es stRef)
              else do
                let byteLen = sr.strLen + 0
                let isBuf = sr.isBuf
                let decBytes = sr.bytes
                bufStart <- STRef.read sLenRef
                let copyLen = if isBuf then byteLen else 0
                ST.for 0 copyLen \j ->
                  STArrayP.poke (bufStart + j) (unsafeByteAt decBytes j) strBuf
                _ <- STRef.write (bufStart + copyLen) sLenRef
                t <- STRef.read tLenRef
                let sTag = if isBuf then (if isKey then tagKeyBuf else tagStrBuf) else (if isKey then tagKeySrc else tagStrSrc)
                STArrayP.poke t (packStrTag sTag byteLen) tapeTags
                STArrayP.poke t (if isBuf then bufStart else strStart) tapePayloads
                _ <- STRef.write (t + 1) tLenRef
                _ <- STRef.write srNext posRef
                void (STRef.write (if isKey then stExpectVal else stAfterVal) stRef)

          else if (b == 0x7D && st == stExpectKeyOrClose) || (b == 0x5D && st == stExpectValOrClose) then do
            d <- STRef.read depthRef
            let dPrev = d - 1
            entry <- STArrayP.peek dPrev stack
            let openIdx = entry `zshr` 1
            t <- STRef.read tLenRef
            STArrayP.poke t (if b == 0x7D then tagObjEnd else tagArrEnd) tapeTags
            STArrayP.poke t openIdx tapePayloads
            STArrayP.poke openIdx t tapePayloads
            _ <- STRef.write (t + 1) tLenRef
            _ <- STRef.write dPrev depthRef
            _ <- STRef.write (pos + 1) posRef
            void (STRef.write stAfterVal stRef)

          else if isKey then do
            _ <- STRef.write pos posRef
            void (STRef.write (errState errUnexpectedByte b) stRef)

          else if (b >= 0x30 && b <= 0x39) || b == 0x2D then do
            let nr = parseNumberFast pTbl bytes len pos b
            let tn = nr.tagNext + 0
            let nTag = (tn .&. 15) - 2
            let nNext = tn `zshr` 4
            if nTag < 0 then do
              _ <- STRef.write nNext posRef
              void (STRef.write (errState (if nTag == numErrOverflow then errNumberOverflow else errInvalidNumber) 0) stRef)
            else if nTag == tagFloat then do
              fi <- STRef.read fLenRef
              STArrayP.poke fi nr.flt tapeFloats
              _ <- STRef.write (fi + 1) fLenRef
              t <- STRef.read tLenRef
              STArrayP.poke t tagFloat tapeTags
              STArrayP.poke t fi tapePayloads
              _ <- STRef.write (t + 1) tLenRef
              _ <- STRef.write nNext posRef
              void (STRef.write stAfterVal stRef)
            else if nTag == tagInt32 then do
              t <- STRef.read tLenRef
              STArrayP.poke t tagInt32 tapeTags
              STArrayP.poke t (nr.lo + 0) tapePayloads
              _ <- STRef.write (t + 1) tLenRef
              _ <- STRef.write nNext posRef
              void (STRef.write stAfterVal stRef)
            else do
              ii <- STRef.read iLenRef
              STArrayP.poke ii (nr.lo + 0) tapeInt64s
              STArrayP.poke (ii + 1) (nr.hi + 0) tapeInt64s
              _ <- STRef.write (ii + 2) iLenRef
              t <- STRef.read tLenRef
              STArrayP.poke t nTag tapeTags
              STArrayP.poke t ii tapePayloads
              _ <- STRef.write (t + 1) tLenRef
              _ <- STRef.write nNext posRef
              void (STRef.write stAfterVal stRef)

          else if b == 0x5B || b == 0x7B then do
            d <- STRef.read depthRef
            if d >= maxDepth then do
              _ <- STRef.write pos posRef
              void (STRef.write (errState errMaxDepth 0) stRef)
            else do
              let isObj = b == 0x7B
              t <- STRef.read tLenRef
              STArrayP.poke t (if isObj then tagObjStart else tagArrStart) tapeTags
              STArrayP.poke t 0 tapePayloads
              STArrayP.poke d ((t `shl` 1) .|. (if isObj then 1 else 0)) stack
              _ <- STRef.write (t + 1) tLenRef
              _ <- STRef.write (d + 1) depthRef
              _ <- STRef.write (pos + 1) posRef
              void (STRef.write (if isObj then stExpectKeyOrClose else stExpectValOrClose) stRef)

          else do
            let litTag = matchLiteral bytes len pos b
            if litTag >= 0 then do
              t <- STRef.read tLenRef
              STArrayP.poke t litTag tapeTags
              STArrayP.poke t (if litTag == tagTrue then 1 else 0) tapePayloads
              _ <- STRef.write (t + 1) tLenRef
              _ <- STRef.write (pos + (if litTag == tagFalse then 5 else 4)) posRef
              void (STRef.write stAfterVal stRef)
            else do
              _ <- STRef.write (if litTag == -1 then len else pos) posRef
              void (STRef.write (if litTag == -1 then errState errUnexpectedEof 0 else errState errUnexpectedByte b) stRef)
    )

  finalSt <- STRef.read stRef
  finalPos <- STRef.read posRef
  tapeLen <- STRef.read tLenRef
  floatLen <- STRef.read fLenRef
  i64Len <- STRef.read iLenRef
  strLen <- STRef.read sLenRef
  pure { finalSt, finalPos, tapeLen, floatLen, i64Len, strLen }

-- | O(1)-call reusable buffer growth (no spread-operator stack limit on JS, zero allocs
-- | on subsequent parses once high-water mark is reached).
ensureParserCapacity :: forall r. Int -> Int -> TapeParser r -> ST r Unit
ensureParserCapacity maxDepth len (TapeParser p) = do
  let needTape = len + 4
  let needFloat = (len `zshr` 2) + 4
  let needI64 = (len `zshr` 2) + 8
  let needStr = len + 4
  let needStack = maxDepth + 4

  tCap <- STRef.read p.tapeAllocRef
  if tCap < needTape then do
    nt <- STArray.unsafeThaw (Array.replicate needTape 0)
    np <- STArray.unsafeThaw (Array.replicate needTape 0)
    _ <- STRef.write nt p.tapeTagsRef
    _ <- STRef.write np p.tapePayloadsRef
    void (STRef.write needTape p.tapeAllocRef)
  else pure unit

  fCap <- STRef.read p.floatAllocRef
  if fCap < needFloat then do
    nf <- STArray.unsafeThaw (Array.replicate needFloat 0.0)
    _ <- STRef.write nf p.tapeFloatsRef
    void (STRef.write needFloat p.floatAllocRef)
  else pure unit

  iCap <- STRef.read p.i64AllocRef
  if iCap < needI64 then do
    ni <- STArray.unsafeThaw (Array.replicate needI64 0)
    _ <- STRef.write ni p.tapeInt64sRef
    void (STRef.write needI64 p.i64AllocRef)
  else pure unit

  sCap <- STRef.read p.strAllocRef
  if sCap < needStr then do
    ns <- STArray.unsafeThaw (Array.replicate needStr 0)
    _ <- STRef.write ns p.strBufRef
    void (STRef.write needStr p.strAllocRef)
  else pure unit

  stCap <- STRef.read p.stackCapRef
  if stCap < needStack then do
    nst <- STArray.unsafeThaw (Array.replicate needStack 0)
    _ <- STRef.write nst p.stackRef
    void (STRef.write needStack p.stackCapRef)
  else pure unit

-- | Parse UTF-8 JSON bytes into a reusable `TapeParser r`, returning a zero-copy `TapeView r`.
parseIntoWith :: forall r. ParseConfig -> TapeParser r -> Array Int -> ST r (Either ParseError (TapeView r))
parseIntoWith cfg parser@(TapeParser p) bytes = do
  let maxDepth = cfg.maxDepth
  let len = Array.length bytes
  let startPos = bomStartPos bytes len
  ensureParserCapacity maxDepth len parser
  tapeTags <- STRef.read p.tapeTagsRef
  tapePayloads <- STRef.read p.tapePayloadsRef
  tapeFloats <- STRef.read p.tapeFloatsRef
  tapeInt64s <- STRef.read p.tapeInt64sRef
  strBuf <- STRef.read p.strBufRef
  stack <- STRef.read p.stackRef
  res <- parseLoopCore
    maxDepth
    startPos
    pow10Quads
    bytes
    tapeTags
    tapePayloads
    tapeFloats
    tapeInt64s
    strBuf
    stack
  if res.finalSt == stDone then
    pure $ Right $ TapeView
      { source: bytes
      , tapeTags
      , tapePayloads
      , tapeFloats
      , tapeInt64s
      , strBuf
      , tapeLen: res.tapeLen
      , floatLen: res.floatLen
      , i64Len: res.i64Len
      , strLen: res.strLen
      }
  else
    pure (Left (ParseError { offset: res.finalPos, kind: decodeErrState res.finalSt }))

parseInto :: forall r. TapeParser r -> Array Int -> ST r (Either ParseError (TapeView r))
parseInto = parseIntoWith defaultParseConfig

-- | One-shot pure functional parser returning an immutable flat `Tape` (O(1) unsafeFreeze).
parseTapeWith :: ParseConfig -> Array Int -> Either ParseError Tape
parseTapeWith cfg bytes = ST.run do
  let len = Array.length bytes
  let maxDepth = cfg.maxDepth
  let startPos = bomStartPos bytes len
  tapeTags <- STArray.unsafeThaw (Array.replicate (len + 4) 0)
  tapePayloads <- STArray.unsafeThaw (Array.replicate (len + 4) 0)
  tapeFloats <- STArray.unsafeThaw (Array.replicate ((len `zshr` 2) + 4) 0.0)
  tapeInt64s <- STArray.unsafeThaw (Array.replicate ((len `zshr` 2) + 8) 0)
  strBuf <- STArray.unsafeThaw (Array.replicate (len + 4) 0)
  stack <- STArray.unsafeThaw (Array.replicate (maxDepth + 4) 0)
  res <- parseLoopCore maxDepth startPos pow10Quads bytes tapeTags tapePayloads tapeFloats tapeInt64s strBuf stack
  if res.finalSt == stDone then do
    fTags <- STArray.unsafeFreeze tapeTags
    fPayloads <- STArray.unsafeFreeze tapePayloads
    fFloats <- STArray.unsafeFreeze tapeFloats
    fInt64s <- STArray.unsafeFreeze tapeInt64s
    fStrBuf <- STArray.unsafeFreeze strBuf
    pure $ Right $ Tape
      { source: bytes
      , tapeTags: fTags
      , tapePayloads: fPayloads
      , tapeFloats: fFloats
      , tapeInt64s: fInt64s
      , strBuf: fStrBuf
      , tapeLen: res.tapeLen
      , floatLen: res.floatLen
      , i64Len: res.i64Len
      , strLen: res.strLen
      }
  else
    pure (Left (ParseError { offset: res.finalPos, kind: decodeErrState res.finalSt }))

parseTape :: Array Int -> Either ParseError Tape
parseTape = parseTapeWith defaultParseConfig

parseStringWith :: ParseConfig -> String -> Either ParseError Tape
parseStringWith cfg s = case stringToUtf8 s of
  Left idx -> Left (ParseError { offset: idx, kind: LoneSurrogate })
  Right bs -> parseTapeWith cfg bs

parseString :: String -> Either ParseError Tape
parseString = parseStringWith defaultParseConfig
