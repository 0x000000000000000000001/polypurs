module Json.BytesParser
  ( parseBytes
  , parseBytesWith
  , skipWsBytes
  , scanPlainAsciiEnd
  , decodeStringBytes
  , StringResult(..)
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Int.Bits (shl, xor, (.&.), (.|.))
import Data.Maybe (Maybe(..))
import Data.String.CodePoints as CodePoints
import Data.Tuple (Tuple(..))
import Json.Number (NumberResult(..), parseNumberBytes, pow10Fast, pow10Quads)
import Json.Types (ErrorKind(..), Json(..), JsonError(..), ParseConfig, defaultParseConfig)
import Json.Utf8 (combineSurrogates, hexNibble, isHighSurrogate, isLowSurrogate, unsafeByteAt)
import Partial.Unsafe (unsafePartial)
import Unsafe.Coerce (unsafeCoerce)

data StringResult
  = StrOk String Int
  | StrErr JsonError

-- | Explicit container stack frame so nesting depth never consumes native call
-- | stack frames (prevents RecursionError in Python and stack overflow in C/Go/Rust).
data ContainerFrame r
  = FArray (STArray r Json)
  | FObject (STArray r (Tuple String Json)) (STRef.STRef r String)

-- | Parse a strict RFC 8259 JSON document from raw UTF-8 bytes with default config.
parseBytes :: Array Int -> Either JsonError Json
parseBytes = parseBytesWith defaultParseConfig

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

-- | Inlineable non-recursive fast guard avoiding function call for 0-space or 1-space gaps.
skipWsFast :: Array Int -> Int -> Int -> Int
skipWsFast bytes len pos =
  if pos < len then
    let b0 = unsafeByteAt bytes pos
    in if b0 > 0x20 then pos
       else if b0 == 0x20 && pos + 1 < len && unsafeByteAt bytes (pos + 1) > 0x20 then pos + 1
       else skipWsLoop16 bytes (len - 15) len pos
  else pos

-- | Branchless 4-byte SWAR zero-byte detector on a packed 32-bit word.
swarHasZeroByte :: Int -> Int
swarHasZeroByte w = (w - 0x01010101) .&. (w `xor` (-1)) .&. (-2139062144)

-- | Branchless 4-byte SWAR detector for non-plain JSON string bytes:
-- | high bit (>= 0x80), control (< 0x20), quote (0x22), or backslash (0x5C).
swarHasSpecialStringByte :: Int -> Int
swarHasSpecialStringByte w =
  let
    hi = w .&. (-2139062144)
    ctrl = (w - 0x20202020) .&. (-2139062144)
    quotM = swarHasZeroByte (w `xor` 0x22222222)
    bsM = swarHasZeroByte (w `xor` 0x5C5C5C5C)
  in hi .|. ctrl .|. quotM .|. bsM

-- | Fast 4x SWAR ASCII escape-free string scanner (zero LUT CAF/TLS, zero bounds checks).
-- | Returns:
-- | - `>= 0`: index of closing `"` (entire string is clean printable ASCII 0x20..0x7F)
-- | - `-1`: reached EOF before closing `"`
-- | - `< -1`: hit backslash, control char (< 0x20), or non-ASCII (>= 0x80) at `(-ret) - 2`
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

-- | Build a String directly from validated ASCII bytes [start, end).
-- | Every byte in [start, end) is already proven by `scanPlainAsciiEnd` to be in
-- | 0x20..0x7F (valid ASCII Unicode scalar values), so slicing the compact byte array
-- | and decoding via `CodePoints.fromCodePointArray` avoids per-byte STArray/toEnum overhead.
buildAsciiString :: Array Int -> Int -> Int -> String
buildAsciiString bytes start end
  | start >= end = ""
  | start == 0 && end == Array.length bytes = CodePoints.fromCodePointArray (unsafeCoerce bytes)
  | otherwise = CodePoints.fromCodePointArray (unsafeCoerce (Array.slice start end bytes))

-- | Parse 4 ASCII hex digits starting at `pos`. Returns -1 on invalid/truncated hex.
parseHex4Bytes :: Array Int -> Int -> Int -> Int
parseHex4Bytes bytes len pos
  | pos + 4 > len = -1
  | otherwise =
      let
        h0 = hexNibble (unsafeByteAt bytes pos)
        h1 = hexNibble (unsafeByteAt bytes (pos + 1))
        h2 = hexNibble (unsafeByteAt bytes (pos + 2))
        h3 = hexNibble (unsafeByteAt bytes (pos + 3))
      in if h0 < 0 || h1 < 0 || h2 < 0 || h3 < 0 then -1
         else (h0 * 4096) + (h1 * 256) + (h2 * 16) + h3

-- | Decode a JSON string starting at the opening `"` byte offset `quotePos`.
-- | Uses the fast ASCII escape-free path when no escape or non-ASCII byte is present,
-- | and falls back to full RFC 3629 UTF-8 + UTF-16 surrogate-pair decoding otherwise.
decodeStringBytes :: Array Int -> Int -> Int -> StringResult
decodeStringBytes bytes len quotePos =
  let
    start = quotePos + 1
    fast = scanPlainAsciiEnd bytes len start
  in if fast >= 0 then
       StrOk (buildAsciiString bytes start fast) (fast + 1)
     else if fast == -1 then
       StrErr (JsonError { offset: len, kind: UnexpectedEof })
     else
       let slowStart = (negate fast) - 2
       in decodeStringBytesSlow bytes len start slowStart

decodeStringBytesSlow :: Array Int -> Int -> Int -> Int -> StringResult
decodeStringBytesSlow bytes len start slowStart = ST.run do
  cps <- STArray.new
  -- Copy already-validated clean ASCII prefix [start, slowStart).
  ST.for start slowStart \i ->
    STArray.push (unsafeByteAt bytes i) cps
  posRef <- STRef.new (slowStart + 0)
  -- status: 0 = running, 1 = done, 2 = err
  statusRef <- STRef.new 0
  errRef <- STRef.new dummyJsonError
  ST.while
    ( do
        st <- STRef.read statusRef
        pure (st == 0)
    )
    ( do
        p <- STRef.read posRef
        if p >= len then do
          _ <- STRef.write (JsonError { offset: len, kind: UnexpectedEof }) errRef
          STRef.write 2 statusRef
        else do
          let b = unsafeByteAt bytes p
          if b < 0 || b > 0xFF then do
            _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
            STRef.write 2 statusRef
          else if b == 0x22 then do
            _ <- STRef.write (p + 1) posRef
            STRef.write 1 statusRef
          else if b < 0x20 then do
            _ <- STRef.write (JsonError { offset: p, kind: UnescapedControlChar b }) errRef
            STRef.write 2 statusRef
          else if b == 0x5C then do
            let p1 = p + 1
            if p1 >= len then do
              _ <- STRef.write (JsonError { offset: len, kind: UnexpectedEof }) errRef
              STRef.write 2 statusRef
            else do
              let esc = unsafeByteAt bytes p1
              if esc < 0 || esc > 0xFF then do
                _ <- STRef.write (JsonError { offset: p1, kind: InvalidUtf8 }) errRef
                STRef.write 2 statusRef
              else case esc of
                0x22 -> do
                  _ <- STArray.push 0x22 cps
                  STRef.write (p1 + 1) posRef
                0x5C -> do
                  _ <- STArray.push 0x5C cps
                  STRef.write (p1 + 1) posRef
                0x2F -> do
                  _ <- STArray.push 0x2F cps
                  STRef.write (p1 + 1) posRef
                0x62 -> do
                  _ <- STArray.push 0x08 cps
                  STRef.write (p1 + 1) posRef
                0x66 -> do
                  _ <- STArray.push 0x0C cps
                  STRef.write (p1 + 1) posRef
                0x6E -> do
                  _ <- STArray.push 0x0A cps
                  STRef.write (p1 + 1) posRef
                0x72 -> do
                  _ <- STArray.push 0x0D cps
                  STRef.write (p1 + 1) posRef
                0x74 -> do
                  _ <- STArray.push 0x09 cps
                  STRef.write (p1 + 1) posRef
                0x75 -> do
                  let hexPos = p1 + 1
                  let u1 = parseHex4Bytes bytes len hexPos
                  if u1 < 0 then do
                    _ <- STRef.write (JsonError { offset: hexPos, kind: InvalidUnicodeEscape }) errRef
                    STRef.write 2 statusRef
                  else if isHighSurrogate u1 then do
                    let nextEsc = hexPos + 4
                    if nextEsc + 6 <= len then
                      if unsafeByteAt bytes nextEsc == 0x5C && unsafeByteAt bytes (nextEsc + 1) == 0x75 then do
                        let u2 = parseHex4Bytes bytes len (nextEsc + 2)
                        if u2 < 0 then do
                          _ <- STRef.write (JsonError { offset: nextEsc + 2, kind: InvalidUnicodeEscape }) errRef
                          STRef.write 2 statusRef
                        else if isLowSurrogate u2 then do
                          _ <- STArray.push (combineSurrogates u1 u2) cps
                          STRef.write (nextEsc + 6) posRef
                        else do
                          _ <- STRef.write (JsonError { offset: nextEsc, kind: LoneSurrogate }) errRef
                          STRef.write 2 statusRef
                      else do
                        _ <- STRef.write (JsonError { offset: p, kind: LoneSurrogate }) errRef
                        STRef.write 2 statusRef
                    else do
                      _ <- STRef.write (JsonError { offset: p, kind: LoneSurrogate }) errRef
                      STRef.write 2 statusRef
                  else if isLowSurrogate u1 then do
                    _ <- STRef.write (JsonError { offset: p, kind: LoneSurrogate }) errRef
                    STRef.write 2 statusRef
                  else do
                    _ <- STArray.push u1 cps
                    STRef.write (hexPos + 4) posRef
                _ -> do
                  _ <- STRef.write (JsonError { offset: p1, kind: InvalidEscape }) errRef
                  STRef.write 2 statusRef
          else if b < 0x80 then do
            let run = scanPlainAsciiEnd bytes len (p + 1)
            if run >= 0 then do
              ST.for p run \i ->
                STArray.push (unsafeByteAt bytes i) cps
              _ <- STRef.write (run + 1) posRef
              STRef.write 1 statusRef
            else if run == -1 then do
              _ <- STRef.write (JsonError { offset: len, kind: UnexpectedEof }) errRef
              STRef.write 2 statusRef
            else do
              let stopP = (negate run) - 2
              ST.for p stopP \i ->
                STArray.push (unsafeByteAt bytes i) cps
              STRef.write stopP posRef
          else if b < 0xC2 then do
            _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
            STRef.write 2 statusRef
          else if b < 0xE0 then do
            if p + 1 >= len then do
              _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
              STRef.write 2 statusRef
            else do
              let b1 = unsafeByteAt bytes (p + 1)
              if (b1 .&. 0xC0) == 0x80 && b1 <= 0xBF then do
                _ <- STArray.push (((b - 0xC0) `shl` 6) .|. (b1 - 0x80)) cps
                STRef.write (p + 2) posRef
              else do
                _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
                STRef.write 2 statusRef
          else if b < 0xF0 then do
            if p + 2 >= len then do
              _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
              STRef.write 2 statusRef
            else do
              let b1 = unsafeByteAt bytes (p + 1)
              let b2 = unsafeByteAt bytes (p + 2)
              let
                b1Ok =
                  if b == 0xE0 then b1 >= 0xA0 && b1 <= 0xBF
                  else if b == 0xED then b1 >= 0x80 && b1 <= 0x9F
                  else b1 >= 0x80 && b1 <= 0xBF
              if b1Ok && b2 >= 0x80 && b2 <= 0xBF then do
                _ <- STArray.push (((b - 0xE0) `shl` 12) .|. ((b1 - 0x80) `shl` 6) .|. (b2 - 0x80)) cps
                STRef.write (p + 3) posRef
              else do
                _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
                STRef.write 2 statusRef
          else if b <= 0xF4 then do
            if p + 3 >= len then do
              _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
              STRef.write 2 statusRef
            else do
              let b1 = unsafeByteAt bytes (p + 1)
              let b2 = unsafeByteAt bytes (p + 2)
              let b3 = unsafeByteAt bytes (p + 3)
              let
                b1Ok =
                  if b == 0xF0 then b1 >= 0x90 && b1 <= 0xBF
                  else if b == 0xF4 then b1 >= 0x80 && b1 <= 0x8F
                  else b1 >= 0x80 && b1 <= 0xBF
              if b1Ok && b2 >= 0x80 && b2 <= 0xBF && b3 >= 0x80 && b3 <= 0xBF then do
                _ <- STArray.push (((b - 0xF0) `shl` 18) .|. ((b1 - 0x80) `shl` 12) .|. ((b2 - 0x80) `shl` 6) .|. (b3 - 0x80)) cps
                STRef.write (p + 4) posRef
              else do
                _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
                STRef.write 2 statusRef
          else do
            _ <- STRef.write (JsonError { offset: p, kind: InvalidUtf8 }) errRef
            STRef.write 2 statusRef
    )
  st <- STRef.read statusRef
  if st == 1 then do
    endPos <- STRef.read posRef
    frozen <- STArray.unsafeFreeze cps
    pure (StrOk (CodePoints.fromCodePointArray (unsafeCoerce frozen)) endPos)
  else do
    e <- STRef.read errRef
    pure (StrErr e)

-- | Match an exact ASCII literal byte sequence (`true`, `false`, `null`).
matchTrueBytes :: Array Int -> Int -> Int -> Boolean
matchTrueBytes bytes len pos =
  if pos + 4 <= len then
    unsafeByteAt bytes (pos + 1) == 0x72
      && unsafeByteAt bytes (pos + 2) == 0x75
      && unsafeByteAt bytes (pos + 3) == 0x65
  else false

matchFalseBytes :: Array Int -> Int -> Int -> Boolean
matchFalseBytes bytes len pos =
  if pos + 5 <= len then
    unsafeByteAt bytes (pos + 1) == 0x61
      && unsafeByteAt bytes (pos + 2) == 0x6C
      && unsafeByteAt bytes (pos + 3) == 0x73
      && unsafeByteAt bytes (pos + 4) == 0x65
  else false

matchNullBytes :: Array Int -> Int -> Int -> Boolean
matchNullBytes bytes len pos =
  if pos + 4 <= len then
    unsafeByteAt bytes (pos + 1) == 0x75
      && unsafeByteAt bytes (pos + 2) == 0x6C
      && unsafeByteAt bytes (pos + 3) == 0x6C
  else false

data DirectRes
  = DirOk Json Int
  | DirErr JsonError
  | DirDeep

-- | Maximum direct recursion depth before falling back to the iterative state machine.
maxDirectParseDepth :: Int
maxDirectParseDepth = 128

-- | Shared sentinel error for initializing local error STRefs without per-container allocation.
dummyJsonError :: JsonError
dummyJsonError = JsonError { offset: 0, kind: UnexpectedEof }

-- | Module-local borrowed fast number scanner (zero Value::clone, zero TLS CAF lookup,
-- | zero fdiv, 4-digit unrolled frac scan). Delegates edge cases (exponents, >18 digits,
-- | >=10 int digits, leading zero, EOF tail, halfway ties) to `Json.Number.parseNumberBytes`.
unsafeNumLocal :: Array Number -> Int -> Number
unsafeNumLocal arr i = unsafePartial (Array.unsafeIndex arr i)

fallbackNumDirect :: Array Int -> Int -> Int -> DirectRes
fallbackNumDirect bytes len start =
  case parseNumberBytes bytes len start of
    NumOk v nextPos -> DirOk v nextPos
    NumErr e -> DirErr e

-- | Fast number parser: handles plain `0` immediately, scans integer digits in compact BCE
-- | `scanIntFastDirect` (zero `pow10Quads` touch on integers), and handles all fractional digits +
-- | float resolution inside one single BCE loop `scanFracFastDirect` (hoisted `bytes` + `pow10Quads`,
-- | zero out-of-line finish/resolve calls).
-- | Preserves exact `-0` -> `JNumber (-0.0)` semantics by delegating leading `0` after `-` to fallback.
parseNumberFastDirect :: Array Number -> Array Int -> Int -> Int -> Int -> DirectRes
parseNumberFastDirect tbl bytes len start firstB =
  if firstB == 0x30 then
    let p1 = start + 1
    in if p1 >= len then
         DirOk (JInt 0) p1
       else
         let b1 = unsafeByteAt bytes p1
         in if (b1 < 0x30 || b1 > 0x39) && b1 /= 0x2E && b1 /= 0x65 && b1 /= 0x45 then
              DirOk (JInt 0) p1
            else
              fallbackNumDirect bytes len start
  else
    let
      neg = firstB == 0x2D
      p0 = if neg then start + 1 else start
      limit4 = len - 3
    in if p0 >= limit4 then
         fallbackNumDirect bytes len start
       else if neg then
         let d0 = unsafeByteAt bytes p0 - 0x30
         in if d0 < 1 || d0 > 9 then fallbackNumDirect bytes len start
            else scanIntFastDirect tbl bytes limit4 start true (p0 + 1) d0 1
       else
         scanIntFastDirect tbl bytes limit4 start false (p0 + 1) (firstB - 0x30) 1

-- | Flat unboxed scalar result from `scanFracFastDirect` (zero heap ADT allocation inside loop,
-- | preventing per-call Go slab overhead and returning `(f64, i64)` directly in registers in Rust).
-- | `end < 0` signals the caller to delegate to `fallbackNumDirect`.
type FastFloatRes =
  { val :: Number
  , end :: Int
  }

wrapFracFast :: Array Number -> Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> DirectRes
wrapFracFast tbl bytes limit4 start neg fStart pos dHi dLo sigDigits =
  let r = scanFracFastDirect tbl bytes limit4 neg fStart pos dHi dLo sigDigits
  in if r.end >= 0 then DirOk (JNumber r.val) r.end
     else fallbackNumDirect bytes (limit4 + 3) start

-- | Compact BCE integer digit scanner (never reads `tbl`; hands off directly to `wrapFracFast` on `.`).
scanIntFastDirect :: Array Number -> Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> DirectRes
scanIntFastDirect tbl bytes limit4 start neg pos acc digits
  | pos < limit4 =
      let b0 = unsafeByteAt bytes pos
      in if b0 == 0x2E then
           let
             f0 = pos + 1
             fd = unsafeByteAt bytes f0 - 0x30
           in if (fd .|. (9 - fd)) < 0 then fallbackNumDirect bytes (limit4 + 3) start
              else if digits < 9 then
                wrapFracFast tbl bytes limit4 start neg f0 (pos + 2) ((acc * 10) + fd) 0 (digits + 1)
              else
                wrapFracFast tbl bytes limit4 start neg f0 (pos + 2) acc fd 10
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
                       in if (fd .|. (9 - fd)) < 0 then fallbackNumDirect bytes (limit4 + 3) start
                          else wrapFracFast tbl bytes limit4 start neg f0 (pos + 3) ((acc1 * 10) + fd) 0 (digits + 2)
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
                                 in if (fd .|. (9 - fd)) < 0 then fallbackNumDirect bytes (limit4 + 3) start
                                    else if digits + 2 < 9 then
                                      wrapFracFast tbl bytes limit4 start neg f0 (pos + 4) ((acc2 * 10) + fd) 0 (digits + 3)
                                    else
                                      wrapFracFast tbl bytes limit4 start neg f0 (pos + 4) acc2 fd 10
                               else
                                 scanIntFastDirect tbl bytes limit4 start neg (pos + 2) acc2 (digits + 2)
                          else if b1 == 0x65 || b1 == 0x45 then
                            fallbackNumDirect bytes (limit4 + 3) start
                          else
                            DirOk (JInt (if neg then negate acc1 else acc1)) (pos + 1)
                else if digits == 8 then
                  scanIntFastDirect tbl bytes limit4 start neg (pos + 1) ((acc * 10) + d0) 9
                else
                  fallbackNumDirect bytes (limit4 + 3) start
              else if b0 == 0x65 || b0 == 0x45 then
                fallbackNumDirect bytes (limit4 + 3) start
              else
                DirOk (JInt (if neg then negate acc else acc)) pos
  | otherwise =
      fallbackNumDirect bytes (limit4 + 3) start

-- | Compact BCE fractional digit scanner AND single-exit inline float resolver (1..18 sig digits).
-- | Pure scalar return `{ val, end }` avoids heap ADT allocations inside the loop on all backends.
scanFracFastDirect :: Array Number -> Array Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> FastFloatRes
scanFracFastDirect tbl bytes limit4 neg fStart pos dHi dLo sigDigits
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
                         scanFracFastDirect tbl bytes limit4 neg fStart (pos + 4) dHi ((dLo * 10000) + (d0 * 1000) + (d1 * 100) + (d2 * 10) + d3) (sigDigits + 4)
                       else if sigDigits <= 16 then
                         scanFracFastDirect tbl bytes limit4 neg fStart (pos + 2) dHi ((dLo * 100) + (d0 * 10) + d1) (sigDigits + 2)
                       else if sigDigits == 17 then
                         scanFracFastDirect tbl bytes limit4 neg fStart (pos + 1) dHi ((dLo * 10) + d0) 18
                       else
                         { val: 0.0, end: -1 }
                     else if sigDigits <= 5 then
                       scanFracFastDirect tbl bytes limit4 neg fStart (pos + 4) ((dHi * 10000) + (d0 * 1000) + (d1 * 100) + (d2 * 10) + d3) 0 (sigDigits + 4)
                     else if sigDigits == 6 then
                       scanFracFastDirect tbl bytes limit4 neg fStart (pos + 4) ((dHi * 1000) + (d0 * 100) + (d1 * 10) + d2) d3 10
                     else if sigDigits == 7 then
                       scanFracFastDirect tbl bytes limit4 neg fStart (pos + 4) ((dHi * 100) + (d0 * 10) + d1) ((d2 * 10) + d3) 11
                     else
                       scanFracFastDirect tbl bytes limit4 neg fStart (pos + 4) ((dHi * 10) + d0) ((d1 * 100) + (d2 * 10) + d3) 12
                   else if sigDigits >= 9 then
                     if sigDigits <= 16 then
                       scanFracFastDirect tbl bytes limit4 neg fStart (pos + 2) dHi ((dLo * 100) + (d0 * 10) + d1) (sigDigits + 2)
                     else if sigDigits == 17 then
                       scanFracFastDirect tbl bytes limit4 neg fStart (pos + 1) dHi ((dLo * 10) + d0) 18
                     else
                       { val: 0.0, end: -1 }
                   else if sigDigits <= 7 then
                     scanFracFastDirect tbl bytes limit4 neg fStart (pos + 2) ((dHi * 100) + (d0 * 10) + d1) 0 (sigDigits + 2)
                   else
                     scanFracFastDirect tbl bytes limit4 neg fStart (pos + 2) ((dHi * 10) + d0) d1 10
              else if sigDigits < 9 then
                scanFracFastDirect tbl bytes limit4 neg fStart (pos + 1) ((dHi * 10) + d0) 0 (sigDigits + 1)
              else if sigDigits < 18 then
                scanFracFastDirect tbl bytes limit4 neg fStart (pos + 1) dHi ((dLo * 10) + d0) (sigDigits + 1)
              else
                { val: 0.0, end: -1 }
         else if b0 == 0x65 || b0 == 0x45 then
           { val: 0.0, end: -1 }
         else
           let fracLen = pos - fStart
           in if fracLen <= 22 then
                if sigDigits <= 9 then
                  let absVal = toNumber dHi / pow10Fast fracLen
                  in { val: if neg then negate absVal else absVal, end: pos }
                else if sigDigits <= 15 || (sigDigits == 16 && (dHi < 900719925 || (dHi == 900719925 && dLo <= 4740991))) then
                  let absVal = ((toNumber dHi * pow10Fast (sigDigits - 9)) + toNumber dLo) / pow10Fast fracLen
                  in { val: if neg then negate absVal else absVal, end: pos }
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
                       { val: if neg then negate r1 else r1, end: pos }
                     else
                       { val: 0.0, end: -1 }
              else
                { val: 0.0, end: -1 }
  | otherwise =
      { val: 0.0, end: -1 }

-- | Direct-recursive fast path for normal nesting depths (< 128).
-- | `parseValueAt` assumes leading whitespace has already been skipped by the caller.
parseValueDirect :: Array Number -> Array Int -> Int -> Int -> Int -> Int -> DirectRes
parseValueDirect pTbl bytes len maxDepth p0 depth =
  parseValueAt pTbl bytes len maxDepth (skipWsFast bytes len p0) depth

parseValueAt :: Array Number -> Array Int -> Int -> Int -> Int -> Int -> DirectRes
parseValueAt pTbl bytes len maxDepth p depth =
  if p >= len then
    DirErr (JsonError { offset: p, kind: UnexpectedEof })
  else
    let b = unsafeByteAt bytes p
    in if b == 0x22 then
         case decodeStringBytes bytes len p of
           StrOk s nextPos -> DirOk (JString s) nextPos
           StrErr e -> DirErr e
       else if b == 0x2D || (b >= 0x30 && b <= 0x39) then
         parseNumberFastDirect pTbl bytes len p b
       else if b == 0x5B then
         if depth >= maxDepth then
           DirErr (JsonError { offset: p, kind: MaxDepthExceeded })
         else if depth >= maxDirectParseDepth then
           DirDeep
         else
           let p1 = skipWsFast bytes len (p + 1)
           in if p1 >= len then
                DirErr (JsonError { offset: p1, kind: UnexpectedEof })
              else if unsafeByteAt bytes p1 == 0x5D then
                DirOk (JArray []) (p1 + 1)
              else
                parseArrayDirect pTbl bytes len maxDepth p1 (depth + 1)
       else if b == 0x7B then
         if depth >= maxDepth then
           DirErr (JsonError { offset: p, kind: MaxDepthExceeded })
         else if depth >= maxDirectParseDepth then
           DirDeep
         else
           let p1 = skipWsFast bytes len (p + 1)
           in if p1 >= len then
                DirErr (JsonError { offset: p1, kind: UnexpectedEof })
              else if unsafeByteAt bytes p1 == 0x7D then
                DirOk (JObject []) (p1 + 1)
              else
                parseObjectDirect pTbl bytes len maxDepth p1 (depth + 1)
       else if b == 0x74 then
         if matchTrueBytes bytes len p then DirOk (JBool true) (p + 4)
         else DirErr (JsonError { offset: p, kind: InvalidLiteral })
       else if b == 0x66 then
         if matchFalseBytes bytes len p then DirOk (JBool false) (p + 5)
         else DirErr (JsonError { offset: p, kind: InvalidLiteral })
       else if b == 0x6E then
         if matchNullBytes bytes len p then DirOk JNull (p + 4)
         else DirErr (JsonError { offset: p, kind: InvalidLiteral })
       else
         DirErr (JsonError { offset: p, kind: UnexpectedByte b })

parseArrayDirect :: Array Number -> Array Int -> Int -> Int -> Int -> Int -> DirectRes
parseArrayDirect pTbl bytes len maxDepth firstPos depth =
  case parseValueAt pTbl bytes len maxDepth firstPos depth of
    DirErr e -> DirErr e
    DirDeep -> DirDeep
    DirOk v0 after0 ->
      let pSep0 = skipWsFast bytes len after0
      in if pSep0 >= len then
           DirErr (JsonError { offset: pSep0, kind: UnexpectedEof })
         else
           let sep0 = unsafeByteAt bytes pSep0
           in if sep0 == 0x5D then
                DirOk (JArray [ v0 ]) (pSep0 + 1)
              else if sep0 /= 0x2C then
                DirErr (JsonError { offset: pSep0, kind: ExpectedCommaOrEnd })
              else
                case parseValueAt pTbl bytes len maxDepth (skipWsFast bytes len (pSep0 + 1)) depth of
                  DirErr e -> DirErr e
                  DirDeep -> DirDeep
                  DirOk v1 after1 ->
                    let pSep1 = skipWsFast bytes len after1
                    in if pSep1 >= len then
                         DirErr (JsonError { offset: pSep1, kind: UnexpectedEof })
                       else
                         let sep1 = unsafeByteAt bytes pSep1
                         in if sep1 == 0x5D then
                              DirOk (JArray [ v0, v1 ]) (pSep1 + 1)
                            else if sep1 /= 0x2C then
                              DirErr (JsonError { offset: pSep1, kind: ExpectedCommaOrEnd })
                            else
                              parseArrayRest pTbl bytes len maxDepth v0 v1 (skipWsFast bytes len (pSep1 + 1)) depth

parseArrayRest :: Array Number -> Array Int -> Int -> Int -> Json -> Json -> Int -> Int -> DirectRes
parseArrayRest pTbl bytes len maxDepth v0 v1 thirdPos depth = ST.run do
  elems <- STArray.new
  _ <- STArray.push v0 elems
  _ <- STArray.push v1 elems
  posRef <- STRef.new (thirdPos + 0)
  -- status: 0 = running, 1 = done, 2 = err, 3 = deep
  statusRef <- STRef.new 0
  errRef <- STRef.new dummyJsonError
  ST.while
    ( do
        s <- STRef.read statusRef
        pure (s == 0)
    )
    ( do
        p <- STRef.read posRef
        case parseValueAt pTbl bytes len maxDepth p depth of
          DirErr e -> do
            _ <- STRef.write e errRef
            STRef.write 2 statusRef
          DirDeep ->
            STRef.write 3 statusRef
          DirOk val afterVal -> do
            _ <- STArray.push val elems
            let pSep = skipWsFast bytes len afterVal
            if pSep >= len then do
              _ <- STRef.write (JsonError { offset: pSep, kind: UnexpectedEof }) errRef
              STRef.write 2 statusRef
            else do
              let sep = unsafeByteAt bytes pSep
              if sep == 0x2C then
                STRef.write (skipWsFast bytes len (pSep + 1)) posRef
              else if sep == 0x5D then do
                _ <- STRef.write (pSep + 1) posRef
                STRef.write 1 statusRef
              else do
                _ <- STRef.write (JsonError { offset: pSep, kind: ExpectedCommaOrEnd }) errRef
                STRef.write 2 statusRef
    )
  st <- STRef.read statusRef
  if st == 1 then do
    endPos <- STRef.read posRef
    frozen <- STArray.unsafeFreeze elems
    pure (DirOk (JArray frozen) endPos)
  else if st == 3 then
    pure DirDeep
  else do
    e <- STRef.read errRef
    pure (DirErr e)

-- | Parse `"key" <ws> : <ws>` directly, reusing `StringResult` for zero extra ADT allocation.
parseKeyColonDirect :: Array Int -> Int -> Int -> StringResult
parseKeyColonDirect bytes len pKey =
  if pKey >= len then
    StrErr (JsonError { offset: pKey, kind: UnexpectedEof })
  else if unsafeByteAt bytes pKey /= 0x22 then
    StrErr (JsonError { offset: pKey, kind: ExpectedKey })
  else
    case decodeStringBytes bytes len pKey of
      StrErr e -> StrErr e
      StrOk key afterKey ->
        let
          pColon =
            if afterKey < len && unsafeByteAt bytes afterKey == 0x3A then afterKey
            else skipWsFast bytes len afterKey
        in if pColon >= len then
             StrErr (JsonError { offset: pColon, kind: UnexpectedEof })
           else if unsafeByteAt bytes pColon /= 0x3A then
             StrErr (JsonError { offset: pColon, kind: ExpectedColon })
           else
             StrOk key (skipWsFast bytes len (pColon + 1))

-- | Direct 1/2/3/4-entry small-object fast path (avoids STArray alloc/grow/realloc for small objects)
-- | before seamlessly falling back to `parseObjectRest` for 5+ entries.
parseObjectDirect :: Array Number -> Array Int -> Int -> Int -> Int -> Int -> DirectRes
parseObjectDirect pTbl bytes len maxDepth firstKeyPos depth =
  case parseKeyColonDirect bytes len firstKeyPos of
    StrErr e -> DirErr e
    StrOk k0 pVal0 ->
      case parseValueAt pTbl bytes len maxDepth pVal0 depth of
        DirErr e -> DirErr e
        DirDeep -> DirDeep
        DirOk v0 after0 ->
          let pSep0 = skipWsFast bytes len after0
          in if pSep0 >= len then
               DirErr (JsonError { offset: pSep0, kind: UnexpectedEof })
             else
               let sep0 = unsafeByteAt bytes pSep0
               in if sep0 == 0x7D then
                    DirOk (JObject [ Tuple k0 v0 ]) (pSep0 + 1)
                  else if sep0 /= 0x2C then
                    DirErr (JsonError { offset: pSep0, kind: ExpectedCommaOrEnd })
                  else
                    case parseKeyColonDirect bytes len (skipWsFast bytes len (pSep0 + 1)) of
                      StrErr e -> DirErr e
                      StrOk k1 pVal1 ->
                        case parseValueAt pTbl bytes len maxDepth pVal1 depth of
                          DirErr e -> DirErr e
                          DirDeep -> DirDeep
                          DirOk v1 after1 ->
                            let pSep1 = skipWsFast bytes len after1
                            in if pSep1 >= len then
                                 DirErr (JsonError { offset: pSep1, kind: UnexpectedEof })
                               else
                                 let sep1 = unsafeByteAt bytes pSep1
                                 in if sep1 == 0x7D then
                                      DirOk (JObject [ Tuple k0 v0, Tuple k1 v1 ]) (pSep1 + 1)
                                    else if sep1 /= 0x2C then
                                      DirErr (JsonError { offset: pSep1, kind: ExpectedCommaOrEnd })
                                    else
                                      case parseKeyColonDirect bytes len (skipWsFast bytes len (pSep1 + 1)) of
                                        StrErr e -> DirErr e
                                        StrOk k2 pVal2 ->
                                          case parseValueAt pTbl bytes len maxDepth pVal2 depth of
                                            DirErr e -> DirErr e
                                            DirDeep -> DirDeep
                                            DirOk v2 after2 ->
                                              let pSep2 = skipWsFast bytes len after2
                                              in if pSep2 >= len then
                                                   DirErr (JsonError { offset: pSep2, kind: UnexpectedEof })
                                                 else
                                                   let sep2 = unsafeByteAt bytes pSep2
                                                   in if sep2 == 0x7D then
                                                        DirOk (JObject [ Tuple k0 v0, Tuple k1 v1, Tuple k2 v2 ]) (pSep2 + 1)
                                                      else if sep2 /= 0x2C then
                                                        DirErr (JsonError { offset: pSep2, kind: ExpectedCommaOrEnd })
                                                      else
                                                        case parseKeyColonDirect bytes len (skipWsFast bytes len (pSep2 + 1)) of
                                                          StrErr e -> DirErr e
                                                          StrOk k3 pVal3 ->
                                                            case parseValueAt pTbl bytes len maxDepth pVal3 depth of
                                                              DirErr e -> DirErr e
                                                              DirDeep -> DirDeep
                                                              DirOk v3 after3 ->
                                                                let pSep3 = skipWsFast bytes len after3
                                                                in if pSep3 >= len then
                                                                     DirErr (JsonError { offset: pSep3, kind: UnexpectedEof })
                                                                   else
                                                                     let sep3 = unsafeByteAt bytes pSep3
                                                                     in if sep3 == 0x7D then
                                                                          DirOk (JObject [ Tuple k0 v0, Tuple k1 v1, Tuple k2 v2, Tuple k3 v3 ]) (pSep3 + 1)
                                                                        else if sep3 /= 0x2C then
                                                                          DirErr (JsonError { offset: pSep3, kind: ExpectedCommaOrEnd })
                                                                        else
                                                                          parseObjectRest pTbl bytes len maxDepth k0 v0 k1 v1 k2 v2 k3 v3 (skipWsFast bytes len (pSep3 + 1)) depth

parseObjectRest
  :: Array Number
  -> Array Int
  -> Int
  -> Int
  -> String
  -> Json
  -> String
  -> Json
  -> String
  -> Json
  -> String
  -> Json
  -> Int
  -> Int
  -> DirectRes
parseObjectRest pTbl bytes len maxDepth k0 v0 k1 v1 k2 v2 k3 v3 fifthKeyPos depth = ST.run do
  pairs <- STArray.new
  _ <- STArray.push (Tuple k0 v0) pairs
  _ <- STArray.push (Tuple k1 v1) pairs
  _ <- STArray.push (Tuple k2 v2) pairs
  _ <- STArray.push (Tuple k3 v3) pairs
  posRef <- STRef.new (fifthKeyPos + 0)
  statusRef <- STRef.new 0
  errRef <- STRef.new dummyJsonError
  ST.while
    ( do
        s <- STRef.read statusRef
        pure (s == 0)
    )
    ( do
        pKey <- STRef.read posRef
        case parseKeyColonDirect bytes len pKey of
          StrErr e -> do
            _ <- STRef.write e errRef
            STRef.write 2 statusRef
          StrOk key pVal ->
            case parseValueAt pTbl bytes len maxDepth pVal depth of
              DirErr e -> do
                _ <- STRef.write e errRef
                STRef.write 2 statusRef
              DirDeep ->
                STRef.write 3 statusRef
              DirOk val afterVal -> do
                _ <- STArray.push (Tuple key val) pairs
                let pSep = skipWsFast bytes len afterVal
                if pSep >= len then do
                  _ <- STRef.write (JsonError { offset: pSep, kind: UnexpectedEof }) errRef
                  STRef.write 2 statusRef
                else do
                  let sep = unsafeByteAt bytes pSep
                  if sep == 0x2C then
                    STRef.write (skipWsFast bytes len (pSep + 1)) posRef
                  else if sep == 0x7D then do
                    _ <- STRef.write (pSep + 1) posRef
                    STRef.write 1 statusRef
                  else do
                    _ <- STRef.write (JsonError { offset: pSep, kind: ExpectedCommaOrEnd }) errRef
                    STRef.write 2 statusRef
    )
  st <- STRef.read statusRef
  if st == 1 then do
    endPos <- STRef.read posRef
    frozen <- STArray.unsafeFreeze pairs
    pure (DirOk (JObject frozen) endPos)
  else if st == 3 then
    pure DirDeep
  else do
    e <- STRef.read errRef
    pure (DirErr e)

-- | Parse a strict RFC 8259 JSON document from raw UTF-8 bytes with config.
-- | Uses the direct-recursive fast path for nesting depths < 128 and seamlessly
-- | falls back to the explicit-stack iterative state machine for deep documents.
parseBytesWith :: ParseConfig -> Array Int -> Either JsonError Json
parseBytesWith cfg bytes =
  let len = Array.length bytes
  in case parseValueDirect pow10Quads bytes len cfg.maxDepth 0 0 of
       DirOk val endPos ->
         let pEnd = skipWsBytes bytes len endPos
         in if pEnd == len then Right val
            else Left (JsonError { offset: pEnd, kind: TrailingGarbage })
       DirErr e -> Left e
       DirDeep -> parseBytesIterative cfg bytes

-- | Iterative state machine phase:
-- | 0 = ExpectValue
-- | 1 = FinishValue (deliver `valRef` to enclosing container or root)
-- | 2 = Done
parseBytesIterative :: ParseConfig -> Array Int -> Either JsonError Json
parseBytesIterative cfg bytes = ST.run do
  let len = Array.length bytes
  let maxDepth = cfg.maxDepth
  posRef <- STRef.new (skipWsBytes bytes len 0)
  phaseRef <- STRef.new 0
  valRef <- STRef.new JNull
  errRef <- STRef.new (Nothing :: Maybe JsonError)
  stack <- STArray.new
  depthRef <- STRef.new 0

  ST.while
    ( do
        ph <- STRef.read phaseRef
        e <- STRef.read errRef
        pure (ph /= 2 && e == Nothing)
    )
    ( do
        ph <- STRef.read phaseRef
        if ph == 0 then do
          -- Phase 0: ExpectValue
          p0 <- STRef.read posRef
          let p = skipWsBytes bytes len p0
          if p >= len then
            void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
          else do
            let b = unsafeByteAt bytes p
            if b == 0x22 then
              -- String
              case decodeStringBytes bytes len p of
                StrOk s nextPos -> do
                  void (STRef.write (JString s) valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                StrErr e ->
                  void (STRef.write (Just e) errRef)
            else if b == 0x7B then do
              -- Object '{'
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsBytes bytes len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if unsafeByteAt bytes p1 == 0x7D then do
                  void (STRef.write (JObject []) valRef)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else if unsafeByteAt bytes p1 /= 0x22 then
                  void (STRef.write (Just (JsonError { offset: p1, kind: ExpectedKey })) errRef)
                else
                  case decodeStringBytes bytes len p1 of
                    StrErr e ->
                      void (STRef.write (Just e) errRef)
                    StrOk key afterKey -> do
                      let pColon = skipWsBytes bytes len afterKey
                      if pColon >= len then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                      else if unsafeByteAt bytes pColon /= 0x3A then
                        void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                      else do
                        pairs <- STArray.new
                        keyRef <- STRef.new key
                        void (STArray.push (FObject pairs keyRef) stack)
                        void (STRef.write (d + 1) depthRef)
                        void (STRef.write (pColon + 1) posRef)
            else if b == 0x5B then do
              -- Array '['
              d <- STRef.read depthRef
              if d >= maxDepth then
                void (STRef.write (Just (JsonError { offset: p, kind: MaxDepthExceeded })) errRef)
              else do
                let p1 = skipWsBytes bytes len (p + 1)
                if p1 >= len then
                  void (STRef.write (Just (JsonError { offset: p1, kind: UnexpectedEof })) errRef)
                else if unsafeByteAt bytes p1 == 0x5D then do
                  void (STRef.write (JArray []) valRef)
                  void (STRef.write (p1 + 1) posRef)
                  void (STRef.write 1 phaseRef)
                else do
                  elems <- STArray.new
                  void (STArray.push (FArray elems) stack)
                  void (STRef.write (d + 1) depthRef)
                  void (STRef.write p1 posRef)
            else if b == 0x74 then
              -- true
              if matchTrueBytes bytes len p then do
                void (STRef.write (JBool true) valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if b == 0x66 then
              -- false
              if matchFalseBytes bytes len p then do
                void (STRef.write (JBool false) valRef)
                void (STRef.write (p + 5) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if b == 0x6E then
              -- null
              if matchNullBytes bytes len p then do
                void (STRef.write JNull valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else
                void (STRef.write (Just (JsonError { offset: p, kind: InvalidLiteral })) errRef)
            else if b == 0x2D || (b >= 0x30 && b <= 0x39) then
              case parseNumberBytes bytes len p of
                NumOk numVal nextPos -> do
                  void (STRef.write numVal valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumErr e ->
                  void (STRef.write (Just e) errRef)
            else
              void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedByte b })) errRef)
        else do
          -- Phase 1: FinishValue
          d <- STRef.read depthRef
          if d == 0 then do
            p0 <- STRef.read posRef
            let pEnd = skipWsBytes bytes len p0
            if pEnd == len then
              void (STRef.write 2 phaseRef)
            else
              void (STRef.write (Just (JsonError { offset: pEnd, kind: TrailingGarbage })) errRef)
          else do
            mTop <- STArray.peek (d - 1) stack
            val <- STRef.read valRef
            p0 <- STRef.read posRef
            let p = skipWsBytes bytes len p0
            case mTop of
              Nothing ->
                void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
              Just (FArray elems) -> do
                void (STArray.push val elems)
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = unsafeByteAt bytes p
                  if sep == 0x2C then do
                    -- Comma: expect next array element
                    void (STRef.write (p + 1) posRef)
                    void (STRef.write 0 phaseRef)
                  else if sep == 0x5D then do
                    -- Closing ']'
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    frozen <- STArray.unsafeFreeze elems
                    void (STRef.write (JArray frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
              Just (FObject pairs keyRef) -> do
                k <- STRef.read keyRef
                void (STArray.push (Tuple k val) pairs)
                if p >= len then
                  void (STRef.write (Just (JsonError { offset: p, kind: UnexpectedEof })) errRef)
                else do
                  let sep = unsafeByteAt bytes p
                  if sep == 0x2C then do
                    -- Comma: expect next key ':' value
                    let pKey = skipWsBytes bytes len (p + 1)
                    if pKey >= len then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: UnexpectedEof })) errRef)
                    else if unsafeByteAt bytes pKey /= 0x22 then
                      void (STRef.write (Just (JsonError { offset: pKey, kind: ExpectedKey })) errRef)
                    else
                      case decodeStringBytes bytes len pKey of
                        StrErr e ->
                          void (STRef.write (Just e) errRef)
                        StrOk nextKey afterKey -> do
                          let pColon = skipWsBytes bytes len afterKey
                          if pColon >= len then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: UnexpectedEof })) errRef)
                          else if unsafeByteAt bytes pColon /= 0x3A then
                            void (STRef.write (Just (JsonError { offset: pColon, kind: ExpectedColon })) errRef)
                          else do
                            void (STRef.write nextKey keyRef)
                            void (STRef.write (pColon + 1) posRef)
                            void (STRef.write 0 phaseRef)
                  else if sep == 0x7D then do
                    -- Closing '}'
                    void (STArray.pop stack)
                    void (STRef.write (d - 1) depthRef)
                    frozen <- STArray.unsafeFreeze pairs
                    void (STRef.write (JObject frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just (JsonError { offset: p, kind: ExpectedCommaOrEnd })) errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> Right <$> STRef.read valRef
