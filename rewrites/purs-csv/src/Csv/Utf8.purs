module Csv.Utf8
  ( validateUtf8Slice
  , validateUtf8
  , encodeUtf8
  , decodeUtf8SliceStrict
  , decodeUtf8Strict
  , decodeUtf8Lossy
  , isAsciiWhitespace
  , trimAsciiSliceBounds
  , isCsvNumberSlice
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Node.Buffer.Immutable as Buf
import Node.Encoding (Encoding(..))
import Partial.Unsafe (unsafePartial)

-- | RFC 3629 strict UTF-8 validation on `bytes[start .. end - 1]`.
-- | Returns `Nothing` if valid UTF-8, or `Just validUpTo` (relative to `start`)
-- | pointing to the first invalid byte sequence.
validateUtf8Slice :: Array Int -> Int -> Int -> Maybe Int
validateUtf8Slice bytes start end = go start
  where
  at idx = unsafePartial (Array.unsafeIndex bytes idx)

  isCont b = b >= 0x80 && b <= 0xBF

  go i =
    if i >= end then
      Nothing
    else
      let
        b0 = at i
      in
        if b0 >= 0 && b0 < 0x80 then
          -- Fast ASCII path
          go (i + 1)
        else if b0 >= 0xC2 && b0 <= 0xDF then
          -- 2-byte sequence: C2..DF 80..BF
          if i + 1 < end then
            if isCont (at (i + 1)) then go (i + 2)
            else Just (i - start)
          else
            Just (i - start)
        else if b0 == 0xE0 then
          -- 3-byte sequence: E0 A0..BF 80..BF (rejects overlong)
          if i + 2 < end then
            let
              b1 = at (i + 1)
              b2 = at (i + 2)
            in
              if b1 >= 0xA0 && b1 <= 0xBF && isCont b2 then go (i + 3)
              else Just (i - start)
          else
            Just (i - start)
        else if (b0 >= 0xE1 && b0 <= 0xEC) || (b0 >= 0xEE && b0 <= 0xEF) then
          -- 3-byte sequence: E1..EC | EE..EF, 80..BF, 80..BF
          if i + 2 < end then
            if isCont (at (i + 1)) && isCont (at (i + 2)) then go (i + 3)
            else Just (i - start)
          else
            Just (i - start)
        else if b0 == 0xED then
          -- 3-byte sequence: ED 80..9F 80..BF (rejects UTF-16 surrogates U+D800..U+DFFF)
          if i + 2 < end then
            let
              b1 = at (i + 1)
              b2 = at (i + 2)
            in
              if b1 >= 0x80 && b1 <= 0x9F && isCont b2 then go (i + 3)
              else Just (i - start)
          else
            Just (i - start)
        else if b0 == 0xF0 then
          -- 4-byte sequence: F0 90..BF 80..BF 80..BF (rejects overlong)
          if i + 3 < end then
            let
              b1 = at (i + 1)
              b2 = at (i + 2)
              b3 = at (i + 3)
            in
              if b1 >= 0x90 && b1 <= 0xBF && isCont b2 && isCont b3 then go (i + 4)
              else Just (i - start)
          else
            Just (i - start)
        else if b0 >= 0xF1 && b0 <= 0xF3 then
          -- 4-byte sequence: F1..F3 80..BF 80..BF 80..BF
          if i + 3 < end then
            if isCont (at (i + 1)) && isCont (at (i + 2)) && isCont (at (i + 3)) then go (i + 4)
            else Just (i - start)
          else
            Just (i - start)
        else if b0 == 0xF4 then
          -- 4-byte sequence: F4 80..8F 80..BF 80..BF (<= U+10FFFF)
          if i + 3 < end then
            let
              b1 = at (i + 1)
              b2 = at (i + 2)
              b3 = at (i + 3)
            in
              if b1 >= 0x80 && b1 <= 0x8F && isCont b2 && isCont b3 then go (i + 4)
              else Just (i - start)
          else
            Just (i - start)
        else
          Just (i - start)

validateUtf8 :: Array Int -> Maybe Int
validateUtf8 bytes = validateUtf8Slice bytes 0 (Array.length bytes)

-- | Encode a PureScript String to UTF-8 byte array (0..255).
encodeUtf8 :: String -> Array Int
encodeUtf8 s = Buf.toArray (Buf.fromString s UTF8)

-- | Strictly validate and decode a slice `bytes[start .. end - 1]` as UTF-8.
decodeUtf8SliceStrict :: Array Int -> Int -> Int -> Either Int String
decodeUtf8SliceStrict bytes start end =
  if start >= end then
    Right ""
  else
    case validateUtf8Slice bytes start end of
      Just badAt -> Left badAt
      Nothing ->
        let
          slice =
            if start == 0 && end == Array.length bytes then bytes
            else Array.slice start end bytes
        in
          Right (Buf.toString UTF8 (Buf.fromArray slice))

decodeUtf8Strict :: Array Int -> Either Int String
decodeUtf8Strict bytes = decodeUtf8SliceStrict bytes 0 (Array.length bytes)

decodeUtf8Lossy :: Array Int -> String
decodeUtf8Lossy bytes =
  if Array.length bytes == 0 then ""
  else Buf.toString UTF8 (Buf.fromArray bytes)

-- | ASCII whitespace bytes matching Rust `u8::is_ascii_whitespace`:
-- | space (0x20), tab (0x09), LF (0x0A), FF (0x0C), CR (0x0D).
isAsciiWhitespace :: Int -> Boolean
isAsciiWhitespace b =
  b == 32 || b == 9 || b == 10 || b == 12 || b == 13

-- | Compute trimmed `[lo, hi)` bounds within `bytes[start .. end - 1]`.
trimAsciiSliceBounds :: Array Int -> Int -> Int -> { start :: Int, end :: Int }
trimAsciiSliceBounds bytes start end =
  let
    at idx = unsafePartial (Array.unsafeIndex bytes idx)

    findStart i =
      if i < end then
        if isAsciiWhitespace (at i) then findStart (i + 1)
        else i
      else
        end

    lo = findStart start

    findEnd j =
      if j > lo then
        if isAsciiWhitespace (at (j - 1)) then findEnd (j - 1)
        else j
      else
        lo

    hi = findEnd end
  in
    { start: lo, end: hi }

-- | Returns true iff `bytes[start .. end - 1]` is a valid CSV numeric literal
-- | (decimal integer or floating-point number, matching `QuoteStyle::NonNumeric`).
-- | Accepts: `[+-]?([0-9]+(\.[0-9]*)?|\.[0-9]+)([eE][+-]?[0-9]+)?`
isCsvNumberSlice :: Array Int -> Int -> Int -> Boolean
isCsvNumberSlice bytes start end =
  if start >= end then
    false
  else
    let
      at idx = unsafePartial (Array.unsafeIndex bytes idx)
      isDigit b = b >= 48 && b <= 57

      scanDigits i =
        if i < end then
          if isDigit (at i) then scanDigits (i + 1)
          else i
        else
          end

      -- Optional leading sign
      p0 =
        let b = at start
        in if b == 43 || b == 45 then start + 1 else start

      -- Integer digits
      p1 = scanDigits p0
      hasIntDigits = p1 > p0

      -- Optional fractional part
      fracResult =
        if p1 < end then
          if at p1 == 46 then
            let p2 = scanDigits (p1 + 1)
            in { pos: p2, hasFrac: p2 > p1 + 1 }
          else
            { pos: p1, hasFrac: false }
        else
          { pos: p1, hasFrac: false }

      hasMantissa = hasIntDigits || fracResult.hasFrac
    in
      if not hasMantissa then
        false
      else if fracResult.pos >= end then
        true
      else
        let
          eByte = at fracResult.pos
        in
          if eByte == 101 || eByte == 69 then -- 'e' or 'E'
            let
              pExp0 = fracResult.pos + 1
            in
              if pExp0 >= end then
                false
              else
                let
                  bSign = at pExp0
                  pExp1 = if bSign == 43 || bSign == 45 then pExp0 + 1 else pExp0
                  pExp2 = scanDigits pExp1
                in
                  pExp2 > pExp1 && pExp2 == end
          else
            false
