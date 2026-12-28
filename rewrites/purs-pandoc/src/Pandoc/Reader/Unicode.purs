module Pandoc.Reader.Unicode
  ( toCodes
  , fromCodes
  , sliceCodes
  , codeAt
  , isAsciiAlpha
  , isAsciiDigit
  , isAsciiAlphaNum
  , isAsciiHexDigit
  , isAsciiPunct
  , isAsciiWhitespace
  , isSpaceOrTab
  , isUnicodeWhitespace
  , isUnicodePunct
  , toLowerAscii
  , normalizeRefLabel
  , slugify
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST as STArray
import Data.String as String
import Data.String.CodePoints as CP
import Partial.Unsafe (unsafePartial)
import Unsafe.Coerce (unsafeCoerce)

patNull :: String.Pattern
patNull = String.Pattern "\x00"

-- | Convert a String to an Array of Unicode code points,
-- | replacing U+0000 with U+FFFD per CommonMark 0.31.2 Section 2.3.
toCodes :: String -> Array Int
toCodes s =
  let
    codes :: Array Int
    codes = unsafeCoerce (CP.toCodePointArray s)
  in
    if not (String.contains patNull s) then codes
    else
      let len = Array.length codes
      in ST.run do
        buf <- STArray.new
        ST.for 0 len \i -> do
          let c = unsafePartial (Array.unsafeIndex codes i)
          void (STArray.push (if c == 0 then 0xFFFD else c) buf)
        STArray.unsafeFreeze buf

fromCodes :: Array Int -> String
fromCodes codes = CP.fromCodePointArray (unsafeCoerce codes)

sliceCodes :: Array Int -> Int -> Int -> String
sliceCodes codes start end
  | start >= end = ""
  | start == 0 && end == Array.length codes = fromCodes codes
  | otherwise = fromCodes (Array.slice start end codes)

codeAt :: Array Int -> Int -> Int
codeAt codes i
  | i < 0 || i >= Array.length codes = -1
  | otherwise = unsafePartial (Array.unsafeIndex codes i)

isAsciiAlpha :: Int -> Boolean
isAsciiAlpha c = (c >= 65 && c <= 90) || (c >= 97 && c <= 122)

isAsciiDigit :: Int -> Boolean
isAsciiDigit c = c >= 48 && c <= 57

isAsciiAlphaNum :: Int -> Boolean
isAsciiAlphaNum c = isAsciiAlpha c || isAsciiDigit c

isAsciiHexDigit :: Int -> Boolean
isAsciiHexDigit c =
  (c >= 48 && c <= 57) || (c >= 65 && c <= 70) || (c >= 97 && c <= 102)

-- | CommonMark 0.31.2 Section 2.1: ASCII punctuation characters.
isAsciiPunct :: Int -> Boolean
isAsciiPunct c =
  (c >= 33 && c <= 47)
    || (c >= 58 && c <= 64)
    || (c >= 91 && c <= 96)
    || (c >= 123 && c <= 126)

isSpaceOrTab :: Int -> Boolean
isSpaceOrTab c = c == 32 || c == 9

isAsciiWhitespace :: Int -> Boolean
isAsciiWhitespace c = c == 32 || (c >= 9 && c <= 13)

-- | CommonMark 0.31.2 Section 2.1: Unicode Zs category plus tab, LF, FF, CR.
isUnicodeWhitespace :: Int -> Boolean
isUnicodeWhitespace c
  | c < 128 = c == 32 || c == 9 || c == 10 || c == 12 || c == 13
  | c == 0x00A0 || c == 0x1680 || c == 0x202F || c == 0x205F || c == 0x3000 = true
  | c >= 0x2000 && c <= 0x200A = true
  | otherwise = false

-- | CommonMark 0.31.2 Section 2.1: ASCII punctuation + common Unicode P/S punctuation/symbols.
isUnicodePunct :: Int -> Boolean
isUnicodePunct c
  | c < 128 = isAsciiPunct c
  | c >= 0x00A1 && c <= 0x00BF = c /= 0x00AA && c /= 0x00B2 && c /= 0x00B3 && c /= 0x00B5 && c /= 0x00B9 && c /= 0x00BA
  | c == 0x00D7 || c == 0x00F7 = true
  | c >= 0x2010 && c <= 0x2027 = true
  | c >= 0x2030 && c <= 0x205E = true
  | c >= 0x2190 && c <= 0x2BFF = true
  | c >= 0x3001 && c <= 0x303F = true
  | c >= 0xFE10 && c <= 0xFE6B = true
  | c >= 0xFF01 && c <= 0xFF0F = true
  | c >= 0xFF1A && c <= 0xFF20 = true
  | c >= 0xFF3B && c <= 0xFF40 = true
  | c >= 0xFF5B && c <= 0xFF65 = true
  | otherwise = false

toLowerAscii :: Int -> Int
toLowerAscii c = if c >= 65 && c <= 90 then c + 32 else c

-- | CommonMark reference link label normalization:
-- | strip leading/trailing whitespace, collapse internal whitespace runs to a single space,
-- | and lowercase ASCII / Latin-1 letters.
normalizeRefLabel :: String -> String
normalizeRefLabel s =
  let
    codes = toCodes s
    len = Array.length codes
  in
    ST.run do
      buf <- STArray.new
      inSpaceRef <- Ref.new false
      startedRef <- Ref.new false
      ST.for 0 len \i -> do
        let c = unsafePartial (Array.unsafeIndex codes i)
        if isAsciiWhitespace c then do
          started <- Ref.read startedRef
          when started (void (Ref.write true inSpaceRef))
        else do
          inSpace <- Ref.read inSpaceRef
          when inSpace do
            void (STArray.push 32 buf)
            void (Ref.write false inSpaceRef)
          void (Ref.write true startedRef)
          let lc = if c >= 65 && c <= 90 then c + 32
                   else if c >= 0xC0 && c <= 0xDE && c /= 0xD7 then c + 32
                   else c
          void (STArray.push lc buf)
      arr <- STArray.unsafeFreeze buf
      pure (fromCodes arr)

-- | Deterministic ASCII slug generator for heading IDs.
-- | Lowercases ASCII alphanumerics, collapses spaces/hyphens/underscores to '-',
-- | strips punctuation, trims leading/trailing '-', falls back to "section".
slugify :: String -> String
slugify s =
  let
    codes = toCodes s
    len = Array.length codes
    raw = ST.run do
      buf <- STArray.new
      prevDashRef <- Ref.new true
      ST.for 0 len \i -> do
        let c = unsafePartial (Array.unsafeIndex codes i)
        if isAsciiAlphaNum c then do
          void (STArray.push (toLowerAscii c) buf)
          void (Ref.write false prevDashRef)
        else if c == 32 || c == 9 || c == 10 || c == 45 || c == 95 || c == 47 then do
          prevDash <- Ref.read prevDashRef
          when (not prevDash) do
            void (STArray.push 45 buf)
            void (Ref.write true prevDashRef)
        else
          pure unit
      -- trim trailing '-'
      arr0 <- STArray.unsafeFreeze buf
      let n0 = Array.length arr0
      let n1 = if n0 > 0 && unsafePartial (Array.unsafeIndex arr0 (n0 - 1)) == 45 then n0 - 1 else n0
      pure (sliceCodes arr0 0 n1)
  in
    if raw == "" then "section" else raw
