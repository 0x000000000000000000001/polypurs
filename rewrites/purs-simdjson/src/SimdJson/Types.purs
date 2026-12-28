module SimdJson.Types
  ( ErrorKind(..)
  , ParseError(..)
  , ParseConfig
  , defaultParseConfig
  , showError
  , isNegZero
  , mul32
  , hex32
  ) where

import Prelude

import Data.Int.Bits (shl, zshr, (.&.))
import Data.Number as Number

-- | Strict RFC 8259 / simdjson parse error categories.
data ErrorKind
  = UnexpectedEof
  | UnexpectedByte Int
  | TrailingData
  | InvalidUtf8
  | UnescapedControlChar Int
  | InvalidEscape
  | InvalidUnicodeEscape
  | LoneSurrogate
  | InvalidNumber
  | NumberOverflow
  | MaxDepthExceeded
  | UnclosedContainer
  | EmptyInput
  | StringTooLong

derive instance eqErrorKind :: Eq ErrorKind

instance showErrorKind :: Show ErrorKind where
  show = case _ of
    UnexpectedEof -> "UnexpectedEof"
    UnexpectedByte b -> "UnexpectedByte(" <> show b <> ")"
    TrailingData -> "TrailingData"
    InvalidUtf8 -> "InvalidUtf8"
    UnescapedControlChar b -> "UnescapedControlChar(" <> show b <> ")"
    InvalidEscape -> "InvalidEscape"
    InvalidUnicodeEscape -> "InvalidUnicodeEscape"
    LoneSurrogate -> "LoneSurrogate"
    InvalidNumber -> "InvalidNumber"
    NumberOverflow -> "NumberOverflow"
    MaxDepthExceeded -> "MaxDepthExceeded"
    UnclosedContainer -> "UnclosedContainer"
    EmptyInput -> "EmptyInput"
    StringTooLong -> "StringTooLong"

newtype ParseError = ParseError
  { offset :: Int
  , kind :: ErrorKind
  }

derive instance eqParseError :: Eq ParseError

instance showParseError :: Show ParseError where
  show (ParseError e) = "ParseError@" <> show e.offset <> ":" <> show e.kind

showError :: ParseError -> String
showError = show

type ParseConfig =
  { maxDepth :: Int
  }

-- | Matches simdjson::DEFAULT_MAX_DEPTH = 1024.
defaultParseConfig :: ParseConfig
defaultParseConfig =
  { maxDepth: 1024
  }

-- | Detect IEEE-754 negative zero (-0.0) portably without FFI.
isNegZero :: Number -> Boolean
isNegZero n = n == 0.0 && Number.atan2 n (-1.0) < 0.0

-- | Portable exact 32-bit wrapping multiplication (safe in JS 53-bit float, Go int64, Rust i32/i64).
mul32 :: Int -> Int -> Int
mul32 a b =
  let
    aLo = a .&. 0xFFFF
    aHi = (a `zshr` 16) .&. 0xFFFF
    bLo = b .&. 0xFFFF
    bHi = (b `zshr` 16) .&. 0xFFFF
  in
    (aLo * bLo) + (((aHi * bLo) + (aLo * bHi)) `shl` 16)

-- | Format a 32-bit Int as 8 lowercase hexadecimal digits.
hex32 :: Int -> String
hex32 v =
  let
    nib d = case d of
      0 -> "0"
      1 -> "1"
      2 -> "2"
      3 -> "3"
      4 -> "4"
      5 -> "5"
      6 -> "6"
      7 -> "7"
      8 -> "8"
      9 -> "9"
      10 -> "a"
      11 -> "b"
      12 -> "c"
      13 -> "d"
      14 -> "e"
      _ -> "f"
  in
    nib ((v `zshr` 28) .&. 15)
      <> nib ((v `zshr` 24) .&. 15)
      <> nib ((v `zshr` 20) .&. 15)
      <> nib ((v `zshr` 16) .&. 15)
      <> nib ((v `zshr` 12) .&. 15)
      <> nib ((v `zshr` 8) .&. 15)
      <> nib ((v `zshr` 4) .&. 15)
      <> nib (v .&. 15)
