module Toml.Value
  ( TomlDate(..)
  , TomlTime(..)
  , TomlOffset(..)
  , TomlValue(..)
  , TomlTable
  , TomlError(..)
  , maxNestingDepth
  , isLeapYear
  , daysInMonth
  , isValidDate
  , isValidTime
  , isValidOffset
  , formatDate
  , formatTime
  , formatOffset
  , formatOffsetDateTime
  , formatLocalDateTime
  , formatTomlFloat
  , formatError
  , isNegativeZero
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Number as Number
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Partial.Unsafe (unsafePartial)
import Toml.Int64 (Int64)

-- | Shared nesting depth guard for TOML parser and tagged-JSON decoder.
maxNestingDepth :: Int
maxNestingDepth = 256

-- | Gregorian leap-year check (RFC 3339 / TOML v1.0.0).
isLeapYear :: Int -> Boolean
isLeapYear y = (mod y 4 == 0 && mod y 100 /= 0) || mod y 400 == 0

-- | Number of calendar days in a given year and 1-based month (0 if month invalid).
daysInMonth :: Int -> Int -> Int
daysInMonth y m = case m of
  1 -> 31
  2 -> if isLeapYear y then 29 else 28
  3 -> 31
  4 -> 30
  5 -> 31
  6 -> 30
  7 -> 31
  8 -> 31
  9 -> 30
  10 -> 31
  11 -> 30
  12 -> 31
  _ -> 0

-- | Validate an RFC 3339 calendar date.
isValidDate :: Int -> Int -> Int -> Boolean
isValidDate y m d =
  y >= 0 && y <= 9999 && m >= 1 && m <= 12 && d >= 1 && d <= daysInMonth y m

-- | Validate an RFC 3339 / TOML v1.0.0 wall-clock time (no leap second 60).
isValidTime :: Int -> Int -> Int -> Boolean
isValidTime h mi sec =
  h >= 0 && h <= 23 && mi >= 0 && mi <= 59 && sec >= 0 && sec <= 59

-- | Validate an RFC 3339 numeric timezone offset magnitude (00:00..23:59).
isValidOffset :: Int -> Int -> Boolean
isValidOffset oh om =
  oh >= 0 && oh <= 23 && om >= 0 && om <= 59

newtype TomlDate = TomlDate
  { year :: Int
  , month :: Int
  , day :: Int
  }

derive instance eqTomlDate :: Eq TomlDate
derive instance ordTomlDate :: Ord TomlDate

instance showTomlDate :: Show TomlDate where
  show = formatDate

newtype TomlTime = TomlTime
  { hour :: Int
  , minute :: Int
  , second :: Int
  , frac :: String
  }

derive instance eqTomlTime :: Eq TomlTime
derive instance ordTomlTime :: Ord TomlTime

instance showTomlTime :: Show TomlTime where
  show = formatTime

data TomlOffset
  = OffsetUtc
  | OffsetHM Boolean Int Int

derive instance eqTomlOffset :: Eq TomlOffset
derive instance ordTomlOffset :: Ord TomlOffset

instance showTomlOffset :: Show TomlOffset where
  show = formatOffset

type TomlTable = Map String TomlValue

data TomlValue
  = TomlString String
  | TomlInt Int64
  | TomlFloat Number
  | TomlBool Boolean
  | TomlOffsetDateTime TomlDate TomlTime TomlOffset
  | TomlLocalDateTime TomlDate TomlTime
  | TomlLocalDate TomlDate
  | TomlLocalTime TomlTime
  | TomlArray (Array TomlValue)
  | TomlTable TomlTable

derive instance eqTomlValue :: Eq TomlValue

instance showTomlValue :: Show TomlValue where
  show = case _ of
    TomlString s -> "TomlString " <> show s
    TomlInt n -> "TomlInt " <> show n
    TomlFloat x -> "TomlFloat " <> formatTomlFloat x
    TomlBool b -> "TomlBool " <> show b
    TomlOffsetDateTime d t o -> "TomlOffsetDateTime " <> formatOffsetDateTime d t o
    TomlLocalDateTime d t -> "TomlLocalDateTime " <> formatLocalDateTime d t
    TomlLocalDate d -> "TomlLocalDate " <> formatDate d
    TomlLocalTime t -> "TomlLocalTime " <> formatTime t
    TomlArray xs -> "TomlArray " <> show xs
    TomlTable t -> "TomlTable " <> show t

newtype TomlError = TomlError
  { line :: Int
  , col :: Int
  , message :: String
  }

derive instance eqTomlError :: Eq TomlError

instance showTomlError :: Show TomlError where
  show = formatError

formatError :: TomlError -> String
formatError (TomlError e) =
  "TOML error at line " <> show e.line <> ", col " <> show e.col <> ": " <> e.message

pad2Table :: Array String
pad2Table =
  [ "00", "01", "02", "03", "04", "05", "06", "07", "08", "09"
  , "10", "11", "12", "13", "14", "15", "16", "17", "18", "19"
  , "20", "21", "22", "23", "24", "25", "26", "27", "28", "29"
  , "30", "31", "32", "33", "34", "35", "36", "37", "38", "39"
  , "40", "41", "42", "43", "44", "45", "46", "47", "48", "49"
  , "50", "51", "52", "53", "54", "55", "56", "57", "58", "59"
  , "60", "61", "62", "63", "64", "65", "66", "67", "68", "69"
  , "70", "71", "72", "73", "74", "75", "76", "77", "78", "79"
  , "80", "81", "82", "83", "84", "85", "86", "87", "88", "89"
  , "90", "91", "92", "93", "94", "95", "96", "97", "98", "99"
  ]

pad2 :: Int -> String
pad2 n =
  if n >= 0 && n < 100 then unsafePartial (Array.unsafeIndex pad2Table n)
  else if n < 10 then "0" <> show n
  else show n

pad4 :: Int -> String
pad4 n =
  if n >= 0 && n < 10000 then
    unsafePartial (Array.unsafeIndex pad2Table (n / 100))
      <> unsafePartial (Array.unsafeIndex pad2Table (mod n 100))
  else show n

formatDate :: TomlDate -> String
formatDate (TomlDate d) =
  pad4 d.year <> "-" <> pad2 d.month <> "-" <> pad2 d.day

formatTime :: TomlTime -> String
formatTime (TomlTime t) =
  let base = pad2 t.hour <> ":" <> pad2 t.minute <> ":" <> pad2 t.second
  in if t.frac == "" then base else base <> "." <> t.frac

formatOffset :: TomlOffset -> String
formatOffset = case _ of
  OffsetUtc -> "Z"
  OffsetHM neg h m -> (if neg then "-" else "+") <> pad2 h <> ":" <> pad2 m

formatOffsetDateTime :: TomlDate -> TomlTime -> TomlOffset -> String
formatOffsetDateTime d t o = formatDate d <> "T" <> formatTime t <> formatOffset o

formatLocalDateTime :: TomlDate -> TomlTime -> String
formatLocalDateTime d t = formatDate d <> "T" <> formatTime t

-- | Detect IEEE-754 negative zero without dividing by zero (safe on PHP and Python).
isNegativeZero :: Number -> Boolean
isNegativeZero x = x == 0.0 && Number.atan2 x (-1.0) < 0.0

-- | Format a Number as a valid TOML v1.0.0 float literal (and compatible with toml-test).
-- | Non-integer finite floats always format with '.' or 'e'/'E', skipping 3 string scans.
formatTomlFloat :: Number -> String
formatTomlFloat x
  | Number.isNaN x = "nan"
  | not (Number.isFinite x) = if x < 0.0 then "-inf" else "inf"
  | x == 0.0 = if isNegativeZero x then "-0.0" else "0.0"
  | Number.floor x /= x = show x
  | otherwise =
      let s = show x
          hasDot = String.contains (Pattern ".") s
          hasExp = String.contains (Pattern "e") s || String.contains (Pattern "E") s
      in if hasDot || hasExp then s else s <> ".0"
