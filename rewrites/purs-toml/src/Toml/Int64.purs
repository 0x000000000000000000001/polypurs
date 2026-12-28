module Toml.Int64
  ( Int64(..)
  , zero
  , minValue
  , maxValue
  , fromInt
  , toInt
  , toString
  , parseWithBase
  , parseDecimalString
  ) where

import Prelude hiding (zero)

import Data.Array as Array
import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..))
import Data.String.CodePoints as CP
import Data.String.CodeUnits as SCU
import Partial.Unsafe (unsafePartial)

-- | Pure zero-FFI 64-bit signed integer in exact range [-2^63, 2^63 - 1].
-- | Represented in canonical sign-magnitude form using four unsigned 16-bit limbs
-- | (w3, w2, w1, w0) in big-endian order so all intermediate arithmetic fits
-- | comfortably inside signed 32-bit Int across all PureScript backends.
-- |
-- | Invariants:
-- |   - 0 <= w3, w2, w1, w0 <= 65535
-- |   - If w3 == 0 && w2 == 0 && w1 == 0 && w0 == 0 then neg == false
-- |   - If neg == false then w3 <= 32767
-- |   - If neg == true then w3 <= 32767 || (w3 == 32768 && w2 == 0 && w1 == 0 && w0 == 0)
data Int64 = Int64 Boolean Int Int Int Int

derive instance eqInt64 :: Eq Int64

instance ordInt64 :: Ord Int64 where
  compare (Int64 n1 a3 a2 a1 a0) (Int64 n2 b3 b2 b1 b0) =
    case n1, n2 of
      true, false -> LT
      false, true -> GT
      false, false -> compareMag a3 a2 a1 a0 b3 b2 b1 b0
      true, true -> compareMag b3 b2 b1 b0 a3 a2 a1 a0

compareMag :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Ordering
compareMag a3 a2 a1 a0 b3 b2 b1 b0 =
  case compare a3 b3 of
    EQ -> case compare a2 b2 of
      EQ -> case compare a1 b1 of
        EQ -> compare a0 b0
        o -> o
      o -> o
    o -> o

instance showInt64 :: Show Int64 where
  show = toString

zero :: Int64
zero = Int64 false 0 0 0 0

minValue :: Int64
minValue = Int64 true 32768 0 0 0

maxValue :: Int64
maxValue = Int64 false 32767 65535 65535 65535

fromInt :: Int -> Int64
fromInt n
  | n == 0 = zero
  | n == -2147483648 = Int64 true 0 0 32768 0
  | n < 0 =
      let m = negate n
          w1 = m / 65536
          w0 = mod m 65536
      in Int64 true 0 0 w1 w0
  | otherwise =
      let w1 = n / 65536
          w0 = mod n 65536
      in Int64 false 0 0 w1 w0

toInt :: Int64 -> Maybe Int
toInt (Int64 neg w3 w2 w1 w0)
  | w3 /= 0 || w2 /= 0 = Nothing
  | not neg =
      if w1 <= 32767 then Just (w1 * 65536 + w0)
      else Nothing
  | otherwise =
      if w1 == 32768 && w0 == 0 then Just (-2147483648)
      else if w1 <= 32767 then Just (negate (w1 * 65536 + w0))
      else Nothing

-- | Parse an array of digit values (each in 0 .. base - 1) with base in {2, 8, 10, 16}.
-- | Returns Nothing on empty input or signed 64-bit overflow.
parseWithBase :: Boolean -> Int -> Array Int -> Maybe Int64
parseWithBase neg base digits =
  let len = Array.length digits
  in if len == 0 then Nothing
     else go 0 0 0 0 0 len
  where
  go :: Int -> Int -> Int -> Int -> Int -> Int -> Maybe Int64
  go i w3 w2 w1 w0 len
    | i >= len =
        if w3 == 0 && w2 == 0 && w1 == 0 && w0 == 0 then Just zero
        else Just (Int64 neg w3 w2 w1 w0)
    | otherwise =
        case Array.index digits i of
          Nothing -> Nothing
          Just d ->
            if d < 0 || d >= base then Nothing
            else
              let v0 = w0 * base + d
                  nw0 = mod v0 65536
                  c0 = v0 / 65536
                  v1 = w1 * base + c0
                  nw1 = mod v1 65536
                  c1 = v1 / 65536
                  v2 = w2 * base + c1
                  nw2 = mod v2 65536
                  c2 = v2 / 65536
                  nw3 = w3 * base + c2
                  valid =
                    if neg then
                      nw3 < 32768 || (nw3 == 32768 && nw2 == 0 && nw1 == 0 && nw0 == 0)
                    else
                      nw3 < 32768
              in if valid then go (i + 1) nw3 nw2 nw1 nw0 len
                 else Nothing

digitChars :: Array Char
digitChars = [ '0', '1', '2', '3', '4', '5', '6', '7', '8', '9' ]

-- | Format an Int64 as a canonical base-10 string.
-- | Fast path delegates 32-bit signed values directly to Prelude's Int Show.
toString :: Int64 -> String
toString (Int64 neg w3 w2 w1 w0)
  | w3 == 0 && w2 == 0 =
      if w1 == 0 && w0 == 0 then "0"
      else if w1 <= 32767 then
        let n = w1 * 65536 + w0
        in if neg then "-" <> show n else show n
      else if neg && w1 == 32768 && w0 == 0 then "-2147483648"
      else formatLarge neg w3 w2 w1 w0
  | otherwise = formatLarge neg w3 w2 w1 w0

formatLarge :: Boolean -> Int -> Int -> Int -> Int -> String
formatLarge neg w3 w2 w1 w0 =
  let digits = extractDigits w3 w2 w1 w0 []
      body = SCU.fromCharArray (Array.reverse digits)
  in if neg then "-" <> body else body
  where
  extractDigits :: Int -> Int -> Int -> Int -> Array Char -> Array Char
  extractDigits a3 a2 a1 a0 acc
    | a3 == 0 && a2 == 0 && a1 == 0 && a0 == 0 = acc
    | otherwise =
        let q3 = a3 / 10
            r3 = mod a3 10
            t2 = r3 * 65536 + a2
            q2 = t2 / 10
            r2 = mod t2 10
            t1 = r2 * 65536 + a1
            q1 = t1 / 10
            r1 = mod t1 10
            t0 = r1 * 65536 + a0
            q0 = t0 / 10
            r0 = mod t0 10
            ch = unsafePartial (Array.unsafeIndex digitChars r0)
        in extractDigits q3 q2 q1 q0 (Array.snoc acc ch)

-- | Parse a signed decimal string (no underscores) into an Int64.
parseDecimalString :: String -> Maybe Int64
parseDecimalString s =
  let cps = CP.toCodePointArray s
      len = Array.length cps
  in if len == 0 then Nothing
     else
       case Array.index cps 0 of
         Nothing -> Nothing
         Just firstCp ->
           let firstCode = fromEnum firstCp
               { neg, start } =
                 if firstCode == 45 then { neg: true, start: 1 }
                 else if firstCode == 43 then { neg: false, start: 1 }
                 else { neg: false, start: 0 }
           in if start >= len then Nothing
              else collectDigits cps neg start len []
  where
  collectDigits :: Array CP.CodePoint -> Boolean -> Int -> Int -> Array Int -> Maybe Int64
  collectDigits cps neg i len acc
    | i >= len = parseWithBase neg 10 acc
    | otherwise =
        case Array.index cps i of
          Nothing -> Nothing
          Just cp ->
            let code = fromEnum cp
            in if code >= 48 && code <= 57 then
                 collectDigits cps neg (i + 1) len (Array.snoc acc (code - 48))
               else Nothing
