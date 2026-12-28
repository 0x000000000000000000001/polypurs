-- | Pure arbitrary-precision unsigned (`Nat`) and signed (`DhallInt`) integers
-- | with an unboxed 32-bit `Int` fast path matching GHC's `Natural`/`Integer`
-- | representation strategy (base 2^15 limbs for overflow-safe 32-bit products).
module Dhall.BigNat
  ( Nat(..)
  , DhallInt(..)
  , zeroNat
  , oneNat
  , natFromInt
  , natToInt
  , natIsZero
  , natIsEven
  , natIsOdd
  , natAdd
  , natMul
  , natSubClamp
  , natCompare
  , natShow
  , natParseDec
  , natParseHex
  , natParseBin
  , natToBigEndianBytes
  , natFromBigIntDigits
  , intFromInt
  , intFromNat
  , intNegate
  , intClamp
  , intToDouble
  , intShow
  , intIsNeg
  , intAbsNat
  , intMinusOneMinus
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Int.Bits ((.&.), (.|.), shl, zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU

-- Base = 32768 = 2^15 so limb * limb < 2^30 < 2^31 (signed 32-bit safe).
limbBits :: Int
limbBits = 15

limbBase :: Int
limbBase = 32768

limbMask :: Int
limbMask = 32767

maxSmall :: Int
maxSmall = 2147483647

-- | Arbitrary-precision non-negative integer.
-- | Invariant: `NatSmall n` has `0 <= n <= 2147483647`.
-- | `NatBig limbs` has little-endian base-32768 limbs with `limbs` representing
-- | a value strictly greater than `maxSmall` and no trailing zero limbs.
data Nat
  = NatSmall Int
  | NatBig (Array Int)

derive instance Eq Nat

instance Ord Nat where
  compare = natCompare

instance Show Nat where
  show = natShow

-- | Arbitrary-precision signed integer.
-- | Invariant: `IntSmall n` has `-2147483647 <= n <= 2147483647`.
-- | `IntBig isNeg limbs` has `limbs` representing `|n| > 2147483647` (or `|n| == 2147483648`).
data DhallInt
  = IntSmall Int
  | IntBig Boolean (Array Int)

derive instance Eq DhallInt

instance Ord DhallInt where
  compare a b = case a, b of
    IntSmall x, IntSmall y -> compare x y
    IntSmall _, IntBig neg _ -> if neg then GT else LT
    IntBig neg _, IntSmall _ -> if neg then LT else GT
    IntBig negA la, IntBig negB lb ->
      case negA, negB of
        true, false -> LT
        false, true -> GT
        false, false -> compareLimbs la lb
        true, true -> compareLimbs lb la

instance Show DhallInt where
  show = intShow

zeroNat :: Nat
zeroNat = NatSmall 0

oneNat :: Nat
oneNat = NatSmall 1

natFromInt :: Int -> Nat
natFromInt n
  | n <= 0 = NatSmall 0
  | otherwise = NatSmall n

natToInt :: Nat -> Maybe Int
natToInt (NatSmall n) = Just n
natToInt (NatBig _) = Nothing

natIsZero :: Nat -> Boolean
natIsZero (NatSmall n) = n == 0
natIsZero (NatBig _) = false

natIsEven :: Nat -> Boolean
natIsEven (NatSmall n) = (n .&. 1) == 0
natIsEven (NatBig limbs) = case Array.index limbs 0 of
  Just l0 -> (l0 .&. 1) == 0
  Nothing -> true

natIsOdd :: Nat -> Boolean
natIsOdd n = not (natIsEven n)

trimLimbs :: Array Int -> Array Int
trimLimbs limbs = go (Array.length limbs)
  where
  go len
    | len <= 0 = []
    | otherwise = case Array.index limbs (len - 1) of
        Just 0 -> go (len - 1)
        _ -> if len == Array.length limbs then limbs else Array.slice 0 len limbs

intToLimbs :: Int -> Array Int
intToLimbs n
  | n <= 0 = []
  | otherwise = go n []
  where
  go x acc
    | x == 0 = acc
    | otherwise = go (zshr x limbBits) (Array.snoc acc (x .&. limbMask))

natToLimbs :: Nat -> Array Int
natToLimbs (NatSmall n) = intToLimbs n
natToLimbs (NatBig limbs) = limbs

limbsToNat :: Array Int -> Nat
limbsToNat raw =
  let
    limbs = trimLimbs raw
    len = Array.length limbs
  in
    if len == 0 then NatSmall 0
    else if len == 1 then
      NatSmall (limbAt limbs 0)
    else if len == 2 then
      NatSmall (limbAt limbs 0 .|. (limbAt limbs 1 `shl` limbBits))
    else if len == 3 && limbAt limbs 2 <= 1 then
      let
        lo = limbAt limbs 0 .|. (limbAt limbs 1 `shl` limbBits)
        hi = limbAt limbs 2
      in
        if hi == 0 then NatSmall lo
        else NatSmall (lo .|. (1 `shl` 30))
    else
      NatBig limbs

limbAt :: Array Int -> Int -> Int
limbAt xs i = case Array.index xs i of
  Just v -> v
  Nothing -> 0

compareLimbs :: Array Int -> Array Int -> Ordering
compareLimbs a b =
  let
    la = Array.length a
    lb = Array.length b
  in
    if la /= lb then compare la lb
    else go (la - 1)
  where
  go i
    | i < 0 = EQ
    | otherwise =
        let c = compare (limbAt a i) (limbAt b i)
        in if c /= EQ then c else go (i - 1)

natCompare :: Nat -> Nat -> Ordering
natCompare (NatSmall a) (NatSmall b) = compare a b
natCompare (NatSmall _) (NatBig _) = LT
natCompare (NatBig _) (NatSmall _) = GT
natCompare (NatBig a) (NatBig b) = compareLimbs a b

addLimbs :: Array Int -> Array Int -> Array Int
addLimbs a b =
  let
    la = Array.length a
    lb = Array.length b
    n = if la > lb then la else lb
  in
    go 0 0 [] n
  where
  go i carry acc n
    | i >= n = if carry == 0 then acc else Array.snoc acc carry
    | otherwise =
        let
          s = limbAt a i + limbAt b i + carry
        in
          go (i + 1) (zshr s limbBits) (Array.snoc acc (s .&. limbMask)) n

-- Precondition: a >= b
subLimbs :: Array Int -> Array Int -> Array Int
subLimbs a b = trimLimbs (go 0 0 [] (Array.length a))
  where
  go i borrow acc n
    | i >= n = acc
    | otherwise =
        let
          d = limbAt a i - limbAt b i - borrow
        in
          if d < 0 then
            go (i + 1) 1 (Array.snoc acc (d + limbBase)) n
          else
            go (i + 1) 0 (Array.snoc acc d) n

mulLimbScalar :: Array Int -> Int -> Array Int
mulLimbScalar a k
  | k == 0 = []
  | otherwise = go 0 0 [] (Array.length a)
  where
  go i carry acc n
    | i >= n =
        if carry == 0 then acc
        else goCarry carry acc
    | otherwise =
        let
          p = limbAt a i * k + carry
        in
          go (i + 1) (zshr p limbBits) (Array.snoc acc (p .&. limbMask)) n

  goCarry c acc
    | c == 0 = acc
    | otherwise = goCarry (zshr c limbBits) (Array.snoc acc (c .&. limbMask))

shiftLimbs :: Int -> Array Int -> Array Int
shiftLimbs k xs
  | k <= 0 || Array.null xs = xs
  | otherwise = Array.replicate k 0 <> xs

mulLimbs :: Array Int -> Array Int -> Array Int
mulLimbs a b =
  let
    lb = Array.length b
  in
    go 0 [] lb
  where
  go i acc lb
    | i >= lb = trimLimbs acc
    | otherwise =
        let
          bi = limbAt b i
          term = if bi == 0 then [] else shiftLimbs i (mulLimbScalar a bi)
        in
          go (i + 1) (addLimbs acc term) lb

natAdd :: Nat -> Nat -> Nat
natAdd (NatSmall a) (NatSmall b)
  | a <= maxSmall - b = NatSmall (a + b)
  | otherwise = limbsToNat (addLimbs (intToLimbs a) (intToLimbs b))
natAdd a b = limbsToNat (addLimbs (natToLimbs a) (natToLimbs b))

natMul :: Nat -> Nat -> Nat
natMul (NatSmall 0) _ = zeroNat
natMul _ (NatSmall 0) = zeroNat
natMul (NatSmall 1) b = b
natMul a (NatSmall 1) = a
natMul (NatSmall a) (NatSmall b)
  | a <= maxSmall / b = NatSmall (a * b)
  | otherwise = limbsToNat (mulLimbs (intToLimbs a) (intToLimbs b))
natMul a b = limbsToNat (mulLimbs (natToLimbs a) (natToLimbs b))

-- | `natSubClamp x y` computes `max(0, y - x)` matching Dhall `Natural/subtract x y`.
natSubClamp :: Nat -> Nat -> Nat
natSubClamp (NatSmall x) (NatSmall y)
  | y >= x = NatSmall (y - x)
  | otherwise = zeroNat
natSubClamp x y =
  case natCompare x y of
    GT -> zeroNat
    EQ -> zeroNat
    LT -> limbsToNat (subLimbs (natToLimbs y) (natToLimbs x))

-- Divide limbs by small positive integer d (d <= 32768), returning (quotient, remainder)
divModLimbsSmall :: Array Int -> Int -> { q :: Array Int, r :: Int }
divModLimbsSmall limbs d =
  let
    len = Array.length limbs
    res = go (len - 1) 0 []
  in
    { q: trimLimbs (Array.reverse res.revQ), r: res.rem }
  where
  go i rem revQ
    | i < 0 = { revQ, rem }
    | otherwise =
        let
          cur = rem * limbBase + limbAt limbs i
          qDigit = cur / d
          nextRem = cur - qDigit * d
        in
          go (i - 1) nextRem (Array.snoc revQ qDigit)

natShow :: Nat -> String
natShow (NatSmall n) = show n
natShow (NatBig limbs) =
  let
    groups = go limbs []
  in
    renderGroups (Array.reverse groups)
  where
  go ls acc
    | Array.null ls = acc
    | otherwise =
        let
          res = divModLimbsSmall ls 10000
        in
          go res.q (Array.snoc acc res.r)

  renderGroups gs = case Array.uncons gs of
    Nothing -> "0"
    Just { head, tail } ->
      show head <> foldMap pad4 tail

  pad4 n =
    let s = show n
    in case SCU.length s of
      1 -> "000" <> s
      2 -> "00" <> s
      3 -> "0" <> s
      _ -> s

  foldMap f xs = goF 0 "" (Array.length xs)
    where
    goF i acc len
      | i >= len = acc
      | otherwise = case Array.index xs i of
          Just v -> goF (i + 1) (acc <> f v) len
          Nothing -> acc

natFromBigIntDigits :: Int -> Array Int -> Nat
natFromBigIntDigits base digits =
  go 0 zeroNat (Array.length digits)
  where
  bNat = NatSmall base
  go i acc len
    | i >= len = acc
    | otherwise = case Array.index digits i of
        Just d -> go (i + 1) (natAdd (natMul acc bNat) (NatSmall d)) len
        Nothing -> acc

natParseDec :: String -> Maybe Nat
natParseDec s =
  let len = SCU.length s
  in if len == 0 then Nothing
     else if len <= 9 then map NatSmall (Int.fromString s)
     else go 0 zeroNat len
  where
  go i acc len
    | i >= len = Just acc
    | otherwise = case SCU.charAt i s of
        Just c ->
          let code = Int.floor (Int.toNumber (charCode c))
          in if code >= 48 && code <= 57 then
               go (i + 1) (natAdd (natMul acc (NatSmall 10)) (NatSmall (code - 48))) len
             else Nothing
        Nothing -> Nothing

natParseHex :: String -> Maybe Nat
natParseHex s =
  let len = SCU.length s
  in if len == 0 then Nothing else go 0 zeroNat len
  where
  go i acc len
    | i >= len = Just acc
    | otherwise = case SCU.charAt i s >>= hexDigit of
        Just d -> go (i + 1) (natAdd (natMul acc (NatSmall 16)) (NatSmall d)) len
        Nothing -> Nothing

natParseBin :: String -> Maybe Nat
natParseBin s =
  let len = SCU.length s
  in if len == 0 then Nothing else go 0 zeroNat len
  where
  go i acc len
    | i >= len = Just acc
    | otherwise = case SCU.charAt i s of
        Just '0' -> go (i + 1) (natMul acc (NatSmall 2)) len
        Just '1' -> go (i + 1) (natAdd (natMul acc (NatSmall 2)) oneNat) len
        _ -> Nothing

charCode :: Char -> Int
charCode c = case c of
  '0' -> 48
  '1' -> 49
  '2' -> 50
  '3' -> 51
  '4' -> 52
  '5' -> 53
  '6' -> 54
  '7' -> 55
  '8' -> 56
  '9' -> 57
  _ -> -1

hexDigit :: Char -> Maybe Int
hexDigit c = case c of
  '0' -> Just 0
  '1' -> Just 1
  '2' -> Just 2
  '3' -> Just 3
  '4' -> Just 4
  '5' -> Just 5
  '6' -> Just 6
  '7' -> Just 7
  '8' -> Just 8
  '9' -> Just 9
  'a' -> Just 10
  'b' -> Just 11
  'c' -> Just 12
  'd' -> Just 13
  'e' -> Just 14
  'f' -> Just 15
  'A' -> Just 10
  'B' -> Just 11
  'C' -> Just 12
  'D' -> Just 13
  'E' -> Just 14
  'F' -> Just 15
  _ -> Nothing

-- | Minimal big-endian unsigned byte representation of a Nat (empty for 0).
natToBigEndianBytes :: Nat -> Array Int
natToBigEndianBytes = case _ of
  NatSmall n ->
    if n == 0 then []
    else Array.reverse (goSmall n [])
  NatBig limbs ->
    Array.reverse (goBig limbs [])
  where
  goSmall x acc
    | x == 0 = acc
    | otherwise = goSmall (zshr x 8) (Array.snoc acc (x .&. 255))
  goBig ls acc
    | Array.null ls = acc
    | otherwise =
        let res = divModLimbsSmall ls 256
        in goBig res.q (Array.snoc acc res.r)

-- Signed DhallInt operations

intFromInt :: Int -> DhallInt
intFromInt n
  | n == (-2147483648) = IntBig true [ 0, 0, 2 ] -- 2 * 32768^2 = 2^31
  | otherwise = IntSmall n

intFromNat :: Nat -> DhallInt
intFromNat (NatSmall n) = IntSmall n
intFromNat (NatBig limbs) = IntBig false limbs

intNegate :: DhallInt -> DhallInt
intNegate (IntSmall n) = IntSmall (negate n)
intNegate (IntBig isNeg limbs) = IntBig (not isNeg) limbs

intClamp :: DhallInt -> Nat
intClamp (IntSmall n)
  | n >= 0 = NatSmall n
  | otherwise = zeroNat
intClamp (IntBig isNeg limbs)
  | isNeg = zeroNat
  | otherwise = limbsToNat limbs

intIsNeg :: DhallInt -> Boolean
intIsNeg (IntSmall n) = n < 0
intIsNeg (IntBig isNeg _) = isNeg

intAbsNat :: DhallInt -> Nat
intAbsNat (IntSmall n) = NatSmall (if n < 0 then negate n else n)
intAbsNat (IntBig _ limbs) = limbsToNat limbs

-- | For negative `x`, returns `-1 - x` as a `Nat` (used for CBOR major type 1).
intMinusOneMinus :: DhallInt -> Nat
intMinusOneMinus x =
  natSubClamp oneNat (intAbsNat x)

intToDouble :: DhallInt -> Number
intToDouble (IntSmall n) = Int.toNumber n
intToDouble (IntBig isNeg limbs) =
  let
    mag = go (Array.length limbs - 1) 0.0
  in
    if isNeg then negate mag else mag
  where
  go i acc
    | i < 0 = acc
    | otherwise = go (i - 1) (acc * 32768.0 + Int.toNumber (limbAt limbs i))

intShow :: DhallInt -> String
intShow (IntSmall n)
  | n >= 0 = "+" <> show n
  | otherwise = show n
intShow (IntBig isNeg limbs) =
  (if isNeg then "-" else "+") <> natShow (limbsToNat limbs)
