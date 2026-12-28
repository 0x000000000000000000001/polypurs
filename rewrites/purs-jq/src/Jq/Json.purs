module Jq.Json
  ( JValue(..)
  , jqType
  , jqTypeOrder
  , isTruthy
  , isScalar
  , jqEq
  , jqCompare
  , jqRelCompare
  , compareCodePoints
  , minNormalNumber
  , isNegZero
  , jqRound
  , objLookup
  , objHas
  , objSet
  , objDelete
  , objMerge
  , objDeepMerge
  , objFromPairs
  , objKeys
  , objKeysSorted
  , formatNumber
  , stringifyJson
  , parseJson
  , parseJsonStream
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.String.Common as SC
import Data.Tuple (Tuple(..), fst)
import Partial.Unsafe (unsafePartial)

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

fallbackCp :: CodePoint
fallbackCp = CP.codePointFromChar '?'

asciiSliceToString :: Array Int -> Int -> Int -> String
asciiSliceToString codes start end
  | start >= end = ""
  | otherwise =
      let fb = fallbackCp
      in CP.fromCodePointArray $ ST.run do
           out <- STArray.new
           ST.for start end \i ->
             STArray.push (fromMaybe fb (toEnum (unsafeIdx codes i))) out
           STArray.unsafeFreeze out

codesSliceToString :: Array Int -> Int -> Int -> String
codesSliceToString = asciiSliceToString

-- | Core dynamic JSON value ADT matching jq / gojq semantics.
-- | Objects store key-value pairs in insertion order with unique keys.
data JValue
  = JNull
  | JBool Boolean
  | JNum Number
  | JStr String
  | JArr (Array JValue)
  | JObj (Array (Tuple String JValue))

instance eqJValue :: Eq JValue where
  eq = jqEq

instance ordJValue :: Ord JValue where
  compare = jqCompare

instance showJValue :: Show JValue where
  show = stringifyJson

jqType :: JValue -> String
jqType = case _ of
  JNull -> "null"
  JBool _ -> "boolean"
  JNum _ -> "number"
  JStr _ -> "string"
  JArr _ -> "array"
  JObj _ -> "object"

jqTypeOrder :: JValue -> Int
jqTypeOrder = case _ of
  JNull -> 0
  JBool false -> 1
  JBool true -> 2
  JNum _ -> 3
  JStr _ -> 4
  JArr _ -> 5
  JObj _ -> 6

-- | In jq, only `false` and `null` are falsy; everything else is truthy.
isTruthy :: JValue -> Boolean
isTruthy = case _ of
  JNull -> false
  JBool false -> false
  _ -> true

isScalar :: JValue -> Boolean
isScalar = case _ of
  JArr _ -> false
  JObj _ -> false
  _ -> true

-- | jq structural equality:
-- | - Numbers use IEEE-754 equality (NaN != NaN, -0.0 == 0.0).
-- | - Objects are compared order-independently.
jqEq :: JValue -> JValue -> Boolean
jqEq a b = case a, b of
  JNull, JNull -> true
  JBool x, JBool y -> x == y
  JNum x, JNum y ->
    if Number.isNaN x || Number.isNaN y then false
    else x == y
  JStr x, JStr y -> x == y
  JArr xs, JArr ys ->
    Array.length xs == Array.length ys && eqArrayLoop xs ys 0
  JObj xs, JObj ys ->
    Array.length xs == Array.length ys && eqObjLoop xs ys 0
  _, _ -> false

eqArrayLoop :: Array JValue -> Array JValue -> Int -> Boolean
eqArrayLoop xs ys startIdx = go startIdx
  where
  len = Array.length xs
  go i
    | i >= len = true
    | jqEq (unsafeIdx xs i) (unsafeIdx ys i) = go (i + 1)
    | otherwise = false

eqObjLoop :: Array (Tuple String JValue) -> Array (Tuple String JValue) -> Int -> Boolean
eqObjLoop xs ys startIdx = go startIdx
  where
  len = Array.length xs
  go i
    | i >= len = true
    | otherwise =
        let Tuple k v = unsafeIdx xs i
        in case objLookup k ys of
          Nothing -> false
          Just v2 -> if jqEq v v2 then go (i + 1) else false

-- | Cross-backend Unicode code-point (scalar value / UTF-8) string ordering.
-- | Fast BMP/ASCII path compares UTF-16 code units directly without allocating CodePoint arrays,
-- | falling back to full code-point comparison only if a surrogate code unit (>= 0xD800) is reached.
compareCodePoints :: String -> String -> Ordering
compareCodePoints a b
  | a == b = EQ
  | otherwise =
      let
        la = CU.length a
        lb = CU.length b
      in
        if la <= 32 && lb <= 32 then goBmp 0 la lb
        else compareCharsBmp (CU.toCharArray a) (CU.toCharArray b) a b
  where
  goBmp i la lb
    | i >= la && i >= lb = EQ
    | i >= la = LT
    | i >= lb = GT
    | otherwise = case CU.charAt i a, CU.charAt i b of
        Just cha, Just chb ->
          let
            ca = toCharCode cha
            cb = toCharCode chb
          in
            if ca >= 0xD800 || cb >= 0xD800 then compareCodePointsSlow a b
            else if ca == cb then goBmp (i + 1) la lb
            else if ca < cb then LT
            else GT
        _, _ -> EQ

compareCharsBmp :: Array Char -> Array Char -> String -> String -> Ordering
compareCharsBmp ca cb a b = go 0 (Array.length ca) (Array.length cb)
  where
  go i la lb
    | i >= la && i >= lb = EQ
    | i >= la = LT
    | i >= lb = GT
    | otherwise =
        let
          xa = toCharCode (unsafeIdx ca i)
          xb = toCharCode (unsafeIdx cb i)
        in
          if xa >= 0xD800 || xb >= 0xD800 then compareCodePointsSlow a b
          else if xa == xb then go (i + 1) la lb
          else if xa < xb then LT
          else GT

compareCodePointsSlow :: String -> String -> Ordering
compareCodePointsSlow a b =
  let
    ca = CP.toCodePointArray a
    cb = CP.toCodePointArray b
    la = Array.length ca
    lb = Array.length cb
  in
    go 0 la lb ca cb
  where
  go i la lb ca cb
    | i >= la && i >= lb = EQ
    | i >= la = LT
    | i >= lb = GT
    | otherwise =
        let
          ia = fromEnum (unsafeIdx ca i)
          ib = fromEnum (unsafeIdx cb i)
        in
          if ia == ib then go (i + 1) la lb ca cb
          else if ia < ib then LT
          else GT

-- | jq total ordering (strict weak ordering) used by `sort`, `min`, `max`, `bsearch`.
-- | Order: null < false < true < number < string < array < object.
-- | NaN sorts before all other numbers; NaN compares EQ to NaN for sort stability/safety.
jqCompare :: JValue -> JValue -> Ordering
jqCompare = jqCompareMode false

-- | jq relational ordering used by `<`, `<=`, `>`, `>=` matching jq 1.7 `jv_cmp`:
-- | `nan < nan` is true, `nan <= nan` is true, `nan > nan` is false, `nan >= nan` is false.
jqRelCompare :: JValue -> JValue -> Ordering
jqRelCompare = jqCompareMode true

jqCompareMode :: Boolean -> JValue -> JValue -> Ordering
jqCompareMode relNan a b = case a, b of
  JNull, JNull -> EQ
  JBool x, JBool y -> compare x y
  JNum x, JNum y ->
    let
      nanX = Number.isNaN x
      nanY = Number.isNaN y
    in
      if nanX && nanY then (if relNan then LT else EQ)
      else if nanX then LT
      else if nanY then GT
      else compare x y
  JStr x, JStr y -> compareCodePoints x y
  JArr xs, JArr ys -> cmpArrayLoop relNan xs ys 0
  JObj xs, JObj ys -> cmpObjects relNan xs ys
  _, _ -> compare (jqTypeOrder a) (jqTypeOrder b)

cmpArrayLoop :: Boolean -> Array JValue -> Array JValue -> Int -> Ordering
cmpArrayLoop relNan xs ys startIdx = go startIdx
  where
  lx = Array.length xs
  ly = Array.length ys
  go i
    | i >= lx && i >= ly = EQ
    | i >= lx = LT
    | i >= ly = GT
    | otherwise = case jqCompareMode relNan (unsafeIdx xs i) (unsafeIdx ys i) of
        EQ -> go (i + 1)
        ord -> ord

cmpObjects :: Boolean -> Array (Tuple String JValue) -> Array (Tuple String JValue) -> Ordering
cmpObjects relNan xs ys =
  let
    sx = Array.sortBy (\p1 p2 -> compareCodePoints (fst p1) (fst p2)) xs
    sy = Array.sortBy (\p1 p2 -> compareCodePoints (fst p1) (fst p2)) ys
  in
    case cmpObjKeys sx sy 0 of
      EQ -> cmpObjVals relNan sx sy 0
      ord -> ord

cmpObjKeys :: Array (Tuple String JValue) -> Array (Tuple String JValue) -> Int -> Ordering
cmpObjKeys sx sy startIdx = go startIdx
  where
  lx = Array.length sx
  ly = Array.length sy
  go i
    | i >= lx && i >= ly = EQ
    | i >= lx = LT
    | i >= ly = GT
    | otherwise =
        let Tuple kx _ = unsafeIdx sx i
            Tuple ky _ = unsafeIdx sy i
        in case compareCodePoints kx ky of
          EQ -> go (i + 1)
          ord -> ord

cmpObjVals :: Boolean -> Array (Tuple String JValue) -> Array (Tuple String JValue) -> Int -> Ordering
cmpObjVals relNan sx sy startIdx = go startIdx
  where
  lx = Array.length sx
  go i
    | i >= lx = EQ
    | otherwise =
        let Tuple _ vx = unsafeIdx sx i
            Tuple _ vy = unsafeIdx sy i
        in case jqCompareMode relNan vx vy of
          EQ -> go (i + 1)
          ord -> ord

-- | C / Go style half-away-from-zero rounding matching jq's `round` (preserving -0.0)
-- | without IEEE-754 double rounding on 0.5 - 2^-54 or |n| >= 2^52.
jqRound :: Number -> Number
jqRound n
  | Number.isNaN n || not (Number.isFinite n) || n == 0.0 || Number.abs n >= 4503599627370496.0 = n
  | n > 0.0 =
      let
        f = Number.floor n
      in
        if n - f >= 0.5 then f + 1.0 else f
  | otherwise =
      let
        c = Number.ceil n
      in
        if c - n >= 0.5 then c - 1.0 else c

-- | Object manipulation helpers preserving insertion order and unique keys.
objLookup :: String -> Array (Tuple String JValue) -> Maybe JValue
objLookup key pairs = go 0 (Array.length pairs)
  where
  go i len
    | i >= len = Nothing
    | otherwise =
        let Tuple k v = unsafeIdx pairs i
        in if k == key then Just v else go (i + 1) len

objHas :: String -> Array (Tuple String JValue) -> Boolean
objHas key pairs = case objLookup key pairs of
  Just _ -> true
  Nothing -> false

objSet :: String -> JValue -> Array (Tuple String JValue) -> Array (Tuple String JValue)
objSet key val pairs =
  let idx = findKeyIndexInt key pairs 0 (Array.length pairs)
  in if idx >= 0 then fromMaybe pairs (Array.updateAt idx (Tuple key val) pairs)
     else Array.snoc pairs (Tuple key val)

findKeyIndexInt :: String -> Array (Tuple String JValue) -> Int -> Int -> Int
findKeyIndexInt key pairs i len
  | i >= len = -1
  | otherwise =
      let Tuple k _ = unsafeIdx pairs i
      in if k == key then i else findKeyIndexInt key pairs (i + 1) len

objDelete :: String -> Array (Tuple String JValue) -> Array (Tuple String JValue)
objDelete key pairs = Array.filter (\(Tuple k _) -> k /= key) pairs

objMerge :: Array (Tuple String JValue) -> Array (Tuple String JValue) -> Array (Tuple String JValue)
objMerge a b = Array.foldl (\acc (Tuple k v) -> objSet k v acc) a b

objDeepMerge :: Array (Tuple String JValue) -> Array (Tuple String JValue) -> Array (Tuple String JValue)
objDeepMerge a b = Array.foldl step a b
  where
  step acc (Tuple k v2) = case objLookup k acc of
    Just (JObj o1) -> case v2 of
      JObj o2 -> objSet k (JObj (objDeepMerge o1 o2)) acc
      _ -> objSet k v2 acc
    _ -> objSet k v2 acc

objFromPairs :: Array (Tuple String JValue) -> Array (Tuple String JValue)
objFromPairs pairs
  | Array.length pairs <= 16 = Array.foldl (\acc (Tuple k v) -> objSet k v acc) [] pairs
  | otherwise =
      let
        st = Array.foldl step { seen: Map.empty, order: Nil } pairs
      in
        map (\k -> Tuple k (fromMaybe JNull (Map.lookup k st.seen))) (Array.fromFoldable (List.reverse st.order))
      where
      step acc (Tuple k v) =
        if Map.member k acc.seen then
          acc { seen = Map.insert k v acc.seen }
        else
          { seen: Map.insert k v acc.seen, order: Cons k acc.order }

objKeys :: Array (Tuple String JValue) -> Array String
objKeys = map fst

objKeysSorted :: Array (Tuple String JValue) -> Array String
objKeysSorted = Array.sortBy compareCodePoints <<< map fst

-- | Exact IEEE-754 binary64 power-of-two constants (all bit-exact across every runtime).
p2_1 :: Number
p2_1 = 2.0

p2_2 :: Number
p2_2 = 4.0

p2_4 :: Number
p2_4 = 16.0

p2_8 :: Number
p2_8 = 256.0

p2_16 :: Number
p2_16 = 65536.0

p2_32 :: Number
p2_32 = p2_16 * p2_16

p2_64 :: Number
p2_64 = p2_32 * p2_32

p2_128 :: Number
p2_128 = p2_64 * p2_64

p2_256 :: Number
p2_256 = p2_128 * p2_128

p2_512 :: Number
p2_512 = p2_256 * p2_256

m2_1 :: Number
m2_1 = 0.5

m2_2 :: Number
m2_2 = 0.25

m2_4 :: Number
m2_4 = m2_2 * m2_2

m2_8 :: Number
m2_8 = m2_4 * m2_4

m2_16 :: Number
m2_16 = m2_8 * m2_8

m2_32 :: Number
m2_32 = m2_16 * m2_16

m2_64 :: Number
m2_64 = m2_32 * m2_32

m2_128 :: Number
m2_128 = m2_64 * m2_64

m2_256 :: Number
m2_256 = m2_128 * m2_128

m2_512 :: Number
m2_512 = m2_256 * m2_256

-- | Smallest positive normal IEEE-754 binary64 value: 2^-1022 = 2.2250738585072014e-308.
minNormalNumber :: Number
minNormalNumber = m2_512 * m2_256 * m2_128 * m2_64 * m2_32 * m2_16 * m2_8 * m2_4 * m2_2

-- | Portable negative-zero detection without division by zero (works on JS, Go, Rust, PHP, Python).
isNegZero :: Number -> Boolean
isNegZero n = n == 0.0 && Number.atan2 n (-1.0) < 0.0

-- | Canonical cross-backend IEEE-754 binary64 shortest-round-trip formatter (Dragon4).
-- | Produces bit-identical output across purs JS, purjs, gopurs, purust, phpurs, and pypurs
-- | without relying on backend-divergent Data.Number.Format.toString.
formatNumber :: Number -> String
formatNumber n
  | Number.isNaN n = "null"
  | not (Number.isFinite n) =
      if n > 0.0 then "1.7976931348623157e+308"
      else "-1.7976931348623157e+308"
  | n == 0.0 =
      if isNegZero n then "-0" else "0"
  | Number.trunc n == n && Number.abs n <= 9007199254740991.0 =
      formatSafeInt n
  | otherwise =
      let
        sign = if n < 0.0 then "-" else ""
        ax = Number.abs n
      in
        case formatSimpleDecimal ax of
          Just s -> sign <> s
          Nothing -> sign <> formatPosFloat ax

-- | Exact fast path for positive non-integer binary64 values with 1..3 decimal places.
-- | Verified by round-trip equality `Int.toNumber k / 1000.0 == x`, guaranteeing 100%
-- | identical output to Dragon4 shortest round-trip formatting.
formatSimpleDecimal :: Number -> Maybe String
formatSimpleDecimal x
  | x >= 2147483.0 || x < 0.001 = Nothing
  | otherwise =
      let scaled = x * 1000.0
      in if Number.trunc scaled /= scaled then Nothing
         else
           let k = Int.floor scaled
           in if Int.toNumber k / 1000.0 /= x then Nothing
              else
                let
                  intPart = k / 1000
                  frac = mod k 1000
                in
                  if frac == 0 then Nothing
                  else if mod frac 100 == 0 then
                    Just (show intPart <> "." <> show (frac / 100))
                  else if mod frac 10 == 0 then
                    let f2 = frac / 10
                    in Just (show intPart <> "." <> (if f2 < 10 then "0" <> show f2 else show f2))
                  else
                    let fStr =
                          if frac < 10 then "00" <> show frac
                          else if frac < 100 then "0" <> show frac
                          else show frac
                    in Just (show intPart <> "." <> fStr)

formatSafeInt :: Number -> String
formatSafeInt n
  | n < 0.0 = "-" <> formatNonNegSafeInt (Number.abs n)
  | otherwise = formatNonNegSafeInt n

formatNonNegSafeInt :: Number -> String
formatNonNegSafeInt n
  | n <= 2147483647.0 = show (Int.floor n)
  | otherwise =
      let
        base = 1000000000.0
        hi = Number.floor (n / base)
        lo = n - hi * base
        loStr = padLeft9 (show (Int.floor lo))
      in
        formatNonNegSafeInt hi <> loStr

padLeft9 :: String -> String
padLeft9 s =
  let
    need = 9 - CU.length s
  in
    if need <= 0 then s
    else repeatZero need <> s

repeatZero :: Int -> String
repeatZero n = tailRec go { rem: n, acc: "" }
  where
  go st
    | st.rem <= 0 = Done st.acc
    | otherwise = Loop { rem: st.rem - 1, acc: st.acc <> "0" }

-- | Minimal base-10000 little-endian unsigned BigNat for exact Dragon4 formatting.
-- | Every digit is in 0..9999 so intermediate products stay strictly under 2^31 - 1.
type BigNat = Array Int

bnBase :: Int
bnBase = 10000

bnNorm :: Array Int -> BigNat
bnNorm arr = tailRec go (Array.length arr)
  where
  go len
    | len <= 0 = Done []
    | fromMaybe 0 (Array.index arr (len - 1)) == 0 = Loop (len - 1)
    | otherwise = Done (Array.slice 0 len arr)

bnFromInt :: Int -> BigNat
bnFromInt n
  | n <= 0 = []
  | otherwise = tailRec go { rem: n, acc: Nil }
      where
      go st
        | st.rem <= 0 = Done (Array.fromFoldable (List.reverse st.acc))
        | otherwise = Loop { rem: st.rem / bnBase, acc: Cons (mod st.rem bnBase) st.acc }

bnFromSafeFloat :: Number -> BigNat
bnFromSafeFloat v
  | v <= 0.0 = []
  | otherwise = tailRec go { rem: v, acc: Nil }
      where
      go st
        | st.rem <= 0.0 = Done (Array.fromFoldable (List.reverse st.acc))
        | otherwise =
            let
              q = Number.floor (st.rem / 10000.0)
              r = Int.floor (st.rem - q * 10000.0)
            in
              Loop { rem: q, acc: Cons r st.acc }

bnCompare :: BigNat -> BigNat -> Ordering
bnCompare a b =
  let
    la = Array.length a
    lb = Array.length b
  in
    if la < lb then LT
    else if la > lb then GT
    else tailRec go (la - 1)
  where
  go i
    | i < 0 = Done EQ
    | otherwise =
        let
          da = fromMaybe 0 (Array.index a i)
          db = fromMaybe 0 (Array.index b i)
        in
          if da < db then Done LT
          else if da > db then Done GT
          else Loop (i - 1)

bnAdd :: BigNat -> BigNat -> BigNat
bnAdd a b =
  let
    la = Array.length a
    lb = Array.length b
    n = max la lb
  in
    tailRec (go la lb n) { i: 0, carry: 0, acc: Nil }
  where
  go la lb n st
    | st.i >= n =
        let
          finalAcc = if st.carry > 0 then Cons st.carry st.acc else st.acc
        in
          Done (Array.fromFoldable (List.reverse finalAcc))
    | otherwise =
        let
          da = if st.i < la then fromMaybe 0 (Array.index a st.i) else 0
          db = if st.i < lb then fromMaybe 0 (Array.index b st.i) else 0
          s = da + db + st.carry
          d = if s >= bnBase then s - bnBase else s
          c = if s >= bnBase then 1 else 0
        in
          Loop { i: st.i + 1, carry: c, acc: Cons d st.acc }

bnSub :: BigNat -> BigNat -> BigNat
bnSub a b =
  let
    la = Array.length a
    lb = Array.length b
  in
    tailRec (go la lb) { i: 0, borrow: 0, acc: Nil }
  where
  go la lb st
    | st.i >= la = Done (bnNorm (Array.fromFoldable (List.reverse st.acc)))
    | otherwise =
        let
          da = fromMaybe 0 (Array.index a st.i)
          db = if st.i < lb then fromMaybe 0 (Array.index b st.i) else 0
          diff = da - db - st.borrow
        in
          if diff < 0 then
            Loop { i: st.i + 1, borrow: 1, acc: Cons (diff + bnBase) st.acc }
          else
            Loop { i: st.i + 1, borrow: 0, acc: Cons diff st.acc }

bnMulSmall :: BigNat -> Int -> BigNat
bnMulSmall a k
  | k <= 0 || Array.null a = []
  | k == 1 = a
  | otherwise =
      let
        la = Array.length a
      in
        tailRec (go la) { i: 0, carry: 0, acc: Nil }
      where
      go la st
        | st.i >= la =
            let
              finalAcc =
                if st.carry > 0 then
                  if st.carry >= bnBase then
                    Cons (st.carry / bnBase) (Cons (mod st.carry bnBase) st.acc)
                  else Cons st.carry st.acc
                else st.acc
            in
              Done (Array.fromFoldable (List.reverse finalAcc))
        | otherwise =
            let
              prod = fromMaybe 0 (Array.index a st.i) * k + st.carry
            in
              Loop { i: st.i + 1, carry: prod / bnBase, acc: Cons (mod prod bnBase) st.acc }

bnMul :: BigNat -> BigNat -> BigNat
bnMul a b
  | Array.null a || Array.null b = []
  | otherwise =
      let
        lb = Array.length b
      in
        tailRec (go lb) { i: 0, acc: [] }
      where
      go lb st
        | st.i >= lb = Done st.acc
        | otherwise =
            let
              db = fromMaybe 0 (Array.index b st.i)
              acc' =
                if db == 0 then st.acc
                else
                  let
                    term = bnMulSmall a db
                    shifted = if st.i == 0 then term else Array.replicate st.i 0 <> term
                  in
                    bnAdd st.acc shifted
            in
              Loop { i: st.i + 1, acc: acc' }

bnPowSmall :: Int -> Int -> BigNat
bnPowSmall base exp
  | exp <= 0 = [ 1 ]
  | otherwise = tailRec go { b: bnFromInt base, e: exp, acc: [ 1 ] }
      where
      go st
        | st.e <= 0 = Done st.acc
        | otherwise =
            let
              acc' = if mod st.e 2 == 1 then bnMul st.acc st.b else st.acc
              e' = st.e / 2
              b' = if e' > 0 then bnMul st.b st.b else st.b
            in
              Loop { b: b', e: e', acc: acc' }

bnPow2 :: Int -> BigNat
bnPow2 e
  | e <= 0 = [ 1 ]
  | otherwise =
      let
        q = e / 13
        r = mod e 13
        remPow = pow2Small r
        basePow = if q == 0 then [ 1 ] else bnPowSmall 8192 q
      in
        bnMulSmall basePow remPow

pow2Small :: Int -> Int
pow2Small n = tailRec go { rem: n, acc: 1 }
  where
  go st
    | st.rem <= 0 = Done st.acc
    | otherwise = Loop { rem: st.rem - 1, acc: st.acc * 2 }

pow10Small :: Int -> Int
pow10Small = case _ of
  0 -> 1
  1 -> 10
  2 -> 100
  3 -> 1000
  _ -> 1

bnMulPow10 :: BigNat -> Int -> BigNat
bnMulPow10 a k
  | k <= 0 || Array.null a = a
  | otherwise =
      let
        words = k / 4
        rem = mod k 4
        scaled = if rem == 0 then a else bnMulSmall a (pow10Small rem)
      in
        if words == 0 then scaled else Array.replicate words 0 <> scaled

-- | Decomposes a finite positive binary64 number into exact (mFloat, e2, bitExp, unequalMargins)
-- | such that x == mFloat * 2^e2 with mFloat an exact integer in [1, 2^53 - 1].
decomposePosFloat :: Number -> { mFloat :: Number, e2 :: Int, bitExp :: Int, unequal :: Boolean }
decomposePosFloat x =
  if x < minNormalNumber then
    let
      mFloat = x * p2_512 * p2_512 * (p2_32 * p2_16 * p2_2) -- exact x * 2^1074
      bitLen = safeIntBitLen mFloat
    in
      { mFloat, e2: -1074, bitExp: -1074 + bitLen - 1, unequal: false }
  else
    let
      norm = normalizeToUnit x
      mFloat = norm.v * (p2_32 * p2_16 * p2_4) -- exact norm.v * 2^52
      e2 = norm.e - 52
      unequal = norm.v == 1.0 && norm.e > -1022
    in
      { mFloat, e2, bitExp: norm.e, unequal }

normalizeToUnit :: Number -> { v :: Number, e :: Int }
normalizeToUnit x =
  if x >= 1.0 then
    let
      s0 = { v: x, e: 0 }
      s1 = if s0.v >= p2_512 then { v: s0.v * m2_512, e: s0.e + 512 } else s0
      s2 = if s1.v >= p2_256 then { v: s1.v * m2_256, e: s1.e + 256 } else s1
      s3 = if s2.v >= p2_128 then { v: s2.v * m2_128, e: s2.e + 128 } else s2
      s4 = if s3.v >= p2_64 then { v: s3.v * m2_64, e: s3.e + 64 } else s3
      s5 = if s4.v >= p2_32 then { v: s4.v * m2_32, e: s4.e + 32 } else s4
      s6 = if s5.v >= p2_16 then { v: s5.v * m2_16, e: s5.e + 16 } else s5
      s7 = if s6.v >= p2_8 then { v: s6.v * m2_8, e: s6.e + 8 } else s6
      s8 = if s7.v >= p2_4 then { v: s7.v * m2_4, e: s7.e + 4 } else s7
      s9 = if s8.v >= p2_2 then { v: s8.v * m2_2, e: s8.e + 2 } else s8
    in
      if s9.v >= p2_1 then { v: s9.v * m2_1, e: s9.e + 1 } else s9
  else
    let
      s0 = { v: x, e: 0 }
      s1 = if s0.v < m2_512 then { v: s0.v * p2_512, e: s0.e - 512 } else s0
      s2 = if s1.v < m2_256 then { v: s1.v * p2_256, e: s1.e - 256 } else s1
      s3 = if s2.v < m2_128 then { v: s2.v * p2_128, e: s2.e - 128 } else s2
      s4 = if s3.v < m2_64 then { v: s3.v * p2_64, e: s3.e - 64 } else s3
      s5 = if s4.v < m2_32 then { v: s4.v * p2_32, e: s4.e - 32 } else s4
      s6 = if s5.v < m2_16 then { v: s5.v * p2_16, e: s5.e - 16 } else s5
      s7 = if s6.v < m2_8 then { v: s6.v * p2_8, e: s6.e - 8 } else s6
      s8 = if s7.v < m2_4 then { v: s7.v * p2_4, e: s7.e - 4 } else s7
      s9 = if s8.v < m2_2 then { v: s8.v * p2_2, e: s8.e - 2 } else s8
      s10 = if s9.v < m2_1 then { v: s9.v * p2_1, e: s9.e - 1 } else s9
    in
      if s10.v < 1.0 then { v: s10.v * p2_1, e: s10.e - 1 } else s10

safeIntBitLen :: Number -> Int
safeIntBitLen v = tailRec go { cur: v, bits: 0 }
  where
  go st
    | st.cur < 1.0 = Done st.bits
    | otherwise = Loop { cur: Number.floor (st.cur * 0.5), bits: st.bits + 1 }

-- | Dragon4 (Burger & Dybvig) shortest round-trip decimal formatting for positive finite binary64.
formatPosFloat :: Number -> String
formatPosFloat x =
  let
    d = decomposePosFloat x
    mNat = bnFromSafeFloat d.mFloat
    isEven = mod (fromMaybe 0 (Array.index mNat 0)) 2 == 0
    initScaled =
      if d.e2 >= 0 then
        if d.unequal then
          { r: bnMul mNat (bnPow2 (d.e2 + 2))
          , s: [ 4 ]
          , mp: bnPow2 (d.e2 + 1)
          , mm: bnPow2 d.e2
          }
        else
          { r: bnMul mNat (bnPow2 (d.e2 + 1))
          , s: [ 2 ]
          , mp: bnPow2 d.e2
          , mm: bnPow2 d.e2
          }
      else
        if d.unequal then
          { r: bnMulSmall mNat 4
          , s: bnPow2 (2 - d.e2)
          , mp: [ 2 ]
          , mm: [ 1 ]
          }
        else
          { r: bnMulSmall mNat 2
          , s: bnPow2 (1 - d.e2)
          , mp: [ 1 ]
          , mm: [ 1 ]
          }
    k0 = Int.floor (Int.toNumber d.bitExp * 0.3010299956639812) + 1
    scaled0 =
      if k0 >= 0 then
        { r: initScaled.r
        , s: bnMulPow10 initScaled.s k0
        , mp: initScaled.mp
        , mm: initScaled.mm
        , k: k0
        }
      else
        { r: bnMulPow10 initScaled.r (-k0)
        , s: initScaled.s
        , mp: bnMulPow10 initScaled.mp (-k0)
        , mm: bnMulPow10 initScaled.mm (-k0)
        , k: k0
        }
    scaled1 = tailRec (fixUp isEven) scaled0
    scaled2 = tailRec (fixDown isEven) scaled1
    digits = generateDigits isEven scaled2.r scaled2.s scaled2.mp scaled2.mm
    decExp = scaled2.k - 1
  in
    formatDecimalDigits digits decExp
  where
  isHighCheck isEven r_ mp_ s_ =
    if isEven then bnCompare (bnAdd r_ mp_) s_ /= LT
    else bnCompare (bnAdd r_ mp_) s_ == GT
  fixUp isEven st =
    if isHighCheck isEven st.r st.mp st.s then
      Loop (st { s = bnMulSmall st.s 10, k = st.k + 1 })
    else Done st
  fixDown isEven st =
    let
      r10 = bnMulSmall st.r 10
      mp10 = bnMulSmall st.mp 10
    in
      if not (isHighCheck isEven r10 mp10 st.s) then
        Loop { r: r10, s: st.s, mp: mp10, mm: bnMulSmall st.mm 10, k: st.k - 1 }
      else Done st

generateDigits :: Boolean -> BigNat -> BigNat -> BigNat -> BigNat -> Array Int
generateDigits isEven r0 s mp0 mm0 = tailRec go { r: r0, mp: mp0, mm: mm0, acc: Nil }
  where
  go st =
    let
      r10 = bnMulSmall st.r 10
      mp10 = bnMulSmall st.mp 10
      mm10 = bnMulSmall st.mm 10
      qr = divDigit r10 s
      q = qr.q
      rem = qr.rem
      low =
        if isEven then bnCompare rem mm10 /= GT
        else bnCompare rem mm10 == LT
      high =
        if isEven then bnCompare (bnAdd rem mp10) s /= LT
        else bnCompare (bnAdd rem mp10) s == GT
    in
      if not low && not high then
        Loop { r: rem, mp: mp10, mm: mm10, acc: Cons q st.acc }
      else if low && not high then
        Done (Array.fromFoldable (List.reverse (Cons q st.acc)))
      else if not low && high then
        Done (Array.fromFoldable (List.reverse (Cons (q + 1) st.acc)))
      else
        let
          dFinal = case bnCompare (bnMulSmall rem 2) s of
            LT -> q
            GT -> q + 1
            EQ -> if mod q 2 == 0 then q else q + 1
        in
          Done (Array.fromFoldable (List.reverse (Cons dFinal st.acc)))

divDigit :: BigNat -> BigNat -> { q :: Int, rem :: BigNat }
divDigit num den = tailRec go { q: 0, rem: num }
  where
  go st
    | st.q >= 9 = Done st
    | bnCompare st.rem den == LT = Done st
    | otherwise = Loop { q: st.q + 1, rem: bnSub st.rem den }

formatDecimalDigits :: Array Int -> Int -> String
formatDecimalDigits digits decExp =
  let
    len = Array.length digits
    digStr = CP.fromCodePointArray (map (\d -> cpOf (48 + d)) digits)
    pt = decExp + 1
  in
    if len <= pt && pt <= 21 then
      digStr <> repeatZero (pt - len)
    else if 0 < pt && pt <= 21 then
      CU.take pt digStr <> "." <> CU.drop pt digStr
    else if -6 < pt && pt <= 0 then
      "0." <> repeatZero (-pt) <> digStr
    else
      let
        headDig = CU.take 1 digStr
        tailDig = CU.drop 1 digStr
        expStr = if decExp >= 0 then "+" <> show decExp else show decExp
      in
        if tailDig == "" then headDig <> "e" <> expStr
        else headDig <> "." <> tailDig <> "e" <> expStr

cpOf :: Int -> CodePoint
cpOf n = fromMaybe (CP.codePointFromChar ' ') (toEnum n)

-- | Canonical compact JSON serializer matching `jq -c`.
-- | Uses a single STArray String buffer for arrays/objects to avoid per-node intermediate arrays.
stringifyJson :: JValue -> String
stringifyJson = case _ of
  JNull -> "null"
  JBool true -> "true"
  JBool false -> "false"
  JNum n -> formatNumber n
  JStr s -> escapeJsonString s
  JArr arr ->
    if Array.null arr then "[]"
    else ST.run do
      buf <- STArray.new
      _ <- emitJsonBuf buf (JArr arr)
      parts <- STArray.unsafeFreeze buf
      pure (SC.joinWith "" parts)
  JObj pairs ->
    if Array.null pairs then "{}"
    else ST.run do
      buf <- STArray.new
      _ <- emitJsonBuf buf (JObj pairs)
      parts <- STArray.unsafeFreeze buf
      pure (SC.joinWith "" parts)

emitJsonBuf :: forall r. STArray.STArray r String -> JValue -> ST.ST r Int
emitJsonBuf buf = case _ of
  JNull -> STArray.push "null" buf
  JBool true -> STArray.push "true" buf
  JBool false -> STArray.push "false" buf
  JNum n -> STArray.push (formatNumber n) buf
  JStr s -> STArray.push (escapeJsonString s) buf
  JArr arr -> do
    let len = Array.length arr
    if len == 0 then STArray.push "[]" buf
    else do
      _ <- STArray.push "[" buf
      _ <- emitJsonBuf buf (unsafeIdx arr 0)
      ST.for 1 len \i -> do
        _ <- STArray.push "," buf
        emitJsonBuf buf (unsafeIdx arr i)
      STArray.push "]" buf
  JObj pairs -> do
    let len = Array.length pairs
    if len == 0 then STArray.push "{}" buf
    else do
      let Tuple k0 v0 = unsafeIdx pairs 0
      _ <- STArray.push ("{" <> escapeJsonString k0 <> ":") buf
      _ <- emitJsonBuf buf v0
      ST.for 1 len \i -> do
        let Tuple k v = unsafeIdx pairs i
        _ <- STArray.push ("," <> escapeJsonString k <> ":") buf
        emitJsonBuf buf v
      STArray.push "}" buf

escapeJsonString :: String -> String
escapeJsonString s =
  let
    len = CU.length s
  in
    if not (needsJsonEscapeFast s 0 len) then
      "\"" <> s <> "\""
    else
      ST.run do
        let cps = CP.toCodePointArray s
        let clen = Array.length cps
        out <- STArray.new
        _ <- STArray.push "\"" out
        ST.for 0 clen \i ->
          let
            cp = unsafeIdx cps i
            c = fromEnum cp
            chunk = case c of
              34 -> "\\\""
              92 -> "\\\\"
              8 -> "\\b"
              12 -> "\\f"
              10 -> "\\n"
              13 -> "\\r"
              9 -> "\\t"
              _ | c < 32 -> "\\u00" <> hexByte c
                | otherwise -> CP.singleton cp
          in
            STArray.push chunk out
        _ <- STArray.push "\"" out
        parts <- STArray.unsafeFreeze out
        pure (SC.joinWith "" parts)

needsJsonEscapeFast :: String -> Int -> Int -> Boolean
needsJsonEscapeFast str i len
  | i >= len = false
  | otherwise = case CU.charAt i str of
      Nothing -> false
      Just ch ->
        let c = toCharCode ch
        in if c >= 0x80 then needsJsonEscapeCps (CP.toCodePointArray str) 0
           else if c == 34 || c == 92 || c < 32 then true
           else needsJsonEscapeFast str (i + 1) len

needsJsonEscapeCps :: Array CodePoint -> Int -> Boolean
needsJsonEscapeCps cps i
  | i >= Array.length cps = false
  | otherwise =
      let c = fromEnum (unsafeIdx cps i)
      in if c == 34 || c == 92 || c < 32 then true
         else needsJsonEscapeCps cps (i + 1)

hexByte :: Int -> String
hexByte n = hexDigit (n / 16) <> hexDigit (mod n 16)

hexDigit :: Int -> String
hexDigit d = case d of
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
  15 -> "f"
  _ -> "0"

-- | Pure RFC 8259 JSON parser over Unicode code point integer arrays.
type PRes a = Either String (Tuple a Int)

-- | Fast O(N) string-to-codepoint-Int-array converter.
-- | Scans ASCII inputs directly without allocating an intermediate `Array Char`,
-- | switching to `CP.toCodePointArray` immediately on the first non-ASCII code unit
-- | (>= 0x80) to avoid O(N^2) indexing on UTF-8 backends and decode surrogate pairs accurately.
stringToCodes :: String -> Array Int
stringToCodes input = ST.run do
  let n = CU.length input
  out <- STArray.new
  idxRef <- STRef.new 0
  nonAsciiRef <- STRef.new 0
  ST.while
    ( do
        i <- STRef.read idxRef
        na <- STRef.read nonAsciiRef
        pure (i < n && na == 0)
    )
    ( do
        i <- STRef.read idxRef
        case CU.charAt i input of
          Nothing -> STRef.write 1 nonAsciiRef
          Just ch ->
            let c = toCharCode ch
            in if c < 0x80 then do
                 _ <- STArray.push c out
                 STRef.write (i + 1) idxRef
               else
                 STRef.write 1 nonAsciiRef
    )
  na <- STRef.read nonAsciiRef
  if na == 0 then
    STArray.unsafeFreeze out
  else do
    let cps = CP.toCodePointArray input
    let m = Array.length cps
    out2 <- STArray.new
    ST.for 0 m \i ->
      STArray.push (fromEnum (unsafeIdx cps i)) out2
    STArray.unsafeFreeze out2

parseJson :: String -> Either String JValue
parseJson input =
  let
    codes = stringToCodes input
    len = Array.length codes
    i0 = skipWs codes len 0
  in
    if i0 >= len then Left "Empty JSON input"
    else case parseValue codes len i0 of
      Left err -> Left err
      Right (Tuple val i1) ->
        let
          i2 = skipWs codes len i1
        in
          if i2 < len then Left ("Unexpected trailing JSON content at position " <> show i2)
          else Right val

parseJsonStream :: String -> Either String (Array JValue)
parseJsonStream input =
  let
    codes = stringToCodes input
    len = Array.length codes
  in
    ST.run do
      out <- STArray.new
      posRef <- STRef.new (skipWs codes len 0)
      errRef <- STRef.new (Nothing :: Maybe String)
      doneRef <- STRef.new 0
      ST.while
        ( do
            d <- STRef.read doneRef
            pure (d == 0)
        ) do
        i <- STRef.read posRef
        if i >= len then
          STRef.write 1 doneRef
        else case parseValue codes len i of
          Left err -> do
            _ <- STRef.write (Just err) errRef
            STRef.write 1 doneRef
          Right (Tuple val nextI) -> do
            _ <- STArray.push val out
            STRef.write (skipWs codes len nextI) posRef
      mErr <- STRef.read errRef
      case mErr of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

skipWs :: Array Int -> Int -> Int -> Int
skipWs codes len i
  | i >= len = i
  | otherwise =
      let c = unsafeIdx codes i
      in if c == 32 || c == 9 || c == 10 || c == 13 then skipWs codes len (i + 1)
         else i

codeAt :: Array Int -> Int -> Int -> Int
codeAt codes len i = if i >= 0 && i < len then unsafeIdx codes i else -1

parseValue :: Array Int -> Int -> Int -> PRes JValue
parseValue codes len i0 =
  let
    i = skipWs codes len i0
  in
    if i >= len then Left "Unexpected end of JSON input"
    else case unsafeIdx codes i of
      110 -> parseNull codes len i       -- 'n'
      116 -> parseTrue codes len i       -- 't'
      102 -> parseFalse codes len i      -- 'f'
      34 -> case parseString codes len i of
        Left err -> Left err
        Right (Tuple s nextI) -> Right (Tuple (JStr s) nextI)
      91 -> parseArray codes len i       -- '['
      123 -> parseObject codes len i     -- '{'
      c | c == 45 || (c >= 48 && c <= 57) -> parseNumber codes len i
        | otherwise -> Left ("Unexpected character in JSON at position " <> show i)

parseNull :: Array Int -> Int -> Int -> PRes JValue
parseNull codes len i =
  if i + 4 <= len
    && unsafeIdx codes i == 110
    && unsafeIdx codes (i + 1) == 117
    && unsafeIdx codes (i + 2) == 108
    && unsafeIdx codes (i + 3) == 108
  then Right (Tuple JNull (i + 4))
  else Left ("Invalid token at position " <> show i <> ", expected null")

parseTrue :: Array Int -> Int -> Int -> PRes JValue
parseTrue codes len i =
  if i + 4 <= len
    && unsafeIdx codes i == 116
    && unsafeIdx codes (i + 1) == 114
    && unsafeIdx codes (i + 2) == 117
    && unsafeIdx codes (i + 3) == 101
  then Right (Tuple (JBool true) (i + 4))
  else Left ("Invalid token at position " <> show i <> ", expected true")

parseFalse :: Array Int -> Int -> Int -> PRes JValue
parseFalse codes len i =
  if i + 5 <= len
    && unsafeIdx codes i == 102
    && unsafeIdx codes (i + 1) == 97
    && unsafeIdx codes (i + 2) == 108
    && unsafeIdx codes (i + 3) == 115
    && unsafeIdx codes (i + 4) == 101
  then Right (Tuple (JBool false) (i + 5))
  else Left ("Invalid token at position " <> show i <> ", expected false")

scanFastInt :: Array Int -> Int -> Int -> Int -> Int
scanFastInt codes i end acc
  | i >= end = acc
  | otherwise = scanFastInt codes (i + 1) end (acc * 10 + (unsafeIdx codes i - 48))

scanFastNum :: Array Int -> Int -> Int -> Number -> Number
scanFastNum codes i end acc
  | i >= end = acc
  | otherwise = scanFastNum codes (i + 1) end (acc * 10.0 + Int.toNumber (unsafeIdx codes i - 48))

pow10Exact :: Int -> Number
pow10Exact = case _ of
  0 -> 1.0
  1 -> 10.0
  2 -> 100.0
  3 -> 1000.0
  4 -> 10000.0
  5 -> 100000.0
  6 -> 1000000.0
  7 -> 10000000.0
  8 -> 100000000.0
  9 -> 1000000000.0
  10 -> 10000000000.0
  11 -> 100000000000.0
  12 -> 1000000000000.0
  13 -> 10000000000000.0
  14 -> 100000000000000.0
  15 -> 1000000000000000.0
  _ -> 1.0

parseNumber :: Array Int -> Int -> Int -> PRes JValue
parseNumber codes len start =
  let
    isNeg = unsafeIdx codes start == 45
    i1 = if isNeg then start + 1 else start
  in
    if i1 >= len then Left ("Invalid number at position " <> show start)
    else
      let
        c1 = unsafeIdx codes i1
      in
        if c1 == 48 then
          let
            iAfterInt = i1 + 1
            nextC = codeAt codes len iAfterInt
          in
            if nextC >= 48 && nextC <= 57 then
              Left ("Leading zero in JSON number at position " <> show start)
            else if nextC == 46 then
              tryParseSimpleFrac codes len start i1 iAfterInt 0.0 isNeg
            else if nextC /= 101 && nextC /= 69 then
              Right (Tuple (JNum (if isNeg then -0.0 else 0.0)) iAfterInt)
            else
              parseNumberFracExp codes len start iAfterInt isNeg
        else if c1 >= 49 && c1 <= 57 then
          let
            iAfterInt = scanDigits codes len (i1 + 1)
            nextC = codeAt codes len iAfterInt
            intLen = iAfterInt - i1
          in
            if nextC /= 46 && nextC /= 101 && nextC /= 69 && intLen <= 9 then
              let
                v = scanFastInt codes (i1 + 1) iAfterInt (c1 - 48)
                n = Int.toNumber (if isNeg then negate v else v)
              in
                Right (Tuple (JNum n) iAfterInt)
            else if nextC == 46 && intLen <= 14 then
              let intMant = scanFastNum codes (i1 + 1) iAfterInt (Int.toNumber (c1 - 48))
              in tryParseSimpleFrac codes len start i1 iAfterInt intMant isNeg
            else
              parseNumberFracExp codes len start iAfterInt isNeg
        else
          Left ("Invalid number at position " <> show start)

-- | Clinger exact IEEE-754 fast path for simple decimal floats (<= 15 total digits, no exponent).
tryParseSimpleFrac :: Array Int -> Int -> Int -> Int -> Int -> Number -> Boolean -> PRes JValue
tryParseSimpleFrac codes len start i1 iDot intMant isNeg =
  let
    fStart = iDot + 1
    cF = codeAt codes len fStart
  in
    if cF < 48 || cF > 57 then
      Left ("Expected digit after decimal point at position " <> show fStart)
    else
      let
        fEnd = scanDigits codes len (fStart + 1)
        afterC = codeAt codes len fEnd
        fracLen = fEnd - fStart
        totalDigits = (iDot - i1) + fracLen
      in
        if afterC /= 101 && afterC /= 69 && totalDigits <= 15 && fracLen <= 15 then
          let
            mant = scanFastNum codes fStart fEnd intMant
            absVal = mant / pow10Exact fracLen
            n = if isNeg then negate absVal else absVal
          in
            Right (Tuple (JNum n) fEnd)
        else
          parseNumberFracExp codes len start iDot isNeg

parseNumberFracExp :: Array Int -> Int -> Int -> Int -> Boolean -> PRes JValue
parseNumberFracExp codes len start iAfterInt isNeg =
  case parseFrac codes len iAfterInt of
    Left err -> Left err
    Right iAfterFrac ->
      case parseExp codes len iAfterFrac of
        Left err -> Left err
        Right iEnd ->
          let
            numStr = asciiSliceToString codes start iEnd
          in
            case Number.fromString numStr of
              Just n ->
                let
                  n' = if isNeg && n == 0.0 && not (isNegZero n) then -n else n
                in
                  Right (Tuple (JNum n') iEnd)
              Nothing -> Left ("Failed to parse number '" <> numStr <> "' at position " <> show start)

parseFrac :: Array Int -> Int -> Int -> Either String Int
parseFrac codes len i =
  if codeAt codes len i == 46 then -- '.'
    let
      next = i + 1
      c = codeAt codes len next
    in
      if c >= 48 && c <= 57 then Right (scanDigits codes len (next + 1))
      else Left ("Expected digit after decimal point at position " <> show next)
  else Right i

parseExp :: Array Int -> Int -> Int -> Either String Int
parseExp codes len i =
  let
    c = codeAt codes len i
  in
    if c == 101 || c == 69 then -- 'e' or 'E'
      let
        i1 = i + 1
        cSign = codeAt codes len i1
        i2 = if cSign == 43 || cSign == 45 then i1 + 1 else i1
        cDig = codeAt codes len i2
      in
        if cDig >= 48 && cDig <= 57 then Right (scanDigits codes len (i2 + 1))
        else Left ("Expected digit in exponent at position " <> show i2)
    else Right i

scanDigits :: Array Int -> Int -> Int -> Int
scanDigits codes len i
  | i >= len = i
  | otherwise =
      let c = unsafeIdx codes i
      in if c >= 48 && c <= 57 then scanDigits codes len (i + 1)
         else i

parseString :: Array Int -> Int -> Int -> PRes String
parseString codes len start =
  if codeAt codes len start /= 34 then Left ("Expected '\"' at position " <> show start)
  else scanPlain (start + 1) true
  where
  scanPlain i allAscii
    | i >= len = Left ("Unterminated JSON string starting at position " <> show start)
    | otherwise =
        let c = unsafeIdx codes i
        in if c == 34 then
             let s = if allAscii then asciiSliceToString codes (start + 1) i else codesSliceToString codes (start + 1) i
             in Right (Tuple s (i + 1))
           else if c < 32 then
             Left ("Unescaped control character in JSON string at position " <> show i)
           else if c == 92 then
             parseStringEscaped codes len start i allAscii
           else if c < 128 then
             scanPlain (i + 1) allAscii
           else
             scanPlain (i + 1) false

parseStringEscaped :: Array Int -> Int -> Int -> Int -> Boolean -> PRes String
parseStringEscaped codes len start firstEsc _ = ST.run do
  out <- STArray.new
  ST.for (start + 1) firstEsc \k ->
    STArray.push (unsafeIdx codes k) out
  posRef <- STRef.new (firstEsc + 0)
  errRef <- STRef.new (Nothing :: Maybe String)
  doneRef <- STRef.new 0
  ST.while
    ( do
        d <- STRef.read doneRef
        pure (d == 0)
    ) do
    i <- STRef.read posRef
    if i >= len then do
      _ <- STRef.write (Just ("Unterminated JSON string starting at position " <> show start)) errRef
      STRef.write 1 doneRef
    else do
      let c = unsafeIdx codes i
      if c == 34 then do
        _ <- STRef.write (i + 1) posRef
        STRef.write 1 doneRef
      else if c < 32 then do
        _ <- STRef.write (Just ("Unescaped control character in JSON string at position " <> show i)) errRef
        STRef.write 1 doneRef
      else if c == 92 then
        case parseEscape codes len (i + 1) of
          Left err -> do
            _ <- STRef.write (Just err) errRef
            STRef.write 1 doneRef
          Right (Tuple cpCode nextI) -> do
            _ <- STArray.push cpCode out
            STRef.write nextI posRef
      else do
        _ <- STArray.push c out
        STRef.write (i + 1) posRef
  mErr <- STRef.read errRef
  case mErr of
    Just err -> pure (Left err)
    Nothing -> do
      arr <- STArray.unsafeFreeze out
      endI <- STRef.read posRef
      pure (Right (Tuple (asciiSliceToString arr 0 (Array.length arr)) endI))

parseEscape :: Array Int -> Int -> Int -> PRes Int
parseEscape codes len i =
  if i >= len then Left ("Unterminated escape sequence at position " <> show i)
  else case unsafeIdx codes i of
    34 -> Right (Tuple 34 (i + 1))   -- \"
    92 -> Right (Tuple 92 (i + 1))   -- \\
    47 -> Right (Tuple 47 (i + 1))   -- \/
    98 -> Right (Tuple 8 (i + 1))    -- \b
    102 -> Right (Tuple 12 (i + 1))  -- \f
    110 -> Right (Tuple 10 (i + 1))  -- \n
    114 -> Right (Tuple 13 (i + 1))  -- \r
    116 -> Right (Tuple 9 (i + 1))   -- \t
    117 -> parseUnicodeEscape codes len (i + 1) -- \uXXXX
    _ -> Left ("Invalid JSON escape sequence at position " <> show i)

parseUnicodeEscape :: Array Int -> Int -> Int -> PRes Int
parseUnicodeEscape codes len i =
  case parseHex4 codes len i of
    Left err -> Left err
    Right u1 ->
      let
        nextI = i + 4
      in
        if u1 >= 55296 && u1 <= 56319 then -- High surrogate 0xD800..0xDBFF
          if nextI + 6 <= len && unsafeIdx codes nextI == 92 && unsafeIdx codes (nextI + 1) == 117 then
            case parseHex4 codes len (nextI + 2) of
              Left err -> Left err
              Right u2 ->
                if u2 >= 56320 && u2 <= 57343 then -- Low surrogate 0xDC00..0xDFFF
                  Right (Tuple (65536 + (u1 - 55296) * 1024 + (u2 - 56320)) (nextI + 6))
                else Right (Tuple 65533 nextI) -- replacement char U+FFFD
          else Right (Tuple 65533 nextI)
        else if u1 >= 56320 && u1 <= 57343 then
          Right (Tuple 65533 nextI)
        else
          Right (Tuple u1 nextI)

parseHex4 :: Array Int -> Int -> Int -> Either String Int
parseHex4 codes len i =
  if i + 4 > len then Left ("Incomplete \\uXXXX escape at position " <> show i)
  else do
    d0 <- hexVal (unsafeIdx codes i) i
    d1 <- hexVal (unsafeIdx codes (i + 1)) (i + 1)
    d2 <- hexVal (unsafeIdx codes (i + 2)) (i + 2)
    d3 <- hexVal (unsafeIdx codes (i + 3)) (i + 3)
    Right (d0 * 4096 + d1 * 256 + d2 * 16 + d3)

hexVal :: Int -> Int -> Either String Int
hexVal c pos
  | c >= 48 && c <= 57 = Right (c - 48)
  | c >= 65 && c <= 70 = Right (c - 55)
  | c >= 97 && c <= 102 = Right (c - 87)
  | otherwise = Left ("Invalid hex digit at position " <> show pos)

parseArray :: Array Int -> Int -> Int -> PRes JValue
parseArray codes len start =
  let
    i1 = skipWs codes len (start + 1)
  in
    if i1 >= len then Left ("Unterminated JSON array at position " <> show start)
    else if unsafeIdx codes i1 == 93 then Right (Tuple (JArr []) (i1 + 1))
    else ST.run do
      out <- STArray.new
      posRef <- STRef.new (i1 + 0)
      errRef <- STRef.new (Nothing :: Maybe String)
      doneRef <- STRef.new 0
      ST.while
        ( do
            d <- STRef.read doneRef
            pure (d == 0)
        ) do
        p <- STRef.read posRef
        case parseValue codes len p of
          Left err -> do
            _ <- STRef.write (Just err) errRef
            STRef.write 1 doneRef
          Right (Tuple v nextI) -> do
            _ <- STArray.push v out
            let afterVal = skipWs codes len nextI
            let c = codeAt codes len afterVal
            if c == 44 then -- ','
              STRef.write (skipWs codes len (afterVal + 1)) posRef
            else if c == 93 then do -- ']'
              _ <- STRef.write (afterVal + 1) posRef
              STRef.write 1 doneRef
            else do
              _ <- STRef.write (Just ("Expected ',' or ']' in JSON array at position " <> show afterVal)) errRef
              STRef.write 1 doneRef
      mErr <- STRef.read errRef
      case mErr of
        Just err -> pure (Left err)
        Nothing -> do
          arr <- STArray.unsafeFreeze out
          endI <- STRef.read posRef
          pure (Right (Tuple (JArr arr) endI))

hasDuplicateSmall :: Array (Tuple String JValue) -> Int -> Boolean
hasDuplicateSmall pairs n = go 0
  where
  go i
    | i >= n = false
    | otherwise =
        let Tuple ki _ = unsafeIdx pairs i
        in if scanKey ki (i + 1) then true else go (i + 1)
  scanKey ki j
    | j >= n = false
    | otherwise =
        let Tuple kj _ = unsafeIdx pairs j
        in if kj == ki then true else scanKey ki (j + 1)

parseObject :: Array Int -> Int -> Int -> PRes JValue
parseObject codes len start =
  let
    i1 = skipWs codes len (start + 1)
  in
    if i1 >= len then Left ("Unterminated JSON object at position " <> show start)
    else if unsafeIdx codes i1 == 125 then Right (Tuple (JObj []) (i1 + 1))
    else ST.run do
      out <- STArray.new
      posRef <- STRef.new (i1 + 0)
      errRef <- STRef.new (Nothing :: Maybe String)
      doneRef <- STRef.new 0
      ST.while
        ( do
            d <- STRef.read doneRef
            pure (d == 0)
        ) do
        p <- STRef.read posRef
        let kStart = skipWs codes len p
        case parseString codes len kStart of
          Left err -> do
            _ <- STRef.write (Just err) errRef
            STRef.write 1 doneRef
          Right (Tuple key afterKey) -> do
            let colonPos = skipWs codes len afterKey
            if codeAt codes len colonPos /= 58 then do
              _ <- STRef.write (Just ("Expected ':' after object key at position " <> show colonPos)) errRef
              STRef.write 1 doneRef
            else case parseValue codes len (colonPos + 1) of
              Left err -> do
                _ <- STRef.write (Just err) errRef
                STRef.write 1 doneRef
              Right (Tuple val afterVal) -> do
                _ <- STArray.push (Tuple key val) out
                let nextPos = skipWs codes len afterVal
                let c = codeAt codes len nextPos
                if c == 44 then -- ','
                  STRef.write (nextPos + 1) posRef
                else if c == 125 then do -- '}'
                  _ <- STRef.write (nextPos + 1) posRef
                  STRef.write 1 doneRef
                else do
                  _ <- STRef.write (Just ("Expected ',' or '}' in JSON object at position " <> show nextPos)) errRef
                  STRef.write 1 doneRef
      mErr <- STRef.read errRef
      case mErr of
        Just err -> pure (Left err)
        Nothing -> do
          pairs <- STArray.unsafeFreeze out
          endI <- STRef.read posRef
          let n = Array.length pairs
          let deduped = if n <= 16 && not (hasDuplicateSmall pairs n) then pairs else objFromPairs pairs
          pure (Right (Tuple (JObj deduped) endI))
