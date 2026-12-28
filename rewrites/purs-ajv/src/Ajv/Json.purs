module Ajv.Json
  ( JValue(..)
  , jString
  , jObject
  , computeStrW0
  , packAsciiStringWords
  , packObjectKeys
  , parseJson
  , parseJsonBytes
  , lookupKey
  , hasKey
  , jsonEq
  , jsonHash
  , isJsonInteger
  , toJsonNumber
  , countCodePoints
  , stringifyJson
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int as Int
import Data.Int.Bits ((.|.), (.^.), shl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

-- | JSON DOM value optimized for high-speed JSON Schema validation.
-- |
-- | Design invariants:
-- | - `JInt` holds exact 32-bit signed integers in [-2147483647, 2147483647] (excluding -0.0).
-- | - `JNumber` holds all other IEEE-754 binary64 numbers (fractions, exponents, -0.0, large ints).
-- | - `JString s cpLen` caches the exact Unicode code point count (`cpLen`) computed during parse
-- |   so `minLength`/`maxLength` validation is O(1) across all backends.
-- | - `JObject keys vals` stores keys sorted lexicographically and deduplicated (last-wins, matching
-- |   RFC 8259 / JS `JSON.parse`), enabling O(N+M) sorted-merge object schema validation,
-- |   O(log N) key lookup, and O(N) deep equality.
data JValue
  = JNull
  | JBool Boolean
  | JInt Int
  | JNumber Number
  | JString String Int Int (Array Int)
    -- (str, cpLen, firstCodeUnit, packedAsciiWords [4 bytes/Int, empty if non-ASCII or empty])
  | JArray (Array JValue)
  | JObject (Array String) (Array JValue) (Array Int)
    -- (sortedKeys, sortedVals, packedKeyWords [bijective 4-byte/Int32 encoding, [] if empty or non-ASCII/NUL])

instance showJValue :: Show JValue where
  show = stringifyJson

instance eqJValue :: Eq JValue where
  eq = jsonEq

-- | Compute packed 4-byte non-null ASCII prefix word `w0` for a string:
-- | - If `cpLen >= 1` and the first `min 4 cpLen` code points are in [1, 127]:
-- |   `w0 = b0 | (b1 << 8) | (b2 << 16) | (b3 << 24)` (> 0, bijective for cpLen <= 4!).
-- | - Otherwise (empty, or any of the first 4 code points is 0 or >= 128): `-2`.
computeStrW0 :: String -> Int -> Int
computeStrW0 s cpLen =
  if cpLen <= 0 then -2
  else
    let
      lim = if cpLen < 4 then cpLen else 4
      go i acc
        | i >= lim = acc
        | otherwise =
            case CodeUnits.charAt i s of
              Nothing -> -2
              Just ch ->
                let c = fromEnum ch
                in if c <= 0 || c >= 128 then -2
                   else go (i + 1) (acc .|. (c `shl` (i * 8)))
    in go 0 0

-- | Pack a pure non-null ASCII String into 4-bytes-per-Int32 words (identical to `packAsciiWords`).
-- | Returns [] if empty or if any code point is 0x00 or >= 0x80.
packAsciiStringWords :: String -> Array Int
packAsciiStringWords s =
  let
    cps = CodePoints.toCodePointArray s
    n = Array.length cps
  in if n == 0 then []
     else ST.run do
       out <- STArray.new
       wRef <- STRef.new 0
       shRef <- STRef.new 0
       okRef <- STRef.new true
       iRef <- STRef.new 0
       ST.while
         ( do
             ok <- STRef.read okRef
             i <- STRef.read iRef
             pure (ok && i < n)
         )
         ( do
             i <- STRef.read iRef
             let c = fromEnum (unsafePartial (Array.unsafeIndex cps i))
             if c <= 0 || c >= 128 then
               void (STRef.write false okRef)
             else do
               sh <- STRef.read shRef
               w <- STRef.read wRef
               let w2 = w .|. (c `shl` sh)
               if sh == 24 then do
                 void (STArray.push w2 out)
                 void (STRef.write 0 wRef)
                 void (STRef.write 0 shRef)
               else do
                 void (STRef.write w2 wRef)
                 void (STRef.write (sh + 8) shRef)
               void (STRef.write (i + 1) iRef)
         )
       ok <- STRef.read okRef
       if not ok then pure []
       else do
         sh <- STRef.read shRef
         when (sh > 0) do
           w <- STRef.read wRef
           void (STArray.push w out)
         STArray.unsafeFreeze out

-- | Construct a JString with exact Unicode code point length and packed 4-byte prefix `w0`.
jString :: String -> JValue
jString s =
  let
    cpLen = countCodePoints s
    w0 = computeStrW0 s cpLen
  in JString s cpLen w0 []

-- | Count Unicode code points in a String without allocating an intermediate array.
countCodePoints :: String -> Int
countCodePoints s = CodePoints.countPrefix (\_ -> true) s

-- | Bijective 4-byte-per-Int32 encoding of a sorted non-null ASCII key list.
-- | Layout: [totalByteLen, w0, w1, ...] encoding `k0 ++ [0] ++ k1 ++ [0] ++ ...`.
-- | Returns [] if empty or if any key contains NUL (0x00) or non-ASCII (>= 0x80).
packObjectKeys :: Array String -> Array Int
packObjectKeys ks =
  let n = Array.length ks
  in if n == 0 then []
     else ST.run do
       wordsMut <- STArray.new
       void (STArray.push 0 wordsMut)
       wordRef <- STRef.new 0
       shiftRef <- STRef.new 0
       totalRef <- STRef.new 0
       okRef <- STRef.new true
       iRef <- STRef.new 0
       ST.while
         ( do
             ok <- STRef.read okRef
             i <- STRef.read iRef
             pure (ok && i < n)
         )
         ( do
             i <- STRef.read iRef
             let k = unsafePartial (Array.unsafeIndex ks i)
             let cps = CodePoints.toCodePointArray k
             let kLen = Array.length cps
             jRef <- STRef.new 0
             ST.while
               ( do
                   ok <- STRef.read okRef
                   j <- STRef.read jRef
                   pure (ok && j < kLen)
               )
               ( do
                   j <- STRef.read jRef
                   let c = fromEnum (unsafePartial (Array.unsafeIndex cps j))
                   if c <= 0 || c >= 128 then
                     void (STRef.write false okRef)
                   else do
                     sh <- STRef.read shiftRef
                     w <- STRef.read wordRef
                     let w2 = w .|. (c `shl` sh)
                     if sh == 24 then do
                       void (STArray.push w2 wordsMut)
                       void (STRef.write 0 wordRef)
                       void (STRef.write 0 shiftRef)
                     else do
                       void (STRef.write w2 wordRef)
                       void (STRef.write (sh + 8) shiftRef)
                     tb <- STRef.read totalRef
                     void (STRef.write (tb + 1) totalRef)
                     void (STRef.write (j + 1) jRef)
               )
             okNow <- STRef.read okRef
             if okNow then do
               -- Push 0x00 key boundary byte
               sh <- STRef.read shiftRef
               if sh == 24 then do
                 w <- STRef.read wordRef
                 void (STArray.push w wordsMut)
                 void (STRef.write 0 wordRef)
                 void (STRef.write 0 shiftRef)
               else
                 void (STRef.write (sh + 8) shiftRef)
               tb <- STRef.read totalRef
               void (STRef.write (tb + 1) totalRef)
               void (STRef.write (i + 1) iRef)
             else pure unit
         )
       ok <- STRef.read okRef
       if not ok then pure []
       else do
         sh <- STRef.read shiftRef
         if sh > 0 then do
           w <- STRef.read wordRef
           void (STArray.push w wordsMut)
         else pure unit
         tb <- STRef.read totalRef
         void (STArray.poke 0 tb wordsMut)
         STArray.unsafeFreeze wordsMut

-- | Construct a canonical sorted, last-wins deduplicated JObject from key-value pairs.
jObject :: Array (Tuple String JValue) -> JValue
jObject pairs =
  let n = Array.length pairs
  in if n == 0 then JObject [] [] []
     else if n == 1 then
       let Tuple k v = unsafePartial (Array.unsafeIndex pairs 0)
       in let ks = [k]
          in JObject ks [v] (packObjectKeys ks)
     else ST.run do
       ks <- STArray.new
       vs <- STArray.new
       ST.for 0 n \i -> do
         let Tuple k v = unsafePartial (Array.unsafeIndex pairs i)
         void (STArray.push k ks)
         void (STArray.push v vs)
       finalizeSortedObject ks vs

-- | Binary search for a key in a sorted `Array String`, returning its index or -1.
findKeyIndex :: String -> Array String -> Int
findKeyIndex target keys = go 0 (Array.length keys - 1)
  where
  go lo hi
    | lo > hi = -1
    | otherwise =
        let
          mid = (lo + hi) / 2
          k = unsafePartial (Array.unsafeIndex keys mid)
        in case compare k target of
             EQ -> mid
             LT -> go (mid + 1) hi
             GT -> go lo (mid - 1)

lookupKey :: String -> Array String -> Array JValue -> Maybe JValue
lookupKey target keys vals =
  let idx = findKeyIndex target keys
  in if idx < 0 then Nothing
     else Just (unsafePartial (Array.unsafeIndex vals idx))

hasKey :: String -> Array String -> Boolean
hasKey target keys = findKeyIndex target keys >= 0

-- | JSON Schema integer check: true for JInt, or any finite JNumber with zero fractional part.
isJsonInteger :: JValue -> Boolean
isJsonInteger (JInt _) = true
isJsonInteger (JNumber x) = Number.isFinite x && Number.floor x == x
isJsonInteger _ = false

-- | Convert a numeric JValue to IEEE-754 Number.
toJsonNumber :: JValue -> Maybe Number
toJsonNumber (JInt n) = Just (Int.toNumber n)
toJsonNumber (JNumber x) = Just x
toJsonNumber _ = Nothing

-- | Deep JSON Schema equality (RFC 8259 / JSON Schema Draft-07).
-- | Numbers are equal by mathematical value (1 == 1.0, 0 == -0.0).
-- | Objects are compared in O(N) because keys are canonically sorted and deduplicated.
jsonEq :: JValue -> JValue -> Boolean
jsonEq JNull JNull = true
jsonEq (JBool a) (JBool b) = a == b
jsonEq (JInt a) (JInt b) = a == b
jsonEq (JNumber a) (JNumber b) = a == b
jsonEq (JInt a) (JNumber b) = Int.toNumber a == b
jsonEq (JNumber a) (JInt b) = a == Int.toNumber b
jsonEq (JString a la _ _) (JString b lb _ _) = la == lb && a == b
jsonEq (JArray xs) (JArray ys) =
  let lx = Array.length xs
  in if lx /= Array.length ys then false
     else eqArrayLoop xs ys lx 0
jsonEq (JObject kx vx _) (JObject ky vy _) =
  let lx = Array.length kx
  in if lx /= Array.length ky then false
     else eqObjLoop kx vx ky vy lx 0
jsonEq _ _ = false

eqArrayLoop :: Array JValue -> Array JValue -> Int -> Int -> Boolean
eqArrayLoop xs ys len i
  | i >= len = true
  | otherwise =
      if jsonEq (unsafePartial (Array.unsafeIndex xs i)) (unsafePartial (Array.unsafeIndex ys i)) then
        eqArrayLoop xs ys len (i + 1)
      else false

eqObjLoop :: Array String -> Array JValue -> Array String -> Array JValue -> Int -> Int -> Boolean
eqObjLoop kx vx ky vy len i
  | i >= len = true
  | otherwise =
      if unsafePartial (Array.unsafeIndex kx i) == unsafePartial (Array.unsafeIndex ky i)
           && jsonEq (unsafePartial (Array.unsafeIndex vx i)) (unsafePartial (Array.unsafeIndex vy i)) then
        eqObjLoop kx vx ky vy len (i + 1)
      else false

-- | Fast structural 32-bit hash compatible with `jsonEq` (used by `uniqueItems` and `enum`).
jsonHash :: JValue -> Int
jsonHash JNull = 11
jsonHash (JBool false) = 23
jsonHash (JBool true) = 29
jsonHash (JInt n) = (n * 1103515245) .^. 37
jsonHash (JNumber x) =
  if Number.isFinite x && Number.floor x == x && x >= -2147483647.0 && x <= 2147483647.0 then
    let n = Int.floor x
    in (n * 1103515245) .^. 37
  else
    let scaled = Int.floor (x * 1000.0)
    in (scaled * 1664525) .^. 53
jsonHash (JString s cpLen _ _) = hashString s cpLen
jsonHash (JArray xs) =
  let
    len = Array.length xs
    go i h
      | i >= len = h
      | otherwise =
          let eh = jsonHash (unsafePartial (Array.unsafeIndex xs i))
          in go (i + 1) (((h * 31) + eh) .^. (i * 17))
  in go 0 (71 + len * 13)
jsonHash (JObject ks vs _) =
  let
    len = Array.length ks
    go i h
      | i >= len = h
      | otherwise =
          let
            k = unsafePartial (Array.unsafeIndex ks i)
            v = unsafePartial (Array.unsafeIndex vs i)
            kh = hashString k (CodeUnits.length k)
            vh = jsonHash v
          in go (i + 1) (((h * 31) + kh) .^. (vh * 19))
  in go 0 (97 + len * 29)

hashString :: String -> Int -> Int
hashString s lenHint =
  let
    cuLen = CodeUnits.length s
    c0 = case CodeUnits.charAt 0 s of
      Just c -> fromEnum c
      Nothing -> 0
    cLast = if cuLen > 1 then
      case CodeUnits.charAt (cuLen - 1) s of
        Just c -> fromEnum c
        Nothing -> 0
      else c0
    cMid = if cuLen > 2 then
      case CodeUnits.charAt (cuLen / 2) s of
        Just c -> fromEnum c
        Nothing -> 0
      else c0
  in (((((lenHint * 31) + cuLen) * 31 + c0) * 31 + cMid) * 31 + cLast) .^. 61

-- ============================================================================
-- Stable sort + last-wins deduplication for JObject keys/values
-- ============================================================================

finalizeSortedObject :: forall r. STArray r String -> STArray r JValue -> ST.ST r JValue
finalizeSortedObject ks vs = do
  n <- STArray.length ks
  if n == 0 then
    pure (JObject [] [] [])
  else if n == 1 then do
    fk <- STArray.unsafeFreeze ks
    fv <- STArray.unsafeFreeze vs
    pure (JObject fk fv (packObjectKeys fk))
  else do
    -- Fast check: already strictly sorted (common in generated / canonical JSON).
    strictSorted <- isStrictlySorted ks n
    if strictSorted then do
      fk <- STArray.unsafeFreeze ks
      fv <- STArray.unsafeFreeze vs
      pure (JObject fk fv (packObjectKeys fk))
    else do
      if n <= 24 then
        insertionSortKV ks vs n
      else
        sortLargeKV ks vs n
      dedupLastWins ks vs n

isStrictlySorted :: forall r. STArray r String -> Int -> ST.ST r Boolean
isStrictlySorted ks n = do
  okRef <- STRef.new true
  iRef <- STRef.new 1
  ST.while
    ( do
        ok <- STRef.read okRef
        i <- STRef.read iRef
        pure (ok && i < n)
    )
    ( do
        i <- STRef.read iRef
        prev <- unsafePeek ks (i - 1)
        cur <- unsafePeek ks i
        if prev < cur then
          void (STRef.write (i + 1) iRef)
        else
          void (STRef.write false okRef)
    )
  STRef.read okRef

unsafePeek :: forall r a. STArray r a -> Int -> ST.ST r a
unsafePeek arr idx = do
  m <- STArray.peek idx arr
  pure (unsafePartial (case m of Just x -> x))

-- | Stable in-place insertion sort on parallel key/value arrays.
insertionSortKV :: forall r. STArray r String -> STArray r JValue -> Int -> ST.ST r Unit
insertionSortKV ks vs n = do
  iRef <- STRef.new 1
  ST.while
    (map (\i -> i < n) (STRef.read iRef))
    ( do
        i <- STRef.read iRef
        k <- unsafePeek ks i
        v <- unsafePeek vs i
        jRef <- STRef.new (i - 1)
        ST.while
          ( do
              j <- STRef.read jRef
              if j < 0 then pure false
              else do
                kj <- unsafePeek ks j
                pure (kj > k)
          )
          ( do
              j <- STRef.read jRef
              kj <- unsafePeek ks j
              vj <- unsafePeek vs j
              void (STArray.poke (j + 1) kj ks)
              void (STArray.poke (j + 1) vj vs)
              void (STRef.write (j - 1) jRef)
          )
        jEnd <- STRef.read jRef
        void (STArray.poke (jEnd + 1) k ks)
        void (STArray.poke (jEnd + 1) v vs)
        void (STRef.write (i + 1) iRef)
    )

-- | Stable O(N log N) sort for large objects (n > 24) using Data.Array.sortBy.
sortLargeKV :: forall r. STArray r String -> STArray r JValue -> Int -> ST.ST r Unit
sortLargeKV ks vs n = do
  pairs <- STArray.new
  ST.for 0 n \i -> do
    k <- unsafePeek ks i
    v <- unsafePeek vs i
    void (STArray.push (Tuple k v) pairs)
  frozen <- STArray.unsafeFreeze pairs
  let sorted = Array.sortBy (\(Tuple k1 _) (Tuple k2 _) -> compare k1 k2) frozen
  ST.for 0 n \i -> do
    let Tuple k v = unsafePartial (Array.unsafeIndex sorted i)
    void (STArray.poke i k ks)
    void (STArray.poke i v vs)

-- | Deduplicate stably-sorted keys keeping the LAST value for duplicate keys.
dedupLastWins :: forall r. STArray r String -> STArray r JValue -> Int -> ST.ST r JValue
dedupLastWins ks vs n = do
  hasDupRef <- STRef.new false
  iRef <- STRef.new 1
  ST.while
    ( do
        d <- STRef.read hasDupRef
        i <- STRef.read iRef
        pure (not d && i < n)
    )
    ( do
        i <- STRef.read iRef
        prev <- unsafePeek ks (i - 1)
        cur <- unsafePeek ks i
        if prev == cur then
          void (STRef.write true hasDupRef)
        else
          void (STRef.write (i + 1) iRef)
    )
  hasDup <- STRef.read hasDupRef
  if not hasDup then do
    fk <- STArray.unsafeFreeze ks
    fv <- STArray.unsafeFreeze vs
    pure (JObject fk fv (packObjectKeys fk))
  else do
    outK <- STArray.new
    outV <- STArray.new
    k0 <- unsafePeek ks 0
    v0 <- unsafePeek vs 0
    void (STArray.push k0 outK)
    void (STArray.push v0 outV)
    lastIdxRef <- STRef.new 0
    ST.for 1 n \i -> do
      curK <- unsafePeek ks i
      curV <- unsafePeek vs i
      lastIdx <- STRef.read lastIdxRef
      prevK <- unsafePeek outK lastIdx
      if curK == prevK then
        void (STArray.poke lastIdx curV outV)
      else do
        void (STArray.push curK outK)
        void (STArray.push curV outV)
        void (STRef.write (lastIdx + 1) lastIdxRef)
    fk <- STArray.unsafeFreeze outK
    fv <- STArray.unsafeFreeze outV
    pure (JObject fk fv (packObjectKeys fk))

-- ============================================================================
-- Strict RFC 8259 UTF-8 Byte Parser + String Parser
-- ============================================================================

data ContainerFrame r
  = FArray (STArray r JValue)
  | FObject (STArray r String) (STArray r JValue) (STRef.STRef r String)

data StrRes
  = StrOk String Int Int (Array Int) Int -- (str, cpLen, c0, packedAsciiWords, nextPos)
  | StrErr String

data NumRes
  = NumOk JValue Int
  | NumErr String

unsafeByteAt :: Array Int -> Int -> Int
unsafeByteAt arr idx = unsafePartial (Array.unsafeIndex arr idx)

unsafeCpAt :: Array CodePoint -> Int -> Int
unsafeCpAt arr idx = fromEnum (unsafePartial (Array.unsafeIndex arr idx))

codePointFromInt :: Int -> CodePoint
codePointFromInt n = fromMaybe (CodePoints.codePointFromChar '?') (toEnum n)

hexNibble :: Int -> Int
hexNibble c
  | c >= 0x30 && c <= 0x39 = c - 0x30
  | c >= 0x61 && c <= 0x66 = c - 0x57
  | c >= 0x41 && c <= 0x46 = c - 0x37
  | otherwise = -1

isHighSurrogate :: Int -> Boolean
isHighSurrogate c = c >= 0xD800 && c <= 0xDBFF

isLowSurrogate :: Int -> Boolean
isLowSurrogate c = c >= 0xDC00 && c <= 0xDFFF

isSurrogate :: Int -> Boolean
isSurrogate c = c >= 0xD800 && c <= 0xDFFF

combineSurrogates :: Int -> Int -> Int
combineSurrogates hi lo = 0x10000 + ((hi - 0xD800) * 1024) + (lo - 0xDC00)

pow10 :: Int -> Number
pow10 = case _ of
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
  16 -> 10000000000000000.0
  17 -> 100000000000000000.0
  18 -> 1000000000000000000.0
  19 -> 10000000000000000000.0
  20 -> 100000000000000000000.0
  21 -> 1000000000000000000000.0
  22 -> 10000000000000000000000.0
  _ -> 1.0

maxSafeIntDiv10 :: Int
maxSafeIntDiv10 = 214748364

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

isExpChar :: Int -> Boolean
isExpChar c = c == 0x65 || c == 0x45

asciiBytesToString :: Array Int -> Int -> Int -> String
asciiBytesToString bytes start end
  | start >= end = ""
  | otherwise = ST.run do
      arr <- STArray.new
      ST.for start end \i ->
        void (STArray.push (codePointFromInt (unsafeByteAt bytes i)) arr)
      frozen <- STArray.unsafeFreeze arr
      pure (CodePoints.fromCodePointArray frozen)

parseNumberFromInts :: Array Int -> Int -> Int -> NumRes
parseNumberFromInts bytes len start =
  let
    neg = start < len && unsafeByteAt bytes start == 0x2D
    p0 = if neg then start + 1 else start
  in if p0 >= len then NumErr ("Invalid number at " <> show start)
     else
       let d0 = unsafeByteAt bytes p0
       in if not (isDigit d0) then NumErr ("Invalid number at " <> show p0)
          else if d0 == 0x30 then
            let p1 = p0 + 1
            in if p1 < len then
                 let b1 = unsafeByteAt bytes p1
                 in if isDigit b1 then
                      NumErr ("Leading zero at " <> show p1)
                    else if b1 == 0x2E || isExpChar b1 then
                      parseFloatTail bytes len start neg p1 0 0 0 false
                    else
                      NumOk (if neg then JNumber (-0.0) else JInt 0) p1
               else
                 NumOk (if neg then JNumber (-0.0) else JInt 0) p1
          else
            scanIntDigits bytes len start neg (p0 + 1) (d0 - 0x30) 1 true

scanIntDigits :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Boolean -> NumRes
scanIntDigits bytes len start neg pos acc digits fits32
  | pos >= len = finishInt bytes start pos neg acc fits32
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if isDigit b then
           let
             d = b - 0x30
             nextFits =
               if fits32 then
                 if digits < 9 then true
                 else if digits == 9 then acc < maxSafeIntDiv10 || (acc == maxSafeIntDiv10 && d <= 7)
                 else false
               else false
             nextAcc = if nextFits then acc * 10 + d else acc
           in scanIntDigits bytes len start neg (pos + 1) nextAcc (digits + 1) nextFits
         else if b == 0x2E || isExpChar b then
           parseFloatTail bytes len start neg pos (if digits <= 9 then acc else 0) 0 digits (digits <= 9)
         else
           finishInt bytes start pos neg acc fits32

finishInt :: Array Int -> Int -> Int -> Boolean -> Int -> Boolean -> NumRes
finishInt bytes start end neg acc fits32
  | fits32 = NumOk (JInt (if neg then negate acc else acc)) end
  | otherwise =
      let s = asciiBytesToString bytes start end
      in case Number.fromString s of
           Just v | Number.isFinite v -> NumOk (JNumber v) end
           _ -> NumErr ("Number overflow at " <> show start)

parseFloatTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> NumRes
parseFloatTail bytes len start neg pos intAcc fracDigits sigDigits fastEligible =
  let
    pAfterFrac =
      if pos < len && unsafeByteAt bytes pos == 0x2E then
        let fStart = pos + 1
        in if fStart >= len || not (isDigit (unsafeByteAt bytes fStart)) then -1
           else scanDigitsEnd bytes len (fStart + 1)
      else pos
  in if pAfterFrac < 0 then
       NumErr ("Invalid fraction at " <> show pos)
     else
       let
         hasFrac = pAfterFrac > pos
         fLen = if hasFrac then pAfterFrac - (pos + 1) else 0
         hasExp = if pAfterFrac < len then isExpChar (unsafeByteAt bytes pAfterFrac) else false
       in if not hasExp && fastEligible && hasFrac && sigDigits + fLen <= 9 then
            -- Fast exact Clinger path for small decimals (e.g. 19.99, 0.05, 123.45).
            let
              mant = accumFracDigits bytes (pos + 1) pAfterFrac intAcc
              val = Int.toNumber mant / pow10 fLen
              signed = if neg then (if val == 0.0 then -0.0 else negate val) else val
            in NumOk (JNumber signed) pAfterFrac
          else
            let
              pEnd =
                if hasExp then
                  let
                    e1 = pAfterFrac + 1
                    e2 =
                      if e1 < len then
                        let eb = unsafeByteAt bytes e1
                        in if eb == 0x2D || eb == 0x2B then e1 + 1 else e1
                      else e1
                  in if e2 >= len then -1
                     else if not (isDigit (unsafeByteAt bytes e2)) then -1
                     else scanDigitsEnd bytes len (e2 + 1)
                else pAfterFrac
            in if pEnd < 0 then
                 NumErr ("Invalid exponent at " <> show pAfterFrac)
               else
                 let s = asciiBytesToString bytes start pEnd
                 in case Number.fromString s of
                      Just v | Number.isFinite v ->
                        let vFix = if v == 0.0 && neg then -0.0 else v
                        in NumOk (JNumber vFix) pEnd
                      Nothing ->
                        -- Subnormal underflow to 0.0 on Go strconv.ParseFloat
                        if hasExp && pAfterFrac + 1 < len && unsafeByteAt bytes (pAfterFrac + 1) == 0x2D then
                          NumOk (JNumber (if neg then -0.0 else 0.0)) pEnd
                        else
                          NumErr ("Number overflow at " <> show start)
                      _ -> NumErr ("Number overflow at " <> show start)

scanDigitsEnd :: Array Int -> Int -> Int -> Int
scanDigitsEnd bytes len pos
  | pos >= len = pos
  | isDigit (unsafeByteAt bytes pos) = scanDigitsEnd bytes len (pos + 1)
  | otherwise = pos

accumFracDigits :: Array Int -> Int -> Int -> Int -> Int
accumFracDigits bytes pos end acc
  | pos >= end = acc
  | otherwise = accumFracDigits bytes (pos + 1) end (acc * 10 + (unsafeByteAt bytes pos - 0x30))

-- ============================================================================
-- UTF-8 Byte-Array JSON Parser (fast path for files)
-- ============================================================================

skipWsBytes :: Array Int -> Int -> Int -> Int
skipWsBytes bytes len pos
  | pos >= len = pos
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b > 0x20 then pos
         else if b == 0x20 || b == 0x0A || b == 0x0D || b == 0x09 then
           skipWsBytes bytes len (pos + 1)
         else pos

scanPlainAsciiEnd :: Array Int -> Int -> Int -> Int
scanPlainAsciiEnd bytes len pos
  | pos >= len = -1
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b == 0x22 then pos
         else if b < 0x20 || b == 0x5C || b >= 0x80 then negate (pos + 2)
         else scanPlainAsciiEnd bytes len (pos + 1)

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

-- | Pack validated ASCII bytes [start, end) into 4 bytes per positive 32-bit Int.
-- | Produces a true unboxed Int32Array in purust and []int64 in gopurs (1 byte/char!).
packAsciiWords :: Array Int -> Int -> Int -> Array Int
packAsciiWords bytes start end =
  let sLen = end - start
  in if sLen <= 0 then []
     else ST.run do
       out <- STArray.new
       pRef <- STRef.new start
       ST.while
         (map (\p -> p + 4 <= end) (STRef.read pRef))
         ( do
             p <- STRef.read pRef
             let
               w =
                 unsafeByteAt bytes p
                   .|. (unsafeByteAt bytes (p + 1) `shl` 8)
                   .|. (unsafeByteAt bytes (p + 2) `shl` 16)
                   .|. (unsafeByteAt bytes (p + 3) `shl` 24)
             void (STArray.push w out)
             void (STRef.write (p + 4) pRef)
         )
       p <- STRef.read pRef
       let rem = end - p
       if rem == 1 then
         void (STArray.push (unsafeByteAt bytes p) out)
       else if rem == 2 then
         void (STArray.push (unsafeByteAt bytes p .|. (unsafeByteAt bytes (p + 1) `shl` 8)) out)
       else if rem == 3 then
         void (STArray.push (unsafeByteAt bytes p .|. (unsafeByteAt bytes (p + 1) `shl` 8) .|. (unsafeByteAt bytes (p + 2) `shl` 16)) out)
       else pure unit
       STArray.unsafeFreeze out

decodeStringBytes :: Boolean -> Array Int -> Int -> Int -> StrRes
decodeStringBytes packWords bytes len quotePos =
  let
    start = quotePos + 1
    fast = scanPlainAsciiEnd bytes len start
  in if fast >= 0 then
       let
         sLen = fast - start
         pw = if packWords && sLen > 0 then packAsciiWords bytes start fast else []
         w0 =
           if sLen <= 0 then -2
           else if Array.length pw > 0 then unsafePartial (Array.unsafeIndex pw 0)
           else
             let
               b0 = unsafeByteAt bytes start
               w1 = if sLen >= 2 then b0 .|. (unsafeByteAt bytes (start + 1) `shl` 8) else b0
               w2 = if sLen >= 3 then w1 .|. (unsafeByteAt bytes (start + 2) `shl` 16) else w1
             in if sLen >= 4 then w2 .|. (unsafeByteAt bytes (start + 3) `shl` 24) else w2
       in StrOk (asciiBytesToString bytes start fast) sLen w0 pw (fast + 1)
     else if fast == -1 then
       StrErr "Unexpected EOF in string"
     else
       decodeStringBytesSlow bytes len start ((negate fast) - 2)

decodeStringBytesSlow :: Array Int -> Int -> Int -> Int -> StrRes
decodeStringBytesSlow bytes len start slowStart = ST.run do
  cps <- STArray.new
  ST.for start slowStart \i ->
    void (STArray.push (codePointFromInt (unsafeByteAt bytes i)) cps)
  posRef <- STRef.new slowStart
  doneRef <- STRef.new false
  errRef <- STRef.new (Nothing :: Maybe String)
  ST.while
    ( do
        d <- STRef.read doneRef
        e <- STRef.read errRef
        pure (not d && e == Nothing)
    )
    ( do
        p <- STRef.read posRef
        if p >= len then
          void (STRef.write (Just "Unexpected EOF in string") errRef)
        else do
          let b0 = unsafeByteAt bytes p
          if b0 == 0x22 then do
            void (STRef.write (p + 1) posRef)
            void (STRef.write true doneRef)
          else if b0 < 0x20 then
            void (STRef.write (Just ("Unescaped control char at " <> show p)) errRef)
          else if b0 == 0x5C then do
            let p1 = p + 1
            if p1 >= len then
              void (STRef.write (Just "Unexpected EOF in escape") errRef)
            else do
              let esc = unsafeByteAt bytes p1
              case esc of
                0x22 -> pushCp cps posRef 0x22 (p1 + 1)
                0x5C -> pushCp cps posRef 0x5C (p1 + 1)
                0x2F -> pushCp cps posRef 0x2F (p1 + 1)
                0x62 -> pushCp cps posRef 0x08 (p1 + 1)
                0x66 -> pushCp cps posRef 0x0C (p1 + 1)
                0x6E -> pushCp cps posRef 0x0A (p1 + 1)
                0x72 -> pushCp cps posRef 0x0D (p1 + 1)
                0x74 -> pushCp cps posRef 0x09 (p1 + 1)
                0x75 -> do
                  let hexPos = p1 + 1
                  let u1 = parseHex4Bytes bytes len hexPos
                  if u1 < 0 then
                    void (STRef.write (Just ("Invalid unicode escape at " <> show hexPos)) errRef)
                  else if isHighSurrogate u1 then do
                    let nextEsc = hexPos + 4
                    if nextEsc + 6 <= len
                         && unsafeByteAt bytes nextEsc == 0x5C
                         && unsafeByteAt bytes (nextEsc + 1) == 0x75 then do
                      let u2 = parseHex4Bytes bytes len (nextEsc + 2)
                      if u2 < 0 then
                        void (STRef.write (Just "Invalid surrogate escape") errRef)
                      else if isLowSurrogate u2 then
                        pushCp cps posRef (combineSurrogates u1 u2) (nextEsc + 6)
                      else
                        void (STRef.write (Just "Lone high surrogate") errRef)
                    else
                      void (STRef.write (Just "Lone high surrogate") errRef)
                  else if isLowSurrogate u1 then
                    void (STRef.write (Just "Lone low surrogate") errRef)
                  else
                    pushCp cps posRef u1 (hexPos + 4)
                _ -> void (STRef.write (Just ("Invalid escape at " <> show p1)) errRef)
          else if b0 < 0x80 then
            pushCp cps posRef b0 (p + 1)
          else if b0 < 0xC2 then
            void (STRef.write (Just "Invalid UTF-8 byte") errRef)
          else if b0 < 0xE0 then
            if p + 1 >= len then void (STRef.write (Just "Truncated UTF-8") errRef)
            else
              let b1 = unsafeByteAt bytes (p + 1)
              in if b1 >= 0x80 && b1 <= 0xBF then
                   pushCp cps posRef (((b0 - 0xC0) * 64) + (b1 - 0x80)) (p + 2)
                 else void (STRef.write (Just "Invalid UTF-8") errRef)
          else if b0 < 0xF0 then
            if p + 2 >= len then void (STRef.write (Just "Truncated UTF-8") errRef)
            else
              let
                b1 = unsafeByteAt bytes (p + 1)
                b2 = unsafeByteAt bytes (p + 2)
                b1Ok =
                  if b0 == 0xE0 then b1 >= 0xA0 && b1 <= 0xBF
                  else if b0 == 0xED then b1 >= 0x80 && b1 <= 0x9F
                  else b1 >= 0x80 && b1 <= 0xBF
              in if b1Ok && b2 >= 0x80 && b2 <= 0xBF then
                   pushCp cps posRef (((b0 - 0xE0) * 4096) + ((b1 - 0x80) * 64) + (b2 - 0x80)) (p + 3)
                 else void (STRef.write (Just "Invalid UTF-8") errRef)
          else if b0 <= 0xF4 then
            if p + 3 >= len then void (STRef.write (Just "Truncated UTF-8") errRef)
            else
              let
                b1 = unsafeByteAt bytes (p + 1)
                b2 = unsafeByteAt bytes (p + 2)
                b3 = unsafeByteAt bytes (p + 3)
                b1Ok =
                  if b0 == 0xF0 then b1 >= 0x90 && b1 <= 0xBF
                  else if b0 == 0xF4 then b1 >= 0x80 && b1 <= 0x8F
                  else b1 >= 0x80 && b1 <= 0xBF
              in if b1Ok && b2 >= 0x80 && b2 <= 0xBF && b3 >= 0x80 && b3 <= 0xBF then
                   pushCp cps posRef
                     ( ((b0 - 0xF0) * 262144)
                         + ((b1 - 0x80) * 4096)
                         + ((b2 - 0x80) * 64)
                         + (b3 - 0x80)
                     )
                     (p + 4)
                 else void (STRef.write (Just "Invalid UTF-8") errRef)
          else
            void (STRef.write (Just "Invalid UTF-8") errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (StrErr e)
    Nothing -> do
      endPos <- STRef.read posRef
      frozen <- STArray.unsafeFreeze cps
      let s = CodePoints.fromCodePointArray frozen
      let cpLen = Array.length frozen
      let w0 = computeStrW0 s cpLen
      pure (StrOk s cpLen w0 [] endPos)
  where
  pushCp :: forall r. STArray r CodePoint -> STRef.STRef r Int -> Int -> Int -> ST.ST r Unit
  pushCp arr pRef cp nextPos = do
    void (STArray.push (codePointFromInt cp) arr)
    void (STRef.write nextPos pRef)

parseJsonBytes :: Array Int -> Either String JValue
parseJsonBytes bytes = ST.run do
  let len = Array.length bytes
  posRef <- STRef.new (skipWsBytes bytes len 0)
  phaseRef <- STRef.new 0
  valRef <- STRef.new JNull
  errRef <- STRef.new (Nothing :: Maybe String)
  stack <- STArray.new

  ST.while
    ( do
        ph <- STRef.read phaseRef
        e <- STRef.read errRef
        pure (ph /= 2 && e == Nothing)
    )
    ( do
        ph <- STRef.read phaseRef
        if ph == 0 then do
          p0 <- STRef.read posRef
          let p = skipWsBytes bytes len p0
          if p >= len then
            void (STRef.write (Just "Unexpected EOF") errRef)
          else do
            let c = unsafeByteAt bytes p
            if c == 0x22 then
              case decodeStringBytes true bytes len p of
                StrOk s cpLen c0 pw nextPos -> do
                  void (STRef.write (JString s cpLen c0 pw) valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                StrErr msg -> void (STRef.write (Just msg) errRef)
            else if c == 0x7B then do
              let p1 = skipWsBytes bytes len (p + 1)
              if p1 < len && unsafeByteAt bytes p1 == 0x7D then do
                void (STRef.write (JObject [] [] []) valRef)
                void (STRef.write (p1 + 1) posRef)
                void (STRef.write 1 phaseRef)
              else if p1 >= len then
                void (STRef.write (Just "Unexpected EOF in object") errRef)
              else if unsafeByteAt bytes p1 /= 0x22 then
                void (STRef.write (Just ("Expected object key at " <> show p1)) errRef)
              else
                case decodeStringBytes false bytes len p1 of
                  StrErr msg -> void (STRef.write (Just msg) errRef)
                  StrOk key _ _ _ afterKey -> do
                    let pCol = skipWsBytes bytes len afterKey
                    if pCol >= len || unsafeByteAt bytes pCol /= 0x3A then
                      void (STRef.write (Just ("Expected ':' at " <> show pCol)) errRef)
                    else do
                      ks <- STArray.new
                      vs <- STArray.new
                      kRef <- STRef.new key
                      void (STArray.push (FObject ks vs kRef) stack)
                      void (STRef.write (pCol + 1) posRef)
            else if c == 0x5B then do
              let p1 = skipWsBytes bytes len (p + 1)
              if p1 < len && unsafeByteAt bytes p1 == 0x5D then do
                void (STRef.write (JArray []) valRef)
                void (STRef.write (p1 + 1) posRef)
                void (STRef.write 1 phaseRef)
              else do
                elems <- STArray.new
                void (STArray.push (FArray elems) stack)
                void (STRef.write p1 posRef)
            else if c == 0x74 then
              if p + 4 <= len
                   && unsafeByteAt bytes (p + 1) == 0x72
                   && unsafeByteAt bytes (p + 2) == 0x75
                   && unsafeByteAt bytes (p + 3) == 0x65 then do
                void (STRef.write (JBool true) valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else void (STRef.write (Just ("Invalid literal at " <> show p)) errRef)
            else if c == 0x66 then
              if p + 5 <= len
                   && unsafeByteAt bytes (p + 1) == 0x61
                   && unsafeByteAt bytes (p + 2) == 0x6C
                   && unsafeByteAt bytes (p + 3) == 0x73
                   && unsafeByteAt bytes (p + 4) == 0x65 then do
                void (STRef.write (JBool false) valRef)
                void (STRef.write (p + 5) posRef)
                void (STRef.write 1 phaseRef)
              else void (STRef.write (Just ("Invalid literal at " <> show p)) errRef)
            else if c == 0x6E then
              if p + 4 <= len
                   && unsafeByteAt bytes (p + 1) == 0x75
                   && unsafeByteAt bytes (p + 2) == 0x6C
                   && unsafeByteAt bytes (p + 3) == 0x6C then do
                void (STRef.write JNull valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else void (STRef.write (Just ("Invalid literal at " <> show p)) errRef)
            else if c == 0x2D || isDigit c then
              case parseNumberFromInts bytes len p of
                NumOk jv nextPos -> do
                  void (STRef.write jv valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumErr msg -> void (STRef.write (Just msg) errRef)
            else
              void (STRef.write (Just ("Unexpected byte " <> show c <> " at " <> show p)) errRef)
        else do
          -- phase 1: attach completed value to top container frame
          sLen <- STArray.length stack
          if sLen == 0 then do
            p0 <- STRef.read posRef
            let pEnd = skipWsBytes bytes len p0
            if pEnd /= len then
              void (STRef.write (Just ("Trailing garbage at " <> show pEnd)) errRef)
            else
              void (STRef.write 2 phaseRef)
          else do
            v <- STRef.read valRef
            top <- unsafePeek stack (sLen - 1)
            case top of
              FArray elems -> do
                void (STArray.push v elems)
                p0 <- STRef.read posRef
                let p = skipWsBytes bytes len p0
                if p >= len then
                  void (STRef.write (Just "Unexpected EOF in array") errRef)
                else do
                  let b = unsafeByteAt bytes p
                  if b == 0x2C then do
                    void (STRef.write (p + 1) posRef)
                    void (STRef.write 0 phaseRef)
                  else if b == 0x5D then do
                    void (STArray.pop stack)
                    frozen <- STArray.unsafeFreeze elems
                    void (STRef.write (JArray frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just ("Expected ',' or ']' at " <> show p)) errRef)
              FObject ks vs kRef -> do
                curK <- STRef.read kRef
                void (STArray.push curK ks)
                void (STArray.push v vs)
                p0 <- STRef.read posRef
                let p = skipWsBytes bytes len p0
                if p >= len then
                  void (STRef.write (Just "Unexpected EOF in object") errRef)
                else do
                  let b = unsafeByteAt bytes p
                  if b == 0x2C then do
                    let pk = skipWsBytes bytes len (p + 1)
                    if pk >= len || unsafeByteAt bytes pk /= 0x22 then
                      void (STRef.write (Just ("Expected object key at " <> show pk)) errRef)
                    else
                      case decodeStringBytes false bytes len pk of
                        StrErr msg -> void (STRef.write (Just msg) errRef)
                        StrOk nextK _ _ _ afterK -> do
                          let pCol = skipWsBytes bytes len afterK
                          if pCol >= len || unsafeByteAt bytes pCol /= 0x3A then
                            void (STRef.write (Just ("Expected ':' at " <> show pCol)) errRef)
                          else do
                            void (STRef.write nextK kRef)
                            void (STRef.write (pCol + 1) posRef)
                            void (STRef.write 0 phaseRef)
                  else if b == 0x7D then do
                    void (STArray.pop stack)
                    obj <- finalizeSortedObject ks vs
                    void (STRef.write obj valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just ("Expected ',' or '}' at " <> show p)) errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> map Right (STRef.read valRef)

-- ============================================================================
-- String JSON Parser (converts to UTF-8 ints once and delegates cleanly)
-- ============================================================================

parseJson :: String -> Either String JValue
parseJson str =
  let cps = CodePoints.toCodePointArray str
  in parseJsonCodePoints str cps

isAllAsciiCps :: Array CodePoint -> Int -> Int -> Boolean
isAllAsciiCps cps len i
  | i >= len = true
  | unsafeCpAt cps i >= 0x80 = false
  | otherwise = isAllAsciiCps cps len (i + 1)

skipWsCps :: Array CodePoint -> Int -> Int -> Int
skipWsCps cps len pos
  | pos >= len = pos
  | otherwise =
      let c = unsafeCpAt cps pos
      in if c > 0x20 then pos
         else if c == 0x20 || c == 0x0A || c == 0x0D || c == 0x09 then
           skipWsCps cps len (pos + 1)
         else pos

scanPlainCpsEnd :: Array CodePoint -> Int -> Int -> Int
scanPlainCpsEnd cps len pos
  | pos >= len = -1
  | otherwise =
      let c = unsafeCpAt cps pos
      in if c == 0x22 then pos
         else if c < 0x20 || c == 0x5C || isSurrogate c then negate (pos + 2)
         else scanPlainCpsEnd cps len (pos + 1)

parseHex4Cps :: Array CodePoint -> Int -> Int -> Int
parseHex4Cps cps len pos
  | pos + 4 > len = -1
  | otherwise =
      let
        h0 = hexNibble (unsafeCpAt cps pos)
        h1 = hexNibble (unsafeCpAt cps (pos + 1))
        h2 = hexNibble (unsafeCpAt cps (pos + 2))
        h3 = hexNibble (unsafeCpAt cps (pos + 3))
      in if h0 < 0 || h1 < 0 || h2 < 0 || h3 < 0 then -1
         else (h0 * 4096) + (h1 * 256) + (h2 * 16) + h3

decodeStringCps :: String -> Boolean -> Array CodePoint -> Int -> Int -> StrRes
decodeStringCps rawStr allAscii cps len quotePos =
  let
    start = quotePos + 1
    fast = scanPlainCpsEnd cps len start
  in if fast >= 0 then
       let
         s =
           if start == fast then ""
           else if allAscii then CodeUnits.slice start fast rawStr
           else CodePoints.fromCodePointArray (Array.slice start fast cps)
         cpLen = fast - start
         w0 = computeStrW0 s cpLen
       in StrOk s cpLen w0 [] (fast + 1)
     else if fast == -1 then
       StrErr "Unexpected EOF in string"
     else
       decodeStringCpsSlow cps len start ((negate fast) - 2)

decodeStringCpsSlow :: Array CodePoint -> Int -> Int -> Int -> StrRes
decodeStringCpsSlow cps len start slowStart = ST.run do
  out <- STArray.new
  ST.for start slowStart \i ->
    void (STArray.push (unsafePartial (Array.unsafeIndex cps i)) out)
  posRef <- STRef.new slowStart
  doneRef <- STRef.new false
  errRef <- STRef.new (Nothing :: Maybe String)
  ST.while
    ( do
        d <- STRef.read doneRef
        e <- STRef.read errRef
        pure (not d && e == Nothing)
    )
    ( do
        p <- STRef.read posRef
        if p >= len then
          void (STRef.write (Just "Unexpected EOF in string") errRef)
        else do
          let c = unsafeCpAt cps p
          if c == 0x22 then do
            void (STRef.write (p + 1) posRef)
            void (STRef.write true doneRef)
          else if c < 0x20 then
            void (STRef.write (Just "Unescaped control char") errRef)
          else if isSurrogate c then
            void (STRef.write (Just "Lone surrogate") errRef)
          else if c == 0x5C then do
            let p1 = p + 1
            if p1 >= len then
              void (STRef.write (Just "Unexpected EOF in escape") errRef)
            else do
              let esc = unsafeCpAt cps p1
              case esc of
                0x22 -> pushCp out posRef 0x22 (p1 + 1)
                0x5C -> pushCp out posRef 0x5C (p1 + 1)
                0x2F -> pushCp out posRef 0x2F (p1 + 1)
                0x62 -> pushCp out posRef 0x08 (p1 + 1)
                0x66 -> pushCp out posRef 0x0C (p1 + 1)
                0x6E -> pushCp out posRef 0x0A (p1 + 1)
                0x72 -> pushCp out posRef 0x0D (p1 + 1)
                0x74 -> pushCp out posRef 0x09 (p1 + 1)
                0x75 -> do
                  let hexPos = p1 + 1
                  let u1 = parseHex4Cps cps len hexPos
                  if u1 < 0 then
                    void (STRef.write (Just "Invalid unicode escape") errRef)
                  else if isHighSurrogate u1 then do
                    let nextEsc = hexPos + 4
                    if nextEsc + 6 <= len
                         && unsafeCpAt cps nextEsc == 0x5C
                         && unsafeCpAt cps (nextEsc + 1) == 0x75 then do
                      let u2 = parseHex4Cps cps len (nextEsc + 2)
                      if u2 < 0 then
                        void (STRef.write (Just "Invalid surrogate escape") errRef)
                      else if isLowSurrogate u2 then
                        pushCp out posRef (combineSurrogates u1 u2) (nextEsc + 6)
                      else
                        void (STRef.write (Just "Lone surrogate") errRef)
                    else
                      void (STRef.write (Just "Lone surrogate") errRef)
                  else if isLowSurrogate u1 then
                    void (STRef.write (Just "Lone surrogate") errRef)
                  else
                    pushCp out posRef u1 (hexPos + 4)
                _ -> void (STRef.write (Just "Invalid escape") errRef)
          else do
            void (STArray.push (unsafePartial (Array.unsafeIndex cps p)) out)
            void (STRef.write (p + 1) posRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (StrErr e)
    Nothing -> do
      endPos <- STRef.read posRef
      frozen <- STArray.unsafeFreeze out
      let s = CodePoints.fromCodePointArray frozen
      let cpLen = Array.length frozen
      let w0 = computeStrW0 s cpLen
      pure (StrOk s cpLen w0 [] endPos)
  where
  pushCp :: forall r. STArray r CodePoint -> STRef.STRef r Int -> Int -> Int -> ST.ST r Unit
  pushCp arr pRef cp nextPos = do
    void (STArray.push (codePointFromInt cp) arr)
    void (STRef.write nextPos pRef)

parseNumberFromCps :: Array CodePoint -> Int -> Int -> NumRes
parseNumberFromCps cps len start =
  let
    end = scanNumEndCps cps len start
    slice = ST.run do
      arr <- STArray.new
      ST.for start end \i ->
        void (STArray.push (unsafeCpAt cps i) arr)
      STArray.unsafeFreeze arr
  in case parseNumberFromInts slice (end - start) 0 of
       NumOk jv consumed -> NumOk jv (start + consumed)
       NumErr e -> NumErr e

scanNumEndCps :: Array CodePoint -> Int -> Int -> Int
scanNumEndCps cps len pos
  | pos >= len = pos
  | otherwise =
      let c = unsafeCpAt cps pos
      in if isDigit c || c == 0x2D || c == 0x2B || c == 0x2E || c == 0x65 || c == 0x45 then
           scanNumEndCps cps len (pos + 1)
         else pos

parseJsonCodePoints :: String -> Array CodePoint -> Either String JValue
parseJsonCodePoints rawStr cps = ST.run do
  let len = Array.length cps
  let allAscii = isAllAsciiCps cps len 0
  posRef <- STRef.new (skipWsCps cps len 0)
  phaseRef <- STRef.new 0
  valRef <- STRef.new JNull
  errRef <- STRef.new (Nothing :: Maybe String)
  stack <- STArray.new

  ST.while
    ( do
        ph <- STRef.read phaseRef
        e <- STRef.read errRef
        pure (ph /= 2 && e == Nothing)
    )
    ( do
        ph <- STRef.read phaseRef
        if ph == 0 then do
          p0 <- STRef.read posRef
          let p = skipWsCps cps len p0
          if p >= len then
            void (STRef.write (Just "Unexpected EOF") errRef)
          else do
            let c = unsafeCpAt cps p
            if c == 0x22 then
              case decodeStringCps rawStr allAscii cps len p of
                StrOk s cpLen c0 pw nextPos -> do
                  void (STRef.write (JString s cpLen c0 pw) valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                StrErr msg -> void (STRef.write (Just msg) errRef)
            else if c == 0x7B then do
              let p1 = skipWsCps cps len (p + 1)
              if p1 < len && unsafeCpAt cps p1 == 0x7D then do
                void (STRef.write (JObject [] [] []) valRef)
                void (STRef.write (p1 + 1) posRef)
                void (STRef.write 1 phaseRef)
              else if p1 >= len || unsafeCpAt cps p1 /= 0x22 then
                void (STRef.write (Just ("Expected object key at " <> show p1)) errRef)
              else
                case decodeStringCps rawStr allAscii cps len p1 of
                  StrErr msg -> void (STRef.write (Just msg) errRef)
                  StrOk key _ _ _ afterKey -> do
                    let pCol = skipWsCps cps len afterKey
                    if pCol >= len || unsafeCpAt cps pCol /= 0x3A then
                      void (STRef.write (Just ("Expected ':' at " <> show pCol)) errRef)
                    else do
                      ks <- STArray.new
                      vs <- STArray.new
                      kRef <- STRef.new key
                      void (STArray.push (FObject ks vs kRef) stack)
                      void (STRef.write (pCol + 1) posRef)
            else if c == 0x5B then do
              let p1 = skipWsCps cps len (p + 1)
              if p1 < len && unsafeCpAt cps p1 == 0x5D then do
                void (STRef.write (JArray []) valRef)
                void (STRef.write (p1 + 1) posRef)
                void (STRef.write 1 phaseRef)
              else do
                elems <- STArray.new
                void (STArray.push (FArray elems) stack)
                void (STRef.write p1 posRef)
            else if c == 0x74 then
              if p + 4 <= len
                   && unsafeCpAt cps (p + 1) == 0x72
                   && unsafeCpAt cps (p + 2) == 0x75
                   && unsafeCpAt cps (p + 3) == 0x65 then do
                void (STRef.write (JBool true) valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else void (STRef.write (Just "Invalid literal") errRef)
            else if c == 0x66 then
              if p + 5 <= len
                   && unsafeCpAt cps (p + 1) == 0x61
                   && unsafeCpAt cps (p + 2) == 0x6C
                   && unsafeCpAt cps (p + 3) == 0x73
                   && unsafeCpAt cps (p + 4) == 0x65 then do
                void (STRef.write (JBool false) valRef)
                void (STRef.write (p + 5) posRef)
                void (STRef.write 1 phaseRef)
              else void (STRef.write (Just "Invalid literal") errRef)
            else if c == 0x6E then
              if p + 4 <= len
                   && unsafeCpAt cps (p + 1) == 0x75
                   && unsafeCpAt cps (p + 2) == 0x6C
                   && unsafeCpAt cps (p + 3) == 0x6C then do
                void (STRef.write JNull valRef)
                void (STRef.write (p + 4) posRef)
                void (STRef.write 1 phaseRef)
              else void (STRef.write (Just "Invalid literal") errRef)
            else if c == 0x2D || isDigit c then
              case parseNumberFromCps cps len p of
                NumOk jv nextPos -> do
                  void (STRef.write jv valRef)
                  void (STRef.write nextPos posRef)
                  void (STRef.write 1 phaseRef)
                NumErr msg -> void (STRef.write (Just msg) errRef)
            else
              void (STRef.write (Just ("Unexpected char at " <> show p)) errRef)
        else do
          sLen <- STArray.length stack
          if sLen == 0 then do
            p0 <- STRef.read posRef
            let pEnd = skipWsCps cps len p0
            if pEnd /= len then
              void (STRef.write (Just "Trailing garbage") errRef)
            else
              void (STRef.write 2 phaseRef)
          else do
            v <- STRef.read valRef
            top <- unsafePeek stack (sLen - 1)
            case top of
              FArray elems -> do
                void (STArray.push v elems)
                p0 <- STRef.read posRef
                let p = skipWsCps cps len p0
                if p >= len then
                  void (STRef.write (Just "Unexpected EOF in array") errRef)
                else do
                  let ch = unsafeCpAt cps p
                  if ch == 0x2C then do
                    void (STRef.write (p + 1) posRef)
                    void (STRef.write 0 phaseRef)
                  else if ch == 0x5D then do
                    void (STArray.pop stack)
                    frozen <- STArray.unsafeFreeze elems
                    void (STRef.write (JArray frozen) valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just "Expected ',' or ']'") errRef)
              FObject ks vs kRef -> do
                curK <- STRef.read kRef
                void (STArray.push curK ks)
                void (STArray.push v vs)
                p0 <- STRef.read posRef
                let p = skipWsCps cps len p0
                if p >= len then
                  void (STRef.write (Just "Unexpected EOF in object") errRef)
                else do
                  let ch = unsafeCpAt cps p
                  if ch == 0x2C then do
                    let pk = skipWsCps cps len (p + 1)
                    if pk >= len || unsafeCpAt cps pk /= 0x22 then
                      void (STRef.write (Just "Expected object key") errRef)
                    else
                      case decodeStringCps rawStr allAscii cps len pk of
                        StrErr msg -> void (STRef.write (Just msg) errRef)
                        StrOk nextK _ _ _ afterK -> do
                          let pCol = skipWsCps cps len afterK
                          if pCol >= len || unsafeCpAt cps pCol /= 0x3A then
                            void (STRef.write (Just "Expected ':'") errRef)
                          else do
                            void (STRef.write nextK kRef)
                            void (STRef.write (pCol + 1) posRef)
                            void (STRef.write 0 phaseRef)
                  else if ch == 0x7D then do
                    void (STArray.pop stack)
                    obj <- finalizeSortedObject ks vs
                    void (STRef.write obj valRef)
                    void (STRef.write (p + 1) posRef)
                  else
                    void (STRef.write (Just "Expected ',' or '}'") errRef)
    )
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> map Right (STRef.read valRef)

-- ============================================================================
-- Compact JSON serializer (for CLI diagnostics / tests)
-- ============================================================================

stringifyJson :: JValue -> String
stringifyJson JNull = "null"
stringifyJson (JBool true) = "true"
stringifyJson (JBool false) = "false"
stringifyJson (JInt n) = show n
stringifyJson (JNumber x) = show x
stringifyJson (JString s _ _ _) = "\"" <> escapeJsonStr s <> "\""
stringifyJson (JArray xs) =
  "[" <> joinWith "," (map stringifyJson xs) <> "]"
stringifyJson (JObject ks vs _) =
  let
    n = Array.length ks
    parts = ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        let k = unsafePartial (Array.unsafeIndex ks i)
        let v = unsafePartial (Array.unsafeIndex vs i)
        void (STArray.push ("\"" <> escapeJsonStr k <> "\":" <> stringifyJson v) out)
      STArray.unsafeFreeze out
  in "{" <> joinWith "," parts <> "}"

joinWith :: String -> Array String -> String
joinWith sep xs =
  let n = Array.length xs
  in if n == 0 then ""
     else go 1 (unsafePartial (Array.unsafeIndex xs 0))
  where
  len = Array.length xs
  go i acc
    | i >= len = acc
    | otherwise = go (i + 1) (acc <> sep <> unsafePartial (Array.unsafeIndex xs i))

escapeJsonStr :: String -> String
escapeJsonStr s =
  let
    cps = CodePoints.toCodePointArray s
    len = Array.length cps
    go i acc
      | i >= len = acc
      | otherwise =
          let cp = fromEnum (unsafePartial (Array.unsafeIndex cps i))
          in case cp of
               0x22 -> go (i + 1) (acc <> "\\\"")
               0x5C -> go (i + 1) (acc <> "\\\\")
               0x08 -> go (i + 1) (acc <> "\\b")
               0x0C -> go (i + 1) (acc <> "\\f")
               0x0A -> go (i + 1) (acc <> "\\n")
               0x0D -> go (i + 1) (acc <> "\\r")
               0x09 -> go (i + 1) (acc <> "\\t")
               _ -> go (i + 1) (acc <> CodePoints.singleton (unsafePartial (Array.unsafeIndex cps i)))
  in go 0 ""
