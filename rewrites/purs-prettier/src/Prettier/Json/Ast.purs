module Prettier.Json.Ast
  ( JsonValue(..)
  , JsonMember
  , normalizeNumber
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU

type JsonMember =
  { key :: String
  , value :: JsonValue
  }

data JsonValue
  = JNull
  | JBool Boolean
  | JNumber String
  | JString String
  | JArray (Array JsonValue)
  | JObject Boolean (Array JsonMember)

-- | Iterative structural equality so deeply nested JSON trees (400+ levels)
-- | never overflow Python/JS call stacks when comparing parsed ASTs.
instance eqJsonValue :: Eq JsonValue where
  eq = eqJsonIter

eqJsonIter :: JsonValue -> JsonValue -> Boolean
eqJsonIter rootA rootB = ST.run do
  stackA <- STArray.new
  stackB <- STArray.new
  void $ STArray.push rootA stackA
  void $ STArray.push rootB stackB
  okRef <- STRef.new true
  ST.while
    ( do
        ok <- STRef.read okRef
        len <- STArray.length stackA
        pure (ok && len > 0)
    )
    do
      ma <- STArray.pop stackA
      mb <- STArray.pop stackB
      case ma, mb of
        Just a, Just b -> case a, b of
          JNull, JNull -> pure unit
          JBool x, JBool y -> when (x /= y) (void $ STRef.write false okRef)
          JNumber x, JNumber y -> when (x /= y) (void $ STRef.write false okRef)
          JString x, JString y -> when (x /= y) (void $ STRef.write false okRef)
          JArray xs, JArray ys ->
            let
              n = Array.length xs
            in
              if n /= Array.length ys then void $ STRef.write false okRef
              else ST.for 0 n \i -> case Array.index xs i, Array.index ys i of
                Just x, Just y -> do
                  void $ STArray.push x stackA
                  void $ STArray.push y stackB
                _, _ -> void $ STRef.write false okRef
          JObject _ xs, JObject _ ys ->
            let
              n = Array.length xs
            in
              if n /= Array.length ys then void $ STRef.write false okRef
              else ST.for 0 n \i -> case Array.index xs i, Array.index ys i of
                Just x, Just y ->
                  if x.key /= y.key then void $ STRef.write false okRef
                  else do
                    void $ STArray.push x.value stackA
                    void $ STArray.push y.value stackB
                _, _ -> void $ STRef.write false okRef
          _, _ -> void $ STRef.write false okRef
        _, _ -> void $ STRef.write false okRef
  STRef.read okRef

-- | Prettier-faithful numeric literal normalization (`printNumber`):
-- |   - Lowercases `E` to `e`
-- |   - Strips `+` after `e`
-- |   - Strips leading zeros in exponent; drops `e0` entirely
-- |   - Strips redundant trailing zeros after decimal point while keeping at least one digit (`1.00` -> `1.0`, `1.50` -> `1.5`)
normalizeNumber :: String -> String
normalizeNumber raw =
  let
    len = CU.length raw
    eIdx = findExponent raw 0 len
    mantissa = if eIdx < 0 then raw else CU.take eIdx raw
    expRaw = if eIdx < 0 then "" else CU.drop (eIdx + 1) raw
    normMantissa = normalizeMantissa mantissa
    normExp = normalizeExponent expRaw
  in
    normMantissa <> normExp

findExponent :: String -> Int -> Int -> Int
findExponent s i len
  | i >= len = -1
  | otherwise = case CU.charAt i s of
      Just ch ->
        let c = toCharCode ch
        in if c == 0x65 || c == 0x45 then i else findExponent s (i + 1) len
      Nothing -> -1

findDot :: String -> Int -> Int -> Int
findDot s i len
  | i >= len = -1
  | otherwise = case CU.charAt i s of
      Just ch ->
        if toCharCode ch == 0x2E then i else findDot s (i + 1) len
      Nothing -> -1

normalizeMantissa :: String -> String
normalizeMantissa m =
  let
    len = CU.length m
    dotIdx = findDot m 0 len
  in
    if dotIdx < 0 then m
    else
      let
        intPart = CU.take dotIdx m
        fracPart = CU.drop (dotIdx + 1) m
        trimmedFrac = stripTrailingZerosKeepOne fracPart
      in
        intPart <> "." <> trimmedFrac

stripTrailingZerosKeepOne :: String -> String
stripTrailingZerosKeepOne s = go (CU.length s)
  where
  go :: Int -> String
  go n
    | n <= 1 = CU.take n s
    | otherwise = case CU.charAt (n - 1) s of
        Just ch ->
          if toCharCode ch == 0x30 then go (n - 1) else CU.take n s
        Nothing -> CU.take n s

normalizeExponent :: String -> String
normalizeExponent raw
  | raw == "" = ""
  | otherwise =
      let
        first = CU.charAt 0 raw
        sign = case first of
          Just ch | toCharCode ch == 0x2D -> "-"
          _ -> ""
        digits = case first of
          Just ch | toCharCode ch == 0x2D || toCharCode ch == 0x2B -> CU.drop 1 raw
          _ -> raw
        stripped = stripLeadingZeros digits
      in
        if stripped == "" || stripped == "0" then ""
        else "e" <> sign <> stripped

stripLeadingZeros :: String -> String
stripLeadingZeros s = go 0 (CU.length s)
  where
  go :: Int -> Int -> String
  go i len
    | i >= len = "0"
    | otherwise = case CU.charAt i s of
        Just ch ->
          if toCharCode ch == 0x30 then go (i + 1) len else CU.drop i s
        Nothing -> "0"
