module Data.Yaml.Types
  ( YamlValue(..)
  , YamlDate(..)
  , SourcePos
  , YamlError(..)
  , ParseOptions
  , DumpOptions
  , defaultParseOptions
  , defaultDumpOptions
  , isNegZero
  , deepEq
  , formatDate
  , formatError
  , formatFloat
  , toCanonicalJson
  , escapeJsonString
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String as String
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

type SourcePos =
  { line :: Int
  , column :: Int
  }

newtype YamlError = YamlError
  { pos :: SourcePos
  , message :: String
  }

derive instance eqYamlError :: Eq YamlError

instance showYamlError :: Show YamlError where
  show = formatError

formatError :: YamlError -> String
formatError (YamlError e) =
  "YAML parse error at line "
    <> show e.pos.line
    <> ", column "
    <> show e.pos.column
    <> ": "
    <> e.message

newtype YamlDate = YamlDate
  { year :: Int
  , month :: Int
  , day :: Int
  , hasTime :: Boolean
  , hour :: Int
  , minute :: Int
  , second :: Int
  , fraction :: String
  , tzOffset :: Maybe Int
  }

derive instance eqYamlDate :: Eq YamlDate

instance showYamlDate :: Show YamlDate where
  show = formatDate

data YamlValue
  = YNull
  | YBool Boolean
  | YInt Int
  | YFloat Number
  | YString String
  | YDate YamlDate
  | YSeq (Array YamlValue)
  | YMap (Array (Tuple YamlValue YamlValue))
  | YTagged String YamlValue

instance eqYamlValue :: Eq YamlValue where
  eq = deepEq

instance showYamlValue :: Show YamlValue where
  show = toCanonicalJson

type ParseOptions =
  { parseDates :: Boolean
  , allowDuplicateKeys :: Boolean
  , maxDepth :: Int
  }

defaultParseOptions :: ParseOptions
defaultParseOptions =
  { parseDates: true
  , allowDuplicateKeys: false
  , maxDepth: 256
  }

type DumpOptions =
  { indent :: Int
  , inlineLevel :: Int
  , useLiteralBlocks :: Boolean
  }

defaultDumpOptions :: DumpOptions
defaultDumpOptions =
  { indent: 2
  , inlineLevel: 100
  , useLiteralBlocks: true
  }

-- | IEEE-754 negative zero check without division by zero (safe in PHP and Python).
isNegZero :: Number -> Boolean
isNegZero x = x == 0.0 && Number.atan2 x (-1.0) < 0.0

-- | Structural equality that treats NaN == NaN and distinguishes -0.0 from +0.0.
deepEq :: YamlValue -> YamlValue -> Boolean
deepEq YNull YNull = true
deepEq (YBool a) (YBool b) = a == b
deepEq (YInt a) (YInt b) = a == b
deepEq (YFloat a) (YFloat b)
  | Number.isNaN a && Number.isNaN b = true
  | Number.isNaN a || Number.isNaN b = false
  | a == 0.0 && b == 0.0 = isNegZero a == isNegZero b
  | otherwise = a == b
deepEq (YString a) (YString b) = a == b
deepEq (YDate a) (YDate b) = a == b
deepEq (YSeq xs) (YSeq ys) =
  Array.length xs == Array.length ys
    && arrayAllEq deepEq xs ys
deepEq (YMap xs) (YMap ys) =
  Array.length xs == Array.length ys
    && arrayAllEq pairEq xs ys
  where
  pairEq (Tuple k1 v1) (Tuple k2 v2) = deepEq k1 k2 && deepEq v1 v2
deepEq (YTagged t1 v1) (YTagged t2 v2) = t1 == t2 && deepEq v1 v2
deepEq _ _ = false

arrayAllEq :: forall a. (a -> a -> Boolean) -> Array a -> Array a -> Boolean
arrayAllEq eqFn xs ys = tailRec go 0
  where
  len = Array.length xs
  go i
    | i >= len = Done true
    | otherwise = case Array.index xs i, Array.index ys i of
        Just a, Just b -> if eqFn a b then Loop (i + 1) else Done false
        _, _ -> Done false

padInt :: Int -> Int -> String
padInt width n =
  let
    s = show n
    deficit = width - CU.length s
  in
    if deficit <= 0 then s else repeatChar deficit "0" <> s

repeatChar :: Int -> String -> String
repeatChar n ch
  | n <= 0 = ""
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push ch arr)
        parts <- STArray.unsafeFreeze arr
        pure (String.joinWith "" parts)

formatDate :: YamlDate -> String
formatDate (YamlDate d) =
  let
    datePart = padInt 4 d.year <> "-" <> padInt 2 d.month <> "-" <> padInt 2 d.day
  in
    if not d.hasTime then
      datePart
    else
      let
        timePart = padInt 2 d.hour <> ":" <> padInt 2 d.minute <> ":" <> padInt 2 d.second
        fracPart = if d.fraction == "" then "" else "." <> d.fraction
        tzPart = case d.tzOffset of
          Nothing -> ""
          Just 0 -> "Z"
          Just mins ->
            let
              sign = if mins < 0 then "-" else "+"
              absM = if mins < 0 then negate mins else mins
              h = absM / 60
              m = absM `mod` 60
            in
              sign <> padInt 2 h <> ":" <> padInt 2 m
      in
        datePart <> "T" <> timePart <> fracPart <> tzPart

-- | Format a Number as a YAML 1.2 float literal that always re-parses as YFloat.
formatFloat :: Number -> String
formatFloat x
  | Number.isNaN x = ".nan"
  | not (Number.isFinite x) = if x < 0.0 then "-.inf" else ".inf"
  | isNegZero x = "-0.0"
  | otherwise =
      let
        raw = show x
      in
        if hasDotOrExp raw then raw else raw <> ".0"

hasDotOrExp :: String -> Boolean
hasDotOrExp s =
  String.contains (String.Pattern ".") s
    || String.contains (String.Pattern "e") s
    || String.contains (String.Pattern "E") s

-- | Deterministic canonical JSON encoding for oracle verification and cross-backend parity.
toCanonicalJson :: YamlValue -> String
toCanonicalJson = case _ of
  YNull -> "null"
  YBool true -> "true"
  YBool false -> "false"
  YInt n -> show n
  YFloat x
    | Number.isNaN x -> "{\"$float\":\"NaN\"}"
    | not (Number.isFinite x) ->
        if x < 0.0 then "{\"$float\":\"-Inf\"}" else "{\"$float\":\"Inf\"}"
    | isNegZero x -> "{\"$float\":\"-0.0\"}"
    | otherwise -> formatFloat x
  YString s -> escapeJsonString s
  YDate d -> "{\"$date\":" <> escapeJsonString (formatDate d) <> "}"
  YSeq xs -> "[" <> String.joinWith "," (map toCanonicalJson xs) <> "]"
  YMap pairs ->
    if allStringKeys pairs then
      "{"
        <> String.joinWith "," (map encodeStrPair pairs)
        <> "}"
    else
      "{\"$map\":["
        <> String.joinWith "," (map encodeAnyPair pairs)
        <> "]}"
  YTagged tag val ->
    "{\"$tag\":" <> escapeJsonString tag <> ",\"$val\":" <> toCanonicalJson val <> "}"
  where
  allStringKeys pairs = tailRec go 0
    where
    len = Array.length pairs
    go i
      | i >= len = Done true
      | otherwise = case Array.index pairs i of
          Just (Tuple (YString _) _) -> Loop (i + 1)
          _ -> Done false
  encodeStrPair (Tuple (YString k) v) = escapeJsonString k <> ":" <> toCanonicalJson v
  encodeStrPair (Tuple k v) = escapeJsonString (toCanonicalJson k) <> ":" <> toCanonicalJson v
  encodeAnyPair (Tuple k v) = "[" <> toCanonicalJson k <> "," <> toCanonicalJson v <> "]"

escapeJsonString :: String -> String
escapeJsonString s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      arr <- STArray.new
      _ <- STArray.push "\"" arr
      runStartRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        case escapeJsonCharCode c of
          Nothing -> pure unit
          Just esc -> do
            rs <- STRef.read runStartRef
            when (i > rs) (void (STArray.push (CU.slice rs i s) arr))
            _ <- STArray.push esc arr
            void (STRef.write (i + 1) runStartRef)
      rs <- STRef.read runStartRef
      when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) arr))
      _ <- STArray.push "\"" arr
      parts <- STArray.unsafeFreeze arr
      pure (String.joinWith "" parts)

escapeJsonCharCode :: Int -> Maybe String
escapeJsonCharCode c
  | c == 0x22 = Just "\\\""
  | c == 0x5C = Just "\\\\"
  | c == 0x08 = Just "\\b"
  | c == 0x0C = Just "\\f"
  | c == 0x0A = Just "\\n"
  | c == 0x0D = Just "\\r"
  | c == 0x09 = Just "\\t"
  | c < 0x20 || c == 0x85 || c == 0x2028 || c == 0x2029 = Just ("\\u" <> padHex4 c)
  | otherwise = Nothing

padHex4 :: Int -> String
padHex4 n =
  let
    h = Int.toStringAs Int.hexadecimal n
    deficit = 4 - CU.length h
  in
    if deficit <= 0 then h else repeatChar deficit "0" <> h
