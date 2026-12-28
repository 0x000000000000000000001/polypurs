module Json.Types
  ( Json(..)
  , JsonError(..)
  , ErrorKind(..)
  , ParseConfig
  , FormatOptions
  , defaultParseConfig
  , defaultFormatOptions
  , jsCompatFormatOptions
  , isNegZero
  , exactEq
  , toNumber
  , lookupField
  , showError
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

-- | Strict RFC 8259 JSON DOM value.
-- |
-- | Numbers preserve exact distinction between:
-- | - `JInt`: signed 32-bit safe integers (fast unboxed path, excludes `-0`)
-- | - `JBigInt`: canonical decimal integer strings exceeding 32-bit safe range
-- |   (preserves 64-bit IDs and arbitrary-precision integers losslessly)
-- | - `JNumber`: exact IEEE-754 binary64 values (fractions, exponents, `-0.0`)
-- |
-- | Object members are stored as an ordered `Array (Tuple String Json)` so
-- | insertion order and duplicate keys (permitted by RFC 8259 Section 4) are
-- | preserved without hash-map ordering drift across runtimes.
data Json
  = JNull
  | JBool Boolean
  | JInt Int
  | JBigInt String
  | JNumber Number
  | JString String
  | JArray (Array Json)
  | JObject (Array (Tuple String Json))

derive instance eqJson :: Eq Json

instance showJson :: Show Json where
  show JNull = "JNull"
  show (JBool b) = "JBool " <> show b
  show (JInt n) = "JInt " <> show n
  show (JBigInt s) = "JBigInt " <> show s
  show (JNumber n) =
    if isNegZero n then "JNumber (-0.0)"
    else "JNumber " <> show n
  show (JString s) = "JString " <> show s
  show (JArray xs) = "JArray " <> show xs
  show (JObject kvs) = "JObject " <> show kvs

-- | Detailed RFC 8259 parse error classification.
data ErrorKind
  = UnexpectedEof
  | UnexpectedByte Int
  | UnexpectedChar Int
  | TrailingGarbage
  | InvalidUtf8
  | InvalidEscape
  | InvalidUnicodeEscape
  | LoneSurrogate
  | UnescapedControlChar Int
  | InvalidNumber
  | NumberOverflow
  | MaxDepthExceeded
  | ExpectedColon
  | ExpectedCommaOrEnd
  | ExpectedKey
  | InvalidLiteral
  | InvalidTape

derive instance eqErrorKind :: Eq ErrorKind

instance showErrorKind :: Show ErrorKind where
  show UnexpectedEof = "UnexpectedEof"
  show (UnexpectedByte b) = "UnexpectedByte(" <> show b <> ")"
  show (UnexpectedChar c) = "UnexpectedChar(" <> show c <> ")"
  show TrailingGarbage = "TrailingGarbage"
  show InvalidUtf8 = "InvalidUtf8"
  show InvalidEscape = "InvalidEscape"
  show InvalidUnicodeEscape = "InvalidUnicodeEscape"
  show LoneSurrogate = "LoneSurrogate"
  show (UnescapedControlChar c) = "UnescapedControlChar(" <> show c <> ")"
  show InvalidNumber = "InvalidNumber"
  show NumberOverflow = "NumberOverflow"
  show MaxDepthExceeded = "MaxDepthExceeded"
  show ExpectedColon = "ExpectedColon"
  show ExpectedCommaOrEnd = "ExpectedCommaOrEnd"
  show ExpectedKey = "ExpectedKey"
  show InvalidLiteral = "InvalidLiteral"
  show InvalidTape = "InvalidTape"

data JsonError = JsonError
  { offset :: Int
  , kind :: ErrorKind
  }

derive instance eqJsonError :: Eq JsonError

instance showJsonError :: Show JsonError where
  show (JsonError e) = "JsonError { offset: " <> show e.offset <> ", kind: " <> show e.kind <> " }"

showError :: JsonError -> String
showError (JsonError e) = show e.kind <> " at offset " <> show e.offset

type ParseConfig =
  { maxDepth :: Int
  }

defaultParseConfig :: ParseConfig
defaultParseConfig =
  { maxDepth: 512
  }

type FormatOptions =
  { indent :: Int
  , sortKeys :: Boolean
  , preserveNegZero :: Boolean
  , jsCompatNumbers :: Boolean
  }

defaultFormatOptions :: FormatOptions
defaultFormatOptions =
  { indent: 0
  , sortKeys: false
  , preserveNegZero: true
  , jsCompatNumbers: false
  }

jsCompatFormatOptions :: FormatOptions
jsCompatFormatOptions =
  { indent: 0
  , sortKeys: false
  , preserveNegZero: false
  , jsCompatNumbers: true
  }

-- | Portable IEEE-754 negative-zero predicate that avoids division by zero.
-- | `atan2(+0.0, -1.0) == +pi` whereas `atan2(-0.0, -1.0) == -pi` in IEEE-754.
isNegZero :: Number -> Boolean
isNegZero n = n == 0.0 && Number.atan2 n (-1.0) < 0.0

-- | Structural equality that also distinguishes `-0.0` from `+0.0`.
-- | Implemented iteratively with an explicit work stack so arbitrarily deep or
-- | wide JSON trees (e.g. 500-nested arrays or canada.json's 10,000-element
-- | coordinate arrays) never consume native call-stack frames on any runtime.
exactEq :: Json -> Json -> Boolean
exactEq rootA rootB = ST.run do
  stack <- STArray.new
  void (STArray.push (Tuple rootA rootB) stack)
  okRef <- STRef.new true
  ST.while
    ( do
        ok <- STRef.read okRef
        n <- STArray.length stack
        pure (ok && n > 0)
    )
    ( do
        mPair <- STArray.pop stack
        case mPair of
          Nothing -> pure unit
          Just (Tuple x y) ->
            case x, y of
              JNull, JNull -> pure unit
              JBool a, JBool b -> when (a /= b) (void (STRef.write false okRef))
              JInt a, JInt b -> when (a /= b) (void (STRef.write false okRef))
              JBigInt a, JBigInt b -> when (a /= b) (void (STRef.write false okRef))
              JNumber a, JNumber b ->
                let
                  same =
                    if a == 0.0 && b == 0.0 then isNegZero a == isNegZero b
                    else a == b
                in when (not same) (void (STRef.write false okRef))
              JString a, JString b -> when (a /= b) (void (STRef.write false okRef))
              JArray xs, JArray ys -> do
                let lx = Array.length xs
                if lx /= Array.length ys then
                  void (STRef.write false okRef)
                else do
                  idxRef <- STRef.new 0
                  ST.while
                    (map (\i -> i < lx) (STRef.read idxRef))
                    ( do
                        i <- STRef.read idxRef
                        let a = unsafePartial (Array.unsafeIndex xs i)
                        let b = unsafePartial (Array.unsafeIndex ys i)
                        void (STArray.push (Tuple a b) stack)
                        void (STRef.write (i + 1) idxRef)
                    )
              JObject xs, JObject ys -> do
                let lx = Array.length xs
                if lx /= Array.length ys then
                  void (STRef.write false okRef)
                else do
                  idxRef <- STRef.new 0
                  ST.while
                    ( do
                        i <- STRef.read idxRef
                        ok <- STRef.read okRef
                        pure (ok && i < lx)
                    )
                    ( do
                        i <- STRef.read idxRef
                        let Tuple ka va = unsafePartial (Array.unsafeIndex xs i)
                        let Tuple kb vb = unsafePartial (Array.unsafeIndex ys i)
                        if ka /= kb then
                          void (STRef.write false okRef)
                        else do
                          void (STArray.push (Tuple va vb) stack)
                          void (STRef.write (i + 1) idxRef)
                    )
              _, _ -> void (STRef.write false okRef)
    )
  STRef.read okRef

-- | Convert any numeric Json node to an IEEE-754 Number.
toNumber :: Json -> Maybe Number
toNumber (JInt n) = Just (Int.toNumber n)
toNumber (JNumber n) = Just n
toNumber (JBigInt s) =
  case Number.fromString s of
    Just v | Number.isFinite v -> Just v
    _ -> Nothing
toNumber _ = Nothing

-- | Look up the last matching field in a JObject (RFC 8259 / JS last-wins semantics).
lookupField :: String -> Array (Tuple String Json) -> Maybe Json
lookupField key pairs = go (Array.length pairs - 1)
  where
  go i
    | i < 0 = Nothing
    | otherwise =
        case Array.index pairs i of
          Just (Tuple k v) -> if k == key then Just v else go (i - 1)
          Nothing -> Nothing
