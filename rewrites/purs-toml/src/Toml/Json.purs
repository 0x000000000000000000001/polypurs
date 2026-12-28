module Toml.Json
  ( encodeTaggedJson
  , encodeJsonString
  , decodeTaggedJson
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum)
import Data.Int.Bits ((.|.), shl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String as String
import Data.String.CodePoints as CP
import Data.Tuple (Tuple(..))
import Toml.Int64 as Int64
import Toml.Utf8 (codePointsToString, stringToCodePoints)
import Toml.Value
  ( TomlDate(..)
  , TomlOffset(..)
  , TomlTable
  , TomlTime(..)
  , TomlValue(..)
  , daysInMonth
  , formatDate
  , formatLocalDateTime
  , formatOffsetDateTime
  , formatTime
  , formatTomlFloat
  , isValidOffset
  , maxNestingDepth
  )

-- | Encode a TomlTable to the official toml-test tagged JSON format.
encodeTaggedJson :: TomlTable -> String
encodeTaggedJson = encodeTable

encodeTable :: TomlTable -> String
encodeTable tbl =
  let entries = Map.toUnfoldable tbl :: Array (Tuple String TomlValue)
      parts = map (\(Tuple k v) -> encodeJsonString k <> ":" <> encodeValue v) entries
  in "{" <> String.joinWith "," parts <> "}"

encodeValue :: TomlValue -> String
encodeValue = case _ of
  TomlTable tbl -> encodeTable tbl
  TomlArray xs -> "[" <> String.joinWith "," (map encodeValue xs) <> "]"
  TomlString s -> tagged "string" s
  TomlInt n -> tagged "integer" (Int64.toString n)
  TomlFloat x -> tagged "float" (formatTomlFloat x)
  TomlBool b -> tagged "bool" (if b then "true" else "false")
  TomlOffsetDateTime d t o -> tagged "datetime" (formatOffsetDateTime d t o)
  TomlLocalDateTime d t -> tagged "datetime-local" (formatLocalDateTime d t)
  TomlLocalDate d -> tagged "date-local" (formatDate d)
  TomlLocalTime t -> tagged "time-local" (formatTime t)

tagged :: String -> String -> String
tagged ty val = "{\"type\":" <> encodeJsonString ty <> ",\"value\":" <> encodeJsonString val <> "}"

encodeJsonString :: String -> String
encodeJsonString s =
  let cps = CP.toCodePointArray s
      chunks = map escapeCp cps
  in "\"" <> String.joinWith "" chunks <> "\""
  where
  escapeCp :: CP.CodePoint -> String
  escapeCp cp =
    let c = fromEnum cp
    in if c == 0x22 then "\\\""
       else if c == 0x5C then "\\\\"
       else if c == 0x08 then "\\b"
       else if c == 0x0C then "\\f"
       else if c == 0x0A then "\\n"
       else if c == 0x0D then "\\r"
       else if c == 0x09 then "\\t"
       else if c < 0x20 then "\\u00" <> hexByte c
       else CP.singleton cp

hexDigit :: Int -> String
hexDigit n = case n of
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

hexByte :: Int -> String
hexByte n = hexDigit (n / 16) <> hexDigit (mod n 16)

-- | Minimal pure JSON AST for decoding toml-test tagged JSON input.
data JsonVal
  = JObject (Array (Tuple String JsonVal))
  | JArray (Array JsonVal)
  | JString String

type JRes a = Either String { val :: a, pos :: Int }

-- | Decode official toml-test tagged JSON into a TomlTable.
decodeTaggedJson :: String -> Either String TomlTable
decodeTaggedJson input = do
  cps <- stringToCodePoints input
  let len = Array.length cps
  let p0 = skipWs cps len 0
  r <- parseJsonVal cps len p0 0
  let p1 = skipWs cps len r.pos
  if p1 /= len then Left ("Trailing characters in JSON at index " <> show p1)
  else case r.val of
    JObject kvs -> convertRootTable 1 kvs
    _ -> Left "Top-level tagged JSON must be an object"

skipWs :: Array Int -> Int -> Int -> Int
skipWs cps len i
  | i >= len = i
  | otherwise =
      let c = fromMaybe (-1) (Array.index cps i)
      in if c == 0x20 || c == 0x09 || c == 0x0A || c == 0x0D then skipWs cps len (i + 1)
         else i

parseJsonVal :: Array Int -> Int -> Int -> Int -> JRes JsonVal
parseJsonVal cps len i depth =
  let p = skipWs cps len i
  in case Array.index cps p of
       Nothing -> Left "Unexpected end of JSON input"
       Just c
         | c == 0x7B -> parseJsonObj cps len (p + 1) (depth + 1)
         | c == 0x5B -> parseJsonArr cps len (p + 1) (depth + 1)
         | c == 0x22 -> do
             r <- parseJsonStr cps len (p + 1)
             Right { val: JString r.val, pos: r.pos }
         | otherwise -> Left ("Unexpected JSON token at index " <> show p)

parseJsonObj :: Array Int -> Int -> Int -> Int -> JRes JsonVal
parseJsonObj cps len i0 depth
  | depth > maxNestingDepth = Left "Maximum JSON nesting depth exceeded in object"
  | otherwise =
      let p0 = skipWs cps len i0
      in case Array.index cps p0 of
           Just 0x7D -> Right { val: JObject [], pos: p0 + 1 }
           _ -> tailRec step { pos: p0, acc: [] }
  where
  step st =
    let p1 = skipWs cps len st.pos
    in case Array.index cps p1 of
         Just 0x22 ->
           case parsePair p1 of
             Left e -> Done (Left e)
             Right pair ->
               let acc' = Array.snoc st.acc (Tuple pair.k pair.v)
                   p3 = skipWs cps len pair.pos
               in case Array.index cps p3 of
                    Just 0x2C -> Loop { pos: p3 + 1, acc: acc' }
                    Just 0x7D -> Done (Right { val: JObject acc', pos: p3 + 1 })
                    _ -> Done (Left ("Expected ',' or '}' in JSON object at index " <> show p3))
         _ -> Done (Left ("Expected string key in JSON object at index " <> show p1))

  parsePair p1 = do
    kr <- parseJsonStr cps len (p1 + 1)
    let p2 = skipWs cps len kr.pos
    if Array.index cps p2 /= Just 0x3A then
      Left ("Expected ':' in JSON object at index " <> show p2)
    else do
      vr <- parseJsonVal cps len (p2 + 1) depth
      Right { k: kr.val, v: vr.val, pos: vr.pos }

parseJsonArr :: Array Int -> Int -> Int -> Int -> JRes JsonVal
parseJsonArr cps len i0 depth
  | depth > maxNestingDepth = Left "Maximum JSON nesting depth exceeded in array"
  | otherwise =
      let p0 = skipWs cps len i0
      in case Array.index cps p0 of
           Just 0x5D -> Right { val: JArray [], pos: p0 + 1 }
           _ -> tailRec step { pos: p0, acc: [] }
  where
  step st =
    case parseJsonVal cps len st.pos depth of
      Left e -> Done (Left e)
      Right vr ->
        let acc' = Array.snoc st.acc vr.val
            p1 = skipWs cps len vr.pos
        in case Array.index cps p1 of
             Just 0x2C -> Loop { pos: p1 + 1, acc: acc' }
             Just 0x5D -> Done (Right { val: JArray acc', pos: p1 + 1 })
             _ -> Done (Left ("Expected ',' or ']' in JSON array at index " <> show p1))

parseJsonStr :: Array Int -> Int -> Int -> JRes String
parseJsonStr cps _ start = ST.run do
  out <- STArray.new
  posRef <- STRef.new start
  errRef <- STRef.new (Nothing :: Maybe String)
  doneRef <- STRef.new false
  let
    fail msg = do
      void $ STRef.write (Just msg) errRef
      void $ STRef.write true doneRef

    pushAndAdvance cp nextPos = do
      void $ STArray.push cp out
      void $ STRef.write nextPos posRef

  ST.while (not <$> STRef.read doneRef) do
    i <- STRef.read posRef
    case Array.index cps i of
      Nothing -> fail "Unterminated JSON string"
      Just c
        | c == 0x22 -> do
            void $ STRef.write (i + 1) posRef
            void $ STRef.write true doneRef
        | c < 0x20 -> fail ("Unescaped control character in JSON string at index " <> show i)
        | c == 0x5C ->
            case Array.index cps (i + 1) of
              Nothing -> fail "Unterminated escape in JSON string"
              Just esc -> case esc of
                0x22 -> pushAndAdvance 0x22 (i + 2)
                0x5C -> pushAndAdvance 0x5C (i + 2)
                0x2F -> pushAndAdvance 0x2F (i + 2)
                0x62 -> pushAndAdvance 0x08 (i + 2)
                0x66 -> pushAndAdvance 0x0C (i + 2)
                0x6E -> pushAndAdvance 0x0A (i + 2)
                0x72 -> pushAndAdvance 0x0D (i + 2)
                0x74 -> pushAndAdvance 0x09 (i + 2)
                0x75 ->
                  case parseHex4 cps (i + 2) of
                    Nothing -> fail ("Invalid \\u escape in JSON string at index " <> show i)
                    Just u1 ->
                      if u1 >= 0xD800 && u1 <= 0xDBFF then
                        if Array.index cps (i + 6) == Just 0x5C && Array.index cps (i + 7) == Just 0x75 then
                          case parseHex4 cps (i + 8) of
                            Just u2 | u2 >= 0xDC00 && u2 <= 0xDFFF -> do
                              let full = 0x10000 + (((u1 - 0xD800) `shl` 10) .|. (u2 - 0xDC00))
                              pushAndAdvance full (i + 12)
                            _ -> fail ("Invalid low surrogate in JSON string at index " <> show i)
                        else fail ("Unpaired high surrogate in JSON string at index " <> show i)
                      else if u1 >= 0xDC00 && u1 <= 0xDFFF then
                        fail ("Unpaired low surrogate in JSON string at index " <> show i)
                      else
                        pushAndAdvance u1 (i + 6)
                _ -> fail ("Invalid escape in JSON string at index " <> show i)
        | otherwise -> pushAndAdvance c (i + 1)
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> do
      arr <- STArray.unsafeFreeze out
      endPos <- STRef.read posRef
      pure (Right { val: codePointsToString arr, pos: endPos })

parseHex4 :: Array Int -> Int -> Maybe Int
parseHex4 cps i = do
  d0 <- hexVal =<< Array.index cps i
  d1 <- hexVal =<< Array.index cps (i + 1)
  d2 <- hexVal =<< Array.index cps (i + 2)
  d3 <- hexVal =<< Array.index cps (i + 3)
  -- Explicit parentheses around `shl` avoid a mu frontend precedence divergence
  -- against official purs 0.15.15 (see COMPILER_BOTTLENECKS.md).
  Just ((((((d0 `shl` 4) .|. d1) `shl` 4) .|. d2) `shl` 4) .|. d3)

hexVal :: Int -> Maybe Int
hexVal c
  | c >= 48 && c <= 57 = Just (c - 48)
  | c >= 65 && c <= 70 = Just (c - 55)
  | c >= 97 && c <= 102 = Just (c - 87)
  | otherwise = Nothing

convertRootTable :: Int -> Array (Tuple String JsonVal) -> Either String TomlTable
convertRootTable depth kvs
  | depth > maxNestingDepth = Left "Maximum JSON nesting depth exceeded"
  | otherwise = tailRec step { idx: 0, acc: Map.empty }
  where
  len = Array.length kvs
  step st
    | st.idx >= len = Done (Right st.acc)
    | otherwise =
        case Array.index kvs st.idx of
          Nothing -> Done (Right st.acc)
          Just (Tuple k jv) ->
            case convertJsonVal (depth + 1) jv of
              Left e -> Done (Left e)
              Right tv -> Loop { idx: st.idx + 1, acc: Map.insert k tv st.acc }

convertJsonVal :: Int -> JsonVal -> Either String TomlValue
convertJsonVal depth jval
  | depth > maxNestingDepth = Left "Maximum JSON nesting depth exceeded"
  | otherwise = case jval of
      JString _ -> Left "Untagged bare string in tagged JSON"
      JArray xs -> TomlArray <$> convertArr xs
      JObject kvs ->
        case asTaggedPair kvs of
          Just { ty, val } -> decodeTaggedScalar ty val
          Nothing -> TomlTable <$> convertRootTable depth kvs
  where
  convertArr xs = tailRec step { idx: 0, acc: [] }
    where
    len = Array.length xs
    step st
      | st.idx >= len = Done (Right st.acc)
      | otherwise =
          case Array.index xs st.idx of
            Nothing -> Done (Right st.acc)
            Just jv ->
              case convertJsonVal (depth + 1) jv of
                Left e -> Done (Left e)
                Right tv -> Loop { idx: st.idx + 1, acc: Array.snoc st.acc tv }

asTaggedPair :: Array (Tuple String JsonVal) -> Maybe { ty :: String, val :: String }
asTaggedPair kvs =
  case kvs of
    [ Tuple "type" (JString ty), Tuple "value" (JString val) ] -> Just { ty, val }
    [ Tuple "value" (JString val), Tuple "type" (JString ty) ] -> Just { ty, val }
    _ -> Nothing

decodeTaggedScalar :: String -> String -> Either String TomlValue
decodeTaggedScalar ty val = case ty of
  "string" -> Right (TomlString val)
  "bool" -> case val of
    "true" -> Right (TomlBool true)
    "false" -> Right (TomlBool false)
    _ -> Left ("Invalid tagged bool: " <> val)
  "integer" -> case Int64.parseDecimalString val of
    Just n -> Right (TomlInt n)
    Nothing -> Left ("Invalid tagged integer: " <> val)
  "float" -> decodeTaggedFloat val
  "datetime" -> decodeTaggedOffsetDateTime val
  "datetime-local" -> decodeTaggedLocalDateTime val
  "date-local" -> TomlLocalDate <$> decodeTaggedDate val
  "time-local" -> TomlLocalTime <$> decodeTaggedTime val
  _ -> Left ("Unknown tagged type: " <> ty)

decodeTaggedFloat :: String -> Either String TomlValue
decodeTaggedFloat s =
  let low = String.toLower s
  in if low == "nan" || low == "+nan" || low == "-nan" then Right (TomlFloat Number.nan)
     else if low == "inf" || low == "+inf" then Right (TomlFloat Number.infinity)
     else if low == "-inf" then Right (TomlFloat (negate Number.infinity))
     else case Number.fromString s of
       Just n -> Right (TomlFloat n)
       Nothing -> Left ("Invalid tagged float: " <> s)

-- | Helpers to parse RFC 3339 date/time/offset strings from tagged JSON.
parseFixedInt :: Array Int -> Int -> Int -> Maybe Int
parseFixedInt cps start count = go 0 0
  where
  go k acc
    | k >= count = Just acc
    | otherwise =
        case Array.index cps (start + k) of
          Just c | c >= 48 && c <= 57 -> go (k + 1) (acc * 10 + (c - 48))
          _ -> Nothing

decodeTaggedDate :: String -> Either String TomlDate
decodeTaggedDate s = do
  cps <- stringToCodePoints s
  if Array.length cps /= 10 then Left ("Invalid date-local: " <> s)
  else parseDateAt cps 0

parseDateAt :: Array Int -> Int -> Either String TomlDate
parseDateAt cps i =
  case Tuple (Array.index cps (i + 4)) (Array.index cps (i + 7)) of
    Tuple (Just 45) (Just 45) ->
      case parseFixedInt cps i 4, parseFixedInt cps (i + 5) 2, parseFixedInt cps (i + 8) 2 of
        Just y, Just m, Just d ->
          if m < 1 || m > 12 then Left "Month out of range (01-12)"
          else if d < 1 || d > daysInMonth y m then Left "Day out of range for month/year"
          else Right (TomlDate { year: y, month: m, day: d })
        _, _, _ -> Left "Invalid date digits"
    _ -> Left "Invalid date separators"

parseTimeAt :: Array Int -> Int -> Int -> Either String { time :: TomlTime, next :: Int }
parseTimeAt cps len i =
  if i + 8 > len then Left "Truncated time"
  else case Tuple (Array.index cps (i + 2)) (Array.index cps (i + 5)) of
    Tuple (Just 58) (Just 58) ->
      case parseFixedInt cps i 2, parseFixedInt cps (i + 3) 2, parseFixedInt cps (i + 6) 2 of
        Just h, Just mi, Just sec ->
          if h > 23 then Left "Hour out of range (00-23)"
          else if mi > 59 then Left "Minute out of range (00-59)"
          else if sec > 59 then Left "Second out of range (00-59)"
          else if Array.index cps (i + 8) == Just 46 then
            let endFrac = scanDigits cps len (i + 9)
            in if endFrac == i + 9 then Left "Empty fractional seconds"
               else
                 let fracLen = min 9 (endFrac - (i + 9))
                     fracStr = codePointsToString (Array.slice (i + 9) (i + 9 + fracLen) cps)
                 in Right { time: TomlTime { hour: h, minute: mi, second: sec, frac: fracStr }, next: endFrac }
          else
            Right { time: TomlTime { hour: h, minute: mi, second: sec, frac: "" }, next: i + 8 }
        _, _, _ -> Left "Invalid time digits"
    _ -> Left "Invalid time separators"

scanDigits :: Array Int -> Int -> Int -> Int
scanDigits cps len i
  | i >= len = i
  | otherwise =
      case Array.index cps i of
        Just c | c >= 48 && c <= 57 -> scanDigits cps len (i + 1)
        _ -> i

decodeTaggedTime :: String -> Either String TomlTime
decodeTaggedTime s = do
  cps <- stringToCodePoints s
  let len = Array.length cps
  r <- parseTimeAt cps len 0
  if r.next /= len then Left ("Trailing characters in time-local: " <> s)
  else Right r.time

decodeTaggedLocalDateTime :: String -> Either String TomlValue
decodeTaggedLocalDateTime s = do
  cps <- stringToCodePoints s
  let len = Array.length cps
  if len < 19 then Left ("Invalid datetime-local: " <> s)
  else do
    d <- parseDateAt cps 0
    case Array.index cps 10 of
      Just sep | sep == 84 || sep == 116 || sep == 32 -> do
        r <- parseTimeAt cps len 11
        if r.next /= len then Left ("Trailing characters in datetime-local: " <> s)
        else Right (TomlLocalDateTime d r.time)
      _ -> Left ("Invalid datetime-local separator: " <> s)

decodeTaggedOffsetDateTime :: String -> Either String TomlValue
decodeTaggedOffsetDateTime s = do
  cps <- stringToCodePoints s
  let len = Array.length cps
  if len < 20 then Left ("Invalid datetime: " <> s)
  else do
    d <- parseDateAt cps 0
    case Array.index cps 10 of
      Just sep | sep == 84 || sep == 116 || sep == 32 -> do
        r <- parseTimeAt cps len 11
        case Array.index cps r.next of
          Just c | (c == 90 || c == 122) && r.next + 1 == len ->
            Right (TomlOffsetDateTime d r.time OffsetUtc)
          Just c | (c == 43 || c == 45) && r.next + 6 == len && Array.index cps (r.next + 3) == Just 58 ->
            case parseFixedInt cps (r.next + 1) 2, parseFixedInt cps (r.next + 4) 2 of
              Just oh, Just om ->
                if isValidOffset oh om then
                  Right (TomlOffsetDateTime d r.time (OffsetHM (c == 45) oh om))
                else
                  Left ("Timezone offset out of range: " <> s)
              _, _ -> Left ("Invalid datetime offset: " <> s)
          _ -> Left ("Invalid datetime offset: " <> s)
      _ -> Left ("Invalid datetime separator: " <> s)
