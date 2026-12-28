module Pygments.Internal.Json
  ( JsonVal(..)
  , parseJson
  , lookupField
  , encodeJsonString
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (fromCharCode, toCharCode)
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Pygments.Engine (atEnd, toCodeArray)

data JsonVal
  = JNull
  | JBool Boolean
  | JNum String
  | JStr String
  | JArr (Array JsonVal)
  | JObj (Array (Tuple String JsonVal))

lookupField :: String -> Array (Tuple String JsonVal) -> Maybe JsonVal
lookupField key pairs = tailRec go 0
  where
  len = Array.length pairs
  go i
    | i >= len = Done Nothing
    | otherwise =
        let Tuple k v = unsafePartial (Array.unsafeIndex pairs i)
        in if k == key then Done (Just v) else Loop (i + 1)

parseJson :: String -> Either String JsonVal
parseJson src =
  let
    codes = toCodeArray src
    len = Array.length codes
    p0 = skipWs codes 0 len
  in
    case parseVal src codes len p0 of
      Left err -> Left err
      Right (Tuple val p1) ->
        let p2 = skipWs codes p1 len
        in if p2 == len then Right val else Left ("Trailing garbage at " <> show p2)

skipWs :: Array Int -> Int -> Int -> Int
skipWs codes start len = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes i)
        in if c == 0x20 || c == 0x0A || c == 0x0D || c == 0x09 then Loop (i + 1) else Done i

parseVal :: String -> Array Int -> Int -> Int -> Either String (Tuple JsonVal Int)
parseVal src codes len pos
  | pos >= len = Left "Unexpected EOF"
  | otherwise =
      let c = unsafePartial (Array.unsafeIndex codes pos)
      in
        if c == 0x22 then -- '"'
          case parseStr src codes len (pos + 1) of
            Left err -> Left err
            Right (Tuple s nextP) -> Right (Tuple (JStr s) nextP)
        else if c == 0x5B then -- '['
          parseArr src codes len (pos + 1)
        else if c == 0x7B then -- '{'
          parseObj src codes len (pos + 1)
        else if c == 0x74 && pos + 4 <= len && CU.slice pos (pos + 4) src == "true" then
          Right (Tuple (JBool true) (pos + 4))
        else if c == 0x66 && pos + 5 <= len && CU.slice pos (pos + 5) src == "false" then
          Right (Tuple (JBool false) (pos + 5))
        else if c == 0x6E && pos + 4 <= len && CU.slice pos (pos + 4) src == "null" then
          Right (Tuple JNull (pos + 4))
        else if c == 0x2D || (c >= 0x30 && c <= 0x39) then
          let endP = scanNum codes pos len
          in Right (Tuple (JNum (CU.slice pos endP src)) endP)
        else
          Left ("Unexpected char code " <> show c <> " at " <> show pos)

scanNum :: Array Int -> Int -> Int -> Int
scanNum codes start len = tailRec go start
  where
  go i
    | i >= len = Done i
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes i)
        in
          if (c >= 0x30 && c <= 0x39) || c == 0x2D || c == 0x2B || c == 0x2E || c == 0x65 || c == 0x45 then
            Loop (i + 1)
          else Done i

parseStr :: String -> Array Int -> Int -> Int -> Either String (Tuple String Int)
parseStr src codes len start =
  let
    -- Fast path: scan for '"' or '\\'
    firstSpec = tailRec go start
      where
      go i
        | i >= len = Done (-1)
        | otherwise =
            let c = unsafePartial (Array.unsafeIndex codes i)
            in if c == 0x22 || c == 0x5C then Done i else Loop (i + 1)
  in
    if firstSpec < 0 then Left "Unterminated JSON string"
    else if unsafePartial (Array.unsafeIndex codes firstSpec) == 0x22 then
      Right (Tuple (CU.slice start firstSpec src) (firstSpec + 1))
    else
      parseStrEscaped src codes len start firstSpec

parseStrEscaped :: String -> Array Int -> Int -> Int -> Int -> Either String (Tuple String Int)
parseStrEscaped src codes len start firstEsc =
  tailRec go { i: firstEsc, segStart: start, parts: [] }
  where
  go st
    | st.i >= len = Done (Left "Unterminated JSON string")
    | otherwise =
        let c = unsafePartial (Array.unsafeIndex codes st.i)
        in
          if c == 0x22 then
            let
              finalParts =
                if st.i > st.segStart then Array.snoc st.parts (CU.slice st.segStart st.i src)
                else st.parts
            in Done (Right (Tuple (String.joinWith "" finalParts) (st.i + 1)))
          else if c == 0x5C then
            if st.i + 1 >= len then Done (Left "Trailing backslash in JSON string")
            else
              let
                parts1 =
                  if st.i > st.segStart then Array.snoc st.parts (CU.slice st.segStart st.i src)
                  else st.parts
                e = unsafePartial (Array.unsafeIndex codes (st.i + 1))
              in
                if e == 0x75 then -- \uXXXX (including UTF-16 surrogate pairs)
                  if st.i + 5 >= len then Done (Left "Truncated \\u escape")
                  else
                    let
                      v = hexVal (unsafePartial (Array.unsafeIndex codes (st.i + 2))) * 4096
                        + hexVal (unsafePartial (Array.unsafeIndex codes (st.i + 3))) * 256
                        + hexVal (unsafePartial (Array.unsafeIndex codes (st.i + 4))) * 16
                        + hexVal (unsafePartial (Array.unsafeIndex codes (st.i + 5)))
                    in
                      if v >= 0xD800 && v <= 0xDBFF && st.i + 11 < len && atEnd codes (st.i + 6) len == 0x5C && atEnd codes (st.i + 7) len == 0x75 then
                        let
                          lo = hexVal (atEnd codes (st.i + 8) len) * 4096
                            + hexVal (atEnd codes (st.i + 9) len) * 256
                            + hexVal (atEnd codes (st.i + 10) len) * 16
                            + hexVal (atEnd codes (st.i + 11) len)
                        in
                          if lo >= 0xDC00 && lo <= 0xDFFF then
                            let cpVal = 0x10000 + (v - 0xD800) * 1024 + (lo - 0xDC00)
                            in
                              case toEnum cpVal of
                                Nothing -> Done (Left "Invalid surrogate code point")
                                Just cp -> Loop { i: st.i + 12, segStart: st.i + 12, parts: Array.snoc parts1 (CP.singleton cp) }
                          else
                            case fromCharCode v of
                              Nothing -> Done (Left "Invalid \\u code unit")
                              Just ch -> Loop { i: st.i + 6, segStart: st.i + 6, parts: Array.snoc parts1 (CU.singleton ch) }
                      else
                        case fromCharCode v of
                          Nothing -> Done (Left "Invalid \\u code unit")
                          Just ch -> Loop { i: st.i + 6, segStart: st.i + 6, parts: Array.snoc parts1 (CU.singleton ch) }
                else
                  let
                    rep =
                      case e of
                        0x22 -> "\""
                        0x5C -> "\\"
                        0x2F -> "/"
                        0x62 -> "\x08"
                        0x66 -> "\x0C"
                        0x6E -> "\n"
                        0x72 -> "\r"
                        0x74 -> "\t"
                        _ -> CU.slice (st.i + 1) (st.i + 2) src
                  in Loop { i: st.i + 2, segStart: st.i + 2, parts: Array.snoc parts1 rep }
          else
            Loop { i: st.i + 1, segStart: st.segStart, parts: st.parts }

hexVal :: Int -> Int
hexVal c
  | c >= 0x30 && c <= 0x39 = c - 0x30
  | c >= 0x41 && c <= 0x46 = c - 0x41 + 10
  | c >= 0x61 && c <= 0x66 = c - 0x61 + 10
  | otherwise = 0

parseArr :: String -> Array Int -> Int -> Int -> Either String (Tuple JsonVal Int)
parseArr src codes len start =
  let p0 = skipWs codes start len
  in
    if atEnd codes p0 len == 0x5D then
      Right (Tuple (JArr []) (p0 + 1))
    else
      tailRec go { p: p0, acc: [] }
  where
  go st =
    case parseVal src codes len st.p of
      Left err -> Done (Left err)
      Right (Tuple v p1) ->
        let
          acc1 = Array.snoc st.acc v
          p2 = skipWs codes p1 len
        in
          if p2 >= len then Done (Left "Unterminated JSON array")
          else
            let c = unsafePartial (Array.unsafeIndex codes p2)
            in
              if c == 0x5D then Done (Right (Tuple (JArr acc1) (p2 + 1)))
              else if c == 0x2C then Loop { p: skipWs codes (p2 + 1) len, acc: acc1 }
              else Done (Left ("Expected ',' or ']' at " <> show p2))

parseObj :: String -> Array Int -> Int -> Int -> Either String (Tuple JsonVal Int)
parseObj src codes len start =
  let p0 = skipWs codes start len
  in
    if atEnd codes p0 len == 0x7D then
      Right (Tuple (JObj []) (p0 + 1))
    else
      tailRec go { p: p0, acc: [] }
  where
  go st
    | st.p >= len = Done (Left "Unterminated JSON object")
    | unsafePartial (Array.unsafeIndex codes st.p) /= 0x22 = Done (Left ("Expected string key at " <> show st.p))
    | otherwise =
        case parseStr src codes len (st.p + 1) of
          Left err -> Done (Left err)
          Right (Tuple k p1) ->
            let p2 = skipWs codes p1 len
            in
              if atEnd codes p2 len /= 0x3A then
                Done (Left ("Expected ':' at " <> show p2))
              else
                case parseVal src codes len (skipWs codes (p2 + 1) len) of
                  Left err -> Done (Left err)
                  Right (Tuple v p3) ->
                    let
                      acc1 = Array.snoc st.acc (Tuple k v)
                      p4 = skipWs codes p3 len
                    in
                      if p4 >= len then Done (Left "Unterminated JSON object")
                      else
                        let c = unsafePartial (Array.unsafeIndex codes p4)
                        in
                          if c == 0x7D then Done (Right (Tuple (JObj acc1) (p4 + 1)))
                          else if c == 0x2C then Loop { p: skipWs codes (p4 + 1) len, acc: acc1 }
                          else Done (Left ("Expected ',' or '}' at " <> show p4))

encodeJsonString :: String -> String
encodeJsonString s =
  let
    cs = CU.toCharArray s
    len = Array.length cs
  in
    ST.run do
      out <- STArray.new
      _ <- STArray.push "\"" out
      rsRef <- STRef.new 0
      ST.for 0 len \i -> do
        let c = toCharCode (unsafePartial (Array.unsafeIndex cs i))
        let
          esc =
            if c == 0x22 then Just "\\\""
            else if c == 0x5C then Just "\\\\"
            else if c == 0x08 then Just "\\b"
            else if c == 0x0C then Just "\\f"
            else if c == 0x0A then Just "\\n"
            else if c == 0x0D then Just "\\r"
            else if c == 0x09 then Just "\\t"
            else if c < 0x20 then Just ("\\u" <> padHex4 c)
            else Nothing
        case esc of
          Nothing -> pure unit
          Just rep -> do
            rs <- STRef.read rsRef
            when (i > rs) (void (STArray.push (CU.slice rs i s) out))
            _ <- STArray.push rep out
            void (STRef.write (i + 1) rsRef)
      rs <- STRef.read rsRef
      when (len > rs) (void (STArray.push (if rs == 0 then s else CU.slice rs len s) out))
      _ <- STArray.push "\"" out
      parts <- STArray.unsafeFreeze out
      pure (String.joinWith "" parts)

padHex4 :: Int -> String
padHex4 n =
  hexDigit ((n / 4096) `mod` 16)
    <> hexDigit ((n / 256) `mod` 16)
    <> hexDigit ((n / 16) `mod` 16)
    <> hexDigit (n `mod` 16)

hexDigit :: Int -> String
hexDigit d =
  case d of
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
