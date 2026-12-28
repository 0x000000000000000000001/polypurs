module Jinja.Json
  ( parseJson
  , parseJsonStringMap
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String as String
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Jinja.Value (JVal(..), mkDict)
import Partial.Unsafe (unsafePartial)

type JsonParser =
  { src :: String
  , cs :: Array Char
  , len :: Int
  }

parseJson :: String -> Either String JVal
parseJson src =
  let
    cs = CU.toCharArray src
    p = { src, cs, len: Array.length cs }
    i0 = skipWs p 0
  in
    case parseVal p i0 of
      Left err -> Left err
      Right { val, pos } ->
        let iEnd = skipWs p pos
        in
          if iEnd == p.len then Right val
          else Left ("Unexpected trailing JSON content at index " <> show iEnd)

parseJsonStringMap :: String -> Either String (Map String String)
parseJsonStringMap src = do
  val <- parseJson src
  case val of
    JDict ps _ ->
      let
        go acc (Tuple k v) = case v of
          JString s -> Right (Map.insert k s acc)
          _ -> Left ("Expected string value for key '" <> k <> "'")
      in
        Array.foldM go Map.empty ps
    _ -> Left "Expected top-level JSON object"

codeAt :: JsonParser -> Int -> Int
codeAt p i =
  if i >= 0 && i < p.len then
    toCharCode (unsafePartial (Array.unsafeIndex p.cs i))
  else
    -1

skipWs :: JsonParser -> Int -> Int
skipWs p start = tailRec go start
  where
  go i
    | i >= p.len = Done i
    | otherwise =
        let c = codeAt p i
        in if c == 0x20 || c == 0x09 || c == 0x0A || c == 0x0D then Loop (i + 1) else Done i

parseVal :: JsonParser -> Int -> Either String { val :: JVal, pos :: Int }
parseVal p i0 =
  let i = skipWs p i0
  in
    if i >= p.len then Left "Unexpected end of JSON input"
    else
      let c = codeAt p i
      in case c of
        0x22 -> case parseStr p i of
          Left err -> Left err
          Right r -> Right { val: JString r.str, pos: r.pos }
        0x5B -> parseArray p i
        0x7B -> parseObject p i
        0x74 -> -- true
          if CU.slice i (i + 4) p.src == "true" then Right { val: JBool true, pos: i + 4 }
          else Left ("Invalid JSON token at " <> show i)
        0x66 -> -- false
          if CU.slice i (i + 5) p.src == "false" then Right { val: JBool false, pos: i + 5 }
          else Left ("Invalid JSON token at " <> show i)
        0x6E -> -- null
          if CU.slice i (i + 4) p.src == "null" then Right { val: JNull, pos: i + 4 }
          else Left ("Invalid JSON token at " <> show i)
        _ ->
          if c == 0x2D || (c >= 0x30 && c <= 0x39) then parseNum p i
          else Left ("Unexpected JSON character at " <> show i)

parseStr :: JsonParser -> Int -> Either String { str :: String, pos :: Int }
parseStr p start =
  let
    -- Fast path: scan for closing '"' with no escapes
    fastEnd = scanPlainJsonStr p (start + 1)
  in
    if fastEnd >= 0 then
      Right { str: CU.slice (start + 1) fastEnd p.src, pos: fastEnd + 1 }
    else
      parseStrSlow p (start + 1)

scanPlainJsonStr :: JsonParser -> Int -> Int
scanPlainJsonStr p start = tailRec go start
  where
  go i
    | i >= p.len = Done (-1)
    | otherwise =
        let c = codeAt p i
        in
          if c == 0x22 then Done i
          else if c == 0x5C || c < 0x20 then Done (-1)
          else Loop (i + 1)

parseStrSlow :: JsonParser -> Int -> Either String { str :: String, pos :: Int }
parseStrSlow p start =
  ST.run do
    out <- STArray.new
    iRef <- STRef.new start
    runRef <- STRef.new start
    errRef <- STRef.new (Nothing :: Maybe String)
    doneRef <- STRef.new false
    ST.while
      ( do
          i <- STRef.read iRef
          d <- STRef.read doneRef
          e <- STRef.read errRef
          pure (i < p.len && not d && e == Nothing)
      )
      do
        i <- STRef.read iRef
        let c = codeAt p i
        if c == 0x22 then do
          rs <- STRef.read runRef
          when (i > rs) (void (STArray.push (CU.slice rs i p.src) out))
          _ <- STRef.write (i + 1) iRef
          void (STRef.write true doneRef)
        else if c == 0x5C then do
          rs <- STRef.read runRef
          when (i > rs) (void (STArray.push (CU.slice rs i p.src) out))
          if i + 1 >= p.len then
            void (STRef.write (Just "Unterminated escape in JSON string") errRef)
          else do
            let esc = codeAt p (i + 1)
            case esc of
              0x22 -> pushAndAdvance out iRef runRef "\"" (i + 2)
              0x5C -> pushAndAdvance out iRef runRef "\\" (i + 2)
              0x2F -> pushAndAdvance out iRef runRef "/" (i + 2)
              0x62 -> pushAndAdvance out iRef runRef "\x08" (i + 2)
              0x66 -> pushAndAdvance out iRef runRef "\x0C" (i + 2)
              0x6E -> pushAndAdvance out iRef runRef "\n" (i + 2)
              0x72 -> pushAndAdvance out iRef runRef "\r" (i + 2)
              0x74 -> pushAndAdvance out iRef runRef "\t" (i + 2)
              0x75 -> case parseHex4 p (i + 2) of
                Nothing -> void (STRef.write (Just "Invalid \\u escape in JSON string") errRef)
                Just u1 ->
                  if u1 >= 0xD800 && u1 <= 0xDBFF && i + 11 < p.len && codeAt p (i + 6) == 0x5C && codeAt p (i + 7) == 0x75 then
                    case parseHex4 p (i + 8) of
                      Just u2 | u2 >= 0xDC00 && u2 <= 0xDFFF ->
                        let cp = 0x10000 + ((u1 - 0xD800) * 0x400) + (u2 - 0xDC00)
                        in pushAndAdvance out iRef runRef (cpStr cp) (i + 12)
                      _ -> pushAndAdvance out iRef runRef (cpStr u1) (i + 6)
                  else
                    pushAndAdvance out iRef runRef (cpStr u1) (i + 6)
              _ -> void (STRef.write (Just "Unknown JSON escape") errRef)
        else
          void (STRef.write (i + 1) iRef)
    e <- STRef.read errRef
    d <- STRef.read doneRef
    pos <- STRef.read iRef
    case e of
      Just err -> pure (Left err)
      Nothing ->
        if not d then pure (Left "Unterminated JSON string")
        else do
          parts <- STArray.unsafeFreeze out
          pure (Right { str: String.joinWith "" parts, pos })
  where
  pushAndAdvance :: forall r. STArray.STArray r String -> STRef.STRef r Int -> STRef.STRef r Int -> String -> Int -> ST.ST r Unit
  pushAndAdvance out iRef runRef s nextI = do
    _ <- STArray.push s out
    _ <- STRef.write nextI iRef
    void (STRef.write nextI runRef)

parseHex4 :: JsonParser -> Int -> Maybe Int
parseHex4 p start =
  if start + 4 > p.len then Nothing
  else do
    d0 <- hexVal (codeAt p start)
    d1 <- hexVal (codeAt p (start + 1))
    d2 <- hexVal (codeAt p (start + 2))
    d3 <- hexVal (codeAt p (start + 3))
    pure (d0 * 4096 + d1 * 256 + d2 * 16 + d3)

hexVal :: Int -> Maybe Int
hexVal c
  | c >= 0x30 && c <= 0x39 = Just (c - 0x30)
  | c >= 0x61 && c <= 0x66 = Just (c - 0x61 + 10)
  | c >= 0x41 && c <= 0x46 = Just (c - 0x41 + 10)
  | otherwise = Nothing

cpStr :: Int -> String
cpStr n = case toEnum n of
  Just cp -> CP.singleton cp
  Nothing -> ""

parseNum :: JsonParser -> Int -> Either String { val :: JVal, pos :: Int }
parseNum p start =
  let
    end = scanNum p start
    raw = CU.slice start end p.src
    isFloat = scanIsFloat p start end
  in
    if isFloat then
      case Number.fromString raw of
        Just f -> Right { val: JFloat f, pos: end }
        Nothing -> Left ("Invalid JSON float: " <> raw)
    else
      case Int.fromString raw of
        Just n -> Right { val: JInt n, pos: end }
        Nothing -> case Number.fromString raw of
          Just f -> Right { val: JFloat f, pos: end }
          Nothing -> Left ("Invalid JSON number: " <> raw)

scanNum :: JsonParser -> Int -> Int
scanNum p start = tailRec go start
  where
  go i
    | i >= p.len = Done i
    | otherwise =
        let c = codeAt p i
        in
          if (c >= 0x30 && c <= 0x39) || c == 0x2D || c == 0x2B || c == 0x2E || c == 0x65 || c == 0x45 then
            Loop (i + 1)
          else
            Done i

scanIsFloat :: JsonParser -> Int -> Int -> Boolean
scanIsFloat p start end = tailRec go start
  where
  go i
    | i >= end = Done false
    | otherwise =
        let c = codeAt p i
        in if c == 0x2E || c == 0x65 || c == 0x45 then Done true else Loop (i + 1)

parseArray :: JsonParser -> Int -> Either String { val :: JVal, pos :: Int }
parseArray p start =
  let i1 = skipWs p (start + 1)
  in
    if i1 < p.len && codeAt p i1 == 0x5D then
      Right { val: JList [], pos: i1 + 1 }
    else
      ST.run do
        arr <- STArray.new
        posRef <- STRef.new i1
        errRef <- STRef.new (Nothing :: Maybe String)
        doneRef <- STRef.new false
        ST.while
          ( do
              d <- STRef.read doneRef
              e <- STRef.read errRef
              pure (not d && e == Nothing)
          )
          do
            pos <- STRef.read posRef
            case parseVal p pos of
              Left err -> void (STRef.write (Just err) errRef)
              Right r -> do
                _ <- STArray.push r.val arr
                let next = skipWs p r.pos
                if next < p.len && codeAt p next == 0x2C then
                  void (STRef.write (skipWs p (next + 1)) posRef)
                else if next < p.len && codeAt p next == 0x5D then do
                  _ <- STRef.write (next + 1) posRef
                  void (STRef.write true doneRef)
                else
                  void (STRef.write (Just ("Expected ',' or ']' in JSON array at " <> show next)) errRef)
        e <- STRef.read errRef
        pos <- STRef.read posRef
        case e of
          Just err -> pure (Left err)
          Nothing -> do
            xs <- STArray.unsafeFreeze arr
            pure (Right { val: JList xs, pos })

parseObject :: JsonParser -> Int -> Either String { val :: JVal, pos :: Int }
parseObject p start =
  let i1 = skipWs p (start + 1)
  in
    if i1 < p.len && codeAt p i1 == 0x7D then
      Right { val: JDict [] Map.empty, pos: i1 + 1 }
    else
      ST.run do
        arr <- STArray.new
        posRef <- STRef.new i1
        errRef <- STRef.new (Nothing :: Maybe String)
        doneRef <- STRef.new false
        ST.while
          ( do
              d <- STRef.read doneRef
              e <- STRef.read errRef
              pure (not d && e == Nothing)
          )
          do
            pos <- STRef.read posRef
            if pos >= p.len || codeAt p pos /= 0x22 then
              void (STRef.write (Just ("Expected JSON object key string at " <> show pos)) errRef)
            else
              case parseStr p pos of
                Left err -> void (STRef.write (Just err) errRef)
                Right kr -> do
                  let colonPos = skipWs p kr.pos
                  if colonPos >= p.len || codeAt p colonPos /= 0x3A then
                    void (STRef.write (Just ("Expected ':' in JSON object at " <> show colonPos)) errRef)
                  else
                    case parseVal p (colonPos + 1) of
                      Left err -> void (STRef.write (Just err) errRef)
                      Right vr -> do
                        _ <- STArray.push (Tuple kr.str vr.val) arr
                        let next = skipWs p vr.pos
                        if next < p.len && codeAt p next == 0x2C then
                          void (STRef.write (skipWs p (next + 1)) posRef)
                        else if next < p.len && codeAt p next == 0x7D then do
                          _ <- STRef.write (next + 1) posRef
                          void (STRef.write true doneRef)
                        else
                          void (STRef.write (Just ("Expected ',' or '}' in JSON object at " <> show next)) errRef)
        e <- STRef.read errRef
        pos <- STRef.read posRef
        case e of
          Just err -> pure (Left err)
          Nothing -> do
            ps <- STArray.unsafeFreeze arr
            pure (Right { val: mkDict ps, pos })
