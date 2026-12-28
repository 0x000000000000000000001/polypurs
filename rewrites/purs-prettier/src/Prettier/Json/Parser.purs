module Prettier.Json.Parser
  ( parseJson
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Prettier.Json.Ast (JsonMember, JsonValue(..), normalizeNumber)

data Container h
  = InArray (STArray.STArray h JsonValue)
  | InObject (STArray.STArray h JsonMember) Boolean String

data ParseStep
  = ExpectValue
  | ExpectAfterValue
  | ExpectObjectKeyStart
  | ExpectObjectKeyNext

-- | Iterative RFC 8259 JSON parser preserving exact raw string literals and
-- | Prettier-normalized numeric literals. Uses an explicit `STArray` container
-- | stack so arbitrarily deep JSON never overflows the call stack, and indexes
-- | a pre-split UTF-16 code-unit array (`CU.toCharArray`) for guaranteed O(N)
-- | scanning across UTF-8/UTF-16 runtimes (including >64 KB inputs on `phpurs`).
parseJson :: String -> Either String JsonValue
parseJson src = ST.run do
  let chars = CU.toCharArray src
  let len = Array.length chars
  posRef <- STRef.new 0
  stepRef <- STRef.new ExpectValue
  errRef <- STRef.new (Nothing :: Maybe String)
  valRef <- STRef.new (Nothing :: Maybe JsonValue)
  stack <- STArray.new
  let
    charAtIdx p = Array.index chars p
    sliceStr start end = CU.fromCharArray (Array.slice start end chars)

    fail msg = do
      _ <- STRef.write (Just msg) errRef
      pure unit

    skipWs :: ST.ST _ Boolean
    skipWs = do
      done <- STRef.new false
      sawNl <- STRef.new false
      ST.while
        ( do
            d <- STRef.read done
            p <- STRef.read posRef
            pure (not d && p < len)
        )
        do
          p <- STRef.read posRef
          case charAtIdx p of
            Just ch ->
              let c = toCharCode ch
              in if c == 0x20 || c == 0x09 then do
                   _ <- STRef.write (p + 1) posRef
                   pure unit
                 else if c == 0x0A || c == 0x0D then do
                   _ <- STRef.write true sawNl
                   _ <- STRef.write (p + 1) posRef
                   pure unit
                 else do
                   _ <- STRef.write true done
                   pure unit
            Nothing -> do
              _ <- STRef.write true done
              pure unit
      STRef.read sawNl

    scanString :: Int -> ST.ST _ (Either String String)
    scanString start = do
      _ <- STRef.write (start + 1) posRef
      strDone <- STRef.new false
      strErr <- STRef.new (Nothing :: Maybe String)
      ST.while
        ( do
            d <- STRef.read strDone
            e <- STRef.read strErr
            p <- STRef.read posRef
            pure (not d && e == Nothing && p < len)
        )
        do
          p <- STRef.read posRef
          case charAtIdx p of
            Nothing -> do
              _ <- STRef.write (Just "Unterminated string") strErr
              pure unit
            Just ch -> do
              let c = toCharCode ch
              if c == 0x22 then do
                _ <- STRef.write (p + 1) posRef
                _ <- STRef.write true strDone
                pure unit
              else if c < 0x20 then do
                _ <- STRef.write (Just ("Unescaped control character in string at " <> show p)) strErr
                pure unit
              else if c == 0x5C then do
                let p1 = p + 1
                if p1 >= len then do
                  _ <- STRef.write (Just "Unterminated escape in string") strErr
                  pure unit
                else case charAtIdx p1 of
                  Nothing -> do
                    _ <- STRef.write (Just "Unterminated escape in string") strErr
                    pure unit
                  Just esc -> do
                    let ec = toCharCode esc
                    if ec == 0x22 || ec == 0x5C || ec == 0x2F || ec == 0x62 || ec == 0x66 || ec == 0x6E || ec == 0x72 || ec == 0x74 then do
                      _ <- STRef.write (p + 2) posRef
                      pure unit
                    else if ec == 0x75 then do
                      if p + 5 >= len then do
                        _ <- STRef.write (Just "Incomplete unicode escape") strErr
                        pure unit
                      else if isHexAt chars (p + 2) && isHexAt chars (p + 3) && isHexAt chars (p + 4) && isHexAt chars (p + 5) then do
                        _ <- STRef.write (p + 6) posRef
                        pure unit
                      else do
                        _ <- STRef.write (Just ("Invalid unicode escape at " <> show p)) strErr
                        pure unit
                    else do
                      _ <- STRef.write (Just ("Invalid escape sequence at " <> show p)) strErr
                      pure unit
              else do
                _ <- STRef.write (p + 1) posRef
                pure unit
      mErr <- STRef.read strErr
      d <- STRef.read strDone
      case mErr of
        Just e -> pure (Left e)
        Nothing ->
          if d then do
            end <- STRef.read posRef
            pure (Right (sliceStr start end))
          else
            pure (Left "Unterminated string")

    scanNumber :: Int -> ST.ST _ (Either String String)
    scanNumber start = do
      let
        p1 = case charAtIdx start of
          Just ch | toCharCode ch == 0x2D -> start + 1
          _ -> start
      if p1 >= len then pure (Left ("Invalid number at " <> show start))
      else case charAtIdx p1 of
        Nothing -> pure (Left ("Invalid number at " <> show start))
        Just ch0 -> do
          let c0 = toCharCode ch0
          if not (isDigit c0) then
            pure (Left ("Invalid number at " <> show start))
          else do
            let
              intEnd =
                if c0 == 0x30 then
                  let pNext = p1 + 1
                  in case charAtIdx pNext of
                    Just chN | isDigit (toCharCode chN) -> -1
                    _ -> pNext
                else
                  advanceDigits chars (p1 + 1) len
            if intEnd < 0 then
              pure (Left ("Leading zero in number at " <> show start))
            else do
              let
                fracRes = case charAtIdx intEnd of
                  Just ch | toCharCode ch == 0x2E ->
                    let fStart = intEnd + 1
                    in case charAtIdx fStart of
                      Just fd | isDigit (toCharCode fd) -> advanceDigits chars (fStart + 1) len
                      _ -> -1
                  _ -> intEnd
              if fracRes < 0 then
                pure (Left ("Invalid fractional part in number at " <> show start))
              else do
                let
                  expRes = case charAtIdx fracRes of
                    Just ch | toCharCode ch == 0x65 || toCharCode ch == 0x45 ->
                      let
                        e1 = fracRes + 1
                        e2 = case charAtIdx e1 of
                          Just sc | toCharCode sc == 0x2B || toCharCode sc == 0x2D -> e1 + 1
                          _ -> e1
                      in
                        case charAtIdx e2 of
                          Just ed | isDigit (toCharCode ed) -> advanceDigits chars (e2 + 1) len
                          _ -> -1
                    _ -> fracRes
                if expRes < 0 then
                  pure (Left ("Invalid exponent in number at " <> show start))
                else do
                  _ <- STRef.write expRes posRef
                  pure (Right (normalizeNumber (sliceStr start expRes)))

    pushCompleted :: JsonValue -> ST.ST _ Unit
    pushCompleted v = do
      mTop <- STArray.pop stack
      case mTop of
        Nothing -> do
          _ <- STRef.write (Just v) valRef
          _ <- STRef.write ExpectAfterValue stepRef
          pure unit
        Just (InArray elems) -> do
          _ <- STArray.push v elems
          _ <- STArray.push (InArray elems) stack
          _ <- STRef.write ExpectAfterValue stepRef
          pure unit
        Just (InObject members isMulti key) -> do
          _ <- STArray.push { key, value: v } members
          _ <- STArray.push (InObject members isMulti "") stack
          _ <- STRef.write ExpectAfterValue stepRef
          pure unit

  ST.while
    ( do
        e <- STRef.read errRef
        v <- STRef.read valRef
        pure (e == Nothing && v == Nothing)
    )
    do
      sawNl <- skipWs
      step <- STRef.read stepRef
      p <- STRef.read posRef
      case step of
        ExpectValue ->
          if p >= len then fail "Unexpected end of JSON input"
          else case charAtIdx p of
            Nothing -> fail "Unexpected end of JSON input"
            Just ch -> do
              let c = toCharCode ch
              if c == 0x7B then do -- '{'
                _ <- STRef.write (p + 1) posRef
                _ <- STRef.write ExpectObjectKeyStart stepRef
                pure unit
              else if c == 0x5B then do -- '['
                _ <- STRef.write (p + 1) posRef
                _ <- skipWs
                p2 <- STRef.read posRef
                case charAtIdx p2 of
                  Just ch2 | toCharCode ch2 == 0x5D -> do
                    _ <- STRef.write (p2 + 1) posRef
                    pushCompleted (JArray [])
                  _ -> do
                    arr <- STArray.new
                    _ <- STArray.push (InArray arr) stack
                    _ <- STRef.write ExpectValue stepRef
                    pure unit
              else if c == 0x22 then do -- '"'
                res <- scanString p
                case res of
                  Left e -> fail e
                  Right s -> pushCompleted (JString s)
              else if c == 0x74 then do -- 'true'
                if sliceStr p (p + 4) == "true" then do
                  _ <- STRef.write (p + 4) posRef
                  pushCompleted (JBool true)
                else
                  fail ("Unexpected token at " <> show p)
              else if c == 0x66 then do -- 'false'
                if sliceStr p (p + 5) == "false" then do
                  _ <- STRef.write (p + 5) posRef
                  pushCompleted (JBool false)
                else
                  fail ("Unexpected token at " <> show p)
              else if c == 0x6E then do -- 'null'
                if sliceStr p (p + 4) == "null" then do
                  _ <- STRef.write (p + 4) posRef
                  pushCompleted JNull
                else
                  fail ("Unexpected token at " <> show p)
              else if c == 0x2D || isDigit c then do
                res <- scanNumber p
                case res of
                  Left e -> fail e
                  Right num -> pushCompleted (JNumber num)
              else
                fail ("Unexpected character at " <> show p)

        ExpectObjectKeyStart ->
          if p >= len then fail "Unterminated object"
          else case charAtIdx p of
            Just ch | toCharCode ch == 0x7D -> do -- '}'
              _ <- STRef.write (p + 1) posRef
              pushCompleted (JObject false [])
            Just ch | toCharCode ch == 0x22 -> do -- '"'
              res <- scanString p
              case res of
                Left e -> fail e
                Right k -> do
                  _ <- skipWs
                  pColon <- STRef.read posRef
                  case charAtIdx pColon of
                    Just cc | toCharCode cc == 0x3A -> do
                      _ <- STRef.write (pColon + 1) posRef
                      members <- STArray.new
                      _ <- STArray.push (InObject members sawNl k) stack
                      _ <- STRef.write ExpectValue stepRef
                      pure unit
                    _ -> fail ("Expected ':' after object key at " <> show pColon)
            _ -> fail ("Expected string key or '}' at " <> show p)

        ExpectObjectKeyNext ->
          if p >= len then fail "Expected object key"
          else case charAtIdx p of
            Just ch | toCharCode ch == 0x22 -> do
              res <- scanString p
              case res of
                Left e -> fail e
                Right k -> do
                  _ <- skipWs
                  pColon <- STRef.read posRef
                  case charAtIdx pColon of
                    Just cc | toCharCode cc == 0x3A -> do
                      _ <- STRef.write (pColon + 1) posRef
                      mTop <- STArray.pop stack
                      case mTop of
                        Just (InObject members isMulti _) -> do
                          _ <- STArray.push (InObject members isMulti k) stack
                          _ <- STRef.write ExpectValue stepRef
                          pure unit
                        _ -> fail "Internal object stack mismatch"
                    _ -> fail ("Expected ':' after object key at " <> show pColon)
            _ -> fail ("Expected string key after ',' at " <> show p)

        ExpectAfterValue -> do
          mTop <- STArray.pop stack
          case mTop of
            Nothing -> fail "Internal parser error: empty stack"
            Just (InArray elems) ->
              if p >= len then fail "Unterminated array"
              else case charAtIdx p of
                Just ch | toCharCode ch == 0x2C -> do -- ','
                  _ <- STRef.write (p + 1) posRef
                  _ <- STArray.push (InArray elems) stack
                  _ <- STRef.write ExpectValue stepRef
                  pure unit
                Just ch | toCharCode ch == 0x5D -> do -- ']'
                  _ <- STRef.write (p + 1) posRef
                  frozen <- STArray.unsafeFreeze elems
                  pushCompleted (JArray frozen)
                _ -> fail ("Expected ',' or ']' in array at " <> show p)
            Just (InObject members isMulti _) ->
              if p >= len then fail "Unterminated object"
              else case charAtIdx p of
                Just ch | toCharCode ch == 0x2C -> do -- ','
                  _ <- STRef.write (p + 1) posRef
                  _ <- STArray.push (InObject members isMulti "") stack
                  _ <- STRef.write ExpectObjectKeyNext stepRef
                  pure unit
                Just ch | toCharCode ch == 0x7D -> do -- '}'
                  _ <- STRef.write (p + 1) posRef
                  frozen <- STArray.unsafeFreeze members
                  pushCompleted (JObject isMulti frozen)
                _ -> fail ("Expected ',' or '}' in object at " <> show p)

  mErr <- STRef.read errRef
  case mErr of
    Just e -> pure (Left e)
    Nothing -> do
      _ <- skipWs
      pEnd <- STRef.read posRef
      if pEnd < len then
        pure (Left ("Unexpected trailing token at " <> show pEnd))
      else do
        mVal <- STRef.read valRef
        case mVal of
          Just v -> pure (Right v)
          Nothing -> pure (Left "Empty JSON input")

isDigit :: Int -> Boolean
isDigit c = c >= 0x30 && c <= 0x39

isHexAt :: Array Char -> Int -> Boolean
isHexAt chars idx = case Array.index chars idx of
  Nothing -> false
  Just ch ->
    let c = toCharCode ch
    in (c >= 0x30 && c <= 0x39) || (c >= 0x41 && c <= 0x46) || (c >= 0x61 && c <= 0x66)

advanceDigits :: Array Char -> Int -> Int -> Int
advanceDigits chars i len
  | i >= len = i
  | otherwise = case Array.index chars i of
      Just ch | isDigit (toCharCode ch) -> advanceDigits chars (i + 1) len
      _ -> i
