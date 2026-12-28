module Test.Json
  ( SpecExample
  , parseSpecJson
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as Ref
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Partial.Unsafe (unsafePartial)
import CMark.Scanner (fromCodes, toCodes)

type SpecExample =
  { example :: Int
  , section :: String
  , markdown :: String
  , html :: String
  }

hexVal :: Int -> Int
hexVal c
  | c >= 48 && c <= 57 = c - 48
  | c >= 65 && c <= 70 = c - 55
  | c >= 97 && c <= 102 = c - 87
  | otherwise = -1

parseSpecJson :: String -> Either String (Array SpecExample)
parseSpecJson input =
  let
    codes = toCodes input
    len = Array.length codes
    at i = if i < len then unsafePartial (Array.unsafeIndex codes i) else -1

    skipWs i
      | i < len && (at i == 32 || at i == 9 || at i == 10 || at i == 13) = skipWs (i + 1)
      | otherwise = i

    parseHex4 i =
      let
        d0 = hexVal (at i)
        d1 = hexVal (at (i + 1))
        d2 = hexVal (at (i + 2))
        d3 = hexVal (at (i + 3))
      in
        if d0 < 0 || d1 < 0 || d2 < 0 || d3 < 0 then Nothing
        else Just (d0 * 4096 + d1 * 256 + d2 * 16 + d3)

    parseString pos =
      if at pos /= 34 then Left ("Expected '\"' at " <> show pos)
      else ST.run do
        buf <- STArray.new
        iRef <- Ref.new (pos + 1)
        errRef <- Ref.new (Nothing :: Maybe String)
        doneRef <- Ref.new false
        ST.while (map not (Ref.read doneRef)) do
          i <- Ref.read iRef
          if i >= len then do
            void (Ref.write (Just "Unterminated JSON string") errRef)
            void (Ref.write true doneRef)
          else do
            let c = at i
            if c == 34 then do
              void (Ref.write (i + 1) iRef)
              void (Ref.write true doneRef)
            else if c == 92 then do
              let e = at (i + 1)
              if e == 34 then do
                void (STArray.push 34 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 92 then do
                void (STArray.push 92 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 47 then do
                void (STArray.push 47 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 98 then do
                void (STArray.push 8 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 102 then do
                void (STArray.push 12 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 110 then do
                void (STArray.push 10 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 114 then do
                void (STArray.push 13 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 116 then do
                void (STArray.push 9 buf)
                void (Ref.write (i + 2) iRef)
              else if e == 117 then
                case parseHex4 (i + 2) of
                  Nothing -> do
                    void (Ref.write (Just ("Invalid \\u escape at " <> show i)) errRef)
                    void (Ref.write true doneRef)
                  Just u1 ->
                    if u1 >= 0xD800 && u1 <= 0xDBFF && at (i + 6) == 92 && at (i + 7) == 117 then
                      case parseHex4 (i + 8) of
                        Just u2 | u2 >= 0xDC00 && u2 <= 0xDFFF -> do
                          let cp = 0x10000 + (u1 - 0xD800) * 1024 + (u2 - 0xDC00)
                          void (STArray.push cp buf)
                          void (Ref.write (i + 12) iRef)
                        _ -> do
                          void (STArray.push u1 buf)
                          void (Ref.write (i + 6) iRef)
                    else do
                      void (STArray.push u1 buf)
                      void (Ref.write (i + 6) iRef)
              else do
                void (Ref.write (Just ("Unknown escape at " <> show i)) errRef)
                void (Ref.write true doneRef)
            else do
              void (STArray.push c buf)
              void (Ref.write (i + 1) iRef)
        err <- Ref.read errRef
        case err of
          Just e -> pure (Left e)
          Nothing -> do
            arr <- STArray.unsafeFreeze buf
            nextIdx <- Ref.read iRef
            pure (Right { val: fromCodes arr, next: nextIdx })

    parseInt pos = go pos 0 false
      where
      go i acc neg
        | i == pos && at i == 45 = go (i + 1) 0 true
        | i < len && at i >= 48 && at i <= 57 = go (i + 1) (acc * 10 + (at i - 48)) neg
        | otherwise = Right { val: if neg then -acc else acc, next: i }

    skipValue pos =
      let
        p = skipWs pos
        c = at p
      in
        if c == 34 then case parseString p of
          Left err -> Left err
          Right r -> Right r.next
        else if c == 123 then skipObject (p + 1)
        else if c == 91 then skipArray (p + 1)
        else skipPrimitive p

    skipPrimitive i
      | i >= len = Right i
      | otherwise =
          let c = at i
          in
            if c == 44 || c == 93 || c == 125 || c == 32 || c == 9 || c == 10 || c == 13 then Right i
            else skipPrimitive (i + 1)

    skipObject pos =
      let p = skipWs pos
      in
        if at p == 125 then Right (p + 1)
        else go p
      where
      go i = case parseString (skipWs i) of
        Left err -> Left err
        Right k ->
          let p1 = skipWs k.next
          in
            if at p1 /= 58 then Left ("Expected ':' at " <> show p1)
            else case skipValue (p1 + 1) of
              Left err -> Left err
              Right p2 ->
                let p3 = skipWs p2
                in
                  if at p3 == 44 then go (p3 + 1)
                  else if at p3 == 125 then Right (p3 + 1)
                  else Left ("Expected ',' or '}' at " <> show p3)

    skipArray pos =
      let p = skipWs pos
      in
        if at p == 93 then Right (p + 1)
        else go p
      where
      go i = case skipValue i of
        Left err -> Left err
        Right p1 ->
          let p2 = skipWs p1
          in
            if at p2 == 44 then go (p2 + 1)
            else if at p2 == 93 then Right (p2 + 1)
            else Left ("Expected ',' or ']' at " <> show p2)

    parseExampleObj pos =
      let p0 = skipWs pos
      in
        if at p0 /= 123 then Left ("Expected '{' at " <> show p0)
        else go (skipWs (p0 + 1)) { example: 0, section: "", markdown: "", html: "" }
      where
      go i acc =
        if at i == 125 then Right { val: acc, next: i + 1 }
        else case parseString i of
          Left err -> Left err
          Right k ->
            let p1 = skipWs k.next
            in
              if at p1 /= 58 then Left ("Expected ':' at " <> show p1)
              else
                let vStart = skipWs (p1 + 1)
                in
                  case k.val of
                    "example" -> case parseInt vStart of
                      Left err -> Left err
                      Right r -> finishField r.next (acc { example = r.val })
                    "section" -> case parseString vStart of
                      Left err -> Left err
                      Right r -> finishField r.next (acc { section = r.val })
                    "markdown" -> case parseString vStart of
                      Left err -> Left err
                      Right r -> finishField r.next (acc { markdown = r.val })
                    "html" -> case parseString vStart of
                      Left err -> Left err
                      Right r -> finishField r.next (acc { html = r.val })
                    _ -> case skipValue vStart of
                      Left err -> Left err
                      Right next -> finishField next acc

      finishField next acc =
        let p = skipWs next
        in
          if at p == 44 then go (skipWs (p + 1)) acc
          else if at p == 125 then Right { val: acc, next: p + 1 }
          else Left ("Expected ',' or '}' at " <> show p)

    pStart = skipWs 0
  in
    if at pStart /= 91 then Left "Expected '[' at start of spec.json"
    else ST.run do
      out <- STArray.new
      iRef <- Ref.new (skipWs (pStart + 1))
      errRef <- Ref.new (Nothing :: Maybe String)
      doneRef <- Ref.new false
      ST.while (map not (Ref.read doneRef)) do
        i <- Ref.read iRef
        if at i == 93 then
          void (Ref.write true doneRef)
        else case parseExampleObj i of
          Left err -> do
            void (Ref.write (Just err) errRef)
            void (Ref.write true doneRef)
          Right r -> do
            void (STArray.push r.val out)
            let pNext = skipWs r.next
            if at pNext == 44 then
              void (Ref.write (skipWs (pNext + 1)) iRef)
            else if at pNext == 93 then
              void (Ref.write true doneRef)
            else do
              void (Ref.write (Just ("Expected ',' or ']' at " <> show pNext)) errRef)
              void (Ref.write true doneRef)
      err <- Ref.read errRef
      case err of
        Just e -> pure (Left e)
        Nothing -> map Right (STArray.unsafeFreeze out)
