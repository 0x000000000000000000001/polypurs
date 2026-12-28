module Toml.Utf8
  ( decodeUtf8
  , stringToCodePoints
  , codePointsToString
  , codePointSliceToString
  , asciiSliceToString
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int.Bits ((.|.), (.&.), shl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodePoints as CP
import Data.String.CodeUnits as SCU
import Partial.Unsafe (unsafePartial)

unsafeIdx :: forall a. Array a -> Int -> a
unsafeIdx arr i = unsafePartial (Array.unsafeIndex arr i)

fallbackCp :: CP.CodePoint
fallbackCp = CP.codePointFromChar '?'

-- | 4x unrolled bitwise check that every byte in `bytes[0..len-1]` is valid 7-bit ASCII (0..127).
-- | Top-level functions avoid closure-capture overhead in Go/JS while running 4 bytes per step.
isAllAsciiBytes :: Array Int -> Int -> Int -> Boolean
isAllAsciiBytes bytes i0 len = isAllAsciiBytes4 bytes i0 (len - 3) len

isAllAsciiBytes4 :: Array Int -> Int -> Int -> Int -> Boolean
isAllAsciiBytes4 bytes i lim4 len
  | i < lim4 =
      let
        mask =
          unsafeIdx bytes i
            .|. unsafeIdx bytes (i + 1)
            .|. unsafeIdx bytes (i + 2)
            .|. unsafeIdx bytes (i + 3)
      in if (mask .&. (-128)) == 0 then isAllAsciiBytes4 bytes (i + 4) lim4 len
         else false
  | otherwise = isAllAsciiBytes1 bytes i len

isAllAsciiBytes1 :: Array Int -> Int -> Int -> Boolean
isAllAsciiBytes1 bytes i len
  | i >= len = true
  | otherwise =
      if (unsafeIdx bytes i .&. (-128)) == 0 then isAllAsciiBytes1 bytes (i + 1) len
      else false

-- | Pure self-tail-recursive check that every UTF-16 code unit in `s` is 7-bit ASCII.
isAllAsciiString :: String -> Int -> Int -> Boolean
isAllAsciiString s i len
  | i >= len = true
  | otherwise =
      case SCU.charAt i s of
        Nothing -> false
        Just ch ->
          if toCharCode ch < 0x80 then isAllAsciiString s (i + 1) len
          else false

-- | Convert a slice `[start, end)` of validated code points directly into a String.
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

-- | Strictly validate and decode a UTF-8 byte array (octets 0..255) into
-- | an array of Unicode scalar code points (0x0000..0x10FFFF, excluding surrogates).
-- | Zero-copy fast path when the entire input is pure 7-bit ASCII.
decodeUtf8 :: Array Int -> Either String (Array Int)
decodeUtf8 bytes =
  let len = Array.length bytes
  in if isAllAsciiBytes bytes 0 len then
       Right bytes
     else
       decodeUtf8Slow bytes len

decodeUtf8Slow :: Array Int -> Int -> Either String (Array Int)
decodeUtf8Slow bytes len = ST.run do
  out <- STArray.new
  errRef <- STRef.new (Nothing :: Maybe String)
  idxRef <- STRef.new 0
  doneRef <- STRef.new (len == 0)
  ST.while
    ( do
        d <- STRef.read doneRef
        pure (not d)
    ) do
    i <- STRef.read idxRef
    if i >= len then
      void $ STRef.write true doneRef
    else do
      let b0 = unsafeIdx bytes i
      if b0 < 0 || b0 > 255 then do
        void $ STRef.write (Just ("Invalid byte value at offset " <> show i)) errRef
        void $ STRef.write true doneRef
      else if b0 < 0x80 then do
        void $ STArray.push b0 out
        void $ STRef.write (i + 1) idxRef
      else if b0 >= 0xC2 && b0 <= 0xDF then
        if i + 1 >= len then do
          void $ STRef.write (Just ("Truncated 2-byte UTF-8 sequence at offset " <> show i)) errRef
          void $ STRef.write true doneRef
        else do
          let b1 = unsafeIdx bytes (i + 1)
          if b1 < 0x80 || b1 > 0xBF then do
            void $ STRef.write (Just ("Invalid UTF-8 continuation byte at offset " <> show (i + 1))) errRef
            void $ STRef.write true doneRef
          else do
            let cp = ((b0 .&. 0x1F) `shl` 6) .|. (b1 .&. 0x3F)
            void $ STArray.push cp out
            void $ STRef.write (i + 2) idxRef
      else if b0 >= 0xE0 && b0 <= 0xEF then
        if i + 2 >= len then do
          void $ STRef.write (Just ("Truncated 3-byte UTF-8 sequence at offset " <> show i)) errRef
          void $ STRef.write true doneRef
        else do
          let b1 = unsafeIdx bytes (i + 1)
          let b2 = unsafeIdx bytes (i + 2)
          let validB1 =
                if b0 == 0xE0 then b1 >= 0xA0 && b1 <= 0xBF
                else if b0 == 0xED then b1 >= 0x80 && b1 <= 0x9F
                else b1 >= 0x80 && b1 <= 0xBF
          if not validB1 || b2 < 0x80 || b2 > 0xBF then do
            void $ STRef.write (Just ("Invalid 3-byte UTF-8 sequence at offset " <> show i)) errRef
            void $ STRef.write true doneRef
          else do
            let cp = ((b0 .&. 0x0F) `shl` 12) .|. ((b1 .&. 0x3F) `shl` 6) .|. (b2 .&. 0x3F)
            void $ STArray.push cp out
            void $ STRef.write (i + 3) idxRef
      else if b0 >= 0xF0 && b0 <= 0xF4 then
        if i + 3 >= len then do
          void $ STRef.write (Just ("Truncated 4-byte UTF-8 sequence at offset " <> show i)) errRef
          void $ STRef.write true doneRef
        else do
          let b1 = unsafeIdx bytes (i + 1)
          let b2 = unsafeIdx bytes (i + 2)
          let b3 = unsafeIdx bytes (i + 3)
          let validB1 =
                if b0 == 0xF0 then b1 >= 0x90 && b1 <= 0xBF
                else if b0 == 0xF4 then b1 >= 0x80 && b1 <= 0x8F
                else b1 >= 0x80 && b1 <= 0xBF
          if not validB1 || b2 < 0x80 || b2 > 0xBF || b3 < 0x80 || b3 > 0xBF then do
            void $ STRef.write (Just ("Invalid 4-byte UTF-8 sequence at offset " <> show i)) errRef
            void $ STRef.write true doneRef
          else do
            let cp = ((b0 .&. 0x07) `shl` 18) .|. ((b1 .&. 0x3F) `shl` 12) .|. ((b2 .&. 0x3F) `shl` 6) .|. (b3 .&. 0x3F)
            void $ STArray.push cp out
            void $ STRef.write (i + 4) idxRef
      else do
        void $ STRef.write (Just ("Invalid UTF-8 leading byte at offset " <> show i)) errRef
        void $ STRef.write true doneRef
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> Right <$> STArray.unsafeFreeze out

-- | Convert a PureScript String to an array of validated Unicode scalar values.
-- | Rejects unpaired UTF-16 surrogates (U+D800..U+DFFF).
stringToCodePoints :: String -> Either String (Array Int)
stringToCodePoints str =
  let len = SCU.length str
  in if isAllAsciiString str 0 len then
       Right $ ST.run do
         out <- STArray.new
         ST.for 0 len \i ->
           case SCU.charAt i str of
             Nothing -> STArray.push 0 out
             Just ch -> STArray.push (toCharCode ch) out
         STArray.unsafeFreeze out
     else
       stringToCodePointsSlow str

stringToCodePointsSlow :: String -> Either String (Array Int)
stringToCodePointsSlow str = ST.run do
  let cps = CP.toCodePointArray str
  let n = Array.length cps
  out <- STArray.new
  errRef <- STRef.new (Nothing :: Maybe String)
  idxRef <- STRef.new 0
  doneRef <- STRef.new (n == 0)
  ST.while
    ( do
        d <- STRef.read doneRef
        pure (not d)
    ) do
    i <- STRef.read idxRef
    if i >= n then
      void $ STRef.write true doneRef
    else do
      let code = fromEnum (unsafeIdx cps i)
      if code >= 0xD800 && code <= 0xDFFF then do
        void $ STRef.write (Just ("Unpaired surrogate code point at index " <> show i)) errRef
        void $ STRef.write true doneRef
      else do
        void $ STArray.push code out
        void $ STRef.write (i + 1) idxRef
  mErr <- STRef.read errRef
  case mErr of
    Just msg -> pure (Left msg)
    Nothing -> Right <$> STArray.unsafeFreeze out

-- | Convert an array of Unicode scalar code points back into a PureScript String.
codePointsToString :: Array Int -> String
codePointsToString codes = asciiSliceToString codes 0 (Array.length codes)

-- | Convert a slice [start, end) of an array of code points into a String.
codePointSliceToString :: Array Int -> Int -> Int -> String
codePointSliceToString = asciiSliceToString
