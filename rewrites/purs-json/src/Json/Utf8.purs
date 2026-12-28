module Json.Utf8
  ( Utf8Decode(..)
  , decodeUtf8At
  , hexNibble
  , combineSurrogates
  , isHighSurrogate
  , isLowSurrogate
  , isSurrogate
  , codePointFromInt
  , stringToUtf8
  , utf8ToString
  , unsafeByteAt
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Maybe (fromMaybe)
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Partial.Unsafe (unsafePartial)

-- | Result of decoding one strict RFC 3629 UTF-8 scalar at a byte offset.
data Utf8Decode
  = Utf8Ok Int Int
  | Utf8Err Int

-- | Unchecked byte read for tight loops where `0 <= idx < Array.length bytes`
-- | has already been verified by the caller.
unsafeByteAt :: Array Int -> Int -> Int
unsafeByteAt arr idx = unsafePartial (Array.unsafeIndex arr idx)

-- | Decode a single strict RFC 3629 UTF-8 scalar value starting at `pos`.
-- | Rejects:
-- | - lone continuation bytes (0x80..0xBF)
-- | - overlong 2/3/4-byte sequences (0xC0, 0xC1, 0xE0 <0xA0, 0xF0 <0x90)
-- | - UTF-8 encoded UTF-16 surrogates (U+D800..U+DFFF, i.e., 0xED 0xA0..0xBF)
-- | - values above U+10FFFF (0xF4 >0x8F, 0xF5..0xFF)
-- | - truncated multi-byte sequences
decodeUtf8At :: Array Int -> Int -> Int -> Utf8Decode
decodeUtf8At bytes len pos
  | pos < 0 || pos >= len || len > Array.length bytes = Utf8Err pos
  | otherwise =
      let b0 = unsafeByteAt bytes pos
      in if b0 < 0x80 then
           if b0 < 0 then Utf8Err pos
           else Utf8Ok b0 (pos + 1)
         else if b0 < 0xC2 then
           Utf8Err pos
         else if b0 < 0xE0 then
           if pos + 1 >= len then Utf8Err pos
           else
             let b1 = unsafeByteAt bytes (pos + 1)
             in if b1 >= 0x80 && b1 <= 0xBF then
                  Utf8Ok (((b0 - 0xC0) * 64) + (b1 - 0x80)) (pos + 2)
                else Utf8Err pos
         else if b0 < 0xF0 then
           if pos + 2 >= len then Utf8Err pos
           else
             let
               b1 = unsafeByteAt bytes (pos + 1)
               b2 = unsafeByteAt bytes (pos + 2)
               b1Ok =
                 if b0 == 0xE0 then b1 >= 0xA0 && b1 <= 0xBF
                 else if b0 == 0xED then b1 >= 0x80 && b1 <= 0x9F
                 else b1 >= 0x80 && b1 <= 0xBF
             in if b1Ok && b2 >= 0x80 && b2 <= 0xBF then
                  Utf8Ok (((b0 - 0xE0) * 4096) + ((b1 - 0x80) * 64) + (b2 - 0x80)) (pos + 3)
                else Utf8Err pos
         else if b0 <= 0xF4 then
           if pos + 3 >= len then Utf8Err pos
           else
             let
               b1 = unsafeByteAt bytes (pos + 1)
               b2 = unsafeByteAt bytes (pos + 2)
               b3 = unsafeByteAt bytes (pos + 3)
               b1Ok =
                 if b0 == 0xF0 then b1 >= 0x90 && b1 <= 0xBF
                 else if b0 == 0xF4 then b1 >= 0x80 && b1 <= 0x8F
                 else b1 >= 0x80 && b1 <= 0xBF
             in if b1Ok && b2 >= 0x80 && b2 <= 0xBF && b3 >= 0x80 && b3 <= 0xBF then
                  Utf8Ok
                    ( ((b0 - 0xF0) * 262144)
                        + ((b1 - 0x80) * 4096)
                        + ((b2 - 0x80) * 64)
                        + (b3 - 0x80)
                    )
                    (pos + 4)
                else Utf8Err pos
         else Utf8Err pos

-- | Decode an ASCII hex digit byte/code-unit to 0..15, or -1 if invalid.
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

-- | Convert a validated Unicode scalar value (0..0x10FFFF, non-surrogate) to CodePoint.
codePointFromInt :: Int -> CodePoint
codePointFromInt n = fromMaybe (CodePoints.codePointFromChar '?') (toEnum n)

-- | Encode a PureScript String to strict RFC 3629 UTF-8 bytes.
-- | Returns Left index if an isolated UTF-16 surrogate code point is present.
stringToUtf8 :: String -> Either Int (Array Int)
stringToUtf8 str = ST.run do
  let cps = CodePoints.toCodePointArray str
  let len = Array.length cps
  out <- STArray.new
  idxRef <- STRef.new 0
  errRef <- STRef.new (-1)
  ST.while
    ( do
        i <- STRef.read idxRef
        e <- STRef.read errRef
        pure (i < len && e < 0)
    )
    ( do
        i <- STRef.read idxRef
        let cp = fromEnum (unsafePartial (Array.unsafeIndex cps i))
        if cp < 0x80 then do
          void (STArray.push cp out)
          void (STRef.write (i + 1) idxRef)
        else if cp < 0x800 then do
          void (STArray.push (0xC0 + (cp / 64)) out)
          void (STArray.push (0x80 + (cp `mod` 64)) out)
          void (STRef.write (i + 1) idxRef)
        else if isSurrogate cp then
          void (STRef.write i errRef)
        else if cp < 0x10000 then do
          void (STArray.push (0xE0 + (cp / 4096)) out)
          void (STArray.push (0x80 + ((cp / 64) `mod` 64)) out)
          void (STArray.push (0x80 + (cp `mod` 64)) out)
          void (STRef.write (i + 1) idxRef)
        else if cp <= 0x10FFFF then do
          void (STArray.push (0xF0 + (cp / 262144)) out)
          void (STArray.push (0x80 + ((cp / 4096) `mod` 64)) out)
          void (STArray.push (0x80 + ((cp / 64) `mod` 64)) out)
          void (STArray.push (0x80 + (cp `mod` 64)) out)
          void (STRef.write (i + 1) idxRef)
        else
          void (STRef.write i errRef)
    )
  err <- STRef.read errRef
  if err >= 0 then pure (Left err)
  else do
    frozen <- STArray.unsafeFreeze out
    pure (Right frozen)

-- | Decode a strict RFC 3629 UTF-8 byte array to a PureScript String.
utf8ToString :: Array Int -> Either Int String
utf8ToString bytes = ST.run do
  let len = Array.length bytes
  cps <- STArray.new
  posRef <- STRef.new 0
  errRef <- STRef.new (-1)
  ST.while
    ( do
        p <- STRef.read posRef
        e <- STRef.read errRef
        pure (p < len && e < 0)
    )
    ( do
        p <- STRef.read posRef
        case decodeUtf8At bytes len p of
          Utf8Ok cp nextPos -> do
            void (STArray.push (codePointFromInt cp) cps)
            void (STRef.write nextPos posRef)
          Utf8Err errPos ->
            void (STRef.write errPos errRef)
    )
  err <- STRef.read errRef
  if err >= 0 then pure (Left err)
  else do
    frozen <- STArray.unsafeFreeze cps
    pure (Right (CodePoints.fromCodePointArray frozen))
