module SimdJson.Utf8
  ( unsafeByteAt
  , validateUtf8At
  , decodeUtf8At
  , Utf8Decode(..)
  , hexNibble
  , parseHex4Bytes
  , isHighSurrogate
  , isLowSurrogate
  , isSurrogate
  , combineSurrogates
  , codePointFromInt
  , stringToUtf8
  , utf8SliceToString
  , utf8ToString
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Enum (fromEnum, toEnum)
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Data.Maybe (fromMaybe)
import Data.String.CodePoints (CodePoint)
import Data.String.CodePoints as CodePoints
import Partial.Unsafe (unsafePartial)

-- | Result of decoding one strict RFC 3629 UTF-8 scalar value.
data Utf8Decode
  = Utf8Ok Int Int
  | Utf8Err Int

-- | Unchecked byte read for tight loops where `0 <= idx < Array.length bytes`
-- | has already been verified by the caller.
unsafeByteAt :: Array Int -> Int -> Int
unsafeByteAt arr idx = unsafePartial (Array.unsafeIndex arr idx)

-- | Zero-allocation strict RFC 3629 UTF-8 validator at byte offset `pos`.
-- | Returns:
-- | - `>= 0`: next byte offset after the valid 1..4 byte UTF-8 sequence
-- | - `-1`: invalid UTF-8 at `pos`
-- | Rejects lone continuation bytes, overlong 2/3/4-byte sequences, UTF-8 encoded
-- | UTF-16 surrogates (U+D800..U+DFFF), code points > U+10FFFF, and truncation.
validateUtf8At :: Array Int -> Int -> Int -> Int
validateUtf8At bytes len pos
  | pos < 0 || pos >= len = -1
  | otherwise =
      let b0 = unsafeByteAt bytes pos
      in if b0 < 0x80 then
           if b0 < 0 then -1
           else pos + 1
         else if b0 < 0xC2 then
           -1
         else if b0 < 0xE0 then
           if pos + 1 >= len then -1
           else
             let b1 = unsafeByteAt bytes (pos + 1)
             in if (b1 .&. 0xC0) == 0x80 then
                  if b1 <= 0xBF then pos + 2 else -1
                else -1
         else if b0 < 0xF0 then
           if pos + 2 >= len then -1
           else
             let
               b1 = unsafeByteAt bytes (pos + 1)
               b2 = unsafeByteAt bytes (pos + 2)
               b1Ok =
                 if b0 == 0xE0 then b1 >= 0xA0 && b1 <= 0xBF
                 else if b0 == 0xED then b1 >= 0x80 && b1 <= 0x9F
                 else b1 >= 0x80 && b1 <= 0xBF
             in if b1Ok && b2 >= 0x80 && b2 <= 0xBF then
                  pos + 3
                else -1
         else if b0 <= 0xF4 then
           if pos + 3 >= len then -1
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
                  pos + 4
                else -1
         else -1

-- | Decode a single strict RFC 3629 UTF-8 scalar value starting at `pos`.
decodeUtf8At :: Array Int -> Int -> Int -> Utf8Decode
decodeUtf8At bytes len pos
  | pos < 0 || pos >= len = Utf8Err pos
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
                  Utf8Ok (((b0 .&. 0x1F) `shl` 6) .|. (b1 .&. 0x3F)) (pos + 2)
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
                  Utf8Ok ((((b0 .&. 0x0F) `shl` 12) .|. ((b1 .&. 0x3F) `shl` 6)) .|. (b2 .&. 0x3F)) (pos + 3)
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
                    ( (((b0 .&. 0x07) `shl` 18) .|. ((b1 .&. 0x3F) `shl` 12))
                        .|. (((b2 .&. 0x3F) `shl` 6) .|. (b3 .&. 0x3F))
                    )
                    (pos + 4)
                else Utf8Err pos
         else Utf8Err pos

-- | Branchless 256-entry ASCII hex nibble LUT (-1 for invalid bytes).
hexNibbleLut :: Array Int
hexNibbleLut =
  [ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  ,  0,  1,  2,  3,  4,  5,  6,  7,  8,  9, -1, -1, -1, -1, -1, -1
  , -1, 10, 11, 12, 13, 14, 15, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, 10, 11, 12, 13, 14, 15, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  , -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
  ]

hexNibble :: Int -> Int
hexNibble c =
  if c >= 0 && c <= 255 then unsafeByteAt hexNibbleLut c
  else -1

-- | Branchless 4-hex-digit parser returning 0..65535 or -1 on invalid/truncated hex.
parseHex4Bytes :: Array Int -> Int -> Int -> Int
parseHex4Bytes bytes len pos
  | pos + 4 > len = -1
  | otherwise =
      let
        b0 = unsafeByteAt bytes pos
        b1 = unsafeByteAt bytes (pos + 1)
        b2 = unsafeByteAt bytes (pos + 2)
        b3 = unsafeByteAt bytes (pos + 3)
      in if ((b0 .|. b1 .|. b2 .|. b3) .&. (-256)) /= 0 then -1
         else
           let
             h0 = unsafeByteAt hexNibbleLut b0
             h1 = unsafeByteAt hexNibbleLut b1
             h2 = unsafeByteAt hexNibbleLut b2
             h3 = unsafeByteAt hexNibbleLut b3
           in if (h0 .|. h1 .|. h2 .|. h3) < 0 then -1
              else ((h0 `shl` 12) .|. (h1 `shl` 8)) .|. ((h2 `shl` 4) .|. h3)

isHighSurrogate :: Int -> Boolean
isHighSurrogate c = c >= 0xD800 && c <= 0xDBFF

isLowSurrogate :: Int -> Boolean
isLowSurrogate c = c >= 0xDC00 && c <= 0xDFFF

isSurrogate :: Int -> Boolean
isSurrogate c = c >= 0xD800 && c <= 0xDFFF

combineSurrogates :: Int -> Int -> Int
combineSurrogates hi lo = 0x10000 + ((hi - 0xD800) `shl` 10) + (lo - 0xDC00)

codePointFromInt :: Int -> CodePoint
codePointFromInt n = fromMaybe (CodePoints.codePointFromChar '?') (toEnum n)

-- | Encode a PureScript String to strict RFC 3629 UTF-8 bytes.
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
          _ <- STArray.push cp out
          void (STRef.write (i + 1) idxRef)
        else if cp < 0x800 then do
          _ <- STArray.push (0xC0 .|. (cp `zshr` 6)) out
          _ <- STArray.push (0x80 .|. (cp .&. 0x3F)) out
          void (STRef.write (i + 1) idxRef)
        else if isSurrogate cp then
          void (STRef.write i errRef)
        else if cp < 0x10000 then do
          _ <- STArray.push (0xE0 .|. (cp `zshr` 12)) out
          _ <- STArray.push (0x80 .|. ((cp `zshr` 6) .&. 0x3F)) out
          _ <- STArray.push (0x80 .|. (cp .&. 0x3F)) out
          void (STRef.write (i + 1) idxRef)
        else if cp <= 0x10FFFF then do
          _ <- STArray.push (0xF0 .|. (cp `zshr` 18)) out
          _ <- STArray.push (0x80 .|. ((cp `zshr` 12) .&. 0x3F)) out
          _ <- STArray.push (0x80 .|. ((cp `zshr` 6) .&. 0x3F)) out
          _ <- STArray.push (0x80 .|. (cp .&. 0x3F)) out
          void (STRef.write (i + 1) idxRef)
        else
          void (STRef.write i errRef)
    )
  err <- STRef.read errRef
  if err >= 0 then pure (Left err)
  else do
    frozen <- STArray.unsafeFreeze out
    pure (Right frozen)

-- | Decode a UTF-8 byte slice `bytes[start .. start + byteLen)` to a PureScript String.
utf8SliceToString :: Array Int -> Int -> Int -> Either Int String
utf8SliceToString bytes start byteLen = ST.run do
  let end = start + byteLen
  cps <- STArray.new
  posRef <- STRef.new start
  errRef <- STRef.new (-1)
  ST.while
    ( do
        p <- STRef.read posRef
        e <- STRef.read errRef
        pure (p < end && e < 0)
    )
    ( do
        p <- STRef.read posRef
        let b0 = unsafeByteAt bytes p
        if b0 >= 0 && b0 < 0x80 then do
          _ <- STArray.push (codePointFromInt b0) cps
          void (STRef.write (p + 1) posRef)
        else
          case decodeUtf8At bytes end p of
            Utf8Ok cp nextPos -> do
              _ <- STArray.push (codePointFromInt cp) cps
              void (STRef.write nextPos posRef)
            Utf8Err errPos ->
              void (STRef.write errPos errRef)
    )
  err <- STRef.read errRef
  if err >= 0 then pure (Left err)
  else do
    frozen <- STArray.unsafeFreeze cps
    pure (Right (CodePoints.fromCodePointArray frozen))

utf8ToString :: Array Int -> Either Int String
utf8ToString bytes = utf8SliceToString bytes 0 (Array.length bytes)
