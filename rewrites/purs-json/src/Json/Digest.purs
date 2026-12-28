module Json.Digest
  ( adler32Bytes
  , adler32String
  , hex32
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Either (Either(..))
import Json.Utf8 (stringToUtf8, unsafeByteAt)

-- | Portable Adler-32 checksum over an array of bytes (0..255).
-- | Maximum intermediate sum is 65520 + 65520 = 131040, so arithmetic is
-- | guaranteed overflow-free and identical across 32-bit JS and 64-bit targets.
adler32Bytes :: Array Int -> { s1 :: Int, s2 :: Int, len :: Int }
adler32Bytes bytes = ST.run do
  let len = Array.length bytes
  s1Ref <- STRef.new 1
  s2Ref <- STRef.new 0
  idxRef <- STRef.new 0
  ST.while
    (map (\i -> i < len) (STRef.read idxRef))
    ( do
        i <- STRef.read idxRef
        let b = unsafeByteAt bytes i
        s1Old <- STRef.read s1Ref
        s2Old <- STRef.read s2Ref
        let s1New = (s1Old + b) `mod` 65521
        let s2New = (s2Old + s1New) `mod` 65521
        void (STRef.write s1New s1Ref)
        void (STRef.write s2New s2Ref)
        void (STRef.write (i + 1) idxRef)
    )
  s1 <- STRef.read s1Ref
  s2 <- STRef.read s2Ref
  pure { s1, s2, len }

adler32String :: String -> String
adler32String s = case stringToUtf8 s of
  Left idx -> "utf8-err:" <> show idx
  Right bs ->
    let r = adler32Bytes bs
    in hex16 r.s2 <> hex16 r.s1 <> ":" <> show r.len

hexNibbleChar :: Int -> String
hexNibbleChar n = case n `mod` 16 of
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
  15 -> "f"
  _ -> "0"

hex16 :: Int -> String
hex16 n =
  hexNibbleChar ((n / 4096) `mod` 16)
    <> hexNibbleChar ((n / 256) `mod` 16)
    <> hexNibbleChar ((n / 16) `mod` 16)
    <> hexNibbleChar (n `mod` 16)

hex32 :: { s1 :: Int, s2 :: Int, len :: Int } -> String
hex32 r = hex16 r.s2 <> hex16 r.s1
