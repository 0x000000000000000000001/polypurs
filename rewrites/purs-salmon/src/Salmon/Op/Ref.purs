-- | Port of `Salmon.Op.Ref` (salmon-ops), in 100% pure zero-FFI PureScript.
-- |
-- | Hashes `kind`, a NUL byte, and `key` as UTF-8 with 64-bit FNV-1a followed
-- | by the splitmix64 finalizer, formatted as 11 base64url characters (MSB first).
-- | Bit-exact with the original JS/Rust FFI reference implementations.
module Salmon.Op.Ref
  ( Ref
  , unRef
  , mkRef
  , bucketOf
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Int.Bits (shl, zshr, (.&.), (.^.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as SCU
import Salmon.Internal.U64 (U64(..), splitmix64)

newtype Ref = Ref String

derive newtype instance eqRef :: Eq Ref
derive newtype instance ordRef :: Ord Ref

instance showRef :: Show Ref where
  show (Ref r) = "(Ref " <> show r <> ")"

-- | As in Haskell, where it exists so that an extension can be a Semigroup.
instance semigroupRef :: Semigroup Ref where
  append (Ref a) (Ref b) = mkRef a b

unRef :: Ref -> String
unRef (Ref r) = r

mkRef :: String -> String -> Ref
mkRef kind key = Ref (hashText kind key)

-- | A non-negative number of 30 bits for hash tables keyed by `Ref`.
bucketOf :: Ref -> Int
bucketOf (Ref r) = bucket r

-- | Four unsigned 16-bit words representing the 64-bit FNV-1a accumulator.
data Fnv = Fnv Int Int Int Int

fnvInit :: Fnv
fnvInit = Fnv 0xcbf2 0x9ce4 0x8422 0x2325

-- | One FNV-1a byte step: `(h ^ b) * 0x100000001b3 mod 2^64`,
-- | exploiting `0x100000001b3 = 2^40 + 435` so every intermediate stays < 2^25.
fnvByte :: Int -> Int -> Int -> Int -> Int -> Fnv
fnvByte h3 h2 h1 h0 b =
  let
    x0 = h0 .^. b
    t0 = x0 * 435
    t1 = h1 * 435 + (t0 `zshr` 16)
    t2 = h2 * 435 + ((x0 .&. 0xff) `shl` 8) + (t1 `zshr` 16)
    t3 = h3 * 435 + (x0 `zshr` 8) + ((h1 .&. 0xff) `shl` 8) + (t2 `zshr` 16)
  in
    Fnv (t3 .&. 0xffff) (t2 .&. 0xffff) (t1 .&. 0xffff) (t0 .&. 0xffff)

-- | Feed the UTF-8 encoding of a PureScript `String` into the FNV-1a state.
-- | Fast unboxed register loop on ASCII; handles full UTF-8 (BMP, UTF-16
-- | surrogate pairs on JS/Go, and direct Unicode scalars on Rust).
fnvString :: Fnv -> String -> Fnv
fnvString (Fnv s3 s2 s1 s0) s = go 0 s3 s2 s1 s0
  where
  len = SCU.length s

  go :: Int -> Int -> Int -> Int -> Int -> Fnv
  go i h3 h2 h1 h0
    | i >= len = Fnv h3 h2 h1 h0
    | otherwise = case SCU.charAt i s of
        Nothing -> Fnv h3 h2 h1 h0
        Just ch ->
          let
            c = toCharCode ch
          in
            if c < 0x80 then
              let
                x0 = h0 .^. c
                t0 = x0 * 435
                t1 = h1 * 435 + (t0 `zshr` 16)
                t2 = h2 * 435 + ((x0 .&. 0xff) `shl` 8) + (t1 `zshr` 16)
                t3 = h3 * 435 + (x0 `zshr` 8) + ((h1 .&. 0xff) `shl` 8) + (t2 `zshr` 16)
              in
                go (i + 1) (t3 .&. 0xffff) (t2 .&. 0xffff) (t1 .&. 0xffff) (t0 .&. 0xffff)
            else if c < 0x800 then
              let
                Fnv a3 a2 a1 a0 = fnvByte h3 h2 h1 h0 (0xc0 .|. (c `zshr` 6))
                Fnv b3 b2 b1 b0 = fnvByte a3 a2 a1 a0 (0x80 .|. (c .&. 0x3f))
              in
                go (i + 1) b3 b2 b1 b0
            else if c >= 0xd800 && c <= 0xdbff && i + 1 < len then
              case SCU.charAt (i + 1) s of
                Just loCh ->
                  let
                    loC = toCharCode loCh
                  in
                    if loC >= 0xdc00 && loC <= 0xdfff then
                      let
                        cp = 0x10000 + ((c - 0xd800) `shl` 10) + (loC - 0xdc00)
                        Fnv a3 a2 a1 a0 = fnvByte h3 h2 h1 h0 (0xf0 .|. (cp `zshr` 18))
                        Fnv b3 b2 b1 b0 = fnvByte a3 a2 a1 a0 (0x80 .|. ((cp `zshr` 12) .&. 0x3f))
                        Fnv c3 c2 c1 c0 = fnvByte b3 b2 b1 b0 (0x80 .|. ((cp `zshr` 6) .&. 0x3f))
                        Fnv d3 d2 d1 d0 = fnvByte c3 c2 c1 c0 (0x80 .|. (cp .&. 0x3f))
                      in
                        go (i + 2) d3 d2 d1 d0
                    else
                      fnv3Byte (i + 1) h3 h2 h1 h0 c
                Nothing ->
                  fnv3Byte (i + 1) h3 h2 h1 h0 c
            else if c >= 0x10000 then
              let
                Fnv a3 a2 a1 a0 = fnvByte h3 h2 h1 h0 (0xf0 .|. (c `zshr` 18))
                Fnv b3 b2 b1 b0 = fnvByte a3 a2 a1 a0 (0x80 .|. ((c `zshr` 12) .&. 0x3f))
                Fnv c3 c2 c1 c0 = fnvByte b3 b2 b1 b0 (0x80 .|. ((c `zshr` 6) .&. 0x3f))
                Fnv d3 d2 d1 d0 = fnvByte c3 c2 c1 c0 (0x80 .|. (c .&. 0x3f))
              in
                go (i + 1) d3 d2 d1 d0
            else
              fnv3Byte (i + 1) h3 h2 h1 h0 c

  fnv3Byte nextI h3 h2 h1 h0 c =
    let
      Fnv a3 a2 a1 a0 = fnvByte h3 h2 h1 h0 (0xe0 .|. (c `zshr` 12))
      Fnv b3 b2 b1 b0 = fnvByte a3 a2 a1 a0 (0x80 .|. ((c `zshr` 6) .&. 0x3f))
      Fnv c3 c2 c1 c0 = fnvByte b3 b2 b1 b0 (0x80 .|. (c .&. 0x3f))
    in
      go nextI c3 c2 c1 c0

base64Digits :: Array Char
base64Digits = SCU.toCharArray "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

digitAt :: Int -> Char
digitAt i = fromMaybe 'A' (Array.index base64Digits i)

hashText :: String -> String -> String
hashText kind key =
  let
    Fnv k3 k2 k1 k0 = fnvString fnvInit kind
    Fnv n3 n2 n1 n0 = fnvByte k3 k2 k1 k0 0
    Fnv f3 f2 f1 f0 = fnvString (Fnv n3 n2 n1 n0) key
    U64 hi lo = splitmix64 (U64 ((f3 `shl` 16) .|. f2) ((f1 `shl` 16) .|. f0))
    w3 = hi `zshr` 16
    w2 = hi .&. 0xffff
    w1 = lo `zshr` 16
    w0 = lo .&. 0xffff
  in
    SCU.fromCharArray
      [ digitAt (w3 `zshr` 12)
      , digitAt ((w3 `zshr` 6) .&. 63)
      , digitAt (w3 .&. 63)
      , digitAt (w2 `zshr` 10)
      , digitAt ((w2 `zshr` 4) .&. 63)
      , digitAt (((w2 .&. 15) `shl` 2) .|. (w1 `zshr` 14))
      , digitAt ((w1 `zshr` 8) .&. 63)
      , digitAt ((w1 `zshr` 2) .&. 63)
      , digitAt (((w1 .&. 3) `shl` 4) .|. (w0 `zshr` 12))
      , digitAt ((w0 `zshr` 6) .&. 63)
      , digitAt (w0 .&. 63)
      ]

bucket :: String -> Int
bucket text =
  let
    Fnv h3 h2 h1 _ = fnvString fnvInit text
  in
    ((h3 .&. 3) `shl` 28) .|. (h2 `shl` 12) .|. (h1 `zshr` 4)
