-- | Pure zero-FFI unsigned 64-bit arithmetic over pairs of 32-bit `Int`s.
-- |
-- | Every intermediate arithmetic value stays strictly below 2^31 (except
-- | 16-bit x 16-bit products immediately masked/shifted to 16-bit limbs),
-- | giving bit-exact unsigned 64-bit semantics across JS, Go, and Rust
-- | backends with zero custom FFI.
module Salmon.Internal.U64
  ( U64(..)
  , fromInt
  , fromWords
  , xor64
  , add64
  , mul64
  , shr64
  , splitmix64
  , modU64
  ) where

import Prelude

import Data.Int.Bits (shl, zshr, (.&.), (.^.), (.|.))

-- | Unsigned 64-bit integer stored as two 32-bit two's-complement bit patterns:
-- | `hi` holds bits 63..32, `lo` holds bits 31..0.
data U64 = U64 Int Int

derive instance eqU64 :: Eq U64

-- | Sign-extend a 32-bit signed `Int` to 64 bits (matching JS `BigInt(n)` and
-- | Rust `n as i64 as u64`). Non-negative `Int`s zero-extend.
fromInt :: Int -> U64
fromInt n = U64 (if n < 0 then -1 else 0) n

-- | Construct a `U64` from four unsigned 16-bit words (most significant first).
fromWords :: Int -> Int -> Int -> Int -> U64
fromWords w3 w2 w1 w0 = U64 ((w3 `shl` 16) .|. w2) ((w1 `shl` 16) .|. w0)

xor64 :: U64 -> U64 -> U64
xor64 (U64 ha la) (U64 hb lb) = U64 (ha .^. hb) (la .^. lb)

-- | Logical right shift by `n` bits (requires `1 <= n <= 31`).
shr64 :: Int -> U64 -> U64
shr64 n (U64 hi lo) =
  U64 (hi `zshr` n) ((lo `zshr` n) .|. (hi `shl` (32 - n)))

-- | Wrapping 64-bit unsigned addition.
add64 :: U64 -> U64 -> U64
add64 (U64 ha la) (U64 hb lb) =
  let
    l0 = (la .&. 0xffff) + (lb .&. 0xffff)
    l1 = (la `zshr` 16) + (lb `zshr` 16) + (l0 `zshr` 16)
    lo = (l0 .&. 0xffff) .|. (l1 `shl` 16)
    h0 = (ha .&. 0xffff) + (hb .&. 0xffff) + (l1 `zshr` 16)
    h1 = (ha `zshr` 16) + (hb `zshr` 16) + (h0 `zshr` 16)
    hi = (h0 .&. 0xffff) .|. (h1 `shl` 16)
  in
    U64 hi lo

-- | Wrapping 64-bit unsigned multiplication (mod 2^64).
mul64 :: U64 -> U64 -> U64
mul64 (U64 ha la) (U64 hb lb) =
  let
    a0 = la .&. 0xffff
    a1 = la `zshr` 16
    a2 = ha .&. 0xffff
    a3 = ha `zshr` 16
    b0 = lb .&. 0xffff
    b1 = lb `zshr` 16
    b2 = hb .&. 0xffff
    b3 = hb `zshr` 16

    p00 = a0 * b0
    p01 = a0 * b1
    p10 = a1 * b0
    p02 = a0 * b2
    p11 = a1 * b1
    p20 = a2 * b0

    c0 = p00 .&. 0xffff
    s1 = (p00 `zshr` 16) + (p01 .&. 0xffff) + (p10 .&. 0xffff)
    c1 = s1 .&. 0xffff
    s2 =
      (s1 `zshr` 16)
        + (p01 `zshr` 16)
        + (p10 `zshr` 16)
        + (p02 .&. 0xffff)
        + (p11 .&. 0xffff)
        + (p20 .&. 0xffff)
    c2 = s2 .&. 0xffff
    s3 =
      (s2 `zshr` 16)
        + (p02 `zshr` 16)
        + (p11 `zshr` 16)
        + (p20 `zshr` 16)
        + ((a0 * b3) .&. 0xffff)
        + ((a1 * b2) .&. 0xffff)
        + ((a2 * b1) .&. 0xffff)
        + ((a3 * b0) .&. 0xffff)
    c3 = s3 .&. 0xffff
  in
    U64 ((c3 `shl` 16) .|. c2) ((c1 `shl` 16) .|. c0)

-- | SplitMix64 finalizer:
-- |   z1 = (z0 ^ (z0 >> 30)) * 0xbf58476d1ce4e5b9
-- |   z2 = (z1 ^ (z1 >> 27)) * 0x94d049bb133111eb
-- |   z3 = z2 ^ (z2 >> 31)
splitmix64 :: U64 -> U64
splitmix64 z0 =
  let
    z1 = mul64 (xor64 z0 (shr64 30 z0)) k1
    z2 = mul64 (xor64 z1 (shr64 27 z1)) k2
  in
    xor64 z2 (shr64 31 z2)
  where
  k1 = fromWords 0xbf58 0x476d 0x1ce4 0xe5b9
  k2 = fromWords 0x94d0 0x49bb 0x1331 0x11eb

-- | Unsigned 64-bit remainder modulo a positive 32-bit `Int` (`1 <= m <= 2^31 - 1`).
modU64 :: U64 -> Int -> Int
modU64 (U64 hi lo) m
  | m <= 1 = 0
  | m <= 32767 =
      -- Fast path: 32766 * 65536 + 65535 = 2,147,418,111 < 2^31 - 1.
      let
        r0 = (hi `zshr` 16) `mod` m
        r1 = (r0 * 65536 + (hi .&. 0xffff)) `mod` m
        r2 = (r1 * 65536 + (lo `zshr` 16)) `mod` m
      in
        (r2 * 65536 + (lo .&. 0xffff)) `mod` m
  | otherwise =
      -- Exact overflow-free binary long division over all 64 bits.
      stepWord 31 (stepWord 31 0 hi) lo
  where
  stepWord :: Int -> Int -> Int -> Int
  stepWord bitIdx r word
    | bitIdx < 0 = r
    | otherwise =
        let
          b = (word `zshr` bitIdx) .&. 1
          d = m - r
          r' =
            if r >= d then (r - d) + b
            else if b == 1 && r == d - 1 then 0
            else r + r + b
        in
          stepWord (bitIdx - 1) r' word
