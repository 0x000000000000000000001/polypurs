-- | The 64-bit arithmetic of `Test.GraphFixture`, in 100% pure zero-FFI
-- | PureScript over `Salmon.Internal.U64` (bit-exact with Haskell `Word64`
-- | splitmix64 and the original JS BigInt / Rust u64 implementations).
module Fixture.Mix
  ( drawT
  , drawSalted
  , mulAddMod
  ) where

import Prelude

import Salmon.Internal.U64 (add64, fromInt, fromWords, modU64, mul64, splitmix64, xor64)

-- | `drawT seed layer p j`: the `t` of `Test.GraphFixture.drawn`'s `pick`.
drawT :: Int -> Int -> Int -> Int -> Int
drawT seed layer p j =
  let
    s0 = splitmix64 (xor64 (fromInt seed) drawSeedSalt)
    key = add64 (splitmix64 (add64 s0 (fromInt layer))) (fromInt p)
    mixed = splitmix64 (add64 key (mul64 (fromInt j) goldenGamma))
  in
    1 + modU64 mixed j
  where
  drawSeedSalt = fromWords 0x243f 0x6a88 0x85a3 0x08d3
  goldenGamma = fromWords 0x9e37 0x79b9 0x7f4a 0x7c15

-- | `drawSalted seed which others`: `mix (seed xor salt) mod others`, with
-- | the salt of `isCollider`'s `b` (`which = 0`) or `a` (`which = 1`).
drawSalted :: Int -> Int -> Int -> Int
drawSalted seed which others =
  let
    salt = if which == 0 then saltB else saltA
  in
    modU64 (splitmix64 (xor64 (fromInt seed) salt)) others
  where
  saltB = fromWords 0x1319 0x8a2e 0x0370 0x7344
  saltA = fromWords 0xa409 0x3822 0x299f 0x31d0

-- | `mulAddMod a x b m = (a * x + b) mod m`, without overflowing 32 bits.
mulAddMod :: Int -> Int -> Int -> Int -> Int
mulAddMod a x b m =
  modU64 (add64 (mul64 (fromInt a) (fromInt x)) (fromInt b)) m
