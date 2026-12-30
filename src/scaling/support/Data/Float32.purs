-- | Explicit IEEE-754 binary32 (`f32`) scalar type for opt-in FP32 CPU/GPU compute.
-- | Unlike `Number` (`f64`), which is never silently downgraded to `f32`, `Float32`
-- | makes single-precision semantics explicit in types and unlocks packed `Array Float32`
-- | storage and native hardware `f32` GPU acceleration on Apple Metal, Vulkan, and WebGPU.
module Data.Float32
  ( Float32
  , fromNumber
  , toNumber
  , fromInt
  , add
  , sub
  , mul
  , div
  , negate
  , eq
  , notEq
  , lt
  , lte
  , gt
  , gte
  , sqrt
  , abs
  , min
  , max
  , clamp
  , floor
  , ceil
  , round
  , sin
  , cos
  , floorToInt
  ) where

import Prelude (class CommutativeRing, class DivisionRing, class Eq, class EuclideanRing, class Ord, class Ring, class Semiring, class Show, Ordering(..), show)

-- | IEEE-754 binary32 single-precision floating-point number.
foreign import data Float32 :: Type

foreign import fromNumber :: Number -> Float32
foreign import toNumber :: Float32 -> Number
foreign import fromInt :: Int -> Float32

foreign import add :: Float32 -> Float32 -> Float32
foreign import sub :: Float32 -> Float32 -> Float32
foreign import mul :: Float32 -> Float32 -> Float32
foreign import div :: Float32 -> Float32 -> Float32
foreign import negate :: Float32 -> Float32

foreign import eq :: Float32 -> Float32 -> Boolean
foreign import notEq :: Float32 -> Float32 -> Boolean
foreign import lt :: Float32 -> Float32 -> Boolean
foreign import lte :: Float32 -> Float32 -> Boolean
foreign import gt :: Float32 -> Float32 -> Boolean
foreign import gte :: Float32 -> Float32 -> Boolean

foreign import sqrt :: Float32 -> Float32
foreign import abs :: Float32 -> Float32
foreign import min :: Float32 -> Float32 -> Float32
foreign import max :: Float32 -> Float32 -> Float32
foreign import clamp :: Float32 -> Float32 -> Float32 -> Float32
foreign import floor :: Float32 -> Float32
foreign import ceil :: Float32 -> Float32
foreign import round :: Float32 -> Float32
foreign import sin :: Float32 -> Float32
foreign import cos :: Float32 -> Float32
foreign import floorToInt :: Float32 -> Int

instance eqFloat32 :: Eq Float32 where
  eq = eq

instance ordFloat32 :: Ord Float32 where
  compare a b = if lt a b then LT else if gt a b then GT else EQ

instance semiringFloat32 :: Semiring Float32 where
  add = add
  zero = fromInt 0
  mul = mul
  one = fromInt 1

instance ringFloat32 :: Ring Float32 where
  sub = sub

instance commutativeRingFloat32 :: CommutativeRing Float32

instance euclideanRingFloat32 :: EuclideanRing Float32 where
  degree _ = 1
  div = div
  mod _ _ = fromInt 0

instance divisionRingFloat32 :: DivisionRing Float32 where
  recip x = div (fromInt 1) x

instance showFloat32 :: Show Float32 where
  show x = show (toNumber x)
