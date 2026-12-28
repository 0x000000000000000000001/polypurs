-- | Pure PureScript SHA-256 (FIPS 180-4) using 32-bit `Data.Int.Bits`
-- | operations and mutable `STArray` work buffers inside `Control.Monad.ST`.
module Dhall.Sha256
  ( sha256Hex
  , sha256Bytes
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Int.Bits ((.&.), (.|.), complement, shl, xor, zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU

kTable :: Array Int
kTable =
  [ 0x428a2f98, 0x71374491, -0x4a3f0431, -0x164a245b, 0x3956c25b, 0x59f111f1, -0x6dc07d5c, -0x54e3a12b
  , -0x27f85568, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, -0x7f214e02, -0x6423f959, -0x3e640e8c
  , -0x1b64963f, -0x1041b87a, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , -0x67c1aeae, -0x57ce3993, -0x4ffcd838, -0x40a68039, -0x391ff40d, -0x2a586eb9, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, -0x7e3d36d2, -0x6d8dd37b
  , -0x5d40175f, -0x57e599b5, -0x3db47490, -0x3893ae5d, -0x2e6d17e7, -0x2966f9dc, -0x0bf1ca7b, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, -0x7b3787ec, -0x7338fdf8, -0x6f410006, -0x5baf9315, -0x41065c09, -0x398e870e
  ]

rotr :: Int -> Int -> Int
rotr x n = (zshr x n) .|. (shl x (32 - n))

atOr0 :: Array Int -> Int -> Int
atOr0 xs i = case Array.index xs i of
  Just v -> v
  Nothing -> 0

stAtOr0 :: forall r. Int -> STArray.STArray r Int -> ST.ST r Int
stAtOr0 i arr = do
  mv <- STArray.peek i arr
  pure case mv of
    Just v -> v
    Nothing -> 0

-- | Compute the 32-byte SHA-256 digest of a byte array (elements 0..255).
sha256Bytes :: Array Int -> Array Int
sha256Bytes msg = ST.run do
  let msgLen = Array.length msg
  let bitLenHi = zshr msgLen 29
  let bitLenLo = shl msgLen 3
  -- Pad length to multiple of 64: msgLen + 1 + zeros + 8
  let rem64 = (msgLen + 9) `mod` 64
  let padZeros = if rem64 == 0 then 0 else 64 - rem64
  let totalLen = msgLen + 1 + padZeros + 8

  padded <- STArray.new
  let
    copyMsg i
      | i >= msgLen = pure unit
      | otherwise = do
          _ <- STArray.push (atOr0 msg i .&. 255) padded
          copyMsg (i + 1)
  copyMsg 0
  _ <- STArray.push 0x80 padded
  let
    pushZeros n
      | n <= 0 = pure unit
      | otherwise = do
          _ <- STArray.push 0 padded
          pushZeros (n - 1)
  pushZeros padZeros
  _ <- STArray.push ((zshr bitLenHi 24) .&. 255) padded
  _ <- STArray.push ((zshr bitLenHi 16) .&. 255) padded
  _ <- STArray.push ((zshr bitLenHi 8) .&. 255) padded
  _ <- STArray.push (bitLenHi .&. 255) padded
  _ <- STArray.push ((zshr bitLenLo 24) .&. 255) padded
  _ <- STArray.push ((zshr bitLenLo 16) .&. 255) padded
  _ <- STArray.push ((zshr bitLenLo 8) .&. 255) padded
  _ <- STArray.push (bitLenLo .&. 255) padded

  h0r <- STRef.new 0x6a09e667
  h1r <- STRef.new (-0x4498517b)
  h2r <- STRef.new 0x3c6ef372
  h3r <- STRef.new (-0x5ab00ac6)
  h4r <- STRef.new 0x510e527f
  h5r <- STRef.new (-0x64fa9774)
  h6r <- STRef.new 0x1f83d9ab
  h7r <- STRef.new 0x5be0cd19

  w <- STArray.thaw (Array.replicate 64 0)

  let
    processBlock off
      | off >= totalLen = pure unit
      | otherwise = do
          let
            loadW i
              | i >= 16 = pure unit
              | otherwise = do
                  let bOff = off + (i `shl` 2)
                  b0 <- stAtOr0 bOff padded
                  b1 <- stAtOr0 (bOff + 1) padded
                  b2 <- stAtOr0 (bOff + 2) padded
                  b3 <- stAtOr0 (bOff + 3) padded
                  let word = (b0 `shl` 24) .|. (b1 `shl` 16) .|. (b2 `shl` 8) .|. b3
                  _ <- STArray.poke i word w
                  loadW (i + 1)
          loadW 0

          let
            extendW i
              | i >= 64 = pure unit
              | otherwise = do
                  w15 <- stAtOr0 (i - 15) w
                  w2 <- stAtOr0 (i - 2) w
                  w16 <- stAtOr0 (i - 16) w
                  w7 <- stAtOr0 (i - 7) w
                  let s0 = rotr w15 7 `xor` rotr w15 18 `xor` zshr w15 3
                  let s1 = rotr w2 17 `xor` rotr w2 19 `xor` zshr w2 10
                  _ <- STArray.poke i (w16 + s0 + w7 + s1) w
                  extendW (i + 1)
          extendW 16

          a0 <- STRef.read h0r
          b0 <- STRef.read h1r
          c0 <- STRef.read h2r
          d0 <- STRef.read h3r
          e0 <- STRef.read h4r
          f0 <- STRef.read h5r
          g0 <- STRef.read h6r
          hh0 <- STRef.read h7r

          let
            rounds i a b c d e f g hh
              | i >= 64 = do
                  _ <- STRef.write (a0 + a) h0r
                  _ <- STRef.write (b0 + b) h1r
                  _ <- STRef.write (c0 + c) h2r
                  _ <- STRef.write (d0 + d) h3r
                  _ <- STRef.write (e0 + e) h4r
                  _ <- STRef.write (f0 + f) h5r
                  _ <- STRef.write (g0 + g) h6r
                  _ <- STRef.write (hh0 + hh) h7r
                  pure unit
              | otherwise = do
                  wi <- stAtOr0 i w
                  let ki = atOr0 kTable i
                  let s1 = rotr e 6 `xor` rotr e 11 `xor` rotr e 25
                  let ch = (e .&. f) `xor` (complement e .&. g)
                  let temp1 = hh + s1 + ch + ki + wi
                  let s0 = rotr a 2 `xor` rotr a 13 `xor` rotr a 22
                  let maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
                  let temp2 = s0 + maj
                  rounds (i + 1) (temp1 + temp2) a b c (d + temp1) e f g

          rounds 0 a0 b0 c0 d0 e0 f0 g0 hh0
          processBlock (off + 64)

  processBlock 0

  h0 <- STRef.read h0r
  h1 <- STRef.read h1r
  h2 <- STRef.read h2r
  h3 <- STRef.read h3r
  h4 <- STRef.read h4r
  h5 <- STRef.read h5r
  h6 <- STRef.read h6r
  h7 <- STRef.read h7r

  pure
    [ (zshr h0 24) .&. 255, (zshr h0 16) .&. 255, (zshr h0 8) .&. 255, h0 .&. 255
    , (zshr h1 24) .&. 255, (zshr h1 16) .&. 255, (zshr h1 8) .&. 255, h1 .&. 255
    , (zshr h2 24) .&. 255, (zshr h2 16) .&. 255, (zshr h2 8) .&. 255, h2 .&. 255
    , (zshr h3 24) .&. 255, (zshr h3 16) .&. 255, (zshr h3 8) .&. 255, h3 .&. 255
    , (zshr h4 24) .&. 255, (zshr h4 16) .&. 255, (zshr h4 8) .&. 255, h4 .&. 255
    , (zshr h5 24) .&. 255, (zshr h5 16) .&. 255, (zshr h5 8) .&. 255, h5 .&. 255
    , (zshr h6 24) .&. 255, (zshr h6 16) .&. 255, (zshr h6 8) .&. 255, h6 .&. 255
    , (zshr h7 24) .&. 255, (zshr h7 16) .&. 255, (zshr h7 8) .&. 255, h7 .&. 255
    ]

hexChar :: Int -> Char
hexChar n = case n of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  _ -> 'f'

-- | Compute the lowercase 64-character hex SHA-256 digest of a byte array.
sha256Hex :: Array Int -> String
sha256Hex msg =
  let
    bytes = sha256Bytes msg
    chars = ST.run do
      out <- STArray.new
      let
        go i len
          | i >= len = STArray.unsafeFreeze out
          | otherwise = do
              let b = atOr0 bytes i
              _ <- STArray.push (hexChar ((zshr b 4) .&. 15)) out
              _ <- STArray.push (hexChar (b .&. 15)) out
              go (i + 1) len
      go 0 (Array.length bytes)
  in
    SCU.fromCharArray chars
