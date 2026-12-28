module SimdJson.Number
  ( pow10
  , pow10Hi
  , pow10Lo
  , pow10Fast
  , pow10Quads
  , resolveFastFloat
  , resolveFastFloatWithTbl
  , fallbackFloatSlice
  , parseInt64Slice
  , Int64Parse(..)
  , NumResult
  , numErrInvalid
  , numErrOverflow
  , numResultTag
  , numResultNext
  , parseNumberBytes
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Int (toNumber)
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String.CodePoints as CodePoints
import Partial.Unsafe (unsafePartial)
import SimdJson.Tape (tagFloat, tagInt32, tagInt64, tagUint64)
import SimdJson.Utf8 (codePointFromInt, unsafeByteAt)

-- | Flat 4-field monomorphic number parse result (qualifies for cross-module
-- | unboxed multi-value returns on purust, stack structs on gopurs, and minimal
-- | object shape on purjs/V8).
-- | - `tagNext`: low 4 bits store `tag + 2` (`0..14`), upper bits store `next` offset
-- |   (`next = tagNext `zshr` 4`, `tag = (tagNext .&. 15) - 2`).
type NumResult =
  { tagNext :: Int
  , lo :: Int
  , hi :: Int
  , flt :: Number
  }

numErrInvalid :: Int
numErrInvalid = -1

numErrOverflow :: Int
numErrOverflow = -2

packTagNext :: Int -> Int -> Int
packTagNext tag next = (next `shl` 4) .|. ((tag + 2) .&. 15)

numResultTag :: NumResult -> Int
numResultTag r = (r.tagNext .&. 15) - 2

numResultNext :: NumResult -> Int
numResultNext r = r.tagNext `zshr` 4

mkInt32 :: Int -> Int -> NumResult
mkInt32 v end = { tagNext: packTagNext tagInt32 end, lo: v, hi: 0, flt: 0.0 }

mkInt64 :: Int -> Int -> Int -> NumResult
mkInt64 lo hi end = { tagNext: packTagNext tagInt64 end, lo, hi, flt: 0.0 }

mkUint64 :: Int -> Int -> Int -> NumResult
mkUint64 lo hi end = { tagNext: packTagNext tagUint64 end, lo, hi, flt: 0.0 }

mkFloat :: Number -> Int -> NumResult
mkFloat v end = { tagNext: packTagNext tagFloat end, lo: 0, hi: 0, flt: v }

mkErr :: Int -> Int -> NumResult
mkErr code off = { tagNext: packTagNext code off, lo: 0, hi: 0, flt: 0.0 }

unsafeNumAt :: Array Number -> Int -> Number
unsafeNumAt arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Exact IEEE-754 binary64 powers of 10 for k in 0..22.
-- | Factored as `10^(k & 3) * 10^(4 * (k >> 2))`: because 5^22 < 2^53, both factors
-- | and their product are exact in IEEE-754 f64 (zero rounding error, zero CAF/TLS
-- | overhead on Rust, tiny inlineable branch tree on Go and V8).
pow10Fast :: Int -> Number
pow10Fast k =
  let
    lo = case k .&. 3 of
      0 -> 1.0
      1 -> 10.0
      2 -> 100.0
      _ -> 1000.0
    hi = case k `zshr` 2 of
      0 -> 1.0
      1 -> 10000.0
      2 -> 100000000.0
      3 -> 1000000000000.0
      4 -> 10000000000000000.0
      _ -> 100000000000000000000.0
  in lo * hi

-- | Exact 26-bit high half of 10^k for k in 12..22 (`pow10Hi k + pow10Lo k == pow10 k`).
pow10HiFast :: Int -> Number
pow10HiFast k
  | k < 12 = pow10Fast k
  | k <= 16 =
      if k <= 14 then
        if k == 12 then 999999995904.0
        else if k == 13 then 9999999827968.0
        else 99999998279680.0
      else
        if k == 15 then 999999986991104.0
        else 9999999735693312.0
  | otherwise =
      if k <= 19 then
        if k == 17 then 99999998430674944.0
        else if k == 18 then 999999984306749440.0
        else 9999999980506447872.0
      else
        if k == 20 then 99999999805064478720.0
        else if k == 21 then 999999984856505253888.0
        else 9999999778196308361216.0

-- | Exact <= 26-bit low half of 10^k for k in 0..22.
pow10LoFast :: Int -> Number
pow10LoFast k
  | k < 12 = 0.0
  | k <= 16 =
      if k <= 14 then
        if k == 12 then 4096.0
        else if k == 13 then 172032.0
        else 1720320.0
      else
        if k == 15 then 13008896.0
        else 264306688.0
  | otherwise =
      if k <= 19 then
        if k == 17 then 1569325056.0
        else if k == 18 then 15693250560.0
        else 19493552128.0
      else
        if k == 20 then 194935521280.0
        else if k == 21 then 15143494746112.0
        else 221803691638784.0

pow10 :: Int -> Number
pow10 k = if k >= 0 && k <= 22 then pow10Fast k else 1.0

pow10Hi :: Int -> Number
pow10Hi k = if k >= 0 && k <= 22 then pow10HiFast k else 0.0

pow10Lo :: Int -> Number
pow10Lo k = if k >= 0 && k <= 22 then pow10LoFast k else 0.0

-- | Precomputed 23-bit 4-slot decomposition `[pA, pB, pC, pBC]` of `10^e` for `e` in `-22..31`
-- | (stored densely at `(e + 22) << 2` for 216 floats total):
-- | - `pA` and `pB` each have <= 23 significant mantissa bits, so `d * pA` and `d * pB`
-- |   are bit-for-bit exact and FMA-invariant for every 9-digit integer `d < 2^30`.
-- | - `|pB| <= 2^-23 * |pA|`, guaranteeing exact FastTwoSum `(t0 + t1)`.
-- | - `pBC` is the full 53-bit remainder `10^e - pA` for `fLo * pBC`.
-- | - `|pA + pB + pC - 10^e| < 2^-98 * 10^e` for every entry.
pow10Quads :: Array Number
pow10Quads =
  [ 9.999999682655225e-23, 3.17344805659853e-30, -3.1048820864645185e-37, 3.1734477461103214e-30
  , 9.999999682655225e-22, 3.173447454745422e-29, 2.9136489897455937e-36, 3.173447746110321e-29
  , 9.999999682655225e-21, 3.173447695486665e-28, 5.0623655926154885e-36, 3.173447746110321e-28
  , 9.999999682655225e-20, 3.173447599190168e-27, 1.4692015314551667e-34, 3.173447746110321e-27
  , 9.999999424161284e-19, 5.758387552678764e-26, -3.923402312829094e-33, 5.758387160338533e-26
  , 9.99999983775159e-18, 1.6224839968755598e-25, 1.0069783448022301e-32, 1.6224840975733941e-25
  , 9.999999506879345e-17, 4.93120659499909e-24, -4.7213585248716696e-32, 4.931206547785505e-24
  , 9.999998977483753e-16, 1.0225162042021924e-22, 4.2610295788389035e-30, 1.0225162468124882e-22
  , 9.9999998245167e-15, 1.7548330743499001e-22, -7.876802145755718e-30, 1.7548329955818786e-22
  , 1.0000000502143058e-13, -5.0214306046586985e-21, 2.220617441073234e-29, -5.021430582452524e-21
  , 9.999999960041972e-13, 3.995802577688237e-21, 2.220617441073234e-28, 3.995802799749981e-21
  , 1.000000082740371e-11, -8.274037445232639e-19, 3.453236011892588e-26, -8.274037099909037e-19
  , 9.999999439624929e-11, 5.6037507761721245e-18, -6.826670508725506e-26, 5.603750707905419e-18
  , 1.000000082740371e-9, -8.2740375279507e-17, 4.2804166244456154e-24, -8.274037099909037e-17
  , 1.000000082740371e-8, -8.274036998555108e-16, -1.0135392958937617e-23, -8.274037099909038e-16
  , 9.999999406318238e-8, 5.936817504888659e-15, 1.1040430722419891e-22, 5.936817615292966e-15
  , 1.0000001111620804e-6, -1.1116208322760335e-13, 2.79810896675059e-21, -1.1116208042949438e-13
  , 9.999999747378752e-6, 2.526212745934675e-13, -2.6229018956769323e-20, 2.5262124836444855e-13
  , 0.00010000000474974513, -4.749744868248751e-12, -2.6229018956769323e-19, -4.749745130538941e-12
  , 0.0009999999310821295, 6.891787140972383e-11, -8.881784197001253e-19, 6.891787052154541e-11
  , 0.009999999776482582, 2.2351742678949904e-10, -8.881784197001253e-18, 2.2351741790771484e-10
  , 0.09999999403953552, 5.960464122267695e-9, 3.552713678800501e-16, 5.960464477539063e-9
  , 1.0, 0.0, 0.0, 0.0
  , 10.0, 0.0, 0.0, 0.0
  , 100.0, 0.0, 0.0, 0.0
  , 1000.0, 0.0, 0.0, 0.0
  , 10000.0, 0.0, 0.0, 0.0
  , 100000.0, 0.0, 0.0, 0.0
  , 1000000.0, 0.0, 0.0, 0.0
  , 10000000.0, 0.0, 0.0, 0.0
  , 100000000.0, 0.0, 0.0, 0.0
  , 1000000000.0, 0.0, 0.0, 0.0
  , 9999998976.0, 1024.0, 0.0, 1024.0
  , 100000006144.0, -6144.0, 0.0, -6144.0
  , 1000000061440.0, -61440.0, 0.0, -61440.0
  , 10000000876544.0, -876544.0, 0.0, -876544.0
  , 99999991988224.0, 8011776.0, 0.0, 8011776.0
  , 1000000054099968.0, -54099968.0, 0.0, -54099968.0
  , 1.0000000272564224e16, -272564224.0, 0.0, -272564224.0
  , 9.999999843067494e16, 1569325056.0, 0.0, 1569325056.0
  , 1.0000000530262262e18, -53026226176.0, 0.0, -53026226176.0
  , 1.0000001080018076e19, -1080018075648.0, 0.0, -1080018075648.0
  , 1.0000000200408773e20, -2004087734272.0, 0.0, -2004087734272.0
  , 9.999999496721332e20, 50327864737792.0, 2097152.0, 50327866834944.0
  , 9.999999778196308e21, 221803687444480.0, 4194304.0, 221803691638784.0
  , 9.999999778196308e22, 2218036807335936.0, 109051904.0, 2218036916387840.0
  , 1.0000000138484279e24, -1.3848428408733696e16, 553648128.0, -1.3848427855085568e16
  , 1.000000071494503e25, -7.149450664555315e17, 35601252352.0, -7.149450308542792e17
  , 1.0000000253776429e26, -2.5377640963721134e18, -193743290368.0, -2.537764290115404e18
  , 1.000000062271131e27, -6.227113131016349e19, 261590351872.0, -6.227113104857314e19
  , 1.000000062271131e28, -6.227113131016349e20, 2615903518720.0, -6.227113104857314e20
  , 1.0000000150474662e29, -1.504746648146704e21, 26159035187200.0, -1.504746621987669e21
  , 1.0000000150474662e30, -1.5047465355567134e22, -864309554970624.0, -1.5047466219876689e22
  , 9.999999848243207e30, 1.5175678783718707e23, 4867703332405248.0, 1.517567927048904e23
  ]

-- | Zero-TLS table-parameterized exact IEEE-754 binary64 resolution for 1..18 digits.
resolveFastFloatWithTbl :: Array Number -> Int -> Int -> Int -> Int -> Number
resolveFastFloatWithTbl tbl dHi dLo sigDigits netExp
  | sigDigits <= 9 =
      let mant = toNumber dHi
      in if netExp == 0 then mant
         else if netExp > 0 then mant * pow10Fast netExp
         else mant / pow10Fast (negate netExp)
  | sigDigits <= 15 || (sigDigits == 16 && (dHi < 900719925 || (dHi == 900719925 && dLo <= 4740991))) =
      let mant = (toNumber dHi * pow10Fast (sigDigits - 9)) + toNumber dLo
      in if netExp == 0 then mant
         else if netExp > 0 then mant * pow10Fast netExp
         else mant / pow10Fast (negate netExp)
  | netExp == 0 =
      (toNumber dHi * pow10Fast (sigDigits - 9)) + toNumber dLo
  | otherwise =
      let
        hi4 = ((netExp + sigDigits) + 13) `shl` 2
        lo4 = (netExp + 22) `shl` 2
        fHi = toNumber dHi
        fLo = toNumber dLo
        pA = unsafeNumAt tbl hi4
        pB = unsafeNumAt tbl (hi4 + 1)
        pC = unsafeNumAt tbl (hi4 + 2)
        qA = unsafeNumAt tbl lo4
        qBC = unsafeNumAt tbl (lo4 + 3)
        t0 = fHi * pA
        t1 = fHi * pB
        t2 = fHi * pC
        t3 = fLo * qA
        t4 = fLo * qBC
        hi0 = t0 + t1
        e0 = t1 - (hi0 - t0)
        hi = hi0 + t3
        e1 = t3 - (hi - hi0)
        rem = (e0 + e1) + (t2 + t4)
        err = hi * 1.0e-24
        r1 = hi + (rem + err)
        r2 = hi + (rem - err)
      in if r1 == r2 then r1 else -1.0

-- | Exact IEEE-754 binary64 resolution for 1..18 significant decimal digits
-- | with `-22 <= netExp <= 22`.
resolveFastFloat :: Int -> Int -> Int -> Int -> Number
resolveFastFloat dHi dLo sigDigits netExp =
  resolveFastFloatWithTbl pow10Quads dHi dLo sigDigits netExp

-- | Build an ASCII string from validated ASCII bytes `[start, end)`.
asciiBytesSlice :: Array Int -> Int -> Int -> String
asciiBytesSlice bytes start end = ST.run do
  arr <- STArray.new
  ST.for start end \i ->
    void (STArray.push (codePointFromInt (unsafeByteAt bytes i)) arr)
  frozen <- STArray.unsafeFreeze arr
  pure (CodePoints.fromCodePointArray frozen)

-- | Exact fallback float parser via `Number.fromString`, handling Go `strconv.ParseFloat`
-- | subnormal underflow to `0.0` / `-0.0` and rejecting `+Inf`/`-Inf`/`NaN`.
fallbackFloatSlice :: Array Int -> Int -> Int -> Boolean -> Int -> Maybe Number
fallbackFloatSlice bytes start end neg sciExp =
  let numStr = asciiBytesSlice bytes start end
  in case Number.fromString numStr of
       Just v ->
         if Number.isFinite v then
           Just (if v == 0.0 && neg then -0.0 else v)
         else
           Nothing
       Nothing ->
         if sciExp <= -300 then
           Just (if neg then -0.0 else 0.0)
         else
           Nothing

-- | Result of exact 64-bit integer parsing for integers outside signed 32-bit range.
data Int64Parse
  = I64Signed Int Int
  | I64Unsigned Int Int
  | I64Overflow

-- | Parse a validated decimal digit slice `bytes[dStart .. end)` with sign `neg`
-- | into an exact 64-bit integer using four 16-bit limbs `(w3, w2, w1, w0)`.
parseInt64Slice :: Array Int -> Int -> Int -> Boolean -> Int64Parse
parseInt64Slice bytes dStart end neg = go dStart 0 0 0 0
  where
  go p w0 w1 w2 w3
    | p >= end =
        if not neg then
          let
            uLo = w0 .|. (w1 `shl` 16)
            uHi = w2 .|. (w3 `shl` 16)
          in if w3 < 0x8000 then I64Signed uLo uHi
             else I64Unsigned uLo uHi
        else
          if w3 == 0x8000 && w2 == 0 && w1 == 0 && w0 == 0 then
            I64Signed 0 (-2147483648)
          else if w3 >= 0x8000 then
            I64Overflow
          else if w3 == 0 && w2 == 0 && w1 == 0 && w0 == 0 then
            I64Signed 0 0
          else
            let
              n0 = (0xFFFF - w0) + 1
              r0 = n0 .&. 0xFFFF
              c0 = n0 `zshr` 16
              n1 = (0xFFFF - w1) + c0
              r1 = n1 .&. 0xFFFF
              c1 = n1 `zshr` 16
              n2 = (0xFFFF - w2) + c1
              r2 = n2 .&. 0xFFFF
              c2 = n2 `zshr` 16
              n3 = (0xFFFF - w3) + c2
              r3 = n3 .&. 0xFFFF
              negLo = r0 .|. (r1 `shl` 16)
              negHi = r2 .|. (r3 `shl` 16)
            in I64Signed negLo negHi
    | otherwise =
        let
          d = unsafeByteAt bytes p - 0x30
          t0 = (w0 * 10) + d
          nw0 = t0 .&. 0xFFFF
          c0 = t0 `zshr` 16
          t1 = (w1 * 10) + c0
          nw1 = t1 .&. 0xFFFF
          c1 = t1 `zshr` 16
          t2 = (w2 * 10) + c1
          nw2 = t2 .&. 0xFFFF
          c2 = t2 `zshr` 16
          t3 = (w3 * 10) + c2
          nw3 = t3 .&. 0xFFFF
          c3 = t3 `zshr` 16
        in if c3 /= 0 then I64Overflow
           else go (p + 1) nw0 nw1 nw2 nw3

isExpByte :: Int -> Boolean
isExpByte b = b == 0x65 || b == 0x45

-- | Out-of-loop fractional entry helper for rare tail/big-int cases.
enterFrac :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumResult
enterFrac bytes len start neg dotPos dHi dLo sigDigits firstMag =
  let fStart = dotPos + 1
  in if fStart >= len then mkErr numErrInvalid fStart
     else
       let fb = unsafeByteAt bytes fStart
       in if fb < 0x30 || fb > 0x39 then mkErr numErrInvalid fStart
          else if sigDigits < 9 then
            scanFracHi4 bytes (len - 3) len start neg fStart fStart dHi sigDigits firstMag
          else if sigDigits < 18 then
            scanFracLo4 bytes (len - 3) len start neg fStart fStart dHi dLo sigDigits firstMag
          else
            scanFracTail bytes len start neg fStart dHi dLo sigDigits firstMag 0

-- | Pure tail-recursive RFC 8259 / simdjson number parser with compact TCO loops
-- | (guaranteed below PBO inline cliff -> 0 closures on gopurs, full pre-loop slice BCE
-- | on purust), 4-digit unrolled fractional scan, and zero-division float resolution.
parseNumberBytes :: Array Int -> Int -> Int -> NumResult
parseNumberBytes bytes len start =
  let
    neg = if start < len then unsafeByteAt bytes start == 0x2D else false
    p0 = if neg then start + 1 else start
  in if p0 >= len then
       mkErr numErrInvalid p0
     else
       let d0 = unsafeByteAt bytes p0
       in if d0 < 0x30 || d0 > 0x39 then
            mkErr numErrInvalid p0
          else if d0 == 0x30 then
            let p1 = p0 + 1
            in if p1 < len then
                 let b1 = unsafeByteAt bytes p1
                 in if b1 >= 0x30 && b1 <= 0x39 then
                      mkErr numErrInvalid p1
                    else if b1 == 0x2E then
                      let fStart = p1 + 1
                      in if fStart >= len then mkErr numErrInvalid fStart
                         else
                           let fb = unsafeByteAt bytes fStart
                           in if fb < 0x30 || fb > 0x39 then mkErr numErrInvalid fStart
                              else scanFracLeadZero bytes (len - 3) len start neg fStart fStart 0
                    else if isExpByte b1 then
                      parseExpBytes bytes len start neg p1 0 0 0 false 0 0
                    else
                      -- Matches simdjson: `0` and `-0` are both INT64(0).
                      mkInt32 0 p1
               else
                 mkInt32 0 p1
          else
            scanIntSmall4 bytes (len - 3) len start p0 neg (p0 + 1) (d0 - 0x30) 1

-- | Fast 1..9 digit integer loop with `pos < limit4` (`len - 3`) pre-loop slice BCE.
-- | Consumes 1..3 integer digits + `.` + first fractional digit directly without calling `enterFrac`.
scanIntSmall4 :: Array Int -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumResult
scanIntSmall4 bytes limit4 len start dStart neg pos acc digits
  | pos < limit4 =
      let b0 = unsafeByteAt bytes pos
      in if b0 == 0x2E then
           let
             fStart = pos + 1
             fd = unsafeByteAt bytes fStart - 0x30
           in if (fd .|. (9 - fd)) < 0 then mkErr numErrInvalid fStart
              else if digits < 9 then
                let
                  nextAcc = (acc * 10) + fd
                  nextSig = digits + 1
                in if nextSig < 9 then
                     scanFracHi4 bytes limit4 len start neg fStart (pos + 2) nextAcc nextSig (digits - 1)
                   else
                     scanFracLo4 bytes limit4 len start neg fStart (pos + 2) nextAcc 0 9 (digits - 1)
              else
                scanFracLo4 bytes limit4 len start neg fStart (pos + 2) acc fd 10 (digits - 1)
         else
           let d0 = b0 - 0x30
           in if (d0 .|. (9 - d0)) >= 0 then
                if digits < 8 then
                  let
                    acc1 = (acc * 10) + d0
                    b1 = unsafeByteAt bytes (pos + 1)
                  in if b1 == 0x2E then
                       let
                         fStart = pos + 2
                         fd = unsafeByteAt bytes fStart - 0x30
                       in if (fd .|. (9 - fd)) < 0 then mkErr numErrInvalid fStart
                          else
                            let
                              nextAcc = (acc1 * 10) + fd
                              nextSig = digits + 2
                            in if nextSig < 9 then
                                 scanFracHi4 bytes limit4 len start neg fStart (pos + 3) nextAcc nextSig digits
                               else
                                 scanFracLo4 bytes limit4 len start neg fStart (pos + 3) nextAcc 0 9 digits
                     else
                       let d1 = b1 - 0x30
                       in if (d1 .|. (9 - d1)) >= 0 then
                            let
                              acc2 = (acc1 * 10) + d1
                              b2 = unsafeByteAt bytes (pos + 2)
                            in if b2 == 0x2E then
                                 let
                                   fStart = pos + 3
                                   fd = unsafeByteAt bytes fStart - 0x30
                                 in if (fd .|. (9 - fd)) < 0 then mkErr numErrInvalid fStart
                                    else if digits + 2 < 9 then
                                      let
                                        nextAcc = (acc2 * 10) + fd
                                        nextSig = digits + 3
                                      in if nextSig < 9 then
                                           scanFracHi4 bytes limit4 len start neg fStart (pos + 4) nextAcc nextSig (digits + 1)
                                         else
                                           scanFracLo4 bytes limit4 len start neg fStart (pos + 4) nextAcc 0 9 (digits + 1)
                                    else
                                      scanFracLo4 bytes limit4 len start neg fStart (pos + 4) acc2 fd 10 (digits + 1)
                               else
                                 scanIntSmall4 bytes limit4 len start dStart neg (pos + 2) acc2 (digits + 2)
                          else if isExpByte b1 then
                            parseExpBytes bytes len start neg (pos + 1) acc1 0 (digits + 1) true digits 0
                          else
                            mkInt32 (if neg then negate acc1 else acc1) (pos + 1)
                else if digits < 9 then
                  scanIntSmall4 bytes limit4 len start dStart neg (pos + 1) ((acc * 10) + d0) 9
                else
                  scanIntBig bytes len start dStart neg (pos + 1) acc d0 10 9
              else if isExpByte b0 then
                parseExpBytes bytes len start neg pos acc 0 digits true (digits - 1) 0
              else
                mkInt32 (if neg then negate acc else acc) pos
  | otherwise =
      scanIntSmallTail bytes len start dStart neg pos acc digits

scanIntSmallTail :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumResult
scanIntSmallTail bytes len start dStart neg pos acc digits
  | pos >= len =
      mkInt32 (if neg then negate acc else acc) pos
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           let d = b - 0x30
           in if digits < 9 then
                scanIntSmallTail bytes len start dStart neg (pos + 1) ((acc * 10) + d) (digits + 1)
              else
                scanIntBig bytes len start dStart neg (pos + 1) acc d 10 9
         else if b == 0x2E then
           enterFrac bytes len start neg pos acc 0 digits (digits - 1)
         else if isExpByte b then
           parseExpBytes bytes len start neg pos acc 0 digits true (digits - 1) 0
         else
           mkInt32 (if neg then negate acc else acc) pos

-- | >= 10 integer digits: could be int32 (10 digits <= 2^31-1), int64, uint64, or float.
scanIntBig :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumResult
scanIntBig bytes len start dStart neg pos dHi dLo sigDigits firstMag
  | pos >= len =
      finishBigInt bytes start dStart pos neg dHi dLo sigDigits
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           let
             d = b - 0x30
             nextDLo = if sigDigits < 18 then (dLo * 10) + d else dLo
           in scanIntBig bytes len start dStart neg (pos + 1) dHi nextDLo (sigDigits + 1) (firstMag + 1)
         else if b == 0x2E then
           enterFrac bytes len start neg pos dHi dLo sigDigits firstMag
         else if isExpByte b then
           parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag 0
         else
           finishBigInt bytes start dStart pos neg dHi dLo sigDigits

finishBigInt :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumResult
finishBigInt bytes start dStart end neg dHi dLo sigDigits =
  if sigDigits == 10 && (dHi < 214748364 || (dHi == 214748364 && dLo <= 7)) then
    let v = (dHi * 10) + dLo
    in mkInt32 (if neg then negate v else v) end
  else
    case parseInt64Slice bytes dStart end neg of
      I64Signed lo hi -> mkInt64 lo hi end
      I64Unsigned lo hi -> mkUint64 lo hi end
      I64Overflow -> mkErr numErrOverflow start

-- | Phase 0: skip leading fractional zeros when integer part was 0 (0.000...).
scanFracLeadZero :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumResult
scanFracLeadZero bytes limit4 len start neg fStart pos firstMag
  | pos >= len =
      finishFloat bytes start pos neg 0 0 0 false firstMag 0 0
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b == 0x30 then
           scanFracLeadZero bytes limit4 len start neg fStart (pos + 1) (firstMag - 1)
         else if b >= 0x31 && b <= 0x39 then
           scanFracHi4 bytes limit4 len start neg fStart (pos + 1) (b - 0x30) 1 (firstMag - 1)
         else if isExpByte b then
           parseExpBytes bytes len start neg pos 0 0 0 false firstMag 0
         else
           finishFloat bytes start pos neg 0 0 0 false firstMag 0 0

-- | Phase 1: 4-digit unrolled branchless fractional scan into dHi (sigDigits < 9).
-- | Single `pos < limit4` (`len - 3`) guard enables pre-loop slice BCE across all 4 loads.
scanFracHi4 :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumResult
scanFracHi4 bytes limit4 len start neg fStart pos dHi sigDigits firstMag
  | pos < limit4 =
      let
        b0 = unsafeByteAt bytes pos
        d0 = b0 - 0x30
      in if (d0 .|. (9 - d0)) >= 0 then
           if sigDigits <= 5 then
             let
               d1 = unsafeByteAt bytes (pos + 1) - 0x30
               d2 = unsafeByteAt bytes (pos + 2) - 0x30
               d3 = unsafeByteAt bytes (pos + 3) - 0x30
             in if (d1 .|. (9 - d1) .|. d2 .|. (9 - d2) .|. d3 .|. (9 - d3)) >= 0 then
                  let
                    nextDHi = (dHi * 10000) + (d0 * 1000) + (d1 * 100) + (d2 * 10) + d3
                    nextSig = sigDigits + 4
                  in if nextSig < 9 then
                       scanFracHi4 bytes limit4 len start neg fStart (pos + 4) nextDHi nextSig firstMag
                     else
                       scanFracLo4 bytes limit4 len start neg fStart (pos + 4) nextDHi 0 nextSig firstMag
                else
                  scanFracHiTail bytes len start neg fStart (pos + 1) ((dHi * 10) + d0) (sigDigits + 1) firstMag
           else if sigDigits <= 7 then
             let
               b1 = unsafeByteAt bytes (pos + 1)
               d1 = b1 - 0x30
             in if (d1 .|. (9 - d1)) >= 0 then
                  let
                    nextDHi = (dHi * 100) + (d0 * 10) + d1
                    nextSig = sigDigits + 2
                  in if nextSig < 9 then
                       scanFracHi4 bytes limit4 len start neg fStart (pos + 2) nextDHi nextSig firstMag
                     else
                       scanFracLo4 bytes limit4 len start neg fStart (pos + 2) nextDHi 0 nextSig firstMag
                else
                  let
                    nextDHi = (dHi * 10) + d0
                    nextSig = sigDigits + 1
                    p1 = pos + 1
                  in if isExpByte b1 then
                       parseExpBytes bytes len start neg p1 nextDHi 0 nextSig true firstMag (p1 - fStart)
                     else
                       finishFloat bytes start p1 neg nextDHi 0 nextSig true firstMag (p1 - fStart) 0
           else
             scanFracLo4 bytes limit4 len start neg fStart (pos + 1) ((dHi * 10) + d0) 0 9 firstMag
         else if isExpByte b0 then
           parseExpBytes bytes len start neg pos dHi 0 sigDigits true firstMag (pos - fStart)
         else
           finishFloat bytes start pos neg dHi 0 sigDigits true firstMag (pos - fStart) 0
  | otherwise =
      scanFracHiTail bytes len start neg fStart pos dHi sigDigits firstMag

scanFracHiTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumResult
scanFracHiTail bytes len start neg fStart pos dHi sigDigits firstMag
  | pos >= len =
      finishFloat bytes start pos neg dHi 0 sigDigits true firstMag (pos - fStart) 0
  | otherwise =
      let
        b0 = unsafeByteAt bytes pos
        d0 = b0 - 0x30
      in if (d0 .|. (9 - d0)) >= 0 then
           let
             nextDHi = (dHi * 10) + d0
             nextSig = sigDigits + 1
           in if nextSig < 9 then
                scanFracHiTail bytes len start neg fStart (pos + 1) nextDHi nextSig firstMag
              else
                scanFracLoTail bytes len start neg fStart (pos + 1) nextDHi 0 nextSig firstMag
         else if isExpByte b0 then
           parseExpBytes bytes len start neg pos dHi 0 sigDigits true firstMag (pos - fStart)
         else
           finishFloat bytes start pos neg dHi 0 sigDigits true firstMag (pos - fStart) 0

-- | Phase 2: 4-digit unrolled branchless fractional scan into dLo (9 <= sigDigits < 18).
-- | Single `pos < limit4` (`len - 3`) guard enables pre-loop slice BCE across all 4 loads.
scanFracLo4 :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumResult
scanFracLo4 bytes limit4 len start neg fStart pos dHi dLo sigDigits firstMag
  | pos < limit4 =
      let
        b0 = unsafeByteAt bytes pos
        d0 = b0 - 0x30
      in if (d0 .|. (9 - d0)) >= 0 then
           if sigDigits <= 14 then
             let
               d1 = unsafeByteAt bytes (pos + 1) - 0x30
               d2 = unsafeByteAt bytes (pos + 2) - 0x30
               d3 = unsafeByteAt bytes (pos + 3) - 0x30
             in if (d1 .|. (9 - d1) .|. d2 .|. (9 - d2) .|. d3 .|. (9 - d3)) >= 0 then
                  let
                    nextDLo = (dLo * 10000) + (d0 * 1000) + (d1 * 100) + (d2 * 10) + d3
                    nextSig = sigDigits + 4
                  in if nextSig < 18 then
                       scanFracLo4 bytes limit4 len start neg fStart (pos + 4) dHi nextDLo nextSig firstMag
                     else
                       scanFracTail bytes len start neg (pos + 4) dHi nextDLo nextSig firstMag ((pos + 4) - fStart)
                else
                  scanFracLoTail bytes len start neg fStart (pos + 1) dHi ((dLo * 10) + d0) (sigDigits + 1) firstMag
           else if sigDigits <= 16 then
             let
               b1 = unsafeByteAt bytes (pos + 1)
               d1 = b1 - 0x30
             in if (d1 .|. (9 - d1)) >= 0 then
                  let
                    nextDLo = (dLo * 100) + (d0 * 10) + d1
                    nextSig = sigDigits + 2
                  in if nextSig < 18 then
                       scanFracLo4 bytes limit4 len start neg fStart (pos + 2) dHi nextDLo nextSig firstMag
                     else
                       scanFracTail bytes len start neg (pos + 2) dHi nextDLo nextSig firstMag ((pos + 2) - fStart)
                else
                  let
                    nextDLo = (dLo * 10) + d0
                    nextSig = sigDigits + 1
                    p1 = pos + 1
                  in if isExpByte b1 then
                       parseExpBytes bytes len start neg p1 dHi nextDLo nextSig true firstMag (p1 - fStart)
                     else
                       finishFloat bytes start p1 neg dHi nextDLo nextSig true firstMag (p1 - fStart) 0
           else
             scanFracTail bytes len start neg (pos + 1) dHi ((dLo * 10) + d0) 18 firstMag ((pos + 1) - fStart)
         else if isExpByte b0 then
           parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag (pos - fStart)
         else
           finishFloat bytes start pos neg dHi dLo sigDigits true firstMag (pos - fStart) 0
  | otherwise =
      scanFracLoTail bytes len start neg fStart pos dHi dLo sigDigits firstMag

scanFracLoTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumResult
scanFracLoTail bytes len start neg fStart pos dHi dLo sigDigits firstMag
  | pos >= len =
      finishFloat bytes start pos neg dHi dLo sigDigits true firstMag (pos - fStart) 0
  | otherwise =
      let
        b0 = unsafeByteAt bytes pos
        d0 = b0 - 0x30
      in if (d0 .|. (9 - d0)) >= 0 then
           let
             nextDLo = (dLo * 10) + d0
             nextSig = sigDigits + 1
           in if nextSig < 18 then
                scanFracLoTail bytes len start neg fStart (pos + 1) dHi nextDLo nextSig firstMag
              else
                scanFracTail bytes len start neg (pos + 1) dHi nextDLo nextSig firstMag ((pos + 1) - fStart)
         else if isExpByte b0 then
           parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag (pos - fStart)
         else
           finishFloat bytes start pos neg dHi dLo sigDigits true firstMag (pos - fStart) 0

-- | Phase 3: skip excess fractional digits beyond 18 (marks sigDigits > 18 for exact fallback).
scanFracTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumResult
scanFracTail bytes len start neg pos dHi dLo sigDigits firstMag sigFracLen
  | pos >= len =
      finishFloat bytes start pos neg dHi dLo sigDigits true firstMag sigFracLen 0
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           scanFracTail bytes len start neg (pos + 1) dHi dLo (sigDigits + 1) firstMag sigFracLen
         else if isExpByte b then
           parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag sigFracLen
         else
           finishFloat bytes start pos neg dHi dLo sigDigits true firstMag sigFracLen 0

parseExpBytes :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> NumResult
parseExpBytes bytes len start neg pos dHi dLo sigDigits hasNonZero firstMag sigFracLen =
  let p1 = pos + 1
  in if p1 >= len then
       mkErr numErrInvalid p1
     else
       let
         b1 = unsafeByteAt bytes p1
         expNeg = b1 == 0x2D
         p2 = if b1 == 0x2D || b1 == 0x2B then p1 + 1 else p1
       in if p2 >= len then
            mkErr numErrInvalid p2
          else
            let dExp = unsafeByteAt bytes p2
            in if dExp < 0x30 || dExp > 0x39 then
                 mkErr numErrInvalid p2
               else
                 scanExpDigits bytes len start neg (p2 + 1) dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg (dExp - 0x30)

scanExpDigits :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Boolean -> Int -> NumResult
scanExpDigits bytes len start neg pos dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg expAcc
  | pos >= len =
      let signedExp = if expNeg then negate expAcc else expAcc
      in finishFloat bytes start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen signedExp
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           let nextExp = if expAcc >= 1000000 then 1000000 else (expAcc * 10) + (b - 0x30)
           in scanExpDigits bytes len start neg (pos + 1) dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg nextExp
         else
           let signedExp = if expNeg then negate expAcc else expAcc
           in finishFloat bytes start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen signedExp

finishFloat :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumResult
finishFloat bytes start end neg dHi dLo sigDigits hasNonZero firstMag sigFracLen expVal
  | not hasNonZero =
      mkFloat (if neg then -0.0 else 0.0) end
  | otherwise =
      let
        sciExp = expVal + firstMag
        netExp = expVal - sigFracLen
      in if sciExp > 309 then
           mkErr numErrOverflow start
         else if sciExp < -325 then
           mkFloat (if neg then -0.0 else 0.0) end
         else if sigDigits <= 18 && netExp >= -22 && netExp <= 22 then
           let absVal = resolveFastFloat dHi dLo sigDigits netExp
           in if absVal >= 0.0 then
                mkFloat (if neg then negate absVal else absVal) end
              else
                case fallbackFloatSlice bytes start end neg sciExp of
                  Just v -> mkFloat v end
                  Nothing -> mkErr numErrOverflow start
         else
           case fallbackFloatSlice bytes start end neg sciExp of
             Just v -> mkFloat v end
             Nothing -> mkErr numErrOverflow start
