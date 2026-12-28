module Json.Number
  ( NumberResult(..)
  , parseNumberBytes
  , parseNumberString
  , formatJsonNumber
  , normalizeShowFloat
  , pow10
  , pow10Fast
  , pow10Quads
  , resolveFastFloatWithTbl
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Enum (fromEnum)
import Data.Int (toNumber)
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String.CodePoints as CodePoints
import Data.String.CodeUnits as CodeUnits
import Json.Types (ErrorKind(..), Json(..), JsonError(..), isNegZero)
import Json.Utf8 (codePointFromInt, unsafeByteAt)
import Partial.Unsafe (unsafePartial)

data NumberResult
  = NumOk Json Int
  | NumErr JsonError

unsafeNumAt :: Array Number -> Int -> Number
unsafeNumAt arr i = unsafePartial (Array.unsafeIndex arr i)

-- | Exact IEEE-754 binary64 powers of 10 for k in 0..22.
-- | Factored as `10^(k & 3) * 10^(4 * (k >> 2))`: zero rounding error, zero CAF/TLS.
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

pow10 :: Int -> Number
pow10 k = if k >= 0 && k <= 22 then pow10Fast k else 1.0

-- | Safe max absolute value for JInt fast path: 2^31 - 1 = 2147483647.
-- | Anything outside [-2147483647, 2147483647] (including -2147483648) uses
-- | JBigInt so 32-bit JS and 64-bit native runtimes never diverge on negation.
maxSafeIntDiv10 :: Int
maxSafeIntDiv10 = 214748364

-- | Build an ASCII string from a slice of validated ASCII bytes [start, end).
asciiBytesSlice :: Array Int -> Int -> Int -> String
asciiBytesSlice bytes start end = ST.run do
  arr <- STArray.new
  ST.for start end \i ->
    void (STArray.push (codePointFromInt (unsafeByteAt bytes i)) arr)
  frozen <- STArray.unsafeFreeze arr
  pure (CodePoints.fromCodePointArray frozen)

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

resolveFastFloat :: Int -> Int -> Int -> Int -> Number
resolveFastFloat dHi dLo sigDigits netExp =
  resolveFastFloatWithTbl pow10Quads dHi dLo sigDigits netExp

-- | Parse an RFC 8259 JSON number from a UTF-8 byte array starting at `start`.
parseNumberBytes :: Array Int -> Int -> Int -> NumberResult
parseNumberBytes bytes len start =
  let
    neg = if start < len then unsafeByteAt bytes start == 0x2D else false
    p0 = if neg then start + 1 else start
  in if p0 >= len then
       NumErr (JsonError { offset: p0, kind: InvalidNumber })
     else
       let d0 = unsafeByteAt bytes p0
       in if d0 < 0x30 || d0 > 0x39 then
            NumErr (JsonError { offset: p0, kind: InvalidNumber })
          else if d0 == 0x30 then
            let p1 = p0 + 1
            in if p1 < len then
                 let b1 = unsafeByteAt bytes p1
                 in if b1 >= 0x30 && b1 <= 0x39 then
                      -- RFC 8259 forbids leading zeros like 00, 01, -01.
                      NumErr (JsonError { offset: p1, kind: InvalidNumber })
                    else if b1 == 0x2E then
                      let fStart = p1 + 1
                      in if fStart >= len then
                           NumErr (JsonError { offset: fStart, kind: InvalidNumber })
                         else if not (isDigit (unsafeByteAt bytes fStart)) then
                           NumErr (JsonError { offset: fStart, kind: InvalidNumber })
                         else
                           scanFracLeadZero bytes len start neg fStart fStart 0
                    else if isExpChar b1 then
                      parseExpBytes bytes len start neg p1 0 0 0 false 0 0 0
                    else if neg then
                      NumOk (JNumber (-0.0)) p1
                    else
                      NumOk (JInt 0) p1
               else if neg then
                 NumOk (JNumber (-0.0)) p1
               else
                 NumOk (JInt 0) p1
          else
            scanIntDigitsSmall bytes len start neg (p0 + 1) (d0 - 0x30) 1

-- | Fast integer digit loop for 1..9 digits (acc == dHi, guaranteed fitsInt32, zero ADT allocs in loop).
scanIntDigitsSmall :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
scanIntDigitsSmall bytes len start neg pos acc digits
  | pos >= len =
      finishIntegerBytes bytes start pos neg acc true true
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           let d = b - 0x30
           in if digits < 9 then
                scanIntDigitsSmall bytes len start neg (pos + 1) ((acc * 10) + d) (digits + 1)
              else
                let
                  nextFits = acc < maxSafeIntDiv10 || (acc == maxSafeIntDiv10 && d <= 7)
                  nextInt = if nextFits then (acc * 10) + d else 0
                in scanIntDigitsBytes bytes len start neg (pos + 1) nextInt acc d 10 true nextFits 9
         else if b == 0x2E || isExpChar b then
           parseAfterIntBytes bytes len start neg pos acc acc 0 digits true true (digits - 1)
         else
           finishIntegerBytes bytes start pos neg acc true true

scanIntDigitsBytes
  :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Boolean -> Boolean -> Int -> NumberResult
scanIntDigitsBytes bytes len start neg pos intAcc dHi dLo sigDigits hasNonZero fitsInt32 firstMag
  | pos >= len =
      finishIntegerBytes bytes start pos neg intAcc fitsInt32 hasNonZero
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           let
             d = b - 0x30
             nextFits =
               if fitsInt32 then
                 intAcc < maxSafeIntDiv10 || (intAcc == maxSafeIntDiv10 && d <= 7)
               else false
             nextInt = if nextFits then (intAcc * 10) + d else 0
             nextDHi = if sigDigits < 9 then (dHi * 10) + d else dHi
             nextDLo = if sigDigits >= 9 && sigDigits < 18 then (dLo * 10) + d else dLo
           in scanIntDigitsBytes bytes len start neg (pos + 1) nextInt nextDHi nextDLo (sigDigits + 1) true nextFits (firstMag + 1)
         else
           parseAfterIntBytes bytes len start neg pos intAcc dHi dLo sigDigits hasNonZero fitsInt32 firstMag

finishIntegerBytes :: Array Int -> Int -> Int -> Boolean -> Int -> Boolean -> Boolean -> NumberResult
finishIntegerBytes bytes start end neg intAcc fitsInt32 hasNonZero
  | not hasNonZero =
      if neg then NumOk (JNumber (-0.0)) end
      else NumOk (JInt 0) end
  | fitsInt32 =
      NumOk (JInt (if neg then negate intAcc else intAcc)) end
  | otherwise =
      NumOk (JBigInt (asciiBytesSlice bytes start end)) end

parseAfterIntBytes
  :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Boolean -> Boolean -> Int -> NumberResult
parseAfterIntBytes bytes len start neg pos intAcc dHi dLo sigDigits hasNonZero fitsInt32 firstMag =
  if pos < len then
    let b = unsafeByteAt bytes pos
    in if b == 0x2E then
         let fStart = pos + 1
         in if fStart >= len then
              NumErr (JsonError { offset: fStart, kind: InvalidNumber })
            else if not (isDigit (unsafeByteAt bytes fStart)) then
              NumErr (JsonError { offset: fStart, kind: InvalidNumber })
            else if not hasNonZero then
              scanFracLeadZero bytes len start neg fStart fStart firstMag
            else if sigDigits < 9 then
              scanFracHi bytes len start neg fStart fStart dHi sigDigits firstMag
            else if sigDigits < 18 then
              scanFracLo bytes len start neg fStart fStart dHi dLo sigDigits firstMag
            else
              scanFracTail bytes len start neg fStart dHi dLo sigDigits firstMag 0
       else if isExpChar b then
         parseExpBytes bytes len start neg pos dHi dLo sigDigits hasNonZero firstMag 0 0
       else
         finishIntegerBytes bytes start pos neg intAcc fitsInt32 hasNonZero
  else
    finishIntegerBytes bytes start pos neg intAcc fitsInt32 hasNonZero

-- | Phase 0: skip leading fractional zeros when integer part was 0 (0.000...).
scanFracLeadZero :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
scanFracLeadZero bytes len start neg fStart pos firstMag
  | pos >= len =
      finishFloatBytes bytes start pos neg 0 0 0 false firstMag 0 0
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b == 0x30 then
           scanFracLeadZero bytes len start neg fStart (pos + 1) (firstMag - 1)
         else if b >= 0x31 && b <= 0x39 then
           scanFracHi bytes len start neg fStart (pos + 1) (b - 0x30) 1 (firstMag - 1)
         else if isExpChar b then
           parseExpBytes bytes len start neg pos 0 0 0 false firstMag (pos - fStart) 0
         else
           finishFloatBytes bytes start pos neg 0 0 0 false firstMag 0 0

-- | Phase 1: 4-digit unrolled branchless fractional scan into dHi (sigDigits < 9).
-- | Single `pos < limit4` (`len - 3`) guard enables pre-loop slice BCE across all 4 loads.
scanFracHi :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumberResult
scanFracHi bytes len start neg fStart pos dHi sigDigits firstMag =
  scanFracHi4 bytes (len - 3) len start neg fStart pos dHi sigDigits firstMag

scanFracHi4 :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumberResult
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
                  in if isExpChar b1 then
                       let fl = p1 - fStart
                       in parseExpBytes bytes len start neg p1 nextDHi 0 nextSig true firstMag fl fl
                     else
                       finishFloatBytes bytes start p1 neg nextDHi 0 nextSig true firstMag (p1 - fStart) 0
           else
             scanFracLo4 bytes limit4 len start neg fStart (pos + 1) ((dHi * 10) + d0) 0 9 firstMag
         else if isExpChar b0 then
           let fl = pos - fStart
           in parseExpBytes bytes len start neg pos dHi 0 sigDigits true firstMag fl fl
         else
           finishFloatBytes bytes start pos neg dHi 0 sigDigits true firstMag (pos - fStart) 0
  | otherwise =
      scanFracHiTail bytes len start neg fStart pos dHi sigDigits firstMag

scanFracHiTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> NumberResult
scanFracHiTail bytes len start neg fStart pos dHi sigDigits firstMag
  | pos >= len =
      finishFloatBytes bytes start pos neg dHi 0 sigDigits true firstMag (pos - fStart) 0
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
         else if isExpChar b0 then
           let fl = pos - fStart
           in parseExpBytes bytes len start neg pos dHi 0 sigDigits true firstMag fl fl
         else
           finishFloatBytes bytes start pos neg dHi 0 sigDigits true firstMag (pos - fStart) 0

-- | Phase 2: 4-digit unrolled branchless fractional scan into dLo (9 <= sigDigits < 18).
-- | Single `pos < limit4` (`len - 3`) guard enables pre-loop slice BCE across all 4 loads.
scanFracLo :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumberResult
scanFracLo bytes len start neg fStart pos dHi dLo sigDigits firstMag =
  scanFracLo4 bytes (len - 3) len start neg fStart pos dHi dLo sigDigits firstMag

scanFracLo4 :: Array Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumberResult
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
                  in if isExpChar b1 then
                       let fl = p1 - fStart
                       in parseExpBytes bytes len start neg p1 dHi nextDLo nextSig true firstMag fl fl
                     else
                       finishFloatBytes bytes start p1 neg dHi nextDLo nextSig true firstMag (p1 - fStart) 0
           else
             scanFracTail bytes len start neg (pos + 1) dHi ((dLo * 10) + d0) 18 firstMag ((pos + 1) - fStart)
         else if isExpChar b0 then
           let fl = pos - fStart
           in parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag fl fl
         else
           finishFloatBytes bytes start pos neg dHi dLo sigDigits true firstMag (pos - fStart) 0
  | otherwise =
      scanFracLoTail bytes len start neg fStart pos dHi dLo sigDigits firstMag

scanFracLoTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumberResult
scanFracLoTail bytes len start neg fStart pos dHi dLo sigDigits firstMag
  | pos >= len =
      finishFloatBytes bytes start pos neg dHi dLo sigDigits true firstMag (pos - fStart) 0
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
         else if isExpChar b0 then
           let fl = pos - fStart
           in parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag fl fl
         else
           finishFloatBytes bytes start pos neg dHi dLo sigDigits true firstMag (pos - fStart) 0

-- | Phase 3: skip excess fractional digits beyond 18 significant digits.
scanFracTail :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Int -> NumberResult
scanFracTail bytes len start neg pos dHi dLo sigDigits firstMag sigFracLen
  | pos >= len =
      finishFloatBytes bytes start pos neg dHi dLo sigDigits true firstMag sigFracLen 0
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           scanFracTail bytes len start neg (pos + 1) dHi dLo (sigDigits + 1) firstMag sigFracLen
         else if isExpChar b then
           parseExpBytes bytes len start neg pos dHi dLo sigDigits true firstMag sigFracLen sigFracLen
         else
           finishFloatBytes bytes start pos neg dHi dLo sigDigits true firstMag sigFracLen 0

parseExpBytes
  :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
parseExpBytes bytes len start neg pos dHi dLo sigDigits hasNonZero firstMag _fracLen sigFracLen =
  let
    p1 = pos + 1
  in if p1 >= len then
       NumErr (JsonError { offset: p1, kind: InvalidNumber })
     else
       let
         b1 = unsafeByteAt bytes p1
         expNeg = b1 == 0x2D
         p2 = if b1 == 0x2D || b1 == 0x2B then p1 + 1 else p1
       in if p2 >= len then
            NumErr (JsonError { offset: p2, kind: InvalidNumber })
          else if not (isDigit (unsafeByteAt bytes p2)) then
            NumErr (JsonError { offset: p2, kind: InvalidNumber })
          else
            scanExpDigitsBytes bytes len start neg p2 dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg 0

scanExpDigitsBytes
  :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Boolean -> Int -> NumberResult
scanExpDigitsBytes bytes len start neg pos dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg expAcc
  | pos >= len =
      let signedExp = if expNeg then negate expAcc else expAcc
      in finishFloatBytes bytes start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen signedExp
  | otherwise =
      let b = unsafeByteAt bytes pos
      in if b >= 0x30 && b <= 0x39 then
           let
             -- Clamp exponent magnitude at 1,000,000 to prevent 32-bit Int wraparound
             -- on adversarial exponents such as 1e9999999999999999999999999.
             nextExp =
               if expAcc >= 1000000 then 1000000
               else (expAcc * 10) + (b - 0x30)
           in scanExpDigitsBytes bytes len start neg (pos + 1) dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg nextExp
         else
           let signedExp = if expNeg then negate expAcc else expAcc
           in finishFloatBytes bytes start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen signedExp

fallbackFloatBytes :: Array Int -> Int -> Int -> Boolean -> Int -> NumberResult
fallbackFloatBytes bytes start end neg sciExp =
  let numStr = asciiBytesSlice bytes start end
  in case Number.fromString numStr of
       Just v ->
         if Number.isFinite v then
           let vFixed = if v == 0.0 && neg then -0.0 else v
           in NumOk (JNumber vFixed) end
         else
           NumErr (JsonError { offset: start, kind: NumberOverflow })
       Nothing ->
         -- Handle Go strconv.ParseFloat ErrRange on subnormal underflow to 0.0.
         if sciExp <= -300 then
           NumOk (JNumber (if neg then -0.0 else 0.0)) end
         else
           NumErr (JsonError { offset: start, kind: NumberOverflow })

-- | Exact IEEE-754 float resolution using Clinger + double-double fast path + fallback.
finishFloatBytes
  :: Array Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
finishFloatBytes bytes start end neg dHi dLo sigDigits hasNonZero firstMag sigFracLen expVal
  | not hasNonZero =
      NumOk (JNumber (if neg then -0.0 else 0.0)) end
  | otherwise =
      let
        sciExp = expVal + firstMag
        netExp = expVal - sigFracLen
      in if sciExp > 309 then
           NumErr (JsonError { offset: start, kind: NumberOverflow })
         else if sciExp < -325 then
           NumOk (JNumber (if neg then -0.0 else 0.0)) end
         else if sigDigits <= 18 && netExp >= -22 && netExp <= 22 then
           let absVal = resolveFastFloat dHi dLo sigDigits netExp
           in if absVal >= 0.0 then
                let val = if neg then negate absVal else absVal
                in NumOk (JNumber val) end
              else
                fallbackFloatBytes bytes start end neg sciExp
         else
           fallbackFloatBytes bytes start end neg sciExp

-- ============================================================================
-- String-based RFC 8259 number parser (for Json.Parser)
-- ============================================================================

codeUnitAt :: String -> Int -> Int
codeUnitAt s idx = case CodeUnits.charAt idx s of
  Just c -> fromEnum c
  Nothing -> -1

parseNumberString :: String -> Int -> Int -> NumberResult
parseNumberString str len start =
  let
    neg = if start < len then codeUnitAt str start == 0x2D else false
    p0 = if neg then start + 1 else start
  in if p0 >= len then
       NumErr (JsonError { offset: p0, kind: InvalidNumber })
     else
       let d0 = codeUnitAt str p0
       in if d0 < 0x30 || d0 > 0x39 then
            NumErr (JsonError { offset: p0, kind: InvalidNumber })
          else if d0 == 0x30 then
            let p1 = p0 + 1
            in if p1 < len then
                 if isDigit (codeUnitAt str p1) then
                   NumErr (JsonError { offset: p1, kind: InvalidNumber })
                 else
                   parseAfterIntStr str len start neg p1 0 0 0 0 false true 0
               else
                 parseAfterIntStr str len start neg p1 0 0 0 0 false true 0
          else
            let d = d0 - 0x30
            in scanIntDigitsStr str len start neg (p0 + 1) d d 0 1 true true 0

scanIntDigitsStr
  :: String -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Boolean -> Boolean -> Int -> NumberResult
scanIntDigitsStr str len start neg pos intAcc dHi dLo sigDigits hasNonZero fitsInt32 firstMag
  | pos >= len =
      finishIntegerStr str start pos neg intAcc fitsInt32 hasNonZero
  | otherwise =
      let b = codeUnitAt str pos
      in if b >= 0x30 && b <= 0x39 then
           let
             d = b - 0x30
             nextFits =
               if fitsInt32 then
                 intAcc < maxSafeIntDiv10 || (intAcc == maxSafeIntDiv10 && d <= 7)
               else false
             nextInt = if nextFits then (intAcc * 10) + d else 0
             nextDHi = if sigDigits < 9 then (dHi * 10) + d else dHi
             nextDLo = if sigDigits >= 9 && sigDigits < 18 then (dLo * 10) + d else dLo
           in scanIntDigitsStr str len start neg (pos + 1) nextInt nextDHi nextDLo (sigDigits + 1) true nextFits (firstMag + 1)
         else
           parseAfterIntStr str len start neg pos intAcc dHi dLo sigDigits hasNonZero fitsInt32 firstMag

finishIntegerStr :: String -> Int -> Int -> Boolean -> Int -> Boolean -> Boolean -> NumberResult
finishIntegerStr str start end neg intAcc fitsInt32 hasNonZero
  | not hasNonZero =
      if neg then NumOk (JNumber (-0.0)) end
      else NumOk (JInt 0) end
  | fitsInt32 =
      NumOk (JInt (if neg then negate intAcc else intAcc)) end
  | otherwise =
      NumOk (JBigInt (CodeUnits.slice start end str)) end

parseAfterIntStr
  :: String -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Int -> Boolean -> Boolean -> Int -> NumberResult
parseAfterIntStr str len start neg pos intAcc dHi dLo sigDigits hasNonZero fitsInt32 firstMag =
  if pos < len then
    let c = codeUnitAt str pos
    in if c == 0x2E then
         let fStart = pos + 1
         in if fStart >= len then
              NumErr (JsonError { offset: fStart, kind: InvalidNumber })
            else if not (isDigit (codeUnitAt str fStart)) then
              NumErr (JsonError { offset: fStart, kind: InvalidNumber })
            else
              scanFracStr str len start neg fStart dHi dLo sigDigits hasNonZero firstMag 0 0
       else if isExpChar c then
         parseExpStr str len start neg pos dHi dLo sigDigits hasNonZero firstMag 0 0
       else
         finishIntegerStr str start pos neg intAcc fitsInt32 hasNonZero
  else
    finishIntegerStr str start pos neg intAcc fitsInt32 hasNonZero

scanFracStr
  :: String -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
scanFracStr str len start neg pos dHi dLo sigDigits hasNonZero firstMag fracLen sigFracLen
  | pos >= len =
      finishFloatStr str start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen 0
  | otherwise =
      let b = codeUnitAt str pos
      in if b >= 0x30 && b <= 0x39 then
           let d = b - 0x30
           in if not hasNonZero then
                if d == 0 then
                  scanFracStr str len start neg (pos + 1) 0 0 0 false (firstMag - 1) (fracLen + 1) 0
                else
                  scanFracStr str len start neg (pos + 1) d 0 1 true (firstMag - 1) (fracLen + 1) (fracLen + 1)
              else
                let
                  nextDHi = if sigDigits < 9 then (dHi * 10) + d else dHi
                  nextDLo = if sigDigits >= 9 && sigDigits < 18 then (dLo * 10) + d else dLo
                  nextSigFrac = if sigDigits < 18 then fracLen + 1 else sigFracLen
                in scanFracStr str len start neg (pos + 1) nextDHi nextDLo (sigDigits + 1) true firstMag (fracLen + 1) nextSigFrac
         else if isExpChar b then
           parseExpStr str len start neg pos dHi dLo sigDigits hasNonZero firstMag fracLen sigFracLen
         else
           finishFloatStr str start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen 0

parseExpStr
  :: String -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
parseExpStr str len start neg pos dHi dLo sigDigits hasNonZero firstMag _fracLen sigFracLen =
  let p1 = pos + 1
  in if p1 >= len then
       NumErr (JsonError { offset: p1, kind: InvalidNumber })
     else
       let
         b1 = codeUnitAt str p1
         expNeg = b1 == 0x2D
         p2 = if b1 == 0x2D || b1 == 0x2B then p1 + 1 else p1
       in if p2 >= len then
            NumErr (JsonError { offset: p2, kind: InvalidNumber })
          else if not (isDigit (codeUnitAt str p2)) then
            NumErr (JsonError { offset: p2, kind: InvalidNumber })
          else
            scanExpDigitsStr str len start neg p2 dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg 0

scanExpDigitsStr
  :: String -> Int -> Int -> Boolean -> Int -> Int -> Int -> Int -> Boolean -> Int -> Int -> Boolean -> Int -> NumberResult
scanExpDigitsStr str len start neg pos dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg expAcc
  | pos >= len =
      let signedExp = if expNeg then negate expAcc else expAcc
      in finishFloatStr str start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen signedExp
  | otherwise =
      let b = codeUnitAt str pos
      in if b >= 0x30 && b <= 0x39 then
           let
             nextExp =
               if expAcc >= 1000000 then 1000000
               else (expAcc * 10) + (b - 0x30)
           in scanExpDigitsStr str len start neg (pos + 1) dHi dLo sigDigits hasNonZero firstMag sigFracLen expNeg nextExp
         else
           let signedExp = if expNeg then negate expAcc else expAcc
           in finishFloatStr str start pos neg dHi dLo sigDigits hasNonZero firstMag sigFracLen signedExp

fallbackFloatStr :: String -> Int -> Int -> Boolean -> Int -> NumberResult
fallbackFloatStr str start end neg sciExp =
  let numStr = CodeUnits.slice start end str
  in case Number.fromString numStr of
       Just v ->
         if Number.isFinite v then
           let vFixed = if v == 0.0 && neg then -0.0 else v
           in NumOk (JNumber vFixed) end
         else
           NumErr (JsonError { offset: start, kind: NumberOverflow })
       Nothing ->
         if sciExp <= -300 then
           NumOk (JNumber (if neg then -0.0 else 0.0)) end
         else
           NumErr (JsonError { offset: start, kind: NumberOverflow })

finishFloatStr
  :: String -> Int -> Int -> Boolean -> Int -> Int -> Int -> Boolean -> Int -> Int -> Int -> NumberResult
finishFloatStr str start end neg dHi dLo sigDigits hasNonZero firstMag sigFracLen expVal
  | not hasNonZero =
      NumOk (JNumber (if neg then -0.0 else 0.0)) end
  | otherwise =
      let
        sciExp = expVal + firstMag
        netExp = expVal - sigFracLen
      in if sciExp > 309 then
           NumErr (JsonError { offset: start, kind: NumberOverflow })
         else if sciExp < -325 then
           NumOk (JNumber (if neg then -0.0 else 0.0)) end
         else if sigDigits <= 18 && netExp >= -22 && netExp <= 22 then
           let absVal = resolveFastFloat dHi dLo sigDigits netExp
           in if absVal >= 0.0 then
                let val = if neg then negate absVal else absVal
                in NumOk (JNumber val) end
              else
                fallbackFloatStr str start end neg sciExp
         else
           fallbackFloatStr str start end neg sciExp

-- ============================================================================
-- Canonical number formatting across all 6 backends
-- ============================================================================

-- | Format an IEEE-754 Number into canonical RFC 8259 JSON representation.
-- | Fast-paths normal finite non-zero floats in [0.0001, 1e12) without `isFinite` or `atan2`.
formatJsonNumber :: Boolean -> Boolean -> Number -> String
formatJsonNumber preserveNegZero jsCompat n =
  let absN = if n < 0.0 then negate n else n
  in if absN >= 0.0001 && absN < 1000000000000.0 then
       let shown = show n
       in if jsCompat && Number.floor n == n then stripTrailingDotZero shown else shown
     else if not (Number.isFinite n) then
       "null"
     else if n == 0.0 then
       if isNegZero n && preserveNegZero then "-0.0"
       else if jsCompat then "0"
       else "0.0"
     else
       let raw = normalizeShowFloat (show n)
       in if jsCompat && Number.floor n == n then stripTrailingDotZero raw else raw

-- | Normalize `show :: Number -> String` output from JS, Go, Rust, PHP, Python
-- | into a single canonical form matching ES/V8 fixed-vs-scientific cutoff
-- | (fixed notation for exponents in [-6, 20], lowercase `e` scientific outside).
normalizeShowFloat :: String -> String
normalizeShowFloat s =
  let
    len = CodeUnits.length s
    eIdx = findExpIndex s len 0
  in if eIdx < 0 then
       s
     else
       let
         isNeg = codeUnitAt s 0 == 0x2D
         signPrefix = if isNeg then "-" else ""
         mantStart = if isNeg then 1 else 0
         mantRaw = CodeUnits.slice mantStart eIdx s
         mantLen = CodeUnits.length mantRaw
         dotIdx = findDotIndex mantRaw mantLen 0
         whole =
           if dotIdx < 0 then mantRaw
           else CodeUnits.slice 0 dotIdx mantRaw
         frac =
           if dotIdx < 0 then ""
           else stripTrailingZeros (CodeUnits.slice (dotIdx + 1) mantLen mantRaw)
         expSignPos = eIdx + 1
         expSignChar = codeUnitAt s expSignPos
         expNeg = expSignChar == 0x2D
         hasSign = expSignChar == 0x2B || expSignChar == 0x2D
         signStr = if expNeg then "-" else "+"
         digitsStart = if hasSign then expSignPos + 1 else expSignPos
         expDigitsStr = stripLeadingZeros (CodeUnits.slice digitsStart len s)
         expMag = parseSmallUint expDigitsStr
         expVal = if expNeg then negate expMag else expMag
         sciExp = expVal + CodeUnits.length whole - 1
       in if sciExp >= -6 && sciExp < 21 then
            let
              digits = whole <> frac
              dLen = CodeUnits.length digits
              dotPos = sciExp + 1
              fixed =
                if dotPos <= 0 then
                  "0." <> repeatZeros (negate dotPos) <> digits
                else if dotPos >= dLen then
                  digits <> repeatZeros (dotPos - dLen) <> ".0"
                else
                  CodeUnits.slice 0 dotPos digits <> "." <> CodeUnits.slice dotPos dLen digits
            in signPrefix <> fixed
          else
            let
              mantClean =
                if CodeUnits.length frac == 0 then whole
                else whole <> "." <> frac
            in signPrefix <> mantClean <> "e" <> signStr <> expDigitsStr

findExpIndex :: String -> Int -> Int -> Int
findExpIndex s len i
  | i >= len = -1
  | otherwise =
      let c = codeUnitAt s i
      in if c == 0x65 || c == 0x45 then i else findExpIndex s len (i + 1)

findDotIndex :: String -> Int -> Int -> Int
findDotIndex s len i
  | i >= len = -1
  | otherwise =
      if codeUnitAt s i == 0x2E then i else findDotIndex s len (i + 1)

stripTrailingZeros :: String -> String
stripTrailingZeros s =
  let
    len = CodeUnits.length s
    end = go len
    go i
      | i <= 0 = 0
      | codeUnitAt s (i - 1) == 0x30 = go (i - 1)
      | otherwise = i
  in CodeUnits.slice 0 end s

parseSmallUint :: String -> Int
parseSmallUint s = go 0 0
  where
  len = CodeUnits.length s
  go i acc
    | i >= len = acc
    | otherwise =
        let c = codeUnitAt s i
        in if c >= 0x30 && c <= 0x39 then
             let nextAcc = if acc >= 1000000 then 1000000 else (acc * 10) + (c - 0x30)
             in go (i + 1) nextAcc
           else acc

repeatZeros :: Int -> String
repeatZeros n = go n ""
  where
  go k acc
    | k <= 0 = acc
    | k >= 8 = go (k - 8) (acc <> "00000000")
    | k >= 4 = go (k - 4) (acc <> "0000")
    | k >= 2 = go (k - 2) (acc <> "00")
    | otherwise = go (k - 1) (acc <> "0")

stripTrailingDotZero :: String -> String
stripTrailingDotZero s =
  let len = CodeUnits.length s
  in if len >= 3 && codeUnitAt s (len - 2) == 0x2E && codeUnitAt s (len - 1) == 0x30 then
       CodeUnits.slice 0 (len - 2) s
     else s

stripLeadingZeros :: String -> String
stripLeadingZeros s =
  let
    len = CodeUnits.length s
    firstNonZero = go 0
    go i
      | i >= len - 1 = i
      | codeUnitAt s i == 0x30 = go (i + 1)
      | otherwise = i
  in CodeUnits.slice firstNonZero len s

isDigit :: Int -> Boolean
isDigit b = b >= 0x30 && b <= 0x39

isExpChar :: Int -> Boolean
isExpChar b = b == 0x65 || b == 0x45
