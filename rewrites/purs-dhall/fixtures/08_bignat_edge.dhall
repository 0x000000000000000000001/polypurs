-- Arbitrary-precision Natural & Integer arithmetic exceeding 32-bit and 64-bit bounds,
-- hex/binary literals, CBOR 64-bit & tag 2/3 bignum encoding parity.
let pow2 : Natural -> Natural =
      \(n : Natural) -> Natural/fold n Natural (\(x : Natural) -> x * 2) 1

let fact : Natural -> Natural =
      \(n : Natural) ->
        let Pair = { k : Natural, acc : Natural }
        in  (Natural/fold n Pair (\(p : Pair) -> { k = p.k + 1, acc = p.acc * (p.k + 1) }) { k = 0, acc = 1 }).acc

let p31 = pow2 31
let p32 = pow2 32
let p63 = pow2 63
let p64 = pow2 64
let p80 = pow2 80
let f20 = fact 20
let f25 = fact 25

let hexVal = 0xDEADBEEF
let binVal = 0b1011010111001010

let bigNeg = Integer/negate (Natural/toInteger p80)
let neg64 = Integer/negate (Natural/toInteger p64)
let neg32 = Integer/negate (Natural/toInteger p31)

in  { p31 = p31
    , p32 = p32
    , p63 = p63
    , p64 = p64
    , p80 = p80
    , f20 = f20
    , f25 = f25
    , diff = Natural/subtract p64 p80
    , hexVal = hexVal
    , binVal = binVal
    , bigNeg = bigNeg
    , neg64 = neg64
    , neg32 = neg32
    , clampedPos = Integer/clamp (Natural/toInteger p80)
    , clampedNeg = Integer/clamp bigNeg
    , shown = [ Natural/show f25, Integer/show bigNeg, Integer/show neg32 ]
    }
