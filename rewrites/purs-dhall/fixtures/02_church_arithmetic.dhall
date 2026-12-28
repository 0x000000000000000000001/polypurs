-- Higher-order Church numerals, Natural/fold, Natural/build, Integer & Double builtins.
let Pair = { a : Natural, b : Natural }

let fib : Natural -> Natural =
      \(n : Natural) ->
        let step = \(p : Pair) -> { a = p.b, b = p.a + p.b }
        let res = Natural/fold n Pair step { a = 0, b = 1 }
        in  res.a

let fact : Natural -> Natural =
      \(n : Natural) ->
        let step = \(p : Pair) -> { a = p.a + 1, b = p.b * (p.a + 1) }
        let res = Natural/fold n Pair step { a = 0, b = 1 }
        in  res.b

let sumTo : Natural -> Natural =
      \(n : Natural) ->
        let step = \(p : Pair) -> { a = p.a + 1, b = p.b + p.a + 1 }
        in  (Natural/fold n Pair step { a = 0, b = 0 }).b

let churchAdd =
      \(m : Natural) ->
      \(n : Natural) ->
        Natural/build
          ( \(nat : Type) ->
            \(succ : nat -> nat) ->
            \(zero : nat) ->
              Natural/fold m nat succ (Natural/fold n nat succ zero)
          )

let churchMul =
      \(m : Natural) ->
      \(n : Natural) ->
        Natural/build
          ( \(nat : Type) ->
            \(succ : nat -> nat) ->
            \(zero : nat) ->
              Natural/fold m nat (Natural/fold n nat succ) zero
          )

let collatzSteps : Natural -> Natural =
      \(seed : Natural) ->
        let State = { cur : Natural, steps : Natural }
        let step =
              \(s : State) ->
                if    Natural/isZero (Natural/subtract 1 s.cur)
                then  s
                else  if Natural/even s.cur
                then  { cur = Natural/subtract 1 s.cur, steps = s.steps + 1 }
                else  { cur = Natural/subtract 2 (s.cur + 1), steps = s.steps + 1 }
        in  (Natural/fold 40 State step { cur = seed, steps = 0 }).steps

let i1 = Integer/negate (Natural/toInteger 42)
let i2 = Integer/clamp -15
let i3 = Integer/clamp +99
let d1 = Integer/toDouble i1
let d2 = 1.5
let d3 = -0.0
let d4 = 0.125
let d5 = 3.141592653589793

in  { fib25 = fib 25
    , fact12 = fact 12
    , sum100 = sumTo 100
    , churchSum = churchAdd 17 25
    , churchProd = churchMul 9 11
    , steps = collatzSteps 30
    , oddCheck = Natural/odd (fib 15) && Natural/even (fact 6)
    , clamped = [ i2, i3, Natural/subtract 100 37, Natural/subtract 37 100 ]
    , shown =
        [ Natural/show (fib 20)
        , Integer/show i1
        , Integer/show +0
        , Double/show d1
        , Double/show d2
        , Double/show d4
        ]
    , doubles = { d1, d2, d3, d4, d5, inf = Infinity, ninf = -Infinity, nan = NaN }
    }
