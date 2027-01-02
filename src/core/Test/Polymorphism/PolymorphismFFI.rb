# frozen_string_literal: true

# FP-style native Ruby implementation (typeclass dictionary passing).

MonoidishDict = Data.define(:mempty_, :mappend_)

INT_MONOIDISH = MonoidishDict.new(
  mempty_: 1,
  mappend_: ->(x) { ->(y) { x + y } }
)

def _poly_loop(dict, n, acc)
  mempty = dict.mempty_
  mappend = dict.mappend_
  while n != 0
    acc = mappend.call(acc).call(mempty)
    n -= 1
  end
  acc
end

def runPolymorphismFFI(limit)
  _poly_loop(INT_MONOIDISH, limit.to_i, 0)
end
