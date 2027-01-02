# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

DotAcc = Data.define(:dot, :sx, :sy)

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _dot_step(acc, pair)
  a, b = pair
  DotAcc.new(acc.dot + a * b, acc.sx + a * a, acc.sy + b * b)
end

def _dot_and_norm(xs, ys)
  acc = xs.zip(ys).reduce(DotAcc.new(0.0, 0.0, 0.0)) { |st, pair| _dot_step(st, pair) }
  acc.dot / (Math.sqrt(acc.sx) * Math.sqrt(acc.sy) + 1.0) + acc.dot * 0.001
end

def _taxed_sum(rate, xs)
  xs.reduce(0.0) { |acc, a| (acc + a * rate) + 0.25 }
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  xs0 = Array.new(n0) { |i| ((i * 17 + 3) % 97) * 0.125 + 0.5 }.freeze
  ys0 = Array.new(n0) { |i| ((i * 31 + 7) % 89) * 0.125 + 0.25 }.freeze

  ->(count) {
    lim = count > 0 ? count : 0
    a = count == xs0.length ? xs0 : xs0.take(lim)
    b = count == ys0.length ? ys0 : ys0.take(lim)
    r1 = _dot_and_norm(a, b)
    r2 = _dot_and_norm(b, a)
    r3 = _taxed_sum(1.07, a) + _taxed_sum(1.13, b)
    v = ((r1 + r2 + r3 * 0.01) * 100.0).floor
    _i32(v % 1000003)
  }
end
