# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def _js_mul(a, b)
  _i32((a.to_f * b.to_f).to_i)
end

def _mix32(h, x)
  h1 = _js_mul(h ^ x, 16777619)
  h2 = _i32((h1 << 13) | ((h1 & 0xFFFFFFFF) >> 19))
  t = _i32(_js_mul(h2, 5) + 386429219)
  _i32(t ^ ((h2 & 0xFFFFFFFF) >> 16))
end

def makeAction(size)
  xs = Array.new(size) { |i| _i32(_js_mul(i, -1640531535) ^ _i32(i * 31 + 17)) }.freeze

  ->(count) {
    cur = count == xs.length ? xs : xs[0, count]
    cur.reduce(-2128831035) { |h, x| _mix32(h, x) } & 2147483647
  }
end
