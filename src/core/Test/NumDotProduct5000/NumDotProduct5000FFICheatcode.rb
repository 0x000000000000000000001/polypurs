# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _i32(x)
  ((x + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

def makeAction(size)
  n0 = size > 0 ? _i32(size) : 0
  xs = Array.new(n0) { |i| ((i * 17 + 3) % 97) * 0.125 + 0.5 }
  ys = Array.new(n0) { |i| ((i * 31 + 7) % 89) * 0.125 + 0.25 }

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : _i32(count))
    dot1 = 0.0
    sx1 = 0.0
    sy1 = 0.0
    i = 0
    while i < lim
      av = xs[i]
      bv = ys[i]
      dot1 += av * bv
      sx1 += av * av
      sy1 += bv * bv
      i += 1
    end
    r1 = dot1 / (Math.sqrt(sx1) * Math.sqrt(sy1) + 1.0) + dot1 * 0.001

    dot2 = 0.0
    sx2 = 0.0
    sy2 = 0.0
    i = 0
    while i < lim
      av = ys[i]
      bv = xs[i]
      dot2 += av * bv
      sx2 += av * av
      sy2 += bv * bv
      i += 1
    end
    r2 = dot2 / (Math.sqrt(sx2) * Math.sqrt(sy2) + 1.0) + dot2 * 0.001

    t1 = 0.0
    i = 0
    while i < lim
      t1 = (t1 + xs[i] * 1.07) + 0.25
      i += 1
    end
    t2 = 0.0
    i = 0
    while i < lim
      t2 = (t2 + ys[i] * 1.13) + 0.25
      i += 1
    end
    r3 = t1 + t2
    v = ((r1 + r2 + r3 * 0.01) * 100.0).floor
    _i32(v % 1000003)
  }
end
