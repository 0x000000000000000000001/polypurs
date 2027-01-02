# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

Pair = Data.define(:x, :y)

def _poly_step(ge, add, mul, zero, one, to_int, thr, xs)
  reduced = xs.reduce(zero) do |acc, x|
    ge.call(x, thr) ? add.call(acc, x) : add.call(mul.call(acc, one), x)
  end
  to_int.call(reduced) % 1000003
end

def makeAction(size)
  ints = Array.new(size) { |i| (i * 13 + 5) % 97 }.freeze
  nums = Array.new(size) { |i| ((i % 2) == 0 ? 1.5 : 0.5) + ((i % 5) == 0 ? 2.0 : 0.25) }.freeze
  pairs = Array.new(size) { |i| Pair.new(i % 53, (i * 7) % 41) }.freeze

  lambda do |count|
    i_slice = count == ints.length ? ints : ints[0, count]
    n_slice = count == nums.length ? nums : nums[0, count]
    p_slice = count == pairs.length ? pairs : pairs[0, count]

    ge_num = ->(a, b) { a >= b }
    add_num = ->(a, b) { a + b }
    mul_num = ->(a, b) { a * b }

    s1 = _poly_step(ge_num, add_num, mul_num, 0, 1, ->(x) { x }, 40, i_slice)
    s2 = _poly_step(ge_num, add_num, mul_num, 0.0, 1.0, ->(x) { x.floor }, 1.0, n_slice)
    s3 = _poly_step(ge_num, add_num, mul_num, 0, 1, ->(x) { x }, 40, i_slice)
    s4 = _poly_step(
      ->(a, b) { a.x != b.x ? a.x > b.x : a.y >= b.y },
      ->(a, b) { Pair.new((a.x + b.x) % 1000003, (a.y + b.y) % 1000003) },
      ->(a, b) { Pair.new((a.x * b.x) % 1000003, (a.y * b.y) % 1000003) },
      Pair.new(0, 0),
      Pair.new(1, 1),
      ->(p) { p.x + p.y },
      Pair.new(20, 10),
      p_slice
    )
    (s1 + s2 + s3 + s4) % 1000003
  end
end
