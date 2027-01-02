# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

Ref = Struct.new(:v)

def _fold_either_nonneg(xs)
  acc = 0
  xs.each do |x|
    return -1 if x < 0

    acc = (acc + x * 5) % MOD
  end
  acc
end

def makeAction(size)
  xs_all = Array.new(size) { |i| (i * 23 + 7) % 997 }.freeze

  ->(count) do
    xs = count == xs_all.length ? xs_all : xs_all[0, count]
    ref = Ref.new(0)
    count.times { |i| ref.v = (ref.v + i * 3) % MOD }
    xs.each { |x| ref.v = (ref.v + x) % MOD }
    e_res = _fold_either_nonneg(xs)
    r17 = ref.v % 17
    eff_res = xs.reduce(0) { |acc, x| (acc + x + r17) % MOD }
    (e_res + eff_res + ref.v) % MOD
  end
end
