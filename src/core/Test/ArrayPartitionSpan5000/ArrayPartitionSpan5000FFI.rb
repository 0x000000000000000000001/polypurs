# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def makeAction(size)
  xs = Array.new(size) { |i| (i * 41 + 7) % 5000 }.freeze

  lambda do |count|
    seq = count == xs.length ? xs : xs[0, count]
    yes, no = seq.partition { |x| (x % 3) == 0 }
    indexed = yes.each_with_index.map { |x, i| (x + i * 2) % MOD }
    taken = no.take_while { |x| x < 4500 }
    rest_len = no.length - taken.length
    rev = taken.reverse
    s1 = indexed.reduce(0) { |a, b| (a + b) % MOD }
    s2 = rev.reduce(0) { |a, b| (a + b) % MOD }
    (s1 + s2 + rest_len) % MOD
  end
end
