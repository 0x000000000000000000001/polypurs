# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  n0 = size > 0 ? size : 0
  sa = Array.new(n0) { |i| (i * 7 + 3) % 19 + 1 }.freeze
  sb = Array.new(n0) { |i| (i * 13 + 5) % 97 }.freeze
  sc = Array.new(n0) { |i| (i * 29 + 11) % 251 }.freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    acc = 7
    k = 10
    while k > 0
      x = acc + k
      i = 0
      while i < lim
        x = ((x * sa[i] + sb[i]) ^ sc[i]) & 1_048_575
        i += 1
      end
      acc = (acc + x) % MOD
      k -= 1
    end
    acc
  }
end
