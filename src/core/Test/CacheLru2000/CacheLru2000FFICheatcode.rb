# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  n0 = size > 0 ? size : 0
  op_is_put = Array.new(n0) { |i| i % 3 == 0 }.freeze
  op_k = Array.new(n0) { |i| (i * 37 + 13) % 192 }.freeze
  op_v = Array.new(n0) { |i| (i * 11 + 5) % 997 }.freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    cache = {}
    acc = 0
    i = 0
    while i < lim
      k = op_k[i]
      if !op_is_put[i]
        val = cache.delete(k)
        if val.nil?
          acc = (acc * 3 + 1) % MOD
        else
          cache[k] = val
          acc = (acc * 3 + val) % MOD
        end
      else
        v = op_v[i]
        cache.shift if cache.delete(k).nil? && cache.size >= 128
        cache[k] = v
      end
      i += 1
    end
    acc
  }
end
