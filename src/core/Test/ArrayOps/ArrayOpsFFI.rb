# frozen_string_literal: true

# FP-style native Ruby implementation.

def runArrayOpsFFI(limit)
  step = limit >= 1 ? 1 : -1
  arr = 1.step(limit, step).to_a.freeze
  evens = arr.select { |x| (x % 2) == 0 }
  evens.reduce(0) { |acc, x| acc + x }
end
