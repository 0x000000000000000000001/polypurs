# frozen_string_literal: true

# FP-style native Ruby implementation.

def runTCOFFI(limit)
  n = limit.to_i
  return 0 if n <= 0

  n.downto(1).reduce(0) { |acc, k| acc + (k % 3) }
end
