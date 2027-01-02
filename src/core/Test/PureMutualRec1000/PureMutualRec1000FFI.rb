# frozen_string_literal: true

# FP-style native Ruby implementation (trampolined mutual recursion); preparation is outside the timed action.

Bounce = Data.define(:fn, :n, :acc)

STEP_A = ->(n, acc) { n == 0 ? acc : Bounce.new(STEP_B, n - 1, (acc + n) % 1_000_003) }
STEP_B = ->(n, acc) { n == 0 ? acc : Bounce.new(STEP_C, n - 1, (acc + n * 2 + 1) % 1_000_003) }
STEP_C = ->(n, acc) { n == 0 ? acc : Bounce.new(STEP_A, n - 1, (acc + (n % 17) + 3) % 1_000_003) }

def _run_mutual(fn, n, acc)
  res = fn.call(n, acc)
  res = res.fn.call(res.n, res.acc) while res.is_a?(Bounce)
  res
end

def _run_rounds(r, depth, total)
  return total if r == 0

  _run_rounds(r - 1, depth, total + _run_mutual(STEP_A, depth, r))
end

def makeAction(_size)
  ->(count) { _run_rounds(10, count, 0) }
end
