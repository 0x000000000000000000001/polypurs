# frozen_string_literal: true

# FP-style native Ruby implementation (trampolined CPS); preparation is outside the timed action.

def _ack_cps(m, n, k)
  return -> { k.call(n + 1) } if m == 0
  return -> { _ack_cps(m - 1, 1, k) } if n == 0

  -> { _ack_cps(m, n - 1, ->(v) { _ack_cps(m - 1, v, k) }) }
end

def _trampoline(step)
  step = step.call while step.is_a?(Proc)
  step
end

def makeAction(_size)
  ->(count) { _trampoline(_ack_cps(count, 3, ->(x) { x })) }
end
