# frozen_string_literal: true

# FP-style native Ruby implementation.

def _ack(m, n)
  return n + 1 if m == 0
  return _ack(m - 1, 1) if m > 0 && n == 0

  _ack(m - 1, _ack(m, n - 1))
end

def runAckermannFFI(limit)
  _ack(limit, 4)
end
