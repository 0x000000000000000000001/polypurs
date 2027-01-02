# frozen_string_literal: true

# Imperative native Ruby implementation.

def _ack(m, n)
  while m > 0
    if n == 0
      m -= 1
      n = 1
    else
      n = _ack(m, n - 1)
      m -= 1
    end
  end
  n + 1
end

def runAckermannFFICheatcode(limit)
  _ack(limit, 4)
end
