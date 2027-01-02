# frozen_string_literal: true

# Imperative native Ruby implementation.

def runTCOFFICheatcode(limit)
  n = limit.to_i
  acc = 0
  while n > 0
    acc += n % 3
    n -= 1
  end
  acc
end
