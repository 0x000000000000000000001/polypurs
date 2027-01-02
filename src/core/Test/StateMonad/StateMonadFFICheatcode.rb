# frozen_string_literal: true
# Imperative native Ruby implementation.

def runStateMonadFFICheatcode(limit)
  n = limit.to_i * 20
  state = 0
  i = 0
  while i < n
    state += 1
    i += 1
  end
  state
end
