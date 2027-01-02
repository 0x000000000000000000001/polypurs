# frozen_string_literal: true

# Imperative native Ruby implementation.

def runArrayOpsFFICheatcode(limit)
  step = limit >= 1 ? 1 : -1
  stop = limit + step
  total = 0
  i = 1
  while i != stop
    total += i if (i & 1) == 0
    i += step
  end
  total
end
