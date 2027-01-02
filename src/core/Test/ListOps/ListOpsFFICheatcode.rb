# frozen_string_literal: true

# Imperative native Ruby implementation.

def runListOpsFFICheatcode(limit)
  n = limit.to_i
  total = 0
  i = 1
  while i <= n
    total += i if (i & 1) == 0
    i += 1
  end
  total
end
