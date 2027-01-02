# frozen_string_literal: true

# Imperative native Ruby implementation.

def runChurchFFICheatcode(limit)
  n = limit**5
  acc = 0
  i = 0
  while i < n
    acc += 1
    i += 1
  end
  acc
end
