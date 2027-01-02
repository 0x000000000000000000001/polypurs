# frozen_string_literal: true

# Imperative native Ruby implementation.

def runLazyEvaluationFFICheatcode(limit)
  n = limit.to_i * 1000
  acc = 0
  i = 0
  while i < n
    acc += 1
    i += 1
  end
  acc
end
