# frozen_string_literal: true

# Imperative native Ruby implementation.

def _fib(n)
  return 0 if n <= 0
  return 1 if n == 1

  _fib(n - 1) + _fib(n - 2)
end

def runFibFFICheatcode(limit)
  _fib(limit.to_i)
end
