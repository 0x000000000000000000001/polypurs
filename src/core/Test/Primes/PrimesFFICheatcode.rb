# frozen_string_literal: true

# Imperative native Ruby implementation (Array Sieve of Eratosthenes).

def runPrimesFFICheatcode(limit)
  n = limit.to_i
  return 0 if n < 2

  sieve = Array.new(n + 1, true)
  p = 2
  while p * p <= n
    if sieve[p]
      i = p * p
      while i <= n
        sieve[i] = false
        i += p
      end
    end
    p += 1
  end

  total = 0
  p = 2
  while p <= n
    total += p if sieve[p]
    p += 1
  end
  total
end
