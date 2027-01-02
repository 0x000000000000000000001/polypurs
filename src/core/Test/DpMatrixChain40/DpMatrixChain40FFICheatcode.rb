# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  max_n = size > 0 ? size : 0
  dims = Array.new(max_n + 1) { |i| 5 + ((i * 17 + 11) % 43) }.freeze

  ->(count) {
    n = count < 0 ? 0 : (count > max_n ? max_n : count)
    return 0 if n <= 1

    dp = Array.new(n * n, 0)
    cl = 2
    while cl <= n
      max_i = n - cl
      i = 0
      while i <= max_i
        j = i + cl - 1
        best = 1_000_000_000
        di = dims[i]
        dj1 = dims[j + 1]
        row_i = i * n
        k = i
        while k < j
          cost = dp[row_i + k] + dp[(k + 1) * n + j] + di * dims[k + 1] * dj1
          best = cost if cost < best
          k += 1
        end
        dp[row_i + j] = best
        i += 1
      end
      cl += 1
    end
    dp[n - 1] % MOD
  }
end
