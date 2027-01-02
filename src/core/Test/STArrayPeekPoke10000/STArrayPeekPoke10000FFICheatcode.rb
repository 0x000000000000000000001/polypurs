# frozen_string_literal: true
# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  n0 = size > 0 ? size : 0
  inp = Array.new(n0) { |i| i + 1 }

  ->(count) do
    n = count > 0 ? count : 0
    arr = n == inp.length ? inp.dup : inp[0, n]
    i = 0
    while i < n
      arr[i] += 1
      i += 1
    end
    total = 0
    i = 0
    while i < n
      total += (1 + (i & 1)) * arr[i]
      i += 1
    end
    total
  end
end
