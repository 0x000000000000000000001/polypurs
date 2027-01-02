# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  lambda do |count|
    arr = []
    i = 1
    while i <= count
      arr << i
      i += 1
    end
    total = 0
    n = arr.length
    j = 0
    while j < n
      total += (1 + (j & 1)) * arr[j]
      j += 1
    end
    total
  end
end
