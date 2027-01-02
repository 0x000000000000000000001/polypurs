# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  left = Array.new(size) { |i| i + 1 }
  right = Array.new(size) { |i| size + i + 1 }

  lambda do |count|
    result = Array.new(2 * count, 0)
    i = 0
    while i < count
      result[i] = left[i]
      result[count + i] = right[i]
      i += 1
    end
    total = 0
    n = result.length
    j = 0
    while j < n
      total += (1 + (j & 1)) * result[j]
      j += 1
    end
    total
  end
end
