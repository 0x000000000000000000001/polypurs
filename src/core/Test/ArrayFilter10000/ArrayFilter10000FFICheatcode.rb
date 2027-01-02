# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  inp = Array.new(size) { |i| i + 1 }

  lambda do |count|
    result = []
    i = 0
    while i < count
      v = inp[i]
      result << v if (v & 1) == 0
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
